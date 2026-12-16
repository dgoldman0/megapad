# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""
Megapad-64 System Emulator
===========================
Wires together:
  - N Megapad64 CPU cores (emulator/megapad64.py) sharing a single memory
  - The device bus (emulator/devices.py) for MMIO peripherals
  - A unified memory map that dispatches to RAM vs. MMIO

Supports 1–4 full cores plus up to 3 micro-core clusters (12
micro-cores), round-robin stepping, per-core IRQ delivery, inter-core
mailbox (IPI), hardware spinlocks, and cluster enable/disable gating.
"""

from __future__ import annotations

from contextlib import nullcontext
from dataclasses import dataclass, replace
import os
import threading
import weakref
from typing import Optional, TYPE_CHECKING

if TYPE_CHECKING:
    from nic_backends import NICBackend

from shared import tile_formats
from shared.storage import STORAGE_UNIT_TABLE

from _mp64_accel import (
    BusFault,
    BusOperation,
    DmaBeat,
    DmaEndpointView,
    ExternalEventKind,
    ExternalEventReleasePhase,
)
from .accel_wrapper import (
    IVEC_BUS_FAULT,
    IVEC_IPI,
    IVEC_PRIV_FAULT,
    IVEC_TIMER,
    Megapad64,
    Megapad64Micro,
    NativeSystemState,
    TrapError,
    u64,
)
from .megapad64 import (
    Megapad64Micro as _PyMegapad64Micro,
    CSR_BIST_CMD, CSR_BIST_STATUS, CSR_BIST_FAIL_ADDR,
    CSR_BIST_FAIL_DATA, MICRO_PER_CLUSTER, NUM_CLUSTERS, MICRO_ID_BASE,
    NUM_ALL_CORES, CLUSTER_SPAD_BYTES, CLUSTER_SPAD_ADDR,
    CSR_CL_PRIV, CSR_CL_MPU_BASE, CSR_CL_MPU_LIMIT, CSR_CL_IVTBASE,
    TACC_IMAGE_BYTES, TACC_OWNER_NONE, TACC_LEGAL_EW,
    outside_map_error,
)
from .devices import (
    MMIO_BASE, DeviceBus, BusError, UART, Timer, Storage, SystemInfo, NetworkDevice,
    AudioOutput,
    MailboxDevice, SpinlockDevice, NTTDevice, KemDevice,
    FramebufferDevice, CppFramebufferProxy, CppTimerProxy, CppUartGeomProxy,
    RTC, CppRTCProxy, CppWotsProxy,
    SECTOR_SIZE, UART_BASE, UART_GEOM_BASE, TIMER_BASE, STORAGE_BASE,
    SYSINFO_BASE, NIC_BASE, MBOX_BASE, SPINLOCK_BASE,
    NTT_BASE, KEM_BASE, FB_BASE, NIC_MTU, NIC_MAX_FRAME,
    PortBridgeCSR,
    CRYPTO_CAP_CRC_REFLECT_RAW,
    CRYPTO_CAP_SHA3_STREAM,
    CRYPTO_CAP_KECCAK_F1600,
    CRYPTO_CAP_WOTS_CHAIN,
)
from .rich_terminal_host import MegapadRichTerminalHost
from rich_terminal.transport import HostPortLimits, TerminalHostLease

# Public system stepping must honor deliberate per-core step overrides, while
# positive production batches remain owned unconditionally by the native
# system scheduler.
_CANONICAL_STEP = Megapad64.step
_CANONICAL_DEVICE_BUS_REGISTER = DeviceBus.register
_CANONICAL_DEVICE_BUS_SET_TICK_DRIVER = DeviceBus.set_tick_driver
_CANONICAL_DEVICE_BUS_TICK = DeviceBus.tick
_CANONICAL_DEVICE_BUS_TICK_REGISTERED = DeviceBus.tick_registered_devices
_CANONICAL_CLOCK_TOPOLOGY_BEGIN = DeviceBus._begin_clock_topology_use
_CANONICAL_CLOCK_TOPOLOGY_END = DeviceBus._end_clock_topology_use

# ---------------------------------------------------------------------------
#  Memory map constants
# ---------------------------------------------------------------------------

# MMIO aperture: 0xFFFF_FF00_0000_0000 .. 0xFFFF_FF7F_FFFF_FFFF
MMIO_START = 0xFFFF_FF00_0000_0000
MMIO_END   = 0xFFFF_FF80_0000_0000  # exclusive

# RAM occupies the low end of the 64-bit address space.
# In the emulator, RAM size is configurable (default 1 MiB).

# High-Bandwidth (HBW) math RAM — 3 banks of 1 MiB each.
# Physically internal BRAM on FPGA, mapped at a high 32-bit address.
HBW_BASE   = 0xFFD0_0000
HBW_SIZE   = 3 * (1 << 20)          # 3 MiB (banks 1–3)
HBW_END    = HBW_BASE + HBW_SIZE    # exclusive

# External memory (HyperRAM / SDRAM).
# Fills the gap between Bank 0 top and HBW base.
EXT_MEM_BASE = 0x0010_0000          # right after 1 MiB Bank 0

# Dedicated VRAM aperture — sits just below HBW in the 32-bit map.
# On FPGA this maps to a separate SRAM port or second HyperRAM chip.
# Default 4 MiB: enough for double-buffered 1280×720 RGBA8888.
VRAM_BASE         = 0xFF00_0000
VRAM_DEFAULT_SIZE = 4 * (1 << 20)    # 4 MiB


def _worker_width_for_capacity(capacity: int) -> int:
    """Map a positive core capacity onto a supported fixed lane width."""
    if capacity >= 3:
        return 4
    if capacity >= 2:
        return 2
    return 1


def _available_host_cpu_count() -> int:
    """Return the affinity-aware host CPU capacity for rollout selection."""
    try:
        affinity = os.sched_getaffinity(0)
    except (AttributeError, NotImplementedError, OSError):
        count = os.cpu_count()
    else:
        count = len(affinity)
    return max(1, int(count or 1))


def _resolve_worker_count(
    requested: Optional[int],
    total_execution_cores: int,
    *,
    host_cpu_count: Optional[int] = None,
) -> int:
    """Resolve the immutable host-execution lane count for one system."""
    if requested is not None:
        if isinstance(requested, bool) or not isinstance(requested, int):
            raise TypeError("worker_count must be an integer or None")
        if requested not in (1, 2, 4):
            raise ValueError("worker_count must be exactly 1, 2, or 4")
        return requested

    guest_width = _worker_width_for_capacity(total_execution_cores)
    host_width = _worker_width_for_capacity(
        _available_host_cpu_count()
        if host_cpu_count is None
        else host_cpu_count
    )
    return min(guest_width, host_width)

# Boot vector: on reset, PC (R3) is loaded with this address.
# BIOS is expected to be loaded here.
BOOT_VECTOR = 0x0000_0000_0000_0000


# Per-core stack layout (matching FPGA mp64_defs.vh)
# Within 1 MiB shared RAM:
#   Core 0: stack at top of 0xF0000–0xFFFFF  → SP = 0x100000
#   Core 1: stack at top of 0xE0000–0xEFFFF  → SP = 0xF0000
#   Core 2: stack at top of 0xD0000–0xDFFFF  → SP = 0xE0000
#   Core 3: stack at top of 0xC0000–0xCFFFF  → SP = 0xD0000
CORE_STACK_TOPS = [0x100000, 0xF0000, 0xE0000, 0xD0000]


def _cpu_logical_memory_use(cpu):
    """Return one full-core operation scope, or a no-op for micro-cores."""
    state = getattr(cpu, "_cs", None)
    if state is None:
        return nullcontext()
    return state._logical_memory_use()


def _cpu_memory_use(cpu):
    """Return a non-executing full-core scope, or a no-op for micro-cores."""
    state = getattr(cpu, "_cs", None)
    if state is None:
        return nullcontext()
    return state._memory_use()


@dataclass(frozen=True)
class SystemRunStats:
    """Cycle and instruction progress, identified by its execution model.

    Instruction batches advance a functional round clock. Only strict cycle
    batches model shared-clock wake, interrupt, and main-bus timing. Neither
    model's counts measure host time or establish physical RTL latency.
    """

    instructions_executed: int
    system_cycles_advanced: int
    per_core_instructions: tuple[int, ...]
    per_core_cycles: tuple[int, ...]
    per_core_dispatches: tuple[int, ...] = ()
    per_core_stop_reasons: tuple[tuple[int, ...], ...] = ()
    native_scheduler: bool = False
    native_rounds: int = 0
    native_continuations: int = 0
    system_stop_reason: str = "instruction_limit"
    stop_cycle: int = 0
    event_source_mask: int = 0
    per_core_interrupts: tuple[int, ...] = ()
    interrupts_delivered: int = 0
    external_events_applied: int = 0
    pending_interrupt_core: int = -1
    pending_interrupt_vector: int = -1
    timing_model: str = "instruction_batched"

    @property
    def models_shared_clock_latency(self) -> bool:
        return self.timing_model == "strict_shared_clock"


EXTERNAL_INGRESS_RECORDING_SCHEMA = "megapad.external-ingress"
EXTERNAL_INGRESS_RECORDING_VERSION = 1

_EXTERNAL_EVENT_KIND_NAMES = {
    ExternalEventKind.UART_RX: "uart_rx",
    ExternalEventKind.NIC_RX: "nic_rx",
    ExternalEventKind.UART_GEOMETRY: "uart_geometry",
    ExternalEventKind.UART_GEOMETRY_ACCEPT: "uart_geometry_accept",
    ExternalEventKind.UART_GEOMETRY_DENY: "uart_geometry_deny",
    ExternalEventKind.NIC_RX_REJECTED: "nic_rx_rejected",
    ExternalEventKind.UART_GEOMETRY_ACCEPT_UNCONDITIONAL: (
        "uart_geometry_accept_unconditional"
    ),
    ExternalEventKind.UART_GEOMETRY_DENY_UNCONDITIONAL: (
        "uart_geometry_deny_unconditional"
    ),
}
_EXTERNAL_EVENT_KINDS_BY_NAME = {
    name: kind for kind, name in _EXTERNAL_EVENT_KIND_NAMES.items()
}
_EXTERNAL_EVENT_RELEASE_PHASE_NAMES = {
    ExternalEventReleasePhase.SCHEDULER: "scheduler",
    ExternalEventReleasePhase.BEFORE_BATCH: "before_batch",
    ExternalEventReleasePhase.AFTER_BATCH: "after_batch",
}
_EXTERNAL_EVENT_RELEASE_PHASES_BY_NAME = {
    name: phase
    for phase, name in _EXTERNAL_EVENT_RELEASE_PHASE_NAMES.items()
}


# ---------------------------------------------------------------------------
#  MicroCluster — matches RTL mp64_cluster.v
# ---------------------------------------------------------------------------

class MicroCluster:
    """Emulates an mp64_cluster: N micro-cores with shared resources.

    Shared resources:
      - 1 KiB scratchpad RAM (cluster-local, not on main bus)
      - Shared MUL/DIV unit (cooperatively arbitrated in native batches)
      - Shared CRC accumulator, mode, and transaction lock
      - Shared tile-engine ACC/TACC and SHA compatibility state
      - Hardware barrier register
      - BIST controller for scratchpad/multiplier

    Cluster enable/disable is controlled by the SysInfo CLUSTER_EN
    register.  When disabled, all micro-cores are held in reset.
    """

    _CALLER_PRIVATE_TILE_FIELDS = (
        "sb", "sr", "sc", "sw",
        "tmode", "tctrl",
        "tsrc0", "tsrc1", "tdst",
        "tstride_r", "tstride_c", "ttile_h", "ttile_w",
    )
    _SHARED_SHA_FIELDS = (
        "sha_mode", "sha_msglen_lo", "sha_msglen_hi",
    )
    _SHARED_TACC_METADATA_FIELDS = (
        "tacc_owner",
        "tacc_valid",
        "tacc_dirty",
        "tacc_format_ew",
        "tacc_format_signed",
        "tacc_busy",
        "tacc_force_pending",
        "tacc_epoch",
    )
    _CRC_MODES = frozenset((0, 1, 2, 4, 5, 6))
    _SHARED_ENGINE_FIELDS = frozenset(
        ("acc", "tacc")
        + _SHARED_TACC_METADATA_FIELDS
        + _SHARED_SHA_FIELDS
    )

    @staticmethod
    def _new_shared_engine_state(*, tacc_epoch: int = 0) -> dict:
        return {
            "acc": [0, 0, 0, 0],
            "tacc": bytearray(TACC_IMAGE_BYTES),
            "tacc_owner": TACC_OWNER_NONE,
            "tacc_valid": False,
            "tacc_dirty": False,
            "tacc_format_ew": 0,
            "tacc_format_signed": 0,
            "tacc_busy": False,
            "tacc_force_pending": False,
            "tacc_epoch": u64(tacc_epoch),
            "sha_mode": 0,
            "sha_msglen_lo": 0,
            "sha_msglen_hi": 0,
        }

    @staticmethod
    def _checked_u64(value, name: str) -> int:
        if isinstance(value, bool) or not isinstance(value, int):
            raise ValueError(f"cluster tile {name} must be an integer")
        if not 0 <= value < (1 << 64):
            raise ValueError(f"cluster tile {name} is outside uint64")
        return value

    @staticmethod
    def _checked_bool(value, name: str) -> bool:
        if not isinstance(value, bool):
            raise ValueError(f"cluster tile {name} must be bool")
        return value

    def _validate_shared_engine_state(self, state: dict) -> dict:
        """Validate and deep-copy one complete authoritative engine image."""
        if not isinstance(state, dict):
            try:
                state = dict(state)
            except (TypeError, ValueError) as exc:
                raise ValueError(
                    "cluster tile snapshot must be a mapping"
                ) from exc
        if set(state) != self._SHARED_ENGINE_FIELDS:
            missing = sorted(self._SHARED_ENGINE_FIELDS - set(state))
            extra = sorted(set(state) - self._SHARED_ENGINE_FIELDS)
            raise ValueError(
                "cluster tile snapshot schema mismatch: "
                f"missing={missing}, extra={extra}"
            )

        try:
            acc_values = list(state["acc"])
        except TypeError as exc:
            raise ValueError("cluster tile acc must be an iterable") from exc
        if len(acc_values) != 4:
            raise ValueError("cluster tile acc must contain four uint64 words")
        acc = [
            self._checked_u64(value, f"acc[{index}]")
            for index, value in enumerate(acc_values)
        ]

        tacc_value = state["tacc"]
        if not isinstance(tacc_value, (bytes, bytearray, memoryview)):
            raise ValueError("cluster tile tacc must be byte-addressable")
        try:
            tacc = bytearray(tacc_value)
        except (TypeError, ValueError) as exc:
            raise ValueError("cluster tile tacc must be byte-addressable") from exc
        if len(tacc) != TACC_IMAGE_BYTES:
            raise ValueError(
                f"cluster tile tacc must be {TACC_IMAGE_BYTES} bytes"
            )

        owner = self._checked_u64(state["tacc_owner"], "tacc_owner")
        if owner != TACC_OWNER_NONE and not (
            self.id_base <= owner < self.id_base + self.n
        ):
            raise ValueError(
                "cluster tile tacc_owner is not an absolute caller ID "
                f"for cluster {self.cluster_id}"
            )
        valid = self._checked_bool(state["tacc_valid"], "tacc_valid")
        dirty = self._checked_bool(state["tacc_dirty"], "tacc_dirty")
        busy = self._checked_bool(state["tacc_busy"], "tacc_busy")
        force_pending = self._checked_bool(
            state["tacc_force_pending"],
            "tacc_force_pending",
        )
        format_ew = self._checked_u64(
            state["tacc_format_ew"],
            "tacc_format_ew",
        )
        format_signed = self._checked_u64(
            state["tacc_format_signed"],
            "tacc_format_signed",
        )
        if format_ew > 15 or format_signed > 1:
            raise ValueError("cluster tile TACC format metadata is out of range")
        if force_pending and not busy:
            raise ValueError("cluster tile FORCE_PENDING requires BUSY")
        if dirty and not valid:
            raise ValueError("cluster tile DIRTY requires VALID")
        if valid:
            if owner == TACC_OWNER_NONE:
                raise ValueError("cluster tile VALID requires an owner")
            if format_ew not in TACC_LEGAL_EW:
                raise ValueError("cluster tile VALID uses an illegal format")
            if tile_formats.decode(format_ew).is_float and format_signed:
                raise ValueError(
                    "cluster tile floating TACC format cannot be signed"
                )
            active_bytes = _PyMegapad64Micro._tacc_active_bytes(format_ew)
            if any(tacc[active_bytes:]):
                raise ValueError(
                    "cluster tile inactive TACC image bytes must be zero"
                )
        else:
            if dirty or format_ew or format_signed:
                raise ValueError(
                    "cluster tile invalid TACC must clear dirty and format"
                )
            if any(tacc):
                raise ValueError(
                    "cluster tile invalid TACC image must be zero"
                )
        if owner == TACC_OWNER_NONE and valid:
            raise ValueError(
                "cluster tile unowned TACC cannot be valid"
            )

        normalized = {
            name: self._checked_u64(state[name], name)
            for name in self._SHARED_SHA_FIELDS
        }
        normalized.update({
            "acc": acc,
            "tacc": tacc,
            "tacc_owner": owner,
            "tacc_valid": valid,
            "tacc_dirty": dirty,
            "tacc_format_ew": format_ew,
            "tacc_format_signed": format_signed,
            "tacc_busy": busy,
            "tacc_force_pending": force_pending,
            "tacc_epoch": self._checked_u64(
                state["tacc_epoch"],
                "tacc_epoch",
            ),
        })
        return normalized

    def __init__(self, cluster_id: int, id_base: int,
                 n: int = MICRO_PER_CLUSTER,
                 shared_mem: bytearray = None,
                 mem_size: int = 1 << 20,
                 num_all_cores: int = NUM_ALL_CORES,
                 native_system=None,
                 native_micro_offset: int = 0):
        self.cluster_id = cluster_id
        self.id_base = id_base
        self.n = n
        self._native_system = native_system
        self._native_cluster_index = (
            cluster_id if native_system is not None else None
        )
        self.enabled = False   # matches RTL default: clusters off at reset

        # Scratchpad — 1 KiB, cluster-local
        self.scratchpad = bytearray(CLUSTER_SPAD_BYTES)
        self._crc_acc = 0xFFFF_FFFF
        self._crc_mode = 0
        self._crc_locked = False
        self._crc_owner: Optional[int] = None
        self._crc_state_lock = threading.Lock()
        self._sha_locked = False
        self._sha_owner: Optional[int] = None
        self._tile_state = self._new_shared_engine_state()
        self._tacc_caller_epochs = [0] * n
        if self._native_cluster_index is not None:
            self._tacc_caller_epochs = [
                int(value)
                for value in self._native_system
                ._cluster_tacc_caller_epochs_snapshot(
                    self._native_cluster_index
                )
            ]
        self._active_tacc_caller: Optional[int] = None
        self._active_tacc_engine_epoch: Optional[int] = None
        self._active_tacc_caller_epoch: Optional[int] = None
        self._engine_reset_generation = 0

        # Barrier register
        self.barrier_arrive = 0   # N-bit mask
        self.barrier_done = False
        self._barrier_all = (1 << n) - 1  # all-arrived mask

        # BIST state
        self.bist_status = 0      # 0=idle, 1=running, 2=pass, 3=fail
        self.bist_fail_addr = 0
        self.bist_fail_data = 0

        # Cluster-level MPU (shared across all micro-cores in cluster)
        self._cl_priv_level = 0  # 0 = supervisor, 1 = user
        self._cl_mpu_base = 0    # inclusive lower bound
        self._cl_mpu_limit = 0   # exclusive upper bound
        self.cl_ivt_base = 0     # shared IVT base address

        # Cluster-shared CRC state. MODE, INIT, or SEED acquires the
        # transaction lock; FIN and FINRAW publish the accumulator and release
        # it. The owner is a local core index, matching the RTL arbiter.
        self.reset_shared_resources()

        # Create micro-cores
        self.cores: list[Megapad64Micro | _PyMegapad64Micro] = []
        for i in range(n):
            core_id = id_base + i
            if native_system is None:
                mc = _PyMegapad64Micro(
                    mem_size=mem_size,
                    core_id=core_id,
                    num_cores=num_all_cores,
                )
            else:
                mc = Megapad64Micro._from_system_state(
                    native_system,
                    native_micro_offset + i,
                    num_cores=num_all_cores,
                )
            mc._cluster = self
            if shared_mem is not None and native_system is None:
                mc.mem = shared_mem
            mc.halted = True
            mc.idle = False
            self.cores.append(mc)

    # -- Shared CRC engine --

    def _native_crc_snapshot(self) -> Optional[dict]:
        if self._native_cluster_index is None:
            return None
        return self._native_system._cluster_crc_snapshot(
            self._native_cluster_index
        )

    def _native_crc_update(self, **changes) -> bool:
        if self._native_cluster_index is None:
            return False
        self._native_system._cluster_crc_update(
            self._native_cluster_index,
            changes,
        )
        return True

    def crc_snapshot(self) -> dict:
        """Return one coherent accumulator/mode/ownership observation."""
        state = self._native_crc_snapshot()
        if state is not None:
            return dict(state)
        with self._crc_state_lock:
            return {
                "acc": self._crc_acc,
                "mode": self._crc_mode,
                "locked": self._crc_locked,
                "owner": self._crc_owner,
            }

    def crc_publish(self, global_core_id: int, *, acc: int, mode: int,
                    release: bool = False) -> None:
        """Atomically publish one granted CRC operation and optional release."""
        local = int(global_core_id) - self.id_base
        if not 0 <= local < self.n:
            raise ValueError("cluster CRC publisher is out of range")
        mode = int(mode)
        if mode not in self._CRC_MODES:
            raise ValueError("cluster CRC mode is invalid")
        acc = int(acc) & ((1 << 64) - 1)
        release = bool(release)
        if self._native_cluster_index is not None:
            self._native_system._cluster_crc_publish(
                self._native_cluster_index,
                local,
                acc,
                mode,
                release,
            )
            return
        with self._crc_state_lock:
            if self._crc_locked and self._crc_owner != local:
                raise RuntimeError("nonowner cannot publish cluster CRC state")
            self._crc_acc = acc
            self._crc_mode = mode
            if release and self._crc_owner == local:
                self._crc_locked = False
                self._crc_owner = None

    @property
    def crc_acc(self) -> int:
        return int(self.crc_snapshot()["acc"])

    @crc_acc.setter
    def crc_acc(self, value: int):
        value = int(value) & ((1 << 64) - 1)
        if not self._native_crc_update(acc=value):
            with self._crc_state_lock:
                self._crc_acc = value

    @property
    def crc_mode(self) -> int:
        return int(self.crc_snapshot()["mode"])

    @crc_mode.setter
    def crc_mode(self, value: int):
        value = int(value)
        value = value if value in self._CRC_MODES else 0
        if not self._native_crc_update(mode=value):
            with self._crc_state_lock:
                self._crc_mode = value

    @property
    def crc_locked(self) -> bool:
        return bool(self.crc_snapshot()["locked"])

    @crc_locked.setter
    def crc_locked(self, value: bool):
        value = bool(value)
        if value:
            if not self.crc_locked:
                raise ValueError(
                    "claim the CRC transaction with crc_try_acquire()"
                )
            return
        if not self._native_crc_update(locked=False, owner=None):
            with self._crc_state_lock:
                self._crc_locked = False
                self._crc_owner = None

    @property
    def crc_owner(self) -> Optional[int]:
        owner = self.crc_snapshot()["owner"]
        return None if owner is None else int(owner)

    @crc_owner.setter
    def crc_owner(self, value: Optional[int]):
        owner = None if value is None else int(value)
        if owner is not None and not 0 <= owner < self.n:
            raise ValueError("cluster CRC owner is out of range")
        changes = {
            "locked": owner is not None,
            "owner": owner,
        }
        if not self._native_crc_update(**changes):
            with self._crc_state_lock:
                self._crc_locked = owner is not None
                self._crc_owner = owner

    def reset_crc(self):
        """Reset shared CRC state and release any stranded transaction."""
        if self._native_cluster_index is not None:
            self._native_system._cluster_crc_update(
                self._native_cluster_index,
                {
                    "acc": 0xFFFF_FFFF,
                    "mode": 0,
                    "locked": False,
                    "owner": None,
                },
            )
            return
        with self._crc_state_lock:
            self._crc_acc = 0xFFFF_FFFF
            self._crc_mode = 0
            self._crc_locked = False
            self._crc_owner = None

    def reset_shared_resources(self):
        """Reset cluster engines, transaction locks, and grant cursors."""
        next_tacc_epoch = u64(
            int(self._shared_engine_snapshot()["tacc_epoch"]) + 1
        )
        if self._native_cluster_index is not None:
            self._native_system.reset_cluster_state(
                self._native_cluster_index
            )
            self._tacc_caller_epochs = [
                int(value)
                for value in self._native_system
                ._cluster_tacc_caller_epochs_snapshot(
                    self._native_cluster_index
                )
            ]
        else:
            self.reset_crc()
            self._tacc_caller_epochs = [
                u64(value + 1)
                for value in self._tacc_caller_epochs
            ]
        self._sha_locked = False
        self._sha_owner = None
        self._tile_state = self._new_shared_engine_state(
            tacc_epoch=next_tacc_epoch
        )
        self._active_tacc_caller = None
        self._active_tacc_engine_epoch = None
        self._active_tacc_caller_epoch = None
        self._engine_reset_generation = u64(
            self._engine_reset_generation + 1
        )

    def crc_try_acquire(self, global_core_id: int) -> bool:
        """Acquire the CRC transaction for a core, or report contention."""
        local = global_core_id - self.id_base
        if not 0 <= local < self.n:
            return False
        if self._native_cluster_index is not None:
            return bool(
                self._native_system._cluster_crc_try_acquire(
                    self._native_cluster_index,
                    local,
                )
            )
        with self._crc_state_lock:
            if not self._crc_locked:
                self._crc_locked = True
                self._crc_owner = local
            return self._crc_owner == local

    def crc_is_owner(self, global_core_id: int) -> bool:
        local = global_core_id - self.id_base
        if self._native_cluster_index is not None:
            return bool(
                self._native_system._cluster_crc_is_owner(
                    self._native_cluster_index,
                    local,
                )
            )
        with self._crc_state_lock:
            return self._crc_locked and self._crc_owner == local

    def crc_release(self, global_core_id: int):
        """Release the CRC lock when the calling core owns it."""
        if self._native_cluster_index is not None:
            local = global_core_id - self.id_base
            self._native_system._cluster_crc_release(
                self._native_cluster_index,
                local,
            )
            return
        local = global_core_id - self.id_base
        with self._crc_state_lock:
            if self._crc_locked and self._crc_owner == local:
                self._crc_locked = False
                self._crc_owner = None

    # -- Shared SHA transaction ownership --

    def _native_sha_snapshot(self) -> Optional[dict]:
        if self._native_cluster_index is None:
            return None
        return self._native_system._cluster_sha_snapshot(
            self._native_cluster_index
        )

    @property
    def sha_locked(self) -> bool:
        state = self._native_sha_snapshot()
        return self._sha_locked if state is None else bool(state["locked"])

    @property
    def sha_owner(self) -> Optional[int]:
        state = self._native_sha_snapshot()
        if state is None:
            return self._sha_owner
        owner = state["owner"]
        return None if owner is None else int(owner)

    def sha_try_acquire(self, global_core_id: int) -> bool:
        """Acquire SHA INIT-to-RELEASE ownership for one local core."""
        local = global_core_id - self.id_base
        if not 0 <= local < self.n:
            return False
        if self._native_cluster_index is not None:
            return bool(
                self._native_system._cluster_sha_try_acquire(
                    self._native_cluster_index,
                    local,
                )
            )
        if not self._sha_locked:
            self._sha_locked = True
            self._sha_owner = local
        return self._sha_owner == local

    def sha_is_owner(self, global_core_id: int) -> bool:
        local = global_core_id - self.id_base
        if self._native_cluster_index is not None:
            return bool(
                self._native_system._cluster_sha_is_owner(
                    self._native_cluster_index,
                    local,
                )
            )
        return self._sha_locked and self._sha_owner == local

    def sha_release(self, global_core_id: int):
        """Release SHA ownership only when called by the current owner."""
        local = global_core_id - self.id_base
        if self._native_cluster_index is not None:
            self._native_system._cluster_sha_release(
                self._native_cluster_index,
                local,
            )
            return
        if self.sha_is_owner(global_core_id):
            self._sha_locked = False
            self._sha_owner = None

    @property
    def cl_priv_level(self) -> int:
        return self._cl_priv_level

    @cl_priv_level.setter
    def cl_priv_level(self, val: int) -> None:
        self.set_priv_level(val)

    @property
    def cl_mpu_base(self) -> int:
        return self._cl_mpu_base

    @cl_mpu_base.setter
    def cl_mpu_base(self, val: int) -> None:
        self.set_mpu_base(val)

    @property
    def cl_mpu_limit(self) -> int:
        return self._cl_mpu_limit

    @cl_mpu_limit.setter
    def cl_mpu_limit(self, val: int) -> None:
        self.set_mpu_limit(val)

    def set_priv_level(self, val: int) -> None:
        """Set cluster privilege level (0=S, 1=U) and sync every microcore."""
        level = int(val) & 1
        self._cl_priv_level = level
        for mc in getattr(self, "cores", ()):
            mc.priv_level = level

    def set_mpu_base(self, val: int) -> None:
        """Set cluster MPU lower bound and sync every microcore."""
        masked = int(val) & ((1 << 64) - 1)
        self._cl_mpu_base = masked
        for mc in getattr(self, "cores", ()):
            mc.mpu_base = masked

    def set_mpu_limit(self, val: int) -> None:
        """Set cluster MPU upper bound and sync every microcore."""
        masked = int(val) & ((1 << 64) - 1)
        self._cl_mpu_limit = masked
        for mc in getattr(self, "cores", ()):
            mc.mpu_limit = masked

    def set_ivt_base(self, val: int) -> None:
        """Set the cluster's single shared IVT base and sync every microcore."""
        masked = val & ((1 << 64) - 1)
        self.cl_ivt_base = masked
        for mc in getattr(self, "cores", ()):
            mc.ivt_base = masked

    # -- Barrier --

    def barrier_arrive_core(self, global_core_id: int):
        """A micro-core signals barrier arrival."""
        local = global_core_id - self.id_base
        if 0 <= local < self.n:
            if self.barrier_done:
                self.barrier_done = False
            self.barrier_arrive |= (1 << local)
            if self.barrier_arrive == self._barrier_all:
                self.barrier_done = True
                self.barrier_arrive = 0  # auto-clear

    def barrier_reset(self):
        self.barrier_arrive = 0
        self.barrier_done = False

    # -- BIST --

    def bist_csr_read(self, addr: int) -> int:
        if addr == CSR_BIST_STATUS:
            return self.bist_status
        if addr == CSR_BIST_FAIL_ADDR:
            return self.bist_fail_addr
        if addr == CSR_BIST_FAIL_DATA:
            return self.bist_fail_data
        if addr == CSR_CL_PRIV:
            return self.cl_priv_level
        if addr == CSR_CL_MPU_BASE:
            return self.cl_mpu_base
        if addr == CSR_CL_MPU_LIMIT:
            return self.cl_mpu_limit
        if addr == CSR_CL_IVTBASE:
            return self.cl_ivt_base
        return 0

    def bist_csr_write(self, addr: int, val: int):
        if addr == CSR_BIST_CMD:
            if val == 0:
                return
            self.bist_status = 1  # running
            self.bist_fail_addr = 0
            self.bist_fail_data = 0
            # March C- on scratchpad
            ok = self._bist_spad()
            self.bist_status = 2 if ok else 3
            return
        # Cluster CSRs — writable unconditionally (user mode stripped)
        if addr == CSR_CL_PRIV:
            self.cl_priv_level = val & 1
        elif addr == CSR_CL_MPU_BASE:
            self.cl_mpu_base = val & ((1 << 64) - 1)
        elif addr == CSR_CL_MPU_LIMIT:
            self.cl_mpu_limit = val & ((1 << 64) - 1)
        elif addr == CSR_CL_IVTBASE:
            self.set_ivt_base(val)

    def _bist_spad(self) -> bool:
        """March C- test on scratchpad memory."""
        sz = CLUSTER_SPAD_BYTES
        saved = self.spad_snapshot()
        ok = True
        # Phase 0: write all 0x00
        for i in range(sz):
            self.spad_write8(i, 0x00)
        # Phase 1: read 0x00, write 0xFF ascending
        for i in range(sz):
            observed = self.spad_read8(i)
            if observed != 0x00:
                self.bist_fail_addr = i
                self.bist_fail_data = observed
                ok = False
                break
            self.spad_write8(i, 0xFF)
        if ok:
            # Phase 2: read 0xFF, write 0x00 descending
            for i in range(sz - 1, -1, -1):
                observed = self.spad_read8(i)
                if observed != 0xFF:
                    self.bist_fail_addr = i
                    self.bist_fail_data = (0xFF << 8) | observed
                    ok = False
                    break
                self.spad_write8(i, 0x00)
        # Restore
        self.spad_restore(saved)
        return ok

    # -- Scratchpad access helpers --

    def spad_read8(self, offset: int) -> int:
        if self._native_cluster_index is not None:
            return int(
                self._native_system._cluster_spad_read8(
                    self._native_cluster_index,
                    int(offset) % CLUSTER_SPAD_BYTES,
                )
            )
        offset = offset % CLUSTER_SPAD_BYTES
        return self.scratchpad[offset]

    def spad_write8(self, offset: int, val: int):
        if self._native_cluster_index is not None:
            self._native_system._cluster_spad_write8(
                self._native_cluster_index,
                int(offset) % CLUSTER_SPAD_BYTES,
                int(val) & 0xFF,
            )
            return
        offset = offset % CLUSTER_SPAD_BYTES
        self.scratchpad[offset] = val & 0xFF

    def spad_snapshot(self) -> bytes:
        if self._native_cluster_index is not None:
            return bytes(
                self._native_system._cluster_spad_snapshot(
                    self._native_cluster_index
                )
            )
        return bytes(self.scratchpad)

    def spad_restore(self, image: bytes):
        if len(image) != CLUSTER_SPAD_BYTES:
            raise ValueError(
                "cluster scratchpad image must be exactly 1024 bytes"
            )
        if self._native_cluster_index is not None:
            self._native_system._cluster_spad_restore(
                self._native_cluster_index,
                bytes(image),
            )
            return
        self.scratchpad[:] = image

    # -- Shared tile-engine ACC/TACC and SHA compatibility bank --

    def _shared_engine_snapshot(self) -> dict:
        if self._native_cluster_index is not None:
            state = dict(
                self._native_system._cluster_tile_snapshot(
                    self._native_cluster_index
                )
            )
            return self._validate_shared_engine_state(state)
        return self._validate_shared_engine_state(self._tile_state)

    def _caller_tacc_epoch(self, core_id: int) -> int:
        local = core_id - self.id_base
        if not 0 <= local < self.n:
            raise ValueError(
                f"core {core_id} is not a caller of cluster {self.cluster_id}"
            )
        if self._native_cluster_index is not None:
            self._tacc_caller_epochs = [
                int(value)
                for value in self._native_system
                ._cluster_tacc_caller_epochs_snapshot(
                    self._native_cluster_index
                )
            ]
        return self._tacc_caller_epochs[local]

    def _commit_shared_engine_state(self, state: dict) -> dict:
        """Validate once, then atomically replace the authoritative image."""
        state = self._validate_shared_engine_state(state)
        if self._native_cluster_index is not None:
            native_state = dict(state)
            native_state["tacc"] = bytes(state["tacc"])
            self._native_system._cluster_tile_update(
                self._native_cluster_index,
                native_state,
            )
        self._tile_state = self._validate_shared_engine_state(state)
        return self._validate_shared_engine_state(state)

    def load_shared_engine_state(self, cpu) -> None:
        """Stage only physical engine state into one granted microcore.

        Caller-private tile configuration already lives on ``cpu`` and must
        survive this compatibility boundary unchanged.
        """
        state = self._shared_engine_snapshot()
        for name in self._SHARED_SHA_FIELDS:
            setattr(cpu, name, int(state[name]))
        cpu.acc = list(state["acc"])
        # Python oracle CPUs own a mutable bytearray, while the native wrapper
        # exposes a deep immutable bytes snapshot plus a whole-image setter.
        # Replace the complete image in either case; never mutate a temporary
        # native getter result in place.
        current_tacc = cpu.tacc
        cpu.tacc = (
            bytearray(state["tacc"])
            if isinstance(current_tacc, bytearray)
            else bytes(state["tacc"])
        )
        for name in self._SHARED_TACC_METADATA_FIELDS:
            setattr(cpu, name, state[name])
        cpu._shared_engine_tacc_epoch = state["tacc_epoch"]
        cpu._shared_engine_caller_epoch = self._caller_tacc_epoch(
            cpu.core_id
        )
        cpu._shared_engine_reset_generation = self._engine_reset_generation

    def store_shared_engine_state(self, cpu) -> bool:
        """Commit a validated stage only while its cancellation token is live."""
        state = {
            name: int(getattr(cpu, name))
            for name in self._SHARED_SHA_FIELDS
        }
        state["acc"] = [int(value) for value in cpu.acc]
        state["tacc"] = bytearray(cpu.tacc)
        for name in self._SHARED_TACC_METADATA_FIELDS:
            state[name] = getattr(cpu, name)
        state = self._validate_shared_engine_state(state)

        current = self._shared_engine_snapshot()
        caller_epoch = self._caller_tacc_epoch(cpu.core_id)
        expected_engine_epoch = getattr(
            cpu,
            "_shared_engine_tacc_epoch",
            current["tacc_epoch"],
        )
        expected_caller_epoch = getattr(
            cpu,
            "_shared_engine_caller_epoch",
            caller_epoch,
        )
        expected_reset_generation = getattr(
            cpu,
            "_shared_engine_reset_generation",
            self._engine_reset_generation,
        )
        if (
            current["tacc_epoch"] != expected_engine_epoch
            or caller_epoch != expected_caller_epoch
            or self._engine_reset_generation != expected_reset_generation
        ):
            self.load_shared_engine_state(cpu)
            return False
        if state["tacc_epoch"] not in (
            expected_engine_epoch,
            u64(expected_engine_epoch + 1),
        ):
            raise ValueError(
                "cluster tile commit may advance TACC epoch by at most one"
            )

        committed = self._commit_shared_engine_state(state)
        cpu._shared_engine_tacc_epoch = committed["tacc_epoch"]
        cpu._shared_engine_caller_epoch = caller_epoch
        cpu._shared_engine_reset_generation = self._engine_reset_generation
        return True

    def begin_shared_tacc_operation(self, cpu) -> bool:
        """Publish BUSY and bind the operation to engine and caller epochs."""
        if self._active_tacc_caller is not None:
            # The physical engine admits one TACC request at a time.  Control
            # writes use their separate sideband and therefore do not pass
            # through this gate.
            self.load_shared_engine_state(cpu)
            return False
        if not self.store_shared_engine_state(cpu):
            return False
        self._active_tacc_caller = cpu.core_id
        self._active_tacc_engine_epoch = cpu.tacc_epoch
        self._active_tacc_caller_epoch = self._caller_tacc_epoch(cpu.core_id)
        return True

    def prepare_shared_tacc_completion(self, cpu) -> bool:
        """Merge an accepted control-sideband request before completion."""
        expected = (
            cpu.core_id,
            getattr(cpu, "_shared_engine_tacc_epoch", None),
            getattr(cpu, "_shared_engine_caller_epoch", None),
        )
        active = (
            self._active_tacc_caller,
            self._active_tacc_engine_epoch,
            self._active_tacc_caller_epoch,
        )
        current = self._shared_engine_snapshot()
        if (
            expected != active
            or current["tacc_epoch"] != expected[1]
            or self._caller_tacc_epoch(cpu.core_id) != expected[2]
        ):
            self.load_shared_engine_state(cpu)
            return False
        cpu.tacc_force_pending = current["tacc_force_pending"]
        return True

    def complete_shared_tacc_operation(self, cpu) -> bool:
        """Publish one normal-or-trap terminal state and release BUSY."""
        try:
            return self.store_shared_engine_state(cpu)
        finally:
            if self._active_tacc_caller == cpu.core_id:
                self._active_tacc_caller = None
                self._active_tacc_engine_epoch = None
                self._active_tacc_caller_epoch = None

    def cancel_tacc_caller(self, core_id: int) -> None:
        """Cancel one caller without discarding its cluster's shared bank."""
        local = core_id - self.id_base
        if not 0 <= local < self.n:
            raise ValueError(
                f"core {core_id} is not a caller of cluster {self.cluster_id}"
            )
        if self._native_cluster_index is not None:
            self._tacc_caller_epochs[local] = int(
                self._native_system._cluster_tacc_cancel_caller(
                    self._native_cluster_index,
                    local,
                )
            )
        else:
            self._tacc_caller_epochs[local] = u64(
                self._tacc_caller_epochs[local] + 1
            )
        if self._active_tacc_caller != core_id:
            return

        state = self._shared_engine_snapshot()
        if state["tacc_force_pending"]:
            replacement = self._new_shared_engine_state(
                tacc_epoch=u64(state["tacc_epoch"] + 1)
            )
            replacement["acc"] = list(state["acc"])
            for name in self._SHARED_SHA_FIELDS:
                replacement[name] = state[name]
            self._commit_shared_engine_state(replacement)
        else:
            state["tacc_busy"] = False
            self._commit_shared_engine_state(state)
        self._active_tacc_caller = None
        self._active_tacc_engine_epoch = None
        self._active_tacc_caller_epoch = None

    # -- Enable / disable --

    def set_enabled(self, en: bool):
        """Enable or disable the cluster (matching RTL cluster_en gating)."""
        if en and not self.enabled:
            self.reset_shared_resources()
            # Coming out of reset starts every micro-core at its reset vector.
            for mc in self.cores:
                mc._reset_state()
                mc.halted = False
                mc.idle = False
            # Reset cluster MPU and shared IVT base to supervisor / open
            self.cl_priv_level = 0
            self.cl_mpu_base = 0
            self.cl_mpu_limit = 0
            self.set_ivt_base(0)
            self.barrier_reset()
        self.enabled = en
        if not en:
            self.reset_shared_resources()
            # Entering reset — halt all micro-cores
            for mc in self.cores:
                mc.halted = True
                mc.idle = False


class MegapadSystem:
    """
    Complete Megapad-64 system: N CPU cores + shared RAM + peripherals.

    All cores share a single memory array. MMIO-range addresses are
    routed to the device bus. Multicore features include round-robin
    stepping, per-core IRQ delivery, mailbox IPI, and spinlocks.
    """

    _COMPLETE_SNAPSHOT_UNSUPPORTED_REASON = (
        "complete machine snapshots are unavailable for the native system "
        "timeline; MP64SNAP v1 omits the shared clock, main bus, suspended "
        "execution, external-event journal, interrupts, and authoritative "
        "native device state"
    )

    def __init__(self, ram_size: int = 1 << 20,
                 storage_image: Optional[str] = None,
                 settings_image: Optional[str] = None,
                 system_image: Optional[str] = None,
                 user_image: Optional[str] = None,
                 nic_port: Optional[int] = None,
                 nic_peer_port: Optional[int] = None,
                 nic_backend: 'Optional[NICBackend]' = None,
                 num_cores: int = 1,
                 num_clusters: int = 0,
                 hbw_size: int = HBW_SIZE,
                 ext_mem_size: int = 0,
                 vram_size: int = VRAM_DEFAULT_SIZE,
                 realtime_clock: bool = False,
                 rtc_epoch_ms: Optional[int] = None,
                 terminal_cols: int = 80,
                 terminal_rows: int = 24,
                 worker_count: Optional[int] = None,
                 chiplet_ports: int = 1):
        self.ram_size = ram_size          # Bank 0 (system RAM)
        self.num_full_cores = num_cores   # full (major) cores
        self.num_clusters = num_clusters
        self.hbw_size = hbw_size          # Banks 1–3 (HBW math RAM)
        self.hbw_base = HBW_BASE if hbw_size > 0 else 0
        self.hbw_end = (self.hbw_base + hbw_size) if hbw_size > 0 else 0
        self.ext_mem_size = ext_mem_size  # External memory (HyperRAM/SDRAM)
        self.vram_size = vram_size        # Dedicated VRAM

        # Total core count matches RTL NUM_ALL_CORES
        self.num_micro_cores = num_clusters * MICRO_PER_CLUSTER
        self.num_cores = num_cores + self.num_micro_cores
        worker_count = _resolve_worker_count(
            worker_count,
            self.num_cores,
        )
        self._scheduler_lock = threading.RLock()

        # Shared memory — all cores reference the same bytearray
        self._shared_mem = bytearray(ram_size)

        # HBW math RAM (contiguous; banks 1–3)
        self._hbw_mem = bytearray(hbw_size) if hbw_size > 0 else bytearray()

        # External memory (HyperRAM / SDRAM)
        self._ext_mem = bytearray(ext_mem_size) if ext_mem_size > 0 else bytearray()
        self.ext_mem_base = EXT_MEM_BASE if ext_mem_size > 0 else 0
        self.ext_mem_end = (EXT_MEM_BASE + ext_mem_size) if ext_mem_size > 0 else 0

        # Dedicated VRAM (separate from HBW and system RAM)
        self._vram_mem = bytearray(vram_size) if vram_size > 0 else bytearray()
        self.vram_base = VRAM_BASE if vram_size > 0 else 0
        self.vram_end = (VRAM_BASE + vram_size) if vram_size > 0 else 0

        # Native owner for every execution core and the single shared mapping
        # set. Attach each exporter exactly once before borrowing the first
        # core, which seals mappings against divergent per-core replacement.
        self._native_system = NativeSystemState(
            num_cores,
            self.num_cores,
            num_cores + num_clusters + 3,
            worker_count,
            chiplet_ports,
        )
        # Chiplet ports are mailbox participants whose IDs follow the cores'.
        self.num_chiplet_ports = self._native_system.chiplet_port_count
        self.first_chiplet_port_id = (
            self._native_system.first_chiplet_port_id
        )
        self._native_system.attach_mem(self._shared_mem, ram_size)
        if hbw_size > 0:
            self._native_system.attach_hbw_mem(
                self._hbw_mem, HBW_BASE, hbw_size
            )
        if ext_mem_size > 0:
            self._native_system.attach_ext_mem(
                self._ext_mem, EXT_MEM_BASE, ext_mem_size
            )
        if vram_size > 0:
            self._native_system.attach_vram(
                self._vram_mem, VRAM_BASE, vram_size
            )

        # Create Python API wrappers around the natively owned full cores.
        self.cores: list[Megapad64] = []
        for i in range(num_cores):
            cpu = Megapad64._from_system_state(
                self._native_system,
                i,
                num_cores=self.num_cores,
            )
            self.cores.append(cpu)

        # Create micro-core clusters
        self.clusters: list[MicroCluster] = []
        for c in range(num_clusters):
            id_base = num_cores + c * MICRO_PER_CLUSTER
            cluster = MicroCluster(
                cluster_id=c, id_base=id_base,
                n=MICRO_PER_CLUSTER,
                shared_mem=self._shared_mem,
                mem_size=ram_size,
                num_all_cores=self.num_cores,
                native_system=self._native_system,
                native_micro_offset=c * MICRO_PER_CLUSTER,
            )
            self.clusters.append(cluster)
            # Add all micro-cores to the flat core list
            for mc in cluster.cores:
                self.cores.append(mc)

        # Convenience alias: self.cpu always refers to core 0
        self.cpu = self.cores[0]

        # Python micro-cores observe the same SystemState-owned IPI lines as
        # native full cores.  Their property delegates through these hooks.
        for cpu in self.cores[num_cores:]:
            cpu._irq_ipi_getter = self._native_system.ipi_line
            cpu._irq_ipi_setter = self._native_system.set_ipi_line

        # --- Device bus ---
        self.bus = DeviceBus()

        self.uart = UART()
        self._rich_terminal_host = MegapadRichTerminalHost(self)
        # Timer is now handled natively by C++ accelerator — use proxy
        self.timer = CppTimerProxy(self.cores[0]._cs)
        # One controller for each storage unit, in unit order.  A unit given
        # no image holds no medium.  The machine reads and never writes a
        # write-protected unit's medium, and that image must exist.
        self._storage_units: tuple[Storage, ...] = tuple(
            Storage(
                image,
                base=unit.mmio_offset,
                write_protected=unit.write_protected,
            )
            for unit, image in zip(
                STORAGE_UNIT_TABLE,
                (storage_image, settings_image, system_image, user_image),
                strict=True,
            )
        )
        (
            self.storage,
            self.settings_storage,
            self.system_storage,
            self.user_storage,
        ) = self._storage_units
        for controller in self._storage_controllers():
            controller._cycle_mutation_guard = (
                self._native_system._require_storage_mutation_allowed
            )
            controller._stall_release_guard = (
                self._native_system._require_storage_stall_release_allowed
            )
        # The controller holding the shared disk port's grant (strict cycle),
        # and the beat the port offers for it: that controller and the token
        # it gave the beat.  Each controller numbers its own beats, so the
        # port numbers the beats it offers, in the order it grants them.
        self._storage_dma_owner: Optional[Storage] = None
        self._storage_dma_offered: Optional[tuple[Storage, int]] = None
        self._storage_dma_port_token: int = 0
        self.audio = AudioOutput()
        # The native PCM input: every core reaches its window without a
        # Python callback, and capture readers feed it from their own
        # threads (docs/audio-input.md).
        self.audio_input = self._native_system.audio_input
        self.nic = NetworkDevice(
            passthrough_port=nic_port,
            passthrough_peer_port=nic_peer_port,
            backend=nic_backend,
            autostart=False,
        )
        self.sysinfo = SystemInfo(
            bank0_size=ram_size,
            num_cores=self.num_cores,
            num_full_cores=self.num_full_cores,
            hbw_base=self.hbw_base,
            hbw_size=hbw_size,
            int_mem_total=ram_size + hbw_size,
            has_storage=storage_image is not None,
            has_nic=True,
            ext_mem_base=self.ext_mem_base,
            ext_mem_size=ext_mem_size,
            vram_base=self.vram_base,
            vram_size=vram_size,
            crypto_caps=(
                CRYPTO_CAP_CRC_REFLECT_RAW
                | CRYPTO_CAP_SHA3_STREAM
                | CRYPTO_CAP_KECCAK_F1600
                | CRYPTO_CAP_WOTS_CHAIN
            ),
            num_bus_ports=(
                self.num_full_cores + self.num_clusters + 3
            ),
            chiplet_ports=self._native_system.chiplet_port_count_word,
        )
        # The native system owns the mailbox and the spinlocks; these put
        # their windows on the Python bus and give the host its views.
        self.mailbox = MailboxDevice(
            self._native_system,
            num_cores=self.num_cores,
            num_ports=self.num_chiplet_ports,
        )
        self.spinlock = SpinlockDevice(
            self._native_system, num_cores=self.num_cores)
        self.ntt = NTTDevice()
        self.kem = KemDevice()
        # FB is now handled natively by C++ accelerator — use proxy
        self.fb = CppFramebufferProxy(self.cores[0]._cs)
        # RTC MMIO is native on every full core through one shared device.
        # The proxy preserves the Python-facing API and micro-core fallback.
        self.rtc = CppRTCProxy(
            self.cores[0]._cs,
            realtime=realtime_clock,
            initial_epoch_ms=rtc_epoch_ms,
        )

        # UART geometry is part of deterministic machine state. Interactive
        # frontends may explicitly publish a different size after startup.
        self.uart_geom = CppUartGeomProxy(
            self.cores[0]._cs,
            initial_cols=terminal_cols,
            initial_rows=terminal_rows,
        )

        # AES, SHA3, NIC, TRNG, UART, FB, Timer, and RTC are handled by native
        # SystemState singletons. NIC MMIO
        # (0x0400) does ~15K–35K accesses per TLS handshake; keeping it
        # in C++ is critical for HTTPS perf.  The Python NetworkDevice
        # remains only as a facade for backend lifecycle, inject_frame(),
        # and status display.

        self.bus.register(self.uart)
        # UART geometry: C++ handles all MMIO; proxy for Python access.
        self.bus.register(self.uart_geom)
        # Timer time is advanced by the authoritative native system clock.
        self.bus.register(self.timer, externally_clocked=True)
        for controller in self._storage_controllers():
            self.bus.register(controller)
        self.bus.register(self.audio)
        self.bus.register(self.sysinfo)
        # Retain the Python NIC for backend lifecycle and status. Native
        # execution and Python continuations probe the SystemState singleton
        # before reaching this bus entry.
        # The shared native NIC owns guest-visible DMA time.  The Python
        # compatibility facade has a tick hook for standalone DeviceBus use,
        # but must not become a second clocked NIC in a full system.
        self.bus.register(self.nic, externally_clocked=True)
        self.bus.register(self.mailbox)
        self.bus.register(self.spinlock)
        self.bus.register(self.ntt)
        self.bus.register(self.kem)
        # FB and RTC time are also owned by the native system clock.
        self.bus.register(self.fb, externally_clocked=True)
        self.bus.register(self.rtc, externally_clocked=True)

        # Port I/O bridge CSR — remap table for OUT/INP → MMIO routing
        self.port_bridge = PortBridgeCSR()
        self.bus.register(self.port_bridge)
        for cpu in self.cores:
            self.port_bridge.attach_cpu(cpu)

        # WOTS has one authoritative SystemState-owned controller.  This thin
        # facade exists for direct Python diagnostics and micro-core fallback;
        # it carries no independent programming or private state.
        self.wots = CppWotsProxy(self.cores[0]._cs)
        self.bus.register(self.wots, externally_clocked=True)
        self.bus.set_tick_driver(self.advance_system_cycles)

        # Wire each ordinary storage controller to one identity-checked system
        # memory capability. Strict-cycle and customized callback paths retain
        # their byte-visible DMA state machine.
        for controller in self._storage_controllers():
            controller._bind_system_memory(
                read_byte=self._raw_mem_read,
                write_byte=self._raw_mem_write,
                span_valid=self._raw_mem_span_valid,
                memory_scope=self._storage_dma_memory_use,
                read_span=self._raw_mem_read_span,
                write_span=self._raw_mem_write_span,
            )
        # Only the ordinary system methods establish equivalence between
        # scalar reads and direct span copies. Subclasses and customized
        # callbacks retain their byte-visible behavior from the first submit.
        def ordinary_audio_memory():
            if type(self) is not MegapadSystem:
                return False
            for name, implementation in _CANONICAL_AUDIO_MEMORY_METHODS:
                callback = getattr(self, name)
                if (getattr(callback, "__self__", None) is not self
                        or getattr(callback, "__func__", None) is not implementation):
                    return False
            return True

        def audio_span_eligible(address, count):
            if not ordinary_audio_memory():
                return False
            address = u64(address)
            end = address + count
            # A span can fit Bank 0 while partly overlapping a higher-priority
            # aperture. Such descriptors retain scalar routing at each byte.
            windows = (
                (0, self.ram_size),
                (HBW_BASE, self.hbw_end),
                (self.ext_mem_base, self.ext_mem_end),
                (self.vram_base, self.vram_end),
            )
            return sum(base < limit and base < end and address < limit
                       for base, limit in windows) == 1

        self.audio._bind_memory(
            read_byte=self._raw_mem_read,
            span_valid=self._raw_mem_span_valid,
            read_span=self._raw_mem_read_span if ordinary_audio_memory() else None,
            span_eligible=audio_span_eligible,
        )

        # ── Shared native NIC, TRNG, and UART ─────────────────
        # DMA uses SystemState's central mappings. TX calls back to Python
        # once per frame, while every full core reaches the same native MMIO
        # state retained by SystemState.
        self._nic_backend = nic_backend
        _py_nic = self.nic
        _be = nic_backend
        cpu0_cs = self.cores[0]._cs
        cpu0_cs.nic_init(bytes(self.nic.mac))
        cpu0_cs.nic_sync_mem_ptrs()

        # TX callback: mirror to Python facade + send via backend.
        def _tx_cb(frame: bytes, py_nic=_py_nic, be=_be) -> bool:
            py_nic.tx_queue.append(frame)
            py_nic.tx_count = (py_nic.tx_count + 1) & 0xFFFF
            if py_nic.on_tx_frame:
                py_nic.on_tx_frame(frame)
            if be is not None:
                return be.send(frame)
            return True

        cpu0_cs.nic_set_tx_callback(_tx_cb)
        cpu0_cs.init_trng()
        cpu0_cs.uart_init()

        # Route host ingress through the SystemState timestamped journal. Keep
        # only weak edges back to the system because the backend and native TX
        # callback can both outlive an individual frontend reference.
        self.uart.attach_native(cpu0_cs)
        system_ref = weakref.ref(self)
        cpu0_ref = weakref.ref(cpu0_cs)
        uart_ref = weakref.ref(self.uart)
        py_nic_ref = weakref.ref(self.nic)

        def _scheduled_uart_inject(
            data: bytes | str,
            _system_ref=system_ref,
            _uart_ref=uart_ref,
        ) -> None:
            system = _system_ref()
            if system is not None:
                if system._rich_terminal_host.enhanced_attached:
                    return
                system.schedule_uart_input(data)
                return
            uart = _uart_ref()
            if uart is not None:
                UART.inject_input(uart, data)

        self.uart.inject_input = _scheduled_uart_inject

        def _dual_inject(
            data: bytes,
            _system_ref=system_ref,
            _cs_ref=cpu0_ref,
            _nic_ref=py_nic_ref,
        ) -> bool:
            payload = bytes(data)
            system = _system_ref()
            if system is not None:
                cs = _cs_ref()
                if cs is None:
                    return False
                if not payload or len(payload) > NIC_MAX_FRAME:
                    # Invalid host frames still latch a guest-visible sticky
                    # error, so record the rejected attempt without retaining
                    # arbitrary oversized bytes.
                    system._schedule_external_event(
                        ExternalEventKind.NIC_RX_REJECTED,
                        at_cycle=None,
                    )
                    return False
                rx_count = cs.nic_get_rx_count()
                _, staged = system._schedule_external_event(
                    ExternalEventKind.NIC_RX,
                    at_cycle=None,
                    payload=payload,
                )
                if staged:
                    return True
                return cs.nic_get_rx_count() != rx_count
            py_nic = _nic_ref()
            if py_nic is None:
                return False
            return NetworkDevice.inject_frame(py_nic, payload)

        self.nic.inject_frame = _dual_inject

        geometry_ref = weakref.ref(self.uart_geom)

        def _scheduled_geometry_update(
            cols: int,
            rows: int,
            _system_ref=system_ref,
            _geometry_ref=geometry_ref,
        ) -> None:
            system = _system_ref()
            if system is not None:
                if system._rich_terminal_host.enhanced_attached:
                    return
                system.schedule_terminal_resize(cols, rows)
                return
            geometry = _geometry_ref()
            if geometry is not None:
                CppUartGeomProxy.host_set_size(
                    geometry,
                    cols,
                    rows,
                )

        # Existing display/session callers keep their façade while every
        # spontaneous host geometry update enters the same timestamped log.
        self.uart_geom.host_set_size = _scheduled_geometry_update

        def _scheduled_geometry_accept(
            cols: int,
            rows: int,
            _system_ref=system_ref,
            _geometry_ref=geometry_ref,
        ) -> None:
            system = _system_ref()
            geometry = _geometry_ref()
            if system is not None and geometry is not None:
                if system._rich_terminal_host.enhanced_attached:
                    return
                system._schedule_legacy_terminal_event(
                    ExternalEventKind.UART_GEOMETRY_ACCEPT_UNCONDITIONAL,
                    at_cycle=None,
                    argument0=cols,
                    argument1=rows,
                )
                return
            if geometry is not None:
                CppUartGeomProxy.host_accept_resize(
                    geometry,
                    cols,
                    rows,
                )

        def _scheduled_geometry_deny(
            _system_ref=system_ref,
            _geometry_ref=geometry_ref,
        ) -> None:
            system = _system_ref()
            geometry = _geometry_ref()
            if system is not None and geometry is not None:
                if system._rich_terminal_host.enhanced_attached:
                    return
                system._schedule_legacy_terminal_event(
                    ExternalEventKind.UART_GEOMETRY_DENY_UNCONDITIONAL,
                    at_cycle=None,
                )
                return
            if geometry is not None:
                CppUartGeomProxy.host_deny_resize(geometry)

        def _scheduled_geometry_accept_if_pending(
            generation: int,
            cols: int,
            rows: int,
            _system_ref=system_ref,
            _geometry_ref=geometry_ref,
        ) -> bool:
            system = _system_ref()
            geometry = _geometry_ref()
            if system is not None and geometry is not None:
                if system._rich_terminal_host.enhanced_attached:
                    return False
                request = geometry.snapshot_resize_request()
                if request is None or request[0] != generation:
                    return False
                system.schedule_terminal_resize_response(
                    generation,
                    accepted=True,
                    cols=cols,
                    rows=rows,
                )
                return True
            if geometry is None:
                return False
            return CppUartGeomProxy.host_accept_resize_if_pending(
                geometry,
                generation,
                cols,
                rows,
            )

        def _scheduled_geometry_deny_if_pending(
            generation: int,
            _system_ref=system_ref,
            _geometry_ref=geometry_ref,
        ) -> bool:
            system = _system_ref()
            geometry = _geometry_ref()
            if system is not None and geometry is not None:
                if system._rich_terminal_host.enhanced_attached:
                    return False
                request = geometry.snapshot_resize_request()
                if request is None or request[0] != generation:
                    return False
                system.schedule_terminal_resize_response(
                    generation,
                    accepted=False,
                )
                return True
            if geometry is None:
                return False
            return CppUartGeomProxy.host_deny_resize_if_pending(
                geometry,
                generation,
            )

        self.uart_geom.host_accept_resize = _scheduled_geometry_accept
        self.uart_geom.host_deny_resize = _scheduled_geometry_deny
        self.uart_geom.host_accept_resize_if_pending = (
            _scheduled_geometry_accept_if_pending
        )
        self.uart_geom.host_deny_resize_if_pending = (
            _scheduled_geometry_deny_if_pending
        )

        if nic_backend is not None:
            def _native_rx(frame: bytes, _inject=_dual_inject) -> None:
                _inject(frame)

            self.nic.set_host_rx_handler(_native_rx)
        else:
            # Legacy UDP passthrough must use the same journal-aware route.
            self.nic.set_host_rx_handler(_dual_inject)

        # No transport can deliver a frame before every RX source resolves to
        # the journal-aware façade above.
        self.nic.start()
        cpu0_cs.nic_set_link_up(self.nic.link_up)

        # Patch CPU memory access functions to intercept MMIO (per core)
        for cpu in self.cores:
            self._patch_cpu_mem(cpu)

        # Wire CSR IPI stubs into real mailbox operations (per core)
        for cpu in self.cores:
            self._wire_ipi_csrs(cpu)

        # Default UART TX handler: buffer (CLI will override)
        self._tx_log: list[int] = []
        self.uart.on_tx = lambda b: self._tx_log.append(b)

        # Give UART a reference to CPU memory for TX ring buffer drain
        self.uart._cpu_mem = self.cpu.mem

        # Wire cluster_en callback — writes to SysInfo 0x18 actually
        # enable/disable clusters
        if self.clusters:
            original_sysinfo_write = self.sysinfo.write8
            clusters = self.clusters

            def cluster_en_write(offset: int, val: int):
                with self._scheduler_lock:
                    original_sysinfo_write(offset, val)
                    if 0x18 <= offset < 0x20:
                        # Apply one coherent byte-updated mask. The lock is
                        # reentrant for an MMIO write from the active guest
                        # instruction and serializes host writes with batches.
                        en_mask = self.sysinfo.cluster_en
                        for i, cl in enumerate(clusters):
                            cl.set_enabled(bool(en_mask & (1 << i)))

            self.sysinfo.write8 = cluster_en_write
            for i, cluster in enumerate(clusters):
                cluster.set_enabled(
                    bool(self.sysinfo.cluster_en & (1 << i))
                )

        # Boot state
        self._booted = False

    def _require_complete_snapshot_support(self) -> None:
        """Fail before a partial snapshot can observe or mutate this machine."""
        with self._scheduler_lock:
            self._reject_native_batch_reentry()
            raise RuntimeError(
                self._COMPLETE_SNAPSHOT_UNSUPPORTED_REASON
            )

    # -----------------------------------------------------------------
    #  Timestamped host ingress
    # -----------------------------------------------------------------

    @property
    def rich_terminal_host(self) -> MegapadRichTerminalHost:
        """The optional host port; construction alone does not acquire it."""
        return self._rich_terminal_host

    def attach_rich_terminal(
        self,
        limits: HostPortLimits,
    ) -> TerminalHostLease:
        """Explicitly acquire the exclusive enhanced terminal primary."""
        return self._rich_terminal_host.attach(limits)

    def _require_rich_terminal_attach_ready_locked(self) -> None:
        """Reject ownership transitions that cannot pause legacy input."""
        if self._native_system.external_event_replay_sealed:
            raise RuntimeError(
                "an enhanced terminal cannot attach during ingress replay"
            )
        terminal_kinds = {
            ExternalEventKind.UART_RX,
            ExternalEventKind.UART_GEOMETRY,
            ExternalEventKind.UART_GEOMETRY_ACCEPT,
            ExternalEventKind.UART_GEOMETRY_DENY,
            ExternalEventKind.UART_GEOMETRY_ACCEPT_UNCONDITIONAL,
            ExternalEventKind.UART_GEOMETRY_DENY_UNCONDITIONAL,
        }
        if any(
            event.kind in terminal_kinds
            for event in self._native_system.external_event_pending
        ):
            raise RuntimeError(
                "an enhanced terminal cannot pause pending legacy terminal input"
            )

    def _schedule_rich_terminal_uart_input_locked(
        self,
        attachment_epoch: int,
        payload: bytes,
    ) -> int:
        """Apply one lease-qualified ingress record at this boundary."""
        if not self._rich_terminal_host._epoch_is_current(
            attachment_epoch
        ):
            raise RuntimeError("rich-terminal UART ingress has a stale epoch")
        sequence, _ = self._schedule_external_event(
            ExternalEventKind.UART_RX,
            at_cycle=None,
            payload=payload,
        )
        return sequence

    def _schedule_rich_terminal_resize_locked(
        self,
        attachment_epoch: int,
        cols: int,
        rows: int,
    ) -> int:
        """Apply one lease-qualified geometry record at this boundary."""
        if not self._rich_terminal_host._epoch_is_current(
            attachment_epoch
        ):
            raise RuntimeError("terminal geometry has a stale epoch")
        sequence, _ = self._schedule_external_event(
            ExternalEventKind.UART_GEOMETRY,
            at_cycle=None,
            argument0=cols,
            argument1=rows,
        )
        return sequence

    def _schedule_legacy_terminal_event(
        self,
        kind,
        *,
        at_cycle: Optional[int],
        payload: bytes = b"",
        argument0: int = 0,
        argument1: int = 0,
    ) -> int:
        """Linearize a legacy terminal event against lease acquisition."""
        if self._rich_terminal_host.enhanced_attached:
            raise RuntimeError(
                "the enhanced terminal lease owns terminal ingress"
            )
        if at_cycle is None:
            staged = self._native_system._try_stage_external_event(
                kind,
                payload,
                argument0,
                argument1,
            )
            if staged is not None:
                return int(staged)

        with self._scheduler_lock:
            if self._rich_terminal_host.enhanced_attached:
                raise RuntimeError(
                    "the enhanced terminal lease owns terminal ingress"
                )
            sequence, _ = self._schedule_external_event(
                kind,
                at_cycle=at_cycle,
                payload=payload,
                argument0=argument0,
                argument1=argument1,
            )
            return sequence

    def _schedule_external_event(
        self,
        kind,
        *,
        at_cycle: Optional[int],
        payload: bytes = b"",
        argument0: int = 0,
        argument1: int = 0,
    ) -> tuple[int, bool]:
        """Journal one host event, returning ``(sequence, staged)``."""
        if at_cycle is None:
            staged = self._native_system._try_stage_external_event(
                kind,
                payload,
                argument0,
                argument1,
            )
            if staged is not None:
                return int(staged), True

        with self._scheduler_lock:
            if at_cycle is None:
                # Execution may have opened staging after the optimistic
                # attempt but before this thread acquired the Python lock.
                staged = self._native_system._try_stage_external_event(
                    kind,
                    payload,
                    argument0,
                    argument1,
                )
                if staged is not None:
                    return int(staged), True
            current_cycle = int(self._native_system.system_cycles)
            event_cycle = current_cycle if at_cycle is None else at_cycle
            sequence = self._native_system._schedule_external_event(
                kind,
                event_cycle,
                payload,
                argument0,
                argument1,
            )
            if event_cycle == current_cycle:
                self._native_system._apply_due_external_events()
            return int(sequence), False

    def _begin_external_event_staging_locked(self) -> None:
        """Open the live-ingress gate for one positive execution call."""
        self._native_system._begin_external_event_staging()

    def _close_external_event_staging_locked(self) -> int:
        """Publish live host ingress at the completed execution boundary."""
        return int(
            self._native_system._close_external_event_staging()
        )

    def _release_external_events_before_batch_locked(self) -> int:
        """Apply replayed ingress observed between execution boundaries."""
        return int(
            self._native_system._release_external_events_before_batch()
        )

    def _finalize_staged_ingress_result(
        self,
        result: SystemRunStats,
        applied: int,
    ) -> SystemRunStats:
        """Merge the post-call ingress handoff into one public result."""
        if not applied:
            return result
        stop_reason = result.system_stop_reason
        if (
            stop_reason == "all_idle"
            and not self.all_idle_or_halted
        ):
            stop_reason = "external_ingress"
        return replace(
            result,
            external_events_applied=(
                result.external_events_applied + applied
            ),
            system_stop_reason=stop_reason,
        )

    def schedule_uart_input(
        self,
        data: bytes | bytearray | memoryview | str,
        *,
        at_cycle: Optional[int] = None,
    ) -> int:
        """Schedule host-to-guest UART bytes at an exact system cycle."""
        payload = data.encode("utf-8") if isinstance(data, str) else bytes(data)
        return self._schedule_legacy_terminal_event(
            ExternalEventKind.UART_RX,
            at_cycle=at_cycle,
            payload=payload,
        )

    def schedule_nic_frame(
        self,
        data: bytes | bytearray | memoryview,
        *,
        at_cycle: Optional[int] = None,
    ) -> int:
        """Schedule one raw Ethernet frame at an exact system cycle."""
        sequence, _ = self._schedule_external_event(
            ExternalEventKind.NIC_RX,
            at_cycle=at_cycle,
            payload=bytes(data),
        )
        return sequence

    def schedule_terminal_resize(
        self,
        cols: int,
        rows: int,
        *,
        at_cycle: Optional[int] = None,
    ) -> int:
        """Schedule host terminal geometry at an exact system cycle."""
        return self._schedule_legacy_terminal_event(
            ExternalEventKind.UART_GEOMETRY,
            at_cycle=at_cycle,
            argument0=cols,
            argument1=rows,
        )

    def schedule_terminal_resize_response(
        self,
        generation: int,
        *,
        accepted: bool,
        cols: int = 0,
        rows: int = 0,
        at_cycle: Optional[int] = None,
    ) -> int:
        """Journal the host outcome of one firmware resize request."""
        if not 0 <= generation < (1 << 64):
            raise ValueError("terminal resize generation must fit uint64")
        if accepted and (
            not 0 <= cols < (1 << 16)
            or not 0 <= rows < (1 << 16)
        ):
            raise ValueError("terminal resize dimensions must fit uint16")
        packed_dimensions = (
            (int(rows) << 16) | int(cols)
            if accepted
            else 0
        )
        kind = (
            ExternalEventKind.UART_GEOMETRY_ACCEPT
            if accepted
            else ExternalEventKind.UART_GEOMETRY_DENY
        )
        return self._schedule_legacy_terminal_event(
            kind,
            at_cycle=at_cycle,
            argument0=generation,
            argument1=packed_dimensions,
        )

    def export_external_ingress_recording(self) -> dict:
        """Return the versioned timestamped host-ingress journal.

        This records UART RX, NIC RX, and terminal-geometry ingress only. It
        preserves scheduler, pre-batch, and post-batch visibility. It is not
        a complete machine snapshot or a transcript of entropy and NIC egress
        outcomes.
        """
        with self._scheduler_lock:
            self._reject_native_batch_reentry()
            events = tuple(
                {
                    "cycle": int(event.cycle),
                    "sequence": int(event.sequence),
                    "kind": _EXTERNAL_EVENT_KIND_NAMES[event.kind],
                    "payload": bytes(event.payload),
                    "argument0": int(event.argument0),
                    "argument1": int(event.argument1),
                    "release_boundary": int(
                        event.release_boundary
                    ),
                    "release_phase": (
                        _EXTERNAL_EVENT_RELEASE_PHASE_NAMES[
                            event.release_phase
                        ]
                    ),
                }
                for event in self._native_system.external_event_history
            )
            return {
                "schema": EXTERNAL_INGRESS_RECORDING_SCHEMA,
                "schema_version": EXTERNAL_INGRESS_RECORDING_VERSION,
                "events": events,
            }

    def install_external_ingress_replay(self, recording: dict) -> int:
        """Install one validated ingress recording into a fresh journal.

        Installation is all-or-nothing. Once installed, live ingress remains
        sealed for the lifetime of this system so host thread timing cannot
        append nondeterministic events to the replay. Reproduction uses the
        same explicit clock progression and positive execution boundaries as
        the recorded run.
        """
        if not isinstance(recording, dict):
            raise TypeError("external ingress recording must be a dict")
        if set(recording) != {
            "schema",
            "schema_version",
            "events",
        }:
            raise ValueError(
                "external ingress recording fields are invalid"
            )
        if recording.get("schema") != EXTERNAL_INGRESS_RECORDING_SCHEMA:
            raise ValueError("external ingress recording schema is invalid")
        schema_version = recording.get("schema_version")
        if (
            isinstance(schema_version, bool) or
            not isinstance(schema_version, int)
        ):
            raise TypeError(
                "external ingress recording version must be an integer"
            )
        if schema_version != EXTERNAL_INGRESS_RECORDING_VERSION:
            raise ValueError(
                "external ingress recording version is unsupported"
            )
        events = recording.get("events")
        if not isinstance(events, (tuple, list)):
            raise TypeError("external ingress recording events must be a list")

        native_records = []
        expected_sequence = 1
        required_keys = {
            "cycle",
            "sequence",
            "kind",
            "payload",
            "argument0",
            "argument1",
            "release_boundary",
            "release_phase",
        }
        for event in events:
            if not isinstance(event, dict):
                raise TypeError("external ingress event must be a dict")
            if set(event) != required_keys:
                raise ValueError("external ingress event fields are invalid")
            cycle = event["cycle"]
            sequence = event["sequence"]
            argument0 = event["argument0"]
            argument1 = event["argument1"]
            release_boundary = event["release_boundary"]
            for field_name, value in (
                ("cycle", cycle),
                ("sequence", sequence),
                ("argument0", argument0),
                ("argument1", argument1),
                ("release_boundary", release_boundary),
            ):
                if isinstance(value, bool) or not isinstance(value, int):
                    raise TypeError(
                        f"external ingress {field_name} must be an integer"
                    )
                if not 0 <= value < (1 << 64):
                    raise ValueError(
                        f"external ingress {field_name} must fit uint64"
                    )
            if sequence != expected_sequence:
                raise ValueError(
                    "external ingress sequences must be contiguous from one"
                )
            expected_sequence += 1
            kind_name = event["kind"]
            if not isinstance(kind_name, str):
                raise TypeError("external ingress kind must be a string")
            try:
                kind = _EXTERNAL_EVENT_KINDS_BY_NAME[kind_name]
            except KeyError as error:
                raise ValueError(
                    "external ingress event kind is invalid"
                ) from error
            payload_value = event["payload"]
            if not isinstance(
                payload_value,
                (bytes, bytearray, memoryview),
            ):
                raise TypeError(
                    "external ingress payload must be bytes-like"
                )
            release_phase_name = event["release_phase"]
            if not isinstance(release_phase_name, str):
                raise TypeError(
                    "external ingress release_phase must be a string"
                )
            try:
                release_phase = (
                    _EXTERNAL_EVENT_RELEASE_PHASES_BY_NAME[
                        release_phase_name
                    ]
                )
            except KeyError as error:
                raise ValueError(
                    "external ingress release_phase is invalid"
                ) from error
            native_records.append(
                (
                    cycle,
                    sequence,
                    kind,
                    bytes(payload_value),
                    argument0,
                    argument1,
                    release_boundary,
                    release_phase,
                )
            )

        with self._scheduler_lock:
            self._reject_native_batch_reentry()
            return int(
                self._native_system._install_external_event_replay(
                    native_records
                )
            )

    # -----------------------------------------------------------------
    #  IPI wiring
    # -----------------------------------------------------------------

    def _wire_ipi_csrs(self, cpu: Megapad64):
        """Wire Python-oracle CSR IPI methods to the shared native router."""
        core_id = cpu.core_id
        mailbox = self.mailbox

        def ipi_send(target: int):
            mailbox.send_ipi(
                core_id,
                target,
                publish_payload=False,
            )

        def ipi_ack(from_core: int):
            mailbox.acknowledge_ipi(core_id, from_core)

        def get_ipi_pending():
            return self._native_system.ipi_pending_mask(core_id)

        cpu._ipi_send = ipi_send
        cpu._ipi_ack = ipi_ack
        cpu._ipi_pending_getter = get_ipi_pending
        # Override the property-style access: patch csr_read's MBOX handler
        original_csr_read = cpu.csr_read
        def patched_csr_read(addr):
            if addr == 0x22:  # CSR_MBOX
                return get_ipi_pending()
            return original_csr_read(addr)
        cpu.csr_read = patched_csr_read

    # -----------------------------------------------------------------
    #  Memory access patching
    # -----------------------------------------------------------------

    def _patch_cpu_mem(self, cpu: Megapad64):
        """
        Replace the CPU's mem_read8 / mem_write8 so that accesses in
        the MMIO range get routed to the device bus, accesses in the
        HBW range get routed to the HBW memory banks, and accesses to
        the cluster scratchpad sentinel get routed to the cluster's
        local scratchpad (micro-cores only).
        """
        original_read8 = cpu.mem_read8
        original_write8 = cpu.mem_write8
        core_id = cpu.core_id
        bus = self.bus
        hbw_mem = self._hbw_mem
        hbw_size = self.hbw_size
        hbw_end = self.hbw_end
        ext_mem = self._ext_mem
        ext_mem_size = self.ext_mem_size
        ext_mem_base = self.ext_mem_base
        ext_mem_end = self.ext_mem_end
        vram_mem = self._vram_mem
        vram_size = self.vram_size
        vram_base = self.vram_base
        vram_end = self.vram_end

        # Scratchpad interception for micro-cores
        cluster = getattr(cpu, '_cluster', None)
        native_state = getattr(cpu, '_cs', None)

        def preflight_wide_mmio(addr: int, width: int, *, write: bool) -> int:
            """Validate one MMIO transaction before byte decomposition."""
            addr = u64(addr)
            span_end = addr + width
            if addr >= MMIO_END or span_end <= MMIO_START:
                return addr
            try:
                if addr < MMIO_START or span_end > MMIO_END:
                    raise BusError(addr - MMIO_START, write=write)
                offset = addr - MMIO_START
                if native_state is not None:
                    native_status = (
                        native_state._native_singleton_preflight(
                            offset,
                            width,
                            write,
                        )
                    )
                    if native_status > 0:
                        return addr
                    if native_status == 0:
                        raise BusError(offset, write=write)
                bus.preflight_access(offset, width, write=write)
            except BusError:
                cpu.trap_addr = addr
                raise TrapError(
                    IVEC_BUS_FAULT,
                    f"Bus timeout @ {addr:#018x}",
                )
            return addr

        # MPU / privilege enforcement removed (user mode stripped).

        def patched_read8(addr: int) -> int:
            addr = u64(addr)
            if MMIO_START <= addr < MMIO_END:
                offset = addr - MMIO_START
                try:
                    # Every native core and its Python continuations must
                    # observe the same SystemState-owned SoC singleton.
                    if native_state is not None:
                        native_status = (
                            native_state._native_singleton_preflight(
                                offset,
                                1,
                                False,
                            )
                        )
                        if native_status == 0:
                            raise BusError(offset, write=False)
                        native_value = (
                            native_state._native_singleton_read8(offset)
                        )
                        if native_value >= 0:
                            return native_value
                    return bus.read8(offset, requester_id=core_id)
                except BusError:
                    cpu.trap_addr = addr
                    raise TrapError(IVEC_BUS_FAULT,
                                    f"Bus timeout @ {addr:#018x}")
            if cluster and (addr >> 32) == 0xFFFF_FE00:
                return cluster.spad_read8(addr & 0xFFFF_FFFF)
            if cluster and cluster.cl_priv_level:
                if hbw_size > 0 and HBW_BASE <= addr < hbw_end:
                    cpu.trap_addr = addr
                    raise TrapError(
                        IVEC_PRIV_FAULT,
                        f"Cluster user-mode HBW read @ {addr:#018x}",
                    )
                if (
                    cluster.cl_mpu_limit > cluster.cl_mpu_base
                    and (addr < cluster.cl_mpu_base or addr >= cluster.cl_mpu_limit)
                ):
                    cpu.trap_addr = addr
                    raise TrapError(
                        IVEC_PRIV_FAULT,
                        f"Cluster MPU read fault @ {addr:#018x}",
                    )
            if vram_size > 0 and vram_base <= addr < vram_end:
                return vram_mem[addr - vram_base]
            if hbw_size > 0 and HBW_BASE <= addr < hbw_end:
                return hbw_mem[addr - HBW_BASE]
            if ext_mem_size > 0 and ext_mem_base <= addr < ext_mem_end:
                return ext_mem[addr - ext_mem_base]
            return original_read8(addr)

        def patched_write8(addr: int, val: int):
            addr = u64(addr)
            if MMIO_START <= addr < MMIO_END:
                offset = addr - MMIO_START
                try:
                    if native_state is not None:
                        native_status = (
                            native_state._native_singleton_preflight(
                                offset,
                                1,
                                True,
                            )
                        )
                        if native_status == 0:
                            raise BusError(offset, write=True)
                        if native_state._native_singleton_write8(
                            offset,
                            val & 0xFF,
                        ):
                            native_state.icache_invalidate_span(addr, 1)
                            return
                    bus.write8(
                        offset,
                        val,
                        requester_id=core_id,
                    )
                except BusError:
                    cpu.trap_addr = addr
                    raise TrapError(IVEC_BUS_FAULT,
                                    f"Bus timeout @ {addr:#018x}")
                if native_state is not None:
                    native_state.icache_invalidate_span(addr, 1)
                return
            if cluster and (addr >> 32) == 0xFFFF_FE00:
                cluster.spad_write8(addr & 0xFFFF_FFFF, val)
                if native_state is not None:
                    native_state.icache_invalidate_span(addr, 1)
                return
            if cluster and cluster.cl_priv_level:
                if hbw_size > 0 and HBW_BASE <= addr < hbw_end:
                    cpu.trap_addr = addr
                    raise TrapError(
                        IVEC_PRIV_FAULT,
                        f"Cluster user-mode HBW write @ {addr:#018x}",
                    )
                if (
                    cluster.cl_mpu_limit > cluster.cl_mpu_base
                    and (addr < cluster.cl_mpu_base or addr >= cluster.cl_mpu_limit)
                ):
                    cpu.trap_addr = addr
                    raise TrapError(
                        IVEC_PRIV_FAULT,
                        f"Cluster MPU write fault @ {addr:#018x}",
                    )
            if vram_size > 0 and vram_base <= addr < vram_end:
                vram_mem[addr - vram_base] = val & 0xFF
                if native_state is not None:
                    native_state.icache_invalidate_span(addr, 1)
                return
            if hbw_size > 0 and HBW_BASE <= addr < hbw_end:
                hbw_mem[addr - HBW_BASE] = val & 0xFF
                if native_state is not None:
                    native_state.icache_invalidate_span(addr, 1)
                return
            if ext_mem_size > 0 and ext_mem_base <= addr < ext_mem_end:
                ext_mem[addr - ext_mem_base] = val & 0xFF
                if native_state is not None:
                    native_state.icache_invalidate_span(addr, 1)
                return
            original_write8(addr, val)

        cpu.mem_read8 = patched_read8
        cpu.mem_write8 = patched_write8

        # Also patch wider reads/writes to go through the byte-level
        # functions so MMIO works for 16/32/64-bit accesses too.
        def patched_read16(addr: int) -> int:
            addr = preflight_wide_mmio(addr, 2, write=False)
            b0 = patched_read8(addr)
            b1 = patched_read8(u64(addr + 1))
            return b0 | (b1 << 8)

        def patched_write16(addr: int, val: int):
            addr = preflight_wide_mmio(addr, 2, write=True)
            patched_write8(addr, val & 0xFF)
            patched_write8(u64(addr + 1), (val >> 8) & 0xFF)

        def patched_read32(addr: int) -> int:
            addr = preflight_wide_mmio(addr, 4, write=False)
            v = 0
            for i in range(4):
                v |= patched_read8(u64(addr + i)) << (8 * i)
            return v

        def patched_write32(addr: int, val: int):
            addr = preflight_wide_mmio(addr, 4, write=True)
            for i in range(4):
                patched_write8(u64(addr + i), (val >> (8 * i)) & 0xFF)

        def chiplet_access64(addr: int, write: bool, val: int = 0):
            """One whole access to the chiplet window, or None elsewhere.

            Its registers are 64 bits wide and take no byte access, so a
            preflighted access goes to the native window in one piece.
            """
            if native_state is None or not MMIO_START <= addr < MMIO_END:
                return None
            return native_state._native_chiplet_access64(
                addr - MMIO_START, write, val & 0xFFFF_FFFF_FFFF_FFFF)

        def patched_read64(addr: int) -> int:
            addr = preflight_wide_mmio(addr, 8, write=False)
            value = chiplet_access64(addr, False)
            if value is not None:
                return value
            v = 0
            for i in range(8):
                v |= patched_read8(u64(addr + i)) << (8 * i)
            return v

        def patched_write64(addr: int, val: int):
            addr = preflight_wide_mmio(addr, 8, write=True)
            if chiplet_access64(addr, True, val) is not None:
                native_state.icache_invalidate_span(addr, 8)
                return
            for i in range(8):
                patched_write8(u64(addr + i), (val >> (8 * i)) & 0xFF)

        cpu.mem_read16 = patched_read16
        cpu.mem_write16 = patched_write16
        cpu.mem_read32 = patched_read32
        cpu.mem_write32 = patched_write32
        cpu.mem_read64 = patched_read64
        cpu.mem_write64 = patched_write64

    # -----------------------------------------------------------------
    #  Raw memory helpers (bypass MMIO, for DMA)
    # -----------------------------------------------------------------

    def _storage_dma_memory_use(self):
        """Borrow the active guest batch's mapping ownership for storage."""
        if not self._native_system.native_batch_active:
            # Direct host-issued commands retain the synchronous byte path.
            # Entering a fresh shared scope here would release the GIL while
            # BUSY is published, adding cross-thread observability that the
            # ordinary host API did not previously have.
            raise RuntimeError(
                "bounded storage DMA requires an active native system batch"
            )
        return _cpu_memory_use(self.cpu)

    def _any_nic_rx(self) -> bool:
        """Check if C++ NIC has RX data available."""
        return self.cores[0]._cs.nic_has_rx()

    def _drain_native_uart_output(self) -> bytes:
        """Deliver pending native UART output to Python observers in one batch."""
        return self.uart._drain_native_output()

    def _service_rich_terminal_before_guest_locked(
        self,
    ) -> tuple[bool, int]:
        """Service the optional host port before admitting guest execution."""
        host = self._rich_terminal_host
        if not host.enhanced_attached:
            return True, 0
        admission = host._service_before_guest_locked()
        if not admission.can_execute:
            return False, admission.external_events_applied

        # Direct diagnostic writes use the public UART facade and may leave a
        # completed native publication in place after backpressure.  Settle it
        # before guest code can append another batch.
        self._drain_native_uart_output()
        return (
            not host.runner_backpressured,
            admission.external_events_applied,
        )

    def _rich_terminal_backpressure_stats_locked(
        self,
        external_events_applied: int,
        *,
        timing_model: str = "instruction_batched",
    ) -> SystemRunStats:
        zeros = (0,) * self.num_cores
        return SystemRunStats(
            0,
            0,
            zeros,
            zeros,
            system_stop_reason=(
                self._rich_terminal_host._runner_stop_reason()
            ),
            stop_cycle=int(self._native_system.system_cycles),
            external_events_applied=external_events_applied,
            timing_model=timing_model,
        )

    @staticmethod
    def _account_rich_terminal_events(
        result: SystemRunStats,
        applied: int,
    ) -> SystemRunStats:
        if not applied:
            return result
        return replace(
            result,
            external_events_applied=result.external_events_applied + applied,
        )

    def _map_regions(self) -> list:
        """The memory map's regions as (name, base, limit, buffer), in the
        order the address decode tries them."""
        regions = []
        if self.vram_size > 0:
            regions.append(
                ("VRAM", self.vram_base, self.vram_end, self._vram_mem))
        if self.hbw_size > 0:
            regions.append(("HBW", HBW_BASE, self.hbw_end, self._hbw_mem))
        if self.ext_mem_size > 0:
            regions.append(("external", self.ext_mem_base, self.ext_mem_end,
                            self._ext_mem))
        regions.append(("RAM", 0, self.ram_size, self._shared_mem))
        return regions

    def _outside_map(self, operation: str, addr: int,
                     length: int) -> ValueError:
        return outside_map_error(
            operation, addr, length,
            [region[:3] for region in self._map_regions()])

    def _raw_mem_read(self, addr: int) -> int:
        addr = u64(addr)
        if self.vram_size > 0 and self.vram_base <= addr < self.vram_end:
            return self._vram_mem[addr - self.vram_base]
        if self.hbw_size > 0 and HBW_BASE <= addr < self.hbw_end:
            return self._hbw_mem[addr - HBW_BASE]
        if self.ext_mem_size > 0 and self.ext_mem_base <= addr < self.ext_mem_end:
            return self._ext_mem[addr - self.ext_mem_base]
        if addr < self.ram_size:
            return self._shared_mem[addr]
        raise self._outside_map("raw memory read", addr, 1)

    def _raw_mem_window(
        self, addr: int, count: int
    ) -> Optional[tuple[bytearray, int]]:
        """Resolve one bounded span wholly inside one physical bytearray."""
        addr = u64(addr)
        if count <= 0:
            return None
        end = addr + count
        if end > (1 << 64):
            return None
        regions = [
            (0, self.ram_size, self._shared_mem),
        ]
        if self.hbw_size > 0:
            regions.append((HBW_BASE, self.hbw_end, self._hbw_mem))
        if self.ext_mem_size > 0:
            regions.append(
                (self.ext_mem_base, self.ext_mem_end, self._ext_mem)
            )
        if self.vram_size > 0:
            regions.append((self.vram_base, self.vram_end, self._vram_mem))
        matches = [
            (base, memory)
            for base, limit, memory in regions
            if base <= addr and end <= limit
        ]
        if len(matches) != 1:
            return None
        base, memory = matches[0]
        return memory, addr - base

    def _raw_mem_span_valid(self, addr: int, count: int) -> bool:
        """Require one complete DMA span inside one physical memory window."""
        return self._raw_mem_window(addr, count) is not None

    def _raw_mem_read_span(self, addr: int, count: int) -> bytes:
        resolved = self._raw_mem_window(addr, count)
        if resolved is None:
            raise ValueError("storage DMA read span is outside system memory")
        memory, offset = resolved
        return bytes(memoryview(memory)[offset:offset + count])

    def _raw_mem_write_span(
        self,
        addr: int,
        payload: bytes | bytearray | memoryview,
    ) -> None:
        count = len(payload)
        resolved = self._raw_mem_window(addr, count)
        if resolved is None:
            raise ValueError("storage DMA write span is outside system memory")
        memory, offset = resolved
        # Every native memory exporter remains pinned for system lifetime;
        # equal-length replacement copies bytes without resizing the bytearray.
        memory[offset:offset + count] = payload

    def _raw_mem_write(self, addr: int, val: int):
        addr = u64(addr)
        if self.vram_size > 0 and self.vram_base <= addr < self.vram_end:
            self._vram_mem[addr - self.vram_base] = val & 0xFF
        elif self.hbw_size > 0 and HBW_BASE <= addr < self.hbw_end:
            self._hbw_mem[addr - HBW_BASE] = val & 0xFF
        elif self.ext_mem_size > 0 and self.ext_mem_base <= addr < self.ext_mem_end:
            self._ext_mem[addr - self.ext_mem_base] = val & 0xFF
        elif addr < self.ram_size:
            self._shared_mem[addr] = val & 0xFF
        else:
            raise self._outside_map("raw memory write", addr, 1)

    @property
    def worker_count(self) -> int:
        """Fixed host-execution lane count for this native system."""
        return int(self._native_system.worker_count)

    def start_host_profile(self) -> dict:
        """Start a fresh opt-in host-only native execution profile."""
        with self._scheduler_lock:
            return dict(
                self._native_system._start_concurrency_profile()
            )

    def stop_host_profile(self) -> dict:
        """Freeze and return the active host-only execution profile."""
        with self._scheduler_lock:
            return dict(
                self._native_system._stop_concurrency_profile()
            )

    def host_profile_snapshot(self) -> dict:
        """Return the current host-only profile without changing it."""
        with self._scheduler_lock:
            return dict(
                self._native_system._concurrency_profile_snapshot()
            )

    @property
    def _scheduler_cursor(self) -> int:
        """Compatibility view of the native scheduler's next core."""
        return int(self._native_system.scheduler_cursor)

    @_scheduler_cursor.setter
    def _scheduler_cursor(self, value: int) -> None:
        self._native_system.scheduler_cursor = int(value)

    # -----------------------------------------------------------------
    #  Loading
    # -----------------------------------------------------------------

    def load_binary(self, addr: int, data: bytes | bytearray):
        """Load bytes through the scheduler's exclusive host-mutation seam."""
        with self._scheduler_lock:
            self._reject_native_batch_reentry()
            if self._native_system.cycle_execution_pending:
                raise RuntimeError(
                    "binary loading cannot mutate memory while cycle "
                    "execution is suspended"
                )
            self._load_binary_locked(addr, data)

    def _load_binary_locked(self, addr: int, data: bytes | bytearray):
        """Load raw bytes with slice copies across mapped memory regions.

        The bytes may run from one region into the next. A byte outside the
        memory map raises ValueError, naming its address and the map's
        regions, before any byte is written.
        """
        payload = memoryview(data).cast('B')
        total = len(payload)
        regions = self._map_regions()
        chunks = []
        pos = 0
        target = u64(addr)
        while pos < total:
            for _name, base, limit, memory in regions:
                if base <= target < limit:
                    break
            else:
                raise self._outside_map("binary load", u64(target), total - pos)
            count = min(total - pos, limit - target)
            chunks.append((memory, target - base, pos, count))
            pos += count
            target += count
        for memory, offset, start, count in chunks:
            memory[offset:offset + count] = payload[start:start + count]

    def load_binary_file(self, path: str, addr: int = 0):
        """Load a binary file into RAM."""
        with open(path, "rb") as f:
            data = f.read()
        self.load_binary(addr, data)

    # -----------------------------------------------------------------
    #  Boot
    # -----------------------------------------------------------------

    def boot(
        self,
        entry: int = BOOT_VECTOR,
        *,
        discard_uart_output: bool = False,
    ):
        """Warm-boot processor and cluster execution state.

        Full cores start at the entry point (matching FPGA behaviour).
        Core 0 gets SP at top of RAM; secondary cores get per-core stacks.
        Micro-cores are reset and then either released or held according to
        the persistent SysInfo CLUSTER_EN mask. Authoritative system time,
        shared legacy ingress devices, and their event journal survive. A live
        rich-terminal lease survives the initial boot but is
        epoch-retired by a later boot, including its unconsumed UART input. A
        session frontend may discard legacy output that was not yet presented.
        """
        with self._scheduler_lock:
            self._reject_native_batch_reentry()
            if (
                self._booted
                and self._rich_terminal_host.enhanced_attached
            ):
                self._rich_terminal_host._retire_for_machine_reset_locked()
            if discard_uart_output:
                self.cpu._cs.uart_drain_tx()
                self.uart._tx_ring_base = 0
                self.uart.tx_buffer.clear()
            self._boot_locked(entry)

    def _boot_locked(self, entry: int) -> None:
        # Cancel every native target and cached DMA beat atomically before a
        # device can discard the controller state that would consume it.
        self._native_system._reset_cycle_execution_and_main_bus()
        self._storage_dma_owner = None
        self._storage_dma_offered = None
        for controller in self._storage_controllers():
            controller.reset()
        self.audio.reset()
        self.audio_input.reset()
        # System time and shared input devices intentionally survive this CPU
        # reboot, so retain their external-event provenance and future events.
        # A later full-SoC reset must clear devices and the journal together.
        self._scheduler_cursor = 0
        cluster_enable_mask = self.sysinfo.cluster_en
        for cluster in self.clusters:
            cluster.enabled = False
            cluster.reset_shared_resources()
        for i, cpu in enumerate(self.cores):
            cpu._reset_state()

            # Hold reduced cores at reset until the saved mask is reapplied.
            if isinstance(cpu, Megapad64Micro):
                cpu.halted = True
                cpu.idle = False
                continue

            cpu.pc = entry

            # The RTL clears every register at reset, and the BIOS derives
            # each full core's stacks from COREID and System Info.  A bare
            # program that runs without the BIOS still finds a stack pointer
            # here, at the BIOS's zone tops on a 1 MiB machine.
            if i < len(CORE_STACK_TOPS) and self.ram_size >= CORE_STACK_TOPS[0]:
                sp = CORE_STACK_TOPS[i]
            else:
                # Small RAM or >4 cores: divide equally
                sp = self.ram_size - i * (self.ram_size // self.num_cores)
            cpu.regs[cpu.spsel] = sp

            cpu.halted = False
            cpu.idle = False

        # CLUSTER_EN is a persistent board-control register across this warm
        # CPU boot. Reapply it only after every reduced core has reached the
        # reset vector so register state and execution gating cannot diverge.
        for index, cluster in enumerate(self.clusters):
            if cluster_enable_mask & (1 << index):
                cluster.set_enabled(True)

        # The shared NIC survives a warm CPU boot; WOTS was atomically reset
        # with the fabric above. Re-register native endpoint views on the
        # fresh strict timeline so a held NIC beat cannot be orphaned and the
        # WOTS endpoint begins from its authoritative idle state.
        self._native_system._adopt_native_cycle_dma()
        self._booted = True

    # -----------------------------------------------------------------
    #  Execution
    # -----------------------------------------------------------------

    def _next_external_event_cycle(self) -> Optional[int]:
        """Return the earliest unapplied host-input cycle, if one exists."""
        cycle = self._native_system.external_event_next_cycle
        return None if cycle is None else int(cycle)

    def _require_cycle_unbounded_execution(self) -> None:
        """Reject unsafe post-hoc execution while a timed event is active."""
        if self._next_external_event_cycle() is not None:
            raise RuntimeError(
                "pending external events require cycle-bounded native execution"
            )
        _cycles, deadline, _sources = self._native_system.event_horizon()
        if deadline is not None:
            raise RuntimeError(
                "active event horizons require cycle-bounded native execution"
            )
        if self._native_system.main_bus_timeout_cycle is not None:
            raise RuntimeError(
                "active main-bus grants require cycle-bounded native execution"
            )
        if self._native_system.cycle_execution_pending:
            raise RuntimeError(
                "suspended cycle execution requires cycle-bounded native "
                "execution"
            )

    def _reject_native_batch_reentry(self) -> None:
        """Keep every system execution API outside an active native batch."""
        if self._native_system.native_batch_active:
            raise RuntimeError("native system batch is already active")

    def advance_system_cycles(self, cycles: int) -> None:
        """Advance authoritative system time and every cycle-driven device."""
        with self._scheduler_lock:
            self._advance_system_cycles_locked(cycles)

    def _advance_system_cycles_locked(self, cycles: int) -> None:
        """Advance time while the scheduler transaction lock is held."""
        if cycles < 0:
            raise ValueError("system cycles cannot advance by a negative value")
        current_cycle = int(self._native_system.system_cycles)
        if cycles > (1 << 64) - 1 - current_cycle:
            raise OverflowError("system cycle counter overflow")
        if not self._native_system.native_batch_active:
            self._release_external_events_before_batch_locked()
        if cycles and not self._native_system.native_batch_active:
            current = int(self._native_system.system_cycles)
            external_cycle = self._next_external_event_cycle()
            if (
                external_cycle is not None
                and external_cycle <= current + cycles
            ):
                raise RuntimeError(
                    "system time cannot cross a pending external event"
                )
            before_cycle = (
                self._native_system.external_event_next_before_cycle
            )
            if (
                before_cycle is not None
                and int(before_cycle) < current + cycles
            ):
                raise RuntimeError(
                    "system time cannot cross replayed pre-batch ingress"
                )
        if (
            self._native_system.cycle_execution_pending
            and not self._native_system.native_batch_active
        ):
            raise RuntimeError(
                "system time cannot advance while cycle execution is "
                "suspended"
            )
        current, deadline, _sources = self._native_system.event_horizon()
        if deadline is not None and cycles > deadline - current:
            raise ValueError(
                "system clock advance cannot cross the event horizon"
            )
        bus_timeout = self._native_system.main_bus_timeout_cycle
        if bus_timeout is not None and cycles > bus_timeout - current:
            raise ValueError(
                "system clock cannot cross the active main bus timeout"
            )

        self._native_system.advance_system_cycles(cycles)
        self.bus.tick_registered_devices(cycles)

    def _deliver_pending_interrupts(self) -> None:
        """Deliver timer and IPI lines at a completed execution boundary."""
        if self.timer.irq_pending:
            for cpu in self.cores:
                if cpu.flag_i and not cpu.halted and not cpu.stk_active:
                    cpu._trap(IVEC_TIMER)

        for cpu in self.cores:
            if (
                cpu.irq_ipi
                and cpu.flag_i
                and not cpu.halted
                and not cpu.idle
                and not cpu.stk_active
            ):
                cpu._trap(IVEC_IPI)

    def _strict_cycle_topology_supported(self) -> bool:
        """Whether exact cycle-bounded execution has a proved topology."""
        return self.num_clusters == 0

    def _native_system_step_eligible(self) -> bool:
        """Whether one public step can use the common native coordinator."""
        if self.num_clusters == 0:
            return False
        for cpu in self.cores:
            if "step" in vars(cpu):
                return False
            if getattr(type(cpu), "step", None) is not _CANONICAL_STEP:
                return False
        return True

    def _native_no_event_settlement_eligible(self, topology_owner) -> bool:
        """Prove that a successful round of a cluster-free topology has no
        Python clock work.

        Such a round settles by advancing the clock and delivering any
        pending timer or IPI trap.  The native scheduler checks every core
        for a deliverable interrupt and settles the round itself only when
        there is none, so this proves only that the clock advance has no
        Python participant.
        """
        if type(self) is not MegapadSystem:
            return False
        if (
            self.num_clusters != 0
            or self.num_cores != self.num_full_cores
        ):
            return False
        if "_settle_native_system_round" in vars(self):
            return False
        if "_deliver_pending_interrupts" in vars(self):
            return False
        if "_advance_system_cycles_locked" in vars(self):
            return False
        bus = self.bus
        if type(bus) is not DeviceBus:
            return False
        if any(
            name in vars(bus)
            for name in (
                "register",
                "set_tick_driver",
                "tick",
                "tick_registered_devices",
                "_begin_clock_topology_use",
                "_end_clock_topology_use",
            )
        ):
            return False
        if (
            getattr(type(bus), "register", None)
            is not _CANONICAL_DEVICE_BUS_REGISTER
            or getattr(type(bus), "set_tick_driver", None)
            is not _CANONICAL_DEVICE_BUS_SET_TICK_DRIVER
            or getattr(type(bus), "tick", None)
            is not _CANONICAL_DEVICE_BUS_TICK
            or getattr(type(bus), "tick_registered_devices", None)
            is not _CANONICAL_DEVICE_BUS_TICK_REGISTERED
            or getattr(type(bus), "_begin_clock_topology_use", None)
            is not _CANONICAL_CLOCK_TOPOLOGY_BEGIN
            or getattr(type(bus), "_end_clock_topology_use", None)
            is not _CANONICAL_CLOCK_TOPOLOGY_END
        ):
            return False
        if bus._clock_topology_owner is not topology_owner:
            return False
        if bus._clocked_devices:
            return False
        if (
            getattr(type(self), "_settle_native_system_round", None)
            is not _CANONICAL_SYSTEM_SETTLEMENT
            or getattr(type(self), "_deliver_pending_interrupts", None)
            is not _CANONICAL_INTERRUPT_DELIVERY
            or getattr(type(self), "_advance_system_cycles_locked", None)
            is not _CANONICAL_SYSTEM_ADVANCE_LOCKED
        ):
            return False
        tick_driver = bus._tick_driver
        if (
            getattr(tick_driver, "__self__", None) is not self
            or getattr(tick_driver, "__func__", None)
            is not _CANONICAL_SYSTEM_ADVANCE
        ):
            return False
        return (
            type(self.timer) is CppTimerProxy
            and self.timer._cs is self.cpu._cs
        )

    def wake_idle_cores(self) -> None:
        """Apply the IDL wake rule (docs/isa-reference.md) to idle cores.

        An idle core resumes when it has an interrupt request from an enabled
        source, whatever its I flag, or when the RTC uptime reaches its
        WAKE_MS deadline. UART and NIC requests reach core 0 only. A core
        with I set then takes a timer or IPI trap as before.
        """
        self._native_system.wake_idle_cores()

    def idle_wake_delay_s(self) -> Optional[float]:
        """Seconds until a sleeping core's next timed wake, or None.

        A timed wake is a WAKE_MS deadline on an idle core or the timer's next
        interrupt request. A host runner whose cores all sleep waits for
        input at most this long.
        """
        return self._native_system.idle_wake_delay_s()

    # -----------------------------------------------------------------
    #  Chiplets
    # -----------------------------------------------------------------

    def attach_chiplet(
        self,
        port: int,
        module_path: str,
        config: Optional[str] = None,
        *,
        budget: Optional[int] = None,
    ) -> None:
        """Attach a chiplet's model, loaded from a module library, to a port.

        The library implements ``shared/accel/chiplet_module.h``. The guest
        then finds the chiplet present, reads its identity, lends it memory
        and releases it through the port's registers at MMIO ``0xE00``
        (``docs/chiplet-link.md``). The chiplet works between scheduler
        rounds, ``budget`` units of its own measure at a time.
        """
        with self._scheduler_lock:
            self._reject_native_batch_reentry()
            self._native_system.load_chiplet_module(
                port, os.fspath(module_path), config)
            if budget is not None:
                self._native_system.set_chiplet_budget(port, budget)

    def attach_test_chiplet(
        self, port: int = 0, *, budget: Optional[int] = None
    ) -> None:
        """Attach the built-in test chiplet to a port."""
        with self._scheduler_lock:
            self._reject_native_batch_reentry()
            self._native_system.attach_test_chiplet(port)
            if budget is not None:
                self._native_system.set_chiplet_budget(port, budget)

    def detach_chiplet(self, port: int) -> None:
        """Remove the chiplet from a port, which then reports none present."""
        with self._scheduler_lock:
            self._reject_native_batch_reentry()
            self._native_system.detach_chiplet(port)

    def advance_idle_time(self, seconds: float) -> None:
        """Advance every device by ``seconds`` of the 100 MHz system clock
        while all cores sleep, then apply the IDL wake rule."""
        self.bus.tick(max(1, round(seconds * RTC.CLOCK_HZ)))
        self.wake_idle_cores()

    def _prepare_native_system_batch(self) -> None:
        """Apply wake checks for every native execution core."""
        self.wake_idle_cores()

    @staticmethod
    def _prepare_native_cycle_batch() -> None:
        """Leave cycle-mode eligibility and wake transitions to native code."""

    @staticmethod
    def _settle_native_batch_trap_error(
        cpu,
        error: TrapError,
        *,
        prefix_steps: int,
        prefix_cycles: int,
        annotate: bool,
    ) -> tuple[int, int, bool]:
        """Settle a coordinator-owned Python continuation exactly once."""
        fault_cycles = int(getattr(error, "fault_cycles", 0))
        if fault_cycles < 0:
            raise RuntimeError(
                "native dispatch reported negative trap cycles"
            ) from error
        if annotate:
            error.steps_executed = prefix_steps + 1
            error.native_prefix_steps = prefix_steps
            error.native_prefix_cycles = prefix_cycles
        if cpu.ivt_base != 0:
            with _cpu_memory_use(cpu):
                cpu._trap(error.ivec_id)
        return (
            int(getattr(error, "steps_executed", 1)),
            int(getattr(error, "native_prefix_cycles", 0))
            + fault_cycles,
            True,
        )

    def _settle_native_core_continuation(
        self,
        core_index: int,
        stop_reason: int,
        trap_id: int,
        prefix_steps: int,
        prefix_cycles: int,
    ) -> tuple[int, int, bool] | tuple[int, int, bool, bool]:
        """Settle a raw native boundary and return whole-invocation progress."""
        cpu = self.cores[core_index]
        try:
            if stop_reason in (3, 4):
                continuation_cycles = cpu._step_python_fallback()
            elif stop_reason == 5:
                continuation_cycles = cpu._finish_trap(trap_id)
            elif stop_reason == 6:
                continuation_cycles = cpu._finish_reset()
            else:
                raise RuntimeError(
                    f"invalid native continuation reason {stop_reason}"
                )
        except TrapError as error:
            cancelled = (
                stop_reason in (3, 4)
                and bool(
                    getattr(
                        cpu,
                        "_last_python_fallback_cancelled",
                        False,
                    )
                )
            )
            if stop_reason in (3, 4):
                cpu._last_python_fallback_cancelled = False
            if cancelled:
                return prefix_steps, prefix_cycles, True, True
            return self._settle_native_batch_trap_error(
                cpu,
                error,
                prefix_steps=prefix_steps,
                prefix_cycles=prefix_cycles,
                annotate=stop_reason in (3, 4, 5),
            )
        cancelled = (
            stop_reason in (3, 4)
            and bool(
                getattr(
                    cpu,
                    "_last_python_fallback_cancelled",
                    False,
                )
            )
        )
        if stop_reason in (3, 4):
            cpu._last_python_fallback_cancelled = False
        if cancelled:
            # A reset won while a detached TACC instruction was executing.
            # Close this coordinator dispatch without counting or charging
            # the cancelled instruction.
            return prefix_steps, prefix_cycles, True, True
        return (
            prefix_steps + 1,
            prefix_cycles + continuation_cycles,
            False,
        )

    def _settle_native_cycle_continuation(
        self,
        core_index: int,
        stop_reason: int,
        trap_id: int,
        prefix_steps: int,
        prefix_cycles: int,
    ) -> tuple[int, int, bool] | tuple[int, int, bool, bool]:
        """Settle a bounded fallback without losing TACC fault latency."""
        if stop_reason not in (3, 4):
            return self._settle_native_core_continuation(
                core_index,
                stop_reason,
                trap_id,
                prefix_steps,
                prefix_cycles,
            )

        cpu = self.cores[core_index]
        try:
            continuation_cycles = cpu._step_python_fallback(
                strict_tacc_epoch=True,
            )
        except TrapError as error:
            cancelled = bool(
                getattr(
                    cpu,
                    "_last_python_fallback_cancelled",
                    False,
                )
            )
            cpu._last_python_fallback_cancelled = False
            if cancelled:
                return 0, 0, False, True
            fault_cycles = int(getattr(error, "fault_cycles", 1))
            if fault_cycles < 0:
                raise RuntimeError(
                    "bounded TACC fallback reported negative fault cycles"
                ) from error
            if cpu.ivt_base != 0:
                with _cpu_memory_use(cpu):
                    cpu._trap(error.ivec_id)
            # A fault reaches its terminal trap boundary but does not retire
            # the TACC instruction or increment PERF_TILE_OPS.
            return 0, prefix_cycles + fault_cycles, True, False
        cancelled = bool(
            getattr(
                cpu,
                "_last_python_fallback_cancelled",
                False,
            )
        )
        cpu._last_python_fallback_cancelled = False
        if cancelled:
            # Reset/disable advanced the engine or microcaller token while
            # the Python oracle held a detached checkpoint. The native cycle
            # scheduler must drop that instruction without retiring it or
            # charging its nominal latency.
            return 0, 0, False, True
        return (
            prefix_steps + 1,
            prefix_cycles + continuation_cycles,
            False,
            False,
        )

    def _settle_native_core_dispatch_error(
        self,
        core_index: int,
        error: BaseException,
    ):
        """Settle callback exceptions reported by the native coordinator."""
        cpu = self.cores[core_index]
        if isinstance(error, TrapError):
            return self._settle_native_batch_trap_error(
                cpu,
                error,
                prefix_steps=0,
                prefix_cycles=0,
                annotate=False,
            )
        if getattr(error, "_mp64_accel_callback_error", False):
            return None
        if isinstance(error, RuntimeError):
            message = str(error)
            if message == "HALT":
                return 0, 0, True
            if message.startswith("TRAP:"):
                try:
                    cycles = cpu._handle_trap(message)
                except TrapError as trap_error:
                    return self._settle_native_batch_trap_error(
                        cpu,
                        trap_error,
                        prefix_steps=0,
                        prefix_cycles=0,
                        annotate=False,
                    )
                return 1, cycles, False
        return None

    def _settle_native_system_round(
        self,
        cycles: int,
        advance_clock: bool,
        drain_uart: bool,
        deliver_interrupts: bool,
    ) -> None:
        """Settle one completed native round in architectural device order."""
        if advance_clock:
            self.bus.tick(cycles)
        if drain_uart:
            self._drain_native_uart_output()
        if deliver_interrupts:
            self._deliver_pending_interrupts()

    def _run_native_system_batch(self, n: int) -> SystemRunStats:
        """Adapt the all-core native scheduler to the public result type."""
        callback_sets = [
            (
                cpu._mmio_read8,
                cpu._mmio_write8,
                cpu._do_output,
                getattr(cpu, '_csr_read_override', None),
            )
            for cpu in self.cores
        ]
        topology_owner = self.bus._begin_clock_topology_use()
        try:
            native_no_event_settlement_proved = (
                _CANONICAL_NO_EVENT_SETTLEMENT_PROOF(
                    self, topology_owner
                )
            )
            if not native_no_event_settlement_proved:
                self.bus._end_clock_topology_use(topology_owner)
                topology_owner = None
            result = self._native_system.run_full_core_batch(
                n,
                callback_sets,
                self._prepare_native_system_batch,
                self._settle_native_core_continuation,
                self._settle_native_core_dispatch_error,
                self._settle_native_system_round,
                1000,
                native_no_event_settlement_proved,
            )
        finally:
            if topology_owner is not None:
                self.bus._end_clock_topology_use(topology_owner)
        stop_reason = str(result.system_stop_reason)
        if "." in stop_reason:
            stop_reason = stop_reason.rsplit(".", 1)[-1]
        stop_reason = stop_reason.lower()
        return SystemRunStats(
            instructions_executed=int(result.instructions_executed),
            system_cycles_advanced=int(result.system_cycles_advanced),
            per_core_instructions=tuple(
                int(value) for value in result.per_core_instructions
            ),
            per_core_cycles=tuple(
                int(value) for value in result.per_core_cycles
            ),
            per_core_dispatches=tuple(
                int(value) for value in result.per_core_dispatches
            ),
            per_core_stop_reasons=tuple(
                tuple(int(value) for value in reasons)
                for reasons in result.per_core_stop_reasons
            ),
            native_scheduler=True,
            native_rounds=int(result.rounds),
            native_continuations=int(result.continuations),
            system_stop_reason=stop_reason,
            stop_cycle=int(result.stop_cycle),
            timing_model="instruction_batched",
        )

    def _service_unbounded_native_dma_locked(self) -> int:
        """Advance native NIC/WOTS fabric work without retiring a CPU."""
        return int(
            self._native_system._service_unbounded_native_dma(
                self._settle_native_system_round,
            )
        )

    def _run_native_full_core_cycle_batch(
        self,
        max_system_cycles: int,
        max_instructions: int,
    ) -> SystemRunStats:
        """Run full cores to an exact virtual-cycle or event boundary."""
        callback_sets = [
            (
                cpu._mmio_read8,
                cpu._mmio_write8,
                cpu._do_output,
                getattr(cpu, "_csr_read_override", None),
            )
            for cpu in self.cores[:self.num_full_cores]
        ]
        dma_callback_sets = self._cycle_dma_callback_sets()
        controllers = self._storage_controllers()
        previous_strict_submission = tuple(
            controller._strict_cycle_submission for controller in controllers
        )
        for controller in controllers:
            controller._strict_cycle_submission = True
        try:
            result = self._native_system.run_full_core_cycle_batch(
                max_system_cycles,
                callback_sets,
                dma_callback_sets,
                self._prepare_native_cycle_batch,
                self._settle_native_cycle_continuation,
                self._settle_native_system_round,
                max_instructions,
            )
        finally:
            for controller, previous in zip(
                controllers, previous_strict_submission
            ):
                controller._strict_cycle_submission = previous
        stop_reason = str(result.system_stop_reason)
        if "." in stop_reason:
            stop_reason = stop_reason.rsplit(".", 1)[-1]
        stop_reason = stop_reason.lower()
        return SystemRunStats(
            instructions_executed=int(result.instructions_executed),
            system_cycles_advanced=int(result.system_cycles_advanced),
            per_core_instructions=tuple(
                int(value) for value in result.per_core_instructions
            ),
            per_core_cycles=tuple(
                int(value) for value in result.per_core_cycles
            ),
            per_core_dispatches=tuple(
                int(value) for value in result.per_core_dispatches
            ),
            per_core_stop_reasons=tuple(
                tuple(int(value) for value in reasons)
                for reasons in result.per_core_stop_reasons
            ),
            native_scheduler=True,
            native_rounds=int(result.rounds),
            native_continuations=int(result.continuations),
            system_stop_reason=stop_reason,
            stop_cycle=int(result.stop_cycle),
            event_source_mask=int(result.event_source_mask),
            per_core_interrupts=tuple(
                int(value) for value in result.per_core_interrupts
            ),
            interrupts_delivered=int(result.interrupts_delivered),
            external_events_applied=int(result.external_events_applied),
            pending_interrupt_core=int(result.pending_interrupt_core),
            pending_interrupt_vector=int(result.pending_interrupt_vector),
            timing_model="strict_shared_clock",
        )

    def _storage_controllers(self) -> tuple[Storage, ...]:
        """Every storage unit's controller, in unit order."""
        return self._storage_units

    def storage_image_arguments(self) -> dict[str, Optional[str]]:
        """The image arguments that give a new machine this one's disks."""
        return {
            unit.image_name: controller.image_path
            for unit, controller in zip(
                STORAGE_UNIT_TABLE, self._storage_controllers(), strict=True,
            )
        }

    def save_storage_images(self) -> None:
        """Bring every writable disk's host file up to its image.

        A disk whose save fails does not keep the others from theirs; the
        first failure is raised once every disk has been tried.
        """
        failure: Optional[OSError] = None
        for controller in self._storage_controllers():
            try:
                controller.save_image()
            except OSError as error:
                if failure is None:
                    failure = error
        if failure is not None:
            raise failure

    def _storage_dma_granted(self) -> Optional[Storage]:
        """The controller the shared disk port serves: the one granted a
        beat that has not completed, or else the first, in controller
        order, with a beat to offer, which the port then grants."""
        owner = self._storage_dma_owner
        if owner is None or owner.cycle_dma_view()[1] is None:
            owner = None
            for controller in self._storage_controllers():
                if controller.cycle_dma_view()[1] is not None:
                    owner = controller
                    break
            self._storage_dma_owner = owner
        if owner is None:
            return None
        # A beat the port has not offered before takes the port's next token.
        offered = (owner, int(owner.cycle_dma_view()[1].token))
        if offered != self._storage_dma_offered:
            self._storage_dma_offered = offered
            self._storage_dma_port_token += 1
        return owner

    def _inspect_storage_dma(self, _current_cycle: int) -> DmaEndpointView:
        # The storage controllers share the disk's one bus port.  The port
        # is active while any controller is, and offers the beat of the
        # controller it granted, holding that grant until the beat completes.
        active = any(
            controller.cycle_dma_view()[0]
            for controller in self._storage_controllers()
        )
        owner = self._storage_dma_granted()
        pending = None if owner is None else owner.cycle_dma_view()[1]
        beat = None
        if pending is not None:
            beat = DmaBeat(
                self._storage_dma_port_token,
                (
                    BusOperation.WRITE
                    if pending.write
                    else BusOperation.READ
                ),
                pending.address,
                pending.write_data,
            )
        return DmaEndpointView(active, beat)

    def _complete_storage_dma(self, token: int, result) -> None:
        read_value = (
            None
            if result.read_value is None
            else int(result.read_value) & 0xFF
        )
        owner = self._storage_dma_owner
        offered = self._storage_dma_offered
        if owner is None or offered is None or offered[0] is not owner:
            raise RuntimeError(
                "storage DMA completion has no granted controller"
            )
        if int(token) != self._storage_dma_port_token:
            raise RuntimeError(
                "storage DMA completion does not match the granted beat"
            )
        self._storage_dma_owner = None
        self._storage_dma_offered = None
        accepted = owner.cycle_dma_complete(
            offered[1],
            read_value=read_value,
            faulted=result.fault != BusFault.NONE,
            target_effects_committed=bool(
                result.target_effects_committed
            ),
        )
        if not accepted:
            raise RuntimeError(
                "storage rejected its strict-cycle DMA completion"
            )

    def _accept_storage_dma(self, token: int, _grant) -> None:
        """Validate capture of the disk beat retained until completion."""
        owner = self._storage_dma_owner
        pending = None if owner is None else owner.cycle_dma_view()[1]
        if (
            pending is None
            or self._storage_dma_offered != (owner, int(pending.token))
            or int(token) != self._storage_dma_port_token
        ):
            raise RuntimeError(
                "storage DMA acceptance does not match its pending beat"
            )

    def _cycle_dma_callback_sets(self):
        """Bind NIC, disk, and native WOTS in stable physical order."""
        return [
            (None, None, None),
            (
                self._inspect_storage_dma,
                self._accept_storage_dma,
                self._complete_storage_dma,
            ),
            (None, None, None),
        ]

    def step(self) -> int:
        """Execute one coordinated instruction round across active cores.

        Returns the elapsed system cycles, with a minimum compatibility value
        of one when no core can retire.  An explicitly attached rich-terminal
        terminal may return zero before execution when its host queue is
        backpressured.
        """
        with self._scheduler_lock:
            self._reject_native_batch_reentry()
            self._require_cycle_unbounded_execution()
            admitted, _terminal_events = (
                self._service_rich_terminal_before_guest_locked()
            )
            if not admitted:
                return 0
            self._begin_external_event_staging_locked()
            try:
                result = self._step_locked()
            finally:
                self._close_external_event_staging_locked()
            return result

    def _step_locked(self) -> int:
        """Execute one deterministic round under the scheduler lock."""
        self._require_cycle_unbounded_execution()
        if self._native_system_step_eligible():
            self._prepare_native_system_batch()
            active_cores = sum(
                1
                for cpu in self.cores
                if not cpu.halted and not cpu.idle
            )
            if active_cores == 0:
                dma_cycles = self._service_unbounded_native_dma_locked()
                # With every core asleep the chiplets still step: a
                # chiplet's doorbell is what wakes a sleeping core.
                self._native_system._service_chiplet_ports(True)
                if dma_cycles == 0:
                    self.bus.tick(1)
                return max(dma_cycles, 1)
            result = self._run_native_system_batch(active_cores)
            return max(result.system_cycles_advanced, 1)

        # Legacy per-core stepping remains necessary for deliberate step
        # overrides.  Native NIC/WOTS requesters still belong to the physical
        # main bus, so drain work retained from a prior round before allowing
        # the next guest instruction to observe it.
        dma_cycles = self._service_unbounded_native_dma_locked()
        total_cycles = 0
        elapsed_cycles = 0
        pending_error = None

        self.wake_idle_cores()
        for cpu in self.cores:
            if cpu.halted or cpu.idle:
                continue

            with _cpu_logical_memory_use(cpu):
                try:
                    cycles = cpu.step()
                    total_cycles += cycles
                    elapsed_cycles = max(elapsed_cycles, cycles)
                except TrapError as e:
                    if cpu.ivt_base != 0:
                        with _cpu_memory_use(cpu):
                            cpu._trap(e.ivec_id)
                    else:
                        pending_error = e
                        break
                except Exception as error:
                    pending_error = error
                    break

        # Cores in one deterministic round share one elapsed system frontier.
        if elapsed_cycles > 0:
            self.bus.tick(elapsed_cycles)
        elif pending_error is None and dma_cycles == 0:
            self.bus.tick(1)
        self._drain_native_uart_output()

        if pending_error is not None:
            raise pending_error

        self._deliver_pending_interrupts()
        # A completed instruction in this legacy round may have launched a
        # native WOTS/NIC beat.  Service it through the same weighted fabric
        # used by ordinary native batches before the next guest instruction.
        dma_cycles += self._service_unbounded_native_dma_locked()
        # The chiplet ports step at this round boundary, as they do after
        # each round of a native batch.
        self._native_system._service_chiplet_ports(self.all_idle_or_halted)

        return max(total_cycles + dma_cycles, 1)

    def run_batch(self, n: int = 100_000) -> int:
        """Return the aggregate instructions from one native system batch."""
        return self.run_batch_stats(n).instructions_executed

    def run_batch_stats(self, n: int = 100_000) -> SystemRunStats:
        """Execute deterministic instruction batches with functional round time.

        The clock advances at equal-credit round boundaries; these counts do
        not model shared-clock wake latency or CPU main-bus contention. Use
        ``run_cycle_batch`` for those modeled timing measurements.
        """
        with self._scheduler_lock:
            self._reject_native_batch_reentry()
            if n <= 0:
                return self._run_batch_stats_locked(n)
            self._require_cycle_unbounded_execution()
            admitted, terminal_events = (
                self._service_rich_terminal_before_guest_locked()
            )
            if not admitted:
                return self._rich_terminal_backpressure_stats_locked(
                    terminal_events
                )
            self._begin_external_event_staging_locked()
            try:
                result = self._run_batch_stats_locked(n)
            finally:
                applied = self._close_external_event_staging_locked()
            result = self._finalize_staged_ingress_result(
                result,
                applied,
            )
            return self._account_rich_terminal_events(
                result,
                terminal_events,
            )

    def run_cycle_batch(
        self,
        max_system_cycles: int,
        *,
        max_instructions: int = 100_000,
    ) -> SystemRunStats:
        """Run to an exact virtual-cycle, event, or instruction boundary.

        ``max_system_cycles`` is a relative authoritative-system-clock
        budget. ``max_instructions`` remains an aggregate retirement cap.
        A tied event horizon wins over the caller cycle limit and remains
        armed for the caller to process or reschedule. Timestamped UART, NIC,
        and geometry input is applied at its exact cycle. Eligible TIMER/IPI
        lines are accepted before the core's next fetch, with IPI priority and
        trap-frame traffic arbitrated on the equal round-robin main bus. A
        pending interrupt without an installed IVT returns
        ``unhandled_interrupt`` without changing that core.
        Results identify this model as ``strict_shared_clock`` even when no
        work runs. This is emulator timing, not a physical RTL timing claim.
        """
        if max_system_cycles < 0:
            raise ValueError("max_system_cycles cannot be negative")
        if max_system_cycles > (1 << 64) - 1:
            raise OverflowError("max_system_cycles exceeds uint64")
        if max_instructions < 0:
            raise ValueError("max_instructions cannot be negative")
        if max_instructions > (1 << 63) - 1:
            raise OverflowError("max_instructions exceeds int64")

        with self._scheduler_lock:
            if self.rtc.realtime:
                raise RuntimeError(
                    "cycle-bounded execution does not support a realtime RTC"
                )
            self._reject_native_batch_reentry()
            current_cycle = int(self._native_system.system_cycles)
            if max_system_cycles > (1 << 64) - 1 - current_cycle:
                raise OverflowError("cycle batch deadline overflow")
            if (
                self._native_system.main_bus_timeout_cycle is not None
                and not self._native_system.cycle_execution_pending
            ):
                raise RuntimeError(
                    "cycle-bounded execution cannot adopt an external "
                    "active main-bus grant"
                )
            if not self._strict_cycle_topology_supported():
                raise RuntimeError(
                    "cycle-bounded execution currently requires a "
                    "full-core-only topology"
                )
            if max_system_cycles == 0 or max_instructions == 0:
                return self._run_native_full_core_cycle_batch(
                    max_system_cycles,
                    max_instructions,
                )
            admitted, terminal_events = (
                self._service_rich_terminal_before_guest_locked()
            )
            if not admitted:
                return self._rich_terminal_backpressure_stats_locked(
                    terminal_events,
                    timing_model="strict_shared_clock",
                )
            self._begin_external_event_staging_locked()
            try:
                result = self._run_native_full_core_cycle_batch(
                    max_system_cycles,
                    max_instructions,
                )
            finally:
                applied = self._close_external_event_staging_locked()
            result = self._finalize_staged_ingress_result(
                result,
                applied,
            )
            return self._account_rich_terminal_events(
                result,
                terminal_events,
            )

    def _run_batch_stats_locked(self, n: int) -> SystemRunStats:
        """Execute one system batch under the scheduler transaction lock."""
        if n <= 0:
            zeros = (0,) * self.num_cores
            return SystemRunStats(
                0,
                0,
                zeros,
                zeros,
                system_stop_reason="instruction_limit",
                stop_cycle=int(
                    self._native_system.system_cycles
                ),
                timing_model="instruction_batched",
            )

        self._reject_native_batch_reentry()
        self._require_cycle_unbounded_execution()
        return self._run_native_system_batch(n)

    # -----------------------------------------------------------------
    #  State queries
    # -----------------------------------------------------------------

    @property
    def all_halted(self) -> bool:
        """True if every core is halted."""
        return all(cpu.halted for cpu in self.cores)

    @property
    def all_idle_or_halted(self) -> bool:
        """True if every core is either idle or halted."""
        return all(cpu.halted or cpu.idle for cpu in self.cores)

    @property
    def halted(self) -> bool:
        """For backward compat: True if core 0 is halted (single-core)
        or all cores are halted (multicore)."""
        if self.num_cores == 1:
            return self.cpu.halted
        return self.all_halted

    @property
    def idle(self) -> bool:
        """For backward compat: True if core 0 is idle."""
        return self.cpu.idle

    # -----------------------------------------------------------------
    #  Convenience
    # -----------------------------------------------------------------

    def get_tx_output(self) -> str:
        """Get any UART output that has been produced."""
        return self.uart.drain_tx()

    def dump_state(self) -> str:
        """Full CPU + device state dump."""
        lines = []
        for i, cpu in enumerate(self.cores):
            lines.append(f"=== Core {i} Registers ===")
            lines.append(cpu.dump_regs())
            lines.append(f"  Cycles: {cpu.cycle_count}")
            lines.append(f"  Halted: {cpu.halted}  Idle: {cpu.idle}  "
                         f"IPI: {cpu.irq_ipi}")
            lines.append("")

        lines.append("=== Devices ===")
        lines.append(f"  UART: TX buf={len(self.uart.tx_buffer)} "
                      f"RX buf={self.uart.rx_pending} "
                      f"ctrl={self.uart.read8(0x03):#04x}")
        lines.append(f"  Timer: count={self.timer.counter} "
                      f"compare={self.timer.compare} "
                      f"ctrl={self.timer.control:#04x} "
                      f"irq={'Y' if self.timer.irq_pending else 'N'}")
        for unit, disk in zip(
            STORAGE_UNIT_TABLE, self._storage_controllers(), strict=True,
        ):
            lines.append(
                f"  Storage unit {unit.number}, the {unit.disk} disk: "
                f"{'present' if disk.status & 0x80 else 'none'} "
                f"sectors={disk.total_sectors} "
                f"image={disk.image_path or 'N/A'}"
                f"{' (write-protected)' if unit.write_protected else ''}"
            )
        lines.append(f"  Audio: generation={self.audio.generation} "
                     f"frames={self.audio.last_frames} "
                     f"rate={self.audio.last_rate or self.audio.rate} "
                     f"channels={self.audio.last_channels or self.audio.channels} "
                     f"sink={'yes' if self.audio.capabilities & 0x02 else 'no'} "
                     f"error={self.audio.error}")
        lines.append(f"  NIC: {'link up' if self.nic.link_up else 'link down'} "
                      f"mac={self.nic.mac.hex(':')} "
                      f"tx={self.nic.tx_count} rx={self.cores[0]._cs.nic_get_rx_count()} "
                      f"rxq={self.cores[0]._cs.nic_rx_queue_size()} "
                      f"backend={self.nic.backend_name}")
        if self.num_cores > 1:
            lines.append(f"  Mailbox: cores={self.num_cores} "
                         f"pending={[self.mailbox.pending[i] for i in range(self.num_cores)]}")
            locked = [i for i in range(self.spinlock.num_locks) if self.spinlock.locked[i]]
            lines.append(f"  Spinlocks: locked={locked} "
                         f"owners={[self.spinlock.owner[i] for i in locked]}")
        return "\n".join(lines)


_CANONICAL_SYSTEM_SETTLEMENT = MegapadSystem._settle_native_system_round
_CANONICAL_INTERRUPT_DELIVERY = MegapadSystem._deliver_pending_interrupts
_CANONICAL_SYSTEM_ADVANCE = MegapadSystem.advance_system_cycles
_CANONICAL_SYSTEM_ADVANCE_LOCKED = MegapadSystem._advance_system_cycles_locked
_CANONICAL_NO_EVENT_SETTLEMENT_PROOF = (
    MegapadSystem._native_no_event_settlement_eligible
)
_CANONICAL_AUDIO_MEMORY_METHODS = tuple(
    (name, getattr(MegapadSystem, name))
    for name in (
        "_raw_mem_read", "_raw_mem_span_valid", "_raw_mem_read_span",
        "_raw_mem_window",
    )
)
