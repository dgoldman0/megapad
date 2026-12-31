# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""
accel_wrapper.py — Drop-in accelerated Megapad-64 CPU
=====================================================

Tries to import the C++ ``_mp64_accel`` extension.  When available, wrap a
``CPUState`` in a thin Python class that presents the **exact same public
API** as :class:`megapad64.Megapad64`.  When the extension is not available
(e.g. wheels not built, PyPy, CI), silently fall back to the pure-Python
implementation.

Usage in emulator/system.py / tests::

    from emulator.accel_wrapper import Megapad64
    cpu = Megapad64()
    cpu.step()                            # → C++ fast path

The wrapper also re-exports everything from megapad64 so you can do::

    from emulator.accel_wrapper import HaltError, TrapError, u64, ...
"""

from __future__ import annotations

from dataclasses import dataclass
import importlib
import sys
from typing import Optional

from shared.tile_formats import TCTRL_WRITE_MASK, TMODE_WRITE_MASK
from shared.scalar_fp import FPCSR_WRITE_MASK

# Always import the pure-Python module — we need its constants and
# exception classes regardless of whether the accelerator is available.
from .megapad64 import (
    Megapad64 as _PyMegapad64,
    Megapad64Micro as _PyMegapad64Micro,
    Megapad64Error, TrapError, HaltError, outside_map_error,
    u64, s64, sign_extend, zero_extend,
    MASK64, SIGN64,
    # Condition codes
    CC_AL, CC_EQ, CC_NE, CC_CS, CC_CC, CC_MI, CC_PL,
    CC_VS, CC_VC, CC_GT, CC_LE, CC_BQ, CC_BNQ, CC_SAT, CC_EF, CC_NV,
    # CSR addresses
    CSR_FLAGS, CSR_PSEL, CSR_XSEL, CSR_SPSEL, CSR_IVT_BASE,
    CSR_D, CSR_DF, CSR_Q, CSR_T, CSR_IE, CSR_PRIV,
    CSR_MPU_BASE, CSR_MPU_LIMIT, CSR_FPCSR,
    CSR_SB, CSR_SR, CSR_SC, CSR_SW,
    CSR_TMODE, CSR_TCTRL, CSR_TSRC0, CSR_TSRC1, CSR_TDST,
    CSR_ACC0, CSR_ACC1, CSR_ACC2, CSR_ACC3,
    CSR_TACC_STATUS, CSR_TACC_CTL,
    CSR_COREID, CSR_NCORES, CSR_MBOX, CSR_IPIACK,
    CSR_IVEC_ID, CSR_TRAP_ADDR, CSR_WAKE_MS,
    CSR_DS_FLOOR, CSR_DS_TOP, CSR_RS_FLOOR, CSR_RS_TOP,
    CSR_STK_STATUS, CSR_DSSEL,
    CSR_TSTRIDE_R, CSR_TSTRIDE_C, CSR_TTILE_H, CSR_TTILE_W,
    CSR_MEGAPAD_SZ, CSR_CPUID,
    CSR_BIST_CMD, CSR_BIST_STATUS, CSR_BIST_FAIL_ADDR, CSR_BIST_FAIL_DATA,
    CSR_TILE_SELFTEST, CSR_TILE_ST_DETAIL,
    CSR_PERF_CYCLES, CSR_PERF_STALLS, CSR_PERF_TILEOPS, CSR_PERF_EXTMEM,
    CSR_PERF_CTRL,
    CSR_BARRIER_ARRIVE, CSR_BARRIER_STATUS,
    CSR_ICACHE_CTRL, CSR_ICACHE_HITS, CSR_ICACHE_MISSES,
    CSR_CRC_ACC, CSR_CRC_MODE,
    CSR_SHA_MODE, CSR_SHA_MSGLEN, CSR_SHA_MSGLEN_HI,
    # Cluster MPU CSRs
    CSR_CL_PRIV, CSR_CL_MPU_BASE, CSR_CL_MPU_LIMIT,
    # IVEC IDs
    IVEC_RESET, IVEC_NMI, IVEC_ILLEGAL_OP, IVEC_ALIGN_FAULT,
    IVEC_DIV_ZERO, IVEC_BUS_FAULT, IVEC_SW_TRAP, IVEC_TIMER, IVEC_IPI,
    IVEC_STACK_FAULT, IVEC_PRIV_FAULT,
    # EW codes
    EW_U8, EW_U16, EW_U32, EW_U64, EW_FP16, EW_BF16,
    # Micro-cluster constants
    NUM_FULL_CORES, NUM_CLUSTERS, MICRO_PER_CLUSTER, NUM_ALL_CORES,
    MICRO_ID_BASE, CLUSTER_SPAD_BYTES, CLUSTER_SPAD_ADDR, CPUID_MICRO,
    TACC_OWNER_NONE,
)

# ---------------------------------------------------------------------------
#  Import the C++ accelerator (mandatory)
# ---------------------------------------------------------------------------

import _mp64_accel
_accel = _mp64_accel
NativeSystemState = _accel.SystemState

ACCEL_AVAILABLE: bool = True
"""Always True — the C++ accelerator is required."""


# ---------------------------------------------------------------------------
#  Accelerated wrapper
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class CoreRunStats:
    """Completed work from one accelerated wrapper batch.

    ``total_cycles`` is scheduler-visible elapsed cost, including a Python
    fallback or handled trap/reset continuation.  It can differ from an
    architectural ``cycle_count`` delta when a handled fault has a defined
    public cost.  ``stop_reason`` retains the legacy ``run_steps()`` tuple
    semantics: 0 means execution may continue, 1 means halted, and 2 means
    idle.
    """

    steps_executed: int
    total_cycles: int
    stop_reason: int


class Megapad64:
    """Accelerated Megapad-64 CPU (C++ inner loop, Python-compatible API)."""

    _accel_backend = True  # introspection flag
    _micro_profile = False

    def __init__(
        self,
        mem_size: int = 1 << 20,
        core_id: int = 0,
        num_cores: int = 1,
        *,
        _system_owner=None,
        _system_core_index: Optional[int] = None,
        _system_micro_index: Optional[int] = None,
    ):
        self._mem_size = mem_size

        # C++ state.  Standalone wrappers own their CPUState directly.  A
        # system-created wrapper borrows a stable core view while retaining
        # the native SystemState owner and its Python fallback buffers
        # explicitly for the wrapper's lifetime.
        self._system_owner = _system_owner
        if _system_owner is None:
            if (
                _system_core_index is not None or
                _system_micro_index is not None
            ):
                raise ValueError(
                    "system core indices require a native SystemState owner"
                )
            self._mem = bytearray(mem_size)
            if self._micro_profile:
                self._cs = _accel._make_micro_cpu_state()
            else:
                self._cs = _accel.CPUState()
            self._cs.attach_mem(self._mem, mem_size)
        else:
            if (
                (_system_core_index is None) ==
                (_system_micro_index is None)
            ):
                raise ValueError(
                    "system-owned CPUs require exactly one profile index"
                )
            if num_cores != _system_owner.all_core_count:
                raise ValueError(
                    "num_cores must match the native SystemState topology"
                )
            if self._micro_profile:
                if _system_micro_index is None:
                    raise ValueError(
                        "microcore wrappers require a microcore index"
                    )
                expected_core_id = (
                    _system_owner.full_core_count + _system_micro_index
                )
                if core_id != expected_core_id:
                    raise ValueError(
                        "system-owned microcore ID must match its topology"
                    )
                self._cs = _system_owner.micro_core(_system_micro_index)
            else:
                if _system_core_index is None:
                    raise ValueError(
                        "full-core wrappers require a full-core index"
                    )
                if core_id != _system_core_index:
                    raise ValueError(
                        "system-owned CPU core_id must match its full-core index"
                    )
                self._cs = _system_owner.core(_system_core_index)
            # Borrowing either profile seals the central mappings.  Read
            # canonical exporters only after that transition so a thread
            # switch cannot pair an old Python buffer with a newly replaced
            # native mapping.
            if _system_owner.mem_buffer is None:
                raise ValueError(
                    "native SystemState main mapping must be attached first"
                )
            self._mem_size = _system_owner.mem_size
            self._mem = _system_owner.mem_buffer
            if _system_owner.hbw_buffer is not None:
                self._hbw_buf = _system_owner.hbw_buffer
            if _system_owner.ext_mem_buffer is not None:
                self._ext_mem_buf = _system_owner.ext_mem_buffer
            if _system_owner.vram_buffer is not None:
                self._vram_buf = _system_owner.vram_buffer
        self._cs.core_id = core_id
        self._cs.num_cores = num_cores
        self._cs.psel = 3
        self._cs.xsel = 2
        self._cs.spsel = 15
        self._cs.dssel = 14
        self._cs.ds_floor = 0
        self._cs.ds_top = MASK64
        self._cs.rs_floor = 0
        self._cs.rs_top = MASK64
        self._cs.stk_status = 0
        self._cs.prev_ds = 0
        self._cs.prev_rs = 0
        self._cs.sw = 1
        self._cs.ttile_h = 8
        self._cs.ttile_w = 8
        self._cs.perf_enable = 1
        self._cs.icache_enabled = 1
        self._cs.ext_modifier = -1
        self._cs.crc_acc = 0xFFFF_FFFF

        # Standalone CPUs initialize their private MMIO crypto. Native
        # SystemState initializes its shared SoC device independently of
        # Python wrapper construction order.
        if self._system_owner is None:
            self._cs.init_crypto()

        # Port I/O bridge remap table (mirrors Python megapad64.Megapad64)
        from .devices import DEFAULT_PORT_MAP
        self.port_map: dict[int, int] = dict(DEFAULT_PORT_MAP)

        # Sync default port bridge map to C++
        for port in range(1, 8):
            self._cs.set_port_map(port, self.port_map.get(port, 0))

        # Fields that only exist on the Python side
        self.irq_ipi: bool = False
        self.on_output: Optional[callable] = None
        self.on_halt: Optional[callable] = None

        # Keep a pure-Python fallback for MEX FP operations
        self._py_fallback: Optional[_PyMegapad64] = None
        self._last_python_fallback_cancelled = False
        # Host-owned PHY response selection is consumed through the private
        # native bridge and intentionally survives architectural CPU reset.
        self._external_phy_response_plan = None

    @classmethod
    def _from_system_state(
        cls,
        owner,
        core_index: int,
        *,
        num_cores: int,
    ) -> "Megapad64":
        """Create a wrapper around an already-mapped native system core."""
        return cls(
            # System-owned construction derives size after core() seals the
            # owner; this placeholder is never used as mapping geometry.
            mem_size=0,
            core_id=core_index,
            num_cores=num_cores,
            _system_owner=owner,
            _system_core_index=core_index,
        )

    # ── Memory property — auto-syncs C++ pointer on set ──

    @property
    def mem_size(self) -> int:
        if self._system_owner is not None:
            return self._cs.mem_size
        return self._mem_size

    @mem_size.setter
    def mem_size(self, value: int):
        if self._system_owner is not None:
            raise RuntimeError(
                "system-owned Megapad64 memory size is owned by SystemState"
            )
        if hasattr(self, "_cs"):
            self._cs.mem_size = value
        self._mem_size = value

    @property
    def mem(self):
        return self._mem

    @mem.setter
    def mem(self, value):
        sz = len(value)
        # Commit Python-visible ownership only after the native attachment
        # has accepted and pinned the replacement buffer.  This keeps the
        # previous mapping intact when validation fails.
        self._cs.attach_mem(value, sz)
        self._mem = value
        self._mem_size = sz

    @property
    def irq_ipi(self) -> bool:
        """Current IPI input line owned by native interrupt metadata."""
        return bool(self._cs.irq_ipi)

    @irq_ipi.setter
    def irq_ipi(self, asserted: bool):
        self._cs.irq_ipi = bool(asserted)

    def attach_hbw(self, buf: bytearray, base: int, size: int):
        """Attach HBW math RAM buffer to C++ state."""
        self._cs.attach_hbw_mem(buf, base, size)
        self._hbw_buf = buf  # Python fallback uses the original object

    def attach_ext_mem(self, buf: bytearray, base: int, size: int):
        """Attach external memory (HyperRAM/SDRAM) buffer to C++ state."""
        self._cs.attach_ext_mem(buf, base, size)
        self._ext_mem_buf = buf  # Python fallback uses the original object

    def set_external_phy_response_plan(self, plan) -> None:
        """Install or clear deterministic external TACC PHY responses."""
        _PyMegapad64.set_external_phy_response_plan(self, plan)
        if self._py_fallback is not None:
            self._py_fallback.set_external_phy_response_plan(plan)

    _native_external_phy_response = (
        _PyMegapad64._native_external_phy_response
    )
    _native_external_phy_fault = _PyMegapad64._native_external_phy_fault

    def attach_vram(self, buf: bytearray, base: int, size: int):
        """Attach dedicated VRAM buffer to C++ state."""
        self._cs.attach_vram(buf, base, size)
        self._vram_buf = buf  # Python fallback uses the original object

    def register_accel_hook(
        self,
        addr: int,
        hook_id: int,
        code_size: int,
    ):
        """Register a code-identity-checked CALL.L BIOS intercept."""
        self._cs.register_accel_hook(addr, hook_id, code_size)

    # ── Register access ──────────────────────────────────

    @property
    def regs(self):
        """Return a list-like proxy to the 16 GPRs."""
        return _RegProxy(self._cs)

    @regs.setter
    def regs(self, value):
        for i, v in enumerate(value[:16]):
            self._cs.set_reg(i, u64(v))

    @property
    def pc(self) -> int:
        return self._cs.get_reg(self._cs.psel)

    @pc.setter
    def pc(self, value: int):
        self._cs.set_reg(self._cs.psel, u64(value))

    @property
    def rx(self) -> int:
        return self._cs.get_reg(self._cs.xsel)

    @rx.setter
    def rx(self, value: int):
        self._cs.set_reg(self._cs.xsel, u64(value))

    @property
    def sp(self) -> int:
        return self._cs.get_reg(self._cs.spsel)

    @sp.setter
    def sp(self, value: int):
        self._cs.set_reg(self._cs.spsel, u64(value))

    # ── Scalar state — delegate to CPUState ──────────────

    # Create forwarding properties for all simple scalar attributes
    for _attr in (
        'psel', 'xsel', 'spsel', 'dssel',
        'flag_z', 'flag_c', 'flag_n', 'flag_v',
        'flag_p', 'flag_g', 'flag_i', 'flag_s',
        'd_reg', 'q_out', 't_reg',
        'sb', 'sr', 'sc', 'sw',
        'tmode', 'tctrl', 'tsrc0', 'tsrc1', 'tdst',
        'ivt_base', 'ivec_id', 'trap_addr', 'wake_ms',
        'ds_floor', 'ds_top', 'rs_floor', 'rs_top', 'stk_status',
        'ef_flags', 'halted', 'idle', 'cycle_count',
        'tstride_r', 'tstride_c', 'ttile_h', 'ttile_w',
        'perf_enable', 'perf_cycles', 'perf_stalls',
        'perf_tileops', 'perf_extmem',
        'bist_status', 'bist_fail_addr', 'bist_fail_data',
        'tile_selftest', 'tile_st_detail',
        'icache_enabled', 'icache_hits', 'icache_misses',
        'priv_level',
        'mpu_base', 'mpu_limit', 'fpcsr',
        'ext_modifier',
        'crc_acc', 'crc_mode',
        'sha_mode', 'sha_msglen_lo', 'sha_msglen_hi',
        'gf_prime_sel',
        'tacc_owner', 'tacc_valid', 'tacc_dirty',
        'tacc_format_ew', 'tacc_format_signed',
        'tacc_busy', 'tacc_force_pending', 'tacc_epoch',
        'core_id', 'num_cores',
    ):
        exec(f"""
@property
def {_attr}(self):
    return self._cs.{_attr}
@{_attr}.setter
def {_attr}(self, v):
    self._cs.{_attr} = v
""".strip(), {'property': property}, locals())
        locals()[_attr] = locals()[_attr]  # capture the property

    # Handle _ext_modifier as alias for ext_modifier (Python API uses leading _)
    @property
    def _ext_modifier(self):
        return self._cs.ext_modifier

    @_ext_modifier.setter
    def _ext_modifier(self, v):
        self._cs.ext_modifier = v

    @property
    def stk_active(self) -> bool:
        return (not self._micro_profile) and bool(self._cs.stk_status & 0x10)

    # ── Accumulators ─────────────────────────────────────

    @property
    def acc(self):
        return _AccProxy(self._cs)

    @acc.setter
    def acc(self, value):
        for i, v in enumerate(value[:4]):
            self._cs.set_acc(i, u64(v))

    @property
    def tacc(self):
        return _TaccProxy(self._cs)

    @tacc.setter
    def tacc(self, value):
        self._cs.tacc = bytes(value)

    # ── I/O ports ────────────────────────────────────────

    @property
    def port_out(self):
        return _PortOutProxy(self._cs)

    @port_out.setter
    def port_out(self, value):
        # Port out is read-only from Python perspective; ignore
        pass

    @property
    def port_in(self):
        return _PortInProxy(self._cs)

    @port_in.setter
    def port_in(self, value):
        for i, v in enumerate(value[:8]):
            self._cs.set_port_in(i, u64(v))

    # ── Flags ────────────────────────────────────────────

    def flags_pack(self) -> int:
        return self._cs.flags_pack()

    def flags_unpack(self, val: int):
        self._cs.flags_unpack(val & 0xFF)

    # ── Memory access ────────────────────────────────────
    # These are the methods that system.py monkey-patches for MMIO.
    # They reach Bank 0 directly; the native core and system.py's patched
    # closures serve every other region.  An access that leaves Bank 0
    # reaches no memory here: it lies outside the memory map and raises
    # IVEC_BUS_FAULT at its address.

    def _bank0_offset(self, addr: int, width: int) -> int:
        a = u64(addr)
        if a + width > self.mem_size:
            self.trap_addr = a
            raise TrapError(
                IVEC_BUS_FAULT,
                f"Bus fault @ {a:#018x}: outside the memory map",
            )
        return a

    def mem_read8(self, addr: int) -> int:
        return self.mem[self._bank0_offset(addr, 1)]

    def mem_write8(self, addr: int, val: int):
        a = self._bank0_offset(addr, 1)
        self.mem[a] = val & 0xFF
        self._cs.icache_invalidate_span(a, 1)

    def _read_bank0(self, addr: int, width: int) -> int:
        a = self._bank0_offset(addr, width)
        return int.from_bytes(self.mem[a:a + width], "little")

    def _write_bank0(self, addr: int, width: int, val: int):
        a = self._bank0_offset(addr, width)
        self.mem[a:a + width] = (
            val & ((1 << (8 * width)) - 1)
        ).to_bytes(width, "little")
        self._cs.icache_invalidate_span(a, width)

    def mem_read16(self, addr: int) -> int:
        return self._read_bank0(addr, 2)

    def mem_write16(self, addr: int, val: int):
        self._write_bank0(addr, 2, val)

    def mem_read32(self, addr: int) -> int:
        return self._read_bank0(addr, 4)

    def mem_write32(self, addr: int, val: int):
        self._write_bank0(addr, 4, val)

    def mem_read64(self, addr: int) -> int:
        return self._read_bank0(addr, 8)

    def mem_write64(self, addr: int, val: int):
        self._write_bank0(addr, 8, val)

    # -- Stack helpers --

    def push64(self, val: int):
        self.sp = u64(self.sp - 8)
        self.mem_write64(self.sp, val)

    def pop64(self) -> int:
        val = self.mem_read64(self.sp)
        self.sp = u64(self.sp + 8)
        return val

    # -- Fetch --

    def fetch8(self) -> int:
        val = self.mem_read8(self.pc)
        self.pc = u64(self.pc + 1)
        return val

    # -- Condition evaluation --

    def eval_cond(self, cc: int) -> bool:
        """Evaluate condition code (same logic as Python version)."""
        if cc == CC_AL:  return True
        if cc == CC_EQ:  return self.flag_z == 1
        if cc == CC_NE:  return self.flag_z == 0
        if cc == CC_CS:  return self.flag_c == 1
        if cc == CC_CC:  return self.flag_c == 0
        if cc == CC_MI:  return self.flag_n == 1
        if cc == CC_PL:  return self.flag_n == 0
        if cc == CC_VS:  return self.flag_v == 1
        if cc == CC_VC:  return self.flag_v == 0
        if cc == CC_GT:  return self.flag_g == 1
        if cc == CC_LE:  return self.flag_g == 0
        if cc == CC_BQ:  return self.q_out == 1
        if cc == CC_BNQ: return self.q_out == 0
        if cc == CC_SAT: return self.flag_s == 1
        if cc == CC_EF:  return self.ef_flags != 0 or bool(self._cs.chiplet_flag)
        if cc == CC_NV:  return False
        return False

    # -- CSR access --

    def csr_read(self, addr: int) -> int:
        """Read a CSR. Can be overridden by system.py for IPI wiring."""
        return _csr_read_py(self, addr)

    def csr_write(self, addr: int, val: int):
        _csr_write_py(self, addr, val)

    # -- Step (delegates to C++ or Python fallback) --

    def step(self):
        """Execute one instruction. Returns number of cycles consumed.

        Tries the C++ fast path first.  Falls back to the pure-Python
        step() for MEX FP operations and other edge cases.
        """
        with self._cs._logical_memory_use():
            return self._step_in_memory_scope()

    def _step_in_memory_scope(self):
        """Execute one complete instruction under one mapping ownership."""
        if self.halted:
            raise HaltError("CPU is halted")
        if self.idle:
            self._cs.cycle_count += 1
            return 1

        old_cycles = self._cs.cycle_count

        try:
            cycles = _accel.step_one(
                self._cs,
                mmio_read8=self._mmio_read8,
                mmio_write8=self._mmio_write8,
                on_output=self._do_output,
                csr_read_override=getattr(self, '_csr_read_override', None),
                mmio_start=0xFFFF_FF00_0000_0000,
                mmio_end=0xFFFF_FF80_0000_0000,
            )
            return cycles
        except RuntimeError as e:
            if getattr(e, "_mp64_accel_callback_error", False):
                # Native TACC preserves Python callback exceptions verbatim.
                # Their text is guest-controlled and must not be interpreted
                # as one of the C++ executor's control strings.
                raise
            msg = str(e)
            if msg == "HALT":
                if self.on_halt:
                    self.on_halt()
                raise HaltError("CPU halted")
            elif msg == "MEX_FALLBACK" or msg == "EXT_ISA_FALLBACK":
                return self._step_python_fallback()
            elif msg.startswith("TRAP:"):
                return self._handle_trap(msg)
            else:
                raise

    def _mmio_read8(self, addr):
        """MMIO read callback — uses the monkey-patched mem_read8."""
        return self.mem_read8(addr)

    def _mmio_write8(self, addr, val):
        """MMIO write callback — uses the monkey-patched mem_write8."""
        self.mem_write8(addr, val)

    def _do_output(self, port, val):
        if self.on_output:
            self.on_output(port, val)

    def _handle_trap(self, msg: str):
        """Handle trap strings from C++."""
        if "SW_TRAP" in msg:
            ivec = IVEC_SW_TRAP
        elif "DIV_ZERO" in msg:
            ivec = IVEC_DIV_ZERO
        elif "PRIV_FAULT" in msg:
            ivec = IVEC_PRIV_FAULT
        elif "ALIGN_FAULT" in msg:
            ivec = IVEC_ALIGN_FAULT
        elif "BUS_FAULT" in msg:
            ivec = IVEC_BUS_FAULT
        elif "STACK_FAULT" in msg:
            ivec = IVEC_STACK_FAULT
        elif "ILLEGAL_OP" in msg:
            ivec = IVEC_ILLEGAL_OP
        elif "RESET" in msg:
            return self._finish_reset()
        else:
            ivec = IVEC_ILLEGAL_OP
        return self._finish_trap(ivec)

    def _finish_trap(self, ivec_id: int) -> int:
        """Deliver a pending native trap and return its public cycle cost."""
        with self._cs._memory_use():
            return self._finish_trap_in_memory_scope(ivec_id)

    def _finish_trap_in_memory_scope(self, ivec_id: int) -> int:
        """Deliver and account for a trap under one mapping ownership."""
        self._trap_in_memory_scope(ivec_id)
        if ivec_id == IVEC_SW_TRAP:
            # The Python ISA oracle models SYS.TRAP as three cycles when an
            # IVT is installed.  Other synchronous faults abort before normal
            # cycle accounting and retain the wrapper's historical return 1.
            self._cs.cycle_count += 3
            if self._cs.perf_enable:
                self._cs.perf_cycles += 3
            return 3
        return 1

    def _finish_reset(self) -> int:
        """Apply RESET after fetch and account its one completed cycle."""
        with self._cs._memory_use():
            return self._finish_reset_in_memory_scope()

    def _finish_reset_in_memory_scope(self) -> int:
        """Reset and account under the instruction's mapping ownership."""
        self._reset_state_in_memory_scope()
        self._cs.cycle_count += 1
        if self._cs.perf_enable:
            self._cs.perf_cycles += 1
        return 1

    @staticmethod
    def _annotate_batch_trap(error: TrapError, result) -> None:
        """Attach progress discarded by an exception-based public return."""
        error.steps_executed = result.steps_executed + 1
        error.native_prefix_steps = result.steps_executed
        error.native_prefix_cycles = result.total_cycles

    def _step_python_fallback(
        self,
        *,
        strict_tacc_epoch: Optional[bool] = None,
    ):
        """Fall back to pure-Python step() for complex instructions.
        Returns cycle count."""
        with self._cs._memory_use():
            if strict_tacc_epoch is not None:
                return self._step_python_fallback_in_memory_scope(
                    strict_tacc_epoch=strict_tacc_epoch,
                )
            return self._step_python_fallback_in_memory_scope()

    def _step_python_fallback_in_memory_scope(
        self,
        *,
        strict_tacc_epoch: Optional[bool] = None,
    ):
        """Execute one Python-oracle instruction with shared mapping ownership."""
        # Sync C++ state → Python fallback CPU
        fb = self._get_fallback()
        _sync_cs_to_py(self._cs, fb)
        fallback_tacc_epoch = self._cs.tacc_epoch
        cluster = getattr(self, "_cluster", None)
        fallback_tacc_caller_epoch = (
            cluster._caller_tacc_epoch(self.core_id)
            if cluster is not None
            else None
        )
        self._last_python_fallback_cancelled = False
        fb._tacc_instruction_executed = False

        def publish_tacc_busy():
            self._cs.tacc_busy = True

        fb._tacc_busy_publish_hook = publish_tacc_busy
        if self._system_owner is not None:
            owner = self._system_owner
            owner_core_id = int(self.core_id)
            full_core_count = int(owner.full_core_count)
            owner_engine_id = (
                owner_core_id
                if owner_core_id < full_core_count
                else full_core_count
                + (owner_core_id - full_core_count) // MICRO_PER_CLUSTER
            )

            def acquire_tacc_image_stage(
                direction,
                base_address,
                format_ew,
                format_signed,
                initial_image,
            ):
                engine_epoch = int(fb.tacc_epoch)
                caller_epoch = int(
                    getattr(fb, "_shared_engine_caller_epoch", 0)
                )
                accepted, stage_epoch = owner._tacc_image_stage_acquire(
                    owner_core_id,
                    direction,
                    base_address,
                    format_ew,
                    format_signed,
                    engine_epoch,
                    caller_epoch,
                    initial_image,
                )
                if not accepted:
                    return None
                return (
                    owner_engine_id,
                    owner_core_id,
                    int(stage_epoch),
                    engine_epoch,
                    caller_epoch,
                )

            def update_tacc_image_stage(token, beat_index, image):
                (
                    engine_id,
                    core_id,
                    stage_epoch,
                    engine_epoch,
                    caller_epoch,
                ) = token
                return owner._tacc_image_stage_update(
                    engine_id,
                    core_id,
                    stage_epoch,
                    engine_epoch,
                    caller_epoch,
                    beat_index,
                    image,
                )

            def release_tacc_image_stage(token):
                (
                    engine_id,
                    core_id,
                    stage_epoch,
                    engine_epoch,
                    caller_epoch,
                ) = token
                return owner._tacc_image_stage_release(
                    engine_id,
                    core_id,
                    stage_epoch,
                    engine_epoch,
                    caller_epoch,
                )

            fb._tacc_image_stage_acquire_hook = acquire_tacc_image_stage
            fb._tacc_image_stage_update_hook = update_tacc_image_stage
            fb._tacc_image_stage_release_hook = release_tacc_image_stage
            # The machine's chiplet ports: the shared C++ port model routes a
            # STORE image through their windows and carries its write.
            fb._tacc_window_route_hook = owner.chiplet_route
            fb._tacc_link_write_hook = owner.chiplet_lent_write
        else:
            fb._tacc_image_stage_acquire_hook = None
            fb._tacc_image_stage_update_hook = None
            fb._tacc_image_stage_release_hook = None
            fb._tacc_window_route_hook = None
            fb._tacc_link_write_hook = None
        fb.mem = self.mem               # share memory
        fb.mem_size = self.mem_size     # replacement may change geometry
        fb.mem_read8 = self.mem_read8    # use patched MMIO
        fb.mem_read16 = self.mem_read16
        fb.mem_read32 = self.mem_read32
        fb.mem_read64 = self.mem_read64

        # A fallback instruction owns the Python cache snapshot until it is
        # copied back below.  Route the physical write through the wrapper,
        # then invalidate that snapshot too; otherwise the final sync would
        # resurrect a line that the native writer-side helper had discarded.
        def fallback_write8(addr: int, value: int):
            self.mem_write8(addr, value)
            fb._icache_invalidate_span(addr, 1)

        def fallback_write16(addr: int, value: int):
            self.mem_write16(addr, value)
            fb._icache_invalidate_span(addr, 2)

        def fallback_write32(addr: int, value: int):
            self.mem_write32(addr, value)
            fb._icache_invalidate_span(addr, 4)

        def fallback_write64(addr: int, value: int):
            self.mem_write64(addr, value)
            fb._icache_invalidate_span(addr, 8)

        fb.mem_write8 = fallback_write8
        fb.mem_write16 = fallback_write16
        fb.mem_write32 = fallback_write32
        fb.mem_write64 = fallback_write64
        fb.on_output = self.on_output

        # Forward extended memory regions so _read_tile/_write_tile resolve
        # VRAM/HBW/ext_mem addresses instead of falling through to Bank 0.
        hbw = getattr(self, '_hbw_buf', None)
        if hbw is not None:
            fb.attach_hbw(hbw, self._cs.hbw_base, self._cs.hbw_size)
        ext = getattr(self, '_ext_mem_buf', None)
        if ext is not None:
            fb.attach_ext_mem(ext, self._cs.ext_mem_base, self._cs.ext_mem_size)
        vram = getattr(self, '_vram_buf', None)
        if vram is not None:
            fb.attach_vram(vram, self._cs.vram_base, self._cs.vram_size)

        # The Python oracle may raise after advancing PC or changing other
        # architectural state.  Keep the native state coherent on both the
        # successful and exceptional paths so a caught guest exception cannot
        # leave the two backends at different instruction boundaries.
        saved_prev_ds = self._cs.prev_ds
        saved_prev_rs = self._cs.prev_rs
        saved_spsel = self._cs.spsel
        fallback_raised = False
        try:
            cycles = fb.step()
        except BaseException:
            fallback_raised = True
            raise
        finally:
            cancel_detached_tacc = (
                bool(strict_tacc_epoch)
                if strict_tacc_epoch is not None
                else bool(fb._tacc_instruction_executed)
            )
            caller_cancelled = (
                fallback_tacc_caller_epoch is not None
                and getattr(self, "_cluster", None) is not None
                and self._cluster._caller_tacc_epoch(self.core_id)
                != fallback_tacc_caller_epoch
            )
            if caller_cancelled and cancel_detached_tacc:
                # A microcaller reset is narrower than a shared-engine reset:
                # the cluster TACC epoch may remain unchanged while this
                # caller's detached operation is no longer allowed to
                # publish any architectural state.
                _sync_cs_to_py(self._cs, fb)
                cancelled = True
            else:
                cancelled = _sync_py_to_cs(
                    fb,
                    self._cs,
                    expected_tacc_epoch=fallback_tacc_epoch,
                    tacc_epoch_cancelled=caller_cancelled,
                    cancel_detached_state=cancel_detached_tacc,
                )
            self._last_python_fallback_cancelled = cancelled
        if (
            not fallback_raised
            and not self._last_python_fallback_cancelled
            and not self._micro_profile
            and self._cs.ext_modifier == -1
        ):
            self._cs.prev_ds = saved_prev_ds
            self._cs.prev_rs = (
                self._cs.get_reg(self._cs.spsel)
                if self._cs.spsel != saved_spsel
                else saved_prev_rs
            )
            if self._cs.check_stack_bounds_boundary():
                self._trap_in_memory_scope(IVEC_STACK_FAULT)
        return 0 if self._last_python_fallback_cancelled else cycles

    def _get_fallback(self) -> _PyMegapad64:
        if self._py_fallback is None:
            self._py_fallback = _PyMegapad64(
                mem_size=self.mem_size,
                core_id=self.core_id,
                num_cores=self.num_cores,
            )
            self._py_fallback.set_external_phy_response_plan(
                self._external_phy_response_plan
            )
        return self._py_fallback

    # -- Batch execution (main acceleration entry point) --

    def run_steps(self, max_steps: int = 1_000_000):
        """Execute up to max_steps instructions in C++ without returning.

        This is the primary acceleration path — the entire loop stays
        in C++ and only calls back to Python for MMIO accesses.
        Returns (steps_executed, stop_reason).
        """
        with self._cs._logical_memory_use():
            return self._run_steps_in_memory_scope(max_steps)

    def _run_steps_in_memory_scope(self, max_steps: int):
        """Compatibility tuple adapter under one mapping ownership."""
        stats = self._run_steps_stats_in_memory_scope(max_steps)
        return stats.steps_executed, stats.stop_reason

    def run_steps_stats(self, max_steps: int = 1_000_000) -> CoreRunStats:
        """Execute a batch and return exact completed-step and cycle totals."""
        with self._cs._logical_memory_use():
            return self._run_steps_stats_in_memory_scope(max_steps)

    def _run_steps_stats_in_memory_scope(
        self,
        max_steps: int,
    ) -> CoreRunStats:
        """Execute a native batch and its continuation under one ownership."""
        if self.halted or self.idle:
            return CoreRunStats(0, 0, 1 if self.halted else 2)

        try:
            result = _accel.run_steps(
                self._cs,
                mmio_read8=self._mmio_read8,
                mmio_write8=self._mmio_write8,
                on_output=self._do_output,
                csr_read_override=getattr(self, '_csr_read_override', None),
                mmio_start=0xFFFF_FF00_0000_0000,
                mmio_end=0xFFFF_FF80_0000_0000,
                max_steps=max_steps,
            )
        except RuntimeError as e:
            if getattr(e, "_mp64_accel_callback_error", False):
                raise
            msg = str(e)
            if msg == "HALT":
                return CoreRunStats(0, 0, 1)
            elif msg.startswith("TRAP:"):
                cycles = self._handle_trap(msg)
                return CoreRunStats(1, cycles, 0)  # trap handled, continue
            else:
                raise
        if result.stop_reason in (3, 4):
            # Native execution stopped immediately before an instruction
            # delegated to the Python oracle.  Preserve every completed
            # native instruction in the public count, then execute and count
            # the one pending fallback instruction.  This deliberately runs
            # outside the native control-string handler so callback errors
            # propagate unchanged.
            try:
                continuation_cycles = self._step_python_fallback()
            except TrapError as error:
                cancelled = self._last_python_fallback_cancelled
                self._last_python_fallback_cancelled = False
                if cancelled:
                    return CoreRunStats(
                        result.steps_executed,
                        result.total_cycles,
                        0,
                    )
                self._annotate_batch_trap(error, result)
                raise
            cancelled = self._last_python_fallback_cancelled
            self._last_python_fallback_cancelled = False
            if cancelled:
                return CoreRunStats(
                    result.steps_executed,
                    result.total_cycles,
                    0,
                )
            return CoreRunStats(
                result.steps_executed + 1,
                result.total_cycles + continuation_cycles,
                0,
            )
        if result.stop_reason == 5:
            try:
                continuation_cycles = self._finish_trap(result.trap_id)
            except TrapError as error:
                self._annotate_batch_trap(error, result)
                raise
            return CoreRunStats(
                result.steps_executed + 1,
                result.total_cycles + continuation_cycles,
                0,
            )
        if result.stop_reason == 6:
            continuation_cycles = self._finish_reset()
            return CoreRunStats(
                result.steps_executed + 1,
                result.total_cycles + continuation_cycles,
                0,
            )
        return CoreRunStats(
            result.steps_executed,
            result.total_cycles,
            result.stop_reason,
        )

    # -- Instruction size (for SKIP) --

    def _next_instruction_size(self) -> int:
        """Peek at the next instruction to determine its byte length."""
        with self._cs._memory_use():
            # Delegate to pure-Python version
            fb = self._get_fallback()
            _sync_cs_to_py(self._cs, fb)
            fb.mem = self.mem
            fb.mem_size = self.mem_size
            return fb._next_instruction_size()

    # -- Trap delivery --

    def _trap(self, ivec_id: int):
        """Deliver a synchronous trap."""
        with self._cs._memory_use():
            return self._trap_in_memory_scope(ivec_id)

    def _trap_in_memory_scope(self, ivec_id: int):
        """Deliver a trap while excluding other users of shared mappings."""
        if self.ivt_base == 0:
            raise TrapError(ivec_id)
        saved_prev_ds = self._cs.prev_ds
        saved_prev_rs = self._cs.prev_rs
        self.push64(self.flags_pack() | (self.priv_level << 8))
        self.push64(self.pc)
        self.flag_i = 0
        self.priv_level = 0  # escalate to supervisor
        self.idle = False     # interrupt wakes CPU from idle
        self.ivec_id = ivec_id
        handler = self.mem_read64(self.ivt_base + ivec_id * 8)
        self.pc = handler
        if not self._micro_profile:
            self._cs.prev_ds = saved_prev_ds
            self._cs.prev_rs = saved_prev_rs
            if self._cs.check_stack_bounds_boundary():
                self._trap_in_memory_scope(IVEC_STACK_FAULT)

    # -- Reset --

    def _reset_state(self):
        """Reinitialize all CPU state (called by system.py boot)."""
        with self._cs._memory_use():
            self._reset_state_in_memory_scope()

    def _reset_state_in_memory_scope(self):
        """Reset architectural state inside the system one-worker scope."""
        if self._system_owner is not None:
            self._system_owner._cancel_tacc_image_stage_for_core(
                self.core_id
            )
        for i in range(32):
            self._cs.set_reg(i, 0)
        self._cs.psel = 3
        self._cs.xsel = 2
        self._cs.spsel = 15
        self._cs.dssel = 14
        self._cs.ds_floor = 0
        self._cs.ds_top = MASK64
        self._cs.rs_floor = 0
        self._cs.rs_top = MASK64
        self._cs.stk_status = 0
        self._cs.prev_ds = 0
        self._cs.prev_rs = 0
        self._cs.flag_z = self._cs.flag_c = self._cs.flag_n = self._cs.flag_v = 0
        self._cs.flag_p = self._cs.flag_g = self._cs.flag_i = self._cs.flag_s = 0
        self._cs.d_reg = 0
        self._cs.q_out = 0
        self._cs.t_reg = 0
        self._cs.sb = self._cs.sr = self._cs.sc = 0
        self._cs.sw = 1
        self._cs.tmode = self._cs.tctrl = 0
        self._cs.tsrc0 = self._cs.tsrc1 = self._cs.tdst = 0
        for i in range(4):
            self._cs.set_acc(i, 0)
        self._cs.tacc_reset()
        self._cs.tstride_r = 0
        self.tstride_c = 0
        self._cs.ttile_h = 8
        self._cs.ttile_w = 8
        self._cs.ivt_base = 0
        self._cs.ivec_id = 0
        self._cs.wake_ms = 0
        self.irq_ipi = False
        self._cs.halted = False
        self._cs.idle = False
        self._cs.priv_level = 0
        self._cs.mpu_base = 0
        self._cs.mpu_limit = 0
        self._cs.fpcsr = 0
        self._cs.ext_modifier = -1
        self._cs.crc_acc = 0xFFFF_FFFF
        self._cs.crc_mode = 0
        self._cs.icache_reset()
        # Clear dictionary cache
        self._cs.dict_clear()

    # -- Run (high-level loop) --

    def run(self, max_steps: int = 1_000_000) -> int:
        """Run until HALT, IDLE, or max_steps. Returns total cycles."""
        total = 0
        for _ in range(max_steps):
            with self._cs._logical_memory_use():
                if self.halted or self.idle:
                    break
                try:
                    total += self.step()
                except TrapError as e:
                    if self.ivt_base != 0:
                        # An overridden step() may raise before consuming the
                        # logical scope's native-dispatch permit.  Mask it
                        # while overridable trap continuation code runs.
                        with self._cs._memory_use():
                            self._trap(e.ivec_id)
                    else:
                        raise
        return total

    # -- Load bytes --

    def _map_regions(self) -> list:
        """The memory map's regions as (name, base, limit, buffer).

        They come in the order in which the core's scalar accesses resolve
        an address: VRAM, external memory, HBW, then Bank 0.  A region
        attached over part of Bank 0 therefore holds the bytes it covers.
        """
        regions = []
        for name, owner, base, size in (
            ("VRAM", "_vram_buf", "vram_base", "vram_size"),
            ("external", "_ext_mem_buf", "ext_mem_base", "ext_mem_size"),
            ("HBW", "_hbw_buf", "hbw_base", "hbw_size"),
        ):
            buf = getattr(self, owner, None)
            if buf is not None and getattr(self._cs, size):
                start = getattr(self._cs, base)
                regions.append(
                    (name, start, start + getattr(self._cs, size), buf))
        regions.append(("Bank 0", 0, self.mem_size, self.mem))
        return regions

    def load_bytes(self, addr: int, data: bytes | bytearray):
        """Write raw bytes into memory at the given address.

        Each byte lands where the core reads that address, so the bytes may
        run from one region into the next.  A byte outside the memory map
        raises ValueError, naming its address and the map's regions, before
        any byte is written.
        """
        regions = self._map_regions()
        chunks = []
        pos = 0
        target = u64(addr)
        while pos < len(data):
            for index, (_name, base, limit, buf) in enumerate(regions):
                if base <= target < limit:
                    break
            else:
                raise outside_map_error(
                    "load_bytes", target, len(data) - pos,
                    [region[:3] for region in regions])
            count = min(len(data) - pos, limit - target)
            # A region that resolves first takes over where it begins.
            for _name, first, _limit, _buf in regions[:index]:
                if target < first < target + count:
                    count = first - target
            chunks.append((buf, target - base, pos, count))
            pos += count
            target += count
        with self._cs._memory_use():
            for buf, offset, start, count in chunks:
                buf[offset:offset + count] = data[start:start + count]

    # -- Debug / introspection --

    def dump_regs(self) -> str:
        lines = []
        for i in range(32):
            tag = ""
            if i == self.psel: tag += " <PC"
            if i == self.xsel: tag += " <X"
            if i == self.spsel: tag += " <SP"
            lines.append(f"  R{i:<2d} = {self.regs[i]:#018x}{tag}")
        lines.append(f"  FLAGS = Z={self.flag_z} C={self.flag_c} N={self.flag_n} "
                      f"V={self.flag_v} P={self.flag_p} G={self.flag_g} "
                      f"I={self.flag_i} S={self.flag_s}")
        lines.append(f"  D = {self.d_reg:#04x}  Q = {self.q_out}  "
                      f"PSEL={self.psel} XSEL={self.xsel} SPSEL={self.spsel}")
        return "\n".join(lines)


class Megapad64Micro(Megapad64):
    """Accelerated reduced core with explicit Python-oracle boundaries.

    Core-local scalar instructions execute in C++.  Instructions whose
    semantics are cluster-shared, memory-routed, or absent from the reduced
    hardware yield transactionally to ``megapad64.Megapad64Micro``.
    """

    _micro_profile = True

    def __init__(
        self,
        mem_size: int = 1 << 20,
        core_id: int = 0,
        num_cores: int = NUM_ALL_CORES,
        *,
        _system_owner=None,
        _system_micro_index: Optional[int] = None,
    ):
        super().__init__(
            mem_size=mem_size,
            core_id=core_id,
            num_cores=num_cores,
            _system_owner=_system_owner,
            _system_micro_index=_system_micro_index,
        )
        if not self._cs.is_micro_core:
            raise RuntimeError("Megapad64Micro requires a micro-profile state")
        self._cluster = None
        self._enforce_reduced_state()

    @classmethod
    def _from_system_state(
        cls,
        owner,
        micro_index: int,
        *,
        num_cores: int,
    ) -> "Megapad64Micro":
        """Borrow one stable microcore view by its local microcore index."""
        return cls(
            mem_size=0,
            core_id=owner.full_core_count + micro_index,
            num_cores=num_cores,
            _system_owner=owner,
            _system_micro_index=micro_index,
        )

    def _enforce_reduced_state(self) -> None:
        """Keep architecturally removed local state observably absent."""
        self._cs.d_reg = 0
        self._cs.q_out = 0
        self._cs.t_reg = 0
        self._cs.tile_selftest = 0
        self._cs.tile_st_detail = 0
        self._cs.icache_enabled = 0
        self._cs.icache_hits = 0
        self._cs.icache_misses = 0

    @property
    def port_out(self):
        return None

    @port_out.setter
    def port_out(self, value):
        pass

    @property
    def port_in(self):
        return None

    @port_in.setter
    def port_in(self, value):
        pass

    def _get_fallback(self) -> _PyMegapad64Micro:
        if self._py_fallback is None:
            fallback = _PyMegapad64Micro(
                mem_size=self.mem_size,
                core_id=self.core_id,
                num_cores=self.num_cores,
            )
            original_csr_read = fallback.csr_read

            def routed_csr_read(addr, _original=original_csr_read):
                pending_getter = getattr(
                    self, "_ipi_pending_getter", None
                )
                if addr == CSR_MBOX and pending_getter is not None:
                    return pending_getter()
                return _original(addr)

            fallback.csr_read = routed_csr_read
            self._py_fallback = fallback

        fallback = self._py_fallback
        fallback._cluster = self._cluster
        fallback._irq_ipi_getter = lambda _core_id: bool(self.irq_ipi)
        fallback._irq_ipi_setter = (
            lambda _core_id, asserted: setattr(self, "irq_ipi", asserted)
        )
        fallback._ipi_send = getattr(self, "_ipi_send", fallback._ipi_send)
        fallback._ipi_ack = getattr(self, "_ipi_ack", fallback._ipi_ack)
        return fallback

    def csr_read(self, addr: int) -> int:
        """Use the reduced-core CSR oracle, including shared cluster CSRs."""
        with self._cs._memory_use():
            fallback = self._get_fallback()
            _sync_cs_to_py(self._cs, fallback)
            try:
                return fallback.csr_read(addr)
            finally:
                _sync_py_to_cs(fallback, self._cs)
                self._enforce_reduced_state()

    def csr_write(self, addr: int, val: int):
        """Use the reduced-core CSR oracle, including shared cluster CSRs."""
        with self._cs._memory_use():
            fallback = self._get_fallback()
            _sync_cs_to_py(self._cs, fallback)
            try:
                return fallback.csr_write(addr, val)
            finally:
                _sync_py_to_cs(fallback, self._cs)
                self._enforce_reduced_state()

    def _step_python_fallback_in_memory_scope(
        self,
        *,
        strict_tacc_epoch: Optional[bool] = None,
    ):
        try:
            return super()._step_python_fallback_in_memory_scope(
                strict_tacc_epoch=strict_tacc_epoch,
            )
        finally:
            # Cluster state is authoritative.  Refresh the transient native
            # CPU staging image even when the oracle raised or a callback
            # reset/disabled the cluster while the instruction was active.
            if self._cluster is not None:
                self._cluster.load_shared_engine_state(self)
            # A reduced core may disable its own cluster through SysInfo
            # during this fallback. The generic Python-to-native sync reflects
            # the instruction's pre-write running state, so reassert the reset
            # gate after synchronization.
            if self._cluster is not None and not self._cluster.enabled:
                self._cs.halted = True
                self._cs.idle = False
            self._enforce_reduced_state()

    def _trap_in_memory_scope(self, ivec_id: int):
        """Enter the reduced-core trap frame without full-core privilege."""
        if self.ivt_base == 0:
            raise TrapError(ivec_id)
        if self._cluster is not None:
            self._cluster.set_priv_level(0)
        self.priv_level = 0
        self.push64(self.flags_pack())
        self.push64(self.pc)
        self.flag_i = 0
        self.idle = False
        self.ivec_id = ivec_id
        self.pc = self.mem_read64(self.ivt_base + ivec_id * 8)

    def _reset_state_in_memory_scope(self):
        if self._cluster is not None:
            self._cluster.cancel_tacc_caller(self.core_id)
        super()._reset_state_in_memory_scope()
        self._enforce_reduced_state()

    def dump_regs(self) -> str:
        lines = []
        for i in range(16):
            tag = ""
            if i == self.psel:
                tag += " <PC"
            if i == self.xsel:
                tag += " <X"
            if i == self.spsel:
                tag += " <SP"
            lines.append(f"  R{i:<2d} = {self.regs[i]:#018x}{tag}")
        lines.append(
            f"  FLAGS = Z={self.flag_z} C={self.flag_c} "
            f"N={self.flag_n} V={self.flag_v} P={self.flag_p} "
            f"G={self.flag_g} I={self.flag_i} S={self.flag_s}"
        )
        lines.append(
            f"  PSEL={self.psel} XSEL={self.xsel} SPSEL={self.spsel}"
        )
        return "\n".join(lines)


# ── Helper proxies for list-like access ──────────────────

class _RegProxy:
    """Provides list-like access to CPUState registers."""
    __slots__ = ('_cs',)
    def __init__(self, cs): self._cs = cs
    def __getitem__(self, i):
        if isinstance(i, slice):
            return [self._cs.get_reg(j) for j in range(*i.indices(32))]
        return self._cs.get_reg(i & 0x1F)
    def __setitem__(self, i, v):
        if isinstance(i, slice):
            for j, val in zip(range(*i.indices(32)), v):
                self._cs.set_reg(j, u64(val))
        else:
            self._cs.set_reg(i & 0x1F, u64(v))
    def __len__(self): return 32
    def __iter__(self): return (self._cs.get_reg(i) for i in range(32))
    def __repr__(self): return repr(list(self))

class _AccProxy:
    __slots__ = ('_cs',)
    def __init__(self, cs): self._cs = cs
    def __getitem__(self, i): return self._cs.get_acc(i & 3)
    def __setitem__(self, i, v): self._cs.set_acc(i & 3, u64(v))
    def __len__(self): return 4
    def __iter__(self): return (self._cs.get_acc(i) for i in range(4))
    def __repr__(self): return repr(list(self))


class _TaccProxy:
    """Provide mutable bytearray-like access to native TACC storage."""

    __slots__ = ('_cs',)

    def __init__(self, cs):
        self._cs = cs

    def __getitem__(self, index):
        return self._cs.tacc[index]

    def __setitem__(self, index, value):
        image = bytearray(self._cs.tacc)
        image[index] = value
        self._cs.tacc = bytes(image)

    def __len__(self):
        return len(self._cs.tacc)

    def __iter__(self):
        return iter(self._cs.tacc)

    def __bytes__(self):
        return self._cs.tacc

    def __repr__(self):
        return repr(bytearray(self._cs.tacc))


class _PortOutProxy:
    __slots__ = ('_cs',)
    def __init__(self, cs): self._cs = cs
    def __getitem__(self, i): return self._cs.get_port_out(i & 7)
    def __setitem__(self, i, v): pass  # read-only from Python
    def __len__(self): return 8
    def __iter__(self): return (self._cs.get_port_out(i) for i in range(8))
    def __repr__(self): return repr(list(self))

class _PortInProxy:
    __slots__ = ('_cs',)
    def __init__(self, cs): self._cs = cs
    def __getitem__(self, i): return self._cs.get_port_in(i & 7)
    def __setitem__(self, i, v): self._cs.set_port_in(i & 7, u64(v))
    def __len__(self): return 8
    def __repr__(self): return repr([self._cs.get_port_in(i) for i in range(8)])

# ── State sync helpers ───────────────────────────────────

def _sync_cs_to_py(cs, py_cpu: _PyMegapad64):
    """Copy C++ CPUState → Python Megapad64 for fallback execution."""
    for i in range(32):
        py_cpu.regs[i] = cs.get_reg(i)
    py_cpu.psel = cs.psel
    py_cpu.xsel = cs.xsel
    py_cpu.spsel = cs.spsel
    py_cpu.flag_z = cs.flag_z
    py_cpu.flag_c = cs.flag_c
    py_cpu.flag_n = cs.flag_n
    py_cpu.flag_v = cs.flag_v
    py_cpu.flag_p = cs.flag_p
    py_cpu.flag_g = cs.flag_g
    py_cpu.flag_i = cs.flag_i
    py_cpu.flag_s = cs.flag_s
    py_cpu.d_reg = cs.d_reg
    py_cpu.q_out = cs.q_out
    py_cpu.t_reg = cs.t_reg
    py_cpu.sb = cs.sb
    py_cpu.sr = cs.sr
    py_cpu.sc = cs.sc
    py_cpu.sw = cs.sw
    py_cpu.tmode = cs.tmode
    py_cpu.tctrl = cs.tctrl
    py_cpu.tsrc0 = cs.tsrc0
    py_cpu.tsrc1 = cs.tsrc1
    py_cpu.tdst = cs.tdst
    for i in range(4):
        py_cpu.acc[i] = cs.get_acc(i)
    tacc_state = dict(cs.tacc_snapshot())
    py_cpu.tacc[:] = tacc_state["tacc"]
    for name in (
        "tacc_owner",
        "tacc_valid",
        "tacc_dirty",
        "tacc_format_ew",
        "tacc_format_signed",
        "tacc_busy",
        "tacc_force_pending",
        "tacc_epoch",
    ):
        setattr(py_cpu, name, tacc_state[name])
    py_cpu.ivt_base = cs.ivt_base
    py_cpu.ivec_id = cs.ivec_id
    py_cpu.trap_addr = cs.trap_addr
    py_cpu.wake_ms = cs.wake_ms
    py_cpu.ef_flags = cs.ef_flags
    py_cpu.halted = cs.halted
    py_cpu.idle = cs.idle
    py_cpu.cycle_count = cs.cycle_count
    py_cpu.tstride_r = cs.tstride_r
    py_cpu.tstride_c = cs.tstride_c
    py_cpu.ttile_h = cs.ttile_h
    py_cpu.ttile_w = cs.ttile_w
    py_cpu.perf_enable = cs.perf_enable
    py_cpu.perf_cycles = cs.perf_cycles
    py_cpu.perf_stalls = cs.perf_stalls
    py_cpu.perf_tileops = cs.perf_tileops
    py_cpu.perf_extmem = cs.perf_extmem
    py_cpu._ext_modifier = cs.ext_modifier
    py_cpu.bist_status = cs.bist_status
    py_cpu.bist_fail_addr = cs.bist_fail_addr
    py_cpu.bist_fail_data = cs.bist_fail_data
    py_cpu.tile_selftest = cs.tile_selftest
    py_cpu.tile_st_detail = cs.tile_st_detail
    py_cpu.icache_enabled = cs.icache_enabled
    py_cpu.icache_hits = cs.icache_hits
    py_cpu.icache_misses = cs.icache_misses
    cache_valid, cache_tags, cache_data = cs.icache_snapshot()
    py_cpu._icache_valid[:] = [bool(value) for value in cache_valid]
    py_cpu._icache_tags[:] = cache_tags
    py_cpu._icache_data[:] = cache_data
    py_cpu._ifetch_window_addr = None
    py_cpu.priv_level = cs.priv_level
    py_cpu.mpu_base = cs.mpu_base
    py_cpu.mpu_limit = cs.mpu_limit
    py_cpu.fpcsr = cs.fpcsr
    # EXT.CRYPTO state
    py_cpu.crc_acc = cs.crc_acc
    py_cpu.crc_mode = (
        cs.crc_mode if cs.crc_mode in _PyMegapad64._CRC_MODES else 0
    )
    py_cpu.sha_mode = cs.sha_mode
    py_cpu.sha_msglen_lo = cs.sha_msglen_lo
    py_cpu.sha_msglen_hi = cs.sha_msglen_hi
    py_cpu.gf_prime_sel = cs.gf_prime_sel

def _sync_py_to_cs(
    py_cpu: _PyMegapad64,
    cs,
    *,
    expected_tacc_epoch: Optional[int] = None,
    tacc_epoch_cancelled: bool = False,
    cancel_detached_state: bool = False,
):
    """Copy Python state into C++, or reject a stale detached TACC result.

    Returns ``True`` when an epoch change cancelled the detached operation.
    Cancellation is checked before copying any architectural field so reset
    state cannot be resurrected piecemeal.
    """
    stale_tacc_epoch = (
        tacc_epoch_cancelled
        or (
        expected_tacc_epoch is not None
        and cs.tacc_epoch != expected_tacc_epoch
        )
    )
    if stale_tacc_epoch and cancel_detached_state:
        _sync_cs_to_py(cs, py_cpu)
        return True

    for i in range(32):
        cs.set_reg(i, u64(py_cpu.regs[i]))
    cs.psel = py_cpu.psel
    cs.xsel = py_cpu.xsel
    cs.spsel = py_cpu.spsel
    cs.flag_z = py_cpu.flag_z
    cs.flag_c = py_cpu.flag_c
    cs.flag_n = py_cpu.flag_n
    cs.flag_v = py_cpu.flag_v
    cs.flag_p = py_cpu.flag_p
    cs.flag_g = py_cpu.flag_g
    cs.flag_i = py_cpu.flag_i
    cs.flag_s = py_cpu.flag_s
    cs.d_reg = py_cpu.d_reg
    cs.q_out = py_cpu.q_out
    cs.t_reg = py_cpu.t_reg
    cs.sb = py_cpu.sb
    cs.sr = py_cpu.sr
    cs.sc = py_cpu.sc
    cs.sw = py_cpu.sw
    cs.tmode = py_cpu.tmode
    cs.tctrl = py_cpu.tctrl
    cs.tsrc0 = py_cpu.tsrc0
    cs.tsrc1 = py_cpu.tsrc1
    cs.tdst = py_cpu.tdst
    for i in range(4):
        cs.set_acc(i, u64(py_cpu.acc[i]))
    live_force_pending = bool(cs.tacc_force_pending)
    if stale_tacc_epoch:
        # Generic fallbacks retain their historical architectural transport,
        # but an independently reset TACC domain still remains authoritative.
        current = dict(cs.tacc_snapshot())
        py_cpu.tacc[:] = current["tacc"]
        for name in (
            "tacc_owner",
            "tacc_valid",
            "tacc_dirty",
            "tacc_format_ew",
            "tacc_format_signed",
            "tacc_busy",
            "tacc_force_pending",
            "tacc_epoch",
        ):
            setattr(py_cpu, name, current[name])
    else:
        cs.tacc_restore({
            "tacc": bytes(py_cpu.tacc),
            "tacc_owner": py_cpu.tacc_owner,
            "tacc_valid": py_cpu.tacc_valid,
            "tacc_dirty": py_cpu.tacc_dirty,
            "tacc_format_ew": py_cpu.tacc_format_ew,
            "tacc_format_signed": py_cpu.tacc_format_signed,
            "tacc_busy": py_cpu.tacc_busy,
            "tacc_force_pending": py_cpu.tacc_force_pending,
            "tacc_epoch": py_cpu.tacc_epoch,
        })
        if (
            live_force_pending
            and expected_tacc_epoch is not None
            and cs.tacc_epoch == expected_tacc_epoch
        ):
            # A control-sideband write accepted during a detached full-core
            # fallback must win at this terminal boundary. If the Python
            # stage already consumed an inherited pending force, its epoch
            # advanced and this guard prevents a second wipe.
            cs.tacc_reset()
            current = dict(cs.tacc_snapshot())
            py_cpu.tacc[:] = current["tacc"]
            for name in (
                "tacc_owner",
                "tacc_valid",
                "tacc_dirty",
                "tacc_format_ew",
                "tacc_format_signed",
                "tacc_busy",
                "tacc_force_pending",
                "tacc_epoch",
            ):
                setattr(py_cpu, name, current[name])
    cs.ivt_base = py_cpu.ivt_base
    cs.ivec_id = py_cpu.ivec_id
    cs.trap_addr = py_cpu.trap_addr
    cs.wake_ms = py_cpu.wake_ms
    cs.ef_flags = py_cpu.ef_flags
    cs.halted = py_cpu.halted
    cs.idle = py_cpu.idle
    cs.cycle_count = py_cpu.cycle_count
    cs.tstride_r = py_cpu.tstride_r
    cs.tstride_c = py_cpu.tstride_c
    cs.ttile_h = py_cpu.ttile_h
    cs.ttile_w = py_cpu.ttile_w
    cs.perf_enable = py_cpu.perf_enable
    cs.perf_cycles = py_cpu.perf_cycles
    cs.perf_stalls = py_cpu.perf_stalls
    cs.perf_tileops = py_cpu.perf_tileops
    cs.perf_extmem = py_cpu.perf_extmem
    cs.ext_modifier = py_cpu._ext_modifier
    cs.bist_status = py_cpu.bist_status
    cs.bist_fail_addr = py_cpu.bist_fail_addr
    cs.bist_fail_data = py_cpu.bist_fail_data
    cs.tile_selftest = py_cpu.tile_selftest
    cs.tile_st_detail = py_cpu.tile_st_detail
    cs.icache_enabled = py_cpu.icache_enabled
    cs.icache_hits = py_cpu.icache_hits
    cs.icache_misses = py_cpu.icache_misses
    cs.icache_restore(
        bytes(py_cpu._icache_valid),
        py_cpu._icache_tags,
        bytes(py_cpu._icache_data),
    )
    cs.priv_level = py_cpu.priv_level
    cs.mpu_base = py_cpu.mpu_base
    cs.mpu_limit = py_cpu.mpu_limit
    cs.fpcsr = py_cpu.fpcsr
    # EXT.CRYPTO state
    cs.crc_acc = py_cpu.crc_acc
    cs.crc_mode = (
        py_cpu.crc_mode
        if py_cpu.crc_mode in _PyMegapad64._CRC_MODES
        else 0
    )
    cs.sha_mode = py_cpu.sha_mode
    cs.sha_msglen_lo = py_cpu.sha_msglen_lo
    cs.sha_msglen_hi = py_cpu.sha_msglen_hi
    cs.gf_prime_sel = py_cpu.gf_prime_sel
    return False

# ── CSR access (Python-side, matching megapad64.py) ──────

def _csr_read_py(cpu, addr: int) -> int:
    """Python-side CSR read — matches megapad64.py csr_read."""
    cs = cpu._cs
    m = {
        CSR_FLAGS: lambda: cs.flags_pack(),
        CSR_PSEL: lambda: cs.psel,
        CSR_XSEL: lambda: cs.xsel,
        CSR_SPSEL: lambda: cs.spsel,
        CSR_IVT_BASE: lambda: cs.ivt_base,
        CSR_D: lambda: cs.d_reg,
        CSR_DF: lambda: cs.flag_c,
        CSR_Q: lambda: cs.q_out,
        CSR_T: lambda: cs.t_reg,
        CSR_IE: lambda: cs.flag_i,
        CSR_PRIV: lambda: cs.priv_level,
        CSR_MPU_BASE: lambda: cs.mpu_base,
        CSR_MPU_LIMIT: lambda: cs.mpu_limit,
        CSR_FPCSR: lambda: cs.fpcsr,
        CSR_SB: lambda: cs.sb,
        CSR_SR: lambda: cs.sr,
        CSR_SC: lambda: cs.sc,
        CSR_SW: lambda: cs.sw,
        CSR_TMODE: lambda: cs.tmode,
        CSR_TCTRL: lambda: cs.tctrl,
        CSR_TSRC0: lambda: cs.tsrc0,
        CSR_TSRC1: lambda: cs.tsrc1,
        CSR_TDST: lambda: cs.tdst,
        CSR_ACC0: lambda: cs.get_acc(0),
        CSR_ACC1: lambda: cs.get_acc(1),
        CSR_ACC2: lambda: cs.get_acc(2),
        CSR_ACC3: lambda: cs.get_acc(3),
        CSR_TACC_STATUS: lambda: (
            (1 if cs.tacc_owner != TACC_OWNER_NONE else 0)
            | (
                2
                if cs.tacc_owner != TACC_OWNER_NONE
                and cs.tacc_owner == cs.core_id
                else 0
            )
            | (4 if cs.tacc_valid else 0)
            | (8 if cs.tacc_dirty else 0)
            | (16 if cs.tacc_busy else 0)
            | ((cs.tacc_format_ew & 0xF) << 5)
            | ((cs.tacc_format_signed & 1) << 9)
            | (0x400 if cs.tacc_force_pending else 0)
            | ((cs.tacc_owner & 0x1F) << 16)
        ),
        CSR_TACC_CTL: lambda: 0,
        CSR_COREID: lambda: cs.core_id,
        CSR_NCORES: lambda: cs.num_cores,
        CSR_MBOX: lambda: cs.ipi_pending_mask(),
        CSR_IPIACK: lambda: 0,
        CSR_IVEC_ID: lambda: cs.ivec_id,
        CSR_TRAP_ADDR: lambda: cs.trap_addr,
        CSR_WAKE_MS: lambda: 0 if cs.is_micro_core else cs.wake_ms,
        CSR_DS_FLOOR: lambda: 0 if cs.is_micro_core else cs.ds_floor,
        CSR_DS_TOP: lambda: 0 if cs.is_micro_core else cs.ds_top,
        CSR_RS_FLOOR: lambda: 0 if cs.is_micro_core else cs.rs_floor,
        CSR_RS_TOP: lambda: 0 if cs.is_micro_core else cs.rs_top,
        CSR_STK_STATUS: lambda: 0 if cs.is_micro_core else cs.stk_status,
        CSR_DSSEL: lambda: 0 if cs.is_micro_core else cs.dssel,
        CSR_MEGAPAD_SZ: lambda: 64,
        CSR_CPUID: lambda: 0x4D503634,
        CSR_TSTRIDE_R: lambda: cs.tstride_r,
        CSR_TSTRIDE_C: lambda: cs.tstride_c,
        CSR_TTILE_H: lambda: cs.ttile_h,
        CSR_TTILE_W: lambda: cs.ttile_w,
        CSR_BIST_STATUS: lambda: cs.bist_status,
        CSR_BIST_FAIL_ADDR: lambda: cs.bist_fail_addr,
        CSR_BIST_FAIL_DATA: lambda: cs.bist_fail_data,
        CSR_TILE_SELFTEST: lambda: cs.tile_selftest,
        CSR_TILE_ST_DETAIL: lambda: cs.tile_st_detail,
        CSR_PERF_CYCLES: lambda: cs.perf_cycles,
        CSR_PERF_STALLS: lambda: cs.perf_stalls,
        CSR_PERF_TILEOPS: lambda: cs.perf_tileops,
        CSR_PERF_EXTMEM: lambda: cs.perf_extmem,
        CSR_PERF_CTRL: lambda: cs.perf_enable,
        CSR_ICACHE_CTRL: lambda: cs.icache_enabled,
        CSR_ICACHE_HITS: lambda: cs.icache_hits,
        CSR_ICACHE_MISSES: lambda: cs.icache_misses,
        CSR_CRC_ACC: lambda: cs.crc_acc,
        CSR_CRC_MODE: lambda: cs.crc_mode,
        CSR_SHA_MODE: lambda: cs.sha_mode,
        CSR_SHA_MSGLEN: lambda: cs.sha_msglen_lo,
        CSR_SHA_MSGLEN_HI: lambda: cs.sha_msglen_hi,
    }
    fn = m.get(addr)
    return fn() if fn else 0

def _csr_write_py(cpu, addr: int, val: int):
    """Python-side CSR write — matches megapad64.py csr_write."""
    cs = cpu._cs
    if addr == CSR_FLAGS:     cs.flags_unpack(val & 0xFF)
    elif addr == CSR_PSEL:    cs.psel = val & 0x1F
    elif addr == CSR_XSEL:    cs.xsel = val & 0x1F
    elif addr == CSR_SPSEL:   cs.spsel = val & 0x1F
    elif addr == CSR_IVT_BASE: cs.ivt_base = val
    elif addr == CSR_D:       cs.d_reg = val & 0xFF
    elif addr == CSR_DF:      cs.flag_c = val & 1
    elif addr == CSR_Q:       cs.q_out = val & 1
    elif addr == CSR_T:       cs.t_reg = val & 0xFF
    elif addr == CSR_IE:      cs.flag_i = val & 1
    elif addr == CSR_PRIV:    cs.priv_level = val & 1
    elif addr == CSR_MPU_BASE: cs.mpu_base = val
    elif addr == CSR_MPU_LIMIT: cs.mpu_limit = val
    elif addr == CSR_FPCSR:   cs.fpcsr = val & FPCSR_WRITE_MASK
    elif addr == CSR_SB:      cs.sb = val
    elif addr == CSR_SR:      cs.sr = val
    elif addr == CSR_SC:      cs.sc = val
    elif addr == CSR_SW:      cs.sw = val
    elif addr == CSR_TMODE:   cs.tmode = val & TMODE_WRITE_MASK
    elif addr == CSR_TCTRL:   cs.tctrl = val & TCTRL_WRITE_MASK
    elif addr == CSR_TSRC0:   cs.tsrc0 = val
    elif addr == CSR_TSRC1:   cs.tsrc1 = val
    elif addr == CSR_TDST:    cs.tdst = val
    elif addr == CSR_ACC0:    cs.set_acc(0, val)
    elif addr == CSR_ACC1:    cs.set_acc(1, val)
    elif addr == CSR_ACC2:    cs.set_acc(2, val)
    elif addr == CSR_ACC3:    cs.set_acc(3, val)
    elif addr == CSR_TACC_CTL:
        if val & 1:
            if cs.priv_level != 0:
                raise TrapError(
                    IVEC_PRIV_FAULT,
                    "TACC force-release requires supervisor privilege",
                )
            if cs.tacc_busy:
                cs.tacc_force_pending = True
            else:
                cs.tacc_reset()
    elif addr == CSR_MBOX:    cs.ipi_send(val)
    elif addr == CSR_IPIACK:  cs.ipi_ack(val)
    elif addr == CSR_WAKE_MS:
        if not cs.is_micro_core:
            cs.wake_ms = u64(val)
    elif addr == CSR_DS_FLOOR:
        if not cs.is_micro_core:
            cs.ds_floor = u64(val)
    elif addr == CSR_DS_TOP:
        if not cs.is_micro_core:
            cs.ds_top = u64(val)
    elif addr == CSR_RS_FLOOR:
        if not cs.is_micro_core:
            cs.rs_floor = u64(val)
    elif addr == CSR_RS_TOP:
        if not cs.is_micro_core:
            cs.rs_top = u64(val)
    elif addr == CSR_STK_STATUS:
        pass
    elif addr == CSR_DSSEL:
        if not cs.is_micro_core:
            cs.dssel = val & 0x1F
    elif addr == CSR_TSTRIDE_R: cs.tstride_r = val
    elif addr == CSR_TSTRIDE_C: cs.tstride_c = val
    elif addr == CSR_TTILE_H: cs.ttile_h = val
    elif addr == CSR_TTILE_W: cs.ttile_w = val
    elif addr == CSR_BIST_CMD:
        if val in (1, 2): cs.bist_status = 2
    elif addr == CSR_TILE_SELFTEST:
        if val == 1:
            cs.tile_selftest = 2
            cs.tile_st_detail = 0
    elif addr == CSR_PERF_CTRL:
        cs.perf_enable = val & 1
        if val & 2:
            cs.perf_cycles = 0; cs.perf_stalls = 0
            cs.perf_tileops = 0; cs.perf_extmem = 0
    elif addr == CSR_ICACHE_CTRL:
        cs.icache_control_write(val)
    elif addr == CSR_CRC_ACC:
        cs.crc_acc = u64(val)
    elif addr == CSR_CRC_MODE:
        cs.crc_mode = val if val in _PyMegapad64._CRC_MODES else 0
    elif addr == CSR_SHA_MODE:
        cs.sha_mode = val & 0x03
    elif addr == CSR_SHA_MSGLEN:
        cs.sha_msglen_lo = u64(val)
    elif addr == CSR_SHA_MSGLEN_HI:
        cs.sha_msglen_hi = u64(val)

# Pure-Python backend kept as _PyMegapad64 for ISA reference tests
# and MEX fallback only — not used as main Megapad64.
