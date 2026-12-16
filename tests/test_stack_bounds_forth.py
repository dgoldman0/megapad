# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Forth-level hardware stack-bounds tests on the accelerated MegaPad emulator.

Covers DESIGN.md section 7.1 for BIOS and KDOS:
- Initial bounds and STACK-BOUNDS@ / STACK-FLOOR! / STACK-FAULT-BASE words
- Pre-heap DS_FLOOR tracking HERE via Bank-0 dictionary preflight
- Raw BIOS reporting and recovery for -3, -4, -5, -6
- KDOS CATCH catching -3, -4, -5 at caller depth while -6 reports and recovers
- Background slot bounds (32 usable cells above 16-cell reserve) and DEPTH
- Worker core bounds, DEPTH, fault reporting, and recovery for subsequent jobs
- KDOS Bank-0 heap floor tracking across ALLOCATE / FREE / RESIZE and .HEAP
- FSLOAD RS_FLOOR raise/restore and live-worker buffer cap
- Reserve pin: zero bytes below FLOOR - 128 touched on fault paths
"""

from __future__ import annotations

import os
import struct
import tempfile
import pytest

from asm import assemble
from diskutil import MP64FS, FTYPE_DATA
from emulator.system import MegapadSystem
from emulator.accel_wrapper import (
    CSR_DS_FLOOR,
    CSR_DS_TOP,
    CSR_RS_FLOOR,
    CSR_RS_TOP,
    CSR_STK_STATUS,
    CSR_DSSEL,
)

PROJECT_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
BIOS_PATH = os.path.join(PROJECT_ROOT, "bios.asm")
KDOS_PATH = os.path.join(PROJECT_ROOT, "kdos.f")

STACK_RESERVE = 128

_BIOS_CACHE: tuple[bytes, dict[str, int]] | None = None
_KDOS_LINES: list[str] | None = None
_KDOS_SNAPSHOTS: dict[tuple[int, int], tuple[bytes, list[dict]]] = {}

_CPU_SNAP_FIELDS = (
    "psel", "xsel", "spsel", "dssel",
    "ds_floor", "ds_top", "rs_floor", "rs_top", "stk_status",
    "flag_z", "flag_c", "flag_n", "flag_v",
    "flag_p", "flag_g", "flag_i", "flag_s",
    "d_reg", "q_out", "t_reg",
    "ivt_base", "ivec_id", "trap_addr", "wake_ms",
    "halted", "idle", "cycle_count", "_ext_modifier",
)


def _save_cpu(cpu) -> dict:
    st = {k: getattr(cpu, k) for k in _CPU_SNAP_FIELDS} | {"regs": list(cpu.regs)}
    if cpu.core_id == 0:
        st["uart_control"] = cpu._cs.uart_read8(3)
    return st


def _restore_cpu(cpu, state: dict) -> None:
    cpu.regs[:] = state["regs"]
    for k in _CPU_SNAP_FIELDS:
        setattr(cpu, k, state[k])
    if "uart_control" in state:
        cpu._cs.uart_write8(3, state["uart_control"])


def _get_bios() -> tuple[bytes, dict[str, int]]:
    global _BIOS_CACHE
    if _BIOS_CACHE is None:
        labels: dict[str, int] = {}
        with open(BIOS_PATH, "r", encoding="utf-8") as f:
            code = bytes(assemble(f.read(), labels_out=labels))
        _BIOS_CACHE = (code, labels)
    return _BIOS_CACHE


def _get_kdos_lines() -> list[str]:
    global _KDOS_LINES
    if _KDOS_LINES is None:
        lines: list[str] = []
        with open(KDOS_PATH, "r", encoding="utf-8") as f:
            for raw in f:
                s = raw.strip()
                if not s or s.startswith("\\"):
                    continue
                lines.append(s)
        _KDOS_LINES = lines
    return _KDOS_LINES


def _next_line_chunk(data: bytes, pos: int) -> bytes:
    nl = data.find(b"\n", pos)
    return data[pos:nl + 1] if nl >= 0 else data[pos:]


def _capture_uart(sys_obj: MegapadSystem) -> bytearray:
    buf = bytearray()
    sys_obj.uart.on_tx = lambda b: buf.append(b)
    return buf


def _uart_text(buf: bytearray) -> str:
    return buf.decode("latin-1", errors="replace")


def _boot_system(
    *,
    ram_kib: int = 1024,
    num_cores: int = 1,
    storage_image: str | None = None,
    ext_mem_mib: int = 0,
) -> tuple[MegapadSystem, bytearray, dict[str, int]]:
    code, labels = _get_bios()
    sys_obj = MegapadSystem(
        ram_size=ram_kib * 1024,
        num_cores=num_cores,
        storage_image=storage_image,
        ext_mem_size=ext_mem_mib * (1 << 20),
    )
    buf = _capture_uart(sys_obj)
    sys_obj.load_binary(0, code)
    sys_obj.boot()
    # Run until BIOS prompt idle
    booted = 0
    while booted < 2_000_000:
        if sys_obj.cpu.halted or sys_obj.cpu.idle:
            break
        n = sys_obj.run_batch(min(100_000, 2_000_000 - booted))
        booted += max(n, 1)
    return sys_obj, buf, labels


def _run_forth(
    sys_obj: MegapadSystem,
    buf: bytearray,
    lines: list[str],
    *,
    max_steps: int = 20_000_000,
    append_bye: bool = True,
) -> str:
    start = len(buf)
    payload = "\n".join(lines) + ("\nBYE\n" if append_bye else "\n")
    data = payload.encode("utf-8")
    pos = 0
    total = 0
    while total < max_steps:
        if sys_obj.cpu.halted:
            break
        if sys_obj.cpu.idle and not sys_obj.uart.has_rx_data:
            if pos < len(data):
                chunk = _next_line_chunk(data, pos)
                sys_obj.uart.inject_input(chunk)
                pos += len(chunk)
                continue
            if not append_bye:
                break
        n = sys_obj.run_batch(min(100_000, max_steps - total))
        if n == 0 and sys_obj.cpu.idle and pos >= len(data):
            break
        total += max(n, 1)
    return _uart_text(buf[start:])


def _read_stack_fault_record(
    sys_obj: MegapadSystem,
    labels: dict[str, int],
) -> tuple[int, list[dict[str, int]]]:
    assert "var_stack_fault_base" in labels, "BIOS missing var_stack_fault_base"
    base = sys_obj.cpu.mem_read64(labels["var_stack_fault_base"])
    assert base != 0
    num_full = sys_obj.cpu.mem_read64(base)
    entries = []
    for core_idx in range(num_full):
        off = base + 8 + core_idx * 32
        count = sys_obj.cpu.mem_read64(off)
        raw_code = sys_obj.cpu.mem_read64(off + 8)
        code = raw_code - (1 << 64) if raw_code >= (1 << 63) else raw_code
        addr = sys_obj.cpu.mem_read64(off + 16)
        pc = sys_obj.cpu.mem_read64(off + 24)
        entries.append({"count": count, "code": code, "addr": addr, "pc": pc})
    return num_full, entries


def _boot_kdos(
    *,
    ram_kib: int = 1024,
    num_cores: int = 1,
    storage_image: str | None = None,
) -> tuple[MegapadSystem, bytearray, dict[str, int]]:
    code, labels = _get_bios()
    key = (ram_kib, num_cores)
    if storage_image is None and key in _KDOS_SNAPSHOTS:
        mem_bytes, core_states = _KDOS_SNAPSHOTS[key]
        sys_obj = MegapadSystem(ram_size=ram_kib * 1024, num_cores=num_cores)
        buf = _capture_uart(sys_obj)
        sys_obj.cpu.mem[:len(mem_bytes)] = mem_bytes
        for cpu, st in zip(sys_obj.cores, core_states):
            _restore_cpu(cpu, st)
        r19 = sys_obj.cpu.regs[19]
        if r19 and r19 < len(mem_bytes):
            sys_obj.uart._tx_ring_base = r19
        return sys_obj, buf, labels
    sys_obj, buf, labels = _boot_system(
        ram_kib=ram_kib,
        num_cores=num_cores,
        storage_image=storage_image,
    )
    out = _run_forth(
        sys_obj,
        buf,
        _get_kdos_lines(),
        max_steps=400_000_000,
        append_bye=False,
    )
    assert "KDOS" in out, f"KDOS failed to boot: {out[-500:]}"
    if storage_image is None:
        _KDOS_SNAPSHOTS[key] = (
            bytes(sys_obj.cpu.mem),
            [_save_cpu(c) for c in sys_obj.cores],
        )
    return sys_obj, buf, labels


# ---------------------------------------------------------------------------
# 1. BIOS initial bounds, words, and pre-heap HERE tracking
# ---------------------------------------------------------------------------

def test_bios_initial_bounds_and_words() -> None:
    sys_obj, buf, labels = _boot_system(ram_kib=256, num_cores=1)
    T = 256 * 1024
    cpu = sys_obj.cpu
    assert cpu.csr_read(CSR_DSSEL) == 14
    assert cpu.csr_read(CSR_DS_TOP) == T // 2
    assert cpu.csr_read(CSR_RS_TOP) == T
    assert cpu.csr_read(CSR_RS_FLOOR) == T // 2 + STACK_RESERVE
    assert cpu.csr_read(CSR_STK_STATUS) == 0

    num_full, entries = _read_stack_fault_record(sys_obj, labels)
    assert num_full == 1
    assert entries == [{"count": 0, "code": 0, "addr": 0, "pc": 0}]

    out = _run_forth(
        sys_obj,
        buf,
        [
            'HERE ." [H " . ." ]"',
            'STACK-BOUNDS@ ." [B " . . . . ." ]"',
            'STACK-FAULT-BASE ." [R " . ." ]"',
        ],
    )
    assert "? (not found)" not in out
    assert f"[B {T} {T // 2 + STACK_RESERVE} {T // 2} " in out


def test_bios_multicore_initial_bounds() -> None:
    sys_obj, buf, labels = _boot_system(ram_kib=1024, num_cores=2)
    T = 1024 * 1024
    c0, c1 = sys_obj.cores[0], sys_obj.cores[1]
    assert c0.csr_read(CSR_DS_TOP) == T // 2
    assert c0.csr_read(CSR_RS_TOP) == T
    assert c0.csr_read(CSR_RS_FLOOR) == T - 0x10000 + STACK_RESERVE
    # Worker 1 zone top Z = T - 0x10000
    z1 = T - 0x10000
    assert c1.csr_read(CSR_DS_FLOOR) == z1 - 0x10000 + STACK_RESERVE
    assert c1.csr_read(CSR_DS_TOP) == z1 - 0x8000
    assert c1.csr_read(CSR_RS_FLOOR) == z1 - 0x8000 + STACK_RESERVE
    assert c1.csr_read(CSR_RS_TOP) == z1
    num_full, entries = _read_stack_fault_record(sys_obj, labels)
    assert num_full == 2
    assert all(e["count"] == 0 for e in entries)


def test_bios_pre_heap_floor_tracks_here() -> None:
    sys_obj, buf, labels = _boot_system(ram_kib=256, num_cores=1)
    floor_before = sys_obj.cpu.csr_read(CSR_DS_FLOOR)
    out = _run_forth(
        sys_obj,
        buf,
        [
            "4096 ALLOT",
            'HERE ." [H " . ." ]"',
            'STACK-BOUNDS@ DROP DROP DROP ." [F " . ." ]"',
        ],
    )
    assert "? (not found)" not in out
    floor_after = sys_obj.cpu.csr_read(CSR_DS_FLOOR)
    assert floor_after >= floor_before + 4096


# ---------------------------------------------------------------------------
# 2. Raw BIOS stack faults (-3, -4, -5, -6) report, record, and recover
# ---------------------------------------------------------------------------

def test_bios_raw_stack_faults_report_record_and_recover() -> None:
    sys_obj, buf, labels = _boot_system(ram_kib=256, num_cores=1)
    out = _run_forth(
        sys_obj,
        buf,
        [
            "DROP",
            '99 ." [AFTER-U " . ." ]"',
            ": BLOW-DS  BEGIN 1 AGAIN ;",
            "BLOW-DS",
            '88 ." [AFTER-O " . ." ]"',
            ": BLOW-RS  RECURSE ;",
            "BLOW-RS",
            '77 ." [AFTER-RO " . ." ]"',
            ": POP-RS  BEGIN R> DROP AGAIN ;",
            "POP-RS",
            '66 ." [AFTER-RU " . ." ]"',
        ],
        max_steps=4_000_000,
    )
    assert "*** DATA STACK UNDERFLOW @" in out
    assert "[AFTER-U 99 ]" in out
    assert "*** DATA STACK OVERFLOW @" in out
    assert "[AFTER-O 88 ]" in out
    assert "*** RETURN STACK OVERFLOW @" in out
    assert "[AFTER-RO 77 ]" in out
    assert "*** RETURN STACK UNDERFLOW @" in out
    assert "[AFTER-RU 66 ]" in out
    assert "Stack underflow" not in out
    assert "Stack overflow" not in out
    assert "Return stack overflow" not in out

    num_full, entries = _read_stack_fault_record(sys_obj, labels)
    assert num_full == 1
    assert entries[0]["count"] == 4
    assert entries[0]["code"] == -4
    assert entries[0]["addr"] == (256 * 1024 // 2) + 8
    assert entries[0]["pc"] != 0


# ---------------------------------------------------------------------------
# 3. KDOS CATCH (-3, -4, -5 caught; -6 reports & recovers), record, heap floor
# ---------------------------------------------------------------------------

def test_kdos_catch_heap_floor_and_record() -> None:
    sys_obj, buf, labels = _boot_kdos(ram_kib=1024, num_cores=1)
    num_full, entries = _read_stack_fault_record(sys_obj, labels)
    assert entries[0]["count"] == 0, f"KDOS boot had unexpected stack fault: {entries}"

    out = _run_forth(
        sys_obj,
        buf,
        [
            # Verify HEAP-CHECK is removed and .HEAP shows floor=
            '[DEFINED] HEAP-CHECK ." [HC " . ." ]"',
            ".HEAP",
            # Verify STACK-FAULT-RECORD matches STACK-FAULT-BASE
            'STACK-FAULT-RECORD STACK-FAULT-BASE = ." [REC-EQ " . ." ]"',
            # Verify Bank-0 heap floor rises on alloc and drops back on free
            'HEAP-SETUP',
            'STACK-BOUNDS@ DROP DROP DROP CONSTANT _F0',
            '16384 (BANK0-ALLOCATE) DROP CONSTANT _A1',
            'STACK-BOUNDS@ DROP DROP DROP CONSTANT _F1',
            '_A1 (BANK0-FREE)',
            'STACK-BOUNDS@ DROP DROP DROP CONSTANT _F2',
            '_F1 _F0 - ." [FDELTA " . ." ]"',
            '_F2 _F0 = ." [FREST " . ." ]"',
            # Catch -3 (DS overflow) at caller depth 2
            ": BLOW-DS  BEGIN 1 AGAIN ;",
            '11 22 \' BLOW-DS CATCH ." [C3 " . DEPTH . ." ]"',
            "2DROP",
            # Catch -4 (DS underflow) on empty stack
            '\' DROP CATCH ." [C4 " . DEPTH . ." ]"',
            # Catch -5 (RS overflow) at caller depth 1
            ": BLOW-RS  RECURSE ;",
            '33 \' BLOW-RS CATCH ." [C5 " . DEPTH . ." ]"',
            "DROP",
            # -6 (RS underflow) MUST NOT be caught by CATCH — BIOS prints & recovers
            ": POP-RS  BEGIN R> DROP AGAIN ;",
            '\' POP-RS CATCH ." [C6" ." -CAUGHT]"',
            '44 ." [AFTER-C6 " . DEPTH . ." ]"',
        ],
        max_steps=6_000_000,
    )
    assert "[HC 0 ]" in out
    assert "floor=" in out
    assert "[REC-EQ -1 ]" in out
    assert "[FDELTA 16408 ]" in out  # 16384 + 24 (/ALLOC-HDR)
    assert "[FREST -1 ]" in out
    assert "[C3 -3 2 ]" in out
    assert "[C4 -4 0 ]" in out
    assert "[C5 -5 1 ]" in out
    assert "[C6-CAUGHT]" not in out
    assert "*** RETURN STACK UNDERFLOW @" in out
    assert "[AFTER-C6 44 0 ]" in out

    # Even though CATCH caught -3, -4, -5, BIOS recorded all 4 stack faults!
    _, entries = _read_stack_fault_record(sys_obj, labels)
    assert entries[0]["count"] == 4
    assert entries[0]["code"] == -3


# ---------------------------------------------------------------------------
# 4. Background slot bounds (32 usable cells) and accurate DEPTH
# ---------------------------------------------------------------------------

def test_kdos_slot_depth_and_overflow() -> None:
    sys_obj, buf, labels = _boot_kdos(ram_kib=1024, num_cores=1)
    out = _run_forth(
        sys_obj,
        buf,
        [
            "VARIABLE _SD  -1 _SD !",
            "VARIABLE _SC  0 _SC !",
            ": _SLOT-DEPTH-JOB  10 20 30 DEPTH _SD ! 2DROP DROP TASK-YIELD ;",
            "' _SLOT-DEPTH-JOB BACKGROUND PAUSE",
            '_SD @ ." [SD " . ." ]"',
            "1 TASK-STOP",
            ": _SLOT-BLOW  40 0 DO I LOOP ;",
            ": _SLOT-CATCH-JOB  ['] _SLOT-BLOW CATCH _SC ! TASK-YIELD ;",
            "' _SLOT-CATCH-JOB BACKGROUND PAUSE",
            '_SC @ ." [SC " . ." ]"',
            '55 ." [FG-OK " . ." ]"',
        ],
        max_steps=4_000_000,
    )
    assert "[SD 3 ]" in out
    assert "[SC -3 ]" in out
    assert "[FG-OK 55 ]" in out
    _, entries = _read_stack_fault_record(sys_obj, labels)
    assert entries[0]["count"] == 1
    assert entries[0]["code"] == -3


# ---------------------------------------------------------------------------
# 5. Worker core bounds, DEPTH, fault reporting, and recovery for next job
# ---------------------------------------------------------------------------

def test_kdos_worker_depth_overflow_and_next_job() -> None:
    sys_obj, buf, labels = _boot_kdos(ram_kib=1024, num_cores=2)
    out = _run_forth(
        sys_obj,
        buf,
        [
            "VARIABLE _WD  -1 _WD !",
            "VARIABLE _W2  0 _W2 !",
            ": _W-DEPTH  1 2 3 4 DEPTH _WD ! 2DROP 2DROP ;",
            "' _W-DEPTH 1 CORE-RUN  1 CORE-WAIT",
            '_WD @ ." [WD " . ." ]"',
            ": _W-BLOW  BEGIN 1 AGAIN ;",
            "' _W-BLOW 1 CORE-RUN  1 CORE-WAIT",
            ": _W-OK  1234 _W2 ! ;",
            "' _W-OK 1 CORE-RUN  1 CORE-WAIT",
            '_W2 @ ." [W2 " . ." ]"',
        ],
        max_steps=4_000_000,
    )
    assert "[WD 4 ]" in out
    assert "*** DATA STACK OVERFLOW @" in out
    assert "CORE=01" in out
    assert "[W2 1234 ]" in out
    num_full, entries = _read_stack_fault_record(sys_obj, labels)
    assert num_full == 2
    assert entries[0]["count"] == 0
    assert entries[1]["count"] == 1
    assert entries[1]["code"] == -3


# ---------------------------------------------------------------------------
# 6. FSLOAD RS_FLOOR raise/restore and reserve pin (16 cells untouched below)
# ---------------------------------------------------------------------------

def test_fsload_raises_rs_floor_and_restores() -> None:
    fs = MP64FS(total_sectors=512)
    fs.format()
    # A 16 KiB script that inspects its own RS_FLOOR during FSLOAD!
    filler = b"\\ " + (b"x" * 60) + b"\n"
    script = (
        filler * 250
        + b'STACK-BOUNDS@ DROP NIP NIP ." [IN-FSLOAD-RSF " . ." ]"\n'
    )
    fs.inject_file("checkrs.f", script, ftype=FTYPE_DATA)
    with tempfile.NamedTemporaryFile(suffix=".img", delete=False) as f:
        img_path = f.name
        fs.save(img_path)
    try:
        sys_obj, buf, _ = _boot_system(ram_kib=256, num_cores=1, storage_image=img_path)
        T = 256 * 1024
        rs_floor_before = sys_obj.cpu.csr_read(CSR_RS_FLOOR)
        assert rs_floor_before == T // 2 + STACK_RESERVE
        sectors = (len(script) + 511) // 512
        expected_in_fsload = T // 2 + sectors * 512 + STACK_RESERVE
        out = _run_forth(
            sys_obj,
            buf,
            [
                "FSLOAD checkrs.f",
                'STACK-BOUNDS@ DROP NIP NIP ." [POST-FSLOAD-RSF " . ." ]"',
            ],
            max_steps=8_000_000,
        )
        assert f"[IN-FSLOAD-RSF {expected_in_fsload} ]" in out
        assert f"[POST-FSLOAD-RSF {rs_floor_before} ]" in out
    finally:
        os.unlink(img_path)


def test_stack_reserve_pin_untouched_below_floor_minus_reserve() -> None:
    """Pin Decision 2: fault paths for -3 and -5 never touch below FLOOR - 128."""
    sys_obj, buf, labels = _boot_kdos(ram_kib=1024, num_cores=1)
    # Allocate a safe scratch range or use the current free space below DS_FLOOR / RS_FLOOR:
    # Set a known tight DS_FLOOR and check [DS_FLOOR - 256, DS_FLOOR - 128) and
    # [RS_FLOOR - 256, RS_FLOOR - 128) after -3 (caught + uncaught) and -5 (caught + uncaught).
    cpu = sys_obj.cpu
    ds_floor = cpu.csr_read(CSR_DS_FLOOR)
    rs_floor = cpu.csr_read(CSR_RS_FLOOR)
    # Give DS a tight temporary floor inside the free heap area (well above live heap)
    test_ds_floor = (cpu.csr_read(CSR_DS_TOP) - 4096) & ~7
    assert test_ds_floor - 256 > ds_floor
    sentinel = struct.pack("<Q", 0xA5A5A5A55A5A5A5A) * 16  # 128 bytes below reserve

    # Guard zone just below [test_ds_floor - 128, test_ds_floor)
    ds_guard_lo = test_ds_floor - 256
    ds_guard_hi = test_ds_floor - STACK_RESERVE
    # Guard zone just below [rs_floor - 128, rs_floor) (note rs_floor = T/2 + 128 -> rs_floor - 128 = T/2)
    # Raise RS_FLOOR via var_fg_rs_floor? Better: use a tight RS_FLOOR well above T/2 so guard sits cleanly in free space!
    test_rs_floor = (cpu.csr_read(CSR_RS_TOP) - 4096) & ~7
    rs_guard_lo = test_rs_floor - 256
    rs_guard_hi = test_rs_floor - STACK_RESERVE

    # Install test floors in foreground record + live CSRs
    cpu.mem_write64(labels["var_fg_ds_floor"], test_ds_floor)
    cpu.csr_write(CSR_DS_FLOOR, test_ds_floor)
    cpu.mem_write64(labels["var_fg_rs_floor"], test_rs_floor)
    cpu.mem_write64(labels["var_fg_rs_floor_base"], test_rs_floor)
    cpu.csr_write(CSR_RS_FLOOR, test_rs_floor)

    cpu.mem[ds_guard_lo:ds_guard_hi] = sentinel
    cpu.mem[rs_guard_lo:rs_guard_hi] = sentinel

    out = _run_forth(
        sys_obj,
        buf,
        [
            ": BLOW-DS  BEGIN 1 AGAIN ;",
            ": BLOW-RS  RECURSE ;",
            '\' BLOW-DS CATCH ." [P3 " . ." ]"',
            '\' BLOW-RS CATCH ." [P5 " . ." ]"',
            "BLOW-DS",
            "BLOW-RS",
            '111 ." [PIN-DONE " . ." ]"',
        ],
        max_steps=4_000_000,
    )
    assert "[P3 -3 ]" in out
    assert "[P5 -5 ]" in out
    assert "[PIN-DONE 111 ]" in out
    assert bytes(cpu.mem[ds_guard_lo:ds_guard_hi]) == sentinel, (
        "DS fault path wrote below DS_FLOOR - STACK_RESERVE!"
    )
    assert bytes(cpu.mem[rs_guard_lo:rs_guard_hi]) == sentinel, (
        "RS fault path wrote below RS_FLOOR - STACK_RESERVE!"
    )


def test_kdos_bank0_resize_floor_and_alloc_guard() -> None:
    """(BANK0-RESIZE) updates DS_FLOOR on grow/shrink; (BANK0-ALLOCATE) guards SP."""
    sys_obj, buf, labels = _boot_kdos(ram_kib=1024, num_cores=1)
    out = _run_forth(
        sys_obj,
        buf,
        [
            "HEAP-SETUP",
            "STACK-BOUNDS@ DROP DROP DROP CONSTANT _RF0",
            "4096 (BANK0-ALLOCATE) DROP CONSTANT _RA",
            "STACK-BOUNDS@ DROP DROP DROP CONSTANT _RF1",
            "_RA 12288 (BANK0-RESIZE) DROP CONSTANT _RA2",
            "STACK-BOUNDS@ DROP DROP DROP CONSTANT _RF2",
            "_RA2 2048 (BANK0-RESIZE) DROP CONSTANT _RA3",
            "STACK-BOUNDS@ DROP DROP DROP CONSTANT _RF3",
            "_RA3 (BANK0-FREE)",
            "STACK-BOUNDS@ DROP DROP DROP CONSTANT _RF4",
            '_RF1 _RF0 - ." [D1 " . ." ]"',
            '_RF2 _RF1 - ." [D2 " . ." ]"',
            '_RF2 _RF3 - ." [D3 " . ." ]"',
            '_RF4 _RF0 = ." [REST " . ." ]"',
        ],
        max_steps=6_000_000,
    )
    assert "[D1 4120 ]" in out   # 4096 + 24 (/ALLOC-HDR)
    assert "[D2 8192 ]" in out   # grew from 4096 -> 12288 in place
    assert "[D3 10240 ]" in out  # shrunk from 12288 -> 2048
    assert "[REST -1 ]" in out
    _, entries = _read_stack_fault_record(sys_obj, labels)
    assert entries[0]["count"] == 0


def test_fsload_caps_below_active_worker_zone() -> None:
    """FSLOAD refuses a file that overlaps a running worker's stack zone."""
    # On 512 KiB RAM with 2 full cores:
    #   T = 0x80000, T/2 = 0x40000, Core 0 RS = [0x70000..0x80000),
    #   Core 1 zone = [0x60000..0x70000).
    #   With Core 1 idle: up to 192 KiB fits below 0x70000.
    #   With Core 1 active: cap drops to 0x60000 (128 KiB), so 144 KiB is rejected!
    fs = MP64FS(total_sectors=1024)
    fs.format()
    filler = b"\\ " + (b"z" * 60) + b"\n"
    script = (filler * 2300) + b'." [BIG-RAN]"\n'  # ~144 KiB
    assert 128 * 1024 < len(script) < 180 * 1024
    fs.inject_file("bigw.f", script, ftype=FTYPE_DATA)
    with tempfile.NamedTemporaryFile(suffix=".img", delete=False) as f:
        img_path = f.name
        fs.save(img_path)
    try:
        sys_obj, buf, labels = _boot_system(ram_kib=512, num_cores=2, storage_image=img_path)
        # Mark worker 1 active in worker_xt_table[1] so FSLOAD must cap at 0x60000
        wxt = labels["worker_xt_table"]
        sys_obj.cpu.mem_write64(wxt + 8, 0x1234)
        out_busy = _run_forth(
            sys_obj,
            buf,
            ["FSLOAD bigw.f"],
            max_steps=4_000_000,
            append_bye=False,
        )
        assert "FSLOAD: file exceeds RAM buffer" in out_busy
        assert "[BIG-RAN]" not in out_busy
        # Clear worker 1 active mark: now 144 KiB fits below Core 0's RS zone (0x70000)!
        sys_obj.cpu.mem_write64(wxt + 8, 0)
        out_idle = _run_forth(
            sys_obj,
            buf,
            ["FSLOAD bigw.f"],
            max_steps=10_000_000,
            append_bye=True,
        )
        assert "[BIG-RAN]" in out_idle
    finally:
        os.unlink(img_path)
