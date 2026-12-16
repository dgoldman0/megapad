# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Hardware stack-bounds ISA, trap, interrupt, and x86-64 DBT tests (native C++)."""

from __future__ import annotations

import struct
import pytest

from emulator.accel_wrapper import (
    CSR_DS_FLOOR,
    CSR_DS_TOP,
    CSR_DSSEL,
    CSR_RS_FLOOR,
    CSR_RS_TOP,
    CSR_SPSEL,
    CSR_STK_STATUS,
    CSR_TRAP_ADDR,
    IVEC_IPI,
    IVEC_STACK_FAULT,
    IVEC_SW_TRAP,
    Megapad64,
    Megapad64Micro,
)
from emulator.system import MegapadSystem


# ---------------------------------------------------------------------------
# Minimal MP64 instruction encoders
# ---------------------------------------------------------------------------

def op_nop() -> bytes:
    return b"\x01"

def op_halt() -> bytes:
    return b"\x02"

def op_reset() -> bytes:
    return b"\x03"

def op_rti() -> bytes:
    return b"\x04"

def op_ei() -> bytes:
    return b"\x0B"

def op_di() -> bytes:
    return b"\x0C"

def op_call_l(rs: int) -> bytes:
    assert 0 <= rs < 16
    return bytes([0x0D, rs])

def op_ret_l() -> bytes:
    return b"\x0E"

def op_trap() -> bytes:
    return b"\x0F"

def op_inc(rn: int) -> bytes:
    assert 0 <= rn < 16
    return bytes([0x10 | rn])

def op_dec(rn: int) -> bytes:
    assert 0 <= rn < 16
    return bytes([0x20 | rn])

def op_br(cc: int, offset: int) -> bytes:
    return bytes([0x30 | (cc & 0xF), offset & 0xFF])

def op_str(rn: int, rs: int) -> bytes:
    return bytes([0x54, ((rn & 0xF) << 4) | (rs & 0xF)])

def op_ldi(rn: int, imm8: int) -> bytes:
    return bytes([0x60, (rn & 0xF) << 4, imm8 & 0xFF])

def op_ldi64(rn: int, imm64: int) -> bytes:
    return bytes([0xF0, 0x60, (rn & 0xF) << 4]) + struct.pack("<Q", imm64 & 0xFFFFFFFFFFFFFFFF)

def op_addi(rn: int, simm8: int) -> bytes:
    return bytes([0x62, (rn & 0xF) << 4, simm8 & 0xFF])

def op_subi(rn: int, simm8: int) -> bytes:
    return bytes([0x67, (rn & 0xF) << 4, simm8 & 0xFF])

def op_lsli(rn: int, imm4: int) -> bytes:
    return bytes([0x68, ((rn & 0xF) << 4) | (imm4 & 0xF)])

def op_mov(rd: int, rs: int) -> bytes:
    return bytes([0x78, ((rd & 0xF) << 4) | (rs & 0xF)])

def op_csrr(rd: int, csr: int) -> bytes:
    assert 0 <= rd < 8
    return bytes([0xD0 | rd, csr & 0xFF])

def op_csrw(csr: int, rs: int) -> bytes:
    assert 0 <= rs < 8
    return bytes([0xD8 | rs, csr & 0xFF])


def install_ivt(cpu: Megapad64, ivt_base: int, vectors: dict[int, int]) -> None:
    cpu.ivt_base = ivt_base
    for vec, target in vectors.items():
        cpu.mem_write64(ivt_base + vec * 8, target)


def load_program(cpu: Megapad64, addr: int, code: bytes) -> None:
    cpu.load_bytes(addr, code)


# ---------------------------------------------------------------------------
# 1. Reset defaults, read-only STK_STATUS, microcore neutrality, RESET
# ---------------------------------------------------------------------------

def test_reset_defaults_readonly_status_and_reset_instruction() -> None:
    cpu = Megapad64(mem_size=0x2000)
    assert cpu.csr_read(CSR_DS_FLOOR) == 0
    assert cpu.csr_read(CSR_DS_TOP) == 0xFFFF_FFFF_FFFF_FFFF
    assert cpu.csr_read(CSR_RS_FLOOR) == 0
    assert cpu.csr_read(CSR_RS_TOP) == 0xFFFF_FFFF_FFFF_FFFF
    assert cpu.csr_read(CSR_STK_STATUS) == 0
    assert cpu.csr_read(CSR_DSSEL) == 14

    code = (
        op_csrr(0, CSR_DS_FLOOR)
        + op_csrr(1, CSR_DS_TOP)
        + op_csrr(2, CSR_RS_FLOOR)
        + op_csrr(4, CSR_RS_TOP)
        + op_csrr(5, CSR_STK_STATUS)
        + op_csrr(6, CSR_DSSEL)
        + op_ldi(7, 0x1F)
        + op_csrw(CSR_STK_STATUS, 7)
        + op_csrr(7, CSR_STK_STATUS)
        + op_subi(14, 8)
        + op_subi(15, 8)
        + op_halt()
    )
    install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x300})
    load_program(cpu, 0x300, op_inc(7) + op_halt())
    load_program(cpu, 0x0, code)
    cpu.run(100)

    assert cpu.regs[0] == 0
    assert cpu.regs[1] == 0xFFFF_FFFF_FFFF_FFFF
    assert cpu.regs[2] == 0
    assert cpu.regs[4] == 0xFFFF_FFFF_FFFF_FFFF
    assert cpu.regs[5] == 0
    assert cpu.regs[6] == 14
    assert cpu.regs[7] == 0
    assert cpu.ivec_id == 0

    # Mutate CSRs, run RESET instruction, verify defaults restored.
    cpu2 = Megapad64(mem_size=0x2000)
    prog2 = (
        op_ldi(1, 12)
        + op_csrw(CSR_DSSEL, 1)
        + op_ldi(1, 0x40)
        + op_csrw(CSR_DS_FLOOR, 1)
        + op_csrw(CSR_DS_TOP, 1)
        + op_csrw(CSR_RS_FLOOR, 1)
        + op_csrw(CSR_RS_TOP, 1)
        + op_reset()
    )
    load_program(cpu2, 0x200, prog2)
    load_program(cpu2, 0x0, op_halt())
    cpu2.pc = 0x200
    cpu2.run(100)
    assert cpu2.halted
    assert cpu2.csr_read(CSR_DSSEL) == 14
    assert cpu2.csr_read(CSR_DS_FLOOR) == 0
    assert cpu2.csr_read(CSR_DS_TOP) == 0xFFFF_FFFF_FFFF_FFFF
    assert cpu2.csr_read(CSR_RS_FLOOR) == 0
    assert cpu2.csr_read(CSR_RS_TOP) == 0xFFFF_FFFF_FFFF_FFFF
    assert cpu2.csr_read(CSR_STK_STATUS) == 0


def test_microcore_has_no_stack_bounds() -> None:
    mc = Megapad64Micro(mem_size=0x2000, core_id=4, num_cores=8)
    code = (
        op_ldi(1, 0x55)
        + op_csrw(CSR_DS_FLOOR, 1)
        + op_csrw(CSR_DS_TOP, 1)
        + op_csrw(CSR_RS_FLOOR, 1)
        + op_csrw(CSR_RS_TOP, 1)
        + op_csrw(CSR_DSSEL, 1)
        + op_csrr(0, CSR_DS_FLOOR)
        + op_csrr(2, CSR_DS_TOP)
        + op_csrr(4, CSR_RS_FLOOR)
        + op_csrr(5, CSR_RS_TOP)
        + op_csrr(6, CSR_STK_STATUS)
        + op_csrr(7, CSR_DSSEL)
        + op_subi(14, 8)
        + op_subi(15, 8)
        + op_halt()
    )
    load_program(mc, 0x0, code)
    mc.run(100)
    assert mc.halted
    for reg in (0, 2, 4, 5, 6, 7):
        assert mc.regs[reg] == 0
    assert mc.ivec_id == 0


# ---------------------------------------------------------------------------
# 2. DS<FLOOR, DS>TOP, RS<FLOOR (CALL.L & deep overshoot), RS>TOP (RET.L)
# ---------------------------------------------------------------------------

def test_ds_floor_crossing_traps_before_store() -> None:
    cpu = Megapad64(mem_size=0x2000)
    install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x500})
    cpu.mem_write64(0x6F8, 0xAAAA_AAAA_AAAA_AAAA)

    # Writing bounds while R14=0 (< 0x700) must NOT trap.
    prog = (
        op_ldi64(1, 0x700) + op_csrw(CSR_DS_FLOOR, 1)
        + op_ldi64(1, 0x780) + op_csrw(CSR_DS_TOP, 1)
        + op_ldi64(1, 0x900) + op_csrw(CSR_RS_FLOOR, 1)
        + op_ldi64(1, 0xA00) + op_csrw(CSR_RS_TOP, 1)
        + op_mov(15, 1)
        + op_ldi64(14, 0x700)
        + op_ldi(5, 0x99)
        + op_subi(14, 8)         # crosses to 0x6F8 -> faults here!
    )
    after_subi_pc = len(prog)
    prog += op_str(14, 5) + op_halt()

    handler = (
        op_csrr(6, CSR_STK_STATUS)
        + op_csrr(7, CSR_TRAP_ADDR)
        + op_halt()
    )
    load_program(cpu, 0x0, prog)
    load_program(cpu, 0x500, handler)
    cpu.run(200)

    assert cpu.halted
    assert cpu.ivec_id == IVEC_STACK_FAULT
    assert cpu.regs[6] == 0x11  # ACTIVE | DS<FLOOR
    assert cpu.regs[7] == 0x6F8
    assert cpu.mem_read64(0x9F0) == after_subi_pc
    assert cpu.mem_read64(0x6F8) == 0xAAAA_AAAA_AAAA_AAAA  # store never ran


def test_ds_top_crossing_traps() -> None:
    cpu = Megapad64(mem_size=0x2000)
    install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x500})
    prog = (
        op_ldi64(1, 0x700) + op_csrw(CSR_DS_FLOOR, 1)
        + op_ldi64(1, 0x780) + op_csrw(CSR_DS_TOP, 1)
        + op_mov(14, 1)
        + op_ldi64(15, 0xA00)
        + op_addi(14, 8)         # crosses to 0x788
    )
    after_pc = len(prog)
    prog += op_halt()
    load_program(cpu, 0x0, prog)
    load_program(cpu, 0x500, op_csrr(6, CSR_STK_STATUS) + op_csrr(7, CSR_TRAP_ADDR) + op_halt())
    cpu.run(200)

    assert cpu.ivec_id == IVEC_STACK_FAULT
    assert cpu.regs[6] == 0x12  # ACTIVE | DS>TOP
    assert cpu.regs[7] == 0x788
    assert cpu.mem_read64(0x9F0) == after_pc


def test_call_l_crossing_rs_floor_preserves_return_addr_and_clamps() -> None:
    cpu = Megapad64(mem_size=0x2000)
    install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x500})
    prog = (
        op_ldi64(1, 0x900) + op_csrw(CSR_RS_FLOOR, 1)
        + op_mov(15, 1)
        + op_ldi64(1, 0xA00) + op_csrw(CSR_RS_TOP, 1)
        + op_ldi64(4, 0x600)
        + op_call_l(4)
    )
    ret_addr = len(prog)
    prog += op_halt()
    load_program(cpu, 0x0, prog)
    load_program(cpu, 0x600, op_inc(5) + op_halt())  # callee must not run
    load_program(cpu, 0x500, op_csrr(6, CSR_STK_STATUS) + op_csrr(7, CSR_TRAP_ADDR) + op_halt())
    cpu.run(200)

    assert cpu.ivec_id == IVEC_STACK_FAULT
    assert cpu.regs[5] == 0
    assert cpu.regs[6] == 0x14  # ACTIVE | RS<FLOOR
    assert cpu.regs[7] == 0x8F8
    assert cpu.mem_read64(0x8F8) == ret_addr   # CALL.L return address kept at RS_FLOOR-8
    assert cpu.mem_read64(0x8E8) == 0x600      # saved PC is callee entry
    assert cpu.regs[15] == 0x8E8


def test_ret_l_crossing_rs_top_clamps_to_top_and_clears_active() -> None:
    cpu = Megapad64(mem_size=0x2000)
    install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x500})
    cpu.mem_write64(0xA00, 0x600)
    prog = (
        op_ldi64(1, 0x900) + op_csrw(CSR_RS_FLOOR, 1)
        + op_ldi64(1, 0xA00) + op_csrw(CSR_RS_TOP, 1)
        + op_mov(15, 1)
        + op_ret_l()
    )
    load_program(cpu, 0x0, prog)
    load_program(cpu, 0x600, op_inc(5) + op_halt())
    load_program(cpu, 0x500, op_csrr(6, CSR_STK_STATUS) + op_csrr(7, CSR_TRAP_ADDR) + op_halt())
    cpu.run(200)

    assert cpu.ivec_id == IVEC_STACK_FAULT
    assert cpu.regs[5] == 0
    # Clamping to RS_TOP and pushing 16B lands at 0x9F0 (inside [0x900, 0xA00]),
    # clearing ACTIVE at the post-trap boundary while preserving cause bit 3.
    assert cpu.regs[6] == 0x08
    assert cpu.regs[7] == 0xA08
    assert cpu.mem_read64(0x9F0) == 0x600
    assert cpu.regs[15] == 0x9F0


def test_deep_rs_overshoot_clamps_frame_to_floor_minus_8() -> None:
    cpu = Megapad64(mem_size=0x2000)
    install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x500})
    prog = (
        op_ldi64(1, 0x900) + op_csrw(CSR_RS_FLOOR, 1)
        + op_mov(15, 1)
        + op_ldi64(1, 0xA00) + op_csrw(CSR_RS_TOP, 1)
        + op_subi(15, 0x40)
    )
    after_pc = len(prog)
    prog += op_halt()
    load_program(cpu, 0x0, prog)
    load_program(cpu, 0x500, op_csrr(7, CSR_TRAP_ADDR) + op_halt())
    cpu.run(200)

    assert cpu.ivec_id == IVEC_STACK_FAULT
    assert cpu.regs[7] == 0x8C0
    assert cpu.mem_read64(0x8E8) == after_pc
    assert cpu.regs[15] == 0x8E8


# ---------------------------------------------------------------------------
# 3. Non-default DSSEL and SPSEL selector refresh
# ---------------------------------------------------------------------------

def test_dssel_and_spsel_selector_switching() -> None:
    cpu = Megapad64(mem_size=0x2000)
    install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x500})
    prog = (
        op_ldi64(1, 0x700) + op_csrw(CSR_DS_FLOOR, 1)
        + op_ldi64(1, 0x780) + op_csrw(CSR_DS_TOP, 1)
        + op_ldi64(15, 0xA00)
        # Switch DSSEL -> 12 while R12 == 0 (< 0x700): must NOT trap!
        + op_ldi(1, 12) + op_csrw(CSR_DSSEL, 1)
        + op_csrr(5, CSR_DSSEL)
        # Move R14 below DS_FLOOR: ignored since DSSEL == 12.
        + op_ldi(14, 0x80)
        + op_inc(4)
        # Put R12 in bounds, then cross DS_FLOOR -> traps on R12!
        + op_ldi64(12, 0x700)
        + op_subi(12, 8)
        + op_halt()
    )
    load_program(cpu, 0x0, prog)
    load_program(cpu, 0x500, op_csrr(6, CSR_STK_STATUS) + op_csrr(7, CSR_TRAP_ADDR) + op_halt())
    cpu.run(200)

    assert cpu.regs[5] == 12
    assert cpu.regs[4] == 1
    assert cpu.ivec_id == IVEC_STACK_FAULT
    assert cpu.regs[6] == 0x11
    assert cpu.regs[7] == 0x6F8


# ---------------------------------------------------------------------------
# 4. ACTIVE holds nested faults and interrupts; IRQ frame crossing RS_FLOOR
# ---------------------------------------------------------------------------

def test_active_holds_nested_faults_and_ipi_until_both_in_bounds() -> None:
    sys = MegapadSystem(ram_size=0x10000, ext_mem_size=0, num_cores=1)
    cpu = sys.cores[0]
    install_ivt(cpu, 0x100, {
        IVEC_STACK_FAULT: 0x500,
        IVEC_IPI: 0x600,
    })
    prog = (
        op_di()
        + op_ldi64(1, 0x700) + op_csrw(CSR_DS_FLOOR, 1)
        + op_mov(14, 1)
        + op_ldi64(1, 0x780) + op_csrw(CSR_DS_TOP, 1)
        + op_ldi64(1, 0x900) + op_csrw(CSR_RS_FLOOR, 1)
        + op_ldi64(1, 0xA00) + op_csrw(CSR_RS_TOP, 1)
        + op_mov(15, 1)
        + op_subi(14, 8)  # crosses DS_FLOOR -> enters 0x500 with ACTIVE=1
        + op_halt()
    )
    # Handler at 0x500: count entries in R4, EI while ACTIVE=1 (IPI held!),
    # push R14 deeper (must NOT re-fault!), INC R5, restore R14=0x740 (clears
    # ACTIVE -> held IPI fires before HALT!).
    stk_handler = (
        op_inc(4)
        + op_ei()
        + op_subi(14, 8)
        + op_inc(5)
        + op_ldi64(14, 0x740)
        + op_halt()
    )
    ipi_handler = (
        op_mov(6, 5)
        + op_csrr(7, CSR_STK_STATUS)
        + op_halt()
    )
    load_program(cpu, 0x0, prog)
    load_program(cpu, 0x500, stk_handler)
    load_program(cpu, 0x600, ipi_handler)
    cpu.flag_i = 0
    sys._native_system.set_ipi_line(0, True)

    sys.run_batch_stats(500)
    sys._native_system.set_ipi_line(0, False)

    assert cpu.halted
    assert cpu.regs[4] == 1       # no nested stack fault
    assert cpu.regs[6] == 1       # IPI waited until after INC R5 & R14 restore
    assert cpu.regs[7] == 0x01    # ACTIVE cleared, cause bit 0 kept
    assert cpu.ivec_id == IVEC_IPI


def test_interrupt_frame_crossing_rs_floor_traps_before_irq_handler() -> None:
    sys = MegapadSystem(ram_size=0x10000, ext_mem_size=0, num_cores=1)
    cpu = sys.cores[0]
    install_ivt(cpu, 0x100, {
        IVEC_IPI: 0x600,
        IVEC_STACK_FAULT: 0x500,
    })
    prog = (
        op_di()
        + op_ldi64(1, 0x900) + op_csrw(CSR_RS_FLOOR, 1)
        + op_ldi64(1, 0xA00) + op_csrw(CSR_RS_TOP, 1)
        + op_ldi64(15, 0x908)  # 8 bytes above floor: 16-byte IRQ frame reaches 0x8F8
        + op_ei()
        + op_nop()
        + op_halt()
    )
    load_program(cpu, 0x0, prog)
    load_program(cpu, 0x600, op_inc(5) + op_halt())  # IPI handler must not run
    load_program(cpu, 0x500, op_csrr(6, CSR_STK_STATUS) + op_csrr(7, CSR_TRAP_ADDR) + op_halt())
    cpu.flag_i = 0
    sys._native_system.set_ipi_line(0, True)

    sys.run_batch_stats(500)
    sys._native_system.set_ipi_line(0, False)

    assert cpu.halted
    assert cpu.regs[5] == 0
    assert cpu.ivec_id == IVEC_STACK_FAULT
    assert cpu.regs[6] == 0x14
    assert cpu.regs[7] == 0x8F8
    assert cpu.mem_read64(0x8E8) == 0x600


def test_sw_trap_frame_crossing_rs_floor_traps_before_handler() -> None:
    cpu = Megapad64(mem_size=0x2000)
    install_ivt(cpu, 0x100, {
        IVEC_SW_TRAP: 0x600,
        IVEC_STACK_FAULT: 0x500,
    })
    prog = (
        op_ldi64(1, 0x900) + op_csrw(CSR_RS_FLOOR, 1)
        + op_ldi64(1, 0xA00) + op_csrw(CSR_RS_TOP, 1)
        + op_ldi64(15, 0x908)
        + op_trap()
        + op_halt()
    )
    load_program(cpu, 0x0, prog)
    load_program(cpu, 0x600, op_inc(5) + op_halt())
    load_program(cpu, 0x500, op_csrr(6, CSR_STK_STATUS) + op_csrr(7, CSR_TRAP_ADDR) + op_halt())
    cpu.run(200)

    assert cpu.halted
    assert cpu.regs[5] == 0
    assert cpu.ivec_id == IVEC_STACK_FAULT
    assert cpu.regs[6] == 0x14
    assert cpu.regs[7] == 0x8F8
    assert cpu.mem_read64(0x8E8) == 0x600


# ---------------------------------------------------------------------------
# 5. x86-64 DBT mid-block crossing (3rd instruction crosses; 1-2 retired, 4th not)
# ---------------------------------------------------------------------------

def test_dbt_mid_block_crossing_retires_prefix_and_traps_exactly() -> None:
    sys = MegapadSystem(ram_size=0x10000, ext_mem_size=0, num_cores=1)
    owner = sys._native_system
    owner._start_concurrency_profile()
    cpu = sys.cores[0]
    install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x500})

    # Setup: DS_FLOOR=0x2000, DS_TOP=0x2080, R14=0x2080 (16 iterations before crossing!),
    # RS_FLOOR=0x3000, RS_TOP=0x3200, R15=0x3200.
    # Loop body at 0x200 (one 5-instruction register/control DBT block, 8 bytes):
    #   0: INC R4          (1B)
    #   1: INC R5          (1B)
    #   2: SUBI R14, 8     (3B) -> crosses DS_FLOOR on iteration 17 (R14: 0x2000 -> 0x1FF8)!
    #   3: INC R6          (1B) -> must NOT execute on iteration 17!
    #   4: BR.AL -8        (2B) -> loop back to 0x200
    loop_addr = 0x200
    loop_body = (
        op_inc(4)          # offset 0 (1B)
        + op_inc(5)        # offset 1 (1B)
        + op_subi(14, 8)   # offset 2 (3B)
        + op_inc(6)        # offset 5 (1B) -> saved PC must be 0x205!
        + op_br(0, -8)     # offset 6 (2B) -> next PC 0x208 - 8 = 0x200
    )
    assert len(loop_body) == 8

    setup = (
        op_di()
        + op_ldi64(1, 0x2000) + op_csrw(CSR_DS_FLOOR, 1)
        + op_ldi64(1, 0x2080) + op_csrw(CSR_DS_TOP, 1)
        + op_mov(14, 1)
        + op_ldi64(1, 0x3000) + op_csrw(CSR_RS_FLOOR, 1)
        + op_ldi64(1, 0x3200) + op_csrw(CSR_RS_TOP, 1)
        + op_mov(15, 1)
        + op_ldi64(3, loop_addr)  # jump directly to loop_addr
    )
    handler = (
        op_csrr(0, CSR_STK_STATUS)
        + op_csrr(1, CSR_TRAP_ADDR)
        + op_halt()
    )
    load_program(cpu, 0x0, setup)
    load_program(cpu, loop_addr, loop_body)
    load_program(cpu, 0x500, handler)
    cpu.flag_i = 0

    sys.run_batch_stats(2000)

    counts = dict(owner._stop_concurrency_profile()["counts"])
    assert counts["uncontended_jit_compilations"] >= 1
    assert counts["uncontended_jit_executions"] >= 10

    assert cpu.halted
    assert cpu.ivec_id == IVEC_STACK_FAULT
    # 16 full iterations (R14: 0x2080 -> 0x2000) + 17th iteration's first 3 instructions:
    assert cpu.regs[4] == 17
    assert cpu.regs[5] == 17
    assert cpu.regs[6] == 16       # 4th instruction did NOT execute on the crossing iteration!
    assert cpu.regs[0] == 0x11     # ACTIVE | DS<FLOOR
    assert cpu.regs[1] == 0x1FF8
    assert cpu.mem_read64(0x31F0) == loop_addr + 5


def test_dbt_non_default_dssel_mid_block_crossing() -> None:
    sys = MegapadSystem(ram_size=0x10000, ext_mem_size=0, num_cores=1)
    owner = sys._native_system
    owner._start_concurrency_profile()
    cpu = sys.cores[0]
    install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x500})

    loop_addr = 0x200
    loop_body = (
        op_inc(4)          # 0 (1B)
        + op_subi(14, 8)   # 1 (3B) -> R14 is NOT DSSEL, must NOT fault!
        + op_subi(12, 8)   # 4 (3B) -> R12 IS DSSEL, crosses on iteration 9!
        + op_inc(6)        # 7 (1B) -> saved PC 0x207, must not run on crossing!
        + op_br(0, -10)    # 8 (2B) -> back to 0x200
    )
    assert len(loop_body) == 10

    setup = (
        op_di()
        + op_ldi(1, 12) + op_csrw(CSR_DSSEL, 1)
        + op_ldi64(1, 0x2000) + op_csrw(CSR_DS_FLOOR, 1)
        + op_ldi64(1, 0x2040) + op_csrw(CSR_DS_TOP, 1)
        + op_mov(12, 1)
        + op_ldi64(14, 0x1000)  # already below DS_FLOOR, but DSSEL=12!
        + op_ldi64(1, 0x3000) + op_csrw(CSR_RS_FLOOR, 1)
        + op_ldi64(1, 0x3200) + op_csrw(CSR_RS_TOP, 1)
        + op_mov(15, 1)
        + op_ldi64(3, loop_addr)
    )
    load_program(cpu, 0x0, setup)
    load_program(cpu, loop_addr, loop_body)
    load_program(cpu, 0x500, op_csrr(0, CSR_STK_STATUS) + op_csrr(1, CSR_TRAP_ADDR) + op_halt())
    cpu.flag_i = 0

    sys.run_batch_stats(2000)

    counts = dict(owner._stop_concurrency_profile()["counts"])
    assert counts["uncontended_jit_compilations"] >= 1
    assert counts["uncontended_jit_executions"] >= 5

    assert cpu.halted
    assert cpu.ivec_id == IVEC_STACK_FAULT
    assert cpu.regs[4] == 9
    assert cpu.regs[6] == 8
    assert cpu.regs[0] == 0x11
    assert cpu.regs[1] == 0x1FF8
    assert cpu.mem_read64(0x31F0) == loop_addr + 7


def test_dbt_call_l_crossing_rs_floor_clamps_and_traps() -> None:
    sys = MegapadSystem(ram_size=0x10000, ext_mem_size=0, num_cores=1)
    owner = sys._native_system
    owner._start_concurrency_profile()
    cpu = sys.cores[0]
    install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x500})

    # Recursive self-call block at 0x200: INC R4; CALL.L R8 (where R8 = 0x200).
    # RS_FLOOR=0x3000, RS_TOP=0x3040, R15=0x3040 -> 8 calls fit (0x3040 -> 0x3000),
    # 9th CALL.L pushes return address at 0x2FF8 and crosses RS_FLOOR!
    call_addr = 0x200
    call_block = op_inc(4) + op_call_l(8)
    setup = (
        op_di()
        + op_ldi64(1, 0x3000) + op_csrw(CSR_RS_FLOOR, 1)
        + op_ldi64(1, 0x3040) + op_csrw(CSR_RS_TOP, 1)
        + op_mov(15, 1)
        + op_ldi64(8, call_addr)
        + op_ldi64(3, call_addr)
    )
    load_program(cpu, 0x0, setup)
    load_program(cpu, call_addr, call_block)
    load_program(cpu, 0x500, op_csrr(0, CSR_STK_STATUS) + op_csrr(1, CSR_TRAP_ADDR) + op_halt())
    cpu.flag_i = 0

    sys.run_batch_stats(2000)

    counts = dict(owner._stop_concurrency_profile()["counts"])
    assert counts["uncontended_jit_compilations"] >= 1
    assert counts["uncontended_jit_executions"] >= 5
    assert cpu.halted
    assert cpu.ivec_id == IVEC_STACK_FAULT
    assert cpu.regs[4] == 9
    assert cpu.regs[0] == 0x14
    assert cpu.regs[1] == 0x2FF8
    assert cpu.regs[15] == 0x2FE8
    assert cpu.mem_read64(0x2FE8) == call_addr


def test_dbt_ret_l_crossing_rs_top_clamps_and_clears_active() -> None:
    sys = MegapadSystem(ram_size=0x10000, ext_mem_size=0, num_cores=1)
    owner = sys._native_system
    owner._start_concurrency_profile()
    cpu = sys.cores[0]
    install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x500})

    # Chain of 9 RET.L returns back to 0x200: INC R4; RET.L.
    # RS_FLOOR=0x3000, RS_TOP=0x3040, R15=0x3000 with 8 entries [0x3000..0x3038]
    # plus one entry at 0x3040 that pushes R15 past RS_TOP to 0x3048!
    ret_addr = 0x200
    ret_block = op_inc(4) + op_ret_l()
    for i in range(9):
        cpu.mem_write64(0x3000 + i * 8, ret_addr)

    setup = (
        op_di()
        + op_ldi64(1, 0x3000) + op_csrw(CSR_RS_FLOOR, 1)
        + op_ldi64(1, 0x3040) + op_csrw(CSR_RS_TOP, 1)
        + op_ldi64(15, 0x3000)
        + op_ldi64(3, ret_addr)
    )
    load_program(cpu, 0x0, setup)
    load_program(cpu, ret_addr, ret_block)
    load_program(cpu, 0x500, op_csrr(0, CSR_STK_STATUS) + op_csrr(1, CSR_TRAP_ADDR) + op_halt())
    cpu.flag_i = 0

    sys.run_batch_stats(2000)

    counts = dict(owner._stop_concurrency_profile()["counts"])
    assert counts["uncontended_jit_compilations"] >= 1
    assert counts["uncontended_jit_executions"] >= 5
    assert cpu.halted
    assert cpu.ivec_id == IVEC_STACK_FAULT
    assert cpu.regs[4] == 9
    assert cpu.regs[0] == 0x08  # RS>TOP, ACTIVE cleared after clamp + frame push
    assert cpu.regs[1] == 0x3048
    assert cpu.regs[15] == 0x3030
    assert cpu.mem_read64(0x3030) == ret_addr


def test_dbt_region_crossing_matches_scalar_oracle() -> None:
    # Two-block forced-successor region:
    # Block A at 0x200: INC R4; BR.AL -> 0x210
    # Block B at 0x210: INC R5; SUBI R14, 8; INC R6; BR.AL -> 0x200
    # With regions enabled and R14=0x2080, DS_FLOOR=0x2000, the region compiles
    # and runs before crossing on the 17th visit to Block B.
    block_a = op_inc(4) + op_br(0, 0x210 - (0x200 + 3))
    block_b = op_inc(5) + op_subi(14, 8) + op_inc(6) + op_br(0, 0x200 - (0x210 + 7))
    setup = (
        op_di()
        + op_ldi64(1, 0x2000) + op_csrw(CSR_DS_FLOOR, 1)
        + op_ldi64(1, 0x2080) + op_csrw(CSR_DS_TOP, 1)
        + op_mov(14, 1)
        + op_ldi64(1, 0x3000) + op_csrw(CSR_RS_FLOOR, 1)
        + op_ldi64(1, 0x3200) + op_csrw(CSR_RS_TOP, 1)
        + op_mov(15, 1)
        + op_ldi64(3, 0x200)
    )
    handler = op_csrr(0, CSR_STK_STATUS) + op_csrr(1, CSR_TRAP_ADDR) + op_halt()

    def run_case(enable_regions: bool, enable_icache: bool):
        sys = MegapadSystem(ram_size=0x10000, ext_mem_size=0, num_cores=1)
        owner = sys._native_system
        owner._start_concurrency_profile()
        owner._set_single_core_jit_regions_enabled_for_test(enable_regions)
        cpu = sys.cores[0]
        install_ivt(cpu, 0x100, {IVEC_STACK_FAULT: 0x500})
        load_program(cpu, 0x0, setup)
        load_program(cpu, 0x200, block_a)
        load_program(cpu, 0x210, block_b)
        load_program(cpu, 0x500, handler)
        cpu.flag_i = 0
        cpu.icache_enabled = 1 if enable_icache else 0
        stats = sys.run_batch_stats(2000)
        counts = dict(owner._stop_concurrency_profile()["counts"])
        return (
            stats.instructions_executed,
            stats.system_cycles_advanced,
            cpu.cycle_count,
            cpu.regs[0],
            cpu.regs[1],
            cpu.regs[4],
            cpu.regs[5],
            cpu.regs[6],
            cpu.regs[14],
            cpu.regs[15],
            cpu.mem_read64(0x31F0),
            counts,
        )

    scalar = run_case(enable_regions=False, enable_icache=False)
    region = run_case(enable_regions=True, enable_icache=True)
    assert region[11]["uncontended_jit_region_compilations"] >= 1
    assert region[11]["uncontended_jit_region_entries"] >= 5
    # Exact equivalence on steps, scheduler cycles, core cycles, registers, status, trap_addr, saved PC!
    assert region[:11] == scalar[:11]
    assert region[3] == 0x11
    assert region[4] == 0x1FF8
    assert region[5] == 17
    assert region[6] == 17
    assert region[7] == 16
    assert region[10] == 0x214
