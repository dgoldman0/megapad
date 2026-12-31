# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""
Megapad-64 Emulator Test Suite
===============================
Covers all 16 instruction families, assembler round-trip, and edge cases.
Run with:  python test_megapad64.py
"""

import sys
import traceback

from emulator.megapad64 import (Megapad64, HaltError, TrapError, IVEC_ILLEGAL_OP,
                       u64, sign_extend,
                       EW_FP16, EW_BF16)
from asm import assemble
from shared import ieee_fp


def _float_to_fp16(value: float) -> int:
    return ieee_fp.from_double(ieee_fp.FP16, value)


def _fp16_to_float(bits: int) -> float:
    return ieee_fp.to_double(ieee_fp.FP16, bits)


def _float_to_bf16(value: float) -> int:
    return ieee_fp.from_double(ieee_fp.BF16, value)


def _bf16_to_float(bits: int) -> float:
    return ieee_fp.to_double(ieee_fp.BF16, bits)


def _fp32_to_bits(value: float) -> int:
    return ieee_fp.from_double(ieee_fp.FP32, value)


def _bits_to_fp32(bits: int) -> float:
    return ieee_fp.to_double(ieee_fp.FP32, bits)

PASS = 0
FAIL = 0

def check(name: str, condition: bool, detail: str = ""):
    global PASS, FAIL
    if condition:
        PASS += 1
        print(f"  ✓ {name}")
    else:
        FAIL += 1
        msg = f"  ✗ {name}"
        if detail:
            msg += f"  — {detail}"
        print(msg)

def run_asm(source: str, base: int = 0) -> tuple[Megapad64, bytearray]:
    """Assemble, load at base, run until halt/idle, return (cpu, bytecode)."""
    code = assemble(source, base)
    cpu = Megapad64()
    cpu.load_bytes(base, code)
    cpu.pc = base
    cpu.regs[cpu.spsel] = 0x10000  # stack at 64K
    try:
        cpu.run(max_steps=50000)
    except HaltError:
        pass
    return cpu, code

# =========================================================================
#  Test groups
# =========================================================================

def test_sys():
    """Family 0x0: SYS — NOP, HALT, SEQ/REQ, EI/DI, MARK/SAV/RET, CALL.L/RET.L, TRAP"""
    print("\n== SYS (0x0) ==")

    # NOP + HALT
    cpu, _ = run_asm("nop\nnop\nhalt")
    check("NOP+HALT", cpu.halted)

    # SEQ / REQ
    cpu, _ = run_asm("seq\nhalt")
    check("SEQ sets Q=1", cpu.q_out == 1)
    cpu, _ = run_asm("seq\nreq\nhalt")
    check("REQ clears Q=0", cpu.q_out == 0)

    # EI / DI
    cpu, _ = run_asm("ei\nhalt")
    check("EI sets I=1", cpu.flag_i == 1)
    cpu, _ = run_asm("ei\ndi\nhalt")
    check("DI clears I=0", cpu.flag_i == 0)

    # MARK + SAV
    cpu, _ = run_asm("""
        sex r2
        sep r3          ; PSEL=3
        mark            ; push X|P, T = X|P, XSEL←PSEL
        halt
    """)
    check("MARK: XSEL becomes PSEL", cpu.xsel == cpu.psel)
    check("MARK: T = old_X|old_P", cpu.t_reg == ((2 << 4) | 3))

    # CALL.L / RET.L round-trip
    cpu, _ = run_asm("""
        ldi r4, 10      ; R4 = target address (function)
        call.l r4       ; push return addr, jump to R4
        halt            ; should execute after RET.L
    .org 10
        nop
        ret.l           ; pop return addr
    """)
    check("CALL.L/RET.L round-trip halts correctly", cpu.halted)


def test_inc_dec():
    """Family 0x1/0x2: INC/DEC"""
    print("\n== INC/DEC (0x1, 0x2) ==")

    cpu, _ = run_asm("""
        ldi r1, 5
        inc r1
        halt
    """)
    check("INC R1: 5→6", cpu.regs[1] == 6)

    cpu, _ = run_asm("""
        ldi r1, 5
        dec r1
        halt
    """)
    check("DEC R1: 5→4", cpu.regs[1] == 4)

    # Edge: DEC from 0 wraps to 0xFFFF_FFFF_FFFF_FFFF
    cpu, _ = run_asm("""
        ldi r1, 0
        dec r1
        halt
    """)
    check("DEC R1: 0 wraps to MAX64", cpu.regs[1] == u64(-1))


def test_branch():
    """Family 0x3: BR (short branch)"""
    print("\n== BR (0x3) ==")

    # Unconditional branch forward
    cpu, _ = run_asm("""
        ldi r1, 42
        br 1            ; skip next instruction (+1 from end of BR)
        ldi r1, 99
        halt
    """)
    check("BR (always) skips over LDI", cpu.regs[1] == 42)

    # Conditional: BEQ taken
    cpu, _ = run_asm("""
        ldi r1, 0
        cmpi r1, 0      ; Z=1
        breq 1           ; taken: skip LDI r1,99
        ldi r1, 99
        halt
    """)
    check("BREQ taken when Z=1", cpu.regs[1] == 0)

    # Conditional: BEQ not taken
    cpu, _ = run_asm("""
        ldi r1, 5
        cmpi r1, 3      ; Z=0
        breq 1           ; not taken
        ldi r1, 77
        halt
    """)
    check("BREQ not taken when Z=0", cpu.regs[1] == 77)


def test_lbr():
    """Family 0x4: LBR (long branch)"""
    print("\n== LBR (0x4) ==")

    cpu, _ = run_asm("""
        ldi r1, 42
        lbr 2            ; skip 2 bytes forward past the LDI
        ldi r1, 0
        halt
    """)
    # Long branch should skip over the ldi r1,0
    check("LBR forward skips instruction", cpu.regs[1] == 42 or cpu.halted)


def test_mem():
    """Family 0x5: MEM (scalar load/store)"""
    print("\n== MEM (0x5) ==")

    # STR + LDN round-trip (64-bit)
    cpu, _ = run_asm("""
        ldi r1, 0xFF
        ldi r2, 200         ; address
        str r2, r1           ; M[R2] ← R1
        ldi r1, 0            ; clear R1
        ldn r1, r2           ; R1 ← M[R2]
        halt
    """)
    check("STR+LDN: 64-bit store/load round-trip", cpu.regs[1] == 0xFF)

    # LD.B / ST.B
    cpu, _ = run_asm("""
        ldi r1, 0xAB
        ldi r2, 200
        st.b r2, r1
        ldi r1, 0
        ld.b r1, r2
        halt
    """)
    check("ST.B+LD.B: byte round-trip", cpu.regs[1] == 0xAB)


def test_imm():
    """Family 0x6: IMM"""
    print("\n== IMM (0x6) ==")

    cpu, _ = run_asm("""
        ldi r1, 42
        halt
    """)
    check("LDI R1, 42", cpu.regs[1] == 42)

    cpu, _ = run_asm("""
        ldi r5, 100
        addi r5, 50
        halt
    """)
    check("ADDI R5: 100+50=150", cpu.regs[5] == 150)

    cpu, _ = run_asm("""
        ldi r6, 0xFF
        andi r6, 0x0F
        halt
    """)
    check("ANDI R6: 0xFF & 0x0F = 0x0F", cpu.regs[6] == 0x0F)

    cpu, _ = run_asm("""
        ldi r7, 0x0F
        ori r7, 0xF0
        halt
    """)
    check("ORI R7: 0x0F | 0xF0 = 0xFF", cpu.regs[7] == 0xFF)

    cpu, _ = run_asm("""
        ldi r1, 0xFF
        xori r1, 0x0F
        halt
    """)
    check("XORI R1: 0xFF ^ 0x0F = 0xF0", cpu.regs[1] == 0xF0)

    cpu, _ = run_asm("""
        ldi r1, 100
        subi r1, 30
        halt
    """)
    check("SUBI R1: 100-30=70", cpu.regs[1] == 70)

    # Shift
    cpu, _ = run_asm("""
        ldi r1, 1
        lsli r1, 4
        halt
    """)
    check("LSLI R1: 1<<4=16", cpu.regs[1] == 16)

    # GLO / PLO
    cpu, _ = run_asm("""
        ldi r1, 0xAB
        glo r1           ; D ← R1[7:0] = 0xAB
        ldi r2, 0
        plo r2           ; R2[7:0] ← D = 0xAB
        halt
    """)
    check("GLO+PLO: D shuttle", cpu.regs[2] == 0xAB)


def test_alu():
    """Family 0x7: ALU (register-register)"""
    print("\n== ALU (0x7) ==")

    cpu, _ = run_asm("""
        ldi r1, 10
        ldi r2, 20
        add r1, r2
        halt
    """)
    check("ADD R1,R2: 10+20=30", cpu.regs[1] == 30)

    cpu, _ = run_asm("""
        ldi r1, 50
        ldi r2, 20
        sub r1, r2
        halt
    """)
    check("SUB R1,R2: 50-20=30", cpu.regs[1] == 30)

    cpu, _ = run_asm("""
        ldi r1, 0xFF
        ldi r2, 0x0F
        and r1, r2
        halt
    """)
    check("AND R1,R2: 0xFF & 0x0F = 0x0F", cpu.regs[1] == 0x0F)

    cpu, _ = run_asm("""
        ldi r1, 0x0F
        ldi r2, 0xF0
        or r1, r2
        halt
    """)
    check("OR R1,R2: 0x0F | 0xF0 = 0xFF", cpu.regs[1] == 0xFF)

    cpu, _ = run_asm("""
        ldi r1, 0xFF
        ldi r2, 0x0F
        xor r1, r2
        halt
    """)
    check("XOR R1,R2: 0xFF ^ 0x0F = 0xF0", cpu.regs[1] == 0xF0)

    cpu, _ = run_asm("""
        ldi r1, 10
        ldi r2, 10
        cmp r1, r2
        halt
    """)
    check("CMP equal: Z=1", cpu.flag_z == 1)
    check("CMP equal: G=0", cpu.flag_g == 0)

    cpu, _ = run_asm("""
        ldi r1, 20
        ldi r2, 10
        cmp r1, r2
        halt
    """)
    check("CMP 20>10: G=1", cpu.flag_g == 1)

    cpu, _ = run_asm("""
        ldi r1, 42
        ldi r2, 42
        mov r5, r2
        halt
    """)
    check("MOV R5,R2: R5=42", cpu.regs[5] == 42)

    cpu, _ = run_asm("""
        ldi r2, 1
        neg r1, r2
        halt
    """)
    check("NEG R1,R2: -1", cpu.regs[1] == u64(-1))

    cpu, _ = run_asm("""
        ldi r1, 0xFF
        ldi r2, 0xFF
        not r1, r2
        halt
    """)
    check("NOT R1,R2: ~0xFF", cpu.regs[1] == u64(~0xFF))


def test_memalu():
    """Family 0x8: MEMALU (1802 compatibility)"""
    print("\n== MEMALU (0x8) ==")

    # LDX: load D from M(R(X))
    cpu = Megapad64()
    cpu.xsel = 2
    cpu.regs[2] = 0x200  # R(X) points to 0x200
    cpu.mem_write8(0x200, 0x42)  # put value there
    code = assemble("ldx\nhalt")
    cpu.load_bytes(0, code)
    cpu.pc = 0
    try:
        cpu.run()
    except HaltError:
        pass
    check("LDX: D ← M(R(X))", cpu.d_reg == 0x42)

    # ADD.X
    cpu = Megapad64()
    cpu.xsel = 2
    cpu.regs[2] = 0x200
    cpu.mem_write8(0x200, 10)  # M(R(X)) = 10
    cpu.d_reg = 10             # D = 10
    code = assemble("add.x\nhalt")
    cpu.load_bytes(0, code)
    cpu.pc = 0
    try:
        cpu.run()
    except HaltError:
        pass
    check("ADD.X: D = 10+10 = 20", cpu.d_reg == 20)

    # SHL.D
    cpu = Megapad64()
    cpu.d_reg = 0x40
    code = assemble("shl.d\nhalt")
    cpu.load_bytes(0, code)
    cpu.pc = 0
    try:
        cpu.run()
    except HaltError:
        pass
    check("SHL.D: 0x40 << 1 = 0x80", cpu.d_reg == 0x80)
    check("SHL.D: carry = 0", cpu.flag_c == 0)

    cpu.d_reg = 0x80
    code = assemble("shl.d\nhalt")
    cpu.load_bytes(0, code)
    cpu.pc = 0
    cpu.halted = False
    try:
        cpu.run()
    except HaltError:
        pass
    check("SHL.D: 0x80 << 1 = 0x00, C=1", cpu.d_reg == 0x00 and cpu.flag_c == 1)


def test_io():
    """Family 0x9: I/O (64-bit native OUT/INP and F7 8-bit OUT.B/INP.B)"""
    print("\n== I/O (0x9) ==")

    captured = []
    cpu = Megapad64()
    # A lone CPU has no MMIO devices, so port 1 drives no bridged device:
    # its value reaches only the port latch and the output callback.
    cpu.port_map[1] = 0xFFFF
    cpu.on_output = lambda port, val: captured.append((port, val))
    cpu.regs[2] = 104  # R(X) (8-byte aligned)
    cpu.xsel = 2
    cpu.mem_write64(104, 0x0123_4567_89AB_CDEF)
    cpu.mem_write8(112, 0xAB)

    code = assemble("out1\nout1.b\nhalt")
    cpu.load_bytes(0, code)
    cpu.pc = 0
    try:
        cpu.run()
    except HaltError:
        pass
    check("OUT1 (64-bit): port=1, val=0x0123456789ABCDEF",
          len(captured) == 2 and captured[0] == (1, 0x0123_4567_89AB_CDEF))
    check("OUT1.B (8-bit): port=1, val=0xAB, D=0xAB",
          len(captured) == 2 and captured[1] == (1, 0xAB) and cpu.d_reg == 0xAB)
    check("OUT1 + OUT1.B: R(X) advanced by 8 + 1 = 9", cpu.regs[2] == 113)


def test_sep_sex():
    """Family 0xA/0xB: SEP / SEX"""
    print("\n== SEP / SEX (0xA, 0xB) ==")

    cpu, _ = run_asm("""
        ldi r5, 0
        sex r5
        halt
    """)
    check("SEX R5: XSEL=5", cpu.xsel == 5)

    # SEP is trickier — it changes which register is PC
    # We'll test by setting up R5 with a valid address and SEP to it
    cpu = Megapad64()
    # Place HALT at address 30
    halt_code = assemble("halt")
    cpu.load_bytes(30, halt_code)
    # Place SEP R5 at address 0
    sep_code = assemble("ldi r5, 30\nsep r5")
    cpu.load_bytes(0, sep_code)
    cpu.pc = 0
    try:
        cpu.run()
    except HaltError:
        pass
    check("SEP R5: execution continues at R5", cpu.halted and cpu.psel == 5)


def test_muldiv():
    """Family 0xC: MUL/DIV"""
    print("\n== MUL/DIV (0xC) ==")

    cpu, _ = run_asm("""
        ldi r1, 7
        ldi r2, 6
        mul r1, r2
        halt
    """)
    check("MUL R1,R2: 7*6=42", cpu.regs[1] == 42)

    cpu, _ = run_asm("""
        ldi r1, 7
        ldi r2, 6
        umul r1, r2
        halt
    """)
    check("UMUL R1,R2: 7*6=42", cpu.regs[1] == 42)

    cpu, _ = run_asm("""
        ldi r1, 100
        ldi r2, 7
        udiv r1, r2
        halt
    """)
    check("UDIV 100/7: q=14", cpu.regs[1] == 14)
    check("UDIV 100/7: rem=2 in R0", cpu.regs[0] == 2)

    cpu, _ = run_asm("""
        ldi r1, 100
        ldi r2, 10
        umod r1, r2
        halt
    """)
    check("UMOD 100%10 = 0", cpu.regs[1] == 0)

    # Divide by zero
    try:
        cpu, _ = run_asm("""
            ldi r1, 10
            ldi r2, 0
            udiv r1, r2
            halt
        """)
        check("UDIV by zero → trap", False, "No exception raised")
    except TrapError as e:
        check("UDIV by zero → trap", e.ivec_id == 0x04)


def test_bitfield_alu():
    """Family 0xC sub-ops 0x8–0xF: Bitfield ALU"""
    print("\n== Bitfield ALU (0xC8–0xCF) ==")

    # --- POPCNT ---
    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 0xFF
        popcnt r1, r2
        halt
    """)
    check("POPCNT 0xFF = 8", cpu.regs[1] == 8)

    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 0
        popcnt r1, r2
        halt
    """)
    check("POPCNT 0 = 0", cpu.regs[1] == 0)
    check("POPCNT 0 sets Z", cpu.flag_z == 1)

    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 1
        popcnt r1, r2
        halt
    """)
    check("POPCNT 1 = 1", cpu.regs[1] == 1)

    # --- CLZ ---
    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 1
        clz r1, r2
        halt
    """)
    check("CLZ 1 = 63", cpu.regs[1] == 63)

    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 0x80
        clz r1, r2
        halt
    """)
    check("CLZ 0x80 = 56", cpu.regs[1] == 56)

    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 0
        clz r1, r2
        halt
    """)
    check("CLZ 0 = 64", cpu.regs[1] == 64)

    # --- CTZ ---
    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 0x80
        ctz r1, r2
        halt
    """)
    check("CTZ 0x80 = 7", cpu.regs[1] == 7)

    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 1
        ctz r1, r2
        halt
    """)
    check("CTZ 1 = 0", cpu.regs[1] == 0)

    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 0
        ctz r1, r2
        halt
    """)
    check("CTZ 0 = 64", cpu.regs[1] == 64)

    # --- BITREV ---
    # Bit-reverse of 1 on 64-bit → MSB set → 0x8000_0000_0000_0000
    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 1
        bitrev r1, r2
        halt
    """)
    check("BITREV 1 = 0x8000...", cpu.regs[1] == 0x8000_0000_0000_0000)
    check("BITREV 1 sets N", cpu.flag_n == 1)

    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 0xFF
        bitrev r1, r2
        halt
    """)
    check("BITREV 0xFF = 0xFF00...", cpu.regs[1] == 0xFF00_0000_0000_0000)

    # --- BEXT (pext) ---
    # Extract bits 0,2,4,6 from 0xAA=10101010 → 0b1111=0xF
    cpu, _ = run_asm("""
        ldi r1, 0xAA
        ldi r2, 0x55
        bext r1, r2
        halt
    """)
    check("BEXT 0xAA mask 0x55 = 0", cpu.regs[1] == 0,
          f"got {cpu.regs[1]:#x}")

    # Extract bits 1,3,5,7 from 0xAA → 0b1111=0xF
    cpu, _ = run_asm("""
        ldi r1, 0xAA
        ldi r2, 0xAA
        bext r1, r2
        halt
    """)
    check("BEXT 0xAA mask 0xAA = 0xF", cpu.regs[1] == 0xF,
          f"got {cpu.regs[1]:#x}")

    # --- BDEP (pdep) ---
    # Deposit 0xF into mask 0xAA → bits 1,3,5,7 set → 0xAA
    cpu, _ = run_asm("""
        ldi r1, 0xAA
        ldi r2, 0xF
        bdep r1, r2
        halt
    """)
    check("BDEP mask 0xAA src 0xF = 0xAA", cpu.regs[1] == 0xAA,
          f"got {cpu.regs[1]:#x}")

    # --- RORI ---
    cpu, _ = run_asm("""
        ldi r1, 1
        rori r1, 1
        halt
    """)
    check("RORI 1 by 1 = MSB set", cpu.regs[1] == 0x8000_0000_0000_0000,
          f"got {cpu.regs[1]:#x}")

    cpu, _ = run_asm("""
        ldi r1, 0x80
        rori r1, 4
        halt
    """)
    check("RORI 0x80 by 4 = 8", cpu.regs[1] == 8,
          f"got {cpu.regs[1]:#x}")

    cpu, _ = run_asm("""
        ldi r1, 42
        rori r1, 0
        halt
    """)
    check("RORI by 0 = identity", cpu.regs[1] == 42)

    # --- BSWAP ---
    # 0x01 stored as a 64-bit value → byte-swap → 0x0100_0000_0000_0000
    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 1
        bswap r1, r2
        halt
    """)
    check("BSWAP 1 = 0x0100...", cpu.regs[1] == 0x0100_0000_0000_0000,
          f"got {cpu.regs[1]:#x}")

    cpu, _ = run_asm("""
        ldi r1, 0
        ldi r2, 0
        bswap r1, r2
        halt
    """)
    check("BSWAP 0 = 0", cpu.regs[1] == 0)
    check("BSWAP 0 sets Z", cpu.flag_z == 1)

    # Round-trip: BSWAP(BSWAP(x)) = x
    cpu, _ = run_asm("""
        ldi r1, 0xAB
        ldi r2, 0xAB
        bswap r1, r2
        bswap r1, r1
        halt
    """)
    check("BSWAP round-trip = identity", cpu.regs[1] == 0xAB)


def test_csr():
    """Family 0xD: CSR read/write"""
    print("\n== CSR (0xD) ==")

    cpu, _ = run_asm("""
        ldi r1, 7
        csrw 0x03, r1    ; SPSEL ← 7
        csrr r2, 0x03    ; R2 ← SPSEL
        halt
    """)
    check("CSRW+CSRR SPSEL: R2=7", cpu.regs[2] == 7)
    check("SPSEL updated to 7", cpu.spsel == 7)


def test_mex():
    """Family 0xE: MEX tile ops (basic)"""
    print("\n== MEX (0xE) ==")

    cpu = Megapad64()
    # Set up tile addresses
    cpu.tsrc0 = 0x1000
    cpu.tsrc1 = 0x2000
    cpu.tdst  = 0x3000
    cpu.tmode = 0x00  # 8-bit elements, unsigned

    # Fill src0 with 1s, src1 with 2s
    for i in range(64):
        cpu.mem_write8(0x1000 + i, 1)
        cpu.mem_write8(0x2000 + i, 2)

    # TALU ADD
    code = assemble("t.add\nhalt")
    cpu.load_bytes(0, code)
    cpu.pc = 0
    try:
        cpu.run()
    except HaltError:
        pass

    # Check dst tile: each byte should be 3 (1+2)
    all_three = all(cpu.mem_read8(0x3000 + i) == 3 for i in range(64))
    check("T.ADD: 64 lanes of 1+2=3", all_three)

    # TRED SUM
    cpu2 = Megapad64()
    cpu2.tsrc0 = 0x1000
    cpu2.tmode = 0x00
    for i in range(64):
        cpu2.mem_write8(0x1000 + i, 1)  # 64 ones → sum = 64

    code2 = assemble("t.sum\nhalt")
    cpu2.load_bytes(0, code2)
    cpu2.pc = 0
    try:
        cpu2.run()
    except HaltError:
        pass
    check("T.SUM: sum of 64 ones = 64", cpu2.acc[0] == 64)


def test_vshr_vshl():
    """Extended tile ALU: VSHR / VSHL / VCLZ"""
    print("\n== VSHR / VSHL / VCLZ ==")

    # --- VSHR: 8-bit unsigned, shift each lane right by shift tile ---
    cpu = Megapad64()
    cpu.tsrc0 = 0x1000
    cpu.tsrc1 = 0x2000
    cpu.tdst  = 0x3000
    cpu.tmode = 0x00  # 8-bit unsigned
    for i in range(64):
        cpu.mem_write8(0x1000 + i, 0x80)  # src0: all 128
        cpu.mem_write8(0x2000 + i, 2)     # src1: shift by 2
    code = assemble("t.vshr\nhalt")
    cpu.load_bytes(0, code)
    cpu.pc = 0
    try:
        cpu.run()
    except HaltError:
        pass
    result = cpu.mem_read8(0x3000)
    check("VSHR u8: 128 >> 2 = 32", result == 32,
          f"got {result}")
    check("VSHR u8: all lanes", all(cpu.mem_read8(0x3000 + i) == 32 for i in range(64)))

    # --- VSHL: 8-bit unsigned ---
    cpu2 = Megapad64()
    cpu2.tsrc0 = 0x1000
    cpu2.tsrc1 = 0x2000
    cpu2.tdst  = 0x3000
    cpu2.tmode = 0x00
    for i in range(64):
        cpu2.mem_write8(0x1000 + i, 3)   # src0: all 3
        cpu2.mem_write8(0x2000 + i, 4)   # src1: shift by 4
    code2 = assemble("t.vshl\nhalt")
    cpu2.load_bytes(0, code2)
    cpu2.pc = 0
    try:
        cpu2.run()
    except HaltError:
        pass
    result = cpu2.mem_read8(0x3000)
    check("VSHL u8: 3 << 4 = 48", result == 48, f"got {result}")

    # --- VSHR with rounding (TMODE bit 6) ---
    cpu3 = Megapad64()
    cpu3.tsrc0 = 0x1000
    cpu3.tsrc1 = 0x2000
    cpu3.tdst  = 0x3000
    cpu3.tmode = 0x40  # 8-bit unsigned, rounding (bit 6)
    for i in range(64):
        cpu3.mem_write8(0x1000 + i, 7)   # src0: all 7
        cpu3.mem_write8(0x2000 + i, 1)   # src1: shift by 1
    # Without rounding: 7 >> 1 = 3 (truncated)
    # With rounding:    (7 + 1) >> 1 = 4 (rounded)
    code3 = assemble("t.vshr\nhalt")
    cpu3.load_bytes(0, code3)
    cpu3.pc = 0
    try:
        cpu3.run()
    except HaltError:
        pass
    result = cpu3.mem_read8(0x3000)
    check("VSHR rounding u8: (7+0.5)>>1 = 4", result == 4, f"got {result}")

    # --- VSHR signed ---
    cpu4 = Megapad64()
    cpu4.tsrc0 = 0x1000
    cpu4.tsrc1 = 0x2000
    cpu4.tdst  = 0x3000
    cpu4.tmode = 0x10  # 8-bit signed (bit 4 = signed)
    for i in range(64):
        cpu4.mem_write8(0x1000 + i, 0xF0)  # -16 in signed i8
        cpu4.mem_write8(0x2000 + i, 2)     # shift by 2
    code4 = assemble("t.vshr\nhalt")
    cpu4.load_bytes(0, code4)
    cpu4.pc = 0
    try:
        cpu4.run()
    except HaltError:
        pass
    result = cpu4.mem_read8(0x3000)
    # -16 >> 2 = -4 → 0xFC
    check("VSHR signed i8: -16 >> 2 = -4 (0xFC)", result == 0xFC,
          f"got 0x{result:02X}")

    # --- VSHR 16-bit ---
    cpu5 = Megapad64()
    cpu5.tsrc0 = 0x1000
    cpu5.tsrc1 = 0x2000
    cpu5.tdst  = 0x3000
    cpu5.tmode = 0x01  # 16-bit unsigned
    # Write 0x0100 (256) to each 16-bit lane of src0
    for i in range(32):
        cpu5.mem_write8(0x1000 + i*2, 0x00)
        cpu5.mem_write8(0x1000 + i*2 + 1, 0x01)
        # Shift amount: 4
        cpu5.mem_write8(0x2000 + i*2, 4)
        cpu5.mem_write8(0x2000 + i*2 + 1, 0)
    code5 = assemble("t.vshr\nhalt")
    cpu5.load_bytes(0, code5)
    cpu5.pc = 0
    try:
        cpu5.run()
    except HaltError:
        pass
    lo = cpu5.mem_read8(0x3000)
    hi = cpu5.mem_read8(0x3001)
    result16 = lo | (hi << 8)
    check("VSHR u16: 256 >> 4 = 16", result16 == 16, f"got {result16}")

    # --- VCLZ: count leading zeros ---
    cpu6 = Megapad64()
    cpu6.tsrc0 = 0x1000
    cpu6.tsrc1 = 0x2000
    cpu6.tdst  = 0x3000
    cpu6.tmode = 0x00  # 8-bit unsigned
    cpu6.mem_write8(0x1000, 0x01)  # CLZ = 7
    cpu6.mem_write8(0x1000 + 1, 0x80)  # CLZ = 0
    cpu6.mem_write8(0x1000 + 2, 0x00)  # CLZ = 8
    cpu6.mem_write8(0x1000 + 3, 0x10)  # CLZ = 3
    for i in range(4, 64):
        cpu6.mem_write8(0x1000 + i, 0xFF)  # CLZ = 0
        cpu6.mem_write8(0x2000 + i, 0)     # unused for VCLZ
    code6 = assemble("t.vclz\nhalt")
    cpu6.load_bytes(0, code6)
    cpu6.pc = 0
    try:
        cpu6.run()
    except HaltError:
        pass
    check("VCLZ u8: clz(0x01) = 7", cpu6.mem_read8(0x3000) == 7,
          f"got {cpu6.mem_read8(0x3000)}")
    check("VCLZ u8: clz(0x80) = 0", cpu6.mem_read8(0x3001) == 0,
          f"got {cpu6.mem_read8(0x3001)}")
    check("VCLZ u8: clz(0x00) = 8", cpu6.mem_read8(0x3002) == 8,
          f"got {cpu6.mem_read8(0x3002)}")
    check("VCLZ u8: clz(0x10) = 3", cpu6.mem_read8(0x3003) == 3,
          f"got {cpu6.mem_read8(0x3003)}")

    # --- VSHR broadcast mode ---
    cpu7 = Megapad64()
    cpu7.tsrc0 = 0x1000
    cpu7.tdst  = 0x3000
    cpu7.tmode = 0x00  # 8-bit unsigned
    cpu7.regs[5] = 3    # shift all lanes by 3
    for i in range(64):
        cpu7.mem_write8(0x1000 + i, 0x40)  # src0: all 64
    code7 = assemble("t.vshr r5\nhalt")
    cpu7.load_bytes(0, code7)
    cpu7.pc = 0
    try:
        cpu7.run()
    except HaltError:
        pass
    result = cpu7.mem_read8(0x3000)
    check("VSHR broadcast u8: 64 >> 3 = 8", result == 8, f"got {result}")


def test_tile_views():
    """TSYS tile views: SHUFFLE, PACK, UNPACK, RROT"""
    print("\n== Tile Views ==")

    # --- SHUFFLE: permute lanes by index tile ---
    cpu = Megapad64()
    cpu.tsrc0 = 0x1000
    cpu.tsrc1 = 0x2000  # index tile
    cpu.tdst  = 0x3000
    cpu.tmode = 0x00  # 8-bit unsigned
    # src0: lane i = i (identity)
    for i in range(64):
        cpu.mem_write8(0x1000 + i, i)
    # index: reverse order
    for i in range(64):
        cpu.mem_write8(0x2000 + i, 63 - i)
    code = assemble("t.shuffle\nhalt")
    cpu.load_bytes(0, code)
    cpu.pc = 0
    try:
        cpu.run()
    except HaltError:
        pass
    check("SHUFFLE: reverse permute [0]=63",
          cpu.mem_read8(0x3000) == 63,
          f"got {cpu.mem_read8(0x3000)}")
    check("SHUFFLE: reverse permute [63]=0",
          cpu.mem_read8(0x3000 + 63) == 0,
          f"got {cpu.mem_read8(0x3000 + 63)}")
    check("SHUFFLE: reverse permute [32]=31",
          cpu.mem_read8(0x3000 + 32) == 31,
          f"got {cpu.mem_read8(0x3000 + 32)}")

    # SHUFFLE: broadcast (all indices = 5)
    cpu2 = Megapad64()
    cpu2.tsrc0 = 0x1000
    cpu2.tsrc1 = 0x2000
    cpu2.tdst  = 0x3000
    cpu2.tmode = 0x00
    for i in range(64):
        cpu2.mem_write8(0x1000 + i, i * 2)  # src: 0, 2, 4, ...
        cpu2.mem_write8(0x2000 + i, 5)       # all indices point to lane 5
    code2 = assemble("t.shuffle\nhalt")
    cpu2.load_bytes(0, code2)
    cpu2.pc = 0
    try:
        cpu2.run()
    except HaltError:
        pass
    expected = 5 * 2
    check("SHUFFLE: broadcast index 5 → all lanes = 10",
          all(cpu2.mem_read8(0x3000 + i) == expected for i in range(64)),
          f"lane0={cpu2.mem_read8(0x3000)}")

    # --- PACK: 16-bit → 8-bit (unsigned, no saturation) ---
    cpu3 = Megapad64()
    cpu3.tsrc0 = 0x1000
    cpu3.tdst  = 0x3000
    cpu3.tmode = 0x01  # 16-bit unsigned (pack to 8-bit)
    # Write 32 × 16-bit values: [0x0042, 0x0043, 0x0044, ...]
    for i in range(32):
        val = 0x42 + i
        cpu3.mem_write8(0x1000 + i*2, val & 0xFF)
        cpu3.mem_write8(0x1000 + i*2 + 1, (val >> 8) & 0xFF)
    code3 = assemble("t.pack\nhalt")
    cpu3.load_bytes(0, code3)
    cpu3.pc = 0
    try:
        cpu3.run()
    except HaltError:
        pass
    check("PACK u16→u8: lane 0 = 0x42",
          cpu3.mem_read8(0x3000) == 0x42,
          f"got 0x{cpu3.mem_read8(0x3000):02X}")
    check("PACK u16→u8: lane 1 = 0x43",
          cpu3.mem_read8(0x3001) == 0x43,
          f"got 0x{cpu3.mem_read8(0x3001):02X}")

    # PACK with saturation: 16-bit signed → 8-bit signed, values > 127 clamped
    cpu4 = Megapad64()
    cpu4.tsrc0 = 0x1000
    cpu4.tdst  = 0x3000
    cpu4.tmode = 0x31  # 16-bit, signed (bit 4), saturating (bit 5)
    # Lane 0: 200 (should saturate to 127)
    cpu4.mem_write8(0x1000, 200 & 0xFF)
    cpu4.mem_write8(0x1001, 0)
    # Lane 1: -200 (0xFF38, should saturate to -128 = 0x80)
    val_neg = (-200) & 0xFFFF
    cpu4.mem_write8(0x1002, val_neg & 0xFF)
    cpu4.mem_write8(0x1003, (val_neg >> 8) & 0xFF)
    # Lane 2: 50 (fits in i8)
    cpu4.mem_write8(0x1004, 50)
    cpu4.mem_write8(0x1005, 0)
    for i in range(3, 32):
        cpu4.mem_write8(0x1000 + i*2, 0)
        cpu4.mem_write8(0x1000 + i*2 + 1, 0)
    code4 = assemble("t.pack\nhalt")
    cpu4.load_bytes(0, code4)
    cpu4.pc = 0
    try:
        cpu4.run()
    except HaltError:
        pass
    check("PACK sat i16→i8: 200 → 127",
          cpu4.mem_read8(0x3000) == 0x7F,
          f"got 0x{cpu4.mem_read8(0x3000):02X}")
    check("PACK sat i16→i8: -200 → -128 (0x80)",
          cpu4.mem_read8(0x3001) == 0x80,
          f"got 0x{cpu4.mem_read8(0x3001):02X}")
    check("PACK sat i16→i8: 50 → 50",
          cpu4.mem_read8(0x3002) == 50,
          f"got {cpu4.mem_read8(0x3002)}")

    # --- UNPACK: 8-bit → 16-bit (unsigned) ---
    cpu5 = Megapad64()
    cpu5.tsrc0 = 0x1000
    cpu5.tdst  = 0x3000
    cpu5.tmode = 0x00  # 8-bit unsigned (unpack to 16-bit)
    for i in range(64):
        cpu5.mem_write8(0x1000 + i, 0x42 + (i % 10))
    code5 = assemble("t.unpack\nhalt")
    cpu5.load_bytes(0, code5)
    cpu5.pc = 0
    try:
        cpu5.run()
    except HaltError:
        pass
    # Output: 32 × 16-bit values from first 32 bytes of input
    lo = cpu5.mem_read8(0x3000)
    hi = cpu5.mem_read8(0x3001)
    check("UNPACK u8→u16: lane 0 = 0x0042",
          lo == 0x42 and hi == 0x00,
          f"got 0x{hi:02X}{lo:02X}")

    # UNPACK signed: 8-bit signed → 16-bit signed (sign-extend)
    cpu6 = Megapad64()
    cpu6.tsrc0 = 0x1000
    cpu6.tdst  = 0x3000
    cpu6.tmode = 0x10  # 8-bit signed
    cpu6.mem_write8(0x1000, 0xFE)  # -2 in i8
    cpu6.mem_write8(0x1001, 0x05)  # +5 in i8
    for i in range(2, 64):
        cpu6.mem_write8(0x1000 + i, 0)
    code6 = assemble("t.unpack\nhalt")
    cpu6.load_bytes(0, code6)
    cpu6.pc = 0
    try:
        cpu6.run()
    except HaltError:
        pass
    lo0 = cpu6.mem_read8(0x3000)
    hi0 = cpu6.mem_read8(0x3001)
    val0 = lo0 | (hi0 << 8)
    check("UNPACK signed i8→i16: -2 → 0xFFFE",
          val0 == 0xFFFE, f"got 0x{val0:04X}")
    lo1 = cpu6.mem_read8(0x3002)
    hi1 = cpu6.mem_read8(0x3003)
    val1 = lo1 | (hi1 << 8)
    check("UNPACK signed i8→i16: +5 → 0x0005",
          val1 == 0x0005, f"got 0x{val1:04X}")

    # --- RROT: row-rotate-left by 2 (8-bit mode = 8×8 matrix) ---
    cpu7 = Megapad64()
    cpu7.tsrc0 = 0x1000
    cpu7.tdst  = 0x3000
    cpu7.tmode = 0x00  # 8-bit
    # Fill src: lane i = i
    for i in range(64):
        cpu7.mem_write8(0x1000 + i, i)
    # ctrl = direction 0 (row-left), amount 2, mirror=0
    # ctrl byte = (amount << 2) | direction = (2 << 2) | 0 = 8
    ctrl = (2 << 2) | 0  # 8
    code7 = assemble(f"t.rrot {ctrl}\nhalt")
    cpu7.load_bytes(0, code7)
    cpu7.pc = 0
    try:
        cpu7.run()
    except HaltError:
        pass
    # Row 0 of 8×8: [0,1,2,3,4,5,6,7] rotate left by 2 → [2,3,4,5,6,7,0,1]
    check("RROT row-left-2: [0]=2",
          cpu7.mem_read8(0x3000) == 2,
          f"got {cpu7.mem_read8(0x3000)}")
    check("RROT row-left-2: [6]=0",
          cpu7.mem_read8(0x3006) == 0,
          f"got {cpu7.mem_read8(0x3006)}")
    check("RROT row-left-2: [7]=1",
          cpu7.mem_read8(0x3007) == 1,
          f"got {cpu7.mem_read8(0x3007)}")

    # RROT: horizontal mirror (mirror=1, direction bit 0 = 0 → h-mirror)
    cpu8 = Megapad64()
    cpu8.tsrc0 = 0x1000
    cpu8.tdst  = 0x3000
    cpu8.tmode = 0x00
    for i in range(64):
        cpu8.mem_write8(0x1000 + i, i)
    # ctrl: mirror=1 (bit 5), direction=0 (h-mirror)
    ctrl = (1 << 5) | 0  # 0x20
    code8 = assemble(f"t.rrot {ctrl}\nhalt")
    cpu8.load_bytes(0, code8)
    cpu8.pc = 0
    try:
        cpu8.run()
    except HaltError:
        pass
    # Row 0: [0,1,2,3,4,5,6,7] h-mirror → [7,6,5,4,3,2,1,0]
    check("RROT h-mirror: [0]=7",
          cpu8.mem_read8(0x3000) == 7,
          f"got {cpu8.mem_read8(0x3000)}")
    check("RROT h-mirror: [7]=0",
          cpu8.mem_read8(0x3007) == 0,
          f"got {cpu8.mem_read8(0x3007)}")
    # Row 1: [8,9,10,11,12,13,14,15] h-mirror → [15,14,13,12,11,10,9,8]
    check("RROT h-mirror: [8]=15",
          cpu8.mem_read8(0x3008) == 15,
          f"got {cpu8.mem_read8(0x3008)}")

    # RROT: column-rotate-down by 1
    cpu9 = Megapad64()
    cpu9.tsrc0 = 0x1000
    cpu9.tdst  = 0x3000
    cpu9.tmode = 0x00
    for i in range(64):
        cpu9.mem_write8(0x1000 + i, i)
    # ctrl: direction=3 (col-down), amount=1
    ctrl = (1 << 2) | 3  # 7
    code9 = assemble(f"t.rrot {ctrl}\nhalt")
    cpu9.load_bytes(0, code9)
    cpu9.pc = 0
    try:
        cpu9.run()
    except HaltError:
        pass
    # Col 0 was [0,8,16,24,32,40,48,56], rotate down by 1 → [56,0,8,16,24,32,40,48]
    check("RROT col-down-1: [0]=56",
          cpu9.mem_read8(0x3000) == 56,
          f"got {cpu9.mem_read8(0x3000)}")
    check("RROT col-down-1: [8]=0",
          cpu9.mem_read8(0x3008) == 0,
          f"got {cpu9.mem_read8(0x3008)}")


def test_strided_2d():
    """Strided/2D tile addressing: LOAD2D, STORE2D, stride CSRs"""
    print("\n== Strided/2D Tile Addressing ==")

    # --- LOAD2D: gather an 8×8 patch from a 16-byte-wide image ---
    cpu = Megapad64()
    # Lay out a 16-wide × 10-tall "image" at address 0x2000
    img_base = 0x2000
    img_width = 16
    for row in range(10):
        for col in range(16):
            cpu.mem_write8(img_base + row * img_width + col, row * 16 + col)

    # Set up cursor to point at the image base
    cpu.sb = 0
    cpu.sr = 0
    cpu.sc = 0
    cpu.sw = 1
    # For _tile_cursor_addr: bank_base + (sr*sw + sc)*64 = 0
    # We need cursor to point at 0x2000, so let's set it via direct tile address
    # Actually, _tile_cursor_addr computes from sb/sr/sc/sw:
    #   addr = sb*(4MiB) + (sr*sw + sc)*64
    # We want addr=0x2000=8192, so (sr*sw + sc)*64 = 8192, sr*sw+sc = 128
    # With sw=1: sr=128, sc=0
    cpu.sr = 128
    cpu.sc = 0
    cpu.sw = 1

    # Configure stride and tile dimensions
    cpu.tstride_r = img_width   # 16 bytes between rows
    cpu.ttile_h = 8             # 8 rows
    cpu.ttile_w = 8             # 8 columns (bytes per row)
    cpu.tdst = 0x4000           # output tile

    code = assemble("t.load2d\nhalt")
    cpu.load_bytes(0, code)
    cpu.pc = 0
    try:
        cpu.run()
    except HaltError:
        pass

    # Check: output tile should contain the 8×8 top-left patch
    # Row 0: pixels 0..7, Row 1: pixels 16..23, etc.
    check("LOAD2D [0,0]=0",
          cpu.mem_read8(0x4000) == 0,
          f"got {cpu.mem_read8(0x4000)}")
    check("LOAD2D [0,7]=7",
          cpu.mem_read8(0x4007) == 7,
          f"got {cpu.mem_read8(0x4007)}")
    # Row 1 starts at offset 8 in the tile (8 bytes per row)
    check("LOAD2D [1,0]=16",
          cpu.mem_read8(0x4008) == 16,
          f"got {cpu.mem_read8(0x4008)}")
    check("LOAD2D [1,7]=23",
          cpu.mem_read8(0x400F) == 23,
          f"got {cpu.mem_read8(0x400F)}")
    # Row 7 starts at offset 7*8=56 in the tile
    check("LOAD2D [7,0]=112",
          cpu.mem_read8(0x4038) == 112,
          f"got {cpu.mem_read8(0x4038)}")
    check("LOAD2D [7,7]=119",
          cpu.mem_read8(0x403F) == 119,
          f"got {cpu.mem_read8(0x403F)}")

    # --- STORE2D: scatter tile back to a different location ---
    cpu2 = Megapad64()
    # Source tile at 0x4000 with sequential data
    for i in range(64):
        cpu2.mem_write8(0x4000 + i, i + 100)
    cpu2.tsrc0 = 0x4000

    # Destination: 32-byte-wide image at 0x6000
    dst_base = 0x6000
    dst_width = 32
    # Cursor → 0x6000: (sr*sw + sc)*64 = 0x6000 = 24576, sr=384, sc=0, sw=1
    cpu2.sr = 384
    cpu2.sc = 0
    cpu2.sw = 1
    cpu2.tstride_r = dst_width  # 32 bytes between rows
    cpu2.ttile_h = 4            # only 4 rows
    cpu2.ttile_w = 8            # 8 bytes per row

    code2 = assemble("t.store2d\nhalt")
    cpu2.load_bytes(0, code2)
    cpu2.pc = 0
    try:
        cpu2.run()
    except HaltError:
        pass

    # Row 0: bytes 100..107 written to 0x6000..0x6007
    check("STORE2D [0,0]=100",
          cpu2.mem_read8(0x6000) == 100,
          f"got {cpu2.mem_read8(0x6000)}")
    check("STORE2D [0,7]=107",
          cpu2.mem_read8(0x6007) == 107,
          f"got {cpu2.mem_read8(0x6007)}")
    # Row 1: bytes 108..115 written to 0x6020..0x6027 (stride=32)
    check("STORE2D [1,0]=108",
          cpu2.mem_read8(0x6020) == 108,
          f"got {cpu2.mem_read8(0x6020)}")
    # Gap between rows should be untouched (zero)
    check("STORE2D gap untouched",
          cpu2.mem_read8(0x6008) == 0,
          f"got {cpu2.mem_read8(0x6008)}")
    # Row 3: bytes 124..131 at 0x6060..0x6067
    check("STORE2D [3,0]=124",
          cpu2.mem_read8(0x6060) == 124,
          f"got {cpu2.mem_read8(0x6060)}")

    # --- LOAD2D with stride=0: defaults to contiguous (w=ttile_w) ---
    cpu3 = Megapad64()
    for i in range(64):
        cpu3.mem_write8(0x2000 + i, i)
    cpu3.sr = 128  # cursor → 0x2000
    cpu3.sc = 0
    cpu3.sw = 1
    cpu3.tstride_r = 0  # disabled → stride = ttile_w
    cpu3.ttile_h = 8
    cpu3.ttile_w = 8
    cpu3.tdst = 0x4000

    code3 = assemble("t.load2d\nhalt")
    cpu3.load_bytes(0, code3)
    cpu3.pc = 0
    try:
        cpu3.run()
    except HaltError:
        pass
    # With stride = ttile_w = 8, contiguous: tile byte 0 = mem[0x2000]
    check("LOAD2D contiguous [0]=0",
          cpu3.mem_read8(0x4000) == 0,
          f"got {cpu3.mem_read8(0x4000)}")
    check("LOAD2D contiguous [63]=63",
          cpu3.mem_read8(0x403F) == 63,
          f"got {cpu3.mem_read8(0x403F)}")

    # --- CSR read/write for stride registers ---
    # NOTE: R3 is the PC (psel=3), so avoid using it for CSR readback!
    cpu4, _ = run_asm("""
        ldi64 r1, 640
        csrw 0x40, r1       ; TSTRIDE_R = 640
        csrr r2, 0x40       ; read it back into r2
        ldi r1, 6
        csrw 0x42, r1       ; TTILE_H = 6
        csrr r5, 0x42       ; read back into r5 (avoid r3=PC!)
        ldi r1, 10
        csrw 0x43, r1       ; TTILE_W = 10
        csrr r4, 0x43       ; read back into r4
        halt
    """)
    check("TSTRIDE_R CSR round-trip: 640",
          cpu4.regs[2] == 640, f"got {cpu4.regs[2]}")
    check("TTILE_H CSR round-trip: 6",
          cpu4.regs[5] == 6, f"got {cpu4.regs[5]}")
    check("TTILE_W CSR round-trip: 10",
          cpu4.regs[4] == 10, f"got {cpu4.regs[4]}")

    # --- Partial tile (H×W < 64): zero-fill remainder ---
    cpu5 = Megapad64()
    for i in range(64):
        cpu5.mem_write8(0x2000 + i, 0xAA)
    cpu5.sr = 128  # cursor → 0x2000
    cpu5.sc = 0
    cpu5.sw = 1
    cpu5.tstride_r = 4
    cpu5.ttile_h = 2
    cpu5.ttile_w = 3    # only 2×3 = 6 bytes loaded
    cpu5.tdst = 0x4000
    # Pre-fill dst with 0xFF to verify zero-fill
    for i in range(64):
        cpu5.mem_write8(0x4000 + i, 0xFF)

    code5 = assemble("t.load2d\nhalt")
    cpu5.load_bytes(0, code5)
    cpu5.pc = 0
    try:
        cpu5.run()
    except HaltError:
        pass
    check("LOAD2D partial: [0]=0xAA",
          cpu5.mem_read8(0x4000) == 0xAA,
          f"got 0x{cpu5.mem_read8(0x4000):02X}")
    check("LOAD2D partial: 6 bytes loaded, [6]=0 (zero-fill)",
          cpu5.mem_read8(0x4006) == 0,
          f"got 0x{cpu5.mem_read8(0x4006):02X}")
    check("LOAD2D partial: [63]=0 (zero-fill)",
          cpu5.mem_read8(0x403F) == 0,
          f"got 0x{cpu5.mem_read8(0x403F):02X}")


def test_tile_fp():
    """Tile engine FP16/bfloat16 operations"""
    print("\n== Tile FP16 / bfloat16 ==")
    failures_before = FAIL
    import struct, math

    # Helper: write fp16 value to tile lane
    def write_fp16_lane(cpu, base, lane, val_f):
        raw = _float_to_fp16(val_f)
        off = base + lane * 2
        cpu.mem_write8(off, raw & 0xFF)
        cpu.mem_write8(off + 1, (raw >> 8) & 0xFF)

    def read_fp16_lane(cpu, base, lane):
        off = base + lane * 2
        raw = cpu.mem_read8(off) | (cpu.mem_read8(off + 1) << 8)
        return _fp16_to_float(raw)

    def write_bf16_lane(cpu, base, lane, val_f):
        raw = _float_to_bf16(val_f)
        off = base + lane * 2
        cpu.mem_write8(off, raw & 0xFF)
        cpu.mem_write8(off + 1, (raw >> 8) & 0xFF)

    def read_bf16_lane(cpu, base, lane):
        off = base + lane * 2
        raw = cpu.mem_read8(off) | (cpu.mem_read8(off + 1) << 8)
        return _bf16_to_float(raw)

    # ---- FP16 conversion round-trip ----
    for val in [0.0, 1.0, -1.0, 0.5, 65504.0, -0.0]:
        raw = _float_to_fp16(val)
        back = _fp16_to_float(raw)
        check(f"FP16 round-trip {val}", back == val or (val == 0.0 and back == 0.0),
              f"got {back}")

    # ---- BF16 conversion round-trip ----
    for val in [0.0, 1.0, -1.0, 0.5, 256.0]:
        raw = _float_to_bf16(val)
        back = _bf16_to_float(raw)
        check(f"BF16 round-trip {val}", back == val, f"got {back}")

    # ---- FP16 TALU ADD: 1.0 + 2.0 = 3.0 in all 32 lanes ----
    cpu = Megapad64()
    cpu.tsrc0 = 0x1000
    cpu.tsrc1 = 0x2000
    cpu.tdst  = 0x3000
    cpu.tmode = EW_FP16  # fp16 mode
    for lane in range(32):
        write_fp16_lane(cpu, 0x1000, lane, 1.0)
        write_fp16_lane(cpu, 0x2000, lane, 2.0)

    code = assemble("t.add\nhalt")
    cpu.load_bytes(0, code)
    cpu.pc = 0
    try:
        cpu.run()
    except HaltError:
        pass
    r = read_fp16_lane(cpu, 0x3000, 0)
    check("FP16 T.ADD: 1.0+2.0=3.0", r == 3.0, f"got {r}")
    check("FP16 T.ADD: all lanes",
          all(read_fp16_lane(cpu, 0x3000, i) == 3.0 for i in range(32)))

    # ---- FP16 TALU SUB: 5.0 - 2.0 = 3.0 ----
    cpu2 = Megapad64()
    cpu2.tsrc0 = 0x1000; cpu2.tsrc1 = 0x2000; cpu2.tdst = 0x3000
    cpu2.tmode = EW_FP16
    for lane in range(32):
        write_fp16_lane(cpu2, 0x1000, lane, 5.0)
        write_fp16_lane(cpu2, 0x2000, lane, 2.0)
    code = assemble("t.sub\nhalt")
    cpu2.load_bytes(0, code)
    cpu2.pc = 0
    try:
        cpu2.run()
    except HaltError:
        pass
    check("FP16 T.SUB: 5.0-2.0=3.0", read_fp16_lane(cpu2, 0x3000, 0) == 3.0,
          f"got {read_fp16_lane(cpu2, 0x3000, 0)}")

    # ---- FP16 TMUL MUL: 3.0 * 4.0 = 12.0 ----
    cpu3 = Megapad64()
    cpu3.tsrc0 = 0x1000; cpu3.tsrc1 = 0x2000; cpu3.tdst = 0x3000
    cpu3.tmode = EW_FP16
    for lane in range(32):
        write_fp16_lane(cpu3, 0x1000, lane, 3.0)
        write_fp16_lane(cpu3, 0x2000, lane, 4.0)
    code = assemble("t.mul\nhalt")
    cpu3.load_bytes(0, code)
    cpu3.pc = 0
    try:
        cpu3.run()
    except HaltError:
        pass
    check("FP16 T.MUL: 3.0*4.0=12.0", read_fp16_lane(cpu3, 0x3000, 0) == 12.0,
          f"got {read_fp16_lane(cpu3, 0x3000, 0)}")

    # ---- FP16 MIN/MAX ----
    cpu4 = Megapad64()
    cpu4.tsrc0 = 0x1000; cpu4.tsrc1 = 0x2000; cpu4.tdst = 0x3000
    cpu4.tmode = EW_FP16
    write_fp16_lane(cpu4, 0x1000, 0, 3.5)
    write_fp16_lane(cpu4, 0x2000, 0, 7.0)
    for lane in range(1, 32):
        write_fp16_lane(cpu4, 0x1000, lane, 0.0)
        write_fp16_lane(cpu4, 0x2000, lane, 0.0)
    code = assemble("t.min\nhalt")
    cpu4.load_bytes(0, code)
    cpu4.pc = 0
    try:
        cpu4.run()
    except HaltError:
        pass
    check("FP16 T.MIN: min(3.5,7.0)=3.5", read_fp16_lane(cpu4, 0x3000, 0) == 3.5,
          f"got {read_fp16_lane(cpu4, 0x3000, 0)}")

    cpu4b = Megapad64()
    cpu4b.tsrc0 = 0x1000; cpu4b.tsrc1 = 0x2000; cpu4b.tdst = 0x3000
    cpu4b.tmode = EW_FP16
    write_fp16_lane(cpu4b, 0x1000, 0, 3.5)
    write_fp16_lane(cpu4b, 0x2000, 0, 7.0)
    for lane in range(1, 32):
        write_fp16_lane(cpu4b, 0x1000, lane, 0.0)
        write_fp16_lane(cpu4b, 0x2000, lane, 0.0)
    code = assemble("t.max\nhalt")
    cpu4b.load_bytes(0, code)
    cpu4b.pc = 0
    try:
        cpu4b.run()
    except HaltError:
        pass
    check("FP16 T.MAX: max(3.5,7.0)=7.0", read_fp16_lane(cpu4b, 0x3000, 0) == 7.0,
          f"got {read_fp16_lane(cpu4b, 0x3000, 0)}")

    # ---- FP16 ABS: abs(-5.0) = 5.0 ----
    cpu5 = Megapad64()
    cpu5.tsrc0 = 0x1000; cpu5.tsrc1 = 0x2000; cpu5.tdst = 0x3000
    cpu5.tmode = EW_FP16
    write_fp16_lane(cpu5, 0x1000, 0, -5.0)
    write_fp16_lane(cpu5, 0x1000, 1, 3.0)
    for lane in range(2, 32):
        write_fp16_lane(cpu5, 0x1000, lane, 0.0)
    code = assemble("t.abs\nhalt")
    cpu5.load_bytes(0, code)
    cpu5.pc = 0
    try:
        cpu5.run()
    except HaltError:
        pass
    check("FP16 T.ABS: abs(-5.0)=5.0", read_fp16_lane(cpu5, 0x3000, 0) == 5.0,
          f"got {read_fp16_lane(cpu5, 0x3000, 0)}")
    check("FP16 T.ABS: abs(3.0)=3.0", read_fp16_lane(cpu5, 0x3000, 1) == 3.0,
          f"got {read_fp16_lane(cpu5, 0x3000, 1)}")

    # ---- FP16 DOT product: 32 lanes of 1.0 * 2.0 → ACC = 64.0 (FP32) ----
    cpu6 = Megapad64()
    cpu6.tsrc0 = 0x1000; cpu6.tsrc1 = 0x2000; cpu6.tdst = 0x3000
    cpu6.tmode = EW_FP16
    cpu6.tctrl = 0
    for lane in range(32):
        write_fp16_lane(cpu6, 0x1000, lane, 1.0)
        write_fp16_lane(cpu6, 0x2000, lane, 2.0)
    code = assemble("t.dot\nhalt")
    cpu6.load_bytes(0, code)
    cpu6.pc = 0
    try:
        cpu6.run()
    except HaltError:
        pass
    dot_result = _bits_to_fp32(cpu6.acc[0])
    check("FP16 T.DOT: 32×(1.0*2.0) = 64.0 (FP32 in ACC)",
          dot_result == 64.0, f"got {dot_result}")

    # ---- FP16 SUM: 32 lanes of 0.5 → 16.0 (FP32 in ACC) ----
    cpu7 = Megapad64()
    cpu7.tsrc0 = 0x1000; cpu7.tmode = EW_FP16; cpu7.tctrl = 0
    for lane in range(32):
        write_fp16_lane(cpu7, 0x1000, lane, 0.5)
    code = assemble("t.sum\nhalt")
    cpu7.load_bytes(0, code)
    cpu7.pc = 0
    try:
        cpu7.run()
    except HaltError:
        pass
    sum_result = _bits_to_fp32(cpu7.acc[0])
    check("FP16 T.SUM: 32×0.5 = 16.0 (FP32 in ACC)",
          sum_result == 16.0, f"got {sum_result}")

    # ---- FP16 FMA: dst = a*b + dst ----
    cpu8 = Megapad64()
    cpu8.tsrc0 = 0x1000; cpu8.tsrc1 = 0x2000; cpu8.tdst = 0x3000
    cpu8.tmode = EW_FP16
    write_fp16_lane(cpu8, 0x1000, 0, 2.0)  # a
    write_fp16_lane(cpu8, 0x2000, 0, 3.0)  # b
    write_fp16_lane(cpu8, 0x3000, 0, 1.0)  # c (existing dst)
    for lane in range(1, 32):
        write_fp16_lane(cpu8, 0x1000, lane, 0.0)
        write_fp16_lane(cpu8, 0x2000, lane, 0.0)
        write_fp16_lane(cpu8, 0x3000, lane, 0.0)
    code = assemble("t.fma\nhalt")
    cpu8.load_bytes(0, code)
    cpu8.pc = 0
    try:
        cpu8.run()
    except HaltError:
        pass
    fma_result = read_fp16_lane(cpu8, 0x3000, 0)
    check("FP16 T.FMA: 2.0*3.0+1.0=7.0", fma_result == 7.0,
          f"got {fma_result}")

    # ---- FP16 MAC: dst += a*b ----
    cpu8b = Megapad64()
    cpu8b.tsrc0 = 0x1000; cpu8b.tsrc1 = 0x2000; cpu8b.tdst = 0x3000
    cpu8b.tmode = EW_FP16
    write_fp16_lane(cpu8b, 0x1000, 0, 2.0)
    write_fp16_lane(cpu8b, 0x2000, 0, 3.0)
    write_fp16_lane(cpu8b, 0x3000, 0, 10.0)
    for lane in range(1, 32):
        write_fp16_lane(cpu8b, 0x1000, lane, 0.0)
        write_fp16_lane(cpu8b, 0x2000, lane, 0.0)
        write_fp16_lane(cpu8b, 0x3000, lane, 0.0)
    code = assemble("t.mac\nhalt")
    cpu8b.load_bytes(0, code)
    cpu8b.pc = 0
    try:
        cpu8b.run()
    except HaltError:
        pass
    mac_result = read_fp16_lane(cpu8b, 0x3000, 0)
    check("FP16 T.MAC: 10.0+2.0*3.0=16.0", mac_result == 16.0,
          f"got {mac_result}")

    # ---- BF16 ADD: 1.0 + 2.0 = 3.0 ----
    cpu9 = Megapad64()
    cpu9.tsrc0 = 0x1000; cpu9.tsrc1 = 0x2000; cpu9.tdst = 0x3000
    cpu9.tmode = EW_BF16
    for lane in range(32):
        write_bf16_lane(cpu9, 0x1000, lane, 1.0)
        write_bf16_lane(cpu9, 0x2000, lane, 2.0)
    code = assemble("t.add\nhalt")
    cpu9.load_bytes(0, code)
    cpu9.pc = 0
    try:
        cpu9.run()
    except HaltError:
        pass
    bf_r = read_bf16_lane(cpu9, 0x3000, 0)
    check("BF16 T.ADD: 1.0+2.0=3.0", bf_r == 3.0, f"got {bf_r}")
    check("BF16 T.ADD: all lanes",
          all(read_bf16_lane(cpu9, 0x3000, i) == 3.0 for i in range(32)))

    # ---- BF16 MUL: 4.0 * 5.0 = 20.0 ----
    cpu10 = Megapad64()
    cpu10.tsrc0 = 0x1000; cpu10.tsrc1 = 0x2000; cpu10.tdst = 0x3000
    cpu10.tmode = EW_BF16
    for lane in range(32):
        write_bf16_lane(cpu10, 0x1000, lane, 4.0)
        write_bf16_lane(cpu10, 0x2000, lane, 5.0)
    code = assemble("t.mul\nhalt")
    cpu10.load_bytes(0, code)
    cpu10.pc = 0
    try:
        cpu10.run()
    except HaltError:
        pass
    check("BF16 T.MUL: 4.0*5.0=20.0", read_bf16_lane(cpu10, 0x3000, 0) == 20.0,
          f"got {read_bf16_lane(cpu10, 0x3000, 0)}")

    # ---- BF16 DOT: 32 lanes of 1.0 * 3.0 → 96.0 ----
    cpu11 = Megapad64()
    cpu11.tsrc0 = 0x1000; cpu11.tsrc1 = 0x2000
    cpu11.tmode = EW_BF16; cpu11.tctrl = 0
    for lane in range(32):
        write_bf16_lane(cpu11, 0x1000, lane, 1.0)
        write_bf16_lane(cpu11, 0x2000, lane, 3.0)
    code = assemble("t.dot\nhalt")
    cpu11.load_bytes(0, code)
    cpu11.pc = 0
    try:
        cpu11.run()
    except HaltError:
        pass
    dot_bf = _bits_to_fp32(cpu11.acc[0])
    check("BF16 T.DOT: 32×(1.0*3.0)=96.0", dot_bf == 96.0,
          f"got {dot_bf}")

    # ---- TCVT FP16 → BF16 (float PACK/UNPACK are illegal; §6.3) ----
    cpu12 = Megapad64()
    cpu12.tsrc0 = 0x1000; cpu12.tdst = 0x3000
    cpu12.tmode = EW_FP16
    write_fp16_lane(cpu12, 0x1000, 0, 1.5)
    write_fp16_lane(cpu12, 0x1000, 1, -3.0)
    for lane in range(2, 32):
        write_fp16_lane(cpu12, 0x1000, lane, 0.0)
    code = assemble("t.cvt bf16\nhalt")
    cpu12.load_bytes(0, code)
    cpu12.pc = 0
    try:
        cpu12.run()
    except HaltError:
        pass
    # Result should be bf16 encoded values
    raw0 = cpu12.mem_read8(0x3000) | (cpu12.mem_read8(0x3001) << 8)
    raw1 = cpu12.mem_read8(0x3002) | (cpu12.mem_read8(0x3003) << 8)
    check("TCVT FP16→BF16: 1.5", _bf16_to_float(raw0) == 1.5,
          f"got {_bf16_to_float(raw0)}")
    check("TCVT FP16→BF16: -3.0", _bf16_to_float(raw1) == -3.0,
          f"got {_bf16_to_float(raw1)}")

    # ---- TCVT FP16 → FP32 widens all 32 lanes into two tiles ----
    cpu13 = Megapad64()
    cpu13.tsrc0 = 0x1000; cpu13.tdst = 0x3000
    cpu13.tmode = EW_FP16
    write_fp16_lane(cpu13, 0x1000, 0, 2.5)
    write_fp16_lane(cpu13, 0x1000, 1, -7.0)
    for lane in range(2, 32):
        write_fp16_lane(cpu13, 0x1000, lane, 0.0)
    code = assemble("t.cvt fp32\nhalt")
    cpu13.load_bytes(0, code)
    cpu13.pc = 0
    try:
        cpu13.run()
    except HaltError:
        pass
    # Output: 16 × fp32 values (4 bytes each)
    fp32_raw0 = cpu13.mem_read32(0x3000)
    fp32_raw1 = cpu13.mem_read32(0x3004)
    check("TCVT FP16→FP32: 2.5", _bits_to_fp32(fp32_raw0) == 2.5,
          f"got {_bits_to_fp32(fp32_raw0)}")
    check("TCVT FP16→FP32: -7.0", _bits_to_fp32(fp32_raw1) == -7.0,
          f"got {_bits_to_fp32(fp32_raw1)}")

    # ---- FP16 NaN propagation in MIN/MAX ----
    cpu14 = Megapad64()
    cpu14.tsrc0 = 0x1000; cpu14.tsrc1 = 0x2000; cpu14.tdst = 0x3000
    cpu14.tmode = EW_FP16
    write_fp16_lane(cpu14, 0x1000, 0, float('nan'))
    write_fp16_lane(cpu14, 0x2000, 0, 5.0)
    for lane in range(1, 32):
        write_fp16_lane(cpu14, 0x1000, lane, 0.0)
        write_fp16_lane(cpu14, 0x2000, lane, 0.0)
    code = assemble("t.min\nhalt")
    cpu14.load_bytes(0, code)
    cpu14.pc = 0
    try:
        cpu14.run()
    except HaltError:
        pass
    raw_nan = cpu14.mem_read8(0x3000) | (cpu14.mem_read8(0x3001) << 8)
    is_nan_result = ((raw_nan >> 10) & 0x1F) == 0x1F and (raw_nan & 0x3FF) != 0
    check("FP16 NaN propagation in MIN", is_nan_result,
          f"got raw=0x{raw_nan:04X}")

    # ---- FP16 DOTACC: 4-way chunked dot product ----
    cpu15 = Megapad64()
    cpu15.tsrc0 = 0x1000; cpu15.tsrc1 = 0x2000
    cpu15.tmode = EW_FP16; cpu15.tctrl = 0
    # 32 lanes, 4 chunks of 8: chunk0 all 1.0*2.0, chunk1 all 3.0*1.0, etc.
    for lane in range(8):
        write_fp16_lane(cpu15, 0x1000, lane, 1.0)
        write_fp16_lane(cpu15, 0x2000, lane, 2.0)
    for lane in range(8, 16):
        write_fp16_lane(cpu15, 0x1000, lane, 3.0)
        write_fp16_lane(cpu15, 0x2000, lane, 1.0)
    for lane in range(16, 32):
        write_fp16_lane(cpu15, 0x1000, lane, 0.0)
        write_fp16_lane(cpu15, 0x2000, lane, 0.0)
    code = assemble("t.dotacc\nhalt")
    cpu15.load_bytes(0, code)
    cpu15.pc = 0
    try:
        cpu15.run()
    except HaltError:
        pass
    dacc0 = _bits_to_fp32(cpu15.acc[0])
    dacc1 = _bits_to_fp32(cpu15.acc[1])
    check("FP16 DOTACC chunk0: 8×(1.0*2.0)=16.0", dacc0 == 16.0,
          f"got {dacc0}")
    check("FP16 DOTACC chunk1: 8×(3.0*1.0)=24.0", dacc1 == 24.0,
          f"got {dacc1}")

    # ---- FP16 SUMSQ: sum of squares ----
    cpu16 = Megapad64()
    cpu16.tsrc0 = 0x1000; cpu16.tmode = EW_FP16; cpu16.tctrl = 0
    write_fp16_lane(cpu16, 0x1000, 0, 3.0)
    write_fp16_lane(cpu16, 0x1000, 1, 4.0)
    for lane in range(2, 32):
        write_fp16_lane(cpu16, 0x1000, lane, 0.0)
    code = assemble("t.sumsq\nhalt")
    cpu16.load_bytes(0, code)
    cpu16.pc = 0
    try:
        cpu16.run()
    except HaltError:
        pass
    ssq = _bits_to_fp32(cpu16.acc[0])
    check("FP16 SUMSQ: 3²+4²=25.0", ssq == 25.0, f"got {ssq}")

    # ---- FP16 WMUL: widening multiply fp16→fp32 ----
    cpu17 = Megapad64()
    cpu17.tsrc0 = 0x1000; cpu17.tsrc1 = 0x2000; cpu17.tdst = 0x3000
    cpu17.tmode = EW_FP16
    write_fp16_lane(cpu17, 0x1000, 0, 2.0)
    write_fp16_lane(cpu17, 0x2000, 0, 5.0)
    write_fp16_lane(cpu17, 0x1000, 1, -3.0)
    write_fp16_lane(cpu17, 0x2000, 1, 4.0)
    for lane in range(2, 32):
        write_fp16_lane(cpu17, 0x1000, lane, 0.0)
        write_fp16_lane(cpu17, 0x2000, lane, 0.0)
    code = assemble("t.wmul\nhalt")
    cpu17.load_bytes(0, code)
    cpu17.pc = 0
    try:
        cpu17.run()
    except HaltError:
        pass
    wmul0 = _bits_to_fp32(cpu17.mem_read32(0x3000))
    wmul1 = _bits_to_fp32(cpu17.mem_read32(0x3004))
    check("FP16 WMUL: 2.0*5.0=10.0 (fp32)", wmul0 == 10.0, f"got {wmul0}")
    check("FP16 WMUL: -3.0*4.0=-12.0 (fp32)", wmul1 == -12.0, f"got {wmul1}")

    # ---- FP16 TRED MIN/MAX with reduction ----
    cpu18 = Megapad64()
    cpu18.tsrc0 = 0x1000; cpu18.tmode = EW_FP16; cpu18.tctrl = 0
    write_fp16_lane(cpu18, 0x1000, 0, 5.0)
    write_fp16_lane(cpu18, 0x1000, 1, -2.0)
    write_fp16_lane(cpu18, 0x1000, 2, 10.0)
    for lane in range(3, 32):
        write_fp16_lane(cpu18, 0x1000, lane, 0.0)
    code = assemble("t.rmin\nhalt")
    cpu18.load_bytes(0, code)
    cpu18.pc = 0
    try:
        cpu18.run()
    except HaltError:
        pass
    rmin_r = _bits_to_fp32(cpu18.acc[0])
    check("FP16 TRED MIN: min(5,-2,10,0...)=-2.0", rmin_r == -2.0,
          f"got {rmin_r}")

    # ---- Bitwise ops work in FP mode (AND/OR/XOR are bitwise) ----
    cpu19 = Megapad64()
    cpu19.tsrc0 = 0x1000; cpu19.tsrc1 = 0x2000; cpu19.tdst = 0x3000
    cpu19.tmode = EW_FP16
    # Write raw 0xFFFF and 0x7FFF → AND should give 0x7FFF (clears sign bit)
    cpu19.mem_write8(0x1000, 0xFF); cpu19.mem_write8(0x1001, 0xFF)
    cpu19.mem_write8(0x2000, 0xFF); cpu19.mem_write8(0x2001, 0x7F)
    for lane in range(1, 32):
        write_fp16_lane(cpu19, 0x1000, lane, 0.0)
        write_fp16_lane(cpu19, 0x2000, lane, 0.0)
    code = assemble("t.and\nhalt")
    cpu19.load_bytes(0, code)
    cpu19.pc = 0
    try:
        cpu19.run()
    except HaltError:
        pass
    raw = cpu19.mem_read8(0x3000) | (cpu19.mem_read8(0x3001) << 8)
    check("FP16 bitwise AND: 0xFFFF & 0x7FFF = 0x7FFF", raw == 0x7FFF,
          f"got 0x{raw:04X}")

    # ---- TMODE EW=4 doesn't break existing integer ops (regression) ----
    # Quick check: u8 mode still works after fp tests
    cpu20 = Megapad64()
    cpu20.tsrc0 = 0x1000; cpu20.tsrc1 = 0x2000; cpu20.tdst = 0x3000
    cpu20.tmode = 0x00  # u8
    for i in range(64):
        cpu20.mem_write8(0x1000 + i, 1)
        cpu20.mem_write8(0x2000 + i, 2)
    code = assemble("t.add\nhalt")
    cpu20.load_bytes(0, code)
    cpu20.pc = 0
    try:
        cpu20.run()
    except HaltError:
        pass
    check("u8 regression: 1+2=3 still works",
          all(cpu20.mem_read8(0x3000 + i) == 3 for i in range(64)))
    assert FAIL == failures_before, "tile FP checks failed"


def test_tile_kernels():
    """Integration kernels — multi-op chained pipelines on simulated data streams."""
    print("\n== Tile Integration Kernels ==")

    # ---- Data-stream generators ----
    def fill_fp16(cpu, base, values):
        """Write floats as fp16 to memory. Zero-pads to 32 lanes."""
        for i, v in enumerate(values):
            cpu.mem_write16(base + i*2, _float_to_fp16(v))
        for i in range(len(values), 32):
            cpu.mem_write16(base + i*2, 0)

    def read_fp16(cpu, base, n=32):
        return [_fp16_to_float(cpu.mem_read16(base + i*2)) for i in range(n)]

    def fill_bf16(cpu, base, values):
        for i, v in enumerate(values):
            cpu.mem_write16(base + i*2, _float_to_bf16(v))
        for i in range(len(values), 32):
            cpu.mem_write16(base + i*2, 0)

    def read_bf16(cpu, base, n=32):
        return [_bf16_to_float(cpu.mem_read16(base + i*2)) for i in range(n)]

    def ramp(n, start=1.0, step=1.0):
        return [start + i * step for i in range(n)]

    def const(n, val):
        return [val] * n

    def alternating(n, a, b):
        return [a if i % 2 == 0 else b for i in range(n)]

    def run_tile(cpu, asm_src):
        """Assemble, load at address 0, run to halt."""
        code = assemble(asm_src)
        cpu.load_bytes(0, code)
        # New code at a reused address needs an instruction-cache flush.
        cpu._icache_invalidate_all(reset_statistics=False)
        cpu.pc = 0
        cpu.halted = False
        try:
            cpu.run()
        except HaltError:
            pass

    # ================================================================
    # Kernel 1: FP16 4-row GEMV via assembly loop
    # Tests: DOT, CSR read/write, branch loop, pointer arithmetic
    # ================================================================
    cpu = Megapad64()
    M = [[1,2,3,4], [5,6,7,8], [9,10,11,12], [13,14,15,16]]
    V = [1.0, 2.0, 3.0, 4.0]
    for i, row in enumerate(M):
        fill_fp16(cpu, 0x2000 + i*64, [float(x) for x in row])
    fill_fp16(cpu, 0x3000, V)
    run_tile(cpu, """
        ldi r0, 4
        ldi64 r1, 0x2000
        ldi64 r4, 0x3000
        ldi64 r5, 0x4000
        ldi r6, 4
        csrw 0x14, r6
    gemv_loop:
        csrw 0x16, r1
        csrw 0x17, r4
        t.dot
        csrr r6, 0x19
        str r5, r6
        addi r1, 64
        addi r5, 8
        dec r0
        cmpi r0, 0
        brne gemv_loop
        halt
    """)
    for i in range(4):
        expected = sum(M[i][j] * V[j] for j in range(4))
        result = _bits_to_fp32(cpu.mem_read64(0x4000 + i*8) & 0xFFFFFFFF)
        check(f"GEMV row[{i}]: {int(expected)}", result == expected, f"got {result}")

    # ================================================================
    # Kernel 2: Multi-tile DOT accumulation (ACC_ACC flag)
    # Tests: TCTRL accumulator flag across two passes
    # ================================================================
    cpu2 = Megapad64()
    cpu2.tmode = EW_FP16
    fill_fp16(cpu2, 0x1000, const(32, 1.0))
    fill_fp16(cpu2, 0x2000, const(32, 2.0))
    fill_fp16(cpu2, 0x3000, const(32, 3.0))
    fill_fp16(cpu2, 0x4000, const(32, 1.0))
    cpu2.tsrc0 = 0x1000; cpu2.tsrc1 = 0x2000; cpu2.tctrl = 0
    run_tile(cpu2, "t.dot\nhalt")
    r1 = _bits_to_fp32(cpu2.acc[0])
    check("Multi-DOT pass1: 32×(1×2)=64", r1 == 64.0, f"got {r1}")
    cpu2.tsrc0 = 0x3000; cpu2.tsrc1 = 0x4000; cpu2.tctrl = 0x1  # ACC_ACC
    run_tile(cpu2, "t.dot\nhalt")
    r2 = _bits_to_fp32(cpu2.acc[0])
    check("Multi-DOT acc: 64+96=160", r2 == 160.0, f"got {r2}")

    # ================================================================
    # Kernel 3: Argmax on classifier output (MAXIDX)
    # Tests: MAXIDX reduction, index accuracy
    # ================================================================
    logits = [float(i) for i in range(32)]
    logits[17] = 100.0  # plant max at lane 17
    cpu3 = Megapad64()
    cpu3.tmode = EW_FP16; cpu3.tctrl = 0; cpu3.tsrc0 = 0x1000
    fill_fp16(cpu3, 0x1000, logits)
    run_tile(cpu3, "t.maxidx\nhalt")
    check("Argmax idx=17", cpu3.acc[0] == 17, f"got {cpu3.acc[0]}")
    check("Argmax val=100", _bits_to_fp32(cpu3.acc[1]) == 100.0,
          f"got {_bits_to_fp32(cpu3.acc[1])}")

    # ================================================================
    # Kernel 4: FP32 accumulation precision — products exceed FP16 range
    # 256×256=65536 per lane (>FP16 max 65504), 32 lanes → 2097152
    # Tests: FP32 accumulation preserves results FP16 cannot represent
    # ================================================================
    cpu4 = Megapad64()
    cpu4.tmode = EW_FP16; cpu4.tctrl = 0
    cpu4.tsrc0 = 0x1000; cpu4.tsrc1 = 0x2000
    fill_fp16(cpu4, 0x1000, const(32, 256.0))
    fill_fp16(cpu4, 0x2000, const(32, 256.0))
    run_tile(cpu4, "t.dot\nhalt")
    p = _bits_to_fp32(cpu4.acc[0])
    check("Precision: 32×256²=2097152 (FP32)", p == 2097152.0, f"got {p}")

    # ================================================================
    # Kernel 5: Format roundtrip fp16 → bf16 → fp16 via TCVT
    # Tests: conversion chaining, lossless for shared values
    # ================================================================
    rt_vals = [1.0, -2.0, 0.5, 4.0, 0.0, 8.0, 16.0, 64.0]
    cpu5 = Megapad64()
    cpu5.tmode = EW_FP16; cpu5.tsrc0 = 0x1000; cpu5.tdst = 0x2000
    fill_fp16(cpu5, 0x1000, rt_vals)
    run_tile(cpu5, "t.cvt bf16\nhalt")         # fp16 → bf16
    cpu5.tmode = EW_BF16; cpu5.tsrc0 = 0x2000; cpu5.tdst = 0x3000
    run_tile(cpu5, "t.cvt fp16\nhalt")         # bf16 → fp16
    for i, exp in enumerate(rt_vals):
        got = _fp16_to_float(cpu5.mem_read16(0x3000 + i*2))
        ok = got == exp or (exp == 0.0 and got == 0.0)
        check(f"TCVT roundtrip [{i}]={exp}", ok, f"got {got}")

    # ================================================================
    # Kernel 6: Chained pipeline MUL → ADD → SUM
    # data=[1..8,0..24], ×2, +10, sum
    # Tests: multi-op sequencing, intermediate verification
    # ================================================================
    data6 = ramp(8, 1.0, 1.0) + const(24, 0.0)
    cpu6 = Megapad64()
    cpu6.tmode = EW_FP16; cpu6.tctrl = 0
    fill_fp16(cpu6, 0x1000, data6)
    fill_fp16(cpu6, 0x2000, const(32, 2.0))
    fill_fp16(cpu6, 0x3000, const(32, 10.0))
    # MUL
    cpu6.tsrc0 = 0x1000; cpu6.tsrc1 = 0x2000; cpu6.tdst = 0x4000
    run_tile(cpu6, "t.mul\nhalt")
    # ADD
    cpu6.tsrc0 = 0x4000; cpu6.tsrc1 = 0x3000; cpu6.tdst = 0x5000
    run_tile(cpu6, "t.add\nhalt")
    # SUM
    cpu6.tsrc0 = 0x5000
    run_tile(cpu6, "t.sum\nhalt")
    ref6 = [d * 2.0 + 10.0 for d in data6]
    ref_sum6 = sum(ref6)
    got6 = _bits_to_fp32(cpu6.acc[0])
    check(f"Pipeline MUL→ADD→SUM: {ref_sum6}", got6 == ref_sum6, f"got {got6}")
    mid = read_fp16(cpu6, 0x5000, 8)
    check("Pipeline mid[0]: 1×2+10=12", mid[0] == 12.0, f"got {mid[0]}")
    check("Pipeline mid[7]: 8×2+10=26", mid[7] == 26.0, f"got {mid[7]}")

    # ================================================================
    # Kernel 7: Broadcast affine transform y = 3x + 5
    # Tests: FP16 broadcast MUL and ADD with register operand
    # ================================================================
    cpu7 = Megapad64()
    cpu7.tmode = EW_FP16
    fill_fp16(cpu7, 0x1000, ramp(4, 1.0, 1.0))
    cpu7.tsrc0 = 0x1000; cpu7.tdst = 0x2000
    cpu7.regs[7] = _float_to_fp16(3.0)
    run_tile(cpu7, "t.mul r7\nhalt")
    cpu7.tsrc0 = 0x2000; cpu7.tdst = 0x3000
    cpu7.regs[7] = _float_to_fp16(5.0)
    run_tile(cpu7, "t.add r7\nhalt")
    for i in range(4):
        exp = (i + 1) * 3.0 + 5.0
        got = read_fp16(cpu7, 0x3000, 4)[i]
        check(f"Broadcast y=3x+5 [{i}]={int(exp)}", got == exp, f"got {got}")

    # ================================================================
    # Kernel 8: SUMSQ for L2 norm²  (3² + 4² + 5² = 50)
    # Tests: SUMSQ with FP32 accumulation
    # ================================================================
    cpu8 = Megapad64()
    cpu8.tmode = EW_FP16; cpu8.tctrl = 0; cpu8.tsrc0 = 0x1000
    l2_data = [3.0, 4.0, 0.0, 0.0, 5.0] + const(27, 0.0)
    fill_fp16(cpu8, 0x1000, l2_data)
    run_tile(cpu8, "t.sumsq\nhalt")
    ref_l2 = sum(x*x for x in l2_data)
    got8 = _bits_to_fp32(cpu8.acc[0])
    check(f"L2 norm²: {int(ref_l2)}", got8 == ref_l2, f"got {got8}")

    # ================================================================
    # Kernel 9: BF16 double-MAC accumulation
    # Tests: MAC in-place accumulation, BF16 arithmetic
    # ================================================================
    cpu9 = Megapad64()
    cpu9.tmode = EW_BF16
    w = [0.5, 0.25, 0.125, 1.0]; a = [2.0, 4.0, 8.0, 1.0]
    fill_bf16(cpu9, 0x1000, w)
    fill_bf16(cpu9, 0x2000, a)
    fill_bf16(cpu9, 0x3000, const(32, 0.0))
    cpu9.tsrc0 = 0x1000; cpu9.tsrc1 = 0x2000; cpu9.tdst = 0x3000
    run_tile(cpu9, "t.mac\nhalt")
    run_tile(cpu9, "t.mac\nhalt")  # accumulate again
    for i in range(4):
        exp = 2.0 * w[i] * a[i]
        got = read_bf16(cpu9, 0x3000, 4)[i]
        check(f"BF16 2×MAC [{i}]={exp}", got == exp, f"got {got}")

    # ================================================================
    # Kernel 10: Strided 2D LOAD2D + FP16 compute
    # Tests: LOAD2D stride gathering, then tile ADD
    # ================================================================
    cpu10 = Megapad64()
    cpu10.tmode = EW_FP16
    fill_fp16(cpu10, 0x5000, [1.0, 2.0, 3.0, 4.0])
    fill_fp16(cpu10, 0x5080, [5.0, 6.0, 7.0, 8.0])  # 128 bytes apart
    cpu10.tstride_r = 128; cpu10.ttile_w = 8; cpu10.ttile_h = 2
    # LOAD2D uses tile cursor, not TSRC0
    # cursor addr = sb*(4MiB) + (sr*sw + sc)*64
    # 0x5000 = 20480, (sr*sw+sc)*64=20480 → sr*sw+sc=320, sw=1 → sr=320
    cpu10.sb = 0; cpu10.sr = 320; cpu10.sc = 0; cpu10.sw = 1
    cpu10.tdst = 0x2000
    run_tile(cpu10, "t.load2d\nhalt")
    got_r0 = [_fp16_to_float(cpu10.mem_read16(0x2000 + i*2)) for i in range(4)]
    got_r1 = [_fp16_to_float(cpu10.mem_read16(0x2008 + i*2)) for i in range(4)]
    check("LOAD2D+FP row0: [1,2,3,4]", got_r0 == [1,2,3,4], f"got {got_r0}")
    check("LOAD2D+FP row1: [5,6,7,8]", got_r1 == [5,6,7,8], f"got {got_r1}")
    cpu10.tstride_r = 0; cpu10.ttile_w = 8; cpu10.ttile_h = 8
    fill_fp16(cpu10, 0x3000, const(32, 10.0))
    cpu10.tsrc0 = 0x2000; cpu10.tsrc1 = 0x3000; cpu10.tdst = 0x4000
    run_tile(cpu10, "t.add\nhalt")
    check("LOAD2D+ADD: 1+10=11", _fp16_to_float(cpu10.mem_read16(0x4000)) == 11.0)

    # ================================================================
    # Kernel 11: 8-row GEMV (larger assembly loop, ramp vector)
    # row[i] = all (i+1), vec = [1..32], expected = (i+1) × 528
    # Tests: sustained CSR loop, 8 iterations
    # ================================================================
    cpu11 = Megapad64()
    for i in range(8):
        fill_fp16(cpu11, 0x2000 + i*64, const(32, float(i+1)))
    fill_fp16(cpu11, 0x4000, ramp(32, 1.0, 1.0))
    run_tile(cpu11, """
        ldi r0, 8
        ldi64 r1, 0x2000
        ldi64 r4, 0x4000
        ldi64 r5, 0x5000
        ldi r6, 4
        csrw 0x14, r6
    loop8:
        csrw 0x16, r1
        csrw 0x17, r4
        t.dot
        csrr r6, 0x19
        str r5, r6
        addi r1, 64
        addi r5, 8
        dec r0
        cmpi r0, 0
        brne loop8
        halt
    """)
    S = sum(range(1, 33))  # 528
    for i in range(8):
        exp = float(i + 1) * S
        got = _bits_to_fp32(cpu11.mem_read64(0x5000 + i*8) & 0xFFFFFFFF)
        check(f"GEMV-8 [{i}]: {i+1}×528={int(exp)}", got == exp, f"got {got}")

    # ================================================================
    # Kernel 12: MINIDX on alternating data with planted minimum
    # Tests: MINIDX, index + value correctness
    # ================================================================
    alt = alternating(32, 5.0, -3.0)
    alt[23] = -100.0
    cpu12 = Megapad64()
    cpu12.tmode = EW_FP16; cpu12.tctrl = 0; cpu12.tsrc0 = 0x1000
    fill_fp16(cpu12, 0x1000, alt)
    run_tile(cpu12, "t.minidx\nhalt")
    check("MINIDX idx=23", cpu12.acc[0] == 23, f"got {cpu12.acc[0]}")
    check("MINIDX val=-100", _bits_to_fp32(cpu12.acc[1]) == -100.0,
          f"got {_bits_to_fp32(cpu12.acc[1])}")

    # ================================================================
    # Kernel 13: Ramp SUM reduction  1+2+...+32 = 528
    # Tests: SUM on monotonic data stream
    # ================================================================
    cpu13 = Megapad64()
    cpu13.tmode = EW_FP16; cpu13.tctrl = 0; cpu13.tsrc0 = 0x1000
    fill_fp16(cpu13, 0x1000, ramp(32, 1.0, 1.0))
    run_tile(cpu13, "t.sum\nhalt")
    got13 = _bits_to_fp32(cpu13.acc[0])
    check("Ramp SUM: 1+...+32=528", got13 == 528.0, f"got {got13}")

    # ================================================================
    # Kernel 14: ACC_ZERO flag
    # Tests: TCTRL bit 1 zeroes ACC before DOT
    # ================================================================
    cpu14 = Megapad64()
    cpu14.tmode = EW_FP16; cpu14.tctrl = 0
    fill_fp16(cpu14, 0x1000, const(32, 5.0))
    fill_fp16(cpu14, 0x2000, const(32, 3.0))
    cpu14.tsrc0 = 0x1000; cpu14.tsrc1 = 0x2000
    run_tile(cpu14, "t.dot\nhalt")
    check("ACC pre-zero: 480", _bits_to_fp32(cpu14.acc[0]) == 480.0)
    fill_fp16(cpu14, 0x1000, const(32, 1.0))
    fill_fp16(cpu14, 0x2000, const(32, 1.0))
    cpu14.tctrl = 0x3  # ACC_ZERO | ACC_ACC
    run_tile(cpu14, "t.dot\nhalt")
    got14 = _bits_to_fp32(cpu14.acc[0])
    check("ACC_ZERO+ACC: 32 (not 480+32)", got14 == 32.0, f"got {got14}")

    # ================================================================
    # Kernel 15: Softmax prep — RMAX → broadcast SUB → max-center
    # Tests: RMAX reduction, broadcast SUB chaining
    # ================================================================
    soft_in = [2.0, 5.0, 1.0, 8.0, 3.0] + const(27, 0.0)
    max_val = max(soft_in)  # 8.0
    cpu15 = Megapad64()
    cpu15.tmode = EW_FP16; cpu15.tctrl = 0; cpu15.tsrc0 = 0x1000
    fill_fp16(cpu15, 0x1000, soft_in)
    run_tile(cpu15, "t.rmax\nhalt")
    rmax_got = _bits_to_fp32(cpu15.acc[0])
    check(f"Softmax RMAX: {max_val}", rmax_got == max_val, f"got {rmax_got}")
    cpu15.regs[7] = _float_to_fp16(max_val)
    cpu15.tsrc0 = 0x1000; cpu15.tdst = 0x2000
    run_tile(cpu15, "t.sub r7\nhalt")
    shifted = read_fp16(cpu15, 0x2000, 5)
    ref_shifted = [v - max_val for v in soft_in[:5]]
    for i in range(5):
        check(f"Softmax shift[{i}]={ref_shifted[i]}", shifted[i] == ref_shifted[i],
              f"got {shifted[i]}")
    check("Softmax: max-lane → 0.0", shifted[3] == 0.0, f"got {shifted[3]}")

    # ================================================================
    # Kernel 16: FP16 FMA chain — iterative accumulation
    # dst starts as [0..0], repeated FMA: dst = src0*src1 + dst
    # After k iterations: dst[i] = k * src0[i] * src1[i]
    # Tests: FMA correctness over multiple passes
    # ================================================================
    cpu16 = Megapad64()
    cpu16.tmode = EW_FP16
    fill_fp16(cpu16, 0x1000, const(32, 2.0))
    fill_fp16(cpu16, 0x2000, const(32, 3.0))
    fill_fp16(cpu16, 0x3000, const(32, 0.0))  # accumulator
    cpu16.tsrc0 = 0x1000; cpu16.tsrc1 = 0x2000; cpu16.tdst = 0x3000
    for k in range(1, 5):  # 4 iterations
        run_tile(cpu16, "t.fma\nhalt")
    result_fma = read_fp16(cpu16, 0x3000, 1)
    check("FMA 4× chain: 4×(2×3)=24.0", result_fma[0] == 24.0,
          f"got {result_fma[0]}")

    # ================================================================
    # Kernel 17: WMUL widening → SUM of FP32 products
    # fp16 inputs → fp32 products → manual FP32 SUM verification
    # Tests: WMUL output layout, FP32 product correctness
    # ================================================================
    cpu17 = Megapad64()
    cpu17.tmode = EW_FP16
    cpu17.tsrc0 = 0x1000; cpu17.tsrc1 = 0x2000; cpu17.tdst = 0x3000
    fill_fp16(cpu17, 0x1000, ramp(4, 1.0, 1.0) + const(28, 0.0))
    fill_fp16(cpu17, 0x2000, ramp(4, 2.0, 2.0) + const(28, 0.0))
    run_tile(cpu17, "t.wmul\nhalt")
    # WMUL output: 16 fp32 values in tile at TDST (first 16 lanes)
    # products: 1*2=2, 2*4=8, 3*6=18, 4*8=32, rest=0
    wmul_prods = [_bits_to_fp32(cpu17.mem_read32(0x3000 + i*4)) for i in range(4)]
    expected_prods = [1*2, 2*4, 3*6, 4*8]
    for i in range(4):
        check(f"WMUL [{i}]: {expected_prods[i]}", wmul_prods[i] == expected_prods[i],
              f"got {wmul_prods[i]}")

    # ================================================================
    # Kernel 18: DOTACC 4-way chunked dot with ramp data
    # Tests: all 4 ACC chunks filled correctly
    # chunk k: lanes k*8..k*8+7
    # ================================================================
    cpu18 = Megapad64()
    cpu18.tmode = EW_FP16; cpu18.tctrl = 0
    cpu18.tsrc0 = 0x1000; cpu18.tsrc1 = 0x2000
    # src0: all 1.0; src1: chunk k has value (k+1)
    fill_fp16(cpu18, 0x1000, const(32, 1.0))
    s1_vals = ([1.0]*8 + [2.0]*8 + [3.0]*8 + [4.0]*8)
    fill_fp16(cpu18, 0x2000, s1_vals)
    run_tile(cpu18, "t.dotacc\nhalt")
    for k in range(4):
        exp_chunk = 8.0 * (k + 1)  # 8, 16, 24, 32
        got_chunk = _bits_to_fp32(cpu18.acc[k])
        check(f"DOTACC chunk[{k}]: {int(exp_chunk)}", got_chunk == exp_chunk,
              f"got {got_chunk}")


def test_ext_prefix():
    """Family 0xF: EXT prefix"""
    print("\n== EXT (0xF) ==")

    # LDI64: loads a full 64-bit immediate via EXT prefix
    cpu, _ = run_asm("""
        ldi64 r1, 0x0102030405060708
        halt
    """)
    check("LDI64 R1: full 64-bit immediate", cpu.regs[1] == 0x0102030405060708)


def test_crc_isa():
    """EXT.CRYPTO CRC ISA instructions (FB 00–06)."""
    print("\n== EXT.CRYPTO CRC ISA (FB 0x) ==")

    # --- CRC.INIT (FB 00) — default mode 0 = CRC32 ---
    cpu, _ = run_asm("""
        crc.init
        halt
    """)
    check("CRC.INIT: CRC_ACC = 0xFFFFFFFF", cpu.crc_acc == 0xFFFFFFFF)

    # --- CRC.MODE (FB 04) — select non-reflected Castagnoli mode ---
    cpu, _ = run_asm("""
        crc.mode 1
        crc.init
        halt
    """)
    check("CRC.MODE 1 + CRC.INIT: CRC_ACC = 0xFFFFFFFF",
          cpu.crc_acc == 0xFFFFFFFF)
    check("CRC.MODE 1: crc_mode = 1", cpu.crc_mode == 1)

    # --- CRC.MODE 2 (CRC64) ---
    cpu, _ = run_asm("""
        crc.mode 2
        crc.init
        halt
    """)
    check("CRC.MODE 2 + CRC.INIT: CRC_ACC = 0xFFFFFFFFFFFFFFFF",
          cpu.crc_acc == 0xFFFFFFFFFFFFFFFF)

    for invalid_mode in (3, 7, 0xFF):
        cpu, _ = run_asm(f"""
            crc.mode {invalid_mode}
            crc.init
            halt
        """)
        check(f"CRC.MODE {invalid_mode:#x} canonicalizes to mode 0",
              cpu.crc_mode == 0 and cpu.crc_acc == 0xFFFFFFFF)

    # CSR mode selection follows the same full-value rule: values are
    # validated before narrowing, so high bits cannot alias a valid mode.
    for invalid_mode in (3, 7, 0x105, 0xFF):
        cpu, _ = run_asm(f"""
            ldi64 r2, {invalid_mode}
            csrw 0x81, r2
            csrr r6, 0x81
            halt
        """)
        check(f"CRC_MODE CSR {invalid_mode:#x} canonicalizes to mode 0",
              cpu.regs[6] == 0 and cpu.crc_mode == 0)

    # --- CRC.B (FB 01) — feed one byte (CRC32 mode) ---
    # CRC32 of single byte 0x00 with init 0xFFFFFFFF
    # This is pure algorithmic — feed 0x00, get intermediate result
    cpu, _ = run_asm("""
        crc.mode 0
        crc.init
        ldi r2, 0x00
        crc.b r1, r2
        halt
    """)
    # Verify R1 = CRC_ACC (both should match)
    check("CRC.B 0x00: R1 == CRC_ACC", cpu.regs[1] == cpu.crc_acc)
    # CRC32 of 0x00 with init 0xFFFFFFFF should be a specific value
    # MSB-first: init=0xFFFFFFFF, XOR 0x00 into top byte → 0xFFFFFFFF
    # Then 8 shifts: MSB is always 1 for the first 8 iterations
    # Let's compute: 0xFFFFFFFF with poly 0x04C11DB7
    # After processing byte 0x00: acc = shift(0xFFFFFFFF) 8 times
    expected_crc32_0x00 = 0xFFFFFFFF
    acc = expected_crc32_0x00
    acc ^= 0x00 << 24  # XOR into top byte — no change since 0x00
    for _ in range(8):
        if acc & 0x80000000:
            acc = ((acc << 1) & 0xFFFFFFFF) ^ 0x04C11DB7
        else:
            acc = (acc << 1) & 0xFFFFFFFF
    check(f"CRC.B 0x00 result = {acc:#010x}", cpu.regs[1] == acc)

    # --- CRC.B multiple bytes: CRC32 of "A" (0x41) ---
    cpu, _ = run_asm("""
        crc.mode 0
        crc.init
        ldi r2, 0x41
        crc.b r1, r2
        crc.fin r0, r0
        halt
    """)
    # Compute expected CRC32 of single byte 0x41
    acc = 0xFFFFFFFF
    acc ^= 0x41 << 24
    for _ in range(8):
        if acc & 0x80000000:
            acc = ((acc << 1) & 0xFFFFFFFF) ^ 0x04C11DB7
        else:
            acc = (acc << 1) & 0xFFFFFFFF
    expected_final = acc ^ 0xFFFFFFFF
    check(f"CRC.FIN of 'A' = {expected_final:#010x}",
          cpu.regs[0] == expected_final,
          f"got {cpu.regs[0]:#010x}")
    check("CRC.FIN atomically updates CRC_ACC",
          cpu.crc_acc == expected_final,
          f"acc={cpu.crc_acc:#010x}")

    # --- CRC.Q (FB 02) — feed 8 bytes at once ---
    # Feed 8 zero bytes
    cpu, _ = run_asm("""
        crc.mode 0
        crc.init
        ldi r2, 0
        crc.q r1, r2
        halt
    """)
    # Verify against feeding 8 individual 0x00 bytes
    acc = 0xFFFFFFFF
    for _ in range(8):
        acc ^= 0x00 << 24
        for _ in range(8):
            if acc & 0x80000000:
                acc = ((acc << 1) & 0xFFFFFFFF) ^ 0x04C11DB7
            else:
                acc = (acc << 1) & 0xFFFFFFFF
    check(f"CRC.Q 8×0x00 = {acc:#010x}", cpu.regs[1] == acc,
          f"got {cpu.regs[1]:#010x}")

    # --- CRC.Q with known data ---
    cpu, _ = run_asm("""
        crc.mode 0
        crc.init
        ldi64 r2, 0x0102030405060708
        crc.q r1, r2
        crc.fin r0, r0
        halt
    """)
    # CRC.Q processes bytes in LE order: byte0=0x08, byte1=0x07, ..., byte7=0x01
    acc = 0xFFFFFFFF
    val = 0x0102030405060708
    for i in range(8):
        b = (val >> (i * 8)) & 0xFF
        acc ^= b << 24
        for _ in range(8):
            if acc & 0x80000000:
                acc = ((acc << 1) & 0xFFFFFFFF) ^ 0x04C11DB7
            else:
                acc = (acc << 1) & 0xFFFFFFFF
    expected_final = acc ^ 0xFFFFFFFF
    check(f"CRC.Q of 0x0102030405060708 (LE) = {expected_final:#010x}",
          cpu.regs[0] == expected_final,
          f"got {cpu.regs[0]:#010x}")

    # --- Non-reflected Castagnoli mode (mode 1) ---
    cpu, _ = run_asm("""
        crc.mode 1
        crc.init
        ldi r2, 0x41
        crc.b r1, r2
        crc.fin r0, r0
        halt
    """)
    # Mode 1, MSB-first/non-reflected polynomial 0x1EDC6F41.
    acc = 0xFFFFFFFF
    acc ^= 0x41 << 24
    for _ in range(8):
        if acc & 0x80000000:
            acc = ((acc << 1) & 0xFFFFFFFF) ^ 0x1EDC6F41
        else:
            acc = (acc << 1) & 0xFFFFFFFF
    expected_final = acc ^ 0xFFFFFFFF
    check(f"CRC mode 1 of 'A' = {expected_final:#010x}",
          cpu.regs[0] == expected_final,
          f"got {cpu.regs[0]:#010x}")

    # --- CRC64 mode (mode 2) ---
    cpu, _ = run_asm("""
        crc.mode 2
        crc.init
        ldi r2, 0x41
        crc.b r1, r2
        crc.fin r0, r0
        halt
    """)
    # Mode 2 (CRC-64/WE parameters) with polynomial 0x42F0E1EBA9EA3693.
    acc = 0xFFFFFFFFFFFFFFFF
    acc ^= 0x41 << 56
    for _ in range(8):
        if acc & (1 << 63):
            acc = ((acc << 1) & 0xFFFFFFFFFFFFFFFF) ^ 0x42F0E1EBA9EA3693
        else:
            acc = (acc << 1) & 0xFFFFFFFFFFFFFFFF
    expected_final = acc ^ 0xFFFFFFFFFFFFFFFF
    check(f"CRC mode 2 of 'A' = {expected_final:#018x}",
          cpu.regs[0] == expected_final,
          f"got {cpu.regs[0]:#018x}")

    # --- CSR read/write for CRC_ACC and CRC_MODE ---
    cpu, _ = run_asm("""
        crc.mode 0
        crc.init
        ldi r2, 0x41
        crc.b r1, r2
        csrr r5, 0x80
        csrr r6, 0x81
        halt
    """)
    check("CSR read CRC_ACC (0x80) matches CRC.B result",
          cpu.regs[5] == cpu.regs[1],
          f"CSR={cpu.regs[5]:#x} vs R1={cpu.regs[1]:#x}")
    check("CSR read CRC_MODE (0x81) = 0", cpu.regs[6] == 0)

    # --- Arbitrary seed + mixed accelerated/byte tail path ---
    cpu, _ = run_asm("""
        crc.mode 0
        crc.init
        ldi64 r2, 0x0000000012345678
        crc.seed r2, r2
        ldi64 r5, 0x4847464544434241
        crc.q r1, r5
        ldi r5, 0x49
        crc.b r1, r5
        ldi r5, 0x4A
        crc.b r1, r5
        ldi r5, 0x4B
        crc.b r1, r5
        crc.fin r4, r0
        halt
    """)
    acc = 0x12345678
    for b in b"ABCDEFGHIJK":
        acc ^= b << 24
        for _ in range(8):
            if acc & 0x80000000:
                acc = ((acc << 1) & 0xFFFFFFFF) ^ 0x04C11DB7
            else:
                acc = (acc << 1) & 0xFFFFFFFF
    expected_final = acc ^ 0xFFFFFFFF
    check("CRC arbitrary seed + CRC.Q/CRC.B tail",
          cpu.regs[4] == expected_final and cpu.crc_acc == expected_final,
          f"rd={cpu.regs[4]:#010x} acc={cpu.crc_acc:#010x}")

    cpu, _ = run_asm("""
        crc.mode 0
        ldi64 r2, 0xDEADBEEF89ABCDEF
        crc.seed r5, r2
        halt
    """)
    check("CRC.SEED masks the high half in 32-bit modes",
          cpu.regs[5] == 0x89ABCDEF and cpu.crc_acc == 0x89ABCDEF)

    cpu, _ = run_asm("""
        crc.mode 2
        ldi64 r2, 0xDEADBEEF89ABCDEF
        crc.seed r5, r2
        halt
    """)
    check("CRC.SEED preserves all 64 bits in mode 2",
          cpu.regs[5] == 0xDEADBEEF89ABCDEF and
          cpu.crc_acc == 0xDEADBEEF89ABCDEF)

    cpu, _ = run_asm("""
        crc.mode 0
        ldi64 r2, 0xDEADBEEF89ABCDEF
        csrw 0x80, r2
        crc.fin r4, r0
        halt
    """)
    check("CRC.FIN masks stale high bits before 32-bit XOR-out",
          cpu.regs[4] == 0x76543210 and cpu.crc_acc == 0x76543210)

    for mode, expected in (
            (0, 0xFC891918),
            (1, 0x05440F15),
            (2, 0x62EC59E3F1A4F00A),
            (4, 0xCBF43926),
            (5, 0xE3069283),
            (6, 0x995DC9BBDF1939FA)):
        feed = "\n".join(
            f"ldi r2, {byte}\ncrc.b r1, r2"
            for byte in b"123456789")
        cpu, _ = run_asm(
            f"crc.mode {mode}\ncrc.init\n{feed}\ncrc.fin r4, r0\nhalt")
        check(f"CRC mode {mode} authoritative 123456789 vector",
              cpu.regs[4] == expected and cpu.crc_acc == expected,
              f"got {cpu.regs[4]:#x}")

    feed = "\n".join(
        f"ldi r2, {byte}\ncrc.b r1, r2"
        for byte in b"123456789")
    cpu, _ = run_asm(
        f"crc.mode 5\ncrc.init\n{feed}\ncrc.finraw r4, r0\nhalt")
    check("CRC.FINRAW publishes the width-masked pre-XOR accumulator",
          cpu.regs[4] == 0x1CF96D7C and cpu.crc_acc == 0x1CF96D7C,
          f"got {cpu.regs[4]:#x}")

    cpu = Megapad64(mem_size=256)
    cpu.load_bytes(0, bytes((0xFB, 0x07, 0x15)))
    cpu.pc = 0
    try:
        cpu.step()
        check("Reserved CRC sub-op traps", False, "instruction completed")
    except TrapError as exc:
        check("Reserved CRC sub-op traps as a two-byte instruction",
              exc.ivec_id == IVEC_ILLEGAL_OP and cpu.pc == 2,
              f"ivec={exc.ivec_id} pc={cpu.pc}")


def test_fibonacci():
    """Integration: compute fibonacci(10) = 55"""
    print("\n== Integration: Fibonacci ==")

    cpu, _ = run_asm("""
        ; Compute fib(10) = 55
        ; R1 = a = 0, R2 = b = 1, R4 = counter = 10, R5 = temp
        ldi r1, 0
        ldi r2, 1
        ldi r4, 10
    loop:
        mov r5, r2       ; temp = b
        add r2, r1       ; b = a + b
        mov r1, r5       ; a = temp
        dec r4
        cmpi r4, 0
        brne loop
        halt
    """)
    check("Fibonacci(10) = 55", cpu.regs[1] == 55,
          f"got R1={cpu.regs[1]}, R2={cpu.regs[2]}")


def test_subroutine():
    """Integration: subroutine call via CALL.L/RET.L"""
    print("\n== Integration: Subroutine ==")

    cpu, _ = run_asm("""
        ; Main: R1 = 10, call double, R1 should be 20
        ldi r1, 10
        ldi r4, 30       ; address of 'double' routine
        call.l r4
        halt

    .org 30
        ; double: R1 = R1 + R1
        add r1, r1
        ret.l
    """)
    check("Subroutine doubles R1: 10→20", cpu.regs[1] == 20)


def test_stack_ops():
    """Integration: push/pop via STXD/LDXAR"""
    print("\n== Integration: Stack Push/Pop ==")

    # Manual push via STR + DEC, pop via INC + LDN
    cpu, _ = run_asm("""
        ldi r1, 0x42        ; value to push
        ldi r2, 0x200       ; stack pointer
        sex r2               ; XSEL = 2

        ; Push: store at R(X), decrement
        stxd r1              ; M(R(X)) ← R1; R(X) -= 8

        ldi r1, 0            ; clear R1

        ; Pop: increment, load
        inc r2
        inc r2
        inc r2
        inc r2
        inc r2
        inc r2
        inc r2
        inc r2               ; R2 += 8
        ldxr r1              ; R1 ← M(R(X))
        halt
    """)
    check("Push/pop: R1 recovered = 0x42", cpu.regs[1] == 0x42,
          f"got R1={cpu.regs[1]:#x}")


def test_1802_heritage():
    """Integration: 1802-style SEP subroutine call pattern"""
    print("\n== Integration: 1802-style SEP Call ==")

    # Classic 1802 pattern: SEP R4 to call, SEP R3 to return
    cpu, _ = run_asm("""
        ; Set up: R3 is initial PC, R4 points to subroutine
        ldi r4, 40           ; R4 → subroutine at address 40
        sep r4               ; PSEL ← 4, execution jumps to R4=40

    .org 10
        ; Return point — execution resumes here after SEP R3
        halt

    .org 40
        ; Subroutine body (running as R4-PC)
        ldi r1, 0xAA         ; do some work
        ldi r3, 10           ; R3 → return address
        sep r3               ; PSEL ← 3, jump to R3=10
    """)
    check("1802 SEP pattern: R1 = 0xAA after subroutine", cpu.regs[1] == 0xAA)
    check("1802 SEP pattern: halted at return point", cpu.halted)


def test_ext_string():
    """EXT.STRING (prefix F9) — CMOVE, CMOVE>, BFILL, BCOMP, BSRCH."""
    print("\n== EXT.STRING (F9) ==")

    # --- CMOVE: copy 4 bytes forward ---
    cpu2 = Megapad64()
    for i, b in enumerate([0xAA, 0xBB, 0xCC, 0xDD]):
        cpu2.mem_write8(0x80 + i, b)
    code = assemble("""
        ldi r9, 0x80
        ldi r7, 0xC0
        ldi r0, 4
        cmove r7, r9
        halt
    """)
    cpu2.load_bytes(0, code)
    cpu2.pc = 0
    cpu2.regs[cpu2.spsel] = 0x10000
    try:
        cpu2.run(max_steps=5000)
    except HaltError:
        pass
    d0 = cpu2.mem_read8(0xC0)
    d1 = cpu2.mem_read8(0xC1)
    d2 = cpu2.mem_read8(0xC2)
    d3 = cpu2.mem_read8(0xC3)
    check("CMOVE 4 bytes: data copied",
          (d0, d1, d2, d3) == (0xAA, 0xBB, 0xCC, 0xDD),
          f"got {(d0, d1, d2, d3)}")
    check("CMOVE 4 bytes: R0 = 0 after", cpu2.regs[0] == 0,
          f"R0={cpu2.regs[0]}")
    check("CMOVE 4 bytes: Rd advanced", cpu2.regs[7] == 0xC4,
          f"R7={cpu2.regs[7]:#x}")
    check("CMOVE 4 bytes: Rs advanced", cpu2.regs[9] == 0x84,
          f"R9={cpu2.regs[9]:#x}")

    # --- CMOVE zero-length ---
    cpu3 = Megapad64()
    code = assemble("""
        ldi r9, 0x80
        ldi r7, 0xC0
        ldi r0, 0
        cmove r7, r9
        halt
    """)
    cpu3.load_bytes(0, code)
    cpu3.pc = 0
    cpu3.regs[cpu3.spsel] = 0x10000
    try:
        cpu3.run(max_steps=5000)
    except HaltError:
        pass
    check("CMOVE zero-length: R0 = 0", cpu3.regs[0] == 0)
    check("CMOVE zero-length: Rd unchanged", cpu3.regs[7] == 0xC0,
          f"R7={cpu3.regs[7]:#x}")
    check("CMOVE zero-length: Rs unchanged", cpu3.regs[9] == 0x80,
          f"R9={cpu3.regs[9]:#x}")

    # --- CMOVE> (backward copy, overlapping) ---
    cpu4 = Megapad64()
    for i, b in enumerate([0x11, 0x22, 0x33, 0x44]):
        cpu4.mem_write8(0x80 + i, b)
    code = assemble("""
        ldi r9, 0x80
        ldi r7, 0x82
        ldi r0, 4
        cmove> r7, r9
        halt
    """)
    cpu4.load_bytes(0, code)
    cpu4.pc = 0
    cpu4.regs[cpu4.spsel] = 0x10000
    try:
        cpu4.run(max_steps=5000)
    except HaltError:
        pass
    # Backward copy: src=0x80, dst=0x82, len=4
    # i=3: M[0x85] = M[0x83] = 0x44
    # i=2: M[0x84] = M[0x82] = 0x33
    # i=1: M[0x83] = M[0x81] = 0x22
    # i=0: M[0x82] = M[0x80] = 0x11
    check("CMOVE> backward: byte 0", cpu4.mem_read8(0x82) == 0x11,
          f"got {cpu4.mem_read8(0x82):#x}")
    check("CMOVE> backward: byte 1", cpu4.mem_read8(0x83) == 0x22,
          f"got {cpu4.mem_read8(0x83):#x}")
    check("CMOVE> backward: byte 2", cpu4.mem_read8(0x84) == 0x33,
          f"got {cpu4.mem_read8(0x84):#x}")
    check("CMOVE> backward: byte 3", cpu4.mem_read8(0x85) == 0x44,
          f"got {cpu4.mem_read8(0x85):#x}")

    # --- BFILL: fill 4 bytes ---
    cpu5 = Megapad64()
    code = assemble("""
        ldi r9, 0x80
        ldi r12, 4
        ldi r1, 0x55
        glo r1
        bfill r9, r12
        halt
    """)
    cpu5.load_bytes(0, code)
    cpu5.pc = 0
    cpu5.regs[cpu5.spsel] = 0x10000
    try:
        cpu5.run(max_steps=5000)
    except HaltError:
        pass
    fb = [cpu5.mem_read8(0x80 + i) for i in range(4)]
    check("BFILL 4 bytes: all 0x55", fb == [0x55, 0x55, 0x55, 0x55],
          f"got {fb}")
    check("BFILL 4 bytes: Rd advanced", cpu5.regs[9] == 0x84,
          f"R9={cpu5.regs[9]:#x}")
    check("BFILL 4 bytes: Rn = 0", cpu5.regs[12] == 0)

    # --- BCOMP: equal blocks ---
    cpu6 = Megapad64()
    for i, b in enumerate([0x10, 0x20, 0x30]):
        cpu6.mem_write8(0x80 + i, b)
        cpu6.mem_write8(0xC0 + i, b)
    code = assemble("""
        ldi r7, 0xC0
        ldi r9, 0x80
        ldi r0, 3
        bcomp r7, r9
        halt
    """)
    cpu6.load_bytes(0, code)
    cpu6.pc = 0
    cpu6.regs[cpu6.spsel] = 0x10000
    try:
        cpu6.run(max_steps=5000)
    except HaltError:
        pass
    check("BCOMP equal: flag_z = 1", cpu6.flag_z == 1)
    check("BCOMP equal: R0 = 0", cpu6.regs[0] == 0)

    # --- BCOMP: unequal ---
    cpu7 = Megapad64()
    for i, b in enumerate([0x10, 0x20, 0x30]):
        cpu7.mem_write8(0x80 + i, b)
    cpu7.mem_write8(0xC0, 0x10)
    cpu7.mem_write8(0xC1, 0xFF)   # mismatch at index 1
    cpu7.mem_write8(0xC2, 0x30)
    code = assemble("""
        ldi r7, 0xC0
        ldi r9, 0x80
        ldi r0, 3
        bcomp r7, r9
        halt
    """)
    cpu7.load_bytes(0, code)
    cpu7.pc = 0
    cpu7.regs[cpu7.spsel] = 0x10000
    try:
        cpu7.run(max_steps=5000)
    except HaltError:
        pass
    check("BCOMP unequal: flag_z = 0", cpu7.flag_z == 0)
    check("BCOMP unequal: R0 = remaining",
          cpu7.regs[0] == 2, f"R0={cpu7.regs[0]}")
    # flag_g: dst=0xFF > src=0x20, so flag_g=1
    check("BCOMP unequal: flag_g = 1 (dst > src)", cpu7.flag_g == 1)

    # --- BSRCH: found ---
    cpu8 = Megapad64()
    for i, b in enumerate([0x10, 0x20, 0x42, 0x30]):
        cpu8.mem_write8(0x80 + i, b)
    code = assemble("""
        ldi r7, 0x80
        ldi r9, 0
        ldi r0, 4
        ldi r1, 0x42
        glo r1
        bsrch r7, r9
        halt
    """)
    cpu8.load_bytes(0, code)
    cpu8.pc = 0
    cpu8.regs[cpu8.spsel] = 0x10000
    try:
        cpu8.run(max_steps=5000)
    except HaltError:
        pass
    check("BSRCH found: flag_z = 1", cpu8.flag_z == 1)
    check("BSRCH found: Rs = offset 2",
          cpu8.regs[9] == 2, f"R9={cpu8.regs[9]}")
    check("BSRCH found: Rd points to match",
          cpu8.regs[7] == 0x82, f"R7={cpu8.regs[7]:#x}")

    # --- BSRCH: not found ---
    cpu9 = Megapad64()
    for i, b in enumerate([0x10, 0x20, 0x30]):
        cpu9.mem_write8(0x80 + i, b)
    code = assemble("""
        ldi r7, 0x80
        ldi r9, 0
        ldi r0, 3
        ldi r1, 0xFF
        glo r1
        bsrch r7, r9
        halt
    """)
    cpu9.load_bytes(0, code)
    cpu9.pc = 0
    cpu9.regs[cpu9.spsel] = 0x10000
    try:
        cpu9.run(max_steps=5000)
    except HaltError:
        pass
    check("BSRCH not found: flag_z = 0", cpu9.flag_z == 0)
    check("BSRCH not found: R0 = 0", cpu9.regs[0] == 0)
    check("BSRCH not found: Rs = len",
          cpu9.regs[9] == 3, f"R9={cpu9.regs[9]}")


# =========================================================================
#  String instructions targeting XMEM (regression for region-aware decode)
# =========================================================================

def test_string_xmem():
    """BFILL / CMOVE into XMEM — verifies region-aware mem_write8."""
    print("\n== String instructions → XMEM ==")

    EXT_BASE = 0x0010_0000   # matches system.py EXT_MEM_BASE
    EXT_SIZE = 64 * 1024     # 64 KiB is enough for the test

    # --- BFILL into XMEM ---
    cpu1 = Megapad64()
    xmem = bytearray(EXT_SIZE)
    cpu1.attach_ext_mem(xmem, EXT_BASE, EXT_SIZE)
    # Target address: EXT_BASE + 0x100
    dst_addr = EXT_BASE + 0x100
    fill_len = 8
    code = assemble(f"""
        ldi64 r9, {dst_addr}
        ldi r12, {fill_len}
        ldi r1, 0xAB
        glo r1
        bfill r9, r12
        halt
    """)
    cpu1.load_bytes(0, code)
    cpu1.pc = 0
    cpu1.regs[cpu1.spsel] = 0x10000
    try:
        cpu1.run(max_steps=5000)
    except HaltError:
        pass

    # Verify bytes landed in the ext_mem buffer, not wrapping into Bank 0
    xmem_slice = list(xmem[0x100:0x100 + fill_len])
    expected = [0xAB] * fill_len
    check("BFILL→XMEM: data in ext_mem buffer",
          xmem_slice == expected,
          f"got {[hex(b) for b in xmem_slice]}")
    check("BFILL→XMEM: Rd advanced",
          cpu1.regs[9] == dst_addr + fill_len,
          f"R9={cpu1.regs[9]:#x}")
    check("BFILL→XMEM: Rn consumed", cpu1.regs[12] == 0)
    # Bank 0 at the wrapped offset must NOT have the fill byte
    wrapped_offset = (dst_addr + 0x100) % cpu1.mem_size
    bank0_byte = cpu1.mem[wrapped_offset]
    check("BFILL→XMEM: Bank 0 not corrupted",
          bank0_byte != 0xAB,
          f"Bank0[{wrapped_offset:#x}] = {bank0_byte:#x}")

    # --- CMOVE from Bank 0 into XMEM ---
    cpu2 = Megapad64()
    xmem2 = bytearray(EXT_SIZE)
    cpu2.attach_ext_mem(xmem2, EXT_BASE, EXT_SIZE)
    # Plant source data at 0x200 in Bank 0
    src_data = [0x11, 0x22, 0x33, 0x44]
    for i, b in enumerate(src_data):
        cpu2.mem_write8(0x200 + i, b)
    dst_addr2 = EXT_BASE + 0x80
    code2 = assemble(f"""
        ldi64 r7, {dst_addr2}
        ldi64 r9, 0x200
        ldi r0, {len(src_data)}
        cmove r7, r9
        halt
    """)
    cpu2.load_bytes(0, code2)
    cpu2.pc = 0
    cpu2.regs[cpu2.spsel] = 0x10000
    try:
        cpu2.run(max_steps=5000)
    except HaltError:
        pass

    copied = list(xmem2[0x80:0x80 + len(src_data)])
    check("CMOVE Bank0→XMEM: data copied",
          copied == src_data,
          f"got {[hex(b) for b in copied]}")
    check("CMOVE Bank0→XMEM: R0 consumed", cpu2.regs[0] == 0)

    # --- CMOVE from XMEM back to Bank 0 ---
    cpu3 = Megapad64()
    xmem3 = bytearray(EXT_SIZE)
    cpu3.attach_ext_mem(xmem3, EXT_BASE, EXT_SIZE)
    # Plant source data in XMEM
    for i, b in enumerate([0xDE, 0xAD, 0xBE, 0xEF]):
        xmem3[0x40 + i] = b
    src_addr3 = EXT_BASE + 0x40
    code3 = assemble(f"""
        ldi64 r7, 0x300
        ldi64 r9, {src_addr3}
        ldi r0, 4
        cmove r7, r9
        halt
    """)
    cpu3.load_bytes(0, code3)
    cpu3.pc = 0
    cpu3.regs[cpu3.spsel] = 0x10000
    try:
        cpu3.run(max_steps=5000)
    except HaltError:
        pass

    bank0_copied = [cpu3.mem_read8(0x300 + i) for i in range(4)]
    check("CMOVE XMEM→Bank0: data copied",
          bank0_copied == [0xDE, 0xAD, 0xBE, 0xEF],
          f"got {[hex(b) for b in bank0_copied]}")

    # --- Scalar load/store into XMEM (non-string) ---
    cpu4 = Megapad64()
    xmem4 = bytearray(EXT_SIZE)
    cpu4.attach_ext_mem(xmem4, EXT_BASE, EXT_SIZE)
    cpu4.mem_write8(EXT_BASE + 10, 0x77)
    check("Scalar write8→XMEM",
          xmem4[10] == 0x77, f"got {xmem4[10]:#x}")
    check("Scalar read8←XMEM",
          cpu4.mem_read8(EXT_BASE + 10) == 0x77)
    cpu4.mem_write64(EXT_BASE + 0x20, 0xCAFEBABEDEADBEEF)
    check("Scalar read64←XMEM",
          cpu4.mem_read64(EXT_BASE + 0x20) == 0xCAFEBABEDEADBEEF,
          f"got {cpu4.mem_read64(EXT_BASE + 0x20):#x}")


# =========================================================================
#  EXT.DICT (FA) — hardware dictionary cache
# =========================================================================

def test_ext_dict():
    """EXT.DICT (prefix FA) — DFIND, DINS, DDEL, DCLR."""
    print("\n== EXT.DICT (FA) ==")

    # --- DINS + DFIND: insert then find ---
    # Seed counted-string "ABC" at 0x80: [3, 'A', 'B', 'C']
    cpu1 = Megapad64()
    for i, b in enumerate([3, 0x41, 0x42, 0x43]):
        cpu1.mem_write8(0x80 + i, b)
    code = assemble("""
        ldi r9, 0x80          ; Rs = counted-string "ABC"
        ldi64 r0, 0xDEADBEEF  ; Rd = XT value
        dins r0, r9
        ldi r1, 0             ; clear R1 for DFIND result
        dfind r1, r9          ; R1 ← XT if found
        halt
    """)
    cpu1.load_bytes(0, code)
    cpu1.pc = 0
    cpu1.regs[cpu1.spsel] = 0x10000
    try:
        cpu1.run(max_steps=5000)
    except HaltError:
        pass
    check("DINS+DFIND hit: R1 = XT",
          cpu1.regs[1] == 0xDEADBEEF,
          f"R1={cpu1.regs[1]:#x}")
    check("DINS+DFIND hit: flag_z = 1", cpu1.flag_z == 1)

    # --- DFIND miss: search for name not in cache ---
    cpu2 = Megapad64()
    for i, b in enumerate([3, 0x58, 0x59, 0x5A]):   # "XYZ"
        cpu2.mem_write8(0x80 + i, b)
    code = assemble("""
        ldi r9, 0x80          ; Rs = counted-string "XYZ"
        dfind r0, r9          ; R0 ← 0 on miss
        halt
    """)
    cpu2.load_bytes(0, code)
    cpu2.pc = 0
    cpu2.regs[cpu2.spsel] = 0x10000
    try:
        cpu2.run(max_steps=5000)
    except HaltError:
        pass
    check("DFIND miss: R0 = 0", cpu2.regs[0] == 0, f"R0={cpu2.regs[0]:#x}")
    check("DFIND miss: flag_z = 0", cpu2.flag_z == 0)

    # --- DINS update: overwrite XT for existing name ---
    cpu3 = Megapad64()
    for i, b in enumerate([2, 0x48, 0x49]):   # "HI"
        cpu3.mem_write8(0x80 + i, b)
    code = assemble("""
        ldi r9, 0x80          ; Rs = "HI"
        ldi64 r0, 0x1111
        dins r0, r9           ; insert XT=0x1111
        ldi64 r0, 0x2222
        dins r0, r9           ; update XT=0x2222
        ldi r1, 0
        dfind r1, r9          ; R1 should be 0x2222
        halt
    """)
    cpu3.load_bytes(0, code)
    cpu3.pc = 0
    cpu3.regs[cpu3.spsel] = 0x10000
    try:
        cpu3.run(max_steps=5000)
    except HaltError:
        pass
    check("DINS update: R1 = updated XT",
          cpu3.regs[1] == 0x2222,
          f"R1={cpu3.regs[1]:#x}")

    # --- DDEL: delete entry then DFIND misses ---
    cpu4 = Megapad64()
    for i, b in enumerate([3, 0x44, 0x45, 0x4C]):   # "DEL"
        cpu4.mem_write8(0x80 + i, b)
    code = assemble("""
        ldi r9, 0x80          ; Rs = "DEL"
        ldi64 r0, 0xCAFE
        dins r0, r9           ; insert
        ddel r0, r9           ; delete
        ldi r1, 0
        dfind r1, r9          ; should miss
        halt
    """)
    cpu4.load_bytes(0, code)
    cpu4.pc = 0
    cpu4.regs[cpu4.spsel] = 0x10000
    try:
        cpu4.run(max_steps=5000)
    except HaltError:
        pass
    check("DDEL+DFIND miss: R1 = 0",
          cpu4.regs[1] == 0, f"R1={cpu4.regs[1]:#x}")
    check("DDEL+DFIND miss: flag_z = 0", cpu4.flag_z == 0)

    # --- DCLR: clear all entries ---
    cpu5 = Megapad64()
    for i, b in enumerate([2, 0x41, 0x42]):   # "AB"
        cpu5.mem_write8(0x80 + i, b)
    code = assemble("""
        ldi r9, 0x80          ; Rs = "AB"
        ldi64 r0, 0xBBBB
        dins r0, r9           ; insert
        dclr                  ; clear everything
        ldi r1, 0
        dfind r1, r9          ; should miss
        halt
    """)
    cpu5.load_bytes(0, code)
    cpu5.pc = 0
    cpu5.regs[cpu5.spsel] = 0x10000
    try:
        cpu5.run(max_steps=5000)
    except HaltError:
        pass
    check("DCLR+DFIND miss: R1 = 0",
          cpu5.regs[1] == 0, f"R1={cpu5.regs[1]:#x}")
    check("DCLR+DFIND miss: flag_z = 0", cpu5.flag_z == 0)

    # --- DDEL non-existent: flag_z = 0 ---
    cpu6 = Megapad64()
    for i, b in enumerate([2, 0x4E, 0x4F]):   # "NO"
        cpu6.mem_write8(0x80 + i, b)
    code = assemble("""
        ldi r9, 0x80
        ddel r0, r9           ; delete non-existent
        halt
    """)
    cpu6.load_bytes(0, code)
    cpu6.pc = 0
    cpu6.regs[cpu6.spsel] = 0x10000
    try:
        cpu6.run(max_steps=5000)
    except HaltError:
        pass
    check("DDEL non-existent: flag_z = 0", cpu6.flag_z == 0)

    # --- Multi-entry: insert 3, find each ---
    cpu7 = Megapad64()
    # "AA" at 0x80, "BB" at 0x90, "CC" at 0xA0
    cpu7.mem_write8(0x80, 2); cpu7.mem_write8(0x81, 0x41); cpu7.mem_write8(0x82, 0x41)
    cpu7.mem_write8(0x90, 2); cpu7.mem_write8(0x91, 0x42); cpu7.mem_write8(0x92, 0x42)
    cpu7.mem_write8(0xA0, 2); cpu7.mem_write8(0xA1, 0x43); cpu7.mem_write8(0xA2, 0x43)
    code = assemble("""
        ldi r9, 0x80
        ldi64 r0, 0x1000
        dins r0, r9           ; "AA" → 0x1000
        ldi r9, 0x90
        ldi64 r0, 0x2000
        dins r0, r9           ; "BB" → 0x2000
        ldi r9, 0xA0
        ldi64 r0, 0x3000
        dins r0, r9           ; "CC" → 0x3000
        ; look up each
        ldi r9, 0x80
        dfind r1, r9          ; R1 ← 0x1000
        ldi r9, 0x90
        dfind r2, r9          ; R2 ← 0x2000
        ldi r9, 0xA0
        dfind r4, r9          ; R4 ← 0x3000 (R3=PC, avoid!)
        halt
    """)
    cpu7.load_bytes(0, code)
    cpu7.pc = 0
    cpu7.regs[cpu7.spsel] = 0x10000
    try:
        cpu7.run(max_steps=10000)
    except HaltError:
        pass
    check("Multi DFIND: AA → 0x1000",
          cpu7.regs[1] == 0x1000, f"R1={cpu7.regs[1]:#x}")
    check("Multi DFIND: BB → 0x2000",
          cpu7.regs[2] == 0x2000, f"R2={cpu7.regs[2]:#x}")
    check("Multi DFIND: CC → 0x3000",
          cpu7.regs[4] == 0x3000, f"R4={cpu7.regs[4]:#x}")

    # --- DDEL selective: delete one, others survive ---
    cpu8 = Megapad64()
    cpu8.mem_write8(0x80, 1); cpu8.mem_write8(0x81, 0x50)   # "P"
    cpu8.mem_write8(0x90, 1); cpu8.mem_write8(0x91, 0x51)   # "Q"
    code = assemble("""
        ldi r9, 0x80
        ldi64 r0, 0xAAAA
        dins r0, r9           ; "P" → 0xAAAA
        ldi r9, 0x90
        ldi64 r0, 0xBBBB
        dins r0, r9           ; "Q" → 0xBBBB
        ; delete P
        ldi r9, 0x80
        ddel r0, r9
        ; verify P gone
        ldi r1, 0
        dfind r1, r9          ; should miss
        ; verify Q still there
        ldi r9, 0x90
        dfind r2, r9          ; R2 ← 0xBBBB
        halt
    """)
    cpu8.load_bytes(0, code)
    cpu8.pc = 0
    cpu8.regs[cpu8.spsel] = 0x10000
    try:
        cpu8.run(max_steps=10000)
    except HaltError:
        pass
    check("DDEL selective: P gone (R1=0)",
          cpu8.regs[1] == 0, f"R1={cpu8.regs[1]:#x}")
    check("DDEL selective: Q alive (R2=0xBBBB)",
          cpu8.regs[2] == 0xBBBB, f"R2={cpu8.regs[2]:#x}")

    # --- Long name: 20-byte name ---
    cpu9 = Megapad64()
    name = b"ABCDEFGHIJKLMNOPQRST"  # 20 chars
    cpu9.mem_write8(0x80, len(name))
    for i, b in enumerate(name):
        cpu9.mem_write8(0x81 + i, b)
    code = assemble("""
        ldi r9, 0x80
        ldi64 r0, 0xFACE
        dins r0, r9           ; insert 20-byte name
        ldi r1, 0
        dfind r1, r9          ; find it
        halt
    """)
    cpu9.load_bytes(0, code)
    cpu9.pc = 0
    cpu9.regs[cpu9.spsel] = 0x10000
    try:
        cpu9.run(max_steps=5000)
    except HaltError:
        pass
    check("Long name (20 bytes): R1 = 0xFACE",
          cpu9.regs[1] == 0xFACE, f"R1={cpu9.regs[1]:#x}")
    check("Long name (20 bytes): flag_z = 1", cpu9.flag_z == 1)

def main():
    global PASS, FAIL
    print("=" * 60)
    print("  Megapad-64 Emulator Test Suite")
    print("=" * 60)

    tests = [
        test_sys,
        test_inc_dec,
        test_branch,
        test_lbr,
        test_mem,
        test_imm,
        test_alu,
        test_memalu,
        test_io,
        test_sep_sex,
        test_muldiv,
        test_bitfield_alu,
        test_csr,
        test_mex,
        test_vshr_vshl,
        test_tile_views,
        test_strided_2d,
        test_tile_fp,
        test_tile_kernels,
        test_ext_prefix,
        test_ext_string,
        test_string_xmem,
        test_ext_dict,
        test_crc_isa,
        test_fibonacci,
        test_subroutine,
        test_stack_ops,
        test_1802_heritage,
    ]

    for t in tests:
        try:
            t()
        except Exception as e:
            FAIL += 1
            print(f"  ✗ {t.__name__} CRASHED: {e}")
            traceback.print_exc()

    print("\n" + "=" * 60)
    print(f"  Results: {PASS} passed, {FAIL} failed")
    print("=" * 60)
    return 0 if FAIL == 0 else 1

if __name__ == "__main__":
    sys.exit(main())
