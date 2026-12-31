<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Megapad-64 Instruction Set Reference

The Megapad-64 is a **64-bit, little-endian** processor with 32
general-purpose registers, a rich flag set, and a built-in SIMD tile
engine.  Its heritage traces to the RCA CDP1802, but it extends that
architecture enormously with 64-bit registers, hardware multiply/divide,
a full condition-code set, a 256-bit accumulator, and 64-byte tile
operations.  The tile engine includes a separate 2,048-bit full-width tile
accumulator (TACC), FP16/BF16 support, saturating
arithmetic, rounding shifts, strided 2D addressing, and a full suite of
SIMD operations across 8 to 64 lanes.

This document is the **authoritative ISA reference** — every instruction,
every register, every encoding.

---

## CPU Overview

| Property | Value |
|----------|-------|
| Registers | 32 × 64-bit GPRs (R0–R31) |
| Word size | 64-bit |
| Endianness | Little-endian |
| PC | `R[PSEL]` — default PSEL=3, so PC = R3 |
| Data pointer | `R[XSEL]` — default XSEL=2, so R(X) = R2 |
| Return stack pointer | `R[SPSEL]` — default SPSEL=15, so SP = R15 |
| Data stack pointer | `R[DSSEL]` — full cores, default DSSEL=14, so DS = R14 |
| PSEL / XSEL / SPSEL / DSSEL | 5-bit selectors (0–31) |
| D accumulator | 8-bit legacy accumulator (1802 heritage) |
| Q flip-flop | 1-bit output latch |
| T register | 16-bit saved `{0,XSEL[4:0],0,PSEL[4:0]}` (for MARK/RET) |
| Flags | 8-bit packed `[S I G P V N C Z]` |
| Tile engine | 64-byte tiles, 256-bit legacy ACC, 2,048-bit TACC, SIMD lanes, FP16/BF16 |

The indirection through `PSEL`, `XSEL`, `SPSEL`, and `DSSEL` means any GPR can
serve as the program counter, data pointer, return stack pointer, or data stack
pointer.  In practice, the BIOS sets PSEL=3, XSEL=2, SPSEL=15, DSSEL=14 and
never changes them.

### Instruction fetch and selector aliases

MegaPad retains the 1802 fetch-then-execute register model. Architecturally,
the complete encoded instruction is fetched first and `R[PSEL]` advances by
its complete encoded length before its execution effects begin. A REX or other
modifier prefix and its body are one instruction; there is no architectural
boundary after the prefix byte. Execution-phase register reads therefore
observe the post-fetch value when their selected register aliases PSEL.

Effects then occur in the order specified for the instruction. PSEL, XSEL, and
SPSEL may select the same physical GPR; such an alias does not trap by itself.
When ordered effects write two selector roles backed by that GPR, the later
effect determines its final value. This rule describes successful instruction
execution; the separate trap and fault rules determine failed-instruction
retirement.

For example, a one-byte `INC R[PSEL]` advances the selected register once for
fetch and once for INC. A one-byte `DEC R[PSEL]` advances it for fetch and then
decrements it, returning to the instruction address. Prefix bytes count toward
the fetch advance in exactly the same way.

> **Register banks:** R0–R15 are addressable in a single instruction byte
> (register index fits in a 4-bit nibble).  R16–R31 require a 1-byte
> **REX prefix** (see Family 0xF) which supplies the 5th register bit.
> Old binaries using only R0–R15 are **fully binary-compatible** — no
> REX prefix means 4-bit indices behave exactly as before.

---

## Flags Register

The flags register is 8 bits, packed from bit 7 (MSB) to bit 0 (LSB):

```
Bit:   7    6    5    4    3    2    1    0
     ┌────┬────┬────┬────┬────┬────┬────┬────┐
     │ S  │ I  │ G  │ P  │ V  │ N  │ C  │ Z  │
     └────┴────┴────┴────┴────┴────┴────┴────┘
```

| Bit | Flag | Meaning | Set By |
|-----|------|---------|--------|
| 0 | **Z** (Zero) | Result is zero | Most ALU/IMM ops |
| 1 | **C** (Carry) | Carry out of an add; no borrow after a subtract (DF) | ADD, SUB, shift, 1802 ops |
| 2 | **N** (Negative) | Bit 63 of result is set | Most ALU/IMM ops |
| 3 | **V** (oVerflow) | Signed overflow occurred | ADD, SUB |
| 4 | **P** (Parity) | Even parity of low 8 bits | Most ALU/IMM ops |
| 5 | **G** (Greater) | Unsigned greater (set by CMP); float greater (FCMP) | CMP, CMPI, FCMP |
| 6 | **I** (Interrupt) | Interrupts enabled globally | EI, DI, RTI |
| 7 | **S** (Saturation) | Sticky saturation indicator | Tile ops |

`FCMP` (EXT.FP, `FC`) sets Z = equal, N = less, G = greater, and V =
unordered, and clears C and P (`docs/floating-point.md` §8.5).  Other
floating-point instructions leave FLAGS unchanged; their IEEE exception
flags live in `FPCSR`.

### How the integer operations set flags

The ALU and IMM families, INC and DEC set flags by one rule. Where the
arithmetic needs a carry or a borrow, C and V come from the exact result of
the operation the instruction names, computed without wrapping to 64 bits:

- **Every flag-setting operation** sets Z when the 64-bit result is zero,
  copies its bit 63 into N, and sets P to the even parity of its low byte.
  None changes S or I.
- **ADD, ADC, ADDI** set C when the exact unsigned sum Rd + Rs, plus the
  incoming C for ADC, is at least 2^64, and V when the exact signed sum lies
  outside −2^63 to 2^63 − 1. ADC's carry takes part in both: 0 +
  `0x7FFF_FFFF_FFFF_FFFF` + 1 overflows, and any Rd + `0xFFFF_FFFF_FFFF_FFFF`
  + 1 carries.
- **SUB, SBB, CMP, SUBI, CMPI, NEG** set C when no borrow occurs, the 1802's
  DF convention: the exact unsigned difference Rd − Rs, less 1 when SBB starts
  with C clear, is not negative. V is set when the exact signed difference
  lies outside the signed range. 5 − `0xFFFF_FFFF_FFFF_FFFF` − 1 borrows. NEG
  is the subtraction 0 − Rs, so it sets C only for Rs = 0 and V only for Rs =
  `0x8000_0000_0000_0000`.
- **ADDI, SUBI, CMPI** sign-extend their immediate to 64 bits and treat that
  pattern as Rs.
- **G** is set by CMP and CMPI alone, to Rd > Rs unsigned. Every other
  integer operation leaves it.
- **AND, OR, XOR, NOT, ANDI, ORI, XORI** clear C and V.
- **SHL, SHR, SAR** set C to the last bit shifted out, 0 for a count of 0,
  and leave V. **ROL, ROR** leave C and V.
- **MOV, LDI** (both forms), **LHI, LSLI, LSRI, ASRI, ROLI, GLO, GHI, PLO,
  PHI, INC, DEC** change no flag.

The RTL's shared ALU, the emulator and its native engine follow this rule;
`tests/test_alu_flags.py` and `rtl/sim/tb_alu.v` hold them to it.

---

## Instruction Encoding

Instructions are **variable-length** (1 to 11 bytes).  The first byte
encodes the **family** in the upper nibble and the **sub-opcode or register
selector** in the lower nibble:

```
Byte 0:  [F:4][N:4]
         F = instruction family (0x0–0xF)
         N = sub-opcode, register, or condition code
```

Many two-register instructions pack both register indices into byte 1:

```
Byte 1:  [Rd:4][Rs:4]
         Rd = destination register (upper nibble)
         Rs = source register (lower nibble)
```

When preceded by a **REX prefix** (Family 0xF, values F1–F5), the 4-bit
indices are extended to 5 bits:

```
Without REX:  Rd = ibuf[1][7:4],  Rs = ibuf[1][3:0]       → R0–R15
With REX:     Rd = {rex_d, ibuf[1][7:4]},                  → R0–R31
              Rs = {rex_s, ibuf[1][3:0]}                   → R0–R31
```

The instruction size increases by 1 byte when a REX prefix is present.

### Instruction Size Summary

| Family | Name | Typical Size | Notes |
|--------|------|-------------|-------|
| `0x0` | SYS | 1 byte | CALL.L = 2 bytes |
| `0x1` | INC | 1 byte | Register in low nibble (+1 with REX) |
| `0x2` | DEC | 1 byte | Register in low nibble (+1 with REX) |
| `0x3` | BR | 2 bytes | + 1 signed offset byte |
| `0x4` | LBR | 3 bytes | + 2 signed offset bytes |
| `0x5` | MEM | 2 bytes | LD.D = 3 bytes (has offset); +1 with REX |
| `0x6` | IMM | 2–4 bytes | EXT.IMM64 + LDI = 11 bytes, the prefix included; +1 with REX |
| `0x7` | ALU | 2 bytes | +1 with REX |
| `0x8` | MEMALU | 1 byte | 1802-compatible D ops |
| `0x9` | I/O | 1 byte | 1802-style port I/O |
| `0xA` | SEP | 1 byte | Set PC register (+1 with REX.N for R16+) |
| `0xB` | SEX | 1 byte | Set data pointer register (+1 with REX.N for R16+) |
| `0xC` | MULDIV / Bitfield | 2–3 bytes | MUL/DIV +3 cycles; bitfield +0; RORI is 3 bytes; +1 with REX |
| `0xD` | CSR | 2 bytes | CSR read/write |
| `0xE` | MEX | 2–3 bytes | Tile engine ops |
| `0xF` | EXT | 1 byte | Prefix modifier for next insn (incl. REX) |

> **Micro-core restrictions:** Families 0x8 (MEMALU) and 0x9 (port I/O),
> SYS sub-ops 0x5–0xA (RET/DIS/MARK/SAV/SEQ/REQ), and IMM sub-ops
> 0xC–0xF (GLO/GHI/PLO/PHI) are **not available** on micro-cores and
> trap as `ILLEGAL_OP`.  Family 0xA (SEP) and 0xB (SEX) **are** available
> (zero area cost).  Family 0xC (MUL/DIV) and 0xE (MEX/tile) are
> available via shared cluster units (+3 cycle overhead, round-robin
> arbitrated).  Standalone micro-cores without a cluster trap MEX as
> `ILLEGAL_OP`.  See [architecture.md](architecture.md) for details.

---

> **Timing terminology:** Values in the `Cycles` columns below are base charges
> in the ISA/emulator timing model. They are not guaranteed RTL clock counts or
> a universal silicon CPI. Fetch structure, memory region, cache state, bus
> arbitration, MMIO, and contention determine realized hardware latency. See
> [Steps, cycles, and hardware time](../EMULATOR.md#steps-cycles-and-hardware-time).

## Family 0x0 — SYS (System)

Single-byte system operations (except CALL.L which is 2 bytes).

| Opcode | Mnemonic | Cycles | Description |
|--------|----------|--------|-------------|
| `00` | **IDL** | 1 | Wait for an interrupt request or the core's `WAKE_MS` time; see [Waiting with IDL](#waiting-with-idl). |
| `01` | **NOP** | 1 | No operation. |
| `02` | **HALT** | 1 | Stop the CPU permanently. |
| `03` | **RESET** | 1 | Full CPU state reset (all registers zeroed, PSEL=3, etc.). |
| `04` | **RTI** | 2 | Return from interrupt: pop PC, pop FLAGS+PRIV (restores IE and privilege level). |
| `05` | **RET** | 2 | 1802-style return: pop 16-bit T from stack, restore `XSEL ← T[12:8]`, `PSEL ← T[4:0]`, IE ← 1.  **Supervisor-only.** |
| `06` | **DIS** | 2 | Same as RET but disables interrupts (IE ← 0).  **Supervisor-only.** |
| `07` | **MARK** | 2 | `T ← {3'b0, XSEL[4:0], 3'b0, PSEL[4:0]}`; push T (16 bits in 64-bit word); `XSEL ← PSEL`.  **Supervisor-only.** |
| `08` | **SAV** | 1 | Store T register as 16-bit half-word to `M(R(X))`.  **Supervisor-only.** |
| `09` | **SEQ** | 1 | Set Q flip-flop to 1.  **Supervisor-only.** |
| `0A` | **REQ** | 1 | Reset Q flip-flop to 0.  **Supervisor-only.** |
| `0B` | **EI** | 1 | Enable interrupts (I flag ← 1). |
| `0C` | **DI** | 1 | Disable interrupts (I flag ← 0). |
| `0D nn` | **CALL.L Rn** | 2 | Long call: push PC; PC ← R[n].  2 bytes: opcode + register byte.  With REX.S prefix, n extends to 5 bits (R0–R31). |
| `0E` | **RET.L** | 2 | Long return: PC ← pop from stack. |
| `0F` | **TRAP** | 3 | Software trap — saves FLAGS+PRIV, escalates to supervisor, enters `IVEC_SW_TRAP` handler. |

`CALL.L` samples its target and return address after the complete fetch but
before changing the stack:

```text
target     ← R[n]
return_pc  ← R[PSEL]
new_sp     ← R[SPSEL] - 8
R[SPSEL]   ← new_sp
M64[new_sp] ← return_pc
R[PSEL]    ← target
```

Consequently, `CALL.L R[PSEL]` pushes the post-fetch return address and
continues at that same address. A REX-prefixed form includes the prefix in that
address. With distinct selectors, `CALL.L R[SPSEL]` samples the pre-push stack
pointer. If PSEL and SPSEL alias, the stack calculation observes their shared
post-fetch value and the final PC assignment is the last register effect.

`RET.L` uses the corresponding ordered successful-return effects:

```text
stack_address ← R[SPSEL]
target        ← M64[stack_address]
R[SPSEL]      ← R[SPSEL] + 8
R[PSEL]       ← target
```

---

## Family 0x1 — INC (Increment Register)

| Opcode | Mnemonic | Cycles | Description |
|--------|----------|--------|-------------|
| `1n` | **INC Rn** | 1 | `R[n] ← R[n] + 1` — increment any register by 1. |

The register index is encoded in the low nibble.  `INC R5` = `0x15`.
For R16–R31, a **REX.N** prefix (F4) supplies bit 4: `INC R20` = `F4 14`.

---

## Family 0x2 — DEC (Decrement Register)

| Opcode | Mnemonic | Cycles | Description |
|--------|----------|--------|-------------|
| `2n` | **DEC Rn** | 1 | `R[n] ← R[n] − 1` — decrement any register by 1. |

For R16–R31, a **REX.N** prefix (F4) supplies bit 4: `DEC R18` = `F4 22`.

---

## Family 0x3 — BR (Short Branch)

Two-byte instructions: opcode + 8-bit **signed** relative offset.
Branch range is −128 to +127 bytes from the instruction following the
offset byte.

| Encoding | Mnemonic | Condition |
|----------|----------|-----------|
| `30 off` | **BR off** | Always (unconditional) |
| `31 off` | **BR.EQ off** | Z = 1 (equal / zero) |
| `32 off` | **BR.NE off** | Z = 0 (not equal) |
| `33 off` | **BR.CS off** | C = 1 (carry set) |
| `34 off` | **BR.CC off** | C = 0 (carry clear) |
| `35 off` | **BR.MI off** | N = 1 (negative) |
| `36 off` | **BR.PL off** | N = 0 (positive or zero) |
| `37 off` | **BR.VS off** | V = 1 (overflow) |
| `38 off` | **BR.VC off** | V = 0 (no overflow) |
| `39 off` | **BR.GT off** | G = 1 (unsigned greater) |
| `3A off` | **BR.LE off** | G = 0 (not unsigned greater) |
| `3B off` | **BR.BQ off** | Q = 1 |
| `3C off` | **BR.BNQ off** | Q = 0 |
| `3D off` | **BR.SAT off** | S = 1 (saturation) |
| `3E off` | **BR.EF off** | Any external flag ≠ 0 |
| `3F off` | **BR.NV off** | Never (useful as 2-byte NOP) |

---

## Family 0x4 — LBR (Long Branch)

Three-byte instructions: opcode + 16-bit **signed** relative offset
(big-endian).  Range: −32,768 to +32,767 bytes.

Same condition codes as BR, just with a larger range:

| Encoding | Mnemonic | Condition |
|----------|----------|-----------|
| `40 hi lo` | **LBR off16** | Always |
| `41 hi lo` | **LBR.EQ off16** | Z = 1 |
| `42 hi lo` | **LBR.NE off16** | Z = 0 |
| ... | ... | (same pattern as BR) |

---

## Family 0x5 — MEM (Scalar Load/Store)

Two-byte instructions (except LD.D which is 3 bytes).  Byte 1 encodes
`[Rd:4][Rs:4]`.

| Opcode | Mnemonic | Cycles | Description |
|--------|----------|--------|-------------|
| `50 DR` | **LDN Rd, Rs** | 1 | Load 64-bit: `Rd ← mem64(R[s])` |
| `51 DR` | **LDA Rd, Rs** | 1 | Load with auto-increment: `Rd ← mem64(R[s]); R[s] += 8` |
| `52 Dx` | **LDXR Rd** | 1 | Load from data pointer: `Rd ← mem64(R(X))` |
| `53 Dx` | **LDXAR Rd** | 1 | Load + auto-inc: `Rd ← mem64(R(X)); R(X) += 8` |
| `54 NR` | **STR Rn, Rs** | 1 | Store 64-bit: `mem64(R[n]) ← R[s]` |
| `55 Sx` | **STXD Rs** | 1 | Store + auto-dec: `mem64(R(X)) ← R[s]; R(X) -= 8` |
| `56 DR` | **LD.B Rd, Rs** | 1 | Load byte (zero-extended): `Rd ← zext(mem8(R[s]))` |
| `57 NR` | **ST.B Rn, Rs** | 1 | Store byte: `mem8(R[n]) ← R[s][7:0]` |
| `58 DR` | **LD.H Rd, Rs** | 1 | Load 16-bit halfword (zero-extended) |
| `59 NR` | **ST.H Rn, Rs** | 1 | Store 16-bit halfword |
| `5A DR` | **LD.W Rd, Rs** | 1 | Load 32-bit word (zero-extended) |
| `5B NR` | **ST.W Rn, Rs** | 1 | Store 32-bit word |
| `5C DR` | **LD.SB Rd, Rs** | 1 | Load byte (sign-extended to 64 bits) |
| `5D DR` | **LD.SH Rd, Rs** | 1 | Load 16-bit (sign-extended) |
| `5E DR` | **LD.SW Rd, Rs** | 1 | Load 32-bit (sign-extended) |
| `5F DR off` | **LD.D Rd, [Rs+off8]** | 2 | Displacement load: `Rd ← mem64(R[s] + sext(off8) × 8)`.  3 bytes. |

---

## Family 0x6 — IMM (Immediate Operations)

Variable-length instructions with embedded constants.  Byte 1 is
`[Rn:4][x:4]` where the lower nibble varies by sub-opcode.

| Opcode | Mnemonic | Size | Cycles | Description |
|--------|----------|------|--------|-------------|
| `60 Rx imm8` | **LDI Rn, imm8** | 3 | 1 | `Rn ← zext(imm8)`.  No flag changes. |
| `F0 60 Rx 8B` | **LDI Rn, imm64** | 11 | 2 | `Rn ← imm64` (the EXT.IMM64 prefix, then a ten-byte body with 8 LE bytes).  No flag changes. |
| `61 Rx lo hi` | **LHI Rn, imm16** | 4 | 1 | Load upper: `Rn[63:48] ← imm16` (little-endian), lower 48 preserved.  No flag changes. |
| `62 Rx simm8` | **ADDI Rn, simm8** | 3 | 1 | `Rn ← Rn + sext(simm8)`.  Updates ZCNVP. |
| `63 Rx imm8` | **ANDI Rn, imm8** | 3 | 1 | `Rn ← Rn & imm8`.  Updates ZNP, clears CV. |
| `64 Rx imm8` | **ORI Rn, imm8** | 3 | 1 | `Rn ← Rn \| imm8`.  Updates ZNP, clears CV. |
| `65 Rx imm8` | **XORI Rn, imm8** | 3 | 1 | `Rn ← Rn ^ imm8`.  Updates ZNP, clears CV. |
| `66 Rx simm8` | **CMPI Rn, simm8** | 3 | 1 | Compare: flags ← `Rn − sext(simm8)`.  Updates ZCNVPG.  Result discarded. |
| `67 Rx simm8` | **SUBI Rn, simm8** | 3 | 1 | `Rn ← Rn − sext(simm8)`.  Updates ZCNVP; G unchanged. |
| `68 Ri` | **LSLI Rn, imm4** | 2 | 1 | `Rn ← Rn << imm4` (shift amount in low nibble of byte 1).  No flag changes. |
| `69 Ri` | **LSRI Rn, imm4** | 2 | 1 | `Rn ← Rn >>> imm4` (logical right shift).  No flag changes. |
| `6A Ri` | **ASRI Rn, imm4** | 2 | 1 | `Rn ← Rn >> imm4` (arithmetic right shift).  No flag changes. |
| `6B Ri` | **ROLI Rn, imm4** | 2 | 1 | `Rn ← rotate_left(Rn, imm4)`.  No flag changes. |
| `6C Rx` | **GLO Rn** | 2 | 1 | `D ← R[n][7:0]` — get low byte into D accumulator.  **Supervisor-only.** |
| `6D Rx` | **GHI Rn** | 2 | 1 | `D ← R[n][15:8]` — get high byte into D.  **Supervisor-only.** |
| `6E Rx` | **PLO Rn** | 2 | 1 | `R[n][7:0] ← D` — put D into low byte.  **Supervisor-only.** |
| `6F Rx` | **PHI Rn** | 2 | 1 | `R[n][15:8] ← D` — put D into high byte.  **Supervisor-only.** |

---

## Family 0x7 — ALU (Register-Register)

Two-byte instructions: opcode + `[Rd:4][Rs:4]`.  Result always goes
into Rd.

| Opcode | Mnemonic | Cycles | Flags | Description |
|--------|----------|--------|-------|-------------|
| `70 DR` | **ADD Rd, Rs** | 1 | ZCNVP | `Rd ← Rd + Rs` |
| `71 DR` | **ADC Rd, Rs** | 1 | ZCNVP | `Rd ← Rd + Rs + C` (add with carry; C and V from the exact sum) |
| `72 DR` | **SUB Rd, Rs** | 1 | ZCNVP | `Rd ← Rd − Rs` (G unchanged) |
| `73 DR` | **SBB Rd, Rs** | 1 | ZCNVP | `Rd ← Rd − Rs − !C` (subtract with borrow; C and V from the exact difference) |
| `74 DR` | **AND Rd, Rs** | 1 | ZNP | `Rd ← Rd & Rs` (clears C, V) |
| `75 DR` | **OR Rd, Rs** | 1 | ZNP | `Rd ← Rd \| Rs` (clears C, V) |
| `76 DR` | **XOR Rd, Rs** | 1 | ZNP | `Rd ← Rd ^ Rs` (clears C, V) |
| `77 DR` | **CMP Rd, Rs** | 1 | ZCNVPG | Compare: flags ← Rd − Rs.  Result discarded.  Also sets G flag. |
| `78 DR` | **MOV Rd, Rs** | 1 | — | `Rd ← Rs` (no flag changes) |
| `79 DR` | **NOT Rd, Rs** | 1 | ZNP | `Rd ← ~Rs` (bitwise complement; clears C, V) |
| `7A DR` | **NEG Rd, Rs** | 1 | ZCNVP | `Rd ← 0 − Rs` (two's complement negate; flags of the subtraction 0 − Rs) |
| `7B DR` | **SHL Rd, Rs** | 1 | ZCNP | `Rd ← Rd << (Rs & 63)`.  C = last bit shifted out. |
| `7C DR` | **SHR Rd, Rs** | 1 | ZCNP | `Rd ← Rd >>> (Rs & 63)` (logical shift right) |
| `7D DR` | **SAR Rd, Rs** | 1 | ZCNP | `Rd ← Rd >> (Rs & 63)` (arithmetic shift right, sign-extends) |
| `7E DR` | **ROL Rd, Rs** | 1 | ZNP | `Rd ← rotate_left(Rd, Rs & 63)` |
| `7F DR` | **ROR Rd, Rs** | 1 | ZNP | `Rd ← rotate_right(Rd, Rs & 63)` |

---

## Family 0x8 — MEMALU (1802-Compatible D-Register Operations)

Single-byte instructions that operate on the **8-bit D accumulator** and
memory at `M(R(X))`.  These provide backward compatibility with the
CDP1802 instruction set.

> **Privilege:** All MEMALU instructions are **supervisor-only**.  Executing
> any opcode in this family from user mode triggers `IVEC_PRIV_FAULT`.

| Opcode | Mnemonic | Cycles | Description |
|--------|----------|--------|-------------|
| `80` | **LDX** | 1 | `D ← M(R(X))` |
| `81` | **OR.X** | 1 | `D ← M(R(X)) \| D` |
| `82` | **AND.X** | 1 | `D ← M(R(X)) & D` |
| `83` | **XOR.X** | 1 | `D ← M(R(X)) ^ D` |
| `84` | **ADD.X** | 1 | `D ← M(R(X)) + D; C ← carry` |
| `85` | **SD.X** | 1 | `D ← M(R(X)) − D; C ← 1 if no borrow` |
| `86` | **SHR.D** | 1 | `C ← D[0]; D ← D >> 1` |
| `87` | **SM.X** | 1 | `D ← D − M(R(X)); C ← 1 if no borrow` |
| `88` | **ADC.X** | 1 | `D ← M(R(X)) + D + C; C ← carry` |
| `89` | **STXI** | 1 | `M(R(X)) ← D[7:0]; R(X) ← R(X) + 1` (store byte, post-increment) |
| `8A` | **SHRC.D** | 1 | Shift right through carry: `old_C → D[7]; D[0] → C` |
| `8B` | **STXD.D** | 1 | `M(R(X)) ← D[7:0]; R(X) ← R(X) - 1` (store byte, post-decrement) |
| `8C` | **SHL.D** | 1 | `C ← D[7]; D ← D << 1` |
| `8D` | **SHLC.D** | 1 | Shift left through carry: `old_C → D[0]; D[7] → C` |
| `8E` | **IRX** | 1 | `R(X) ← R(X) + 1` (increment data pointer) |
| `8F` | **LDXA** | 1 | `D ← M(R(X)); R(X) ← R(X) + 1` (load and advance) |

**STXI / STXD.D** are pure byte-width stores with auto-increment/decrement.
Unlike all other MEMALU ops (which are read-modify-write through D), these
are write-only: they store D\[7:0\] to `M(R(X))` and adjust R(X) by ±1.
They are decoded at the MEMALU decode stage and bypass the `CPU_MEMALU_RD`
state entirely, going straight to `CPU_MEM_WRITE`.

> **History:** Opcodes `89` and `8B` formerly encoded SDB.X and SMB.X
> (subtract-with-borrow variants from the CDP1802).  These had zero usage
> in any BIOS or KDOS code and were replaced with STXI/STXD.D.
> The LDXA bug (opcode `8F` silently triggering IO OUT due to a
> `memalu_sub == 0xF` collision) was fixed simultaneously by adding
> a dedicated `io_out_active` flag.

---

## Family 0x9 — I/O (64-Bit Native Bus-Snooped Port Input/Output)

1802-style memory-to-port I/O scaled to MegaPad-64's native 64-bit bus.
7 output ports and 7 input ports (`1`–`7`). Bare opcodes (`91`–`97`, `99`–`9F`)
transfer **64-bit qwords**; prefixing with `F7` (**EXT.IO8**) selects **8-bit
byte mode** (`OUT.B` / `INP.B`).

> **Privilege:** All I/O instructions are **supervisor-only**. Executing
> any opcode in this family from user mode triggers `IVEC_PRIV_FAULT`.
> **Memory-to-port contract:** `R(X)` addresses RAM (never MMIO space); an
> `R(X)` inside `0xFFFF_FF00_xxxx_xxxx` raises `IVEC_BUS_FAULT`.

| Opcode | Mnemonic | Size | Description |
|--------|----------|------|-------------|
| `91`–`97` | **OUT 1–7** | 1 B | `port_out[n] ← M64(R(X)); R(X) += 8` (64-bit; `D` unchanged) |
| `99`–`9F` | **INP 1–7** | 1 B | `M64(R(X)) ← port_in[n−8]` (64-bit; `R(X)` and `D` unchanged) |
| `F7 91`–`F7 97` | **OUT.B 1–7** | 2 B | `D ← M8(R(X)); port_out[n] ← D; R(X) += 1` (8-bit byte mode) |
| `F7 99`–`F7 9F` | **INP.B 1–7** | 2 B | `D ← port_in[n−8]; M8(R(X)) ← D` (8-bit; `R(X)` unchanged) |

**Single-arbitration bus-snooping (`mp64_bus`):** Both `OUT` and `INP` hold one
arbiter grant across the paired RAM and remapped-MMIO phases (`ARB_MEM_WAIT` ↔
`ARB_MMIO_RESP`), piping the snooped 64-bit or 8-bit word directly between
memory and the target peripheral without re-arbitrating or touching any
general-purpose register. Faults on the first phase abort atomically before
the second phase runs and leave `R(X)` and `D` unmodified.

**Forth data-stack pairing (`SEX R14`):** MegaPad's Forth data stack (`R14`)
stores 64-bit cells growing downward, so `SEX R14` + `OUT n` pops Top-of-Stack
`( x -- )` straight into hardware port `n` in one byte, and `SUBI R14, 8;
SEX R14; INP n` pushes `( -- x )` from port `n` straight onto TOS without
placing data in any GPR.

**Port I/O Bridge (`0x880`–`0x88F`, 16 bytes):** A configurable 7-entry remap
CSR block maps each port `1`–`7` to a 12-bit MMIO offset (`PORT1_REMAP`–
`PORT7_REMAP` at `+0x00`..`+0x0C`) gated by a 7-bit per-port enable mask in
`BRIDGE_CTRL` (`+0x0E`, bits `[6:0]`). Disabled ports are gated off from all
peripheral decodes and raise a bus fault. BIOS initializes the default
mapping at boot:

| Port | Default Target | MMIO Offset | Width | Live BIOS / System Use |
|------|---------------|-------------|-------|------------------------|
| 1 | UART TX | `+0x0000` | 8-bit (`OUT.B 1`) | Raw byte console / panic output |
| 2 | `TRNG_RAND64` | `+0x0808` | 64-bit (`INP 2`) | Live BIOS `RANDOM` (TRNG → `R14` TOS) |
| 3 | `TRNG_SEED` | `+0x0818` | 64-bit (`OUT 3`) | Live BIOS `SEED-RNG` (`R14` TOS → TRNG) |
| 4 | `SHA3_DOUT` | `+0x0790` | 64-bit (`INP 4`) | Aligned 64-bit SHA-3 / SHAKE squeeze |
| 5 | `SHA3_STATE_DATA` | `+0x07D8` | 64-bit (`OUT 5` / `INP 5`) | Aligned 64-bit Keccak-f[1600] state stream |
| 6 | `KEM_DIN` | `+0x0910` | 8-bit (`OUT.B 6`) | Live BIOS `KEM-LOAD` byte input stream |
| 7 | `KEM_DOUT` | `+0x0918` | 8-bit (`INP.B 7`) | Live BIOS `KEM-STORE` byte output stream |

CRC and SHA-2 are ISA-native (EXT.CRYPTO family, `FB` prefix) and operate
directly inside full cores and micro-clusters. See `SoC-hardening.md` §5 for
the remap CSR layout and bus-snooping details.

---

## Family 0xA — SEP (Set Program Counter)

> **Privilege:** SEP is **supervisor-only**.  Triggers `IVEC_PRIV_FAULT` in user mode.

| Opcode | Mnemonic | Cycles | Description |
|--------|----------|--------|-------------|
| `An` | **SEP Rn** | 1 | `PSEL ← n` — PC is now R[n].  Used for 1802-style subroutine dispatch. |

For R16–R31, a **REX.N** prefix (F4) extends the nibble to 5 bits:
`SEP R16` = `F4 A0`, `SEP R17` = `F4 A1`, etc.

---

## Family 0xB — SEX (Set Data Pointer)

> **Privilege:** SEX is **supervisor-only**.  Triggers `IVEC_PRIV_FAULT` in user mode.

| Opcode | Mnemonic | Cycles | Description |
|--------|----------|--------|-------------|
| `Bn` | **SEX Rn** | 1 | `XSEL ← n` — R(X) is now R[n]. |

For R16–R31, a **REX.N** prefix (F4) extends the nibble to 5 bits:
`SEX R20` = `F4 B4`.

---

## Family 0xC — MULDIV / Bitfield ALU

Two-byte instructions: opcode + `[Rd:4][Rs:4]`.  Sub-ops 0–7 (MUL/DIV)
take **4 cycles** and use the shared multiplier on micro-cores.  Sub-ops
8–F (bitfield) take **1 cycle** and are local to each core.

Division stores the remainder in **R0**.  Division by zero triggers
`IVEC_DIV_ZERO`.

**RORI** (sub-op 0xE) is the sole 3-byte form: `CE [Rd:4][0000] [imm8]`.
The bottom 6 bits of the immediate are the rotation amount (0–63).

### Multiply / Divide (sub-ops 0x0–0x7)

| Opcode | Mnemonic | Description |
|--------|----------|-------------|
| `C0 DR` | **MUL Rd, Rs** | Signed multiply: `Rd ← low64(signed(Rd) × signed(Rs))` |
| `C1 DR` | **MULH Rd, Rs** | Signed multiply high: `Rd ← high64(signed(Rd) × signed(Rs))` |
| `C2 DR` | **UMUL Rd, Rs** | Unsigned multiply: `Rd ← low64(Rd × Rs)` |
| `C3 DR` | **UMULH Rd, Rs** | Unsigned multiply high: `Rd ← high64(Rd × Rs)` |
| `C4 DR` | **DIV Rd, Rs** | Signed divide: `Rd ← Rd / Rs; R0 ← remainder` |
| `C5 DR` | **UDIV Rd, Rs** | Unsigned divide: `Rd ← Rd / Rs; R0 ← Rd % Rs` |
| `C6 DR` | **MOD Rd, Rs** | Signed modulo: `Rd ← Rd mod Rs` |
| `C7 DR` | **UMOD Rd, Rs** | Unsigned modulo: `Rd ← Rd mod Rs` |

### Bitfield ALU (sub-ops 0x8–0xF)

| Opcode | Mnemonic | Description |
|--------|----------|-------------|
| `C8 DR` | **POPCNT Rd, Rs** | Population count: `Rd ← popcount(Rs)` |
| `C9 DR` | **CLZ Rd, Rs** | Count leading zeros: `Rd ← clz(Rs)` (0 → 64) |
| `CA DR` | **CTZ Rd, Rs** | Count trailing zeros: `Rd ← ctz(Rs)` (0 → 64) |
| `CB DR` | **BITREV Rd, Rs** | Bit reverse: `Rd ← reverse64(Rs)` |
| `CC DR` | **BEXT Rd, Rs** | Bit extract (pext): `Rd ← pext(Rd, Rs)` gather bits at mask positions |
| `CD DR` | **BDEP Rd, Rs** | Bit deposit (pdep): `Rd ← pdep(Rs, Rd)` scatter bits to mask positions |
| `CE D0 II` | **RORI Rd, imm** | Rotate right immediate: `Rd ← rotr(Rd, imm[5:0])` |
| `CF DR` | **BSWAP Rd, Rs** | Byte-swap: `Rd ← endian_reverse(Rs)` |

Micro-core availability: Tier 1 (POPCNT, CLZ, CTZ, BITREV) is local.
Tier 2 (BEXT, BDEP, RORI, BSWAP) is gated out on micro-cores (~100 LUTs
saved).

---

## Family 0xD — CSR (Control/Status Register Access)

Two-byte instructions: opcode + CSR address byte.  The opcode nibble
encodes `[W:1][reg:3]`: W=0 for read, W=1 for write; reg is the GPR
index (0–7).

| Pattern | Mnemonic | Description |
|---------|----------|-------------|
| `D0`–`D7 addr` | **CSRR Rn, CSR[addr]** | Read: `Rn ← CSR[addr]` |
| `D8`–`DF addr` | **CSRW CSR[addr], Rn** | Write: `CSR[addr] ← Rn` |

See the **CSR Register Map** section below for all CSR addresses.

---

## Family 0xE — MEX (Matrix/Element Extension)

The tile engine instruction family.  See the dedicated document
`docs/tile-engine.md` for a full programming guide.

Encoding: `En funct` (2 bytes), or `En funct reg` (3 bytes for broadcast
mode).

The low nibble `n` decodes as `[SS:2][OP:2]`:

- **SS** (bits 3:2) — source selector:
  - 0 = tile × tile (TSRC0 × TSRC1 → TDST)
  - 1 = tile × broadcast register (+1 byte selects Rn)
  - 2 = immediate splat (funct byte IS the immediate, forced to ADD)
  - 3 = in-place (TDST × TSRC0 → TDST)

- **OP** (bits 1:0) — major operation:
  - 0 = TALU (lane-parallel arithmetic)
  - 1 = TMUL (lane-parallel multiply / dot product)
  - 2 = TRED (reduction → accumulator)
  - 3 = TSYS (tile system operations)

In the float formats (TMODE EW 4–7) each function below has the
floating-point meaning defined in `docs/floating-point.md` §5; the
immediate-splat operand is the immediate converted exactly to the lane
format.

### TALU Sub-Functions (OP=0)

| Funct | Name | Semantics |
|-------|------|-----------|
| 0 | **ADD** | `dst[i] = srcA[i] + srcB[i]` (saturating if TMODE bit 5 set) |
| 1 | **SUB** | `dst[i] = srcA[i] − srcB[i]` (saturating if TMODE bit 5 set) |
| 2 | **AND** | `dst[i] = srcA[i] & srcB[i]` |
| 3 | **OR** | `dst[i] = srcA[i] \| srcB[i]` |
| 4 | **XOR** | `dst[i] = srcA[i] ^ srcB[i]` |
| 5 | **MIN** | `dst[i] = min(srcA[i], srcB[i])` |
| 6 | **MAX** | `dst[i] = max(srcA[i], srcB[i])` |
| 7 | **ABS** | `dst[i] = abs(srcA[i])` (signed mode) |

### TMUL Sub-Functions (OP=1)

| Funct | Name | Cycles | Semantics |
|-------|------|--------|-----------|
| 0 | **MUL** | 2 | `dst[i] = srcA[i] × srcB[i]` (truncated) |
| 1 | **DOT** | 4 | `ACC += Σ(srcA[i] × srcB[i])` (dot product) |
| 2 | **WMUL** | 2 | `dst[2i:2i+1] = srcA[i] × srcB[i]` (widening multiply) |
| 3 | **MAC** | 2 | `dst[i] += srcA[i] × srcB[i]` (multiply-accumulate in-place) |
| 4 | **FMA** | 2 | `dst[i] = srcA[i] × srcB[i] + dst[i]` (fused multiply-add) |
| 5 | **DOTACC** | 4 | `ACC[k] += dot(chunk_k)` for k=0..3 (4-way dot product) |
| 6 | **TAMAC** | varies | `TACC[i] += widen(srcA[i] × srcB[i])` |
| 7 | reserved | — | Illegal operation |

`TAMAC` is canonical only as tile×tile (`E1 06`), register broadcast
(`E5 06 Rn`), or in-place (`ED 06`).  Immediate splat is illegal.  Nonzero
upper five function bits trap rather than aliasing function 6.

### TRED Sub-Functions (OP=2, result → ACC)

| Funct | Name | Semantics |
|-------|------|-----------|
| 0 | **SUM** | `ACC = Σ src0[i]` |
| 1 | **MIN** | `ACC = min(src0[i])` |
| 2 | **MAX** | `ACC = max(src0[i])` |
| 3 | **POPCNT** | `ACC = Σ popcount(src0[i])` |
| 4 | **L1** | `ACC = Σ |src0[i]|` (L1 norm) |
| 5 | **SUMSQ** | `ACC = Σ src0[i]²` (sum of squares, L2² norm) |
| 6 | **MINIDX** | `ACC0 = argmin index, ACC1 = min value` |
| 7 | **MAXIDX** | `ACC0 = argmax index, ACC1 = max value` |

### TSYS Sub-Functions (OP=3)

| Funct | Name | Cycles | Semantics |
|-------|------|--------|-----------|
| 0 | **TRANS** | 1 | In-place 8×8 byte transpose at TDST |
| 1 | **SHUFFLE** | 3 | Permute: `dst[i] = src0[index_tile[i]]` |
| 2 | **MOVBANK** | 3 | Copy tile: `mem[TDST] ← mem[TSRC0]` |
| 3 | **LOADC** | 1 | Load tile from cursor address |
| 4 | **ZERO** | 1 | Zero 64 bytes at TDST |
| 5 | **PACK** | 2 | Narrow elements: 32→16, 16→8, etc. (saturating if TMODE bit 5) |
| 6 | **UNPACK** | 2 | Widen elements: 8→16, 16→32, etc. (sign-extend if TMODE bit 4) |
| 7 | **RROT** | 2 | Row/column rotate or mirror, controlled by a byte after the function byte (and any broadcast register byte) |

### Extended Tile Operations (via EXT prefix, 0xF_)

When a MEX-class operation is encoded with the EXT prefix family `0xF`
instead of `0xE`, it accesses extended operations:

**Extended TALU** (EXT.8 prefix + TALU):

| Funct | Name | Semantics |
|-------|------|-----------|
| 0 | **VSHR** | `dst[i] = srcA[i] >> srcB[i]` (per-lane right shift; rounds if TMODE bit 6) |
| 1 | **VSHL** | `dst[i] = srcA[i] << srcB[i]` (per-lane left shift) |
| 2 | **VSEL** | `dst[i] = msb(M[i]) ? srcA[i] : srcB[i]`, M = old `[TDST]`; SS=0/1 only |
| 3 | **VCLZ** | `dst[i] = clz(srcA[i])` (count leading zeros per lane) |
| 4 | **TDIV** | `dst[i] = RN(srcA[i] / srcB[i])`; float formats only |
| 5 | **TSQRT** | `dst[i] = RN(√srcA[i])`; float formats only; SS=0 only |
| 6 | **TCVT** | Convert region from `TMODE.EW` to function bits `[7:4]`; SS=0 only |
| 7 | **TCMP** | Lane mask from predicate in function bits `[5:3]` |

VSHR, VSHL, and VCLZ are illegal in float formats.  With SS=2 the function
byte is the immediate and the function is forced to 0, so functions 4–7 need
another selector.  The definitions, including the legal function-byte bits,
the TCVT multi-tile rule, and the TCMP predicates, are in
`docs/floating-point.md` §6.  All eight functions run in every backend.

**Extended TSYS** (EXT.8 prefix + TSYS):

| Funct | Name | Semantics |
|-------|------|-----------|
| 0 | **LOAD2D** | Strided gather using TSTRIDE_R/TTILE_H/TTILE_W CSRs |
| 1 | **STORE2D** | Strided scatter using TSTRIDE_R/TTILE_H/TTILE_W CSRs |

**TACC lifecycle** (EXT.8 prefix followed by canonical tile×tile TSYS):

| Encoding | ISA name | Assembly | Semantics |
|---|---|---|---|
| `F8 E3 02` | **TACC.TRY** | `t.acc.try` | Nonblocking claim or idempotent self-claim |
| `F8 E3 03` | **TACC.CLEAR** | `t.acc.clear` | Require ownership; latch format and clear |
| `F8 E3 04` | **TACC.LOAD** | `t.acc.load` | Load the canonical image at `TSRC0` |
| `F8 E3 05` | **TACC.STORE** | `t.acc.store` | Store the canonical image at `TDST` |
| `F8 E3 06` | **TACC.RELEASE** | `t.acc.release` | Zeroize, invalidate, and release |
| `F8 E3 07` | reserved | — | Illegal operation |

For lifecycle instructions the embedded MEX source selector must be zero and
the upper five function bits must be zero.

### Full-width TACC contract

> **Implementation status:** the Python oracle, native accelerator,
> strict-cycle system model, and portable RTL implement this contract.
> Emulator-generated integer and floating-point vectors are consumed by the
> RTL gate.  Routed FPGA resource and timing acceptance remains pending and
> is not implied by functional conformance.

There is one 2,048-bit TACC per physical tile engine: four private full-core
domains and three cluster-shared microcore domains.  Full-core tile state is
private.  Within a microcluster, cursor/mode/control/source/destination/stride
CSRs are caller-private shadows, while legacy ACC, TACC, and TACC lifecycle
metadata belong to the shared engine.

Production full-core IDs are 0–3 and microcluster core-ID bases are 4, 8, and
12.  `OWNER` always contains the absolute core ID, never a cluster-local
index.

`TACC_STATUS` (`0x1D`) is read-only.  `MINE` is caller-relative; all other
fields describe the physical engine.

| Bits | Name | Meaning |
|---|---|---|
| `[0]` | `CLAIMED` | One caller owns the engine's TACC |
| `[1]` | `MINE` | The reading core is that owner |
| `[2]` | `VALID` | `CLEAR` or `LOAD` established value and format |
| `[3]` | `DIRTY` | State changed since the last successful `LOAD` or `STORE` |
| `[4]` | `BUSY` | A TACC operation is in flight |
| `[8:5]` | `FORMAT_EW` | Latched 4-bit `TMODE.EW`; zero when invalid |
| `[9]` | `FORMAT_SIGNED` | Latched integer signedness |
| `[10]` | `FORCE_PENDING` | Privileged release is queued behind active work |
| `[15:11]` | reserved | Read as zero |
| `[20:16]` | `OWNER` | Absolute core ID; 31 means no owner |
| `[63:21]` | reserved | Read as zero |

`TACC_CTL` (`0x1E`) reads as zero.  Bit 0 is a supervisor-only,
write-one `FORCE_RELEASE` pulse; bits 63:1 are ignored.  If an operation is
active, force-release becomes pending and zeroizes immediately after that
operation's retirement-or-trap boundary, before any new TACC admission.  An
accepted force pulse has priority over same-cycle TACC admission.

Software owns scheduling policy.  `TACC.TRY` never blocks and a losing claim
retires normally without mutation; software tests `TACC_STATUS.MINE` and
chooses whether to retry, pause, back off, or abandon the work.  Ownership
reserves TACC state only.  Nonowners may still execute stateless and
legacy-ACC MEX operations.  Current arbitration is equal round-robin; future
software weights may change admission order but not ISA semantics.

The lifecycle is explicit:

```
FREE --TRY--> OWNED_INVALID
OWNED_INVALID --CLEAR--> OWNED_VALID_DIRTY
OWNED_INVALID --LOAD-->  OWNED_VALID_CLEAN
OWNED_VALID --TAMAC-->   OWNED_VALID_DIRTY
OWNED_VALID --STORE-->   OWNED_VALID_CLEAN
OWNED_* --RELEASE-->     FREE
```

`CLEAR` and `LOAD` latch `TMODE.EW` and integer signedness.  A later `TAMAC`
must match them.  Saturation and shift-rounding bits are not part of the TACC
format.  Legal formats are:

| EW | Inputs | TACC lane | Active image |
|---:|---:|---|---:|
| 0 — U8/S8 | 64 | 32-bit integer | 256 bytes |
| 1 — U16/S16 | 32 | 64-bit integer | 256 bytes |
| 2 — U32/S32 | 16 | 64-bit integer | 128 bytes |
| 4 — FP16 | 32 | binary32 | 128 bytes |
| 5 — BF16 | 32 | binary32 | 128 bytes |
| 6 — FP32 | 16 | binary64 | 128 bytes |
| 7 — FP64 | 8 | binary64 | 64 bytes |

EW 3 and the reserved codes 8–15 are illegal.  The FP32 and FP64 formats are
specified in `docs/floating-point.md` §7.  FP32 products are exact in
binary64 and FP64 `TAMAC` is
fused; both round once per lane and use canonical NaN
`0x7FF8000000000000`.  Physical lane `i` begins at bit `i × lane_width`;
inactive high bits are zero.  Integer products are exact, sign- or
zero-extended, and accumulated modulo the TACC lane width without saturation.
Broadcast consumes only the low active-width bits of the selected GPR.
FP16/BF16 products enter binary32 before one round-to-nearest-even addition
per lane.  Binary32 subnormals and IEEE signed zero are preserved.  NaN input,
`0 × infinity`, or invalid infinity addition produces canonical quiet NaN
`0x7FC00000`, and later `TAMAC` operations leave that lane canonical NaN.

The canonical image is always 256 bytes aligned to 64 bytes and moves as four
consecutive 64-byte beats.  Lanes and lane bytes are little-endian.  For
U32/S32, FP16, and BF16, bytes 128–255 store as zero and load as ignored input
that commits as zero.  Image transfers do not change address or cursor CSRs;
software must save the format alongside the image.  Internal memory, attached
RAM, and external RAM use the same image; MMIO is illegal.  The microcluster
scratchpad aperture is not a TACC image route: `TAMAC`, `TACC.LOAD`, and
`TACC.STORE` targeting it raise `IVEC_BUS_FAULT` before traffic, even when
ordinary scalar cluster-scratchpad access is enabled.

Before a transfer, the complete span is checked under the caller's routed
memory, privilege, HBW, and active-MPU policy.  Misalignment raises
`IVEC_ALIGN_FAULT`.  A forbidden span faults at its first forbidden byte and
a store issues no beat.  LOAD is atomic at the final acknowledgement.  An
external STORE transport failure may retain only acknowledged memory words;
TACC stays valid and keeps its preinstruction dirty state.  External transfers
serialize 32 64-bit PHY words; a response at cycle 255 succeeds, while no
response or a later response becomes `IVEC_BUS_FAULT` at the exact word
address.

Nonownership, invalid state, format mismatch, unsupported mode, reserved
encoding, and illegal source selector raise `IVEC_ILLEGAL_OP` before source
access or mutation and leave `TRAP_ADDR` unchanged.  User-mode force-release
raises `IVEC_PRIV_FAULT`.  Every trap saves the architectural PC after the
complete decoded instruction.  Faulting operations do not retire or increment
`PERF_TILE_OPS`; a losing nonblocking `TACC.TRY` does both.

Interrupts and ordinary traps preserve ownership.  Before task migration,
software saves dirty state and its format as required, then releases; same-core
resumption may retain ownership deliberately.  The architectural reset
contract wipes all seven domains on whole-SoC reset, only the paired engine on
full-core reset, and only the shared engine on cluster disable/reset;
individual microcore reset cancels only that caller's request.  RTL verifies
those independent scopes through named reset seams, but the seams remain tied
inactive until a production reset controller is specified.  Supervisor
`TACC_CTL.FORCE_RELEASE` is dead-owner recovery, not an ordinary lifecycle
operation.

The locked uncontended engine/strict-model cycle baselines are:

| Operation/path | Instruction-step cycles | Strict-system cycles |
|---|---:|---:|
| `CSRR TACC_STATUS` or `CSRW TACC_CTL` | 1 | 1 plus explicit CSR backpressure |
| `TACC.TRY`, `TACC.CLEAR`, `TACC.RELEASE` | 2 | 2 plus admission stalls |
| Internal/attached `TACC.LOAD` or `STORE` | 6 | 9 |
| External image, default one-cycle PHY response | 34 | 37 |
| External image, two-cycle PHY response | 66 | 69 |
| Integer tile×tile/in-place `TAMAC`, U8/U16/U32 | 7 / 5 / 4 | base plus transport/admission stalls |
| Integer broadcast `TAMAC`, U8/U16/U32 | 6 / 4 / 3 | base plus transport/admission stalls |
| FP16/BF16 tile×tile/in-place `TAMAC` | 7 | base plus transport/admission stalls |
| FP16/BF16 broadcast `TAMAC` | 6 | base plus transport/admission stalls |

The default external paths serialize all 32 PHY words and record 28
instruction-step stalls or 31 strict-system stalls; successful completion
increments `PERF_EXTMEM` by 32.  Microcore MEX adds the existing fixed
three-cycle cluster-dispatch cost after winning admission.  Contention and PHY
latency add elapsed stall cycles.  The current composed RTL SoC image route
has additional registered no-progress cycles; its counters report them, but
strict composed-cycle parity is not yet claimed.

---

## Family 0xF — EXT (Prefix Modifier)

Single-byte prefix that modifies the **next** instruction.  The modifier
value is stored and consumed by the following instruction.

| Opcode | Name | Effect |
|--------|------|--------|
| `F0` | **EXT.IMM64** | Next LDI loads a full 64-bit immediate (8 LE bytes) instead of 8-bit. Before any other instruction it is consumed with no effect. |
| `F1` | **REX.S** | Set Rs[4]=1 for next instruction (source register → R16–R31). |
| `F2` | **REX.D** | Set Rd[4]=1 for next instruction (dest register → R16–R31). |
| `F3` | **REX.DS** | Set both Rs[4]=1 and Rd[4]=1 (both operands in R16–R31). |
| `F4` | **REX.N** | Set nib[4]=1 for next instruction (INC/DEC/SEP/SEX → R16–R31). |
| `F5` | **REX.NS** | Set nib[4]=1 and Rs[4]=1 (`ext_mod` bits 2 and 0). No instruction has both fields, so F5 acts as REX.N on INC/DEC/SEP/SEX and as REX.S elsewhere. |
| `F6` | **EXT.SKIP** | Next BR becomes a SKIP: if condition is true, skip the following instruction entirely (advance PC past it, prefix included). |
| `F7` | **EXT.IO8** | Selects 8-bit byte mode (`OUT.B` / `INP.B`, `R(X)+=1` on `OUT.B`, updates `D`) for the next Family `0x9` I/O instruction. Before any other instruction it is consumed with no effect. |
| `F8` | **EXT.ETALU** | Extended tile ALU sub-functions for the next MEX instruction. |
| `F9 ss DR` | **EXT.STRING** | Forth-aware string engine (3-byte self-contained). See below. |
| `FA ss DR` | **EXT.DICT** | Dictionary search engine (3-byte self-contained). See below. |
| `FB ss [operand]` | **EXT.CRYPTO** | Crypto ISA (2–3 byte self-contained; topology depends on unit/core). See below. |
| `FC op DR [T]` | **EXT.FP** | Scalar FP32/FP64 engine (3–4 byte self-contained). See below. |
| `FD`, `FE` | — | Unassigned; raise `IVEC_ILLEGAL_OP`. A future extension family that needs more room can take one of them as an escape to a second opcode page. |
| `FF` | **ILLEGAL** | Permanently illegal: raises `IVEC_ILLEGAL_OP` and will never be assigned. The BIOS executes it to raise the fault on purpose, and all-ones is what blank non-volatile memory or a floating bus reads, so a runaway jump traps; RISC-V reserves its all-ones encodings for the same reason. |

**Double EXT is illegal** — triggers `IVEC_ILLEGAL_OP`.

### REX Prefix Details

The REX prefix (F1–F5) extends 4-bit register fields to 5 bits, enabling
access to R16–R31.  The modifier value is stored in `ext_mod[3:0]` and
the low 3 bits encode which register fields get the high bit:

| ext_mod bit | Field extended | Families affected |
|-------------|----------------|-------------------|
| bit 0 (Rs) | `ibuf[1][3:0]` → 5-bit source | MEM, ALU, MULDIV, CALL.L; the `DR` byte's Rs of EXT.STRING, EXT.DICT, EXT.CRYPTO and EXT.FP |
| bit 1 (Rd) | `ibuf[1][7:4]` → 5-bit dest | MEM, ALU, MULDIV, IMM; the `DR` byte's Rd of EXT.STRING, EXT.DICT, EXT.CRYPTO and EXT.FP |
| bit 2 (nib) | `ibuf[0][3:0]` → 5-bit nibble | INC, DEC, SEP, SEX |

EXT.FP's T byte names Rt in its five low bits and needs no prefix. The CSR
family (R0–R7) and MEX's broadcast register take no REX bits.

**Constraints:**
- REX + LDI64 is **illegal** for R16–R31 targets (the EXT.IMM64 prefix
  already occupies the modifier slot; assembler raises an error).
- REX bits that don't apply to a given instruction are silently ignored.
- Only F1–F5 supply register bits. EXT.SKIP (F6) or EXT.ETALU (F8) in front
  of an instruction leaves its register fields at four bits.
- A REX prefix adds its own byte and leaves the length of the instruction
  after it alone: REX + LDI is four bytes and REX + BR three. Three other
  modifiers change the body's length: EXT.IMM64 makes LDI's body ten bytes
  (eleven with the prefix), EXT.SKIP makes BR's body one, and EXT.ETALU
  makes TSYS function 7 a TACC encoding without RROT's control byte.
- Instructions using only R0–R15 never need a REX prefix.

Full cores and microcores decode REX alike: both RTL cores take the bits
from one function, `rex_bits` in `rtl/pkg/mp64_cpu_funcs.vh`, and a
microcore has all 32 registers.

### SKIP Pseudo-Instruction

The assembler provides `SKIP.cc` as a convenient mnemonic for
`EXT.SKIP + BR.cc`.  Instead of branching to a target, SKIP conditionally
skips the next instruction:

```asm
CMPI R4, 0         ; compare R4 to 0
SKIP.EQ            ; if equal, skip the next instruction
ADDI R4, 1         ; this runs only if R4 ≠ 0
```

SKIP is 2 bytes: `F6` prefix + `3c` (BR family with condition code).

A taken SKIP advances past the whole next instruction: its modifier prefix,
if it has one, and its body at the length that modifier gives it when the
body runs. Skipping `EXT.IMM64 + LDI` advances eleven bytes, another SKIP
two, `EXT.ETALU` + an RROT-form MEX without its control byte, and REX + a
body one more than the body. A second prefix, or an unassigned byte (`FD`,
`FD`–`FF`), after a prefix ends a two-byte encoding, where execution traps;
an unassigned byte alone is one byte. A SKIP whose condition is false
advances past nothing. The RTL's two cores, the emulator and its native
engine size the skipped instruction by this rule; `tests/test_skip_lengths.py`
checks every prefix before every body length.

### EXT.STRING — Forth-Aware String Engine (F9)

Self-contained 3-byte instruction for block memory operations commonly
used in Forth (CMOVE, CMOVE>, FILL, COMPARE, SEARCH).

**Encoding:** `F9 <sub-op> <reg-byte>`

- `F9` — EXT.STRING prefix (family 0xF, nibble 9)
- `<sub-op>` — operation selector (1 byte)
- `<reg-byte>` — `[Rd:4][Rs:4]` register pair

With a REX prefix, Rd and Rs extend to R16–R31 (4-byte instruction).

| Sub-op | Mnemonic | Operation |
|--------|----------|-----------|
| `0x00` | **CMOVE** Rd, Rs | Forward block copy: copy R0 bytes from M[Rs] → M[Rd]. Advances both pointers; R0 ← 0. |
| `0x01` | **CMOVE>** Rd, Rs | Backward block copy: same as CMOVE but copies high-to-low (safe for overlapping dst > src). |
| `0x02` | **BFILL** Rd, Rn | Fill Rn bytes at M[Rd] with D[7:0]. Rd advances; Rn ← 0. |
| `0x03` | **BCOMP** Rd, Rs | Compare R0 bytes at M[Rd] vs M[Rs]. Sets Z=1 if equal, Z=0,G=(dst>src) at first mismatch. R0 ← remaining count. |
| `0x04` | **BSRCH** Rd, Rs | Search R0 bytes at M[Rd] for D[7:0]. Z=1 if found; Rs ← offset of match; Rd → match address. |

**Register conventions:**
- R0 is the implicit length register for CMOVE, CMOVE>, BCOMP, BSRCH.
- BFILL uses the Rs-field register as its length (Rn).
- D[7:0] (the 1802-heritage D accumulator) supplies the fill/search byte.
- All operations advance Rd (and Rs for copy/compare) by the number of bytes processed.

**Cycle counts:** CMOVE/CMOVE> = 2N+2, BFILL = N+2, BCOMP = up to 2N+2, BSRCH = up to N+2.

**Micro-cores:** EXT.STRING traps to IVEC_ILLEGAL_OP on micro-cores (they lack the string FSM).

### EXT.DICT — Dictionary Search Engine (FA)

Self-contained 3-byte instructions for the per-core Forth positive-binding
cache.

**Encoding:** `FA <sub-op> <reg-byte>`

- `FA` — EXT.DICT prefix
- `<sub-op>` — operation selector
- `<reg-byte>` — `[Rd:4][Rs:4]`; canonical zero for `DCLR`

| Sub-op | Mnemonic | Operation |
|--------|----------|-----------|
| `0x00` | **DFIND** Rd, Rs | Look up the counted name at Rs; on hit set Rd to its binding and Z=1, otherwise Rd=0 and Z=0. |
| `0x01` | **DINS** Rd, Rs | Demand-fill or update the name with binding Rd; replace deterministically if the set is full; Z=1,V=0. |
| `0x02` | **DDEL** Rs | Invalidate a matching line; Z reports whether one was found. |
| `0x03` | **DCLR** | Invalidate every line and reset all replacement cursors. Canonical encoding is `FA 03 00`. |
| `0x04` | **DUPD** Rd, Rs | Update a matching line only; never allocate or move the cursor; Z reports whether one was found and V=0. |
| `0x05`–`0x0F` | *(reserved)* | Trap as `ILLEGAL_OP`. |

Names are counted strings limited to 31 bytes and hashed with uppercase
FNV-1a32. The cache is 256 sets by four ways; the low eight hash bits select a
set. Each set has a two-bit cursor. A matching DINS updates in place without
moving the cursor; otherwise the lowest invalid way is filled and the cursor
moves past it; otherwise the cursor-selected way is replaced and the cursor
advances modulo four. DFIND, DUPD, and DDEL never move the cursor. Reset and
DCLR set every cursor to zero.

`DINS` is a core-local demand fill. `DUPD` is the definition-publication
operation and is the only insert-like operation broadcast to peer full cores;
peers update matches but do not allocate. Micro-cores trap every EXT.DICT
sub-op. See [`dictionary-acceleration.md`](dictionary-acceleration.md) for the
BIOS side index, rollback rules, measured sizing, and deferred RTL coherence
requirements.

### EXT.CRYPTO — Core Crypto ISA (FB)

Self-contained 2–3 byte instructions for CRC, SHA-2, and Field ALU operations.
Full cores hold CRC state per core; micro-core clusters share an ISA engine
behind a hardware transaction lock. No removed CRC MMIO device is involved.

**Encoding:** `FB <sub-op> [<reg-byte> | <imm8>]`

- `FB` — EXT.CRYPTO prefix (family 0xF, nibble B)
- `<sub-op>` — operation selector (1 byte)
- `<reg-byte>` — `[Rd:4][Rs:4]` register pair, when the operation uses registers
- `<imm8>` — unsigned 8-bit immediate, when the operation uses an immediate

With a REX prefix, Rd and Rs extend to R16–R31 (4-byte instruction).

#### Implemented CRC Sub-Operations (sub-op 0x00–0x06)

| Sub-op | Mnemonic | Bytes | Operation |
|--------|----------|-------|-----------|
| `0x00` | **CRC.INIT** | 2 | Reset CRC_ACC to the selected mode's all-ones initial value. |
| `0x01` | **CRC.B Rd, Rs** | 3 | Feed `Rs[7:0]`; write the running accumulator to Rd. |
| `0x02` | **CRC.Q Rd, Rs** | 3 | Feed eight bytes from Rs, least-significant byte first; write the running accumulator to Rd. |
| `0x03` | **CRC.FIN Rd, Rs** | 3 | Apply the mode's XOR-out to CRC_ACC and Rd atomically. Rs is ignored. |
| `0x04` | **CRC.MODE imm8** | 3 | Select complete mode 0, 1, 2, 4, 5, or 6. Any other complete imm8 value selects mode 0. |
| `0x05` | **CRC.SEED Rd, Rs** | 3 | Load CRC_ACC from Rs and copy the stored value to Rd. The 32-bit modes retain and zero-extend `Rs[31:0]`; the 64-bit modes retain all 64 bits. |
| `0x06` | **CRC.FINRAW Rd, Rs** | 3 | Copy the mode-width raw accumulator to CRC_ACC and Rd without XOR-out or bit reversal. Rs is ignored. |
| `0x07`–`0x0F` | *(reserved)* | 2 | Trap as `ILLEGAL_OP`. |

Modes 0, 1, and 2 process each byte most-significant-bit first. Modes 4, 5,
and 6 use the corresponding reciprocal polynomial and a real
least-significant-bit-first right-shifting recurrence. `CRC.Q` always consumes
the register's least-significant byte first, matching ascending addresses
after a little-endian load.

| Mode | Parameterization | Direction | Width | Datapath polynomial | `"123456789"` finalized | Raw |
|------|------------------|-----------|-------|---------------------|--------------------------|-----|
| 0 | CRC-32/BZIP2 | MSB-first | 32 | `0x04C11DB7` | `0xFC891918` | `0x0376E6E7` |
| 1 | Castagnoli, non-reflected | MSB-first | 32 | `0x1EDC6F41` | `0x05440F15` | `0xFABB_F0EA` |
| 2 | CRC-64/WE | MSB-first | 64 | `0x42F0E1EBA9EA3693` | `0x62EC59E3F1A4F00A` | `0x9D13A61C0E5B0FF5` |
| 4 | CRC-32/ISO-HDLC | LSB-first | 32 | `0xEDB88320` | `0xCBF43926` | `0x340BC6D9` |
| 5 | CRC-32C | LSB-first | 32 | `0x82F63B78` | `0xE3069283` | `0x1CF96D7C` |
| 6 | CRC-64/XZ | LSB-first | 64 | `0xC96C5795D7870F42` | `0x995DC9BBDF1939FA` | `0x66A2364420E6C605` |

Every mode uses an all-ones initial value and an all-ones `CRC.FIN` XOR-out
at its width. `CRC.FINRAW` omits the XOR-out. Every write-producing operation
in a 32-bit mode clears the high half of CRC_ACC and Rd.

Full cores keep CRC state per core. `CRC.MODE`, `CRC.INIT`, and `CRC.SEED`
acquire or retain the owning transaction on a micro-core cluster's shared
engine. While another micro-core owns that transaction, CRC instructions
stall and retry. `CRC.FIN` and `CRC.FINRAW` update CRC_ACC and Rd and release
ownership in the same engine grant. An unlocked `CRC.B`, `CRC.Q`, or final
operation remains available to low-level code; the checked BIOS surface
provides transaction-lifetime enforcement for ordinary callers.

Ownership is a deliberate lifetime rule, not exception unwinding: the owner
must eventually execute one of the final operations before another micro-core
can acquire the engine. A hardware trap or software `THROW` does not release
the lock. The same owner may resume, reinitialize, and finalize the
transaction; resetting or disabling the cluster also clears CRC state and
ownership. Resetting an individual micro-core cancels any operation admitted
for that caller without completion or writeback, preserves CRC state committed
by earlier operations, and releases the lock when that caller owned it.

CSR `0x80` reads CRC_ACC and CSR `0x81` reads CRC_MODE. On full cores both
CSRs are writable; a CRC_MODE write accepts only the complete values 0, 1,
2, 4, 5, or 6, and canonicalizes every other 64-bit value to mode 0. On micro-cores
the reads expose cluster-shared state and writes to either CRC CSR are
ignored; use the CRC instructions to mutate shared state.

#### SHA-2 Sub-Operations (sub-op 0x10–0x16)

| Sub-op | Mnemonic | Operation |
|--------|----------|-----------|
| `0x10` | **SHA.INIT** imm8 | Initialise SHA-2 engine. imm8 selects mode: 0=SHA-256, 1=SHA-384, 2=SHA-512. Resets hash state, block buffer, and message length. |
| `0x11` | **SHA.ROUND** | Compress the complete block at TSRC0: 64 bytes for SHA-256, 128 bytes for SHA-384/512, read as big-endian words. Sets Z; SHA_MSGLEN is unchanged. |
| `0x12` | **SHA.PAD** | Write FIPS-180 padding for the partial block whose byte offset is R0 modulo the block size. C reports whether two blocks are required. |
| `0x13` | **SHA.DIN Rd, Rs** | Store byte Rs[7:0] at M[TSRC0 + R0] and add 8 to SHA_MSGLEN. When R0 + 1 reaches the active mode's block size, counted without a wrap, compress the block as SHA.ROUND does and set R0 to 0; otherwise advance R0. Copy R0 to Rd. |
| `0x14` | **SHA.DOUT Rd, Rs** | Read digest word H[Rs & 7] into Rd (32 significant bits for SHA-256, 64 for SHA-384/512). |
| `0x15` | **SHA.FINAL** | Apply FIPS-180 padding and run final compression. The digest remains available to SHA.DOUT and micro-cluster ownership remains held. |
| `0x16` | **SHA.RELEASE** | End the current micro-cluster SHA transaction without changing SHA or register state. On a full core this ownership-only instruction is a one-cycle no-op. |
| `0x17`–`0x1F` | *(reserved)* | Trap as `ILLEGAL_OP`. |

**SHA block buffer:** The engine uses TSRC0 (CSR 0x16) as a pointer to a
mode-sized scratch buffer in RAM—64 bytes for SHA-256 and 128 bytes for
SHA-384/512—and R0 as the current block offset counter. SHA-256 packs two
32-bit digest words into each ACC0–ACC3 register. SHA-384/512 stores H0–H3
in ACC0–ACC3 and H4–H7 in R16–R19.

Full cores have no SHA ownership arbitration, so `SHA.RELEASE` changes
nothing. On a micro-cluster, `SHA.INIT` acquires the shared SHA engine and
every SHA instruction from a nonowner stalls and retries while it is held.
`SHA.FINAL` deliberately retains ownership so the owner can perform DOUT,
zeroization, and caller-state restoration without an interleaving core.
Bare `SHA.RELEASE` is the sole release operation; an unlocked release is
idempotent. A trap or software unwind does not release ownership.

**SHA CSRs:**

| CSR | Name | Description |
|-----|------|-------------|
| `0x82` | SHA_MODE | 0=SHA-256, 1=SHA-384, 2=SHA-512 |
| `0x83` | SHA_MSGLEN | Message length in bits (low 64) |
| `0x84` | SHA_MSGLEN_HI | Message length in bits (high 64, SHA-512 only) |

**Cycle counts:** CRC operations take one engine cycle on full cores.
Micro-cores add cluster arbitration latency and can wait behind the current
transaction owner. SHA.DIN = 1 cycle (+ ~64 cycles when a full block triggers
compression; ~80 in SHA-384/512 mode). SHA.FINAL = ~64–83 cycles.
SHA.DOUT and SHA.RELEASE = 1 cycle.

The assembler, Python execution model, native C++ execution/scheduler, and
RTL decode and cluster-lock paths implement this `SHA.RELEASE` contract.

#### Field ALU Sub-Operations (sub-op 0x20–0x2D)

All Field ALU operands and results are 256-bit, stored in ACC0–ACC3 (CSRs
0x19–0x1C). Operand B is read as four ascending little-endian qwords from
M[TSRC0]. Raw high halves are written as four ascending qwords to M[TDST].

| Sub-op | Mnemonic | Bytes | Cycles | Operation |
|--------|----------|-------|--------|-----------|
| `0x20` | **GF.ADD** | 2 | 1 | One-subtraction selected-prime addition; `(ACC + B) mod p` for canonical inputs |
| `0x21` | **GF.SUB** | 2 | 1 | Selected-prime subtract/compensate; `(ACC − B) mod p` for canonical inputs |
| `0x22` | **GF.MUL** | 2 | 1–4 | `ACC ← (ACC × M[TSRC0]) mod p` (1 cy built-in, 4 cy REDC). |
| `0x23` | **GF.SQR** | 2 | 1–4 | `ACC ← ACC² mod p` |
| `0x24` | **GF.INV** | 2 | ~767 | `ACC ← ACC^(p−2) mod p` (Fermat's little theorem) |
| `0x25` | **GF.POW** | 2 | ~767 | `ACC ← ACC^(M[TSRC0]) mod p` (binary method) |
| `0x26` | **GF.MULR** | 2 | 1 | Raw 256×256→512: `{M[TDST], ACC} ← ACC × M[TSRC0]` |
| `0x27` | **GF.MAC** | 2 | 1–4 | One-subtraction add of previous-low to the selected product |
| `0x28` | **GF.MACR** | 2 | 1 | Raw MAC: `{M[TDST], ACC} ← (prev_512 + ACC × M[TSRC0]) mod 2^512` |
| `0x29` | **GF.CMOV Rd** | 3 | 1 | If `R[d] ≠ 0`: `ACC ← M[TSRC0]`; else unchanged. Constant-time. |
| `0x2A` | **GF.CEQ** | 2 | 1 | Constant-time equality: `ACC ← (ACC == M[TSRC0]) ? 1 : 0`, sets Z flag. |
| `0x2B` | **GF.PRIME imm8** | 3 | 1 | Select prime: 0=Curve25519, 1=secp256k1, 2=P-256, 3=custom. |
| `0x2C` | **GF.LDPRIME** | 2 | 1 | Load custom prime: `p ← ACC`, `p_inv ← M[TSRC0]`. For Montgomery REDC. |
| `0x2D` | **GF.X25519** | 2 | ~4335 | Full X25519 scalar multiply (RFC 7748). Scalar from ACC, u from M[TSRC0]. |
| `0x2E`–`0x2F` | *(reserved)* | | | |

**Field ALU CSRs:**

| CSR | Name | Description |
|-----|------|-------------|
| `0x85` | GF_PRIME_SEL | Active prime: 0=Curve25519, 1=secp256k1, 2=P-256, 3=custom |

**Primes:** selectors 0–2 name Curve25519, secp256k1, and NIST P-256.
Selector 3 names the custom value latched by GF.LDPRIME; native C++ and the
Python model fall back to Curve25519 when that value is zero. GF.LDPRIME does
not change the selector or validate `p`/`p_inv`. Montgomery REDC is enabled
only for selector 3 with nonzero `p_inv`, and only for GF.MUL, GF.SQR, and the
product portion of GF.MAC. GF.INV and GF.POW use ordinary residues.

The portable arithmetic domain is canonical inputs and a valid prime/custom
Montgomery tuple. ADD/SUB behavior outside it differs among native C++, Python,
and standalone RTL. Native C++ can retain hidden upper previous-low limbs after
noncanonical ADD/SUB, and its current GF.MACR misses a low-to-high carry; the
Python model and standalone RTL implement the wrapped 512-bit raw result.
Standalone RTL also lacks the custom-zero fallback. These are implementation
defects/discrepancies, not additional ISA results.

**Flags:** raw GF.CEQ sets Z; the other raw Field operations do not. The BIOS
`FCEQ` wrapper subsequently runs flag-writing address increments while storing
ACC, so it exposes only its 256-bit 1/0 memory result. Constant-time wording
describes the intended hardware datapath, not host emulator/simulator timing.

**Integration:** the standalone Field leaf is not wired into the current
full-core dispatch, and the microcore/cluster path does not currently provide
a complete Field execution route. CRC remains available through the
cluster-shared engine described above; other EXT.CRYPTO availability is
implementation-specific.

### EXT.FP — Scalar Floating-Point Engine (FC)

> **Implementation status:** defined in `docs/floating-point.md` §8–§10 and
> implemented in every backend.  The unassigned `FD` and `FE` and the
> permanently illegal `FF` trap as `ILLEGAL_OP`.

Self-contained scalar IEEE 754 binary32/binary64 instructions operating on
raw values in the 64-bit GPRs.  There is no separate floating-point register
file.

**Encoding:** `FC <op> <reg-byte> [T]`

- `<op>` — `[7:6]` format: `00` = S (binary32, low 32 bits of the register),
  `01` = D (binary64); `10`/`11` reserved.  `[5:0]` operation.
- `<reg-byte>` — `[Rd:4][Rs:4]`; a REX prefix extends Rd and Rs as for
  EXT.STRING.
- `T` — present only for FMA and FMS: `[7:5]` zero, `[4:0]` Rt.

| `op[5:0]` | Mnemonic | Operation |
|---|---|---|
| `0x00`–`0x04` | **FADD, FSUB, FMUL, FDIV** Rd, Rs; **FSQRT** Rd, Rs | `Rd ← Rd op Rs`; FSQRT `Rd ← √Rs` |
| `0x05`, `0x06` | **FMIN, FMAX** Rd, Rs | NaN-propagating minimum/maximum, −0 < +0 |
| `0x07` | **FMA** Rd, Rs, Rt | `Rd ← Rs × Rt + Rd`, one rounding |
| `0x08` | **FMS** Rd, Rs, Rt | `Rd ← Rd − Rs × Rt`, one rounding |
| `0x10` | **FCMP** Rd, Rs | Set Z/N/G/V; no register write |
| `0x11`–`0x13` | **FEQ, FLT, FLE** Rd, Rs | `Rd ← −1` if true, else 0 |
| `0x14` | **FCLASS** Rd, Rs | One-hot class mask of Rs |
| `0x20`–`0x27` | **FRND.rm** Rd, Rs | Round to integral value |
| `0x28`–`0x2F` | **FCVT.L.rm** Rd, Rs | Float → signed int64, saturating |
| `0x30`–`0x37` | **FCVT.LU.rm** Rd, Rs | Float → unsigned int64, saturating |
| `0x38`, `0x39` | **FCVT.f.L, FCVT.f.LU** Rd, Rs | Signed/unsigned int64 → float |
| `0x3A` | **FCVT.f.F** Rd, Rs | Convert from the other of S/D |
| `0x3B`, `0x3C` | **FCVT.H.f, FCVT.f.H** Rd, Rs | To/from binary16 bits |
| `0x3D`, `0x3E` | **FCVT.B.f, FCVT.f.B** Rd, Rs | To/from bfloat16 bits |
| others | *(reserved)* | Trap as `ILLEGAL_OP` |

In `rm` forms, `op[2:0]` selects 0 RNE, 1 RTZ, 2 RDN, 3 RUP, 4 RMM, or 7
dynamic (`FPCSR.RM`); 5 and 6 trap.  Other rounding operations use
`FPCSR.RM`.  Every NaN result is the canonical quiet NaN; exceptions set the
sticky flags in `FPCSR` (CSR `0x0D`) and never trap.  An S result writes zero
to bits `[63:32]`.

**Micro-cores:** execute EXT.FP through one cluster-shared FP unit, reached
through a request port like MUL/DIV's, with the same +3-cycle admission
cost.  Each micro-core keeps its own `FPCSR`.

**Cycle counts:** base 1 plus 3 for arithmetic, FMA, rounding, and
conversions, or plus 1 for min/max, compares, and FCLASS.  FDIV and FSQRT
add 15 cycles on S and 30 on D, whatever the operands.

---

## Condition Codes

Used by BR, LBR, and SKIP families.  The condition code is encoded in the
low nibble of the opcode byte.

| Code | Value | Mnemonic | Condition |
|------|-------|----------|-----------|
| 0x0 | AL | **Always** | Unconditional |
| 0x1 | EQ | **Equal** | Z = 1 |
| 0x2 | NE | **Not Equal** | Z = 0 |
| 0x3 | CS | **Carry Set** | C = 1 |
| 0x4 | CC | **Carry Clear** | C = 0 |
| 0x5 | MI | **Minus** | N = 1 (negative) |
| 0x6 | PL | **Plus** | N = 0 (positive/zero) |
| 0x7 | VS | **Overflow Set** | V = 1 |
| 0x8 | VC | **Overflow Clear** | V = 0 |
| 0x9 | GT | **Greater Than** | G = 1 (unsigned, set by CMP) |
| 0xA | LE | **Less/Equal** | G = 0 |
| 0xB | BQ | **Branch if Q** | Q = 1 |
| 0xC | BNQ | **Branch if Not Q** | Q = 0 |
| 0xD | SAT | **Saturation** | S = 1 |
| 0xE | EF | **External Flags** | Any EF ≠ 0 |
| 0xF | NV | **Never** | Always false (useful as NOP) |

After `FCMP`, EQ/NE, GT, MI (less), PL (not less), and VS/VC (unordered)
read as their names say.  LE tests only G = 0 and is therefore also taken
when the operands are unordered; test VS first or use `FLE`.

---

## CSR Register Map

| Addr | Name | Width | R/W | Description |
|------|------|-------|-----|-------------|
| `0x00` | **FLAGS** | 8 | RW | Packed flags register (see Flags section) |
| `0x01` | **PSEL** | 5 | RW | Program counter register selector (0–31) |
| `0x02` | **XSEL** | 5 | RW | Data pointer register selector (0–31) |
| `0x03` | **SPSEL** | 5 | RW | Stack pointer register selector (0–31) |
| `0x04` | **IVT_BASE** | 64 | RW | Interrupt vector table base address |
| `0x05` | **D** | 8 | RW | 1802 D accumulator |
| `0x06` | **DF** | 1 | RW | DF flag (alias for Carry) |
| `0x07` | **Q** | 1 | RW | Q flip-flop |
| `0x08` | **T** | 16 | RW | T register: `{3'b0, XSEL[4:0], 3'b0, PSEL[4:0]}` |
| `0x09` | **IE** | 1 | RW | Interrupt enable (alias for I flag) |
| `0x0A` | **PRIV** | 1 | RW | Privilege level: 0=supervisor, 1=user.  Write is **supervisor-only**. |
| `0x0B` | **MPU_BASE** | 64 | RW | MPU base address (inclusive).  Write is **supervisor-only**. |
| `0x0C` | **MPU_LIMIT** | 64 | RW | MPU limit address (exclusive).  Write is **supervisor-only**. |
| `0x0D` | **FPCSR** | 9 | RW | Scalar FP rounding mode `[2:0]` and sticky flags NX UF OF DZ NV `[8:4]` (`docs/floating-point.md` §9) |
| | | | | |
| `0x10` | **SB** | 4 | RW | Tile bank selector |
| `0x11` | **SR** | 20 | RW | Tile row cursor |
| `0x12` | **SC** | 20 | RW | Tile column cursor |
| `0x13` | **SW** | 20 | RW | Tile stride width (default 1) |
| `0x14` | **TMODE** | 8 | RW | Tile element mode: EW `[3:0]`, signed `[4]`, saturate `[5]`, rounding `[6]`; bit 7 and higher bits read zero |
| `0x15` | **TCTRL** | 8 | RW | Tile control: `ACC_ACC [0]`, `ACC_ZERO [1]`; higher bits read zero |
| `0x16` | **TSRC0** | 64 | RW | Tile source 0 address |
| `0x17` | **TSRC1** | 64 | RW | Tile source 1 address |
| `0x18` | **TDST** | 64 | RW | Tile destination address |
| `0x19` | **ACC0** | 64 | RW | Accumulator bits 63:0 |
| `0x1A` | **ACC1** | 64 | RW | Accumulator bits 127:64 |
| `0x1B` | **ACC2** | 64 | RW | Accumulator bits 191:128 |
| `0x1C` | **ACC3** | 64 | RW | Accumulator bits 255:192 |
| `0x1D` | **TACC_STATUS** | 64 | R | Caller-relative ownership and physical TACC state |
| `0x1E` | **TACC_CTL** | 64 | W / R0 | Supervisor bit 0 pulses `FORCE_RELEASE`; reads return zero |
| | | | | |
| `0x20` | **COREID** | 64 | R | Core ID (0..N−1, multicore) |
| `0x21` | **NCORES** | 64 | R | Total number of cores |
| `0x22` | **MBOX** | 64 | RW | Read: pending IPI mask; Write: send IPI to core N |
| `0x23` | **IPIACK** | 64 | W | Acknowledge IPI from core N |
| `0x24` | **IVEC_ID** | 8 | RW | Last interrupt/trap vector ID |
| `0x25` | **TRAP_ADDR** | 64 | R | Faulting address (bus fault, MPU fault, or out-of-bounds stack pointer) |
| `0x26` | **WAKE_MS** | 64 | RW | Full cores: RTC uptime in ms at which `IDL` ends; 0 disables. Micro-cores read 0 and ignore writes. |
| `0x27` | **DS_FLOOR** | 64 | RW | Full cores: lowest value `R[DSSEL]` may take (inclusive, reset 0). Write is **supervisor-only**. Micro-cores read 0 and ignore writes. |
| `0x28` | **DS_TOP** | 64 | RW | Full cores: highest value `R[DSSEL]` may take (inclusive, reset `0xFFFF_FFFF_FFFF_FFFF`). Write is **supervisor-only**. Micro-cores read 0 and ignore writes. |
| `0x29` | **RS_FLOOR** | 64 | RW | Full cores: lowest value `R[SPSEL]` may take (inclusive, reset 0). Write is **supervisor-only**. Micro-cores read 0 and ignore writes. |
| `0x2A` | **RS_TOP** | 64 | RW | Full cores: highest value `R[SPSEL]` may take (inclusive, reset `0xFFFF_FFFF_FFFF_FFFF`). Write is **supervisor-only**. Micro-cores read 0 and ignore writes. |
| `0x2B` | **STK_STATUS** | 5 | R | Full cores: last stack-fault cause `[3:0]` (`[0]` DS<floor, `[1]` DS>top, `[2]` RS<floor, `[3]` RS>top) and `[4]` ACTIVE. Micro-cores read 0. |
| `0x2C` | **DSSEL** | 5 | RW | Full cores: data-stack register selector (0–31, reset 14). Write is **supervisor-only**. Micro-cores read 0 and ignore writes. |
| | | | | |
| `0x30` | **MEGAPAD_SZ** | 64 | R | Memory size (returns 0) |
| `0x31` | **CPUID** | 64 | R | CPU ID: `0x4D503634_00010000` ("MP64" v1.0) |
| | | | | |
| `0x40` | **TSTRIDE_R** | 64 | RW | Row stride in bytes (2D tile addressing) |
| `0x41` | **TSTRIDE_C** | 64 | RW | Column stride in bytes |
| `0x42` | **TTILE_H** | 64 | RW | Tile height in rows (1–8) |
| `0x43` | **TTILE_W** | 64 | RW | Tile width in bytes per row (1–64) |
| | | | | |
| `0x60` | **BIST_CMD** | 64 | RW | Memory BIST: 0=idle, 1=full, 2=quick |
| `0x61` | **BIST_STATUS** | 64 | R | BIST result: 0=idle, 1=running, 2=pass, 3=fail |
| `0x62` | **BIST_FAIL_ADDR** | 64 | R | First failing address (if status=fail) |
| `0x63` | **BIST_FAIL_DATA** | 64 | R | Expected vs actual data at failing address |
| `0x64` | **TILE_SELFTEST** | 64 | RW | Write 1 to start; read: 0=idle, 1=running, 2=pass, 3=fail |
| `0x65` | **TILE_ST_DETAIL** | 64 | R | Which sub-test failed (bitmask) |
| `0x68` | **PERF_CYCLES** | 64 | R | Total core clock cycles since reset |
| `0x69` | **PERF_STALLS** | 64 | R | Cycles spent waiting for bus/memory |
| `0x6A` | **PERF_TILE_OPS** | 64 | R | Total MEX instructions completed |
| `0x6B` | **PERF_EXTMEM** | 64 | R | 64-bit external memory transfers |
| `0x6C` | **PERF_CTRL** | 64 | RW | Bit 0: enable counting, Bit 1: reset all |
| `0x6D` | **CL_PRIV** | 1 | RW cluster | Shared privilege state for the caller's micro-core cluster |
| `0x6E` | **CL_MPU_BASE** | 64 | RW cluster | Shared cluster MPU lower bound (inclusive) |
| `0x6F` | **CL_MPU_LIMIT** | 64 | RW cluster | Shared cluster MPU upper bound (exclusive) |
| `0x70` | **ICACHE_CTRL** | 64 | RW | Bit 0: enable, Bit 1: invalidate all (auto-clear) |
| `0x71` | **ICACHE_HITS** | 64 | R | I-cache hit counter (since last invalidate) |
| `0x72` | **ICACHE_MISSES** | 64 | R | I-cache miss counter (since last invalidate) |
| `0x73` | **CL_IVTBASE** | 64 | RW cluster | Shared interrupt-vector base for the caller's micro-core cluster; aliased with `IVTBASE` (`0x04`) across all micro-cores in the cluster |
| `0x74` | **BARRIER_ARRIVE** | N | RW cluster | Read the N-bit arrival mask; a write marks the calling micro-core as arrived regardless of data (clears any latched `BARRIER_STATUS` bit 8 from the previous round) |
| `0x75` | **BARRIER_STATUS** | 64 | R cluster | Bits `[N-1:0]` = current arrival mask; bit 8 (`0x100`) = latched `barrier_done`, set when all N micro-cores have arrived and held until the next `BARRIER_ARRIVE` write or cluster reset |
| | | | | |
| `0x80` | **CRC_ACC** | 64 | RW full / R micro | Running or finalized CRC accumulator; micro-core writes are ignored |
| `0x81` | **CRC_MODE** | 64 | RW full / R micro | 0/1/2/4/5/6 select a complete CRC mode; every other complete value becomes 0 on full-core writes, and micro-core writes are ignored |
| `0x82` | **SHA_MODE** | 8 | RW | SHA-2 mode: 0=SHA-256, 1=SHA-384, 2=SHA-512 |
| `0x83` | **SHA_MSGLEN** | 64 | RW | SHA-2 message length (low 64 bits, for padding) |
| `0x84` | **SHA_MSGLEN_HI** | 64 | RW | SHA-2 message length (high 64 bits, SHA-512 only) |
| `0x85` | **GF_PRIME_SEL** | 8 | RW | Field ALU prime selector (0–3) |

---

## Interrupt Vector Table

The IVT is an array of 64-bit handler addresses in memory, starting at
`IVT_BASE`.  Each entry is 8 bytes.

| Vector | ID | Name | Trigger |
|--------|----|------|---------|
| 0 | `IVEC_RESET` | Reset | Hardware/software reset |
| 1 | `IVEC_NMI` | NMI | Non-maskable interrupt |
| 2 | `IVEC_ILLEGAL_OP` | Illegal Opcode | Undefined instruction, the permanently illegal `FF`, double EXT |
| 3 | `IVEC_ALIGN_FAULT` | Alignment Fault | Misaligned memory access |
| 4 | `IVEC_DIV_ZERO` | Division by Zero | DIV/UDIV/MOD/UMOD with Rs=0 |
| 5 | `IVEC_BUS_FAULT` | Bus Fault | Synchronous response error for an access beyond RAM/MMIO bounds or an unmapped/timeout MMIO access; the fabric sentinel is suppressed before architectural publication |
| 6 | `IVEC_SW_TRAP` | Software Trap | TRAP instruction |
| 7 | `IVEC_TIMER` | Timer | Timer compare-match (when IE=1 and the timer IRQ is enabled) |
| 8 | `IVEC_IPI` | IPI | Inter-processor interrupt (when IE=1) |
| 9 | `IVEC_UART` | UART | Core 0 only: UART RX data available (when IE=1 and the UART RX IRQ is enabled) |
| 10 | `IVEC_NIC` | NIC | Core 0 only: NIC RX frame pending (when IE=1 and the NIC RX IRQ is enabled) |
| 11 | `IVEC_STACK_FAULT` | Stack Fault | Full cores: `R[DSSEL]` or `R[SPSEL]` changed and lies outside `[FLOOR, TOP]` |
| … | | | *(vectors 12–14 reserved)* |
| 15 | `IVEC_PRIV_FAULT` | Privilege Fault | User-mode code executed a supervisor-only instruction, wrote a protected CSR, or triggered an MPU violation (access outside [MPU_BASE, MPU_LIMIT) or to HBW) |

### Memory Protection Unit (MPU)

The MPU enforces address-range checks on **user-mode data accesses** (loads
and stores).  It is controlled by two supervisor-only CSRs:

| CSR | Description |
|-----|-------------|
| `MPU_BASE` (0x0B) | Lower bound of the allowed address window (inclusive) |
| `MPU_LIMIT` (0x0C) | Upper bound of the allowed address window (exclusive) |

**Rules** (evaluated only when `PRIV == 1`, i.e. user mode):

1. **MMIO** (`addr[63:32] == 0xFFFF_FF00`) — always allowed (device I/O is
   mediated by the kernel via port words).
2. **HBW** (High Block Window, `addr[31:20] >= 0xFFD` with `addr[63:32] == 0`)
   — always blocked for user mode regardless of MPU window.
3. **RAM** — allowed only if `MPU_BASE <= addr < MPU_LIMIT` (when
   `MPU_LIMIT > MPU_BASE`; if `MPU_LIMIT <= MPU_BASE` the MPU window is
   disabled and all RAM is accessible).

A violation fires `IVEC_PRIV_FAULT` (vector 15) with the faulting address
saved in `TRAP_ADDR`.  Supervisor mode (`PRIV == 0`) is never checked —
all addresses are accessible.

Micro-cores use cluster-shared `CL_PRIV`, `CL_MPU_BASE`, and `CL_MPU_LIMIT`
state in both the RTL and the emulator. Scalar accesses always permit MMIO and
cluster-local scratchpad (which supports byte, halfword, word, and doubleword
lanes identically across backends), block HBW in user mode, and otherwise
enforce the half-open cluster window `[CL_MPU_BASE, CL_MPU_LIMIT)` when
`CL_PRIV = 1` and `CL_MPU_LIMIT > CL_MPU_BASE`. A violation traps
`IVEC_PRIV_FAULT` (vector 15) and returns `CL_PRIV` to supervisor mode (`0`)
before pushing the trap frame. Full cores do not own that cluster domain:
full-core CSR reads return zero and writes are ignored.

### Stack Bounds

A full core checks two stack pointers: `R[DSSEL]`, the data stack (`DSSEL`
resets to 14), and `R[SPSEL]`, the return stack that `CALL.L`, `RET.L`, traps
and `RTI` use. A pointer lies inside its bounds when `FLOOR <= pointer <= TOP`,
compared unsigned. Both bounds are inclusive, so an empty stack (at `TOP`) and
a full one (at `FLOOR`) are both inside.

At each instruction boundary, after an instruction retires (and after any trap
or interrupt entry, before the handler's first instruction) and before the next
instruction or any interrupt, the core compares `R[DSSEL]` and `R[SPSEL]` with
their values at the previous boundary. A pointer that changed and lies outside
its bounds raises `IVEC_STACK_FAULT` (vector 11) ahead of any interrupt.
Writing `DS_FLOOR`, `DS_TOP`, `RS_FLOOR`, `RS_TOP`, `DSSEL`, or `SPSEL` moves
no general register and raises nothing by itself (writing `DSSEL` or `SPSEL`
refreshes that selector's previous-boundary snapshot from the newly selected
register): the next change to the selected register is checked against the
active bounds.

The instruction that moved the pointer has retired when the fault is taken,
its store included (for example `CALL.L` has already written the return address
at `RS_FLOOR - 8`), so software keeps a reserve of memory below each floor for
that store, the trap frame, and its handler.

At the fault the core:

1. sets `STK_STATUS` bits `[3:0]` to the cause (`[0]` `R[DSSEL] < DS_FLOOR`,
   `[1]` `R[DSSEL] > DS_TOP`, `[2]` `R[SPSEL] < RS_FLOOR`, `[3]`
   `R[SPSEL] > RS_TOP`) and sets bit `[4]` (`ACTIVE`);
2. puts the out-of-bounds pointer in `TRAP_ADDR` (`R[SPSEL]` when both
   crossed);
3. clamps `R[SPSEL]` into `[max(RS_FLOOR - 8, 0), RS_TOP]` before pushing the
   trap frame, so a crossing `CALL.L` preserves its pushed return address at
   `RS_FLOOR - 8` and an underflowed return stack places the trap frame at the
   top of its own region;
4. enters `IVEC_STACK_FAULT` as usual, with the saved PC equal to the address
   after the instruction that moved the pointer.

While `ACTIVE` is set the core takes no stack fault and no interrupt. `ACTIVE`
clears at the first instruction boundary at which both `R[DSSEL]` and
`R[SPSEL]` lie inside their bounds (including the boundary after trap entry if
clamping and pushing the trap frame restored `R[SPSEL]` inside bounds while
`R[DSSEL]` was already inside). The cause bits `[3:0]` remain readable in
`STK_STATUS` until the next stack fault. The reset bounds (`FLOOR = 0`,
`TOP = 0xFFFF_FFFF_FFFF_FFFF`) admit every address. Micro-cores have no stack
bounds: reads of `0x27`–`0x2C` return 0, writes are ignored, and vector 11 is
never raised.

### Waiting with IDL

`IDL` stops fetching until the core has an interrupt request from an enabled
source, or until its wake time passes:

- an IPI to this core;
- the timer compare-match, when the timer's IRQ enable (control bit 1) is set;
- core 0 only: UART receive data, when UART `CONTROL` bit 0 is set;
- core 0 only: a NIC receive-pending latch, when NIC `IRQ_CTRL` bit 0 is set;
- full cores: the RTC uptime reaching a nonzero `WAKE_MS`.

The `I` flag does not affect the wait. With `I` set, the core then takes the
interrupt as usual, and the saved PC is the instruction after `IDL`. With `I`
clear, the core continues with that instruction without vectoring. The
`WAKE_MS` deadline never vectors. This is the RISC-V `WFI` rule with a
per-core deadline: software masks interrupts, enables the requests it wants,
checks its condition, and sleeps with no lost-wakeup window, because every
source is a level that stays asserted until software clears it. `HALT` is
unchanged and ends only by taking an interrupt.

UART and NIC interrupt requests are routed to core 0 only. The timer
compare-match and IPIs reach every core.

### Trap Entry Sequence

When an interrupt or trap fires:

0. *(Vector 11 `IVEC_STACK_FAULT` only)* Clamp `R[SPSEL]` into
   `[max(RS_FLOOR - 8, 0), RS_TOP]` after recording the un-clamped faulting
   pointer in `TRAP_ADDR`
1. `push64(FLAGS | (PRIV << 8))` — save flags with privilege level in bit 8
2. `push64(PC)` — save program counter
3. `IVEC_ID ← vector_number`
4. `PC ← mem64(IVT_BASE + 8 × vector_number)` — jump to handler
5. `IE ← 0` — disable further interrupts
6. `PRIV ← 0` — escalate to supervisor mode

Trap entry also clears the modifier a prefix latched, so a handler's first
instruction never runs under a prefix of the instruction that trapped.

The saved PC depends on where the fault arose:

- A bus fault while fetching any byte of an instruction — its modifier
  prefix, its body, or a byte a taken SKIP reads to size the instruction it
  skips — retires none of the instruction. The saved PC is the address of
  its first byte, the prefix when it has one, so RTI retries the whole
  instruction.
- A fault that arises while the instruction executes, such as a data
  access's bus fault, a division by zero or an illegal encoding, saves the
  address after the complete instruction.
- An interrupt is taken only between instructions, never between a prefix
  and its body, and saves the address of the next instruction.

The RTL's two cores, the emulator and its native engine follow these rules;
`tests/test_fetch_fault_retry.py` and the fetch-fault cases of
`rtl/sim/tb_cpu_micro.v` and `rtl/sim/tb_cpu_smoke.v` check them.

### Return from Interrupt

`RTI` reverses the process:
1. `PC ← pop64()` — restore program counter
2. `qword ← pop64()` — restore flags from bits 7:0, privilege from bit 8
3. `FLAGS ← qword[7:0]` (including IE, so interrupts re-enable)
4. `PRIV ← qword[8]` — restore privilege level

---

## Boot Sequence

On CPU reset:

1. All 32 GPRs set to 0
2. `PSEL ← 3` (PC = R3), `XSEL ← 2`, `SPSEL ← 15`, `DSSEL ← 14` (full cores)
3. Full cores: `DS_FLOOR ← 0`, `DS_TOP ← 0xFFFF_FFFF_FFFF_FFFF`, `RS_FLOOR ← 0`, `RS_TOP ← 0xFFFF_FFFF_FFFF_FFFF`, `STK_STATUS ← 0`
4. All flags cleared (RTL sets `I = 1`)
4. D = 0, Q = 0, T = 0 (16-bit)
5. Tile CSRs reset (SB=SR=SC=0, SW=1, TMODE=TCTRL=0)
6. ACC[0–3] = 0
7. IVT_BASE = 0
8. `PC ← entry_address` (default 0x0000_0000_0000_0000)
9. `R15 ← RAM_size` (stack pointer at top of RAM)
10. `R2 ← RAM_size` (secondary data pointer)
11. Fetch begins at PC
