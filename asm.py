# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""
Megapad-64 Assembler
=====================
Translates assembly text into raw bytecode per docs/isa-reference.md.

Supports:
  - Labels (terminated with ':')
  - All 16 instruction families
  - Immediate literals (decimal, hex with 0x prefix)
  - Comments (';' to end of line)
  - .org, .db, .dw, .dd, .dq directives

Usage:
  from asm import assemble
  bytecode = assemble(source_text)
"""

from __future__ import annotations
import re
from typing import Optional

# ---------------------------------------------------------------------------
#  Condition code names → 4-bit values
# ---------------------------------------------------------------------------
COND_MAP = {
    "al": 0x0, "":   0x0,
    "eq": 0x1, "z":  0x1,
    "ne": 0x2, "nz": 0x2,
    "cs": 0x3, "c":  0x3,
    "cc": 0x4, "nc": 0x4,
    "mi": 0x5,
    "pl": 0x6,
    "vs": 0x7,
    "vc": 0x8,
    "gt": 0x9,
    "le": 0xA,
    "bq": 0xB,
    "bnq": 0xC,
    "sat": 0xD,
    "ef": 0xE,
    "nv": 0xF,
}

# ALU sub-op map (family 0x7)
ALU_SUB = {
    "add": 0x0, "adc": 0x1, "sub": 0x2, "sbb": 0x3,
    "and": 0x4, "or":  0x5, "xor": 0x6, "cmp": 0x7,
    "mov": 0x8, "not": 0x9, "neg": 0xA, "shl": 0xB,
    "shr": 0xC, "sar": 0xD, "rol": 0xE, "ror": 0xF,
}

# MEMALU sub-op map (family 0x8)
MEMALU_SUB = {
    "ldx":    0x0, "or.x":  0x1, "and.x":  0x2, "xor.x":  0x3,
    "add.x":  0x4, "sd.x":  0x5, "shr.d":  0x6, "sm.x":   0x7,
    "adc.x":  0x8, "stxi":  0x9, "shrc.d": 0xA, "stxd.d": 0xB,
    "shl.d":  0xC, "shlc.d":0xD, "irx":    0xE, "ldxa.d": 0xF,
}

# MEM sub-op map (family 0x5)
MEM_SUB = {
    "ldn":   0x0, "lda":   0x1, "ldxr":  0x2, "ldxar": 0x3,
    "str":   0x4, "stxd":  0x5, "ld.b":  0x6, "st.b":  0x7,
    "ld.h":  0x8, "st.h":  0x9, "ld.w":  0xA, "st.w":  0xB,
    "ld.sb": 0xC, "ld.sh": 0xD, "ld.sw": 0xE, "ld.d":  0xF,
}

# MUL/DIV sub-op map (family 0xC)
MULDIV_SUB = {
    "mul":  0x0, "mulh":  0x1, "umul":  0x2, "umulh": 0x3,
    "div":  0x4, "udiv":  0x5, "mod":   0x6, "umod":  0x7,
    # Bitfield ALU (sub-ops 0x8–0xF)
    "popcnt": 0x8, "clz": 0x9, "ctz": 0xA, "bitrev": 0xB,
    "bext": 0xC, "bdep": 0xD, "rori": 0xE, "bswap": 0xF,
}

# EXT.STRING sub-op map (prefix F9)
STRING_SUB = {
    "cmove":  0x00, "cmove>": 0x01, "bfill":  0x02,
    "bcomp":  0x03, "bsrch":  0x04,
}

# EXT.DICT sub-op map (prefix FA)
DICT_SUB = {
    "dfind": 0x00, "dins": 0x01, "ddel": 0x02, "dclr": 0x03,
    "dupd": 0x04,
}

# EXT.CRYPTO sub-op map (prefix FB)
# CRC sub-ops (0x00–0x0F)
CRYPTO_CRC_SUB = {
    "crc.init": 0x00, "crc.b": 0x01, "crc.q": 0x02,
    "crc.fin": 0x03, "crc.mode": 0x04, "crc.seed": 0x05,
    "crc.finraw": 0x06,
}
# SHA-2 sub-ops (0x10–0x1F)
CRYPTO_SHA_SUB = {
    "sha.init": 0x10, "sha.round": 0x11, "sha.pad": 0x12,
    "sha.din": 0x13, "sha.dout": 0x14, "sha.final": 0x15,
    "sha.release": 0x16,
}
# Field ALU sub-ops (0x20–0x2F)
CRYPTO_GF_SUB = {
    "gf.add": 0x20, "gf.sub": 0x21, "gf.mul": 0x22, "gf.sqr": 0x23,
    "gf.inv": 0x24, "gf.pow": 0x25, "gf.mulr": 0x26,
    "gf.mac": 0x27, "gf.macr": 0x28, "gf.cmov": 0x29,
    "gf.ceq": 0x2A, "gf.prime": 0x2B, "gf.ldprime": 0x2C,
    "gf.x25519": 0x2D,
}
# All EXT.CRYPTO mnemonics that take Rd, Rs operands (3-byte: FB sub DR)
CRYPTO_REG_OPS = {"crc.b", "crc.q", "crc.fin", "crc.seed", "crc.finraw",
                  "sha.din", "sha.dout", "gf.cmov"}
# All EXT.CRYPTO mnemonics that take imm8 operand (3-byte: FB sub imm8)
CRYPTO_IMM_OPS = {"crc.mode", "sha.init", "gf.prime"}
# All EXT.CRYPTO mnemonics with no operand (2-byte: FB sub)
CRYPTO_BARE_OPS = {"crc.init", "sha.round", "sha.pad", "sha.final",
                   "sha.release",
                   "gf.add", "gf.sub", "gf.mul", "gf.sqr",
                   "gf.inv", "gf.pow", "gf.mulr",
                   "gf.mac", "gf.macr", "gf.ceq", "gf.ldprime",
                   "gf.x25519"}
# Combined
CRYPTO_SUB = {**CRYPTO_CRC_SUB, **CRYPTO_SHA_SUB, **CRYPTO_GF_SUB}

# EXT.FP operations (prefix FC), docs/floating-point.md §8.3.  Mnemonics
# carry the format: fadd.s, fma.d, frnd.s.rtz, fcvt.l.d.rne, fcvt.s.d, ...
FP_FORMATS = {"s": 0x00, "d": 0x40}
FP_BINARY = {
    "fadd": 0x00, "fsub": 0x01, "fmul": 0x02, "fdiv": 0x03, "fsqrt": 0x04,
    "fmin": 0x05, "fmax": 0x06, "fcmp": 0x10, "feq": 0x11, "flt": 0x12,
    "fle": 0x13, "fclass": 0x14,
}
FP_TERNARY = {"fma": 0x07, "fms": 0x08}
FP_ROUNDING = {"rne": 0, "rtz": 1, "rdn": 2, "rup": 3, "rmm": 4, "dyn": 7}


def _fp_opcode(mnem: str) -> int | None:
    """Return the FC operation byte for an EXT.FP mnemonic, else None."""
    parts = mnem.split(".")
    head = parts[0]
    if head in FP_BINARY or head in FP_TERNARY:
        if len(parts) != 2 or parts[1] not in FP_FORMATS:
            return None
        return FP_FORMATS[parts[1]] | FP_BINARY.get(head, FP_TERNARY.get(head))
    if head == "frnd":
        if len(parts) not in (2, 3) or parts[1] not in FP_FORMATS:
            return None
        rm = FP_ROUNDING.get(parts[2]) if len(parts) == 3 else 7
        return None if rm is None else FP_FORMATS[parts[1]] | 0x20 | rm
    if head != "fcvt" or len(parts) not in (3, 4):
        return None
    to, frm = parts[1], parts[2]
    rm = FP_ROUNDING.get(parts[3]) if len(parts) == 4 else 7
    if rm is None:
        return None
    if to in ("l", "lu") and frm in FP_FORMATS:
        return FP_FORMATS[frm] | (0x28 if to == "l" else 0x30) | rm
    if len(parts) == 4:
        return None  # only float-to-integer conversions take a mode
    if to in FP_FORMATS:
        code = {"l": 0x38, "lu": 0x39, "h": 0x3C, "b": 0x3E}.get(frm)
        if frm in FP_FORMATS and frm != to:
            code = 0x3A
        return None if code is None else FP_FORMATS[to] | code
    if to in ("h", "b") and frm in FP_FORMATS:
        return FP_FORMATS[frm] | (0x3B if to == "h" else 0x3D)
    return None

# ---------------------------------------------------------------------------
#  Parser helpers
# ---------------------------------------------------------------------------

def _parse_reg(tok: str) -> int:
    """Parse 'R0'-'R31' or 'r0'-'r31'. Returns register index."""
    tok = tok.strip().lower()
    if tok.startswith("r") and tok[1:].isdigit():
        n = int(tok[1:])
        if 0 <= n <= 31:
            return n
    raise ValueError(f"Invalid register: {tok!r}")

def _parse_imm(tok: str) -> int:
    """Parse an immediate value (decimal or 0x hex)."""
    tok = tok.strip()
    if tok.startswith("0x") or tok.startswith("0X"):
        return int(tok, 16)
    if tok.startswith("-"):
        return int(tok, 10)
    return int(tok, 0)

_TILE_FORMAT_NAMES = {
    "u8": 0, "u16": 1, "u32": 2, "u64": 3,
    "fp16": 4, "bf16": 5, "fp32": 6, "fp64": 7,
}
_TILE_PREDICATE_NAMES = {
    "eq": 0, "ne": 1, "lt": 2, "le": 3, "gt": 4, "ge": 5,
    "unord": 6, "ord": 7,
}


def _tile_format_code(text: str, lineno: int) -> int:
    """A TMODE.EW name (u8 ... fp64) or number for t.cvt."""
    key = text.strip().lower()
    if key in _TILE_FORMAT_NAMES:
        return _TILE_FORMAT_NAMES[key]
    try:
        value = int(key, 0)
    except ValueError:
        raise AsmError(lineno, f"unknown tile format {text!r}") from None
    if not 0 <= value <= 15:
        raise AsmError(lineno, f"tile format {value} is outside 0-15")
    return value


def _tile_predicate_code(text: str, lineno: int) -> int:
    """A TCMP predicate name (eq ... ord) or number 0-7."""
    key = text.strip().lower()
    if key in _TILE_PREDICATE_NAMES:
        return _TILE_PREDICATE_NAMES[key]
    try:
        value = int(key, 0)
    except ValueError:
        raise AsmError(lineno, f"unknown TCMP predicate {text!r}") from None
    if not 0 <= value <= 7:
        raise AsmError(lineno, f"TCMP predicate {value} is outside 0-7")
    return value


def _split_ops(rest: str) -> list[str]:
    """Split operand string by comma, trimming whitespace."""
    return [s.strip() for s in rest.split(",") if s.strip()]

# Regex matching R16-R31 (case insensitive)
_HIGH_REG_RE = re.compile(r'\b[Rr](1[6-9]|2\d|3[01])\b')

def _has_high_reg(text: str) -> bool:
    """Return True if the instruction text references any register R16-R31."""
    return bool(_HIGH_REG_RE.search(text))

def _rex_byte(rd: int = 0, rs: int = 0, rn: int = 0) -> int | None:
    """Compute REX prefix byte from full 5-bit register indices.

    Returns 0xF0|ext_mod if any high bit is set, else None.
    Bit mapping:  ext_mod[0]=rs[4], ext_mod[1]=rd[4], ext_mod[2]=rn[4].
    """
    ext_mod = ((rn >> 4) & 1) << 2 | ((rd >> 4) & 1) << 1 | ((rs >> 4) & 1)
    if ext_mod == 0:
        return None
    return 0xF0 | ext_mod


def _parse_string(lineno: int, text: str) -> bytes:
    """Parse a double-quoted string literal with escape sequences."""
    text = text.strip()
    if not (text.startswith('"') and text.endswith('"')):
        raise AsmError(lineno, f"Expected quoted string, got: {text}")
    s = text[1:-1]
    result = bytearray()
    i = 0
    while i < len(s):
        if s[i] == '\\' and i + 1 < len(s):
            c = s[i + 1]
            if c == 'n':   result.append(0x0A)
            elif c == 'r': result.append(0x0D)
            elif c == 't': result.append(0x09)
            elif c == '0': result.append(0x00)
            elif c == '\\': result.append(0x5C)
            elif c == '"': result.append(0x22)
            elif c == 'x' and i + 3 < len(s):
                hex_str = s[i + 2 : i + 4]
                try:
                    result.append(int(hex_str, 16))
                except ValueError:
                    result.append(ord(c) & 0xFF)
                    i += 2
                    continue
                i += 4
                continue
            else: result.append(ord(c) & 0xFF)
            i += 2
        else:
            result.append(ord(s[i]) & 0xFF)
            i += 1
    return bytes(result)

# ---------------------------------------------------------------------------
#  Assembler
# ---------------------------------------------------------------------------

class AsmError(Exception):
    def __init__(self, line: int, msg: str):
        self.line = line
        super().__init__(f"Line {line}: {msg}")


def assemble(source: str, base_addr: int = 0, listing: bool = False,
             labels_out: dict | None = None) -> bytearray:
    """
    Two-pass assembler.
    Pass 1: collect labels, compute instruction sizes.
    Pass 2: emit bytecode with resolved addresses.
    If listing=True, print an address/hex/source listing to stdout.
    If labels_out is not None, it is updated with {label: address} mappings.
    """

    lines = source.split("\n")
    # Pre-process: strip comments and whitespace
    cleaned: list[tuple[int, str]] = []
    for i, raw in enumerate(lines, 1):
        # Strip comments, but respect quoted strings
        result = []
        in_string = False
        for ch in raw:
            if ch == '"':
                in_string = not in_string
            if ch == ';' and not in_string:
                break
            result.append(ch)
        stripped = ''.join(result).strip()
        if stripped:
            cleaned.append((i, stripped))

    # ---- Pass 1: label collection and size computation ----
    labels: dict[str, int] = {}
    sizes: list[tuple[int, str, int]] = []  # (line_no, text, size_bytes)
    pc = base_addr

    for lineno, text in cleaned:
        # Check for label
        if text.endswith(":"):
            lbl = text[:-1].strip()
            if lbl in labels:
                raise AsmError(lineno, f"Duplicate label: {lbl}")
            labels[lbl] = pc
            continue

        # Directives
        lower = text.lower()
        if lower.startswith(".org"):
            val = _parse_imm(text[4:].strip())
            pc = val
            sizes.append((lineno, text, 0))
            continue
        if lower.startswith(".db"):
            vals = _split_ops(text[3:])
            pc += len(vals)
            sizes.append((lineno, text, len(vals)))
            continue
        if lower.startswith(".dw"):
            vals = _split_ops(text[3:])
            pc += len(vals) * 2
            sizes.append((lineno, text, len(vals) * 2))
            continue
        if lower.startswith(".dd"):
            vals = _split_ops(text[3:])
            pc += len(vals) * 4
            sizes.append((lineno, text, len(vals) * 4))
            continue
        if lower.startswith(".dq"):
            vals = _split_ops(text[3:])
            pc += len(vals) * 8
            sizes.append((lineno, text, len(vals) * 8))
            continue
        if lower.startswith(".asciiz"):
            s = _parse_string(lineno, text[7:].strip())
            pc += len(s) + 1
            sizes.append((lineno, text, len(s) + 1))
            continue
        if lower.startswith(".ascii"):
            s = _parse_string(lineno, text[6:].strip())
            pc += len(s)
            sizes.append((lineno, text, len(s)))
            continue

        sz = _instruction_size(lineno, text)
        sizes.append((lineno, text, sz))
        pc += sz

    total_size = pc - base_addr

    # ---- Pass 2: emit bytes ----
    code = bytearray()
    pc = base_addr
    listing_lines = []  # (addr, hex_bytes, source_text)

    for lineno, text, sz in sizes:
        start_pc = pc
        lower = text.lower()

        # Directives
        if lower.startswith(".org"):
            target = _parse_imm(text[4:].strip())
            # Pad with zeros to reach target
            while pc < target:
                code.append(0)
                pc += 1
            if listing:
                listing_lines.append((start_pc, "", f".org {target:#x}"))
            continue

        if lower.startswith(".db"):
            before = len(code)
            for tok in _split_ops(text[3:]):
                code.append(_parse_imm(tok) & 0xFF)
                pc += 1
            if listing:
                emb = code[before:before+8]
                hexstr = " ".join(f"{b:02X}" for b in emb)
                if len(code) - before > 8:
                    hexstr += " ..."
                listing_lines.append((start_pc, hexstr, text))
            continue
        if lower.startswith(".dw"):
            before = len(code)
            for tok in _split_ops(text[3:]):
                v = _parse_imm(tok) & 0xFFFF
                code.append(v & 0xFF)
                code.append((v >> 8) & 0xFF)
                pc += 2
            if listing:
                emb = code[before:before+8]
                hexstr = " ".join(f"{b:02X}" for b in emb)
                if len(code) - before > 8:
                    hexstr += " ..."
                listing_lines.append((start_pc, hexstr, text))
            continue
        if lower.startswith(".dd"):
            before = len(code)
            for tok in _split_ops(text[3:]):
                v = _parse_imm(tok) & 0xFFFFFFFF
                for b in range(4):
                    code.append((v >> (8*b)) & 0xFF)
                pc += 4
            if listing:
                emb = code[before:before+8]
                hexstr = " ".join(f"{b:02X}" for b in emb)
                if len(code) - before > 8:
                    hexstr += " ..."
                listing_lines.append((start_pc, hexstr, text))
            continue
        if lower.startswith(".dq"):
            before = len(code)
            for tok in _split_ops(text[3:]):
                tok_s = tok.strip()
                if tok_s in labels:
                    v = labels[tok_s]
                else:
                    v = _parse_imm(tok)
                for b in range(8):
                    code.append((v >> (8*b)) & 0xFF)
                pc += 8
            if listing:
                emb = code[before:before+8]
                hexstr = " ".join(f"{b:02X}" for b in emb)
                if len(code) - before > 8:
                    hexstr += " ..."
                listing_lines.append((start_pc, hexstr, text))
            continue
        if lower.startswith(".asciiz"):
            before = len(code)
            s = _parse_string(lineno, text[7:].strip())
            code.extend(s)
            code.append(0)
            pc += len(s) + 1
            if listing:
                emb = code[before:before+8]
                hexstr = " ".join(f"{b:02X}" for b in emb)
                if len(code) - before > 8:
                    hexstr += " ..."
                listing_lines.append((start_pc, hexstr, text))
            continue
        if lower.startswith(".ascii"):
            before = len(code)
            s = _parse_string(lineno, text[6:].strip())
            code.extend(s)
            pc += len(s)
            if listing:
                emb = code[before:before+8]
                hexstr = " ".join(f"{b:02X}" for b in emb)
                if len(code) - before > 8:
                    hexstr += " ..."
                listing_lines.append((start_pc, hexstr, text))
            continue

        emitted = _emit_instruction(lineno, text, pc, labels)
        assert len(emitted) == sz, f"Size mismatch line {lineno}: expected {sz}, got {len(emitted)}"
        if listing:
            hexstr = " ".join(f"{b:02X}" for b in emitted[:8])
            if len(emitted) > 8:
                hexstr += " ..."
            listing_lines.append((start_pc, hexstr, text))
        code.extend(emitted)
        pc += sz

    if listing:
        # Also capture labels from pass 1 for interleaving
        # Build reverse map: addr → label name
        addr_labels = {}
        for lbl, addr in labels.items():
            addr_labels.setdefault(addr, []).append(lbl)
        # Print listing with labels
        for addr, hexstr, src in listing_lines:
            for lbl in addr_labels.pop(addr, []):
                print(f"                    {lbl}:")
            if hexstr:
                print(f"  {addr:06X}  {hexstr:<24s}  {src}")
            else:
                print(f"  {addr:06X}  {'':24s}  {src}")
        # Print any remaining labels at end
        for addr in sorted(addr_labels):
            for lbl in addr_labels[addr]:
                print(f"                    {lbl}:")

    if labels_out is not None:
        labels_out.update(labels)
    return code


# ---------------------------------------------------------------------------
#  Instruction size computation (pass 1)
# ---------------------------------------------------------------------------

def _instruction_size(lineno: int, text: str) -> int:
    """Compute the byte size of one assembly instruction."""
    mnem, rest = _split_mnemonic(text)
    mnem_lower = mnem.lower()
    hi = _has_high_reg(rest)  # +1 byte REX prefix when R16+ used

    # -- SYS family (0x0) --
    if mnem_lower in ("idl", "nop", "halt", "reset", "rti", "ret", "dis",
                      "mark", "sav", "seq", "req", "ei", "di", "ret.l", "trap"):
        return 1
    # -- ILLEGAL: FF, which the ISA reserves as permanently illegal --
    if mnem_lower == "illegal":
        return 1
    if mnem_lower == "call.l":
        return 2 + (1 if hi else 0)  # 0x0D + reg byte + optional REX

    # -- INC / DEC --
    if mnem_lower == "inc": return 1 + (1 if hi else 0)
    if mnem_lower == "dec": return 1 + (1 if hi else 0)

    # -- SKIP (conditional skip next instruction) --
    if mnem_lower.startswith("skip"):
        return 2  # EXT prefix + BR opcode (no offset byte)

    # -- BR --
    if mnem_lower.startswith("br"):
        return 2  # opcode + offset

    # -- LBR --
    if mnem_lower.startswith("lbr"):
        return 3

    # -- MEM --
    if mnem_lower in MEM_SUB:
        if mnem_lower == "ld.d":
            return 3 + (1 if hi else 0)  # opcode + reg-byte + offset
        return 2 + (1 if hi else 0)

    # -- IMM --
    if mnem_lower == "ldi":
        return 3 + (1 if hi else 0)  # opcode + reg + imm8
    if mnem_lower == "ldi64":
        if hi:
            raise AsmError(lineno, "LDI64 cannot target R16-R31 (EXT slot conflict)")
        return 11  # EXT prefix (1) + opcode (1) + reg (1) + imm64 (8)
    if mnem_lower == "lhi":
        return 4 + (1 if hi else 0)  # opcode + reg + imm16_lo + imm16_hi
    if mnem_lower in ("addi", "andi", "ori", "xori", "cmpi", "subi"):
        return 3 + (1 if hi else 0)  # opcode + reg + imm8
    if mnem_lower in ("lsli", "lsri", "asri", "roli"):
        return 2 + (1 if hi else 0)  # opcode + (Rn|imm4)
    if mnem_lower in ("glo", "ghi", "plo", "phi"):
        return 2 + (1 if hi else 0)  # opcode + reg

    # -- ALU --
    if mnem_lower in ALU_SUB:
        return 2 + (1 if hi else 0)

    # -- MEMALU --
    if mnem_lower in MEMALU_SUB:
        return 1

    # -- I/O (64-bit native: 1 byte; .b byte-mode with F7 EXT.IO8: 2 bytes) --
    if mnem_lower in ("out.b", "inp.b") or (
        (mnem_lower.startswith("out") or mnem_lower.startswith("inp"))
        and mnem_lower.endswith(".b")
    ):
        return 2
    if mnem_lower in ("out", "inp") or mnem_lower.startswith("out") or mnem_lower.startswith("inp"):
        return 1

    # -- SEP / SEX --
    if mnem_lower == "sep": return 1 + (1 if hi else 0)
    if mnem_lower == "sex": return 1 + (1 if hi else 0)

    # -- MUL/DIV / Bitfield ALU --
    if mnem_lower in MULDIV_SUB:
        sub = MULDIV_SUB[mnem_lower]
        if sub == 0xE:  # RORI: 3-byte encoding
            return 3 + (1 if hi else 0)
        return 2 + (1 if hi else 0)

    # -- CSR --
    if mnem_lower in ("csrr", "csrw"):
        return 2

    # -- EXT.STRING (F9) --
    if mnem_lower in STRING_SUB:
        return 3 + (1 if hi else 0)  # [REX] + F9 + sub-op + reg-byte

    # -- EXT.FP (FC) --
    fp_op = _fp_opcode(mnem_lower)
    if fp_op is not None:
        ops = _split_ops(rest)
        rex = len(ops) >= 2 and _rex_byte(
            rd=_parse_reg(ops[0]), rs=_parse_reg(ops[1])) is not None
        return (4 if fp_op & 0x3F in (0x07, 0x08) else 3) + (1 if rex else 0)

    # -- EXT.DICT (FA) --
    if mnem_lower in DICT_SUB:
        return 3 + (1 if hi else 0)  # [REX] + FA + sub-op + reg-byte

    # -- EXT.CRYPTO (FB) --
    if mnem_lower in CRYPTO_SUB:
        if mnem_lower in CRYPTO_BARE_OPS:
            return 2  # FB + sub-op (no REX for bare ops)
        elif mnem_lower in CRYPTO_IMM_OPS:
            return 3  # FB + sub-op + imm8 (no REX)
        else:  # CRYPTO_REG_OPS
            return 3 + (1 if hi else 0)  # [REX] + FB + sub-op + DR

    # -- MEX --
    if mnem_lower.startswith("t."):
        sub_name = mnem_lower[2:]
        if sub_name in {
            "acc.try", "acc.clear", "acc.load", "acc.store", "acc.release",
        }:
            return 3
        # Extended ops use EXT.8 prefix: +1 byte
        ext_talu = {"vshr", "vshl", "vsel", "vclz", "div", "sqrt", "cvt",
                    "cmp"}
        ext_tsys = {"load2d", "store2d"}
        extra = 1 if sub_name in ext_talu or sub_name in ext_tsys else 0
        # RROT has an extra control byte
        if sub_name == "rrot":
            return 3  # opcode + funct + ctrl
        # Tile ops: 2 or 3 bytes depending on broadcast, + extra for EXT prefix
        ops = _split_ops(rest)
        for op in ops:
            if op.lower().startswith("r"):
                return 3 + extra
        return 2 + extra

    raise AsmError(lineno, f"Unknown mnemonic: {mnem!r}")


# ---------------------------------------------------------------------------
#  Instruction emission (pass 2)
# ---------------------------------------------------------------------------

def _split_mnemonic(text: str) -> tuple[str, str]:
    """Split 'MNEM operands' → (mnem, operands_str)."""
    parts = text.split(None, 1)
    if len(parts) == 1:
        return parts[0], ""
    return parts[0], parts[1]


def _resolve_imm_or_label(tok: str, labels: dict, pc: int, bits: int,
                           relative: bool = False) -> int:
    """Resolve a token that is either an immediate or a label reference."""
    tok = tok.strip()
    if tok in labels:
        val = labels[tok]
        if relative:
            val = val - pc
            # Range-check for signed relative offsets
            lo = -(1 << (bits - 1))
            hi = (1 << (bits - 1)) - 1
            if val < lo or val > hi:
                raise AsmError(0, f"Branch offset {val} out of range [{lo}, {hi}] "
                                  f"for target '{tok}' (try LBR instead of BR)")
        return val
    return _parse_imm(tok)


def _emit_instruction(lineno: int, text: str, pc: int,
                       labels: dict[str, int]) -> bytearray:
    """Emit bytecode for one instruction."""
    out = bytearray()
    mnem, rest = _split_mnemonic(text)
    mnem_lower = mnem.lower()
    ops = _split_ops(rest)

    # ---- SYS family (0x0N) ----
    sys_map = {
        "idl":   0x00, "nop":   0x01, "halt":  0x02, "reset": 0x03,
        "rti":   0x04, "ret":   0x05, "dis":   0x06, "mark":  0x07,
        "sav":   0x08, "seq":   0x09, "req":   0x0A, "ei":    0x0B,
        "di":    0x0C, "ret.l": 0x0E, "trap":  0x0F,
    }
    if mnem_lower in sys_map:
        out.append(sys_map[mnem_lower])
        return out

    # ---- ILLEGAL: FF, permanently illegal (docs/isa-reference.md) ----
    if mnem_lower == "illegal":
        out.append(0xFF)
        return out

    if mnem_lower == "call.l":
        rn = _parse_reg(ops[0])
        rex = _rex_byte(rs=rn)  # CALL.L uses rex_s path
        if rex is not None:
            out.append(rex)
        out.append(0x0D)
        out.append(rn & 0xF)
        return out

    # ---- INC / DEC ----
    if mnem_lower == "inc":
        rn = _parse_reg(ops[0])
        rex = _rex_byte(rn=rn)
        if rex is not None:
            out.append(rex)
        out.append(0x10 | (rn & 0xF))
        return out
    if mnem_lower == "dec":
        rn = _parse_reg(ops[0])
        rex = _rex_byte(rn=rn)
        if rex is not None:
            out.append(rex)
        out.append(0x20 | (rn & 0xF))
        return out

    # ---- SKIP (conditional skip next instruction) ----
    if mnem_lower.startswith("skip"):
        cc_name = mnem_lower[4:]  # e.g., "skipeq" → "eq", "skip" → ""
        if cc_name.startswith("."):
            cc_name = cc_name[1:]  # "skip.eq" → "eq"
        if not cc_name:
            cc_name = "al"
        if cc_name not in COND_MAP:
            raise AsmError(lineno, f"Unknown skip condition: {cc_name!r}")
        cc = COND_MAP[cc_name]
        out.append(0xF6)        # EXT prefix, modifier=6
        out.append(0x30 | cc)   # BR family with condition code
        return out

    # ---- BR (short branch) ----
    if mnem_lower.startswith("br"):
        cc_name = mnem_lower[2:]  # e.g., "breq" → "eq", "br" → ""
        if cc_name not in COND_MAP:
            # Might be just "br" with condition as first operand
            if not cc_name:
                cc_name = "al"
            else:
                raise AsmError(lineno, f"Unknown branch condition: {cc_name!r}")
        cc = COND_MAP[cc_name]
        out.append(0x30 | cc)
        # Offset — relative to PC after the 2-byte instruction
        target = _resolve_imm_or_label(ops[0], labels, pc + 2, 8, relative=True)
        out.append(target & 0xFF)
        return out

    # ---- LBR (long branch) ----
    if mnem_lower.startswith("lbr"):
        cc_name = mnem_lower[3:]
        if not cc_name:
            cc_name = "al"
        if cc_name not in COND_MAP:
            raise AsmError(lineno, f"Unknown branch condition: {cc_name!r}")
        cc = COND_MAP[cc_name]
        out.append(0x40 | cc)
        target = _resolve_imm_or_label(ops[0], labels, pc + 3, 16, relative=True)
        out.append((target >> 8) & 0xFF)
        out.append(target & 0xFF)
        return out

    # ---- MEM family (0x5S) ----
    if mnem_lower in MEM_SUB:
        sub = MEM_SUB[mnem_lower]
        if mnem_lower == "ld.d":
            rd = _parse_reg(ops[0])
            rn = _parse_reg(ops[1])
            off = _parse_imm(ops[2]) if len(ops) > 2 else 0
            rex = _rex_byte(rd=rd, rs=rn)
            if rex is not None:
                out.append(rex)
            out.append(0x50 | sub)
            out.append(((rd & 0xF) << 4) | (rn & 0xF))
            out.append(off & 0xFF)
        else:
            rd = _parse_reg(ops[0])
            rs = _parse_reg(ops[1]) if len(ops) > 1 else 0
            rex = _rex_byte(rd=rd, rs=rs)
            if rex is not None:
                out.append(rex)
            out.append(0x50 | sub)
            out.append(((rd & 0xF) << 4) | (rs & 0xF))
        return out

    # ---- IMM family (0x6S) ----
    if mnem_lower == "ldi64":
        # EXT.IMM64: prefix 0xF0 + 0x60 + Rn + 8 bytes LE
        rn = _parse_reg(ops[0])
        if rn >= 16:
            raise AsmError(lineno, "LDI64 cannot target R16-R31 (EXT slot conflict)")
        imm = _resolve_imm_or_label(ops[1], labels, pc, 64)
        out.append(0xF0)  # EXT prefix, modifier=0
        out.append(0x60)  # LDI sub-op
        out.append((rn << 4) & 0xF0)
        for i in range(8):
            out.append((imm >> (8 * i)) & 0xFF)
        return out

    if mnem_lower == "ldi":
        rn = _parse_reg(ops[0])
        imm = _resolve_imm_or_label(ops[1], labels, pc, 8)
        rex = _rex_byte(rd=rn)
        if rex is not None:
            out.append(rex)
        out.append(0x60)
        out.append((rn & 0xF) << 4)
        out.append(imm & 0xFF)
        return out

    if mnem_lower == "lhi":
        rn = _parse_reg(ops[0])
        imm = _parse_imm(ops[1]) & 0xFFFF
        rex = _rex_byte(rd=rn)
        if rex is not None:
            out.append(rex)
        out.append(0x61)
        out.append((rn & 0xF) << 4)
        out.append(imm & 0xFF)
        out.append((imm >> 8) & 0xFF)
        return out

    imm_arith = {
        "addi": 0x62, "andi": 0x63, "ori": 0x64,
        "xori": 0x65, "cmpi": 0x66, "subi": 0x67,
    }
    if mnem_lower in imm_arith:
        rn = _parse_reg(ops[0])
        imm = _parse_imm(ops[1])
        rex = _rex_byte(rd=rn)
        if rex is not None:
            out.append(rex)
        out.append(imm_arith[mnem_lower])
        out.append((rn & 0xF) << 4)
        out.append(imm & 0xFF)
        return out

    imm_shift = {"lsli": 0x68, "lsri": 0x69, "asri": 0x6A, "roli": 0x6B}
    if mnem_lower in imm_shift:
        rn = _parse_reg(ops[0])
        imm4 = _parse_imm(ops[1]) & 0xF
        rex = _rex_byte(rd=rn)
        if rex is not None:
            out.append(rex)
        out.append(imm_shift[mnem_lower])
        out.append(((rn & 0xF) << 4) | (imm4 & 0xF))
        return out

    dlo_hi = {"glo": 0x6C, "ghi": 0x6D, "plo": 0x6E, "phi": 0x6F}
    if mnem_lower in dlo_hi:
        rn = _parse_reg(ops[0])
        rex = _rex_byte(rd=rn)
        if rex is not None:
            out.append(rex)
        out.append(dlo_hi[mnem_lower])
        out.append((rn & 0xF) << 4)
        return out

    # ---- ALU family (0x7S) ----
    if mnem_lower in ALU_SUB:
        sub = ALU_SUB[mnem_lower]
        rd = _parse_reg(ops[0])
        rs = _parse_reg(ops[1])
        rex = _rex_byte(rd=rd, rs=rs)
        if rex is not None:
            out.append(rex)
        out.append(0x70 | sub)
        out.append(((rd & 0xF) << 4) | (rs & 0xF))
        return out

    # ---- MEMALU family (0x8N) ----
    if mnem_lower in MEMALU_SUB:
        sub = MEMALU_SUB[mnem_lower]
        out.append(0x80 | sub)
        return out

    # ---- I/O (0x9N = 64-bit native; F7 0x9N = 8-bit byte mode) ----
    if mnem_lower in ("out", "out.b") or mnem_lower.startswith("out"):
        is_byte = mnem_lower.endswith(".b")
        stem = mnem_lower[:-2] if is_byte else mnem_lower
        port_s = stem[3:] if len(stem) > 3 else (ops[0] if ops else "")
        try:
            n = int(port_s)
        except ValueError:
            raise AsmError(lineno, f"OUT port must be 1-7, got {port_s!r}")
        if not (1 <= n <= 7):
            raise AsmError(lineno, f"OUT port must be 1-7, got {n}")
        if is_byte:
            out.append(0xF7)
        out.append(0x90 | n)
        return out
    if mnem_lower in ("inp", "inp.b") or mnem_lower.startswith("inp"):
        is_byte = mnem_lower.endswith(".b")
        stem = mnem_lower[:-2] if is_byte else mnem_lower
        port_s = stem[3:] if len(stem) > 3 else (ops[0] if ops else "")
        try:
            n = int(port_s)
        except ValueError:
            raise AsmError(lineno, f"INP port must be 1-7, got {port_s!r}")
        if not (1 <= n <= 7):
            raise AsmError(lineno, f"INP port must be 1-7, got {n}")
        if is_byte:
            out.append(0xF7)
        out.append(0x90 | (8 + n))
        return out

    # ---- SEP / SEX ----
    if mnem_lower == "sep":
        rn = _parse_reg(ops[0])
        rex = _rex_byte(rn=rn)
        if rex is not None:
            out.append(rex)
        out.append(0xA0 | (rn & 0xF))
        return out
    if mnem_lower == "sex":
        rn = _parse_reg(ops[0])
        rex = _rex_byte(rn=rn)
        if rex is not None:
            out.append(rex)
        out.append(0xB0 | (rn & 0xF))
        return out

    # ---- MUL/DIV / Bitfield ALU (0xCS) ----
    if mnem_lower in MULDIV_SUB:
        sub = MULDIV_SUB[mnem_lower]
        if sub == 0xE:  # RORI Rd, imm — 3-byte encoding
            rd = _parse_reg(ops[0])
            imm = _parse_imm(ops[1])
            rex = _rex_byte(rd=rd)
            if rex is not None:
                out.append(rex)
            out.append(0xC0 | sub)
            out.append(((rd & 0xF) << 4))
            out.append(imm & 0xFF)
            return out
        rd = _parse_reg(ops[0])
        rs = _parse_reg(ops[1])
        rex = _rex_byte(rd=rd, rs=rs)
        if rex is not None:
            out.append(rex)
        out.append(0xC0 | sub)
        out.append(((rd & 0xF) << 4) | (rs & 0xF))
        return out

    # ---- CSR (0xD) ----
    if mnem_lower == "csrr":
        rn = _parse_reg(ops[0])
        csr_addr = _parse_imm(ops[1])
        # CSRR: W=0, reg in low 3 bits of N
        if rn > 7:
            raise AsmError(
                lineno,
                "CSRR register must be R0-R7; the encoding has a 3-bit "
                "register field",
            )
        n_nibble = rn
        out.append(0xD0 | n_nibble)
        out.append(csr_addr & 0xFF)
        return out
    if mnem_lower == "csrw":
        csr_addr = _parse_imm(ops[0])
        rn = _parse_reg(ops[1])
        # CSRW: W=1, reg in low 3 bits
        if rn > 7:
            raise AsmError(
                lineno,
                "CSRW register must be R0-R7; the encoding has a 3-bit "
                "register field",
            )
        n_nibble = 0x8 | rn
        out.append(0xD0 | n_nibble)
        out.append(csr_addr & 0xFF)
        return out

    # ---- EXT.FP (0xFC) ----
    fp_op = _fp_opcode(mnem_lower)
    if fp_op is not None:
        ternary = fp_op & 0x3F in (0x07, 0x08)
        if len(ops) != (3 if ternary else 2):
            raise AsmError(lineno, f"{mnem} takes {3 if ternary else 2} "
                                   "register operands")
        rd = _parse_reg(ops[0])
        rs = _parse_reg(ops[1])
        rex = _rex_byte(rd=rd, rs=rs)
        if rex is not None:
            out.append(rex)
        out.append(0xFC)
        out.append(fp_op)
        out.append(((rd & 0xF) << 4) | (rs & 0xF))
        if ternary:
            out.append(_parse_reg(ops[2]) & 0x1F)
        return out

    # ---- EXT.STRING (0xF9) ----
    if mnem_lower in STRING_SUB:
        sub = STRING_SUB[mnem_lower]
        rd = _parse_reg(ops[0])
        rs = _parse_reg(ops[1])
        rex = _rex_byte(rd=rd, rs=rs)
        if rex is not None:
            out.append(rex)
        out.append(0xF9)           # EXT.STRING prefix
        out.append(sub)            # sub-op
        out.append(((rd & 0xF) << 4) | (rs & 0xF))
        return out

    # ---- EXT.DICT (0xFA) ----
    if mnem_lower in DICT_SUB:
        sub = DICT_SUB[mnem_lower]
        if mnem_lower == "dclr":
            # DCLR takes no operands; emit FA 03 00
            out.append(0xFA)
            out.append(sub)
            out.append(0x00)
        else:
            rd = _parse_reg(ops[0])
            rs = _parse_reg(ops[1])
            rex = _rex_byte(rd=rd, rs=rs)
            if rex is not None:
                out.append(rex)
            out.append(0xFA)       # EXT.DICT prefix
            out.append(sub)        # sub-op
            out.append(((rd & 0xF) << 4) | (rs & 0xF))
        return out

    # ---- EXT.CRYPTO (0xFB) ----
    if mnem_lower in CRYPTO_SUB:
        sub = CRYPTO_SUB[mnem_lower]
        if mnem_lower in CRYPTO_BARE_OPS:
            # 2-byte: FB sub (no operands)
            out.append(0xFB)
            out.append(sub)
        elif mnem_lower in CRYPTO_IMM_OPS:
            # 3-byte: FB sub imm8
            imm = _parse_imm(ops[0])
            out.append(0xFB)
            out.append(sub)
            out.append(imm & 0xFF)
        else:
            # 3-byte with regs: [REX] FB sub DR
            rd = _parse_reg(ops[0])
            rs = _parse_reg(ops[1])
            rex = _rex_byte(rd=rd, rs=rs)
            if rex is not None:
                out.append(rex)
            out.append(0xFB)
            out.append(sub)
            out.append(((rd & 0xF) << 4) | (rs & 0xF))
        return out

    # ---- MEX tile ops (0xE) ----
    if mnem_lower.startswith("t."):
        # Syntax: t.OP [reg]
        # e.g., t.add, t.mul, t.dot, t.sum, t.zero, t.trans
        sub_name = mnem_lower[2:]
        talu_ops = {"add": 0, "sub": 1, "and": 2, "or": 3, "xor": 4,
                    "min": 5, "max": 6, "abs": 7}
        tmul_ops = {"mul": 0, "dot": 1, "wmul": 2, "mac": 3, "fma": 4, "dotacc": 5}
        tred_ops = {"sum": 0, "rmin": 1, "rmax": 2, "popcnt": 3, "l1": 4,
                    "sumsq": 5, "minidx": 6, "maxidx": 7}
        tsys_ops = {"trans": 0, "zero": 4, "loadc": 3, "movbank": 2,
                    "shuffle": 1, "pack": 5, "unpack": 6}
        # Extended tile ALU ops via EXT.8 prefix (0xF8)
        ext_talu_ops = {"vshr": 0, "vshl": 1, "vsel": 2, "vclz": 3,
                        "div": 4, "sqrt": 5}
        # Extended TSYS ops via EXT.8 prefix (0xF8)
        ext_tsys_ops = {"load2d": 0, "store2d": 1}
        tacc_lifecycle_ops = {
            "acc.try": 2,
            "acc.clear": 3,
            "acc.load": 4,
            "acc.store": 5,
            "acc.release": 6,
        }

        if sub_name in tacc_lifecycle_ops:
            if ops:
                raise AsmError(
                    lineno,
                    f"t.{sub_name} does not take operands",
                )
            out.append(0xF8)
            out.append(0xE3)
            out.append(tacc_lifecycle_ops[sub_name])
            return out
        elif sub_name == "amac":
            if not ops:
                ss = 0
            elif len(ops) == 1 and ops[0].lower() == "inplace":
                ss = 3
            elif len(ops) == 1 and ops[0].lower().startswith("r"):
                reg = _parse_reg(ops[0])
                if reg > 15:
                    raise AsmError(
                        lineno,
                        "t.amac broadcast supports only R0-R15",
                    )
                ss = 1
            else:
                raise AsmError(
                    lineno,
                    "t.amac expects no operand, R0-R15, or 'inplace'",
                )
            out.append(0xE0 | (ss << 2) | 0x1)
            out.append(0x06)
            if ss == 1:
                out.append(reg)
            return out
        elif sub_name in ext_tsys_ops:
            ext_funct = ext_tsys_ops[sub_name]
            out.append(0xF8)            # EXT prefix, modifier=8
            out.append(0xE3)            # MEX byte: ss=0, op=3 (TSYS)
            out.append(ext_funct & 0x07)
            return out
        elif sub_name in ("cvt", "cmp") or sub_name in ext_talu_ops:
            # t.cvt TARGET; t.cmp PRED[, Rn|inplace]; others [Rn|inplace]
            if sub_name == "cvt":
                if len(ops) != 1:
                    raise AsmError(lineno, "t.cvt expects a target format")
                funct_byte = (_tile_format_code(ops[0], lineno) << 4) | 0x6
                source_ops = []
            elif sub_name == "cmp":
                if not 1 <= len(ops) <= 2:
                    raise AsmError(lineno, "t.cmp expects PRED[, Rn|inplace]")
                funct_byte = (_tile_predicate_code(ops[0], lineno) << 3) | 0x7
                source_ops = ops[1:]
            else:
                funct_byte = ext_talu_ops[sub_name]
                source_ops = ops
            ss = 0  # tile-tile
            if source_ops and source_ops[0].lower() == "inplace":
                ss = 3
            elif source_ops and source_ops[0].lower().startswith("r"):
                ss = 1  # broadcast
            out.append(0xF8)            # EXT prefix, modifier=8
            out.append(0xE0 | (ss << 2))  # MEX byte, op=0 (TALU variant)
            out.append(funct_byte)
            if ss == 1:
                out.append(_parse_reg(source_ops[0]) & 0xF)
            return out
        elif sub_name in talu_ops:
            funct = talu_ops[sub_name]
            ss = 0  # tile-tile
            if ops and ops[0].lower().startswith("r"):
                ss = 1  # broadcast
            n_nibble = (ss << 2) | 0x0
            out.append(0xE0 | n_nibble)
            out.append(funct & 0x07)
            if ss == 1:
                out.append(_parse_reg(ops[0]) & 0xF)
            return out
        elif sub_name in tmul_ops:
            funct = tmul_ops[sub_name]
            ss = 0
            if ops and ops[0].lower().startswith("r"):
                ss = 1
            n_nibble = (ss << 2) | 0x1
            out.append(0xE0 | n_nibble)
            out.append(funct & 0x07)
            if ss == 1:
                out.append(_parse_reg(ops[0]) & 0xF)
            return out
        elif sub_name in tred_ops:
            funct = tred_ops[sub_name]
            n_nibble = 0x2  # TRED, ss=00
            out.append(0xE0 | n_nibble)
            out.append(funct & 0x07)
            return out
        elif sub_name in tsys_ops:
            funct = tsys_ops[sub_name]
            n_nibble = 0x3  # TSYS
            out.append(0xE0 | n_nibble)
            out.append(funct & 0x07)
            return out
        elif sub_name == "rrot":
            # RROT: TSYS funct 7 + control byte
            # Syntax: t.rrot <ctrl_imm8>
            ctrl = _parse_imm(ops[0]) if ops else 0
            n_nibble = 0x3  # TSYS
            out.append(0xE0 | n_nibble)
            out.append(0x07)  # funct=7
            out.append(ctrl & 0xFF)
            return out
        else:
            raise AsmError(lineno, f"Unknown tile op: {sub_name!r}")

    raise AsmError(lineno, f"Unknown mnemonic: {mnem!r}")


# ---- CLI entry point ----
if __name__ == "__main__":
    import sys

    argv = sys.argv[1:]
    if not argv or argv[0] in ("-h", "--help"):
        print("Usage: python asm.py <input.asm> [output.rom] [--listing]",
              file=sys.stderr)
        sys.exit(0 if argv else 1)

    src_path = argv[0]
    out_path = argv[1] if len(argv) >= 2 else None
    listing = "--listing" in argv

    try:
        with open(src_path) as f:
            source = f.read()
    except OSError as e:
        print(f"asm: cannot read {src_path!r}: {e}", file=sys.stderr)
        sys.exit(1)

    try:
        rom = assemble(source, listing=listing)
    except AsmError as e:
        print(f"asm: {e}", file=sys.stderr)
        sys.exit(1)

    if out_path:
        try:
            with open(out_path, "wb") as f:
                f.write(rom)
        except OSError as e:
            print(f"asm: cannot write {out_path!r}: {e}", file=sys.stderr)
            sys.exit(1)
        print(f"{src_path} -> {out_path}  ({len(rom)} bytes)")
    else:
        print(f"Assembled {len(rom)} bytes (no output file specified)")
