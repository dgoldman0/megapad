#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Generate the microcore R16-R31 programs and their expected machine state.

Microcores have the full core's 32 registers, reached through the REX
prefixes F1-F5 (docs/isa-reference.md, Family 0xF).  Two programs exercise
every register field a microcore decodes with registers R16-R31:

- ``micro_rex``: core-local instructions only, so a standalone microcore
  (tb_cpu_micro.v) and microcore 0 of a cluster (tb_cluster.v) run it alike.
  It covers INC and DEC, all sixteen ALU operations, the IMM family, every
  MEM width, LDA's post-increment, LD.D's offset, LDXR, LDXAR and STXD
  through SEX R18, SEP to R20 and back, CALL.L R25, the stack moved to R21
  for CALL.L, RET.L and a TRAP and RTI frame, a trap taken while R20 is the
  program counter, the Tier-1 bitfield operations, REX before BR and LBR, and
  SKIP over REX-prefixed instructions of every length.  FLAGS is recorded
  after every ALU and IMM operation, and again at the edges of the add and
  subtract family: ADC and SBB with a carry into the top of the range, NEG of
  0 and of the most negative value, and MOV, SUB and SUBI after a CMP that set
  G (docs/isa-reference.md, Flags Register).
- ``cluster_rex``: the units a cluster shares, with R16-R31 operands and
  destinations: the MUL/DIV family, EXT.FP including FMA's T-byte register,
  CRC, and SHA-2, whose SHA.DIN fills and compresses one block and whose
  SHA.DOUT reads the digest words by register value.  tb_cluster.v runs it
  on microcore 0.

The expected state comes from executing the same bytes on the emulator's
Python microcore: standalone for ``micro_rex`` and inside a ``MicroCluster``
for ``cluster_rex``.  tests/test_microcore_rex_program.py runs both programs
on the native emulator as well and checks the files below against this
generator.  Each expected file holds R0-R31, FLAGS, PSEL, XSEL, SPSEL, FPCSR
and the 4 KiB memory image the program leaves.

Regenerate from the repository root with:

    python3 rtl/sim/gen_micro_rex_program.py

An optional argument names another output directory, and ``--check``
compares the files beside this script with a fresh generation instead of
writing them.  The cluster run uses the emulator's ``MicroCluster``, whose
module needs the native extension (``make accel`` at the repository root).
"""

from __future__ import annotations

from pathlib import Path
import sys


REPO_ROOT = Path(__file__).resolve().parents[2]
if str(REPO_ROOT) not in sys.path:
    sys.path.insert(0, str(REPO_ROOT))

from asm import assemble  # noqa: E402
from emulator.megapad64 import Megapad64Micro, TrapError  # noqa: E402
from shared import ieee_fp  # noqa: E402
from shared.ieee_fp import FP64  # noqa: E402
from emulator.system import MicroCluster  # noqa: E402


HERE = Path(__file__).resolve().parent
MEM_SIZE = 0x1000          # the cluster bench's memory; every address fits
IVT = 0x100                # tb_cpu_micro.v ties the IVT base here
DATA = 0xA00               # MEM operands
RESULTS = 0xA80            # one qword per recorded value
XSEL_AREA = 0xE40          # LDXR, LDXAR and STXD through R18
R21_STACK = 0xEC0          # the stack while SPSEL selects R21
R15_STACK = 0xF00
SHA_BUFFER = 0xC00         # cluster_rex's SHA-2 block buffer (64 bytes)
MASK64 = (1 << 64) - 1
STEP_LIMIT = 100_000
EXPECTED_HEADER = ("// R0-R31, FLAGS, PSEL, XSEL, SPSEL, FPCSR, "
                   f"then the {MEM_SIZE // 8}-qword memory image\n")


def _record(reg: int) -> list[str]:
    """Store one register at the results pointer, R30, and advance it."""
    return [f"    str r30, r{reg}", "    addi r30, 8"]


def _record_csr(csr: int) -> list[str]:
    return [f"    csrr r1, {csr:#04x}"] + _record(1)


def _capture(text: str, *regs: int) -> list[str]:
    """Run one instruction and record FLAGS, before the record's own ADDI
    changes them, then the registers it wrote."""
    lines = [f"    {text}"] + _record_csr(0x00)
    for reg in regs:
        lines += _record(reg)
    return lines


def _high_values() -> list[str]:
    """Give R16-R31 (but R29 and R30) distinct values through REX LDI/LHI."""
    lines = []
    for reg in range(16, 32):
        if reg in (29, 30):
            continue
        lines += [
            f"    ldi r{reg}, {(reg * 7 + 3) & 0xFF:#04x}",
            f"    lhi r{reg}, {0x1600 + reg * 0x101:#06x}",
        ]
    return lines


def _prologue() -> list[str]:
    return [
        "    ldi r0, 0",
        "    csrw 0x00, r0",         # FLAGS: the RTL resets I to 1
        "    ldi r15, 0x0F",
        "    lsli r15, 8",           # R15 = 0xF00
        "    ldi r1, 1",
        "    lsli r1, 8",            # R1 = 0x100
        "    csrw 0x04, r1",         # IVT base (cluster-shared on a microcore)
        "    ldi r30, 0x0A",
        "    lsli r30, 8",
        "    ori r30, 0x80",         # R30 = RESULTS
        "    ldi r29, 0",            # trap counter
    ]


def micro_source() -> str:
    lines = [
        "    lbr main",
        f".org {IVT:#x}",
    ]
    lines += ["    .dq trap_handler"] * 16
    lines += [
        f".org {IVT + 0x80:#x}",
        "trap_handler:",
        "    inc r29",                # REX.N
    ]
    lines += _record_csr(0x01)        # PSEL inside the handler
    lines += _record_csr(0x03)        # SPSEL inside the handler
    lines += [
        "    rti",
        "subroutine:",
        "    add r26, r27",
    ]
    lines += _record_csr(0x03)
    lines += [
        "    ret.l",
        "sep_target:",
        "    inc r22",
    ]
    lines += _record_csr(0x01)        # PSEL = 20
    lines += [
        "    trap",                   # saves R20's PC; RTI returns below
        "    inc r22",
        "    sep r3",
        "main:",
    ]
    lines += _prologue()
    lines += _high_values()
    # Low operands and shift counts.
    lines += [
        "    ldi r4, 0x44",
        "    ldi r5, 0x55",
        "    ldi r6, 0x66",
        "    ldi r7, 0x77",
        "    ldi r8, 0x88",
        "    ldi r9, 5",
        "    ldi r10, 7",
        "    ldi r11, 3",
        "    ldi r12, 13",
        "    ldi r13, 9",
    ]

    # INC and DEC through REX.N.
    lines += ["    inc r16", "    inc r31", "    dec r20",
              "    dec r27", "    dec r27"]
    for reg in (16, 31, 20, 27):
        lines += _record(reg)

    # All sixteen ALU operations across both register banks, each followed
    # by FLAGS and the register it wrote.
    for op, rd, rs in (
        ("add", 16, 17), ("adc", 18, 4), ("sub", 5, 19), ("sbb", 20, 21),
        ("and", 22, 23), ("or", 6, 24), ("xor", 25, 7), ("cmp", 26, 27),
        ("mov", 28, 16), ("not", 8, 28), ("neg", 31, 20),
        ("shl", 16, 9), ("shr", 17, 10), ("sar", 31, 11),
        ("rol", 19, 12), ("ror", 23, 13),
    ):
        lines += _capture(f"{op} r{rd}, r{rs}", rd)

    # The IMM family on R16-R31.
    for text, reg in (
        ("addi r16, -3", 16), ("andi r17, 0x3c", 17),
        ("ori r18, 0x81", 18), ("xori r19, 0x55", 19),
        ("cmpi r20, 5", 20), ("subi r21, 2", 21),
    ):
        lines += _capture(text, reg)

    # The edges of the add and subtract family.  C and V come from the exact
    # result (ADC's overflow at 0 + 0x7FFF..FF + 1 and carry at
    # 7 + 0xFFFF..FF + 1; SBB's borrow at 5 - 0xFFFF..FF - 1 and overflow at
    # -1 - 0x7FFF..FF - 1), NEG is 0 - Rs, MOV changes no flag, and SUB and
    # SUBI leave the G a CMP set.  CMP R8, R8 gives C = 1; CMPI of R1 = 0
    # against 1 gives C = 0; CMP R24, R27 gives G = 1.
    lines += [
        "    ldi64 r1, 0x7FFFFFFFFFFFFFFF",
        "    mov r24, r1",
        "    ldi64 r1, 0xFFFFFFFFFFFFFFFF",
        "    mov r25, r1",
        "    ldi64 r1, 0x8000000000000000",
        "    mov r26, r1",
    ]
    set_carry = ["    cmp r8, r8"]
    clear_carry = ["    ldi r1, 0", "    cmpi r1, 1"]
    set_greater = ["    ldi r27, 0", "    cmp r24, r27"]
    for setup, value, text, reg in (
        (set_carry, "ldi r27, 0", "adc r27, r24", 27),
        (set_carry, "ldi r28, 7", "adc r28, r25", 28),
        (clear_carry, "ldi r28, 5", "sbb r28, r25", 28),
        (clear_carry, "mov r22, r25", "sbb r22, r24", 22),
        (clear_carry, "ldi r23, 0", "neg r23, r23", 23),
        (set_carry, "mov r23, r26", "neg r23, r23", 23),
        (set_carry, "ldi r23, 1", "neg r23, r23", 23),
        (set_greater, "ldi r28, 0", "mov r28, r27", 28),
        (set_greater, "ldi r28, 5", "sub r27, r28", 27),
        (set_greater, "ldi r28, 0", "subi r28, 1", 28),
    ):
        lines += [f"    {value}"] + setup + _capture(text, reg)
    for text, reg in (
        ("lsli r22, 4", 22), ("lsri r23, 9", 23), ("asri r31, 2", 31),
        ("lhi r24, 0xbeef", 24),
    ):
        lines.append(f"    {text}")
        lines += _record(reg)

    # MEM: every width with R16-R31 bases and data.
    lines += [
        f"    ldi r24, {DATA >> 8:#04x}",
        "    lsli r24, 8",             # R24 = DATA
        "    str r24, r16",            # REX.DS
        "    ldn r25, r24",
        "    mov r4, r24",
        "    addi r4, 8",
        "    str r4, r17",             # REX.S
        "    ldn r16, r4",             # REX.D
        "    lda r26, r24",            # R24 advances by 8
        "    st.b r24, r18",
        "    ld.b r27, r24",
        "    st.h r24, r19",
        "    ld.h r28, r24",
        "    st.w r24, r20",
        "    ld.w r5, r24",            # REX.S
    ]
    for reg in (25, 16, 26, 24, 27, 28, 5):
        lines += _record(reg)
    lines += [
        "    ldi64 r1, 0x8899AABBCCDDEEF0",
        "    mov r27, r1",
        "    str r24, r27",
        "    ld.sb r16, r24",
        "    ld.sh r17, r24",
        "    ld.sw r18, r24",
        "    ld.d r19, r24, -1",       # DATA
        "    ld.d r20, r24, 0",
    ]
    for reg in (16, 17, 18, 19, 20):
        lines += _record(reg)

    # LDXR, LDXAR and STXD through XSEL = R18.
    lines += [
        f"    ldi r18, {XSEL_AREA >> 8:#04x}",
        "    lsli r18, 8",
        f"    ori r18, {XSEL_AREA & 0xFF:#04x}",
        "    sex r18",                 # REX.N
    ]
    lines += _record_csr(0x02)        # XSEL = 18
    lines += [
        "    stxd r16",
        "    stxd r17",
        "    ldxar r19",
        "    ldxar r20",
        "    ldxr r21",
        "    sex r2",
    ]
    for reg in (19, 20, 21, 18):
        lines += _record(reg)

    # Tier-1 bitfield operations; they set Z and N.
    for text, reg in (
        ("popcnt r16, r17", 16), ("clz r18, r4", 18),
        ("ctz r5, r19", 5), ("bitrev r20, r21", 20),
    ):
        lines += _capture(text, reg)

    # CALL.L R25 with the stack in R15, then in R21 with a TRAP frame.
    lines += [
        "    ldi64 r1, subroutine",
        "    mov r25, r1",
        "    call.l r25",              # REX.S
    ]
    lines += _record(26)
    lines += [
        f"    ldi r21, {R21_STACK >> 8:#04x}",
        "    lsli r21, 8",
        f"    ori r21, {R21_STACK & 0xFF:#04x}",
        "    ldi r0, 21",
        "    csrw 0x03, r0",           # SPSEL = 21
    ]
    lines += _record_csr(0x03)
    lines += [
        "    call.l r25",
        "    trap",
    ]
    lines += _record(21) + _record(26) + _record(29)
    lines += [
        "    ldi r0, 15",
        "    csrw 0x03, r0",
    ]

    # SEP to R20, and a trap taken while R20 is the program counter.
    lines += [
        "    ldi64 r1, sep_target",
        "    mov r20, r1",
        "    sep r20",                 # REX.N
    ]
    lines += _record(20) + _record(22) + _record(29)
    lines += _record_csr(0x01)        # PSEL = 3 again

    # REX before BR and LBR: the prefix's bits do not apply, the length
    # grows by one.
    lines += [
        "    ldi r6, 0",
        "    .db 0xF1",
        "    br rex_br_taken",
        "    inc r6",                  # skipped by the branch
        "rex_br_taken:",
        "    cmp r6, r6",              # Z = 1
        "    .db 0xF2",
        "    brne rex_br_wrong",       # not taken
        "    inc r6",
        "    .db 0xF4",
        "    lbr rex_lbr_taken",
        "    inc r6",                  # skipped
        "rex_lbr_taken:",
        "    inc r6",
        "    lbr rex_br_done",
        "rex_br_wrong:",
        "    ldi r6, 0xEE",
        "rex_br_done:",
    ]
    lines += _record(6)

    # SKIP over prefixed instructions of every length: REX bodies, and the
    # modifiers that change a body's length (EXT.IMM64 LDI, EXT.SKIP's own
    # one-byte body, EXT.ETALU's RROT without a control byte).  Each skipped
    # body would change a register or the flow; R7 counts the markers that
    # run after them.
    lines += ["    ldi r7, 0", "    ldi r4, 0", "    ldi r12, 0"]
    for body in (
        ["inc r16"],                    # 2 bytes
        ["add r17, r18"],               # 3
        ["ldi r19, 0x77"],              # 4
        ["lhi r20, 0x7777"],            # 5
        ["ld.d r21, r24, 0"],           # 4
        [".db 0xF1", "br rex_br_wrong"],  # 3
        ["call.l r25"],                 # 3
        ["lsli r22, 1"],                # 3
        ["popcnt r23, r16"],            # 3
        ["cmpi r16, 1"],                # 4
        ["str r24, r16"],               # 3
        ["sep r20"],                    # 2
        ["sex r19"],                    # 2
        ["ldi64 r12, 0x5555555555555555"],  # 11: EXT.IMM64 LDI
        [".db 0xF0", "addi r4, 1"],     # 4: EXT.IMM64 leaves ADDI alone
        ["skip.ne"],                    # 2: EXT.SKIP + its one-byte body
        [".db 0xF8, 0xE3, 0x07"],       # 3: EXT.ETALU TSYS, no control byte
    ):
        lines += ["    cmp r8, r8", "    skip.eq"]
        lines += [f"    {text}" for text in body]
        lines += ["    inc r7"]
    lines += [
        "    cmp r8, r8",
        "    skip.ne",                 # not taken: the body runs
        "    ldi r19, 0x5A",
        "    inc r7",
    ]
    for reg in (7, 16, 17, 19, 20, 21, 22, 23, 4, 12):
        lines += _record(reg)
    lines += _record_csr(0x01) + _record_csr(0x02) + _record_csr(0x03)

    # EXT.IMM64 before ADDI and LHI is consumed with no effect.
    lines += [
        "    ldi r4, 5",
        "    .db 0xF0",
        "    addi r4, 1",
        "    .db 0xF0",
        "    lhi r4, 0x1234",
    ]
    lines += _record(4)

    # A 64-bit immediate reaches R16-R31 through MOV.
    lines += [
        "    ldi64 r1, 0x0123456789ABCDEF",
        "    mov r31, r1",
        "    halt",
    ]
    return "\n".join(lines) + "\n"


def _fp64(value: float) -> int:
    return ieee_fp.from_double(FP64, value)


def cluster_source() -> str:
    lines = _prologue()
    lines += _high_values()
    lines += [
        "    ldi r4, 0x44",
        "    ldi r5, 7",
        "    ldi r6, 0x66",
    ]
    # The shared MUL/DIV unit.  DIV and UDIV also write the remainder to R0.
    for text, rd in (
        ("mul r16, r17", 16), ("mulh r18, r4", 18), ("umul r6, r19", 6),
        ("umulh r20, r21", 20), ("div r22, r5", 22), ("udiv r23, r24", 23),
        ("mod r25, r5", 25), ("umod r26, r27", 26),
    ):
        if text.startswith(("div", "udiv")):
            lines += _capture(text, rd, 0)
        else:
            lines += _capture(text, rd)

    # The shared FP unit, with FMA's T byte naming R18.
    for reg, value in ((16, 1.5), (17, -2.25), (18, 0.375), (19, 10.0),
                       (20, 3.0), (21, 0.1)):
        lines += [f"    ldi64 r1, {_fp64(value):#x}", f"    mov r{reg}, r1"]
    lines += [
        "    ldi r0, 0",
        "    csrw 0x0D, r0",
        "    fadd.d r16, r17",
        "    fmul.d r22, r19",
        "    fma.d r20, r17, r18",
        "    fms.d r19, r21, r16",
        "    fsqrt.d r23, r19",
        "    mov r5, r18",
        "    fdiv.d r5, r21",          # REX.S, low destination
    ]
    for reg in (16, 22, 20, 19, 23, 5):
        lines += _record(reg)
    lines += _capture("fcmp.d r16, r20")
    lines += _record_csr(0x0D)

    # The shared CRC unit: data from R16-R31, results into them.
    lines += [
        "    crc.mode 0",
        "    crc.init",
        "    crc.b r24, r25",
        "    crc.q r26, r27",
        "    crc.fin r28, r0",
    ]
    for reg in (24, 26, 28):
        lines += _record(reg)

    # The shared SHA-2 engine: sixty-four SHA.DIN feed the bytes 0-63 from
    # R16 into the block buffer at SHA_BUFFER, each copying the offset to
    # R17, and the last compresses the block; SHA.DOUT then reads the eight
    # digest words by R18's value into R20 (docs/isa-reference.md, SHA-2).
    lines += [
        "    ldi r0, 0",
        f"    ldi r1, {SHA_BUFFER >> 8:#04x}",
        "    lsli r1, 8",
        "    csrw 0x16, r1",           # TSRC0 = SHA_BUFFER
        "    sha.init 0",
        "    ldi r16, 0",
        "sha_feed:",
        "    sha.din r17, r16",        # REX.DS
        "    inc r16",                 # REX.N
        "    cmpi r17, 0",             # REX.D
        "    brne sha_feed",
    ]
    lines += _record(17) + _record(0) + _record_csr(0x83)   # SHA_MSGLEN
    lines += ["    ldi r18, 0"]
    for _ in range(8):
        lines += ["    sha.dout r20, r18", "    inc r18"]
        lines += _record(20)
    lines += ["    sha.release", "    halt"]
    return "\n".join(lines) + "\n"


def final_state(cpu, memory) -> list[int]:
    state = [cpu.regs[i] for i in range(32)]
    state += [cpu.flags_pack(), cpu.psel, cpu.xsel, cpu.spsel, cpu.fpcsr]
    state += [int.from_bytes(memory[i:i + 8], "little")
              for i in range(0, MEM_SIZE, 8)]
    return [value & MASK64 for value in state]


def _run(cpu, label: str) -> int:
    steps = 0
    while not cpu.halted:
        steps += 1
        if steps > STEP_LIMIT:
            raise SystemExit(f"{label} did not halt")
        try:
            cpu.step()
        except TrapError as trap:
            cpu._trap(trap.ivec_id)
    return steps


def run_micro(code: bytes) -> tuple[list[int], int]:
    """Run the core-local program on a standalone Python microcore."""
    cpu = Megapad64Micro(mem_size=MEM_SIZE, core_id=4, num_cores=16)
    cpu.load_bytes(0, code)
    cpu.pc = 0
    steps = _run(cpu, "micro_rex")
    return final_state(cpu, cpu.mem), steps


def run_cluster(code: bytes) -> tuple[list[int], int]:
    """Run the shared-unit program on microcore 0 of a Python cluster."""
    memory = bytearray(MEM_SIZE)
    cluster = MicroCluster(cluster_id=0, id_base=4, n=4,
                           shared_mem=memory, mem_size=MEM_SIZE)
    cluster.set_enabled(True)
    cpu = cluster.cores[0]
    memory[:len(code)] = code
    cpu.pc = 0
    steps = _run(cpu, "cluster_rex")
    return final_state(cpu, memory), steps


def outputs() -> dict[str, str]:
    """Return every generated file's name and text."""
    files = {}
    for name, source, runner in (
        ("micro_rex", micro_source(), run_micro),
        ("cluster_rex", cluster_source(), run_cluster),
    ):
        code = assemble(source)
        if len(code) > DATA:
            raise SystemExit(f"{name} program overlaps its data")
        expected, _ = runner(code)
        files[f"{name}_program.hex"] = (
            "// Generated by gen_micro_rex_program.py; do not edit.\n"
            + "".join(f"{byte:02x}\n" for byte in code))
        files[f"{name}_expected.hex"] = (
            "// Generated by gen_micro_rex_program.py; do not edit.\n"
            + EXPECTED_HEADER
            + "".join(f"{value:016x}\n" for value in expected))
    return files


def main() -> None:
    if sys.argv[1:] == ["--check"]:
        stale = [name for name, text in outputs().items()
                 if not (HERE / name).exists()
                 or (HERE / name).read_text() != text]
        if stale:
            raise SystemExit("regenerate with gen_micro_rex_program.py: "
                             + ", ".join(stale) + " differ")
        return
    out = Path(sys.argv[1]) if len(sys.argv) > 1 else HERE
    for name, text in outputs().items():
        (out / name).write_text(text)
    for name, source, runner in (
        ("micro_rex", micro_source(), run_micro),
        ("cluster_rex", cluster_source(), run_cluster),
    ):
        code = assemble(source)
        expected, steps = runner(code)
        records = (expected[30] - RESULTS) // 8
        print(f"{name}: {len(code)} program bytes, {steps} steps, "
              f"{records} recorded values")


if __name__ == "__main__":
    main()
