# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Part 3g & Part 3e verification: microcore kernels, stacks, and cluster parity.

Covers:
- Finding 23 (cluster-shared IVTBASE / CL_IVTBASE across Python and native
  emulators, including trap vectoring on sibling microcores).
- BIOS boot on 1-cluster (8-core) and 3-cluster (16-core) machines: disjoint
  4 KiB per-microcore stack/spill zones, shared micro_ivt_table, idle parking.
- KERNEL: / ;KERNEL / KERNEL? compile-time vocabulary gate, HERE/STATE rollback
  on rejection, and direct-execution trap (-21) on core 0.
- KERNEL-RUN status codes (0, -1, -2, -3), KERNEL-WAIT, KERNEL-STATUS,
  KERNEL-RESULT@, cluster disable/re-enable reset, and non-kernel WAKE-CORE
  refusal (-21).
- Complete admitted vocabulary: register-held stack R20..R27, deep spill and
  refill across [Z-0x1000, Z-0x800), PICK into spilled area, >R/R>/R@,
  arithmetic, bitwise, signed/unsigned comparisons, 8/16/32/64-bit memory &
  SPAD accesses, IF/ELSE/THEN, BEGIN/UNTIL/WHILE/REPEAT/AGAIN, nested
  DO/?DO/LOOP/+LOOP/I/J/LEAVE/UNLOOP/EXIT, kernel-to-kernel calls, RECURSE,
  and CONSTANT/CREATE literals.
- Fault-to-result-code recovery (-9 bus, -10 div0, -21 stack/illegal, -22
  cluster MPU) and healthy reuse after every fault.
- 4-core hardware barrier (latched bit 8 across consecutive rounds) + SPAD
  sharing, also exercising the native scheduler forward-credit fix under
  4-way microcore cluster contention.
- Real 0.1.0 workloads on 4 microcores (1 cluster) and 12 microcores
  (3 clusters): parallel CRC-32C (mode 5), parallel SHA-256, and parallel
  read-only byte/pattern scan verified bit-for-bit against Python references.
"""

from __future__ import annotations

import hashlib
import struct
from pathlib import Path

import pytest

from asm import assemble
from emulator.accel_wrapper import TrapError
from emulator.megapad64 import (
    CSR_CL_IVTBASE,
    CSR_IVT_BASE,
    IVEC_DIV_ZERO,
    Megapad64Micro as _PyMegapad64Micro,
)
from emulator.system import MegapadSystem, MicroCluster
from shared.crc import CRC_MODE_PARAMETERS, crc_update_byte

REPO = Path(__file__).resolve().parents[1]
BIOS_SOURCE = (REPO / "bios.asm").read_text(encoding="utf-8")
BIOS_BYTES = assemble(BIOS_SOURCE)


def _crc_reference(mode: int, data: bytes) -> int:
    poly, width, reflected = CRC_MODE_PARAMETERS[mode]
    mask = (1 << width) - 1
    acc = mask
    for b in data:
        acc = crc_update_byte(acc, b, poly, width, reflected)
    return (acc ^ mask) & mask


def _sha256_pad(data: bytes) -> bytes:
    """FIPS 180-4 single- or multi-block padding for SHA-256."""
    bit_len = len(data) * 8
    padded = bytearray(data)
    padded.append(0x80)
    while (len(padded) % 64) != 56:
        padded.append(0)
    padded.extend(struct.pack(">Q", bit_len))
    return bytes(padded)


class _BiosMachine:
    """Thin Forth REPL harness over a real MegapadSystem running bios.asm."""

    def __init__(self, num_cores: int = 4, num_clusters: int = 1) -> None:
        self.sys = MegapadSystem(
            ram_size=1024 * 1024,
            num_cores=num_cores,
            num_clusters=num_clusters,
        )
        self.sys.load_binary(0, BIOS_BYTES)
        self.sys.boot()
        self._out: list[str] = []
        self.sys.uart.on_tx = lambda b: self._out.append(chr(b))
        self._drain_to_prompt()

    def _drain_to_prompt(self, max_batches: int = 2000) -> str:
        for _ in range(max_batches):
            if (
                self.sys.cpu.idle
                and not self.sys.uart.has_rx_data
                and "".join(self._out).endswith("> ")
            ):
                break
            self.sys.run_batch(10_000)
        text = "".join(self._out)
        assert text.endswith("> "), f"BIOS did not reach prompt: {text[-200:]!r}"
        return text

    def run(self, line: str, *, max_batches: int = 2000) -> str:
        self._out.clear()
        self.sys.uart.inject_input((line + "\n").encode("ascii"))
        raw = self._drain_to_prompt(max_batches=max_batches)
        idx = raw.find("\n")
        body = raw[idx + 1 :] if idx >= 0 else raw
        body = body.replace("\r", "")
        if body.endswith("\n> "):
            body = body[:-3]
        elif body.endswith("> "):
            body = body[:-2]
        return body.strip()

    def run_tokens(self, line: str, *, max_batches: int = 2000) -> list[str]:
        body = self.run(line, max_batches=max_batches)
        assert "ok" in body, f"Expected 'ok' for {line!r}, got {body!r}"
        before_ok = body.rsplit("ok", 1)[0].strip()
        return before_ok.split() if before_ok else []

    def write_ram(self, addr: int, data: bytes) -> None:
        self.sys.cores[0].mem[addr : addr + len(data)] = data

    def read_ram(self, addr: int, size: int) -> bytes:
        return bytes(self.sys.cores[0].mem[addr : addr + size])


@pytest.fixture(scope="module")
def bios_1cl() -> _BiosMachine:
    return _BiosMachine(num_cores=4, num_clusters=1)


# ---------------------------------------------------------------------------
# 1. Finding 23: Cluster-shared IVT base (Python + Native emulators)
# ---------------------------------------------------------------------------


def test_finding23_cluster_shared_ivt_base_python_and_native():
    """Writing IVTBASE (0x04) or CL_IVTBASE (0x73) on one microcore updates the
    cluster's single cl_ivt_base and every sibling microcore, and traps on a
    sibling vector through that shared IVT."""
    # Pure-Python MicroCluster
    shared_mem = bytearray(64 * 1024)
    py_cl = MicroCluster(
        cluster_id=0, id_base=4, mem_size=len(shared_mem), shared_mem=shared_mem
    )
    py_cl.set_enabled(True)
    m0, m1, m2, m3 = py_cl.cores
    assert isinstance(m0, _PyMegapad64Micro)

    m0.csr_write(CSR_IVT_BASE, 0x2000)
    assert py_cl.cl_ivt_base == 0x2000
    for mc in (m0, m1, m2, m3):
        assert mc.ivt_base == 0x2000
        assert mc.csr_read(CSR_IVT_BASE) == 0x2000
        assert mc.csr_read(CSR_CL_IVTBASE) == 0x2000

    m2.csr_write(CSR_CL_IVTBASE, 0x3000)
    assert py_cl.cl_ivt_base == 0x3000
    for mc in (m0, m1, m2, m3):
        assert mc.ivt_base == 0x3000
        assert mc.csr_read(CSR_IVT_BASE) == 0x3000

    # Native MegapadSystem cluster: write IVTBASE on core 4, fault on core 5
    sys_emu = MegapadSystem(ram_size=64 * 1024, num_cores=1, num_clusters=1)
    cl = sys_emu.clusters[0]
    cl.set_enabled(True)
    ivt_addr = 0x1000
    handler_addr = 0x2000
    # Put handler address in IVT[IVEC_DIV_ZERO]
    sys_emu.load_binary(ivt_addr + IVEC_DIV_ZERO * 8, struct.pack("<Q", handler_addr))
    # Handler: ldi r5, 0x77; halt
    sys_emu.load_binary(handler_addr, assemble("ldi r5, 0x77\nhalt"))
    # Core 4 writes IVTBASE = 0x1000 and halts; Core 5 divides by 0
    prog4 = assemble(f"ldi64 r0, {ivt_addr:#x}\ncsrw 0x04, r0\nhalt")
    prog5 = assemble("ldi r1, 10\nldi r2, 0\ndiv r1, r2\nhalt")
    sys_emu.load_binary(0x0200, prog4)
    sys_emu.load_binary(0x0300, prog5)

    c4, c5, c6, c7 = cl.cores
    c4.pc = 0x0200
    c4.sp = 0x4000
    c5.pc = 0x0300
    c5.sp = 0x5000
    c6.halted = True
    c7.halted = True

    for _ in range(10):
        if c4.halted:
            break
        c4.step()
    assert c4.halted
    assert cl.cl_ivt_base == ivt_addr
    for mc in (c4, c5, c6, c7):
        assert mc.ivt_base == ivt_addr
        assert mc.csr_read(CSR_IVT_BASE) == ivt_addr
        assert mc.csr_read(CSR_CL_IVTBASE) == ivt_addr

    for _ in range(20):
        if c5.halted:
            break
        try:
            c5.step()
        except TrapError as trap:
            c5._trap(trap.ivec_id)
    assert c5.halted
    assert c5.regs[5] == 0x77


# ---------------------------------------------------------------------------
# 2. BIOS Boot Layout on 1-Cluster (8-Core) and 3-Cluster (16-Core) Machines
# ---------------------------------------------------------------------------


def test_bios_boot_16_core_microcore_zones_and_idle():
    """All 12 microcores across 3 clusters boot into microcore_idle_loop with
    disjoint 4 KiB stack zones (0xC0000 down to 0xB5000) and shared IVT."""
    m = _BiosMachine(num_cores=4, num_clusters=3)
    assert m.run_tokens("NCORES . N-FULL .") == ["16", "4"]

    expected_ivts = set()
    for cl_idx, cl in enumerate(m.sys.clusters):
        assert cl.enabled
        for local_idx, mc in enumerate(cl.cores):
            cid = 4 + cl_idx * 4 + local_idx
            expected_z = 0x100000 - 4 * 0x10000 - (cid - 4) * 0x1000
            assert mc.core_id == cid
            assert not mc.halted
            assert mc.idle
            assert mc.regs[2] == expected_z
            assert mc.regs[15] == expected_z
            assert mc.regs[31] == expected_z - 0x800
            assert mc.regs[14] == expected_z - 0x800
            assert mc.ivt_base != 0
            assert mc.ivt_base == cl.cl_ivt_base
            expected_ivts.add(mc.ivt_base)
    assert len(expected_ivts) == 1


# ---------------------------------------------------------------------------
# 3. Compile-Time Vocabulary Gate, Self-Protection, and Launch Status Codes
# ---------------------------------------------------------------------------


def test_compile_gate_rejection_rollback_and_direct_trap(bios_1cl: _BiosMachine):
    """Forbidden words are rejected with clean HERE/STATE rollback; direct
    full-core execution of a KERNEL: word or KRN-* primitive traps -21."""
    bios_1cl.run_tokens("KERNEL: K-ID  1+ ;KERNEL")
    bios_1cl.run_tokens(": HOST-ADD1  1+ ;")

    assert bios_1cl.run_tokens("' K-ID KERNEL? . ' HOST-ADD1 KERNEL? . ' + KERNEL? . 0 KERNEL? .") == [
        "-1",
        "0",
        "0",
        "0",
    ]

    # Compile-time rejections must roll back HERE and STATE and never publish
    for idx, bad_body in enumerate([
        "EMIT",
        "ALLOT",
        "THROW",
        "FIND",
        "HOST-ADD1",
        ";",
        "NO-SUCH-WORD-XYZ",
    ]):
        name = f"K-REJ-{idx}"
        bios_1cl.run_tokens("HERE")
        out = bios_1cl.run(f"KERNEL: {name}  {bad_body} ;KERNEL")
        assert "ok" not in out or "forbids" in out or "not found" in out
        # HERE restored, STATE is 0
        assert bios_1cl.run_tokens("HERE = . STATE @ .") == ["-1", "0"]
        # Rejected word is not in the dictionary
        not_found = bios_1cl.run(f"' {name}")
        assert "not found" in not_found.lower()

    # Direct invocation of a KERNEL: word on core 0 traps ILLEGAL_OP (-21)
    bios_1cl.run_tokens("VARIABLE _TRAPPED  0 _TRAPPED !")
    bios_1cl.run_tokens(": _TRAP-CB  _TRAPPED ! ;")
    bios_1cl.run_tokens("' _TRAP-CB FAULT-XT!")
    bios_1cl.run("10 K-ID")
    assert bios_1cl.run_tokens("_TRAPPED @ .") == ["-21"]

    # Direct invocation of kernel-only crypto words on core 0 traps -21
    bios_1cl.run_tokens("0 _TRAPPED !")
    bios_1cl.run("0 KRN-CRC-INIT")
    assert bios_1cl.run_tokens("_TRAPPED @ .") == ["-21"]
    bios_1cl.run_tokens("0 _TRAPPED !")
    bios_1cl.run("KRN-SHA256-INIT")
    assert bios_1cl.run_tokens("_TRAPPED @ .") == ["-21"]
    bios_1cl.run_tokens("0 FAULT-XT!")


def test_launch_status_codes_busy_cluster_reset_and_wake_core_refusal(
    bios_1cl: _BiosMachine,
):
    """KERNEL-RUN validates core range, cluster enable, kernel XT, and busy
    state; non-kernel WAKE-CORE to a microcore fails closed with -21."""
    bios_1cl.run_tokens("KERNEL: K-INC  1+ ;KERNEL")
    bios_1cl.run_tokens(": ORD-WORD  1+ ;")

    # Bad core IDs -> -1 (full core 0, full core 3, out-of-range 8, -1)
    assert bios_1cl.run_tokens("5 ' K-INC 0 KERNEL-RUN .") == ["-1"]
    assert bios_1cl.run_tokens("5 ' K-INC 3 KERNEL-RUN .") == ["-1"]
    assert bios_1cl.run_tokens("5 ' K-INC 8 KERNEL-RUN .") == ["-1"]
    assert bios_1cl.run_tokens("5 ' K-INC -1 KERNEL-RUN .") == ["-1"]
    assert bios_1cl.run_tokens("0 KERNEL-WAIT . 8 KERNEL-WAIT .") == ["-1", "-1"]

    # Non-kernel XT -> -2
    assert bios_1cl.run_tokens("5 ' ORD-WORD 4 KERNEL-RUN .") == ["-2"]
    assert bios_1cl.run_tokens("5 0 4 KERNEL-RUN .") == ["-2"]

    # Normal launch -> 0, wait -> result, KERNEL-RESULT@ persists, KERNEL-STATUS -> 0
    assert bios_1cl.run_tokens("41 ' K-INC 4 KERNEL-RUN . 4 KERNEL-WAIT . 4 KERNEL-RESULT@ . 4 KERNEL-STATUS .") == [
        "0",
        "42",
        "42",
        "0",
    ]

    # Busy (-3): launch a spin-wait kernel gated by a RAM flag
    flag_addr = 0x50400
    bios_1cl.write_ram(flag_addr, struct.pack("<Q", 0))
    bios_1cl.run_tokens(
        f"KERNEL: K-WAITFLAG  BEGIN DUP @ UNTIL @ ;KERNEL"
    )
    assert bios_1cl.run_tokens(f"{flag_addr} ' K-WAITFLAG 4 KERNEL-RUN .") == ["0"]
    # While core 4 spins on flag_addr == 0, status is non-zero and second launch returns -3
    assert bios_1cl.run_tokens("4 KERNEL-STATUS 0<> .") == ["-1"]
    assert bios_1cl.run_tokens("1 ' K-INC 4 KERNEL-RUN .") == ["-3"]
    # Release core 4 and collect result
    bios_1cl.write_ram(flag_addr, struct.pack("<Q", 777))
    assert bios_1cl.run_tokens("4 KERNEL-WAIT .") == ["777"]

    # Non-kernel WAKE-CORE to microcore 4 fails closed with -21 and stays healthy
    bios_1cl.run_tokens("' ORD-WORD 4 WAKE-CORE")
    assert bios_1cl.run_tokens("4 KERNEL-WAIT .") == ["-21"]
    assert bios_1cl.run_tokens("99 ' K-INC 4 KERNEL-RUN . 4 KERNEL-WAIT .") == ["0", "100"]

    # Cluster disable/re-enable resets microcores cleanly
    bios_1cl.run_tokens("0 CLUSTER-EN!")
    assert bios_1cl.run_tokens("5 ' K-INC 4 KERNEL-RUN . 4 KERNEL-WAIT .") == ["-1", "-1"]
    bios_1cl.run_tokens("1 CLUSTER-EN!")
    # Let freshly reset microcores run through microcore_entry -> microcore_idle_loop
    for _ in range(10):
        bios_1cl.sys.run_batch(10_000)
    assert bios_1cl.run_tokens("123 ' K-INC 4 KERNEL-RUN . 4 KERNEL-WAIT .") == ["0", "124"]


# ---------------------------------------------------------------------------
# 4. Full Vocabulary, Spill/Refill, Control Flow, Calls, and Literals
# ---------------------------------------------------------------------------


def test_vocabulary_spill_control_flow_and_recursion(bios_1cl: _BiosMachine):
    """Exercise stack ops, deep spill/refill, PICK, >R/R>/R@, arithmetic,
    bitwise, signed/unsigned comparisons, memory widths, loops, calls, RECURSE,
    and CONSTANT/CREATE buffer literals."""
    # Deep spill (>12 cells deep) + DEPTH + PICK from spilled area + refill
    bios_1cl.run_tokens(
        "KERNEL: K-DEEP "
        "1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 "
        "DEPTH >R "                # R: 17 (arg + 16 pushes)
        "16 PICK >R "              # R: 17, arg (spilled!)
        "15 PICK >R "              # R: 17, arg, 1 (spilled!)
        "0 PICK >R "               # R: 17, arg, 1, 16 (R20)
        "16 0 DO + LOOP "          # sum arg + 1..16 = arg + 136
        "R> + R> + R> + R> + ;KERNEL"
    )
    # arg=100 -> (100+136) + 16 + 1 + 100 + 17 = 370
    assert bios_1cl.run_tokens("100 ' K-DEEP 4 KERNEL-RUN . 4 KERNEL-WAIT .") == ["0", "370"]

    # Stack shuffles: SWAP OVER ROT -ROT NIP TUCK ?DUP 2DUP 2DROP 2SWAP 2OVER
    bios_1cl.run_tokens(
        "KERNEL: K-STACK "
        "DROP 10 20 SWAP OVER "     # 20 10 20
        "ROT -ROT "                 # 20 10 20
        "NIP TUCK "                 # 20 20 20 -> wait: 20 10 20 NIP -> 20 20, TUCK -> 20 20 20
        "+ + "                      # 60
        "0 ?DUP + "                 # 60 (0 not duped)
        "5 ?DUP + + "               # 70 (5 duped -> 5+5+60)
        "1 2 2DUP + >R 2DROP "      # R: 3, stack: 70
        "3 4 5 6 2SWAP 2OVER "      # 5 6 3 4 5 6
        "+ + + + + + R> + ;KERNEL"  # 70 + 29 + 3 = 102
    )
    assert bios_1cl.run_tokens("0 ' K-STACK 5 KERNEL-RUN . 5 KERNEL-WAIT .") == ["0", "102"]

    # Arithmetic, bitwise, signed & unsigned comparisons (including negatives!)
    bios_1cl.run_tokens(
        "KERNEL: K-ARITH "
        "DROP "
        "-7 ABS "                   # 7
        "17 5 /MOD 100 * + + "      # 7 + (3*100 + 2) = 309
        "-10 3 MIN ABS + "          # 309 + 10 = 319
        "-10 3 MAX + "              # 319 + 3 = 322
        "-4 2/ NEGATE + "           # 322 + 2 = 324
        "3 2* 1+ 1- CELL+ + "       # 324 + 14 = 338
        "2 CELLS + "                # 338 + 16 = 354
        "0xF0 0x3C AND 0x05 OR 0x0F XOR + "  # (0x30|5)^0xF = 0x3A (58) -> 412
        "1 4 LSHIFT 2 RSHIFT + "    # 412 + 4 = 416
        "-1 0< NEGATE + "           # 417
        "5 0> NEGATE + "            # 418
        "0 0= NEGATE + "            # 419
        "1 0<> NEGATE + "           # 420
        "-5 2 < NEGATE + "          # 421
        "2 -5 > NEGATE + "          # 422
        "-5 -5 <= NEGATE + "        # 423
        "3 3 >= NEGATE + "          # 424
        "1 -1 U< NEGATE + "         # 425 (1 < 0xFFF... unsigned)
        "-1 1 U> NEGATE + "         # 426
        "TRUE INVERT FALSE = NEGATE + "  # 427
        "3 4 <> NEGATE + ;KERNEL"   # 428
    )
    assert bios_1cl.run_tokens("0 ' K-ARITH 6 KERNEL-RUN . 6 KERNEL-WAIT .") == ["0", "428"]

    # Control flow: IF/ELSE/THEN, BEGIN/WHILE/REPEAT, ?DO, +LOOP, LEAVE, UNLOOP EXIT,
    # kernel-to-kernel call, RECURSE (factorial), CONSTANT/CREATE buffer literal
    bios_1cl.run_tokens("77 CONSTANT K-CONST-77")
    bios_1cl.run_tokens("CREATE K-BUF 64 ALLOT")
    bios_1cl.run_tokens(
        "KERNEL: K-FACT "
        "DUP 1 <= IF DROP 1 EXIT THEN "
        "DUP 1- RECURSE * ;KERNEL"
    )
    bios_1cl.run_tokens(
        "KERNEL: K-CTRL "
        "DUP K-FACT >R "                        # R: fact(arg)
        "0 SWAP 0 ?DO I + LOOP "                # sum 0..arg-1
        "0 10 0 DO I + 2 +LOOP + "              # + (0+2+4+6+8 = 20)
        "0 100 0 DO I 5 = IF LEAVE THEN I + LOOP + "  # + (0+1+2+3+4 = 10)
        "K-CONST-77 + "                         # + 77
        "DUP K-BUF !  10 K-BUF +! "             # K-BUF = val + 10
        "0x1234 K-BUF 8 + W!  K-BUF 8 + W@ "
        "0xABCD0000 K-BUF 16 + L!  K-BUF 16 + L@ "
        "0x5A K-BUF 24 + C!  K-BUF 24 + C@ "
        "+ + DROP "
        "K-BUF @ R> + ;KERNEL"
    )
    # arg=5: fact(5)=120, sum(0..4)=10, +20=30, +10=40, +77=117, +10=127 -> 127+120=247
    assert bios_1cl.run_tokens("5 ' K-CTRL 7 KERNEL-RUN . 7 KERNEL-WAIT .") == ["0", "247"]
    assert bios_1cl.run_tokens("K-BUF 8 + W@ K-BUF 16 + L@ K-BUF 24 + C@ HEX ROT . SWAP . . DECIMAL") == [
        "1234",
        "ABCD0000",
        "5A",
    ]


# ---------------------------------------------------------------------------
# 5. Fault-to-Result-Code Recovery (-9, -10, -21, -22) & Cluster MPU
# ---------------------------------------------------------------------------


def test_fault_to_result_code_and_cluster_mpu_recovery(bios_1cl: _BiosMachine):
    """Microcore faults publish standard negative Forth result codes and leave
    the microcore healthy in supervisor mode for subsequent kernels."""
    bios_1cl.run_tokens("KERNEL: K-OK  DUP + ;KERNEL")
    bios_1cl.run_tokens("KERNEL: K-F-DIV0  0 / ;KERNEL")
    bios_1cl.run_tokens("KERNEL: K-F-MOD0  0 MOD ;KERNEL")
    bios_1cl.run_tokens("KERNEL: K-F-BUS   DROP 0xDEAD00000000 @ ;KERNEL")
    bios_1cl.run_tokens("KERNEL: K-F-UNDER DROP DROP ;KERNEL")
    bios_1cl.run_tokens("KERNEL: K-F-OVER  BEGIN 1 AGAIN ;KERNEL")
    # Cluster MPU: allow [0, 0xC0000), permit SPAD in U-mode, fault on 0xC0000
    bios_1cl.run_tokens(
        "KERNEL: K-F-MPU "
        "DROP 0 CL-MPU-BASE! 0xC0000 CL-MPU-LIMIT! 1 CL-PRIV! "
        "0x55 SPAD 3 + C! "
        "0xC0000 @ ;KERNEL"
    )
    bios_1cl.run_tokens(
        "KERNEL: K-SPAD-CHECK "
        "DROP CL-PRIV@ 1000 * SPAD 3 + C@ + ;KERNEL"
    )

    for core, name, expected_code in [
        (4, "K-F-DIV0", "-10"),
        (5, "K-F-MOD0", "-10"),
        (6, "K-F-BUS", "-9"),
        (7, "K-F-UNDER", "-21"),
        (4, "K-F-OVER", "-21"),
        (4, "K-F-MPU", "-22"),
    ]:
        assert bios_1cl.run_tokens(f"42 ' {name} {core} KERNEL-RUN . {core} KERNEL-WAIT .") == [
            "0",
            expected_code,
        ]
        # Healthy recovery immediately afterward
        assert bios_1cl.run_tokens(f"21 ' K-OK {core} KERNEL-RUN . {core} KERNEL-WAIT .") == [
            "0",
            "42",
        ]

    # Verify SPAD byte write succeeded during U-mode before MPU fault, and
    # CL-PRIV returned to 0 (supervisor mode) after trap recovery!
    assert bios_1cl.run_tokens("0 ' K-SPAD-CHECK 4 KERNEL-RUN . 4 KERNEL-WAIT .") == [
        "0",
        str(0x55),
    ]


# ---------------------------------------------------------------------------
# 6. Hardware Barrier (2 Consecutive Rounds) + SPAD Byte/Qword Lanes
# ---------------------------------------------------------------------------


def test_cluster_barrier_two_rounds_and_spad_lanes(bios_1cl: _BiosMachine):
    """All 4 microcores share SPAD (64-bit and byte lanes) across TWO
    consecutive hardware barrier rounds, proving bit-8 latching and reset."""
    bios_1cl.run_tokens(
        "KERNEL: K-BAR2 "
        "COREID 4 - "                                     # ( arg lane )
        "DUP 8 * SPAD + ROT SWAP ! "                      # SPAD[lane*8] = arg
        "BARRIER-ARRIVE "
        "BEGIN BARRIER-STATUS 256 AND UNTIL "             # round 1 done
        "SPAD @ SPAD 8 + @ + SPAD 16 + @ + SPAD 24 + @ + "  # sum1 = 100
        "OVER 64 + SPAD + SWAP OVER C! "                  # SPAD[64+lane] = sum1 & 0xFF
        "DROP "
        "BARRIER-ARRIVE "
        "BEGIN BARRIER-STATUS 256 AND UNTIL "             # round 2 done
        "SPAD 64 + C@ SPAD 65 + C@ + SPAD 66 + C@ + SPAD 67 + C@ + ;KERNEL"
    )
    out = bios_1cl.run_tokens(
        "10 ' K-BAR2 4 KERNEL-RUN . "
        "20 ' K-BAR2 5 KERNEL-RUN . "
        "30 ' K-BAR2 6 KERNEL-RUN . "
        "40 ' K-BAR2 7 KERNEL-RUN . "
        "4 KERNEL-WAIT . 5 KERNEL-WAIT . 6 KERNEL-WAIT . 7 KERNEL-WAIT ."
    )
    assert out == ["0", "0", "0", "0", "400", "400", "400", "400"]


# ---------------------------------------------------------------------------
# 7. Real 0.1.0 Workloads: Parallel CRC-32C, SHA-256, and Byte/Pattern Scan
#    across 4 Microcores (1 Cluster) and 12 Microcores (3 Clusters)
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("num_clusters", [1, 3])
def test_real_workloads_parallel_crc32c_sha256_and_scan(num_clusters: int):
    """Run real 0.1.0 workloads (CRC-32C mode 5, SHA-256, and read-only
    byte/pattern scan) across 4 microcores (1 cluster) and 12 microcores
    (3 clusters), verified bit-for-bit against Python reference outputs."""
    m = _BiosMachine(num_cores=4, num_clusters=num_clusters)
    n_micro = num_clusters * 4
    cores = [4 + i for i in range(n_micro)]

    # Descriptor table in RAM (3 cells = 24 bytes per microcore):
    #   [+0] buf_addr, [+8] buf_len (or n_blocks), [+16] out_addr (or pattern)
    desc_base = 0x52000
    data_base = 0x54000
    out_base = 0x5C000

    # --- Workload 1: Parallel reflected CRC-32C (mode 5) ---
    m.run_tokens(
        "KERNEL: K-CRC32C "
        "DUP @ SWAP 8 + @ "                     # ( addr len )
        "5 KRN-CRC-INIT "
        "OVER + SWAP ?DO  I C@ KRN-CRC-B  LOOP "
        "KRN-CRC-FIN ;KERNEL"
    )
    crc_inputs = [
        f"chunk-{cid:02d}: The quick brown fox jumps over {cid * 17} lazy dogs!".encode("ascii")
        for cid in cores
    ]
    cursor = data_base
    for idx, (cid, chunk) in enumerate(zip(cores, crc_inputs)):
        m.write_ram(cursor, chunk)
        m.write_ram(desc_base + idx * 24, struct.pack("<QQQ", cursor, len(chunk), 0))
        cursor += (len(chunk) + 63) & ~63

    launch_cmd = " ".join(
        f"{desc_base + idx * 24} ' K-CRC32C {cid} KERNEL-RUN ."
        for idx, cid in enumerate(cores)
    )
    assert m.run_tokens(launch_cmd) == ["0"] * n_micro
    wait_cmd = " ".join(f"{cid} KERNEL-WAIT ." for cid in cores)
    got_crcs = [int(tok) for tok in m.run_tokens(wait_cmd)]
    expected_crcs = [_crc_reference(5, chunk) for chunk in crc_inputs]
    assert got_crcs == expected_crcs

    # --- Workload 2: Parallel SHA-256 (multi-block) ---
    m.run_tokens(
        "KERNEL: K-SHA256-MULTI "
        "DUP @ >R "                             # R: buf_addr
        "DUP 8 + @ >R "                         # R: buf_addr, n_blocks
        "16 + @ >R "                            # R: buf_addr, n_blocks, out_addr
        "KRN-SHA256-INIT "
        "R> R> R> "                             # ( out_addr n_blocks buf_addr )
        "SWAP 0 DO "
        "  DUP KRN-SHA256-BLOCK 64 + "
        "LOOP DROP "                            # ( out_addr )
        "8 0 DO "
        "  I KRN-SHA256-WORD OVER I 4 * + L! "
        "LOOP DROP "
        "KRN-SHA256-RELEASE 0 ;KERNEL"
    )
    sha_inputs = [
        (f"megapad-microcore-sha256-payload-{cid}-" * (1 + (cid % 3))).encode("ascii")
        for cid in cores
    ]
    cursor = data_base
    for idx, (cid, msg) in enumerate(zip(cores, sha_inputs)):
        padded = _sha256_pad(msg)
        n_blocks = len(padded) // 64
        m.write_ram(cursor, padded)
        out_slot = out_base + idx * 32
        m.write_ram(desc_base + idx * 24, struct.pack("<QQQ", cursor, n_blocks, out_slot))
        cursor += len(padded)

    launch_cmd = " ".join(
        f"{desc_base + idx * 24} ' K-SHA256-MULTI {cid} KERNEL-RUN ."
        for idx, cid in enumerate(cores)
    )
    assert m.run_tokens(launch_cmd) == ["0"] * n_micro
    wait_cmd = " ".join(f"{cid} KERNEL-WAIT ." for cid in cores)
    assert m.run_tokens(wait_cmd) == ["0"] * n_micro

    for idx, msg in enumerate(sha_inputs):
        out_slot = out_base + idx * 32
        words = struct.unpack("<8I", m.read_ram(out_slot, 32))
        got_digest = b"".join(struct.pack(">I", w) for w in words)
        assert got_digest == hashlib.sha256(msg).digest()

    # --- Workload 3: Parallel read-only byte & 4-byte pattern scan ---
    # Count occurrences of 4-byte LE tag b"STAR" in disjoint slices of a shared corpus
    tag = b"STAR"
    tag_u32 = struct.unpack("<I", tag)[0]
    m.run_tokens(
        "KERNEL: K-SCAN4 "
        "DUP @ >R "                             # R: start
        "DUP 8 + @ >R "                         # R: start, end_exclusive (len - 3)
        "16 + @ "                               # ( target_u32 )
        "0 R> R> "                              # ( target count len start )
        "SWAP OVER + SWAP ?DO "                 # loop addr in [start, start + len)
        "  I L@ 2 PICK = IF 1+ THEN "
        "LOOP NIP ;KERNEL"
    )
    corpus = (
        b"STARlight over nebula; red giant STAR, binary STARs, pulsar, "
        b"white dwarf, STARcluster, supernova, STARfield, galaxy!\n"
    ) * 16
    m.write_ram(data_base, corpus)
    scan_end = len(corpus) - 3  # valid starting offsets 0 .. len-4
    slice_base = scan_end // n_micro
    slice_rem = scan_end % n_micro
    pos = 0
    expected_counts = []
    for idx, cid in enumerate(cores):
        cnt = slice_base + (1 if idx < slice_rem else 0)
        m.write_ram(
            desc_base + idx * 24,
            struct.pack("<QQQ", data_base + pos, cnt, tag_u32),
        )
        expected_counts.append(
            sum(1 for off in range(pos, pos + cnt) if corpus[off : off + 4] == tag)
        )
        pos += cnt

    launch_cmd = " ".join(
        f"{desc_base + idx * 24} ' K-SCAN4 {cid} KERNEL-RUN ."
        for idx, cid in enumerate(cores)
    )
    assert m.run_tokens(launch_cmd) == ["0"] * n_micro
    wait_cmd = " ".join(f"{cid} KERNEL-WAIT ." for cid in cores)
    got_counts = [int(tok) for tok in m.run_tokens(wait_cmd)]
    assert got_counts == expected_counts
    assert sum(got_counts) == corpus.count(tag)
