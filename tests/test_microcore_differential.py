# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Part 3a Stage 7 differential suite: microcore clusters and kernels across
the BIOS emulator, Python hosted simulator, and Native hosted simulator.

Every scenario runs the exact same Forth source on:
  1. Emulator (real ``MegapadSystem`` running ``bios.asm`` JIT)
  2. Hosted Simulator (``execution_backend="python"``)
  3. Hosted Simulator (``execution_backend="native"``)

and asserts bit-for-bit identical guest results across all three backends, plus
exact Python-vs-Native simulator determinism (output, clock, per-core steps).
"""

from __future__ import annotations

import hashlib
import struct
from pathlib import Path

import pytest

from asm import assemble
from emulator.system import MegapadSystem
from shared.cells import MASK64
from shared.crc import CRC_MODE_PARAMETERS, crc_update_byte
from simulator.errors import ForthAbort, SourceError
from simulator.platform import Topology, create_address_space
from simulator.runtime import MegaForthRuntime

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
    bit_len = len(data) * 8
    padded = bytearray(data)
    padded.append(0x80)
    while (len(padded) % 64) != 56:
        padded.append(0)
    padded.extend(struct.pack(">Q", bit_len))
    return bytes(padded)


class _EmuBackend:
    """Forth line runner on a real MegapadSystem running bios.asm."""

    name = "emulator"

    def __init__(self, full_cores: int = 4, clusters: int = 1) -> None:
        self.sys = MegapadSystem(
            ram_size=1024 * 1024,
            num_cores=full_cores,
            num_clusters=clusters,
        )
        self.sys.load_binary(0, BIOS_BYTES)
        self.sys.boot()
        self._out: list[str] = []
        self.sys.uart.on_tx = lambda b: self._out.append(chr(b))
        self._drain_to_prompt()

    def _drain_to_prompt(self, max_batches: int = 4000) -> str:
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

    def run_raw(self, line: str, *, max_batches: int = 4000) -> str:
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

    def run_tokens(self, line: str, *, max_batches: int = 4000) -> list[str]:
        body = self.run_raw(line, max_batches=max_batches)
        assert "ok" in body, f"Emulator expected 'ok' for {line!r}, got {body!r}"
        before_ok = body.rsplit("ok", 1)[0].strip()
        return before_ok.split() if before_ok else []

    def run_expect_compile_error(self, line: str) -> None:
        out = self.run_raw(line)
        assert "ok" not in out or "forbids" in out or "not found" in out

    def run_expect_fault(self, line: str) -> None:
        self.run_raw(line)

    def settle_after_cluster_enable(self) -> None:
        for _ in range(10):
            self.sys.run_batch(10_000)

    def write_ram(self, addr: int, data: bytes) -> None:
        self.sys.cores[0].mem[addr : addr + len(data)] = data

    def read_ram(self, addr: int, size: int) -> bytes:
        return bytes(self.sys.cores[0].mem[addr : addr + size])


class _SimBackend:
    """Forth line runner on a hosted MegaForthRuntime (python or native)."""

    def __init__(
        self,
        full_cores: int = 4,
        clusters: int = 1,
        *,
        executor: str,
    ) -> None:
        self.name = f"sim-{executor}"
        memory = create_address_space(
            bank0_size=1024 * 1024,
            topology=Topology(full_cores=full_cores, clusters=clusters),
        )
        self.rt = MegaForthRuntime(memory=memory, execution_backend=executor)
        # Provide minimal HEX / DECIMAL / . / U. parity if any test needs them
        # (core_words already defines HEX, DECIMAL, ., U.).

    def run_tokens(self, line: str, *, max_batches: int = 4000) -> list[str]:
        del max_batches
        self.rt.drain_uart_output()
        self.rt.evaluate(line.encode("ascii"))
        out = self.rt.drain_uart_output().decode("ascii", "replace").strip()
        return out.split() if out else []

    def run_expect_compile_error(self, line: str) -> None:
        with pytest.raises(SourceError):
            self.rt.evaluate(line.encode("ascii"))
        self.rt.drain_uart_output()

    def run_expect_fault(self, line: str) -> None:
        with pytest.raises(ForthAbort):
            self.rt.evaluate(line.encode("ascii"))
        self.rt.drain_uart_output()

    def settle_after_cluster_enable(self) -> None:
        pass

    def write_ram(self, addr: int, data: bytes) -> None:
        self.rt.memory.write_bytes(addr, data)

    def read_ram(self, addr: int, size: int) -> bytes:
        return self.rt.memory.read_bytes(addr, size)


@pytest.fixture(scope="module")
def backends_1cl() -> tuple[_EmuBackend, _SimBackend, _SimBackend]:
    return (
        _EmuBackend(full_cores=4, clusters=1),
        _SimBackend(full_cores=4, clusters=1, executor="python"),
        _SimBackend(full_cores=4, clusters=1, executor="native"),
    )


def _assert_all_equal(
    backends: tuple[_EmuBackend, _SimBackend, _SimBackend],
    line: str,
    expected: list[str] | None = None,
    *,
    max_batches: int = 4000,
) -> list[str]:
    results = {b.name: b.run_tokens(line, max_batches=max_batches) for b in backends}
    ref = results["emulator"]
    for name, got in results.items():
        assert got == ref, f"Mismatch on {name} for {line!r}: {got!r} != emulator {ref!r}"
    if expected is not None:
        assert ref == expected, f"Unexpected result for {line!r}: {ref!r} != {expected!r}"
    return ref


def _assert_sim_determinism(sim_py: _SimBackend, sim_nat: _SimBackend) -> None:
    """Python and Native simulators agree on clock and every core's semantic steps."""
    assert sim_py.rt.timer.counter == sim_nat.rt.timer.counter
    assert sim_py.rt.cores is not None and sim_nat.rt.cores is not None
    py_steps = [sim_py.rt.cores.steps(c) for c in range(sim_py.rt.cores.total_cores)]
    nat_steps = [sim_nat.rt.cores.steps(c) for c in range(sim_nat.rt.cores.total_cores)]
    assert nat_steps == py_steps


# ---------------------------------------------------------------------------
# 1. Topology, Compile Gate, Rollback, and Direct Full-Core Trap (-21)
# ---------------------------------------------------------------------------


def test_differential_topology_compile_gate_and_direct_trap(
    backends_1cl: tuple[_EmuBackend, _SimBackend, _SimBackend],
) -> None:
    emu, sim_py, sim_nat = backends_1cl

    _assert_all_equal(
        backends_1cl,
        "NCORES . N-FULL . CLUSTER-EN@ 1 AND . 0 MICRO? . 3 MICRO? . 4 MICRO? . 7 MICRO? .",
        ["8", "4", "1", "0", "0", "-1", "-1"],
    )

    _assert_all_equal(backends_1cl, "KERNEL: K-ID  1+ ;KERNEL", [])
    _assert_all_equal(backends_1cl, ": HOST-ADD1  1+ ;", [])
    _assert_all_equal(
        backends_1cl,
        "' K-ID KERNEL? . ' HOST-ADD1 KERNEL? . ' + KERNEL? . 0 KERNEL? .",
        ["-1", "0", "0", "0"],
    )

    # Compile-time rejection must leave HERE unchanged and never publish the word.
    for idx, bad_body in enumerate([
        "EMIT",
        "ALLOT",
        "FIND",
        "HOST-ADD1",
        ";",
        "NO-SUCH-WORD-XYZ",
    ]):
        name = f"K-REJ-{idx}"
        for b in backends_1cl:
            b.run_tokens("HERE")
            b.run_expect_compile_error(f"KERNEL: {name}  {bad_body} ;KERNEL")
            assert b.run_tokens("HERE = .") == ["-1"], f"{b.name} HERE moved on {bad_body}"
        for s in (sim_py, sim_nat):
            assert s.rt.find(name) is None

    # Direct full-core execution of a KERNEL: word or KRN-* primitive traps -21.
    _assert_all_equal(backends_1cl, "VARIABLE _TRAPPED  0 _TRAPPED !", [])
    _assert_all_equal(backends_1cl, ": _TRAP-CB  _TRAPPED ! ;", [])
    _assert_all_equal(backends_1cl, "' _TRAP-CB FAULT-XT!", [])
    for call_expr in ("10 K-ID", "0 KRN-CRC-INIT", "KRN-SHA256-INIT"):
        _assert_all_equal(backends_1cl, "0 _TRAPPED !", [])
        for b in backends_1cl:
            b.run_expect_fault(call_expr)
        _assert_all_equal(backends_1cl, "_TRAPPED @ .", ["-21"])
    _assert_all_equal(backends_1cl, "0 FAULT-XT!", [])

    # Also test calling a kernel from inside a normal colon word (exercises native OP_STOP).
    _assert_all_equal(backends_1cl, ": CALL-K  K-ID ;", [])
    _assert_all_equal(backends_1cl, "' _TRAP-CB FAULT-XT!  0 _TRAPPED !", [])
    for b in backends_1cl:
        b.run_expect_fault("10 CALL-K")
    _assert_all_equal(backends_1cl, "_TRAPPED @ .", ["-21"])
    _assert_all_equal(backends_1cl, "0 FAULT-XT!", [])


# ---------------------------------------------------------------------------
# 2. Launch Status Codes, Busy (-3), WAKE-CORE Refusal (-21), Cluster Reset
# ---------------------------------------------------------------------------


def test_differential_launch_status_busy_wake_refusal_and_reset(
    backends_1cl: tuple[_EmuBackend, _SimBackend, _SimBackend],
) -> None:
    _assert_all_equal(backends_1cl, "KERNEL: K-INC  1+ ;KERNEL", [])
    _assert_all_equal(backends_1cl, ": ORD-WORD  1+ ;", [])

    # Bad cores -> -1; non-kernel XT -> -2
    _assert_all_equal(
        backends_1cl,
        "5 ' K-INC 0 KERNEL-RUN . 5 ' K-INC 3 KERNEL-RUN . "
        "5 ' K-INC 8 KERNEL-RUN . 5 ' K-INC -1 KERNEL-RUN . "
        "0 KERNEL-WAIT . 8 KERNEL-WAIT .",
        ["-1", "-1", "-1", "-1", "-1", "-1"],
    )
    _assert_all_equal(
        backends_1cl,
        "5 ' ORD-WORD 4 KERNEL-RUN . 5 0 4 KERNEL-RUN .",
        ["-2", "-2"],
    )

    # Normal launch -> 0, wait -> result, persisted result, cleared status
    _assert_all_equal(
        backends_1cl,
        "41 ' K-INC 4 KERNEL-RUN . 4 KERNEL-WAIT . 4 KERNEL-RESULT@ . 4 KERNEL-STATUS .",
        ["0", "42", "42", "0"],
    )

    # Compiled colon wrapper using KERNEL-RUN + KERNEL-WAIT (tests retryable turn path)
    _assert_all_equal(
        backends_1cl,
        ": RUN-WAIT-INC ( n core -- status res ) DUP >R ['] K-INC SWAP KERNEL-RUN R> KERNEL-WAIT ;",
        [],
    )
    _assert_all_equal(backends_1cl, "99 5 RUN-WAIT-INC SWAP . .", ["0", "100"])

    # Busy (-3) while microcore 4 spins on RAM flag
    flag_addr = 0x50400
    for b in backends_1cl:
        b.write_ram(flag_addr, struct.pack("<Q", 0))
    _assert_all_equal(
        backends_1cl,
        "KERNEL: K-WAITFLAG  BEGIN DUP @ UNTIL @ ;KERNEL",
        [],
    )
    _assert_all_equal(
        backends_1cl,
        f"{flag_addr} ' K-WAITFLAG 4 KERNEL-RUN .",
        ["0"],
    )
    _assert_all_equal(
        backends_1cl,
        "4 KERNEL-STATUS 0<> . 1 ' K-INC 4 KERNEL-RUN .",
        ["-1", "-3"],
    )
    for b in backends_1cl:
        b.write_ram(flag_addr, struct.pack("<Q", 777))
    _assert_all_equal(backends_1cl, "4 KERNEL-WAIT .", ["777"])

    # Non-kernel WAKE-CORE to microcore 4 -> -21 and stays healthy
    _assert_all_equal(backends_1cl, "' ORD-WORD 4 WAKE-CORE", [])
    _assert_all_equal(backends_1cl, "4 KERNEL-WAIT .", ["-21"])
    _assert_all_equal(
        backends_1cl,
        "99 ' K-INC 4 KERNEL-RUN . 4 KERNEL-WAIT .",
        ["0", "100"],
    )

    # Cluster disable / re-enable reset
    _assert_all_equal(backends_1cl, "0 CLUSTER-EN!", [])
    _assert_all_equal(
        backends_1cl,
        "CLUSTER-EN@ . 5 ' K-INC 4 KERNEL-RUN . 4 KERNEL-WAIT .",
        ["0", "-1", "-1"],
    )
    _assert_all_equal(backends_1cl, "1 CLUSTER-EN!", [])
    for b in backends_1cl:
        b.settle_after_cluster_enable()
    _assert_all_equal(
        backends_1cl,
        "CLUSTER-EN@ . 123 ' K-INC 4 KERNEL-RUN . 4 KERNEL-WAIT .",
        ["1", "0", "124"],
    )


# ---------------------------------------------------------------------------
# 3. Full Admitted Vocabulary: Spill, Arithmetic, Control Flow, Memory, Calls
# ---------------------------------------------------------------------------


def test_differential_vocabulary_spill_control_flow_and_recursion(
    backends_1cl: tuple[_EmuBackend, _SimBackend, _SimBackend],
) -> None:
    _assert_all_equal(
        backends_1cl,
        "KERNEL: K-SPILL "
        "DROP 1 2 3 4 5 6 7 8 9 10 11 12 "
        "DEPTH >R "
        "11 PICK >R "
        "+ + + + + + + + + + + "
        "R> 1000 * + R> 100000 * + ;KERNEL",
        [],
    )
    _assert_all_equal(
        backends_1cl,
        "0 ' K-SPILL 4 KERNEL-RUN . 4 KERNEL-WAIT .",
        ["0", str(12 * 100000 + 1 * 1000 + 78)],
    )

    _assert_all_equal(
        backends_1cl,
        "KERNEL: K-ARITH "
        "DUP 10 + SWAP 3 * + "
        "DUP 7 /MOD + + "
        "-5 ABS + 3 9 MIN + 3 9 MAX + "
        "2* 2/ "
        "0x0F0F 0x00FF AND + "
        "0x00F0 0x000F OR + "
        "0x00FF 0x00AA XOR + "
        "1 4 LSHIFT + 64 2 RSHIFT + "
        "-1 1 < IF 100 + THEN "
        "1 -1 U< IF 1000 + THEN "
        "-1 1 U> IF 200 + THEN "
        "0 0= IF 10 + THEN "
        "-3 0< IF 20 + THEN "
        "3 0> IF 30 + THEN "
        "COREID 10000 * + "
        "COREID MICRO? IF 1 + THEN ;KERNEL",
        [],
    )
    # arg=20: (20+10)+(20*3)=90; 90/7=12 rem 6 -> 108; +5+3+9=125;
    # +15+255+85+16+16=512; +100+1000+200+10+20+30=1872; +50000+1 = 51873
    _assert_all_equal(
        backends_1cl,
        "20 ' K-ARITH 5 KERNEL-RUN . 5 KERNEL-WAIT .",
        ["0", "51873"],
    )

    _assert_all_equal(
        backends_1cl,
        "KERNEL: K-NEST "
        "0 SWAP 0 DO "
        "  3 0 DO "
        "    J 10 * I + + "
        "  LOOP "
        "LOOP ;KERNEL",
        [],
    )
    _assert_all_equal(
        backends_1cl,
        "4 ' K-NEST 6 KERNEL-RUN . 6 KERNEL-WAIT .",
        ["0", "192"],
    )

    _assert_all_equal(backends_1cl, "77 CONSTANT K-CONST-77", [])
    _assert_all_equal(backends_1cl, "CREATE K-BUF 64 ALLOT", [])
    _assert_all_equal(
        backends_1cl,
        "KERNEL: K-FACT DUP 1 <= IF DROP 1 EXIT THEN DUP 1- RECURSE * ;KERNEL",
        [],
    )
    _assert_all_equal(
        backends_1cl,
        "KERNEL: K-CTRL "
        "DUP K-FACT >R "
        "0 SWAP 0 ?DO I + LOOP "
        "0 10 0 DO I + 2 +LOOP + "
        "0 100 0 DO I 5 = IF LEAVE THEN I + LOOP + "
        "K-CONST-77 + "
        "DUP K-BUF !  10 K-BUF +! "
        "0x1234 K-BUF 8 + W!  K-BUF 8 + W@ "
        "0xABCD0000 K-BUF 16 + L!  K-BUF 16 + L@ "
        "0x5A K-BUF 24 + C!  K-BUF 24 + C@ "
        "+ + DROP "
        "K-BUF @ R> + ;KERNEL",
        [],
    )
    _assert_all_equal(
        backends_1cl,
        "5 ' K-CTRL 7 KERNEL-RUN . 7 KERNEL-WAIT .",
        ["0", "247"],
    )
    _assert_all_equal(
        backends_1cl,
        "K-BUF 8 + W@ K-BUF 16 + L@ K-BUF 24 + C@ HEX ROT . SWAP . . DECIMAL",
        ["1234", "ABCD0000", "5A"],
    )


# ---------------------------------------------------------------------------
# 4. Fault-to-Result-Code Recovery (-9, -10, -21, -22) & Cluster MPU
# ---------------------------------------------------------------------------


def test_differential_fault_codes_and_cluster_mpu_recovery(
    backends_1cl: tuple[_EmuBackend, _SimBackend, _SimBackend],
) -> None:
    _assert_all_equal(backends_1cl, "KERNEL: K-OK  DUP + ;KERNEL", [])
    _assert_all_equal(backends_1cl, "KERNEL: K-F-DIV0  0 / ;KERNEL", [])
    _assert_all_equal(backends_1cl, "KERNEL: K-F-MOD0  0 MOD ;KERNEL", [])
    _assert_all_equal(backends_1cl, "KERNEL: K-F-BUS   DROP 0xDEAD00000000 @ ;KERNEL", [])
    _assert_all_equal(backends_1cl, "KERNEL: K-F-UNDER DROP DROP ;KERNEL", [])
    _assert_all_equal(backends_1cl, "KERNEL: K-F-OVER  BEGIN 1 AGAIN ;KERNEL", [])
    _assert_all_equal(
        backends_1cl,
        "KERNEL: K-F-MPU "
        "DROP 0 CL-MPU-BASE! 0xC0000 CL-MPU-LIMIT! 1 CL-PRIV! "
        "0x55 SPAD 3 + C! "
        "0xC0000 @ ;KERNEL",
        [],
    )
    _assert_all_equal(
        backends_1cl,
        "KERNEL: K-SPAD-CHECK "
        "DROP CL-PRIV@ 1000 * SPAD 3 + C@ + ;KERNEL",
        [],
    )

    for core, name, expected_code in [
        (4, "K-F-DIV0", "-10"),
        (5, "K-F-MOD0", "-10"),
        (6, "K-F-BUS", "-9"),
        (7, "K-F-UNDER", "-21"),
        (4, "K-F-OVER", "-21"),
        (4, "K-F-MPU", "-22"),
    ]:
        _assert_all_equal(
            backends_1cl,
            f"42 ' {name} {core} KERNEL-RUN . {core} KERNEL-WAIT .",
            ["0", expected_code],
        )
        _assert_all_equal(
            backends_1cl,
            f"21 ' K-OK {core} KERNEL-RUN . {core} KERNEL-WAIT .",
            ["0", "42"],
        )

    _assert_all_equal(
        backends_1cl,
        "0 ' K-SPAD-CHECK 4 KERNEL-RUN . 4 KERNEL-WAIT .",
        ["0", str(0x55)],
    )


# ---------------------------------------------------------------------------
# 5. Hardware Barrier (2 Consecutive Rounds) + SPAD Byte/Qword Lanes
# ---------------------------------------------------------------------------


def test_differential_barrier_two_rounds_and_spad_lanes(
    backends_1cl: tuple[_EmuBackend, _SimBackend, _SimBackend],
) -> None:
    _assert_all_equal(
        backends_1cl,
        "KERNEL: K-BAR2 "
        "COREID 4 - "
        "DUP 8 * SPAD + ROT SWAP ! "
        "BARRIER-ARRIVE "
        "BEGIN BARRIER-STATUS 256 AND UNTIL "
        "SPAD @ SPAD 8 + @ + SPAD 16 + @ + SPAD 24 + @ + "
        "OVER 64 + SPAD + SWAP OVER C! "
        "DROP "
        "BARRIER-ARRIVE "
        "BEGIN BARRIER-STATUS 256 AND UNTIL "
        "SPAD 64 + C@ SPAD 65 + C@ + SPAD 66 + C@ + SPAD 67 + C@ + "
        "SWAP + ;KERNEL",
        [],
    )
    _assert_all_equal(
        backends_1cl,
        "10 ' K-BAR2 4 KERNEL-RUN . "
        "20 ' K-BAR2 5 KERNEL-RUN . "
        "30 ' K-BAR2 6 KERNEL-RUN . "
        "40 ' K-BAR2 7 KERNEL-RUN . "
        "4 KERNEL-WAIT . 5 KERNEL-WAIT . 6 KERNEL-WAIT . 7 KERNEL-WAIT .",
        ["0", "0", "0", "0", "400", "401", "402", "403"],
    )


# ---------------------------------------------------------------------------
# 6. Parallel 0.1.0 Workloads: CRC-32C, SHA-256, and 4-Byte Pattern Scan
# ---------------------------------------------------------------------------


def test_differential_parallel_crc32c_sha256_and_scan_1cluster(
    backends_1cl: tuple[_EmuBackend, _SimBackend, _SimBackend],
) -> None:
    emu, sim_py, sim_nat = backends_1cl

    # --- 6a. 4-way Parallel CRC-32C (mode 5) ---
    base_addr = 0x51000
    chunk_len = 256
    chunks = [
        bytes(((c * 37 + i * 13 + 7) & 0xFF) for i in range(chunk_len))
        for c in range(4)
    ]
    for i, ch in enumerate(chunks):
        for b in backends_1cl:
            b.write_ram(base_addr + i * chunk_len, ch)

    _assert_all_equal(
        backends_1cl,
        f"KERNEL: K-CRC32C "
        f"5 KRN-CRC-INIT "
        f"DUP {chunk_len} + SWAP DO I @ KRN-CRC-Q 8 +LOOP "
        f"KRN-CRC-FIN ;KERNEL",
        [],
    )
    expected_crcs = [str(_crc_reference(5, ch)) for ch in chunks]
    _assert_all_equal(
        backends_1cl,
        f"{base_addr} ' K-CRC32C 4 KERNEL-RUN DROP "
        f"{base_addr + chunk_len} ' K-CRC32C 5 KERNEL-RUN DROP "
        f"{base_addr + 2 * chunk_len} ' K-CRC32C 6 KERNEL-RUN DROP "
        f"{base_addr + 3 * chunk_len} ' K-CRC32C 7 KERNEL-RUN DROP "
        f"4 KERNEL-WAIT . 5 KERNEL-WAIT . 6 KERNEL-WAIT . 7 KERNEL-WAIT .",
        expected_crcs,
    )

    # --- 6b. 4-way Parallel SHA-256 ---
    sha_in = 0x52000
    sha_out = 0x53000
    sha_msgs = [
        b"megapad microcore lane 0 payload",
        b"akashic ext4 block checksum lane 1",
        b"parallel sha256 cluster arbitration lane 2 with two blocks!" + b"X" * 30,
        b"",
    ]
    expected_digests = [hashlib.sha256(m).digest() for m in sha_msgs]
    for idx, msg in enumerate(sha_msgs):
        padded = _sha256_pad(msg)
        nblocks = len(padded) // 64
        in_ptr = sha_in + idx * 256
        out_ptr = sha_out + idx * 32
        desc = sha_in + 1024 + idx * 24
        for b in backends_1cl:
            b.write_ram(in_ptr, padded)
            b.write_ram(desc, struct.pack("<QQQ", in_ptr, nblocks, out_ptr))

    _assert_all_equal(
        backends_1cl,
        "KERNEL: K-SHA256 "
        "DUP @ >R  DUP 8 + @ >R  16 + @ >R "
        "KRN-SHA256-INIT "
        "R> R> R> "
        "SWAP 0 DO DUP KRN-SHA256-BLOCK 64 + LOOP DROP "
        "8 0 DO I KRN-SHA256-WORD OVER I 4 * + L! LOOP "
        "KRN-SHA256-RELEASE ;KERNEL",
        [],
    )
    desc_base = sha_in + 1024
    _assert_all_equal(
        backends_1cl,
        f"{desc_base} ' K-SHA256 4 KERNEL-RUN DROP "
        f"{desc_base + 24} ' K-SHA256 5 KERNEL-RUN DROP "
        f"{desc_base + 48} ' K-SHA256 6 KERNEL-RUN DROP "
        f"{desc_base + 72} ' K-SHA256 7 KERNEL-RUN DROP "
        f"4 KERNEL-WAIT DROP 5 KERNEL-WAIT DROP 6 KERNEL-WAIT DROP 7 KERNEL-WAIT DROP",
        [],
    )
    for idx, exp in enumerate(expected_digests):
        for b in backends_1cl:
            raw = b.read_ram(sha_out + idx * 32, 32)
            words = struct.unpack("<8I", raw)
            got = b"".join(struct.pack(">I", w) for w in words)
            assert got == exp, f"{b.name} SHA-256 lane {idx} mismatch"

    # --- 6c. 4-way Parallel 4-byte pattern scan ---
    scan_addr = 0x54000
    haystack = bytearray(b"abcd" * 256)
    target = 0x54414721  # "!GAT" little-endian
    expected_counts = [1, 3, 2, 4]
    for lane, cnt in enumerate(expected_counts):
        for k in range(cnt):
            off = lane * 256 + 16 + k * 40
            struct.pack_into("<I", haystack, off, target)
    for b in backends_1cl:
        b.write_ram(scan_addr, bytes(haystack))

    _assert_all_equal(
        backends_1cl,
        f"KERNEL: K-SCAN4 "
        f"0 SWAP DUP 253 + SWAP DO "
        f"  I L@ {target} = IF 1+ THEN "
        f"LOOP ;KERNEL",
        [],
    )
    _assert_all_equal(
        backends_1cl,
        f"{scan_addr} ' K-SCAN4 4 KERNEL-RUN DROP "
        f"{scan_addr + 256} ' K-SCAN4 5 KERNEL-RUN DROP "
        f"{scan_addr + 512} ' K-SCAN4 6 KERNEL-RUN DROP "
        f"{scan_addr + 768} ' K-SCAN4 7 KERNEL-RUN DROP "
        f"4 KERNEL-WAIT . 5 KERNEL-WAIT . 6 KERNEL-WAIT . 7 KERNEL-WAIT .",
        [str(c) for c in expected_counts],
    )

    # Exact Python-vs-Native simulator determinism across the entire module fixture!
    _assert_sim_determinism(sim_py, sim_nat)


# ---------------------------------------------------------------------------
# 7. 12-Way Parallel Workload Across All 3 Clusters (16-Core Machine)
# ---------------------------------------------------------------------------


def test_differential_12_microcores_3_clusters_parallel_crc_and_scan() -> None:
    """All 12 microcores across 3 clusters execute parallel CRC-32C and pattern
    scan bit-for-bit identically across emulator, Python sim, and Native sim."""
    backends = (
        _EmuBackend(full_cores=4, clusters=3),
        _SimBackend(full_cores=4, clusters=3, executor="python"),
        _SimBackend(full_cores=4, clusters=3, executor="native"),
    )
    _assert_all_equal(backends, "NCORES . N-FULL . CLUSTER-EN@ 7 AND .", ["16", "4", "7"])

    base_addr = 0x56000
    chunk_len = 64
    chunks = [
        bytes(((lane * 53 + i * 17 + 3) & 0xFF) for i in range(chunk_len))
        for lane in range(12)
    ]
    for lane, ch in enumerate(chunks):
        for b in backends:
            b.write_ram(base_addr + lane * chunk_len, ch)

    _assert_all_equal(
        backends,
        f"KERNEL: K-CRC12 "
        f"5 KRN-CRC-INIT "
        f"DUP {chunk_len} + SWAP DO I @ KRN-CRC-Q 8 +LOOP "
        f"KRN-CRC-FIN ;KERNEL",
        [],
    )
    launch = " ".join(
        f"{base_addr + lane * chunk_len} ' K-CRC12 {4 + lane} KERNEL-RUN DROP"
        for lane in range(12)
    )
    collect = " ".join(f"{4 + lane} KERNEL-WAIT ." for lane in range(12))
    expected = [str(_crc_reference(5, ch)) for ch in chunks]
    _assert_all_equal(backends, f"{launch} {collect}", expected)

    _assert_sim_determinism(backends[1], backends[2])


# ---------------------------------------------------------------------------
# 8. Simulator Topology Coverage: (1, 1) and (1, 0) Boundary Parity
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("executor", ("python", "native"))
def test_simulator_one_full_core_one_cluster_and_zero_cluster_guards(
    executor: str,
) -> None:
    """Topology(1, 1) boots 1 full core + 4 microcores (IDs 1..4) and executes
    kernels cleanly; Topology(1, 0) fails closed on KERNEL-RUN / KERNEL-WAIT."""
    sim_1_1 = _SimBackend(full_cores=1, clusters=1, executor=executor)
    assert sim_1_1.run_tokens("NCORES . N-FULL . CLUSTER-EN@ .") == ["5", "1", "1"]
    sim_1_1.run_tokens("KERNEL: K-ID-ADD  COREID 100 * + ;KERNEL")
    assert sim_1_1.run_tokens(
        "1 ' K-ID-ADD 1 KERNEL-RUN . "
        "2 ' K-ID-ADD 2 KERNEL-RUN . "
        "3 ' K-ID-ADD 3 KERNEL-RUN . "
        "4 ' K-ID-ADD 4 KERNEL-RUN . "
        "1 KERNEL-WAIT . 2 KERNEL-WAIT . 3 KERNEL-WAIT . 4 KERNEL-WAIT ."
    ) == ["0", "0", "0", "0", "101", "202", "303", "404"]

    # Zero-cluster machine: KERNEL: compiles, KERNEL? returns -1, KERNEL-RUN/WAIT return -1
    sim_1_0 = _SimBackend(full_cores=1, clusters=0, executor=executor)
    sim_1_0.run_tokens("KERNEL: K-ONLY  1+ ;KERNEL")
    assert sim_1_0.run_tokens(
        "' K-ONLY KERNEL? . 5 ' K-ONLY 1 KERNEL-RUN . 1 KERNEL-WAIT . "
        "1 KERNEL-STATUS . 1 KERNEL-RESULT@ ."
    ) == ["-1", "-1", "-1", "0", "0"]
    assert sim_1_0.rt.memory.read64(0xFFFF_FF00_0000_0318) == 0
    assert (
        sim_1_0.rt.find("K-ONLY") is not None
        and sim_1_0.rt.is_kernel_xt(sim_1_0.rt.find("K-ONLY").xt)
    )
    # Direct execution of K-ONLY on core 0 still traps -21 (even with 0 clusters)
    sim_1_0.run_tokens("VARIABLE T  0 T !  : CB T ! ;  ' CB FAULT-XT!")
    sim_1_0.run_expect_fault("5 K-ONLY")
    assert sim_1_0.run_tokens("T @ .") == ["-21"]
    assert MASK64 == (1 << 64) - 1
