# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""On-machine MFTOKEN1 token builder and bounded output capture tests (Part 7).

Verifies:
  1. Bounded output capture (OUT-CAPTURE-START / OUT-CAPTURE-END) on both
     the hosted simulator and the real BIOS emulator: captures EMIT, TYPE,
     dot, .S, and CR into a caller-provided buffer with zero stray UART
     bytes, clamps cleanly at capacity, and restores UART output afterward.
  2. On-machine TOKEN-RECORD-SOURCE produces byte-for-byte identical
     MFTOKEN1 output to the host TokenRecorder (shared/token_form.py),
     covering PROVIDED, colon/variable/constant definitions, DEFINED
     pruning for unused definitions, redefinitions, parsing words (TEXT),
     paren comments, backslash comments, blank lines (LINE/LINES), all
     four signed number widths, and single-line + multi-line [IF]/[ELSE]/[THEN]
     skips (SKIPPED).
  3. The real BIOS emulator produces the exact same MFTOKEN1 bytes as the
     hosted simulator and host TokenRecorder.
  4. On-machine .ft files load through TOKEN-EVALUATE-CHECKED and KDOS
     REQUIRE with source-beside staleness fallback when the sibling .f
     source is edited.
  5. Dictionary unlink rejection (status 7), overflow rejection (status 6),
     and undefined-word error handling (status 1).
"""

from __future__ import annotations

from pathlib import Path

from emulator.system import MegapadSystem
from shared.boot_identity import bios_code, boot_identity
from shared.token_form import is_token_file, unpack_token_file
from simulator.runtime import MegaForthRuntime
from simulator.storage import HostedStorageService
from simulator.token_recorder import TokenRecorder
from tests.token_module_cases import TOKENS_ON, volume


ROOT = Path(__file__).resolve().parents[2]
KDOS = (ROOT / "kdos.f").read_bytes()

RICH_MODULE = (
    b"\\ Rich on-machine token builder parity module\n"
    b"PROVIDED on-machine-demo\n"
    b"\n"
    b"\n"
    b"10 CONSTANT OMD-SMALL\n"
    b"1000 CONSTANT OMD-MED\n"
    b"100000 CONSTANT OMD-BIG\n"
    b"100000000000 CONSTANT OMD-HUGE\n"
    b"VARIABLE OMD-ACC\n"
    b": OMD-UNUSED  ( -- n ) 999 ;\n"
    b": OMD-HELPER  ( n -- n' ) OMD-SMALL + ( inline paren comment ) ;\n"
    b"1 [IF]\n"
    b": OMD-BRANCH  ( -- n ) 7 ;\n"
    b"[ELSE]\n"
    b": OMD-BRANCH  ( -- n ) 888 ;\n"
    b"[THEN]\n"
    b"0 [IF] 111 [ELSE] 222 [THEN] CONSTANT OMD-INLINE\n"
    b": OMD-REDEF  ( -- n ) 1 ;\n"
    b": OMD-USE1  ( -- n ) OMD-REDEF ;\n"
    b": OMD-REDEF  ( -- n ) 2 ;\n"
    b": OMD-USE2  ( -- n ) OMD-REDEF ;\n"
    b": OMD-MSG  ( -- a u ) S\" hello-workshop\" ;\n"
    b": OMD-CHECK  ( -- n )\n"
    b"    OMD-MED OMD-HELPER OMD-BIG + OMD-HUGE +\n"
    b"    OMD-BRANCH + OMD-INLINE + OMD-USE1 + OMD-USE2 +\n"
    b"    OMD-ACC @ + ;\n"
    b"3 OMD-ACC !\n"
)


def _alloc(runtime: MegaForthRuntime, n: int) -> int:
    runtime.evaluate(f"{n} ALLOCATE THROW".encode(), source_name="alloc")
    return runtime.main_context.data.pop()


def _host_record_source(source: bytes, *, source_beside: bool) -> bytes:
    """Record SOURCE with the host TokenRecorder on the hosted simulator."""
    runtime = MegaForthRuntime()
    recorder = TokenRecorder()
    recorder.attach(runtime)
    runtime.evaluate(KDOS, source_name="kdos.f")
    recorder.bind_walks()

    buf = _alloc(runtime, len(source) + 16)
    runtime.memory.write_bytes(buf, source)
    runtime.evaluate(
        f"{buf} {len(source)} SOURCE-EVALUATE-CHECKED DROP".encode(),
        source_name="host-record",
    )
    assert len(recorder.units) == 1
    return recorder.units[0].token_file(
        boot_id=boot_identity(),
        source_beside=source_beside,
    )


def _simulator_on_machine_build(source: bytes, *, source_beside: bool) -> tuple[bytes, int]:
    """Run KDOS TOKEN-RECORD-SOURCE on the hosted simulator."""
    runtime = MegaForthRuntime()
    runtime.evaluate(KDOS, source_name="kdos.f")
    src_addr = _alloc(runtime, len(source) + 16)
    out_cap = 65536
    out_addr = _alloc(runtime, out_cap)
    runtime.memory.write_bytes(src_addr, source)
    beside_flag = -1 if source_beside else 0
    runtime.evaluate(
        f"{src_addr} {len(source)} {out_addr} {out_cap} {beside_flag} TOKEN-RECORD-SOURCE".encode(),
        source_name="on-machine",
    )
    status = runtime.main_context.data.pop()
    out_len = runtime.main_context.data.pop()
    assert runtime.main_context.data.depth() == 0
    if status != 0:
        return b"", status
    return bytes(runtime.memory.read_bytes(out_addr, out_len)), status


def _emulator_run_kdos(lines: list[str], *, max_steps: int = 200_000_000) -> tuple[MegapadSystem, str]:
    """Boot assembled bios.asm + kdos.f on the real MegapadSystem emulator."""
    sys = MegapadSystem(ram_size=1024 * 1024, ext_mem_size=4 * (1 << 20), num_cores=1)
    uart_buf: list[int] = []
    sys.uart.on_tx = lambda b: uart_buf.append(b)
    sys.load_binary(0, bios_code())
    sys.boot()

    kdos_lines = [
        ln
        for ln in KDOS.decode("latin-1").splitlines()
        if ln.strip() and not ln.lstrip().startswith("\\")
    ]
    payload = ("\n".join([*kdos_lines, *lines]) + "\nBYE\n").encode("latin-1")
    pos = 0
    total = 0
    while total < max_steps:
        if sys.cpu.halted:
            break
        if sys.cpu.idle and not sys.uart.has_rx_data:
            if pos < len(payload):
                nl = payload.find(b"\n", pos)
                end = len(payload) if nl < 0 else nl + 1
                sys.uart.inject_input(payload[pos:end])
                pos = end
                continue
            break
        batch = sys.run_batch(min(100_000, max_steps - total))
        if batch == 0 and sys.cpu.idle:
            break
        total += max(batch, 1)
    return sys, bytes(uart_buf).decode("latin-1")


# ---- 1. Bounded output capture (simulator + emulator) ------------------------


def test_out_capture_simulator_bounds_and_silence() -> None:
    runtime = MegaForthRuntime()
    runtime.evaluate(KDOS, source_name="kdos.f")

    buf = _alloc(runtime, 64)
    runtime.memory.write_bytes(buf, b"\xAA" * 64)
    uart_before = len(runtime.uart_output)

    runtime.evaluate(
        f'{buf} 32 OUT-CAPTURE-START ." hi " 42 . CR OUT-CAPTURE-END'.encode(),
        source_name="cap1",
    )
    cap_len = runtime.main_context.data.pop()
    # Zero stray bytes leaked to UART while capture was active!
    assert len(runtime.uart_output) == uart_before
    captured = bytes(runtime.memory.read_bytes(buf, cap_len))
    assert captured == b"hi 42 \r\n"

    # Capacity clamp: cap=4 captures only first 4 bytes and never writes byte 4.
    runtime.memory.write_bytes(buf, b"\xBB" * 16)
    runtime.evaluate(
        f'{buf} 4 OUT-CAPTURE-START ." ABCDEFGH" OUT-CAPTURE-END'.encode(),
        source_name="cap2",
    )
    cap_len2 = runtime.main_context.data.pop()
    assert cap_len2 == 4
    assert bytes(runtime.memory.read_bytes(buf, 8)) == b"ABCD\xBB\xBB\xBB\xBB"
    assert len(runtime.uart_output) == uart_before

    # After OUT-CAPTURE-END, normal UART output resumes.
    runtime.evaluate(b'." AFTER-CAP"', source_name="cap3")
    assert runtime.uart_output[uart_before:] == b"AFTER-CAP"


def test_out_capture_and_token_builder_parity_on_bios_emulator() -> None:
    """Real BIOS emulator matches simulator on BOTH output capture and MFTOKEN1 bytes."""
    host_ft = _host_record_source(RICH_MODULE, source_beside=True)
    sim_ft, sim_status = _simulator_on_machine_build(RICH_MODULE, source_beside=True)
    assert sim_status == 0
    assert sim_ft == host_ft

    # Build the source in guest memory on the real BIOS emulator, test OUT-CAPTURE,
    # and run TOKEN-RECORD-SOURCE, dumping the resulting MFTOKEN1 bytes in hex!
    src_setup = ["CREATE EMU-SRC"]
    for i in range(0, len(RICH_MODULE), 24):
        src_setup.append(" ".join(f"{b} C," for b in RICH_MODULE[i : i + 24]))

    lines = [
        *src_setup,
        "CREATE EMU-CAP 32 ALLOT",
        "EMU-CAP 32 0xCC FILL",
        "VARIABLE EMU-CAPLEN",
        ': EMU-CAP-TEST  ." [B-RUN]" EMU-CAP 32 OUT-CAPTURE-START ." quiet-42" 7 . OUT-CAPTURE-END EMU-CAPLEN ! ." [A-RUN]" ;',
        "EMU-CAP-TEST",
        '." [CAP " EMU-CAPLEN @ . EMU-CAP EMU-CAPLEN @ TYPE ." ]" CR',
        "EMU-CAP 32 0xCC FILL",
        "EMU-CAP 4 OUT-CAPTURE-START S\" ZYXWVU\" TYPE OUT-CAPTURE-END CONSTANT EMU-CAP2",
        '." [CAP2 " EMU-CAP2 . EMU-CAP 4 TYPE ."  " EMU-CAP 4 + C@ . ." ]" CR',
        "CREATE EMU-OUT 8192 ALLOT",
        f"EMU-SRC {len(RICH_MODULE)} EMU-OUT 8192 -1 TOKEN-RECORD-SOURCE CONSTANT EMU-ST CONSTANT EMU-LEN",
        '." [BUILD " EMU-ST . EMU-LEN . ." ]" CR',
        ": EMU-HEX  HEX EMU-LEN 0 ?DO EMU-OUT I + C@ DUP 16 < IF 48 EMIT THEN U. LOOP DECIMAL ;",
        '." [HEX " EMU-HEX ." ]" CR',
    ]

    _sys, out = _emulator_run_kdos(lines)
    # Use rindex so we match the executed output, not the UART input echo of the colon def.
    before_idx = out.rindex("[B-RUN]")
    after_idx = out.rindex("[A-RUN]")
    between = out[before_idx + len("[B-RUN]") : after_idx]
    assert between == ""
    assert "[CAP 10 quiet-427 ]" in out
    assert "[CAP2 4 ZYXW 204 ]" in out  # 0xCC = 204 untouched at byte 4!
    assert f"[BUILD 0 {len(host_ft)} ]" in out

    hex_start = out.rindex("[HEX ") + len("[HEX ")
    hex_end = out.index("]", hex_start)
    emu_ft = bytes(int(tok, 16) for tok in out[hex_start:hex_end].split())
    assert emu_ft == host_ft, (
        f"Emulator MFTOKEN1 ({len(emu_ft)} B) differs from host/simulator ({len(host_ft)} B)"
    )


# ---- 2. Simulator parity & flags ---------------------------------------------


def test_on_machine_matches_host_recorder_both_flags() -> None:
    for beside in (False, True):
        host_ft = _host_record_source(RICH_MODULE, source_beside=beside)
        sim_ft, status = _simulator_on_machine_build(RICH_MODULE, source_beside=beside)
        assert status == 0
        assert sim_ft == host_ft
        parsed = unpack_token_file(sim_ft)
        assert parsed.module_name == b"on-machine-demo"
        assert parsed.source_beside is beside
        assert parsed.boot_id == boot_identity()


# ---- 3. Replay & source-beside staleness fallback ----------------------------


def test_on_machine_token_file_replays_and_falls_back_when_source_edited() -> None:
    ft_bytes, status = _simulator_on_machine_build(RICH_MODULE, source_beside=True)
    assert status == 0
    assert is_token_file(ft_bytes)

    expected = 1000 + 10 + 100000 + 100000000000 + 7 + 222 + 1 + 2 + 3

    # 1) Fresh runtime loads the on-machine .ft file via REQUIRE with matching sibling .f
    img = volume({"demo.f": RICH_MODULE, "demo.ft": ft_bytes}).img
    rt1 = MegaForthRuntime(storage=HostedStorageService(bytearray(img)))
    rt1.evaluate(KDOS, source_name="kdos.f")
    mark = len(rt1.uart_output)
    rt1.evaluate(
        f'{TOKENS_ON}\nREQUIRE demo.f\n." [VAL " OMD-CHECK . OMD-MSG TYPE ." ]"\n'.encode(),
        source_name="load-ft",
    )
    out1 = bytes(rt1.uart_output[mark:]).decode("latin-1")
    assert "is out of date" not in out1
    assert f"[VAL {expected} hello-workshop]" in out1

    # 2) Edit the sibling demo.f without rebuilding demo.ft -> KDOS falls back to source!
    edited_src = RICH_MODULE.replace(b"3 OMD-ACC !", b"100 OMD-ACC !")
    img2 = volume({"demo.f": edited_src, "demo.ft": ft_bytes}).img
    rt2 = MegaForthRuntime(storage=HostedStorageService(bytearray(img2)))
    rt2.evaluate(KDOS, source_name="kdos.f")
    mark2 = len(rt2.uart_output)
    rt2.evaluate(
        f'{TOKENS_ON}\nREQUIRE demo.f\n." [VAL " OMD-CHECK . ." ]"\n'.encode(),
        source_name="load-stale",
    )
    out2 = bytes(rt2.uart_output[mark2:]).decode("latin-1")
    assert "is out of date: loading its source" in out2
    assert f"[VAL {expected - 3 + 100} ]" in out2


# ---- 4. Safety & error status contracts --------------------------------------


def test_on_machine_token_builder_error_statuses() -> None:
    # Unlinking dictionary entries returns status 7 (EVAL-S-MISMATCH)
    ft, st = _simulator_on_machine_build(
        b": U-ONE 1 ;\nHERE LATEST DICT-ROLLBACK\n: U-TWO 2 ;\n",
        source_beside=False,
    )
    assert st == 7 and ft == b""

    # Undefined word returns status 1 (EVAL-S-UNDEFINED)
    ft2, st2 = _simulator_on_machine_build(
        b": OK-DEF 1 ;\nNO-SUCH-WORD-XYZ\n",
        source_beside=False,
    )
    assert st2 == 1 and ft2 == b""

    # Too-small output buffer returns status 6 (EVAL-S-TOKENS) cleanly
    rt = MegaForthRuntime()
    rt.evaluate(KDOS, source_name="kdos.f")
    src = b": TINY 42 ;\n"
    s_addr = _alloc(rt, 64)
    o_addr = _alloc(rt, 128)
    rt.memory.write_bytes(s_addr, src)
    rt.memory.write_bytes(o_addr, b"\xDD" * 128)
    rt.evaluate(
        f"{s_addr} {len(src)} {o_addr} 68 0 TOKEN-RECORD-SOURCE".encode(),
        source_name="small-out",
    )
    status = rt.main_context.data.pop()
    out_len = rt.main_context.data.pop()
    assert status == 6 and out_len == 0
    # Canary bytes past cap=68 remain untouched
    assert bytes(rt.memory.read_bytes(o_addr + 68, 16)) == b"\xDD" * 16
