# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Focused construction coverage for the semantic simulator server CLI."""

from __future__ import annotations

import os
from pathlib import Path
import subprocess
import sys
import textwrap

import pytest

from shared.storage import (
    SECTOR_SIZE,
    STORAGE_RESULT_WRITE_PROTECTED,
    STORAGE_UNIT_TABLE,
)
from simulator.image_bootstrap import ImageBootstrapError
from simulator.memory import EXTERNAL_BASE, AddressClass
from simulator.session import SEMANTIC_QUANTUM_ENVIRONMENT
from simulator.server import build_argument_parser, prepare_server
from tests.simulator.test_image_bootstrap import _boot_image


def _region_sizes(prepared) -> dict[AddressClass, int]:
    return {
        region.kind: region.size
        for region in prepared.preparation.runtime.memory.regions
    }


def test_server_cli_builds_the_shared_semantic_facade(tmp_path, monkeypatch) -> None:
    now_ns = [7_000_000_000]
    epoch_ms = 1_788_890_400_000
    monkeypatch.setattr("simulator.server.time.time_ns", lambda: epoch_ms * 1_000_000)
    monkeypatch.setattr("simulator.server.time.monotonic_ns", lambda: now_ns[0])
    # The explicit option wins over the environment.
    monkeypatch.setenv(SEMANTIC_QUANTUM_ENVIRONMENT, "40000")
    image = tmp_path / "desktop-simulator.img"
    image.write_bytes(_boot_image())
    args = build_argument_parser().parse_args(
        [
            "--storage",
            str(image),
            "--socket",
            str(tmp_path / "simulator.sock"),
            "--ram-kib",
            "768",
            "--ext-mem-mib",
            "5",
            "--vram-mib",
            "2",
            "--cols",
            "96",
            "--rows",
            "32",
            "--semantic-step-budget",
            "10000",
            "--semantic-quantum-steps",
            "32768",
            "--paused",
        ]
    )

    prepared = prepare_server(args)
    try:
        assert prepared.preparation.boot_filename == b"kdos.f"
        assert prepared.machine.semantic_session.entry == (
            prepared.preparation.root_xt
        )
        assert prepared.machine.paused
        assert prepared.server.machine is prepared.machine
        assert prepared.server.socket_path == str(tmp_path / "simulator.sock")
        assert not (tmp_path / "simulator.sock").exists()
        session = prepared.machine.semantic_session
        assert session.semantic_step_budget == (
            10000 - prepared.preparation.autoexec_semantic_steps
        )
        assert (session.backend.geometry.cols, session.backend.geometry.rows) == (
            96, 32
        )
        assert session.semantic_quantum_steps == 32768
        runtime = prepared.preparation.runtime
        assert (runtime.rtc.uptime_ms, runtime.rtc.epoch_ms) == (0, epoch_ms)
        now_ns[0] += 50_000_000
        assert (runtime.rtc.uptime_ms, runtime.rtc.epoch_ms) == (50, epoch_ms + 50)
        for name, expected in (
            (b"AUTO-RUNS", 1),
            (b"AUTO-COLS", 96),
            (b"AUTO-ROWS", 32),
            (b"SESSION-RUNS", 0),
        ):
            word = runtime.find(name)
            assert word is not None
            assert runtime.memory.read64(word.body_address) == expected
        sizes = _region_sizes(prepared)
        assert sizes[AddressClass.BANK0] == 768 << 10
        assert sizes[AddressClass.EXTERNAL] == 5 << 20
        assert sizes[AddressClass.VRAM] == 2 << 20
        assert sizes[AddressClass.HBW] == 3 << 20
    finally:
        prepared.machine.stop()


def test_server_cli_starts_the_wall_clock_where_it_is_told(
    tmp_path, monkeypatch,
) -> None:
    """--epoch-ms starts the wall clock at its instant instead of the host's
    time, the clock counts as set, and elapsed host time still advances it."""

    now_ns = [7_000_000_000]
    host_ms = 1_788_890_400_000
    start_ms = 1_795_521_600_000  # noon UTC on 2026-11-24
    monkeypatch.setattr("simulator.server.time.time_ns", lambda: host_ms * 1_000_000)
    monkeypatch.setattr("simulator.server.time.monotonic_ns", lambda: now_ns[0])
    image = tmp_path / "desktop-simulator.img"
    image.write_bytes(_boot_image())
    parser = build_argument_parser()
    args = parser.parse_args(
        ["--storage", str(image), "--socket", str(tmp_path / "s.sock"),
         "--epoch-ms", str(start_ms), "--paused"]
    )
    prepared = prepare_server(args)
    try:
        rtc = prepared.preparation.runtime.rtc
        assert rtc.epoch_valid
        assert (rtc.uptime_ms, rtc.epoch_ms) == (0, start_ms)
        now_ns[0] += 50_000_000
        assert (rtc.uptime_ms, rtc.epoch_ms) == (50, start_ms + 50)
    finally:
        prepared.machine.stop()
    for value in ("-1", "1.5", "noon", str(1 << 64)):
        with pytest.raises(SystemExit):
            parser.parse_args(["--storage", str(image), "--epoch-ms", value])
    assert parser.parse_args(
        ["--storage", str(image), "--epoch-ms", str((1 << 64) - 1)]
    ).epoch_ms == (1 << 64) - 1


def test_server_cli_runs_the_cores_it_is_given(tmp_path) -> None:
    image = tmp_path / "desktop-simulator.img"
    image.write_bytes(_boot_image())
    parser = build_argument_parser()
    with pytest.raises(SystemExit):
        parser.parse_args(["--storage", str(image), "--cores", "5"])
    args = parser.parse_args(
        ["--storage", str(image), "--socket", str(tmp_path / "s.sock"),
         "--cores", "2", "--paused"]
    )
    prepared = prepare_server(args)
    try:
        runtime = prepared.preparation.runtime
        assert runtime.cores.full_cores == 2
        status = prepared.machine.status()
        assert [core["core"] for core in status["cores"]] == [0, 1]
    finally:
        prepared.machine.stop()


def test_server_cli_grants_debugging_access_only_when_asked(tmp_path) -> None:
    image = tmp_path / "desktop-simulator.img"
    image.write_bytes(_boot_image())
    parser = build_argument_parser()
    for options, granted in (((), False), (("--debug-access",), True)):
        args = parser.parse_args(
            ["--storage", str(image), "--socket", str(tmp_path / "s.sock"),
             "--paused", *options]
        )
        prepared = prepare_server(args)
        try:
            assert prepared.server.debug_access is granted
        finally:
            prepared.machine.stop()


def _lm1_library() -> Path:
    """LM-1's chiplet module as LM-1's own build leaves it, beside this
    checkout or where LM1_ROOT says.  The test builds nothing."""

    root = Path(__file__).resolve().parents[2]
    lm1 = Path(os.environ["LM1_ROOT"]) if os.environ.get("LM1_ROOT") else root.parent / "lm1"
    library = lm1 / "chiplet" / "build" / "lm1_chiplet.so"
    if not library.is_file():
        pytest.skip(f"no built LM-1 chiplet module at {library}")
    return library


def test_server_cli_attaches_a_chiplet_before_the_boot(tmp_path) -> None:
    library = _lm1_library()
    image = tmp_path / "desktop-simulator.img"
    image.write_bytes(_boot_image())
    parser = build_argument_parser()
    arguments = ["--storage", str(image), "--socket", str(tmp_path / "s.sock"), "--paused"]
    prepared = prepare_server(
        parser.parse_args([
            *arguments,
            "--chiplet", str(library),
            "--chiplet-config", "runtime=1,mem=512K,heap_block=0x10000,region_bytes=0x400",
        ])
    )
    try:
        # The port's STATUS register says a chiplet is present.
        assert prepared.preparation.runtime.chiplet_ports.link.read64(0x88) & 1
    finally:
        prepared.machine.stop()
    plain = prepare_server(parser.parse_args(arguments))
    try:
        assert plain.preparation.runtime.chiplet_ports is None
    finally:
        plain.machine.stop()
    with pytest.raises(ValueError, match="--chiplet-config needs --chiplet"):
        prepare_server(
            parser.parse_args([*arguments, "--chiplet-config", "runtime=1"])
        )
    with pytest.raises(ValueError, match="--chiplet names no file"):
        prepare_server(
            parser.parse_args([*arguments, "--chiplet", str(tmp_path / "absent.so")])
        )


@pytest.mark.skipif(not sys.platform.startswith("linux"), reason="prctl is Linux's")
def test_a_server_can_close_its_memory_to_other_processes() -> None:
    import ctypes

    from shared.session_options import protect_process_memory

    libc = ctypes.CDLL(None, use_errno=True)
    pr_get_dumpable, pr_set_dumpable = 3, 4
    try:
        assert protect_process_memory()
        assert libc.prctl(pr_get_dumpable, 0, 0, 0, 0) == 0
    finally:
        # pytest's process was dumpable, as an ordinary process is.
        libc.prctl(pr_set_dumpable, 1, 0, 0, 0)


def test_server_cli_closes_its_memory_without_debugging_access(tmp_path, monkeypatch) -> None:
    from simulator import server as simulator_server

    class _Stop(Exception):
        pass

    def stop(args):
        raise _Stop

    calls = []
    monkeypatch.setattr(simulator_server, "protect_process_memory",
                        lambda: calls.append(1) or True)
    monkeypatch.setattr(simulator_server, "prepare_server", stop)
    for options, closed in (((), True), (("--debug-access",), False)):
        calls.clear()
        with pytest.raises(_Stop):
            simulator_server.main(["--storage", str(tmp_path / "missing.img"), *options])
        assert bool(calls) == closed


def test_a_screen_profile_needs_debugging_access(tmp_path) -> None:
    image = tmp_path / "desktop-simulator.img"
    image.write_bytes(_boot_image())
    parser = build_argument_parser()
    arguments = ["--storage", str(image), "--socket", str(tmp_path / "s.sock"),
                 "--paused", "--profile-dir", str(tmp_path / "profile")]
    with pytest.raises(ValueError, match="a screen profile needs --debug-access"):
        prepare_server(parser.parse_args(arguments))


def test_server_cli_rejects_unbound_entry_before_exposing_socket(tmp_path) -> None:
    image = tmp_path / "unbound-simulator.img"
    image.write_bytes(_boot_image(autoexec_body=b"1 AUTO-RUNS +!\n"))
    socket_path = tmp_path / "simulator.sock"
    args = build_argument_parser().parse_args(
        ["--storage", str(image), "--socket", str(socket_path)]
    )

    with pytest.raises(ImageBootstrapError, match="did not bind"):
        prepare_server(args)
    assert not socket_path.exists()


def test_server_cli_rejects_emulator_only_arguments_and_missing_images(
    tmp_path,
) -> None:
    parser = build_argument_parser()
    for option in ("--bios", "--audio", "--host-profile"):
        with pytest.raises(SystemExit):
            parser.parse_args(
                ["--storage", str(tmp_path / "missing.img"), option]
            )

    args = parser.parse_args(
        ["--storage", str(tmp_path / "missing.img")]
    )
    with pytest.raises(ValueError, match="storage image does not exist"):
        prepare_server(args)


def test_server_cli_attaches_each_storage_unit_to_its_own_image(tmp_path) -> None:
    """Each storage option attaches its image to its unit.  The settings
    disk and the system disk are attached write-protected: they refuse a
    write and their files stay as they were.  The user disk takes a write,
    and a flush brings its file up to it."""
    parser = build_argument_parser()
    paths = {}
    arguments = []
    for unit in STORAGE_UNIT_TABLE:
        paths[unit] = tmp_path / f"{unit.disk}.img"
        paths[unit].write_bytes(
            _boot_image()
            if unit.number == 0
            else bytes((0x30 + unit.number,)) * ((unit.number + 1) * SECTOR_SIZE)
        )
        arguments += [unit.option, str(paths[unit])]
    assert [unit.option for unit in STORAGE_UNIT_TABLE] == [
        "--storage", "--settings-storage", "--system-storage", "--user-storage",
    ]
    args = parser.parse_args(
        [*arguments, "--socket", str(tmp_path / "simulator.sock"), "--paused"]
    )
    before = {unit: path.read_bytes() for unit, path in paths.items()}

    prepared = prepare_server(args)
    try:
        runtime = prepared.preparation.runtime
        source = EXTERNAL_BASE + (64 << 20)
        payload = b"\xA7" * SECTOR_SIZE
        runtime.memory.write_bytes(source, payload)
        for unit in STORAGE_UNIT_TABLE:
            service = runtime.storage_units[unit.number]
            assert service is getattr(runtime, unit.host_name)
            assert service.present
            assert service.write_protected is unit.write_protected
            assert service.image_path == paths[unit].resolve()
            if unit.number == 0:
                continue
            assert service.image_bytes == before[unit]
            generation = service.media_generation
            written = service.write_checked(
                runtime.memory, source, 0, 1, generation=generation,
            )
            assert service.flush_checked(generation=generation) == 0
            if unit.write_protected:
                assert written == (0, STORAGE_RESULT_WRITE_PROTECTED)
                assert paths[unit].read_bytes() == before[unit]
            else:
                assert written == (1, 0)
                assert paths[unit].read_bytes() == (
                    payload + before[unit][SECTOR_SIZE:]
                )
    finally:
        prepared.machine.stop()


def test_server_cli_leaves_a_unit_without_an_option_empty(tmp_path) -> None:
    image = tmp_path / "boot.img"
    image.write_bytes(_boot_image())
    args = build_argument_parser().parse_args(
        ["--storage", str(image), "--socket", str(tmp_path / "simulator.sock"),
         "--paused"]
    )
    prepared = prepare_server(args)
    try:
        runtime = prepared.preparation.runtime
        assert [service.present for service in runtime.storage_units] == [
            unit.number == 0 for unit in STORAGE_UNIT_TABLE
        ]
    finally:
        prepared.machine.stop()


def test_server_cli_requires_every_given_storage_image_to_exist(tmp_path) -> None:
    """A missing image is an error for every unit, and the server creates
    none: a write-protected medium can never come to hold an image, and a
    session does not start on a disk nobody made."""
    image = tmp_path / "boot.img"
    image.write_bytes(_boot_image())
    missing = tmp_path / "missing.img"
    parser = build_argument_parser()
    for unit in STORAGE_UNIT_TABLE:
        arguments = [unit.option, str(missing)]
        if unit.number != 0:
            arguments += ["--storage", str(image)]
        with pytest.raises(
            ValueError, match=f"^{unit.label} image does not exist"
        ):
            prepare_server(parser.parse_args(arguments))
        assert not missing.exists()
    with pytest.raises(SystemExit):
        parser.parse_args(["--system-storage", str(image)])


def test_server_cli_rejects_invalid_quanta_before_preparing_the_image(
    tmp_path, monkeypatch
) -> None:
    image = tmp_path / "desktop-simulator.img"
    image.write_bytes(_boot_image())
    parser = build_argument_parser()
    for value in ("0", "-1", "fast"):
        with pytest.raises(SystemExit):
            parser.parse_args(
                ["--storage", str(image), "--semantic-quantum-steps", value]
            )

    def prepare_image_bootstrap(**_options):
        pytest.fail("an invalid quantum must fail before autoexec runs")

    monkeypatch.setattr(
        "simulator.server.prepare_image_bootstrap", prepare_image_bootstrap
    )
    monkeypatch.setenv(SEMANTIC_QUANTUM_ENVIRONMENT, "0")
    args = parser.parse_args(
        ["--storage", str(image), "--socket", str(tmp_path / "simulator.sock")]
    )
    with pytest.raises(ValueError, match=SEMANTIC_QUANTUM_ENVIRONMENT):
        prepare_server(args)


@pytest.mark.parametrize(
    "executor,environment,backend",
    [("python", "native", "python"), ("auto", "python", "native")],
)
def test_explicit_executor_overrides_environment_without_mutating_it(
    tmp_path, monkeypatch, executor, environment, backend
) -> None:
    # The simulator needs its native extension whichever executor runs
    # Forth, so the extension is there and auto finds the native executor.
    monkeypatch.setenv("MEGAFORTH_EXECUTOR", environment)
    image = tmp_path / "executor.img"
    image.write_bytes(_boot_image())
    args = build_argument_parser().parse_args(
        [
            "--storage", str(image),
            "--socket", str(tmp_path / "simulator.sock"),
            "--executor", executor,
            "--semantic-step-budget", "10000",
        ]
    )

    prepared = prepare_server(args)
    try:
        runtime = prepared.preparation.runtime
        assert runtime.execution_backend == backend
        native_steps = runtime.native_execution_stats["semantic_steps"]
        assert (native_steps > 0) == (backend == "native")
        auto_runs = runtime.find(b"AUTO-RUNS")
        assert auto_runs is not None
        assert runtime.memory.read64(auto_runs.body_address) == 1
        assert os.environ["MEGAFORTH_EXECUTOR"] == environment
    finally:
        prepared.machine.stop()


def test_requested_native_executor_fails_before_boot_source_or_autoexec(
    tmp_path, monkeypatch
) -> None:
    monkeypatch.setenv("MEGAFORTH_EXECUTOR", "python")
    monkeypatch.setitem(sys.modules, "_megaforth_native", None)

    def evaluate_source(*_args, **_options):
        pytest.fail("an unavailable required executor must fail before source runs")

    monkeypatch.setattr(
        "simulator.image_bootstrap._evaluate_checked_source", evaluate_source
    )
    image = tmp_path / "executor.img"
    image.write_bytes(_boot_image())
    socket_path = tmp_path / "simulator.sock"
    args = build_argument_parser().parse_args(
        [
            "--storage", str(image),
            "--socket", str(socket_path),
            "--executor", "native",
        ]
    )

    with pytest.raises(RuntimeError, match="requires _megaforth_native"):
        prepare_server(args)
    assert not socket_path.exists()
    assert os.environ["MEGAFORTH_EXECUTOR"] == "python"


def test_python_image_session_runs_without_importing_the_emulator_accelerator(
    tmp_path,
) -> None:
    image = tmp_path / "python-only.img"
    image.write_bytes(_boot_image())
    socket_path = tmp_path / "simulator.sock"
    script = textwrap.dedent(
        """
        import importlib.abc
        import sys

        class BlockEmulatorAccelerator(importlib.abc.MetaPathFinder):
            def find_spec(self, fullname, path=None, target=None):
                if fullname == "_mp64_accel":
                    raise AssertionError("semantic session imported _mp64_accel")
                return None

        sys.meta_path.insert(0, BlockEmulatorAccelerator())
        from simulator.server import build_argument_parser, prepare_server

        args = build_argument_parser().parse_args([
            "--storage", sys.argv[1],
            "--socket", sys.argv[2],
            "--executor", "python",
            "--semantic-step-budget", "10000",
            "--semantic-quantum-steps", "1024",
        ])
        prepared = prepare_server(args)
        try:
            runtime = prepared.preparation.runtime
            assert runtime.execution_backend == "python"
            session = prepared.machine.semantic_session
            session.boot()
            result = session.run_boundary()
            assert result.semantic_steps > 0
            for name, expected in ((b"AUTO-RUNS", 1), (b"SESSION-RUNS", 1)):
                word = runtime.find(name)
                assert word is not None
                assert runtime.memory.read64(word.body_address) == expected
            assert runtime.main_context.data.snapshot() == ()
            assert runtime.main_context.returns.snapshot() == ()
            assert "_mp64_accel" not in sys.modules
            assert "emulator.system" not in sys.modules
        finally:
            prepared.machine.stop()
        """
    )
    completed = subprocess.run(
        [sys.executable, "-c", script, str(image), str(socket_path)],
        cwd=Path(__file__).resolve().parents[2],
        capture_output=True,
        text=True,
        timeout=30,
    )
    assert completed.returncode == 0, completed.stdout + completed.stderr
    assert not socket_path.exists()
