#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Start a shared MegaPad semantic-simulator session from an MP64FS image."""

from __future__ import annotations

import argparse
import os
import signal
import time
from dataclasses import dataclass
from pathlib import Path
from typing import TYPE_CHECKING

from shared.session_options import (
    add_debug_option,
    add_network_options,
    add_storage_options,
    add_wall_clock_option,
    configured_production_executor,
    link_pace,
    protect_process_memory,
    report_debugging,
    report_network,
    retained_policy,
    rich_terminal_policy,
    wall_clock_start_ms,
)
from shared.screen_profile import ScreenChangeProfile
from shared.storage import STORAGE_UNIT_TABLE
from shared_session import DEFAULT_SOCKET, SessionServer
from simulator.image_bootstrap import (
    ImageBootstrapPreparation,
    prepare_image_bootstrap,
)
from simulator.platform import Topology, create_address_space
from simulator.session import (
    DEFAULT_SEMANTIC_QUANTUM_STEPS,
    SEMANTIC_QUANTUM_ENVIRONMENT,
    SimulatorMachineSession,
    SimulatorSharedMachine,
    configured_semantic_quantum_steps,
)
from simulator import storage as storage_service

if TYPE_CHECKING:
    # The class loads with the simulator's extension on first use.
    from simulator.storage import HostedStorageService


_CANONICAL_HBW_MIB = 3


@dataclass(frozen=True, slots=True)
class PreparedSimulatorServer:
    """One prepared image, semantic machine facade, and server authority,
    with the machine's network card when it has one."""

    preparation: ImageBootstrapPreparation
    machine: SimulatorSharedMachine
    server: SessionServer
    network: object | None = None


def _positive_int(value: str) -> int:
    try:
        parsed = int(value)
    except ValueError as exc:
        raise argparse.ArgumentTypeError("must be an integer") from exc
    if parsed <= 0:
        raise argparse.ArgumentTypeError("must be positive")
    return parsed


def _nonnegative_int(value: str) -> int:
    try:
        parsed = int(value)
    except ValueError as exc:
        raise argparse.ArgumentTypeError("must be an integer") from exc
    if parsed < 0:
        raise argparse.ArgumentTypeError("must not be negative")
    return parsed


def storage_image_paths(args) -> tuple[Path | None, ...]:
    """The image a session attaches to each storage unit, in unit order;
    None leaves the unit without a medium.  Every image given must exist."""

    paths = []
    for unit in STORAGE_UNIT_TABLE:
        path = getattr(args, unit.host_name)
        if path is not None:
            path = path.resolve()
            if not path.is_file():
                raise ValueError(f"{unit.label} image does not exist: {path}")
        paths.append(path)
    return tuple(paths)


def storage_services(
    paths: tuple[Path | None, ...],
) -> dict[str, HostedStorageService | None]:
    """Each storage unit's disk by the runtime argument that takes it: the
    unit's image, write-protected where its medium is, or None for no
    medium."""

    return {
        unit.host_name: (
            None
            if path is None
            else storage_service.HostedStorageService(
                image_path=path, write_protected=unit.write_protected,
            )
        )
        for unit, path in zip(STORAGE_UNIT_TABLE, paths, strict=True)
    }


def build_argument_parser(
    *,
    description: str = "Run a shared MegaPad semantic-simulator session",
) -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=description)
    add_storage_options(parser, path_type=Path, boot_required=True)
    parser.add_argument("--socket", default=DEFAULT_SOCKET)
    parser.add_argument(
        "--cores",
        type=int,
        choices=(1, 2, 3, 4),
        default=1,
        help="full cores, which run in rounds (default 1)",
    )
    parser.add_argument("--ram-kib", type=_positive_int, default=1024)
    parser.add_argument("--ext-mem-mib", type=_nonnegative_int, default=128)
    parser.add_argument("--vram-mib", type=_nonnegative_int, default=4)
    parser.add_argument("--cols", type=_positive_int, default=80)
    parser.add_argument("--rows", type=_positive_int, default=30)
    parser.add_argument(
        "--executor",
        choices=("python", "native", "auto"),
        help=(
            "semantic executor for source preparation and live execution; "
            "defaults to MEGAFORTH_EXECUTOR, otherwise required native; "
            "only auto permits a Python fallback"
        ),
    )
    parser.add_argument(
        "--semantic-step-budget",
        type=_positive_int,
        help="optional cumulative budget for autoexec preparation and live dispatch",
    )
    parser.add_argument(
        "--semantic-quantum-steps",
        type=_positive_int,
        help=(
            "semantic steps between host owner boundaries; defaults to "
            f"{SEMANTIC_QUANTUM_ENVIRONMENT}, else "
            f"{DEFAULT_SEMANTIC_QUANTUM_STEPS['native']} with the native "
            f"executor and {DEFAULT_SEMANTIC_QUANTUM_STEPS['python']} with "
            "the Python reference"
        ),
    )
    parser.add_argument(
        "--rich-terminal-policy",
        type=rich_terminal_policy,
        metavar="JSON",
        help=(
            "attach the optional rich terminal with the complete "
            "caller-owned JSON policy"
        ),
    )
    parser.add_argument(
        "--retained-terminal-policy",
        type=retained_policy,
        metavar="JSON",
        help=(
            "enable RETAINED-1 with the complete caller-owned JSON policy; "
            "requires --rich-terminal-policy"
        ),
    )
    parser.add_argument(
        "--terminal-link-pace",
        type=link_pace,
        metavar="BYTES_PER_SECOND:FRAME_US",
        help=(
            "for testing, pace the guest-to-terminal link at BYTES_PER_SECOND "
            "and advertise resource chunks it carries in one FRAME_US frame "
            "time; requires --rich-terminal-policy"
        ),
    )
    parser.add_argument(
        "--profile-dir",
        type=Path,
        metavar="DIR",
        help=(
            "for diagnosis, write each PRESENT the guest sends and the guest "
            "steps spent under each word into DIR (presents.jsonl, "
            "guest-words.jsonl); changes nothing the guest or terminal does. "
            "MEGAPAD_PROFILE_CHAINS and MEGAPAD_PROFILE_CHAIN_DEPTH, when set, "
            "keep that many call chains an interval and words a chain "
            "(0 for all)"
        ),
    )
    add_network_options(parser)
    add_debug_option(parser)
    add_wall_clock_option(parser)
    parser.add_argument(
        "--chiplet",
        metavar="MODULE",
        type=Path,
        help=(
            "attach a chiplet's model, a library built against "
            "shared/accel/chiplet_module.h such as LM1's, to the first "
            "chiplet port before the boot script runs"
        ),
    )
    parser.add_argument(
        "--chiplet-config",
        metavar="CONFIG",
        default="",
        help=(
            "configuration string passed to the chiplet module attached "
            "with --chiplet (for example runtime=1,mem=512K,...)"
        ),
    )
    parser.add_argument("--paused", action="store_true")
    return parser


def _profile_chain_limits() -> dict:
    """The profile's call-chain limits from the environment; 0 keeps all."""

    limits = {}
    for key, name in (("chains_kept", "MEGAPAD_PROFILE_CHAINS"),
                      ("chain_depth", "MEGAPAD_PROFILE_CHAIN_DEPTH")):
        value = os.environ.get(name)
        if value is not None:
            count = int(value)
            if count < 0:
                raise ValueError(f"{name} must not be negative")
            limits[key] = count or None
    return limits


def prepare_server(args: argparse.Namespace) -> PreparedSimulatorServer:
    """Build, but do not start, one server from validated CLI arguments."""

    if (
        args.retained_terminal_policy is not None
        and args.rich_terminal_policy is None
    ):
        raise ValueError(
            "--retained-terminal-policy requires --rich-terminal-policy"
        )
    if args.terminal_link_pace is not None and args.rich_terminal_policy is None:
        raise ValueError("--terminal-link-pace requires --rich-terminal-policy")
    if args.profile_dir is not None and not args.debug_access:
        raise ValueError("a screen profile needs --debug-access")
    image_paths = storage_image_paths(args)
    executor = configured_production_executor(args.executor)
    # Resolve the environment before image preparation so a bad value fails
    # without first running autoexec. None selects the executor's default.
    quantum_steps = configured_semantic_quantum_steps(
        args.semantic_quantum_steps
    )

    rich_terminal = None
    if args.rich_terminal_policy is not None:
        rich_terminal = args.rich_terminal_policy.configuration(
            args.cols,
            args.rows,
            retained_policy=args.retained_terminal_policy,
            link_pace=args.terminal_link_pace,
        )

    if args.chiplet is None and args.chiplet_config:
        raise ValueError("--chiplet-config needs --chiplet")
    if args.chiplet is not None and not args.chiplet.is_file():
        raise ValueError(f"--chiplet names no file: {args.chiplet}")
    memory = create_address_space(
        topology=Topology(full_cores=args.cores),
        bank0_size=args.ram_kib << 10,
        external_size=args.ext_mem_mib << 20,
        vram_size=args.vram_mib << 20,
        hbw_size=_CANONICAL_HBW_MIB << 20,
        initial_epoch_ms=wall_clock_start_ms(args),
        chiplet_ports=0 if args.chiplet is None else 1,
    )
    memory.mmio.rtc.bind_monotonic_clock(time.monotonic_ns)
    services = storage_services(image_paths)
    card = None
    runtime = None
    if args.nic is None and args.local_access:
        raise ValueError("--local-access needs --nic slirp")
    if args.nic is None and args.forward:
        raise ValueError("--forward needs --nic slirp")
    if args.nic is not None or args.chiplet is not None:
        # A network card and a chiplet are attached before the boot script
        # runs: it may ask DHCP for the machine's address, and it reads the
        # chiplet ports' identity records.
        from simulator.runtime import MegaForthRuntime

        runtime = MegaForthRuntime(memory=memory, **services, execution_backend=executor)
    if args.chiplet is not None:
        runtime.chiplet_ports.attach_module(
            0, args.chiplet.resolve(), args.chiplet_config or ""
        )
        if args.chiplet_config:
            runtime.chiplet_ports.set_budget(0, 4096)
    if args.nic is not None:
        from nic_backends import backend_from_spec
        from simulator.network import NetworkCard

        card = NetworkCard(backend_from_spec(args.nic, local_access=args.local_access,
                                             forwards=tuple(args.forward)))
        runtime.attach_network(card)
        card.start()
    try:
        preparation = prepare_image_bootstrap(
            memory=memory,
            **services,
            terminal_cols=args.cols,
            terminal_rows=args.rows,
            semantic_step_budget=args.semantic_step_budget,
            execution_backend=None if runtime is not None else executor,
            runtime=runtime,
        )
    except BaseException:
        if card is not None:
            card.stop()
        raise
    session = SimulatorMachineSession(
        preparation.runtime,
        preparation.root_xt,
        cols=args.cols,
        rows=args.rows,
        semantic_step_budget=(
            None
            if args.semantic_step_budget is None
            else args.semantic_step_budget - preparation.autoexec_semantic_steps
        ),
        semantic_quantum_steps=quantum_steps,
        rich_terminal=rich_terminal,
        screen_profile=(
            None
            if args.profile_dir is None
            else ScreenChangeProfile(args.profile_dir, **_profile_chain_limits())
        ),
    )
    machine = SimulatorSharedMachine(session)
    machine.paused = args.paused
    return PreparedSimulatorServer(
        preparation=preparation,
        machine=machine,
        server=SessionServer(machine, args.socket, debug_access=args.debug_access),
        network=card,
    )


def main(argv: list[str] | None = None) -> int:
    parser = build_argument_parser()
    args = parser.parse_args(argv)
    protected = False if args.debug_access else protect_process_memory()
    try:
        prepared = prepare_server(args)
    except (OSError, RuntimeError, TypeError, ValueError) as exc:
        parser.error(str(exc))

    server = prepared.server

    def stop(_signum=None, _frame=None) -> None:
        server.stop()

    signal.signal(signal.SIGINT, stop)
    signal.signal(signal.SIGTERM, stop)
    try:
        server.start()
        preparation = prepared.preparation
        print(f"[shared] socket:  {server.socket_path}", flush=True)
        print("[shared] backend: simulator", flush=True)
        print("[shared] clock:   realtime", flush=True)
        print(f"[shared] image:   {args.storage.resolve()}", flush=True)
        print(
            f"[shared] boot:    "
            f"{preparation.boot_filename.decode('ascii', errors='replace')}",
            flush=True,
        )
        print(
            f"[shared] prepare: {preparation.preparation_semantic_steps} "
            "semantic steps",
            flush=True,
        )
        print(
            f"[shared] execution: {preparation.runtime.execution_backend} semantic",
            flush=True,
        )
        print(
            "[shared] quantum: "
            f"{prepared.machine.semantic_session.semantic_quantum_steps} "
            "semantic steps",
            flush=True,
        )
        print(
            "[shared] source acceleration: "
            + (
                ", ".join(
                    name.decode("ascii", errors="replace")
                    for name in preparation.source_accelerators
                )
                or "none (ordinary colon dispatch)"
            ),
            flush=True,
        )
        print(
            "[shared] terminal: "
            + (
                (
                    "APT-1 + RETAINED-1 optional attachment"
                    if args.retained_terminal_policy is not None
                    else "APT-1 optional attachment"
                )
                if args.rich_terminal_policy is not None
                else "ANSI"
            ),
            flush=True,
        )
        report_network(None if prepared.network is None else prepared.network.backend)
        report_debugging(args.debug_access, protected)
        if args.chiplet is not None:
            print(f"[shared] chiplet: {args.chiplet.resolve()} on port 0", flush=True)
        print("[shared] machine owner running; Ctrl+C stops it", flush=True)
        server.serve_forever()
    finally:
        server.stop()
        if prepared.network is not None:
            prepared.network.stop()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())


__all__ = [
    "PreparedSimulatorServer",
    "build_argument_parser",
    "main",
    "prepare_server",
]
