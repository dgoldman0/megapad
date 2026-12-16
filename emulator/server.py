#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Start a long-lived shared MegaPad machine session."""

from __future__ import annotations

import argparse
import signal
from pathlib import Path

from shared.session_options import (
    add_debug_option,
    add_network_options,
    add_storage_options,
    add_wall_clock_option,
    link_pace,
    protect_process_memory,
    report_debugging,
    report_network,
    retained_policy,
    rich_terminal_policy,
    storage_image_arguments,
)
from shared_session import DEFAULT_SOCKET, SessionServer


ROOT = Path(__file__).resolve().parents[1]


def build_argument_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description="Run a shared MegaPad session")
    parser.add_argument("--bios", type=Path, default=ROOT / "bios.asm")
    add_storage_options(parser, path_type=Path)
    parser.add_argument("--socket", default=DEFAULT_SOCKET)
    parser.add_argument("--ram-kib", type=int, default=1024)
    parser.add_argument("--ext-mem-mib", type=int, default=128)
    parser.add_argument("--vram-mib", type=int, default=4)
    parser.add_argument("--cores", type=int, default=1)
    parser.add_argument("--clusters", type=int, default=0)
    parser.add_argument(
        "--lanes",
        choices=("auto", "1", "2", "4"),
        default="auto",
        help="host execution lanes (default: automatic)",
    )
    parser.add_argument("--cols", type=int, default=80)
    parser.add_argument("--rows", type=int, default=30)
    parser.add_argument("--batch-steps", type=int, default=100_000)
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
    add_network_options(parser)
    add_debug_option(parser)
    parser.add_argument(
        "--virtual-clock",
        action="store_true",
        help="advance the RTC from emulated cycles instead of host wall time",
    )
    add_wall_clock_option(parser)
    parser.add_argument(
        "--audio",
        action="store_true",
        help="attach the optional pygame PCM16 playback sink",
    )
    parser.add_argument(
        "--host-profile",
        action="store_true",
        help=(
            "include opt-in host execution attribution in detailed status; "
            "profiling adds overhead"
        ),
    )
    parser.add_argument("--paused", action="store_true")
    return parser


def main(argv: list[str] | None = None) -> int:
    parser = build_argument_parser()
    args = parser.parse_args(argv)

    if (
        args.retained_terminal_policy is not None
        and args.rich_terminal_policy is None
    ):
        parser.error(
            "--retained-terminal-policy requires --rich-terminal-policy"
        )
    if args.terminal_link_pace is not None and args.rich_terminal_policy is None:
        parser.error("--terminal-link-pace requires --rich-terminal-policy")

    rich_terminal = None
    if args.rich_terminal_policy is not None:
        try:
            rich_terminal = args.rich_terminal_policy.configuration(
                args.cols,
                args.rows,
                retained_policy=args.retained_terminal_policy,
                link_pace=args.terminal_link_pace,
            )
        except (TypeError, ValueError, OverflowError) as exc:
            parser.error(f"invalid selected terminal geometry: {exc}")

    nic_backend = None
    if args.nic is not None:
        from nic_backends import backend_from_spec

        try:
            nic_backend = backend_from_spec(args.nic, local_access=args.local_access,
                                            forwards=tuple(args.forward))
        except ValueError as exc:
            parser.error(str(exc))
    elif args.local_access:
        parser.error("--local-access needs --nic slirp")
    elif args.forward:
        parser.error("--forward needs --nic slirp")
    protected = False if args.debug_access else protect_process_memory()

    # The machine's modules load the native extension, so they are imported
    # only once the arguments are accepted: help and argument errors need
    # nothing beyond the parser.
    from emulator.session import MachineSession
    from emulator.shared_session import SharedMachine

    session = MachineSession.from_bios(
        args.bios,
        **storage_image_arguments(args),
        ram_size=args.ram_kib << 10,
        ext_mem_size=args.ext_mem_mib << 20,
        vram_size=args.vram_mib << 20,
        num_cores=args.cores,
        num_clusters=args.clusters,
        lanes=None if args.lanes == "auto" else int(args.lanes),
        cols=args.cols,
        rows=args.rows,
        batch_steps=args.batch_steps,
        nic_backend=nic_backend,
        realtime_clock=not args.virtual_clock,
        rtc_epoch_ms=args.epoch_ms,
        rich_terminal=rich_terminal,
    )
    audio_sink = None
    if args.audio:
        from audio_sinks import AudioSinkUnavailable, PygameAudioSink

        try:
            audio_sink = PygameAudioSink()
        except AudioSinkUnavailable as exc:
            session.close()
            parser.error(str(exc))
        session.system.audio.on_submit = audio_sink.submit
        session.system.audio.on_stop = audio_sink.stop
        session.system.audio.on_playing = audio_sink.is_playing
    machine = SharedMachine(
        session,
        host_profile=args.host_profile,
    )
    machine.paused = args.paused
    server = SessionServer(machine, args.socket, debug_access=args.debug_access)

    def stop(_signum=None, _frame=None):
        server.stop()

    signal.signal(signal.SIGINT, stop)
    signal.signal(signal.SIGTERM, stop)
    try:
        server.start()
        print(f"[shared] socket: {server.socket_path}", flush=True)
        print(f"[shared] bios:   {args.bios.resolve()}", flush=True)
        report_network(nic_backend)
        report_debugging(args.debug_access, protected)
        print(
            f"[shared] audio:  {'pygame PCM16' if audio_sink else 'capture only'}",
            flush=True,
        )
        print(
            f"[shared] clock:  "
            f"{'virtual' if args.virtual_clock else 'realtime'}",
            flush=True,
        )
        print(
            f"[shared] lanes:  {session.system.worker_count}",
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
        print("[shared] machine owner running; Ctrl+C stops it", flush=True)
        server.serve_forever()
    finally:
        try:
            server.stop()
        finally:
            if audio_sink is not None:
                audio_sink.close()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
