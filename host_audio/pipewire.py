# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Receive clocked PCM from explicitly connected PipeWire graph ports.

The capture client, ``mp64-pw-capture``, timestamps each block on the audio
graph and sends it as one record over a Unix sequenced-packet socket. The
device's native reader receives the records on a thread of its own and
offers them to the device, so it keeps receiving while a guest call holds
Python's interpreter lock. This module starts the client and hands the
reader its socket.
"""

from pathlib import Path
import socket
import subprocess

_HEADER_BYTES = 64
_HELPER = Path(__file__).with_name("mp64-pw-capture")


class PipeWireCapture:
    """One capture session: a named graph node with one input port a channel.

    With ``timing``, each block the device hands back carries the monotonic
    time just before the client sent it (``sent_ns``) and just after the
    reader received it (``received_ns``).
    """

    def __init__(self, device, *, name, channels, max_block_frames, queue_frames,
                 environment=None, helper=_HELPER, timing=False):
        if not name or not 0 < channels <= 65535 or min(max_block_frames, queue_frames) < 1:
            raise ValueError("capture requires named ports and positive storage bounds")
        self.device, self.name, self.channels = device, name, channels
        self.max_block_frames, self.queue_frames = max_block_frames, queue_frames
        self.environment, self.helper, self.timing = environment, helper, timing
        self.process = self.reader = None
        self._used = False

    def __enter__(self):
        if self._used:
            raise RuntimeError("create a new capture attachment for each session")
        self._used = True
        ours, child = socket.socketpair(socket.AF_UNIX, socket.SOCK_SEQPACKET)
        try:
            child.setsockopt(socket.SOL_SOCKET, socket.SO_SNDBUF,
                             2 * self.max_block_frames * self.channels + _HEADER_BYTES)
            # The reader holds its own copy of the socket.
            self.reader = self.device.capture(
                ours.fileno(), channels=self.channels, max_block_frames=self.max_block_frames,
                queue_frames=self.queue_frames, timing=self.timing)
            command = [self.helper, self.name, str(child.fileno()),
                       str(self.channels), str(self.max_block_frames)]
            if self.timing:
                command.append("--timing")
            self.process = subprocess.Popen(command, pass_fds=(child.fileno(),),
                                            stdin=subprocess.DEVNULL, env=self.environment)
        except BaseException:
            self.close()
            raise
        finally:
            ours.close()
            child.close()
        return self

    def wait_started(self, timeout):
        """Wait at most TIMEOUT seconds for the first block; true once it came."""
        return self.reader is not None and self.reader.wait_started(timeout)

    @property
    def error(self):
        """The error that ended the reader early, or None."""
        return None if self.reader is None else self.reader.error

    @property
    def clock(self):
        return None if self.reader is None else self.reader.clock

    @property
    def blocks(self):
        return 0 if self.reader is None else self.reader.blocks

    @property
    def transport_dropped(self):
        """Frames the client could not send, as it last reported."""
        return 0 if self.reader is None else self.reader.transport_dropped

    @property
    def graph_xrun(self):
        return 0 if self.reader is None else self.reader.graph_xrun

    @property
    def restarts(self):
        return 0 if self.reader is None else self.reader.restarts

    def close(self):
        # Stop the reader first, so the client's exit is not taken for a
        # failed transport.
        if self.reader is not None:
            self.reader.stop()
        if self.process is not None and self.process.poll() is None:
            self.process.terminate()
            try:
                self.process.wait(timeout=2)
            except subprocess.TimeoutExpired:
                self.process.kill()
                self.process.wait()

    def __exit__(self, *exc):
        self.close()
