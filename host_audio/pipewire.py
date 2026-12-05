"""Receive clocked PCM from explicitly connected PipeWire graph ports."""

from pathlib import Path
import socket
import struct
import subprocess
import threading
import time

_HEADER = struct.Struct("<4I6Q")
_HELPER = Path(__file__).with_name("mp64-pw-capture")


class PipeWireCapture:
    def __init__(self, device, *, name, channels, max_block_frames, queue_frames,
                 environment=None, helper=_HELPER, observe=None):
        if not name or not 0 < channels <= 65535 or min(max_block_frames, queue_frames) < 1:
            raise ValueError("capture requires named ports and positive storage bounds")
        self.device, self.name, self.channels = device, name, channels
        self.max_block_frames, self.queue_frames = max_block_frames, queue_frames
        self.environment, self.helper, self.observe = environment, helper, observe
        self.started, self.stopping = threading.Event(), threading.Event()
        self.process = self.thread = self.socket = None
        self.error = None
        self.clock = None
        self.blocks = self.transport_dropped = self.graph_xrun = self.restarts = 0

    def __enter__(self):
        if self.process is not None or self.stopping.is_set():
            raise RuntimeError("create a new capture attachment for each session")
        self.socket, child = socket.socketpair(socket.AF_UNIX, socket.SOCK_SEQPACKET)
        try:
            child.setsockopt(socket.SOL_SOCKET, socket.SO_SNDBUF,
                             2 * self.max_block_frames * self.channels + _HEADER.size)
            command = [self.helper, self.name, str(child.fileno()),
                       str(self.channels), str(self.max_block_frames)]
            if self.observe is not None:
                command.append("--timing")
            self.process = subprocess.Popen(command, pass_fds=(child.fileno(),),
                stdin=subprocess.DEVNULL, env=self.environment)
            self.thread = threading.Thread(target=self._read, name=self.name)
            self.thread.start()
        except BaseException:
            self.close()
            raise
        finally:
            child.close()
        return self

    def _read(self):
        size = _HEADER.size + self.max_block_frames * self.channels * 2
        epoch = None
        end = origin = previous_xrun = 0
        try:
            while not self.stopping.is_set():
                data, _, flags, _ = self.socket.recvmsg(size)
                received = time.monotonic_ns() if self.observe is not None else 0
                if not data:
                    if self.stopping.is_set():
                        break
                    raise OSError("PipeWire capture closed")
                if flags & socket.MSG_TRUNC or len(data) < _HEADER.size:
                    raise ValueError("truncated capture record")
                graph, channels, rate, n, first, ready, _, xrun, dropped, sent = _HEADER.unpack_from(data)
                pcm = data[_HEADER.size:]
                if channels != self.channels or not rate or not n or len(pcm) != 2 * n * channels:
                    raise ValueError("invalid capture descriptor")
                identity = graph, rate
                xrun_delta = max(0, xrun - previous_xrun) if epoch == identity else 0
                self.graph_xrun += xrun_delta
                # An xrun with continuous indices has no trustworthy loss length.
                # Change clocks so the guest cannot join samples across the interruption.
                if epoch != identity or first < end or (xrun_delta and first == end):
                    if self.clock is not None:
                        self.device.detach(self.clock)
                        self.restarts += 1
                    self.clock = self.device.attach(rate, channels, self.queue_frames)
                    epoch, origin = identity, first
                previous_xrun = xrun
                self.transport_dropped = dropped
                if self.observe is not None:
                    self.observe(self.clock, first - origin, sent, received)
                self.device.offer(self.clock, first - origin, pcm, ready)
                end = first + n
                self.blocks += 1
                self.started.set()
        except (OSError, ValueError, RuntimeError) as error:
            if not self.stopping.is_set():
                self.error = error
        finally:
            if self.clock is not None:
                self.device.detach(self.clock)
            self.started.set()

    def close(self):
        self.stopping.set()
        if self.process is not None and self.process.poll() is None:
            self.process.terminate()
            try:
                self.process.wait(timeout=2)
            except subprocess.TimeoutExpired:
                self.process.kill()
                self.process.wait()
        if self.socket is not None:
            self.socket.shutdown(socket.SHUT_RD)
        if self.thread is not None and self.thread.ident is not None:
            self.thread.join()
        if self.socket is not None:
            self.socket.close()
            self.socket = None

    def __exit__(self, *exc):
        self.close()
