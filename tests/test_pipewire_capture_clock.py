"""A graph restart or unlocated xrun gives the guest a fresh sample clock."""

from host_audio.pipewire import PipeWireCapture, _HEADER
from shared.audio_input import AudioInputModel


def test_known_gap_and_unlocated_capture_loss():
    device = AudioInputModel()
    sink = {}
    device.bind_writer(sink.__setitem__)
    source = PipeWireCapture(device, name="capture", channels=1, max_block_frames=4, queue_frames=16)
    packets = iter(((100, 0), (108, 2), (112, 4)))

    class Records:
        def recvmsg(self, room):
            record = next(packets, None)
            if record is None:
                source.stopping.set()
                return b"", [], 0, None
            first, xrun = record
            data = _HEADER.pack(7, 1, 48000, 4, first, 1000, 1010, xrun, 0, 0) + bytes(8)
            return data, [], 0, None

    source.socket = Records()
    source._read()
    assert source.error is None and source.restarts == 1 and source.graph_xrun == 4
    device.write8(16, 8)
    result = []
    for _ in range(3):
        device.write8(0, 1)
        result.append((device.last.clock, device.last.first))
    assert result == [(1, 0), (1, 8), (2, 0)] and device.lost == 4
