"""Map the input controller on the hosted platform table."""

from simulator.memory import MemoryAccessError
from shared.audio_input import INPUT_OFFSET, INPUT_SIZE, AudioInputModel


class HostedAudioInput(AudioInputModel):
    def bind(self, memory):
        def write(address, pcm):
            try:
                memory.write_bytes(address, pcm)
            except MemoryAccessError as error:
                raise ValueError("invalid audio input DMA span") from error
        self.bind_writer(write)

    def preflight(self, offset, width, *, write):
        if width not in (1, 2, 4, 8) or not INPUT_OFFSET <= offset <= INPUT_OFFSET + INPUT_SIZE - width:
            raise ValueError("access escapes audio input registers")

    def read8(self, offset):
        return super().read8(offset - INPUT_OFFSET)

    def write8(self, offset, value):
        super().write8(offset - INPUT_OFFSET, value)
