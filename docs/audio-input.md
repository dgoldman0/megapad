# Clocked PCM input

The hosted simulator and the instruction emulator expose a PCM input controller at MMIO offset `0x0C40`. A capture source produces interleaved signed 16-bit little-endian samples on its own clock. A guest takes complete blocks into its own writable memory. The source continues while the guest runs or stalls. The software device currently signals readiness through a status bit.

## Guest registers

Offsets are relative to the input window. Multi-byte values are little-endian. One consumer owns the descriptor registers through a take and the following metadata reads.

| Offset | Bytes | Access | Meaning |
| --- | ---: | --- | --- |
| 0 | 1 | W | Write 1 to take the oldest available block. |
| 1 | 1 | R | Bit 7 indicates the device is present. Bit 0 indicates an attached source. Bit 1 indicates a queued block. |
| 2 | 1 | R | Result of the last command. 0 denotes success, 1 empty, 2 insufficient destination capacity, 3 invalid destination and 4 unknown command. |
| 8 | 8 | RW | Guest destination address. |
| 16 | 8 | RW | Destination capacity in bytes. |
| 24 | 8 | R | Sample frames in the described block. |
| 32 | 8 | R | First sample frame index on this input clock. |
| 40 | 8 | R | Nonzero clock identifier. A new attachment receives a new identifier. |
| 48 | 8 | R | Cumulative missing sample frames observed by the controller, latched on TAKE. |
| 56 | 4 | R | Sample frames per second. |
| 60 | 2 | R | Interleaved channel count. |
| 62 | 1 | R | Sample encoding, currently 1 for signed 16-bit little-endian PCM. |

A success writes exactly `frames × channels × 2` bytes and advances the queue. A short or invalid destination leaves the block available and exposes its dimensions so the caller can retry. Both backends check the full write against ordinary guest memory, including its end address, before copying bytes. Results describe the block offered by the last nonempty take. An empty take refreshes the loss counter. Readiness can change with each arriving block.

## Attaching a source

The simulator exposes the device at `memory.mmio.audio_input` and the instruction machine at `system.audio_input`. A producer calls `attach(rate, channels, capacity_frames)`, retains the returned clock identifier, and calls `offer(clock, first, pcm, ready_ns)` for each block. The producer supplies sample positions relative to its attachment and a monotonic timestamp for when the block became ready. The device owns a copy. Once the queue reaches the caller's bound, it drops incoming blocks whole and counts their frames. A later block keeps its source position so the guest can locate the gap. Source closure leaves queued samples readable. Reset drains the queue and invalidates the attachment.

Linux hosts can build the optional capture client with `make -C host_audio` and the PipeWire development headers. The Python context manager starts a named graph node exposing one port per channel. A host that already has a simulated machine can open it as follows.

```python
from host_audio.pipewire import PipeWireCapture

with PipeWireCapture(memory.mmio.audio_input, name="megapad-input",
                     channels=1, max_block_frames=1024, queue_frames=8192) as capture:
    run_machine()
```

Connect the chosen source port to `megapad-input:input_1` with the graph's patching tools. The graph callback takes its sample position and monotonic timestamp from the driver. It converts each channel to PCM16 and sends an atomic nonblocking socket record to the host attachment. Callback and queue capacities belong to the host opening the source. The caller can inspect transport drops, graph xrun duration and clock restarts on the capture object. An xrun with an identifiable sample-index gap preserves its length. If the graph reports an xrun with continuous indices, the host starts a new sample clock so a consumer can release an incomplete packet. An optional host timing observer receives the guest clock and first sample, the monotonic time immediately before the graph callback sends the samples, and the monotonic time just after the Python reader receives them. The reader invokes the observer before publishing the block, so instrumentation should return promptly. The cabled input and a physical DMA or interrupt implementation require separate qualification.
