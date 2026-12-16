<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Clocked PCM input

The hosted simulator and the instruction emulator expose a PCM input controller at MMIO offset `0x0C40`. A capture source produces interleaved signed 16-bit little-endian samples on its own clock. A guest takes complete blocks into its own writable memory. The source continues while the guest runs or stalls. The device signals readiness through a status bit. Both machines run one native model of the device, `shared/accel/audio_input.h`, so every core reaches the window without a Python callback.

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

A success writes exactly `frames × channels × 2` bytes and advances the queue. A short or invalid destination leaves the block available and exposes its dimensions so the caller can retry. Both backends check that the whole write lies in one ordinary memory region, including its end address, before copying bytes. Results describe the block offered by the last nonempty take. An empty take refreshes the loss counter. Readiness can change with each arriving block.

An access moves 1, 2, 4 or 8 bytes, naturally aligned and wholly inside the window. The emulator raises a bus fault for any other access, and the simulator refuses it. Writes to read-only registers change nothing.

## Attaching a source

The simulator exposes the device at `memory.mmio.audio_input` and the instruction machine at `system.audio_input`. A producer calls `attach(rate, channels, capacity_frames)`, retains the returned clock identifier, and calls `offer(clock, first, pcm, ready_ns)` for each block. The producer supplies sample positions relative to its attachment and a monotonic timestamp for when the block became ready. The device owns a copy. Once the queue reaches the caller's bound, it drops incoming blocks whole and counts their frames in `lost`; `offer` then returns false, as it does for a clock that is no longer attached. A later block keeps its source position so the guest can locate the gap. Source closure leaves queued samples readable. Reset drains the queue and ends the attachment. A host can wait for input with `wait(timeout)`, read `queued_frames` and `peak_frames`, and read `last`, the block the last successful take wrote, with its samples and timestamps.

`capture(fd, channels=, max_block_frames=, queue_frames=, timing=False)` starts the native capture reader on a duplicate of a Unix sequenced-packet socket. A thread of its own receives the capture client's records and offers each block to the device. It needs no Python lock, so it keeps receiving while a guest call holds one. The reader attaches a new clock when the graph's clock or rate changes, when sample indices go backwards, and when the graph reports an xrun with continuous indices, because the receiver cannot place the missing samples; an xrun with an identifiable sample-index gap keeps its clock and its gap counts as lost. After a reset of the device the reader continues on a new clock. Its `blocks`, `restarts`, `graph_xrun`, `transport_dropped` and `clock` counters are readable while it runs. A transport failure, an invalid record or a refused attachment ends the reader, and `error` holds the failure; `stop()` ends it cleanly.

Linux hosts can build the optional capture client with `make -C host_audio` and the PipeWire development headers. The Python context manager starts the client as a named graph node exposing one port per channel and hands its socket to the reader. A host that already has a simulated machine can open it as follows.

```python
from host_audio.pipewire import PipeWireCapture

with PipeWireCapture(memory.mmio.audio_input, name="megapad-input",
                     channels=1, max_block_frames=1024, queue_frames=8192) as capture:
    run_machine()
```

Connect the chosen source port to `megapad-input:input_1` with the graph's patching tools. The graph callback takes its sample position and monotonic timestamp from the driver. It converts each channel to PCM16 and sends an atomic nonblocking socket record to the reader. Callback and queue capacities belong to the host opening the source. The capture object exposes the reader's counters, `wait_started(timeout)` and `error`. With `timing=True`, each block also carries `sent_ns`, the monotonic time just before the graph callback sent it, and `received_ns`, the time just after the reader received it. The cabled input and a physical DMA or interrupt implementation require separate qualification.

## Implementation and hardware

The device, its block queue and the capture reader are native C++ in `shared/accel/audio_input.h`, with Python bindings in `shared/accel/audio_input_bindings.h`. The simulator's window is in `simulator/accel/platform_bindings.h` and the emulator's dispatch in `emulator/accel/mp64_accel.cpp`; `host_audio/pipewire.py` only starts the capture client and hands its socket to the reader. The device exists in the instruction emulator and the hosted simulator. The chip's RTL has no audio path yet, and designing its input and output paths is open work, beside the [output device's hardware direction](audio-output.md#hardware-direction).
