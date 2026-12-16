<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Shared host ownership

This package owns host-side code that is genuinely independent of execution
backend: protocol codecs and models, immutable value types, conformance helpers,
and host sink/source interfaces.

Shared code imports neither `emulator` nor `simulator` and cannot inspect a
backend's private CPU, bus, scheduler, memory, or device objects.  An adapter
that does so belongs with that backend even if the model behind it is shared.

`rich_terminal_host.py` owns the backend-neutral attachment state machine:
epochs, leases, bounded admission, publication retention, scheduled-event
ordering, backpressure, and retirement. Its hook protocol deliberately leaves
scheduler exclusion, completed-UART drains, geometry application, ingress FIFO
mutation, and machine-sink binding to each backend adapter. This keeps one
host-port policy without pretending the emulator and hosted simulator have the
same execution machinery.

`audio_output.py` owns the synchronous PCM register model, immutable capture,
descriptor validation, and optional host-sink lifecycle shared by both backends.
Its only guest-memory authority is the callbacks installed by a backend. The
emulator device bus and simulator MMIO adapter retain address translation,
whole-access preflight, memory-window validation, and reset/session ownership.
The model has no execution timing or backend dependency.

The crypto capability-bit registry, six-mode CRC parameter table and pure
byte/cell recurrences, AES/GHASH operations, the 24-round Keccak-f[1600]
permutation, 256-bit Field arithmetic/raw-product values, and RFC 7748 X25519
scalar multiplication, the generic 256-point radix-2 NTT value transforms,
deterministic ML-KEM-512 key-generation/encapsulation/decapsulation bytes, the
exact IEEE 754 reference in `ieee_fp.py`, and the floating-point tile lane
values in `tile_float.py` are such shared value models. The
frozen storage sector size plus command, status, result, and capability values
are likewise backend-neutral ABI constants. Marker-1 MP64FS geometry decoding
and the executable BIOS's pure bitmap/directory acceptance predicate are also
shared; scratch placement, checked reads, locking, attachment generation, and
observable controller effects remain backend adapters. Controller registers,
image ownership, checked-request execution, DMA, completion publication, and
durability remain backend state and policy.  The controllers' test faults,
the rule that decides where one acts and what it leaves, and the request
observer are shared native code in `accel/storage_faults.h`
([`docs/storage-faults.md`](../docs/storage-faults.md)); each controller
applies them to its own media and memory, the simulator's in its native
storage service. Field, NTT, ML-KEM, and
floating-point helpers similarly own pure result values only: mode and prime
selectors, ACC/TSRC/TDST, retained buffers/registers, previous results,
guest-memory ordering, status, and fault publication remain simulator/emulator
state. `ieee_fp.py` is the executable form of `docs/floating-point.md`; its
exact integer layer is the definition and its host-float lane layer is used
only where provably identical. The
ML-KEM implementation is ordinary non-constant-time Python for target-value
compatibility; it is not a host-secret cryptography API.
Checked owner records, capability publication, timed MMIO state machines, entropy
sources, architectural register state, ISA execution, and semantic BIOS stack
adapters likewise remain in their respective backends.

See [`docs/simulator-contract.md`](../docs/simulator-contract.md) for the
normative dependency direction and admission rules.
