# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Hosted microcore cluster state (Part 3a Stage 7 / Part 3g).

Each cluster holds four microcores (IDs ``id_base .. id_base + 3``) sharing:
- a 1 KiB scratchpad (``SPAD``, ``0xFFFF_FE00_0000_0000 .. +0x3FF``) with
  byte, halfword, word, and doubleword lanes, always exempt from cluster MPU;
- a hardware barrier (``BARRIER_ARRIVE`` / ``BARRIER_STATUS``) whose bit 8
  (``0x100``) latches ``barrier_done`` until the next arrival round or reset;
- cluster privilege and MPU window registers (``CL_PRIV``, ``CL_MPU_BASE``,
  ``CL_MPU_LIMIT``) plus shared ``CL_IVTBASE``;
- a shared arbitrated CRC engine (modes 0/1/2/4/5/6);
- a shared arbitrated SHA-256 block-compression engine.
"""

from __future__ import annotations

import struct

from shared.cells import MASK64
from shared.crc import CRC_MODE_PARAMETERS, crc_update_byte
from simulator.errors import IllegalInstructionFault, PrivilegeFault
from shared.sha256 import SHA256_IV, sha256_compress

MICROCORES_PER_CLUSTER = 4
CLUSTER_SPAD_ADDRESS = 0xFFFF_FE00_0000_0000
CLUSTER_SPAD_HI = CLUSTER_SPAD_ADDRESS >> 32
CLUSTER_SPAD_BYTES = 1024

_INT_FORMATS = {1: "<B", 2: "<H", 4: "<I", 8: "<Q"}


class ClusterMPUFault(PrivilegeFault):
    """A microcore violated its cluster's user-mode MPU or HBW guard."""


class HostedCluster:
    """Shared hardware resources of one hosted microcore cluster."""

    def __init__(self, cluster_id: int, id_base: int) -> None:
        self.cluster_id = int(cluster_id)
        self.id_base = int(id_base)
        self.enabled: bool = True
        self.scratchpad = bytearray(CLUSTER_SPAD_BYTES)
        self._barrier_all = (1 << MICROCORES_PER_CLUSTER) - 1
        self.barrier_arrive: int = 0
        self.barrier_done: bool = False
        self._barrier_pending_ack: int = 0
        self.cl_priv_level: int = 0
        self.cl_mpu_base: int = 0
        self.cl_mpu_limit: int = 0
        self.cl_ivt_base: int = 0
        # Shared CRC engine
        self.crc_mode: int = 0
        self.crc_acc: int = 0xFFFF_FFFF
        self.crc_owner: int | None = None
        # Shared SHA-256 engine
        self.sha_state: list[int] = list(SHA256_IV)
        self.sha_owner: int | None = None

    def reset_shared_state(self) -> None:
        """Reset cluster barrier, MPU/IVT, and shared CRC/SHA engines."""
        self.barrier_arrive = 0
        self.barrier_done = False
        self._barrier_pending_ack = 0
        self.cl_priv_level = 0
        self.cl_mpu_base = 0
        self.cl_mpu_limit = 0
        self.cl_ivt_base = 0
        self.crc_mode = 0
        self.crc_acc = 0xFFFF_FFFF
        self.crc_owner = None
        self.sha_state = list(SHA256_IV)
        self.sha_owner = None

    # -- Scratchpad (1 KiB, byte/half/word/dword lanes) ----------------------

    def spad_read(self, address: int, length: int) -> bytes:
        base = address & 0xFFFF_FFFF
        out = bytearray(length)
        spad = self.scratchpad
        for i in range(length):
            out[i] = spad[(base + i) % CLUSTER_SPAD_BYTES]
        return bytes(out)

    def spad_write(self, address: int, payload: bytes) -> None:
        base = address & 0xFFFF_FFFF
        spad = self.scratchpad
        for i, byte in enumerate(payload):
            spad[(base + i) % CLUSTER_SPAD_BYTES] = byte

    def spad_read_int(self, address: int, width: int) -> int:
        off = (address & 0xFFFF_FFFF) % CLUSTER_SPAD_BYTES
        if off + width <= CLUSTER_SPAD_BYTES:
            return struct.unpack_from(_INT_FORMATS[width], self.scratchpad, off)[0]
        return int.from_bytes(self.spad_read(address, width), "little")

    def spad_write_int(self, address: int, value: int, width: int) -> None:
        mask = (1 << (width * 8)) - 1
        masked = value & mask
        off = (address & 0xFFFF_FFFF) % CLUSTER_SPAD_BYTES
        if off + width <= CLUSTER_SPAD_BYTES:
            struct.pack_into(_INT_FORMATS[width], self.scratchpad, off, masked)
        else:
            self.spad_write(address, masked.to_bytes(width, "little"))

    # -- Hardware barrier (latched bit 8 = barrier_done) ---------------------

    def barrier_arrive_core(self, global_core_id: int) -> bool:
        """Signal barrier arrival for ``global_core_id``.

        Returns ``False`` if a previous barrier completion has not yet been
        observed by sibling microcores in this round-based simulator, so the
        caller retries at its next turn instead of racing ahead to clear
        ``barrier_done`` before siblings read ``BARRIER-STATUS``.
        """
        local = global_core_id - self.id_base
        if 0 <= local < MICROCORES_PER_CLUSTER:
            bit = 1 << local
            if self.barrier_done and (self._barrier_pending_ack & ~bit):
                return False
            if self.barrier_done:
                self.barrier_done = False
                self._barrier_pending_ack = 0
            self.barrier_arrive |= bit
            if self.barrier_arrive == self._barrier_all:
                self.barrier_done = True
                self.barrier_arrive = 0
                self._barrier_pending_ack = self._barrier_all
        return True

    def barrier_status(self, global_core_id: int | None = None) -> int:
        done = 1 if self.barrier_done else 0
        if done and global_core_id is not None:
            local = global_core_id - self.id_base
            if 0 <= local < MICROCORES_PER_CLUSTER:
                self._barrier_pending_ack &= ~(1 << local)
        return (done << 8) | (self.barrier_arrive & 0xFF)

    def clear_barrier_pending_ack(self, global_core_id: int) -> None:
        local = global_core_id - self.id_base
        if 0 <= local < MICROCORES_PER_CLUSTER:
            self._barrier_pending_ack &= ~(1 << local)

    # -- Cluster MPU ---------------------------------------------------------

    def set_priv_level(self, val: int) -> None:
        self.cl_priv_level = int(val) & 1

    def set_mpu_base(self, val: int) -> None:
        self.cl_mpu_base = int(val) & MASK64

    def set_mpu_limit(self, val: int) -> None:
        self.cl_mpu_limit = int(val) & MASK64

    def check_memory_access(
        self,
        address: int,
        width: int,
        *,
        hbw_base: int,
        hbw_limit: int,
    ) -> None:
        """Enforce cluster user-mode HBW block and [base, limit) window."""
        if not self.cl_priv_level:
            return
        end = address + width
        if hbw_limit > hbw_base and address < hbw_limit and end > hbw_base:
            raise ClusterMPUFault(
                address, f"cluster user-mode HBW access @ 0x{address:016x}"
            )
        if self.cl_mpu_limit > self.cl_mpu_base and (
            address < self.cl_mpu_base or end > self.cl_mpu_limit
        ):
            fault_addr = (
                address
                if address < self.cl_mpu_base or address >= self.cl_mpu_limit
                else self.cl_mpu_limit
            )
            raise ClusterMPUFault(
                fault_addr,
                f"cluster MPU violation @ 0x{fault_addr:016x} "
                f"(window [0x{self.cl_mpu_base:x}, 0x{self.cl_mpu_limit:x}))",
            )

    # -- Arbitrated cluster-shared CRC engine --------------------------------

    def _crc_owned_by_other(self, core_id: int) -> bool:
        return self.crc_owner is not None and self.crc_owner != core_id

    def crc_init(self, core_id: int, mode: int) -> bool:
        if self._crc_owned_by_other(core_id):
            return False
        if mode not in CRC_MODE_PARAMETERS:
            raise IllegalInstructionFault(f"invalid kernel CRC mode {mode}")
        self.crc_owner = core_id
        self.crc_mode = mode
        _, width, _ = CRC_MODE_PARAMETERS[mode]
        self.crc_acc = (1 << width) - 1
        return True

    def crc_seed(self, core_id: int, seed: int) -> bool:
        if self._crc_owned_by_other(core_id):
            return False
        self.crc_owner = core_id
        _, width, _ = CRC_MODE_PARAMETERS[self.crc_mode]
        self.crc_acc = seed & ((1 << width) - 1)
        return True

    def crc_byte(self, core_id: int, byte_val: int) -> bool:
        if self._crc_owned_by_other(core_id):
            return False
        poly, width, reflected = CRC_MODE_PARAMETERS[self.crc_mode]
        self.crc_acc = crc_update_byte(
            self.crc_acc, byte_val & 0xFF, poly, width, reflected
        )
        return True

    def crc_qword(self, core_id: int, qword: int) -> bool:
        if self._crc_owned_by_other(core_id):
            return False
        poly, width, reflected = CRC_MODE_PARAMETERS[self.crc_mode]
        acc = self.crc_acc
        v = qword & MASK64
        for _ in range(8):
            acc = crc_update_byte(acc, v & 0xFF, poly, width, reflected)
            v >>= 8
        self.crc_acc = acc
        return True

    def crc_fin(self, core_id: int, *, raw: bool = False) -> tuple[bool, int]:
        if self._crc_owned_by_other(core_id):
            return (False, 0)
        _, width, _ = CRC_MODE_PARAMETERS[self.crc_mode]
        mask = (1 << width) - 1
        val = (self.crc_acc & mask) if raw else ((self.crc_acc & mask) ^ mask)
        self.crc_acc = val
        if self.crc_owner == core_id:
            self.crc_owner = None
        return (True, val)

    # -- Arbitrated cluster-shared SHA-256 engine ----------------------------

    def _sha_owned_by_other(self, core_id: int) -> bool:
        return self.sha_owner is not None and self.sha_owner != core_id

    def sha256_init(self, core_id: int) -> bool:
        if self._sha_owned_by_other(core_id):
            return False
        self.sha_owner = core_id
        self.sha_state = list(SHA256_IV)
        return True

    def sha256_block(self, core_id: int, block_addr: int, memory) -> bool:
        if self._sha_owned_by_other(core_id):
            return False
        block = memory.read_bytes(block_addr, 64)
        self.sha_state = sha256_compress(self.sha_state, block)
        return True

    def sha256_word(self, core_id: int, index: int) -> tuple[bool, int]:
        if self._sha_owned_by_other(core_id):
            return (False, 0)
        return (True, self.sha_state[index & 7] & 0xFFFF_FFFF)

    def sha256_release(self, core_id: int) -> bool:
        if self._sha_owned_by_other(core_id):
            return False
        if self.sha_owner == core_id:
            self.sha_owner = None
        return True


__all__ = [
    "CLUSTER_SPAD_ADDRESS",
    "CLUSTER_SPAD_BYTES",
    "CLUSTER_SPAD_HI",
    "ClusterMPUFault",
    "HostedCluster",
    "MICROCORES_PER_CLUSTER",
]
