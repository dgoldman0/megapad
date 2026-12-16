# SPDX-FileCopyrightText: 2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""Block-level SHA-256 compression shared by MegaPad cluster services."""

from __future__ import annotations

from decimal import Decimal, localcontext
import struct

_MASK32 = 0xFFFF_FFFF


def _first_primes(count: int) -> list[int]:
    primes: list[int] = []
    candidate = 2
    while len(primes) < count:
        if all(candidate % p != 0 for p in primes):
            primes.append(candidate)
        candidate += 1
    return primes


def _build_constants() -> tuple[tuple[int, ...], tuple[int, ...]]:
    primes = _first_primes(64)
    scale = Decimal(1 << 32)
    with localcontext() as ctx:
        ctx.prec = 40
        iv = tuple(
            int(((Decimal(p).sqrt()) % 1) * scale) & _MASK32
            for p in primes[:8]
        )
        one_third = Decimal(1) / Decimal(3)
        k = tuple(
            int(((Decimal(p) ** one_third) % 1) * scale) & _MASK32
            for p in primes
        )
    return iv, k


SHA256_IV, SHA256_K = _build_constants()


def _rotr32(value: int, shift: int) -> int:
    return ((value >> shift) | ((value << (32 - shift)) & _MASK32)) & _MASK32


def sha256_compress(state: list[int], block: bytes) -> list[int]:
    """Compress one 64-byte big-endian block into an 8-word SHA-256 state."""
    if len(block) != 64:
        raise ValueError(f"SHA-256 block must be 64 bytes, got {len(block)}")
    words = list(struct.unpack(">16I", block))
    for i in range(16, 64):
        s0 = _rotr32(words[i - 15], 7) ^ _rotr32(words[i - 15], 18) ^ (words[i - 15] >> 3)
        s1 = _rotr32(words[i - 2], 17) ^ _rotr32(words[i - 2], 19) ^ (words[i - 2] >> 10)
        words.append((words[i - 16] + s0 + words[i - 7] + s1) & _MASK32)
    a, b, c, d, e, f, g, h = (word & _MASK32 for word in state)
    for i in range(64):
        s1 = _rotr32(e, 6) ^ _rotr32(e, 11) ^ _rotr32(e, 25)
        ch = ((e & f) ^ ((~e & _MASK32) & g)) & _MASK32
        t1 = (h + s1 + ch + SHA256_K[i] + words[i]) & _MASK32
        s0 = _rotr32(a, 2) ^ _rotr32(a, 13) ^ _rotr32(a, 22)
        maj = (a & b) ^ (a & c) ^ (b & c)
        t2 = (s0 + maj) & _MASK32
        h, g, f, e, d, c, b, a = (
            g,
            f,
            e,
            (d + t1) & _MASK32,
            c,
            b,
            a,
            (t1 + t2) & _MASK32,
        )
    return [
        (prev + delta) & _MASK32
        for prev, delta in zip(state, (a, b, c, d, e, f, g, h), strict=True)
    ]


__all__ = ["SHA256_IV", "SHA256_K", "sha256_compress"]
