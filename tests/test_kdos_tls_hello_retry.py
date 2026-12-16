# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""KDOS's TLS 1.3 client answers a HelloRetryRequest (RFC 8446 4.1.4).

The standard ClientHello offers x25519 and secp256r1 and sends x25519's key
share alone, so a server that would rather use secp256r1, or that wants a
cookie back, asks for a second ClientHello.  These cases build the first
ClientHello in KDOS, answer it with HelloRetryRequests written here, and
check the second ClientHello and the transcript against Python's own
reading of the RFC: the same hello with secp256r1's share in place of
x25519's and the cookie last, and a transcript that restarts as
message_hash, the hello's SHA-256, the request and the second hello.  A
second ServerHello then gives the shared secret Python's ECDH computes.
Requests the client must refuse end the handshake.  They run on the KDOS +
networking snapshot that tests/test_system.py builds, as their own unit.
"""

import hashlib
import re
import unittest

from cryptography.hazmat.primitives import serialization
from cryptography.hazmat.primitives.asymmetric import ec

from tests.test_system import (  # noqa: F401  (the harness the classes share)
    _KDOSNetworkTestBase,
)


HRR_RANDOM = bytes.fromhex(
    "CF21AD74E59A6111BE1D8C021E65B891C2A211167ABB8C5E079E09E2C8A8339C")


def _bytes(name: str, data: bytes) -> list[str]:
    """A CREATE of NAME holding DATA, sixteen bytes to a line."""

    lines = [f"CREATE {name}"]
    for start in range(0, len(data), 16):
        lines.append(" ".join(f"{byte} C," for byte in data[start:start + 16]))
    if not data:
        lines.append("0 C,")
    return lines


def _dump(label: str, address: str, length: str) -> str:
    return f'." {label}=" {address} {length} tv-dump ." ;" CR'


def _dumped(text: str, label: str) -> bytes:
    match = re.search(rf"{re.escape(label)}=([0-9 ]*);", text)
    assert match is not None, (label, text[-2000:])
    return bytes(int(value) for value in match.group(1).split())


def _number(text: str, label: str) -> int:
    match = re.search(rf"{re.escape(label)}=(-?\d+)", text)
    assert match is not None, (label, text[-2000:])
    return int(match.group(1))


def _ext(kind: int, body: bytes = b"") -> bytes:
    return kind.to_bytes(2, "big") + len(body).to_bytes(2, "big") + body


def _server_hello(random: bytes, *, extensions: bytes, suite: int = 0x1301) -> bytes:
    """A ServerHello or HelloRetryRequest; its session id, all zero here,
    takes the client's in KDOS before the message is processed."""

    body = (b"\x03\x03" + random + b"\x20" + bytes(32) + suite.to_bytes(2, "big")
            + b"\x00" + len(extensions).to_bytes(2, "big") + extensions)
    return b"\x02" + len(body).to_bytes(3, "big") + body


def _hrr(*, group: int | None = 23, cookie: bytes | None = None,
         version: int = 0x0304, suite: int = 0x1301, extra: bytes = b"") -> bytes:
    extensions = _ext(43, version.to_bytes(2, "big"))
    if group is not None:
        extensions += _ext(51, group.to_bytes(2, "big"))
    if cookie is not None:
        extensions += _ext(44, len(cookie).to_bytes(2, "big") + cookie)
    return _server_hello(HRR_RANDOM, extensions=extensions + extra, suite=suite)


def _extensions(hello: bytes) -> tuple[bytes, list[tuple[int, bytes]]]:
    """A ClientHello message's body up to its extensions, and the
    extensions in order."""

    sid_u = hello[38]
    at = 39 + sid_u
    at += 2 + int.from_bytes(hello[at:at + 2], "big")
    at += 1 + hello[at]
    head = hello[4:at]
    end = at + 2 + int.from_bytes(hello[at:at + 2], "big")
    assert end == len(hello)
    at += 2
    found = []
    while at < end:
        kind = int.from_bytes(hello[at:at + 2], "big")
        size = int.from_bytes(hello[at + 2:at + 4], "big")
        found.append((kind, hello[at + 4:at + 4 + size]))
        at += 4 + size
    return head, found


class TestKDOSTLSHelloRetry(_KDOSNetworkTestBase):
    """The second ClientHello, its transcript, the second ServerHello, and
    the HelloRetryRequests the client refuses."""

    def _lines(self, hrr: bytes, *, echo: bool = True, after: list[str] = ()) -> list[str]:
        lines = [
            ": tv-dump  ( a n -- )  0 ?DO DUP I + C@ . LOOP DROP ;",
            "VARIABLE c  0 TLS-CTX@ c !  c @ /TLS-CTX 0 FILL",
            "0 TLS-SNI-LEN !",
            "TLS-ROLE-CLIENT c @ TLS-CTX.ROLE !",
            "TLS-HELLO-STANDARD c @ TLS-CTX.HELLO-PROFILE !",
            "c @ TLS-BUILD-CLIENT-HELLO 2DROP",
            "VARIABLE ch1-u  TLS-HS-TR-LEN @ ch1-u !",
            "CREATE ch1 1600 ALLOT  TLS-HS-TRANSCRIPT ch1 ch1-u @ CMOVE",
        ] + _bytes("hrr", hrr)
        if echo:
            lines.append("TLS-HS-TRANSCRIPT 39 + hrr 39 + 32 CMOVE")
        lines += [
            f'." FLAG=" c @ hrr {len(hrr)} TLS-PROCESS-HS-MSG . CR',
            '." HS=" c @ TLS-CTX.HS-STATE @ . ." KX=" c @ TLS-CTX.KX-GROUP @ .',
            '." SUITE=" c @ TLS-CTX.HRR-SUITE @ . CR',
            _dump("CH1", "ch1", "ch1-u @"),
            "c @ TLS-HELLO-RETRY VARIABLE ch2-u ch2-u ! VARIABLE ch2-a ch2-a !",
            _dump("CH2", "ch2-a @", "ch2-u @"),
            _dump("TR", "TLS-HS-TRANSCRIPT", "TLS-HS-TR-LEN @"),
        ] + list(after) + ["c @ /TLS-CTX 0 FILL"]
        return lines

    def _second_hello(self, text: str, hrr: bytes, cookie: bytes | None,
                      changed: bool) -> bytes:
        """Check the second ClientHello and the transcript; answer the
        second ClientHello's key share point when CHANGED."""

        ch1 = _dumped(text, "CH1")
        record = _dumped(text, "CH2")
        self.assertEqual(record[:3], b"\x16\x03\x03")
        self.assertEqual(int.from_bytes(record[3:5], "big"), len(record) - 5)
        ch2 = record[5:]
        self.assertEqual(ch2[0], 1)
        self.assertEqual(int.from_bytes(ch2[1:4], "big"), len(ch2) - 4)
        head1, ext1 = _extensions(ch1)
        head2, ext2 = _extensions(ch2)
        # The same random, session id, suites and compression.
        self.assertEqual(head2, head1)
        point = None
        expected = []
        for kind, body in ext1:
            if kind == 51 and changed:
                shares = ext2[len(expected)][1]
                self.assertEqual(ext2[len(expected)][0], 51)
                self.assertEqual(int.from_bytes(shares[:2], "big"), len(shares) - 2)
                self.assertEqual(shares[2:4], b"\x00\x17")
                self.assertEqual(int.from_bytes(shares[4:6], "big"), 65)
                point = shares[6:]
                self.assertEqual(len(point), 65)
                ec.EllipticCurvePublicKey.from_encoded_point(ec.SECP256R1(), point)
                expected.append((51, shares))
            else:
                expected.append((kind, body))
        if cookie is not None:
            expected.append((44, len(cookie).to_bytes(2, "big") + cookie))
        self.assertEqual(ext2, expected)
        echoed = hrr[:39] + ch1[39:71] + hrr[71:]
        self.assertEqual(_dumped(text, "TR"),
                         b"\xfe\x00\x00\x20" + hashlib.sha256(ch1).digest() + echoed + ch2)
        return point

    def test_a_request_for_secp256r1_and_a_cookie_gets_a_second_hello(self):
        cookie = bytes(range(1, 200))
        hrr = _hrr(group=23, cookie=cookie)
        text = self._run_kdos(self._lines(hrr), max_steps=3_000_000_000)
        self.assertEqual(_number(text, "FLAG"), 0)
        self.assertEqual(_number(text, "HS"), 26)          # TLSH-CH2-DUE
        self.assertEqual(_number(text, "KX"), 23)
        self.assertEqual(_number(text, "SUITE"), 0x1301)
        self.assertIsNotNone(self._second_hello(text, hrr, cookie, changed=True))

    def test_a_cookie_alone_keeps_the_x25519_share(self):
        cookie = b"stateless"
        hrr = _hrr(group=None, cookie=cookie)
        text = self._run_kdos(self._lines(hrr), max_steps=3_000_000_000)
        self.assertEqual(_number(text, "FLAG"), 0)
        self.assertEqual(_number(text, "KX"), 0)
        self.assertIsNone(self._second_hello(text, hrr, cookie, changed=False))

    def test_the_second_server_hello_gives_secp256r1s_shared_secret(self):
        server = ec.derive_private_key(0x1234567890ABCDEF1234567890ABCDEF, ec.SECP256R1())
        point = server.public_key().public_bytes(
            serialization.Encoding.X962, serialization.PublicFormat.UncompressedPoint)
        hrr = _hrr(group=23)
        share = _ext(51, b"\x00\x17\x00\x41" + point)
        version = _ext(43, b"\x03\x04")
        second = _server_hello(bytes(range(32)), extensions=version + share)
        x25519 = _server_hello(bytes(range(32)), extensions=version + _ext(
            51, b"\x00\x1d\x00\x20" + bytes(range(32))))
        after = _bytes("sh2", second) + _bytes("shx", x25519) + [
            "c @ TLS-HELLO-RETRY-SENT",
            "TLS-CH-BUF 44 + sh2 39 + 32 CMOVE  TLS-CH-BUF 44 + shx 39 + 32 CMOVE",
            '." AGAIN=" c @ hrr ' + str(len(hrr)) + ' TLS-PROCESS-HS-MSG . CR',
            '." X25519=" c @ shx ' + str(len(x25519)) + ' TLS-PROCESS-HS-MSG . CR',
            '." SH=" c @ sh2 ' + str(len(second)) + ' TLS-PROCESS-HS-MSG . CR',
            '." HS2=" c @ TLS-CTX.HS-STATE @ . CR',
            _dump("SHARED", "c @ TLS-CTX.SHARED", "32"),
        ]
        text = self._run_kdos(self._lines(hrr, after=after), max_steps=3_000_000_000)
        self.assertEqual(_number(text, "FLAG"), 0)
        client = self._second_hello(text, hrr, None, changed=True)
        # A second HelloRetryRequest, and a share of the group not asked for.
        self.assertEqual(_number(text, "AGAIN"), -1)
        self.assertEqual(_number(text, "X25519"), -1)
        self.assertEqual(_number(text, "SH"), 0)
        self.assertEqual(_number(text, "HS2"), 2)           # TLSH-SERVER-HELLO-RCVD
        shared = server.exchange(ec.ECDH(), ec.EllipticCurvePublicKey.from_encoded_point(
            ec.SECP256R1(), client))
        self.assertEqual(_dumped(text, "SHARED"), shared)

    def test_requests_the_client_refuses(self):
        cases = {
            "the group already sent": (_hrr(group=29), True),
            "a group not offered": (_hrr(group=24), True),
            "no change": (_hrr(group=None), True),
            "TLS 1.2": (_hrr(version=0x0303), True),
            "another suite": (_hrr(suite=0x1302), True),
            "an extension not allowed": (_hrr(extra=_ext(0x1234)), True),
            "a twice-sent extension": (_hrr(extra=_ext(51, b"\x00\x17")), True),
            "an empty cookie": (_hrr(group=None, cookie=b""), True),
            "another session id": (_hrr(), False),
            "a cookie too long for the second hello": (_hrr(cookie=bytes(1400)), True),
        }
        for label, (hrr, echo) in cases.items():
            with self.subTest(label):
                text = self._run_kdos(self._lines(hrr, echo=echo), max_steps=3_000_000_000)
                self.assertEqual(_number(text, "FLAG"), -1)
                self.assertEqual(_number(text, "SUITE"), 0)


if __name__ == "__main__":
    unittest.main()
