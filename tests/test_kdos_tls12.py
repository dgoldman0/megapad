# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""KDOS TLS 1.2 client pieces: the suites' profiles, the AEAD records, the
ServerHello and its ALPN answer, ServerKeyExchange with x25519 or
secp256r1, the fixed-schedule P-256 multiplication its ECDHE uses, and the
PRF, each checked against Python's own AES-GCM, ECDH and HMAC.

TLS 1.2 is offered only as RFC 9325 recommends it: ECDHE with AES-128-GCM,
the suite sealed into a client context, never a server's.  These classes
run on the KDOS + networking snapshot that tests/test_system.py builds, as
their own unit.
"""

import hashlib
import hmac
import os
import re
import unittest

from cryptography.hazmat.primitives import hashes, serialization
from cryptography.hazmat.primitives.asymmetric import ec, padding
from cryptography.hazmat.primitives.ciphers.aead import AESGCM

from tests.test_kdos_signatures import mpta_bundle, mpta_record
from tests.test_kdos_trust import NOW, _key, _name, der, make_cert
from tests.test_system import (  # noqa: F401  (the harness the classes share)
    _KDOSNetworkTestBase,
)


def _forth_bytes(name: str, data: bytes) -> list[str]:
    lines = [f"CREATE {name}"]
    for offset in range(0, len(data), 16):
        lines.append(" ".join(f"{byte} C," for byte in data[offset:offset + 16]))
    if not data:
        lines.append("0 ALLOT")
    return lines


def _dump(label: str, address: str, length: str) -> str:
    """A line printing LABEL= then LENGTH bytes at ADDRESS in decimal,
    through tv-dump, since DO compiles only inside a definition."""

    return f'." {label}=" {address} {length} tv-dump ." ;" CR'


def _dumped(text: str, label: str) -> bytes:
    match = re.search(rf"{re.escape(label)}=([0-9 ]*);", text)
    assert match is not None, (label, text[-2000:])
    return bytes(int(value) for value in match.group(1).split())


def _number(text: str, label: str) -> int:
    match = re.search(rf"{re.escape(label)}=(-?\d+)", text)
    assert match is not None, (label, text[-2000:])
    return int(match.group(1))


def _p_sha256(secret: bytes, seed: bytes, length: int) -> bytes:
    out, a = b"", seed
    while len(out) < length:
        a = hmac.new(secret, a, hashlib.sha256).digest()
        out += hmac.new(secret, a + seed, hashlib.sha256).digest()
    return out[:length]


# The context the classes use: slot 0, wiped before and after, and a word
# that prints bytes.
_CTX = [
    ": tv-dump  ( a n -- )  0 ?DO DUP I + C@ . LOOP DROP ;",
    "VARIABLE c  0 TLS-CTX@ c !",
    "c @ /TLS-CTX 0 FILL",
]
_CTX_END = ["c @ /TLS-CTX 0 FILL"]


class TestKDOSTLS12Profiles(_KDOSNetworkTestBase):
    """A TLS 1.2 suite seals a profile only with its own hash, and only for
    a client."""

    def test_profiles_follow_suite_hash_and_role(self):
        lines = _CTX + [
            "TLS-ROLE-CLIENT c @ TLS-CTX.ROLE !",
            "TLS-SUITE-ECDHE-RSA-AES128 c @ TLS-CTX.SUITE !",
            "TLS-HASH-SHA256 c @ TLS-CTX.HASH-ID !",
            '." P1=" c @ TLS-CRYPTO-PROFILE . ." R1=" c @ TLS-RECORD-12? .',
            '." K1=" c @ TLS-KEY-LEN .',
            "TLS-SUITE-ECDHE-ECDSA-AES128 c @ TLS-CTX.SUITE !",
            '." P2=" c @ TLS-CRYPTO-PROFILE .',
            # The AES-256-GCM suites are not offered and seal nothing.
            "49196 c @ TLS-CTX.SUITE !",
            '." P3=" c @ TLS-CRYPTO-PROFILE . ." K3=" c @ TLS-KEY-LEN .',
            # A suite with another suite's hash seals nothing.
            "TLS-SUITE-ECDHE-RSA-AES128 c @ TLS-CTX.SUITE !",
            "TLS-HASH-SHA3-256 c @ TLS-CTX.HASH-ID !",
            '." P4=" c @ TLS-CRYPTO-PROFILE . ." R4=" c @ TLS-RECORD-12? .',
            # A server never holds a TLS 1.2 suite.
            "TLS-ROLE-SERVER c @ TLS-CTX.ROLE !",
            "TLS-SUITE-ECDHE-RSA-AES128 c @ TLS-CTX.SUITE !",
            '." P5=" c @ TLS-CRYPTO-PROFILE . ." R5=" c @ TLS-RECORD-12? .',
            # TLS 1.3's suite keeps its own profile and records.
            "TLS-ROLE-CLIENT c @ TLS-CTX.ROLE !",
            "TLS-SUITE-AES128-SHA256 c @ TLS-CTX.SUITE !",
            "TLS-HASH-SHA256 c @ TLS-CTX.HASH-ID !",
            '." P6=" c @ TLS-CRYPTO-PROFILE . ." R6=" c @ TLS-RECORD-12? . CR',
        ] + _CTX_END
        text = self._run_kdos(lines)
        self.assertEqual(_number(text, "P1"), 3)
        self.assertEqual(_number(text, "R1"), -1)
        self.assertEqual(_number(text, "K1"), 16)
        self.assertEqual(_number(text, "P2"), 3)
        self.assertEqual(_number(text, "P3"), 0)
        self.assertEqual(_number(text, "K3"), 0)
        self.assertEqual(_number(text, "P4"), 0)
        self.assertEqual(_number(text, "R4"), 0)
        self.assertEqual(_number(text, "P5"), 0)
        self.assertEqual(_number(text, "R5"), 0)
        self.assertEqual(_number(text, "P6"), 1)
        self.assertEqual(_number(text, "R6"), 0)


class TestKDOSTLS12Records(_KDOSNetworkTestBase):
    """TLS 1.2 AEAD records: the explicit nonce is the sequence number, the
    nonce is the salt and the explicit nonce, the additional data is the
    sequence number, type, version and plaintext length."""

    KEY = bytes(range(1, 17))
    SALT = bytes([0xA0, 0xA1, 0xA2, 0xA3])

    def _keyed(self, field: str) -> list[str]:
        key_field, iv_field = (("WR-KEY", "WR-IV") if field == "write"
                               else ("RD-KEY", "RD-IV"))
        return (
            _CTX + _forth_bytes("k12", self.KEY) + _forth_bytes("s12", self.SALT) + [
                "TLS-ROLE-CLIENT c @ TLS-CTX.ROLE !",
                "TLS-SUITE-ECDHE-RSA-AES128 c @ TLS-CTX.SUITE !",
                "TLS-HASH-SHA256 c @ TLS-CTX.HASH-ID !",
                f"k12 c @ TLS-CTX.{key_field} 16 CMOVE",
                f"s12 c @ TLS-CTX.{iv_field} 4 CMOVE",
            ]
        )

    def test_a_record_is_sealed_with_the_sequence_as_explicit_nonce(self):
        plain = b"hello over TLS 1.2, 32 bytes...!"
        lines = self._keyed("write") + _forth_bytes("pt", plain) + [
            "5 c @ TLS-CTX.WR-SEQ !",
            "CREATE rec 128 ALLOT",
            f'." LEN=" c @ 23 pt {len(plain)} rec TLS-ENCRYPT-RECORD DUP . CR',
            _dump("REC", "rec", f"{5 + 8 + len(plain) + 16}"),
            '." SEQ=" c @ TLS-CTX.WR-SEQ @ . CR',
        ] + _CTX_END
        text = self._run_kdos(lines)
        seq = (5).to_bytes(8, "big")
        aad = seq + bytes([23, 3, 3]) + len(plain).to_bytes(2, "big")
        sealed = AESGCM(self.KEY).encrypt(self.SALT + seq, plain, aad)
        expected = (bytes([23, 3, 3]) + (8 + len(sealed)).to_bytes(2, "big")
                    + seq + sealed)
        self.assertEqual(_number(text, "LEN"), len(expected))
        self.assertEqual(_dumped(text, "REC"), expected)
        self.assertEqual(_number(text, "SEQ"), 6)

    def test_a_record_opens_with_its_own_explicit_nonce_and_type(self):
        plain = bytes([20, 0, 0, 12]) + bytes(range(12))
        seq = (7).to_bytes(8, "big")
        explicit = bytes([0, 0, 0, 0, 0, 0, 0x12, 0x34])
        aad = seq + bytes([22, 3, 3]) + len(plain).to_bytes(2, "big")
        sealed = AESGCM(self.KEY).encrypt(self.SALT + explicit, plain, aad)
        record = (bytes([22, 3, 3]) + (8 + len(sealed)).to_bytes(2, "big")
                  + explicit + sealed)
        tampered = record[:-1] + bytes([record[-1] ^ 1])
        lines = self._keyed("read") + _forth_bytes("rec", record) + _forth_bytes(
            "bad", tampered) + [
            "7 c @ TLS-CTX.RD-SEQ !",
            "CREATE plain 64 ALLOT",
            f'." BAD=" c @ bad {len(record)} plain TLS-DECRYPT-RECORD . . CR',
            '." SEQ0=" c @ TLS-CTX.RD-SEQ @ . CR',
            f'c @ rec {len(record)} plain TLS-DECRYPT-RECORD',
            '." PLEN=" DUP . ." TYPE=" OVER . CR 2DROP',
            _dump("PLAIN", "plain", f"{len(plain)}"),
            '." SEQ1=" c @ TLS-CTX.RD-SEQ @ . CR',
        ] + _CTX_END
        text = self._run_kdos(lines)
        self.assertIn("BAD=0 -1 ", text)
        self.assertEqual(_number(text, "SEQ0"), 7)
        self.assertEqual(_number(text, "PLEN"), len(plain))
        self.assertEqual(_number(text, "TYPE"), 22)
        self.assertEqual(_dumped(text, "PLAIN"), plain)
        self.assertEqual(_number(text, "SEQ1"), 8)


def _ext(kind: int, body: bytes = b"") -> bytes:
    return kind.to_bytes(2, "big") + len(body).to_bytes(2, "big") + body


RI = _ext(0xFF01, b"\x00")
EMS = _ext(23)
EPF = _ext(11, b"\x01\x00")


def _server_hello(suite: int = 0xC02F, extensions: bytes = RI + EMS + EPF,
                  random: bytes = bytes(range(32, 64))) -> bytes:
    body = (b"\x03\x03" + random + b"\x20" + bytes(32)
            + suite.to_bytes(2, "big") + b"\x00"
            + len(extensions).to_bytes(2, "big") + extensions)
    return b"\x02" + len(body).to_bytes(3, "big") + body


class TestKDOSTLS12ServerHello(_KDOSNetworkTestBase):
    """A ServerHello without supported_versions negotiates TLS 1.2 only with
    an offered suite, the extended master secret, an empty
    renegotiation_info, uncompressed points and nothing unasked; a random
    ending in TLS 1.3's downgrade sentinel is refused."""

    def _process(self, hello: bytes, *, hybrid: bool = False,
                 alpn: bytes | None = None) -> str:
        """HELLO's processing after a ClientHello that offers ALPN, the one
        name given, or none."""

        offer = [] if alpn is None else _forth_bytes("offer", alpn) + [
            f"c @ offer {len(alpn)} TLS-ALPN-CONFIGURE THROW"]
        lines = _CTX + [
            "0 TLS-SNI-LEN !",
            "TLS-ROLE-CLIENT c @ TLS-CTX.ROLE !",
            ("TLS-HELLO-HYBRID" if hybrid else "TLS-HELLO-STANDARD")
            + " c @ TLS-CTX.HELLO-PROFILE !",
        ] + offer + [
            "c @ TLS-BUILD-CLIENT-HELLO 2DROP",
        ] + _forth_bytes("sh", hello) + [
            f'." FLAG=" c @ sh {len(hello)} TLS-PROCESS-HS-MSG . CR',
            '." SUITE=" c @ TLS-CTX.SUITE @ . ." HASH=" c @ TLS-CTX.HASH-ID @ .',
            '." HS=" c @ TLS-CTX.HS-STATE @ . CR',
            '." SEL=" c @ TLS-CTX.ALPN-SELECTED-LEN @ . CR',
            _dump("SR", "c @ TLS-CTX.SERVER-RANDOM", "32"),
        ] + _CTX_END
        return self._run_kdos(lines, max_steps=2_000_000_000)

    def test_a_tls12_hello_seals_its_suite_and_keeps_the_random(self):
        random = bytes(range(100, 132))
        text = self._process(_server_hello(0xC02F, random=random))
        self.assertEqual(_number(text, "FLAG"), 0)
        self.assertEqual(_number(text, "SUITE"), 0xC02F)
        self.assertEqual(_number(text, "HASH"), 1)          # SHA-256
        self.assertEqual(_number(text, "HS"), 20)           # TLSH-12-SERVER-HELLO
        self.assertEqual(_dumped(text, "SR"), random)
        # Points may be offered in several formats, uncompressed among them.
        text = self._process(_server_hello(
            0xC02B, extensions=EMS + _ext(11, b"\x02\x01\x00") + RI))
        self.assertEqual(_number(text, "FLAG"), 0)
        self.assertEqual(_number(text, "HASH"), 1)          # SHA-256

    def test_a_tls12_hello_missing_what_rfc_9325_requires_is_refused(self):
        refused = {
            "no extended master secret": _server_hello(extensions=RI + EPF),
            "no renegotiation_info": _server_hello(extensions=EMS + EPF),
            "renegotiation data": _server_hello(
                extensions=_ext(0xFF01, b"\x01\x07") + EMS),
            "an unasked extension": _server_hello(
                extensions=RI + EMS + _ext(35)),
            "a twice-sent extension": _server_hello(extensions=RI + EMS + EMS),
            "compressed points only": _server_hello(
                extensions=RI + EMS + _ext(11, b"\x01\x01")),
            "a key share": _server_hello(
                extensions=RI + EMS + _ext(51, bytes(36))),
            "a suite not offered": _server_hello(0x009C),
            "AES-256-GCM, no longer offered": _server_hello(0xC030),
            "ECDSA's AES-256-GCM": _server_hello(0xC02C),
            "TLS 1.3's suite": _server_hello(0x1301),
            "the downgrade sentinel": _server_hello(
                random=bytes(24) + b"DOWNGRD\x01"),
            "the old downgrade sentinel": _server_hello(
                random=bytes(24) + b"DOWNGRD\x00"),
        }
        for reason, hello in refused.items():
            with self.subTest(reason):
                text = self._process(hello)
                self.assertEqual(_number(text, "FLAG"), -1)
                self.assertEqual(_number(text, "SUITE"), 0)

    def test_a_tls12_server_may_leave_out_alpn_for_http11(self):
        """RFC 9325 B: TLS 1.3 requires the ALPN answer, but a TLS 1.2 server
        may send none, and HTTPS then runs HTTP/1.1, so an offer of
        http/1.1 stands as selected.  An answer that is there must be the
        name offered, and an offer of another name needs its answer."""

        def answer(name: bytes) -> bytes:
            names = bytes([len(name)]) + name
            return _ext(16, len(names).to_bytes(2, "big") + names)

        cases = (
            ("http/1.1 left out", b"http/1.1", RI + EMS + EPF, 0, 8),
            ("http/1.1 answered", b"http/1.1", RI + EMS + EPF + answer(b"http/1.1"), 0, 8),
            ("another name answered", b"http/1.1", RI + EMS + EPF + answer(b"h2"), -1, 0),
            ("h2 left out", b"h2", RI + EMS + EPF, -1, 0),
            ("nothing offered, an answer", None, RI + EMS + EPF + answer(b"http/1.1"), -1, 0),
        )
        for label, offer, extensions, flag, selected in cases:
            with self.subTest(label):
                text = self._process(_server_hello(extensions=extensions), alpn=offer)
                self.assertEqual(_number(text, "FLAG"), flag)
                self.assertEqual(_number(text, "SEL"), selected)

    def test_the_private_hybrid_hello_never_negotiates_tls12(self):
        text = self._process(_server_hello(), hybrid=True)
        self.assertEqual(_number(text, "FLAG"), -1)
        self.assertEqual(_number(text, "SUITE"), 0)


def _signed(key, scheme: int, content: bytes) -> bytes:
    """KEY's signature over CONTENT by the TLS signature scheme SCHEME."""

    digest = {0x0403: hashes.SHA256(), 0x0503: hashes.SHA384(),
              0x0804: hashes.SHA256(), 0x0805: hashes.SHA384(),
              0x0806: hashes.SHA512(), 0x0401: hashes.SHA256(),
              0x0501: hashes.SHA384(), 0x0601: hashes.SHA512(),
              0x0201: hashes.SHA1()}[scheme]
    if scheme in (0x0403, 0x0503):
        return key.sign(content, ec.ECDSA(digest))
    if scheme >> 8 == 8:
        return key.sign(content, padding.PSS(padding.MGF1(digest),
                                             digest.digest_size), digest)
    return key.sign(content, padding.PKCS1v15(), digest)


class TestKDOSTLS12KeyExchange(_KDOSNetworkTestBase):
    """TLS 1.2's Certificate, without TLS 1.3's request context and entry
    extensions, authenticates the leaf; ServerKeyExchange's signature over
    both randoms and the ECDHE parameters, x25519's or secp256r1's, must
    verify under the leaf's key with a scheme ClientHello offered, never
    SHA-1, and a secp256r1 point must lie on the curve."""

    CLIENT_RANDOM = bytes(range(0x40, 0x60))
    SERVER_RANDOM = bytes(range(0x80, 0xA0))
    POINT = bytes(range(0xC0, 0xE0))

    def _check(self, kind: str, schemes: dict[str, tuple]) -> str:
        """Each of SCHEMES, a label for (scheme, tamper) or (scheme, tamper,
        params), signs a ServerKeyExchange of x25519's parameters or the
        PARAMS given, which the client checks in turn."""
        root_key = _key("rsa2048")
        root = make_cert(_name("TLS12 Root"), root_key, ca=True)
        leaf_key = _key(kind)
        leaf = make_cert(_name("kx.example"), leaf_key, root, root_key,
                         dns=["kx.example"])
        entries = b"".join(len(c).to_bytes(3, "big") + c
                           for c in (der(leaf), der(root)))
        body = len(entries).to_bytes(3, "big") + entries
        cert_msg = b"\x0b" + len(body).to_bytes(3, "big") + body
        params = b"\x03\x00\x1d\x20" + self.POINT
        content = self.CLIENT_RANDOM + self.SERVER_RANDOM + params
        epoch_ms = NOW * 1000
        rtc = 0xFFFF_FF00_0000_0B08
        bundle = mpta_bundle(mpta_record(der(root)))
        lines = _CTX + _forth_bytes("tv-trust", bundle) + [
            f'tv-trust {len(bundle)} TLS-TRUST-LOAD ." TRUST=" .',
        ] + _forth_bytes("cert-msg", cert_msg) + _forth_bytes(
            "cr", self.CLIENT_RANDOM) + _forth_bytes("sr", self.SERVER_RANDOM)
        lines += [f"{(epoch_ms >> (8 * i)) & 0xFF} 0x{rtc + i:016X} C!"
                  for i in range(8)]
        lines += [
            'S" kx.example" TLS-SNI-HOST SWAP CMOVE',
            "10 TLS-SNI-LEN !",
            "TLS-ROLE-CLIENT c @ TLS-CTX.ROLE !",
            "TLSS-HANDSHAKE c @ TLS-CTX.STATE !",
            "TLS-HASH-SHA256 c @ TLS-CTX.HASH-ID !",
            "TLS-SUITE-ECDHE-RSA-AES128 c @ TLS-CTX.SUITE !",
            "TLSH-12-SERVER-HELLO c @ TLS-CTX.HS-STATE !",
            "cr c @ TLS-CTX.CLIENT-RANDOM 32 CMOVE",
            "sr c @ TLS-CTX.SERVER-RANDOM 32 CMOVE",
            "X509-EDGE-CACHE-CLEAR TLS-TR-RESET",
            ": tv-cert ( -- flag ) BEGIN c @ cert-msg "
            f"{len(cert_msg)} TLS-PROCESS-HS-MSG DUP X509-PATH-PENDING = "
            "WHILE DROP REPEAT ;",
            '." CERT=" tv-cert . ." HS=" c @ TLS-CTX.HS-STATE @ . CR',
        ]
        for label, (scheme, tamper, *given) in schemes.items():
            params = given[0] if given else b"\x03\x00\x1d\x20" + self.POINT
            content = self.CLIENT_RANDOM + self.SERVER_RANDOM + params
            ec_scheme = scheme in (0x0403, 0x0503)
            if ec_scheme == kind.startswith("rsa"):
                # A scheme for the other kind of key: refused before any
                # check, so plausible bytes stand in for a signature.
                signature = bytes(range(70)) if ec_scheme else bytes(256)
            else:
                signature = _signed(leaf_key, scheme, content)
            if tamper:
                signature = signature[:-1] + bytes([signature[-1] ^ 1])
            ske_body = (params + scheme.to_bytes(2, "big")
                        + len(signature).to_bytes(2, "big") + signature)
            ske = b"\x0c" + len(ske_body).to_bytes(3, "big") + ske_body
            name = f"ske-{label}"
            lines += _forth_bytes(name, ske) + [
                f'." {label}=" c @ {name} {len(ske)} TLS12-VERIFY-KEY-EXCHANGE . CR',
            ]
        lines += [_dump("POINT", "c @ TLS-CTX.PEER-PUBKEY", "32"),
                  _dump("P256", "c @ TLS-CTX.PEER-POINT", "64"),
                  '." GROUP=" c @ TLS-CTX.KX-GROUP @ . CR'] + _CTX_END
        return self._run_kdos(lines, max_steps=3_000_000_000)

    def test_rsa_leaf_signs_with_pss_or_pkcs1(self):
        text = self._check("rsa2048", {
            "PSS256": (0x0804, False), "PSS512": (0x0806, False),
            "PKCS256": (0x0401, False), "PKCS384": (0x0501, False),
            "TAMPERED": (0x0804, True), "SHA1": (0x0201, False),
            "ECDSA": (0x0403, False),
        })
        self.assertIn("TRUST=0 ", text)
        self.assertEqual(_number(text, "CERT"), 0)
        self.assertEqual(_number(text, "HS"), 21)          # TLSH-12-CERT
        for label in ("PSS256", "PSS512", "PKCS256", "PKCS384"):
            self.assertEqual(_number(text, label), 0, label)
        for label in ("TAMPERED", "SHA1", "ECDSA"):
            self.assertEqual(_number(text, label), -1, label)
        self.assertEqual(_dumped(text, "POINT"), self.POINT)
        self.assertEqual(_number(text, "GROUP"), 29)

    def test_a_secp256r1_point_on_the_curve_is_kept(self):
        server = ec.generate_private_key(ec.SECP256R1())
        point = server.public_key().public_bytes(
            serialization.Encoding.X962, serialization.PublicFormat.UncompressedPoint)
        off = point[:-1] + bytes([point[-1] ^ 1])
        text = self._check("rsa2048", {
            "OFF": (0x0804, False, b"\x03\x00\x17\x41" + off),
            "P384": (0x0804, False, b"\x03\x00\x18\x41" + point),
            "SHORT": (0x0804, False, b"\x03\x00\x17\x40" + point[1:]),
            "COMPRESSED": (0x0804, False, b"\x03\x00\x17\x21"
                           + bytes([2 + (point[-1] & 1)]) + point[1:33]),
            "CURVE": (0x0804, False, b"\x03\x00\x17\x41" + point),
        })
        for label in ("OFF", "P384", "SHORT", "COMPRESSED"):
            self.assertEqual(_number(text, label), -1, label)
        self.assertEqual(_number(text, "CURVE"), 0)
        self.assertEqual(_number(text, "GROUP"), 23)
        self.assertEqual(_dumped(text, "P256"), point[1:33][::-1] + point[33:][::-1])

    def test_ecdsa_leaves_sign_with_either_hash(self):
        for kind in ("p256", "p384"):
            with self.subTest(kind):
                text = self._check(kind, {
                    "E256": (0x0403, False), "E384": (0x0503, False),
                    "TAMPERED": (0x0503, True), "PSS": (0x0804, False),
                })
                self.assertEqual(_number(text, "CERT"), 0)
                self.assertEqual(_number(text, "E256"), 0)
                self.assertEqual(_number(text, "E384"), 0)
                self.assertEqual(_number(text, "TAMPERED"), -1)
                self.assertEqual(_number(text, "PSS"), -1)


class TestKDOSTLS12P256(_KDOSNetworkTestBase):
    """secp256r1's ECDHE runs on the fixed-schedule secret path: a scalar
    times the base point gives the client's point and times the server's
    point the shared one, whose x Python's ECDH agrees on; a scalar outside
    [1, n-1] leaves the outputs as they were."""

    def test_the_secret_path_multiplies_the_base_and_a_peer_point(self):
        n = 0xFFFFFFFF00000000FFFFFFFFFFFFFFFFBCE6FAADA7179E84F3B9CAC2FC632551
        k = int.from_bytes(os.urandom(32), "big") % (n - 1) + 1
        client = ec.derive_private_key(k, ec.SECP256R1())
        server = ec.generate_private_key(ec.SECP256R1())
        shared = client.exchange(ec.ECDH(), server.public_key())
        mine = client.public_key().public_numbers()
        peer = server.public_key().public_numbers()
        le = lambda value: value.to_bytes(32, "little")
        lines = _CTX + _forth_bytes("k", le(k)) + _forth_bytes("zero", bytes(32)) + (
            _forth_bytes("qx", le(peer.x))) + _forth_bytes("qy", le(peer.y)) + [
            "CREATE gx 32 ALLOT  CREATE gy 32 ALLOT",
            "CREATE sx 32 ALLOT  CREATE sy 32 ALLOT",
            "sx 32 7 FILL  sy 32 7 FILL",
            '." BASE=" k gx gy _P256-SECRET-BASE-MUL-CHECKED . CR',
            '." PEER=" k qx qy sx sy _P256-SECRET-MUL-CHECKED . CR',
            _dump("GX", "gx", "32"), _dump("GY", "gy", "32"), _dump("SX", "sx", "32"),
            '." ZERO=" zero qx qy sx sy _P256-SECRET-MUL-CHECKED . CR',
            _dump("AFTER", "sx", "32"),
            '." SCALAR=" _P256S-E-SCALAR . CR',
        ]
        text = self._run_kdos(lines, max_steps=3_000_000_000)
        self.assertEqual(_number(text, "BASE"), 0)
        self.assertEqual(_number(text, "PEER"), 0)
        self.assertEqual(_dumped(text, "GX"), le(mine.x))
        self.assertEqual(_dumped(text, "GY"), le(mine.y))
        self.assertEqual(_dumped(text, "SX"), shared[::-1])
        self.assertEqual(_number(text, "ZERO"), _number(text, "SCALAR"))
        self.assertEqual(_dumped(text, "AFTER"), shared[::-1])


class TestKDOSTLS12PRF(_KDOSNetworkTestBase):
    """TLS12-PRF is P_SHA256 for the AES-128 suites."""

    def test_prf_matches_p_sha256(self):
        secret = bytes(range(0x30, 0x60))
        label = b"key expansion"
        seed = bytes(range(64))
        length = 104
        lines = _CTX + _forth_bytes("sec", secret) + _forth_bytes("lab", label) + (
            _forth_bytes("sd", seed)) + [
            "TLS-ROLE-CLIENT c @ TLS-CTX.ROLE !",
            "TLS-SUITE-ECDHE-ECDSA-AES128 c @ TLS-CTX.SUITE !",
            "TLS-HASH-SHA256 c @ TLS-CTX.HASH-ID !",
            f"CREATE out {length} ALLOT",
            f'." ST=" c @ sec {len(secret)} lab {len(label)} sd {len(seed)} '
            f'out {length} TLS12-PRF . CR',
            _dump("OUT", "out", f"{length}"),
            # Too long a label and seed together is refused.
            f'." LONG=" c @ sec {len(secret)} lab 100 sd 64 out 8 TLS12-PRF . CR',
        ] + _CTX_END
        text = self._run_kdos(lines)
        self.assertEqual(_number(text, "ST"), 0)
        self.assertEqual(_dumped(text, "OUT"), _p_sha256(secret, label + seed, length))
        self.assertNotEqual(_number(text, "LONG"), 0)


if __name__ == "__main__":
    unittest.main()
