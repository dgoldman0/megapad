# SPDX-FileCopyrightText: 2025-2026 Daniel Goldman
# SPDX-License-Identifier: Apache-2.0
"""KDOS's TLS client against this computer's OpenSSL, over the slirp network.

The guest boots KDOS with its network stack on the simulator, trusts a test
root of these tests' own, and connects with TLS-CONNECT to a server on this
host's loopback, which Python's ssl module runs: TLS 1.2 with each kind of
key the recommended suites take, its ECDHE on x25519 or secp256r1, TLS
1.3, a TLS 1.3 server limited to secp256r1, which must answer the client's
x25519 share with a HelloRetryRequest, and servers the client must
refuse.  It sends a request, reads the reply and closes.  The openssl
command's own server runs one more TLS 1.3 connection, which updates its
keys and asks the client to update its own between two requests, since
Python's ssl module sends no KeyUpdate.  Nothing here reaches the internet:
the slirp network reaches this host only with local access on.
"""

from __future__ import annotations

import shutil
import socket
import ssl
import subprocess
import tempfile
import threading
from pathlib import Path

import pytest
from cryptography.hazmat.primitives import serialization

from tests.test_kdos_signatures import mpta_bundle, mpta_record
from tests.test_kdos_trust import _key, _name, der, make_cert
from tests.test_network_slirp import _cell, _network_machine, _run_guest

HOST = "tls12.test"
REQUEST = b"GET / HTTP/1.1\r\nHost: tls12.test\r\n\r\n"
REPLY = b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok"


def _bytes(name: str, data: bytes) -> bytes:
    """A CREATE of NAME holding DATA, sixteen bytes to a line, since each
    line of the boot script must fit MegaPad's 255-byte input buffer."""

    lines = [f"CREATE {name}".encode()]
    for start in range(0, len(data), 16):
        lines.append(b" ".join(b"%d C," % byte for byte in data[start:start + 16]))
    return b"\n".join(lines) + b"\n"


def _words(trust: bytes) -> bytes:
    """The guest's run: DHCP, the test root, SNI, then one connection that
    sends REQUEST and reads REPLY, and the outcome in variables."""

    return (
        _bytes("TL-TRUST", trust) + _bytes("TL-NAME", HOST.encode())
        + _bytes("TL-REQUEST", REQUEST) + b"""
CREATE TL-HOST 4 ALLOT  10 64 0 1 TL-HOST IP!
CREATE TL-REPLY 256 ALLOT
VARIABLE TL-PORT
VARIABLE TL-DHCP
VARIABLE TL-TRUST-STATUS
VARIABLE TL-CTX
VARIABLE TL-ERROR
VARIABLE TL-SUITE
VARIABLE TL-SENT
VARIABLE TL-LEN
VARIABLE TL-WANT
VARIABLE TL-DONE
\\ How many requests the connection carries, each read to its whole reply.
VARIABLE TL-ROUNDS  1 TL-ROUNDS !
\\ TLS-SEND answers 0 while TCP still holds an unacknowledged record, as it
\\ does right after a TLS 1.3 handshake, whose client Finished is the last
\\ record the client sends, so the request goes out once TCP has taken it.
: TL-SEND-REQUEST  ( -- )
    0 TL-SENT !
    600 0 DO
        TL-CTX @ TL-REQUEST """ + str(len(REQUEST)).encode() + b""" TLS-SEND
        DUP TL-SENT ! IF LEAVE THEN
        TCP-POLL NET-IDLE
    LOOP ;
: TL-ROUND  ( -- )
    TL-SEND-REQUEST
    TL-LEN @ """ + str(len(REPLY)).encode() + b""" + TL-WANT !
    600 0 DO
        TCP-POLL NET-IDLE
        TL-CTX @ TL-REPLY TL-LEN @ + 256 TL-LEN @ - TLS-RECV
        DUP 0> IF TL-LEN +! ELSE DROP THEN
        TL-LEN @ TL-WANT @ >= IF LEAVE THEN
    LOOP ;
: TL-ROOT  ( -- )
    DHCP-START TL-DHCP !
    TL-TRUST """ + str(len(trust)).encode() + b""" TLS-TRUST-LOAD TL-TRUST-STATUS !
    TL-NAME TLS-SNI-HOST """ + str(len(HOST)).encode() + b""" CMOVE
    """ + str(len(HOST)).encode() + b""" TLS-SNI-LEN !
    TL-HOST TL-PORT @ 0 TLS-CONNECT DUP TL-CTX !
    IF
        TL-CTX @ TLS-CTX.SUITE @ TL-SUITE !
        0 TL-LEN !
        TL-ROUNDS @ 0 DO TL-ROUND LOOP
        TL-CTX @ TLS-CLOSE DROP
    ELSE
        TLS-CONNECT-LAST-ERROR @ TL-ERROR !
    THEN
    -1 TL-DONE ! ;
"""
    )


def _pem(cert) -> bytes:
    return cert.public_bytes(serialization.Encoding.PEM)


def _identity(kind: str):
    """A root and a leaf for HOST whose key is of KIND, with the root's
    trust bundle."""

    root_key = _key("rsa2048")
    root = make_cert(_name("TLS 1.2 Test Root"), root_key, ca=True)
    leaf_key = _key(kind)
    leaf = make_cert(_name(HOST), leaf_key, root, root_key, dns=(HOST,))
    return leaf, leaf_key, root, mpta_bundle(mpta_record(der(root)))


class _Server:
    """One TLS connection on this host's loopback, served by OpenSSL."""

    def __init__(self, tmp: Path, kind: str, *, minimum, maximum, ciphers=None,
                 group: str = "X25519"):
        leaf, leaf_key, root, self.trust = _identity(kind)
        chain = tmp / "chain.pem"
        chain.write_bytes(_pem(leaf) + _pem(root))
        key = tmp / "key.pem"
        key.write_bytes(leaf_key.private_bytes(
            serialization.Encoding.PEM, serialization.PrivateFormat.PKCS8,
            serialization.NoEncryption()))
        self.context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        self.context.minimum_version = minimum
        self.context.maximum_version = maximum
        self.context.load_cert_chain(chain, key)
        if ciphers is not None:
            self.context.set_ciphers(ciphers)
        self.context.set_ecdh_curve(group)
        self.listener = socket.socket()
        self.listener.bind(("127.0.0.1", 0))
        self.listener.listen(1)
        self.listener.settimeout(60)
        self.port = self.listener.getsockname()[1]
        self.version = None
        self.cipher = None
        self.request = b""
        self.error = None
        self.thread = threading.Thread(target=self._serve, daemon=True)
        self.thread.start()

    def _serve(self) -> None:
        try:
            connection, _ = self.listener.accept()
            connection.settimeout(30)
            with self.context.wrap_socket(connection, server_side=True) as tls:
                self.version = tls.version()
                self.cipher = tls.cipher()[0]
                while len(self.request) < len(REQUEST):
                    data = tls.recv(256)
                    if not data:
                        break
                    self.request += data
                tls.sendall(REPLY)
                try:
                    tls.unwrap()
                except (OSError, ssl.SSLError):
                    pass
        except (OSError, ssl.SSLError) as error:
            self.error = error

    def close(self) -> None:
        self.thread.join(timeout=60)
        self.listener.close()


def _connect(tmp_path: Path, server, *, rounds: int = 1) -> dict:
    runtime, card = _network_machine(tmp_path, local_access=True,
                                     words=_words(server.trust))
    try:
        runtime.memory.write64(runtime.find("TL-PORT").body_address, server.port)
        runtime.memory.write64(runtime.find("TL-ROUNDS").body_address, rounds)
        _run_guest(runtime, "TL-ROOT", "TL-DONE", seconds=120)
        reply = runtime.memory.read_bytes(runtime.find("TL-REPLY").body_address,
                                          _cell(runtime, "TL-LEN"))
        return {
            "trust": _cell(runtime, "TL-TRUST-STATUS"),
            "ctx": _cell(runtime, "TL-CTX"),
            "error": _cell(runtime, "TL-ERROR"),
            "suite": _cell(runtime, "TL-SUITE"),
            "sent": _cell(runtime, "TL-SENT"),
            "reply": reply,
        }
    finally:
        card.stop()
        server.close()


class _KeyUpdateServer:
    """One TLS 1.3 connection on this host's loopback, served by the openssl
    command's s_server, which sends a KeyUpdate with update_requested when
    its input reads K.  After the first request it updates its keys, asks
    the client to update its own and answers under the new keys; it answers
    the second request too.  Its -msg trace names each KeyUpdate it sends
    (>>>) and receives (<<<), and it prints the requests it decrypts."""

    def __init__(self, tmp: Path):
        leaf, leaf_key, root, self.trust = _identity("rsa2048")
        (tmp / "leaf.pem").write_bytes(_pem(leaf))
        (tmp / "root.pem").write_bytes(_pem(root))
        (tmp / "key.pem").write_bytes(leaf_key.private_bytes(
            serialization.Encoding.PEM, serialization.PrivateFormat.PKCS8,
            serialization.NoEncryption()))
        probe = socket.socket()
        probe.bind(("127.0.0.1", 0))
        self.port = probe.getsockname()[1]
        probe.close()
        # Line-buffered, so the trace arrives as the server writes it.
        self.process = subprocess.Popen(
            ["stdbuf", "-oL", "openssl", "s_server",
             "-accept", f"127.0.0.1:{self.port}", "-naccept", "1",
             "-cert", str(tmp / "leaf.pem"), "-cert_chain", str(tmp / "root.pem"),
             "-key", str(tmp / "key.pem"), "-tls1_3", "-groups", "X25519",
             "-msg"],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT)
        self.output = b""
        self.closed = False
        self.changed = threading.Condition()
        self.reader = threading.Thread(target=self._read, daemon=True)
        self.reader.start()
        assert self._wait_for(b"ACCEPT", 1, 30), self.output
        self.thread = threading.Thread(target=self._serve, daemon=True)
        self.thread.start()

    def _read(self) -> None:
        for line in iter(self.process.stdout.readline, b""):
            with self.changed:
                self.output += line
                self.changed.notify_all()
        with self.changed:
            self.closed = True
            self.changed.notify_all()

    def _wait_for(self, text: bytes, count: int, seconds: float = 120) -> bool:
        with self.changed:
            self.changed.wait_for(
                lambda: self.output.count(text) >= count or self.closed,
                seconds)
            return self.output.count(text) >= count

    def _write(self, data: bytes) -> None:
        self.process.stdin.write(data)
        self.process.stdin.flush()

    def _serve(self) -> None:
        try:
            if not self._wait_for(REQUEST, 1):
                return
            # K must reach s_server in a read of its own, or the reply
            # behind it in the same read is dropped.
            self._write(b"K\n")
            if not self._wait_for(b"SSL_do_handshake -> 1", 1, 30):
                return
            self._write(REPLY)
            if not self._wait_for(REQUEST, 2):
                return
            self._write(REPLY)
        except OSError:
            pass

    def close(self) -> None:
        self.thread.join(timeout=150)
        try:
            self.process.wait(timeout=30)
        except subprocess.TimeoutExpired:
            self.process.kill()
            self.process.wait()
        self.reader.join(timeout=10)


# An ECDSA certificate's curve must be among the client's supported_groups
# in TLS 1.2 (RFC 8422 section 5.1.1), and this client offers x25519 and
# secp256r1, so OpenSSL will not use a P-384 certificate.
_P384_CURVE_NOT_OFFERED = pytest.mark.xfail(
    strict=True,
    reason="supported_groups names x25519 and secp256r1, so OpenSSL picks no P-384 certificate")


@pytest.mark.parametrize("kind, ciphers, suite, group", [
    ("rsa2048", "ECDHE-RSA-AES128-GCM-SHA256", 0xC02F, "X25519"),
    ("rsa2048", "ECDHE-RSA-AES128-GCM-SHA256", 0xC02F, "prime256v1"),
    ("p256", "ECDHE-ECDSA-AES128-GCM-SHA256", 0xC02B, "X25519"),
    ("p256", "ECDHE-ECDSA-AES128-GCM-SHA256", 0xC02B, "prime256v1"),
    pytest.param("p384", "ECDHE-ECDSA-AES128-GCM-SHA256", 0xC02B, "X25519",
                 marks=_P384_CURVE_NOT_OFFERED),
])
def test_tls12_with_openssl(tmp_path, kind, ciphers, suite, group):
    server = _Server(tmp_path, kind, minimum=ssl.TLSVersion.TLSv1_2,
                     maximum=ssl.TLSVersion.TLSv1_2, ciphers=ciphers, group=group)
    outcome = _connect(tmp_path, server)
    assert outcome["trust"] == 0
    assert outcome["ctx"] != 0, outcome
    assert outcome["suite"] == suite
    assert server.version == "TLSv1.2"
    assert server.request == REQUEST
    assert outcome["sent"] == len(REQUEST)
    assert outcome["reply"] == REPLY


# OpenSSL sends two NewSessionTickets after a TLS 1.3 handshake, so the
# reply reaches the client behind them.
def test_tls13_still_wins_when_offered(tmp_path):
    server = _Server(tmp_path, "rsa2048", minimum=ssl.TLSVersion.TLSv1_2,
                     maximum=ssl.TLSVersion.TLSv1_3)
    outcome = _connect(tmp_path, server)
    assert outcome["ctx"] != 0, outcome
    assert outcome["suite"] == 0x1301
    assert server.version == "TLSv1.3"
    assert server.request == REQUEST
    assert outcome["sent"] == len(REQUEST)
    assert outcome["reply"] == REPLY


def test_tls13_answers_a_hello_retry_request(tmp_path):
    """The client sends x25519's share alone; a server limited to secp256r1
    asks again, and the second ClientHello's secp256r1 share completes the
    handshake."""
    server = _Server(tmp_path, "rsa2048", minimum=ssl.TLSVersion.TLSv1_3,
                     maximum=ssl.TLSVersion.TLSv1_3, group="prime256v1")
    outcome = _connect(tmp_path, server)
    assert outcome["ctx"] != 0, outcome
    assert outcome["suite"] == 0x1301
    assert server.version == "TLSv1.3"
    assert server.request == REQUEST
    assert outcome["sent"] == len(REQUEST)
    assert outcome["reply"] == REPLY


@pytest.mark.skipif(shutil.which("openssl") is None or shutil.which("stdbuf") is None,
                    reason="needs the openssl and stdbuf commands")
def test_tls13_follows_openssl_key_updates(tmp_path):
    """OpenSSL's server updates its keys after the first request and asks
    the client to update its own: the client reads the reply under the
    server's new keys, sends its own KeyUpdate ahead of the second request,
    and OpenSSL decrypts that request under the client's new keys."""
    server = _KeyUpdateServer(tmp_path)
    outcome = _connect(tmp_path, server, rounds=2)
    trace = server.output
    assert outcome["ctx"] != 0, (outcome, trace)
    assert outcome["suite"] == 0x1301
    assert outcome["sent"] == len(REQUEST)
    assert outcome["reply"] == REPLY * 2, (outcome, trace)
    sent = b">>> TLS 1.3, Handshake [length 0005], KeyUpdate"
    received = b"<<< TLS 1.3, Handshake [length 0005], KeyUpdate"
    assert trace.count(sent) == 1, trace
    assert trace.count(received) == 1, trace
    assert trace.count(REQUEST) == 2, trace
    first = trace.index(REQUEST)
    second = trace.index(REQUEST, first + 1)
    assert first < trace.index(sent) < trace.index(received) < second, trace
    assert b"fatal" not in trace, trace


@pytest.mark.parametrize("minimum, maximum, ciphers", [
    # CBC suites alone: nothing this client offers.
    (ssl.TLSVersion.TLSv1_2, ssl.TLSVersion.TLSv1_2, "ECDHE-RSA-AES128-SHA256"),
    # Static RSA key transport alone.
    (ssl.TLSVersion.TLSv1_2, ssl.TLSVersion.TLSv1_2, "AES128-GCM-SHA256"),
    # AES-256-GCM alone: the client offers AES-128-GCM's two suites.
    (ssl.TLSVersion.TLSv1_2, ssl.TLSVersion.TLSv1_2, "ECDHE-RSA-AES256-GCM-SHA384"),
    # TLS 1.1 at most.
    (ssl.TLSVersion.TLSv1_1, ssl.TLSVersion.TLSv1_1, "ALL:@SECLEVEL=0"),
])
def test_what_rfc_9325_rules_out_is_refused(tmp_path, minimum, maximum, ciphers):
    server = _Server(tmp_path, "rsa2048", minimum=minimum, maximum=maximum,
                     ciphers=ciphers)
    outcome = _connect(tmp_path, server)
    assert outcome["ctx"] == 0
    assert outcome["error"] != 0
    assert server.request == b""
