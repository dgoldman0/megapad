<!-- SPDX-FileCopyrightText: 2025-2026 Daniel Goldman -->
<!-- SPDX-License-Identifier: CC-BY-4.0 -->
# Native TLS Hardening

Status: secure listener policy publication is now usable; the bounded client profile,
socket-independent server handshake through client Finished, exact lower
transport ownership/close, and atomic queued-child attachment are qualified,
and attached initial ClientHello ingress plus the complete ACK-paced server
flight, protected client-Finished ingress, and protected terminal disposition
are now qualified. Exact authenticated accepted-socket publication is also
qualified. `TLS-LISTEN` now atomically copies ALPN/early-data/deadline policy,
pins the exact credential, publishes the TCP listener, and owns exact setup
rollback plus listener close/unpin cleanup. It returns the opaque listener
handle and generation consumed by `TLS-SERVER-ACCEPT-CLAIM`, which moves one
queued child directly into a newly pinned TLS server context without exposing
a plaintext accepted socket. KDOS owns the exact context/child authority,
credential policy and signing, fragmented ingress, flight construction and
transport, client-Finished authentication, terminal disposition,
authenticated socket publication, and exact close or abort. Akashic's
persistent inbound listener owner composes those lower entries through XIO,
which owns operation serialization, deadlines, cancellation, retained success,
callback containment, and cooperative cleanup. Successful publication is
adopted into the shared established KDOS-TLS NIO port and then passed unchanged
to HCONN. Independent TLS 1.3 clients qualify two connections on one listener,
HTTP application bytes, authenticated close and FIN, plus cancellation,
timeout, malformed-handshake, cleanup-contention, and recovery paths. The
bounded lower engine and the Akashic lifecycle split are closed; broader
profile and concurrency work remains separate maturity work.
Transport closure updated: 2026-08-15

M* integration closure: 2026-08-23 at qualified MegaPad code `ca02a40`

## 2026-08-23 M* Integration Closure

The qualified M* code checkpoint is
`ca02a40c04840791c731dbb7c77ecd7e85eb4909` on
`integration/secure-registry-burrow`. It retains the secure-server transport and
capacity-derived registry contracts described below, then exposes
`PROVIDED-SPAN` as the public caller-owned exact-ID registration path required
by paired binary-image loaders. The operation uses the same dynamic Bank-0
registry transaction as parsed `PROVIDED` and does not change TLS geometry,
protocol behavior, authority, runtime limits, or production capacity.

At exact M* code `ca02a40`, the in-sandbox sequential sweep passed 3,614 tests,
skipped 36, and deselected the four host-loopback UDP-backend cases in 1,502.26
seconds. The focused dynamic-registry selector passed 11/11, and the
module/`PROVIDED` guard selector passed 69/69. The earlier `8f0e478` checkpoint
remains the historical source of the `BALANCE` correction and adjoining
`TestKDOSMulticore` result of 87/87 in 854.40 seconds, plus 11 other sandboxed
networking cases. Final host-environment confirmation at exact `ca02a40`
passed all four AF_INET loopback/UDP-backend cases through the required
sequential harness in 2.25 seconds (4 passed, 3,650 deselected).

The first documentation-only M* head,
`c3210bf54f2116190770c0b95caaa0b9b396e937`, carries the original ledger
update. Later documentation advances the exact pre-landing M* closure head to
`a8cb7995363ebd5177e7e94375abd068e322329f`. Neither head replaces `ca02a40` as
the qualified MegaPad executable revision or adds executable qualification.

Paired A* completion qualified exact Akashic executable code
`4b8680568a229b1bd114d3a05fa4e73f745157ab` against exact MegaPad executable
code `ca02a40c04840791c731dbb7c77ecd7e85eb4909`. The Akashic Checkpoint-5
product journey passed at 27.1 billion guest steps in 811.14 seconds with
stable replay, its read-only Rabbit data plane, and complete teardown; the
current canonical Desktop passed at 13.288 billion steps in 332.51 seconds.
Akashic documentation-only A* head
`c69fbe57cb6169c80560033e94d3d9a640ad9def` records that result without
replacing either tested executable revision. This is paired application
integration evidence, not a TLS qualification, a new TLS claim, or a MegaPad
code change. Local MegaPad `main` was fast-forwarded to exact pre-landing M*
closure head `a8cb7995363ebd5177e7e94375abd068e322329f`, and local Akashic `main`
was fast-forwarded to exact A* closure head
`c69fbe57cb6169c80560033e94d3d9a640ad9def`. The cached `origin/main` refs,
confirmed fresh during landing preflight, remain MegaPad
`f4b8144786001e423291b9458f24e0efa7ab70ce` and Akashic
`d2e9551ffc37e324bb83acf51108f506599edfd5`; neither repository has been
pushed. The documentation-only landing record containing this update follows
those pre-landing heads and adds no executable qualification. Exact
`ca02a40`/`4b86805` remain the qualified executable pair.

## Historical 2026-08-22 Combined Integration Reconciliation

The secure-server transport contracts below are unchanged by the combined
module-registry integration. Stable registry nodes and buckets use Bank-0
allocation and survive `XMEM-RESET`. TLS source compilation and its XMEM
workspaces now occupy explicitly disjoint, capacity-derived spans:
`USERLAND-INIT` divides the space above the live high-water and below
`XMEM-LIMIT` between the user dictionary and general XMEM, defaulting to an
equal split, while a pre-init `U-XMEM-RESERVE!` selects the general-XMEM reserve
and complementary dictionary span.

The BIOS exposes `DICT-BOUNDS!`, `DICT-BOUNDS-OFF`, `DICT-BASE@`,
`DICT-LIMIT@`, and `DICT-FAULT-XT!`. Every HERE-growing emitter and native
`WORD` preflights its complete span. Exact fit succeeds; rewind, address wrap,
or overrun throws caught KDOS dictionary fault `-8` before the first write.
Bank-0 stack/heap-margin enforcement remains active when external bounds are
off, and XMEM floor/free-list/`XMEM-HERE` validation prevents allocation
into the user dictionary.

`8f0e478` also fixes a general KDOS scheduler defect: `BALANCE` moves work only
when the busiest queue exceeds the target by more than one, so sparse layouts
converge without circulating singleton tasks. This does not change the TLS
authority model or the historical LAST-ACK fixture diagnosis, which remains a
correct account of queued final-ACK service after HCONN terminal.

The historical in-sandbox sequential sweep at `8f0e478` passed 3,613 tests,
skipped 36, and deselected the four host-loopback UDP-backend tests in 1,470.94
seconds.
`TestKDOSMulticore` separately passed 87/87 in 854.40 seconds, and 11 other
`tests/test_networking.py` cases pass in the sandbox. The approval service
rejected unsandboxed execution at that historical checkpoint. Final M*
closure subsequently passed all four current-tree host AF_INET loopback cases
on unchanged executable code in 2.25 seconds; their exact node IDs are recorded
in `docs/net-hardening.md` and the module-registry handoff. The current
four-core networking source fixture uses 485M steps as a
test-infrastructure allowance; no TLS geometry, protocol, runtime, or production
capacity limit changed.

## Purpose

MegaPad must authenticate a remote service on the machine itself. A Linux
companion, emulator service, or host certificate library is not part of the
security architecture. Host tools may generate fixtures and drive tests, but
KDOS parses the wire message, builds the path, verifies signatures, checks the
clock and hostname, and gates application traffic.

The relevant standards are [TLS 1.3 (RFC 8446)](https://www.rfc-editor.org/rfc/rfc8446),
[TLS 1.3 Traces (RFC 8448)](https://www.rfc-editor.org/rfc/rfc8448),
[the TLS exporter channel binding (RFC 9266)](https://www.rfc-editor.org/rfc/rfc9266),
and [PKIX certificates (RFC 5280)](https://www.rfc-editor.org/rfc/rfc5280).
The current implementation is a deliberately bounded profile of those
standards, not a complete WebPKI implementation.

## Server-Role Boundary and Readiness

TLS server support belongs in the KDOS networking module.  KDOS already owns
TCP, the TLS record layer, transcript and key scheduling, X.509 mechanics,
alerts, and connection cleanup.  Higher layers should receive an authenticated
secure byte stream and should not implement another TLS engine.  Listener
policy, application protocol behavior, peer authorization, and service
identity remain higher-layer responsibilities.

The current implementation is a complete listening server for the documented
bounded TLS 1.3 profile. KDOS
admits and retains a full-width ClientHello, applies the pinned credential
policy, obtains one checked 64-byte entropy transaction, constructs exact
ServerHello and EncryptedExtensions messages, the ServerHello echoing the
client's session id, performs X25519, hashes
ClientHello || ServerHello, and installs role-correct handshake epochs as one
atomic phase. A second transaction streams the exact pinned Certificate chain
into the transcript, signs the RFC 8446 server CertificateVerify context,
constructs exact CertificateVerify and Finished messages, commits the final
transcript digest, and derives master, application, and exporter secrets. A
connection-owned emitter now retains one exact record across backpressure,
emits plaintext ServerHello followed by MSS-fitting protected records through
Finished, commits its sequence and cursors only after exact admission, and
installs only the S-AP write epoch after Finished admission. Lower emitter
qualification remains useful in isolation, while the complete public path is
also exercised over the actual KDOS TCP and socket layers.
`TLS-SERVER-CONTEXT-BEGIN` returns its newly claimed context generation, and
`TLS-SERVER-ACCEPT-ATTACH` requires that carried token before it consumes one
generation-qualified queued child and publishes reciprocal context/TCB
authority in one TLS-to-NET transaction. Thus stale context authority is
rejected before queue mutation. `TLS-SERVER-FLIGHT-STEP` seals that exact pair
during flight preparation, uses a dedicated owner-qualified TCP adapter, and
retains byte-identical backpressure. It exact-aborts a dead current child;
stale lower authority clears only the old TLS binding and cannot reclaim a
reused TCB incarnation. `TLS-SERVER-CLIENT-HELLO-STEP` now reads the initial
handshake through that same pair. It reassembles arbitrary TCP segmentation
and multiple nonempty TLSPlaintext records; each ClientHello-fragment record
may use legacy version `0x0301` or `0x0303`. It consumes at most one record per
call. Fatal
peer input latches a closing disposition while preserving the binding and pin;
dead or stale transport follows the same exact-incarnation cleanup rule.
`TLS-SERVER-CLIENT-FLIGHT-BEGIN-ATTACHED` and
`TLS-SERVER-CLIENT-FLIGHT-STEP` retain the completed flight's seal and read at
most one exact protected record directly from that child. TCP header/body
segmentation remains retryable, raw caller-fed ingress is excluded once the
seal is bound, and Finished authentication leaves any following record in the
TCP receive ring. `TLS-SERVER-INGRESS-DISPOSITION-STEP` consumes only that
sticky terminal classification. It retains one protected fatal or close-notify
record byte-exactly across lower backpressure, or completes without a TLS
response for a non-close peer alert. Alert admission advances the retained TCP
stream once; close cannot bypass a pending disposition and FIN cannot precede
the admitted alert's cumulative ACK.
`TLS-SERVER-SOCKET-PUBLISH` is the only publication path for a transport-bound
server context. It requires the carried exact context generation and a fully
authenticated, pinned, sealed attached state. One TLS-to-credential-to-NET
transaction revalidates the exact child and reserves a TLS descriptor before
the irreversible credential release, then publishes handshake state and both
sides of the descriptor/context edge. Credential or NET contention and socket
capacity leave the complete ready state unchanged. Stale child authority
publishes nothing and remains explicitly abortable; a reused TCB is untouched.
The generationless `TLS-HANDSHAKE-PUBLISH` entry rejects a bound server, and
retained seal history preserves that refusal if a retryable stale abort clears
the context's live TCB fields before credential unpin can complete. Defensive
post-unpin failure cleanup aborts through the already-held exact NET authority;
an internal invariant breach quarantines the private CONNECTING descriptor
instead of returning it to allocation while context ownership is uncertain.
The bounded inbound engine now rejects offered 0-RTT under a sealed caller
wire-byte budget, authenticates and reassembles the exact client Finished,
commits the transcript through that message, installs C-AP read, and leaves
establishment behind the existing explicit publication boundary. A
socket-independent composition test uses a Python-standard-library
SHA-256/HMAC/HKDF oracle plus a fixed externally generated AES-GCM
client-Finished record, reaches publication, checks published ALPN and
independently derived exporter output. This qualifies the byte-level protocol
boundary. A separate stateful OpenSSL MemoryBIO client supplies
independent-stack evidence through the production composition: Akashic drives
the generation-qualified KDOS server phases, adopts the published descriptor
into the shared NIO port, and gives that already-open port to HCONN. The client
verifies the leaf/intermediate chain and hostname, negotiates `http/1.1`,
exchanges a real HTTP request and response, and completes peer-first
`close_notify` plus TCP FIN. A second client succeeds on the same listener, and
the companion recovery journey proves cancellation, deadline expiry,
malformed-ClientHello disposition, contended cleanup, and a later good NIO
connection. Python 3.13's `SSLObject` exposes no exporter API, so that journey
cannot compare exporter bytes; the independent HKDF/AES-GCM oracle remains the
exporter evidence.

The lower secure-accept contract is deliberately phase-oriented and
nonblocking. `TLS-SERVER-ACCEPT-CLAIM` returns exact context authority or a
retryable empty/contention status. The Akashic owner carries that authority
through ClientHello ingress, exact hello and signed-flight preparation,
ACK-paced emission, attached client-flight ingress, disposition, publication,
and close or role-neutral exact abort. Each KDOS entry performs one bounded
security/transport action and retains unresolved lower authority for retry.
XIO, not KDOS, decides operation admission, deadline/cancellation precedence,
retained-result adoption, and exact-once cleanup. After successful publication,
the descriptor irreversibly transfers into the shared established-port
lifecycle. The following lower-level facts
continue to bound an authenticated server role:

- P-256 `EC-MUL` branches on scalar bits and remains qualified only for public
  verification data. Private signing now uses the separate fixed-schedule
  operation documented below; the two paths are not interchangeable.
- RSA implements the public operation only.  There is no private RSA
  operation, PSS signing path, or blinding contract.
- KDOS now has a lower-owned private-key and TLS credential-handle lifecycle.
  Its two-cell opaque handle prevents accidental raw-pointer exposure to
  higher layers, but the storage remains ordinary KDOS memory and cannot claim
  HSM-style isolation from arbitrary local supervisor code on this machine.
- The checked `ENTROPY-FILL` BIOS interface fails atomically, but the checked-in
  RTL TRNG backend is deterministic development logic.  Emulator vectors can
  qualify protocol behavior; they cannot establish physical key-generation or
  ephemeral-secret entropy claims.
- Handshake transcript and certificate state, the blocking client-handshake
  record buffer, transient plaintext, and several cryptographic scratch arenas
  remain module-global.  The lower module serializes their public use under one
  exact owner.  Application partial records, retained plaintext, and
  post-handshake fragments are now connection-owned, so alternating receive
  calls cannot overwrite another context's cross-call state.  True concurrent
  TLS execution remains unsupported until the remaining shared state becomes
  connection-owned.

The first interoperable server signature profile is
`ecdsa_secp256r1_sha256`, which matches the existing certificate parser and
client signature offer. The native secret-scalar operation, deterministic
RFC 6979 generation, fixed-work signing arithmetic, canonical DER staging,
complete signer scratch cleanup, lower-owned credential storage, public-key
matching, and cancellation publication arbitration are implemented. Closing
the bounded server gate required composing the exact-child stages through the
Akashic XIO/NIO owner and external-stack socket interoperability; both are now
qualified.
Reusing `EC-MUL` or precomputing a fixture signature remains
test scaffolding rather than a server security result.

Generic ALPN bytes, the TLS 1.3 exporter construction, per-context negotiated
hash state, per-context application RX state, and enforced serialized scratch
ownership are now implemented as independently useful client/server substrate.
`TLS-LISTEN` is the explicit policy-bearing listener entry: it pins the exact
credential, copies one protocol-bounded ALPN plus rejected-0RTT/deadline values,
attaches the passive TCB, publishes listener state last, and returns the exact
opaque listener authority for nonblocking secure claim. The generic
`LISTEN` entry remains fail-closed for TLS descriptors, and `SOCK-ACCEPT`
refuses a secure listener before consuming its queue. Evidence must keep
emulator protocol correctness, RTL behavior, and physical entropy/side-channel
claims separate.

The negotiated crypto profile is now connection-owned.  A live context carries
an immutable endpoint role and an exact cipher-suite/hash pair.  ServerHello
publishes the hash identifier first and the suite last; the suite is the sealed
marker.  Hash, HMAC, HKDF, Finished, key schedule, and each record operation
reject an unset or mismatched pair instead of consulting a process-global mode
bit.  Record operations also reselect the AES width from their context before
touching output.  The machine-wide TLS owner described below serializes the
AES selector and larger scratch arenas; this prevents cross-context corruption
but does not make operations concurrent.

The public `TLS-BUILD-FINISHED` builder is a raw-context operation. It rejects
socket-owned contexts and contexts retained by either half of the server
flight/ingress protocol, returning zero without changing the destination,
transcript, write sequence, or owner depth. Owner-held handshake code enters
the parenthesized builder only after its own lifecycle admission. This keeps a
reusable context address from bypassing descriptor or server-driver authority.

Handshake and application traffic secrets retain their RFC endpoint names in
the context (`c_*` and `s_*`), while record directions are selected from the
immutable endpoint role.  Thus client write/server read use client traffic
secrets and server write/client read use server traffic secrets.  The server
application transition is intentionally split. Flight preparation has already
derived the transcript-bound application/exporter secrets without installing
record epochs. After the exact Server Finished bytes are accepted, the server
installs only the prederived S-AP write epoch and enters
`TLSH-CLIENT-FINISHED-PENDING`. Its client-handshake read key and sequence
remain live; only a verified and transcript-committed client Finished permits
installation of the prederived C-AP read epoch and
`TLSH-APPLICATION-READY`. This prevents transport backpressure or a
premature state publication from discarding the key needed to authenticate the
peer's final handshake message.  Once an admitted key-schedule or epoch-install
operation fails, the context records the exact terminal error while wiping all
partial schedule and record secrets; neither the schedule nor the final server
read cutover can be retried from cleared prerequisites.

## Security Invariant

`TLS-SEND-DATA` is reachable only after all of the following succeed in order:

1. `ServerHello` and the handshake key schedule.
2. `EncryptedExtensions` with exact handshake framing.
3. A complete server `Certificate` message.
4. A path from the leaf to a provisioned anchor that may vouch for the host:
   a global anchor when no scoped anchor binds the host, otherwise a scoped
   anchor that names it.
5. Certificate validity, CA constraints, key usage, EKU, name constraints,
   SAN, hostname, and the anchor's distrust-after date.
6. Every certificate signature on that path: ECDSA P-256 with SHA-256, ECDSA
   P-384 with SHA-384, or RSA PKCS#1 v1.5 with SHA-256, -384 or -512.
7. `CertificateVerify`, proving possession of the authenticated leaf key.
8. The server `Finished` MAC.
9. Exact ALPN byte selection when the caller configures a required protocol.

For the client role, only step 7 sets `TLS-CTX.PEER-AUTH`. The application key
schedule additionally requires `TLSH-SERVER-FINISHED`; it stages application
keys and the exporter master secret in `TLSH-APPLICATION-READY` without
publishing an established connection. For the server role the same bit means
that the required peer handshake proof is complete: it remains clear while the
server holds its client-handshake read epoch and is set only after client
Finished verifies and the client application read epoch installs. Only after
the complete local Finished boundary is accepted does `TLS-HANDSHAKE-PUBLISH`
set `TLSS-ESTABLISHED`, expose exporter use, and wipe superseded schedule
secrets. Starting a new ClientHello clears retained authentication and exporter
state.

## Implemented Native Profile

### Bounded DER and X.509

`DER-READ` accepts definite, canonical DER lengths of at most four length
octets and never reads beyond the caller's limit. `X509-DESC-PARSE` accepts a
positive caller-bounded span whose canonical outer DER object consumes that
span exactly, and records borrowed slices in a 256-byte `/X509-CERT`
descriptor. It has no private 128-through-8192-byte certificate limit. The
trust-bundle and client Certificate-message surfaces impose that range as
their own profile bound; the server credential surface instead uses the TLS
uint24 framing bound described below.

The parser currently requires:

- X.509 version 3.
- A key it can use: an uncompressed P-256 or P-384 point, or an
  `rsaEncryption` key with explicit NULL parameters, a modulus of whole bytes
  from 2048 to 8192 bits and an odd exponent from 3 to below 2^33, the
  largest BoringSSL accepts. An even modulus or exponent, or an exponent
  below 3, is malformed; another well-formed key, curve or size answers
  `X509-PARSE-UNSUPPORTED`. `XC.PUB-ALGO` holds the key type
  (`X509-KEY-RSA`, `-P256`, `-P384`), `XC.PUB-E-A`/`-U` the RSA exponent and
  `XC.SPKI-A`/`-U` the whole SubjectPublicKeyInfo.
- A well-formed signature AlgorithmIdentifier. ECDSA with SHA-256 or SHA-384
  (no parameters) and RSA PKCS#1 v1.5 with SHA-256, -384 or -512 (exactly a
  NULL parameter) are recognised by their TLS SignatureScheme values; any
  other algorithm parses as `X509-SIG-OTHER`, which no verification accepts,
  so a trust anchor's own signature may use any algorithm.
- Byte-identical outer and TBS signature AlgorithmIdentifiers.
- UTC or Generalized time with seconds and `Z`.
- Bounded BasicConstraints, KeyUsage, EKU, SAN, SKI, AKI and NameConstraints
  parsing. A NameConstraints value holds a permitted set, an excluded set or
  both, each a nonempty list of subtrees with no minimum or maximum; an IP
  base is an address and mask of 4 or 16 bytes each.
- Rejection of duplicate recognized extensions and unknown critical
  extensions.

DNS names use ASCII-only labels of at most 63 bytes. Empty labels, illegal
punctuation, edge hyphens, embedded wildcards, and broad forms such as `*.com`
are rejected. A wildcard covers exactly one leftmost label. IDNA and IP address
SANs are not implemented.

### P-256 ECDSA

The verifier converts network big-endian values to the Field ALU's
little-endian representation, enforces canonical DER integers, checks
`0 < r,s < n`, validates the public point against the P-256 curve, computes the
two scalar products, rejects infinity, and compares `R.x mod n` with `r`.

ECDSA verification operates only on public data. Its Jacobian
`EC-MUL`/`EC-ADD`/`EC-DOUBLE` path branches on scalar bits and exceptional
points, so it is not a private-key primitive and must not be reused for
signing.

Server-signing work uses a separate internal P-256 base-point substrate. It
uses complete homogeneous-projective formulas for `a=-3`, executes exactly
256 MSB-first double/add/select rounds for every admitted scalar, and selects
coordinates with Field arithmetic rather than `FCMOV`. Scalar range admission
scans all 32 bytes; an invalid scalar still executes the full path with a
dummy scalar and cannot publish either staged output. This gives a fixed
architectural instruction schedule with respect to valid scalar contents. It
does not claim physical power-analysis resistance or make caller-address
qualification constant-cycle.

The internal operation is serialized by the machine-wide TLS owner. Its
single exact 960-byte workspace includes scalar, projective points, staged
affine output, pointer metadata, and cleanup sinks. Success, rejection after
owner acquisition, and caught Forth exceptions clear the inversion state used
by the operation, clear Field ACC and raw-multiply previous-result halves,
scrub the complete workspace, and release ownership. A busy return acquires
nothing and leaves the current owner's workspace untouched. The raw internal
entry remains qualification substrate rather than a public raw-key API. The
credential words described below retain long-term private keys in lower-owned
records and expose only opaque two-cell generational handles.

The internal ECDSA-P256-SHA256 composition adds an exact 856-byte signing
lane, for 1,816 bytes across the two newly composed private lanes while it
invokes the 960-byte base-point operation. Existing lock-9 HMAC/SHA scratch is
separately owned and accounted. It implements RFC 6979 `bits2octets`, K/V
initialization, and deterministic candidates with public checked
HMAC-SHA256. Candidate processing is arranged in unrolled four-trial batches:
all four trials execute a real fixed-schedule base multiplication and complete
`r`/`s` arithmetic, even after an earlier usable result. Four is not a retry
cap. An exhausted batch performs candidate four's rejection transition and
continues with another batch, so zero/out-of-range `k` and the required
ECDSA-level `r=0` or `s=0` retry semantics are complete without a hidden
attempt limit. `TLS-CREDENTIAL-SIGN` arms one exact operation generation, and
the signer samples it only after a complete four-trial batch and before
accepting that batch's result. Cancellation therefore has batch-boundary
latency without truncating private arithmetic. The credential wrapper signs
into a private DER lane and arbitrates a request arriving after that sample
under lock 11 before caller publication. Every terminal cleanup disarms the
borrowed generation cell.

Modulo-order arithmetic uses ordinary residues under the custom P-256 order
with its deliberate zero Montgomery-selector buffer. The signer reduces the
SHA-256 digest and affine x-coordinate, computes
`s = k^-1 (h + r*d) mod n`, and selects the first complete result with
arithmetic byte masks. Only then does it construct minimal positive ASN.1
INTEGERs in a staged 72-byte DER lane. Publication checks the actual encoded
length, so a 71-byte signature accepts an exact 71-byte caller capacity rather
than imposing the mathematical 72-byte maximum as a blanket minimum. Low-S
normalization is not applied; it is not required by TLS and would disagree
with the RFC 6979 Appendix A vector.

Invalid keys run the complete dummy-key private path but cannot publish.
Range, capacity, and alias errors are atomic. Acquired-owner exits and caught
Forth exceptions scrub both private lanes, clear the Field inversion/ACC/raw
multiply state touched by signing, and restore exactly one recursive owner
depth. Lower HMAC operations independently own and wipe their scratch. The
qualification establishes an ordinary-case fixed architectural schedule, not
physical power-analysis resistance, and Forth `CATCH` does not contain an
architectural trap.

### Lower-owned server credentials

`TLS-CREDENTIAL-POOL-INIT` is a once-only core-0 control-plane operation. The
caller selects a positive slot count; KDOS allocates one exact 184-byte record
per slot, plus only the backing allocator's required alignment. The pool has
no compile-time maximum, is independent of TLS connection count, and is not
silently reduced to the client path builder's eight-certificate capacity.
The pool requires XMEM and is protected below `XMEM-FLOOR`. This is an
explicit platform requirement, not a credential-count cap: the canonical
loadable networking module already relies on the XMEM userland dictionary and
dynamic tables, while the 1 MiB Bank-0 layout cannot host that complete source
after KDOS has established its heap.

A public credential identity is the two-cell pair `(slot+1, generation)`.
Neither cell is a memory pointer, zero is not a valid generation, deletion
preserves the old generation so the preceding handle becomes stale, and a
slot is retired rather than allowing generation wrap to revive an old
authority. Each signing operation has a separate generation used only to bind
cancellation to that exact operation. These generations are in-memory
capability metadata, not durable anti-rollback counters.

`TLS-CREDENTIAL-PROVISION` accepts a leaf-first concatenation of
self-delimiting DER Certificate values and one 32-byte little-endian P-256
private scalar. The nonempty chain is copied into an exact lower allocation
before validation; TLS `CertificateEntry` lengths and extension vectors are
not credential state. There is no private entry-count or per-certificate
8192-byte ceiling. Every entry must have an exact canonical outer Certificate
SEQUENCE containing, in order, a TBS SEQUENCE, AlgorithmIdentifier SEQUENCE,
and a nonempty byte-aligned signature BIT STRING. Only the leaf is deeply
parsed by the implemented X.509 profile; intermediates remain opaque after
that shallow structural proof.

The protocol bound is the synthesized wire sum `sum(DER length + 5) <=
0xFFFFFB`: three bytes for each certificate length and two bytes for the
initially empty per-entry extension vector, within the TLS uint24 Certificate
body after its empty request context and list header. Server transcript
construction already synthesizes that exact framing while streaming the chain
through SHA-256. The protected emitter reuses those framing words while
streaming the same chain without forcing a large admitted chain through the
fixed transcript arena. Ordinary multi-record coverage exists; the
uint24-maximum emitted Certificate remains release evidence, but no maximum-
chain generator or executable capstone is currently checked in. That evidence
still requires a reproducible generator, an independently derived framing,
transcript, and application-secret oracle, and an explicit checked execution
limit.

The leaf must have an uncompressed P-256 public key, must not be a CA, and,
when present, KeyUsage must allow digital signatures and EKU must allow server
authentication or any usage. Provisioning computes `dG` with the private
fixed-schedule path and compares the complete 65-byte public point before it
publishes the slot. This proves certificate/key correspondence; it does not
authenticate the chain, check its signatures or validity interval, or apply a
client trust/hostname policy.

`TLS-CREDENTIAL-PUBLIC` copies the 65-byte public point and reports signature
scheme `ecdsa_secp256r1_sha256` plus the certificate count.
`TLS-CREDENTIAL-CHAIN` supports a zero-output length query or copies the exact
owned concatenated-DER chain. `TLS-CREDENTIAL-SIGN` accepts only an opaque
handle and a 32-byte SHA-256 digest, signs into lower staging, and publishes
only the actual DER span, bounded by the mathematical 72-byte P-256 maximum,
after capacity, alias, and late-cancellation checks. In particular, the
qualified 71-byte vector requires only 71 output bytes. None of these
operations returns a private-key address.

`TLS-CREDENTIAL-SIGN-CANCEL` takes the short registry lock without taking the
TLS workspace owner, so its metadata path is suitable for a different
physical core to mark the currently active operation generation. Lock 11 has
an explicit nonrecursive `(COREID,TASK-ID)` software owner because its
hardware primitive is depthless and same-core reentrant. Same-core
cancellation while lock 10 is active returns busy; a different physical core
may publish the request. The synchronous signer checks only after a complete
four-trial batch, and lock 11 arbitrates a later request before publication.
The four-core emulator capstone executes this path with a real full-batch
credential signature: a peer physical core cancels the exact operation,
caller output remains unchanged, and both credential and TLS owner state are
clean afterward. This is architectural emulator evidence, not a physical
board or interrupt-handler claim.

`TLS-CREDENTIAL-DELETE` is synchronous core-0 revocation. It refuses a live
reference, clears the complete record except for stale-generation metadata,
wipes the complete allocated DER-chain payload including allocator padding,
and frees that payload. Provisioning and signing failures publish neither a
partial handle nor caller output, release their owners, and wipe private and
allocation staging. Runtime `XMEM-RESET` is deferred through a credential-aware
wrapper: it refuses reset while credentials are active, preserves the
floor-protected pool after all credentials are deleted, and retains the
underlying no-XMEM reset as a no-op.

Credential statuses occupy `-4320` through `-4334`: state, range, allocation,
capacity, stale handle, malformed DER chain, unsupported leaf profile,
invalid key, key mismatch, busy, alias, lower crypto failure, cancelled, no
active signing operation, and retired generation respectively.

### RSA and P-384 on the Montgomery module

RSA of any width and P-384 share one multi-precision Montgomery module
(`MPM-*`, §16.7c.1 of `networking.f`). Numbers are strings of 256-bit
digits, and each product step runs on the Field ALU's raw multiply:
one `FMUL-RAW` and two `FMUL-ADD-RAW` per digit, whose 512-bit sum cannot
wrap. The RSA words take an `RSA-KEY` record of a big-endian modulus and
exponent of any length, so the arithmetic has no fixed width; the
certificate key profile still admits only 2048-bit moduli and exponent
65537. `RSA-PKCS1-VERIFY` checks exact PKCS#1 v1.5 encodings for SHA-256,
SHA-384 and SHA-512 digests, and `RSA-PSS-VERIFY` checks EMSA-PSS with MGF1
over the digest's hash and a salt as long as the hash, as TLS 1.3 requires.
`ECDSA-P384-VERIFY` verifies P-384 signatures over two-digit contexts for
the field prime and the group order.

Measured on the emulator on 2026-11-24, at the documented 100 MHz clock, one
signature check costs:

| Check | Cycles | Time |
|---|---:|---:|
| RSA-2048 PKCS#1 v1.5 | 1.68M | 17 ms |
| RSA-2048 PSS | 1.73M | 17 ms |
| RSA-3072 PKCS#1 v1.5 | 3.50M | 35 ms |
| RSA-4096 PKCS#1 v1.5 | 5.93M | 59 ms |
| ECDSA P-384 | 72.0M | 0.72 s |
| ECDSA P-256 (Field ALU prime) | 1.82M | 18 ms |

The earlier fixed RSA-2048 code took 36.5M cycles per check on `UM*`.

RSA's workspace is shared and grows to the widest modulus seen, so the RSA
words run on core 0 and one at a time. Physical worker cores and a second
caller receive `RSA-E-BUSY` (`-2`); a workspace that cannot grow returns
`RSA-E-ALLOC` (`-3`). A check is short enough to run within one poll, so
there is no stepped RSA interface.

### Trust Bundles

The default trust store is empty. `TLS-TRUST-LOAD` copies an in-memory MPTA
version 2 bundle into storage sized to it, and its anchor table to its record
count; storage only grows, and is reused by the next load. A failed load
leaves no anchors. An anchor must use a supported key, be a CA, and, when
KeyUsage is present, permit certificate signing.

Bundle format, all integer fields big-endian:

```text
magic             4 bytes   "MPTA"
format_version    u16       2
record_count      u16
generation        u64       provisioning metadata

repeated record_count times:
flags             u16       bit 0: the scope includes names below it
scope_length      u16       0..253
constraints_length u16
cert_length       u32       1..8192
distrust_after    u64       seconds since 1970; 0 for none
scope             bytes     ASCII DNS name; empty for a global anchor
constraints       bytes     a DER NameConstraints value, or none
certificate       bytes     DER X.509 CA certificate
```

A record without a scope is a global anchor, which may end the path of any
host that no scoped anchor binds. A scoped anchor, such as a private root,
binds the host its scope names, and with `TTAF-SUBDOMAINS` every name below
it: such a host's path may end only at scoped anchors that name it, so a
public certificate cannot stand in for the private one. A nonzero
distrust-after time refuses paths whose leaf's notBefore is later, as
Mozilla's root program sets for some roots (`TLS-CERT-DISTRUSTED`). Imposed
constraints hold every certificate whose subject is the anchor's, cross
certificates included, as NSS holds TUBITAK's root to `.tr`; they apply
beside the anchor certificate's own NameConstraints.

The format itself is not signed and `generation` is not an anti-rollback
counter. The caller must obtain the bundle through a trusted provisioning path:
Akashic composes it from reviewed contributors and a digest-pinned root set.

### Path Building

`X509-PATH-BEGIN ( certs count hostname hlen now -- ior )` and
`X509-PATH-STEP ( -- ior )` search for a path from the leaf, descriptor zero,
through the presented CA certificates in any order, to an anchor. The search
backtracks over every candidate issuer at each depth, anchors first, so a
cross-signed copy of a root whose own issuer is gone, an extra certificate, or
a presented issuer with the right name and the wrong key does not end it.
Each `X509-PATH-STEP` checks at most one signature: a P-384 check, the
costliest, takes 72.0M cycles, 0.72 s at 100 MHz, so a caller that steps once
per poll keeps the machine responsive. `BEGIN` answers `X509-PATH-PENDING`
once the search has started, or the leaf's failure; `STEP` answers
`X509-PATH-PENDING` while work remains, 0 for a complete path, or the most
recent specific failure of a candidate (`TLS-CERT-NO-TRUST` when none came
close). `X509-VERIFY-CHAIN` runs the whole search at once. The search:

- requires the leaf not to be a CA;
- checks digitalSignature and serverAuth when those extensions are present;
- checks SAN hostname and RTC validity;
- links issuer/subject and AKI/SKI when both key identifiers are available;
- checks CA BasicConstraints, keyCertSign, EKU restrictions, and pathLen,
  counting no self-issued certificate;
- applies every CA's and anchor's name constraints, own and imposed, to the
  certificates below it, except self-issued ones above the leaf: DNS names
  and IP addresses against permitted and excluded subtrees, directory names
  against permitted subtrees by their leading RDNs, and a wildcard name as
  excluded when the excluded subtree lies below its base. A name of another
  form under a subtree of that form, or a named subject under an excluded
  directory subtree, fails closed;
- allows an anchor only for hosts its scope permits and leaves issued
  before its distrust-after date;
- verifies each signature with the issuer's key: ECDSA P-256 with SHA-256,
  ECDSA P-384 with SHA-384, the pairs Mozilla's root policy allows, or RSA
  PKCS#1 v1.5 with SHA-256, -384 or -512.

A successful path adds the edges of its intermediates to a per-boot cache,
keyed by SHA-256 over the child certificate's bytes and the issuer's
SubjectPublicKeyInfo. The same bytes under the same key verify the same way
every time, so a later search over that edge skips only its signature
arithmetic; every other check runs again. Leaf edges are not cached, and an
edge enters the cache only from a complete path, so the cache grows with the
intermediates the machine has trusted, by doubling from 16 entries of 32
bytes. `X509-EDGE-CACHE-CLEAR` empties it.

Failures return stable `TLS-CERT-*` statuses from `-4101` through `-4111`;
`-4110` is `TLS-CERT-ALLOC`, storage that cannot grow, and `-4111`
`TLS-CERT-DISTRUSTED`. `TLS-CERT-LAST-ERROR` retains the Certificate-message
result. A clock earlier than 2020 is considered untrustworthy and fails
closed.

Measured on the emulator at 100 MHz against chains captured from public
hosts on 2026-11-24 and the NSS roots they end at
(`tests/fixtures/tls/webpki_chains.json`), the first search for a host costs
one signature per edge: 216.8M cycles (2.2 s) for Let's Encrypt's three
P-384 edges to ISRG Root X2, 74.1M for github.com's P-256 and P-384 edges,
13.8M for hnrss.org's three RSA edges, two of them by RSA-4096 keys, and 3.6M
for an RSA-2048 chain under DigiCert Global Root G2. A later host under a
cached intermediate pays only its leaf's edge: 1.8M for an RSA-2048 leaf,
71.1M for one issued by a P-384 intermediate.

### TLS Certificate Messages

`TLS-PARSE-CERTIFICATE` validates the handshake header and exact body length,
requires the main-handshake empty request context, checks the exact
certificate-list length, bounds every certificate and per-entry extension
vector, and rejects more than eight entries. It requires SNI and a loaded
trust store, and starts the path search, answering `X509-PATH-PENDING`;
`TLS-CERTIFICATE-STEP` then advances it one signature at a time. The leaf
public key, with an RSA key's exponent, is copied to CertificateVerify scratch
only after the full path succeeds; every failure clears that scratch first.
`TLS-PROCESS-HS-MSG` answers `X509-PATH-PENDING` for a Certificate message
while its search runs, leaving the message in place, the transcript untouched
and the handshake state unchanged; the caller calls it again with the same
message, once per poll, until it answers 0 or fails. The search keeps its
certificates in that message, so `TLS-BUILD-CLIENT-HELLO` abandons a search
an earlier handshake left pending (`X509-PATH-ABANDON`): a later Certificate
message that lands at the same address with the same length starts a new
search instead of finishing the old one over different bytes.

CertificateVerify accepts the schemes ClientHello offers: ECDSA P-256 with
SHA-256 (`0x0403`) and P-384 with SHA-384 (`0x0503`) for those leaf keys,
and RSA-PSS with SHA-256, -384 or -512 (`0x0804`-`0x0806`) for an
`rsaEncryption` leaf, whose signature must be as long as its modulus. The
scheme's hash also hashes the signed content.

Those are client receive/path-building bounds. In particular, this surface
admits only 128-through-8192-byte entries and retains at most eight
descriptors. They do not constrain the separately owned server credential
list, whose count follows its caller-provided TLS vector and whose total size
is bounded by the Certificate body's uint24 wire length.

The handshake dispatcher enforces the prototype's certificate-authenticated
sequence:

```text
ClientHello -> ServerHello -> EncryptedExtensions -> Certificate
            -> CertificateVerify -> Finished
```

Unknown, duplicate, truncated, and out-of-order handshake messages fail. This
profile does not currently support PSK-only handshakes, post-handshake client
authentication, or a server CertificateRequest.

Handshake messages are reassembled across protected records in a bounded
73732-byte buffer. The plaintext `ServerHello` may also span records, but it
must be the only plaintext handshake message before encrypted traffic begins.
Transcript and reassembly overflow are sticky fatal failures.

Server construction is deliberately committed before wire progress.
`TLS-SERVER-PREPARE-HELLO` publishes exact ServerHello and
EncryptedExtensions ledger bytes plus the role-correct handshake epochs.
`TLS-SERVER-PREPARE-FLIGHT` then streams the owned ClientHello, ledger, and
pinned DER chain through SHA-256; generates exact CertificateVerify and
Finished messages; and derives the final master, C-AP, S-AP, and exporter
secrets. Busy and cancelled signing leave the first phase retryable. An
admitted signer/crypto failure is terminal and wipes derived secrets without
orphaning the credential pin needed by abort cleanup.

`TLS-SERVER-FLIGHT-STEP-WITH` advances that immutable flight through a
socket-independent all-or-none callback. After flight preparation, the dead
8192-byte duplicate-extension bitmap becomes a one-way phase union containing
one exact TCP-MSS-sized pending TLS record, 152 bytes of emitter metadata, and
64 bytes of ingress metadata; workspace geometry does not grow. Client-flight
partial records later reuse the existing 16,896-byte record lane, while at most
36 fragmented Finished bytes use the per-context retained lane. Plaintext
ServerHello is emitted first without
consuming a protected-record sequence. EncryptedExtensions, the streamed
Certificate framing and DER, CertificateVerify, and Finished are then packed
into protected records whose complete wire images fit one TCP MSS.

The callback receives a borrowed read-only record only while it is executing,
and lock 10 is not held across that call. Zero means backpressure and retains
the exact record, nonce, sequence, and logical cursors. The exact record length
means the callback synchronously accepted or independently retained every
byte, after which sequence and cursors commit. A retained retry must use the
same callback execution token; changing adapters is refused without offering
or mutating the record. A short nonzero result, callback exception, or callback
return while owning lock 10 is terminal. Same-context
public record, key-schedule, ALPN-publication, alert, and post-handshake
mutators refuse throughout the pending-flight lifetime. Abort remains possible
between callback invocations and wipes the union and releases the credential.

`TLS-SERVER-FLIGHT-STEP` is the attached counterpart. Flight preparation seals
either the exact reciprocal `(TCB, generation)` or the socket-independent zero
pair. The attached entry accepts only the former and invokes a fixed
owner-qualified exact-send adapter; the generic callback entry accepts only
the latter. Local seal/binding agreement is checked under TLS ownership, while
reciprocal TCB authority and liveness are checked inside the fixed NET
transaction. A terminal result exact-aborts a dead current child before local
erasure; stale authority instead erases only the old TLS binding and leaves a
possible reused TCB untouched. If cleanup itself throws, pending wire bytes are
wiped but the seal, binding, and credential pin remain available to
`TLS-ABORT`.

`TLS-SERVER-CLIENT-HELLO-STEP` is the attached inbound counterpart before
flight preparation. The raw memory parser is refused as soon as TCB authority
exists. The step retains a partial TLSPlaintext record in the context record
lane and appends complete nonempty handshake fragments to the full-width
ClientHello lane. It derives the exact message bound from the uint24 handshake
header, rejects coalesced/trailing bytes, and never reads beyond the current
record. `TLS-SERVER-CLIENT-HELLO-RECORD` tells the cooperative upper owner to
step again immediately after a complete nonfinal record;
`TLS-SERVER-CLIENT-HELLO-COMPLETE` means the parser committed the exact
message. No or partial record progress returns `NONE` with
`TLS-E-WOULD-BLOCK`. Every reachable retained record is a strict prefix, so
the owner-qualified receive necessarily revalidates reciprocal authority before
append or parser commit. Unexpected lower throws release the TLS owner and
preserve the exact binding and credential pin for `TLS-ABORT`.

After exact Finished admission, the emitter installs only the prederived S-AP
write epoch, preserves the C-HS read epoch and its sequence, and publishes
client-Finished-pending. The caller-selected callback entry intentionally has
no raw-TCB authority; attached emission is available only through the fixed
sealed adapter.

Socket-independent tests use `TLS-SERVER-CLIENT-FLIGHT-BEGIN` to seal a
nonnegative caller-provided wire-byte budget only when both the transport
fields and emitter seal are zero. The attached path instead uses
`TLS-SERVER-CLIENT-FLIGHT-BEGIN-ATTACHED` with the exact context generation and
completed-flight transport seal. Failed trial C-HS decryption can be discarded
only when the owned ClientHello offered `early_data`, the budget admits the
complete record, and no protected client-handshake record has authenticated.
Discard does not advance the read sequence. Exact compatibility CCS is ignored
without spending the budget or closing the window. The first authenticated
record closes the window permanently; a later tag failure is `bad_record_mac`,
even if budget remains.

`TLS-SERVER-CLIENT-FLIGHT-FEED` copies at most one record per call into
connection-owned storage and retains partial headers, bodies, and the exact
36-byte client Finished across calls and protected-record boundaries. It
accepts only handshake or alert content before authentication. Finished is
verified under the retained C-HS secret against the transcript through server
Finished; only then is the transcript replayed through client Finished and the
prederived C-AP read epoch installed. The completed context is authenticated
and `TLSH-APPLICATION-READY`, but remains `TLSS-HANDSHAKE` until
`TLS-HANDSHAKE-PUBLISH` releases the credential pin, wipes handshake-only
state, and publishes the secure application stream.

Feed progress distinguishes an ordinary consumed record, verified Finished,
an outbound fatal-alert disposition, an outbound close-notify disposition, and
a terminal peer alert. Terminal disposition is sticky across repeated calls.
Terminal cleanup wipes read, transcript, schedule, exporter, and fragment
state, normally releases credential ownership, and retains only S-AP write
state needed by the later authoritative adapter to encode a protected response.
If credential unpin is contended or fails, its generational handle remains for
`TLS-ABORT` retry and the disposition becomes `internal_error` with
`TLS-E-HANDSHAKE-CRYPTO`. The feed does not claim to send that response.
Protocol mutation remains excluded from emitter
completion through publish, close, or abort, and no raw TCB value grants input
or output authority.

`TLS-SERVER-CLIENT-FLIGHT-STEP` is the fixed attached adapter around that same
record engine. It owner-qualifies each exact receive against the reciprocal TCB
generation, reads only the missing five-byte header prefix and then the
protocol-derived complete record bound, and returns `NONE`/`WOULD-BLOCK`,
`RECORD`, or `FINISHED` without consuming a following record. A stale context
generation cannot read peer bytes. Known transport failure exact-aborts only
the sealed incarnation and wipes the TLS epoch; a lower receive throw wipes the
complete retained lanes while preserving the seal and binding for
`TLS-ABORT`. The adapter returns terminal fatal/close classifications without
claiming transmission.

`TLS-SERVER-INGRESS-DISPOSITION-STEP` is the separate exact-child output
boundary. It accepts the carried context generation and no caller-provided
alert or callback. `SEND-FATAL` maps to protected `[2, description]`,
`SEND-CLOSE` maps to protected `[1, close_notify]`, and a non-close peer alert
maps to no response. The completed emitter's connection-owned pending lane
retains the 24-byte ciphertext while the send window or NET owner blocks; the
S-AP sequence commits only after all-or-none TCP admission and the write epoch
is then wiped. A stale child token is treated as already disposed and cannot
touch a replacement incarnation. Completion means response admission or an
intentional no-response, not ACK or FIN; the existing close path enforces that
handoff. The protected fatal and close records match fixed independent
AES-GCM fixtures.

`TLS-ALPN-CONFIGURE` copies zero or one exact ProtocolName into connection-owned
storage before the handshake.  A nonempty name is bounded by ALPN's one-byte
wire length, so its admitted size is 1 through 255 bytes.  ClientHello emits
the caller's bytes without interpreting them, and EncryptedExtensions must
select that one name exactly.  Missing, empty, duplicate, truncated, trailing,
or mismatched selections fail before a result is published.

`TLS-CONNECT-NAMED` and `TLS-CONNECT-HYBRID-NAMED` are the protocol-neutral
blocking entry points. `TLS-ALPN-CONFIGURED` returns the owned configured
bytes. `TLS-ALPN-SELECTED` publishes the result only after the connection is
established and the peer is authenticated; earlier calls return `0 0`. Plain
`TLS-CONNECT` requests no ALPN.  `TLS-CONNECT-ALPN` and
`TLS-CONNECT-HYBRID-ALPN` preserve the existing `http/1.1` compatibility
caller; they compose the same generic bytes and are not a registry for
additional application protocols.

### TLS 1.2 client

A ServerHello without `supported_versions` negotiates TLS 1.2, which KDOS
accepts in the client role only, for the public profile, and only on the terms
of RFC 9325: one of the two offered suites, ECDHE_RSA or ECDHE_ECDSA with
AES_128_GCM_SHA256, no compression, the extended master secret and an empty
`renegotiation_info` both present, `ec_point_formats` naming uncompressed
points if sent, and no extension the client did not ask for beyond the SNI
acknowledgement. An ALPN answer that is there must be the one name offered,
as in TLS 1.3, but a TLS 1.2 server may leave ALPN out: HTTPS then runs
HTTP/1.1, so an offer of `http/1.1` stands as selected, while an offer of any
other name still needs its answer. A server random that ends in RFC 8446's
downgrade sentinel is refused, since the client offered TLS 1.3. The crypto
profile is AES-128-GCM with the SHA-256 PRF. The AES-256-GCM suites are not
offered: AES-128-GCM is RFC 9325's first recommendation, and leaving out their
SHA-384 PRF keeps one HMAC for TLS 1.2.

The server's flight comes in clear after its ServerHello. Its Certificate
message has the TLS 1.2 form and goes through the same path search and host
check as TLS 1.3's, one signature per call. Its ServerKeyExchange must name
one of the two offered groups, x25519 with its 32-byte point or secp256r1 with
a 65-byte uncompressed point that lies on the curve, and carry a signature by
the leaf's key over both randoms and the parameters, with a scheme the leaf's
key kind allows: ECDSA with SHA-256 or SHA-384, RSA-PSS, or PKCS #1 with
SHA-256, SHA-384 or SHA-512; SHA-1 is refused. That signature authenticates the server. A CertificateRequest ends
the handshake, since the client presents no certificate, and so does any
message out of place. At ServerHelloDone the client's flight is due:
`TLS12-CLIENT-FLIGHT` makes a fresh key pair of the server's group, takes
the X25519 shared secret or the x of the secp256r1 shared point as the
premaster secret (RFC 8422 5.10), derives the extended
master secret over the transcript through ClientKeyExchange, expands the key
block with the TLS 1.2 PRF, and builds ClientKeyExchange, ChangeCipherSpec and
the sealed Finished as three records in one buffer. `TLS12-SERVER-CCS` takes
the server's ChangeCipherSpec, after which its records are sealed from
sequence 0, and the server's Finished is checked in constant time before the
connection is published. The two randoms and the master secret live in the
context at +1000, +1032 and +1064, and the master secret is wiped with the
handshake secrets. The group and a secp256r1 point live at +1112 and +1120
until the flight. Both secp256r1 multiplications, the client's point and the
shared one, run on the fixed-schedule secret path that ECDSA signing uses,
with the complete Renes-Costello-Batina formulas over any validated base
point; a scalar outside [1, n-1] is drawn again.

Records are AES-GCM with the 4-byte salt from the key block and the sequence
number as the explicit 8-byte nonce, and with the sequence number, type,
version and length as additional data. `TLS-CLIENT-RECORD` classifies each
record of either version's handshake for both drivers, the blocking
`TLS-CONNECT` loop and Akashic's polled transport. After the handshake a
HelloRequest, like any other handshake message, ends the connection.

Offering secp256r1 also lets a TLS 1.2 server present a P-256 ECDSA
certificate, whose curve RFC 8422 requires among the client's groups. A
certificate on P-384 stays out of reach, since the client offers no P-384 key
exchange. The groups are listed in the ClientHello both versions share, and
TLS 1.3's first key share is x25519's alone, so a TLS 1.3 server that would
rather use secp256r1, or wants a cookie back, answers with a
HelloRetryRequest. Every TLS 1.3 ServerHello must echo the session id the
client sent, as RFC 8446 4.1.3 requires and KDOS's own server does; a TLS 1.2
ServerHello names the server's own and is not checked against it.

### HelloRetryRequest

The standard client answers one HelloRetryRequest (RFC 8446 4.1.4). It must
echo the client's session id, name TLS 1.3 by `supported_versions` and the
suite `TLS_AES_128_GCM_SHA256`, and ask for a change: a key share of
secp256r1, the one offered group the first ClientHello sent no share of, a
cookie, or both. A request for any other group, for x25519 again, for no
change, with any other extension or an extension twice, or a second request
ends the handshake; the private hybrid profile takes none. The second
ClientHello is the first with its key share replaced by secp256r1's, from a
fresh scalar on the fixed-schedule secret path, and the cookie added last, in
a record of version 0x0303. `TLS-CH-BUF` holds it, so a cookie longer than
the room left there ends the handshake: 1,296 bytes for a hello without SNI
or ALPN whose key share changes. The transcript restarts as `message_hash` with the
first ClientHello's SHA-256, then the request and the second ClientHello
(RFC 8446 4.4.1). The context records the request's suite at +1184 and its
group in `KX-GROUP`; the second ServerHello must keep that suite, negotiate
TLS 1.3 and send a share of that group, a secp256r1 point that lies on the
curve, whose shared x is the ECDHE secret. `TLSH-CH2-DUE` asks the driver to
send the record `TLS-HELLO-RETRY` gives, and `TLS-HELLO-RETRY-SENT` returns
the handshake to waiting for the ServerHello, behind which a compatibility
ChangeCipherSpec is skipped (RFC 8446 D.4). Both drivers do so: the blocking
`TLS-CONNECT` loop and Akashic's polled transport. A HelloRetryRequest must
end its record, as a ServerHello does.

`tests/test_kdos_tls_hello_retry.py` checks the second ClientHello and the
transcript against Python's reading of RFC 8446, the second ServerHello's
shared secret against Python's ECDH, and the requests the client refuses.
`tests/test_kdos_tls12.py` checks the profiles, records against Python's
AES-GCM, the PRF against an independent P_SHA256, ServerHello acceptance and
its refusals, the ALPN answer TLS 1.2 may leave out, ServerKeyExchange schemes,
tampering and key kinds, secp256r1 points on and off the curve, and the secret
path's multiplications against Python's ECDH. `tests/test_kdos_tls12_slirp.py`
runs KDOS on the simulator over slirp against this host's OpenSSL: TLS 1.2
with RSA and P-256 certificates over x25519 and secp256r1 key exchange, TLS
1.3 when offered, a TLS 1.3 server limited to secp256r1 that must send a
HelloRetryRequest, a KeyUpdate exchange with the openssl command's server, and
the servers RFC 9325 rules out, AES-256-GCM alone among them, with the P-384
certificate marked as an expected failure.

### TLS exporters and serialized ownership

After the transcript includes the authenticated server Finished,
`TLS-KS-APPLICATION` derives `exporter_master_secret` with the TLS 1.3
`"exp master"` label. It stages that value alongside the application record
keys. A client installs both role-correct directions. A server installs its
application write direction only and retains its client-handshake read epoch
until client Finished authentication cuts that direction over. Exporter access
remains unavailable until `TLS-HANDSHAKE-PUBLISH` publishes the authenticated
connection.
The public `TLS-EXPORT` construction is:

```text
intermediate = Derive-Secret(exporter_master_secret, caller_label, "")
context_hash = Hash(raw_caller_context)
output       = HKDF-Expand-Label(intermediate, "exporter",
                                 context_hash, requested_length)
```

The caller label is 1 through 249 printable ASCII bytes, the raw context is
hashed without an application-specific interpretation, and the output bound
is the TLS 1.3 HKDF limit of 8160 bytes for the implemented 32-byte hashes.
All caller spans are checked before derivation. Input or output overlap with
TLS contexts, their RX workspaces, or exporter/HKDF scratch is rejected, as is
output overlap with the caller label or context. Output is staged and copied
once only after both expansions succeed; the exporter master secret is never
returned. Fatal
records, alerts, close, abort, context reuse, and handshake failure make it
unavailable and wipe the retained value.

The exporter known-answer test derives the RFC 8448 exporter master secret
from that RFC's master secret and transcript hash. It then applies RFC 9266's
`EXPORTER-Channel-Binding`, empty-context, 32-byte tuple. RFC 9266 specifies
the tuple rather than a final byte vector, so the checked expected output was
reproduced independently from the RFC 8448 inputs.

Hardware lock 10 is the machine-wide TLS workspace owner. Recursion is bound
to the exact `(COREID,TASK-ID)` with a software depth, which closes the
hardware lock's depthless same-core reacquire case. Public connection, record,
application-data, alert, close/abort, crypto-dispatch,
handshake-publication, exporter, and ordinary credential entry points acquire
it nonblockingly. Credential registry publication uses hardware lock 11 only
in a short section beneath lock 10 and releases it before lower crypto. The
resulting order is 10, optionally 11 and release, then KDOS HMAC/HKDF lock 9
and checked BIOS crypto lock 8. Credential cancellation takes only lock 11 and
does not call crypto while holding it.
Credential `TC.REFS` is a checked natural-cell reference count rather than a
binary signing bit. An internal server flight may pin immutable chain metadata
under lock order 10 then 11; a nested lower signing call adds and removes a
separate transient reference. Deletion remains blocked until both flight and
signer references are gone, and reference saturation refuses pin or sign
without mutation. Borrowed chain pointers never become public credential API
output.
Contention does not mutate shared TLS scratch; status-bearing operations return
their documented busy status and void/backpressure operations remain inert.
Internal handshake parsers and builders are covered by the owned blocking
connection path and are not independent concurrent entry points.

State that must survive an application receive call is not shared scratch.
Each 1,112-byte `/TLS-CTX` stores the exact attached TCB generation at +968,
its own nonzero incarnation at +976, its reciprocal socket owner at +984, and
the slot/close lifecycle at +992; a TLS 1.2 client handshake keeps the two
hello randoms at +1000 and +1032 and the extended master secret at +1064. `TLS-CLOSE-FREE` marks a released slot while
preserving its last generation; one successful claim increments that value and
creates exactly one live incarnation. The context indexes a 230,688-byte
`/TLS-RX-WORKSPACE`: a
16,896-byte partial-record lane plus an aligned retained-data lane bounded for
a 73,732-byte post-handshake message, a protocol-derived 131,146-byte
ClientHello lane, an 8,192-byte one-way phase union that begins as the complete
uint16 extension bitmap and later holds a TCP-MSS pending record plus 136-byte
emitter and 64-byte ingress metadata, and a 512-byte immutable server-message
ledger with 200 bytes of exact flight metadata. Client-flight fragments reuse
the per-context record and retained lanes. Incomplete encrypted records,
authenticated plaintext remainder, and fragmented post-handshake messages are
therefore isolated by context.  The high-level application receive and
owner-held blocking-handshake paths use the transient global plaintext buffer
only while lock 10 is held and scrub its complete contents before releasing
ownership.  Raw `TLS-DECRYPT-RECORD` instead writes to its caller-selected
output and does not scrub that output. With a 5,952-byte TCB and two 344-byte
socket descriptors, the logical network-table cost is 238,440 bytes per
connection. The four XMEM table allocations are normalized independently, so
one, two, and three connections reserve 238,448, 476,880, and 715,328 bytes;
capacity uses the exact aggregate.

The context generation protects the socket-published path. A TLS descriptor
stores `(context, context-generation)` while the context stores that descriptor
as `SOCKET-OWNER`; the context separately stores `(TCB, TCB-generation)` while
the TCB stores the context as owner. Publication and teardown update each
reciprocal pair under TLS-then-network lock order, and socket operations resolve
both pairs before entering TLS or TCP. Raw context operations are deliberately
disjoint and reject socket-owned contexts. A bare raw context pointer is still
a lifetime-scoped interface rather than an opaque generational handle; the
public descriptor pointer is likewise a caller-held lifetime token.

Ordinary `TLS-CONNECT`, `TLS-CONNECT-NAMED`, and the HTTP compatibility wrapper
use the interoperable public profile. It offers TLS 1.3 with
`TLS_AES_128_GCM_SHA256`, then TLS 1.2 with two of the suites RFC 9325
recommends, ECDHE_RSA and ECDHE_ECDSA with AES_128_GCM_SHA256, as
`supported_versions` 0x0304 then 0x0303, with the groups x25519 and then
secp256r1, whose key exchange is TLS 1.2's only; TLS 1.3's key share is
x25519's. Its `signature_algorithms` extension is
`0x0403, 0x0503, 0x0804, 0x0805, 0x0806` and then the PKCS #1 schemes
`0x0401, 0x0501, 0x0601` that a TLS 1.2 ServerKeyExchange may use, which TLS
1.3's CertificateVerify still refuses; `signature_algorithms_cert` is
`0x0403, 0x0503, 0x0401, 0x0501, 0x0601`. For TLS 1.2 it also sends
`ec_point_formats` naming uncompressed points only, `extended_master_secret`,
and an empty `renegotiation_info`. Without SNI and ALPN the standard extension
block is 114 bytes.

`TLS-CONNECT-HYBRID` and `TLS-CONNECT-HYBRID-NAMED` explicitly select MegaPad's
private X25519 plus ML-KEM-512 profile. The temporary hybrid HTTP wrapper uses
the same path. That profile uses IANA private-use
NamedGroup `0xFE00` and private cipher suite `0xFF01`, has a 915-byte extension
block, and is not advertised to public servers. The private key-share shape
must not be placed under a registered group code point belonging to another
construction.

Connection waits are target-state aware. A completed SYN handshake returns
immediately instead of running a fixed number of additional idle polls, and a
record fill returns as soon as the requested bytes are buffered. The generic
poll pump remains available for callers that intentionally want fixed polling.
`TLS-CONNECT-LAST-ERROR` preserves a bounded phase code across failed-context
cleanup so transports can distinguish configuration, TCP, ServerHello,
protected-handshake, Finished, and authentication failures.

The current TCP control block owns one retransmission buffer, so only one
unacknowledged data segment may be in flight. `TCP-SEND-READY?` exposes that
constraint and `TCP-SEND` returns zero without modifying the buffer while
`SND-NXT` differs from `SND-UNA`. TLS checks readiness before encrypting, so a
retry neither overwrites pending ciphertext nor advances the record sequence.
This is deliberate backpressure for the present bounded stack, not a claim of
multi-segment TCP throughput.

`TLS-SEND-ALERT-TRY` reports `TLS-E-WOULD-BLOCK` when exact transport
admission accepts nothing and `TLS-E-TRANSPORT` when the owned TCB has reached
terminal failure. `TLS-IO-STATUS` makes that terminal observation sticky,
revokes the traffic epoch, and explicitly reclaims the failed TCB. A later
terminal TCP disposition is stream-ordered behind plaintext that has already
authenticated into the context: status, readiness, and send probes defer the
destructive observation while `APP-LEN` is nonzero, receive drains the retained
bytes first, and the first observation after the remainder reaches zero
publishes `TLS-E-TRANSPORT` and performs exact reclamation.

The retained-data boundary is now reliable within this deliberately bounded
profile. Admission is at most `min(SND-WND, CWND, MSS)`, and
`TCP-SEND-EXACT` gives protected records an all-or-none result. Zero admission
does not advance sequence or overwrite retained state. ACKs advance only on a
strict wrap-safe in-flight increase; stale/future ACKs cannot release data,
partial ACKs trim the retained prefix, and fast/RTO replay emits the suffix
from `SND-UNA`. Empty `TCP-POLL` calls advance bounded exponential RTO,
neighbor discovery, and durable ACK intent. Only a replay admitted to the NIC
consumes TCP retry state; exact terminal failures remain owner-visible until
the TLS/socket owner observes and reclaims them. Lock 12 serializes shared
Ethernet/IP/TCP construction and the asynchronous NIC descriptor lifetime.

The active, passive, and graceful-close control boundary is now bounded.
Active open retains and replays its SYN at the original ISS. `SYN-SENT` accepts
only an exact payload-free SYN+ACK acknowledging `ISS+1`; it ignores a bare SYN
rather than treating it as simultaneous open. Establishment durably schedules
the final ACK, and an exact duplicate SYN+ACK caused by a lost final ACK is
re-ACKed without perturbing established state. A listener
reserves capacity across half-open and queued children before allocation,
admits only a bare SYN, records the exact listener generation, and publishes a
child only after the expected sequence and ACK cover its SYN. SYN+ACK replay
has bounded exponential retry and releases the reservation on expiry. Queue
entries carry child generations, and accept transfers ownership only after the
listener, parent token, child state, and both generations validate.

Control retry counts advance only when a SYN, SYN+ACK, or FIN replay reaches
the NIC. An independent bounded local-admission stall timestamp covers
unresolved neighbors and persistent NIC backpressure, preventing a control
state from living forever merely because no retry reached the wire.

Graceful TLS close admits one exact protected `close_notify` into retained TCP
state. Owner close refuses FIN while that record remains unacknowledged, so a
retry can emit FIN only after the close-notify ACK. FIN-WAIT-1, CLOSING, and
LAST-ACK replay the retained FIN with bounded exponential retry; FIN-WAIT-2
has a separate 60-second terminal timeout. TIME-WAIT re-ACKs an exact duplicate
FIN and restarts its 2MSL quarantine. Exact generation/owner checks guard TLS
and socket close/abort throughout. Secure server socket completion does not
require a general sliding window.

`TLS-CLOSE-TRY` and `TLS-CLOSE` are checked `(ctx -- ior)` operations and
retain authority on retryable failure. `TLS-CLOSE-FINAL` uses a bounded
graceful-progress budget followed by exact abort fallback; zero means the TLS
context has been disposed, while nonzero retains its context token for retry.
Abort fallback may already have reclaimed the transport before a contended
credential unpin returns busy; the exact pin metadata remains with the claimed
context.
`TLS-ABORT` performs immediate raw-context teardown without `close_notify` and
reports whether reclamation was local, emitted a cached-route RST, found no
live transport, or was busy. Socket-owned contexts are instead torn down by
`SOCK-ABORT (sd -- status ior)`, which validates both reciprocal generations
before releasing the descriptor. Socket `CLOSE-TRY` and `CLOSE` are both
checked `(sd -- ior)` operations: zero means the descriptor was released,
while nonzero preserves retry authority.

Application receive preserves decrypted record data across caller-sized reads.
It accumulates an incomplete encrypted record in the context's record lane.
If authenticated plaintext exceeds the destination slice, the remainder and
its offset are retained in that context's retained-data lane and drained before
decrypting another record.  On this high-level receive path the module-global
plaintext buffer is only transient staging under the TLS owner and its complete
contents are scrubbed before release.  A small HTTP receive buffer therefore
cannot silently truncate large response bodies
or expose its remainder to another connection.

`MS@` and `EPOCH@` reconstruct all eight RTC bytes. Certificate and token
deadlines therefore use the full-width clock rather than a truncated timer.

Generic and protected incoming records require legacy record version `0x0303`;
the initial attached ClientHello boundary separately accepts the interoperable
`0x0301` or `0x0303` TLSPlaintext versions. Plaintext and protected records are
bounded separately. A compatibility
ChangeCipherSpec is ignored only when it has the exact one-byte `0x01` form
permitted during the handshake. Incoming alerts clear peer authorization and
distinguish clean `close_notify` from fatal or malformed records. A clean peer
close retains only the write epoch needed for the answering `close_notify`;
successful emission then wipes that epoch. Fatal, malformed, and truncated
receive paths erase record secrets immediately. Application
send and receive both require an established, authenticated context.
Application-key derivation likewise returns `TLS-E-STATE` unless certificate
authentication, the server-Finished state, and the exact configured ALPN bytes
are all satisfied. Zero means the application schedule and exporter secret were
staged, not that the connection was published; `TLS-HANDSHAKE-PUBLISH` is the
separate establishment boundary after complete local-Finished acceptance.

Session resumption is not implemented. Authenticated post-handshake
`NewSessionTicket` messages to a client are reassembled in the bounded
retained-data lane owned by their connection, validated through every nested
nonce, ticket, and extension length, and then discarded; lifetime is capped at
seven days, every extension type must be unique, and `early_data` requires its
exact four-byte payload. Only servers send tickets (RFC 8446 4.6.1), so a
server context ends the connection on one. Either side of a TLS 1.3 connection accepts its peer's KeyUpdate
(RFC 8446 4.6.3): the one-byte body must be update_not_requested or
update_requested, and the message must end its record, since the peer seals
its next record under the next keys. The connection keeps both application
traffic secrets from the handshake until it ends; a peer's clean
`close_notify`, every fatal path and context release erase them. A KeyUpdate
moves the read direction to the next generation, derived with
`"traffic upd"`, installs its key and IV, restarts the read sequence at 0 and
overwrites the old secret. When the peer asks for an update, the next
`TLS-SEND-DATA` first sends this side's own KeyUpdate, with
update_not_requested, under the current write keys, moves the write direction
the same way and answers 0; the data follows once TCP has taken the KeyUpdate.
Several requests that arrive while this side sends nothing get one answer.
KDOS never starts an update of its own. `TLS-RECV-DATA` reads on past tickets
and KeyUpdates within one call. CertificateRequest, other post-handshake
messages, any post-handshake message on a TLS 1.2 connection, malformed
tickets and KeyUpdates, and non-handshake records interleaved with a fragment
fail closed with `TLS-E-POST-HANDSHAKE`.

## Deployment Reality

The verifier checks public certificate chains against whatever anchors the
caller provisions: RSA of 2048 to 8192 bits with SHA-256, -384 or -512, and
ECDSA P-256 and P-384, with name constraints and distrust dates. Ed25519,
P-521 and RSA-PSS certificate signatures are not supported, so a chain that
needs them has no path and fails closed. Revocation is not checked.

A narrowly scoped anchor remains available for a private root, and binds its
hosts so that no public chain can stand in for it.

No remote API token or equivalent application secret should be provisioned
until the intended endpoint's current chain verifies against the installed
bundle and a credential-free live handshake succeeds on the machine. That
client-side application secret is unrelated to a local TLS server credential.

## Verified Tests

Native guest tests cover:

- canonical DER signature integers and a real certificate signature;
- valid, corrupt, and out-of-range ECDSA inputs;
- RFC 6979 P-256/SHA-256 `sample` and `test` candidates, signatures, and exact
  72-byte/71-byte DER encodings, plus fifth-candidate state continuation;
- fixed four-complete-trial source structure with unbounded batch
  continuation, every first-valid selection position, `bits2octets` and order
  boundaries, equal fresh-snapshot private-core cycles, and minimal DER trim
  and sign-padding edges;
- signer invalid-key, exact-capacity, alias, busy, recursive-owner, and caught
  exception atomicity, including complete private/HMAC workspace and touched
  Field-state cleanup;
- differential Montgomery products at one to sixteen digits, modular
  addition, subtraction and exponentiation, the raw multiply-accumulate's
  carry into the high half, RSA public operations at 2048, 3072 and 4096
  bits, malformed keys, and representative-range rejection;
- exact PKCS#1 v1.5 (SHA-256, SHA-384, SHA-512) and PSS padding failure
  axes, signatures from an independent implementation at three RSA widths,
  P-384 signatures with off-curve, out-of-range and malformed inputs, and
  fixed real RSA certificate and CertificateVerify signatures;
- RSA-only and mixed RSA/ECDSA paths, unsupported RSA-4096 anchors, and a
  directly pinned RSA-2048 intermediate carrying a 512-byte parent signature;
- RSA contention and off-core rejection;
- deterministic root/intermediate/leaf fixtures with CA, KU, EKU, SAN,
  SKI/AKI, pathLen, and validity constraints;
- hostname, wildcard, clock, signature, scope, empty-store, and truncation
  failures;
- reordered and extraneous presented certificates;
- exact TLS Certificate framing and bounded entry extensions;
- full-width server ClientHello admission, complete-chain signature-policy
  classification, exact ServerHello/EncryptedExtensions construction, direct
  X25519, and `ClientHello || ServerHello` transcript vectors;
- attached initial ClientHello ingress over real Ethernet/IP/TCP segmentation,
  including `0x0301`/`0x0303` TLSPlaintext fragmentation, explicit record
  progress, exact following-record retention, fatal-alert latching, EOF
  reclamation, raw-parser exclusion, and stale-TCB reuse isolation;
- streamed one- and multi-certificate server transcript framing with no copied
  Certificate message or certificate-count cap;
- exact server CertificateVerify, Finished, final transcript, master,
  application, and exporter derivation, including busy/cancel retry and
  terminal signer/THROW rollback;
- exact socket-independent ServerHello and protected-flight record lengths and
  SHA-256 oracles, byte-identical zero-result retry, commit-only sequence and
  cursor advance, and final S-AP-write/C-HS-read cutover;
- a socket-independent composition through publication using independent
  SHA-256/HMAC/HKDF calculations, a fixed externally generated AES-GCM client
  Finished, and independently checked traffic-key, transcript, ALPN, and
  exporter values;
- one-record bounded ingress with fragmented record and Finished reassembly,
  exact CCS handling, no-offer tag failure, wrong Finished, premature
  application data, record overflow, protected peer alert, and sticky terminal
  disposition;
- rejected-0-RTT accounting in complete wire bytes, no sequence advance on
  discard, exact budget exhaustion, and permanent closure after the first
  authenticated handshake fragment;
- owner-recursion and crypto-fault containment, conservative mutable-arena
  alias refusal, pointer/scratch cleanup, and credential-unpin retry through
  abort;
- MSS fragmentation of a multi-certificate chain with decrypted plaintext
  reconstruction, including retry of the first full Certificate record;
- short-send, callback-THROW, staging-THROW, callback-owner-leak, durable-result
  contention, stale-finalizer, pending-lifetime mutation, cancellation, secret
  wipe, credential-reference, and driver-owner adversarial cases;
- stale-key clearing on every failed Certificate message;
- a real CertificateVerify signature from the fixture leaf key;
- rejection of early Finished and unauthenticated application-key derivation;
- generic non-HTTP ALPN encoding, exact selection, bounds, duplicate and
  malformed refusal, output atomicity, and per-context result state;
- RFC 8448 exporter-master derivation plus the RFC 9266 channel-binding tuple,
  context binding, state/bounds/alias refusal, atomic output, and scratch wipe;
- application-secret staging before explicit establishment publication, with
  superseded handshake/application schedule material wiped afterward;
- recursive TLS ownership, different-task contention, outermost release, and
  record/application regressions under the owner;
- local fatal-alert revocation under transport backpressure, including
  exporter wipe and atomic post-fatal refusal;
- standard-only and explicit private-hybrid ClientHello wire layouts;
- immediate established/readable TCP waits and record-fill completion;
- TCP/TLS send backpressure without retransmission-buffer or sequence loss;
- strict stale/future/duplicate/partial-wrap ACK handling, retained-suffix
  fast/RTO replay from `SND-UNA`, peer/CWND and exact-send admission, terminal
  owner observation, and cooperative neighbor/durable-ACK recovery;
- exact active-open SYN replay/SYN+ACK admission and lost-final-ACK recovery,
  bounded active/passive/FIN local-admission stalls, retained FIN replay,
  FIN-WAIT-2 expiry, and TIME-WAIT duplicate-FIN re-ACK/quarantine restart;
- multi-read delivery of application records larger than the caller buffer;
- alternating connections with isolated partial records, retained plaintext,
  and fragmented post-handshake messages, including exact per-context wipe;
- fail-closed refusal of generic TLS-marked `LISTEN` and `SOCK-ACCEPT`, plus
  atomic `TLS-LISTEN` policy copy, credential pin, exact listener-authority
  return, rollback, close/unpin, and direct queued-child secure claim;
- exact attached server-socket publication, including generationless raw
  refusal, TLS/credential/NET contention, dynamic descriptor exhaustion,
  close-wait publication, reciprocal resolution, descriptor-owned teardown,
  stale context refusal, and reused-child isolation;
- full-width `MS@` and `EPOCH@` reconstruction across byte boundaries;
- handshake reassembly across arbitrary protected-record boundaries;
- legacy record version, size-class, and compatibility CCS validation;
- clean, fatal, and malformed incoming alert handling;
- the surrounding record, handshake, and application-data regressions.

Historical affected sequential source-mode qualification at the lower
secure-server closure passed 39/39 TLS
application-data, 25/25 socket/readiness, 28/28 tools, and 43/43 complete
server-handshake tests. The preceding unchanged lower baseline passed 279/279
network-stack and 65/65 adjacent hardening/source-selection tests. The
corrected four-core credential and server-flight cancellation capstones passed
together, 2/2 in 665.79 seconds, after proving complete KDOS and networking
source loads and execution of a terminal body marker. At that boundary the
450,000,000-step allowance applied only to networking snapshot construction;
each capstone retained its independent 400,000,000-step execution ceiling. The
current combined fixture uses 485,000,000 steps for four-core networking source
construction, also as test infrastructure rather than a product limit. A
dedicated
post-server-phase regression also proves that later `VARIABLE`, `CREATE`, and
`ALLOT` definitions remain reachable, so the capstone's comparison storage can
be prepared before the concurrency transition without hiding dictionary
damage. The integrated BIOS now additionally enforces that invariant directly:
the complete growth span is validated before any dictionary write.

These tests prove deterministic construction plus bounded socket-independent
server-flight emission, rejected-0RTT handling, client-Finished
authentication/C-AP cutover, explicit publication, ALPN, exporter agreement,
and failure atomicity. Focused secure-accept evidence additionally proves
empty-queue retry, pre-consumption rejection, stale-child reclamation, exact
reciprocal context/TCB publication, continued ClientHello parsing, and abort
cleanup without disturbing the listener. Focused attached-emitter evidence now
also proves exact ServerHello TCP bytes, retained zero-window retry, generic
callback exclusion, exact child reclamation on dead transport, reused-TCB
isolation, and exception-fallback authority retention. The subsequent 5/5
focused attached-initial-ingress tests prove real Ethernet/IP/TCP and
multi-record reassembly, explicit nonfinal-record progress, exact no-overread,
fatal input latching, terminal EOF cleanup, and stale-incarnation isolation.
An additional exact-child test ACKs ServerHello and every protected record in
order, verifies all five expected payload hashes and lengths, reaches
client-Finished-pending, and drains the final retained TCP segment. Attached
protected-ingress tests then admit an independently derived Finished across
real TCP segmentation, reject raw/stale authority, preserve the following
record, reach the exact socket-publication boundary, and generation-exactly
reclaim a partial record on EOF without disturbing the listener. Attached terminal-disposition
tests cover byte-identical fatal retry, exact fatal/close wire oracles,
close-notify ACK before FIN, peer-alert no-response, and reused-child isolation.
The publication matrix proves reciprocal socket authority and teardown, exact
failure atomicity under lock/capacity pressure, retained-seal raw-publication
refusal after abort/unpin contention, and stale-child cleanup without touching
the replacement. The secure-listener regression proves stale-policy rollback,
copied ALPN, exact listener authority, credential lifetime, and close cleanup.
The Akashic-owned public secure-accept path and independent socket
interoperability are now qualified. The persistent listener owner proves
retryable claim, fragmented ClientHello ingress, exact phase preparation,
ACK-paced transport, protected client ingress through Finished, terminal
disposition/close, authenticated socket adoption into the shared NIO port,
deadline and cancellation precedence, retained success, and cooperative exact
cleanup. The OpenSSL peers additionally prove full public-path TCP/TLS
acceptance, certificate and hostname verification, ALPN, HCONN application I/O,
peer-first authenticated close, FIN, listener reuse, and recovery after
representative failures. The disposition-affected selector passed 19/19
sequentially under the ordinary checked source-mode limits; the final
publication-focused and adjoining affected selector passed 15/15 under
ordinary checked limits.

Before retirement, the temporary KDOS coordinator's historical closure
selectors passed 6/6 public journeys in 39.58 seconds, alongside 2/2 lower
socket-publication cases in 30.73 seconds and 1/1 source-dispatch case in 0.46
seconds. Those results remain evidence for the lower phase behavior that
Akashic now composes; the coordinator tests and public API were removed after
replacement-path closure.
The uint24-maximum Certificate capstone is separate maturity evidence and must
not delay this vertical closure.

Signer and credential fixtures use only standardized or synthetic test
scalars, including the RFC 6979 Appendix A P-256 key and a synthetic `d=3`
credential. None enters a product trust bundle or production credential slot.

## Completed Transport Closure and Deferred Maturity

### Secure server transport

- KDOS owns configured listener publication, the fused exact-child claim,
  every generation-qualified handshake/transport phase, authenticated socket
  publication, and exact close or abort. Generic `LISTEN` remains fail-closed
  for TLS descriptors, and `SOCK-ACCEPT` refuses secure listeners.
- Akashic owns the persistent listener/request lifecycle through XIO and adopts
  successful publication into the shared established TLS NIO port. Independent
  OpenSSL TLS 1.3 clients qualify HCONN application bytes, listener reuse,
  failure recovery, and close-notify/FIN completion. Exporter equality remains
  qualified by the separate independent HKDF/AES-GCM oracle because Python
  3.13 `SSLObject` does not expose an exporter API.

### Post-closure trust lifecycle

- Define a signed native trust-bundle update format and immutable bootstrap
  verification key or reviewed physical provisioning ceremony.
- Persist accepted trust-bundle generation state if rollback resistance is
  required. In-memory credential-handle generations are stale-authority
  protection, not durable rollback state.
- Keep the root set's refresh process: Akashic pins the NSS release its
  bundle comes from, and a regenerated bundle is a reviewed change.
- Decide whether revocation is supported through stapled OCSP, short-lived
  scoped anchors, or another bounded policy.

### Post-closure protocol maturity

- Either keep the reusable raw-context interface internal or replace its bare
  pointer lifetime with an opaque generational handle. Socket-owned TLS
  contexts already use reciprocal generations; raw pointers do not.
- Run credential-free live interoperability against every intended endpoint
  after provisioning a reviewed scoped trust bundle.
- Keep the public and private ClientHello profiles separate; do not assign
  experimental wire formats to registered NamedGroup values.

### Deferred maturity evidence

- Implement and run a reproducible uint24-maximum Certificate capstone through
  the existing streamed emitter, with an independent oracle for exact framing,
  record boundaries, retry, transcript, and application-secret agreement.

### Algorithm coverage

- Add Ed25519 only with native vectors and bounded key sizes. If RSA-PSS is
  later accepted as an X.509 certificate-signature AlgorithmIdentifier, give
  its parameters the same exact, bounded treatment as CertificateVerify.
- Advertise only signature algorithms whose complete certificate,
  CertificateVerify and ServerKeyExchange paths are implemented. The standard
  ClientHello advertises `0x0403,0x0503,0x0804,0x0805,0x0806,0x0401,0x0501,0x0601`
  in `signature_algorithms`, the PKCS #1 schemes for TLS 1.2's
  ServerKeyExchange only, and `0x0403,0x0503,0x0401,0x0501,0x0601` in
  `signature_algorithms_cert`.

### Concurrency

ALPN result, endpoint role, negotiated suite/hash, traffic keys, exporter
master, authorization state, connection errors, application partial records,
retained plaintext, and post-handshake fragments are per-context. Handshake
transcript, certificate descriptors, cryptographic and transient plaintext
scratch, the blocking client-handshake record buffer, and hybrid key-exchange
buffers remain global. Public mutating and cryptographic TLS operations
therefore acquire machine-wide lock 10 under an exact `(COREID,TASK-ID)` owner
for the complete operation. A second connection receives nonblocking
contention and cannot execute concurrently while that shared scratch is in
use, but alternating application receive calls retain independent state.
Credential provisioning, deletion, and signing also use lock 10. They take
lock 11 only for a short registry transition and release it before calling
lower crypto, preserving the order 10, 11 (released), then KDOS HMAC/HKDF lock
9 and checked BIOS crypto lock 8. `TLS-CREDENTIAL-SIGN-CANCEL` is the narrow
exception: it takes only lock 11 so cancellation metadata can be published
while a signer owns lock 10; it performs no cryptography while holding 11.

RSA's core-0 busy gate remains an additional protection for RSA scratch. The
BIOS SHA-256 transaction uses a complete private context per core, validates
all caller spans, and wipes on every terminal path; it is isolated from
SHA-256 work on other cores. It is not per task, so a cooperative task must
not yield with an open `SHA256-INIT` transaction and permit another task on the
same core to reinitialize it. The TLS owner prevents that situation on the
networking paths covered above. True parallel TLS progress still requires
moving the remaining module-global state into connection-owned workspaces.

TLS lock 10 may nest the nonblocking network TX lock 12. Lock 12 never
acquires TLS, credential, or crypto locks; the crypto hierarchy remains
10 → optional 11 (released) → 9 → 8. Lock 12 protects shared packet staging
and NIC descriptor ownership, not independently parallel receive/TLS progress.

## Acceptance Before Remote API Secrets

1. All native TLS/X.509/ECDSA/RSA tests pass with no unresolved KDOS words.
2. The installed trust bundle is reviewed: the pinned root set, or a scoped
   anchor for a private endpoint.
3. The RTC is valid and survives the intended boot/power model.
4. A credential-free live handshake authenticates the expected chain.
5. HTTP response bytes can be streamed without overflowing TLS or transcript
   buffers.
6. Only then may a provider retrieve an in-memory API token or similar
   application secret and construct an Authorization header. This gate does
   not describe the local TLS server-credential pool.
