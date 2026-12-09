# TLS in the server (step 7 of D12)

Status: T1-T10 decided as recommended after Fable's review (the user,
2026-11-27).

D3 (docs/http2-core-design.md) chose our own binding over AWS-LC; the
spike (docs/tls-spike-design.md, ca9a4ef) showed it works, with the
handshake's steps as `safe` calls. Step 7 puts it in the server:
"HTTP/1.1 over TLS first, benchmarked against warp-tls, so that TLS's
own cost is measured on the protocol already known; then HTTP/2 through
ALPN, and benchmarks over TLS." This note is how.

## What is there to build on

- Both drivers reach the network only through a `Transport` record
  (hyperdrive-server, `Hyperdrive.Server.Transport`): `recv`,
  `tryRecv`, `tryRecvLarge`, `onReadable`, `sendMany`, `trySend`,
  `onWritable`, `shutdownWrite`, `abort`, `close`.
- Each connection's transport is used from one thread: HTTP/1.1's
  driver runs the connection on its own thread, HTTP/2's owner thread
  does all its I/O (D4, V1). A TLS session, which is not safe to share
  between threads, fits as it is. (`abort` is called from the timer's
  thread, to unblock a write; over TLS it only shuts the socket down.)
- `serveConnection` chooses the protocol from the first octets (h2c's
  preface, D2); `Context` already has `contextSecure`, which sets the
  request's scheme to `https`.
- The shim (`hyperdrive-tls`): handshakes through buffers, ALPN, SNI,
  a server and a client side.
- warp-tls 3.4.14 is in nixpkgs, on Kazu Yamamoto's `tls`; wrk and
  h2load speak TLS; h2spec has `--tls`.

## Decisions

The first draft was reviewed by Fable (2026-11-27); T1, T2, T3, T4, T5,
T6, T7, T8 and T10 below take in its findings, checked against the
code and AWS-LC's headers.

**T1. TLS as a `Transport` over the socket's.** A function in
hyperdrive-server, `tlsTransport`, that runs the handshake over a
socket's transport and gives a `Transport` carrying plaintext, and what
was agreed (ALPN, version, group). The drivers' loops do not change;
`serveConnection` gains a path where the protocol is given by ALPN
(T2) instead of read from the first octets.

- Receiving: `SSL_read` first; only when it wants more, one receive
  from the socket, fed to the session, and `SSL_read` again. So
  `tryRecv` gives `Nothing` only when the session holds no plaintext
  and at most part of a record, and waiting for the socket's
  readiness is then right; `onReadable` is the socket's. (Not
  `SSL_has_pending`, which is also true of a partial record, and would
  make HTTP/2's loop spin.) One `SSL_read` gives at most a record (16
  KiB), so `tryRecvLarge` reads records into a fresh buffer sized from
  what is waiting; the whole allocation is still what is kept (C3), but
  the plaintext is copied once from the library, which the doc string
  will say.
- Anything a read or a handshake step leaves to send (an alert, the
  reply to a client's KeyUpdate) joins the ciphertext waiting to be
  sent, on the same path as writes.
- Sending: plaintext is encrypted and its ciphertext written. For
  `trySend`, which must never block (V1), the number reported is only
  the plaintext whose ciphertext the socket has taken. Ciphertext not
  taken is kept, with how much plaintext it covers; the driver offers
  the same octets again (it drops only what was reported), and the
  transport skips the part already encrypted. So HTTP/2's core counts
  as sent only what left the socket (C5's pacing holds), and the
  driver's writability wait and write timeout stay armed while
  anything waits. The plaintext encrypted in one call is bounded (64
  KiB).
- A clean `close_notify` from the client is the end of input; a TLS
  error is an error (its alert sent, then the close).
- `abort`, from the timer's thread, only shuts the socket down; the
  session is only touched from the connection's I/O thread.
- Every shim call returns its error as a value: the library's error
  queue is per OS thread, and a Haskell thread making `safe` calls may
  move between OS threads.

Recommended. (Not chosen: TLS inside each driver.)

**T2. The protocol from ALPN.** On a TLS listener, `h2` gives HTTP/2
(its preface still checked by the core), `http/1.1` or no ALPN gives
HTTP/1.1, and nothing else: no h2c on TLS (D2; RFC 9113 Section 3.3:
"HTTP/2 connections over TLS MUST use protocol negotiation in TLS
[TLS-ALPN]", and Section 3.2: "The "h2c" protocol identifier MUST NOT
be sent by a client or selected by a server"). `h2` is offered only if
`settingsHTTP2` is on (the shim's ALPN list from the configuration); a
client offering only `h2` to a server without it gets
`no_application_protocol`. RFC 9113 Section 9.2 is met by
construction: compression is not available in AWS-LC, a server rejects
every renegotiation, SNI is read, no client certificates (so no
post-handshake authentication), and TLS 1.2's ciphers are only ECDHE
with AEAD for the whole listener, so `h2` over a prohibited suite
cannot happen. The consequence, chosen deliberately (the user,
2026-11-27): a TLS 1.2 client with none of those ciphers cannot
connect, even for HTTP/1.1, though Section 9.2.2 would allow HTTP/1.1
over a prohibited suite; current clients all have them. Our order of
preference applies (`SSL_OP_CIPHER_SERVER_PREFERENCE`). Recommended.

**T3. Settings.** `settingsTLS :: Maybe TLSSettings`: the certificate
chain and the key, as files or as PEM octets; the key-exchange groups
(default X25519MLKEM768, X25519, P-256: the spike found AWS-LC puts the
hybrid first); the lowest version (TLS 1.2); the cap on handshakes in
progress (T4). Checked at startup: the key must match the leaf
certificate's public key (compared by us), an encrypted key is refused
(else the library would ask for a passphrase), and the signing
algorithms offered come from the key's type (P-256, P-384, RSA, Ed25519),
not a fixed list. One listener per `Settings`, as now (a server on 80
and 443 runs two; the connection limit is each listener's). One
certificate per listener in the first version. Shaped so that QUIC's
listener reuses it (TLS 1.3 only there). `Settings` gains a field;
`Context` gains nothing yet. Recommended; a public API change, so the
user's call.

**T4. A handshake timeout.** `Timeouts` gains `timeoutHandshake`: a
total deadline from the connection's accept to the handshake's end, not
an idle timer, so that a client trickling octets cannot hold a
handshake open; 10 s by default. On expiry the connection is closed,
without an alert. A connection in its handshake counts toward the
connection limit from its accept (the handshake costs the server 85 to
470 µs of CPU, the spike). Recommended; a public field, so the user's
call. What other servers do (surveyed 2026-11-27 from their source and
documentation; below) supports each part.

| server | default | measures | name |
|---|---|---|---|
| h2o | 10 s | total, from accept (PROXY protocol included) | `handshake-timeout` |
| Kestrel | 10 s | total | `HandshakeTimeout` |
| Netty | 10 s | total, from the handshake's start | `setHandshakeTimeoutMillis` |
| axum-server (rustls) | 10 s | total | `handshake_timeout` |
| warp-tls 3.4.19 | 30 s | total, applied to the first read and again to the handshake (up to about 60 s) | `settingsTimeout` |
| nginx (http) | 60 s, shared | total, from accept (one timer) | `client_header_timeout` |
| nginx (stream) | 60 s | total | `ssl_handshake_timeout` |
| Pingora | 60 s | total | `handshake_timeout` (main; hard-coded in 0.9.1) |
| Caddy | 1 min | total (Go's rule, below) | `read_header_timeout` |
| HAProxy | `timeout client`, itself unset by default (infinite, with a warning) | total, from accept | `timeout client-hs` |
| Go net/http | none | total: the least of ReadHeaderTimeout, ReadTimeout, WriteTimeout set | shared |
| Envoy | none | total | `transport_socket_connect_timeout` (scaled down under overload) |
| tokio-rustls, hyper-rustls | none | the caller's ("wrap this in a timeout") | |
| Apache httpd | stage off; core `TimeOut 60` | idle (or a rate, with `MinRate`) | `RequestReadTimeout handshake=` |
| Node.js | 120 s | idle, despite its name (`socket.setTimeout`) | `handshakeTimeout` |
| Jetty 12 | idle timeout 30 s | idle | `idleTimeout` |
| lighttpd | 60 s | idle | `server.max-read-idle` |

Most use a total deadline; the idle timers (Node.js, Jetty, lighttpd,
Apache's core) let a slow client keep a handshake alive. Dedicated
handshake timeouts are 10 s (four of them) or 60 s. None of those read
sends an alert on expiry; where visible, a handshaking connection counts
toward the connection limit. Envoy's timer shortened under load is not proposed.

As built, the deadline was counted from the server's coarse clock when
the handshake began, not from the accept, so it could be early by as
much as the ticker thread was late, and T4's test was flaky (coverage
audit, item 14). Since 2026-12-08 the accept loop reads the monotonic
clock as it accepts, `serveConnectionTLS` takes that reading, and the
deadline is `deadlineFrom` it: total from accept, as decided, and never
early. The test bounds it at 0.3 to 0.55 s for 0.3 s.

With the handshake's steps `safe` (T5), a burst of ClientHellos becomes
as many OS threads doing CPU-bound work in C (an RSA-2048 signature
about 0.36 ms), competing with the capabilities. So, as Pingora's
`max_pending_handshakes`: a cap on handshakes in progress, a semaphore
taken before the first step and given back at the handshake's end, its
failure or its timeout; a few per capability by default (a setting). A
connection waiting for it is still within its handshake timeout.
(Fable's review.) Whether concurrent signing with one shared key is
safe in AWS-LC is to be checked in step 1.

**T5. Calls and threads.** All of a session's calls from its
connection's I/O thread (T1); the handshake's steps `safe`, record work
`unsafe` (2 to 3 µs a record, the spike). With the steps `safe`, the
asynchronous private-key method buys nothing (it existed to keep the
signature out of `unsafe` calls), so it is dropped: the library signs
with the key itself, inside the step (the user, 2026-11-27, on Fable's
review). That also removes the BoringSSL-only `SSL_PRIVATE_KEY_METHOD`,
which T9's OpenSSL would not have. An RSA signature (about 0.36 ms)
then blocks only its connection's thread. Recommended.

**T6. Closing.** A graceful close sends TLS's `close_notify` (the first
stage of `SSL_shutdown`, which AWS-LC's header says most callers should
stop at), drained and written under the write timeout as the drivers'
staged close is now, then shuts the socket's writing down; lingering
reads until the client's `close_notify` or the socket's end. An abort
only closes. A client's missing `close_notify` is not an error: HTTP's
own framing says where messages end. Recommended.

**T7. Not in the first version, and AWS-LC's defaults pinned.**
Resumption is off: no TLS 1.3 tickets (`SSL_OP_NO_TICKET`; AWS-LC
issues them by default, as the spike saw) and no TLS 1.2 session cache
(`SSL_SESS_CACHE_OFF`). It can come back cheaply later: AWS-LC rotates
its default ticket key every two days
(`SSL_DEFAULT_TICKET_KEY_ROTATION_INTERVAL`), enough for one process.
0-RTT stays off (AWS-LC's default without opting in). Our cipher and
group order applies (T2). The record size stays AWS-LC's (16 KiB); ECH
(experimental in AWS-LC) is not used. Also not yet: client
certificates, OCSP stapling, reloading certificates, several
certificates by SNI, kTLS. Recommended.

**T8. Benchmarks.** The bench application served over TLS by both
servers, hyperdrive and warp-tls, with the same certificates (ECDSA
P-256 and RSA-2048) and neither resuming sessions: wrk over HTTPS
(HTTP/1.1, keep-alive), h2load over TLS (h2 by ALPN; m1, m10, m64,
large, upload as `scripts/compare-h2`), and a handshake rate (a new
connection for each request). Each run records the version, cipher and
group each server negotiated (Kazu's `tls` may not offer X25519MLKEM768,
in which case the handshake rate compares different key exchanges, and
the table says so), and the CPU a request costs. Also: resident memory
at 10,000 idle TLS connections, for both. These are the "faster than
Kazu's" comparison over TLS. Timing runs wait for a quiet machine.
Recommended.

**T9. OpenSSL 3.5.** Behind the same C interface (a second C file
chosen at build time), once HTTP/1.1 and HTTP/2 over TLS work on
AWS-LC; the benchmarks pick the default, as D3 says. Simpler after T5.
Recommended at the end of step 7.

*Postponed (the user, 2026-11-30), kept as planned.* What it would bring
is not speed (AWS-LC is the faster, and OpenSSL 3.x contends across
threads) but an LTS to 2030, the distributions' default library, a
second QUIC interface (`SSL_set_quic_tls_cbs`), and a check that
`hd_tls.h` is ours and not AWS-LC's shape. That check is worth most
once HTTP/3 has used the interface's QUIC half, so it waits until then;
the rest of T8/T10 and HTTP/3 come first.

**T10. Tests and assurance.** In hyperdrive-server's tests: a TLS
client from the shim's client side (as `H2Client` is HTTP/2's), for
handshakes, ALPN's choice, requests over both protocols, the handshake
timeout and the cap, `close_notify`, `trySend` under a socket that takes
little (nothing stranded, the write timeout armed), garbage after the
handshake (an alert, no crash), receives of one octet, a client that
stalls after each flight, a client's KeyUpdate, a burst of handshakes,
and sessions freed on every path, exceptions included. h2spec over TLS
(`scripts/h2spec --tls`). The shim brought up to the project's
standard (S5): tests, mutants, citations. In duvet: RFC 9113 Section
9.2's requirements (already there, now implementable) and RFC 7301
(ALPN) added for the server's part; RFC 8446 not added, its
requirements being the library's. Browsers by hand; tlsfuzzer or BoGo
later. Recommended.

## Also noted (from the review)

- Memory per connection: the session and its record buffers (AWS-LC
  releases them while idle), two memory BIOs, the socket's 16 KiB
  buffer; measured at 10,000 connections (T8).
- The key is in the process's memory either way; file permissions and
  no core dumps are the realistic protection, for the deployment notes.
- HTTP/3 will not go through `Transport` (QUIC encrypts its own
  packets); what it shares is the TLS configuration (T3) and the shim.
- kTLS, if it comes, would be another transport (the socket with the
  traffic keys installed in the kernel), not a change to this one.

## Order of work

1. The shim for production: errors as values, the asynchronous key
   method dropped, limits on its buffers, ALPN, groups and versions
   from settings, resumption off and our preference order, the key
   checked against the certificate, tests and mutants.
2. `tlsTransport` and HTTP/1.1 over TLS (T1-T6), with the tests.
3. Benchmarks against warp-tls over HTTP/1.1 (T8), quiet machine.
4. HTTP/2 through ALPN, h2spec over TLS, the h2load comparisons.
5. OpenSSL 3.5 behind the interface, and the benchmarks that pick the
   default (T9). Postponed until HTTP/3 has used the interface (T9).

## As built: step 1, the shim (2026-11-27)

`hyperdrive-tls` rewritten: errors as values (each failing call keeps
its own message); the asynchronous key method gone, the library signing
with the key, which must be the certificate's; certificate chain and
key from PEM octets (an encrypted key refused); ALPN, groups, versions
(and, for test clients, TLS 1.2 ciphers) from the configuration;
resumption off (`SSL_OP_NO_TICKET`, `SSL_SESS_CACHE_OFF`) and
`SSL_OP_CIPHER_SERVER_PREFERENCE`; a bound on ciphertext buffered;
close_notify told from an error; `Hyperdrive.TLS`, a Haskell API whose
configurations and sessions are freed by finalizers. Tests (14,
`hyperdrive-tls-tests`) with committed test certificates (ECDSA P-256
and P-384, RSA-2048, Ed25519, an encrypted key, a mismatched key, a
chain). Found on the way, all as AWS-LC documents: in TLS 1.2 an ECDSA
certificate's curve must be one the client offers (a P-384 certificate
fails with `BAD_ECC_CERT` against a client offering only P-256), and
the ECDSA code points do not tie curve to hash; AWS-LC's client accepts
no Ed25519 signature unless asked (browsers none at all); a KeyUpdate,
and the reply to one, go with their sender's next write (`SSL_key_update`
"does not _send_ the message itself"), which RFC 8446 allows for the
reply; TLS 1.3 tickets would go in the server's flight with its
Finished. Two checks of ours turned out to be AWS-LC's as well (the key
matching the certificate, QUIC's handshake-flight bound); kept.

## As built: step 2, the transport and HTTP/1.1 over TLS (2026-11-27)

`Hyperdrive.Server.TLS`: `TLSSettings` (certificates and key as files or
PEM, groups, lowest version, handshake steps at once), `newTLSServer`
(loaded and checked when the server starts, so that a wrong key fails
the start), `handshakeTLS` (driven by the connection's timer: the
deadline is `timeoutHandshake` from accept, 10 s; shutdown ends it;
each step under a semaphore, two for each capability by default; a
failure's alert sent best effort), and the transport of T1 (receiving:
the session's plaintext first, the socket only when it has none, what
reads leave to send queued; sending: `trySend` reports only plaintext
whose ciphertext the socket took and skips the part already encrypted;
`sendMany` pushes the queue first; `shutdownWrite` sends close_notify).
`serveConnectionTLS` in `Hyperdrive.Server.Connection`: the handshake,
then the first plaintext within the idle timeout (an HTTP/1.1 driver
takes no input as the end), then HTTP/2 if ALPN agreed `h2`, HTTP/1.1
otherwise; it makes the context secure. `Settings` gains `settingsTLS`,
`Timeouts` gains `timeoutHandshake`.

Tests (7, `TLSTests`, a client from hyperdrive-tls over a socket):
HTTP/1.1 over TLS with the context secure and the server's close_notify
before its socket's end; ALPN `h2` giving HTTP/2's preface; `h2` alone
refused with HTTP/2 off; the handshake timeout, for a silent client and
for a ClientHello trickled an octet every 20 ms (the deadline is total);
plaintext HTTP to the listener closed with no response (AWS-LC
recognizes a plaintext request and closes without an alert) and a bad
handshake record answered with an alert; a wrong key failing the start;
1 MiB to a slow reader. `trySend` (HTTP/2's writes) is exercised in
step 4, with HTTP/2 over TLS.

## As built: step 4, HTTP/2 through ALPN (under way, 2026-11-28)

Records: the transport encrypted each piece the driver offered as a
record of its own, so HTTP/2's 9-octet frame headers each cost a
record's header, tag and sealing. `hd_tls_writev` (`TLS.sendMany`)
gathers the pieces into records of up to 16 KiB, every record full but
the last: small pieces are copied into a 16 KiB stage on the C stack
(nothing kept per session), and whole records of a large piece met with
the stage empty are encrypted from it in place. A test checks the
ciphertext is exactly as long as one `send` of the pieces joined; four
mutants.

`trySend` over TLS: a property over the memory transport, the socket
taking a random amount on each call (none, a few octets, up to 40,000)
while the driver offers what it has not seen reported and more pieces
join: never more reported than offered, what the client decrypts always
covers what was reported and is a prefix of what was offered, and once
the socket takes everything all of it is reported and arrives once. On
the way, the transport's `ahead` lost its sum over the queue, which is
always empty where it is read (encryption follows only a `push` that
emptied it, or `pushAll`). Five mutants (reported early, a piece sent
again, the skip of what is encrypted, encrypting while ciphertext waits,
reported twice).

h2spec over TLS (`TLS=1 scripts/h2spec`, h2 by ALPN): 142 of 146, one
more than over h2c: a preface that is not HTTP/2's is the core's
connection error once ALPN has chosen `h2`, where on a cleartext listener
it is an HTTP/1.1 request (`[h2c]` in `scripts/h2spec-expected.txt`).
`bench/local.project` gained `hyperdrive-tls` (the h2spec script had
not built since step 2).

## As built: the rest of T8 and T10 (2026-11-30)

**RFC 9113 Section 9.2 and RFC 7301 in duvet.** Duvet now reads the
shim's C (`hyperdrive-tls/cbits/*.c`, `//=` and `//#`), where most of
9.2 is met, and RFC 7301 is a specification of its own. Every MUST and
SHOULD of 9.2-9.2.3 and of RFC 7301 is cited where it is met or is an
exception with its reason: the client's (RFC 7301 3.1's first MAY, 9.2's
SNI by clients, 9.2.1's DHE sizes for clients, 9.2.3's client rule),
RFC 7301 Section 5's advice on new identifiers (registration), and
9.2.1's SHOULD to request a client certificate on a renegotiation
request (`no-client-certs`: no client certificates, T2; a renegotiation
is refused with a fatal alert in any case). Read in AWS-LC's source
(`ssl/s3_pkt.cc`, `ssl_lib.cc`): a TLS 1.2 server refuses every
renegotiation with a fatal `no_renegotiation` alert, which ends the
connection, so no GOAWAY follows it (Section 5.4.1's GOAWAY is a
SHOULD). Section 9.2.2's mandatory suite needs an RSA certificate and
P-256 among the groups, as in the default list: a deployment with an
ECDSA certificate alone does not meet it. New tests in hyperdrive-tls, from a ClientHello built by hand where
AWS-LC's client cannot express it: TLS 1.1 refused with
`protocol_version`; DEFLATE alone refused, DEFLATE with null answered
with null; nothing in common answered with a fatal
`no_application_protocol` (120); ECDHE-RSA-AES128-GCM-SHA256 over P-256
with TLS 1.2. Three new C mutants, caught (22 of 22 in hd_tls.c); the
lowest version set in `hd_tls_config_new` cannot be mutated usefully,
since `newConfig` sets the versions again from `csVersions`, whose type
has only TLS 1.2 and 1.3.

**Memory at 10,000 idle connections** (`bench/idle.py PORT PID N MODE`,
docs/benchmarks.md, "2026-11-30: idle TLS connections"): 21 KB a
cleartext connection, 29 KB a TLS one waiting for its ClientHello,
43 KB after an HTTP/1.1 handshake, 52 KB for HTTP/2 after the prefaces;
warp-tls 23, 104 and 178 KB. Two things seen on the way, open:
a TLS session is made at accept, before any octet arrives (7.5 KB a
connection that may never send one; it could wait for the first
octets); and a client without `TCP_NODELAY` waits 40 ms for its first
write after the handshake, since we send nothing after our Finished (no
tickets) for its Nagle to be released by, and the kernel delays the ACK.
Real clients (browsers, curl, Go, h2load) set `TCP_NODELAY`; warp-tls
sends tickets and so is not affected.

**The session made at the first octets** (2026-11-30): `handshakeTLS`
waits for the client's first octets, within the handshake deadline,
before making the session, so a connection that sends nothing holds no
TLS state: 21 KB, as a cleartext one, against 37 KB (docs/benchmarks.md,
"2026-11-30: the TLS session made at the first octets"). Handshakes
14k to 15k a second. The first of the two open items above is done.

**The 40 ms stall** (2026-11-30): only with TLS 1.3, where the
client's Finished is the last handshake message (in TLS 1.2 the server's
Finished comes last and carries the ACK). We send nothing back (no
tickets, T7), the kernel delays its ACK about 40 ms, and a client with
Nagle's algorithm on holds its first request until then: 41.3 ms for
HTTP/1.1 and h2 with Python's default socket, 0.07-0.16 ms with
`TCP_NODELAY` or TLS 1.2, warp-tls 0.2 ms (it sends tickets). Fixed with
a new `Transport` field, `transportAckNow` (on Linux `TCP_QUICKACK`,
which sends a pending ACK at once when set; nothing elsewhere), called
once the handshake is done: 0.09 ms. Tickets would also do it but are
against T7; sending h2's SETTINGS at once would fix h2 only. A test (the
fastest of three first requests from a client with Nagle on, under 20
ms) and two mutants, caught.

**Known attacks, from outside** (2026-11-30): testssl.sh 3.2.3 against
the bench server found no vulnerability (Heartbleed, CCS, ROBOT, CRIME,
BREACH, POODLE, SWEET32, FREAK, DROWN, Logjam, BEAST, Lucky13, RC4,
Winshock; a client's renegotiation refused) and one weakness: TLS 1.2
offered ECDSA+SHA1 signatures. Now the server signs with AWS-LC's own
order without SHA-1 (RFC 9155; a test, a mutant): a TLS 1.2 client that
can verify nothing else is refused. New server tests for T10's cases: a
client's flights an octet at a time or after pauses, and 100 handshakes
at once with one step at a time (the cap queues, refuses no one).
tlsfuzzer: below.

**tlsfuzzer** (2026-11-30): Red Hat's scripted TLS tests, pinned as
flake inputs (tlsfuzzer 51aad6e, tlslite-ng 0.9.0b2), run by
`nix develop .#tlsfuzzer -c scripts/tlsfuzzer` against the bench server,
a fresh one for each script, with the test certificates (RSA; ECDSA or
Ed25519 where a script is about them). `scripts/tlsfuzzer-scripts.txt`
lists the 71 scripts run, each with its arguments (TLS 1.2 ones with an
ECDHE-AEAD suite, `-C`; every case, `-n 0`, since many sample at
random), and the 97 not run with the reason: TLS 1.2 with RSA key
exchange or CBC hard-coded, client certificates, DSA, CBC-only fuzzing,
an echo server's lengths, timing measurements, a library we lack
(kyber-py), a server without TLS 1.3. 10,544 cases: 9,668 pass, and the
1,624 that fail are each in `scripts/tlsfuzzer-expected.txt` under its
reason; the runner fails on any other failure and on a listed case that
passes. The reasons, by count: AWS-LC refusing with another alert, or
at another step, than tlsfuzzer expects (582); TLS 1.3's CCM suites, not
in AWS-LC (386); TLS 1.2 fallbacks with RSA key exchange or CBC, and
versions below 1.2 (262, T2); obsolete or unknown groups beside a usable
one accepted, which RFC 8446 Section 4.2.8 lets a server check (MAY) and
AWS-LC does not (99); groups and signatures not offered: P-384, P-521,
brainpool, x448, Ed448, SHA-224 (84); ClientHellos over 16 KiB, AWS-LC's
limit on handshake messages (76); FFDHE (22); tickets, resumption, PSK,
0-RTT (21, T7); certificate compression (14); renegotiation refused with
a fatal alert (10); legacy_version ignored as RFC 8446 Section 4.2.1
requires (8); RSA-PSS with SHA-384 and SHA-512 supported (7); several
KeyUpdates answered with one (1); a second ClientHello with its
extensions reordered (1). The one defect found was in HTTP/1.1, not
TLS: a head with bare LFs waited 30 s for the head timeout (bfb2630).

**m1's cost over TLS found** (docs/benchmarks.md, "2026-11-30: a buffer
for each TLS session"): `TLS.receive` allocated 16 KiB a call, found or
not, so the collector ran seven times as often. A buffer for each
session, reused: HTTP/2 m1 over TLS +87%, HTTP/1.1 over TLS +40-45%.

## Sessions freed at the connection's end (2026-12-07)

A TLS session on TCP was freed only by its ForeignPtr's finalizer, after
a major GC found it dead (space-leak review L-5). Its C side (the `SSL`,
the memory BIOs at their largest, up to 128 KiB in and 64 KiB out) is
invisible to GHC's heap accounting, so a server with a small heap and
many short connections held dead sessions between major GCs.
- **The fix:**
  - `handshakeTLS` frees the session when the handshake fails, the
    client goes, the deadline passes, or an exception ends it.
  - The TLS transport's `transportClose` closes the socket and then
    frees the session. `serveConnectionTLS` closes the TLS transport
    once the handshake has given it, and the socket before.
  - Nothing uses the session after: the HTTP/1.1 driver runs in the
    connection's thread, and HTTP/2's handlers never touch the
    transport.
  - The finalizer stays as the backstop, for an asynchronous exception
    in the moment between the handshake's end and the transport's
    taking it.
- **In `hyperdrive-tls`:**
  - `freeSession` is idempotent.
  - A session used after it was freed throws, instead of reaching
    freed C memory.
  - `openSessions` gives a configuration's sessions not yet freed with
    `freeSession`. The server's tests read it through
    `openTLSSessions`.
- **Tests:** in `hyperdrive-tls`, two sessions are counted, freeing one
  twice counts once, and using it afterwards throws. In the server, one
  connection is served, one sends a bad record, one leaves after its
  ClientHello, and one sends its ClientHello and waits past the
  handshake's deadline; no session is left open. One more is served by
  HTTP/2, whose transport is closed twice, by its driver and at the
  connection's end: its session too is freed, and counted once (the
  last two added 2026-12-08, after Fable's review of the fixes).
- **Mutants:** three in `hyperdrive-tls` (the count, freeing twice, use
  after freeing) and three in the server (each path that frees); all
  are caught. The exception path has no test or mutant: no test can
  raise one mid-handshake.

## The server's TLS paths tested (2026-12-07)

The coverage audit found the server's side of T1, T2, T4, T5 and T10
tested only in the shim, or not at all (T-3, T-4, S-1). Now tested end
to end:
- **ALPN:** a client offering none is served HTTP/1.1. With http/1.1
  agreed, HTTP/2's preface gets an HTTP/1.1 answer. The start of the
  preface followed by nothing is a slow HTTP/1.1 head (408 at the head
  timeout), not a preface awaited.
- **Alerts:** a record that does not decrypt, after the handshake, is
  answered with an alert the client's session reports. A ClientHello
  answered and then left at the handshake's deadline gets the close and
  no alert.
- **The ends:** the client's close_notify is the end of input. Shutdown
  during a handshake ends it at once. After the handshake the first
  plaintext must come within the idle timeout, not the handshake's.
- **TLS 1.2,** the lowest version served, end to end.
- **T5's cap:** with a cap of one step held by the test, a client's
  handshake waits, and is served once it is let go; a cap of 0 is taken
  as 1. `handshakeSteps` exports the semaphore for the test.
- **Not tested:** a client's KeyUpdate answered through the server's
  transport (T-3 d). The shim's test covers the answer, which leaves
  with the next record the transport sends in any case.
- **Mutants:** nine, on the cap, the version, ALPN, h2c and the first
  plaintext's timer; all are caught. The alert, close_notify and
  shutdown paths have tests but no mutant: their lines occur twice in
  the transport, or a plausible slip there is not one line.

## The shim's untested decisions tested (2026-12-08)

The coverage audit's T-1, T-2 and TLS-Q1, in `hyperdrive-tls`.
- **No client certificates (T2, T7; T-1).** The shim relies on never
  calling `SSL_CTX_set_verify`, and nothing checked that. A test reads
  the server's TLS 1.2 flight, which is in the clear, for an ECDSA and an
  RSA certificate. Its handshake messages must be exactly ServerHello,
  Certificate, ServerKeyExchange and ServerHelloDone, with no
  CertificateRequest. The mutant calling `SSL_CTX_set_verify(...,
  SSL_VERIFY_PEER, ...)` is caught.
  - TLS 1.2 cannot stand for TLS 1.3, which encrypts its
    CertificateRequest. The shim branches on QUIC, which is TLS 1.3
    only, and a verify setting made for QUIC alone passed every test
    (Fable's review of this section, GAP-1). QUIC hands us the
    handshake messages in the clear, so a second test checks the QUIC
    server's at the Handshake level, for both certificates: exactly
    EncryptedExtensions, Certificate, CertificateVerify and Finished.
    The QUIC-only mutant is caught.
  - A CertificateRequest after the handshake (RFC 9113 Section 9.2.3,
    RFC 9001 Section 4.4) cannot be sent: AWS-LC has no server API for
    post-handshake authentication.
- **No SHA-1 (T-2).** The test covered only ECDSA. It now also refuses
  a TLS 1.2 client offering only rsa_pkcs1_sha1 (0x0201) to an RSA
  certificate, and accepts rsa_pkcs1_sha256 (0x0401). A mutant adding
  `SSL_SIGN_RSA_PKCS1_SHA1` is caught.
  - A TLS 1.2 client sending no signature_algorithms extension is also
    refused, for both certificates. RFC 5246 Section 7.4.1.4.1 has the
    server take SHA-1 as its choice; AWS-LC does, and finds nothing in
    common with our list (Fable's review, GAP-2).
- **A QUIC flight over 64 KiB (TLS-Q1).** `quicTake` took each level's
  octets into a fixed 64 KiB buffer. A longer flight made the C side
  return an error, which was read as "nothing more", so the handshake
  stalled with no error. A long certificate chain makes such a flight.
  - `hd_tls_quic_pending` now gives the length waiting at the lowest
    level, and `quicTake` takes it into a string of that length. That
    also saves the copy out of the fixed buffer.
  - If the take returns other than that length, it is an error, not
    the end.
  - **Test:** a 77,008-octet chain (the leaf, then the CA's certificate
    200 times; the client does not verify it). The QUIC handshake
    finishes, with a Handshake-level flight of 78,159 octets taken
    whole.
  - Over TCP, `takeOutput` already took the output whole. A sibling
    test, TLS 1.2 and 1.3, checks that the server's flight comes out of
    one take, with the client's input bound raised to 1 MiB to hold it
    (Fable's review, GAP-3).
  - **Mutants:** capping either take at 64 KiB, and the pending length
    read from the wrong level; all caught.

## Decisions in short

- **T1.** TLS as a `Transport` over the socket's: decrypt what is held
  before receiving; send what reads leave; report only plaintext whose
  ciphertext left the socket; errors as values; a "protocol from ALPN"
  path in `serveConnection`.
- **T2.** The protocol from ALPN; no h2c on TLS; TLS 1.2 only ECDHE with
  AEAD, even for HTTP/1.1; our preference order.
- **T3.** `settingsTLS` (certificate and key as files or PEM, groups,
  lowest version, handshake cap), checked at startup; one certificate
  per listener.
- **T4.** A handshake timeout (total from accept, 10 s, closed without
  an alert, counted toward the connection limit), and a cap on
  handshakes in progress.
- **T5.** Calls from the connection's I/O thread; handshake steps
  `safe`, records `unsafe`; the asynchronous key method dropped.
- **T6.** `close_notify` on a graceful close, under the write timeout;
  its absence from a client not an error.
- **T7.** Resumption off (tickets and the session cache), 0-RTT off,
  our preference order; not yet: client certificates, OCSP, reloading,
  SNI's choice, kTLS.
- **T8.** Benchmarks against warp-tls (HTTPS, h2, handshake rate), the
  negotiated group recorded, memory at 10,000 idle connections.
- **T9.** OpenSSL 3.5 behind the same interface at the end; benchmarks
  pick the default. Postponed until after HTTP/3 (2026-11-30).
- **T10.** A TLS test client and the robustness cases, h2spec over TLS,
  the shim brought up to standard, RFC 9113 Section 9.2 and RFC 7301 in
  duvet.

## The lower-priority items tested (2026-12-08)

The coverage audit's last TLS items.
- **The buffer for each session:** a receive that finds nothing
  allocates almost nothing, and a small record is copied out of the
  buffer rather than handed over with a new buffer made. 1,000 empty
  receives and 400 records of 100 octets each allocate under 1 MB,
  where a buffer each call would cost 16 and 6.5 MB. Two mutants, never
  copying and a buffer each call; both caught.
- **T1's bound on encrypting:** one `transportTrySend` encrypts at most
  64 KiB of plaintext, though the socket takes all. Offered 200,000
  octets, the calls report 65,536 three times, then 3,392. A mutant at
  128 KiB; caught.
- **T1's input bound,** `maxBuffered` (128 KiB), must hold part of a
  record and then HTTP/2's largest receive, 64 KiB: under it, an upload
  is cut off. An end-to-end upload cannot make that happen at will,
  since the server reads as fast as the client writes and its receives
  stay small. So a test checks the bound against `largeReceive` and a
  record at its largest, AWS-LC's `SSL3_RT_MAX_PACKET_SIZE` (16,709
  octets); both are exported for it. The mutant lowering it to 64 KiB
  survived the upload and is caught by that test.
- **An HTTP/2 upload over TLS,** 1 MiB echoed whole, had no end-to-end
  test. The tests' HTTP/2 client now runs over TLS as well
  (`connectTLS`), holding a lock for each call into the session.
