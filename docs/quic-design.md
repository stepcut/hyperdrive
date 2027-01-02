# QUIC and HTTP/3: design proposal

Status (2026-12-02): decided, after Fable's independent review
(`~/src/quic-survey/fable-review.md`: 8 errors, 11 concerns, 45
suggestions; the errors were checked against the RFC text). The user
made the explicit decisions marked below (Q1, Q2's interface to the C
shim, Q8's port rule, Q9's PATH_RESPONSE deviation, Q13's
`disable_active_migration`, Q15, Q19) and accepted every other
recommendation, including those under "Missing decisions" (the user,
2026-12-02), and chose (b) for what `contextPeer` means under migration
(Missing decisions 16). Every requirement of the six RFCs was then
checked against the note; the gaps and conflicts found are resolved in
"Decided after checking every requirement". A second review, by a
reviewer new to the note (`~/src/quic-survey/second-review.md`: 10
errors, 17 concerns, 19 suggestions), found no missed RFC requirement.
It found interfaces that couldn't carry what the note promised, claims
about existing code that were wrong, and contradictions between
decisions.
- **The interfaces are now Haskell:** `docs/quic-interface.hs`, which
  type-checks. The table "The interface, checked" maps each promised
  behaviour to the constructors that carry it.
- **Every claim about existing code** cites a `file:line` that was
  opened.
- **The user decided two changes (2026-12-02):** the RFC 9218 scheduler
  moves to a shared package (Q1), and the core is pure with a thin
  crypto shell (Q2, replacing the monadic `step`).
- **The rest:** the other errors and concerns are fixed in place,
  marked "(second review)".
- **A third review** (`~/src/quic-survey/third-review.md`) checked only
  the fixes. 25 of the 27 were fixed and 2 partly. It found 5 new errors
  and 7 concerns, all in the interface's data flow, the one thing
  type-checking can't show. All are fixed, marked "(third review)".
  From here the flows are checked by tests in the spike, not by more
  reviews on paper (the user, 2026-12-03).

Nothing is implemented. RFC 9000, 9001, 9002, 9114, 9204 and 8999 are
extracted into `.duvet/requirements/` but not yet in
`.duvet/config.toml`.

The survey behind this note read the source of eleven implementations at
pinned release tags: quiche 0.30.1, ngtcp2 1.26.0 with nghttp3 1.19.0,
picoquic (2026-12-01), lsquic 4.12.1, msquic 2.6.4, HAProxy 3.4.0,
quinn-proto 0.11.19 with hyperium h3 0.0.8, s2n-quic 1.92.0, neqo 0.36.0,
quic-go 0.66.0, and Kazu Yamamoto's `quic` 0.3.27 with `http3` 0.1.12.
It also gathered the published attacks and advisories. The tables with a
`path:line` for every value are in `docs/quic-survey.md` (the user,
2026-12-02: committed with this note), and the longer notes for each
implementation are in `~/src/quic-survey/notes/`.
"(survey §N)" below points at its sections. Of 76 cited lines opened to
check, one claim failed (ngtcp2 does have a reassembly gap cap) and two
citations were loose. Every advisory ID was checked against GitHub's
advisory pages or NVD.

## Constraints already decided

- **The order and the packages** (the user, 2026-12-01).
  - QUIC first, then HTTP/3 and QPACK.
  - `hyperdrive-quic` is the transport, with no HTTP in it.
  - `hyperdrive-http3` holds HTTP/3 and QPACK.
  - The UDP driver goes in `hyperdrive-server`.
  - Interop tests (the quic-interop-runner's cases) pass before
    HTTP/3 starts. Some cases can't pass by design: they need features
    we left out. Those are listed with reasons in an expected-results
    file, as `scripts/h2spec-expected.txt` does for h2spec (Q18).
- **Server only.** A client is written only as a test tool.
- **Direct deployment.** The connection-ID format leaves room for a
  load balancer's routing (QUIC-LB) later.
- **Left out of the first version:**
  - 0-RTT. Resumption and 0-RTT come later, as one decision for TCP and
    QUIC.
  - (Full migration was on this list on 2026-12-01. Q13 changed that:
    clients may migrate from the start.)
  - QUIC v2, DATAGRAM, WebTransport and ECN.
- **QUIC v1**, with version negotiation.
- **Congestion control:** NewReno first, then CUBIC behind an interface,
  with benchmarks picking the default.
- **UDP I/O:** plain `recvmsg`/`sendmsg` first. GSO, GRO and `recvmmsg`
  are designed for now and added later.
- **Comparison and process.**
  - Benchmarks compare against Kazu's `quic`/`http3` and quiche through
    tokio-quiche (Q19).
  - The process is the usual one: this note, the user's decisions,
    Fable's review, duvet, model-based tests and mutants.
- **From earlier decisions:**
  - TLS through our C shim over AWS-LC's BoringSSL-style QUIC interface
    (D3 in docs/http2-core-design.md). The shim already has the QUIC
    hooks (`hyperdrive-tls/cbits/hd_tls.c:119-140`: handshake octets by
    level, traffic secrets).
  - One owner thread per connection and a thread for each request
    handler (D4).
  - `Application`, `Request` and `Response` unchanged.
  - No streaming library.
  - The RFC 9218 scheduler shared with HTTP/2 (docs/priorities-design.md).
  - QPACK reuses the HPACK integer and Huffman modules (D1, Q1).
  - HTTP/3 does not go through `Transport` (docs/tls-design.md).
  - No dependency on Kazu's packages.

## What the survey says, in short

- **The cores that take the time as an input have the deterministic
  test harnesses.** These are ngtcp2, picoquic, quinn and neqo, and
  quic-go's inner layers do the same. quiche and lsquic read the clock
  themselves; msquic, HAProxy and Kazu's are not sans-IO (survey §2,
  §23).
- **Most advisories come from two kinds of bug:**
  - queues the peer can grow without limit: PATH_RESPONSE, retired
    connection IDs, CRYPTO data, stream fragments, path events and
    datagrams;
  - panics, use-after-frees and underflows from lengths and indices the
    peer supplies, clustered in path and connection-ID bookkeeping and
    in transport-parameter decoding.

  (survey §12, Attacks.)
- **Library defaults are often unsafe for a server.**
  - quiche, ngtcp2 and msquic default to an idle timeout of 0, windows
    of 0, or 0 streams.
  - quinn's connection window and h3's field-section limit are
    unlimited.
  - picoquic's windows grow without a ceiling.

  (survey §17.)
- **QPACK in production is mostly static-only:** quiche, HAProxy,
  quic-go, h3 and h3zero. The dynamic-table encoders (nghttp3, lsquic,
  Kazu's, neqo) keep the table at 4 KiB, or 16-64 KiB for neqo, and
  index conservatively (survey §19).
- **No stack steers packets to a core by connection ID in the kernel.**
  Only msquic steers at all, with sockets per CPU, a BPF program, and a
  partition ID in every connection ID (survey §1).
- **Kazu's stack, the one to beat** (survey §1-5, §15, §24):
  - about nine threads per connection share about seventy mutable
    variables;
  - one dispatcher thread per socket, which allocates a fresh 2 KB
    buffer for each datagram;
  - one system call per datagram, with no GSO, GRO, pacing or path MTU
    discovery;
  - stream data capped at 1040 octets a packet;
  - timer granularity of 10 to 20 ms, and an initial window of 4
    packets;
  - TLS in pure Haskell;
  - connection IDs and its stateless-reset key from `System.Random`,
    which isn't a cryptographically secure generator.

## Proposed shape

```
hyperdrive-hpack-codec   Hyperdrive.HPACK.Integer, .Huffman (moved, Q1)
hyperdrive-schedule      the RFC 9218 scheduler and its Priority record
                         (moved from hyperdrive-http2 and -semantics, Q1)
hyperdrive-quic          Hyperdrive.QUIC.Varint, .Packet (headers, packet numbers),
                         .Frame, .TransportParameters, .Recovery (RFC 9002),
                         .Congestion (NewReno, then CUBIC), .Stream (reassembly,
                         flow control), .Connection (the pure core), .Endpoint
                         (the pure endpoint), .Admission
hyperdrive-quic-shell    Hyperdrive.QUIC.Shell (the crypto shell, Q2: IO over
                         AWS-LC; its own package since step 2 part 3, D3)
hyperdrive-http3         Hyperdrive.QPACK.*, Hyperdrive.HTTP3.Frame,
                         Hyperdrive.HTTP3.Connection (step)
hyperdrive-server        Hyperdrive.Server.QUIC (UDP sockets, dispatcher,
                         owner threads), Hyperdrive.Server.HTTP3 (handlers)
```

The interfaces are in `docs/quic-interface.hs`, which type-checks
(`nix develop -c ghc -fno-code docs/quic-interface.hs`). In outline:

- **The connection core is pure:** `step :: Input -> Conn -> (Conn,
  [Output])`, as HTTP/2's is.
  - It holds all protocol logic, including which key opens a packet,
    packet-number recovery and key phases (`planOpen`).
  - Its inputs are opened packets, TLS events, time, entropy, connection
    IDs from the endpoint, and stream operations.
  - Its outputs are plaintext packets to seal, CRYPTO octets for TLS,
    key operations, one deadline, path and stream events, and events
    for the endpoint.
- **A thin crypto shell** does only the cryptography, through the C
  shim: header masks, AEAD open and seal, key derivation and key
  update, the TLS handshake, random bytes. As built (step 2, part 3) it
  is its own package, `hyperdrive-quic-shell`, and concrete IO over
  AWS-LC; the `NullCrypto` first planned for tests was dropped (Q4's
  "Testing").
- **The endpoint is pure and owned by the dispatcher thread.** It owns
  the routing table, the client's reset tokens, the caps and counts, the
  token buckets, and the stateless replies: Version Negotiation, Retry,
  stateless reset, and a refusal at the cap.
  - Owners never touch it; they post `EndpointEvent`s to the
    dispatcher's inbox, applied between datagrams.
  - It turns a datagram into one of: for a connection; a reply to send;
    a new connection to admit (`admit`, a pure policy with its own
    tests); a client's reset detected; or nothing, counted.
- **HTTP/3's `h3Step` is pure** and sits on the QUIC core's stream
  outputs, as HTTP/2's sits on the transport's octets.
- **The owner thread** runs the QUIC shell and `h3Step`, and waits for
  the earlier of their two deadlines.

The core is written for both roles, server and client, as ngtcp2, quinn
and neqo are. The client role exists only for tests: the simulator
(Q18) and step 2's handshakes. This avoids a second state machine.
HTTP/3's `step` sits on top of the QUIC streams, as HTTP/2's sits on top
of the octets the transport delivers.

## Decisions to make

**Q1. Packages and shared code (decided, 2026-12-02: (a)).**
- `hyperdrive-quic` and `hyperdrive-http3`, as decided.
- QPACK needs HPACK's prefixed integers and Huffman code. D1 kept those
  modules free of HTTP/2 so they could move; QPACK is the second user D1
  was waiting for. Options:
  - (a) Move them to a small package, `hyperdrive-hpack-codec`.
  - (b) Have `hyperdrive-http3` depend on `hyperdrive-http2`. This
    builds the HTTP/2 core for every HTTP/3 user and ties the two
    packages' versions together.
- The control-data mapping (pseudo-header fields to a `Request`) is
  already in `hyperdrive-semantics` (D11) and is shared unchanged.
- **Decided: (a).** A mechanical move.
- **The RFC 9218 scheduler moves too (decided, the user, 2026-12-02).**
  - The QUIC core chooses which stream's data goes into each packet
    (Q17), so it needs the scheduler. That is
    `Hyperdrive.HTTP2.Schedule`, whose header already says "Nothing of
    HTTP/2 here, so that HTTP/3 can use it as it is"
    (`hyperdrive-http2/src/Hyperdrive/HTTP2/Schedule.hs:2-3`).
  - Its one tie to HTTP is the `Priority` type it imports from
    `hyperdrive-semantics` (`Schedule.hs:31`).
  - The scheduler and a plain `Priority` record (urgency 0-7,
    incremental) move to a small package, `hyperdrive-schedule`, used by
    `hyperdrive-http2` and `hyperdrive-quic`. Parsing the `Priority`
    field stays in `hyperdrive-semantics`.
  - The transport sees two numbers per stream and nothing HTTP. The
    alternatives were a second scheduler in the QUIC core, or a round
    trip to HTTP/3 for every packet. (Second review ERROR 4.)
- **Done (2026-12-03):**
  - `hyperdrive-hpack-codec` holds `Hyperdrive.HPACK.Integer` and
    `.Huffman`, with their tests, their 15 mutants and its own copy of
    RFC 7541. `nix flake check` compares that copy with duvet's.
  - `hyperdrive-schedule` holds `Hyperdrive.Schedule` and
    `Hyperdrive.Priority` (the type, its range and defaults), with their
    tests and 20 mutants. `Hyperdrive.Semantics.Priority` keeps the
    field parsing and re-exports the type, so its users didn't change.
  - All 286 of HTTP/2's mutants are accounted for: 253 stay, 33 moved.
    The 38 moved or touched were run in their new packages, and all are
    caught.
  - The test suites of semantics, HTTP/2 and both new packages pass.
  - duvet's snapshot changed only where the new package's test now
    cites RFC 9218 §4.1 and §4.2 (implementation, now also test).

**Q2. The core's interface: an endpoint and connections; crypto, time
and randomness given to it.**
- The shape is above.
- **Crypto: a pure core and a thin shell (decided, the user,
  2026-12-02).** This replaces the first decision of the same day, a
  monadic `step` taking a `Crypto` record.
  - **What the second review found with the monadic `step`:**
    - It costs nothing only if GHC specialises it, across packages, for
      every polymorphic helper (CONCERN 3). Otherwise each packet pays
      dictionary calls and allocated continuations, a cost HTTP/2's pure
      core never had.
    - Its one C call per packet would have hidden protocol logic where
      duvet, mutants and the null crypto can't reach it (CONCERN 17).
  - **The pure core:** `step :: Input -> Conn -> (Conn, [Output])`
    holds all protocol logic. It decides which key opens a packet, what
    its full packet number is, and whether a key phase changed
    (`planOpen`).
  - **The shell** (`Shell` in `docs/quic-interface.hs`) does only the
    cryptography: header masks, AEAD, key derivation and update, the
    TLS handshake, random bytes. Receiving a packet takes two `unsafe`
    calls: the mask, then the AEAD open after `planOpen`. They cost a
    few nanoseconds against about 0.3-0.5 µs of AES-GCM on 1400 octets.
  - **TLS** is reached through outputs and inputs (`TlsProvide`, `Tls`),
    which adds steps during the handshake only.
  - **How this differs from the alternative rejected earlier**
    (plaintext in and out of the driver): the shell is part of
    `hyperdrive-quic`, tested with it, and holds no protocol decisions.
- **Time (second review CONCERN 4):** monotonic nanoseconds (`Time`).
  - The dispatcher stamps each datagram when `recvmsg` returns, so
    time spent in an inbox counts toward ACK delay and not toward RTT.
  - The core never reads a clock, as with ngtcp2, picoquic, quinn and
    neqo.
  - The HTTP/2 driver's clock wouldn't do here: it is the ticker's,
    100 ms by default (`settingsTimerResolution = 100000`,
    `hyperdrive-server/src/Hyperdrive/Server/Settings.hs:111`). On a LAN
    a millisecond clock would round the RTT to 0 and break the pacer.
  - Only the deadline handed to the timer is rounded up to 1 ms.
- **Randomness (second review ERROR 5):** everything unpredictable
  comes from `RAND_bytes`.
  - The connection consumes entropy that the shell feeds it before a
    step (`Entropy`, `entropyWanted`). It uses it for skipped packet
    numbers, PATH_CHALLENGE data, the spin bit and grease.
  - Our connection IDs and their reset tokens are made for the endpoint
    by its crypto shell, where the reset key lives in C
    (`EndpointShell.makeIds`: `RAND_bytes`, then HMAC). The endpoint
    routes them and hands them to the connection (`LocalIds`).
  - No pseudo-random generator is seeded once and stretched. A seeded
    generator would let an observer who saw a few IDs predict the rest,
    against RFC 9000 §5.1 ("MUST NOT contain any information that can
    be used by an external observer ... to correlate them") and §8.2.1
    ("MUST use unpredictable data in every PATH_CHALLENGE").
  - Tests feed a fixed sequence of octets instead.
- **One deadline:** `Deadline` is the earliest of every timer in the
  connection: loss detection, PTO, ACK delay, idle, handshake, pacing,
  key discard, path validation, and closing or draining. This is
  ngtcp2's model.
- **Admission:** the endpoint decides on each new connection before the
  first Initial is decrypted, as quinn does. The decision (accept,
  retry, refuse, drop, or close for an invalid Retry token) is a pure
  function, `admit`, with its own tests and mutants (second review
  SUGGESTION 9). Its thresholds come in `AdmissionSettings`.
- **Recommended**, except the crypto shape, which is decided.

**Q3. Threads and routing.**
- **The dispatcher:** one thread per UDP socket.
  - It receives into buffers from a pool, so there's no allocation for
    each datagram. A datagram truncated by the buffer (`MSG_TRUNC`) is
    dropped, not parsed.
  - It owns the endpoint (pure) and steps it for each datagram. It
    appends routed datagrams to the owner's inbox (an `IORef` queue
    beside the owner's `MVar`, as in the HTTP/2 driver, V1-V6).
  - It applies owners' `EndpointEvent`s from its own inbox between
    datagrams.
  - Where it runs is measured: an ordinary thread, or `forkOn` a
    capability the owners avoid. GHC has no thread priorities, so a busy
    capability delays every receive (second review SUGGESTION 3).
- **Inbox limits:** each inbox holds at most 256 datagrams (quic-go's
  number; tokio-quiche uses 2048 and Kazu's 4096). It drops when full.
  - A server-wide budget limits the receive buffers held in all inboxes
    together: 64 MiB, Kazu's figure. Without it, 10,000 connections ×
    2048 datagrams × 2 KiB is 40 GB.
  - **Under budget pressure** each inbox's bound shrinks to max(16,
    budget / live connections), so a few connections can't fill the
    budget for everyone (second review SUGGESTION 4).
  - **Per wake-up,** an owner takes at most 32 datagrams before it sends,
    so a burst can't delay its ACKs. quic-go's loop does the same.
- **Copying:** the core copies everything it keeps out of the pooled
  buffer before the step ends: stream data, CRYPTO data, connection IDs,
  tokens, PATH_CHALLENGE data (second review CONCERN 6). The test shell
  overwrites each buffer after the step, to catch anything kept by
  reference or in an unevaluated thunk.
- **The owner:** one thread per connection holds the core and calls
  `sendmsg` on the shared socket itself. UDP sends need no lock.
- **The handlers:** one thread per request, as for HTTP/2.
- **The routing table** is part of the endpoint, so only the dispatcher
  changes it. It has two maps (second review ERROR 6, SUGGESTION 2):
  - **Our connection IDs:** an ordinary hash map. Attackers can't
    choose the keys, which are random.
  - **The clients' original IDs, keyed by (client address, ID):** a
    SipHash map with a random key, since the client chooses these
    (picoquic's CVE-2025-24946 and lsquic's CVE-2025-24947 were hash
    floods on such a table).
    - It is matched for Initial packets only, and kept until the
      connection closes, as quinn does (`endpoint.rs:991-1002`,
      `:1083-1085`). A retransmitted or late Initial then still reaches
      its connection, instead of starting a second one.
    - Keying by address also stops one client's Initial reaching
      another's half-open connection when two pick the same ID.
  - An ID derived by hashing the client's ID, adopted from Fable's
    review, was withdrawn (RFC 9000 §10.3.2, Q5).
- **Ordering (second review CONCERN 1):**
  - **A new connection's routes come first:** when a connection is
    accepted, its original-ID route is in place before the next
    datagram is dispatched. A ClientHello spread over two Initials, as
    every client with hybrid post-quantum key exchange sends, then
    reaches one connection.
  - **Our IDs are routed before they're announced:** they come from the
    endpoint already routed (`WantIds` answered by `LocalIds`), so a
    NEW_CONNECTION_ID can't announce an ID that isn't routable yet.
    Otherwise a fast client could use it, get a stateless reset that is
    valid for it, and drain the connection.
- **Later, sockets per core:** `SO_REUSEPORT` and either a BPF program
  or the kernel's 4-tuple hash, with a worker number in the connection
  ID so that a datagram for another core can be passed to it (msquic,
  survey §1). Q5 keeps an octet for it.
- Against Kazu's nine threads per connection, this is one owner plus the
  handlers.
- **Recommended.**

**Q4. Packet protection, key updates and the handshake's end.**
- **Protection** is AES-128-GCM, AES-256-GCM or ChaCha20-Poly1305, plus
  the header-protection mask (AES-ECB or ChaCha20). It runs in the shim
  through AWS-LC's `EVP_AEAD` and cipher calls.
- **Opening a packet** takes two `unsafe` calls, in place, on a pinned
  buffer:
  1. The shell computes the header-protection mask (C).
  2. The pure core (`planOpen`) decodes the packet number against the
     largest received and chooses the key: the level's, or the current,
     next or previous 1-RTT phase.
  3. The shell opens the packet with that key (C).

  Only arithmetic is in C. Key choice and packet-number recovery are
  where duvet, mutants and the simulator reach them (second review
  CONCERN 17).
- **Sealing:** two calls per packet: the AEAD seal, then header
  protection. A datagram's coalesced packets are sealed one by one and
  joined (decided 2026-12-03, after Fable's review of step 1).
  - This replaces "one call per datagram". A C call costs 2-5 ns against
    about 280 ns to seal a 1200-octet packet (step 0's timing), and most
    datagrams carry one packet; a batch call would add C logic that
    mutants and duvet reach less easily.
  - If GSO's measurements show the calls matter, a batch call can be
    added then, without changing the core.
- **Keys** are handles to C state; Haskell never sees the secrets.
  - Today the shim copies the secrets out to Haskell
    (`hd_tls_quic_secret`, `hyperdrive-tls/cbits/hd_tls.h:51`; `data
    Secret ... secretBytes`, `hyperdrive-tls/src/Hyperdrive/TLS.hs:338`).
    Key derivation (HKDF-Expand-Label for key, IV and header-protection
    key, and "quic ku") moves into the shim, with C mutants as
    `hyperdrive-tls` has.
  - **Freeing TLS early** (second review SUGGESTION 5): once the
    handshake is confirmed, the `SSL` object is freed. We send no
    tickets (Missing 11), and key updates don't use TLS (RFC 9001 §6),
    so only the packet keys remain. TLS over TCP measured about 7.5 KB
    for the session before the first octet; idle QUIC connections can
    be cheaper than TLS over TCP.
- **Usage limits (RFC 9001 §6.6):**
  - Each key generation counts the packets it seals. We start a key
    update before the confidentiality limit: 2²³ packets for AES-GCM,
    about 11 GB at 1400 octets, which a bulk benchmark can reach.
  - The connection counts packets that fail authentication. Past the
    integrity limit it closes with AEAD_LIMIT_REACHED.
- **Key update (RFC 9001 §6), both directions:**
  - The next generation is derived ahead of time.
  - We start a second update only after the current phase is
    acknowledged, and wait three PTOs after that acknowledgement
    (§6.1, §6.5).
  - Old read keys are kept for at most three PTOs (§6.5).
  - A key-phase flip on a forged packet counts as a failed decryption,
    not as an update.
- **The handshake's end (RFC 9001 §4.1.2, §4.9):**
  - We send HANDSHAKE_DONE as soon as the handshake completes; that is
    when it is confirmed at a server.
  - Initial keys are discarded when the first Handshake packet is
    processed, and no Initial packet is sent after that.
  - Handshake keys are discarded at confirmation.
- **Testing (revised 2026-12-05, step 2 part 3.3):** the core's tests
  and its random scenarios run with no crypto at all, since the core is
  pure and takes keys as `KeyId`s. The shell is tested with AWS-LC on
  both sides: a harness links two shells through a queue it controls
  (delivering, holding, reordering, duplicating and corrupting
  datagrams) and reads every datagram back with the sender's keys.
  The shell reuses one receive buffer for every datagram, so code
  keeping a reference into it sees it overwritten in these tests; that
  was `NullCrypto`'s purpose. The first plan was `NullCrypto`, a
  null-protection shell for fuzzing and the simulator (as quiche and
  neqo have), rewriting buffers in place with a scripted TLS; it was
  dropped when the shell became concrete (part 3.3, the user's
  decision). The simulator (step 4) runs the AWS-LC shell, so the TLS
  glue is exercised under loss (second review SUGGESTION 16); if its
  speed needs a null shell, that is decided then.
- **Recommended.** Per-packet crypto in Haskell is one of the places
  where Kazu's stack spends time (`crypton`).

**Q5. Connection IDs.**
- **Length and contents:** eight octets.
  - Eight is the most common length (picoquic, lsquic, HAProxy, quinn,
    Kazu).
  - The first octet holds a configuration number of 0 and space for a
    server or worker number later
    (the current draft says otherwise: step 5's plan, question 1). That is the shape QUIC-LB uses; its
    exact layout is to be read from the current draft before we fix it.
  - The other seven octets come from `RAND_bytes`, for every ID,
    including the first and a Retry's (decided, 2026-12-02).
  - **Why not a hash of the client's ID:** that was adopted from Fable's
    review and withdrawn after the requirements check. Two clients
    choosing the same ID would get the same server ID and reset token,
    and so would a client reusing its ID after a reset. RFC 9000 §10.3.2
    forbids both ("MUST NOT").
  - A Retry's source ID is random, so it always differs from the
    client's destination ID (§17.2.5.1). The client's next Initial isn't
    in the routing table, so it arrives as a new `Incoming` whose token
    carries the original ID.
  - The 56 random bits are below the 64 that RFC 9000 §8.1 asks for
    before an address may be treated as validated because the client
    used our ID. We don't take that shortcut.
- **Who makes them:** the endpoint's crypto shell makes every ID and its
  token (`EndpointShell.makeIds`; the reset key is in C). The pure
  endpoint routes each one before handing it to the connection
  (`WantIds` → `EMakeIds` → `EIdsMade` → `EGiveIds` → `LocalIds`, Q3;
  third review, part of CONCERN 1).
- **The client's original ID** stays routable, for Initial packets only,
  until the connection closes (Q3; second review ERROR 6).
- **Limits:**
  - We offer `active_connection_id_limit` 4 and issue min(peer's limit,
    4). Others offer 2 to 8, mostly 4 to 8.
  - We keep at most 4 of the peer's connection IDs; one more is
    CONNECTION_ID_LIMIT_ERROR.
  - At most 8 RETIRE_CONNECTION_ID frames wait to be sent, and one more
    closes the connection. Others allow 2 to 50 (survey §6, Attacks); the
    2024 flood, CVE-2024-22189 and others, is this queue.
- **Issuing our IDs:** once at the handshake's end, then replaced one
  for one as the peer retires them. That is no faster than the peer
  retires, so a client can't make us issue them at a high rate. lsquic
  caps issuing at 60 a minute.
- **Recommended.**

**Q6. Stateless reset.**
- **Whether:** sent, unlike quiche, lsquic, s2n-quic and neqo, which
  don't by default. A reset lets a client that sends to a connection we
  have forgotten stop at once, rather than after its idle timeout. That
  includes a connection dropped when its paths failed (Q14), lost to an
  idle-timeout race, or, with a persisted key, lost to a restart.
- **The token:** HMAC-SHA256(key, connection ID), cut to 16 octets.
  ngtcp2, msquic, HAProxy, quinn and quic-go derive their tokens this
  way.
- **The key:** from `RAND_bytes` at startup, one per process, unless a
  key file is configured.
  - **A key file** (second review ERROR 7): with a fresh key at each
    start, a restarted server's resets carry tokens the client doesn't
    hold, so the client ignores them. A key kept in a file for the
    *same* server makes resets work across a restart. That doesn't
    break RFC 9000 §10.3.2, whose concern is one key on several servers,
    or one ID on two connections, which 56 random bits make negligible.
  - Sockets per core within one process share one endpoint table, so
    they share the key safely.
  - A key configured to be shared across servers is allowed only once
    packets are routed by connection ID (QUIC-LB, later). Otherwise one
    server could reset another's connections: RFC 9000 §5.2.3 and §21.11
    (MUST).
- **Which packets get a reset:** only short-header packets for unknown
  connections; a long-header packet is dropped (RFC 9000 §10.3 makes
  this optional).
- **The size (RFC 9000 §10.3):** a reset is at least 21 octets and
  smaller than the datagram that triggered it, so the smallest trigger
  we answer is 22 octets.
  - For a trigger of 43 octets or fewer, the reset is one octet shorter
    than the trigger (a SHOULD).
  - This prevents loops between two endpoints. A client's shortest
    packet to our 8-octet IDs is 29 octets (RFC 9001 §5.4.2: header
    1 + 8 + 1, at least 3 octets of frames, the 16-octet sample), so
    every one can still get a reset. (The first draft said 27; second
    review ERROR 8.)
- **Recognising the client's resets (RFC 9000 §10.3.1)** is the
  endpoint's job, because a client's reset carries random octets where
  our ID would be, so it is exactly the datagram the endpoint can't
  route (second review ERROR 1).
  - Connections tell the endpoint the client's tokens, with the remote
    address they belong to (`PeerToken`). The endpoint keeps them by
    address, as quinn does (`endpoint.rs:1320`).
  - **A datagram the endpoint can't route:** its last 16 octets are
    compared, in constant time, with the tokens for that address. A
    match goes to the connection (`EResetDetected`, then `PeerReset`),
    which drains. The endpoint checks this before deciding to send a
    reset of its own, so a client's reset is never answered with one of
    ours.
  - **A datagram routed to a connection whose first packet won't
    decrypt:** the connection compares the last 16 octets with its own
    tokens (`PacketUndecryptable` carries them).
- **The rate:** resets and refusals share one token bucket per
  endpoint: 100 at most, refilled at 10 a second (Q8). ngtcp2 uses 100
  with 1 more a second; quinn allows 1 every 20 ms. (Since 2026-12-24
  refusals have a bucket of their own; see "As built: part 5b".)
- **Recommended.**

**Q7. Address validation and Retry.**
- **Handshakes in progress** are their own count per endpoint, from
  accepting an `Incoming` to `HandshakeDone` or closing (second review
  ERROR 9).
  - The first draft said "T4's cap, reused", but T4 built something
    else: a semaphore held around each *step* of a TLS handshake, 2 ×
    capabilities by default (`tlsMaxHandshakeSteps`,
    `hyperdrive-server/src/Hyperdrive/Server/TLS.hs:78-79`, `:129`). It
    bounds CPU spent in handshakes, not handshakes in progress.
  - That semaphore is reused as is, for the CPU, and shared by the TCP
    and QUIC listeners, since they share the CPU.
- **When to send Retry:** only under load, not always (tokio-quiche
  retries always, which costs every client a round trip). It's sent when
  either:
  - more than 100 handshakes are in progress (HAProxy's number;
    picoquic uses 64); or
  - one IPv4 address or one IPv6 /64 has more than 10 in progress.

  Above 1000 in progress, new connections are dropped. Kazu's stack
  starts Retry at 1000 in total or 100 per address. All three numbers
  are settings.
- **A setting that forces Retry** on every connection, for the interop
  runner's `retry` case and for deployments that want it.
- **The token:**
  - AES-128-GCM with a key from `RAND_bytes`, binding the client's
    address and port, the original destination connection ID and the
    time.
  - Valid for 10 s.
  - The key is replaced every few minutes, with the previous one still
    accepted, as picoquic's two key slots do.
  - An Initial with an invalid Retry token closes the connection at once
    with INVALID_TOKEN. RFC 9000 §8.1.2 says the server "SHOULD
    immediately close", since that client won't accept another Retry.

  quiche's tokens never expire, and Kazu's last two hours.
- **NEW_TOKEN** belongs with resumption and 0-RTT (later), since its use
  is letting a returning client skip validation.
- **ngtcp2's rule** of always retrying when a ClientHello spans several
  Initials is not taken. Hybrid post-quantum key exchange makes that
  every modern client. We buffer what we must instead, with a limit (Q9).
- **Recommended.**

**Q8. Version negotiation and the other stateless replies.**
- QUIC v1 only.
- **Version Negotiation** is sent only for datagrams of 1200 octets or
  more with an unknown version; HAProxy doesn't check the size. It
  includes a reserved version, as ngtcp2, picoquic, msquic, quinn, neqo,
  quic-go and Kazu's do; quiche doesn't, and the survey didn't find it
  for lsquic, HAProxy or s2n-quic.
- **Never answer a Version Negotiation packet:** a server must not
  answer one.
- **Rate limits on stateless replies: two buckets per endpoint**
  (second review CONCERN 7).
  - **Stateless resets and refusals at the cap:** 100 at most, refilled
    at 10 a second. A reset is triggered by any 22-octet datagram with an
    unknown ID, the cheapest thing an attacker can send. (Parted on
    2026-12-24: refusals have their own, 100 at most, 100 a second.)
  - **Version Negotiation and Retry:** their own bucket, 1000 at most,
    refilled at 1000 a second. They answer only datagrams of at least
    1200 octets, with something smaller, so they can't amplify. (Parted on
    2026-12-28: each has its own, of 1000 at most, 1000 a second.)
  - Separate buckets stop floods of reset triggers from starving Retry,
    which is the defence that admits real clients under load.
  - When a bucket is empty, datagrams are dropped, never answered, and
    counted (`BucketEmpty`).
- **Reflection ports (decided, 2026-12-02):** a datagram whose source
  port is below 1024 is dropped before any work, as in ngtcp2's example
  server. The ports above 1024 that are known reflectors and that a
  client may be assigned by chance are rate-limited instead of dropped:
  1900 (SSDP), 3702 (WS-Discovery), 5353 (mDNS), 5355 (LLMNR) and 11211
  (memcached), as s2n-quic does.
  - Others: picoquic and s2n-quic block lists of well-known ports
    (0, 17, 19, 53, 111, 123, 137, 138, 161, 389, 500, ...). The lists
    come from Cloudflare's "Reflections on reflections" and msquic.
  - The rule is a setting: a function from the source port to
    `Allow | Throttle | Drop`, with the rule above as its default. A
    deployment can open up a port (a NAT that maps clients to low ports,
    say) or replace the rule (the user, 2026-12-02).
  - **How it stands with the RFC (the user, 2026-12-02):** a documented
    choice under RFC 9000 §21.5.6's MAY, not a deviation. That MAY says
    endpoints may avoid sending to "specific UDP ports that are common
    targets of attacks" before an address is validated. Its "SHOULD NOT
    refuse to use an address" concerns address ranges, not ports.
    - Our range is broader than "specific ports": every port below 1024
      belongs to a system service, and a list covers only the services
      someone remembered.
    - Real clients come from high ports: operating systems assign
      32768-60999 (Linux) or 49152-65535 (Windows, macOS), and RFC 4787
      REQ-3 recommends that NATs keep a high port high.
    - A client blocked anyway falls back to HTTP/2 over TCP.
- **Recommended**, except the port rule, which is decided.

**Q9. Limits: every queue the peer can grow, and the nuisance budget.**
Each limit is a number in the settings and has a test that it holds,
plus a mutant. The proposed values, with the range others use:

| resource | proposed | others |
|---|---|---|
| connections per endpoint | 10,000 by default, the endpoint's own count. Each listener has its own limit, as T3 made it; a QUIC endpoint counts as one listener, even when sockets per core share it (third review CONCERN 6). A connection counts until `Closed`, through closing and draining. At the cap: a stateless CONNECTION_CLOSE with CONNECTION_REFUSED (picoquic's SERVER_BUSY). To be checked against QUIC's memory per idle connection, measured as for TLS. | mostly none |
| handshakes in progress, per endpoint | Retry above 100, or above 10 for one IPv4 address or IPv6 /64; dropped above 1000 (Q7). T4's semaphore on handshake steps also applies, for CPU. | Retry at 64 (picoquic) or 100 (HAProxy); caps up to 1,000,000 (lsquic) |
| handshake deadline | T4's `timeoutHandshake`, 10 s total | 10 s is common |
| datagrams buffered for keys not yet ready | 10 | 4 to 32 |
| inbox datagrams / all inboxes | 256 per connection / 64 MiB server-wide (Q3) | 256 to 4096; Kazu 64 MiB |
| CRYPTO data out of order, per level | 16 KiB, else CRYPTO_BUFFER_EXCEEDED (RFC 9000 §7.5 requires at least 4096) | 6 KiB to 128 KiB |
| out-of-order stream data | bytes: the window (Q13); pieces: 1024 per stream and 4096 per connection, else close. Without the per-connection cap, 100 streams × 1024 one-octet pieces cost about 10 MB of heap for 100 KB of data (second review CONCERN 8). CRYPTO pieces count toward the same 4096. | quinn 1024, Kazu 1024, quic-go 4096, neqo 4096, ngtcp2 4000, per stream; none in quiche, picoquic, s2n-quic |
| response data held, unsent or unacknowledged | 1 MiB per stream, 2 MiB per connection. `StreamWritable` reports room in these, so a handler waits for acknowledgements, not just for sends (second review CONCERN 2). HTTP/2's 16 KiB and 256 KiB (D6) bounded only unsent data, which QUIC can't use: it keeps data until it is acknowledged. Benchmarks may raise them for bulk transfers. | |
| ACK ranges remembered | 64 per packet-number space | 10 to 128 |
| sent packets tracked | ack-eliciting packets: bounded by the congestion window. ACK-only packets: the newest 1000 kept, older ones forgotten (they're never resent). While we send only ACKs, a PING goes out once per round trip so the client acknowledges something (RFC 9000 §13.2.4). This replaces "25,000, then close" (second review SUGGESTION 7). Step 4 (4a-i, 4c): in-flight packets (ack-eliciting or padded) by the window and a count backstop of 20,000; packets not in flight, the newest 1000, permanently. | quiche 22,000; quic-go 25,000; quinn 1000 of the ACK-only tail |
| PATH_RESPONSE waiting | one per path, a newer challenge replaces it: a recorded deviation (below) | 1 to 256 |
| peer's connection IDs / RETIRE waiting | 4 / 8 (Q5) | |
| paths | 4, with stable identifiers (Q14) | 3 to 15 |
| control frames not yet sent | 10,000, then close (HTTP/2 part 6's rule) | quic-go and Kazu 16,384 |
| streams the peer may open | 100 bidirectional; 8 unidirectional with a 4 KiB window each (HTTP/3 needs 3; the rest leave room for reserved streams, RFC 9114 §6.2, which also asks for at least 1,024 octets of credit) | bidirectional mostly 100; unidirectional 3 to 100 |

- **The PATH_RESPONSE deviation (decided, the user, 2026-12-02):**
  RFC 9000 §8.2.2 says an endpoint "MUST respond by echoing" every
  PATH_CHALLENGE. We keep one response per path and a newer challenge
  replaces it, so a replaced challenge gets no answer.
  - picoquic, msquic and lsquic do the same; quic-go's CVE-2023-49295
    and quiche's CVE-2023-6193 were unbounded queues here.
  - It is recorded as a duvet exception with this reason.
  - The rest of §8.2.2 holds: the response goes on the path the
    challenge came on, in a datagram expanded to at least 1200 octets
    unless the amplification limit forbids, and is not delayed except by
    congestion control.
- **Frames a server refuses outright,** with PROTOCOL_VIOLATION:
  - NEW_TOKEN (RFC 9000 §19.7); neqo's GHSA-56c6 panicked on it.
  - HANDSHAKE_DONE (§19.20).
  - DATAGRAM, which we don't negotiate (RFC 9221 §3).
- **The nuisance budget:** frames that cost us and do nothing are
  charged to D9's leaky bucket, as in HTTP/2. ngtcp2 calls the same idea
  "glitches". Examples:
  - STREAM frames for closed streams;
  - CRYPTO data already received, once the handshake is confirmed.
    Before that, a duplicate is the client's sign that our flight was
    lost, and we resend early (RFC 9002 §6.2.3);
  - empty STREAM frames without a fin.

  **Retired connection IDs** aren't charged (second review ERROR 10).
  - When the client retires one of our IDs, its route stays for one PTO
    and then goes (`RetireId`), so packets reordered past the
    retirement still arrive.
  - After that, a packet with the ID is unroutable, like any unknown ID.
    Any reset we send for it is harmless: a client must not check tokens
    of IDs it has retired (RFC 9000 §10.3.1).
  - The first draft cited RFC 9000 §5.1.2 for the grace period, but that
    section only says to accept IDs *until* the client retires them; the
    grace period is our choice.

  Never charged:
  - PING, which no stack limits, since it needs no state;
  - HTTP/3's reserved ("grease") streams and frames, which RFC 9114
    §6.2.3 and §7.2.8 let a client send. They are bounded by stream
    limits and by size, as CONTINUATION was in HTTP/2.
- **When the budget runs out:** H3_EXCESSIVE_LOAD once HTTP/3 is up (RFC
  9114 §8.1); before that, the transport's PROTOCOL_VIOLATION.
- **Recommended**, except the deviation, which is decided.

**Q10. Amplification and paths.**
- **The limit:** three times what was received from the path. That
  includes datagrams we could not decrypt, counted per datagram, not
  per packet, as msquic, quiche and Kazu's do.
- **Applies to:** the handshake, and every new path until it is
  validated.
- **An undecryptable datagram never changes anything** beyond that
  count. lsquic's 209× amplification (GHSA-fg6p) came from one that took
  over a path slot.
- **A path is validated** only by a PATH_RESPONSE that matches data we
  sent. msquic's CVE-2026-103577 accepted an all-zero one.
- **Recommended.**

**Q11. Loss recovery and congestion control.** RFC 9002 as written, with
these choices:
- **The RFC's constants:** initial RTT 333 ms, the 14720-octet initial
  window rule, packet threshold 3, time threshold 9/8, and persistent
  congestion. quiche and quic-go lack persistent congestion.
- **PTO backoff** doubles on each expiry, with no cap, as RFC 9002
  §6.2.1 requires ("MUST be increased"). The idle timeout (30 s) ends a
  connection long before the backoff grows large. The cap I first
  proposed copied quic-go, whose 60 s comes from TCP's RFC 8961.
- **Pacing from the start,** as a deadline the core computes; RFC 9002
  §7.7 says senders SHOULD pace. Every stack but quiche's CUBIC and
  Kazu's paces.
  - **Burst size (second review CONCERN 5):** 2 ms at the pacing rate,
    clamped to 10-256 packets, with the initial window as the floor, not
    the ceiling. This is quinn's rule (`pacing.rs:129-151`); ngtcp2's is
    similar.
  - The rule first decided capped bursts at the initial window. With
    timers of 1 ms precision that limits a connection to about 14.7
    MB/s (118 Mbit/s), slower in bulk than Kazu's stack, which doesn't
    pace. RFC 9002 §7.7 allows more: "A sender with knowledge that the
    network path to the receiver can absorb larger bursts MAY use a
    higher limit."
- **Optimistic ACKs:**
  - Packet numbers are skipped at random, exponentially spaced as in
    quinn.
  - An ACK of a skipped number, or of one above the largest sent, is a
    PROTOCOL_VIOLATION.

  quiche's CVE-2025-4820 and CVE-2025-4821 were these. Kazu's stack only
  does the second check.
- **When we acknowledge:**
  - Initial and Handshake packets at once (RFC 9000 §13.2.1).
  - Application data after every second ack-eliciting packet, at once on
    reordering, and otherwise when a 20 ms timer fires. We advertise
    max_ack_delay 25 ms, leaving 5 ms for a late timer (RFC 9000 §18.2;
    HAProxy does the same).
  - **The 5 ms may not be enough** (second review CONCERN 9). GHC wakes
    an owner by putting it on its capability's run queue; behind a busy
    handler it waits for the context switch, every 20 ms by default
    (`-C`). How late the timer really fires is measured under the
    benchmark load in step 8, and `max_ack_delay` or `-C` set from that.

  This is the consensus; s2n-quic acknowledges every tenth, and quiche
  on every send.
- **ACK_FREQUENCY** is not supported in the first version. Every stack
  that accepts it leaves the requested delay unbounded.
- **Received packet numbers** are kept as ranges, never as a set of
  single numbers (Kazu's `IntSet`).
- **Checking a received ACK** walks the sent packets once, never
  comparing each range with each packet (Kazu's O(sent × ranges)).
- **The `Congestion` interface** is the first thing designed: a record
  of functions over a state, so CUBIC drops in later. quinn's
  `Controller` trait is the model.
- **Recommended.**

**Q12. Datagram size.**
- **Sending:** 1200 octets until the handshake is confirmed. Then
  probes of a fixed list, the largest first, up to Ethernet's maximum:
  1472 octets of UDP payload over IPv4, 1452 over IPv6. Each probe is a
  PING with PADDING. This is ngtcp2's method: a list rather than a
  binary search, simple to test.
- **Errors:** a probe the kernel refuses with `EMSGSIZE` comes back as
  `SendFailed`, and that size is marked as failed.
- **The don't-fragment bit:** set with `IP_PMTUDISC_PROBE`, through both
  `IP_MTU_DISCOVER` and `IPV6_MTU_DISCOVER` on the dual-stack socket, so
  a forged ICMP message cannot shrink our size (quic-go's
  CVE-2024-53259).
- **Receiving:** `max_udp_payload_size` says what our receive buffers
  hold (RFC 9000 §18.2: the largest UDP payload "the endpoint is
  willing to receive"), so it is decided with the endpoint's buffers.
  (Changed 2026-12-08; this first said to advertise 1472 and receive
  into 2048-octet buffers.)
  - Until then it is not sent, and its default, 65527, is true: the
    shell grows its receive buffer to the datagram, and the interop
    driver reads 64 KiB.
  - With fixed buffers, it is set at or below their size, so nothing
    is cut short.
  - With 64 KiB buffers, as receive offload needs, it stays unsent.
  - Little rides on it: a peer sends larger datagrams only after a
    probe of that size is acknowledged, and a probe cut short fails to
    decrypt and is not. Advertised to match the buffers, it saves the
    peer its probes.
- At 1452 a packet carries about a third more stream data than Kazu's
  1040.
- **Recommended.**

**Q13. Flow control and transport parameters.**
- **Credit:** given back as the handler reads (`StreamConsumed`, D6's
  rule).
- **Windows:**
  - 1 MiB for the connection and 1 MiB for each request stream, as
    HTTP/2's (D6).
    - The per-stream window decides upload speed. Memory is bounded by
      the connection's window either way.
    - The 256 KiB first proposed was Kazu's value.
  - 4 KiB for each unidirectional stream (Q9).
  - Others use 64 KiB to 3.75 MB for a stream and 768 KiB to unlimited
    for the connection.
  - No automatic tuning at first. Six stacks tune and five don't;
    tuning is a measured change for later.
- **Other transport parameters:**
  - idle timeout 30 s (the consensus);
  - `max_ack_delay` 25 ms, `ack_delay_exponent` 3;
  - streams as in Q9.
- **`disable_active_migration` (decided, the user, 2026-12-02: not
  sent).** I first proposed sending it, to
  stand for "the required minimum". Fable pointed out, with the RFC
  text, that it reduces none of the server's duties:
  - path validation (§9);
  - validating the old path too (§9.3.3);
  - following NAT rebinding.

  All it does is ask clients not to move on purpose, for instance a
  phone going from Wi-Fi to mobile data, while we'd have built almost
  all the machinery anyway.

  **Recommended: don't send it.** Full client migration would then be
  supported from the start, at little extra cost. This changes a default
  the user accepted on 2026-12-01, so it is the user's call.
- **Recommended**, except `disable_active_migration`, which is decided.
- **As built (2026-12-08):** `defaultConnSettings` carries all of these:
  idle 30 s, 1 MiB for the connection and each stream the client opens,
  4 KiB for each unidirectional stream, 100 and 8 streams. Until then
  only the interop driver set the windows and stream counts, and the
  core's defaults were the RFC's 0, which let a client open no stream
  (coverage audit Q-3). The interop driver's `q13` is now the core's
  default, still checked against aioquic's decoding.

**Q13a. Idle and slow clients.**
- **What restarts the idle timer (RFC 9000 §10.1):**
  - any packet from the client that is received and processed
    successfully;
  - sending an ack-eliciting packet, when no other has been sent since
    the last packet received.

  Kazu's stack does the same. The first proposal, "only ack-eliciting
  packets", would have timed out a download in which the client only
  sends ACKs.
- **The idle timeout used** is the smaller of ours and the client's, and
  at least three PTOs (§10.1).
- **Requests are covered by the HTTP/2 rules, applied to HTTP/3:** a
  minimum rate per stream, the idle timer per stream, and the handler
  grace.
  - For a response the client reads slowly, progress is the data the
    client has *acknowledged*, which the core reports with
    `StreamAcknowledged`. In HTTP/2 it came from WINDOW_UPDATE inside
    the core (second review CONCERN 2).
  - HTTP/3's step takes the time, like every step, for these timers.
- Only lsquic (a 60 s no-progress timer), HAProxy and Kazu's have
  application-level timers against slowloris; quic-go's are off by
  default.
- **Recommended.**

**Q14. NAT rebinding and address changes.**
- **Before the handshake is confirmed,** packets from any other address
  are dropped, without a reset (second review CONCERN 11). RFC 9000 §9:
  "An endpoint MUST NOT initiate connection migration before the
  handshake is confirmed". Initial protection authenticates nothing, so
  anyone who sees the ID could otherwise move the connection. quinn
  drops the same way (`connection/mod.rs:2294`).
- **When we switch:** an authenticated non-probing packet with the
  largest packet number so far, from a new address, makes that address
  the path we send on at once, within three times what it sent. Each
  switch and each revert is reported (`PathActive`).
  - We validate the new path at once, and go back to the old one if
    that fails.
  - We also send a PATH_CHALLENGE on the previously active path, as
    RFC 9000 §9.3.3 requires ("endpoints MUST validate the previously
    active path"). This defends against an attacker who forwards the
    client's packets from a spoofed address. picoquic challenges the old
    tuple the same way.
- **What others do:** quinn and Kazu's switch at once and revert on
  failure, as we do; quiche and neqo switch before validating; lsquic
  and quic-go switch only after validating.
- **Congestion state:** kept when only the port changed, which is NAT
  rebinding, as ngtcp2, picoquic and lsquic do. It's reset when the IP
  address changed.
- **Path slots:** 4, each with a stable identifier, never an index into
  an array that shifts. msquic's path advisories (CVE-2026-62815,
  CVE-2026-105512) were in array bookkeeping.
  - A new address takes the oldest unvalidated slot. If all 4 are
    validated, it takes the least recently used one that isn't active
    (second review SUGGESTION 13).
- **Connection IDs on a new path:** we use a spare client ID if there is
  one. Otherwise we keep the current one, which RFC 9000 §9.5 allows
  when the client's packets arrive with the same destination ID, as in
  NAT rebinding.
- **The application's view:** each request's `contextPeer` is the
  connection's current validated address when its head was complete
  ("Missing decisions", 16). The driver computes it from `PathActive`
  and `PathValidated` (second review ERROR 3).
- **Recommended.**

**Q15. Timers in the driver.** The core asks for one deadline per
connection, with millisecond precision; recovery needs 1 ms, as everyone
but Kazu uses. The HTTP/2 driver's ticker is too coarse for this.
Options:
- **(a)** GHC's timer manager, with one `registerTimeout` per owner.
  It's simple, but the handoff records the timer manager as a bottleneck
  at a few hundred thousand events a second.
- **(b)** A timer wheel with 1 ms slots in one thread per capability. It
  wakes owners through their `MVar` as the ticker does now. msquic uses
  a timer wheel per worker.

**Decided (the user, 2026-12-02): both, measured.** (a) first, as the
baseline, since it is a few lines; then (b), timed against it with the
user's go-ahead. (b) is kept only if it measures better.
- **Re-arming (a):** QUIC moves its deadline on almost every step (the
  PTO on each send, ACK delay, pacing). (a) registers a new timeout
  only when the deadline moves *earlier*; when one fires, the owner
  computes the deadline again and re-arms. This keeps (a) from
  distorting the step-8 comparison before (b) exists (second review
  SUGGESTION 10).
- **Two deadlines:** the owner waits for the earlier of the QUIC core's
  and HTTP/3's (`Deadline`, `H3Deadline`).
- **Changed (the user, 2026-12-29):** (a) is over a timer queue of our own,
  not GHC's, which can stop for seconds: "The timers", in step 6. (b) is
  still to be measured against it.

**Q16. UDP I/O in the first version.**
- **The socket:** one dual-stack socket (`IPV6_V6ONLY` off) per listening
  address, with `IP_PKTINFO`/`IPV6_RECVPKTINFO`, so that replies leave
  from the address the client used. The local address travels in
  `PathInfo`.
- **System calls:** `recvmsg` and `sendmsg`, one datagram each, through
  our own small C binding beside the shim, so that `IP_PKTINFO`,
  `MSG_TRUNC` and later `UDP_SEGMENT` are under our control.
- **Shaped for GSO:** the core's `Transmit` is a list of datagrams for
  one path, all but the last of one size. That is GSO's rule: the last
  segment may be shorter (second review SUGGESTION 1). Batching later
  changes the driver only.
- **What `Sent` means** (second review CONCERN 2): how many datagrams of
  the last `Transmit` the socket took. The rest count as lost, with no
  congestion response. On `EAGAIN` the owner waits with
  `threadWaitWrite` on the shared socket.
- **Buffers:** pinned, from a pool, with no copy between the socket and
  the protection call.
- **Socket buffers** (second review CONCERN 10): we ask for 7 MiB each
  way (`SO_RCVBUF`, `SO_SNDBUF`), as quic-go does, trying
  `SO_RCVBUFFORCE` when privileged, and log what we got.
  - Linux's default, about 208 KiB, holds about a hundred datagrams. A
    burst beyond that is loss the congestion controller pays for, and in
    a benchmark it looks like a slow server.
- **Addresses:** IPv4-mapped IPv6 addresses are unmapped as they arrive,
  before the port rule, the per-/64 counts and "only the port changed"
  compare them.
- **Recommended.**

**Q17. HTTP/3 and QPACK.**
- **QPACK:** static-only at first. We advertise `QPACK_MAX_TABLE_CAPACITY`
  0 and `QPACK_BLOCKED_STREAMS` 0, as quiche, HAProxy, quic-go and h3 do.
  - The encoder uses the static table and literals, with Huffman when
    it is shorter.
  - With capacity 0, any instruction on the client's encoder stream is
    QPACK_ENCODER_STREAM_ERROR, and a field section with a Required
    Insert Count other than 0 is QPACK_DECOMPRESSION_FAILED (RFC 9204
    §3.2.3).
  - A dynamic table, nghttp3's conservative policy at 4 KiB, is a
    measured change for later. Kazu's encoder uses one, so the
    comparison will show what it is worth.
  - The test corpus is QIF, QPACK's interop format, which plays the role
    hpack-test-case played for HPACK.
- **Field sections:** we send `SETTINGS_MAX_FIELD_SECTION_SIZE`
  (proposed: the HTTP/1.1 and HTTP/2 head limit), and enforce it on the
  decoded size as we decode. Nothing is allocated from a length the peer
  declares. quic-go's CVE-2025-64702 and CVE-2026-40898 and quiche's
  CVE-2026-12523 were these. D9's 100-field limit applies as in HTTP/2.
- **GOAWAY:** two phases, as D10's HTTP/2 shutdown has. First 2^62−4,
  then, a round trip later, the first unprocessed stream. Only nghttp3
  and Kazu's do this; the rest send one GOAWAY. lsquic's carries the
  highest identifier received, which RFC 9114 §5.2 would count as not
  processed.
  - **"A round trip later":** HTTP/3 asks the QUIC core for an
    ack-eliciting PING (`Probe`) with the first GOAWAY, and sends the
    second when it's acknowledged (`ProbeAcked`). `Probe` is built
    (step 2, part 3.3c) without its argument; the argument and
    `ProbeAcked` come with step 4's loss recovery. This is the analogue
    of HTTP/2's GOAWAY + PING. Kazu waits one PTO instead.
- **Cancellation:**
  - A handler that fails after its response started: `RESET_STREAM`
    with H3_REQUEST_CANCELLED. RFC 9114 §4.1.1 says a server that
    "abandons a response after partial processing ... SHOULD abort its
    response stream with the error code H3_REQUEST_CANCELLED".
  - A request refused before any processing: H3_REQUEST_REJECTED, which
    RFC 9114 §4.1.1 forbids for requests partly processed.
  - A response complete before the request was read: `STOP_SENDING`
    with H3_NO_ERROR (RFC 9114 §4.1).
  - A client's reset or STOP_SENDING becomes `RequestAborted`, as in
    HTTP/2.
- **Unknown and reserved streams and frames:**
  - A unidirectional stream of an unknown or reserved type gets
    `STOP_SENDING` with H3_STREAM_CREATION_ERROR (the consensus).
  - Unknown and reserved ("grease") frames are skipped. This doesn't
    include HTTP/2's frame types and settings, which RFC 9114 also calls
    reserved; receiving those is an error.
  - Neither is charged to the nuisance budget (Q9); both are bounded by
    stream limits and by size.
- **The control stream:** exactly one; SETTINGS first and once; frame
  sizes checked before anything is buffered. Our SETTINGS go out
  without waiting for the handshake to be confirmed (RFC 9114 §7.2.4.2).
- **Priorities:** RFC 9218 with the scheduler shared with HTTP/2.
  PRIORITY_UPDATE is supported, as in quiche, nghttp3, lsquic and
  quic-go.
  - The scheduler runs in the QUIC core, which chooses whose data goes
    into each packet, as in quiche and quic-go (RFC 9000 §2.3).
  - HTTP/3's `step` passes each stream's priority down with
    `StreamPriority`.
- **Recommended.**

**Q18. Tests and assurance.**
- **duvet** for RFCs 9000, 9001, 9002, 9114, 9204 and 8999 (QUIC's
  invariants), with exceptions for:
  - client-only requirements;
  - the features left out (0-RTT, v2, DATAGRAM, NEW_TOKEN, and
    preferred_address, which a server need not offer);
  - the recorded deviation, Q9's PATH_RESPONSE, and Q8's documented
    port choice;
  - AWS-LC's answer to a ClientHello with a non-empty legacy_session_id:
    an illegal_parameter alert, which becomes error 0x012f where RFC
    9001 §8.4 suggests PROTOCOL_VIOLATION. The connection is refused
    either way.
- **A simulated network:** a client core and our core joined by a link
  with loss, reordering, duplication, delay and a bandwidth limit, all
  seeded.
  - This is quinn's `Pair` harness and neqo's and picoquic's simulators;
    Q2 makes it possible.
  - Properties: every stream's data arrives exactly once, flow control
    is never exceeded, the amplification limit is never exceeded, and
    recovery matches RFC 9002's pseudocode run beside it.
- **Named attack cases**, as the HTTP/1.1 smuggling suite has, one for
  each attack in the survey's table:
  - CID and retire floods, PATH_CHALLENGE floods;
  - optimistic ACKs, ACK-range floods;
  - fragmentation, CRYPTO floods;
  - amplification through each path, reset loops;
  - Version Negotiation, forged key-phase flips;
  - QPACK bombs, control-stream abuse, slowloris.
- **Mutants** for every check.
- **Outside checks:**
  - the quic-interop-runner's test cases against our server. They use
    HTTP/0.9 for file transfers except the `http3` case, so step 6 has a
    small HTTP/0.9 responder over QUIC streams, used only in tests.
    - The cases we expect to fail are listed with reasons, as
      `scripts/h2spec-expected.txt` does for h2spec (second review
      CONCERN 13).
    - Expected to fail: `connectionmigration` (needs preferred_address),
      `resumption` and `zerortt` (no tickets), `v2`, and `ecn`.
    - `chacha20` needs a way to restrict the server's TLS 1.3 suites;
      whether AWS-LC allows it is checked in step 6;
  - h3spec, Kazu's conformance tool, run as an outside program, not a
    dependency;
  - curl and browsers by hand.
- **A differential test** of frames and transport parameters against
  ngtcp2 through a shim, as for nghttp2. Later, and the user's call.
- **Recommended.**

**Q19. Benchmarks.**
- **Against:** Kazu's `http3` server, and quiche through tokio-quiche
  (decided, the user, 2026-12-02). tokio-quiche is Cloudflare's
  production stack and uses every core, as we do with `-N8`, so requests
  a second compare like with like. ngtcp2's example server is
  single-threaded; it may be added later as a reference for CPU time a
  request.
- **Matching tokio-quiche to us** (second review CONCERN 14):
  - Retry off (it retries every connection by default).
  - Its windows and idle timeout set to ours (its defaults are 10 MB
    for the connection, 1 MB per stream, 56 s).
  - **Pacing can't simply be matched.** Its default CUBIC doesn't pace
    (`get_packet_send_time` returns `now`, quiche
    `recovery/congestion/recovery.rs:668-670`). Its pacing needs the
    `gcongestion` feature, `SO_TXTIME`, and an `fq` or `etf` qdisc on the
    interface.
  - So each comparison runs twice: with our pacing on and with it off.
    The report states the exact tokio-quiche build, features and qdisc.
- **Load:** h2load's HTTP/3 mode. The flake's nixpkgs builds nghttp2
  with HTTP/3 (`enableHttp3`, checked by Fable).
- **Measured:** requests a second, user and kernel time a request, and
  bulk throughput.
- **Timings wait for the user's go-ahead**, as always.
- **Recommended**, except the second server, which is decided.

## Missing decisions (from Fable's review)

Each needs settling before the step that builds it. The recommendation
follows each.

1. **Validating transport parameters (step 1).**
   - RFC 9000 §7.3, §7.4 and §18.2 require it: ranges, required and
     forbidden parameters, values matching the connection IDs actually
     used, and duplicates refused.
   - msquic's two decoding CVEs and quinn's CVE-2026-31812 were here.
   - Recommended: all of it, as TRANSPORT_PARAMETER_ERROR, with a
     mutant for each check.
2. **MAX_STREAMS policy.** QUIC's stream limit is cumulative; credit
   returns as we send MAX_STREAMS.
   - Recommended: a bidirectional stream's credit returns when its
     handler has returned and both directions are closed. That matches
     HTTP/2's rule that a stream's slot is held until its handler
     returns (D5), so 100 stays the limit on concurrent requests.
   - The QUIC core knows nothing of handlers, so HTTP/3 tells it with
     `StreamRelease` when the handler returns. The core sends
     MAX_STREAMS only for released streams (second review ERROR 2).
   - Every peer-initiated stream gets `StreamRelease` exactly once.
     Normally that's when its handler returns. A stream HTTP/3 refuses
     or abandons before any handler runs gets it at that point.
     Otherwise 100 refused streams would use up the connection's credit
     for good (third review CONCERN 2).
     Returning credit when both directions close would let a client
     reset streams faster than its handlers end: HTTP/2's rapid reset
     again.
   - Unidirectional credit returns when such a stream ends, normally or
     by the client's reset. That covers a reserved stream we answered
     with STOP_SENDING, so a client that greases generously doesn't run
     out (second review SUGGESTION 8).
3. **Stream state errors as a table**, as for HTTP/2's Section 5.1 model:
   STREAM_STATE_ERROR, FINAL_SIZE_ERROR, FLOW_CONTROL_ERROR and
   FRAME_ENCODING_ERROR, and what the handler sees for each.
   Recommended: a model test like `test/StateTests.hs`.
4. **The handshake's failure paths.**
   - An invalid Retry token gets INVALID_TOKEN (Q7).
   - No ALPN, or a missing `quic_transport_parameters` extension, ends
     the handshake with an error.
   - TLS alerts map to 0x0100 + the alert (RFC 9001 §4.8).
   - The handshake deadline closes the connection.

   Recommended as the RFC says, in step 2.
5. **Idle timeout arithmetic:** in Q13a.
6. **When we start a key update:** in Q4. Recommended: at three quarters
   of the confidentiality limit, never sooner than RFC 9001 §6.5 allows.
7. **HTTP/3's error-code map** for D10's cases and the budget: in Q17
   and Q9.
8. **Server push:** none, as D7 decided for HTTP/2.
   - The largest MAX_PUSH_ID received is kept, and a smaller one is
     H3_ID_ERROR (RFC 9114 §7.2.7, MUST).
   - Every CANCEL_PUSH is H3_ID_ERROR: a server that never promises a
     push has allowed no push ID to be cancelled (RFC 9114 §7.2.3, MUST).
     The first draft accepted those within the client's limit; the
     requirements check found it.
9. **QPACK with capacity 0:** in Q17. Whether to open our own encoder
   and decoder streams at all is left to step 7. RFC 9204 doesn't
   require it when no dynamic table is used; what clients do with a
   server that doesn't is to be checked then.
10. **Discovery:** how browsers find the UDP port.
    - An `Alt-Svc` field on the HTTP/1.1 and HTTP/2 listeners, and the
      `HTTPS` DNS record for deployments.
    - The handoff's per-site dispatcher assumed a UDP port per site.

    Recommended: `Alt-Svc` derived from the QUIC listener actually
    bound in the same server and still running, not a setting that could
    name a port that failed to bind or has shut down. Browsers mark a
    broken alternative and delay using it (second review SUGGESTION 18).
11. **Session tickets under QUIC:** none, as for TCP (T7), until the
    resumption decision.
12. **The spin bit** (RFC 9000 §17.4). It lets observers on the path
    measure the connection's round-trip time. Recommended: disabled, as
    the RFC allows; whether to enable it is a privacy choice for later.
13. **Buffer ownership at the stream boundary:** in Q3 (copied out).
14. **Logging: qlog or not.** Every interop debugging session uses it,
    but ngtcp2's two CVEs were in its qlog writer. Recommended: a
    bounded qlog output from the driver, off by default, built in step 6
    when the interop runner needs it.
15. **A closing connection and the cap:** counted until `Closed` (Q9).
16. **What `contextPeer` means under migration (decided, the user,
    2026-12-02: (b)).** `Context`
    already has `contextPeer :: SockAddr`. Over TCP it never changes;
    under QUIC the client's address can. Options:
    - (a) the address the connection was opened from, as Kazu's `http3`
      (`Context.hs:155-156`) and quic-go's `RemoteAddrContextKey`
      (`http3/server.go:476`) do;
    - (b) for each request, the address of the connection's current
      validated path when the request's head was complete;
    - (c) both, which needs a new field.

    No public API change is needed for (a) or (b).
    Recommended: (b). Applications use the address for logs, rate
    limits, geolocation and address-based access rules, and each wants
    where the request came from, not where the connection started.
    Only a validated address is given, so a packet from a path still
    being checked never decides it.

## Decided after checking every requirement (2026-12-02)

Every requirement duvet extracts from RFC 8999, 9000, 9001, 9002, 9114
and 9204 (1,013) was classified against this note: covered by a
decision, mechanical, client-only, for intermediaries or registries, an
excluded feature, a deviation, a gap or a conflict.
- **Coverage:** every requirement has one verdict.
- **Blind check:** a second classification of a random sample of 65,
  made without seeing the first, agreed on 62. The three differences
  were "mechanical" against "covered", and no mechanical or client-only
  verdict in the sample hid a gap.
- **Findings:** 53 gaps and 6 conflicts, which came to the conflicts
  fixed above (Q5's connection ID, Q8's port rule, the AWS-LC
  exception, server push) and the resolutions below. All were approved
  by the user on 2026-12-02.
- **Where the details are:** the tables and the full list are in
  `~/src/quic-survey/requirements/`. The tables become the list of
  duvet exceptions and the checklist for each step.

**Keys and the handshake**
- **A stalled key update (RFC 9001 §6.6):** we start an update at 3/4
  of the confidentiality limit. If none has completed by 7/8, we close
  with AEAD_LIMIT_REACHED. We never seal past the limit.
- **A peer that updates keys twice without waiting, or acknowledges
  new-key packets under old keys (§6.2):** KEY_UPDATE_ERROR.
- **An Initial whose contents fail partway (RFC 9000 §5.2):** a
  connection error. TLS state in the shim can't be reverted.
- **Errors in Initial packets, which can't be authenticated (§10.2.3,
  §11.1, §14.1):** the packet is discarded, so whoever can forge an
  Initial can't end a handshake. The handshake deadline ends it if
  nothing valid follows. The exception is an invalid Retry token (Q7).
  - This agrees with the rule above only because every frame of a
    packet is decoded and checked before any is acted on. A malformed
    frame after a CRYPTO frame then discards the whole packet before TLS
    sees anything. What can still fail partway is TLS's own verdict on
    CRYPTO octets, and that is a connection error (second review
    CONCERN 12).
- **Tokens (§8.1.1, §8.1.3):** the first octet gives the token's type.
  A Retry token that fails is INVALID_TOKEN; any other token we can't
  open counts as no token, and the address is unvalidated.
- **A duplicate Initial from the client (RFC 9002 §6.2.3):** we resend
  unacknowledged CRYPTO data early, within the amplification limit.

**Recovery, pacing, sizes**
- **Probes:** two probe datagrams per PTO when the amplification limit
  allows, else one (RFC 9002 §6.2.4).
- **The pacer (RFC 9002 §7.7):** rate 1.25 × congestion window /
  smoothed RTT. Bursts are as in Q11 (2 ms of the rate, 10-256 packets,
  never below the initial window), corrected after the second review. A
  GSO batch is never larger than one burst.
- **A failed 1200-octet datagram on a path (RFC 9000 §14.2):** only
  probes and CONNECTION_CLOSE are sent there, and the path is abandoned.
- **Datagram size:** a property of the path. A new path starts at 1200
  and is probed again after validation.

**Paths**
- **Path validation (§8.2.1, §8.2.4, §9.4; and see "To decide with path
  validation", at the end):** PATH_CHALLENGE is resent at
  each PTO of the path. It is abandoned after 3 × max(current PTO, new
  path's PTO).
- **Probing-only packets from a new address (§9.2):** the address gets
  one of the 4 path entries (the oldest unvalidated is evicted), so its
  amplification limit is kept. We answer its challenges there, and
  challenge it ourselves only when a non-probing packet moves the
  connection.
- **No validated path left (§10):** the state is dropped silently.
- **A non-matching PATH_RESPONSE (§19.18):** ignored. Late answers to
  replaced challenges are expected under Q9.
- **Moving to a special address (§21.5.6):** refused when the move is
  from a non-loopback address to loopback, unspecified, multicast or
  broadcast. Client IDs with suspicious patterns aren't retired.
- **IPv6 flow labels (§9.7):** the driver sets each path's from a keyed
  hash of its addresses, unless step 6 finds that Linux already does so
  for unconnected UDP sockets.

**Connection IDs and closing**
- **Violations by the client, all PROTOCOL_VIOLATION:**
  - duplicate reset tokens (§10.3.2);
  - a NEW_CONNECTION_ID that repeats an ID with a different token or
    sequence (§19.15);
  - a RETIRE_CONNECTION_ID for the ID its own packet used (§19.16).
- **The spin bit, disabled:** random per connection ID (§17.4). (Built
  2026-12-08; see "The spin bit, random".)
- **The closing state (§10.2.1, §10.2.2):**
  - Read keys are kept, so the client's CONNECTION_CLOSE moves us to
    draining.
  - Packets are answered with our CONNECTION_CLOSE after 1, 2, 4, 8, ...
    of them.
  - The 3× limit holds on unvalidated paths.

**Streams and HTTP/3**
- **The client's STOP_SENDING (§3.5):** the core sends RESET_STREAM
  with the client's code and reports `StreamStopSending`. The handler
  sees `RequestAborted`.
- **A request stream that ends early (RFC 9114 §4.1):**
  - before a complete HEADERS: H3_REQUEST_INCOMPLETE;
  - inside a frame: H3_FRAME_ERROR;
  - short of its content-length: malformed, H3_MESSAGE_ERROR.
- **Cancelling or rejecting while the request is still arriving
  (§4.1.1):** RESET_STREAM and STOP_SENDING, with the same code.
- **A response head larger than the client's
  SETTINGS_MAX_FIELD_SECTION_SIZE (§4.2.2):**
  - a head is replaced by a minimal 500, if nothing has been sent yet;
  - trailers reset the stream with H3_REQUEST_CANCELLED.
- **Duplicate SETTINGS identifiers (§7.2.4):** H3_SETTINGS_ERROR.
- **Grease we send (§7.2.4.1, §8.1):**
  - one reserved setting with a random identifier and value;
  - where we would send H3_NO_ERROR, a reserved code instead, at
    random with a small fixed probability.
- **Oversized field sections (RFC 9204 §7.4):**
  - larger than our SETTINGS_MAX_FIELD_SECTION_SIZE: a 431;
  - a breach of QPACK's own limits: the stream error
    QPACK_DECOMPRESSION_FAILED.

  Confirmed against RFC 9204's text in step 7.

**Deployment notes**
- **Ingress filtering (RFC 9000 §21.5):** advice to network operators,
  added beside the notes on key files and core dumps.

## Operations and failure modes (second review)

- **The listener's life cycle** (CONCERN 15). Today `startServer`
  counts connections in a `TVar` (`live`) and shuts down in stages:
  `beginShutdown`, a grace period, `endShutdownGrace`, then kills
  (`hyperdrive-server/src/Hyperdrive/Server.hs:82`, `:120-141`). For
  QUIC:
  - Owners join the same `live` count and the same `Timers`, so they get
    both shutdown wake-ups, and `withServer` waits for them.
  - The dispatcher outlives every owner, since owners need it to receive
    their packets during the grace period.
  - During shutdown the endpoint refuses new connections
    (`EShutdown`: CONNECTION_REFUSED within the reply bucket, else drop).
  - An owner that dies, from a core bug or an exception from the shim,
    posts `ConnClosed` in a `finally`, so its routes, reset tokens and
    counts go. Otherwise the dispatcher would keep filling a dead inbox
    with pooled buffers.
  - If the dispatcher dies, the QUIC listener fails loudly, through
    `settingsOnException`, rather than going quietly deaf.
- **Counters for every silent drop** (CONCERN 16). Each `DropCause`
  (port rule, throttled port, empty bucket, full inbox, buffer budget,
  unparseable, short unknown version, no connection, shutdown) has a
  counter per capability, summed when read, and readable through a hook
  in `Settings`.
  - When a user reports "HTTP/3 doesn't work, it falls back to TCP",
    these say why; qlog is per connection and off by default.
- **Certificates:** TCP's and QUIC's TLS configurations
  (`hd_tls_config_new(server, quic, ...)`) are loaded and reloaded
  together, so the two listeners never present different certificates.
- **Deployment notes** (SUGGESTION 19):
  - **Restarts:** a new process bound with `SO_REUSEPORT` beside the
    old one splits existing QUIC flows between the two by 4-tuple hash,
    unlike TCP's accepted sockets. Until sockets are handed over, the
    supported restart is "stop, then start". With a persisted reset key
    (Q6), clients of the old process are reset promptly.
  - **Sizing:** each listener has its own connection limit (T3), and
    browsers keep a TCP connection while using QUIC, so a host with both
    listeners should be sized for about twice its clients.
  - **UDP has to be let through** a firewall on the port of the TLS listener. Behind a port mapping,
    `altSvcPort` has to name the port outside: otherwise browsers try the wrong one, fail, and
    stay with TCP, and nothing shows it.

## The interface, checked

Every behaviour the note promises, as a flow through
`docs/quic-interface.hs`: who produces each message and who consumes
it.
- The second review found five promises with no constructor.
- The third review found five flows with no producer or consumer, though
  everything type-checked. Type-checking can't show that a value is ever
  made.
- So each row here is a flow test in `spike/quic-flows/Flows.hs`
  (2026-12-03), run through the real wiring with the endpoint, the core
  and HTTP/3 stubbed. Run it with `nix develop -c runghc
  -ispike/quic-flows spike/quic-flows/Flows.hs`. It has two mechanical
  checks:
  - Every output is consumed by a `case` with no catch-all under
    `-Werror`, so an output nobody handles doesn't compile.
  - Every input constructor must be delivered by the glue in some
    scenario, or the run fails.
- Both checks were themselves tested with a mutant each: an extra output
  (compile error) and an extra input (reported).
- Writing the glue found one more gap: opening a token needs the
  client's address, which `EOpenToken` didn't carry.
- All 6 scenarios and their 27 checks pass, and every input constructor
  is delivered.
- **Replaced in part 5c (2026-12-24)** by the real shells, and the spike
  removed: see "As built: part 5c". The table below keeps the design's
  names; `EndpointShell.makeIds`, `openToken` and `buildReply` are now
  inside `Hyperdrive.QUIC.Shell.Endpoint`, and `ESend` comes out as
  `Reply`. HTTP/3's rows have no code yet and no check until step 7.

All three steps (`step`, `endpointStep`, `h3Step`) take the time
first.

| behaviour | flow (producer → consumer) |
|---|---|
| a new connection (Q2, Q7) | dispatcher: `EDatagram` → `endpointStep` (`admit` with `AdmissionSettings` and `AdmissionState`) → `EMakeIds` → `EndpointShell.makeIds` → `EIdsMade` → `EAccepted NewConn` → driver forks the owner: the shell's `newServer` (`newConn`, `ourTransportParameters` into TLS, `InitialKeys` → `Tls [TlsKeys ...]`), then `receive` of the first datagram |
| a datagram for a connection (Q3) | `EDatagram` → `ERoute` → owner's inbox → the shell's `receive`: `DatagramArrived PathInfo size`, then for each packet `admitPacket` (`Unmask KeyId`, `Buffer` → `PacketBuffered`, `Refuse` → `PacketDropped`), header protection removed, `planOpen` (`OpenWith KeyId Opening` or `DropPacket` → `PacketDropped`), the AEAD, then `PacketOpened` or `PacketUndecryptable`; a Retry with a good tag → `RetryReceived`; parser discards → `PacketDropped`; each packet's outputs performed before the next |
| early 1-RTT packets (Q9) | `Buffer` → `PacketBuffered PathInfo Time copy` → (keys in, handshake complete) `Replay` → the shell admits each again once the datagram being read is done |
| amplification credit (Q10) | `DatagramArrived PathInfo size` counts for a path the core already has; a new address gets a path only after an authenticated packet (`PathNew`) |
| sealing, coalescing, GSO batches (Q4, Q16) | `Transmit PathId [OutDatagram]` → the shell seals each packet (AEAD, then header protection), joined in order → the entry point's `Sent` datagrams → driver `sendmsg` → `Sent` or `SendFailed`; a step's `KeysDiscard` after its `Transmit` |
| the TLS handshake (Q2) | `TlsProvide` → the shell's TLS → `Tls [TlsEvent]` (keys as `KeyId`s, then send octets, then ALPN and the peer's parameters; or an alert, or `TlsFailed`) |
| key update and limits (Q4) | `DeriveNextKeys k` → the shell → `KeysDerived old new`; `KeysDiscard k` → the shell frees them; `PacketUndecryptable` counts toward the integrity limit; the core chooses keys in `admitPacket`, `planOpen` and `OutPacket.outKey` |
| HANDSHAKE_DONE, confirmation (Q4) | `HandshakeConfirmed` → the shell frees TLS (at a server); `ToEndpoint HandshakeCompleted` → handshake count |
| time, one deadline (Q2, Q15) | dispatcher stamps `Time` → every step; `Deadline` and `H3Deadline` → owner waits for the earlier → `Timeout`, `H3Tick` |
| randomness (Q2) | `entropyWanted` → the shell's `RAND_bytes` → `Entropy` (not built yet); HTTP/3: `H3Entropy`; IDs: `EndpointShell.makeIds` |
| our IDs, routed before announced (Q3, Q5) | `ToEndpoint (WantIds n)` → dispatcher's inbox (wakes it) → `EMakeIds` → `makeIds` → `EIdsMade` (routes inserted) → `EGiveIds` → owner's inbox → `LocalIds` |
| retiring an ID one PTO later (Q9) | `ToEndpoint (RetireId cid)` → route removed |
| the client's original ID routed until close (Q3) | inserted with `EAccepted` (keyed by address and ID); removed on `ConnClosed` |
| the client's reset tokens (Q6) | `ToEndpoint (PeerToken path token add)`, when we first send with that client ID and for each new remote address; removed when it's retired |
| detecting the client's reset (Q6) | unroutable `EDatagram` → `EResetDetected` → owner's inbox → `PeerReset`; or, in the shell's walk, the datagram's last 16 octets where it gives `PacketUndecryptable`, `PacketDropped TooShortToSample` or `PacketDropped WrongConnectionId` → `PeerReset` (step 5) |
| our stateless replies (Q6-Q8) | `endpointStep` → `ESend PathInfo StatelessReply` → `EndpointShell.buildReply` (and `resetTokenFor`) → `sendmsg` |
| tokens (Q7) | `EOpenToken IncomingId` → `EndpointShell.openToken` → `ETokenOpened IncomingId TokenCheck` → `admit` (`CloseInvalidToken` for a bad Retry token) |
| drops counted (Q8, Q9, operations) | endpoint: `EDropped DropCause`; `ETruncated` for `MSG_TRUNC`; connection: `Dropped DropReason` |
| paths (Q14, Missing 16) | `PathNew`, `PathValidated`, `PathActive`, `PathAbandoned` → driver → `contextPeer` for each request |
| request data and credit (Q13, D6) | `StreamData` → `FromQuic` → `h3Step` → `RequestData` → handler; handler reads → `HandlerConsumed` → `ToQuic (StreamConsumed)` |
| response data (Q9, Q13a) | handler → `HandlerBody` → `ToQuic (StreamSend)`; `StreamWritable` → `ResponseWritable`; `StreamAcknowledged` → per-stream minimum rate |
| stream credit returned (Missing 2) | `HandlerDone` → `ToQuic (StreamRelease)`; a stream HTTP/3 refuses or abandons without a handler also gets `StreamRelease`, exactly once per stream |
| priorities (Q17) | PRIORITY_UPDATE or the field → `h3Step` → `ToQuic (StreamPriority)` |
| resets and STOP_SENDING both ways (Q17, §3.5) | `StreamReset`, `StopSending` in; `StreamResetByPeer`, `StreamStopSending` out → `RequestAborted` |
| the GOAWAY round trip (Q17) | `h3Step` → `ToQuic Probe` (built in 3.3c, without an argument); step 4 adds `Probe n` → `ProbeAcked n` → `FromQuic` → second GOAWAY |
| closing, draining, why (§10.2) | `Closing`, `Draining` → owner keeps running → `Closed CloseReason` → `ToEndpoint ConnClosed` |
| shutdown (operations) | `Shutdown`, `H3Shutdown`, `EShutdown` (`admit` sees `shuttingDown`) |
| an owner's death (operations) | `ToEndpoint ConnClosed` from a `finally` |

## Order of work

0. **Before step 1:**
   - **The package moves of Q1:** `hyperdrive-hpack-codec` and
     `hyperdrive-schedule`. Done (2026-12-03, Q1).
   - **The flow tests of the interface:** done (2026-12-03; "The
     interface, checked").
   - **The spike** of the shell and the pure core's boundary (Q2, Q4).
     It settles four things before step 1 fixes the shape: allocation
     per packet, the cost of two C calls, buffer ownership under the
     overwriting test shell, and `Time` in nanoseconds.
     - **Correctness (2026-12-03):** `spike/quic-crypto/` (`hd_quic.c`
       and `Spike.hs`) does packet protection through AWS-LC. It passes
       all 14 checks against RFC 9001 Appendix A, read from duvet's copy
       of the RFC:
       - the Initial secrets and keys;
       - the client and server Initial packets sealed, protected and
         opened;
       - the Retry integrity tag, with its key and nonce derived from
         the secret the RFC gives;
       - ChaCha20-Poly1305 with a short header, and the next key
         generation's secret ("quic ku");
       - the one-call path agreeing with the two-call one.
     - **Allocation, per 1200-octet packet,** over 10^6 packets: about
       17 bytes for receiving with two C calls (the design), for
       receiving with one call, and for sending. A baseline that only
       copies the packet allocates the same 17 bytes, so that is the
       measuring loop. The protection paths allocate nothing.
     - **Two calls against one, timed** (2026-12-03, quiet machine,
       pinned to one core, 5 runs of 10^6 packets of 1200 octets):

       | path | mean | min | max |
       |---|---|---|---|
       | the copy alone | 17.8 ns | 17.1 | 18.6 |
       | receive, one call | 333.8 ns | 331.8 | 335.9 |
       | receive, two calls (the design) | 339.0 ns | 333.7 | 356.2 |
       | send | 296.9 ns | 295.9 | 298.1 |

       The second call costs 2-5 ns a packet (about 1.5%), within the
       spread; one slow run gives most of the difference in means.
       Keeping key choice and packet-number recovery in Haskell
       (CONCERN 17) costs nothing measurable. Less the copy, receiving
       takes about 320 ns and sending 280 ns, about 3.5 GB/s of
       AES-128-GCM on one core.
     - **`Time` in nanoseconds:** `GHC.Clock.getMonotonicTimeNSec`
       serves.
     - **Buffer ownership:** checked when the core exists, with the
       overwriting test shell (Q4).
   - **A per-packet measurement**, like `scripts/h2-core-measure`, from
     the start (second review SUGGESTION 11). Sent packets keyed by
     monotone packet numbers suit a ring or `Seq` (append and drop a
     prefix in O(1)) better than a `Map`.
1. **The codecs,** pure and fully tested:
   - varints, packets and frames;
   - transport parameters, with their validation;
   - packet protection through the shim (Q4), checked against RFC
     9001's Appendix A examples.

   Done (2026-12-03), in six commits:
   - the QUIC RFCs in duvet, with exceptions made from
     `docs/quic-requirements.tsv` by `scripts/duvet-quic-exceptions`;
   - `Hyperdrive.QUIC.Varint`, `.Packet`, `.Frame`, `.Error` and
     `.TransportParameters` in `hyperdrive-quic`: 53 tests, 87 of 87
     mutants caught;
   - `Hyperdrive.TLS.QUIC` and `cbits/hd_quic.c` in `hyperdrive-tls`: 9
     tests, 14 of 14 C mutants caught.

   The RFCs' samples (RFC 9000 Appendix A, RFC 9001 Appendix A, Table
   3, Section 20.1's codes, Section 22.3's identifiers) are read from
   copies of their text. Building it found one bug in the spike: a key
   update kept no header-protection key.
2. **The handshake:**
   - Initial and Handshake spaces, CRYPTO, the shim's QUIC half;
   - HANDSHAKE_DONE and discarding keys;
   - the closing and draining states, and recognising stateless resets;
   - the handshake's failure paths;
   - key update in both directions, with the usage counters (Q4).

   Tested with the core in both roles against itself.
3. **Streams and flow control** (Q9, Q13).
4. **Loss recovery,** NewReno and pacing (Q11), with the simulated
   network (Q18). Path MTU probing (Q12) on top of it.
5. **The endpoint:** routing, Version Negotiation, Retry, stateless
   reset, limits (Q5-Q10); NAT rebinding and address changes (Q14).
   From the CVE audit (docs/advisories.md), each built, and read again
   on 2026-12-28:
   - a NEW_CONNECTION_ID repeated for a sequence number already retired
     queues no further RETIRE_CONNECTION_ID (OpenSSL CVE-2026-107494,
     quinn GHSA-hmxj-32vh-65vr);
   - a PATH_RESPONSE is not kept until acknowledged (OpenSSL
     CVE-2026-34183);
   - Version Negotiation echoes connection IDs of up to 255 octets
     (quicly CVE-2026-44436).
6. **The UDP driver** (Q3, Q15, Q16), the test-only HTTP/0.9 responder,
   qlog, then the interop runner's cases. That includes `retry`,
   `keyupdate`, `rebind-port` and `rebind-addr`, which the earlier steps
   have made possible. From the CVE audit:
   - a UDP datagram of no octets is legal, and is dropped without ending
     the receive loop, with a test at the socket (s2n-quic
     GHSA-hxq4-mx37-fqvg);
   - socket options keep the kernel from acting on forged ICMP (Q12;
     quic-go CVE-2024-53259);
   - the driver's own map of streams is freed as the core's is (OpenSSL
     CVE-2026-124709);
   - the receive buffer is released in a `finally` (Netty
     CVE-2026-147412);
   - a connection may end while it waits to be accepted, or before the
     application's object for it exists (HAProxy CVE-2026-158572, mqvpn
     CVE-2026-84988);
   - path events are not queued without bound (quiche CVE-2026-12707);
   - `contextPeer` comes only from a validated path (nginx
     CVE-2026-40460);
   - the core is given a monotonic clock (Unbound CVE-2026-14586);
   - a closed connection leaves the scheduler's list.

   From Fable's review of the whole of step 5 (2026-12-28), what the
   driver owes the shells:
   - after an exception from a connection's shell, the driver gives the
     endpoint `ConnClosed` itself and drops the shell; a `ShellBug` or an
     `IOError` from the endpoint's shell is fatal;
   - one monotonic `now` for an entry; the last `Deadline` of an entry
     counts, and none means there is no timer;
   - `ToEndpoint` events are taken in before the next datagram;
   - a datagram's size is bounded before it is read (the shell's buffer
     never shrinks), and empty ones are dropped;
   - drops are counted; a datagram leaves from its `pathLocal`;
   - the deployment notes say that source ports below 1024 are dropped.
7. **HTTP/3:** QPACK (static) and HTTP/3 frames, then HTTP/3's `step`
   and the driver with handlers; h3spec. From the CVE audit:
   - the box for content not yet read joins small pieces, as HTTP/2's
     does (`addPiece`): a stream's data in order comes one piece a frame,
     and the cap on out-of-order pieces does not bound it;
   - the driver's stream map is freed, as in step 6.
8. **Benchmarks** against Kazu's stack and tokio-quiche (Q19).
9. **After that, each measured:**
   - the timer wheel against the timer manager (Q15);
   - CUBIC;
   - GSO, GRO and `recvmmsg`;
   - sockets per core;
   - QPACK's dynamic table;
   - flow-control auto-tuning.

0-RTT, if it is taken up, must not trust early data before the address is
validated (HAProxy CVE-2024-49214, h2o CVE-2024-45397).

## Step 2: the handshake (plan, 2026-12-03; revised after Fable's review)

Fable reviewed the first draft of this plan
(`~/src/quic-survey/fable-step2-plan-review.md`): 6 errors, 9 concerns,
21 gaps, 11 suggestions. The errors were checked against the RFC text
and are fixed below, marked "(review E…)"; the concerns and gaps are
taken in as marked "(review C…/G…)".

The user agreed three choices on 2026-12-03:
- **(A) Real TLS in the tests:** real AWS-LC on both sides, in one
  process. The scripted null TLS is for step 4's lossy simulator.
  (Superseded: the simulator runs the AWS-LC shell, part 3.3; see
  "Step 4: loss recovery".)
- **(B) No loss recovery yet:** a lossless test link; retransmission and
  the loss timers are step 4's.
- **(C) Secrets never reach Haskell:** the shim turns each TLS secret
  into packet keys in C.

### Keys are named by number (review C, M4)

The first draft made the connection `Conn k`, over the shell's
key-handle type. The review found `k` would spread into `Input`,
`Output`, `TlsEvent`, `OutPacket` and `OpenPlan`; the shim's handle has
no `Show` or `Eq`; and the shim can't name `hyperdrive-quic`'s `Level`
without a dependency cycle. Instead:
- **The core names keys by a `KeyId`**, a number it allocates, as the
  interface's `KeyHandle` already is.
- **The shell keeps a table from `KeyId` to the shim's handle.** It adds
  to the table on `TlsKeys` and `KeysDerived`, and frees the handle on
  `KeysDiscard` at once, rather than when the garbage collector runs
  (review C, S4).
- Tests use the same table with null keys.

### Modules

- **`Hyperdrive.QUIC.Keys` (pure): which key is used for what.**
  - Per level, the read and write `KeyId`.
  - For 1-RTT: the key phase, the read generations previous, current
    and next, and the write generations current and next.
  - Chosen by packet number, not by the phase bit alone (review E, K1;
    RFC 9001 §6.5): "A recovered packet number that is lower than any
    packet number from the current key phase uses the previous packet
    protection keys; a recovered packet number that is higher than any
    packet number from the current key phase requires the use of the
    next packet protection keys." So `Keys` keeps the lowest packet
    number received in the current phase.
  - The first next generations, read and write, are derived when the
    1-RTT keys are installed. Next keys are kept even when a packet
    tried with them fails (RFC 9001 §6.3; review G, K3).
  - The usage counters: packets sealed per write generation, failed
    decryptions per connection.
- **`Hyperdrive.QUIC.Space` (pure): one per packet-number space.**
  - **Packet numbers:**
    - the next to send, and the largest received;
    - received ones kept as at most 64 ranges (Q9). When the cap drops
      the oldest range, every packet at or below it is treated as a
      duplicate (RFC 9000 §12.3: a duplicate is discarded, MUST);
    - once the peer acknowledges a packet of ours with an ACK in it, what
      that ACK named, and everything below, is no longer acknowledged
      (RFC 9000 §13.2.4; "ACK ranges the peer has seen", at the end). It
      is still remembered as seen (step 5, part 5d-i);
    - a duplicate packet is discarded before its frames are looked at
      (review G, M1).
  - **Ack-eliciting** means any frame but ACK, PADDING and
    CONNECTION_CLOSE (RFC 9002 §2; review G, M1).
  - **ACKs owed:**
    - in Initial and Handshake: at once, for ack-eliciting packets only;
      a packet holding only ACKs is never acknowledged, or the two ends
      would acknowledge each other for ever (RFC 9000 §13.2.1; review
      G, H9);
    - in application data: after two ack-eliciting packets, on
      reordering, or after 20 ms (Q11).
  - **Sent packets:** packet number, time, whether ack-eliciting, key
    phase. Used to process ACKs: an ACK of a packet never sent, or above
    the largest sent, is PROTOCOL_VIOLATION (review G, F3); and for key
    update's rules. Step 4 adds what retransmission needs.
  - **CRYPTO** (RFC 9001 §4.1.3; review G, M2):
    - received data goes to TLS in order, once (AWS-LC refuses data at a
      level it has left), with out-of-order data held up to 16 KiB;
      past that, CRYPTO_BUFFER_EXCEEDED (Q9);
    - data at an old level that reaches past what was already received
      there is PROTOCOL_VIOLATION;
    - data left unconsumed at a lower level when keys change is
      PROTOCOL_VIOLATION;
    - to send: what TLS gave, per level, and the offset reached.
- **`Hyperdrive.QUIC.Connection` (pure): `newConn`, `step`, `planOpen`,
  `ourTransportParameters`, `entropyWanted`** (`docs/quic-interface.hs`).
  - **States** (review G, M3):
    - `Handshaking`;
    - `Complete`, the client's state between finishing TLS and
      receiving HANDSHAKE_DONE (client role only);
    - `Confirmed`;
    - `Closing until` / `Draining until`;
    - `Closed`.
- **`Hyperdrive.QUIC.Shell` (IO): `receive`, `perform`, and the key
  table.** The only module that calls `hyperdrive-tls`.

### The shim's handoff of secrets (C)

AWS-LC's callbacks were checked by the review against its source
(5.12.0). They fire in the order Handshake write, Handshake read, 1-RTT
write (before the client's Finished arrives), then 1-RTT read.
(Corrected in part 2: at the server, the order observed is Handshake
write, 1-RTT write, Handshake read, 1-RTT read. Nothing depends on it,
since each key comes labelled with its level and direction.)
- `add_secret` records the cipher suite
  (`SSL_CIPHER_get_protocol_id`: 0x1301, 0x1302, 0x1303).
- **Levels are mapped explicitly** with a `switch` in C, from AWS-LC's
  `ssl_encryption_level_t` (initial 0, early_data 1, handshake 2,
  application 3) to ours (Initial, Handshake, 1-RTT). Today
  `hd_tls_quic_provide` casts a raw integer; that changes too (review
  C, S3).
- `hd_tls_quic_take_keys(t, &level, &direction)` makes packet keys from
  the oldest stored secret with its suite, and zeroes the stored copy.
- **Secrets wiped:** `hd_tls_free` zeroes the session's secret store,
  and `hd_quic_keys_free` zeroes the keys (review C, S4). The keys'
  test-only copies are kept, since the AEAD context holds the same key
  while the keys live; they are zeroed with the rest.
- In Haskell, `quicTakeKeys :: Session -> IO [(Int, Bool, PacketKeys)]`
  returns our level number, whether for writing, and the keys. The shell
  maps level numbers to `Level`, avoiding the cycle. It replaces
  `quicSecrets`, whose test becomes "sealed with one side's write keys,
  opened with the other's read keys".
- **Initial keys** come from `initialSecrets`, from the client's first
  Destination Connection ID, or from the Retry's Source Connection ID
  after a Retry (review E, H1; RFC 9001 §5.2). These secrets are public
  by design, so they may pass through Haskell.

### The server's handshake

1. **`newConn`** (from `EAccepted`):
   - Initial keys from the client's original ID, or from
     `ncRetryScid` after a Retry;
   - our transport parameters: `original_destination_connection_id`,
     `initial_source_connection_id` (our first ID),
     `stateless_reset_token` (its token), `retry_source_connection_id`
     after a Retry, and Q13's values. The shell gives them to TLS.
2. **Receiving:**
   - a datagram carrying an Initial under 1200 octets is discarded, but
     its size still counts toward the amplification allowance (RFC 9000
     §14.1, §8.1; review G, H2);
   - a packet too short for the header-protection sample is discarded
     (step 1's `TooShortToSample`; review G, H5);
   - in a datagram, packets with a different Destination Connection ID
     from the first are ignored (RFC 9000 §12.2); later Initials with a
     different Source Connection ID from the client's first are
     discarded (§7.2; review G, H4);
   - 1-RTT packets before the handshake completes are buffered (Q9: at
     most 10) and processed after it; 0-RTT packets are dropped (RFC
     9001 §5.7; review G, H3).
3. **Errors, in this order of precedence** (review C, F2):
   - an Initial packet that fails to open, or whose frames are
     malformed, is discarded: anyone can forge one;
   - TLS's own verdict on CRYPTO data closes the connection (it can't be
     reverted);
   - errors in Handshake and 1-RTT packets, which are authenticated,
     close the connection with their code.
4. **Sending:**
   - packets coalesced Initial, Handshake, 1-RTT, in datagrams of at
     most 1200 octets until step 4's path MTU probing;
   - a datagram carrying an ack-eliciting Initial padded to 1200 (RFC
     9000 §14.1);
   - until the client's address is validated (its first Handshake
     packet, or from the start after a Retry or with a valid token; RFC
     9000 §8.1), at most three times the octets received from it,
     undecryptable datagrams included (Q10). Never more, even by part of
     a datagram: if an ack-eliciting Initial waits and less than 1200
     octets of allowance is left, nothing is sent, since that datagram
     must be padded to 1200 (survey Q1, as ngtcp2); a trailing
     Handshake-only datagram may be short.
   - **When the limit stops the first flight** (review C, H6): the rest
     waits for the client's next datagram. The test certificates are
     small enough that a flight fits. A test with a large chain has the
     test client send one padded Initial, as step 4's probe would, and
     checks that the server then sends the rest within the new allowance.
     For step 4: while the limit blocks us, the probe timer is off; each
     datagram received turns it back on, firing at once if already past
     (RFC 9002 §6.2.2.1; survey Q1, as ngtcp2, quinn, quic-go, msquic).
   - No certificate compression in step 2 (none of the six servers turns
     it on by default). AWS-LC 5.12.0 has the hook,
     `SSL_CTX_add_cert_compression_alg`, with no algorithm built in.
5. **Keys discarded** (RFC 9001 §4.9; review G, H8):
   - Initial keys, when the first Handshake packet from the client has
     been processed successfully. The Initial space goes with them: its
     owed ACK, its sent packets and its timers. Later Initial packets,
     including any later in the same datagram, are dropped as
     `KeysDiscarded`.
   - Handshake keys, with the Handshake space, at confirmation, while
     the packet that completed the handshake is processed and before
     anything is sent. The ACK owed for the client's Finished is dropped;
     HANDSHAKE_DONE does its work, and the client discards its own
     Handshake keys on receiving it (RFC 9001 §4.9.2). This replaces the
     first draft's ACK coalesced with HANDSHAKE_DONE (review C, H7): all
     six servers surveyed discard at once (`~/src/quic-survey/notes/
     step2-survey.md`, Q3), and the user chose to do the same
     (2026-12-03). A retransmitted Finished afterwards is dropped as
     `KeysDiscarded`.
6. **`TlsDone alpn params`:**
   - the client's parameters are decoded and checked against the IDs
     used (`checkConnectionIds`); any failure is
     TRANSPORT_PARAMETER_ERROR;
   - the ALPN is one we offered: the tests use `"hq-interop"`, the
     interop runner's;
   - HANDSHAKE_DONE queued, `HandshakeConfirmed`, `ToEndpoint
     HandshakeDone`;
   - the buffered 1-RTT packets are processed.
7. **The client role, for tests** (review G, H10):
   - every datagram carrying an Initial padded to 1200;
   - its Initial's token as given (needs a token-writing `longHeader`, a
     small step 1 change);
   - the server's Source Connection ID from its first Initial used for
     the rest (§7.2);
   - Initial keys discarded when it first sends a Handshake packet;
   - `Complete` when TLS finishes, `Confirmed` on HANDSHAKE_DONE;
   - the server's parameters checked with `checkConnectionIds Server`.

### Closing, draining, idle (RFC 9000 §10)

- **The probe timeout before step 4** (review E, C1): RFC 9002 §6.2's
  formula with no RTT sample: smoothed RTT 333 ms, RTT variance
  166.5 ms, so 333 + 4 × 166.5 = 999 ms. The `max_ack_delay` term is 0 in
  Initial and Handshake and is the client's once confirmed. Each "three
  PTOs" below is about 3 s.
- **Idle timeout** (review G, C2): the smaller of ours and the client's;
  if only one is non-zero, that one; if neither, none (RFC 9000 §10.1).
  At least three PTOs. Restarted by any processed packet, and by sending
  an ack-eliciting packet when none has been sent since the last one
  received. On expiry, `Closed` with `Idle`, silently.
- **CONNECTION_CLOSE is sent** (review E, C3; RFC 9000 §10.2.3):
  - after confirmation, in a 1-RTT packet only;
  - before it, at every level we have write keys for: Initial (while it
    has keys), Handshake, and 1-RTT. "A server SHOULD also send a
    CONNECTION_CLOSE frame in an Initial packet."
  - **In Initial and Handshake packets, an application close (0x1d)
    becomes 0x1c with APPLICATION_ERROR and an empty reason phrase**
    (review E, C4: "Endpoints MUST clear the value of the Reason Phrase
    field").
- **Closing** lasts three PTOs:
  - read keys are kept; only CONNECTION_CLOSE frames are processed in
    incoming packets, and each packet is answered with our
    CONNECTION_CLOSE at a falling rate (after 1, 2, 4, ...), within the
    3× limit on an unvalidated path (review G, C5);
  - no key updates are started;
  - a CONNECTION_CLOSE from the client moves us to draining.
- **Draining** lasts three PTOs and sends nothing. It can be entered
  from `Handshaking` (review G, C8). A CONNECTION_CLOSE in an Initial
  packet, which anyone could forge, is honoured as the RFC intends, but
  only once the Initial has opened with the connection's keys.
- **Every end of the connection** (idle, draining's end, the handshake
  deadline) outputs `Closed` with its reason and posts `ConnClosed` to
  the endpoint (review G, C9).
- **Recognising a client's stateless reset moves to step 5** (review C,
  C7). In step 2 the server only sends to the client's first connection
  ID, which carries no reset token. RFC 9000 §10.3.1 forbids checking
  tokens of IDs not yet used ("MUST NOT check for any stateless reset
  tokens associated with connection IDs it has not used"). The
  comparison, when built, is constant-time.
- **Connection IDs in step 2:** the client's NEW_CONNECTION_ID and
  RETIRE_CONNECTION_ID frames are validated and stored under Q5's limits
  and G21's violations, including a RETIRE_CONNECTION_ID for the ID its
  own packet used (review G, F6). Issuing our own IDs beyond the first is
  step 5's.
  (Corrected 2026-12-24: only the frames' form was checked in step 2; the
  core then ignores them. All of the rest is step 5's, part 5a.)

### The failure paths

- **TLS alert `a`:** CONNECTION_CLOSE with 0x0100 + a (RFC 9001 §4.8).
  The review confirmed in AWS-LC's source that no ALPN in common gives
  alert 120 (0x0178), and a ClientHello without
  `quic_transport_parameters` gives missing_extension (0x016d).
- **A TLS failure without an alert** (a flight too large, an internal
  error): 0x0128, handshake_failure (review G, S7, F4).
- **Testing 0x016d:** AWS-LC as the test client always sends the
  extension, so the alert-to-code mapping is tested directly, and
  through the scripted TLS in step 4 (review C, F5). (No scripted TLS
  is built, so the alert-to-code mapping's direct test is the one;
  "Step 4: loss recovery".)
- **CRYPTO in 1-RTT packets after TLS is freed:** we send no session
  tickets, so the only TLS message a client could send there is a
  KeyUpdate, which RFC 9001 §6 makes 0x010a (review G, F1).
- **The client's parameters,** invalid or not matching the IDs used:
  TRANSPORT_PARAMETER_ERROR.
- **Frames a server refuses** (review G, F6): what `decodeFrames`'
  packet-type rules already refuse (step 1), plus NEW_TOKEN and
  HANDSHAKE_DONE from a client (PROTOCOL_VIOLATION).
- **Reserved bits not zero** after unprotection: PROTOCOL_VIOLATION.
- **The handshake deadline** (T4, 10 s from acceptance): closed
  silently, `Closed` with its reason.

### Key update (RFC 9001 §6; Q4)

- **Receiving:** a packet whose recovered number is above every packet
  of the current phase, and whose phase bit is the other, is tried with
  the next read keys (review E, K1).
  - If it opens, the phases advance: the next write keys become current
    before any packet acknowledging it is sent (RFC 9001 §6.2), a new
    next generation is derived (`DeriveNextKeys`), and the previous read
    keys are kept for three PTOs from the first packet opened with the
    new keys. For an update we start, that is the client's first packet
    in the new phase, not our switch (survey Q2).
  - If it fails, it counts as a failed decryption, nothing changes, and
    the next keys are kept. A packet dropped because no key exists for
    it (no next keys yet, a discarded level) was never tried, so it does
    not count (as picoquic; ngtcp2 counts it).
- **KEY_UPDATE_ERROR** when:
  - a packet opens with older keys while a lower-numbered packet used
    newer ones (RFC 9001 §6.4, MUST; review E, K2). Choosing keys by
    packet number does not prevent it (survey Q2): the current phase's
    lowest number can fall below one opened with the previous keys, and
    the next keys can open a packet below the current phase's highest.
    `Keys` tracks the highest opened with the previous keys and the
    highest of the current phase (built in part 1);
  - the client starts a second update before we have sent an ACK in the
    phase of its first (§6.2's consecutive updates; review G, K4). Not
    raised when the client is answering an update we started (built in
    part 1);
  - an acknowledgement under old keys covers packets sent with new ones
    (§6.2).
- **Starting one:** only after confirmation, when a packet of the
  current phase has been acknowledged, and three PTOs after that
  acknowledgement (RFC 9001 §6.1, §6.5). We start at 3/4 of the
  confidentiality limit; if none has completed by 7/8, we close with
  AEAD_LIMIT_REACHED; we never seal past the limit.
- **Limits** (RFC 9001 §6.6, checked by the review): AES-GCM 2^23
  confidentiality and 2^52 integrity; ChaCha20-Poly1305 2^36 integrity
  and no practical confidentiality limit. Tests use small limits
  through `ConnSettings`.

### Tests, in parts, each committed when it passes

Each part changes `docs/quic-interface.hs` and `spike/quic-flows/Flows.hs`
in the same commit when the interface changes (review C, T7), cites what
it implements and tests, and has a mutant for every check.

1. **`Keys` and `Space` alone** (done, 4879fa8):
   - key choice by packet number and phase, including the §6.5 cases;
   - ACK ranges, the 64-range cap, and duplicates below it;
   - ACK-only packets not acknowledged;
   - CRYPTO reassembly, its cap, and §4.1.3's two PROTOCOL_VIOLATIONs.
2. **The C handoff** (done): a packet sealed with one side's write keys opens
   with the other's read keys, at every level; the level mapping;
   secrets zeroed after `take_keys` and on free.
   - As built: `hd_tls_quic_take_keys`, `quicTakeKeys :: Session -> IO
     (Either TLSError [(Int, Bool, PacketKeys)])` (an error if keys
     cannot be made); `hd_tls_quic_provide` and `_take` use QUIC's
     levels (0, 1, 2), mapped case by case; the suite from
     `SSL_CIPHER_get_protocol_id`. Every wipe is `OPENSSL_cleanse`: the
     `memset` before `free` in `hd_quic_keys_free` could be dropped by
     the compiler, and the error path of `hd_quic_keys_new` freed
     without wiping; both fixed.
   - Tested: each write key opens the peer's packets at its own level
     and not the other; the keys' suite is the one agreed (keys made in
     Haskell from the same secret seal the same octets); no level 3;
     every secret taken is wiped (`hd_tls_quic_taken_wiped`, for tests).
     The wipe on `hd_tls_free` and in `hd_quic_keys_free` cannot be
     observed after the memory is freed, so it has no mutant.
3. **A complete handshake,** our server core against our client core
   over an in-memory lossless link, with real AWS-LC:
   - ALPN and parameters agreed and checked;
   - both sides confirmed; a retransmitted Finished after confirmation
     dropped as `KeysDiscarded`;
   - each key discarded when RFC 9001 §4.9 says, and nothing sent at a
     level after its keys are gone;
   - Initial datagrams of at least 1200 octets, and short ones
     discarded but credited;
   - the amplification limit held, including a flight it stops;
   - early 1-RTT packets buffered and processed after;
   - after a Retry, Initial keys from the Retry's ID.
4. **Closing, draining and idle:** the levels CONNECTION_CLOSE goes in,
   0x1d made 0x1c with an empty phrase, the closing state's answers, the
   idle timeout's rules, `ConnClosed` on every end.
5. **The failure paths,** each with its code; the precedence of errors.
6. **Key update both ways:** §6.5's key choice, the limits, and the
   three KEY_UPDATE_ERROR cases. The two §6.2 MAYs are raised by few
   servers (survey Q2), so they get tests for false positives under
   reordering as well as for the error.

   **Its differential step (decided 2026-12-10):** a connection-level
   differential against ngtcp2, run over parts 5 and 6 together. The
   existing one (`scripts/differential-ngtcp2`) covers codecs only.
   This one is a C helper that drives an ngtcp2 server connection with
   null packet protection, as ngtcp2's own tests do. The same packet
   sequences go to it and to our core, and the error code and frame
   type of each close are compared.
   - **Key update (part 6):** which keys open which packet, and whether
     it is accepted, dropped or ends the connection. Not the error
     codes: ngtcp2 never raises KEY_UPDATE_ERROR and drops those packets
     instead (step 2 survey, Q2e), so our closes against its drops are
     known disagreements, recorded like part 5's. (Corrected while
     planning part 6: the first version of this note said a key
     update disagreement points at a bug.)
   - **Precedence (part 5):** RFC 9000 does not say which of two errors
     in a packet or datagram wins, so a disagreement is a difference of
     choice. Each one is read and recorded, as the codec survey mode
     does, and none fails the suite.
   - **Not compared:** the handshake's deadline. Servers differ there
     by policy (part 5's survey: seven of eleven end silently, ngtcp2
     sends a close).

   Behind the `ngtcp2` flag and run by `scripts/differential-ngtcp2`,
   like the codecs' test. Step 3's flow-control errors can reuse it.

## The codecs against ngtcp2 (2026-12-04)

A differential test of step 1's codecs (the user's choice, before step 2
part 2): `scripts/differential-ngtcp2`, test suite
`hyperdrive-quic-ngtcp2` behind the flag `ngtcp2`, shell `.#ngtcp2`.

- **The reference:** ngtcp2 1.23.0 from the pinned nixpkgs, built static
  with its internal headers (`nix/ngtcp2-internal.nix`; its shared
  library hides the frame decoder, a static archive still links to it).
  Nothing is built from the survey's source trees.
- **What is compared** (`test-ngtcp2/shim.c` writes ngtcp2's results as
  flat records; `Ours.hs` writes ours the same way):
  - frame payloads: `decodeFrames OneRtt` against
    `ngtcp2_frame_decoder_decode` frame by frame, each ACK through
    `ngtcp2_pkt_validate_ack`, as ngtcp2 does when a packet arrives;
  - transport parameters: `decodeTransportParameters Server` against
    `ngtcp2_transport_params_decode`;
  - packet headers: `parsePacket` against `ngtcp2_pkt_decode_hd_long`
    and `_short`.
- **Inputs:** well-formed ones from our encoders (and, for ACKs, 25-40
  ranges written by hand), the same damaged (octets changed, cut,
  inserted, removed, integers in longer encodings), and random octets.
- **Every disagreement must be a known difference** (`Known.hs`), each
  checked in ngtcp2 1.23.0's source and named there. All found are
  checks ngtcp2 makes outside its decoders (in its connection: DATAGRAM
  not negotiated, stream counts above 2^60, Retire Prior To, required
  parameters and lower limits, the Length past the datagram, the
  header-protection sample, the Fixed Bit), extensions it implements
  and we ignore (RFC 9368, 9221, 9287), duplicates it keeps (RFC 9000
  §7.4's SHOULD, which we follow), `max_idle_timeout` held in saturating
  nanoseconds, and its cap of 33 ACK ranges, past which it skips ranges
  unchecked.
- **One bug of ours found:** `preferred_address` was kept unchecked. It
  is now refused when cut short, of the wrong length, or with a
  connection ID empty or over 20 octets, and from a server whose own
  connection ID is empty (RFC 9000 §18.2; the client role is for tests).
  §18.2#7 is reclassified from CLIENT to MECHANICAL; 5 mutants.
- `NGTCP2_SURVEY=N scripts/differential-ngtcp2` lists every kind of
  disagreement in N inputs of each codec, known or not, with an example.
  At 30,000 inputs: none unexplained.

## Key derivation against ngtcp2 (2026-12-04)

Part 2's own test runs AWS-LC on both sides, so a mistake both share
would pass. Two differentials close that, the user agreed:

- **The derivation, now:** `hd_quic.c`'s key, IV and header-protection
  key from a secret, and each generation of key update ("quic ku"),
  against ngtcp2 1.23.0's OpenSSL crypto backend
  (`ngtcp2_crypto_derive_packet_protection_key`,
  `ngtcp2_crypto_update_traffic_secret`). OpenSSL and AWS-LC cannot
  share a process, so ngtcp2's side is a program
  (`nix/ngtcp2-derive.c`, package `ngtcp2-derive`, `NGTCP2_DERIVE` in
  the `.#ngtcp2` shell) the test talks to over a pipe; suite
  `hyperdrive-tls-ngtcp2` behind the flag `ngtcp2`, run by
  `scripts/differential-ngtcp2`. 3,000 random secrets across the three
  suites, up to five updates each, plus RFC 9001 A.1 through both: no
  difference. RFC 9001 Appendix A had checked AES-128-GCM and
  ChaCha20-Poly1305 only; this is the first independent check of
  AES-256-GCM and of key update with the AES suites. A planted bug (the
  "quic ku" label changed) fails it on the first input.
- **The handoff, after part 3:** which level, direction and suite each
  key belongs to can only be checked against a peer with another TLS
  stack, by completing a handshake with ngtcp2's or quiche's client.
  That is part 3's closing test.

## Step 2, part 3: a complete handshake (plan, 2026-12-04; revised after Fable's review)

Fable reviewed this plan (`~/src/quic-survey/fable-step2-part3-review.md`):
5 errors, 6 concerns, 11 gaps, 6 suggestions, each checked against the
RFC text and the code before being taken in. The plan below is as first
written; "Changes after Fable's review" at its end overrides it where
they differ.

Decided by the user on 2026-12-04, as recommended:
- **D1, the peer that is not AWS-LC: aioquic 1.3.0** (nixpkgs), whose
  TLS 1.3 is its own. A ngtcp2 client in C may follow as a second peer.
- **D2, the UDP driver for that test lives in test code:** one
  connection, no endpoint. Step 3 designs the real dispatcher.
- **D3, a package `hyperdrive-quic-shell`** holds the IO shell and
  depends on `hyperdrive-tls`. `hyperdrive-quic` stays pure, with no C,
  so its tests and mutants build without AWS-LC and the core cannot
  reach IO. This departs from Q2's "two thin shells in
  `hyperdrive-quic`"; the endpoint's shell will go to the same package.
- **D4, frames that later steps handle** (STREAM, RESET_STREAM,
  STOP_SENDING, the flow-control frames, NEW_CONNECTION_ID,
  RETIRE_CONNECTION_ID, PATH_CHALLENGE, PATH_RESPONSE), arriving in 1-RTT
  packets during step 2: decoded and checked as step 1 does, then
  acknowledged and otherwise ignored, each marked with the step that
  implements it. Nothing ships before step 3, so no client meets this.

### Changes to the interface found while planning

`docs/quic-interface.hs` and `spike/quic-flows/Flows.hs` change with
the sub-part that needs each:

1. **Initial keys have no producer.** The core cannot derive them (the
   HKDF is in C), and `newConn` has no handle to give. New output
   `InitialKeys ConnectionId`, answered by the shell with `Tls
   [TlsKeys Initial Read k, TlsKeys Initial Write k]` for the role. Used
   at `newConn`, and by a client after a Retry, with the Retry's Source
   Connection ID (RFC 9001 §5.2).
2. **Who allocates `KeyId`s: the shell**, a counter in its key table.
   It reports each in `TlsKeys` and `KeysDerived`, as the interface
   already has it; the step 2 plan's "a number [the core] allocates" is
   corrected. The core only holds and names them.
3. **Early 1-RTT packets need somewhere to wait** (Q9: at most 10).
   `planOpen` gains `BufferUntilKeys`. The shell then gives the core
   `PacketBuffered PathInfo ByteString` (a copy, still protected), and
   when the 1-RTT read key is in and the handshake complete the core
   outputs `Replay [(PathInfo, ByteString)]`, which the shell feeds back
   through `receive`. The eleventh is dropped as `BufferedKeysFull`.
4. **Removing header protection needs a key before `planOpen`.**
   New `maskKey :: Conn -> Level -> Maybe KeyId`: the level's read key
   (for 1-RTT any generation's, since the header-protection key never
   changes). `planOpen` then takes the unmasked first octet and the
   truncated packet number, and recovers the full one (Appendix A.3)
   from the space's largest received.
5. **A client role** for tests: `newClient :: ConnSettings -> Time ->
   ClientStart -> Conn`, with the random Destination Connection ID, our
   Source Connection ID, the server name and the ALPN list.
6. **A Retry is checked by the shell**, since its integrity tag (RFC
   9001 §5.8) is crypto: `receive` passes only a Retry whose tag is
   right, as `RetryReceived ConnectionId ByteString` (the server's new
   Source Connection ID and the token).

### Sub-parts, each committed when its tests and mutants pass

**3.1, `Connection`: state and receiving** (`hyperdrive-quic`, pure).
- `Conn`: role, state (`Handshaking`, `Complete` for a client,
  `Confirmed`; closing is part 4), the three `Space`s, `Keys`, the
  connection IDs used (ours, theirs, the original, the Retry's), the
  amplification counters, the buffered packets, the peer's transport
  parameters once checked, and the TLS-is-freed flag.
- `newConn` (server, from `NewConn`) and `newClient`; both output
  `InitialKeys`. A client's first CRYPTO comes from TLS through the
  shell, as the server's does.
- `ourTransportParameters`: server: `original_destination_connection_id`,
  `initial_source_connection_id`, `stateless_reset_token`,
  `retry_source_connection_id` after a Retry, and Q13's values; client:
  `initial_source_connection_id` and Q13's.
- `maskKey` and `planOpen`: no key yet (`NoKeysYet`, or
  `BufferUntilKeys` for 1-RTT), keys discarded (`KeysDiscarded`), the
  packet number recovered, the key chosen by `Keys.chooseRead`.
- `PacketOpened`, in this order: reserved bits (PROTOCOL_VIOLATION);
  duplicate (`Space.receivePacket`, dropped before any frame); frames
  (`decodeFrames`, the whole payload first); then each frame:
  - CRYPTO through `Space.cryptoReceived` to `TlsProvide`, in order;
  - ACK through `Space.ackReceived` (an ACK of a packet never sent is
    PROTOCOL_VIOLATION);
  - HANDSHAKE_DONE: a client confirms; at a server PROTOCOL_VIOLATION,
    and NEW_TOKEN likewise;
  - CONNECTION_CLOSE: part 4 (until then, `Closed` with the peer's
    reason);
  - PADDING and PING: nothing beyond the ACK owed;
  - the rest as D4.
- Errors in the precedence fixed by the step 2 plan: an Initial that
  fails to open or is malformed is dropped (anyone can forge one); TLS's
  verdict closes; Handshake and 1-RTT errors close with their code.
  Closing in part 3 is only `Closed` with the reason (part 4 adds the
  CONNECTION_CLOSE and its states).
- `Tls` events: `TlsSend` queues CRYPTO in its level's space; `TlsKeys`
  goes into `Keys` (asking for the next 1-RTT generation); `TlsDone`
  checks the ALPN (one we offered) and the peer's parameters
  (`decodeTransportParameters` and `checkConnectionIds`, any failure
  TRANSPORT_PARAMETER_ERROR); `TlsAlert a` closes with 0x0100 + a.
  When TLS gives keys for a higher level, unconsumed CRYPTO at the lower
  one is PROTOCOL_VIOLATION (`Space.cryptoClose`).
- Discarding keys (RFC 9001 §4.9, with the survey's decision): Initial
  when the server has processed a Handshake packet from the client, or
  the client has sent one; later Initials, including the rest of the
  same datagram, dropped as `KeysDiscarded`. Handshake at confirmation,
  while the packet that completed the handshake is processed, its owed
  ACK dropped. Each discard is `KeysDiscard` for both keys.
- Confirmation (server: TLS complete, RFC 9001 §4.1.2): HANDSHAKE_DONE
  queued, `HandshakeConfirmed` (the shell frees TLS), `ToEndpoint
  HandshakeDone`, buffered 1-RTT packets replayed. After TLS is freed,
  CRYPTO in 1-RTT closes with 0x010a.
- Address validation (Q10): the server counts every datagram's octets
  (`DatagramArrived`, undecryptable ones too) and validates on the first
  Handshake packet it processes, or from the start with `ncValidated`
  (a valid Retry token).

**3.2, `Connection`: sending.**
- One `Transmit` per step with something to send: datagrams of at most
  1200 octets, packets coalesced Initial, Handshake, 1-RTT, each level
  with write keys and something owed: an ACK (`Space.ackOwed`,
  `ackFrame`), CRYPTO (`cryptoNextFrame` to fill the room), and in 1-RTT
  HANDSHAKE_DONE once.
- Headers from `Packet.longHeader` (gaining the token a client's Initial
  carries) and `shortHeader`; the Length counts the 16-octet tag; packet
  numbers from `Space.nextPacketNumber`, their length from
  `packetNumberLengthFor` and the largest acknowledged; a 1-RTT packet's
  key phase from `Keys.writeKey`. Each packet recorded with
  `Space.packetSent`.
- Padding: any datagram holding an ack-eliciting Initial padded to 1200
  (RFC 9000 §14.1); a client pads every datagram with an Initial.
  Padding goes in the last packet of the datagram, so the earlier ones'
  Length fields need not change.
- The 3× limit at a server before validation: never more than three
  times the octets received, by any part of a datagram. When an
  ack-eliciting Initial waits and less than 1200 octets of allowance
  remain, nothing is sent; a Handshake-only datagram may be shorter.
  What is not sent stays queued in its space; the client's next datagram
  adds allowance.
- `Deadline`: the 1-RTT ACK delay only (20 ms, Q11). Loss timers are
  step 4's; the link in these tests is lossless (choice B).

**3.3, `hyperdrive-quic-shell`: the shell, and the handshake tests.**
- `receive`: split the datagram (`parseDatagram`; the first packet's
  Destination Connection ID length for short headers); for each
  packet, `maskKey`, the mask (`headerMask`), unmask, `planOpen`, open
  in place, then `PacketOpened` or `PacketUndecryptable`; Retries
  checked as above; `DatagramArrived` first, with the size.
- `perform`: `InitialKeys` (`initialSecrets` then `newPacketKeys`),
  `TlsProvide` (then `handshake`, `quicTake`, `quicTakeKeys`, the
  outcome as `Tls` events), `DeriveNextKeys`, `KeysDiscard` (the handle
  freed at once), `HandshakeConfirmed` (TLS freed), `Transmit` (sealed
  per packet, `sealInPlace` then `protectHeader`), `Replay`.
- The key table: `KeyId` to `PacketKeys`, counting live keys so a test
  can check none leak.
- Tests, our server core against our client core over an in-memory
  lossless link, real AWS-LC on both sides (choice A), every datagram
  recorded:
  - both sides confirmed; ALPN `hq-interop`; each side's parameters
    as the other sent them;
  - every datagram with an Initial at least 1200 octets; a short one
    dropped but its size credited;
  - before validation, the server never past three times what it
    received, at every point of the transcript;
  - a flight the limit stops (a certificate chain large enough, or a
    small `ConnSettings` cap), sent in full after the client's next
    datagram;
  - keys discarded when §4.9 says, nothing sent at a level after, a
    retransmitted Finished dropped as `KeysDiscarded`;
  - 1-RTT packets from the client before the server's handshake
    completes, buffered and processed after; the eleventh dropped;
  - a Retry (built in the test with `retryPacket` and its tag): the
    client's new Initial keys from the Retry's ID, its token sent back,
    the server's `retry_source_connection_id` checked;
  - the key table empty after both close.

**3.4, the handshake against aioquic.** A test-only driver binds a
loopback UDP socket and runs one server connection through the shell.
An aioquic client (a short Python script in `scripts/`, run with
nixpkgs' aioquic) connects with ALPN `hq-interop` and reports the
handshake's completion, the ALPN, our transport parameters as it
decoded them, and whether HANDSHAKE_DONE arrived; then the reverse,
our client core against an aioquic server. Run by
`scripts/interop-aioquic`, not a flake check (it needs a socket).
This is the differential of part 2's handoff: a level, direction or
suite wrong on both of our sides would fail here.

### What part 3 does not do

Loss recovery and retransmission (step 4), CONNECTION_CLOSE and the
closing and draining states (part 4), the failure codes beyond the
precedence (part 5), key update (part 6), streams (step 3).

### Changes after Fable's review (2026-12-04)

Errors:
- **E1, TLS runs between the packets of a datagram.** As planned, the
  client would drop the server's Handshake packet coalesced with its
  Initial (no Handshake key until TLS reads the ServerHello), and with no
  retransmission the handshake would never finish. `receive` now
  performs a packet's `TlsProvide` (TLS, then the core stepped with the
  `Tls` events) before the next packet's `maskKey`, as ngtcp2 and quinn
  do. Test: the server's Initial and first Handshake packet in one
  datagram, and the client completes.
- **E2, a level's CRYPTO closes on the next level's *read* key.** AWS-LC
  gives the server its 1-RTT write key before the client's Finished
  arrives; closing the Handshake level on it would make every Finished a
  PROTOCOL_VIOLATION. Initial closes on the Handshake read key, Handshake
  on the 1-RTT read key (RFC 9001 §4.1.3: "Once TLS moves to receiving
  from this encryption level"). A mutant closes on the write key.
- **E3, every packet carries at least 4 - pnLen octets of frames**
  (PADDING after the frames; RFC 9001 §5.4.2). Without it the server's
  first 1-RTT packet, HANDSHAKE_DONE alone, is 18 octets from its packet
  number, too short to sample: the shim refuses to protect it. Test: that
  packet opens at the client; a mutant removes the rule.
- **E4, a step that outputs `TlsProvide` outputs no `Transmit`.** Sending
  happens in the step that takes the `Tls` answer, where keys are also
  installed and discarded. So the dropped Handshake ACK is exactly the
  survey's decision, a client's Initial ACK of the ServerHello leaves in
  the datagram with its first Handshake packet before its Initial keys
  go, and no `OutPacket` names a discarded key. `perform` steps the core
  with `Tls` events before sealing anything; the key table asserts that
  no `OutPacket` names a discarded `KeyId`.
- **E5, Retry at the client.** RFC 9000 §17.2.5.3: "A client MUST use the
  same cryptographic handshake message". AWS-LC gives the ClientHello
  once, so the client keeps the Initial CRYPTO it has sent until its
  Initial keys go (the start of step 4's retransmission state). On a
  Retry it outputs `KeysDiscard` for the two old Initial keys (G3) and
  `InitialKeys` for the Retry's Source Connection ID, re-queues the
  ClientHello at offset 0 without resetting the packet numbers
  (§17.2.5.3), takes the Retry's ID as its Destination Connection ID,
  keeps its own Source Connection ID (§17.2.5.2), and sends the token.
  It discards: a second Retry, or one after any server Initial
  (§17.2.5.2); a Retry with an empty token (§17.2.5.2); one whose Source
  Connection ID equals its Initial's Destination Connection ID
  (§17.2.5.1); and, after a Retry, a server Initial sealed with the old
  keys (S6). A mutant for each.

Concerns:
- **C1, `replay` is its own entry point.** It does not output
  `DatagramArrived` (the octets were counted on arrival), and
  `PacketBuffered` carries the arrival time, which `PacketOpened` uses
  for the ACK delay. What is buffered is one packet's octets.
- **C2, the TLS-freed rule is the server's.** A server may send
  NewSessionTicket in 1-RTT CRYPTO (RFC 9001 §4.1.3). Our client keeps
  its TLS session after confirmation and gives it 1-RTT CRYPTO; only if
  TLS refuses a KeyUpdate does it close with 0x010a. The server keeps
  the rule (it frees TLS; CRYPTO in 1-RTT is 0x010a). The aioquic server
  script sets no ticket handler, so 3.4 stays about the handshake.
- **C3, an ACK of an unsent packet in an Initial drops the packet**
  (`Dropped`), as a malformed Initial does: Initials are not
  authenticated (RFC 9001 §4.9.1). In Handshake and 1-RTT it closes with
  PROTOCOL_VIOLATION. A mutant.
- **C4, NEW_TOKEN at the client:** an empty token is FRAME_ENCODING_ERROR
  (RFC 9000 §19.7); otherwise acknowledged and ignored until step 5.
- **C5, the stopped flight:** the test's `ConnSettings` cap is at least
  1200, so the ServerHello datagram goes; the client's padded Initial ACK
  of it supplies the allowance for the rest. An ACK-only Initial, which
  §14.1 does not pad, may be sent within the allowance when an
  ack-eliciting one cannot.
- **C6, the interop run pins the key-exchange group** (`csGroups`) to the
  one aioquic offers first, so no HelloRetryRequest; the script reports
  whether one happened.

Gaps:
- **G1, the shim gains the peer's transport parameters:**
  `hd_tls_quic_peer_transport_params` (`SSL_get_peer_quic_transport_params`)
  and `quicPeerTransportParams`, read when the handshake is done, for
  `TlsDone`.
- **G2, the client starts TLS:** `newClient` outputs `TlsProvide Initial
  ""` (an empty provide is accepted), and the shell's session takes the
  server name and ALPN list from `ClientStart`. At both roles
  `setTransportParameters` comes before the first `handshake`.
- **G4, a seventh interface change:** the shell reads `connRole`,
  `connOriginalDcid` (for the Retry's pseudo-packet) and
  `connOurIdLength` (to split a datagram whose first packet is a short
  header) from `Conn`.
- **G5, `planOpen` takes the parsed `Packet`** (type, both connection IDs,
  token) with the first octet and the truncated number. Its first
  checks, each a `DropReason` and a mutant: a packet whose Destination
  Connection ID differs from the datagram's first (RFC 9000 §12.2); at a
  client, a packet whose Source Connection ID differs from the server's
  first Initial's (§7.2); at a server, an Initial whose Source
  Connection ID differs from the client's first (§7.2); at a client, a
  server Initial with a token (§17.2.2, discarded).
- **G6, the 1200-octet discard is the server's** (RFC 9000 §14.1); a
  client accepts the server's short ACK-only Initial datagrams.
- **G7, every live key is discarded before `Closed`** (`Keys.discardAll`);
  the tests end both cores with `Shutdown`.
- **G8, the tests make the cases a lossless link does not:** eleven
  early 1-RTT packets are PINGs the test seals with the client's 1-RTT
  write key through the key table, delivered while the datagram with the
  Finished is held back; the retransmitted Finished is the recorded
  datagram delivered again after confirmation (its Initial ACK dropped as
  `KeysDiscarded` too).
- **G9, `newClient` refuses a Destination Connection ID under 8 octets**
  (RFC 9000 §7.2).
- **G10, the client stores the server's `stateless_reset_token`;**
  nothing checks it until step 5.
- **G11, D4 supersedes the step 2 section's "Connection IDs in step 2"**
  (validating the client's NEW_CONNECTION_ID and RETIRE_CONNECTION_ID).
  That work, with §19.16's RETIRE_CONNECTION_ID for the packet's own ID,
  moves to step 3, where connection IDs are issued.

Suggestions taken:
- **S1:** `cryptoNextFrame` is given the payload room less the frame's
  own octets (type, offset, length) and the tag, so no datagram passes
  1200.
- **S2:** the shim's "no alert" becomes -1, since close_notify is 0.
- **S3:** the no-key decision (`NoKeysYet`, `BufferUntilKeys`,
  `KeysDiscarded`) comes from `maskKey`'s answer, before any unmasking.
- **S4:** 3.4 also runs as a flake check, if binding loopback works in
  the build sandbox; `scripts/interop-aioquic` stays for development.
- **S5:** the aioquic client trusts the test CA rather than turning
  verification off, so the chain we send is checked too.
- **S6:** in E5's list.

### As built: part 3.1 (2026-12-04)

`Hyperdrive.QUIC.Connection.Types` and `Hyperdrive.QUIC.Connection`:
state and receiving, 33 tests (`test/ConnectionTests.hs`), 52 mutants.
Where the code differs from the plan's words:
- `maskKey` became **`admitPacket :: Conn -> Int -> ByteString -> Packet
  -> Admit`** (`Unmask KeyId`, `Buffer`, `Refuse DropReason`): the
  datagram's size and first Destination Connection ID with the parsed
  packet, so the connection-ID checks (G5), the server's 1200-octet rule
  and the no-key decision (S3) come before any unmasking.
  `planOpen` takes the packet, the unmasked first octet, the truncated
  number and its length, and gives `OpenWith KeyId Opening`; the shell
  hands the `Opening` back with `PacketOpened`.
- The endpoint event `HandshakeDone` is **`HandshakeCompleted`**: the
  frame has that name.
- New: `TlsFailed` (a failure without an alert, 0x0128); `PacketDropped`
  (the shell's own drops, counted); `Opening` carries a long header's
  Source Connection ID, which a client takes from the server's first
  Initial.
- An Initial whose processing fails for any reason (reserved bits,
  frames, an ACK of an unsent packet, CRYPTO) is dropped whole, with
  nothing it did kept: the packet's effect is computed purely and kept
  only if it succeeds.
- `docs/quic-interface.hs` and `spike/quic-flows/Flows.hs` change in
  3.3, with the shell that consumes these outputs, so the flow test
  checks the new producers and consumers together.
- Nine requirements classified CLIENT are now MECHANICAL, since the
  test client implements them (RFC 9000 §7.2#1, #3; §17.2.5.1#2;
  §17.2.5.2#1, #2, #4; §17.2.5.3#4; §19.7#2; RFC 9001 §5.7#5).
- The mutant for re-sending the ClientHello after a Retry from offset 0
  waits for 3.2: it shows only once part of the ClientHello has been
  sent. A server's guard against Retry packets has no mutant: a server
  already holds its peer's ID, so the next guard drops the Retry too.

### As built: part 3.2 (2026-12-04)

Sending, in `Hyperdrive.QUIC.Connection`: every step but one that
outputs `TlsProvide` ends with `send`, which builds as many datagrams as
what is owed and the amplification limit allow, then the 1-RTT ACK
timer's `Deadline`. 14 tests (`test/SendTests.hs`, which reads each
unsealed datagram back with our parser and frame decoder), 30 mutants.
- `Transmit PathInfo [OutDatagram]`; `OutPacket` has the key, the packet
  number, the unprotected header, the packet number's offset in it, and
  the payload without the tag.
- `longHeader` takes a token (a client's Initial) and writes the Length
  in at least two octets, so padding the last packet never moves its
  packet number; RFC 9001 Appendix A's packets do the same.
- `Space` tracks the largest acknowledged packet number, for the packet
  number's length.
- A HANDSHAKE_DONE received (client) and one to send (server) were one
  field; the mutants showed the overload, and they are two.
- The shell must answer every `TlsProvide` with a `Tls` step, with
  events or none, since that step is the one that sends (review E4).
- RFC 9000 §14.1#1 (a client pads its Initials) is MECHANICAL now.
- Two checks added after 3.2 (the user agreed, 2026-12-04):
  - **Random scenarios** (`test/SendScenario.hs`): a server driven with
    TLS output of random sizes, whole flights, client datagrams of random
    sizes with ACKs or PINGs, the client's Handshake packet and Finished,
    timeouts. After every step: no datagram past 1200; every datagram
    with an ack-eliciting Initial exactly 1200; before validation never
    past three times what was received; no `Transmit` in a step that
    asked TLS; nothing at a level whose keys were gone; at least 4 octets
    from every packet number; octets sent counted. Over the whole run:
    each level's CRYPTO contiguous and a prefix of what TLS gave; packet
    numbers increasing. 2,000 scenarios, with coverage required (the
    limit holding CRYPTO back in half of them, packets coalesced in 70%,
    confirmed in 60%). Planted bugs (a ×4 limit; padding one octet
    short) fail it on their own.
  - **ngtcp2 reads what we send:** in the differential suite, every
    packet of 500 random scenarios, laid out as sealing would, has its
    header and frames read by ngtcp2 exactly as by our decoders, with no
    known difference allowed. This catches a mistake our encoder and
    decoder would share.

### Part 3.3: the plan (2026-12-04)

The outline under "Sub-parts" stands; this fills in what the code built
in 3.1 and 3.2 now requires, in four commits.

**3.3a, `hyperdrive-tls`: what the shell needs from the shim.**
- G1: `hd_tls_quic_peer_transport_params`
  (`SSL_get_peer_quic_transport_params`) and `quicPeerTransportParams ::
  Session -> IO ByteString`, read once the handshake is done.
- S2: the alert starts at -1 ("none"), since the session is `calloc`ed
  and 0 is close_notify. `quicAlert` returns `Maybe Word8`.
- Tests in `PacketProtectionTests` (or a QUIC handshake test there):
  both sides' parameters arrive intact; no alert reads `Nothing`; a
  refused ALPN reads `Just 120`. C mutants for the getter and the -1.

**3.3b, `hyperdrive-quic-shell`: the shell.** A new package (D3),
depending on `hyperdrive-quic` and `hyperdrive-tls`; added to
`cabal.project`, the flake's packages, checks and dev shell, and
`scripts/mutation-test` (`mutants` file, `parallel: yes`). One module,
`Hyperdrive.QUIC.Shell`, in IO over AWS-LC only:
- **State** (`Shell`, in an `IORef`): the role, the TLS `Session`
  (`Maybe`, freed at `HandshakeConfirmed` for a server), the key table
  (`IntMap PacketKeys` from `KeyId`, and the next `KeyId`), whether
  `TlsDone` has been given, and a pinned scratch buffer of 1500 octets
  for sealing.
- **`newServer :: Config -> ConnSettings -> Time -> NewConn -> IO
  (Shell, Conn, [Output], [ByteString])`** and **`newClient`** likewise
  from `ClientStart`: make the session (a client's with the server
  name), call `quicSetTransportParams` with `ourTransportParameters`
  before any `handshake` (G2), then `perform` the core's first outputs.
- **`receive :: Shell -> Time -> PathInfo -> ByteString -> Conn -> IO
  (Conn, [Output], [ByteString])`**: step `DatagramArrived`, copy the
  datagram once into a pinned buffer (the operations work in place);
  `parseDatagram` with our ID's length; per packet: `admitPacket`. On
  `Buffer`, a copy of the packet's octets, still protected, as
  `PacketBuffered` (taken before anything is unmasked). On `Unmask k`:
  `headerMask`, unmask the first octet and the packet number, `planOpen`,
  `openInPlace`, then `PacketOpened` or `PacketUndecryptable`. A Retry:
  the tag checked with `retryIntegrityTag` over `retryPseudoPacket
  (connOriginalDcid c)`, then `RetryReceived` or `PacketDropped`.
  **Each packet's outputs are performed before the next packet is
  admitted (E1).**
- **`replay`**: as `receive` for one buffered packet, without
  `DatagramArrived` (C1), with the arrival time it was buffered with.
- **`perform`**, until the outputs need nothing more from crypto:
  - `InitialKeys d`: `initialSecrets d`, `newPacketKeys AES128GCM` for
    each, numbered; `Tls [TlsKeys Initial Read a, TlsKeys Initial Write
    b]` by role.
  - `TlsProvide l bs`: `quicProvide` (unless empty, G2), `handshake`;
    then, in this order: `quicTakeKeys` as `TlsKeys` (newly numbered),
    `quicTake` as `TlsSend`, and on the first `Done` `TlsDone` with
    `agreed`'s ALPN and `quicPeerTransportParams`. A failure is
    `TlsAlert a`, or `TlsFailed` when there is no alert. Always
    answered, with events or none (E4). After TLS is freed, any
    `TlsProvide` is a bug in the core (the server closes with 0x010a
    before asking).
  - `DeriveNextKeys k`: `nextPacketKeys`, as `KeysDerived`.
  - `KeysDiscard k`: removed from the table at once (the finalizer frees
    it; tests force it with `finalizeForeignPtr` to count).
  - `HandshakeConfirmed`: the session dropped and finalized, after
    `quicTakenWiped` is checked in tests.
  - `Transmit p ds`: each datagram laid out in the scratch buffer,
    packet by packet `sealInPlace` then `protectHeader`, copied out as
    one `ByteString`. A `KeyId` not in the table is a bug and throws
    (E4's assertion).
  - `Replay ps`: `replay` each, in arrival order.
  - The rest (`Deadline`, `ToEndpoint`, `Dropped`, `Closed`) returned
    to the caller.
- A packet too short to sample (RFC 9001 Section 5.4.2) is dropped
  before the mask; **decision needed:** a new `DropReason`
  (`TooShortToSample`) or `Undecryptable`. A new one is recommended: an
  `Undecryptable` counts toward the integrity limit (Q4), and this packet
  never reached the AEAD.
- Tests of the shell alone: the Appendix A packets of RFC 9001 opened
  by `receive` and sealed by `perform` exactly (server Initial, client
  Initial, the ChaCha20 short header); a Retry with a bad tag dropped; a
  datagram whose first packet is a short header split by our ID's
  length; the 1-RTT copy made before unmasking.
- Duvet: citations for Section 5.4.2's sample (shell), Section 5.8's
  tag check, RFC 9000 Section 12.2's per-packet processing.

**3.3c, the handshake tests.** A harness in the shell's test suite:
two shells over an in-memory, lossless link with a fake clock; every
datagram recorded with its direction, time and size; the test decides
when each is delivered, so it can hold one back or deliver it again.
The server's `NewConn` is made by the test from the client's first
Initial (the endpoint is step 3's). Certificates from
`hyperdrive-tls/test/data`. The tests are the outline's list, with the
review's cases:
- both sides confirmed; ALPN `hq-interop`; each side's parameters as
  the other sent them; a client's Initial and Handshake coalesced from
  the server, completed (E1);
- every datagram with an Initial at least 1200 octets; at the server a
  short one dropped but its octets credited (G6: the client accepts
  short ACK-only ones);
- before validation, at every point of the transcript, the server's
  octets sent at most three times those received;
- the stopped flight: `csFlightCap` (at least 1200, C5) holds the
  certificate back until the client's next datagram, then all of it;
  the chain long enough (`chain.pem`) that the cap matters at 3600;
- keys discarded when Section 4.9 says, nothing sealed with them after
  (E4), the retransmitted Finished dropped as `KeysDiscarded` (G8);
- 1-RTT packets before the server completes: PINGs sealed by the test
  with the client's 1-RTT key, delivered while the Finished is held;
  ten buffered and processed after confirmation, the eleventh
  `BufferedKeysFull` (G8);
- a Retry built by the test (`retryPacket`, its tag): the client's new
  Initial keys, its token, the same ClientHello from offset 0 (E5), the
  server's `retry_source_connection_id` checked; a second Retry and
  one with an empty token discarded;
- a HelloRetryRequest (the client offers a group the server does not
  prefer): the handshake still completes (it is C6's case, before
  aioquic);
- each of the three suites through a whole handshake, if AWS-LC lets a
  test choose TLS 1.3's suite (`SSL_CTX_set_ciphersuites` or AWS-LC's
  equivalent; **to check**; if not, AES-128 and AES-256 by key
  preference and ChaCha20 left to RFC 9001 Appendix A.5);
- after `Shutdown` at both, the key table empty (G7), every secret
  wiped (`quicTakenWiped`).
- A property over the handshake: random certificate (of the five),
  group, flight cap, ID lengths (8 to 20), with and without Retry; each
  run completes and keeps the invariants of `SendScenario` at every
  datagram, checked on the recorded transcript.

**3.3d, the interface and the flow test.** `docs/quic-interface.hs`
brought to what was built (`admitPacket`, `Admit`, `Opening`,
`InitialKeys`, `Replay`, `PacketBuffered`, `RetryReceived`,
`TlsFailed`, `KeysDiscard` by `KeyId`, the shell's real signatures);
`spike/quic-flows/Flows.hs` updated so every new input has its producer
and every output its consumer.

Mutants: the shell's (each a one-line mistake: the TLS events in another
order, keys numbered twice, `PacketBuffered` after unmasking, the Retry
tag over the wrong ID, no `DatagramArrived`, the next packet admitted
before the last's `TlsProvide`, a discarded key kept in the table), and
any of the core's that the handshake tests now catch and the unit tests
did not.

Not in 3.3: allocation and speed (the copy into a pinned buffer per
datagram stays until the UDP driver gives one; measured then), UDP
(3.4), loss.

Questions for the user:
1. The too-short packet: a new `DropReason`, or `Undecryptable`?
2. The shell concrete in IO over AWS-LC, rather than the interface's
   `Shell m` record with a `NullCrypto` for tests? Recommended: concrete.
   Choice A put real AWS-LC on both sides of the tests, and the core's
   tests already run without crypto; `NullCrypto`'s check (code keeping
   references into a buffer that is rewritten) is covered by the
   shell's own copy-before-unmask test.
3. Review by Fable before building, as for part 3?

### Part 3.3: changes after Fable's review and the survey (2026-12-04)

Fable reviewed the plan above (`~/src/quic-survey/fable-step2-part3.3-review.md`:
2 errors, 5 concerns, 10 gaps, 5 suggestions), and a survey of ngtcp2,
quinn, quiche and picoquic answered four questions the review raised
(`~/src/quic-survey/notes/step3.3-survey.md`). Each finding was checked
against the code before being taken in. Where this section and the
plan differ, this section holds.

Decided by the user on 2026-12-04, as recommended:
- **The too-short packet is `TooShortToSample`**, a new `DropReason`,
  not counted toward the integrity limit (RFC 9001 §6.6 counts "received
  packets that fail authentication"; ngtcp2, quinn and quiche agree).
  The walk ends there, as for every parser discard. Step 5's
  stateless-reset comparison (RFC 9000 §10.3.1) attaches to this path
  as well as to `Undecryptable` and "not ours" (all four implementations
  check it there); a test asserts `failedDecryptions` stays 0.
- **The shell is concrete IO over AWS-LC,** on Fable's three
  conditions: one reused receive buffer (C2 below); `Shell m` and
  `NullCrypto` removed from `docs/quic-interface.hs` and Q4's "Testing"
  text in 3.3d; and `openPacket` / `sealPacket` as separate functions
  (C3).
- **Early 1-RTT is tested both ways (E1).**

Errors:
- **E1, the hand-sealed 1-RTT PINGs closed the client.** The server
  acknowledges them, and the client never sent those packet numbers, so
  the ACK is a PROTOCOL_VIOLATION (`Connection.hs:420`, `Space.hs:221`).
  No surveyed implementation tests it that way. Now two tests:
  - (a) **`Probe` built early** (the interface's input, planned for step
    4's PTO): `step` with `Probe` queues a PING at the highest level with
    write keys, sent by the step's `send` as HANDSHAKE_DONE is (quinn's
    `Connection::ping` does the same). Test: the client completes (its
    Finished sent and held back), a `Probe` makes its 1-RTT PING, that
    datagram reaches the server first and is buffered, the Finished
    follows, the server replays it and acknowledges a packet number the
    client did send. A mutant: the PING not ack-eliciting.
  - (b) **The buffer's limit at the server alone** (as ngtcp2's
    `buffer_pkt` and picoquic's `not_decrypted_stash_test` do): eleven
    PINGs sealed by the test with the client's 1-RTT key, delivered while
    the Finished is held; ten replayed, the eleventh `BufferedKeysFull`;
    nothing the server sends after is delivered to the client, and the
    test asserts nothing about the client.
- **E2, the stopped flight could not be built as written.**
  `csFlightCap` is a fixed cap (`allowance`, `Connection.hs:628-633`):
  the client's next datagram does not raise it, and what releases the
  rest is validation on the client's first Handshake packet. The part 3
  note's C5 ("the client's padded Initial ACK of it supplies the
  allowance for the rest") is true of the 3x limit only, not of the cap.
  No test chain reaches 3600 octets (`chain.pem` is two certificates),
  and with the default `X25519MLKEM768` a cap below about 2400 deadlocks:
  the ServerHello spans two Initials, the second datagram needs 1200 of
  allowance, and without the whole ServerHello the client has no
  Handshake keys to validate with. quiche's tests hit the same wall
  (`quiche/src/tests.rs:952`: a five-certificate chain and a group
  without ML-KEM). Now two tests, both with X25519:
  - **the 3x limit itself:** a test chain of five RSA certificates in
    `hyperdrive-quic-shell/test/data`, so the flight passes 3600 after one
    1200-octet ClientHello; the server sends exactly up to the limit,
    and the rest after the client's padded Initial ACK;
  - **the cap:** at least 1200 (the ServerHello and the first Handshake
    packet share a datagram with X25519); the rest follows the server's
    processing of the client's first Handshake packet (validation).
  - The property draws the cap only for X25519, from the safe range, and
    no cap with the hybrid group.

Concerns:
- **C1, `Replay` before `Transmit`.** The core outputs `Replay` before
  the step's own `Transmit`, so HANDSHAKE_DONE (packet number 0) would
  leave after the replayed packets' ACKs. The shell seals every
  `Transmit` of a step before performing that step's `Replay`. The
  transcript check "per level, packet numbers increase in sending order"
  catches the mutant.
- **C2, the receive buffer.** The core keeps slices of what it is given
  (the peer's connection ID from `opScid`, `Connection.hs:403`; the
  Retry's fields; out-of-order CRYPTO pieces, `Space.hs:263-267`).
  One receive buffer per connection, reused for every datagram, as
  ngtcp2's `decrypt_buf` (`ngtcp2_conn.h:557`); `PacketOpened` carries a
  copy of the plaintext, `PacketBuffered` a copy of the protected
  packet, and the shell copies `opScid` and a Retry's ID and token. Any
  reference kept by mistake is then overwritten by the next datagram,
  which the handshake tests see at once: the check `NullCrypto` was for.
  A mutant: the plaintext not copied.
- **C3, Appendix A.** `receive` and `perform` don't expose the bytes.
  The shell has `openPacket` (mask, unmask, `planOpen`, AEAD; the
  `Opening` and plaintext) and `sealPacket` (seal, protect), tested
  against RFC 9001 Appendix A exactly; `receive` is tested on A.2 for
  its effect (the server core given the ClientHello's CRYPTO).
- **C4, keys freed at once.** `KeysDiscard` calls `finalizeForeignPtr`
  in production, not only in tests: the table is the only holder, and
  E4 guarantees no `OutPacket` names a discarded key.
- **C5, test data.** The shell's certificates are its own,
  `hyperdrive-quic-shell/test/data`, in `extra-source-files`; the Nix
  build cannot reach another package's directory. The package joins
  the duvet loop in `flake.nix` if its tests cite RFC text.

Gaps:
- **G1, post-handshake CRYPTO.** After completion `SSL_do_handshake`
  returns at once (AWS-LC `ssl_lib.cc:808`); 1-RTT CRYPTO needs
  `SSL_process_quic_post_handshake`. 3.3a adds
  `hd_tls_quic_post_handshake` / `quicPostHandshake`, and the shell calls
  it for a client's `TlsProvide` after `Done`, failures mapped as for
  `handshake`. Without it the part 3 note's C2 (a refused KeyUpdate
  closes with 0x010a) cannot happen.
- **G2, a second `TlsDone`** set a confirmed client back to `Complete`
  (`Connection.hs:530`). The core ignores it (`unless (cTlsDone c)`), a
  `ConnectionTests` test and a mutant; the shell keeps its flag.
- **G3, a Retry's Destination Connection ID** was never checked (a
  Retry bypasses `admitPacket`). The shell refuses one not addressed to
  `connOurId` as `WrongConnectionId`, before the tag (RFC 9000 §5.2.1);
  a test and a mutant.
- **G4, the parser's other discards** (`Truncated`, `FixedBitZero`,
  `ConnectionIdTooLong`, `OtherVersion`, `VersionNegotiationReceived`)
  become `PacketDropped (Unparseable d)`, one new `DropReason` carrying
  the parser's reason, counted (the datagram was already credited). A
  test: a datagram starting with a zero Fixed Bit is counted and nothing
  else happens.
- **G5, the stateless-reset hook.** The interface's `PacketUndecryptable`
  had "first packet?" and the datagram's last 16 octets; as built it has
  neither. Nothing to build until step 5; 3.3d records in the interface
  where the comparison will attach (see the decision above).
- **G6, timers in the harness.** It keeps each side's latest `Deadline`
  and steps that side with `Timeout` when the test moves the clock past
  it, before delivering the next datagram; otherwise HANDSHAKE_DONE is
  never acknowledged.
- **G7, a corrupted packet.** One octet flipped in the Handshake packet
  of a recorded server datagram (an Initial and a Handshake packet): the
  Initial's CRYPTO still reaches TLS, the Handshake packet is
  `Undecryptable`, `failedDecryptions` is 1 (RFC 9000 §12.2: "MUST
  attempt to process the remaining packets"), and the intact datagram
  delivered after completes the handshake. The same test covers a
  server Initial sealed with the keys from before a Retry, at the client.
  Two mutants: an open failure not counted; the walk stopping at it.
- **G8, the three suites.** AWS-LC 5.12.0 has `SSL_CTX_set_ciphersuites`
  (`ssl.h:1757`), which limits the server's choice and the client's
  offer. 3.3a adds `hd_tls_config_set_ciphersuites` and `csCiphersuites
  :: Maybe ByteString` in `ConfigSettings`; the suite test sets it on the
  server. Without it AES wins on AES hardware and ChaCha20 never runs. A
  mutant: the setter ignored.
- **G9, groups.** The deterministic tests run with X25519; the HRR test
  pins the client to `P-256:X25519`, so the server, preferring X25519,
  asks again; the property draws from all three groups, and its
  invariants don't depend on how many Initial datagrams each side sends.
- **G10, mutants added** to the shell's list: Initial secrets given to
  the wrong role; the plaintext handed on with the tag; a too-short
  packet counted as a failed decryption; the Retry's ID unchecked;
  `TlsDone` given twice; `Replay` before `Transmit`; the plaintext not
  copied; `quicPostHandshake` not called; an open failure not counted;
  the walk stopped at it.

Suggestions taken:
- **S1:** `quicProvide` refusing (a level TLS is not reading,
  `ssl_lib.cc:782-785`) is a bug in the core, thrown, not `TlsFailed`.
- **S2:** one loop owns the `Conn`: a work list of pending outputs and
  pending packets, drained in order, instead of `receive` calling
  `perform` calling `replay`. The ordering rules (E1 of the part 3
  review, C1 here) live in that one loop. The `Shell` and the `Conn` are
  in one `IORef`.
- **S3:** one ALPN list: the shell builds the TLS `Config` from the
  core's `csAlpn`.
- **S4:** on an exception in the shell (a `KeyId` not in the table), the
  session and every key are freed before it is rethrown, so "every
  secret wiped" holds on failure too.
- **S5:** "keys first, then sends" depends on AWS-LC's callback order,
  which Fable checked in 5.12.0: server `tls13_server.cc:802, 813-816,
  918-922, 994-998, 1199-1202`; client `tls13_client.cc:506-517, 908,
  912-917`; and `ssl.h`'s guarantee that a level's
  `add_handshake_data` never comes before its `set_write_secret`. A
  mutant: sends before keys.

From the survey, handshake tests added to 3.3c (each needs no loss
recovery):
- a bogus packet coalesced in front of good ones;
- the server offering no ALPN the client offered: alert 120, 0x0178;
- a ClientHello across two Initials (the hybrid group does this);
- after a Retry, the server's transport parameters naming the wrong
  connection IDs: TRANSPORT_PARAMETER_ERROR at the client.

Left to step 4, since they need loss recovery or timers: a first flight
lost from either side; the client's ACK lost while the server is held
by the 3x limit; the server on its timers alone with no reply. The
integrity limit reached is part 6's.

Public types this changes (the user's decision, taken above): `Input`
gains `Probe`; `DropReason` gains `TooShortToSample` and `Unparseable`;
`hyperdrive-tls`'s `ConfigSettings` gains `csCiphersuites`, and it gains
`quicPeerTransportParams` and `quicPostHandshake`.

### As built: part 3.3a (2026-12-04)

`hyperdrive-tls`, as planned: `csCiphersuites`
(`hd_tls_config_set_ciphersuites`), `quicPeerTransportParams`,
`quicPostHandshake` (a `safe` call, as `handshake` is), and the alert
starting at -1, with `quicAlert` now `Maybe Word8`. Four tests (each
side's parameters as the other set them, none before; alert 120 when no
ALPN is shared; each of the three suites chosen by the server, its keys
sealing as Haskell-made keys of that suite do; a KeyUpdate in 1-RTT
CRYPTO ignored by `handshake` and refused by `quicPostHandshake` with
unexpected_message, 10). `prop_quic`'s handshake loop became
`quicSessions` / `quicHandshake` for them. 6 mutants; the changed
files' 44 all caught.

### As built: part 3.3b (2026-12-05)

`hyperdrive-quic-shell`, one module `Hyperdrive.QUIC.Shell`: a
`ShellConfig` (TLS's configuration and the core's settings, made once;
TLS's ALPN list is the core's, S3), `newServer`, `newClient`, `receive`,
`input` (`Timeout`, `Shutdown`), `closeShell`, and for tests
`shellConn`, `liveKeys`, `keyFor`, `wipedAtFree`, `unmaskInPlace`,
`sealPacket`. 8 tests: Appendix A.2, A.3 and A.5 through the shell's
unmask and seal; A.2's datagram through `receive` at a server (TLS
reads the ClientHello and, since it offers no ALPN, answers 120); a
Retry not for us, one with a bad tag, then a good one (the next
Initial carries its token to the Retry's ID); a packet too short to
sample (not a failed decryption); a Fixed Bit of zero (counted); and a
handshake between a client and a server shell, both confirmed, TLS's
secrets wiped when freed, no key left after `Shutdown`. 11 mutants.
In the core: G2's guard (a test, a mutant).

Where it differs from the plan:
- **S2:** no separate work list. Outputs are performed in order as they
  come, TLS's answer stepped at once (nesting is one level deep: a `Tls`
  step never asks TLS again); `Replay` only records the packets, which
  run once the entry point's datagram is done. That meets C1 (every
  `Transmit` of the step is sealed before any replay) and keeps the one
  receive buffer safe: a replay mid-datagram would overwrite the
  packets after it. The `Conn` and the shell's state are one `IORef`.
- **S1 not taken:** `quicProvide` refusing closes as `TlsFailed`, not as
  a bug, since the peer can cause it (a flight over AWS-LC's limit).
- **G4:** three drop reasons, not two: `TooShortToSample`, `Unparseable
  Discard` (truncated, Fixed Bit zero, an ID over 20 octets), and
  `UnknownVersion` (another version, or Version Negotiation).
- A replayed packet is stepped at the time it arrived (C1 of part 3),
  so its ACK delay counts from then.
- `hyperdrive-tls` gained `freePacketKeys` and `freeSession`
  (`finalizeForeignPtr`, C4).
- **S5:** the order of TLS's keys and writes within one `Tls` step does
  not matter to the core: a `TlsSend` only queues outgoing CRYPTO, and
  keys close a lower level's incoming CRYPTO. The mutant swapping them
  survived as equivalent and was removed.
- RFC 9000 §17.2.5.2#3 (a Retry's tag) is MECHANICAL: the shell checks
  it for the test client.
- Mutants left for 3.3c, whose tests reach them: replays before the
  step's `Transmit`, `quicPostHandshake` not called, an open failure not
  counted, the walk stopped at it, a plaintext not copied.

**A bug from 3.2, found by the first handshake:** a long header's
Length was short by the packet number's octets. `packet` gave
`longHeader` the payload's length less `pnLen`, and `longHeader` adds
`pnLen` itself. 3.2's tests and the ngtcp2 check read each packet alone
and decoded its frames from the payload directly, and the parser
accepts a Length shorter than what follows it, so nothing noticed until
a real receiver split a real datagram. Fixed, and `readDatagram` (used
by every send test and the random scenarios) now lays out the whole
datagram as sealing would and splits it with `parseDatagram`, requiring
each packet to start and end where it was put; with the old line, ten
tests fail. Two mutants restore the old line.

### Part 3.3c: the plan (2026-12-05)

The handshake tests from the 3.3 plan and its changes section, made
concrete against what 3.3b built. Two changes in the core (the `Probe`
input, and nothing else unless a test finds a bug), the rest in
`hyperdrive-quic-shell/test`. One commit, or two if `Probe` goes first
with its core test.

**The core: `Probe` (E1a).** `Input` gains `Probe`. `Conn` gains
`cPing :: Bool`, set by `Probe`. `packet` adds a PING frame (after the
ACK, before HANDSHAKE_DONE and CRYPTO) when `cPing` is set and the level
is the highest with a write key that is not discarded; the packet is
then ack-eliciting, and `cPing` is cleared when it is built. If nothing
can be sent (the amplification limit), the PING stays owed. `Probe`
after `Ended` is ignored, as every input is. A `ConnectionTests` test (a
client at `Complete` sends a 1-RTT packet holding only PING, and a
second `Probe` another) and two mutants: the PING not ack-eliciting;
the PING at the lowest level with keys (a Handshake packet).

**The harness** replaces `pump`. A `Link`: both shells, the clock, two
queues of datagrams in flight, each side's latest `Deadline`, and the
transcript `[(To, Time, ByteString)]` of everything either side sent,
in order. Operations:
- `flush`: deliver everything queued in order, firing a side's timer
  with `Timeout` when nothing is queued and the clock passes it (G6),
  until both are quiet (a bound of 200 steps, failing the test beyond);
- `held :: To -> IO [ByteString]` and `deliver :: To -> ByteString ->
  IO ()`, so a test can take what is queued and deliver it in its own
  order, more than once, altered, or not at all;
- `outputsOf :: To -> IO [Output]`, everything a side gave the caller.
The server's `NewConn` is made from the client's first datagram, as
`acceptFirst` does now, with the Retry fields when a test asks.

**Test data.** `hyperdrive-quic-shell/test/data` gains `rsa5.pem` /
`rsa5.key`: a leaf and four intermediates, RSA-2048, so the server's
first flight passes 3600 octets with X25519 (C5, E2); and copies of
`hyperdrive-tls`'s `rsa`, `p384`, `ed25519` for the property. Made once
with `nix shell nixpkgs#openssl` by a script kept beside them
(`make-chain`), committed with its output; the certificates do not
expire for 100 years. All in `extra-source-files`.

**The tests** (each `once`, X25519 unless it says otherwise):
1. *Confirmed, parameters, ALPN* (extends `handshake`): both
   `Confirmed`; ALPN `hq-interop`; each side's `connPeerParameters` as
   the other's `ourTransportParameters`; the server's endpoint told once.
2. *Initials padded:* on the transcript, every datagram carrying an
   Initial the client sent is at least 1200 octets, and every one the
   server sent with an ack-eliciting Initial.
3. *The 3x limit* (`rsa5`): after the client's ClientHello (1200), the
   server has sent exactly 3600 with Handshake CRYPTO still unsent
   (`cryptoUnsent`). A duplicate of the client's first datagram is then
   delivered: dropped as `DuplicatePacket`, still counted (RFC 9000
   §8.1: "datagrams that contain packets that are all discarded"), and
   the server sends up to 7200 and no further. The client's replies
   then validate the address and the rest goes. At every point before
   validation, sent ≤ 3 × received. **Correction to E2:** with X25519
   the client's first reply carries a Handshake packet, so what
   releases the rest is validation, not the 3x credit of a padded
   Initial ACK; the duplicate datagram is what tests the credit alone.
4. *The cap* (`rsa5`, `csFlightCap = Just 1200`): the server's first
   datagram is the ServerHello and the start of its Handshake flight,
   1200 octets, and nothing more until the client's reply validates;
   then the rest; the handshake completes.
5. *Key discard (RFC 9001 §4.9):* the client discards Initial keys when
   it first sends a Handshake packet, the server when it first opens
   one, both Handshake keys at confirmation; after each, no datagram on
   the transcript from that side carries that level (checked by long
   header type, which the parser reads without keys). The client's
   Finished delivered a second time after confirmation is `Dropped
   KeysDiscarded` at the server (G8).
6. *Early 1-RTT through the client (E1a):* the client completes; its
   Finished datagram is held; `input client Probe` sends a 1-RTT PING;
   it reaches the server first and is buffered (`connBuffered` 1); the
   Finished follows; the server replays and acknowledges the PING's
   packet number, and the client, given that ACK, is `Confirmed`, not
   closed.
7. *The buffer's limit at the server alone (E1b):* the client's 1-RTT
   write key (`writeKey ApplicationSpace`, `keyFor`) seals eleven PINGs
   by `sealPacket` with `shortHeader` to the server's ID, numbers 0 to
   10, delivered while the Finished is held: ten buffered, the eleventh
   `Dropped BufferedKeysFull`; then the Finished: the server
   `Confirmed`, its 1-RTT `receivedRanges` 0..9. Nothing the server
   sends after is delivered.
8. *A corrupted packet (G7):* one octet flipped inside the Handshake
   packet of the server's first datagram: the Initial's ServerHello
   reaches TLS (the client has Handshake keys), the Handshake packet is
   `Undecryptable`, `failedDecryptions` 1; the intact datagram
   delivered after completes the handshake. And a server Initial sealed
   with the Initial keys from before a Retry, at a client that took the
   Retry: `Undecryptable`.
9. *A bogus packet in front:* a long-header Initial with the right
   connection IDs and a random payload, coalesced before the server's
   first datagram: `Undecryptable`, and the real Initial and Handshake
   packets after it are processed (RFC 9000 §12.2), so the handshake
   completes.
10. *Reordered within a level* (`rsa5`): the server's flight is three
    datagrams; the third is delivered before the second. Its Handshake
    CRYPTO waits, out of order, in the core (a slice the shell must
    have copied: the C2 mutant), and the handshake completes.
11. *Retry:* the test answers the client's first Initial with a Retry
    (new ID, a token, the tag); the client's next Initial goes to the
    Retry's ID with the token and the ClientHello from offset 0 (E5);
    a server made with `ncRetryScid`, `ncOriginalDcid` and `ncValidated
    = True` completes the handshake, and the client accepted its
    `original_destination_connection_id` and `retry_source_connection_id`.
    A second Retry after that is `RetryDiscarded`.
12. *Wrong IDs after a Retry:* as 11, but the server's `ncOriginalDcid`
    is not the client's: the client closes with
    TRANSPORT_PARAMETER_ERROR.
13. *HelloRetryRequest (G9):* the client's groups `P-256:X25519`, the
    server's `X25519`: the server asks again, the handshake completes,
    and the client sent two ClientHellos (the Initial CRYPTO it sent is
    longer than one).
14. *A ClientHello across two Initials:* the client's group
    `X25519MLKEM768`: its first flight is two datagrams, the server is
    made from the first, and the handshake completes.
15. *The three suites (G8):* the server's `csCiphersuites` set to each;
    the handshake completes, and the client's 1-RTT write key seals as
    keys of that suite made from its `packetKeysSecret` do (as 3.3a's
    test checks).
16. *No shared ALPN:* the client offers `h3` only: the server closes
    with 0x0178 (`Closed`, `cryptoError 120`), its keys freed.
17. *A refused KeyUpdate (part 3 C2, G1):* after confirmation, a 1-RTT
    packet sealed with the server's write key, at the server's next
    packet number, carrying CRYPTO with a KeyUpdate at the server's
    next 1-RTT CRYPTO offset: the client closes with 0x010a. Without
    `quicPostHandshake` TLS ignores it (the deferred mutant).
18. *After `Shutdown`*, in every test that completes: both key tables
    empty, the server's TLS wiped when freed.

**The property** (100 runs): certificate (`ec`, `p384`, `ed25519`,
`rsa`, `rsa5`), group (`X25519`, `P-256`, `X25519MLKEM768`), the cap
(only for the two classical groups: none, or 1200 to 4000), the server's
and client's ID lengths (8 to 20), with or without a Retry. Each run
completes, `Shutdown` leaves no key, and on the transcript:
- every client datagram with an Initial is at least 1200 octets;
- before validation, the server's octets sent at most 3 × received at
  every point;
- per level and side, packet numbers increase in sending order (C1).
  The harness reads them by unmasking copies: Initial with keys the
  test derives from the IDs, 1-RTT with the sender's write key (kept
  until `Shutdown`), Handshake with the sender's write key read after
  each entry point while it is still in the table; a Handshake packet
  whose key is gone by then is skipped and counted, and the run fails
  if every one was skipped.

**Mutants.** The five left from 3.3b, and which test catches each:
replays before the step's `Transmit` (the property's order, test 6);
`quicPostHandshake` not called (17); an open failure not counted (8);
the walk stopped at it (9); the plaintext not copied (10). The two
`Probe` mutants. Any of the core's that the shell's tests newly catch
are left as they are; any that survive both suites, and any bug found,
are recorded in the as-built note.

**Duvet:** test citations for RFC 9000 §8.1 (counting discarded
datagrams), §12.2 (the remaining packets processed), RFC 9001 §4.9.1
and §4.9.2 (key discard), copied exactly from the RFC text.

Not in 3.3c (step 4's, needing loss recovery): a lost first flight from
either side; a lost client ACK while the server is held by the limit;
the server on its timers alone.

Questions for the user:
1. `Probe` without an argument now, or the interface's `Probe Word64`
   with `ProbeAcked`? Recommended: without. `ProbeAcked` needs to know
   when a particular packet is acknowledged, which is step 4's loss
   recovery; 3.3d records that the argument and the answer come with it.
2. The packet-number order check by the harness unmasking copies (no
   change to the shell), or a test hook in the shell that records each
   sealed `(KeyId, number)`? Recommended: the harness, as above; the
   hook would put test code on the sending path.

### Part 3.3c: changes after Fable's review (2026-12-05)

Fable reviewed the plan above (`~/src/quic-survey/fable-step2-part3.3c-review.md`:
3 errors, 8 concerns, 8 gaps, 6 suggestions) and ran the sequences it
depends on with a tracer: two real shells over an in-memory link, and
five-certificate RSA chains made with openssl. Where this section and
the plan differ, this section holds.

Decided by the user, as recommended: **`Probe` takes no argument**
(nothing can produce `ProbeAcked` before step 4's loss recovery), and
**the harness reads packet numbers by unmasking copies**, with no hook
in the shell.

Errors:
- **E1, test 3's numbers.** After the ClientHello the server sends
  3588, not 3600: a datagram of Handshake packets alone is 1194, since
  `cryptoFrames` reserves 11 octets of frame overhead
  (`Connection.hs:777`) and uses 5 or 6, and nothing pads a datagram
  without an Initial. With five RSA-2048 certificates the flight is
  4567 octets, so after the duplicate's credit nothing is held back.
  Now two tests: **the 3x limit** with five RSA-4096 certificates (a
  7524-octet flight: 3588, then the Initial ACK's credit to 7170, then
  the Handshake ACK validates and the last 354 go), asserting at each
  pause that sent ≤ 3 × received and the next datagram would not fit;
  and **the credit of a discarded datagram** (RFC 9000 §8.1) with the
  RSA-2048 chain: 3588, the duplicate ClientHello dropped and counted,
  then the rest (to 4567). Tests do not assume exact fill (S1).
- **E2, the "correction to E2" is withdrawn.** The shell performs each
  packet's TLS step before admitting the next, and that step sends: the
  client's first reply is a padded Initial ACK alone, its Finished
  follows in a Handshake datagram of its own. The padded Initial ACK
  does supply 3x credit, as part 3's C5 said; validation comes with the
  second reply.
- **E3, the Replay-before-Transmit mutant was caught by nothing.** One
  replayed PING only sets the ACK timer (`Space.hs:166-171`), so its
  step sends nothing; the property never buffers. Test 6 now uses two
  `Probe`s (the second replay sends an ACK at once), and test 7 checks
  the order of the server's 1-RTT packet numbers after the Finished
  (0, the HANDSHAKE_DONE, before the replays' 1..5).

Concerns:
- **C1, a bug in the core: Initial keys discarded before the datagram
  that uses them is sealed.** When a client's datagram coalesces an
  Initial with its first Handshake packet, `datagram` discards the
  Initial level (`KeysDiscard`) while building it, before `send` emits
  the `Transmit` naming the Initial key (`Connection.hs:608-612`,
  `662-663`, `330-336`); the shell frees the key, and sealing throws
  `ShellBug "no key"`. Unreachable in 3.3c only because of E2's order;
  step 4's retransmissions reach it. Fixed in 3.3c: the key actions of
  a send are emitted after its `Transmit`. `clientDiscards`
  (`SendTests.hs`) asserts the order, with a mutant.
- **C2, `Probe` at the Initial level** obeys the same rule as Initial
  CRYPTO (`initialCrypto`, `Connection.hs:648-653`): it goes only when
  the budget takes a padded datagram, so a server's PING neither
  breaks the 3x limit by padding nor goes unpadded (RFC 9000 §14.1);
  its octet is counted in `afterFixed`. A core test (a server with
  Initial keys only and less than 1200 of allowance: the PING stays
  owed, then goes padded once the allowance allows) and its mutant
  (S6). The note for 3.3d: `Probe` is the application's PING (quinn's
  `Connection::ping`), not step 4's PTO probe, which needs a level.
- **C3, test 8:** the intact datagram delivered after also gives
  `Dropped DuplicatePacket` for its Initial; expected. The flipped
  octet is in the Handshake packet's payload or tag, not its first
  octet, Length or IDs.
- **C4, tests 2 and 13 open Initials**, not only unmask them: the
  harness derives Initial keys from the IDs. Test 2's "ack-eliciting"
  and test 13's two ClientHellos are read from the frames.
- **C5, test 10:** three datagrams because the 3x limit stops the flight
  at 3588 (the RSA-2048 chain); the reordered third datagram's CRYPTO
  waits in the core as a slice, overwritten when the second is copied
  into the reused buffer: the only test that catches the plaintext
  copy's mutant, and its comment says so.
- **C6, test 4:** the client's two replies delivered separately: the
  padded Initial ACK releases nothing under the cap, the Handshake ACK
  (validation) does.
- **C7, the property's packet-number check:** the Handshake write key is
  always still in the table after the entry point that sent with it
  (both discards come before `send`), so no Handshake packet may be
  skipped; numbers decoded with `decodePacketNumber`.
- **C8:** the second `Probe` mutant's level is the lowest with keys,
  Initial in `clientDone`'s state, not Handshake; still caught.

Gaps, all added:
- **G1:** the client's two replies reordered (the Finished before the
  Initial ACK): the handshake completes, the late Initial ACK `Dropped
  KeysDiscarded`.
- **G2:** test 1 asserts HANDSHAKE_DONE acknowledged (`largestAcked` of
  the server's 1-RTT space is packet 0), which needs the harness's
  timers (part 3.3 G6).
- **G3:** `UnknownVersion` through the shell: a version-2 long header at
  a client, dropped and counted, nothing else.
- **G4:** the mutant from the 3.3 plan, "the next packet admitted before
  the last's TLS step" (`walk` processing the rest first), was never
  added; test 1 catches it.
- **G5:** test 11's server ID differs from the Retry's Source Connection
  ID, so the client's move to the server's Initial ID and both
  `initial_source_connection_id` and `retry_source_connection_id` are
  checked.
- **G6:** `ShortInitialDatagram` through the shell: a client Initial
  sealed by the harness in a datagram under 1200, dropped at the server
  but counted, with a mutant on the size the shell passes.
- **G7:** the property draws occasional duplicates and swaps of two
  adjacent datagrams from the same side.
- **G8:** test 7 checks the order of the server's six queued datagrams
  (E3).

Suggestions taken: S1 (no exact fill assumed), S2 (two chains,
`rsa5-2048` and `rsa5-4096`; AWS-LC's client accepts both), S3
(`connDiscarded` recorded after every entry point, placing test 5's
boundaries on the transcript), S4 (the property's 3x check is vacuous on
Retry runs, `ncValidated = True`, and says so), S5 (several `Deadline`s
from one entry point are harmless; the harness keeps the last), S6
(above, C2).

The survey (`~/src/quic-survey/notes/step3.3c-survey.md`):
- **C1's fix.** Every surveyed implementation seals each packet as it
  finishes it, so the coalesced Initial is protected before the Initial
  keys go (ngtcp2 `conn_write_handshake_pkts`, quinn's
  `finish_and_track` then `discard_space`, quiche, neqo, picoquic).
  quic-go discards after the whole datagram is sealed, which is the
  order of our fix. None has a test that the coalesced Initial still
  opens after the discard, so ours is new.
- **`Probe`.** quinn's `ping()` is the same rule as ours: the highest
  space with keys, through the normal Initial padding and the
  amplification check. quiche's is similar. ngtcp2 and picoquic have no
  application PING. In quinn a PING still owed in a level that is
  discarded is dropped. Ours is one flag for the connection, not one
  per level, and is placed when a packet is built, so it moves up to
  the new highest level instead.

### As built: part 3.3c (2026-12-05)

**The core.**
- `Input` gains `Probe`, which takes no argument. A connection-wide
  flag places one PING at the highest level that has a write key and is
  not discarded. In an Initial it goes only when the datagram can be
  padded within the limit. Its packet is ack-eliciting.
- A send's key actions now follow its `Transmit` (C1's bug). This uses
  `held`, which collects what building the datagrams emits.
- The room check in `packet` now covers every fixed frame (ACK, PING,
  HANDSHAKE_DONE), not only the ACK.
- The random sending scenarios draw `Probe` as well.
- New core tests:
  - `probe`: one 1-RTT PING at a completed client, recorded as
    ack-eliciting; a second `Probe` sends a second PING, and nothing
    goes again on `Timeout`;
  - `probeAllowance`: a server with Initial keys and 900 octets of
    allowance sends nothing; with 1500 it sends one padded Initial PING;
  - `clientDiscards` now checks that no `KeysDiscard` comes before the
    `Transmit`.
- Four new mutants, and one updated for the changed line. All 85 of
  Connection.hs's mutants are caught.

**The shell's tests.**
- `test/Harness.hs` holds the `Link`. It reads every packet back with
  the sender's keys: Initial keys derived from the ID, and the others
  from the sender's table after each entry point.
- It checks these invariants after every entry point:
  - packet numbers increase per side and level;
  - no packet is left unread;
  - Initials are padded;
  - the server sends at most 3x what it has received before validation;
  - nothing is sent at a level after the entry point that discarded it.
- `test/HandshakeTests.hs` holds 18 tests and the property. The plan's
  tests are there, with the review's changes. The property runs 100
  cases under `checkCoverage` (it ran 400 when last checked): about half
  after a Retry, a quarter with a cap, a fifth with duplicates, and a
  third with the ClientHello across two Initials.
- `ShellTests` moved its fixtures to the harness. Its handshake test is
  now the first handshake test. It gained two tests: another version,
  and a short Initial at a server.
- The test data:
  - `make-chain` makes `rsa5-2048` (3931 octets of DER) and `rsa5-4096`
    (6491);
  - `rsa` and `p384` are copied from `hyperdrive-tls`.
- 7 new shell mutants: the five left from 3.3b, E1's (the walk out of
  order), and G6's (the datagram's size). All 18 are caught.

Where it differs from the plan and the review:
- **No Ed25519 in the property.** AWS-LC's client does not accept it, as
  `hyperdrive-tls`'s tests already note. The server then fails with
  handshake_failure, 0x0128. `rsa5-4096` takes its place.
- **Test 5's server boundary.** With a one-datagram flight, the client's
  Finished shares its datagram with its first Handshake packet. So the
  server first opens a Handshake packet, and discards its Initial keys,
  in the same step that confirms.
- **The second part of test 8** (a server Initial sealed with the keys
  from before the Retry) is in the Retry test, where the client has
  taken a Retry.
- **G7 takes duplicates only.** A swap can put a Handshake packet before
  the keys that open it, and without loss recovery its CRYPTO would
  never come again.
- **Two citations quoted from memory were wrong** (RFC 9001 §4.9.2 and
  §6), as has happened before. They are now copied from the RFC. The
  `bogusInFront` test now cites §12.2's receiver requirement, and the
  shell's `walk` cites it as the implementation.

### As built: part 3.3d (2026-12-05)

`docs/quic-interface.hs` now has the shapes step 2 built, and keeps the
design for what it hasn't (paths, streams, the endpoint, HTTP/3).
`nix develop -c ghc -fno-code -Wall docs/quic-interface.hs` passes with
no warnings.
- **Gone:** the `Shell m` record, `NullCrypto`, `receive` and `perform`
  over it, `KeyHandle`, `PacketNumber`, `ProbeAcked`.
- **The shell's real API:** `ShellConfig`, `newShellConfig`, `Shell`,
  `Sent`, `newServer`, the shell's `newClient` (primed in the file,
  where the core's has the name), `receive`, `input`, `closeShell`.
- **The core:** `newConn` returns its first outputs; `newClient` and
  `ClientStart` are added; `admitPacket` and `planOpen` have their
  built arguments.
- **Types brought to what was built:**
  - `KeyId`, `Generation`, `Admit`, `Opening`;
  - `Level` is `SpaceKind`;
  - `OutPacket` has `outPnOffset`;
  - `DropReason` has its built constructors, with `WrongPath` and
    `BeforeConfirmation` kept for paths;
  - `Discard` holds the parser's other discards.
- **Inputs:** `PacketOpened` and `PacketUndecryptable` carry an
  `Opening`. Added: `PacketDropped`, `PacketBuffered`, `RetryReceived`,
  `TlsFailed`, and a nullary `Probe`.
- **Outputs:** `InitialKeys` and `Replay` are added; `KeysDiscard` and
  `DeriveNextKeys` take a `KeyId`; `ToEndpoint HandshakeDone` is now
  `HandshakeCompleted`.
- **Where the stateless-reset check will go:** in the shell's walk,
  where it gives `PacketUndecryptable`, `TooShortToSample` or
  `WrongConnectionId` (G5). It is written on `PacketUndecryptable`.
- **`Transmit` keeps `PathId`.** Its comment says step 2 names the path
  by `PathInfo` until paths are built.
- **Unbuilt names renamed where they clashed with built ones** (the
  file is one module):
  - `Admission`'s `Refuse` is now `Reject`;
  - `DropCause`'s `Truncated` and `Unparseable` are now
    `TruncatedDatagram` and `NotQuic`.
- **Kept as designed:** `EndpointShell` stays a record; step 5 decides
  whether it becomes concrete IO.

`spike/quic-flows/Flows.hs`:
- Its glue now follows the built shell:
  - `start`: transport parameters, then `newConn`'s outputs;
  - `receive'`: `DatagramArrived`, then each packet of the datagram
    (packets are joined by `|`), through admit, unmask, plan and open;
  - parser discards, Retry tags and `Buffer` handled as the shell does;
  - replays drained after the datagram, and after each other entry.
- The shell's cryptography is stood in for by a `Crypto` record of log
  notes. This stand-in belongs to the spike; it is not an interface.
- New checks:
  - Initial keys are made before the first datagram;
  - an early 1-RTT packet is buffered, then replayed and opened after
    the Finished;
  - a five-packet datagram gives, in order: too short, undecryptable,
    no keys, not ours, opened;
  - a Retry with a good tag reaches the core, and one with a bad tag is
    dropped.
- GOAWAY's check is now only that HTTP/3's `Probe` reaches the core.
- 6 scenarios and 25 checks pass, and every input constructor is
  delivered.
- Four planted mistakes each fail it:
  - a walk that stops at the first packet (two checks, and
    `PacketUndecryptable` never delivered);
  - a dropped `Replay` (one check);
  - an extra output (a compile error);
  - an extra input (reported).

The design note's Q2 outline, Q4's "Testing", the GOAWAY paragraph and
the rows of "The interface, checked" are updated to match.

## Part 3.4: the plan (2026-12-05)

3.4 is the differential test of part 2's key handoff. Every part 3.3
test runs our client against our server: AWS-LC, our core and our shell
on both sides. So a key installed at the wrong level, direction or
suite passes there, as long as both sides make the same mistake.
aioquic 1.3.0 has its own TLS 1.3 and its own QUIC, and its AEAD and
HKDF come from Python's `cryptography`. A mistake shared by both of our
sides fails against it.

### What was checked first (2026-12-05)

These come from aioquic 1.3.0's source, as pinned by our nixpkgs, and
from one sandbox build.
- **aioquic has no HelloRetryRequest at all.** Its `tls.py` has no
  code for it.
  - Its client sends a key share for every group it supports: P-256,
    P-384, X25519, and X448 when the backend has it.
  - So our server never needs one, and C6 of the part 3 review (pin the
    server's group) has nothing to do.
  - Our client must offer a group aioquic supports first.
    `defaultConfigSettings` puts X25519MLKEM768 first, which aioquic
    lacks. Its server then fails silently: `assert shared_key is not
    None` (`tls.py`) raises an `AssertionError`, which the connection
    doesn't catch (it catches only `tls.Alert`), so no CONNECTION_CLOSE
    is sent.
- **A refusal it does send:** no common ALPN raises
  `AlertHandshakeFailure`, which closes with CRYPTO_ERROR + 40
  (0x0128).
- **Versions:**
  - aioquic's client sends version 1 Initials and lists versions 1 and
    2 in `version_information` (RFC 9368). Our server ignores that
    parameter and stays on version 1.
  - aioquic's server changes version only when the client sends
    `version_information`. Ours doesn't.
  - aioquic checks a peer's `version_information` only when it is
    present.
- **Suites:** the three, and `QuicConfiguration.cipher_suites` pins
  one.
- **After the handshake** aioquic sends NEW_CONNECTION_ID, as many as
  our `active_connection_id_limit` allows (2, so one frame). Our core
  acknowledges and ignores it (D4).
  - Its server sends HANDSHAKE_DONE.
  - Its server sends no session tickets unless a
    `session_ticket_handler` is set.
  - It has no NEW_TOKEN writer.
- **Retry:** aioquic's server sends one when started with
  `retry=True`.
- **Logs:** `secrets_log_file` writes an SSLKEYLOGFILE, and
  `quic_logger` writes qlog.
- **Loopback UDP works inside a Nix build sandbox.** A `runCommand`
  sent 1500 octets between two sockets on 127.0.0.1. So S4 holds: 3.4
  can be a flake check.
- **Our TLS client verifies nothing.** `hd_tls.c` never calls
  `SSL_CTX_set_verify`, so only aioquic's client checks a chain.
- **Certificates:**
  - `ec.pem` is self-signed (CA:TRUE, SAN localhost), so aioquic's
    client can take it as its `cafile`.
  - `make-chain` threw away the five-certificate chains' roots, so
    aioquic cannot verify those.

### The pieces

**The driver** is test-only, per D2: one connection, no endpoint.
- It lives in a new test suite, `hyperdrive-quic-shell-interop`, which
  depends on `network` and `process`.
- **As a server:**
  - binds 127.0.0.1:0 and waits for the first datagram;
  - reads its first packet's Destination and Source Connection IDs with
    `parsePacket`;
  - makes a `NewConn` with an 8-octet ID of ours and a reset token,
    then calls `newServer` and `receive`.
- **As a client:** `newClient` with an 8-octet random Destination
  Connection ID, server name `localhost`, and X25519 first.
- **The loop:**
  - waits on the socket until the earliest `Deadline`, then feeds
    `Timeout`;
  - sends each of `Sent`'s datagrams with `sendTo`;
  - stops at `Closed`, at the peer's report, or after 10 s, which
    fails with the transcript.
- **Time and paths:** time is `getMonotonicTimeNSec`, and `PathInfo`
  comes from the socket's own name and `recvFrom`'s address (IPv4).
- **The record:** every datagram each way, with its time; the outputs
  the shell gives back; then `shellConn`'s state, the peer's
  parameters, the discarded levels, `wipedAtFree`, and `liveKeys` after
  `closeShell`.
- **Reuses the harness:** both directions are read back with keys from
  our own table (`keyFor`). This also opens aioquic's packets, since we
  hold the read keys. The interop suite then checks the transcript
  against the `Link`'s invariants:
  - packet numbers rise;
  - Initials are padded;
  - at most 3x before validation;
  - nothing is sent at a level after its discard;
  - no packet is left unread.

**`scripts/aioquic-peer`** is Python, run with `python3.withPackages
(p: [p.aioquic])`.
- `client PORT` and `server CERT KEY`, with `--suite`, `--cafile`,
  `--retry` and `--log-dir` (the keylog and qlog, kept for diagnosis).
- It uses aioquic's asyncio `connect` and `serve`, with ALPN
  `hq-interop`.
- It prints `key=value` lines:
  - `handshake` (completed or the error);
  - `alpn`, `suite`, `version`;
  - our transport parameters as aioquic decoded them;
  - whether HANDSHAKE_DONE arrived (the client's
    `_handshake_confirmed`);
  - the close it received.
- Reading `QuicConnection`'s private `_remote_*` fields ties the script
  to 1.3.0, which nixpkgs pins.

### The runs (each a tasty test)

1. **aioquic's client to our server, once per suite:**
   - certificate `ec`, trusted as aioquic's `cafile`;
   - its report: the handshake completed, ALPN `hq-interop`, the pinned
     suite, HANDSHAKE_DONE received;
   - our parameters as it decoded them equal ours (the original
     Destination Connection ID is its first, the initial Source
     Connection ID is ours, the reset token, Q13's numbers);
   - our side: `Confirmed`, Initial and Handshake keys discarded, TLS
     freed with its secrets wiped, the client's parameters taken;
   - then aioquic closes, and our core ends `Closed` by `Peer` with
     NO_ERROR. This is the first CONNECTION_CLOSE in 1-RTT from another
     implementation.
2. **aioquic's client to our server with `rsa5-4096`** (6491 octets of
   DER):
   - the flight is past 3 x 1200, so our server waits for aioquic's
     Initial ACKs to grant the rest (C5). aioquic's client pads every
     datagram that carries an Initial, ACK-only ones included
     (`packet_builder.py:278`), so each grants 3600 octets;
   - the limit is now tested against a client that isn't ours, and
     aioquic checks the whole chain;
   - this needs the root: `make-chain` gains `NAME.root.pem`, and a new
     set `interop-rsa5-4096` is made. 3.3c's chains are left alone,
     since their sizes are in that part's tests.
3. **Our client to aioquic's server, once per suite:**
   - its report: the handshake completed, and our client's
     `initial_source_connection_id` as it decoded it;
   - our side: `Complete`, then `Confirmed` on HANDSHAKE_DONE; Handshake
     keys discarded; the server's parameters checked by the core
     (original and initial IDs);
   - its NEW_CONNECTION_ID acknowledged and ignored;
   - our client ends with `Shutdown`. Sending CONNECTION_CLOSE is part
     4's, so aioquic's script reports at completion and exits without
     waiting for an idle timeout.
4. **Our client to aioquic's server with `retry=True`:** a Retry from
   another implementation. New Initial keys from its Source Connection
   ID, its token, the same ClientHello from offset 0, and its
   `retry_source_connection_id` checked.
5. **Our client offering only ALPN `h3`** to aioquic's `hq-interop`
   server: aioquic closes in an Initial with handshake_failure, and our
   core ends `Closed` by `Peer` with 0x0128. This is a CONNECTION_CLOSE
   received in an Initial. A group mismatch can't be used for this
   test, because aioquic sends nothing back (above).

aioquic retransmits on its PTO (initial RTT 100 ms). A slow first step
on our side can bring a second Initial with CRYPTO we already have, and
the core takes it (the offsets are already received). The allowed drops
are listed per run (late Initials as `KeysDiscarded`, and duplicates).
Any other `Dropped` fails the run.

Loss on loopback is practically nil, but nothing recovers from it
before step 4. A lost datagram ends a run at the 10 s limit with its
transcript, not as a hang.

### Mutants

These are the mistakes 3.3c can't see, because both of our sides would
make them:
- `installed` (the shell's TLS keys) with Read and Write swapped: the
  client writes with the server's secret and the server reads with it,
  so our own handshake still completes;
- the suite of a key made from TLS's secret fixed at AES-128-GCM: our
  own handshake completes at every pinned suite;
- `InitialKeys`' role test inverted. RFC 9001 Appendix A through the
  shell may already catch this; if so, it is recorded as caught there.

`scripts/mutation-test` skips suites marked `buildable: False`, which
is how the flag below turns this suite off. So these mutants go in
their own file, run by `scripts/interop-aioquic --mutants`. Whether
`mutation-test` can take a suite and a file is **to check** when
building.

### The wiring

- The suite sits behind a flag `interop` (as `ngtcp2` is), so `cabal
  test` needs no Python. With the flag on, an unset `AIOQUIC_PEER`
  fails the suite; it is never skipped.
- `nix develop .#interop` has Python with aioquic, and
  `scripts/interop-aioquic` runs the suite with the flag.
- A flake check, `interop-aioquic`, builds `hyperdrive-quic-shell` with
  the flag and Python as a test tool. Each run takes under a second.

### Not in 3.4

- Loss and retransmission (step 4).
- A Retry from our server: the endpoint makes Retries (step 5).
- Sending CONNECTION_CLOSE (part 4).
- Key update (part 6). aioquic's `request_key_update` will test it
  then.
- Tickets and 0-RTT.
- ngtcp2's client as a second peer (D1's follow-up).
- A pcap of the transcript for Wireshark, with aioquic's keylog: built
  only if a failure needs it.

### Decided by the user (2026-12-05)

The user took all three recommendations: the suite goes behind a flag,
run by a script and a flake check; run 2 uses a new chain that keeps
its root; run 5 is included. Fable reviews the plan before anything is
built (`~/src/quic-survey/fable-step2-part3.4-review.md`).

### Questions for the user (answered above)

1. **The suite behind a flag, run by a script and a flake check?**
   Recommended: yes, as ngtcp2's suites are. The alternative puts
   Python in every `cabal test`.
2. **The chain run (2) with a new kept-root chain?** Recommended: yes.
   It is the only run that tests the amplification limit against
   another client. The alternative is `ec` only.
3. **The negative run (5)?** Recommended: yes. It is cheap, and it is
   the only CONNECTION_CLOSE received in an Initial.
4. **A review by Fable before building,** as for 3.3c?

### Part 3.4: changes after Fable's review (2026-12-05)

Fable reviewed the plan above
(`~/src/quic-survey/fable-step2-part3.4-review.md`): 4 errors, 8
concerns, 7 gaps, 7 suggestions. It ran each claim it could:
- the mutants, in a scratch worktree;
- aioquic against itself over loopback, in a plain, a Retry, an ALPN
  mismatch and a no-shared-group mode;
- the same inside a Nix sandbox;
- aioquic's TLS server fed AWS-LC's default key shares.

I checked each error against the sources before taking it in. Where
this section and the plan differ, this section holds.

Errors:
- **E1, the mutants:**
  - None of the plan's three is invisible to 3.3c.
  - **The full Read/Write swap fails 17 of 28 shell tests.** AWS-LC's
    server gets its 1-RTT write secret in its first TLS step. Swapped,
    that secret is installed as a read key, which closes the Handshake
    level's CRYPTO before the client's Finished arrives. The swap is
    symmetric in keys but not in time.
  - **The fixed-suite mutant would live in `hd_tls.c`.** There
    `prop_quicSuites` and the shell's `suites` test catch it, and
    `mutation-test` builds only the mutant's own package.
  - **The Initial role inversion** is already
    `hyperdrive-quic-shell/mutants` line 5, and caught.
  - **3.4's one mutant is the swap at the Handshake level only.** Both
    Handshake secrets come in one TLS step on both sides, so all 28 of
    3.3c's tests pass with it. The other three are recorded as caught
    where they are.
- **E2, aioquic pads by appending zero octets after its last packet**
  (`packet_builder.py:371-376`). Our parser reads the first of them as
  a packet whose Fixed Bit is zero and drops it, as RFC 9000 §17.2
  requires. So:
  - `Dropped (Unparseable FixedBitZero)` is allowed once per padded
    datagram from aioquic, in runs 1 to 4;
  - the transcript reader treats such a tail as padding, not as a
    packet left unread.
- **E3, why our client pins X25519:**
  - AWS-LC's client sends two key shares with the default list: the
    first group and the first classical group after it
    (`extensions.cc:2210-2216`).
  - aioquic's server skips shares it can't decode.
  - So the default completes on X25519. The silent failure needs a
    ClientHello with no classical share at all.
  - X25519 stays first in the runs, so the ClientHello fits one Initial
    as in 3.3c's defaults; the plan's "must" is wrong.
  - G6: a group mistake shows up as the 10 s limit with one Initial
    each way.
- **E4, run 2's sequence:**
  - aioquic answers our first datagram with one padded datagram
    carrying an Initial ACK and a Handshake ACK. It then discards its
    Initial keys, so every later ACK is a 48-octet Handshake datagram.
  - Our server validates the address on that first Handshake packet.
    So run 2 holds the flight at most 3 × 1200, then releases all of it
    on aioquic's first reply.
  - Run 2 asserts that sequence:
    - after the ClientHello: at most 3600 octets sent, with Handshake
      CRYPTO still unsent;
    - after aioquic's first reply: validated, and the whole flight out.
  - Credit from padded ACK-only Initials stays with 3.3c's
    `threeTimes`.

Concerns:
- **C1, run 1's close:**
  - aioquic closes with APPLICATION_CLOSE (0x1d), code 0. Our core
    keeps it as `TransportError 0`, so "NO_ERROR" held by coincidence.
  - Run 1 asserts `CloseReason Peer (TransportError 0) Nothing ""` and
    calls it an application close.
  - Part 4's notes: `CloseReason` has to carry the kind of close.
- **C2, the script polls `_handshake_confirmed`** for up to 1 s before
  it reports or closes.
  - `wait_connected` resolves one round trip before HANDSHAKE_DONE
    arrives.
  - Closing before confirmation also sends a Handshake-level close.
- **C3, aioquic's PTO is about 28-55 ms on loopback, so assertions
  count "at least":**
  - a HANDSHAKE_DONE and a NEW_CONNECTION_ID re-sent in runs 3 and 4;
  - `KeysDiscarded` allowed at any level, since `DropReason` carries
    none.
  - The driver feeds `Timeout` as soon as a `Deadline` passes, by
    waiting with `recvFrom`'s timeout, so our 20 ms ACK goes out inside
    aioquic's PTO.
- **C4, reading aioquic's packets:** each received datagram is read
  back before `receive`.
  - Initial keys are derived from the IDs, as `Harness.hs` does.
  - Handshake packets are read with the table's keys as they stand
    then.
  - The datagram carrying aioquic's Finished takes both levels' read
    keys out of the table within that one `receive`.
- **C5, "Q13's numbers":** our parameters are all defaults, and the
  encoder leaves out every default, so the plan's assertion checked
  nothing.
  - The runs' `ConnSettings` now carry Q13's values that differ from
    the defaults: idle timeout 30 s, 1 MiB for the connection and each
    request stream, 4 KiB for each unidirectional stream, and Q9's
    stream counts.
  - aioquic's decoding of each is asserted.
  - `max_ack_delay` 25 and `ack_delay_exponent` 3 are the RFC's
    defaults and stay unsent.
  - `defaultConnSettings` is unchanged.
- **C6, the flake check:** `callCabal2nix` sees only the package's
  directory.
  - The check passes `AIOQUIC_PEER = ${./scripts/aioquic-peer}`, with
    Python and aioquic in `testToolDepends`, and `-finterop` (S6).
  - aioquic's client uses an AF_INET6 socket with v4-mapped addresses.
    Fable ran that inside the sandbox too, and both the plain and the
    Retry handshakes completed.
- **C7, `scripts/mutation-test`** gains four things:
  - a `--mutants NAME` option;
  - a `mutants-interop` header with the flag's constraint and the
    suite's name;
  - that suite allowed although it is `buildable: False` without the
    flag;
  - an absolute `AIOQUIC_PEER`.

  `scripts/interop-aioquic --mutants` runs it inside `nix develop
  .#interop`.
- **C8, aioquic's Finished datagram carries a 1-RTT NEW_CONNECTION_ID
  after the Finished.** Our server opens it rather than buffering it,
  because AWS-LC gives the server its 1-RTT read secret in the
  Finished's TLS step.
  - Run 1 asserts `connBuffered` is 0, and that the packet is
    acknowledged.
  - This checks the per-packet TLS order against a peer that coalesces
    this way.

Gaps:
- **G1:** the script connects to 127.0.0.1 with `server_name` set to
  "localhost". aioquic verifies an IP literal against the certificate's
  IP addresses, and `ec.pem` has none.
- **G2, the allowed drops:**
  - runs 1-4: E2's tail drops, and `KeysDiscarded` (C3);
  - `DuplicatePacket` never, since aioquic re-sends under new packet
    numbers;
  - run 5: none.
- **G3:** run 5's close is a 73-octet Initial, which our client takes.
  Only a server checks the 1200 minimum. The test says so, so nobody
  adds a client-side check later and breaks it.
- **G4, what a mistake shared by both of our sides can still hide
  behind after 3.4:**
  - the ACK Delay field. aioquic decodes it and checks nothing; its
    qlog's decoded `ack_delay` against the driver's timestamps would
    close this, recorded for step 4;
  - our reset token, unused until step 5;
  - an ACK of packets never sent, which aioquic ignores;
  - our close codes, since we send none until part 4.
- **G5:** unpinned, aioquic chooses AES-256. Every run pins its suite.
- **G7:** aioquic needs the chain's root as its `cafile`; with the
  leaf's issuer instead it fails "unable to get issuer certificate".
  So `make-chain` keeping `NAME.root.pem` is exactly what is needed.

Suggestions, all taken:
- S1: E1's single mutant, with the record of the others.
- S2: aioquic's default close, asserted exactly.
- S3: received datagrams read back before `receive` (C4).
- S4: the "at least" assertions and the prompt `Timeout` (C3).
- S5: the script also prints:
  - the close's kind and code;
  - the suite;
  - the polled confirmation;
  - the peer's parameters by identifier;
  - the number of `ConnectionIdIssued` events.
- S6: the `interop` shell has Python with aioquic first in
  `nativeBuildInputs`, as the `tlsfuzzer` shell does. The check is
  `overrideCabal` with the flag, the test tool and `preCheck`.
- S7: the script's `--log-dir` keeps a datagram-by-datagram transcript
  (each one's size and packet types) beside the keylog and qlog, so
  diagnosis needn't start from a pcap.

Fable found nothing else aioquic sends that our core refuses. In these
runs its server sends only HANDSHAKE_DONE and one NEW_CONNECTION_ID in
1-RTT, and its ACKs are always type 0x02. Every transport parameter it
sends, either way and after a Retry, is accepted by our decoder.

### As built: part 3.4 (2026-12-05)

**What was built:**
- **`scripts/aioquic-peer`** runs aioquic 1.3.0 as a client or a
  server.
  - It prints the review's report (S5): whether the handshake
    completed; the ALPN; the suite; HANDSHAKE_DONE, polled for up to
    1 s (C2); the peer's parameters as aioquic decoded them, and their
    identifiers; `ConnectionIdIssued` events; and the close aioquic saw.
  - It connects to 127.0.0.1 with the server name "localhost" (G1).
  - It writes a datagram transcript, a keylog and a qlog into the run's
    log directory (S7).
- **`hyperdrive-quic-shell/interop/Driver.hs`** is the test-only UDP
  driver: one socket, one shell, the monotonic clock. It feeds
  `Timeout` as soon as a deadline passes (S4).
  - It reads every datagram back. aioquic's are read with our read keys
    before `receive`, and again after it for the 1-RTT packet that
    receive's own TLS step makes readable (C4, C8). Ours are read with
    our write keys.
  - It checks the harness's invariants on what we send.
  - It counts the zero octets aioquic appends as padding, not as an
    unread packet (E2).
  - It records our state after each entry point, and, for each
    received datagram, the 1-RTT packet numbers the core had received
    once `receive` returned.
- **`interop/Main.hs`** holds the five runs as 9 tests: run 1 per
  suite, run 2, run 3 per suite, run 4, run 5.
  - The cabal file has the `interop` flag and the suite
    `hyperdrive-quic-shell-interop`, which shares `test/Harness.hs`.
    The harness now exports `openCopy`.
- **The wiring:**
  - `nix develop .#interop`, Python with aioquic first;
  - `scripts/interop-aioquic` and its `--mutants` option;
  - the flake check `interop-aioquic`, which adds `-finterop`, Python
    as a test tool, `AIOQUIC_PEER`, and `network`.
- **`scripts/mutation-test`** gains `--mutants NAME`, and the header
  lines `constraint:` and `suites:` (C7).
  - `hyperdrive-quic-shell/mutants-interop` holds the Handshake-only
    swap (E1, S1).
  - `mutants` gains the full Read/Write swap, so 3.3c's catching it is
    checked, not just recorded.
- **`make-chain`** now keeps the root as `NAME.root.pem`. A new set,
  `interop-rsa5-4096`, has 6491 octets of DER. 3.3c's chains are
  untouched.

**Results:**
- All 9 tests pass, in `cabal test` and inside the Nix sandbox.
- 15 runs in a row, and 4 suites at once 5 times each, all passed.
- The Handshake-only swap fails all 8 runs that reach the Handshake
  level. Run 5 doesn't reach it.
- Both mutant files are fully caught: `mutants`, 19 of 19;
  `mutants-interop`, 1 of 1.
- `nix flake check` passes.

What the runs showed, beyond completing:
- **aioquic decoded our parameters as we sent them:** both connection
  IDs, the reset token, and Q13's values (idle 30000, 1 MiB, 4 KiB,
  100 and 8 streams).
- **Our client takes aioquic's server's Retry.**
- **Every close is asserted exactly:**
  - run 1: aioquic's client closes with an application close, code 0;
  - runs 3 and 4: aioquic's server, at the script's `server.close()`,
    does the same;
  - run 5: handshake_failure, 0x0128, for frame type 6, in an Initial
    under 1200 octets.
- **Run 2's flight:** our server sends 3000 to 3600 octets before
  aioquic's first reply, then the rest of the flight.

Where it differs from the plan and the review:
- **Runs 3 and 4 end with aioquic's close,** not our `Shutdown`.
  - The script's `server.close()` sends an application close, which our
    client receives. That is a second close from another
    implementation, so the run keeps it and asserts it.
  - "Confirmed on HANDSHAKE_DONE" is checked in the states after each
    entry point, not in the final one.
- **C8 checks that the packet was received, not acknowledged.**
  - aioquic's client closes about 20 ms after it is confirmed, which
    is our ACK delay, so our ACK of the coalesced 1-RTT packet never
    goes.
  - What C8 is about is checked instead: the core had received that
    packet when the `receive` of aioquic's Finished datagram returned,
    and nothing was buffered.
- **Run 2's check is 3000 to 3600 octets held,** where the plan said
  only "at most 3600".
  - aioquic's own transcript seemed to show it replying after our
    first datagram. That was its processing order: it reads one
    datagram and transmits before reading the next. Our side's
    record shows the whole hold went before the reply.
- **Run 2 pins AES-128,** since unpinned aioquic chooses AES-256 (G5).
- **aioquic's transcript doesn't show its Retry.** Its server object
  sends it, not a connection. Our driver's record has it.
- **The script calls `transmit()` after `connect(...,
  wait_connected=False)`.** Without that call nothing is sent until the
  context exits.

## Part 4: the plan (2026-12-06)

Part 4 ends connections the way RFC 9000 §10 says, and checks how they
end against aioquic. Today every end is immediate: `close` discards
every key, outputs `Closed` and `ConnClosed`, and sends nothing
(`Connection.hs`, "Part 4 adds the CONNECTION_CLOSE and the closing
states"). The only timer is the 1-RTT ACK timer. Part 4 adds:
- the CONNECTION_CLOSE we send, at the levels §10.2.3 names;
- the closing and draining states;
- the idle timeout;
- `Deadline` as the earliest of every timer.

The step 2 plan's "Closing, draining, idle" section is the starting
point. This plan fills it in against the code as built.

### What was checked first (2026-12-06)

These come from RFC 9000 and RFC 9002 as the repository holds them,
and from aioquic 1.3.0's `quic/connection.py` as nixpkgs pins it.

- **RFC 9000 §10.2.1, closing:** "An endpoint in the closing state
  sends a packet containing a CONNECTION_CLOSE frame in response to any
  incoming packet that it attributes to the connection." It "SHOULD
  limit the rate", and "MAY send the exact same packet in response to
  any received packet". "An endpoint MAY retain packet protection keys
  for incoming packets to allow it to read and process a
  CONNECTION_CLOSE frame."
- **RFC 9000 §10.2.2, draining:** "an endpoint in the draining state
  MUST NOT send any packets." From closing: "the draining state ends
  when the closing state would have ended."
- **RFC 9000 §10.2:** "These states SHOULD persist for at least three
  times the current PTO interval".
- **RFC 9000 §10.2.3:** "After the handshake is confirmed ... an
  endpoint MUST send any CONNECTION_CLOSE frames in a 1-RTT packet."
  Before that, "an endpoint SHOULD send a CONNECTION_CLOSE frame in both
  Handshake and 1-RTT packets. A server SHOULD also send a
  CONNECTION_CLOSE frame in an Initial packet." "A CONNECTION_CLOSE of
  type 0x1d MUST be replaced by a CONNECTION_CLOSE of type 0x1c when
  sending the frame in Initial or Handshake packets." "Endpoints MUST
  clear the value of the Reason Phrase field and SHOULD use the
  APPLICATION_ERROR code when converting".
- **RFC 9000 §10.1, idle:** "the effective value at an endpoint is
  computed as the minimum of the two advertised values (or the sole
  advertised value, if only one endpoint advertises a non-zero value)".
  The timer restarts "when a packet from its peer is received and
  processed successfully", and "when sending an ack-eliciting packet if
  no other ack-eliciting packets have been sent since last receiving
  and processing a packet". "endpoints MUST increase the idle timeout
  period to be at least three times the current Probe Timeout (PTO)."
  The close is silent.
- **RFC 9000 §14.1:** "A client MUST expand the payload of all UDP
  datagrams carrying Initial packets to at least the smallest allowed
  maximum datagram size of 1200 bytes". A server pads only
  ack-eliciting Initials, and CONNECTION_CLOSE is not ack-eliciting.
- **RFC 9002 §6.2.1:** "PTO = smoothed_rtt + max(4*rttvar,
  kGranularity) + max_ack_delay", with max_ack_delay 0 for Initial and
  Handshake. **§6.2.2:** "When no previous RTT is available, the initial
  RTT SHOULD be set to 333 milliseconds." With no RTT sample until step
  4, the PTO is 333 + 4 × 166.5 = 999 ms, plus the peer's max_ack_delay
  once confirmed. Three PTOs are about 3 s.
- **aioquic 1.3.0:**
  - `close()` sends its CONNECTION_CLOSE once, then `_close_begin`:
    closing (or draining, for a close it received) for 3 × its PTO.
  - In closing and draining it reads nothing and sends nothing:
    `receive_datagram` and `datagrams_to_send` return at once in its
    `END_STATES`. So it never answers our packets while closing, and
    never sends anything after our close reaches it.
  - Before confirmation it sends its close at Initial and Handshake as
    well as 1-RTT, at each level with keys. Its
    `_write_connection_close_frame` turns an application close at
    Initial or Handshake into 0x1c, APPLICATION_ERROR (0x0c), frame
    type 0 (PADDING), and an empty phrase.
  - A 0x1d at Initial or Handshake is a frame not allowed there
    (`EPOCHS("01")`), which it treats as a protocol violation.
  - Its idle timeout is min(its own, ours), and at least 3 × its PTO.
    It ends silently, with a `ConnectionTerminated` of INTERNAL_ERROR,
    frame type 0 and "Idle timeout" that it makes up itself.
  - **It neither sends nor detects stateless resets.** It keeps the
    tokens and never compares them. So the stateless-reset run proposed
    before this plan is not possible against aioquic; resets stay in
    step 5.

### The core

**How a close is described** (question 1). Today `CloseReason` holds a
`TransportError`, `closeFrame :: Maybe Word64` and a phrase. `Nothing`
stands for both an application close (0x1d) and our transport closes
that name no frame. 3.4's C1 found this: aioquic's application close
was kept as `TransportError 0`. Recommended:

```haskell
data CloseCode
  = TransportCode !TransportError !Word64   -- 0x1c: the code, the frame type (0 when none)
  | ApplicationCode !Word64                 -- 0x1d

data CloseReason
  = ClosedByUs !CloseCode !ByteString
  | ClosedByPeer !CloseCode !ByteString
  | IdleTimeout
```

`Side` goes. `HandshakeTimeout` arrives with part 5, and `StatelessReset`
with step 5.

**`Shutdown`** takes an application code (question 2), as the interface
already has it: `Shutdown !Word64`, sent as 0x1d after confirmation
with an empty phrase. HTTP/3 will close with H3_NO_ERROR (0x100). Our
transport errors keep their phrases, which are short and say what was
wrong.

**The PTO before step 4:** `csInitialRtt :: Duration` in
`ConnSettings`, defaulting to 333 ms (question 4). `pto` is
`initialRtt + 4 × initialRtt / 2`, plus the peer's max_ack_delay once
confirmed. Tests set 10 ms, so three PTOs take 90–165 ms rather than
3 s. Step 4 replaces this with the RTT estimate.

**States.** `State` gains `Closing` and `Draining` between `Confirmed`
and `Ended`. Every comparison on `State` (`>= Complete`, `== Ended`) is
checked by hand, since `Closing > Complete` would otherwise make a
closing connection look complete. The connection keeps:
- `cEnd :: Maybe Time` for closing and draining;
- `cCloseDatagram :: Maybe OutDatagram`, the close we answer with;
- `cAnswered` and `cSinceAnswer`, counting the closing state's answers;
- `cIdleAt :: Maybe Time`, and a flag for "ack-eliciting sent since the
  last packet processed".

**Sending our close (entering closing).** Every way we close comes
through here: `Shutdown`, a TLS alert or failure, and each violation
`closeUs` raises today.
- **Levels:** after confirmation, 1-RTT only. Before it, each level we
  have write keys for, in the order Initial, Handshake, 1-RTT,
  coalesced into one datagram. A client can still hold Initial keys
  (before its first Handshake packet); a server's Initial keys stay
  until the client's Handshake packet arrives.
- **At Initial and Handshake:** an application close becomes 0x1c with
  APPLICATION_ERROR, frame type 0 and an empty phrase. A transport
  close is sent as it is, with its phrase.
- **Padding:** a client's datagram with an Initial packet is padded to
  1200 octets. A server's is not padded.
- **The amplification limit** still holds before validation. The levels
  go in, from Initial up, while they fit within `allowance`. If none
  fits, nothing is sent now, and the first answer that fits carries
  it. A server held at its 3× limit by a large flight (3.4's run 2) is
  the case where this happens.
- The datagram is kept as `cCloseDatagram`, and only its levels' write
  keys are kept. Every other write key is discarded at once. Read keys
  are kept, so that the peer's CONNECTION_CLOSE can be read.
- **Outputs:** `Transmit` with the close, the `KeysDiscard`s, then
  `Closing end` with `end = now + 3 × PTO` (question 3).
- **Packets in closing:** `admitPacket` and `planOpen` work as before.
  A packet that opens is decoded:
  - a CONNECTION_CLOSE in it moves us to draining, keeping the same end;
  - a payload that doesn't decode is dropped;
  - otherwise no frame is acted on (no ACK, no CRYPTO), and the packet
    counts toward an answer.
  - The answers are the kept datagram, unchanged, after the 1st, 2nd,
    4th, 8th, ... packet, within `allowance`. Sealing the same packet
    numbers with the same keys gives the same octets, which §10.2.1
    allows ("the exact same packet").
  - Undecryptable packets aren't attributed to the connection, so they
    get no answer.
- `Shutdown`, `Probe` and `Tls` inputs are ignored in closing.

**Receiving their close (entering draining).** This happens on a
CONNECTION_CLOSE in any packet that opened, from any state before
`Ended`:
- every key is discarded, and the buffered packets are dropped;
- `Draining end` is output: `now + 3 × PTO`, or closing's end when
  coming from closing;
- every later packet is `Refuse AfterClose`, and nothing is ever sent.

We don't use §10.2.2's MAY of one NO_ERROR close before draining.
aioquic doesn't send one either.

**The end of closing or draining** comes as a `Timeout` at or after
`cEnd`. The remaining keys are discarded; then `Closed reason` and
`ToEndpoint ConnClosed` are output, and the state is `Ended`. The
endpoint's routes stay until `ConnClosed`, so packets for a closing
connection keep reaching it.

**Idle.**
- **The effective timeout:** ours (`tpMaxIdleTimeout` of
  `csParameters`) and the peer's once its parameters are checked. The
  smaller of the two if both are non-zero; the non-zero one if only one
  is; none if neither is. It is at least 3 × PTO. Until the peer's
  parameters arrive, ours alone is used.
- **The timer restarts** on every `PacketOpened` processed without
  closing, and on sending an ack-eliciting packet when none has been
  sent since the last one processed.
- **On expiry**, in a `Timeout`: every key is discarded, then
  `Closed IdleTimeout` and `ConnClosed`, with no packet and no closing
  state.
- Idle runs only before closing and draining, which have their own end.

**`Deadline`.** Every step whose connection isn't `Ended` ends with one
`Deadline`: the earliest of the ACK timer, `cIdleAt` and `cEnd`. (Since
step 5, not a step that asks for something the shell answers in place,
`TlsProvide`, `DeriveNextKeys` or, at a client's Retry, `InitialKeys`, nor
the first of two `KeysDerived`: the last answer's step gives it. See "A
client that keeps no rule".) A step's `Deadline` replaces the one before
it. `Timeout` acts on whichever timers have passed.

### The shell

- `Closing` and `Draining` pass to the owner, like `Closed`.
- The shell seals the kept close datagram again each time the core
  answers with it. Its keys stay alive because the core hasn't
  discarded them.
- `Closed` is the point where the shell frees TLS and the remaining
  keys (`freeAll`), as now.
- The shell tests' harness and the interop driver run until `Closed`
  rather than stopping at the close.

### Tests

**Core, pure** (`ConnectionTests`, with packets made by the existing
helpers):
- **Levels:** after confirmation, 1-RTT only. Before it: a server at
  Initial, Handshake and 1-RTT; a client at Handshake and 1-RTT; a
  client with only Initial keys at Initial, padded to 1200.
- **Conversion:** an application close at Initial or Handshake is 0x1c,
  0x0c, frame type 0, empty phrase; at 1-RTT it is 0x1d with its code
  and phrase.
- **Amplification:** a server held at its limit sends no close, and
  sends it in the first answer the next credit allows.
- **Closing's answers** after the 1st, 2nd, 4th and 8th packets that
  open, identical each time; none for packets that don't open.
- **A CONNECTION_CLOSE in closing** moves to draining with the same end.
- **Draining:** all keys discarded at entry; later packets
  `Dropped AfterClose`; nothing sent.
- **Ends:** at 3 × PTO, each end gives exactly one `Closed` and one
  `ConnClosed`, and nothing after.
- **The idle timeout's rules,** as a function of the two parameters and
  the PTO: min, sole non-zero, none, the floor. Its restarts: on
  receipt, and on the first ack-eliciting send after a receipt but not
  on later ones (sent with `Probe`).
- **`Deadline`** is the earliest timer, in every step.

**Two shells** (the 3.3c harness):
- **Client `Shutdown` after confirmation:** the server drains, sends
  nothing, and ends at its 3 × PTO; the client ends at its own.
- **Server `Shutdown` before the client's Finished:** one datagram with
  Initial, Handshake and 1-RTT closes. The client drains on the
  Initial, and drops the rest of the datagram.
- **Both `Shutdown` in the same round:** each drains on the other's
  close, keeping its closing end time.
- **Idle:** silence after the handshake. Both sides close with
  `IdleTimeout` at the effective time, and no datagram goes.

**Against aioquic** (the 3.4 driver; `aioquic-peer` gains
`--idle SECONDS` and `--wait-close SECONDS`, which waits for the
connection to end instead of closing it, then reports when it ended):
- **Runs 1, 3, 4 and 5 (aioquic closes):**
  - our side drains on the datagram carrying aioquic's close, sends
    nothing after it, and ends 3 × PTO later;
  - runs 1, 3 and 4 end `ClosedByPeer (ApplicationCode 0) ""`;
  - run 5 ends `ClosedByPeer (TransportCode 0x128 6) ...`.
- **Run 6, our server closes after confirmation:** `Shutdown 0x100`
  once the client is confirmed. aioquic reports `terminated=0x100,none,`.
  Our datagram is one 1-RTT packet, and we end at 3 × PTO with nothing
  sent after.
- **Run 7, our client closes before the handshake completes,** with the
  `interop-rsa5-4096` chain. aioquic's flight spans several datagrams,
  so after the first one our client has Handshake keys but isn't
  complete; the driver's stop predicate calls `Shutdown 0x100` there.
  - Our datagram is an Initial (padded to 1200) and a Handshake packet,
    each with 0x1c, 0x0c, frame type 0 and an empty phrase.
  - aioquic reports `terminated=0xc,0x0,`.
  - A missing conversion fails here: aioquic refuses a 0x1d at Initial
    and closes with its own code.
- **Run 8, our server closes during the handshake:** aioquic offers
  only `h3`. Our server's TLS alert 120 becomes 0x0178 with frame type
  6, in an Initial within the 3× allowance; aioquic reports
  `terminated=0x178,0x6,...`. This is 3.4's run 5 the other way round.
- **Run 9, idle, ours the larger:** our server at 30 s, aioquic's
  client at 1 s, `csInitialRtt` 10 ms, aioquic waiting.
  - Both sides go quiet after the handshake. We end with `IdleTimeout`
    1 s (± 150 ms) after the last packet we processed, and send nothing
    at the end.
  - aioquic reports its own idle close. Had we sent a close, it would
    report ours instead.
- **Run 10, idle, ours the smaller:** our client at 1 s, aioquic's
  server at 30 s. aioquic must take our max_idle_timeout and end at
  about 1 s as well; its report gives when.
  - This is the only check that our parameter is read as milliseconds
    and used. 3.4 showed only that it is decoded.

**Mutants** (each caught by a test above):
- a close at Handshake after confirmation;
- no conversion at Initial or Handshake (core, and run 7);
- the phrase kept when converting;
- the client's Initial close not padded;
- the close sent past the allowance;
- closing answering every packet;
- closing answering an undecryptable packet;
- draining sending;
- draining from closing taking a new end;
- the end at 1 × PTO;
- idle taking max for min, ignoring the floor, or treating 0 as a value;
- idle restarting on every ack-eliciting send;
- idle sending a CONNECTION_CLOSE;
- `Deadline` not the earliest.

### Sub-parts, each committed when its tests and mutants pass

- **4a, the core:**
  - the types (with the user's answers below), closing, draining, idle,
    `Deadline`, `csInitialRtt`;
  - the core tests and mutants;
  - `docs/quic-interface.hs` and `spike/quic-flows/Flows.hs` in the
    same commit.
- **4b, the shell:** the close datagram resealed, `Closing` and
  `Draining` passed on; the two-shell tests; the harness running to
  `Closed`.
- **4c, against aioquic:**
  - the script's options;
  - runs 6–10, and the draining checks added to runs 1, 3, 4 and 5;
  - the conversion mutant in `mutants-interop`.

### Not in part 4

- **Stateless resets:** step 5. aioquic can't take part.
- **The handshake deadline (T4):** part 5, with the failure paths.
- **The precedence of errors:** part 5.
- **§10.2.2's MAY** of one NO_ERROR close before draining.
- **Key updates while closing:** §10.2.1 doesn't expect them.
  A packet in the other phase fails to open and gets no answer.

### Questions for the user

1. **`CloseReason` as a sum type** (`ClosedByUs` / `ClosedByPeer` with a
   `CloseCode`, and `IdleTimeout`)? Recommended: yes. It removes the
   ambiguity 3.4 found, and the made-up code an idle close would need.
   The smaller change keeps the record and replaces `closeCode` and
   `closeFrame` with a `CloseCode`.
2. **`Shutdown` takes an application code** (0x1d), as the interface
   has it? Recommended: yes. Only HTTP/3 and tests shut down, and both
   speak application codes.
3. **`Closed` at the end of closing or draining,** with `Closing t` or
   `Draining t` at the start, as the interface has it? Recommended:
   yes. The owner keeps the connection until `Closed`, and
   `ConnClosed` keeps the endpoint's routes until then. The alternative
   outputs `Closed` at once and the end separately.
4. **`csInitialRtt` in `ConnSettings`?** Recommended: yes. RFC 9002
   §6.2.2 makes 333 ms a SHOULD, so a setting is allowed, and it
   shortens every close in the tests from about 3 s to under 0.2 s.

### Part 4: changes after Fable's review (2026-12-06)

Fable reviewed the plan above (`~/src/quic-survey/fable-step2-part4-review.md`)
and found 5 errors, 9 concerns, 8 gaps and 7 suggestions. The
experiments and logs are under the session scratchpad's `fable-part4/`.
The plan's RFC quotations all match the repository's text, and its
claims about aioquic hold, with one addition (C4). The design of closing
and draining stands in outline. The errors were checked here against
the code, the RFC text and Fable's probe log.

Errors:
- **E1, run 7 can't go as written.**
  - At the stop point our client has already sent an Initial ACK and a
    Handshake ACK, and has discarded its Initial keys. Fable's probe
    showed `discarded: [InitialSpace]` and Handshake write keys only.
  - So the close is one unpadded Handshake packet.
  - aioquic's other two flight datagrams arrive while we close. Their
    Handshake packets open, and each gets an answer.
  - **Now run 7 asserts:**
    - one Handshake packet with 0x1c, 0x0c, frame type 0 and an empty
      phrase, in a datagram under 1200 octets;
    - that datagram three times, with identical octets (C5);
    - nothing else from us;
    - aioquic reporting `terminated=0xc,0x0,`.
  - The conversion mutant is still caught: aioquic refuses 0x1d at
    Handshake as well, and Fable saw it answer with its own close (0x0a,
    frame type 0x1d).
  - **New run 7b:** `Shutdown` right after our ClientHello goes, before
    anything arrives. The close is then an Initial alone, padded to
    1200. aioquic's server reports `terminated=0xc,0x0,`; its own first
    Initial, crossing ours, gets one answer.
- **E2, frame type in run 8.** The code closes on a TLS alert with no
  frame type (`Connection.hs:507`), so 0 goes out.
  - Changed: the four closes that CRYPTO triggers give frame type 6
    (CRYPTO): the TLS alert, TLS failing, the ALPN check and the
    transport-parameter check. aioquic does the same, and the frame is
    known; RFC 9000 §19.19 keeps 0 "when the frame type is unknown".
  - Run 8 asserts `terminated=0x178,0x6,TLS alert`. The alert comes
    while the ClientHello is processed, before any Handshake key, so the
    close is in an Initial only.
- **E3, two mutants can't be observed.**
  - "A close at Handshake after confirmation": both roles discard
    Handshake keys in the step that confirms, so that mutant behaves
    exactly like the real code. It is replaced by "the conversion
    applied at 1-RTT too", caught by the core test and by run 6.
  - "The phrase kept when converting" needs an application close with
    a phrase. `Shutdown` gains one (question 2), so the MUST becomes
    testable.
- **E4, `send` and anything owed must stop at closing.**
  - `step` runs `send` after every input, so ACKs, CRYPTO,
    HANDSHAKE_DONE and PING that are owed would go out after the close,
    with new packet numbers.
  - Now, on entering closing, everything owed is dropped: the ACK
    bookkeeping, queued CRYPTO, `cSendDone` and `cPing`.
  - `step` doesn't run `send` in closing or draining. The only thing
    closing sends is the close datagram.
  - New test: nothing but the close is sent while closing, under
    `Timeout` and under packets. New mutant: `send` running in closing.
- **E5, a client with Handshake keys must not send an Initial.** RFC
  9001 §4.9.1: "Thus, a client MUST discard Initial keys when it first
  sends a Handshake packet and a server MUST discard Initial keys when
  it first successfully processes a Handshake packet. Endpoints MUST
  NOT send Initial packets after this point."
  - This can happen: the ALPN and transport-parameter checks close in
    the step where a client has just got Handshake and 1-RTT keys.
  - The rule is now: a client sends its close at Initial only if it has
    no Handshake write key; otherwise at Handshake, and at 1-RTT if it
    has that key.
  - A server keeps Initial, Handshake and 1-RTT. §10.2.3 asks this of a
    server because it can't know which keys the client has.

Concerns:
- **C1 and S1, the shell keeps the sealed close (question 5).**
  - The plan kept the close's write keys in the core. `Keys` can't
    discard one direction alone, and 1-RTT generations and
    `KeysDerived` in closing were left open.
  - Recommended instead:
    - the shell seals the close once and keeps its octets;
    - the core discards **every write key** on entering closing, and
      answers with a new output, `ResendClose`, which the shell
      performs by sending the kept octets.
    - Read keys stay. At 1-RTT only the current generation is kept; the
      previous and next go. A packet in the other key phase then finds
      no key and gets no answer.
  - This also removes E5's server half: the answers are octets already
    sent, not new Initial packets. And it removes the resealing.
  - In closing and draining, `KeysDerived` is ignored and the key it
    names is discarded (G3).
- **C2, the amplification limit: all or nothing.**
  - The close datagram is built whole on entering closing. The server's
    three-level close is about 125 octets.
  - If it doesn't fit the allowance, it is kept unsent, and goes as the
    first answer whose credit lets it (`DatagramArrived` comes before
    the packets).
  - A close that went partly could leave the peer unable to read it.
- **C3, when each run stops.**
  - Run 6's trigger is aioquic's ACK of our HANDSHAKE_DONE. Our server
    can't see aioquic's confirmation, only that ACK.
  - Every run stops on our `Closed`, not on the peer's report.
    `finish` already waits for the peer's `end`.
- **C4, aioquic's PTO:**
  - 200 ms before an RTT sample (`recovery.py:164-166`, initial RTT
    0.1 s), about 31 ms after one on loopback.
  - So in runs 7, 7b and 8 its closing or draining lasts about 600 ms.
  - The limit given to `--wait-close` is at least 1 s in runs 6–8, and
    the idle time plus 1 s in runs 9 and 10.
- **C5:** run 7's three identical datagrams are asserted (E1). They are
  the schedule against a real peer.
- **C6, the harness and the driver run to `Closed`.**
  - `Harness.shutdown` and `Driver.finish` read `liveKeys` straight
    after `Shutdown`. Until both run to `Closed`, all 28 shell tests
    and all 9 interop tests would fail; they change in 4b and 4c.
  - `flush` moves the clock to the earliest `Deadline`. The test
    defaults keep idle at 0, so the 3.3c tests don't close themselves.
- **C7, every comparison on `State`,** as Fable listed them:
  - `Connection.hs:194`: `>= Draining` refuses; closing admits.
  - `:217` buffers only while `Handshaking`.
  - `:265` skips `send` from `Closing` on.
  - `:306` and `:489` become `< Closing`.
  - `:558` becomes `` `elem` [Complete, Confirmed] ``.
  - `SendScenario.hs:152` mirrors `:217`.
  - Three mutants in `hyperdrive-quic/mutants` (lines 684, 804-805,
    850) are rewritten against the new expressions.
  - `cBuffered` is cleared on entering closing too.
- **C8, the packet-number checks:** the harness's and the driver's
  "never reuse a packet number" checks accept a datagram whose octets
  equal the close we sent (§10.2.1's exception). They also check the
  opposite: no new packet number goes out after the close.
- **C9, when the idle timer starts:**
  - It starts at `newConn` or `newClient`, from `now`, with our value
    alone until the peer's parameters are checked.
  - "Processed successfully" means opened, with every frame handled.
    That excludes a duplicate, a forgeable Initial, and a packet that
    closed the connection. A packet carrying only an ACK counts.

Gaps:
- **G1:** the close packet is built by `packet`'s own rules: the next
  packet number, recorded as sent; its length; the client's Initial
  token; the key phase; and padding for the header-protection sample.
  A 0x1d with code 0 is 3 octets and needs one octet of padding.
- **G2, mutants that were missing:**
  - read keys dropped on entering closing;
  - answering the 3rd packet;
  - `Closed` output twice;
  - `Tls` acted on in closing;
  - `cBuffered` not cleared.

  **Tests that were missing:**
  - the idle timer during the handshake, with our value alone;
  - a close while a 1-RTT ACK is owed (E4).
- **G3:** `KeysDerived` in closing and draining (C1).
- **G4, the script's `--wait-close`:**
  - At a server it awaits the protocol's `wait_closed()`, within its
    limit, and reports before `server.close()`, which shuts the socket
    at once.
  - At a client it awaits `wait_closed()` inside the context.
  - Both report when the connection ended, measured from the last
    datagram received.
- **G5, §10.2.1's unvalidated-address rule:** step 2 has one path, and
  answers go to it, never to a new address. That meets the MUST.
- **G6:** in the two-shell harness both `Shutdown`s go at the same
  time, so the end times coincide. The test that draining keeps
  closing's end is a core test: closing entered at `t`, the close
  received at `t + d`, the end still `t + 3 × PTO`.
- **G7, draining mid-datagram:**
  - the rest of the datagram is dropped as `AfterClose`, and counted;
  - frames before a CONNECTION_CLOSE in the same packet are not acted
    on;
  - a `Replay` queued earlier in the same step drains into `AfterClose`;
  - TLS lives in the shell until `Closed`.
- **G8:** the driver and the two-shell `Setup` set `csInitialRtt` to
  10 ms.

Suggestions taken:
- **S1** (question 5) and **S2, run 7b;**
- **S3,** frame type 6;
- **S4,** aioquic's PTOs recorded (C4);
- **S5, runs 9 and 10 strengthened:**
  - no datagram of ours follows our ACK of the last one we received;
  - aioquic's transcript shows nothing arriving after that ACK;
  - both sides end within ±100 ms of 1 s after their last receipt.
    That is what aioquic does against itself (`exp-idle-*.log`).
- **S6:** the answer count starts after the datagram the close was
  entered in, so a violation in a datagram's second packet doesn't send
  two closes back to back;
- **S7:** every run asserts its sequence of states, ending `Closing`
  or `Draining` then `Ended`, with `Closed` and `ConnClosed` exactly
  once, after it.

Questions 1–4 are as before; Fable agreed with each recommendation.
- **Question 2** now proposes `Shutdown !Word64 !ByteString`, so the
  phrase rule can be tested (E3).
- **Question 4** keeps `max(4 × rttvar, kGranularity)` in the formula,
  so a test setting of 0 can't give a PTO of 0.

5. **The shell keeps the sealed close, and `ResendClose` answers with
   it (S1)?** Recommended: yes. It costs one output constructor and one
   shell field. It saves discarding keys by direction, keeping track of
   1-RTT generations in closing, and resealing. It also keeps a server
   from sending new Initial packets after its Handshake ones.

### Decided by the user (2026-12-06)

The user took all five recommendations:
- `CloseReason` becomes a sum type;
- `Shutdown !Word64 !ByteString`;
- `Closed` comes at the end, with `Closing t` or `Draining t` at the
  start;
- `csInitialRtt` is added;
- the shell keeps the sealed close, re-sent through `ResendClose`.

Built in three sub-parts: 4a, the core; 4b, the shell; 4c, against
aioquic.

### As built: part 4a (2026-12-06)

**The core** (`Connection.hs`, `Connection/Types.hs`, `Keys.hs`):
- **The types the user chose:**
  - `CloseReason` is `ClosedByUs` or `ClosedByPeer` with a `CloseCode`
    (`TransportCode err frameType` or `ApplicationCode code`), or
    `IdleTimeout`;
  - `Shutdown !Word64 !ByteString`;
  - `csInitialRtt` (333 ms);
  - `State` gains `Closing` and `Draining`.
- **Outputs:**
  - `SealClose`, our close as built, which the shell seals and keeps;
  - `SendClose path`, which sends those octets;
  - `ClosingUntil t` and `DrainingUntil t` at the start, and `Closed`
    at the end.
- **The PTO** is the initial RTT + max(4 × half of it, 1 ms), plus the
  peer's max_ack_delay once confirmed. Closing and draining last three
  of them.
- **Entering closing:**
  - the close goes at the levels review E5 settled;
  - an application close becomes 0x1c / APPLICATION_ERROR / frame type
    0 / no phrase below 1-RTT;
  - a client's Initial-only close is padded to 1200;
  - the datagram is sealed once (`SealClose`), and sent whole if the
    amplification allowance takes it, else with the first packet whose
    credit does (C2);
  - every write key goes after the seal (`K.discardForClosing`), and
    with them the 1-RTT previous and next read keys; the current read
    keys stay;
  - buffered packets are dropped.
- **Packets in closing** are decoded and not acted on:
  - a CONNECTION_CLOSE in one moves us to draining with closing's end;
  - any other packet counts toward the answers, which go after the 1st,
    2nd, 4th, 8th, ... packet counted, the entry datagram's packets not
    counted (S6);
  - undecryptable packets get no answer.
- **Entering draining,** on the peer's close from any state before it,
  frees every key at once; every later packet is `AfterClose`. From
  closing, the reason stays ours.
- **The idle timer:**
  - it starts at `newConn` or `newClient`, and restarts on each packet
    processed and on the first ack-eliciting packet sent after one
    (C9);
  - its time is worked out from when it last restarted, so the peer's
    parameters change it as soon as they are checked;
  - on expiry the connection ends with `Closed IdleTimeout`, sending
    nothing.
- **Timers:** `expire` runs at the start of every step, so a timer that
  has passed ends the connection before the input is looked at. Every
  step of a connection that hasn't ended gives one `Deadline` (but for
  one that asks the shell for something, since step 5), the earliest
  timer: closing's or draining's end alone once closing.
- **CRYPTO-triggered closes give frame type 6** (E2): a TLS alert, TLS
  failing, the ALPN check and the transport-parameter check.
- **The State comparisons** were changed as C7 lists.

**The shell:**
- it seals `SealClose`, keeps the octets (`stClose`), and sends them
  on each `SendClose`;
- it passes `SealClose`, `SendClose`, `ClosingUntil` and
  `DrainingUntil` on to the caller.

**Tests:**
- **`ClosingTests`,** 24 properties on the core:
  - the levels, the conversion, the client's padding and E2's frame
    type;
  - the keys, the amplification hold, closing once;
  - the answer schedule, the entry datagram, undecryptable packets;
  - nothing sent but the close, and nothing acted on;
  - draining from closing, from 1-RTT, and from an Initial during the
    handshake;
  - the end, the PTO's 1 ms floor;
  - the idle rules, restarts, the handshake, expiry;
  - `Deadline`.
- **`ConnectionTests`:** three tests changed with the behaviour: the
  peer's close drains, the end comes at three PTOs, and a Handshake
  packet that closes discards only the write keys.
- **The shell harness** (`Harness.hs`):
  - `shutdown` runs both sides until they end (C6), and `linkOk` checks
    the invariants after it, so every test's close traffic is checked;
  - the close is read back from `SealClose`, whose write keys have
    gone; its repeats are exempt from the packet-number check, and
    anything else a side sends after closing is a problem (C8);
  - an entry with no `Deadline` clears the side's timer;
  - the tests run with a 10 ms initial RTT (G8);
  - new helpers: `endedBy`, `closesSent`, `levelOfHeader`.
- **The interop driver:** the same read-back of the close, the same
  timers and the same initial RTT. Each run stops on our own `Closed`
  (C3); `finish` runs `Shutdown` and its timers to the end. The runs'
  close assertions use the new types, so run 1's application close is
  now `ApplicationCode 0`, which settles 3.4's C1.
- **`docs/quic-interface.hs` and `spike/quic-flows/Flows.hs`** carry the
  new inputs and outputs. In the interface, `CloseReason` also has
  `HandshakeTimeout` (part 5) and `ResetByPeer` (step 5), which the core
  doesn't build yet. The flows spike passes with no flow check failing
  and every input delivered.

**Results:**
- hyperdrive-quic 159 tests, the shell 28, the aioquic interop 9: all
  pass.
- duvet `--ci` passes with the new snapshot. It covers §10.1's floor,
  §10.2's three PTOs, §10.2.1's rate limit and kept keys, §10.2.2,
  §10.2.3's levels and conversion, RFC 9001 §4.9.1's "no Initial
  after", and RFC 9002 §6.2.1's formula and floor.

**Where it differs from the plan:**
- **Two outputs, not `ResendClose`.**
  - The close may have to wait for credit, so it is sealed at once
    (`SealClose`) and sent separately (`SendClose`), the first time as
    well as for every answer.
  - The state constructors keep the names `Closing` and `Draining`, so
    the outputs are `ClosingUntil` and `DrainingUntil`.
- **E4's mutant "send runs in closing" behaves exactly like the real
  code.** With every write key gone, `send` has nothing to seal. `step`
  skips it all the same, and the test of nothing but the close being
  sent stays.
- **With no write key at all, our close ends the connection at once,**
  with `Closed`, and no closing state. RFC 9000 §10.2.3: "An endpoint
  that has no state for the connection does not enter a closing or
  draining period on sending a CONNECTION_CLOSE frame."
- **A reason phrase is cut to 200 octets,** so that the close fits in
  one datagram.

**Mutation testing:**
- hyperdrive-quic's `Connection.hs` and `Keys.hs` mutants: 150 of 150
  caught.
- 11 stale mutants were rewritten against the new code, and the
  duplicated packet-number line was factored into `numbered`, so one
  mutant covers it.

### As built: part 4b (2026-12-06)

**`ClosingShellTests`,** four tests between two shells:
- **The client closes after confirmation.** Its close is one 1-RTT
  packet, 0x1d with its phrase, sent once. The server drains and sends
  nothing. Both end 165 ms later (3 × (10 + 20 + 25)), the server with
  `ClosedByPeer (ApplicationCode 0x100) "bye"`.
- **The server closes after its first flight, which is lost.**
  - One unpadded datagram holds an Initial, a Handshake and a 1-RTT
    close, the first two converted.
  - The client drains on the Initial and drops the two packets after it
    as `AfterClose`.
  - It ends with `ClosedByPeer (TransportCode APPLICATION_ERROR 0) ""`.
- **Both close at once.** Each drains on the other's close, keeping
  closing's end time, and each close is sent once.
- **Silence with idle timeouts of 1 s and 2 s.** Both sides end with
  `IdleTimeout` within 1 s of the last datagram, and no close is sent.

**The harness:** `suIdle` sets each side's max_idle_timeout, and
`linkNow` reads the clock.

**Shell mutants:** two new ones, the sealed close not kept and
`SendClose` sending nothing. All 21 are caught. The shell has 32 tests,
and the aioquic suite still passes 9 of 9.

## Part 4c: the plan (2026-12-07)

4c checks closing against aioquic 1.3.0. Fable's review of the part 4
plan rewrote its runs (E1, E2, C3–C5, G4, S2, S5, S7). This section
gives them as they now stand, on top of 4a as built:
- `SealClose` and `SendClose`;
- the driver reading our close back from `SealClose`;
- each run stopping on our own `Closed`;
- a 10 ms initial RTT, so our PTO is 30 ms, or 55 ms once confirmed.

aioquic's PTO is 200 ms before an RTT sample and about 31 ms after one
(C4).

### The script (`scripts/aioquic-peer`)

- **`--idle SECONDS`** sets aioquic's `idle_timeout`.
- **`--alpn A`** is now accepted by the client too, not only the server.
- **`--wait-close SECONDS`:** neither role closes. Each waits, up to
  the limit, for the connection to end.
  - A client waits inside `connect`'s context for the protocol's
    `wait_closed()`.
  - A server waits for its protocol's `wait_closed()`, reports, then
    calls `server.close()` (G4).
  - A handshake that fails is waited for the same way.
- **The report adds `ended-after`:** milliseconds from the last datagram
  aioquic received to the end of the connection, from a timestamp the
  `receive_datagram` patch keeps for each connection.

### The driver

- **`shutdownNow r code phrase`:** a stop predicate calls it once its
  condition holds. It feeds `Shutdown` through `entryPoint`, so the
  close is recorded and sent like any other output.
- **`runEnded`:** the time of the entry point that output `Closed`.
- **Settings:** `serverConfig` and `clientConfig` take our
  max_idle_timeout (`q13`'s 30 s unless a run says otherwise).

### The runs

Each run asserts its sequence of states (S7). `Closed` and
`ToEndpoint ConnClosed` come once each, last.

- **Runs 1, 3, 4 and 5, where aioquic closes:**
  - the states end `Draining`, then `Ended`;
  - `DrainingUntil` is the time of the datagram carrying aioquic's
    close plus three PTOs: 165 ms once confirmed, 90 ms in run 5;
  - none of our datagrams follows that datagram;
  - runs 1, 3 and 4 end `ClosedByPeer (ApplicationCode 0) ""`, and run
    5 ends `ClosedByPeer (TransportCode 0x128 6) _`.
- **Run 6, our server closes once confirmed:**
  - Trigger: the first ACK aioquic sends of our 1-RTT packets (the
    first of which carries HANDSHAKE_DONE), seen as `largestAcked` of
    our application space (C3). Then `Shutdown 0x100 "bye"`.
  - Our close is one datagram holding one 1-RTT packet with
    0x1d, 0x100, "bye"; nothing of ours follows it.
  - aioquic reports `terminated=0x100,none,bye` and sends nothing after
    it, since it drains.
  - We end `ClosedByUs (ApplicationCode 0x100) "bye"` 165 ms after the
    close.
- **Run 7, our client closes mid-handshake, with the
  `interop-rsa5-4096` chain:**
  - Trigger: after the first datagram from aioquic, we hold a Handshake
    write key and are still `Handshaking`. Then `Shutdown 0x100 "bye"`.
  - Our close is one Handshake packet, 0x1c, 0x0c, frame type 0, empty
    phrase, in a datagram under 1200 octets (E1).
  - **Answers:** each of aioquic's later datagrams with a packet we open
    counts. Our close is sent 1 + (the number of powers of two up to
    that count) times, with identical octets each time; the count
    should be 2, so 3 sends (C5).
  - aioquic reports `terminated=0xc,0x0,`.
  - A missing conversion fails here: aioquic refuses a 0x1d at
    Handshake.
- **Run 7b, our client closes before anything arrives (S2):**
  - Trigger: the first turn of the loop, before reading anything.
  - Our close is an Initial alone, padded to 1200: 0x1c, 0x0c, frame
    type 0, empty phrase.
  - aioquic, which has its connection from our ClientHello, reports
    `terminated=0xc,0x0,`.
  - **Answers:** aioquic's first flight, sent before our close reached
    it, gets them the same way. Its Initial packets open with our kept
    Initial read key and count; its Handshake packets find no key and
    don't.
- **Run 8, our server refuses aioquic's ALPN:**
  - The aioquic client offers `h3` only.
  - Our close is one Initial, unpadded, within 3 × 1200: 0x1c, 0x0178,
    frame type 6, "TLS alert".
  - aioquic reports `terminated=0x178,0x6,TLS alert`, and we end
    `ClosedByUs (TransportCode 0x178 6) "TLS alert"`.
- **Run 9, idle, ours the larger:** our server at 30 s, aioquic's client
  at 1 s with `--wait-close 3`.
  - Both sides end on their own idle timeout: we with
    `Closed IdleTimeout` 1000–1100 ms after our last received datagram;
    aioquic reports `terminated=0x1,0x0,Idle timeout` with `ended-after`
    in 950–1150.
  - Anything we send after the last datagram we receive must not be
    ack-eliciting, and no close is ever sent (S5).
- **Run 10, idle, ours the smaller:** our client at 1 s, aioquic's
  server at 30 s. The same checks. aioquic's `ended-after` near 1000
  shows it took our max_idle_timeout as milliseconds.

### Mutants (`mutants-interop`)

- **No conversion below 1-RTT:** caught by runs 7 and 7b.
- **The idle timeout sending a CONNECTION_CLOSE:** caught by run 9.
  aioquic would report our close instead of its own idle timeout.

The rest of part 4's mutants are the core's, caught there.

### Part 4c: changes after Fable's review (2026-12-07)

Fable reviewed the plan above (`~/src/quic-survey/fable-step2-part4c-review.md`),
running all six new runs as probes against aioquic. It found 3 errors,
4 concerns, 4 gaps and 3 suggestions. Everything else checked out:
- every close's level, code, frame type, phrase, padding and packet
  number;
- aioquic's `terminated` lines;
- run 6's trigger, 2 ms after HANDSHAKE_DONE;
- run 8's unpadded close of 57 octets;
- runs 9 and 10 ending 1001 ms after the last receipt on both sides;
- `DrainingUntil` exactly the datagram's time + 165 ms, or 90 ms in run
  5.

Errors:
- **E1, run 7's count is 6, and the close goes 4 times.**
  - aioquic's flight comes as 3 + 3 + 1 datagrams: 3 within its
    allowance, 3 bought by our Initial ACK, and the chain's last 501
    octets once our Handshake ACK validates us (S1). All of them arrive
    before our close.
  - Run 7 works out the schedule from the records: the packets counted,
    and a send after the 1st, 2nd, 4th, .... It asserts at least 4
    counted.
- **E2, run 7b's dropped packets.** aioquic's Handshake packet finds no
  key, so it is `Dropped NoKeysYet` and never read. The allowed drops
  become per run, and the driver's "not read" check stops once we are
  closing. 7b asserts 2 sends: its one Initial packet counts, and its
  Handshake packet doesn't.
- **E3, the mutants.** `mutants-interop` can only mutate the shell's
  package, but both mutants are in hyperdrive-quic, whose own tests
  already catch them. So they stay in the core's file. Each was applied
  by hand once against the interop suite, and the result is recorded
  in the as-built note.

Concerns:
- **C1:** the suite runs its tests in parallel, which stretches
  aioquic's PTO (its client drained for 368 ms in run 6). Every
  `--wait-close` is at least 1 s.
- **C2:** the count is per packet opened, not per datagram, and after a
  `Shutdown` given through `input` the first datagram counts in full.
- **C3:** `ended-after` is stamped on `ConnectionTerminated`.
- **C4:** 7b's `ClosingUntil` is measured from the time of the
  `Shutdown` entry.

Gaps taken:
- **G1:** the `handshake` line each run expects: `completed` in 6, 9
  and 10, `failed` in 7, 7b and 8. Run 8 also checks `alpn=None`.
- **G2:** a note on 7b's close going to the original Destination
  Connection ID.
- **G3:** runs 7 and 7b check that aioquic sends nothing after our
  first close reaches it.
- **G4:** runs 9 and 10 note that aioquic ends about 20 ms after us.

### As built: part 4c (2026-12-07)

**The script** (`scripts/aioquic-peer`) has `--idle`, `--alpn` for the
client as well as the server, `--wait-close`, and the report's
`ended-after`, stamped on `ConnectionTerminated` (C3). These changes are
the ones Fable's probes used.

**The driver** has:
- further script options in `PeerMode`;
- `serverConfigWith` and `clientConfigWith`, which set our
  max_idle_timeout;
- `shutdownNow`, for a stop predicate;
- `runEnded`, the time of the entry point that output `Closed`;
- the "not read" check stopping once we are closing (E2).

**The runs** (`interop/Main.hs`) now number 15 tests:
- **Runs 1, 3, 4 and 5** add `drained`:
  - `DrainingUntil` is the time of the datagram carrying aioquic's close
    plus 165 ms, or 90 ms in run 5;
  - none of our datagrams follows it;
  - aioquic's close is the reason we end with;
  - the states pass through `Draining` before `Ended`.
- **Runs 6, 7, 7b, 8, 9 and 10** are as the plan and its changes give
  them:
  - each asserts our close's levels, frames, size and copies, and
    `ClosingUntil`;
  - 7 and 7b assert the answer schedule worked out from the records, 7b
    exactly 2 sends;
  - 6, 7 and 7b assert from aioquic's transcript that it sent nothing
    after our close reached it;
  - 9 and 10 assert that both sides end 1000–1100 ms (ours) and
    950–1150 ms (aioquic's) after their last receipt, sending nothing
    ack-eliciting and no close.
- **`common`** takes each run's extra allowed drops (7b: `NoKeysYet`),
  and checks that `Closed` and `ConnClosed` come once each, last.

**Results:**
- All 15 pass. 10 runs in a row passed, and so did 4 suites at once,
  3 times.
- **The two mutants were applied to the core by hand (E3)** and the
  interop suite run against each:
  - no conversion below 1-RTT fails runs 7 and 7b;
  - an idle timeout that sends a close fails runs 9 and 10.
  - Both stay in the core's mutants file, where its own tests catch
    them.
- `mutants-interop`: 1 of 1 caught. duvet `--ci` passes.

**Where it differs from the plan:** none, beyond the review's changes.

## CRYPTO reassembly held to Q9 (2026-12-07)

The coverage audit (`docs/independent-review/coverage-2026-12-07.md`,
Q-1) found that Q9's CRYPTO limits were not what the code did.
- **The problem:** `cryptoReceived` capped only how far past what was
  delivered a piece could reach (16 KiB). It kept every piece by its
  offset, so overlapping pieces at different offsets were each held:
  about 16,000 pieces of 100 octets, 1.6 MB in one level, from
  Initials no one need authenticate.
- **The 4096-piece cap** Q9 decided had not been built.
- **The fix:**
  - **No overlap:** only the octets no piece holds are kept
    (`uncovered`), and a piece joins any run it touches (`joined`). So
    the pieces held are runs separated by gaps, and the octets held are
    at most the 16 KiB span.
  - **The piece cap:** more than 4096 pieces is CRYPTO_BUFFER_EXCEEDED
    (`maxCryptoPieces`). Q9 counts pieces for the whole connection,
    shared with streams; until streams exist (step 3), the count is per
    level.
  - **The first copy of an octet is the one kept.** Before, a longer
    piece at the same offset replaced a shorter one.
  - **Each piece held is a copy** (`B.copy`), not a slice of its
    packet's plaintext. Otherwise 4096 one-octet pieces would keep about
    5 MB of packets alive (space-leak review L-4). A test sees the
    copy: a piece delivered alone is the copy itself, and shares no
    octet with its packet; the mutant not copying is caught. (Until
    2026-12-08 this said no test could observe it; Fable's review of the
    fixes pointed to the address comparison HTTP/2's test uses.)
- **Tests:** 16,284 overlapping pieces are held as one run of 16,383
  octets and delivered whole. The test of 4096 pieces held apart shows
  that one more is refused, and that filling the gaps joins them into
  one run, which makes room again.
- **Mutants:** seven replace the old one on `longer`. All 34 of
  `Space.hs` are caught.

## The 1-RTT bounds kept strict (2026-12-07)

The space-leak review (`docs/independent-review/space-leaks-2026-12-07.md`,
L-1) found that `Keys` kept the lowest and highest packet numbers of the
current phase, and the highest opened with the previous keys, as
`Just (maybe pn (min pn) old)`.
- The field was strict, but only the `Just` was evaluated. The number
  inside stayed a thunk referring to the one before it, and nothing on
  the common path forced it.
- So every 1-RTT packet a connection received added 112 bytes, for the
  connection's whole life: 112 MB after a million packets.
- The first packet of the next key phase would then evaluate the whole
  chain at once.

**The fix:** the three are now a `Bound`, `Unseen` or `Seen` with a strict,
unpacked `Word64`, so they can only ever hold a number. The reviewer's
program measured 2,896 bytes live after 1,000, 100,000 and 1,000,000
packets alike.
- **Tests:** 100,000 packets opened, then the keys' heap walked with
  `ghc-heap` (2026-12-08, after Fable's review of the fixes): no thunk
  is reachable from them. The mutant making `Seen`'s field lazy is
  caught.
- **Mutants:** the nine mutants on these lines were rewritten for
  `below`, `lowest` and `highest`, and three were added. All 30 of
  `Keys.hs` are caught.

## The newest 1000 ACK-only packets (2026-12-07)

Q9 decided: "ACK-only packets: the newest 1000 kept, older ones
forgotten (they're never resent)". It wasn't built. `packetSent` kept
every packet in `spSent` until the peer acknowledged it, so a peer that
sends PINGs and acknowledges nothing grew our sent packets without end:
172 MB after a million PINGs, with L-1 (coverage audit Q-2, space-leak
review L-2).
- **The fix:** each space keeps the numbers of its ACK-only packets in
  sending order (`spAckOnly`). Past `maxAckOnly` (1000), the oldest
  leaves the queue and `spSent`. Ack-eliciting packets are never
  forgotten.
- **An ACK of a forgotten packet is not an error:** the "never sent"
  check compares with the next packet number, not with the map.
- **Measured** with the review's program, a confirmed server fed PINGs:
  about 176 KB live after 10,000, 100,000 and 1,000,000 alike.
- **Not built yet:** Q9's other half, a PING once per round trip while
  we send only ACKs (RFC 9000 §13.2.4), needs the RTT estimate of
  step 4. Ack-eliciting packets are bounded by our own sending until
  step 4's loss detection.
- **Tests and mutants:** a test with 1500 packets, every 100th
  ack-eliciting, checks which survive an ACK of all of them. Four
  mutants; all 38 of `Space.hs` are caught.

## TLS and the spaces freed at the end; a default idle timeout (2026-12-07)

Two findings of the space-leak review on what an ended or silent
connection holds.
- **L-6, the end:**
  - The shell freed TLS early only at a server's confirmation. A server
    connection that ended before it, and every client connection, kept
    its `Session` until `closeShell` or the GC. The shell now frees TLS
    (`freeAll`) when it performs `Closed`.
  - The core's `end` discarded the keys but not the three spaces, so
    whoever held an ended `Conn` held its sent packets and CRYPTO. `end`
    now resets them, as discarding a level does.
  - Step 5's endpoint should still let the `Shell` go at `ConnClosed`.
- **L-7, the idle timeout:**
  - `defaultConnSettings` kept the RFC's default of no idle timeout, and
    the handshake timeout is part 5's. A peer that sent one Initial and
    went silent held its connection for ever, unless the endpoint set a
    timeout. Only the interop driver set Q13's 30 s.
  - `defaultConnSettings` now has Q13's 30 s. `defaultTransportParameters`
    keeps 0, the RFC's default, which the encoder leaves out.
  - The handshake timeout is still needed before any deployment.
- **Tests:**
  - The shell harness's `shutdown` counts TLS still held at the end as a
    problem, so every test that checks `linkOk` checks it. The shell
    gains `tlsHeld` for this.
  - The core's closing test checks that the spaces held while closing
    are empty at the end.
  - A server with the defaults, hearing nothing, is still open at
    29.999 s and ends silently at 30 s. Our parameters carry 30,000 ms.
- **Mutants:** in the core, two for the spaces (the 1-RTT one needs a
  connection that closes once confirmed, which the closing test now
  has) and one for the default; one in the shell. All are caught.

## The coverage audit's closing, idle and shell gaps (2026-12-08)

Tests for Q-6, Q-7, SH-1 and SH-3 of the coverage audit
(`docs/independent-review/coverage-2026-12-07.md`).
- **The reason phrase (Q-6).** A `Shutdown` with 5,000 octets of phrase
  sends 200, in a close within 1200 octets, both confirmed (1-RTT
  alone) and not (Initial and Handshake converted, then 1-RTT). With no
  write key at all, the connection ends at once with `Closed`, the
  phrase as cut, and nothing sent (RFC 9000 §10.2.3). Two mutants, a
  longer limit and no cut; both caught.
- **The idle timer (Q-7).** A packet not processed does not restart it:
  one that does not decrypt, one the shell dropped, one at a discarded
  level, and a forged Initial (its reserved bits set). After each, at
  400 ms, the timeout still ends the connection at 5,100 ms. Four
  mutants, each restarting the timer on one path; all caught.
- **A refusal by `quicProvide` (SH-1).** A client can cause one. At the
  Handshake level, it sends a message header declaring 16,000 octets,
  then 16,384 octets out of order, then the gap. The core delivers them
  at once, more than AWS-LC buffers for a flight, so TLS refuses them.
  The server closes with 0x0128, frees its keys, and raises no shell
  bug. The mutant making the refusal a bug is caught.
  - More Initial CRYPTO after the ClientHello does not reach TLS. The
    core has closed that level's CRYPTO once TLS moved on, and the
    packet is dropped as a forged Initial.
- **Frees a collector would hide (SH-3).**
  - `Hyperdrive.TLS.QUIC` counts the packet keys made and not yet freed
    with `freePacketKeys` (`unreleasedPacketKeys`, for tests). A flag on
    each key makes freeing twice count once. Keys left to the finalizer
    stay counted, so the count does not depend on the collector.
  - The shell exports `openSessionsOf`, a configuration's TLS sessions
    not yet freed.
  - A test runs a handshake to its end. The server's session is freed
    at confirmation and the client's at the end; every key the shells
    made is freed by them.
  - The key count is for the whole process, so the test runs alone,
    after every other test (tasty runs them concurrently).
  - Two mutants, not freeing the session at confirmation and not
    freeing discarded keys; both caught.

## The defaults pinned, and the copies of peer data mutated (2026-12-08)

The rest of the coverage audit's QUIC items, short of the decisions
still open.
- **The core's defaults.** A test writes out `defaultConnSettings`
  whole: Q13's idle timeout, Q9's 10 early packets, Q11's 20 ms ACK
  timer, three times the octets received before validation, and RFC
  9002's 333 ms initial RTT. Mutants on each, on `maxDatagram`'s 1200,
  and on `datagramSize`'s 16-octet tag.
- **The transport parameters' defaults** were tested against
  `defaultTransportParameters`, which the decoder starts from: circular.
  The test now writes out RFC 9000 Section 18.2's values: 0, 65527 for
  max_udp_payload_size, 3 for ack_delay_exponent, 25 ms for
  max_ack_delay, 2 for active_connection_id_limit. One mutant on each
  value that is not 0.
- **What we send.** The parameters each role sends under the defaults
  are now checked in full, not only the IDs and the token: there is no
  disable_active_migration and no preferred_address, and no
  max_udp_payload_size: Q12 now ties it to the endpoint's receive
  buffers, and leaves it unsent until they exist.
- **Copies of the peer's data.** Mutants for the shell's copies out of
  the receive buffer, which is reused for the next datagram:
  - the peer's Source Connection ID;
  - a Retry's Source Connection ID and token;
  - a packet buffered for later keys.

  The token's survived. Only the first Initial after the Retry was
  checked, and it is built before the buffer is reused. The test now
  checks that every Initial the client sends afterwards still carries
  the token. The mutant is caught.
- **`newShellConfig`** forces QUIC, TLS 1.3 and the core's ALPN list:
  a mutant on each, all caught.
- **G7.** Frames before a CONNECTION_CLOSE in its packet are not acted
  on. A test sends CRYPTO, PING and the close in one Handshake packet:
  draining, nothing given to TLS, nothing sent. It holds by
  construction, since `received` gives the close as `Left` and the
  state built from the frames before it is dropped, so it has no
  one-line mutant.
- **Mutants:** seventeen, all caught.

## The spin bit, random (2026-12-08)

The decision was to disable the spin bit and send a random value for
each connection ID (RFC 9000 §17.4 RECOMMENDS a random value, per packet
or per connection ID). The code sent 0 on every packet, which §17.4
allows but which marks the connection as not spinning; the coverage
audit listed the disagreement.
- **Where the bit comes from:** the core is pure, so the endpoint draws
  it, as it draws our connection ID and reset token. `NewConn` and
  `ClientStart` gain `ncSpin` and `clSpin` (decided, the user,
  2026-12-08). The interop driver draws it from `/dev/urandom`; the
  tests give it.
- Until connection IDs change (migration, NEW_CONNECTION_ID), a
  connection has one ID for its peer, so one bit for the connection is
  one bit for the ID. A new ID will need a new bit.
- The peer's spin bits are never read, as §17.4 requires of a disabled
  spin bit.
- **Test:** a confirmed server and a completed client, each with each
  bit, given 1-RTT packets with both spin values: every 1-RTT packet
  they send carries their own bit.
- **Mutants:** a constant 0 and a constant 1; both caught.

## Part 5: the plan (2026-12-09; revised after Fable's review and a survey)

Part 5 was to be "the failure paths, each with its code; the precedence
of errors" (step 2's tests, item 5), with the handshake deadline that
part 4 left to it ("Not in part 4"). Fable reviewed the first draft
(`~/src/quic-survey/fable-step2-part5-review.md`: 3 errors, 9 concerns,
7 gaps, 6 suggestions), and the four questions were then put to the
eleven surveyed servers (`~/src/quic-survey/notes/step2-part5-survey.md`).
Both are folded in below; the user agreed to the four answers
(2026-12-09).

### What was checked first (2026-12-09)

Most of the failure paths were built in part 3, and tested and mutated
there or in the coverage audit's follow-ups (2026-12-08). Fable
checked each test and mutant named here:

| Failure | Code | Test | Mutant |
|---|---|---|---|
| TLS alert `a` | 0x0100 + a | `alerts` | yes |
| TLS failure without an alert | 0x0128 | `alerts`; shell `provideRefused` (audit SH-1) | yes |
| No ALPN in common | 0x0178 | `tlsChecks` | yes |
| The client's parameters invalid, or not matching the IDs | TRANSPORT_PARAMETER_ERROR | `tlsChecks` (4 cases) | yes |
| CRYPTO in 1-RTT after TLS is freed | 0x010a | `oneRttCrypto` | yes |
| CRYPTO left unread when TLS moves on | PROTOCOL_VIOLATION | `cryptoCloses` | yes |
| HANDSHAKE_DONE or NEW_TOKEN from a client | PROTOCOL_VIOLATION | `refused` | yes |
| Reserved bits set | PROTOCOL_VIOLATION | `reservedBits` | yes |
| A key update the keys refuse | KEY_UPDATE_ERROR | `keyUpdate` | yes |
| An oversized flight | taken whole | `prop_quicLongFlight` (hyperdrive-tls, audit TLS-Q1) | yes |

§6.2's other two KEY_UPDATE_ERROR cases and the AEAD limits (audit Q-4,
Q-5) are part 6's. Missing `quic_transport_parameters` (0x016d) is
covered by the mapping `cryptoError a` for every alert (`alerts`); a
real 0x016d needs a ClientHello AWS-LC's client cannot send, and the
scripted TLS the step 2 plan meant to use for it was dropped in part
3.3 (review S4).

Not built: **the handshake deadline.** With Q13's 30 s idle timeout in
the defaults (87e8a42), a peer that goes silent is ended, but one that
keeps sending valid Initials (a PING every few seconds) restarts the
idle timer for ever without finishing the handshake. RFC 9000 §21.6:

> QUIC deployments SHOULD provide mitigations for the Slowloris
> attacks, such as [...] restricting the length of time an endpoint is
> allowed to stay connected.

### What the survey found (2026-12-09)

Eleven servers, each from its pinned source with file:line evidence:
- **A total deadline from the connection's creation:** quic-go (10 s,
  besides a 5 s handshake idle timer), Kazu's quic (10 s, fixed),
  s2n-quic (10 s), lsquic (10 s, stretched to 30 s once a Handshake
  packet arrives), picoquic (30 s), HAProxy (`timeout client-hs`, one
  setting for TCP and QUIC, none unless set).
- **An idle-style timer only,** reset by every packet: msquic (10 s
  while handshaking), quinn (30 s), neqo (30 s). These are what the
  PING attack defeats. quiche's core has none; tokio-quiche and ngtcp2
  have a total deadline that is off by default.
- **At the deadline:** silent in quic-go, Kazu's quic, s2n-quic,
  msquic, lsquic, picoquic and HAProxy; a CONNECTION_CLOSE in ngtcp2
  (INTERNAL_ERROR, sent by the application) and tokio-quiche
  (APPLICATION_ERROR).
- **0:** "none" only in msquic; "at once" in ngtcp2, s2n-quic, lsquic
  and tokio-quiche; "the default" in quic-go and picoquic. T4's
  `timeoutHandshake` on TCP reads 0 as at once too
  (`deadlineFrom`, `hyperdrive-server/src/Hyperdrive/Server/Timer.hs`).
- **Start and end:** every deadline starts when the connection is
  created for the accepted Initial, so none counts a Retry round trip,
  and ends when the handshake completes (at a server, also its
  confirmation).
- **A peer's CONNECTION_CLOSE in an Initial before completion:** acted
  on by all eleven, at the Initial and Handshake levels alike (most
  drain; lsquic and picoquic drop the connection at once; msquic and
  neqo send one close back). None comments on forgery.

### The handshake deadline (decided 2026-12-09)

- **Setting:** `csHandshakeTimeout :: Maybe Duration` in `ConnSettings`,
  `Just` 10 s by default. `Nothing` is none (tests); `Just 0` ends at
  once, as T4's 0 does on TCP. The endpoint (step 5) gives it `Just`
  T4's `timeoutHandshake`, so TCP and QUIC share one setting and one
  meaning of 0 (question 2; review C6).
- **Counted from** the core's creation: the `Time` given to `newConn`
  or `newClient`, when the endpoint accepted the Initial (question 3).
  That is the QUIC form of TCP's "from the accept's clock" (789f411).
  The core keeps it as `cStarted`. After a Retry (step 5), the core is
  made for the Initial that carries the token, so the deadline does
  not count the Retry round trip; the token's own validity (Q7, 10 s)
  bounds that leg (review C7). A client's starts at `newClient`, Retry
  included.
- **Ends when** the handshake completes (`Complete`; a server goes on
  to `Confirmed` in the same step), for both roles. A client is not
  held to HANDSHAKE_DONE, which nothing retransmits before step 4: a
  lost one would otherwise end a working client (review C3; quic-go
  does the same).
- **When it passes** while still handshaking and not closing: the
  connection ends silently (question 1), as an idle timeout does: `end
  HandshakeTimeout`, every key freed and the spaces emptied (part 4,
  L-6), `Closed HandshakeTimeout` and `ToEndpoint ConnClosed`. The
  shell frees TLS at any `Closed` already (`Shell.hs`, L-6).
- **Why silent:** RFC 9000 has no error code for a timeout (§20.1); its
  idle timeout, the same kind of end, is silent (§10.1); §10.2's
  immediate close is for protocol violations and the application's
  closes; and in the attack case the peer is the one the deadline is
  for. Seven of the nine surveyed servers with a deadline end
  silently. A real but slow client learns of it from step 5's
  stateless reset, and until step 5 from its own idle timeout (review
  S2). (The first draft also argued that a close in an Initial is
  padded to 1200 octets; a server's is not, review E2.)
- **`HandshakeTimeout`** joins `CloseReason` (`Connection/Types.hs`),
  as `docs/quic-interface.hs` and the spike already have it. Nothing
  outside the core takes `CloseReason` apart with a `case`, so no other
  package changes (review G6). Step 5's count of handshakes in progress
  (Q7) must also end at `Closed HandshakeTimeout` (review S3).
- **Timers:** `deadline` includes it while `cState c < Complete`;
  `expire` checks it with the idle timeout. When both have passed by a
  late `Timeout`, the reason is the earlier one's (review C8). In
  closing or draining only their own end counts, as now.
- **Settings elsewhere:** the shell harness's `testSettings` sets
  `Nothing`, as it sets no idle timeout, so `flush` never meets it
  (review C4); a test that wants the deadline sets it. The interop
  driver keeps the default; its runs finish well inside 10 s.

### The precedence of errors, as the code has it (review C1, S1)

Per packet, in order: the connection's state (closing answers through
`closingPacket`, draining drops); a discarded level; the reserved bits;
the whole payload's decoding (the first frame `decodeFrames` refuses,
including a frame not permitted in the packet type, wins over every
frame's meaning); the duplicate number (so a duplicate that does not
decode still closes, review C9); a 1-RTT key update; then each frame's
meaning in order, a peer's CONNECTION_CLOSE and our refusals alike. At
the Initial level every refusal is `Dropped ForgeableInitial`, while a
peer's CONNECTION_CLOSE is acted on (question 4). Per datagram: packets
in order, TLS's answer to each packet's `TlsProvide` before the next
packet is admitted (part 3, E1). Once closing starts, the rest of its
entry datagram is neither counted nor answered (part 4, S6).

### Tests at the core

Precedence, each over one step:
- **The meaning of frames, in order:** a confirmed server given a
  1-RTT packet of HANDSHAKE_DONE then NEW_TOKEN closes with frame type
  0x1e; the other order with 0x07 (`foldFrames`' order; in a Handshake
  packet the decoder would refuse both, review C1).
- **Decoding before meaning:** 1-RTT NEW_TOKEN then an unknown frame
  type 0x1f closes with FRAME_ENCODING_ERROR and type 0x1f (review C1).
- **A refused frame after CRYPTO:** a Handshake packet of CRYPTO then a
  STREAM frame closes with PROTOCOL_VIOLATION and type 0x0a, and gives
  TLS nothing (review C2).
- **A refused meaning after CRYPTO:** a Handshake packet of CRYPTO then
  an ACK of a packet never sent closes with PROTOCOL_VIOLATION and type
  0x02, and gives TLS nothing (review G3).
- **The same in an Initial:** dropped (`ForgeableInitial`), nothing
  given to TLS, the `Deadline` unchanged.
- **A failed Initial, then a valid Handshake packet:** the Initial
  dropped, the Handshake packet processed.
- **A close, then more in the same datagram** (review E1): the first
  packet's error closes; the later packets are not answered (a
  malformed one is `Dropped AfterClose`); the close's code is
  unchanged; in the next datagram the answers come as closing gives
  them.
- **A duplicate that does not decode closes** (review C9), one more
  case in the `duplicate` test.
- **A server drains on an Initial CONNECTION_CLOSE** (review G2;
  `drainingEarly` is the client's), with CRYPTO before the close given
  to TLS nothing.

The deadline (with `Just` 10 s unless said):
- A server hearing nothing: open at 9.999 s, ended at exactly 10 s,
  `Closed HandshakeTimeout`, nothing sent, every key freed.
- A server given a valid Initial PING every second: an ACK sent for
  each (review S6), open at 9.999 s, ended silently at 10 s. The idle
  timer alone would never end it.
- Completed at 9 s: no deadline after; open at 11 s.
- A client in `Complete` without HANDSHAKE_DONE: open past 10 s
  (review C3).
- Closing at 9 s, with the default 333 ms initial RTT (so closing ends
  after 10 s): no `HandshakeTimeout` at 10 s (review G7).
- A packet arriving in the step at the deadline is not processed: the
  deadline is checked first (review G7).
- Both timers past by one late `Timeout`, idle shorter: `IdleTimeout`
  (review C8).
- `Nothing`: no deadline, the idle timeout ends it; `Just 0`: ended at
  the first step after creation.
- `silentPeer` moves to a confirmed server, so it still checks Q13's
  30 s idle default by behaviour (review G1): open at 29.999 s, ended
  at 30 s with `IdleTimeout`.
- The defaults pinned: `Just` 10 s.
- The `Deadline` output: the earliest of the deadline, the idle timeout
  and the ACK timer while handshaking.

### Tests at the shell

- **TLS's verdict on one packet before the next packet's error**
  (review E3): one datagram of two Handshake packets sealed with the
  client's keys, as `provideRefused` (audit SH-1) builds them: the
  first completes a flight TLS refuses, the second carries NEW_TOKEN.
  Closed with 0x0128, frame type 6; the second packet `Dropped
  AfterClose`; one close sent.
- **A client that stops after its first flight** is ended at the
  deadline, and TLS is freed (a regression check: the shell frees TLS
  at every `Closed`, review S5).

### Mutants

- The deadline never passes; passes at the idle timeout's time;
  counted from the last packet rather than the creation; `>=` written
  `>`; still armed after completion (`< Confirmed` for `< Complete`,
  caught by the client in `Complete`); checked while closing; checked
  after the input rather than before.
- `deadline` without the handshake timer.
- `Just 0` read as none, and `Nothing` as at once.
- The default not 10 s.
- `end IdleTimeout` in place of `end HandshakeTimeout`; the later
  timer's reason when both have passed.
- An Initial's CONNECTION_CLOSE dropped as forgeable (review G2).

### Not in part 5

- An invalid Retry token (INVALID_TOKEN, Q7): step 5, which makes
  Retries.
- Handshakes in progress per endpoint and per address (Q7), ended by
  `Closed HandshakeTimeout` too: step 5.
- AEAD limits, the previous keys' discard and §6.2's other
  KEY_UPDATE_ERROR cases (audit Q-4, Q-5): part 6.

### Decided by the user (2026-12-09)

1. **Silent at the deadline**, as the idle timeout.
2. **`Just` 10 s by default, `Nothing` for none, 0 at once**, shared
   with TCP's `timeoutHandshake` through the endpoint.
3. **Counted from the core's creation**, ending at completion for both
   roles.
4. **A peer's CONNECTION_CLOSE in an Initial is acted on** (draining),
   as all eleven surveyed servers do. RFC 9000 §21.1.1.3 accepts that
   an attacker who sees the client's first Initial can end a handshake
   ("by replacing or racing Initial packets"); refusing the close would
   only hold a client's legitimate early abort until the deadline.

### As built: part 5 (2026-12-09)

- **The core** (`Connection.hs`, `Connection/Types.hs`):
  - `csHandshakeTimeout :: Maybe Duration`, `Just` 10 s by default;
    `cStarted`, the `Time` given to `newConn` or `newClient`;
    `HandshakeTimeout` in `CloseReason`.
  - `handshakeAt` arms the deadline while `cState c < Complete`.
    `expire` checks it with the idle timeout and ends with the earlier
    one's reason, the deadline's on a tie (the two sorted, stably);
    `deadline` includes it. §21.6 is cited at `handshakeAt` and at the
    test with Initial PINGs.
  - `addDuration` and `milliseconds` (`Time.hs`) saturate: a deadline
    past the clock's last time is never, where it used to wrap to one
    in the past and end the connection at once (a peer's
    max_idle_timeout can be 2^62 - 1 ms). From Fable's review below.
- **Core tests** (all pass, 191 in the suite):
  - "the precedence of errors (part 5)" in `ConnectionTests`: the
    frames' meaning in order (1-RTT HANDSHAKE_DONE then NEW_TOKEN, and
    the reverse), decoding before meaning (FRAME_ENCODING_ERROR 0x1f),
    a refused frame after CRYPTO (PROTOCOL_VIOLATION 0x0a and 0x02, TLS
    given nothing), the same in an Initial (dropped, the `Deadline`
    still the creation's 10 s), a failed Initial then a valid
    Handshake packet, and a close then more in its datagram (one
    `SendClose`, `AfterClose`, then two answers in the next datagram).
    The `duplicate` test gains the duplicate that does not decode.
  - "the handshake's deadline (part 5)" in `ClosingTests`: the eight
    deadline tests of the plan, `Deadline` while handshaking, and a
    server draining on its client's Initial CONNECTION_CLOSE (built on
    a server with Initial keys only: with Handshake keys installed,
    CRYPTO at the Initial level is "past the end of a level TLS has
    left" and drops the Initial, which is why the first attempt at
    this test failed).
  - `silentPeer` now checks Q13's 30 s on a confirmed server.
  - From Fable's review: a client still handshaking ended at 10 s; the
    deadline counted from the creation when the first step comes at
    0.5 s; `Just maxBound` never ends; the idle timer, still armed, not
    checked while closing or draining (each entered at 4 s, idle due at
    5 s, ended at closing's end); a max_idle_timeout of 2^62 - 1 ms
    never ends; and the Initial PINGs test checks that each answer
    holds an ACK, not only that there are nine.
- **The shell:** `testSettings` has no deadline, and `Setup` gains
  `suHandshake` for a test that wants one. Two tests in
  `HandshakeTests`: TLS's verdict on one packet before the next
  packet's error (0x0128, frame type 6, the NEW_TOKEN packet
  `AfterClose`), and a client that stops after its first flight
  (ended at 10 s on the fake clock, TLS and keys freed). The shell's
  suites and the aioquic interop (15 runs, with the default deadline)
  pass.
- **Mutants:** thirteen new ones, all caught. "Checked after the
  input" cannot be one line; its mutant is instead the step that
  processes a packet after the end (`if ended` written `if False`),
  caught by the packet at the deadline. Three older mutants pointed
  at the rewritten `expire` and the settings' last line: the idle
  timeout's `>=` one is now the new shared one, the "closes silently"
  one moved to the shared guard, and the initial RTT's lost its brace;
  the last two are caught. I first judged "checked while closing"
  (`st < Closing` written `st < Ended`) equivalent, since the deadline
  is never armed past `Complete`; Fable found it is not, because the
  idle timer is, and no test had a `Timeout` in closing after the idle
  time and before closing's end. It is restored, with that test, beside
  `cState c /= Complete` (the deadline armed while confirmed, closing
  or draining).
- **Fable's review of the build** (`~/src/quic-survey/fable-step2-part5-impl-review.md`):
  nothing serious; two test gaps (the mutant above, and no client
  ended at the deadline, so a server-only deadline passed), one minor
  (the creation against the first step), the wrapping clock, and
  nits: the tie's reason in the comment, `expire`'s timers as a guard
  like the one above it, and this section's wording. All seven taken,
  with eight new or rewritten mutants (the closing one, a server-only
  deadline, the two saturations, and the four on the rewritten guard),
  all eight caught; core 191 and shell 36 tests pass.
- **Every mutant of `Connection.hs` and `Connection/Types.hs`** (157,
  the new ones included) run against the changed timers: all caught.
- **Duvet:** §21.6 is implemented and tested in the snapshot.

## Part 6: the plan (2026-12-10; revised after Fable's review)

Key update in both directions with the usage limits (Q4, "Key update
(RFC 9001 §6; Q4)" above). The rest of step 2 is built; this part
closes the coverage audit's Q-4 and Q-5.

Fable reviewed the draft (`~/src/quic-survey/fable-step2-part6-review.md`):
the account of what is built is accurate; one error (the 7/8 close
would have fired for a SHOULD), two test gaps, and nits. All are
folded in below and marked "(review N)".

### What is built already

Part 1 built `Keys.hs`, and part 3 wired its read side into the
connection:
- **Choosing a key** by phase bit and recovered number (`chooseRead`,
  §6.5): the previous keys below the current phase's lowest number,
  the next keys otherwise, and none for the next keys until ours could
  answer (`wNext` derived).
- **A peer's update:** `opened Next` advances the read phase and, when
  the peer started it, the write phase too, before any ACK is built
  (§6.2). The old write key is freed at once, and the next generation
  is asked for at once (`DeriveNext`; the shell answers within the
  step, so no packet waits on a derivation, §6.3).
- **KEY_UPDATE_ERROR** for §6.4's old keys above newer ones
  (`OlderKeysAbove`) and §6.2's consecutive updates
  (`ConsecutiveUpdate`, cleared by `ackSentInPhase`).
- **Counting:** `kFailed` (every packet that failed to open, any level)
  and `wSealed` (1-RTT packets sealed with the current write key),
  both tested and mutated, neither read (audit Q-4).
- **Writing:** only the current write key is used (`writeKey`), and
  `startUpdate` exists but nothing calls it.
- **Sent packets** record their key phase (`sentKeyPhase`, `Space.hs`),
  unread (audit Q-5's related item).

### What part 6 adds

1. **The previous read keys freed three PTOs after the phase advanced**
   (§6.5 SHOULD; audit Q-5). A new timer, `cPreviousUntil`, set when
   `opened Next` succeeds (the first packet under the new keys: for an
   update we started, the peer's first packet in the new phase, as
   decided in survey Q2) and cleared when it fires. It is re-armed by
   every successful `opened Next`: a second update frees the older
   previous keys at once, and the new previous keys get their own three
   PTOs. It is cleared on closing, draining and the end, whose key
   discards already free `rPrevious`. It goes in `deadline`'s list
   beside the ACK timer, and `expire` calls `K.discardPrevious` and
   emits `KeysDiscard` without ending (review 7).
2. **Starting an update** (§6.1). `startUpdate` is called before a
   1-RTT packet is built, when all of these hold:
   - the connection is `Confirmed` (§6.1 MUST);
   - no update is under way (read and write phases equal) and the next
     write key is derived (`startUpdate`'s own checks);
   - a packet sent in the current write phase has been acknowledged.
     §6.1's MUST asks this only of a subsequent update; we ask it of the
     first too, one rule, stricter than the MUST (ngtcp2, quic-go and
     neqo exempt the first; review 6);
   - three PTOs have passed since that acknowledgement (§6.5 SHOULD;
     but see item 3). The connection keeps `cPhaseAcked :: Maybe Time`,
     set by the first ACK that newly acknowledges a packet of the
     current write generation, cleared when the write phase advances
     (ours or the peer's);
   - `wSealed` has reached three quarters of the confidentiality limit
     (Q4's decision).
3. **The confidentiality limit** (§6.6): at seven eighths, if a MUST
   blocks the update (not confirmed, no current-phase packet
   acknowledged, next keys not derived, an update under way), the
   connection closes with AEAD_LIMIT_REACHED (0x0f), as §6.6
   recommends ("before reaching a state where key updates are not
   possible"). If only the three-PTO wait blocks it, the update starts
   anyway: the wait is a SHOULD, and RFC 9001 §6.5 says the cost of
   skipping it is that packets "could" be discarded, better than a
   close (review 1).
   - **Where:** the check is per packet, in `packet` inside `send`, since
     limit 8 leaves one packet between 3/4 and 7/8. Rather than close
     from inside the send loop, `packet` refuses to build at 7/8 and
     sets a flag that `step` turns into the close after `send`, so the
     order of `Transmit`, `SealClose` and the write keys' `KeysDiscard`
     is the ordinary one (review 5). The close itself is sealed with
     the current key, still under the limit, so no key ever seals past
     it.
   - Only 1-RTT keys are counted. §6.6's confidentiality MUST covers
     every key, but Initial and Handshake keys cannot reach 2^23 within
     the 10 s handshake deadline; left out on purpose (quinn counts
     them; review 9).
4. **The integrity limit** (§6.6 MUST; audit Q-4): when `kFailed`
   exceeds it, the connection closes at once with AEAD_LIMIT_REACHED
   and processes no more packets (the closing state answers, it does
   not process). Checked on `PacketUndecryptable` while `< Closing`.
   Both limits compare with `>`: §6.6 says "exceeds" for each, and the
   close comes on the packet that takes the count past the limit
   (review 9).
   A packet never tried (no key) still does not count (decided in
   step 2: as picoquic; ngtcp2 counts it).
5. **An ACK under old keys acknowledging a packet sent with newer ones**
   (§6.2 MAY; Q4 chose to raise it): KEY_UPDATE_ERROR. The phase bit
   cannot say "newer" once two updates have happened, so sent packets
   record their write generation (`sentKeyGen :: Maybe Word64`,
   replacing `sentKeyPhase`; the phase is its parity), `Keys` counts
   generations (`rGen`, `wGen`), and the carrying packet's generation
   is `rGen - 1`, `rGen` or `rGen + 1` for `Previous`, `Current`,
   `Next`, counted from the keys before `K.opened` runs (after it, a
   `Next` packet's generation is `rGen`); `K.opened` returns it, so
   there is one place that knows (review 4). `frame` needs the
   packet's generation, so `foldFrames` takes it. The error is strict:
   some newly acknowledged packet has `sentKeyGen > carrying`. Only
   newly acknowledged packets are checked: Space forgets acknowledged
   packets and ACK-only packets past the newest 1000, so a repeat or
   an ACK of a forgotten packet passes, which a MAY allows (review 8). A conforming peer
   never trips it: it updates its send keys before acknowledging a
   packet received under new ones (§6.2 MUST), whatever the network
   reorders.
6. **Citations** for what part 1 built and duvet does not yet record:
   §6.1's "MUST retain old keys until it has successfully unprotected a
   packet sent using the new keys" (`opened Next` is the only rotation
   of the read keys), §6.2's two MUSTs (`advanceWrite` in `opened`),
   §6.3's two sets of read keys and no timing signal (`installRead`,
   `opened`'s `DeriveNext`), §6.4's "same or newer" (`writeKey`), and
   §6.6's counting MUSTs.

### Open questions (recommendations; for Fable, then the user)

The survey of step 2 (`~/src/quic-survey/notes/step2-survey.md`, Q2,
six servers) answers most of them; Fable may ask for a wider one.

1. **Which limits, when the core does not know the suite?** The core
   is never told the AEAD. RFC 9001 §6.6: AES-GCM 2^23 confidentiality,
   2^52 integrity; ChaCha20-Poly1305 no practical confidentiality
   limit, 2^36 integrity. We offer the two AES-GCM suites and ChaCha20.
   - (a) **Recommended:** the smallest of each across our suites, for
     every suite: 2^23 and 2^36, as `ConnSettings` fields
     (`csConfidentialityLimit`, `csIntegrityLimit`) that tests shrink.
     A ChaCha20 connection updates every 6.3 million packets instead of
     never; that is one key derivation. msquic uses one integrity limit
     for every suite.
   - (b) The shell tells the core the suite with the 1-RTT keys, and
     the core picks its limits. Exact, and a change to `TlsEvent` and
     the shim.
2. **Start an early update to exercise the path?** quinn starts one
   after a random 10 to 1,000 packets and quic-go after 100, "to
   exercise the key update mechanism"; ngtcp2, msquic and picoquic
   update at the limit, s2n-quic and neqo at a margin before it, and
   quiche, lsquic, haproxy and kazu-quic never (Fable checked the five
   trees step 2's survey left out; two of eleven update early).
   - **Recommended: no.** It costs every connection a derivation and
     meets peers' bugs in production rather than in our tests; the
     shell's tests and interop exercise both directions with small
     limits instead.
3. **Raise KEY_UPDATE_ERROR for an ACK under old keys (item 5)?** Q4
   said yes. None of the six surveyed servers raises it as written
   (quic-go raises a near variant). **Recommended: yes**, as decided:
   a conforming peer cannot trip it, and it costs a generation number
   per sent packet.
4. **The three-PTO wait before an update: every update, or only after
   a previous one?** §6.5 asks for it "after receiving an
   acknowledgment that confirms that the previous key update was
   received". **Recommended: every update**, counted from the first
   acknowledgement in the current write phase: one rule, and the first
   update comes near the limit anyway. We would be the strictest of the
   eleven, which is harmless now that the wait never causes a close
   (item 3, review 1).
5. **Public types:** two new `ConnSettings` fields (question 1);
   `SentPacket`'s field changes type (internal to `hyperdrive-quic`,
   exported for tests). Your decision, as for every public type.

### Tests at the core

With `csConfidentialityLimit` and `csIntegrityLimit` shrunk:
- **Starting:** (the conditions as revised: the first update also needs
  an acknowledgement; the wait does not close) a confirmed server with limit 8 seals its seventh
  packet under new keys and its sixth under the old: the Key Phase bit flips, the
  old write key is freed and the next asked for. Not before
  confirmation (a complete, unconfirmed client at the same count),
  not without an acknowledgement in the current phase, not within three
  PTOs of it (one at 2.99 PTO, one at 3), not while closing, and not a
  second while the peer has not answered.
- **Completing ours:** the peer's first packet in the new phase opens
  with the next read keys; previous kept; freed at exactly three PTOs
  later (`KeysDiscard` at the time, not a nanosecond before), and the
  `Deadline` carries it.
- **The confidentiality limit:** with no acknowledgement ever, the
  update never starts, and the connection closes with
  AEAD_LIMIT_REACHED at seven eighths (a test of our rule, stricter
  than §6.1's MUST); no packet is sealed after the close with a count
  at or past the limit. With an acknowledgement inside the three PTOs
  at seven eighths, the update starts instead of the close (review 1).
- **The integrity limit:** `limit` failures keep the connection open;
  one more closes it with AEAD_LIMIT_REACHED; a following packet is
  answered with the close, not processed. Drops without a key (no next
  keys, a discarded level) do not count. Failures at every level count.
- **An ACK under old keys:** after our update, a peer that has not
  updated acknowledges our new-generation packet under the generation
  before, which for us is `Current`, since our read phase has not
  advanced: KEY_UPDATE_ERROR. This is the likeliest non-conforming
  peer, and the only test that catches `rGen + 1` for `Current`
  (review 3). A peer packet opened with the previous keys
  acknowledging a new-phase packet is KEY_UPDATE_ERROR too; the same ACK of an old-phase packet is not; after
  two updates (generations 0 and 2, the same phase bit) an ACK under
  generation 1 of a generation-2 packet is caught, which the phase bit
  alone would miss.
- **Peer updates, both roles, through `step`:** new tests (the existing
  ones are in `KeysTests`, on `Keys` alone, plus the `OlderKeysAbove`
  close; review 2). A peer's `PacketOpened ... Next` advances both
  phases, emits `DeriveNextKeys` and the old write key's `KeysDiscard`,
  its ACK goes under the new write key, `ConsecutiveUpdate` closes
  from the connection, and the previous keys' timer runs, re-armed by
  a second update.
- **While closing:** a peer's update is dropped (`NoKeysYet`, the next
  keys freed on closing), not counted, and the close still answered
  (review 10).
- **A model test:** random sequences of peer updates, our updates
  (small limit), reordered and lost packets, against a reference that
  numbers generations and applies §6.1-§6.6 literally: every packet
  opens with the generation that sealed it or is dropped, no key seals
  past the limit, and the connection closes only for the reasons
  above. Also on the write side (review 5): each generation seals at
  most the limit; every 1-RTT packet's phase bit is its generation's
  parity; no `OutPacket` or `SealClose` uses a key whose `KeysDiscard`
  came earlier in the outputs.

### Tests at the shell, and interop

- **Two shells** (the harness of part 3.3), both roles initiating with
  small limits: every datagram still reads back with the sender's keys
  at the right generation, the key table shrinks back after three PTOs,
  and a corrupted Key Phase bit is a failed decryption, not an update.
- **aioquic:** its client calls `request_key_update()` after the
  handshake and our server answers in the new phase; our client with a
  small limit updates against aioquic's server. `scripts/aioquic-peer`
  gains the option.

### The differential against ngtcp2 (decided 2026-12-10)

As in "Key update both ways" in the parts list: a C helper drives an
ngtcp2 server connection with null packet protection (as ngtcp2's own
tests do), and the same packet sequences go to it and to our core.
- **Compared:** which generation opens each packet, and whether it is
  accepted, dropped or ends the connection, and with which code.
- **Feasible** (review): ngtcp2's tests drive a server with null
  protection (`null_encrypt`, `null_hp_mask` in
  `tests/ngtcp2_test_helper.c`; `setup_default_server` and
  `test_ngtcp2_conn_key_update` in `tests/ngtcp2_conn_test.c`), and
  which key opened a packet shows in its `log_printf`.
- **Known disagreements, recorded not failed:**
  - ngtcp2 never raises KEY_UPDATE_ERROR (it drops such packets);
  - a packet with the other phase between the current phase's lowest
    number and the largest received is a forced failure there, where
    we try the next keys (and then raise `OlderKeysAbove`);
  - ngtcp2 derives the next keys one PTO after an update is confirmed,
    so a second peer update inside that PTO fails there and opens (or
    is `ConsecutiveUpdate`) here;
  - it frees old read keys at that point, we at three PTOs, so
    old-key packets between one and three PTOs fail there and open
    here;
  - its integrity close is at `>=` the limit, ours past it, and it
    counts packets with no key;
  - an update it starts needs neither an acknowledgement nor a wait;
  - part 5's precedence.

  Any other disagreement is read and either fixed or added to the
  known list with a reason.
- **Built** behind the `ngtcp2` flag, run by
  `scripts/differential-ngtcp2`, with a survey mode as the codecs' has.

### Mutants

Each condition of starting an update (confirmed, phase acknowledged,
three PTOs, three quarters), the wait closing instead of being
skipped at seven eighths, each limit's comparison (`>` and `>=`),
the close's code, the previous keys' timer (not armed, armed at one
PTO, not in `deadline`), the generation of the carrying packet
(`rGen` for `Previous`, `rGen + 1` for `Current`), the timer not
re-armed by a second update, and checking all acknowledged packets against
the current generation rather than the carrying one.

### Decided by the user (2026-12-10)

The five recommendations, as Fable also advised: one pair of limits
for every suite, 2^23 and 2^36, as `csConfidentialityLimit` and
`csIntegrityLimit`; no early update; KEY_UPDATE_ERROR for an ACK under
old keys; the three-PTO wait before every update, never a reason to
close; `sentKeyGen` replacing `sentKeyPhase`.

Later the same day, after a survey of eleven stacks
(`~/src/quic-survey/notes/step2-part6-aead-limit-survey.md`) and
Fable's review of the build: §6.6's "If a key update is not possible
or integrity limits are reached, the endpoint MUST stop using the
connection and only send stateless resets" is read as met by the close
with AEAD_LIMIT_REACHED and then the closing state, which processes
nothing and answers with the close as sealed under the limit, so the
key seals nothing more. Stateless resets are the endpoint's (step 5),
carry no code, and none of the eleven sends one here on purpose: six
answer with the close (ngtcp2, quic-go, s2n-quic and kazu-quic the same
octets, msquic and picoquic sealed again), neqo sends it once, and
quinn's resets come from its handling of unknown connection IDs.

### Not in part 6

- Updates while closing or draining (§10.2.1 does not expect them;
  part 4 frees the other keys).
- Appendix B's higher limits for small packets.
- The interop runner's `keyupdate` case: step 6.

### As built: part 6 (2026-12-10)

- **The core** (`Keys.hs`, `Connection.hs`, `Space.hs`,
  `Connection/Types.hs`):
  - `Keys` numbers its generations (`rGen`, `wGen`); `generationOf`
    gives a packet's from the keys before `opened`, `writeGeneration`
    the one each sent packet records (`sentKeyGen`, replacing
    `sentKeyPhase`), and `canUpdate` the checks `startUpdate` makes.
  - `csConfidentialityLimit` 2^23 and `csIntegrityLimit` 2^36, for
    every suite, as decided.
  - `confidentiality`, before each 1-RTT packet: the update at three
    quarters once confirmed, a packet of the generation acknowledged
    (`cPhaseAcked`) and three PTOs passed; at seven eighths the wait is
    skipped, and if a MUST blocks the update the packet is refused and
    `step` closes with AEAD_LIMIT_REACHED after sending (`cLimitClose`).
  - The integrity limit: past it, the close, from `PacketUndecryptable`.
  - The previous read keys' timer, `cPreviousUntil`, set by every
    rotation, fired by `expire`, in `deadline`. Not cleared on closing,
    draining or the end, as the plan said, but ignored there: `expire`
    and `deadline` look at it only below Closing, and the keys it
    would free are already gone.
  - KEY_UPDATE_ERROR, frame type 0x02, for an ACK carried under a
    generation older than a packet it newly acknowledges.
  - Citations for what part 1 built (plan item 6), and §6's new rules.
- **Found while building, not in the plan or the review:**
  - **A side that only acknowledges could never update.** Its packets
    are ACK-only, which are never acknowledged, so no packet of its
    generation ever is (§6.1's condition), and it would close at seven
    eighths: a client downloading for long enough. From three quarters
    until a packet of the generation is acknowledged, each ACK it sends
    carries a PING (`needPing`). Found by the two-shell test, where the
    side that only answers closed.
  - **The close at seven eighths fired with nothing to send.** The send
    loop's last look for a packet, which finds nothing owed, reached
    the check and set the close. `packet` now asks for the close only
    when the refused packet had frames. Found by the test above; the
    first mutant run had the "refused packet built" mutant surviving
    for the same reason, now caught.
- **Core tests** (all pass, 213 in the suite), `KeyUpdateTests`, 22:
  ours (at three quarters; one more under the old keys inside the
  wait, then the update at seven eighths; no acknowledgement, the
  close; not before confirmation; the previous keys freed three PTOs
  after the peer's first new-key packet; a side that only
  acknowledges; an older generation's acknowledgement not counted;
  after the peer's update, its generation's own acknowledgement; the
  wait from the generation's first acknowledgement; the previous keys'
  timer armed only by the update), the
  peer's (both roles through `step`; consecutive; twice, the timer
  re-armed; a forged flip keeps the next keys), the integrity limit
  (exceeded, not reached; failures at every level; drops without a key
  not counted), an ACK under old keys (the peer that has not updated,
  review 3; an old packet's ACK accepted; under the previous keys; two
  updates on, generation 2 under 1), while closing, and the model: a
  conforming peer, random sends, ACKs, losses, held and late packets
  and time, a packet opening only with its own generation's key, as an
  AEAD would; checking the write side's invariants (review 5), that a
  wrong key is tried only for a packet two or more generations old, and
  that no packet of the current generation or newer is dropped; with
  coverage required (two or more generations of ours in 30% of cases,
  of the peer's in 20%, a late packet of an older generation in 2%).
- **The shell:** `KeyUpdateShellTests`: each side starting updates
  with limit 16 (at least twice; every datagram read back; four keys
  left once quiet), and a Key Phase bit flipped in flight (a failed
  decryption, then the datagram as sent opens). The harness reads a
  packet sealed just before an update with the receiver's current read
  key (`Harness.readBack`), only in an entry that updated the sender's
  keys, before any packet of it read with the new key, and only if the
  receiver's read generation is the one before. All 39 pass.
- **aioquic:** runs 11 and 12. aioquic's client updates three times
  with a PING each (`--key-update`); our server follows each (read and
  write generation 3). Our client, limit 16, PINGs every 50 ms and
  updates three times; aioquic ends in phase 1. The driver keeps the
  first 1-RTT write key's secret and derives later generations from it
  to read back packets sealed just before an update, exactly the
  generation before the current one; a generation
  rebuilt from its own secret has the wrong header-protection key
  (§6.1: it is not updated), which the first attempt ran into. aioquic
  keeps no previous keys and its report now takes the key phase as it
  goes, since its close tears the keys down. All 17 runs pass.
- **The differential against ngtcp2** (`test-ngtcp2/conn.c`,
  `ConnDiff.hs`): a confirmed ngtcp2 server with stand-in protection
  whose tag names the generation, and ours, read the same packets from
  a peer that updates, holds packets and sends them late, flips a Key
  Phase bit, acknowledges, and waits. ngtcp2 calls decrypt with the
  current key even for a packet it has decided to fail unopened, so
  its choice is read from its log. 2,000 scenarios agree or differ in
  a known way; in a survey of 5,000, 71% agree to the end, and the
  first disagreement of the rest is one of four known differences:
  ngtcp2's next keys not yet derived within a PTO of an update (1,234),
  its previous keys freed a PTO after confirmation (111), our
  KEY_UPDATE_ERROR where it drops (108), and its previous keys kept
  until its update is confirmed (2). None unexplained. Narrowed after
  Fable's review: our KEY_UPDATE_ERROR is known only as the peer's
  second update (frame type 0, the next keys tried), and for a packet
  ngtcp2 fails unopened our outcome only taken, dropped or that close;
  an error from ngtcp2's writing is the outcome where it happens. Three
  differences the plan listed cannot occur in these scenarios: the
  integrity boundary (both limits the maximum), an update ngtcp2 starts
  (its max_encryption the maximum), and part 5's precedence (no long
  headers). The survey after narrowing: none unexplained.
- **Mutants:** 31 new (the 28 of the plan's list as built, the PING's
  two, the close's last look), and 7 older ones rewritten where part 6
  changed their lines: all 38 caught. After Fable's review, 3 more
  (every acknowledgement restarting the wait; the timer re-armed by
  every packet; the next keys' generation) and one rewritten: all
  caught. Then every mutant of the files
  part 6 touched (`Connection.hs`, `Connection/Types.hs`, `Keys.hs`,
  `Space.hs`, `Time.hs`; 265): all caught.
- **Duvet:** §6's rules as built and tested, except the MAYs not taken,
  Appendix B, and §6's "MUST NOT send a TLS KeyUpdate message" (TLS's,
  not the core's). §6.6's stateless-reset sentence is cited with the
  reading decided above.
- **Fable's review of the build**
  (`~/src/quic-survey/fable-step2-part6-impl-review.md`): nothing
  serious in the core; two test gaps (the wait from the first
  acknowledgement; the timer armed only by the update), three harnesses
  looser than they said (the differential's known differences, the
  shell's and the interop's read-back), and nits: the model without
  reordering, the close's key unchecked in `noAckCloses`, a guard for
  `generationOf Previous` at generation 0, `cLimitClose`'s lifetime,
  `readGeneration` and `currentRead`, and the doc points above. All
  taken.

## Step 3: streams and flow control (plan, 2026-12-10; revised after Fable's review)

The plan as first written follows; "Changes after Fable's review" at its
end overrides it wherever they differ, and "Decided by the user" records
the decisions that changed earlier ones.

Streams and flow control at the connection (RFC 9000 Sections 2-4,
19.4-19.14), with the stream inputs and outputs of Q2's interface
(`StreamSend`, `StreamConsumed`, `StreamRelease`, `StreamReset`,
`StopSending`, `StreamPriority`; `StreamOpened`, `StreamData`,
`StreamWritable`, `StreamAcknowledged`, `StreamResetByPeer`,
`StreamStopSending`). Loss recovery is step 4, so in step 3 nothing is
resent; what step 4 needs to resend is recorded now (Part 3b).

### What is decided already

- **Limits (Q9):** 100 bidirectional and 8 unidirectional streams the
  client may open; out-of-order data bounded in bytes by the window and
  in pieces by 1024 a stream and 4096 a connection (CRYPTO's pieces
  counting toward the 4096); response data held until acknowledged, 1
  MiB a stream and 2 MiB a connection, which `StreamWritable` reports.
- **Windows (Q13):** 1 MiB for the connection and each bidirectional
  stream, 4 KiB for each unidirectional stream; already the core's
  defaults (87e8a42). No tuning.
- **Credit (Q13, HTTP/2's D6):** given back as the application reads
  (`StreamConsumed`), not as data arrives; MAX_STREAM_DATA and MAX_DATA
  once the credit not yet given back reaches half the window. Credit
  the application can never return (a reset stream's) comes back at
  once.
- **Stream credit (missing decision 2):** a bidirectional stream counts
  against MAX_STREAMS until `StreamRelease` (its handler returned, or
  HTTP/3 refused it) and both directions are closed; a unidirectional
  stream until it ends, normally or by reset. Every peer-initiated
  stream gets `StreamRelease` exactly once.
- **Stream errors as a table (missing decision 3):** STREAM_STATE_ERROR,
  FINAL_SIZE_ERROR, FLOW_CONTROL_ERROR, STREAM_LIMIT_ERROR and
  FRAME_ENCODING_ERROR, each case with what the application sees, with
  a model test like HTTP/2's `test/StateTests.hs`.
- **STOP_SENDING (requirements check):** the core answers with
  RESET_STREAM carrying the client's code and reports
  `StreamStopSending`.
- **Priorities (Q17):** RFC 9218 with `hyperdrive-schedule`, the
  scheduler HTTP/2 uses, in the core; `StreamPriority` passes a
  stream's priority down.
- **The nuisance budget (Q9):** STREAM frames for closed streams and
  empty STREAM frames without a fin are charged to D9's leaky bucket;
  PROTOCOL_VIOLATION when it runs out, until HTTP/3 (H3_EXCESSIVE_LOAD).
- **Copies (Q3):** `StreamData` is a copy, never a slice of a receive
  buffer.
- **The ordered-delivery MAY (RFC 9000 Section 2.2):** not taken; data
  goes to the application in order only.

### What is built already

- **The codecs (step 1):** every stream and flow-control frame is
  decoded and encoded, with the offset-plus-length check (2^62 - 1) and
  stream counts above 2^60 refused.
- **Transport parameters (step 1):** ours from `defaultConnSettings`,
  the peer's validated and kept (`cPeerParams`).
- **The connection:** stream frames decode, are acknowledged and are
  otherwise ignored (`Connection.hs`, `frame`'s last case).
- **The sent packets** keep their number, time, whether ack-eliciting,
  and key generation; nothing yet of what they carried.

### Parts, each committed when its tests and mutants pass

**3a. Receiving.** A stream table in the connection, keyed by stream ID
(`Stream.hs`, pure, with its own tests):
- Peer-initiated streams opened implicitly in order (Section 3.2):
  `StreamOpened` for each, lowest first.
- STREAM frames reassembled: an ordered map of pieces; contiguous data
  from the read offset delivered at once as `StreamData` (a copy); the
  fin with the last. Overlaps keep the first copy (the MAY check of
  identical bytes not taken).
- Limits: the window (FLOW_CONTROL_ERROR); the pieces (1024 a stream,
  4096 a connection with CRYPTO's: the close, as for CRYPTO's buffer,
  with which code is open, below); the final size (FINAL_SIZE_ERROR).
- Credit back on `StreamConsumed`: MAX_STREAM_DATA at half; the
  connection's MAX_DATA at half.
- RESET_STREAM received: the final size checked, buffered data dropped,
  `StreamResetByPeer`, and the connection credit for everything up to
  the final size not yet consumed given back at once.
- Stream limits: STREAM_LIMIT_ERROR above ours.
- The error table and its model test, on the receive side.

**3b. Sending.**
- `StreamSend` appends to a stream's send buffer, within Q9's 1 MiB a
  stream and 2 MiB a connection (an input beyond the room
  `StreamWritable` gave is a programming error: refused, as HTTP/2's
  core does).
- Frames: STREAM frames sized to the packet's room, within the peer's
  MAX_STREAM_DATA and MAX_DATA; after ACK, HANDSHAKE_DONE and control
  frames in each packet.
- Which stream next: `hyperdrive-schedule` by RFC 9218 priority, the
  default for a stream without one.
- Each sent packet records what it carried that can be acknowledged or
  resent: stream ranges with fin, and control frames (MAX_DATA,
  MAX_STREAM_DATA, MAX_STREAMS, RESET_STREAM, STOP_SENDING,
  *_BLOCKED). On ACK: the ranges acknowledged, `StreamAcknowledged`,
  the room grows (`StreamWritable`). In step 3 nothing is resent; step 4
  resends from the same records.
- The peer's MAX_DATA and MAX_STREAM_DATA raise our limits (a smaller
  value ignored, Section 4.1); DATA_BLOCKED and STREAM_DATA_BLOCKED
  sent once per limit when blocked.
- Our streams: server-initiated unidirectional streams for HTTP/3's
  control and QPACK streams, opened by the first `StreamSend` on the
  next ID (or a new input; open, below), within the client's
  MAX_STREAMS; STREAMS_BLOCKED once per limit.
- `StreamReset` (RESET_STREAM; buffered data dropped), `StopSending`
  (STOP_SENDING), and the client's STOP_SENDING answered by
  RESET_STREAM with its code and `StreamStopSending`.
- `StreamPriority` into the scheduler.

**3c. Lifetime and the budget.**
- `StreamRelease` and stream credit as decided (missing decision 2):
  MAX_STREAMS sent (when, open below).
- A stream's state freed once both directions are terminal and, for a
  peer's bidirectional stream, released; a frame for a freed stream
  (its ID below the highest opened) ignored and charged to the budget.
- The nuisance budget (D9's leaky bucket) for stream frames, and
  PROTOCOL_VIOLATION when it runs out.
- The rapid-reset case: a client opening and resetting streams faster
  than handlers end is held by `StreamRelease`.

**3d. Between shells, against aioquic, against ngtcp2.**
- **Two shells:** a test application above each core (echo, sink,
  source) over the harness's link: every octet delivered once and in
  order, windows held, credit returned, streams released.
- **aioquic (runs 13-):** aioquic's client opens bidirectional streams
  to an echo application in the driver, with uploads larger than the
  window; our client to aioquic's server likewise; a reset and a
  STOP_SENDING each way.
- **ngtcp2:** the connection differential gains STREAM, RESET_STREAM,
  STOP_SENDING, MAX_* and *_BLOCKED frames: what each implementation
  does with a peer that exceeds flow control, changes a final size,
  sends on a closed stream or above the stream limit, with the
  differences found named as for part 6.

### Open questions, with the survey (recommendations)

The survey of eleven stacks is `~/src/quic-survey/notes/step3-survey.md`
(questions Q1-Q10, file:line for each fact).

1. **When credit goes back.** All but picoquic follow application
   reads. The threshold: half the window in quiche, lsquic, kazu and
   haproxy; a quarter in ngtcp2, neqo, quic-go and msquic; an eighth in
   quinn, a tenth in s2n. No timers (kazu alone resends each 50 ms
   later). **Recommended: half, as D6** for HTTP/2: one rule for both,
   and a 1 MiB window leaves 512 KiB in flight before an update.
2. **When MAX_STREAMS goes back.** Most count a peer's stream until the
   application is done and both directions are terminal, the ACK of our
   FIN or RESET_STREAM included, as missing decision 2 has it. Sent on
   every close by neqo, quic-go and msquic; at half the limit by quiche,
   haproxy, kazu, picoquic and lsquic; an eighth by quinn, a tenth by
   s2n (with a token bucket). **Recommended: for each released stream,
   one frame a packet carrying the newest limit**, so 100 stays the
   number of concurrent requests (at half, a client could have only 50
   new ones in flight at times). Rapid reset stays bounded by
   `StreamRelease`.
3. **The pieces limit's error code.** INTERNAL_ERROR in most (neqo
   PROTOCOL_VIOLATION; msquic drops the packet). Only picoquic has a
   connection-wide limit, a heuristic; ours (4096, Q9, from the second
   review's CONCERN 8) would be unusual but stays. **Recommended:
   INTERNAL_ERROR**: fragmenting within the window is not a protocol
   violation, so the close says we could not go on.
4. **Frames for freed streams.** All eleven ignore them silently; only
   ngtcp2 charges its glitch budget (10,000 tokens, 330 a second).
   None keeps the final size after freeing (RFC 9000 Section 4.5 allows
   it). **Recommended: ignore, and charge the budget as Q9 decided**,
   with D9's bucket sized so that a peer's ordinary retransmissions of
   data we had already taken never empty it.
5. **Opening our streams.** HTTP/3 opens three unidirectional streams,
   and a client must allow at least three (RFC 9114 Section 6.2).
   **Recommended: no new input; a `StreamSend` on the next unused ID of
   ours opens it**, and an ID beyond the client's MAX_STREAMS is a
   programming error the core refuses; STREAMS_BLOCKED once per limit
   if it ever is blocked (four stacks send it once per limit, four
   never).
6. **BLOCKED frames.** Once per limit value in most; s2n and msquic
   repeat while blocked; haproxy never sends them. Only neqo, lsquic and
   msquic answer one with a MAX_* frame. **Recommended: once per limit
   value; received ones ignored** (credit follows reads, Section 4.2's
   MUST).
7. **A reset received.** Buffered data is discarded everywhere; kazu
   alone lets the application read what was already in order. Most
   give the connection credit for everything up to the final size back
   at once (ngtcp2 when both directions close; haproxy never, a leak).
   **Recommended: undelivered data dropped, `StreamResetByPeer`, the
   credit back at once**; data already delivered is the application's.

Also from the survey, folded in above or noted:
- **A peer stream counts until the ACK of our FIN or RESET_STREAM**
  (most), not until it is sent (haproxy, kazu, picoquic).
- **Control frames before stream data** in every stack.
- **No STREAM frame smaller than 128 octets** unless it ends the data
  or is all that fits the stream's credit (ngtcp2 256, quic-go 128,
  picoquic 512): **recommended**, so a nearly full packet does not
  carry a 3-octet fragment.
- **Overlapping data compared:** only haproxy; not taken (Section 2.2's
  MAY).
- **Lost MAX_DATA or MAX_STREAM_DATA** before step 4 would stall a
  sender for good; in step 3 the tests run without loss, and step 4
  resends them first (they are recorded in 3b).

### Tests and mutants

As for step 2: each check with a test and a mutant; the stream error
table's model test; a model of a conforming peer for flow control
(every octet once, in order, never beyond a window, credit back as
consumed); duvet citations for Sections 2-4 and 19.4-19.14.

### Not in step 3

- Resending lost data and control frames (step 4).
- Connection IDs, paths and migration (step 5).
- HTTP/3 and its streams' meaning (step 7); the test applications stand
  in until then.
- Window tuning (Q13: later, measured).

### Changes after Fable's review (2026-12-10)

Fable reviewed the plan (`~/src/quic-survey/fable-step3-plan-review.md`,
RFC 9000 line numbers below are the duvet copy's): four errors, eleven
gaps, five nits; all taken.

**Errors**
- **R1. Freed streams are not charged** (open question 4, and part of
  Q9). One lost ACK of ours makes the client resend up to a window,
  about 870 STREAM frames for a stream we have freed; D9's bucket (a
  burst of 1,000, 100 a second) would nearly empty, two would close an
  honest connection. HTTP/2's C10 did not count frames on closed
  streams for the same reason, and all eleven surveyed stacks ignore
  them. Ignored, not charged, no final size kept. (Reworded in part 3c,
  after its survey: the 870 frames are a worst case, a peer that resends
  everything on a PTO. RFC 9002 Section 6.2.4 sends one or two probe
  datagrams, and our ACK of a probe covers the packets before it, so
  one lost ACK usually costs a packet or two of frames a PTO. Charging
  them would still close an honest connection on a bad path, and
  nothing on an open stream is charged either; the decision stands.)
- **R2. One rule for credit an application can no longer consume.**
  D6 returns connection credit as the application consumes. When it no
  longer can (RESET_STREAM received, `StreamRelease`, our `StopSending`,
  or a unidirectional stream's end), the core credits `finalSize -
  consumed` at once, or `highestReceived - consumed` now and each later
  octet on arrival while the final size is unknown (as quinn's stopped
  streams, `state.rs:302-303`); it delivers no more `StreamData`, and a
  later `StreamConsumed` for the stream is ignored. This removes a
  double count on reset and the leak a handler that never reads would
  cause (haproxy's, survey Q8). Invariant: credit returned over the
  connection's life equals the final sizes of the streams ended.
- **R3. The peer's stream limit is not a programming error** (open
  question 5). A client may allow us fewer than three unidirectional
  streams (valid QUIC, though RFC 9114 Section 6.2's MUST forbids it).
  A `StreamSend` on the next ID of a type the role may open is taken
  whatever the limit; the stream waits in Ready, STREAMS_BLOCKED goes
  once per limit, and a new output, `PeerStreamLimit dir n` (at
  `TlsDone`, and on each MAX_STREAMS that raises it), lets HTTP/3 close
  with H3_GENERAL_PROTOCOL_ERROR when fewer than three (as haproxy,
  `h3.c:3404-3409`). Misuse is only an ID out of order or a type the
  role may not open.
- **R4. No RESET_STREAM from a terminal send state.** "A sender MUST NOT
  send any of these frames from a terminal state" (891-892); the answer
  to STOP_SENDING is a MUST only in Ready or Send (985-989). RESET_STREAM
  and `StreamStopSending` only while the send side is Ready, Send or
  Data Sent; otherwise the STOP_SENDING is ignored; `StreamStopSending`
  once a stream (as s2n and ngtcp2).

**Gaps**
- **R5. BLOCKED frames received are validated, then ignored:**
  STREAM_DATA_BLOCKED for a send-only stream is STREAM_STATE_ERROR
  (6425-6426, MUST); it opens a peer's stream and is limit-checked
  (813-816, 1220-1222); STREAMS_BLOCKED above 2^60 refused by the codec
  as MAX_STREAMS is.
- **R6. The error table, written out** (both roles, types swapped for
  the client):
  - STREAM, RESET_STREAM, STREAM_DATA_BLOCKED: for our send-only stream,
    or our stream not yet created, STREAM_STATE_ERROR; for a peer's
    stream above the limit we sent, STREAM_LIMIT_ERROR; within it, the
    stream and every lower one opened.
  - MAX_STREAM_DATA, STOP_SENDING: for a peer's receive-only stream, or
    our stream not yet created, STREAM_STATE_ERROR; a peer's
    bidirectional stream above the limit, STREAM_LIMIT_ERROR; within
    it, opened (824-825).
  - Flow control: the largest received offset (not octets received)
    above the MAX_STREAM_DATA or MAX_DATA we have sent,
    FLOW_CONTROL_ERROR; a RESET_STREAM's final size counts (1183-1185).
  - Final size (1190-1196): a FIN at a size other than the known one, a
    FIN below the highest offset received, data at or past the final
    size, a RESET_STREAM's size other than the known one or below the
    highest received: FINAL_SIZE_ERROR. A repeated RESET_STREAM with the
    same size is ignored.
  - Both at once (amended after Fable's audit of part 3d, L1): a STREAM
    frame past a final size and a window, or a RESET_STREAM at another
    final size and past a window, the stream's or the connection's, is
    FLOW_CONTROL_ERROR. 4.1's MUST goes before 4.5's SHOULD. ngtcp2
    1.23.0 checks the windows first for STREAM but the final size first
    for RESET_STREAM; ours is one rule for both. The one exception is
    an empty STREAM frame without a fin past a final size: it is judged
    against the stream's window, where its offset is a claim, but not
    against the connection's, since it adds nothing to the largest
    offset received (R7).
  - MAX_STREAMS and STREAMS_BLOCKED above 2^60: FRAME_ENCODING_ERROR (the
    codec). A MAX_STREAMS, MAX_DATA or MAX_STREAM_DATA that does not
    raise the limit is ignored.
- **R7. Empty STREAM frames:** one opens the stream (limit-checked, lower
  IDs opened), is checked against a known final size, does not advance
  the largest received offset, and is charged only when it does nothing
  (the stream already open, the offset not past what is held). A fin
  with no data sets the final size as any FIN. msquic sends empty
  frames only to open a stream at once when its application asks
  (`QUIC_STREAM_START_FLAG_IMMEDIATE`, `stream.c:352`,
  `stream_send.c:830-843`), which opens and so is not charged.
  (Amended in part 3c: no empty frame is charged. One costs as much as
  a duplicate, which is free, and msquic's opening frame, resent after
  a lost ACK, arrives for an open stream; the rest of R7 stands.)
- **R8. MAX_STREAM_DATA only in Recv** (901-902): once the final size is
  known none goes out; MAX_DATA still does.
- **R9. Unidirectional streams get no `StreamRelease`** (amends missing
  decision 2 and `quic-interface.hs:305-308`): a client's control and
  QPACK streams never end, so "exactly once" could not hold. They are
  freed when the receive side is terminal, with R2's credit.
- **R10. Our RESET_STREAM:** its final size is the highest offset sent;
  queued, unsent data is dropped and never counted against the peer's
  MAX_DATA; the stream's held data leaves the room (`StreamWritable` to
  waiting streams); no STREAM or STREAM_DATA_BLOCKED after it (892-894);
  the send side is terminal when its packet is acknowledged; a
  `StreamReset` after our FIN is acknowledged, or after
  `StreamStopSending`, is ignored. It may be a stream's first frame
  (760-762), for HTTP/3's H3_REQUEST_REJECTED.
- **R11. Either role opens its own types:** the client role opens
  client bidirectional (and unidirectional) streams by the same rule,
  against the peer's MAX_STREAMS of that type.
- **R12. The room and `StreamWritable`:** room is the lesser of 1 MiB
  less what the stream holds and 2 MiB less what the connection holds.
  HTTP/2's C5 rule: a `StreamSend` that fills the room marks the stream
  waiting; `StreamWritable` goes to waiting streams as room frees; a
  send while waiting is the misuse output (as HTTP/2's
  `WroteBeforeWritable`), not an exception. The room does not depend on
  the peer's credit, so a client that never raises MAX_DATA pins up to
  2 MiB: bounded, and Q13a's progress timer on acknowledged data ends
  it. `StreamSend` data is kept by reference until acknowledged (the
  handler's own octets); Q3's copy rule is for receive buffers only.
- **R13. What a sent packet records, for step 4:** stream ranges
  `(stream, offset, length, fin)`, CRYPTO ranges per level, and control
  frames by kind (MAX_DATA, MAX_STREAM_DATA of a stream, MAX_STREAMS of
  a direction, RESET_STREAM, STOP_SENDING, the BLOCKED frames,
  HANDSHAKE_DONE), so that a loss re-emits from current state (the
  newest limit; nothing for a stream since freed) rather than stale
  octets (as quiche, `lib.rs:4351-4367`, and neqo, `fc.rs:330-334`).
  The send buffer per stream: a base offset, a `Seq` of the
  `StreamSend` chunks, an acknowledged-range set; chunks freed from
  the front as the acknowledged prefix passes them;
  `StreamAcknowledged` is that prefix's growth. Until step 4,
  ack-eliciting packets stay tracked until acknowledged, bounded by the
  2 MiB and the 10,000 control frames.
- **R14. Which frames open a peer's stream** (813-820): STREAM,
  STREAM_DATA_BLOCKED, RESET_STREAM, and for a bidirectional stream
  MAX_STREAM_DATA and STOP_SENDING. A RESET_STREAM first gives
  `StreamOpened` then `StreamResetByPeer`. The limit check comes before
  the freed-stream check: above the limit is STREAM_LIMIT_ERROR, never
  "freed".
- **R15. A reset after everything was delivered** (875-877): with the
  final size known and every octet delivered, a RESET_STREAM only has
  its final size checked; no `StreamResetByPeer`, so HTTP/3 does not
  abort a complete request.

**Nits**
- **R16. The periodic BLOCKED SHOULD** (1090-1092): recorded as a duvet
  exception rather than built (only s2n and msquic repeat, survey Q7);
  a blocked server with a silent client ends at the idle timeout.
- **R17. Pieces counted apart:** CRYPTO keeps its count per level as
  built (`maxCryptoPieces`, CRYPTO_BUFFER_EXCEEDED); streams have their
  own 4096 a connection, INTERNAL_ERROR (amends Q9's shared count; a
  server frees CRYPTO's spaces at confirmation, so sharing mattered only
  during the handshake).
- **R18. `hyperdrive-schedule`'s `Priority`** replaces the sketch's;
  `StreamPriority` for a stream not yet open is HTTP/3's to hold
  (bounded); the core ignores it.
- **R19. Frame sizing:** the last STREAM frame in a packet has no Length;
  several streams a packet; the 128-octet floor's exception includes
  "all that fits the connection's credit".
- **R20. Limits checked are the ones sent:** FLOW_CONTROL_ERROR and
  STREAM_LIMIT_ERROR against what we have sent, by the largest received
  offset.

**Parts and tests, revised**
- **3a receiving; 3b-i sending data** (the send buffer, STREAM frames,
  the scheduler, what packets record, ACK to `StreamAcknowledged` and
  `StreamWritable`); **3b-ii the control frames** (MAX_* both ways, the
  BLOCKED frames, opening our streams, STREAMS_BLOCKED and
  `PeerStreamLimit`, `StreamReset`, `StopSending`, the STOP_SENDING
  answer, `StreamPriority`); **3c lifetime; 3d the cross-checks.** The
  error table's model test completes in 3b-ii, which has our streams.
- **Model tests:** the conforming peer; a reassembly model (a known
  string split, reordered, duplicated and overlapped at random;
  delivered once, in order; pieces never above the caps); the
  accounting invariants (credit returned = final sizes of ended streams;
  MAX_STREAMS = initial + released; room + held = 2 MiB).
- **Two shells:** the link reorders and duplicates datagrams, but loses
  none, since nothing is resent before step 4.
- **aioquic:** check its stream window defaults so uploads exercise
  MAX_STREAM_DATA both ways.
- **ngtcp2:** `conn.c` gains the stream callbacks, extends credit after
  each delivery and streams at close; verdicts compared, not timing.
  Known differences to name: its fragmentation heuristic
  (INTERNAL_ERROR), its glitch charges, STREAM_DATA_BLOCKED's offset
  charged to flow control, its 256-octet minimum fragment.

### Decided by the user (2026-12-10)

The seven open questions as recommended, with R1-R20, and these changes
to earlier decisions:
- frames for freed streams are ignored, not charged (Q9 amended, R1);
- `PeerStreamLimit` added to the interface's outputs (R3);
- unidirectional streams get no `StreamRelease`; they are freed when
  their receive side ends (missing decision 2 amended, R9);
- the periodic BLOCKED SHOULD becomes a duvet exception (R16);
- CRYPTO's and streams' out-of-order pieces counted apart (Q9 amended,
  R17);
- 3b split into 3b-i and 3b-ii.


### As built: part 3a, receiving (2026-12-10)

- **`Hyperdrive.QUIC.Stream`** (new, pure): stream IDs (initiator,
  direction, index) and a stream's receiving part, `Recv`:
  - reassembly with CRYPTO's `uncovered` (exported from `Space`): the
    first copy of an octet kept, pieces copied (Q3, L-4), delivered in
    order with the fin last, once;
  - pieces kept apart, not joined as CRYPTO's are: joining copies the
    whole run on each piece added in front, so a peer sending a window
    backwards would cost quadratic copying; counted instead (1024 a
    stream, 4096 a connection, INTERNAL_ERROR, R17);
  - the final size and flow control (R6, R20): a fin below the largest
    offset received, data past the final size, a reset at another size
    or below what arrived, FINAL_SIZE_ERROR; the largest offset past
    the limit sent, FLOW_CONTROL_ERROR. A known final size is also the
    largest offset received (an invariant, noted on `rFinal`), so two
    mutants were equivalent and are not in the file: a case of its own
    for "a fin at another size" (it is either below what arrived or
    past the final size), and `recvStop` crediting up to the final size
    when known rather than the largest offset (the same number);
  - an empty frame without fin moves nothing (R7), but is still checked
    against the limit: past it, FLOW_CONTROL_ERROR, as in quiche (its
    offset claims data the limit forbids). (3a's `gotNothing`, kept
    for R7's charge, went in 3c with the charge.)
  - credit (R2, R8): `recvConsumed` gives connection credit back and a
    new MAX_STREAM_DATA at half the window, only while the final size
    is unknown; `recvStop` and a reset give back everything up to the
    largest offset at once, and a stopped stream's later data as it
    arrives; consumption after either is ignored;
  - a reset after everything was delivered is checked and ignored
    (R15).
- **The connection:** the peer's streams' receiving parts
  (`cStreams`), opened implicitly lowest first by STREAM, RESET_STREAM
  and STREAM_DATA_BLOCKED (and MAX_STREAM_DATA and STOP_SENDING on a
  bidirectional stream, R14); STREAM_LIMIT_ERROR past the limit sent;
  STREAM_STATE_ERROR for a frame on a stream of ours (none exist until
  3b-ii) and for MAX_STREAM_DATA or STOP_SENDING on the peer's
  unidirectional streams; the connection's limit on the sum of largest
  offsets, a RESET_STREAM's final size counted there too (Section
  4.5); MAX_DATA at half the window as credit comes back; the raised
  limits sent once, after the ACK, in the next 1-RTT packet only; a
  MAX_STREAM_DATA owed is dropped once the stream's final size is known
  (R8, Section 3.3). A close for a STREAM frame names 0x08 for all of
  0x08-0x0f, since the decoder keeps no type octet (ngtcp2 does the
  same). New:
  `StreamId`, the input `StreamConsumed`, the outputs `StreamOpened`,
  `StreamData` and `StreamResetByPeer`; `takeFitting`, exported for
  its test.
- **Not yet:** MAX_STREAM_DATA and STOP_SENDING received are only
  validated (their effect is on our sending part, 3b); `recvStop` is
  built and tested but nothing calls it until `StopSending` and
  `StreamRelease` (3b-ii, 3c); freed streams (3c).
- **Tests** (all pass, 235 in the core suite): `StreamTests`, 10,
  among them a reassembly model (a string split, overlapped, duplicated
  and reordered arrives once and in order) and a credit model (over a
  stream's life the credit given back is its final size, whatever ends
  it); "streams: receiving" in `ConnectionTests`, 12.
- **Mutants:** 36 new, all caught (two more were equivalent, above).
- **Fable's review** (`~/src/quic-survey/fable-step3a-impl-review.md`):
  nothing serious; twelve findings, all taken. Tests and mutants for a
  fin arriving alone, the client's role, a reset's size against the
  connection's limit, duplicates counted once, and the packet builder
  (control frames ack-eliciting, 1-RTT only, the room shrinking); the
  owed MAX_STREAM_DATA dropped once the size is known; citations for
  Sections 2.1, 3.2, 19.4, 19.5, 19.8, 19.10 and 19.13 at the code; the
  notes above on the empty frame, the frame type and the equivalent
  mutants; and the credit model's rare false failure (a reset ignored
  after everything was delivered) guarded. For 3b-ii: `recvStop` must
  drop the stream from `cStreamDataDue` and subtract `recvPieces` from
  `cStreamPieces` before it is called, as a reset does.

### As built: part 3b-i, sending data (2026-12-10)

- **`Hyperdrive.QUIC.Stream`'s sending part, `Send`** (pure): the
  application's chunks kept by reference (R12) in two queues, sent and
  not yet sent; `sendTake` gives the next octets within the peer's limit
  on the stream, with the fin only with the last octet or alone after
  it; `sendAcked` adds a range to the acknowledged set (joined with
  those it overlaps or touches) and frees the octets the acknowledged
  prefix passes (R13), giving how many, and notes the fin's
  acknowledgement when the range's frame carried it; `sendDone` is
  RFC 9000 Section 3.1's "Data Recvd" (every octet and the fin
  acknowledged), for 3c.
- **The interface** (Q2's sketch, with R12's misuse): the input
  `StreamSend sid chunks fin`; the outputs `StreamWritable sid room`,
  `StreamAcknowledged sid n` and `ProtocolMisuse m`, with `Misuse`:
  `SentBeforeWritable`, `SentAfterFin`, `SentOnReceiveOnly`,
  `SentOnUnopened`. Misuse closes the connection with INTERNAL_ERROR, as
  HTTP/2's closes it.
- **Decision (2026-12-11): misuse closes the connection.** As HTTP/1.1's
  Q4 and HTTP/2's core have it, `ProtocolMisuse` is a bug in
  hyperdrive's own driver, never the application's or the client's:
  the core has one caller, and after misuse its state for the
  connection cannot be trusted, so it closes and the server logs it
  (HTTP/2's `HTTP2DriverBug` through `settingsOnException`). A survey of
  the eleven stacks (2026-12-11) found that none closes the connection
  on application misuse of a stream's sending part: most return an
  error and leave the stream and connection alone; quinn and haproxy
  assert; picoquic, lsquic and kazu-quic accept some sends that break
  the protocol. They hand their transport API to arbitrary application
  code; ours does not. One layer up they agree with us: h3-quinn closes
  with H3_INTERNAL_ERROR when its own driver writes out of turn. Unlike
  HTTP/2's misuse, which closes without a GOAWAY, QUIC's sends
  CONNECTION_CLOSE, since without it the client waits for its idle
  timeout. The alternative considered, dropping the send and reporting
  it with the connection kept, would leave a `SentBeforeWritable`
  stream with a gap that only the driver could repair by a reset.
- **The room (R12, HTTP/2's C5):** each `StreamSend` that does not end
  the stream is answered by one `StreamWritable` with the room left
  (the lesser of 1 MiB less what the stream holds and 2 MiB less what
  the connection holds), at once while it is positive, else when
  acknowledgements free some. While a send waits for its answer, only
  the fin may come, without octets; it cancels the answer. A send is
  taken whatever its size, so a stream holds at most 1 MiB and one
  send. A send once closing is ignored, without an answer: unlike
  HTTP/2's C5, where a write to a response no longer sent is discarded
  and answered. The close is reported, so HTTP/3's driver must not wait
  for the answer once it is. One function, `answerWaiting`, answers the
  waiting streams that have room, after acknowledgements now and when a
  reset stream's held data leaves the room in 3b-ii.
- **Frames:** STREAM frames last in each 1-RTT packet, after ACK, PING,
  HANDSHAKE_DONE, MAX_DATA, MAX_STREAM_DATA and CRYPTO; several streams
  a packet; the frame that takes the rest of the packet without its
  Length, the others with it (R19); none under 128 octets because the
  packet is nearly full, unless it is all the stream or the connection
  could send (R19). The room of the frame without a Length is counted
  without one, so a full packet is exactly full (Fable's review). The
  frames with a Length are encoded from the send buffer's pieces,
  copied once. Padding now goes before a packet's frames, both the
  header protection's and a datagram's 1200, since a STREAM frame
  without a Length runs to the packet's end.
- **The schedule:** `hyperdrive-schedule`, every stream at the default
  priority until `StreamPriority` (3b-ii): non-incremental, so in
  ascending order of ID. A stream leaves it when it has nothing it may
  send: when its queue is empty, it comes back with its next send; when
  its own limit is reached, it stays out, even when sent to, until the
  limit rises (3b-ii). One stopped only by the connection's credit
  keeps its place.
- **Flow control:** each stream within the peer's limit for the streams
  it opens (`initial_max_stream_data_bidi_local`), all within its
  `initial_max_data`; the octets sent counted by offset.
- **What a packet records:** `SentPacket`'s `sentCarried`, with
  `CarriedStream sid offset length fin` so far (R13); on its ACK the
  ranges go to their streams, `StreamAcknowledged` for each prefix's
  growth, then `StreamWritable` for the streams waiting that now have
  room.
- **Not yet:** the peer's MAX_DATA and MAX_STREAM_DATA (3b-ii): until
  then a sender stops for good at the initial limits; the BLOCKED
  frames, our own streams, `StreamReset`, `StopSending` and
  `StreamPriority` (3b-ii); congestion control (step 4): everything the
  limits and the amplification allowance let go is sent in one step, in
  as many datagrams as it takes; lost packets' records stay until step 4
  declares them lost.
- **Found for 3b-ii:** our `defaultConnSettings` advertise no
  `initial_max_stream_data_bidi_local`, so the server could send nothing
  back on a stream a client of ours opens. Q13's 1 MiB belongs there
  when 3b-ii opens our streams.
- **The padding's order:** putting it after the frames, as before, only
  goes wrong with a Length-less STREAM frame followed by padding. Header
  protection's padding never follows one (such a frame fills the
  packet). A datagram's padding to 1200 can, at a client, once 3b-ii
  has client streams: an Initial ACK, the Handshake Finished and a
  1-RTT packet with stream data can share a datagram while the Initial
  keys last, and the length counted conservatively leaves a few octets
  to pad. No test reaches it in 3b-i; 3b-ii's client streams test it.
- **Fable's review, for later parts** (`~/src/quic-survey/fable-step3bi-impl-review.md`,
  finding 7), requirements:
  - 3b-ii: MAX_STREAM_DATA received raises the stream's limit and puts
    it back in the schedule when it has something it may send again;
    MAX_DATA needs nothing (credit-blocked streams keep their place).
  - 3b-ii: `StreamReset` and the answer to STOP_SENDING take the stream
    out of the waiting set, take its held octets from the connection's
    count, and call `answerWaiting`.
  - 3b-ii: each stream's priority kept, and every insert into the
    schedule made with it; today each send inserts at the default,
    which would undo a `StreamPriority`.
  - 3b-ii: our streams get sending parts with the peer's
    `initial_max_stream_data_bidi_remote` or `_uni`; `SentOnUnopened`
    for our next ID becomes the opening.
  - Step 4: the octets in flight are kept without offsets; resending a
    lost range means walking from the acknowledged prefix, and a lost
    range partly below it must be clipped. Keyed by offset, it would be
    a split. A lost fin is resent from the record's flag, not from
    `sFinSent`.
  - Step 7 (from the misuse decision above): the HTTP/3 driver's write
    blocks until its `StreamWritable` or the stream's end, as HTTP/2's
    server `write` does (`hyperdrive-server`'s `HTTP2.hs`), and nothing
    else reaches `StreamSend`, so no handler can cause misuse; it also
    cuts bodies into pieces (a single send is taken whatever its size)
    and copies small pieces out of large buffers (as HTTP/1.1's L-11),
    since the room counts octets, not the memory they keep alive. If
    handlers ever reach `StreamSend` more directly, the decision is
    revisited.
  - 3c: the connection passes the fin flag to `sendAcked`, but nothing
    reads `sendDone` yet, so a mutant dropping the flag there survives
    until 3c frees streams by it; it is listed then.
- **Tests** (all pass, 254 in the core suite): `StreamTests`' sending
  part, 5, among them a model (chunks appended and taken in random
  sizes, acknowledged in a random order with repeats: every octet once,
  in order, the fin once and last, all freed, done only at the end, the
  octets kept always the offsets' difference); "streams: sending" in
  `ConnectionTests`, 13 (among them room of exactly 0, a stream waiting
  on the connection's room answered by another's acknowledgement, two
  streams sharing the connection's credit in one packet, a repeated ACK
  answering nothing, full datagrams exactly 1200 octets and none over);
  `FrameTests`, 1 (a STREAM frame without a Length, one from pieces, and
  the overheads counted).
- **Mutants:** 52 new, all caught.


### Plan: part 3b-ii, the control frames (2026-12-11; revised after Fable's review)

What 3b-i left (its "Not yet"), with R3, R4, R5, R6 (completed), R10,
R11, R13 (the control half), R16 and R18, the notes Fable's 3b-i review
left for this part (7a-7d), and the misuse decision. Fable reviewed the
first draft (`~/src/quic-survey/fable-step3bii-plan-review.md`, F1-F15
below): four errors, seven gaps, four nits, all taken; the user agreed
(2026-12-11).

**1. The peer's limits raised.**
- MAX_DATA raises `cSendLimit`; MAX_STREAM_DATA raises a stream's
  `sLimit` (`St.sendRaiseLimit`); one that does not raise is ignored
  (4.1: "A sender MUST ignore any MAX_STREAM_DATA or MAX_DATA frames
  that do not increase flow control limits."). A stream that left the
  schedule because its own limit stopped it goes back in, at its own
  priority (item 7), when `sendWants` turns true (7a); a raise that
  does not reach past `sNext` changes nothing. Streams stopped by the
  connection's credit kept their place, so MAX_DATA needs nothing more.
  A raise never answers a waiting send: the room is ours, not the
  peer's (F15).
- MAX_STREAM_DATA for a stream whose sending part is reset or done is
  ignored (a delayed frame).
- MAX_STREAMS raises our limit for that kind (a smaller one ignored,
  19.11); the streams of ours it admits (item 3) go into the schedule if
  they want, and their owed RESET_STREAM and STOP_SENDING become
  sendable (F1). `PeerStreamLimit kind n` (R3, decided) at `TlsDone` for
  both kinds, and on each MAX_STREAMS that raises one, never on one
  that does not.
- `StreamKind = Bidirectional | Unidirectional`, new, for
  `PeerStreamLimit` and the records (F7): `Direction` in `Types.hs` is
  the keys' `Read | Write`.

**2. BLOCKED frames, once per limit value (R16, the user's decision),
detected from state, not from the stream pass (F3).**
- STREAM_DATA_BLOCKED, at the stream's limit (19.13: "the offset of the
  stream at which the blocking occurred"), owed when a stream is left
  with octets queued and `sendAvailable` 0: at the take that reaches
  the limit, at a `sendAppend` on a stream already at it, and at a
  `sendRaiseLimit` that leaves it so. Kept in an owed set
  (`cStreamBlockedDue`), once per `sLimit` (`sBlockedAt`, cleared only
  when the limit rises). The stream pass cannot find it: a stream at
  its own limit is out of the schedule.
- DATA_BLOCKED, at `cSendLimit` (19.12: "the connection-level limit at
  which blocking occurred"): a predicate in `flowFrames`, not a
  finding: `cSentData == cSendLimit`, `cDataBlockedAt /= Just
  cSendLimit`, and a scheduled stream with `sendAvailable > 0`. So an
  ACK-only packet carries it when nothing else is owed, and a MAX_DATA
  that raises the limit re-arms it.
- STREAMS_BLOCKED, at the peer's limit for the kind (19.14: "the
  maximum number of streams allowed at the time the frame was sent";
  not our count), when a stream of ours is held (item 3); once per
  limit value (`cStreamsBlockedAt` per kind), re-armed by a MAX_STREAMS
  that raises the limit but still leaves a stream held (F5).
- All three go as control frames, before STREAM frames. A reset drops
  the stream's owed STREAM_DATA_BLOCKED (891-894: no
  STREAM_DATA_BLOCKED in "Reset Sent", F5).
- The periodic SHOULD (1090-1092) a duvet exception, with R16's reason.

**3. Our streams (R3, R11).**
- **Which IDs (F6):** one rule for every stream input, by the ID's
  index against the next of its type: `cPeerNext` for the peer's, a new
  `cOurNext` for ours. Below it and absent from the tables (freed in 3c,
  or ended): ignored, so an input that crosses an end is never misuse.
  For ours, equal to it: `StreamSend` and `StreamReset` open it,
  anything else is misuse; above it: misuse (`NotOpened`). For the
  peer's, at or above: misuse (`NotOpened`).
- **Which types:** a server opens its unidirectional streams (type 3);
  a client its bidirectional and unidirectional streams (types 0 and
  2). A server's bidirectional type (1): misuse (`ServerBidirectional`;
  RFC 9114 Section 6.1 forbids it, and HTTP/3 is our only caller).
- **Before `TlsDone` (F8):** the peer's limits are unknown, and HTTP/3
  opens its streams after the handshake: misuse (`BeforeHandshake`).
- **Their parts:** the sending part's limit is the peer's
  `initial_max_stream_data_bidi_remote` or `_uni`. A bidirectional
  stream of ours also gets a receiving part with our
  `initial_max_stream_data_bidi_local`, which `defaultConnSettings`
  gains at Q13's 1 MiB (3b-i's finding; its comment becomes "for each
  bidirectional stream, whoever opens it", F14). No `StreamOpened` for
  our own streams.
- **Held past the peer's MAX_STREAMS (R3, open question 3):** the
  stream is created, its octets taken and answered as any (the room is
  ours), but nothing naming it is sent (F1): no STREAM frame (it is kept
  out of the schedule; a send on it must not insert it), and its owed
  RESET_STREAM or STOP_SENDING wait with it (1220-1223: "Endpoints
  MUST NOT exceed the limit set by their peer."). They cannot be
  dropped: a later stream of ours opens it at the peer implicitly. When
  MAX_STREAMS admits it, everything owed goes. STREAMS_BLOCKED as in
  item 2.
- **Frames on our streams, completing R6:** for our streams not
  created (index at or above `cOurNext`), all five stream frames are
  STREAM_STATE_ERROR (as now). On our unidirectional streams
  (send-only): STREAM, RESET_STREAM and STREAM_DATA_BLOCKED are
  STREAM_STATE_ERROR (as now). On our bidirectional streams: STREAM and
  RESET_STREAM go to the receiving part as for the peer's (counted in
  `cFlowReceived`); STREAM_DATA_BLOCKED validated and ignored (R5).
  MAX_STREAM_DATA and STOP_SENDING on any created stream of ours,
  held ones included, go to the sending part. No STREAM_LIMIT_ERROR
  for frames on our streams.

**4. `StreamReset sid code` (R10).**
- On a stream with a sending part, not yet reset and not done:
  `St.sendReset code` empties the sending part (the queues, what is in
  flight, the ranges: `sendHeld` 0 afterwards) and keeps the code and
  `sNext`, the final size (F2). Its held octets leave `cHeld` once,
  there; queued octets are never counted against MAX_DATA (6302-6303:
  the final size is what counts). It leaves the schedule and the waiting
  set (its pending send is not answered: the driver reset it), then
  `answerWaiting` answers the others (7b), its owed STREAM_DATA_BLOCKED
  is dropped, and RESET_STREAM is owed, as a control frame (held with
  the stream, item 3).
- Afterwards the ACKs of its in-flight ranges free nothing:
  `sendAcked` on a reset part gives 0 and no `StreamAcknowledged`
  follows (F2). Step 4 resends none of its ranges (6067-6068).
- When the packet carrying the RESET_STREAM is acknowledged, the part
  is terminal ("Reset Recvd"); a lost one stays "Reset Sent" until
  step 4. Unobservable until 3c frees by it, so its mutant waits for
  3c (as `sendDone`'s).
- After the part is done ("Data Recvd") or reset (owed counts):
  ignored. On the peer's unidirectional stream: `ReceiveOnly`. On our
  next ID: opens the stream and resets it (R10, its first frame).
- The other direction is untouched (1160-1162: "RESET_STREAM has no
  effect on data flow in the opposite direction."): the peer's data on
  it is still delivered, counted and credited (F9).
- A `StreamSend` after `StreamReset`: misuse, `SentAfterEnd`.

**5. STOP_SENDING received (R4).**
- While the sending part is Ready, Send or Data Sent (not reset, owed
  or sent, and not done): as `StreamReset` with the frame's code (3.5:
  "An endpoint SHOULD copy the error code from the STOP_SENDING
  frame"), and `StreamStopSending sid code`, once a stream. In Data
  Sent the MAY to defer is not taken: reset at once (open question 1,
  as ngtcp2, quiche, quic-go, neqo, kazu and s2n). Its final size is
  then the fin's, so a peer that had everything may suppress the reset
  (875-877).
- `StreamStopSending` is also the answer to a send waiting for room
  (as HTTP/2's `RequestAborted`): the stream leaves the waiting set, so
  a later ACK answers nothing. A `StreamSend` or `StreamReset` after
  it is ignored without misuse, since it can cross the output.
- A STOP_SENDING that is the first frame for a peer's bidirectional
  stream (R14) opens both parts and finds the sending part Ready:
  `StreamOpened`, then `StreamStopSending`, and a RESET_STREAM with
  final size 0 (F9).
- Otherwise (reset, done): ignored.

**6. `StopSending sid code` (our input; F4).**
- On a receiving part not already stopped, whatever its state
  ("Recv", "Size Known", or all received): `recvStop` (R2: the
  application can no longer consume, so the credit comes back), after
  taking the stream out of `cStreamDataDue` and its pieces out of
  `cStreamPieces` (3a's note). No more `StreamData` for it.
- The STOP_SENDING frame is owed (held with the stream, item 3) unless
  the peer reset the stream (998-999) or every octet has arrived
  (1004-1006: "once either all stream data or a RESET_STREAM frame has
  been received for the stream ... sending a STOP_SENDING frame is
  unnecessary"); in "Size Known" with data missing it is sent (972-974).
- A second `StopSending`, or one after the peer's RESET_STREAM: ignored.
  On our unidirectional stream (no receiving part): `SendOnly`.
  `StreamConsumed` stays lenient: ignored where there is nothing to
  consume.

**7. `StreamPriority sid p` (R18, 7c).**
- `hyperdrive-schedule`'s `Priority`, kept in the sending part
  (`sPriority`, default `defaultPriority`); every `Sch.insert` uses it
  (the send, the raise, the admission); a stream in the schedule moves
  at once. For a stream without a sending part, or ended: ignored.
  For a stream not opened: ignored (R18: HTTP/3 holds a priority for a
  stream not yet open).

**8. The closing state, and codes (F12, F13).**
- Once closing, `StreamReset`, `StopSending` and `StreamPriority` are
  ignored, as `StreamSend` is, checked before any misuse case, so an
  input that crosses our close never emits a second `ProtocolMisuse`.
- An error code above 2^62 - 1 cannot be encoded (`encodeVarint` would
  write a wrong value): misuse (`CodeTooLarge`) for `StreamReset` and
  `StopSending`, and the same for `Shutdown`, since only a driver bug
  makes one.

**9. What packets record (R13's control half; F10).**
- `Carried` gains `CarriedReset sid`, `CarriedStopSending sid`,
  `CarriedMaxData`, `CarriedMaxStreamData sid`, `CarriedDataBlocked`,
  `CarriedStreamDataBlocked sid`, `CarriedStreamsBlocked kind` and
  `CarriedHandshakeDone`, by kind. In step 3 only `CarriedReset` acts
  on ACK (item 4); MAX_STREAMS waits for 3c.
- What step 4 re-emits from each, from current state: stream ranges
  only while the part is not reset and the range not acknowledged;
  RESET_STREAM until acknowledged, from the code and `sNext` the part
  keeps; STOP_SENDING only while the receiving part is "Recv" or "Size
  Known" and not reset by the peer (1001-1006); MAX_DATA and
  MAX_STREAM_DATA at the newest limit, the latter only while the final
  size is unknown (R8); the BLOCKED kinds only while still blocked at
  the same limit. So the sending part keeps `sReset :: Maybe Word64`
  and `sNext` after a reset, and the receiving part its stopped flag.

**10. Interface changes (the user's decision).**
- Inputs: `StreamReset !StreamId !Word64`, `StopSending !StreamId
  !Word64`, `StreamPriority !StreamId !Priority`.
- Outputs: `StreamStopSending !StreamId !Word64`, `PeerStreamLimit
  !StreamKind !Word64` (decided); the type `StreamKind`.
- `Misuse` (open question 2, renamed): `SentBeforeWritable`;
  `SentAfterEnd` (after the fin or our reset); `NotOpened` (an ID above
  the next of its type, or the peer's not yet opened; never a freed
  one); `ReceiveOnly` (a send or reset on the peer's unidirectional
  stream); `SendOnly` (`StopSending` on our unidirectional stream);
  `ServerBidirectional`; `BeforeHandshake`; `CodeTooLarge`.

**11. For step 7 (F11), to the as-built's list.**
- After the driver's own `StreamReset` no `StreamWritable` comes: the
  driver's reset path wakes its blocked writer itself.
- `StreamStopSending` ends the wait, as the close does, and may come
  before any `StreamData` on a request stream.
- `PeerStreamLimit Unidirectional n` with n < 3 at `TlsDone`: close
  with H3_GENERAL_PROTOCOL_ERROR (R3).
- HTTP/3 holds a `StreamPriority` for a stream not yet open (R18), and
  gives its control and QPACK streams urgency 0.

**12. Tests and mutants.**
- `StreamTests`: `sendRaiseLimit`; `sendReset` (everything dropped,
  final size and code kept, later ACKs free nothing); the priority
  kept; the model extended with limit raises and a reset at a random
  point (no octet past any limit; after the reset, nothing taken or
  freed).
- `ConnectionTests`, "streams: control (part 3b-ii)":
  - limits: MAX_DATA and MAX_STREAM_DATA resume blocked streams;
    smaller ones ignored; a raise answers no waiting send;
  - BLOCKED: a send to a stream already at its limit owes
    STREAM_DATA_BLOCKED; a blocked connection with only an ACK arriving
    sends DATA_BLOCKED in that step; again after a raise that does not
    unblock; once per limit; before STREAM frames; none after a reset;
    STREAMS_BLOCKED's value with a limit of 0;
  - our streams: opened in order for both roles; misuse out of order,
    for a server's bidirectional type, before `TlsDone`; held past
    MAX_STREAMS (no frame naming it, not even its RESET_STREAM or
    STOP_SENDING), released by MAX_STREAMS; `PeerStreamLimit` at
    `TlsDone` and on a raise, none on a MAX_STREAMS that does not raise;
    a client-role stream received on with `bidi_local` and
    `bidi_remote` set apart (F14);
  - `StreamReset`: room freed once, waiting streams answered and not
    the reset one, then the in-flight ACKs free nothing and give no
    `StreamAcknowledged`; final size; ignored after done; the other
    direction still delivers and credits;
  - STOP_SENDING received in Ready, Send, Data Sent and after a reset;
    as a peer stream's first frame; a waiting stream then gets no
    answer from a later ACK;
  - our `StopSending` in Recv, Size Known with data missing (frame,
    pieces dropped, credit back, later data not delivered or credited
    twice), all received (no frame, credit back), after the peer's
    reset (ignored), once;
  - inputs for an ID below the next of its type and absent from the
    tables (an entry deleted by the test, standing in for 3c): ignored;
  - inputs once closing: ignored, no second `ProtocolMisuse`; codes
    above 2^62 - 1: misuse;
  - `StreamPriority`: reorders the schedule, kept across a send, a
    MAX_STREAM_DATA re-insert and an admission.
- The error table's model test completed (R6), both roles: each frame
  type against each kind of stream (ours created, held and not; the
  peer's; each direction; past the limit; our bidirectional stream's
  receiving part), the code expected.
- The conforming-peer model gains random `StreamReset`, STOP_SENDING
  and `StopSending` events, with `cHeld == sum sendHeld`, room plus
  held at most 2 MiB, and R2's credit invariant.
- Mutants for each check, among them: the hold's gate dropped (F1);
  `sendAcked` unguarded and the flight kept at a reset (F2); each
  BLOCKED detection point dropped and `cDataBlockedAt` not re-armed
  (F3); the owed STREAM_DATA_BLOCKED kept at a reset (F5); the Size
  Known case excluded (F4); `cWaiting` not cleared at STOP_SENDING and
  at our reset; `Sch.insert sid defaultPriority` in the raise path; a
  send on a held stream inserting it; `PeerStreamLimit` on every
  MAX_STREAMS; `BidiLocal` for `BidiRemote` (F14). Equivalent and not
  listed: the BLOCKED values `sNext` for `sLimit` and `cSentData` for
  `cSendLimit` (equal whenever owed); `CarriedReset` terminal on ACK
  (until 3c).
- Citations for 3.1, 3.3, 3.5, 4.1, 4.6, 19.4, 19.5, 19.10-19.14.

**Open questions, answered (Fable agreed; the user agreed 2026-12-11).**
1. **Data Sent and STOP_SENDING:** reset at once.
2. **`Misuse` names:** renamed, as item 10.
3. **A stream of ours past the peer's MAX_STREAMS:** created and held,
   with item 3's gate on every frame naming it.

### As built: part 3b-ii, the control frames (2026-12-11)

- **`Hyperdrive.QUIC.Stream`'s sending part** gains the peer's limit
  raised (`sendRaiseLimit`, a smaller one ignored, 4.1), the blocked
  state (`sendBlocked`: octets queued, none the limit lets go, at a
  limit not yet reported; it notes the limit, so once a limit), our
  reset (`sendReset code`: the queue, the flight and the ranges
  dropped, the code kept, `sendNext` the final size; held 0 afterwards,
  and `sendAcked` frees nothing on a reset part, so it never reaches
  "Data Recvd", F2), the peer's STOP_SENDING (`sendStop`, a reset
  marked as the peer's), "Reset Recvd" (`sendResetAcked`,
  `sendResetRecvd`, for 3c) and the priority (`sendPriority`, default
  `defaultPriority`). The receiving part gains `recvStopped` (by our
  stop or the peer's reset), `recvResetByPeer` (the peer's reset alone,
  for step 4) and `recvComplete` (every octet arrived: delivered, since
  what arrives in order is delivered at once; after our stop, arrived in
  order, `rArrived`, since nothing is delivered then. Data past a gap
  after a stop is not kept, so such a stream is never seen complete: at
  worst one STOP_SENDING more than needed).
- **The interface (item 10, as planned):** inputs `StreamReset`,
  `StopSending`, `StreamPriority`; outputs `StreamStopSending`,
  `PeerStreamLimit`; `StreamKind`; `Misuse` renamed and completed
  (`SentBeforeWritable`, `SentAfterEnd`, `NotOpened`, `ReceiveOnly`,
  `SendOnly`, `ServerBidirectional`, `BeforeHandshake`, `CodeTooLarge`).
  `StreamKind` is the frame module's type, renamed from its
  `Direction` and re-exported by `Connection.Types`: one type for the
  frames and the application, not two. The input `StopSending` and the
  frame share a name; the tests import the input qualified.
- **One rule for every stream input (F6):** `place`, by the ID's index
  against the next of its type (`cPeerNext`, and `cOurNext`, new):
  below it and in the tables, there; below it and gone, ignored; our
  next, opened by `StreamSend` or `StreamReset` (misuse for the
  others, `NotOpened`); past it, `NotOpened`. Before `place`, the
  misuse that does not depend on the ID's index: for a stream of ours,
  a server's bidirectional type (`ServerBidirectional`) or no
  `TlsDone` yet (`BeforeHandshake`), whatever the input; `ReceiveOnly`
  for a send or reset on the peer's unidirectional stream; `SendOnly`
  for `StopSending` on ours. `StreamPriority` is never misuse: for a
  stream without a sending part, or not opened, it is ignored (R18).
- **Our streams:** a sending part within the peer's
  `initial_max_stream_data_bidi_remote` or `_uni`; a bidirectional one
  also a receiving part with our `initial_max_stream_data_bidi_local`,
  which `defaultConnSettings` now advertises at 1 MiB (F14). No
  `StreamOpened`. The peer's MAX_STREAMS for each kind is `cOurLimit`,
  from its parameters at `TlsDone` and raised by MAX_STREAMS; a stream
  of ours at or past it is held (`heldBack`): created, its octets taken
  and answered, never inserted into the schedule, and every frame naming
  it (STREAM, RESET_STREAM, STOP_SENDING, STREAM_DATA_BLOCKED,
  MAX_STREAM_DATA) filtered out of what is sent until MAX_STREAMS
  admits it (F1). `PeerStreamLimit` at `TlsDone` for both kinds and on
  each MAX_STREAMS that raises one (R3).
- **Frames on our streams (R6 completed):** for one not yet created,
  all five are STREAM_STATE_ERROR; on our unidirectional streams,
  STREAM, RESET_STREAM and STREAM_DATA_BLOCKED; otherwise they are
  taken, held streams among them, with no STREAM_LIMIT_ERROR: STREAM and
  RESET_STREAM on our bidirectional stream go to its receiving part,
  MAX_STREAM_DATA and STOP_SENDING to the sending part.
- **The limits raised:** MAX_DATA raises `cSendLimit` and needs nothing
  more; MAX_STREAM_DATA raises the stream's limit and puts a stream its
  own limit had stopped back into the schedule at its own priority,
  unless held. The plan's third detection point for STREAM_DATA_BLOCKED,
  a raise that leaves the stream blocked, cannot happen: the limit never
  trails `sendNext`, so a raise always lets an octet go. A raise drops
  instead an owed STREAM_DATA_BLOCKED for the old limit (one owed and
  not yet sent: a held stream's). A raise on a reset or done part is
  not refused by name: it changes nothing that is sent.
- **BLOCKED frames (R16, F3, F5):** STREAM_DATA_BLOCKED owed
  (`cStreamBlockedDue`) at a take that reaches the stream's limit with
  octets left and at a send to a stream already at it, with the limit
  as its value; DATA_BLOCKED a predicate when the control frames are
  built (the credit spent, not yet reported at this limit, a scheduled
  stream its own limit would let send), so a packet of ACKs alone
  carries it; STREAMS_BLOCKED while a stream of a kind is held, at the
  peer's limit, once a limit. A reset drops the stream's owed
  STREAM_DATA_BLOCKED. All go as control frames before STREAM frames;
  one found by a take goes in the step's next packet. The periodic
  SHOULD is a duvet exception (`scripts/duvet-quic-exceptions`, with
  R16's reason).
- **`StreamReset` and the peer's STOP_SENDING (R10, R4):** one function,
  `resetPart`: the part reset, its held octets out of `cHeld` once, out
  of the schedule and the waiting set (its own send not answered), its
  owed STREAM_DATA_BLOCKED dropped, RESET_STREAM owed, then
  `answerWaiting` for the others. Ours is ignored after done or a reset;
  a send after it is `SentAfterEnd`. STOP_SENDING resets with the
  frame's code at once in Ready, Send or Data Sent, and gives
  `StreamStopSending`, which also ends a waiting send; a send or reset
  after it is ignored, since either can cross the output (a send after
  the fin is still `SentAfterEnd`). As a peer stream's first frame:
  `StreamOpened`, `StreamStopSending`, RESET_STREAM of final size 0.
  The other direction is untouched (F9).
- **Our `StopSending` (F4):** on a receiving part not already stopped,
  whatever its state: its MAX_STREAM_DATA no longer owed, its pieces out
  of the connection's count, `recvStop`'s credit back; STOP_SENDING owed
  unless every octet has arrived (a reset by the peer stops the part, so
  the input is ignored then). A second is ignored. An owed STOP_SENDING
  is owed no more once the peer's RESET_STREAM is taken or every octet
  has arrived (`streamReset`, `sizeKnown`; RFC 9000 Section 3.5's
  SHOULD and "unnecessary"), so it is not sent in a later step
  (Fable's review, finding 1).
- **`StreamPriority` (R18, 7c):** kept in the sending part; a stream in
  the schedule moves at once; every insertion (a send, a raise, an
  admission) uses it.
- **Closing and codes (F12, F13):** the four stream inputs and
  `Shutdown` are ignored once closing, before any misuse is looked for;
  a code above 2^62 - 1 in `StreamReset`, `StopSending` or `Shutdown` is
  `CodeTooLarge`.
- **What packets record (R13's control half):** `Carried` gains a kind
  for each control frame and HANDSHAKE_DONE (Space.hs gives step 4's
  rule for each). `CarriedStopSending` carries its code: the receiving
  part keeps only its stopped flag, so step 4 re-emits from the record.
  On ACK only `CarriedReset` acts (to "Reset Recvd"). A control frame
  sent is settled from its record (`settle`): no longer owed, or, for a
  BLOCKED frame, sent at this limit.
- **The shell** passes the stream outputs on to its caller. It had no
  case for them, and `PeerStreamLimit` at `TlsDone` now reaches it in
  every handshake.
- **For the tests:** `connHeld` (the connection's count and the sum
  over the parts), `connCredit` (received, limit, credited), and
  `connForget`, a stand-in for 3c's freeing.
- **For step 7 (F11),** to the list in 3b-i's as-built: after the
  driver's own `StreamReset` no `StreamWritable` comes, so its reset
  path wakes its blocked writer itself; `StreamStopSending` ends the
  wait, as the close does, and may come before any `StreamData` on a
  request stream; `PeerStreamLimit Unidirectional n` with n < 3 at
  `TlsDone` closes with H3_GENERAL_PROTOCOL_ERROR (R3); HTTP/3 holds a
  `StreamPriority` for a stream not yet open (R18), and gives its
  control and QPACK streams urgency 0; it opens streams only within
  `PeerStreamLimit`, since a held stream is the core's tolerance of a
  crossing, not a queue. From Fable's review (finding 5): (a)
  `StreamResetByPeer` can follow the driver's own `StopSending` (the
  credit is counted once); only a reset after everything was delivered
  is not told (R15), so the driver's stopped request stream must take
  it. (b) At a server, `PeerStreamLimit` for both kinds comes before
  `HandshakeConfirmed` and `HandshakeCompleted`: the driver's first
  sight of the connection is the limit. (c) `StreamData` can arrive on
  a held bidirectional stream of ours, since every frame is taken on
  our created streams: the HTTP/3 client must not take a response to
  mean its request was sent. (d) `StreamStopSending` can name a held
  stream, its RESET_STREAM waiting for admission.
- **For 3c:** "Reset Recvd" and "Data Recvd" are read when streams are
  freed; `connForget` goes then. Freeing a stream must prune every set
  that can name it (Fable's review, finding 3): `cSends`, `cStreams`,
  `cSchedule`, `cWaiting`, `cResetDue`, `cStopDue`,
  `cStreamBlockedDue`, `cStreamDataDue`, and its pieces out of
  `cStreamPieces`, in one `forgetStream` that the tests' `connForget`
  also calls. `cStopDue` is the one that would show a miss: the other
  owed kinds look their stream up when the frames are built and skip a
  freed one (a leak, not a frame), but STOP_SENDING's has no lookup, so
  a freed stream with one owed and held would be named after it is
  gone.
- **For step 4:** STOP_SENDING is re-emitted while it is not reset by
  the peer (`recvResetByPeer`) and not complete (`recvComplete`), the
  rule that also removes it from `cStopDue` (finding 4).
- **The padding's order (3b-i's note):** tested at a client
  (`ctlClientPadding`): an Initial ACK and stream data in one datagram,
  the 1-RTT packet ending in a STREAM frame without a Length. The frame
  fills the room the Initial packet leaves exactly, so no padding
  follows it, and none is needed; the test holds any padding to the
  front. A Length-less frame is only written when it fills the room, so
  the case 3b-i feared does not arise.
- **Tests** (all pass: 279 in the core suite, 39 in the shell's; the
  ngtcp2 differential suite passes): `StreamTests`, 5 (the raise, the
  blocked state, a reset, a model of appends, takes, raises and a reset
  at random, and the receiving part's complete and stopped); "streams:
  control" in `ConnectionTests`, 20, among them the error table for
  both roles (each of the five frames on each kind of stream, ours
  created, held and not created, the peer's open, new and past the
  limit) and a model of a conforming peer and application (sends that
  respect the answers, ACKs, our resets, the peer's STOP_SENDING, our
  `StopSending`, the peer's data and raises of the streams that exist,
  an admission), checked each step (no misuse or close, `cHeld` the
  sum of the parts, each answer within the room and to a waiting send,
  once, no octet past a limit, nothing after a RESET_STREAM sent in an
  earlier step or the same one, its final size what was sent, nothing
  on a held stream)
  and at the end (every stream stopped, all the credit back, R2), with
  its coverage required.
- **Mutants:** 73 new, all caught; the 11 that 3b-i's and earlier parts'
  mutants lost to the edits re-anchored and caught again (530 in all).
  Equivalent, and not listed: the BLOCKED values `sNext` for `sLimit`
  and `cSentData` for `cSendLimit` (equal whenever one is owed);
  `CarriedReset` taking the part to "Reset Recvd" (until 3c reads it);
  a reset leaving its stream in the schedule (it has nothing to send,
  so the cost is a look each packet); the raise's `not (sendWants s)`
  (an insert at the same priority keeps the place); our unidirectional
  stream given a receiving part (no input reaches it). Not listed
  because they hang the send loop rather than fail a test (the script
  waits 900 s): a BLOCKED, RESET_STREAM or STOP_SENDING frame never
  settled once sent, which is then owed in every packet (MAX_DATA's and
  MAX_STREAM_DATA's are listed and caught: a test fails first). A
  timeout on the "streams" test groups (tasty's `mkTimeout`, or one in
  the script's test invocation) would turn each into a failure in
  seconds and let them be listed (Fable's review, finding 7); left for
  when the test harness next changes.
- **After Fable's review:** 17 more mutants, all caught: the eight
  checks its finding 2 found unlisted (STREAMS_BLOCKED's value, the
  bidirectional `PeerStreamLimit`, `StopSending`'s `NotOpened`, our
  bidirectional stream's receiving part, STREAM and RESET_STREAM on
  our unidirectional stream, `place`'s receiving-only stream, a second
  STOP_SENDING, our stop's credit) and nine for finding 1's fix and
  `rArrived`; 4 earlier ones re-anchored and caught again (547 in all).
  The deletion on an ignored reset is not made: a reset is ignored only
  after one taken or after everything was delivered, and neither leaves
  a STOP_SENDING owed.
- **The plan's "a packet of ACKs alone carries DATA_BLOCKED" (item 12)**
  is overtaken by the predicate: the frame goes in the packet after the
  take that spends the credit, in the data's own step, so by the time an
  ACK arrives it has gone (`ctlBlocked` asserts "not again"). It goes
  alone in a step only when nothing could be sent in the data's step
  (finding 8).

### Plan: part 3c, lifetime (2026-12-12; revised after Fable's review)

What 3c adds: `StreamRelease`, streams freed, and MAX_STREAMS sent as
they are. What the step 3 plan also put here, the nuisance budget for
stream frames, is left out (decision 1 below), after a survey of
fourteen stacks (`~/src/quic-survey/notes/step3c-survey.md`, S1-S5).
Fable reviewed the first draft (`~/src/quic-survey/fable-step3c-plan-review.md`,
findings 1-13); each is taken below, marked F1-F13.

**Decided already, and built on:**
- **When a stream is freed** (missing decision 2, R9): a peer's
  bidirectional stream once `StreamRelease` has come and both parts are
  terminal; a peer's unidirectional stream once its receiving part is
  terminal, with R2's credit, and no `StreamRelease`.
- **MAX_STREAMS** (open question 2): for each freed peer stream, the
  limit of its kind rises by one; one frame a kind a packet, carrying
  the newest limit.
- **Frames for a freed stream** (R1): ignored, not charged, no final
  size kept. Built in 3b-ii as `place`'s `Gone`.

**The survey (S1-S5), in short:**
- No stack charges a frame on an open stream that changes nothing
  (duplicate data, repeated BLOCKED, MAX_* that do not raise, repeated
  STOP_SENDING or RESET_STREAM, empty frames); no advisory concerns
  floods of them. Only ngtcp2 has a transport budget (10,000, then 330
  a second; INTERNAL_ERROR), and it charges frames for closed streams
  and useless CRYPTO, nothing on a live stream.
- Rapid reset: credit waits for the application in quinn with h3,
  kazu, haproxy, lsquic and s2n; quiche, neqo, ngtcp2 and msquic free a
  reset stream on transport state alone (this corrects step3-survey's
  Q2 for quiche and neqo); quic-go's http3 releases when a handler
  starts. Only s2n rate-limits the refill. No HTTP/3 stack charges
  resets, and no HTTP/3 rapid-reset advisory was found.
- With our rule, an attacker gets at most 100 live handlers and about
  100 new bidirectional streams a round trip, and none while it
  withholds ACKs: a release needs our sending part ended, and both ways
  of ending it (a fin, a reset) reach a terminal state only at an ACK
  (F10). The peer's unidirectional streams churn without a release (a
  RESET_STREAM as the first frame frees the stream at once and owes a
  MAX_STREAMS): 8 a round trip, each a map insert and delete and one
  frame, bounded by the same round trip.
- R1's figure (about 870 frames after one lost ACK) is a worst case: a
  PTO sends one or two probe datagrams, and our ACK of a probe also
  covers the packets before it, so one lost ACK costs a packet or two of
  frames a PTO.

  = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.4
  # An endpoint
  # MAY send up to two full-sized datagrams containing ack-eliciting
  # packets to avoid an expensive consecutive PTO expiration due to a
  # single lost datagram or to transmit data from multiple packet number
  # spaces.

**What 3c builds:**

1. **`StreamRelease sid`** (already in the interface; its comment
   amended for R9: a peer's bidirectional stream only). The handler is
   done with the stream.
   - **Checks, in order (F3):** ignored once closing (`unlessClosing`,
     so the as-built's "four stream inputs" become five); a stream of
     ours or a peer's unidirectional stream, `NotReleasable`; then
     `place`: not yet opened (`Next`, `Beyond`), `NotOpened`; `Gone`
     (a freed peer bidirectional stream is always one released),
     `ReleasedTwice`; `Here`: released already, `ReleasedTwice`; its
     sending part not ended (no fin taken, not reset), `ReleasedOpen`;
     else released. `oursMisuse` does not apply: the stream is the
     peer's.
   - **Released (F2):** a new flag in the receiving part (`rReleased`,
     `recvRelease`), separate from `rStopped`, since a release after
     our `StopSending` is legal and must still be told from a second
     release. The receiving part is then stopped as our `StopSending`
     leaves it (R2): no more `StreamData`, `StreamConsumed` ignored,
     the credit for everything received and not consumed back at once,
     and each later octet's on arrival until the final size is known.
   - **No frame from the release (decision 3):** HTTP/3 sends
     `StopSending` with H3_NO_ERROR before it, whenever the body is
     unread (step 7, F4). A `StopSending` after the release is ignored
     (the part is stopped already), so the order matters; a test pins
     it. RFC 9000 Section 3.5's SHOULD is met by that `StopSending`,
     cited where it is sent.
   - **Our sending part after a release (F11):** a `StreamSend` is
     `SentAfterEnd` as before (the part has ended); a `StreamReset` in
     "Data Sent" is allowed and resets the part, as before a release:
     HTTP/3's abort path may run after its done path on a cancelled
     handler. It only hastens the free.
   - The stream is freed once both parts are terminal (item 2), at
     once if they already are.
2. **Terminal parts, and freeing:**
   - A sending part is terminal at "Data Recvd" (`sendDone`) or "Reset
     Recvd" (`sendResetRecvd`), both built in 3b.
   - A receiving part is terminal when its final size is known and
     every octet up to it is credited back to the connection
     (`recvFinal r == Just (recvCredited r)`): consumed after the fin
     ("Data Read"), reset by the peer ("Reset Read"), or released or
     stopped with the final size since learned. A reset the peer sends
     after everything was delivered (R15, not told) changes nothing:
     the part is terminal once the delivered data is consumed or the
     stream released (F7). A stopped part whose final size is unknown
     is not terminal: octets still to come must be counted against
     MAX_DATA (4.5's MUST), and once freed they would be ignored.
   - A peer's unidirectional stream: at the end of its data or its
     reset, R2's credit for what was not consumed at once (R9; not
     built in 3a), and so terminal.
   - Freed: a peer's bidirectional stream released with both parts
     terminal; a peer's unidirectional stream with its receiving part
     terminal; our bidirectional stream with both parts terminal; our
     unidirectional stream with its sending part terminal. Our streams
     need no release: the application ends their receiving part by
     consuming or by `StopSending`.
   - **When (F7):** checked for the stream concerned after each input
     and after each frame that can make a part terminal
     (`StreamConsumed`, `StreamRelease`, `StopSending`, `StreamReset`;
     STREAM, RESET_STREAM and STOP_SENDING frames; each stream an ACK
     reaches in `streamsAcked`), not once at the packet's end: a later
     frame in the same packet then finds the stream `Gone`, as it
     would in the next packet.
   - **`forgetStream sid`** (3b-ii's finding 3): out of `cSends`,
     `cStreams`, `cSchedule`, `cWaiting`, `cResetDue`, `cStopDue`,
     `cStreamBlockedDue` and `cStreamDataDue`; its `sendHeld` out of
     `cHeld` and its `recvPieces` out of `cStreamPieces`,
     unconditionally (both 0 at terminal, so a mutant or a later caller
     that frees early cannot leak them) (F12). The tests' `connForget`
     goes; `ctlGone` is rebuilt on streams really freed.
   - A packet's records naming a freed stream are ignored at its ACK,
     and by step 4 at its loss.
3. **MAX_STREAMS:**
   - `cPeerLimit` by kind, the limit we have *sent*: the
     `initial_max_streams_*` first. `cPeerFreed` by kind, the peer's
     streams freed (ours never counted). The newest limit is
     `min (initial + freed) 2^60`; a frame is owed while the newest
     limit is above the sent one (F1: the cap in the comparison too,
     or at the cap a frame would be owed in every packet).
   - STREAM_LIMIT_ERROR is checked against the limit sent, not the
     newest: 19.11's MUST is about what was permitted.
   - Sent as a control frame (after MAX_STREAM_DATA, before
     RESET_STREAM), recorded as `CarriedMaxStreams kind`, settled by
     `settle` (the sent limit becomes the value the frame carried).
   - No output: the peer's limit concerns only the core. Both roles.
4. **No nuisance budget in 3c** (decision 1). R7's charge for an empty
   STREAM frame without a fin is dropped (decision 5), and with it
   `gotNothing` and R7's comments about the charge (F8). The bucket is
   built with its first charge, which at a server is HTTP/3's (step 7:
   nghttp3's list in S1 is a model, unknown unidirectional types, a
   repeated GOAWAY or MAX_PUSH_ID, unknown frame types, and C10's reset
   before our response ended, for parity). Q9's CRYPTO charge reaches
   only a client (a retransmitted NewSessionTicket): a server discards
   its Handshake keys at confirmation and refuses 1-RTT CRYPTO once TLS
   is freed (F9).
5. **R1's reason reworded** to the RFC 9002 bound above; the decision
   is unchanged.

**Interface (decision 4):** no new inputs or outputs. `Misuse` gains
`NotReleasable StreamId` (ours, or a peer's unidirectional stream),
`ReleasedTwice StreamId` and `ReleasedOpen StreamId` (its sending part
not ended). `quic-interface.hs`'s `StreamRelease` comment amended.

**For step 7 (to the lists in 3b-i's and 3b-ii's as-built):**
- `StreamRelease` only when the handler has returned, never when it
  starts (quic-go's http3 does the latter, so a handler that carries on
  after a reset holds no slot); the response ended first, by a fin or
  `StreamReset`.
- Whenever the handler returns with the request body unread (its final
  size unknown, or known and not all consumed), HTTP/3 MUST send
  `StopSending` with H3_NO_ERROR (RFC 9114 Section 4.1) before
  `StreamRelease` (F4). A released part never raises MAX_STREAM_DATA
  again, so without it a client still uploading stalls at its stream
  window until the idle timeout; a `StopSending` after the release is
  ignored.
- Optional there: charge a client's RESET_STREAM or STOP_SENDING
  (H3_REQUEST_CANCELLED) before our response ended, once a stream, as
  HTTP/2's C10, closing with H3_EXCESSIVE_LOAD (RFC 9114 Section 10.5).
  No surveyed stack does it; it is for parity, not safety.

**For step 4 (F13):** MAX_STREAMS lost is re-emitted at the newest
limit (`cPeerLimit`'s rule); a lost RESET_STREAM delays the stream's
free to its retransmission's ACK; a lost fin likewise.

**Decided by the user (2026-12-12):** Fable's findings 1-13 taken, and
the five open questions as recommended:
1. **No budget for stream frames in 3c;** the bucket with its first
   charge (above).
2. **A release with the sending part not ended is misuse**
   (`ReleasedOpen`): the driver's bug is found at once, where waiting
   would leak the slot silently.
3. **No frame from the core at a release;** HTTP/3 sends `StopSending`
   first (step 7's MUST, F4).
4. **The misuse names** `NotReleasable`, `ReleasedTwice`,
   `ReleasedOpen`.
5. **R7's empty-frame charge dropped:** it costs as much as a
   duplicate, which is free, and msquic's empty opening frame, resent
   after a lost ACK, would be charged.

**Tests:**
- Unit: each way a part becomes terminal and each way a stream is
  freed, both roles; a stopped part with its final size unknown not
  freed, then freed when the fin or reset brings it; release with the
  final size unknown, then data: credited to the connection, no
  MAX_STREAM_DATA, no `StreamData` (F4); `StopSending` after a release
  sends nothing (F4); a release on an ended stream freeing at once;
  release before the fin's ACK, and after the peer's STOP_SENDING
  (F5); R15's suppressed reset, then release (F5); `StreamConsumed`
  after a release or a unidirectional stream's end ignored (F5);
  `StreamReset` after a release (F11); `StreamRelease`'s misuse cases
  in their order, closing included (F3).
- Freed streams (F5): frames of each kind on a stream really freed,
  both roles (`ctlGone` rebuilt); the ACK of a freed stream's ranges
  and RESET_STREAM ignored; a peer's unidirectional stream opened by a
  RESET_STREAM alone, freed at once, with MAX_STREAMS owed.
- MAX_STREAMS: one a kind a packet with the newest limit after several
  frees in a step; not sent before a free; a stream above the sent
  limit with a raise owed is STREAM_LIMIT_ERROR; at the 2^60 cap no
  frame owed (F1); the client role (F5).
- Rapid reset: a peer opening 100 streams and resetting them with no
  release: the 101st is STREAM_LIMIT_ERROR, no MAX_STREAMS; then each
  ended by our fin or reset and released: freed only at the ACK, and
  MAX_STREAMS then (F10); unidirectional churn bounded by 8 (F10).
- `forgetStream` leaves no set naming the stream (a property over the
  model's end state).
- The model (ctlModel's, extended): releases, frees, MAX_STREAMS, new
  peer streams; invariants each step: the sent MAX_STREAMS at most
  initial + freed, and equal once the owed frame has gone; credit
  returned equals the final sizes of the ended streams, credits given
  back at once included (F5); no stream freed that is not terminal; no
  terminal, released stream left unfreed; the peer's open streams never
  above the sent limit.
- **Mutants (F6):** each check, and by name: the two deferred from
  earlier parts (`sendAcked`'s fin flag, 3b-i; `CarriedReset` taking
  the part to "Reset Recvd", 3b-ii), now reachable; the limit check
  left on the initial parameter; `cPeerFreed` counting our streams;
  the kinds swapped in `setKind`; the cap dropped from the owed test;
  each set `forgetStream` clears; the credit back at a release and at a
  unidirectional stream's end; the released flag; `ReleasedOpen`'s
  condition; each terminal condition.
- Duvet citations for 3.2-3.3's terminal states, 4.4, 4.5, 4.6 and
  19.11.

**Not in 3c:** retransmission of any frame (step 4); the budget (above);
3d's cross-checks.

### As built: part 3c, lifetime (2026-12-12)

- **`Hyperdrive.QUIC.Stream`'s receiving part** gains the release
  (`recvRelease`: stopped as by `recvStop`, and marked released, a flag
  apart from `rStopped`, F2), `recvReleased`, and `recvEnded`, the
  terminal test (the final size known and every octet up to it
  credited back). R7's `gotNothing` goes with the charge it was kept
  for (decision 5; R7 and 3a's as-built amended).
- **`StreamRelease`** (now an input in `Connection.Types`; it was only
  in the interface document): ignored once closing; `NotReleasable` for
  a stream of ours or the peer's unidirectional stream; then by
  `place`: not yet opened, `NotOpened`; `Gone`, `ReleasedTwice`; `Here`:
  released already, `ReleasedTwice`; our sending part not ended (no
  fin taken, not reset), `ReleasedOpen`; else the receiving part
  released (R2's credit at once, later octets' on arrival, no
  `StreamData`, `StreamConsumed` ignored), and the stream freed if both
  parts are already terminal. No frame. A `StreamReset` after it is
  taken (F11); a `StopSending` after it is ignored.
- **Freeing (`freeIfEnded`):** each part the stream has is terminal (a
  sending part at "Data Recvd" or "Reset Recvd", a receiving part by
  `recvEnded`), and a peer's bidirectional stream released. Checked
  after `StreamConsumed`, `StreamRelease` and our `StopSending`, after
  each STREAM and RESET_STREAM frame (so a later frame in the same
  packet finds the stream gone), and for each stream an ACK reaches.
  Not after our `StreamReset` or the peer's STOP_SENDING, a deviation
  from the plan's list: a reset part is terminal only at its ACK, which
  the ACK path checks. A peer's unidirectional stream is ended at the
  delivery of its fin: what was not consumed is credited at once (R9).
  `forgetStream` deletes the stream from every table and set and
  subtracts what it held, unconditionally (F12); a peer's stream freed
  raises `cPeerFreed` for its kind.
- **MAX_STREAMS:** `cPeerLimit`, the limit sent (our parameters
  first); the newest is `min (initial + freed) 2^60`, owed while above
  the sent one (F1); one frame a kind a packet, after MAX_STREAM_DATA;
  `CarriedMaxStreams` carries the value it sent (a deviation: the plan
  named only the kind; `settle` sets the sent limit from it).
  STREAM_LIMIT_ERROR is checked against the limit sent. Both roles.
- **No nuisance budget** (decision 1); R1's reason reworded to RFC
  9002's probe bound; R7's empty-frame charge dropped.
- **Duvet:** citations for 3.2's terminal states, 3.4, 4.4, 4.6 (closing
  streams raise the limit; the MUST NOT wait), 19.11 (the limit
  includes closed streams; STREAM_LIMIT_ERROR); and an exception for
  4.5's "even after a stream is closed" SHOULD: followed while a stream
  is kept, not once it is freed (R1; 4.5's own licence; none of the
  surveyed stacks keeps the final size after freeing).
- **For the tests:** `connMentions sid` (the tables and sets naming a
  stream) replaces `connForget`, and `ctlGone` became `lifeGone` on
  streams really freed.
- **For step 7 (to the lists in 3b-i's and 3b-ii's as-built):**
  - `StreamRelease` only when the handler has returned; the response
    ended first; `StopSending` with H3_NO_ERROR before it whenever the
    body is unread (F4: a released part never raises MAX_STREAM_DATA,
    so an uploading client would stall). RFC 9000 Section 3.5's SHOULD
    is met by that `StopSending`: the core relies on step 7 for it.
  - A released stream can still produce `StreamStopSending` (the
    peer's STOP_SENDING before our fin is acknowledged),
    `StreamResetByPeer` (the peer's reset while the body was still
    arriving) and `StreamAcknowledged`, until it is freed; the driver's
    branch for a stream it has finished with takes them deliberately
    (Fable's build review, finding 3).
- **Tests** (all pass: 288 in the core suite, 39 in the shell's): a
  new group, "streams: lifetime", of 10: freeing in every order
  (release before or after the ACK, unconsumed, after the peer's
  STOP_SENDING, R15's suppressed reset, `StreamConsumed` after a
  release); a stopped or released part kept until its final size is
  known, then freed with all its credit; a release with the body
  unread (connection credit, no MAX_STREAM_DATA, no data, a later
  `StopSending` silent); the peer's unidirectional streams (at the
  fin, by an empty fin, by a RESET_STREAM alone, data missing, a
  STOP_SENDING owed and never sent once freed); ours in both roles;
  the misuse in its order; a reset after a release; frames and inputs
  for freed streams in both roles, the frames after a freeing ACK in
  the same packet included; MAX_STREAMS (several frees in one frame,
  both kinds in one packet, the limit as sent, the cap with every frame
  decodable, the client role); rapid reset, both kinds. The model
  (`ctlModel`) gains releases, the client ending stream 8 (a fin or a
  reset) and opening new streams up to the limit sent, with: a freed
  stream named by nothing; the client's streams freed only once
  released with their end sent; no released stream left unfreed once
  its end is acknowledged and the client's has arrived; MAX_STREAMS
  bidirectional only and equal to the initial limit plus the streams
  freed; and at the end every stream stopped, all credit back.
  Releases diluted the large sends until DATA_BLOCKED's coverage sat
  at its threshold and `checkCoverage` ran 25,600 cases (the suite took
  87 s); the large send's weight was raised, and the suite takes about
  5 s again.
- **Mutants:** 42 new, all caught; 5 earlier ones re-anchored and
  caught again (589 in all), among them the two deferred from 3b-i
  (`sendAcked`'s fin flag) and 3b-ii (`CarriedReset` to "Reset
  Recvd"), now reachable. `forgetStream`'s deletions are listed for the
  two tables and `cStopDue`; the other seven (`cSchedule`, `cWaiting`,
  `cResetDue`, `cStreamBlockedDue`, `cStreamDataDue`, and the `cHeld`
  and `cStreamPieces` subtractions) are equivalent: every path leaves
  them empty or zero for a terminal stream, and are kept against a
  future caller. Not listed because they hang the send loop: MAX_STREAMS
  never settled, or owed at the limit sent (`>=`). `streamRelease`'s
  update is spelt apart from `stopSending`'s like lines (`now`,
  `misuse $`) to keep the anchors unique.

## Fable's audit of part 3c (2026-12-13)

Fable audited the committed 3c (`46c00f5`) for space leaks, security
holes and failures to follow the RFCs
(`~/src/quic-survey/fable-step3c-audit.md`). It found no error against
RFC 9000, R1-R20 or the plan: no way to reopen a freed stream ID, to
raise the limit before a stream is freed, to credit the window twice,
to crash the core, or to provoke a misuse close. It traced every
terminal path, every `Conn` field against `forgetStream`, and the
credit on every receiving path, and ran six repl experiments on paths
the tests don't take. It made five findings:

1. **Medium: unidirectional churn without ACKs grew the sent packets
   without end.** Each round of 8 RESET_STREAMs frees 8 streams and
   draws a MAX_STREAMS, so our packet is ack-eliciting and was kept
   until acknowledged; a peer that never acknowledges grew `spSent` by
   one record a round (51, 101, 201 after 50, 100, 200 rounds). The
   plan's "a map insert and delete and one frame" left this out, and
   R13's 10,000 control frames don't bound it: MAX_STREAMS is owed
   afresh each round.
   - **The fix:** Q9's limit of 1000 now covers every packet whose
     acknowledgement nothing acts on yet, not only ACK-only ones: all
     but those carrying stream data or a RESET_STREAM
     (`actedOnAtAck`), since `streamsAcked` acts on nothing else and
     nothing is resent before step 4. Renamed `maxForgettable` and
     `spForgettable`. A packet with stream data or a reset is still
     kept until acknowledged: forgetting it would lose a stream's end
     and keep the stream forever.
   - **For step 4:** a packet of control frames is kept until it is
     acknowledged or declared lost, and the congestion window bounds
     those (Q9's table); this interim limit goes when loss detection
     comes. (Step 4's plan: from 4a-i only packets not in flight are
     forgettable; in-flight ones are bounded by the window and, in 4c,
     a count backstop.)
   - **The queue is a `Set`, not a `Seq`:** with PING-only packets now
     queued, L-9's no-thunk test found the `Seq`'s lazy middle holding
     a thunk (ACK-only packets had always done so, untested). The
     numbers only grow, so the oldest is the minimum.
   - **Tests:** the Space test now mixes stream data, resets,
     MAX_STREAMS and PINGs; `lifeRapidReset` adds 1100 rounds of churn
     without ACKs, the connection open and exactly 1000 packets kept.
     All 288 core tests pass.
   - **Mutants:** Q9's four re-anchored, three new (`actedOnAtAck`'s
     two cases, and queueing by ack-eliciting instead), and the
     `setKind` swap re-anchored: 8 of 8 caught, 592 in all. Removing
     the `seq` in `setKind` is not listed: no test sees a thunk there.
2. **Low: a chain of additions in `cPeerFreed`.** The strict pair
   fields force the pair, not its halves, so each free left a `+ 1`
   unevaluated until the next packet was built (at most the limit's
   worth). `setKind` now forces the new half, which covers the earlier
   pair counters too.
3. **Low, for step 7 (deliberate under R2 and R9):** crediting a peer's
   unidirectional stream at its fin takes MAX_DATA's back-pressure off
   data delivered but not consumed on such streams (at most 8 times the
   unidirectional window a round trip). HTTP/3 must treat that data as
   its own buffer: consume it promptly, or `StopSending` an unwanted
   stream type before its end. `StreamConsumed` after the end does
   nothing. At a server the only client unidirectional streams that end
   are erroneous ones (RFC 9114 6.2), answered with a connection error,
   so the exposure is small.
4. **Low, for step 4:** a stream freed with its STOP_SENDING owed (the
   fin arriving past a gap after our stop) drops the frame, which is
   harmless. Step 4's re-emission rule must read "no receiving part"
   as "not owed", or a lost STOP_SENDING for a freed stream would be
   resent; the `Carried` comment now says so.
5. **Nit:** `recvEnded`'s "Reset Read" citation names the
   application's receipt of the signal; the code ends the part at the
   frame, and the application is told in the same step. The comment
   says so; Section 3's states don't constrain implementations.

## Plan: part 3d, the cross-checks (2026-12-13; revised after Fable's review)

What 3d adds: steps 3a-3c checked against something other than our own
model, three ways, with no change to the core expected (a disagreement
found is a finding, fixed in its own commit, or named):
- **two shells** over the test link, a test application above each, with
  real packet protection and the shell's reused receive buffer;
- **ngtcp2's server** reading the same 1-RTT packets with stream frames
  as ours (the part 6 differential, extended);
- **aioquic** over loopback UDP, both roles: echo with uploads past the
  window, a reset and a STOP_SENDING each way, more streams than the
  limit.

What the step 3 plan said (3d paragraph and "Parts and tests,
revised"): the link reorders and duplicates but loses nothing, since
nothing is resent before step 4; aioquic's windows set so uploads
exercise MAX_STREAM_DATA both ways; `conn.c` gains the stream callbacks,
extends credit after each delivery and streams at close; verdicts
compared, not timing; ngtcp2's known differences named. Nothing else in
the 3a-3c as-builts or reviews was deferred to 3d.

Fable's review (`~/src/quic-survey/fable-step3d-plan-review.md`, 3 high,
7 medium, 11 low) found the infrastructure described rightly and the
split proportionate, but 3d-ii's comparison open to false differences
(H1-H3, M6, M7) and two checks able to pass vacuously (M1, M2). All are
taken below; the open questions are as Fable amended them.

**What the infrastructure has, and what blocks each part:**
- **The shell passes streams through already:** `input` takes any
  `Input`, and every stream output reaches the caller
  (`Shell.hs:272-279`). `StreamData` is "a copy (Q3)"
  (`Types.hs:286`, `Stream.hs:134`), and the shell reuses one receive
  buffer per connection, so a delivery that aliased the datagram would
  be overwritten by the next one: the two-shell echo is the first test
  that can see that.
- **The link has no application** (`Harness.hs`): `flush` delivers
  until quiet with no hook between deliveries, and stops at 300
  deliveries (`Harness.hs:457`); a 256 KiB echo is about 450 datagrams.
  `Setup` has no field for the windows (`Harness.hs:116-129`).
- **ngtcp2's server allows no streams:** `hdqc_new` leaves
  `ngtcp2_transport_params_default`'s zeros for every `initial_max_*`
  (ngtcp2 1.23.0 `lib/ngtcp2_transport_params.c:35-60`). It must take
  ours. The client's parameters stay zero: the servers only receive,
  answer and end their side.
- **ngtcp2's application is absent:** no `recv_stream_data`,
  `stream_close` or `stream_reset` callbacks (`conn.c:175-187`). Its
  MAX_STREAMS is the application's (`ngtcp2_conn_extend_max_streams_*`,
  `ngtcp2.h:5473`; the header's "automatic increase" for streams never
  opened has no code in 1.23.0, so +1 per `stream_close` is not
  doubled: the first run confirms), its credit too
  (`ngtcp2_conn_extend_max_stream_offset`, `_max_offset`,
  `ngtcp2.h:5447-5458`).
- **aioquic's peer has no streams:** `scripts/aioquic-peer` handshakes,
  closes, idles and updates keys. The driver (`interop/Driver.hs`)
  records outputs but has no application hook (`entryPoint`, 425-472),
  and sets no socket options (287-288). Runs end at 12 (and 7b), so
  streams start at run 13.
- **Loss over loopback, with nothing resent (a real risk):** aioquic
  doubles a limit once more than half is used, on receipt, not on its
  application's reads (`aioquic/quic/connection.py` 3296-3297, 3585-3589,
  2142, 2277; aioquic 1.3.0). Its MAX_DATA raises come 64, 128, 256 KiB
  apart, and our echo sends all the credit lets go in one step, so a
  burst of ours can reach 128-256 KiB, past the 208 KiB default receive
  buffer (M4). A lost packet of ours, stream data or credit alike, is
  never resent and stalls the run.

**3d-i: two shells.** `hyperdrive-quic-shell/test/StreamShellTests.hs`,
`App.hs` (both new) and `Harness.hs`.
- **`Harness`:** `flushWith app bound`, `flush = flushWith noApp 300`;
  the application sees each side's new outputs after every entry point
  and returns inputs, fed at once (each recorded as an entry point, so
  the link's invariants cover them). `Setup` gains the transport
  parameters of each side (windows and stream limits).
- **`App`** (open question 2): a pure application, `App -> Event ->
  (App, [Input])` where an event is a batch of outputs, a tick, or a
  command from the test (open a stream, send, consume, reset, stop).
  Per stream it keeps what arrived, what it sent, and the room
  `StreamWritable` gave it; it never sends past the room (R12). A peer's
  bidirectional stream is answered as an **echo** (what arrives, sent
  back as room allows; the fin echoed; then `StreamRelease`), a **sink**
  (consumes, sends an empty fin, releases), or a **slow sink** (consumes
  only on command). The harness in 3d-i and the driver in 3d-iii feed it
  the same way.
- **A wire invariant** (`streamLimitProblems :: Params -> Params ->
  [Rec] -> [String]`, pure, called from `linkProblems`, so every shell
  test checks it from now on): no STREAM frame read back reaches past the
  receiver's limit for that stream, nor the connection's, as last sent
  before it, and no RESET_STREAM's final size either (RFC 9000 4.5). The
  receiver's limit for a stream: `bidi_remote` on a stream the sender
  opened, `bidi_local` on one the receiver opened, `uni` on a
  unidirectional one, raised by each MAX_STREAM_DATA read back from the
  receiver's packets; the connection's `initial_max_data`, raised by
  MAX_DATA (M2).
  - **Its own unit test** on made-up records: one octet past the limit
    flagged, at it not; past the initial limit but within a raise read
    back earlier, not; a unidirectional stream at 4 KiB + 1 flagged; a
    RESET_STREAM past the window flagged; each of the three stream
    limits mapped (a swapped mapping fails).
- **Tests** (each ends with `linkOk`, so the invariant holds):
  1. the client echoes 40 streams of random sizes (0 to 200 KiB) and
     random chunking: every octet back once and in order, every stream
     freed at both ends (`connMentions` empty), the connection's credit
     all back;
  2. the same with both roles opening: the server echoing the client's
     streams and the client echoing the server's;
  3. **asymmetric windows** (`bidi_local`, `bidi_remote`, `uni` all
     different on each side, and below Q9's 1 MiB room) with a slow
     sink: on the wire, no frame past the limit, STREAM_DATA_BLOCKED
     once per limit, and each MAX_STREAM_DATA's value consumed plus the
     window, sent at half (D6). Not `StreamWritable`'s silence: the room
     is ours, not the peer's (R12, F15; L8);
  4. 250 streams opened in turn against 100: `PeerStreamLimit`, then
     MAX_STREAMS as streams are freed, all 250 complete;
  5. reorder and duplicate: what is queued delivered reversed, and with
     every third datagram twice (`flushDuplicating`); the echoes exact;
  6. a reset each way mid-transfer and a STOP_SENDING each way: the
     codes arrive (`StreamResetByPeer`, `StreamStopSending`), the
     STOP_SENDING answered with a reset (R4), the streams freed;
  7. the peer's unidirectional streams: 8 at once, each with data and a
     fin, a ninth after MAX_STREAMS.
  Loss is excluded: nothing is dropped unless a test drops it, and none
  does (step 4's lossy simulator).
- **Mutants** (`hyperdrive-quic-shell/mutants`): the shell's
  pass-throughs for `StreamData`, `StreamWritable`,
  `StreamAcknowledged`, `StreamOpened`, `PeerStreamLimit`,
  `StreamResetByPeer` and `StreamStopSending` dropped (L7;
  `ProtocolMisuse` has no test that provokes it); the invariant's
  comparison weakened by one and its two bidirectional limits swapped;
  and a **core** mutant that sends past the peer's limit (`sendTake`
  ignoring the stream's limit), listed with `file:
  ../hyperdrive-quic/src/...`: `scripts/mutation-test` resolves the file
  under the copy (line 224), but its text says only the package the
  mutant is in is built, so the first run confirms the shell suite runs
  against it, or the script learns to (M2).

**3d-ii: against ngtcp2.** `test-ngtcp2/conn.c`, `StreamDiff.hs` beside
`ConnDiff.hs` (sharing its runner), its `Known` entries, `Main.hs`.
- **`conn.c`:** `hdqc_new` takes our stream parameters; callbacks
  `recv_stream_data` (credit at once by the length, with
  `ngtcp2_conn_extend_max_stream_offset` and `_max_offset`, as our
  `StreamConsumed` of each `StreamData`), `stream_close`
  (`ngtcp2_conn_extend_max_streams_bidi`/`_uni` by one for a peer's
  stream, as our freeing), `stream_reset` and `stream_stop_sending`
  (noted). Getters for the limits each server has sent: MAX_STREAMS
  (`conn->remote.bidi.max_streams`, `.uni`), and the stream and
  connection windows (`strm->rx.max_offset`, `conn->rx.max_offset`),
  read through the internal headers as `conn.c` already does.
- **The application's policy, the same on both (open question 3):**
  when a peer's bidirectional stream's receiving side ends (fin
  delivered, or reset), the server ends its sending side, by a **fin**
  (the default: `ngtcp2_conn_writev_stream` with
  `NGTCP2_WRITE_STREAM_FLAG_FIN` and no data in `hdqc_write`'s loop;
  ours `StreamSend sid "" True`) or by a **reset** with code 0 (a
  scenario flag: `ngtcp2_conn_shutdown_stream_write`; ours `StreamReset
  sid 0`); ours then `StreamRelease`. The fin path compares "Data
  Recvd", MAX_STREAMS after a fin's ACK, and ngtcp2's "no RESET_STREAM
  if the fin was acknowledged" answer to STOP_SENDING (7933-7941, as R4
  and R10) (M3). The application's inputs are fed in the step after the
  delivery that prompts them, and each such step's packets join
  `oursSent`, or our fin or RESET_STREAM is never acknowledged
  (`ConnDiff.hs:132, 160` collect only packet and timeout steps; M7,
  L11).
- **Windows known on both sides (H1):** both servers judge flow control
  against the limit they have sent, and raise it at different points
  (ngtcp2 once the unsent credit passes a quarter of the window,
  `ngtcp2_conn.c:3198-3204`, 3210-3214; ours at half). The runner reads
  both sent limits after every step (ours from the MAX_STREAM_DATA and
  MAX_DATA frames we sent, ngtcp2's from the getters) and the generator
  aims offsets and final sizes relative to both: inside both, at the
  lower, between, past both. Two scenario classes: **no consumption**
  (the runner's callback and our application credit nothing, so both
  windows are the initial parameters), then **consumption**, with
  "between the two" a named known difference.
- **The peer's events:** STREAM (to the next peer stream of a kind, to
  **one two past the next**, which opens the lower ones (R14), an open
  one, a freed one, one past the limit sent, one of the server's not
  opened, the server's unidirectional; offsets as above; with and
  without a fin; a fin that changes the final size), RESET_STREAM (final
  size equal, smaller, larger than what arrived, past the window),
  STOP_SENDING, MAX_STREAM_DATA, MAX_DATA and MAX_STREAMS (**raising and
  not raising**: 4.1, 19.11), DATA_BLOCKED, STREAM_DATA_BLOCKED,
  STREAMS_BLOCKED (below and above the limit sent), each in its own
  packet or several in one (at most 8 frames a packet, L2); a packet
  with an ACK of all each server sent; time passing. A frame our decoder
  refuses (a STREAM past 2^62 - 1, a MAX_STREAMS past 2^60) goes in a
  packet of its own (H2; first built among other frames, and alone after
  Fable's audit of part 3d, M3). The existing `Send`/`Wait` events carry over;
  no key updates.
- **Compared, per packet:** taken, dropped, or the close's code (as
  part 6); after each step, the MAX_STREAMS limit each has sent. Not
  compared: when MAX_DATA or MAX_STREAM_DATA go, frame order, timing.
- **Known differences, each confirmed by a run and narrowed to what it
  names (as part 6's `knownConn`):**
  1. RESET_STREAM for the server's own unidirectional stream: ngtcp2
     PROTOCOL_VIOLATION (`ngtcp2_conn.c:7723-7725`); we
     STREAM_STATE_ERROR, as RFC 9000 Section 19.4 requires (quoted from
     `.duvet/specifications` at build).
  2. A frame our decoder refuses (H2): we decode the whole packet first
     (`Connection.hs:1189`) and close FRAME_ENCODING_ERROR; ngtcp2 acts
     frame by frame and checks 2^62 - 1 after the stream's state and
     limit (7407-7431), so its verdict is STREAM_STATE_ERROR on the
     server's unidirectional stream, STREAM_LIMIT_ERROR past the limit,
     else FLOW_CONTROL_ERROR. 19.8 allows FRAME_ENCODING_ERROR or
     FLOW_CONTROL_ERROR.
  3. STREAMS_BLOCKED above the limit we sent: ngtcp2
     FRAME_ENCODING_ERROR (8368-8392); we ignore it (R5).
  4. STREAM_DATA_BLOCKED's offset: ngtcp2 opens the stream and charges
     the offset to flow control (8475-8508: FLOW_CONTROL_ERROR past a
     window, FINAL_SIZE_ERROR past a final size); we ignore the offset
     (R5). An in-window one is taken by both but raises ngtcp2's count,
     so a later frame can differ with nothing differing before it (M6):
     the matcher looks back for an earlier STREAM_DATA_BLOCKED whose
     offset passed what had arrived on its stream.
  5. A STREAM frame past both a final size and the window (H3): we
     FINAL_SIZE_ERROR (`Stream.hs:160-162`, before the window, and the
     connection's limit after), ngtcp2 FLOW_CONTROL_ERROR (7478-7491
     before 7497-7540); likewise a fin below the highest offset ending
     past the window. RESET_STREAM's order agrees.
  6. A frame between the two sent windows (H1, consumption class only):
     the server with the lower sent limit closes FLOW_CONTROL_ERROR, the
     other takes it.
  Cannot occur in these scenarios, and listed so: ngtcp2's glitch
  budget (10,000 tokens, `ngtcp2_settings.h:36-40`; at most 40 events of
  at most 8 frames), its 4,000-gap fragmentation limit
  (`ngtcp2_strm.c:119-121`), its per-stream send queue
  (`ngtcp2_strm.c:202`) and 256-octet minimum fragment
  (`ngtcp2_pkt.h:141`): ngtcp2 sends no stream data here.
- **Proof it exercises something (M5):** expected-verdict scenarios as
  `plainUpdate`: one that must end known with difference 1; one where
  both close STREAM_LIMIT_ERROR; one where a stream is freed and both
  limits read 101 (and the fin path's twin); and `cover` /
  `checkCoverage` over outcome classes of the 2,000 (taken, each close
  code, a stream freed, MAX_STREAMS raised, a RESET_STREAM acknowledged,
  a fin acknowledged). The survey prints the tally.
- **Size:** 2,000 scenarios in the suite; a survey of 5,000 once while
  building, to find the known differences (open question 4).
- **Also:** `SendScenario` gains a stream event (the application sends
  on a stream the client opened; the client's MAX_STREAM_DATA), so the
  existing "ngtcp2 reads every header and frame as we meant" test
  covers the STREAM, RESET_STREAM, MAX_* and *_BLOCKED frames we build.
  It feeds `SendTests` too; its invariants must still hold.
- **Not compared, and named so:** our sending judged by ngtcp2's
  receiver (frame sizing, the Length-less last frame, our BLOCKED
  values): only the codec check above and aioquic's run 14 see it; a
  client-role differential is step 4 material at the earliest.
- **Mutants:** none in `conn.c` or the runner (test code); the
  expected-verdict scenarios and coverage stand in. A fault found in the
  core gets its own fix and mutants.

**3d-iii: against aioquic.** `scripts/aioquic-peer`, `interop/Driver.hs`
(an application hook in `entryPoint`, and a config helper taking the
windows), `interop/Main.hs`.
- **`aioquic-peer`:** `server --echo`: each stream's data sent back,
  its fin echoed, a reset answered with a reset, a STOP_SENDING
  recorded; `client --streams N --size S [--reset K] [--stop K]`: N
  bidirectional streams of S octets, each read back and compared;
  `--max-stream-data B --max-data B`. Its socket's `SO_RCVBUF` set to
  `/proc/sys/net/core/rmem_max` (as planned here; built as 3d-iii's M3:
  4 MiB asked, what was granted read back) after `connect`/`serve`, through
  `transport.get_extra_info("socket")` (`asyncio/client.py:75-87`). The
  report gains `streams-ok`, `streams-bad`, `resets-seen`, `stops-seen`,
  and the MAX_STREAM_DATA, MAX_DATA and MAX_STREAMS frames it received
  (from its qlog).
- **The driver:** `App` from 3d-i, fed each entry point's outputs and a
  tick; our socket's `SO_RCVBUF` raised the same way (M4).
- **Every ack-eliciting packet of ours acknowledged (M1),** computed from
  the driver's own records: the 1-RTT packet numbers of every
  ack-eliciting packet sent against the ACK ranges of every packet
  received, checked when the application reports its streams done and
  before `finish`, as the run's first conjunct. A failure reads "packet
  N (MAX_STREAM_DATA for stream 4) never acknowledged", not the 10 s
  limit. Credit packets count: a lost MAX_DATA stalls a run as surely
  as lost data.
- **Runs:**
  - 13: aioquic's client, 4 streams of 128 KiB, to our echo; our
    windows 16 KiB (stream) and 64 KiB (connection), aioquic's the same:
    each side's uploads need the other's MAX_STREAM_DATA and MAX_DATA;
  - 14: our client, the same, to aioquic's echo server;
  - 15: aioquic resets a stream mid-upload and sends STOP_SENDING on
    another: our `StreamResetByPeer` and `StreamStopSending` with its
    codes, our reset in answer (R4);
  - 16: ours do the same to aioquic: its `StreamReset` and
    `StopSendingReceived` events with our codes; its answer to our
    STOP_SENDING is a RESET_STREAM with code 0, not ours
    (`connection.py:2207-2210`), so we expect `StreamResetByPeer sid 0`,
    or nothing if its fin had been delivered (R15) (L5);
  - 17: 150 streams of 1 KiB from aioquic's client against our 100: it
    queues the rest and sends STREAMS_BLOCKED (`connection.py:1422-1426`,
    1853-1855); all complete, our MAX_STREAMS seen in its qlog. Our echo
    releases promptly: aioquic forgets a stream only once both its
    parts are done (3119-3123) (L6).
- **Mutants** (`mutants-interop`): the echo's fin not echoed; our
  MAX_STREAM_DATA withheld, a core line, listed with `file:
  ../hyperdrive-quic/src/...` as in 3d-i, confirmed by one run; each
  must fail a run.

**Not in 3d:** loss and its recovery (step 4: the lossy simulator);
HTTP/3 (step 7); timings; the nuisance budget (dropped in 3c).

**Open questions, as Fable amended them:**
1. **Split:** three commits, in the order 3d-i, 3d-ii, 3d-iii, each with
   its own review; H1-H3 and M6 are planned into 3d-ii above.
2. **The application:** one pure `App` module with a tick and command
   input, shared by the harness and the driver.
3. **How ngtcp2's application ends its side:** both a fin and a reset,
   by a scenario flag, the fin the default.
4. **Scenarios:** 2,000 in the suite, a survey of 5,000 while building,
   with the coverage classes of M5.
5. **aioquic's windows:** 16 KiB a stream, 64 KiB the connection, on
   both sides, 128 KiB a stream; the receive buffers raised on both
   sockets.
6. **The wire invariant in every shell test:** yes, with its own unit
   test and the asymmetric-window test, so it can fail.

### As built: part 3d-i, two shells (2026-12-13)

- **`App`** (`hyperdrive-quic-shell/test/App.hs`): pure, `step :: Event
  -> App -> (App, [Input])`, events the outputs of an entry, a tick or
  the test's command (`Put`, `Consume`, `Reset`, `Stop`; `Put`, not
  `Write`, which the core's types already name). Echo, sink and slow
  sink as planned; releases come from one place (`pump`, after every
  event), which marks them, so none is sent twice.
- **`Harness`:** `Setup`'s `suParams` (each side's transport parameters,
  the idle timeout still `suIdle`'s); `Flush` (`fApp`, `fBound`,
  `fOrder`, `fDup`) and `flushWith`, which takes what is in flight as a
  batch, delivers it in the order asked and feeds each entry's outputs to
  the side's application; `flush` and `flushDuplicating` are now
  `flushWith` with no application, in the same order as before (the 39
  earlier tests pass unchanged). `deliverNext` delivers one datagram,
  for transfers stopped part way. `otherEnd` exported (`other` would
  shadow names in the existing tests).
- **The wire check** (`streamLimitProblems`, pure, in `linkProblems`):
  each side's own parameters read from its peer's
  `connPeerParameters`, so no `Link` field. It cites 4.1's "Senders
  MUST NOT send data in excess of either limit" and 4.5's final-size
  MUST. Its unit test (`wireCheck`) covers each mapping with windows
  that differ (a swap is caught), raises before and after, another
  stream's raise and the sender's own, the connection's sum, and a
  reset's final size.
- **Deviations from the plan:**
  - *Test 2* cannot have the client echo streams the server opens: a
    server opens no bidirectional stream (RFC 9114 Section 6.1,
    `ServerBidirectional`). It is the client's streams echoed and each
    side's unidirectional streams read by the other.
  - *Test 5* reverses what is in flight 64 datagrams at a time (eight
    as first built; Fable's review, M5), not whole bursts. Reversing a burst of 470 made 337 packets
    undecryptable at the server: a packet hundreds behind the largest
    received cannot be recovered from a one-octet packet number, which
    Section 17.1's MUST allows a sender that close to its largest
    acknowledged, and before step 4 nothing lost is resent. Not a fault
    of the core: the encoding follows 17.1 (and Appendix A.2).
  - *Test 6* first opens the four streams at both ends (1 KiB each,
    echoed), since a server's `StreamReset` on a stream it has not yet
    seen is `NotOpened`; and uses 32 KiB windows, since with 1 MiB the
    client's whole 200 KiB left in its first burst and nothing was
    part way.
- **What the tests found:** no fault in the core or the shell. The
  echoes check reassembly, order, the fin and the shell's pass-through
  end to end under real protection. They do not check `StreamData`'s
  copies, as first written here: the shell copies the plaintext out of
  its receive buffer before the core sees it (`B.packCStringLen`), so no
  alias of that buffer can reach the application; the core's own copy
  (`Stream.hs`'s `B.copy`, against pinning a packet under a held piece)
  is the core suite's mutant (Fable's review, M2).
- **Cost:** the echo test (three cases of 40 streams, up to 200 KiB
  each) takes about 25 s; the shell suite went from under a second to
  about 27 s.
- **Tests:** 8 new, all 47 of the shell suite pass.
- **Mutants:** 12 new in `hyperdrive-quic-shell/mutants`: the seven
  pass-throughs, four in the wire check (the comparison by one, the
  bidirectional mapping swapped, the connection's check off, a raise
  credited to the wrong side), and one in the core (`sendAvailable`
  ignoring the stream's limit), listed with `file:
  ../hyperdrive-quic/src/...`: the script mutates the copy's core,
  rebuilds it as a dependency and runs the shell suite, as Fable
  expected (M2); its description now says so. `StreamOpened`'s and
  `StreamAcknowledged`'s pass-throughs survived the first run, since no
  test looked at either; the echo test now checks each stream opened at
  the server once, in order, and every octet the client sent
  acknowledged to it. All 12 caught. `ProtocolMisuse`'s pass-through is
  not listed: no shell test provokes a misuse (L7).

### Fable's review of part 3d-i as built (2026-12-14)

Review: `~/src/quic-survey/fable-step3d-i-impl-review.md`. No fault in
the core or the shell, no High findings. No thunk reachable from either
connection or application after 400 KiB of echoes; every stream out of
every table. The deviations hold, and the packet-number explanation
was measured: reversal up to 120 datagrams loses nothing, 128 loses one
packet each way, 200 loses 73. Taken:

- **M1, the connection window:** the asymmetric test's server now has
  `max_data` 32 KiB under its stream windows (16 + 16 + 8), so the
  connection binds first. It asserts the 32 KiB held before the server
  consumes, DATA_BLOCKED sent and never repeated at a limit, and
  MAX_DATA raised at least half the window apart. The core mutant
  `cMaxDataDue = False` is listed and caught.
- **M2:** the as-built's claim about `StreamData`'s copies is
  corrected above.
- **M3, the wire check:** it now also checks
  - stream counts: a STREAM, RESET_STREAM or STREAM_DATA_BLOCKED on a
    stream of the sender's within the receiver's initial_max_streams,
    raised by MAX_STREAMS (4.6);
  - no STREAM or STREAM_DATA_BLOCKED after the sender's RESET_STREAM
    (3.3);
  - a RESET_STREAM's final size equal to where the sender's STREAM
    frames reached (4.5), which keeps it within the limits too. The
    earlier separate limit check on it became redundant and was
    removed; its mutant was an equivalent one.
  - DATA_BLOCKED's, STREAM_DATA_BLOCKED's and STREAMS_BLOCKED's values
    each a limit the receiver sent (19.12, 19.13).

  The core mutant `heldBack _ _ = False` is listed and caught.
- **M4, the check inside `linkOk`:** the asymmetric test appends a
  made-up record (a STREAM frame at 1 GiB) after the run and asserts
  `linkProblems` flags it, so dropping the wire check from
  `linkProblems` is a mutant that is caught. Each window is shown filled
  exactly as described in the next section (as first built, the
  one-lower check passed through the BLOCKED-value check alone in (b)).
- **M5, reordering:** 64 at a time; every third delivery made again 40
  deliveries later (`Flush`'s new `fLate`), so a duplicate arrives
  after the packets that followed it.
- **Low:**
  - L1: the harness's outputs are consed strictly.
  - L2: App keeps each stream's delivered data as a list of chunks,
    joined when read.
  - L3: `fBound` is 50,000.
  - L4: the raise checks need at least one raise. The echo's first
    MAX_STREAM_DATA and MAX_DATA must come once half the window is
    consumed, plus one packet.
  - L6: test 6 checks that streams 4 and 8 reach the server whole, and
    that the client's reset of 0 came after more than its first 1 KiB.
  - L7: `echoes` does not shrink.
  - L8: the mixed queue is named in `flushWith`'s comment.
  - L11: the ordering's leniency is in the check's Haddock.
- **L5, noted:** a server opens no bidirectional stream, so the wire
  check's branch for a server-opened bidirectional stream (the
  client's bidi_remote, the server's bidi_local) runs only on the unit
  test's made-up records. That is unreachable under HTTP/3.
- **L10, the sender's buffering:** `StreamWritable`'s room is ours (Q9:
  1 MiB a stream, 2 MiB a connection), never the peer's. A receiver
  that acknowledges but never raises credit therefore holds up to 2 MiB
  of queued data per connection until the idle timeout. That is the
  design's commitment (21.7's adversarial receiver, seen from the
  sender). Step 4's congestion window does not change it.
- **Cost:** L1 and L2 did not shorten the echo test; the cause was
  elsewhere (next section, M3).
- **Mutants:** 27 for 3d-i in all (59 in the shell's file), all caught.
  The 15 new ones are:
  - in the wire check: the uni mapping, MAX_DATA and MAX_STREAMS
    dropped, records read in reverse, the stream-count comparison by
    one, after-reset keyed on the wrong side, the final size checked
    only as "no less", both BLOCKED values checked only against the
    largest limit, and the check dropped from `linkProblems`;
  - in the core: `heldBack`, `cMaxDataDue`, the two `PeerStreamLimit`
    emits at the handshake's end, and `recvConsumed`'s raise.

### Fable's review of the fixes (2026-12-14)

Review: `~/src/quic-survey/fable-step3d-i-fixes-review.md`. Every
finding above was fixed as claimed, and the new assertions are real.
Fable read the values: DATA_BLOCKED at ten limits, MAX_DATA eleven
times, the echo's first raises at 31012 and 73728. The new wire-check
cases are RFC 9000's own: 4.5's definition of the final size, and a
BLOCKED value is a limit the receiver sent in an earlier record.
Neither can reject a sender with a raise in flight or after
STOP_SENDING. No High findings. Taken:

- **M1, the edge assertions:** as first built, (b)'s one-lower check
  passed through the BLOCKED-value check alone, since the client's first
  raise is sent before the server reaches 20 KiB. Now two separate
  facts:
  - each stream's STREAM frames reach its window exactly before its
    first STREAM_DATA_BLOCKED, read from the frames (streams 0, 4 and 2
    in (a), stream 0 in (b));
  - in (a), with each of the server's limits one lower, the wire check
    flags a STREAM frame, so its comparisons are exact on real traffic.
- **M2, the duplicates seen:** the reorder test counts the copies made,
  the copies rejected as duplicates (at least all but four) and those
  undecryptable (one to four). At least one shows the copies were late:
  none is lost with copies made at once. The core mutant that ignores
  `spRanges` and the harness mutant that ignores `fLate` are caught.
- **M3, the echo test's time:** `linkProblems` scanned every
  key-discard entry for every packet, about 250 million steps per echo
  case. Discards are now recorded only when they change, forced, and
  looked up in a map. The echo test went from about 27 s to about
  1.4 s; the shell suite runs in about 1.5 s.
- **Low:**
  - L1: no entry keeps its `Conn`.
  - L2: the queue in flight is a `Seq`.
  - L3: the echo's first-raise bound stands alone.
  - L4: `payload` builds with `unfoldrN`.
  - L5: the cost figures are corrected above.
  - L6: test 6's comment says the ten deliveries are the client's.
  - L7: the wire check flags a STREAM on a unidirectional stream from
    the side that did not open it.
  - L8: the check's Haddock says the final-size equality is stricter
    than a receiver's FINAL_SIZE_ERROR.
- **Mutants:** 9 new, 36 for 3d-i in all (68 in the shell's file), all
  caught.
  - In the core: a reset's final size one more than sent (only the wire
    check sees it), STREAMS_BLOCKED carrying the next stream rather than
    the limit, and `spRanges`.
  - In the wire check: the count not applied to RESET_STREAM or
    STREAM_DATA_BLOCKED, the kinds' counts swapped, the STREAMS_BLOCKED
    value, the unidirectional direction, and `fLate`.
  - Fable's two plausible core mutants in `resetPart` survived the shell
    suite and are not listed.
    - The owed STREAM_DATA_BLOCKED kept (F5) is the core suite's
      mutant (`hyperdrive-quic/mutants`, "a reset keeps the owed
      STREAM_DATA_BLOCKED").
    - The schedule entry kept is equivalent on the wire: a reset stream
      has nothing to send, so `streamFrames` passes over it, and its
      free removes it. Only the core's tables show it, between the reset
      and the free.

## Plan: part 3d-ii, streams against ngtcp2 (2026-12-14; revised after Fable's review)

The 3d plan (above) settled what 3d-ii compares and the known
differences to expect. This is the plan for building it, checked
against the code after 3d-i and against ngtcp2 1.23.0, the version the
suite links. The survey's checkout is 1.26.0, so every ngtcp2 line cited
here is from 1.23.0's tarball. Fable's review
(`~/src/quic-survey/fable-step3d-ii-plan-review.md`: 3 high, 5 medium,
10 low) confirmed the facts below and the mirrored application. It
found that the first draft's comparison of held streams, its
"no consumption" class and its by-hand confirmation would each report
false differences or pass vacuously. All of its findings are taken
here.

**Facts checked:**
- **No automatic MAX_STREAMS in 1.23.0.** The header says a stream
  closed without `stream_open` being called raises the limit by itself
  (`ngtcp2.h:5466-5471`). But `ngtcp2_conn_close_stream`
  (`ngtcp2_conn.c:12873-12895`) only calls `stream_close` and frees, and
  `unsent_max_streams` moves only in `ngtcp2_conn_extend_max_streams_*`
  (13102-13108). So the callback's raise by 1 for a peer's stream
  matches ours: `peerLimitNewest` is the initial count plus the streams
  freed (`Connection.hs:772-776`). Both send it in the next packet
  (ngtcp2: 4091-4113).
- **When each frees a stream.** ngtcp2 frees once both sides are shut,
  everything is received (or a reset), and its fin or reset is
  acknowledged (12897-12911). Case by case (review L5), both free on the
  same packet:
  - the fin's ACK;
  - the ACK of the RESET_STREAM;
  - for STOP_SENDING, the ACK of the answering reset;
  - for a peer's unidirectional stream, the frame that completes it,
    or its RESET_STREAM;
  - for a fin received with a gap, neither.
- **STOP_SENDING:** ngtcp2 resets the sending side with the peer's
  code unless its fin was sent and everything acknowledged (7935-7945).
  That is our R4 and R10.
- **Credit:** ngtcp2 sends MAX_STREAM_DATA and MAX_DATA once the unsent
  credit passes a quarter of the window (3198-3214); ours at half.
  Auto-tuning is off (`ngtcp2.h:1939-1966`).
- **What gives credit back without the application** (review H2):
  - ours, the connection's credit at a release (`recvStop`), at the
    peer's RESET_STREAM, and at a peer's unidirectional fin;
  - ngtcp2, the connection's at the peer's RESET_STREAM only
    (7812-7820).
- **Lower streams** (review H1): ngtcp2 creates a stream object only
  for the ID a frame names (`ngtcp2_idtr.c:45-56`, `conn_recv_stream`
  7447-7470). Ours opens every lower stream of the kind (RFC 9000
  Section 2.1).
- **Callbacks:**
  - `stream_open` and the other stream callbacks are optional (178-229);
  - `shutdown_stream_write` and `extend_max_*` may be called inside
    callbacks (the header bars only `read_pkt`, `writev_stream` and
    `write_connection_close`).
- **`writev_stream` with the fin and no data** writes a fin-only frame,
  and zero credit doesn't block it (3540-3541). But it is written only
  while ngtcp2's stream queue is empty (4193-4198), which an owed
  RESET_STREAM, MAX_STREAM_DATA or STREAM_DATA_BLOCKED prevents
  (review M2).
- **The getters** `remote.{bidi,uni}.max_streams`, `strm->rx.max_offset`
  and `conn->rx.max_offset` read the limits as sent (4113, 4147, 4014,
  3640).
- **ConnDiff drives our core directly** (`feed`), and neither server
  allows a stream today: `ourServer` uses `defaultConnSettings`, and
  `hdqc_new` uses `ngtcp2_transport_params_default`, whose limits are 0.

### Files

- **`test-ngtcp2/conn.c`:** stream parameters, callbacks, the fin
  queue, and getters.
- **`test-ngtcp2/Peer.hs` (new):** what `ConnDiff` and `StreamDiff`
  share: the packet layout, `writeTheirs`, `ackOf`, `feed` and
  `outcome`, moved out of `ConnDiff` unchanged in behaviour.
- **`test-ngtcp2/StreamDiff.hs` (new):** the scenarios, the runner,
  our application, the comparison and the known differences.
- **`test-ngtcp2/Main.hs`:** the new tests and the survey.
- **`test/SendScenario.hs`:** the stream events (below).
- **`hyperdrive-quic/mutants-ngtcp2` (new),** and
  `scripts/differential-ngtcp2 --mutants`, as `scripts/interop-aioquic
  --mutants` runs `mutants-interop`.
- **`docs/quic-design.md`:** the as-built.

### `conn.c`

- **Parameters:** `hdqc_new` takes the scenario's stream parameters:
  max_data, the three stream windows and the two stream counts.
  `ourServer` takes the same through `csParameters`; `ConnDiff` passes
  0s, as today.
- **Callbacks,** each one row of the table in `StreamDiff`'s header:
  - `recv_stream_data`:
    - in the consumption class, `extend_max_stream_offset` and
      `extend_max_offset` by the length;
    - at the fin of a peer's stream, `extend_max_offset` by the octets
      delivered on it and not yet given back. This mirrors our core's
      credit at the release, and at a unidirectional fin, in both
      classes (H2).
    - With the fin on a peer's bidirectional stream, the stream joins
      the fin queue, or, with the reset flag,
      `shutdown_stream_write(sid, 0)`.
  - `stream_reset`: on a peer's bidirectional stream,
    `shutdown_stream_write(sid, 0)`, unless the stream's fin was
    already queued or written. That mirrors our R15, under which a reset
    after a delivered fin is not told (review L3).
  - `stream_stop_sending`: noted only. ngtcp2 resets by itself.
  - `stream_close`: for a peer's stream, `extend_max_streams_bidi` or
    `_uni` by 1, and the stream is noted freed.
- **`hdqc_write`** (M2): each queued stream is written with
  `writev_stream(..., NGTCP2_WRITE_STREAM_FLAG_FIN, sid, NULL, 0, ts)`
  until the fin is accepted (`*pdatalen >= 0`), the call writes nothing,
  or it fails. `NGTCP2_ERR_STREAM_SHUT_WR` and
  `NGTCP2_ERR_STREAM_NOT_FOUND` drop the stream from the queue, as the
  header says (`ngtcp2.h:5175-5183`); they are not a close. Then the
  existing `write_pkt` loop runs.
- **Getters:** the MAX_STREAMS sent for each kind, the stream and
  connection limits sent, and whether a stream is held
  (`ngtcp2_conn_find_stream`).

### Our application

A dozen lines in `StreamDiff`. The module's header is one table: the
event, `conn.c`'s line, our input, and the step each sends in. It is
not 3d-i's `App`, which echoes and keeps data; the point is to be
provably the same as four callbacks.
- **Each `StreamData`:** `StreamConsumed` by its length, in the
  consumption class.
- **A peer's bidirectional stream whose fin is delivered:**
  `StreamSend sid [] True`, or `StreamReset sid 0` with the flag; then
  `StreamRelease`.
- **`StreamResetByPeer` on a peer's bidirectional stream:**
  `StreamReset sid 0` unless our part ended; then `StreamRelease`.
- **`StreamStopSending`:** nothing; the core resets (R4). The release
  comes when receiving ends, as above.

The inputs are fed in the same step, at the same time, right after the
packet's outputs, and their packets join `oursSent`. ngtcp2 acts inside
`read_pkt`'s callbacks and sends in the `hdqc_write` of the same step,
so both reach the wire before the peer's next event (L6).

### Scenarios

**Parameters,** the same on both servers:
- By default, 4 KiB a stream (all three kinds), 16 KiB the connection,
  4 bidirectional and 2 unidirectional streams.
- One scenario in five draws them at random: 1-8 KiB, 4-32 KiB and 1-6
  streams.
- One in five sets the connection window below the sum of the stream
  windows (8-12 KiB against four 4 KiB streams), so the connection
  binds first, as 3d-i's asymmetric test taught. Otherwise the
  connection's verdicts go unexercised.

**The two classes** differ in what the application consumes, not in
whether the windows move. In the no-consumption class, the connection
windows still move at releases, at resets and at unidirectional fins,
on both sides (H2).

**Events** are abstract and resolved at run time:
- against each server's sent limits;
- against what the peer has sent on each stream (offsets, fin, reset);
- against which streams it has named.

A target with nothing to resolve to (such as "a freed one" before any
is freed) falls back to the next stream of its kind, so a scenario's
meaning doesn't depend on the generator's luck.

- `Data target offset len fin`, with `len >= 1` (review M1; the empty
  frame is the core suite's):
  - **target:** the next stream of a kind, the one two past it (R14),
    an open one, a freed one, one past the count sent, one of the
    server's not opened, the server's unidirectional;
  - **offset:** contiguous from what the peer sent (most of them, so
    streams complete), inside both windows, at the lower, between the
    two, or past both;
  - **fin:** none, at the end, or at a final size that changes one
    already sent.
- `Reset target finalPick code`: final size equal to, below or above
  what was sent, or past the window.
- `StopSending target code`.
- Flow-control frames:
  - `MaxStreamData`, `MaxData`, `MaxStreams`, each raising or not
    (4.1, 19.11);
  - `DataBlocked`, `StreamDataBlocked`, `StreamsBlocked`, at, below
    and above the limit sent.
- Several of the above in one packet, at most 8 frames, with the ACK
  first, since both servers process frames in wire order (L2). A frame
  our decoder refuses (a STREAM past 2^62 - 1, a MAX_STREAMS past 2^60)
  goes in a packet of its own (H2 of the 3d review; first built among
  other frames, and alone after Fable's audit of part 3d, M3).
- `Send withAck`, `Wait ms`, as in ConnDiff. No key updates.

**Shrinking:** `forAllShrink`, removing events and shrinking each within
its kind (a smaller offset or count), never across kinds (review L1;
ConnDiff's `forAll` doesn't shrink at all).

### Compared

- **Per packet:** taken, dropped, or the close's code, as in part 6.
- **After every step:**
  - the MAX_STREAMS each has sent, by kind;
  - the set of streams each still holds, **of those the peer has named
    in a frame** (H1). A lower stream opened by a higher ID is held by
    us and not by ngtcp2 until a frame names it. The as-built says so
    with Section 2.1's text: "A stream ID that is used out of order
    results in all streams of that type with lower-numbered stream IDs
    also being opened."
- **Our side's own credit rule, after every step** (M3): while a
  stream's final size is unknown, the stream limit we sent exceeds what
  was consumed plus half the window, and the MAX_DATA we sent exceeds
  what was credited plus half the connection's window. The "between the
  two windows" difference may explain a disagreement only while this
  holds.
- **Not compared:** when MAX_DATA or MAX_STREAM_DATA go, frame order,
  timing. Each scenario is compared up to its first difference.

### Known differences

Each is confirmed by a run and narrowed to what it names, as part 6's
`knownConn`:
1. RESET_STREAM on the server's own unidirectional stream: ngtcp2
   closes with PROTOCOL_VIOLATION, we close with STREAM_STATE_ERROR as
   Section 19.4 requires.
2. A frame our decoder refuses: we close with FRAME_ENCODING_ERROR,
   ngtcp2 with what its per-frame checks find first.
3. STREAMS_BLOCKED above the limit sent: ngtcp2 closes with
   FRAME_ENCODING_ERROR; we ignore it (R5).
4. STREAM_DATA_BLOCKED's offset. ngtcp2 charges it to flow control; we
   ignore it. The matcher looks back for an earlier STREAM_DATA_BLOCKED
   whose offset passed what had arrived.
5. (Retired after Fable's audit of part 3d, L1: both now close with
   FLOW_CONTROL_ERROR.) A STREAM frame past a final size and **either
   window**, the stream's or the connection's (M5): we closed with
   FINAL_SIZE_ERROR, ngtcp2 with FLOW_CONTROL_ERROR.
6. A frame between the two sent windows: the server with the lower one
   closes with FLOW_CONTROL_ERROR. This applies to both classes at the
   connection, and to the consumption class at a stream (H2). Only
   while our credit self-check holds (M3).
7. **DATA_BLOCKED above ngtcp2's sent connection limit** (H3): ngtcp2
   closes with FLOW_CONTROL_ERROR (`conn_recv_data_blocked`,
   8521-8527); we ignore it (R5). Section 19.12 asks nothing of the
   receiver.

(After Fable's audit of part 3d: 5 is retired, since ours now checks
the windows first too; 2 is narrowed to a refused frame alone in its
packet; 8 and 9 are added. See "Fable's audit of part 3d" below.)

**Cannot occur, and named so:**
- the gap limit, the send queue and the minimum fragment of the 3d
  plan;
- the glitch budget: at most 320 frames a scenario against 10,000
  tokens;
- pacing, which `hdqc_write` never engages;
- the congestion window: the initial one is 14,520 octets, against
  under 5 KiB sent;
- STREAM_DATA_BLOCKED from a fin-only write;
- a packet ngtcp2 declares lost, since the peer's ACKs cover everything
  sent (review L7).

### Proof the comparison bites

- **Expected-verdict scenarios**, as `plainUpdate` (the arithmetic is
  in review L10):
  - a stream opened and filled with a fin, our fin acknowledged: both
    free it and send MAX_STREAMS 5, in the fin path and the reset path;
  - the fifth bidirectional stream before any MAX_STREAMS: both close
    with STREAM_LIMIT_ERROR;
  - RESET_STREAM on the server's unidirectional stream: known
    difference 1;
  - a STREAM frame one octet past the window: both close with
    FLOW_CONTROL_ERROR;
  - **credit** (M3), in the consumption class: 4 KiB delivered and
    consumed, then a STREAM frame from 4 to 6 KiB, which both take.
    Its twin for MAX_DATA: 16 KiB consumed across four streams, then a
    frame past 16 KiB.
- **Coverage** (`cover` and `checkCoverage` over the 2,000), per side
  where a side can differ:
  - taken, and each close code;
  - a stream freed, MAX_STREAMS raised;
  - a RESET_STREAM acknowledged, a fin acknowledged, a STOP_SENDING
    answered;
  - MAX_STREAM_DATA sent by each, MAX_DATA sent by each;
  - a frame taken by both past an initial window;
  - a "between" difference. The survey shows what share of the
    consumption class it takes up.
- **Mutants** (M4): `hyperdrive-quic/mutants-ngtcp2`, with
  `constraint: hyperdrive-quic +ngtcp2` and `suites:
  hyperdrive-quic-ngtcp2`. It is run by `scripts/differential-ngtcp2
  --mutants`, which runs `nix develop .#ngtcp2 -c scripts/mutation-test
  --mutants mutants-ngtcp2 hyperdrive-quic`. Seven core mutants, each
  caught by name:
  - `peerLimitNewest` not counting freed streams;
  - `recvConsumed`'s raise off;
  - a reset never acknowledged (`sendResetAcked`);
  - STOP_SENDING unanswered (R4 off);
  - the stream count compared with `>` rather than `>=`;
  - flow control compared with `>=` rather than `>`;
  - `recvReset`'s smaller-final-size guard dropped.

  No by-hand confirmation.

### `SendScenario`

Two stream events, so the existing "ngtcp2 reads every header and frame
as we meant" test sees all our stream frames (review L8):
- **With the client's parameters giving credit:** the client opens a
  bidirectional stream with data, and our application sends on it,
  ends it, resets it or stops it.
- **Without credit:** our data is blocked, so STREAM_DATA_BLOCKED and
  DATA_BLOCKED are sent.

Together they cover STREAM with data, the fin-only STREAM,
RESET_STREAM, MAX_STREAM_DATA, MAX_DATA, MAX_STREAMS and the three
BLOCKED frames. `SendTests`' invariants must still hold.

### Size and cost

- 2,000 scenarios in the suite, and a survey of 5,000 while building.
- `StreamDiff` keeps what each server sent as sets, so the runner stays
  linear (ConnDiff's appends and sorts are quadratic, but harmless at
  40 events).
- I expect the suite to take under a minute; measured only with the
  user's go-ahead.

### Not in 3d-ii

- Our sending judged by ngtcp2's receiver, beyond the codec check
  (aioquic's run 14 sees that).
- Loss, key updates, the client role.

### Open questions, as decided

1. **Our application:** a dozen lines in `StreamDiff`, written as one
   table with `conn.c`, including the credit row and R15's row.
2. **The held set:** compared after every step, restricted to the
   streams the peer has named.
3. **Small windows and counts, the same on both:** yes, with the
   connection window sometimes below the sum of the stream windows.
4. **Mutants:** `mutants-ngtcp2`, not a confirmation by hand.

### As built: part 3d-ii, streams against ngtcp2 (2026-12-14)

- **The finding: the connection's limit was judged before it was
  sent.** Credit given back in the middle of a packet raised our MAX_DATA
  limit at once:
  - the peer's RESET_STREAM gives back everything not yet credited,
    delivered or not (first written here as "what it did not deliver",
    as in the commit's message: Fable's review of the build, L2);
  - a unidirectional stream's end gives back all of it.

  The frames after it in the same packet were then judged against the
  raised limit, which the peer had not yet been sent. ngtcp2 closed with
  FLOW_CONTROL_ERROR; we took the frame. RFC 9000 Section 4.1 says "the
  advertised connection or stream data limits", and R20 already said
  "the ones sent". Fixed in the core:
  - `cFlowAdvertised`, the MAX_DATA sent, is raised as the frame goes
    into a packet (`settle`), as `cPeerLimit` is for MAX_STREAMS;
  - `flowReceived` judges against it;
  - `cFlowLimit` is now only the limit to send;
  - `connCredit` reports the one sent.

  Stream limits had no such gap: `rLimit` is raised only by the
  application's `StreamConsumed`, in a step of its own, and sent in
  that step. Three cases in `connFlow` cover it (a reset's credit, a
  unidirectional end's, and the next packet), with two mutants in the
  core's file.
- **`Peer.hs`:** ngtcp2's FFI, the packet layout, `ackOf`, `feed`,
  `outcome` and `ourServerWith`, moved out of `ConnDiff`. The key-update
  differential is unchanged and passes.
- **`conn.c`:**
  - `hdqc_new_streams` takes the six stream parameters, a consumption
    flag and a reset flag (`hdqc_new` passes zeros, as part 6 had it);
  - the callbacks `recv_stream_data`, `stream_reset` and
    `stream_close`, each a row of `StreamDiff`'s table;
  - the fin queue in `hdqc_write`, each fin tried until accepted, and
    `STREAM_SHUT_WR`/`STREAM_NOT_FOUND` dropping it (review M2);
  - getters for the limits sent and the streams held.
- **`StreamDiff.hs`:**
  - scenarios of abstract events, resolved as they run;
  - our application (the table in its header);
  - the comparison: per packet, then after every step MAX_STREAMS, the
    named streams held, and our own credit rule; after a close only the
    close is compared;
  - the seven known differences;
  - `exercised`, for coverage and the survey.
- **What the first runs changed:**
  - **Three in four scenarios are generated well-behaved.** As first
    written, 4,706 of 5,000 scenarios ended with both closing, and our
    MAX_DATA was never sent. Three in four are now generated to keep
    the rules: data in order on streams the peer may open, fins, resets
    at the size sent, STOP_SENDING. The rest are anything. As built,
    86% still ended in a close; the next section has why, and the fix.
  - **Each step records our outcome on the packet cut after each frame**
    (`ssPrefixes`). ngtcp2 stops at the first frame it rejects; we may
    take that frame and close at a later frame of the same packet for
    another reason. Known differences 3, 4 and 7 match on ngtcp2's
    culprit frame with ours having taken the packet up to it, and 6
    matches frame by frame.
  - Known difference 4 also covers the STREAM_DATA_BLOCKED itself
    (its offset past the window), and a FINAL_SIZE_ERROR at ngtcp2 from
    the offset it charged.
  - Known difference 5 sees a fin earlier in the same packet.
  - Nothing is compared after a close; what each holds then means
    nothing.
- **The survey** (5,000 scenarios, after the fix): no unexplained
  difference in that survey. Fable's two surveys and seven runs found
  one more shape, on three seeds (next section): the claim held only
  for the seeds run. The known ones, out of 386 disagreements:

  | Known difference | Count |
  |---|---|
  | 6, between the windows | 153 |
  | 2, a refused frame | 120 |
  | 3, STREAMS_BLOCKED above | 36 |
  | 7, DATA_BLOCKED above | 29 |
  | 4, STREAM_DATA_BLOCKED's offset | 26 |
  | 1, RESET_STREAM on the server's unidirectional stream | 21 |
  | 5, final size and a window | 1 |

  Before the fix, the same survey found the finding above; the other
  unexplained cases it found were matcher gaps, closed as listed.
- **Coverage, in the suite** (`checkCoverage` over the 2,000, at about
  half the survey's rates):
  - a stream freed by both (42% seen);
  - MAX_STREAMS raised (45%);
  - MAX_STREAM_DATA sent by ours (17%) and by ngtcp2 (28%);
  - MAX_DATA sent by ours (14%) and by ngtcp2 (33%);
  - a frame past an initial window taken by both (8%);
  - a RESET_STREAM (42%) and a STOP_SENDING (43%), sent by the peer.
- **`SendScenario`** gained the client's streams and our application's
  sends, opens, resets, stops and consumption, with the client's
  parameters giving credit or none (review L8). "ngtcp2 reads every
  header and frame as we meant" now covers all ten kinds of stream and
  flow-control frame we build, by `checkCoverage`. Its first runs found
  two faults in the scenario, none in the core:
  - its application state was rebuilt from before each feed;
  - an empty stream open skipped a stream ID.

  `SendTests` gained "no misuse" as an invariant, and counts our kept
  close when `SendClose` sends it. No scenario had closed before.
- **Tools:**
  - `NGTCP2_STREAM_SCENARIO='Scenario {...}' scripts/differential-ngtcp2`
    replays one survey example, step by step;
  - `scripts/differential-ngtcp2 --mutants` runs
    `hyperdrive-quic/mutants-ngtcp2`.
- **Cost:** the stream group runs in under a second, and the whole
  ngtcp2 suite in a few seconds. Neither was measured as a timing.
- **Expected-verdict scenarios:** nine.
  - Seven as planned: the fin path, the reset path, the fifth stream,
    one octet past the window, RESET_STREAM on the server's
    unidirectional stream, and credit at a stream and at the connection.
  - Two added when their mutants survived the first run, since random
    scenarios rarely reach either:
    - the connection's window filled exactly, which both take;
    - the finding built deliberately: two resets give 8 KiB back in
      the middle of a packet, and a frame later in the packet goes one
      octet past the limit sent; both close with FLOW_CONTROL_ERROR.
- **Mutants:**
  - `hyperdrive-quic/mutants-ngtcp2`, 8 in all, all caught: Fable's
    seven, and the finding's (judging against the limit to send).
  - Two in `hyperdrive-quic/mutants` for the fix (594 in all), both
    caught by `connFlow`.
- **Tests:** 17 in the ngtcp2 suite's quic part (10 new), 288 in the
  core suite (three new cases in `connFlow`), and 47 in the shell suite,
  all pass.

### Fable's review of part 3d-ii as built (2026-12-14)

Review: `~/src/quic-survey/fable-step3d-ii-impl-review.md`. The core
fix is right: `cFlowAdvertised` is raised only as a MAX_DATA goes into
a packet, from the value encoded, so it never leads what was sent. It
lags only after a loss, which is the lenient side and step 4's business
(L4). Nothing else is judged against a limit not yet sent, and no test
reads the value `connCredit` changed. The held-set and MAX_STREAMS
comparisons, the credit rule, the expected verdicts and the coverage
floors are sound. Taken:

- **H1, the suite was flaky** (2 of 7 runs). A RESET_STREAM fixed the
  final size, and a STREAM frame later in the same packet went past the
  window. That is known difference 5, but its matcher knew a final size
  only from a fin. Now a reset sets the peer's final size too, the
  first one standing, and the matcher sees resets earlier in the packet.
  A tenth expected-verdict scenario covers it.
- **M1, the reset's credit wasn't mirrored.** Our core gives back
  everything not yet credited at the peer's reset; ngtcp2 gives back
  only what was not delivered. `stream_reset_cb` now gives back the
  rest, delivered and not yet credited, and the table has the row.
  Before, the two connection windows drifted apart after a reset, and
  the "between the two windows" difference absorbed every later
  disagreement at the connection.
- **M2, 86% of scenarios ended in a close.** Three causes, all in the
  well-behaved generator:
  - its next stream ignored the counts;
  - its data ignored the windows;
  - its STOP_SENDING could name one of the client's own
    unidirectional streams.

  Now:
  - `NextWithin` and `Living` targets name only a stream both counts
    allow, and a frame that changes nothing when none is left;
  - `Within` data stops at both servers' limits, sending the BLOCKED
    frame a sender would instead;
  - STOP_SENDING names only bidirectional streams.

  33% now end in a close. About the hostile quarter, it was first
  written here, but a third of those closes were well-behaved scenarios
  at the stream count, through `NextWithin`'s fallback (fixed in the
  next section). The coverage floors went up to about half the new
  rates:
  - a stream freed by both, 35% (68% seen);
  - MAX_STREAMS raised, 35% (70%);
  - MAX_STREAM_DATA by ours 15% (31%), by ngtcp2 17% (34%);
  - MAX_DATA by ours 23% (45%), by ngtcp2 30% (60%);
  - a frame past an initial window, 12% (24%);
  - a RESET_STREAM and a STOP_SENDING from the peer, 30% each (59-62%).
- **M3, the culprit rule could hide a rejection earlier in the
  packet.**
  - It now also requires that nothing before the culprit was past
    ngtcp2's limits.
  - Known difference 4 models ngtcp2's charge: a STREAM_DATA_BLOCKED's
    offset counts as its stream's largest. It matches only where the
    charge, its own included, takes ngtcp2's connection total past its
    limit, or the frame is past the stream's window or a final size
    known.
  - Frames on a stream both had freed count toward nothing in the
    packet, as both ignore them (but they still moved the peer's view
    for later packets; fixed in the next section).
- **L6, an independent check on the credit given back.** After every
  step, our core's total must equal what the application's model
  implies. A stream whose fin was delivered, or whose reset was told,
  gives back its final size, frozen when it ended; any other gives back
  what was consumed. Three mutants that change the amount are now
  listed and caught:
  - a reset's credit;
  - a unidirectional stream's end;
  - MAX_DATA never advertised again.
- **Low:**
  - L1: `Freed`'s meaning is documented: named, and not held by ours
    before the packet.
  - L2: the as-built's wording is corrected above.
  - L3: the survey forces each scenario's verdict as it goes.
  - L5: `SendScenario`'s client unidirectional streams each get their
    own ID.
  - L7: known difference 5 looks at the connection only up to the frame
    in question.
- **The survey after these changes** (5,000 scenarios): no unexplained
  difference, and 239 known ones:

  | Known difference | Count |
  |---|---|
  | 2, a refused frame | 114 |
  | 4, STREAM_DATA_BLOCKED's charge | 46 |
  | 3, STREAMS_BLOCKED above | 33 |
  | 7, DATA_BLOCKED above | 28 |
  | 1, RESET_STREAM on the server's unidirectional stream | 15 |
  | 5, final size and a window | 3 |

  The "between the two windows" difference no longer appears. With the
  reset's credit mirrored and well-behaved data kept within both
  windows, the two thresholds (a quarter against half) never decide a
  frame in these scenarios.
- **Stability:** the stream group ran 30 times in a row with no
  failure. Before the last two matcher fixes, it failed 3 times in 20,
  each time on a matcher gap, never a core fault:
  - a reset on a freed stream counted against the limits;
  - a fin after a reset in the same packet replaced the final size.
- **The targeted scenario for the finding** was rebuilt. After the
  generator's changes, its last frames resolved onto a stream already
  at its window, so both closed at the stream's limit and the finding's
  mutant survived. Now each frame names a stream held before the
  packet, and only the connection's limit is crossed.
- **Mutants:** `mutants-ngtcp2` has 11, all caught.
- **Tests:** 18 in the ngtcp2 suite's quic part, 288 in the core suite
  and 47 in the shell suite, all pass.

**For step 4 (M4):** stream limits are still judged against `rLimit`,
the limit to send. That's safe today: `StreamConsumed` raises it and its
MAX_STREAM_DATA goes out in the same step, since nothing can hold that
packet back. Once step 4's congestion window can refuse a packet, the
stream limit needs what the connection got here:
- an `rAdvertised`, raised when the frame is settled;
- `recvData` and `recvReset` judged against it;
- a core case: credit due, no packet built, then a frame past the old
  limit must be FLOW_CONTROL_ERROR.

The same step must resend a lost MAX_DATA, MAX_STREAM_DATA or
MAX_STREAMS (L4), and `settle` will raise `cFlowAdvertised` then.

### Fable's review of the fixes (2026-12-14)

Review: `~/src/quic-survey/fable-step3d-ii-fixes-review.md`. Every
finding of the review before was fixed as claimed, and the new checks
are not vacuous. The credit model is exact for this application (each
row walked through), and it is what catches a wrong reset credit. The
rebuilt "resets mid-packet" scenario reaches the finding. Taken:

- **H1, the model's connection total could be wrong.** Since the last
  fix, every culprit match depends on it. Two errors:
  - a frame on a stream both servers had freed still raised the peer's
    view of that stream for later packets;
  - a reset's final size above the data sent did not count toward it,
    though Section 4.5 counts it.

  Fable's ten-event replay turned a real known difference 7 into an
  unexplained one. Now a frame on a stream ours freed before the packet
  moves nothing, and a live reset raises the stream's largest to its
  final size. The replay is the eleventh expected-verdict scenario.
- **M1, known difference 4's final-size clause matched any charge.** It
  now matches only a fin or reset below ngtcp2's charge but not below
  what arrived, on a live stream: the one case where the charge alone
  makes ngtcp2 close. The first version of this fix left out "not below
  what arrived". Then a reset below the data received, which ours must
  reject itself, was explained away, and the mutant dropping that check
  survived. It is caught now.
- **M2, the culprit rule was one-sided.** When ours took the whole
  packet, no frame after the culprit may now be one ours must reject:
  past our limits, or at odds with a final size known. Known difference
  5 is pinned to the frame where ours closed.
- **L1:** `NextWithin` past the counts falls back as `Living` does, and
  the well-behaved resets take `Living` targets. 23-25% of scenarios now
  end in a close, about the hostile quarter.
- **L2, known difference 6 is exercised again.** Fable's replay is the
  twelfth expected-verdict scenario: two resets give back 5,096 octets,
  past a quarter of the window at ngtcp2 and under half at ours, and a
  frame then lands between the two windows. A `ConnBetween` choice lets
  the hostile scenarios reach the same spot; the survey found it once.
- **L3:** the earlier wording is corrected in place: the flake's three
  seeds, the closes that were well-behaved, and the STOP_SENDING rate.
- **After these:**
  - the survey of 5,000 found 246 known differences and no unexplained
    one;
  - the stream group ran 20 and 30 times in a row with no failure;
  - `mutants-ngtcp2`'s 11 are all caught;
  - 20 tests in the ngtcp2 suite's quic part, 288 in the core suite.

## Plan: part 3d-iii, streams against aioquic (2026-12-15; revised after Fable's review)

The 3d plan (above, revised after Fable's review) set out 3d-iii: runs
13-17 over loopback UDP against aioquic 1.3.0, both roles, with 3d-i's
`App` driving our side. This is the plan for building it, checked
against the driver and peer as they stand and against aioquic 1.3.0's
installed source (`python3.14-aioquic-1.3.0/.../aioquic/quic/`), and
taking what 3d-i and 3d-ii taught. It was revised after Fable's review
(below), which checked every aioquic line it cites.

**Facts checked while planning:**
- **`App` is reachable by directory.** The interop suite compiles
  `interop` and `test` (`hs-source-dirs: interop test`), so
  `test/App.hs`, and `Harness`'s `streamLimitProblems` and `Rec`, are
  found. `App` is added to the suite's `other-modules` (it lists only
  `Driver` and `Harness`), or `-Wall` warns and sdist omits it.
- **The driver has no application.** `entryPoint` (`Driver.hs`) records
  outputs, sends datagrams and sets the timer. Stop predicates can feed
  an input (`inputNow`, `shutdownNow`), but nothing answers
  `StreamData` or `StreamWritable`. The settings helpers take only the
  idle timeout, so our windows can't be set. The socket's receive
  buffer is the default, and the run's 10 s limit is a constant in
  `loop`.
- **The peer has no streams.** `scripts/aioquic-peer` handshakes,
  closes, idles and updates keys. Its `Counting` protocol ignores
  stream events.
- **aioquic's flow control** (`connection.py`):
  - it raises MAX_DATA, MAX_STREAMS and each MAX_STREAM_DATA by
    doubling, once more than half is *received*, not when its
    application reads (`_write_connection_limits` 3285-3307,
    `_write_stream_limits` 3575-3604);
  - one `max_data` and one `max_stream_data` in its configuration,
    for all three kinds of stream (`configuration.py` 53, 63);
  - it never sends DATA_BLOCKED or STREAM_DATA_BLOCKED (it only handles
    them, 1709, 2283);
  - it queues a stream past MAX_STREAMS and sends STREAMS_BLOCKED
    (1422-1426, 2935-2947, 3065-3067), once per creation past the
    limit, not once per raise: `_unblock_streams` never sets it again.
- **aioquic's resets:**
  - its RESET_STREAM's final size is the highest offset it built into a
    STREAM frame (`stream.py` 239-240, 249-254), which is what our wire
    check requires (its final-size equality);
  - after a reset it sends nothing more on the stream, and a lost
    STREAM frame is not rescheduled (`stream.py` 207, 262-266);
  - it answers our STOP_SENDING with a reset carrying NO_ERROR, not our
    code (`_handle_stop_sending_frame`, 2209-2210); its
    `StopSendingReceived` event carries our code (2212-2214).
- **aioquic's API:**
  - `QuicStreamSender.write` asserts after a fin or a reset
    (`stream.py` 333-334). An exception in an event handler escapes
    `datagram_received`, skipping that datagram's transmit and its
    remaining events.
  - `stop_stream` raises `ValueError` for a stream that does not yet
    exist (1151-1158).
  - The `StreamReader` of its asyncio layer gets EOF only from a fin
    or the connection's end, never from a reset
    (`asyncio/protocol.py` 185-196).
- **aioquic's acknowledgements.** It acknowledges 1-RTT packets only
  when its ACK timer is due, 1 ms after receipt (1079-1080, 288,
  3035-3036), and a close carries no ACK (551-575). A peer that closes
  within the millisecond of its last read leaves our last packets
  unacknowledged.
- **Loss.** Nothing of ours is resent before step 4. aioquic resends
  its own. Over loopback, loss means a full receive buffer, which a
  burst of ours past aioquic's doubled windows could cause (the 3d
  plan's M4). `SO_RCVBUF` is clamped silently to `net.core.rmem_max`:
  4194304 here, but 212992 on a default Linux host, which holds about
  90 datagrams at the kernel's accounting.

### Files

- **`hyperdrive-quic-shell/interop/Driver.hs`:**
  - an optional application, the stream settings, raised receive
    buffers, and the run's time limit as a parameter;
  - the "done" predicate, and the wire, acknowledgement and loss checks
    over a run's datagrams.
- **`hyperdrive-quic-shell/hyperdrive-quic-shell.cabal`:** `App` in the
  interop suite's `other-modules`.
- **`scripts/aioquic-peer`:** `server --echo`, `client --streams`, the
  stream report.
- **`hyperdrive-quic-shell/interop/Main.hs`:** runs 13-17.
- **`hyperdrive-quic-shell/mutants-interop`:** the new mutants.
- **`docs/quic-design.md`:** the as-built.

`App` itself is unchanged.

### The driver

- **The application.** `runServer` and `runClient` take an optional
  `IORef App`:
  - each entry point's outputs are given to `App.step (Outputs outs)`
    *last*: after the entry's datagrams are read back and sent and the
    validation check is done, so that inner entries' packets are not
    recorded before the outer entry's and the last entry's deadline is
    the timer;
  - its inputs are fed at once through `input`, each its own entry
    point, recursively, as `feedInputs` does in the harness. Depth is
    bounded by the chunks per stream;
  - nothing is fed once the run has ended (`rEnded`);
  - `appCommand :: Run -> Command -> IO ()` issues a `Put`, `Reset`,
    `Stop` or `Consume` from a stop predicate, for our client's
    streams, and `runApp :: Run -> IO (Maybe App)` reads it.

  The run's outputs and misuses are kept, and every run asserts no
  `ProtocolMisuse`.
- **Settings:** `serverConfigStreams` and `clientConfigStreams` take
  the stream parameters: max_data, the three stream windows, the two
  counts.
- **Receive buffers** (the 3d plan's M4): our socket asks for 4 MiB of
  `SO_RCVBUF` and reads back what was granted, and the peer does the
  same through `transport.get_extra_info("socket")` (the client's is a
  dual-stack AF_INET6 socket, the server's AF_INET). Both are reported
  (`rcvbuf`). On a host with the default `rmem_max` this is a margin,
  not a guarantee; the loss witness says "loss" when it happens.
- **The time limit** is a parameter of the run: 10 s for runs 1-12, 20 s
  for the stream runs, so a slow host fails on the acknowledgement
  check or the loss witness, not on time. The first build reports what
  each run took; that is not a timing run.
- **"Done".** A stream run is done when the application reports its
  streams done *and* every ack-eliciting 1-RTT packet of ours so far is
  acknowledged, evaluated between datagrams. The freeing, credit and
  acknowledgement checks read a snapshot taken when it first holds (the
  core keeps its stream tables after the close, but the snapshot names
  a stream before the close can muddy it). In runs 14 and 16,
  `shutdownNow` follows it. The time limit stays the backstop.
- **The loss witnesses**, the run's first conjunct:
  - ours: every ack-eliciting 1-RTT packet of ours (`S.isAckEliciting`,
    which leaves out ACK-only and close packets) is covered by an ACK
    range of a packet aioquic sent. A failure reads "packet N
    (MAX_STREAM_DATA for stream 4) never acknowledged", not "the time
    limit";
  - aioquic's: no gap in the 1-RTT packet numbers of the `In` records
    (loopback delivers in order to one socket), and no `packets-lost`
    in the peer's report;
  - our ACKs: every ack-eliciting 1-RTT packet of aioquic's is covered
    by an ACK range in a later packet of ours. The as-built reports
    whether aioquic sent any probe (its PTO is about 27 ms against our
    20 ms ACK delay); a probe is not a fault.

  On a run with loss either way, the run fails as loss and nothing else
  is examined.
- **The wire check against aioquic.** A run's datagrams, both ways, are
  converted to `Harness.Rec` (Out as our role, In as the other) and
  given to `streamLimitProblems`, with our parameters and aioquic's
  (`connPeerParameters`). So both directions are held to the limits
  each side sent: our frames to aioquic's, and aioquic's to ours. That
  covers stream data, the connection, stream counts, nothing after a
  reset, final sizes, and the BLOCKED values (STREAMS_BLOCKED from
  aioquic).

  The strict rules hold for aioquic by construction on a loss-free run:
  its final size is the highest offset it built into a frame, it sends
  nothing after a reset, its STREAMS_BLOCKED value is a count we sent,
  a retransmitted frame is within the limits it was first sent under,
  and it judges our data against the raised limit in memory, as our
  check does (L11). Anything flagged on aioquic's side of a loss-free
  run is a finding about aioquic or about our check. Each is examined
  and named in the as-built, not explained away in code.

### The peer

- **`server --echo`:**
  - each stream's data is sent back as it arrives, and its fin echoed;
  - a peer's reset is answered with `reset_stream(sid, code)`, the same
    code;
  - a STOP_SENDING is noted (aioquic resets by itself);
  - the echo keeps the set of streams whose sending part is reset (on
    `StopSendingReceived`, and when it answers a `StreamReset`) or
    whose fin it has echoed, and never writes on one: aioquic's
    `write` asserts after either. The docstring says so, since it is a
    property of aioquic's API, not of the protocol;
  - it runs with `--wait-close`.
- **`client --streams N --size S [--reset K:C] [--stop K:C]`:**
  - N bidirectional streams, each S octets with the fin, sent at once
    (aioquic queues what flow control holds);
  - each stream's data, fin, reset and stop are collected from the
    events in `quic_event_received`, as `Counting` does for its
    counters, not read through `StreamReader` (which never ends on a
    reset), and each echo compared with what was sent;
  - with `--reset K:C`, stream K is reset with C once
    `_streams[K].sender.highest_offset` is at or past S/2, polled every
    few milliseconds, followed by `transmit()`. The reset's final size
    is that value;
  - with `--stop K:C`, a STOP_SENDING with C goes on stream K right
    after the `send_stream_data` that creates it, so it is written
    before K's first STREAM frame in the same packet;
  - after the last stream completes it sleeps 100 ms before leaving
    the `connect` context, so its ACK timer (1 ms) fires before its
    close.
- **`--max-data B --max-stream-data B`** set aioquic's windows.
- **The report gains:**
  - `streams-ok` and `streams-bad` (stream: octets back);
  - `resets-seen` and `stops-seen` (stream: code);
  - `streams-blocked-sent`, from its qlog;
  - `packets-lost`, from a hook on `QuicPacketRecovery._on_packets_lost`;
  - `rcvbuf`, the socket's receive buffer as granted.

### The runs

Runs 13-16 use 16 KiB a stream and 64 KiB the connection on both sides,
with our counts at 100 bidirectional and 8 unidirectional. Run 17 uses
the same windows: 150 KiB against our 64 KiB connection window means
MAX_DATA raises there too. Each run ends with `common` (no key left, the
allowed drops), the loss witnesses, the wire check and no misuse.
- **13:** aioquic's client, 4 streams of 128 KiB, to our echo (`App`
  Echo). `streams-ok` 4. On the wire, from our read-back of each side's
  frames:
  - our MAX_STREAM_DATA (about 16 a stream) and MAX_DATA, each at least
    half a window above the last, as 3d-i did;
  - aioquic's doubling MAX_STREAM_DATA (32, 64, 128, 256 KiB) and
    MAX_DATA (128, 256, 512, 1024 KiB);
  - all four streams freed at our end and all credit back (3d-i's
    `allEnded`), at the snapshot.
- **14:** our client, the same, to aioquic's echo server. This is where
  our *sending* meets a real receiver, which 3d-ii did not compare.
  - each echo back exact (`wrongEchoes`);
  - our first step reaches aioquic's 64 KiB connection window before
    any raise can arrive, so four STREAM_DATA_BLOCKED at 16384 and a
    DATA_BLOCKED at 65536, each present with those values;
  - aioquic's MAX_STREAM_DATA (32768, then doubling) and MAX_DATA
    (131072, ...) read back, and our data past the initial windows;
  - no close from aioquic, and `terminated` is our own 0x100;
  - the same freeing checks.
- **15:** aioquic's client resets stream 4 mid-upload (code 7) and stops
  stream 8 (code 9):
  - our `StreamResetByPeer 4 7`, answered by `App`'s reset with 0;
  - aioquic's RESET_STREAM on 4 has a final size strictly between 0
    and 128 KiB;
  - our `StreamStopSending 8 9`, and our core's reset with 9 and final
    size 0 (R4): aioquic's STOP_SENDING arrives before our echo has
    sent anything on 8;
  - aioquic's report: `resets-seen` is `4:0,8:9`, `stops-seen` empty.
- **16:** our client does the same to aioquic's echo, `Reset 4 7` once
  64 KiB of stream 4 is acknowledged (read through `runApp`), `Stop 8 9`
  right after the `Put` that opens 8:
  - aioquic's report: `resets-seen` is `4:7`, `stops-seen` is `8:9`;
  - our RESET_STREAM on 4 has a final size strictly between 0 and
    128 KiB;
  - on our side, `StreamResetByPeer 4 7` (the echo's answer with our
    code) and `StreamResetByPeer 8 0`, aioquic's RESET_STREAM on 8
    having final size 0: it has built no STREAM frame on 8 when it
    resets, since the reset is written in place of data;
  - the BLOCKED assertions of run 14 for the streams that complete.
- **17:** 150 streams of 1 KiB from aioquic's client against our 100.
  - aioquic queues the rest and sends STREAMS_BLOCKED: at least one,
    with value 100 (its qlog, and our read-back), not counted;
  - our MAX_STREAMS goes past 100 as streams are freed;
  - all 150 come back. Our echo releases promptly: aioquic forgets a
    stream only once both its parts are done.

### Mutants (`mutants-interop`)

Each must fail a run. Run with `scripts/interop-aioquic --mutants`,
single-threaded, about 30 s a mutant.
- **The echo's fin not echoed** (`App`): run 13's streams never complete
  at aioquic. 3d-i's `echoes` also catches it.
- **Our MAX_STREAM_DATA withheld** (`recvConsumed`'s raise off, a core
  line, `file: ../hyperdrive-quic/src/...`): run 13 stalls; aioquic
  sends no STREAM_DATA_BLOCKED, so the time limit names it, with
  everything acknowledged. Already in `hyperdrive-quic-shell/mutants`.
- **STOP_SENDING unanswered** (`stopSendingReceived`'s reset dropped):
  run 15's `resets-seen` lacks `8:9`. 3d-i's test 6 also catches it.
- **The wire check dropped from the driver:** a made-up frame past a
  limit, appended to a run's records as 3d-i's asymmetric test does,
  must be flagged. 3d-i's `asymmetric` also catches the harness's.
- **A wrong code passed to `StreamResetByPeer`** at our client
  (`Connection.hs`, where the frame's code goes into the output): run
  16's stream 8 (aioquic's NO_ERROR reset in answer to our STOP_SENDING)
  catches it, and no shell test does, since our two shells never reset
  with NO_ERROR in answer to STOP_SENDING.

The header of `mutants-interop` now reads "mistakes both of our sides
would make alike, or that the runs against aioquic must catch on their
own"; the as-built says which mutants the shell suite also catches.

### Not in 3d-iii

- Loss, which is step 4's simulator; here loss only fails a run.
- HTTP/3, which is step 7.
- Timings.
- 0-RTT and session tickets.

### Decisions

1. **The wire check on aioquic's frames as well as ours:** yes, both
   ways, with the loss witnesses as the first conjunct so the strict
   rules are judged on loss-free runs only. Anything flagged is a
   finding, examined and named.
2. **The evidence of MAX_* frames from our own read-back of aioquic's
   packets**, not its qlog: yes. The qlog stays for STREAMS_BLOCKED and
   for debugging, and `packets-lost` comes from a hook.
3. **3d-i's `App` unchanged**, fed by the driver: yes. Its answer code 0
   to a peer's reset is accepted and the reports are pinned to it.
4. **Windows:** 16 KiB a stream and 64 KiB the connection on both sides,
   4 x 128 KiB, and the same in run 17. Ours raise at half, aioquic's
   double; each is asserted present.

### Fable's review of the plan

Fable reviewed this plan
(`~/src/quic-survey/fable-step3d-iii-plan-review.md`) against the tree
at `1bb8e55` and aioquic 1.3.0 as installed, and confirmed each aioquic
fact the plan cites. Everything it found is taken above:
- **H1:** aioquic's `write` asserts after a reset, so the echo would
  crash in run 16. The echo never writes on a reset or finished stream.
- **H2:** aioquic acknowledges after 1 ms and a close carries no ACK, so
  the acknowledgement and freeing checks raced its close. The peer
  sleeps before closing, the server waits for our close, and "done"
  requires everything acknowledged.
- **M1:** the application is fed last in `entryPoint`, and not after
  the run ends.
- **M2:** loss witnesses for aioquic's direction (packet-number gaps,
  `packets-lost`).
- **M3:** `SO_RCVBUF` set and read back, not read from `/proc`; the
  margin is host-dependent.
- **M4:** exact expectations for runs 15 and 16, without alternatives
  that cannot occur.
- **M5:** run 14's assertions on our sending: the BLOCKED frames and
  their values, aioquic's raises, no close.
- **M6:** STREAMS_BLOCKED asserted present at 100, not counted.
- **M7:** the time limit as a parameter, 20 s for the stream runs.
- **Lows:** `App` in `other-modules`; the peer collects stream data
  from events; `stop_stream` after the stream exists; "half gone" is
  `highest_offset >= S/2`; the mutant header reworded, with a fifth
  mutant only a real peer catches; one code option per reset and stop;
  our ACKs of aioquic's packets checked; run 17's windows stated;
  `runApp` for the predicates.

### As built: part 3d-iii, streams against aioquic (2026-12-16)

Built to the plan above, with the departures and the one finding below.
Runs 13-17 pass, with the rest of the interop suite (22 tests), and the
suite ran 60 times in a row with no failure.

**The driver** (`hyperdrive-quic-shell/interop/Driver.hs`):
- `RunOpts` carries the application and the time limit;
  `runServerWith` and `runClientWith` take it, and `runServer` and
  `runClient` keep 10 s and no application for runs 1-12.
- The application is fed last in `entryPoint`: after the entry's
  datagrams are read back and sent and the validation check is done,
  and not once the run has ended (M1). What it answers is fed at once,
  each input its own entry point. `appCommand` and `runApp` serve the
  stop predicates.
- The socket asks for 4 MiB of `SO_RCVBUF` and keeps what was granted
  (M3). Here both sockets got 8 MiB (getsockopt reports twice what was
  asked).
- `streamParams`, `serverConfigParams` and `clientConfigParams` set
  our windows.
- Over a run's records:
  - `unacknowledged`: our ack-eliciting 1-RTT packets no packet of
    aioquic's acknowledges;
  - `unacknowledgedTheirs`: aioquic's ack-eliciting 1-RTT packets none
    of ours acknowledges, of those received at least 40 ms before the
    first close either way. Our core owes the ACK of a lone
    ack-eliciting packet 20 ms after receipt, and our close carries
    none; 40 ms is twice that timer, room for the loop's lateness
    (first built as 30 ms, "max_ack_delay 25 ms", which was not the
    reason; Fable's review, L6);
  - `theirMissing`: aioquic's packet numbers missing between the least
    and the greatest we read, less the packets we could not read.
    aioquic 1.3.0 has one packet-number counter for all spaces, so
    the gap is counted across all levels. An unread packet is taken to
    lie inside the range; one at an end would hide a loss, which the
    stream runs cannot reach (L5 of the review);
  - `theirProbes`: aioquic's 1-RTT packets of a PING with nothing else
    ack-eliciting;
  - `wireProblems`: the records as `Harness.Rec`s, both directions,
    given to `streamLimitProblems` with our parameters and aioquic's.
- `App` is in the interop suite's `other-modules` (L1).

**The peer** (`scripts/aioquic-peer`):
- A `Streams` protocol collects each stream's data, fin, reset and
  STOP_SENDING from the events (L2).
- With `--echo` it sends back what arrives, answers a reset with the
  same code, and never writes on a stream whose fin it has echoed,
  that it has reset, or that the peer stopped (H1).
- `--streams N --size S [--reset K:C] [--stop K:C]` for the client
  (L6). The client waits 100 ms after its last stream before closing
  (H2).
- `--max-data` and `--max-stream-data` set aioquic's windows.
- New report lines: `streams-ok`, `streams-bad`, `resets-seen`,
  `stops-seen`, `streams-blocked-sent` (from a hook on
  `_write_streams_blocked_frame`), `packets-lost` (from a hook on
  `QuicPacketRecovery._on_packets_lost`, M2) and `rcvbuf`.

**The runs** (`interop/Main.hs`), 16 KiB a stream and 64 KiB the
connection on both sides, run 17 included (L8):
- **Every run.** A stream run is done when its application's streams
  are done, the connection is Confirmed, and `unacknowledged` is empty
  (H2). The freeing, credit and misuse checks read the connection and
  the application at that moment, and for our client the shutdown
  follows it. The checks, in order:
  - first the loss witnesses: if aioquic's packet numbers have a gap,
    or it declared any packet lost, the run fails as loss and nothing
    else is examined;
  - then `unacknowledgedTheirs`, the wire check both ways, no
    `ProtocolMisuse`, the run's own checks, and `common`.

  Each run is labelled with both receive buffers, aioquic's probes and
  how long it took.
- **13.** Our MAX_STREAM_DATA on each stream and our MAX_DATA rise by
  at least half a window each time. aioquic's double from 16 KiB and
  64 KiB. `streams-ok` is 4. The loss witnesses bite on made-up records
  added to the run's (Fable's review, M1): a packet of aioquic's one
  past a gap counts one missing, a packet of ours that no ACK covers is
  named, and so is one of aioquic's, long before the end, that none of
  ours covers.
- **14.**
  - Each of our four streams sends a STREAM_DATA_BLOCKED at 16384
    first, then rising values; DATA_BLOCKED starts at 65536, the same
    way. That each value is a limit aioquic sent is the wire check's.
  - aioquic's raises double, and every echo is exact.
  - The close is ours, 0x100.
  - A made-up frame past every limit, added to the records, is flagged.
- **15.**
  - Our `StreamResetByPeer 4 7` and `StreamStopSending 8 9`.
  - aioquic's RESET_STREAM on 4 has a final size from 64 to 128 KiB.
  - Our resets are (4, 0) and (8, 9), the one on 8 with final size 0.
  - aioquic's report: `resets-seen` is `4:0,8:9`, `stops-seen` empty,
    `streams-ok` 2.
- **16.**
  - Our resets out: (4, 7), with a final size from 64 to 128 KiB.
  - aioquic's resets: (4, 7) and (8, 0). On our side,
    `StreamResetByPeer` 4 7 and 8 0.
  - aioquic's report: `resets-seen` is `4:7`, `stops-seen` `8:9`.
  - Run 14's BLOCKED assertions; the echoes of 0 and 12 exact.
- **17.**
  - aioquic's STREAMS_BLOCKED is present, all at 100: one, in each run
    looked at (M6).
  - Our MAX_STREAMS goes past 100: 51-56 frames, up to 250.
  - `streams-ok` is 150.

**Departures from the plan:**
- **The mid-upload resets' final sizes are bounded, not "strictly
  between".** The plan had run 16 reset stream 4 once 64 KiB was
  acknowledged, and asserted a final size strictly between 0 and
  128 KiB. With aioquic doubling its window on receipt, all 128 KiB can
  be sent before 64 KiB is acknowledged, so that could fail. Stream 4
  is now sent whole without the fin, reset once 64 KiB is acknowledged
  (run 16) or once half is in STREAM frames (run 15, aioquic's client),
  and the final size asserted from 64 to 128 KiB; the wire check holds
  it to what the STREAM frames reached. The reset then goes with data
  still unacknowledged, and perhaps some not yet sent. (First built exact, by sending only half; Fable's
  review, L4, pointed out that this lost the in-flight case.)
- **aioquic's reset of our stream 8 in run 16 need not have final
  size 0** (a correction to M4). Our connection never opens a stream on
  a STOP_SENDING (`stopSending`: "It never opens a stream"; it is a
  misuse), so the `Stop` follows the `Put`, whose first datagram goes
  at once. aioquic's echo may send some of 8 before our STOP_SENDING
  arrives. Its reset's code is certainly 0, since our fin on 8 comes
  long after; its final size is whatever it sent, which the wire check
  holds to equality.
- **A BLOCKED frame at each limit reached, not only the first.** The
  plan listed the first values, 16384 a stream and 65536 for the
  connection. We also send one at later limits as aioquic doubles
  (32768, 65536), which is right; the assertion is "the first value,
  then rising".
- **Done waits for Confirmed** as well, so that a client's snapshot is
  not taken before HANDSHAKE_DONE.

**A finding: the driver lost datagrams.** The first 30 runs of the
whole suite had one failure, run 15 failing as loss. aioquic's qlog
showed its packet 5 sent, our ACK covering 6 but not 5, and 5 declared
lost; our records had no packet 5. The loop called
`timeout (...) (recvFrom ...)`. A timeout delivered just as `recvFrom`
returns loses the datagram it has taken from the kernel: network
imports recvfrom unsafe, so the exception lands after the syscall,
while the address and the ByteString are built. Now only the wait for
the socket to be readable is under the timeout (`recvWithin`), and the
read follows. The mechanism is the proof, as Fable's review checked
in network's and base's source (L1); the 60 runs in a row with no
failure after the change are consistent with it, but at one in 30
they would show nothing about 13% of the time. Runs 1-12 used the same loop
all along; a datagram lost this way there would have looked like a
flake. The loss witnesses are what caught it: without them it would
have been a stall or a bad count, not "loss".

**Nothing flagged on aioquic's side.** On every loss-free run, the wire
check found nothing in aioquic's frames: its final sizes equal its
STREAM frames' reach, it sent nothing after a reset, and its
STREAMS_BLOCKED values are counts we sent. aioquic sent no probes and
declared nothing lost (`theirProbes` 0, `packets-lost` 0).

**Mutants** (`mutants-interop`, `scripts/interop-aioquic --mutants`):
All 8 new mutants are caught, with the one from part 3.4 (9 of 9, about
5 minutes):
- the echo's fin not echoed (`App`);
- the core's stream raise off: aioquic's client gives up at 15 s and
  run 13 fails as never done, with `streams-ok` 0; runs 14 and 16 fail
  as never done at about 15.5 s, when aioquic's server stops waiting
  (`--wait-close 15`), not on our 20 s limit (L8 of the review, and L3
  of the review of the fixes);
- STOP_SENDING unanswered (`stopSendingReceived`);
- a peer's NO_ERROR reset reported with another code (run 16's stream
  8);
- the driver's wire check dropped;
- each loss witness off (`theirMissing` always 0, and each side's
  packets taken as all acknowledged; M1 of the review). Run 13's
  made-up records catch the first and the third. The second is caught
  sooner: with every packet of ours taken as acknowledged, runs 13, 15
  and 17 take their snapshot too early and fail on the streams our
  connection still names, before the made-up record is looked at,
  which would catch it alone.

The four in our code the shell suite catches as well. This was run as
a check, not taken from the review: the fin, the STOP_SENDING answer
and the reset code each fail a shell test, and the raise is in
`mutants` already. The fifth is the driver's own; the harness's check
has its own mutant, caught by `asymmetric`. The loss witnesses'
three are the driver's too.

L5 proposed the reset code as a mutant only a real peer would catch,
on the grounds that our two shells never send a NO_ERROR reset. They
do: `App` answers a peer's reset with code 0, and 3d-i's reset test
("a reset each way mid-transfer...") checks that this 0 arrives; the
mutant fails it with `(Just 7,Just 1) /= (Just 7,Just 0)`. So no stream
mutant here needs aioquic to be caught. The runs against aioquic catch
each one on their own, which is what they must do.

### Fable's review of part 3d-iii as built (2026-12-16)

Fable reviewed the build (`~/src/quic-survey/fable-step3d-iii-impl-review.md`),
re-ran runs 13-17 and the mutants, and read aioquic's qlogs and the
network and base source. It found the build matched the plan and took
every item of the plan review correctly. It found the four departures
justified and the correction of its L5 right. There was nothing High.
All of its findings are taken, and the as-built above is amended to
match:
- **M1:** the loss witnesses decided every run but were never shown to
  bite. Run 13 now adds made-up records each witness must name, and
  `mutants-interop` has a mutant for each, all caught.
- **L1:** the mechanism of the lost datagram, not the 60 runs, is the
  proof; the as-built says so.
- **L2, L3:** `recvWithin`'s comment gives the reasons a readable
  socket cannot then block, and says what 0 microseconds does.
- **L4:** the mid-upload resets go with data in flight again, their
  final sizes bounded from 64 to 128 KiB and pinned by the wire check.
- **L5:** `theirMissing`'s comment names the case it cannot see (an
  unread packet at an end of the range).
- **L6:** `unacknowledgedTheirs`'s window is 40 ms, twice our 20 ms ACK
  timer, with that as the stated reason.
- **L7:** a report from aioquic without its stream lines fails as "no
  stream report", with its handshake outcome and error, not as loss.
- **L8, L9:** the raise mutant's description says how each run fails,
  and the wording is fixed.

**After the fixes:**
- The whole suite passes, and 9 of 9 interop mutants are caught.
- The whole suite ran 290 times in all. One run failed: a handshake
  run, "TLS_AES_128_GCM_SHA256" in run 1 or run 3. It came in a loop
  that kept only the summary lines, and it did not come again in the
  260 runs after it, which kept the full output of any failure. It is
  unexplained, and it is not in the stream runs. Runs 1 and 3 changed
  only in the driver's socket (the receive buffer, `recvWithin`). It is
  noted here to look at if it recurs, in CI or locally.

### Fable's review of the fixes (2026-12-16)

Fable reviewed the fixes (`~/src/quic-survey/fable-step3d-iii-fixes-review.md`):
every finding taken as asked, no High or Medium, five Lows, all taken.
It ran the three witness mutants and the raise mutant by hand with
their output kept.
- **L1:** the mutant on our packets' acknowledgement is caught by the
  early snapshot, not by the made-up record; its description and the
  as-built say so.
- **L2:** the made-up-record checks ask that the made-up packet is
  named, not that it is the only one, so that a real record's lateness
  cannot read as the witness not biting.
- **L3:** under the raise mutant, runs 14 and 16 fail as never done when
  aioquic's server stops waiting, at about 15.5 s; the text says so.
- **L4:** the in-flight resets go with data "unacknowledged", which is
  certain, not "in flight", which is not (in Fable's run our final size
  on 4 was 131072, all sent, half unacknowledged; aioquic's in run 15
  was 69031).
- **L5:** the missing-report failure names a report without stream
  lines, with its handshake outcome and error.

**The unexplained handshake failure.** From the code, Fable found none
of the 3d-iii driver changes a plausible cause: `recvWithin` can add
at most one 20 ms turn of latency, and the receive buffer, the empty
application hook and the 10 s default are inert for runs 1-12. Its
candidates are older: the fixed waits at start-up (the port, 5 s; the
run's 10 s, Python's start included; aioquic's 5 s wait_connected;
`finish`'s 5 s), or, less likely, the loop's datagram-then-deadline
order meeting aioquic's close. Every run's failure now carries aioquic's
report (its handshake outcome, error and the rest, less the parameters),
so a recurrence names its cause.

## Fable's audit of part 3d (2026-12-16)

Fable audited part 3d as a whole, from its plan (`332c0a2`) to
`23389bb` (`~/src/quic-survey/fable-step3d-audit.md`). It re-ran the
shell and core suites and a fresh 2,000-scenario survey of the ngtcp2
differential.

**What 3d establishes.** Fable's verdict is that 3d established what it
set out to:
- **Receiving:** the receive side of streams and flow control agrees
  with ngtcp2 packet by packet, on 2,000 random scenarios a run. This
  covers R1-R9, R14, R15, R20 and the error table of RFC 9000 Sections
  4 and 19, and every disagreement is a named one.
- **Real traffic:** traffic between two shells, and against aioquic in
  both roles, stays within the limits each side sent. Final sizes are
  exact, nothing is sent after a reset, and each BLOCKED value is a
  limit the receiver sent.
- **Our sending:** two independent receivers read it exactly.
- **Faults found:** one in the core (`6a74321`) and one in the driver
  (the datagram lost under `timeout`).
- **Hidden defects:** none of the known differences or the 3d-iii
  departures hides one of ours.
- **The core change** is strictly tighter than before, with no
  departure from the RFC.

Its findings were 5 Medium and 7 Low, with no High. All are taken
except M4, which is left for step 7.

**The core: both rules at once (L1).** A frame past a final size and a
window is now FLOW_CONTROL_ERROR: 4.1's MUST before 4.5's SHOULD (R6,
amended).
- **The stream's window:** `recvData` and `recvReset` check it first.
- **The connection's window:** a frame the stream refuses for its final
  size is still judged against it (`streamData`, `streamReset`), except
  an empty frame without a fin, which moves nothing (R7).
- **Tests and mutants:** new unit and connection tests pin the order,
  and five mutants guard it, all caught.
- **What the differential then showed:**
  - known difference 5 is gone;
  - ngtcp2 checks the final size first for RESET_STREAM, though the
    windows first for STREAM, so a RESET_STREAM at another final size
    and past a window is a new known difference, 8. It is one rule for
    both frames in ours, by decision.

**The differential (M2, M3).**
- **M2, final sizes:** a final-size breach is now compared.
  - A target names a stream with its final size known (`EndedStream`).
  - A scenario class is well-behaved until one last packet breaks a
    final size.
  - Scenarios closing FINAL_SIZE_ERROR rose from 5 in 2,000 to about 3%,
    and a floor of 1.5% holds them there.
  - This found known difference 9: ngtcp2 frees a stream mid-packet once
    both its parts are done and ignores later frames on it, while ours
    holds the stream until the application releases it and keeps 4.5's
    "even after a stream is closed".
  - It also found a fault in the matcher: "held before the packet" was
    read before the packet's ACK, which can free a stream. It is now
    read after the ACK (`ssAckHeld`).
  - One more difference (ours freeing a unidirectional stream at its end
    and ignoring a later frame) was seen once before that fix. It was
    not seen again in 24,000 scenarios with its matcher off, so no
    matcher was kept for it. (Wrongly put down to that fix: it was a
    gap in known 4's matcher, found and pinned after Fable's review of
    these fixes, below.)
- **M3, refused frames:** a refused frame now goes alone in its packet,
  and known 2 accepts only ngtcp2's three codes for it. A MAX_STREAMS
  past 2^60 alone is agreement, with a test.
- **Expected-verdict tests:** known 8 and known 9 each have one. The old
  known-5 scenario now expects both sides to close FLOW_CONTROL_ERROR.

**CI (M1, M5).**
- **Flake checks:** `differential-ngtcp2` (the QUIC suite) and
  `differential-ngtcp2-tls` (key derivation) now run in every
  `nix flake check`. Both were built and passed in the sandbox.
- **The weekly job** also runs `scripts/differential-ngtcp2 --mutants`
  and `scripts/interop-aioquic --mutants`.
- **The acknowledgement allowance** in `unacknowledgedTheirs` is now the
  ACK timer plus the loop's longest turn, at least 40 ms. The run is
  labelled with that turn.
- **Logs on failure:** `nix flake check` keeps failed build directories
  (`--keep-failed`). A failing CI run uploads any interop logs under
  them as an artifact. That part runs only on GitHub and is untried
  until a run fails.

**The rest (L2-L7).**
- **L2:** `payload`, `kib`, `wrongEchoes` and `halfSteps` are one copy,
  in `test/StreamCheck.hs`, shared by the shell and interop suites. The
  peer script's `payload` names its twin.
- **L3:** `reordered` reads its bound from the deliveries; the harness
  now logs them (`delivered`). Every undecryptable copy must be one that
  arrived 127 or more behind the largest its receiver had been given,
  which a one-octet packet number cannot reach. Equality would need the
  sender's packet-number length, which the records do not hold: 8
  arrived out of reach and 2 were lost.
- **L4:** the wire check flags a MAX_STREAM_DATA, MAX_DATA or MAX_STREAMS
  below the sender's last for the same limit, with made-up records and
  a mutant.
- **L5:**
  - The driver flags a MAX_STREAM_DATA of ours on a stream once its fin
    or RESET_STREAM has reached us (R8), with a made-up record in run 13
    and a mutant.
  - A new run 18 has aioquic's client reset a stream after its fin was
    delivered. Our application is not told (R15), and the stream still
    comes back whole.
- **L6:** the 3d and 3d-ii plans' sentences about the refused frame and
  the receive buffer now say what was built.
- **L7:** `theirMissing`'s blind spot was already in its comment.

**For step 4's list** (added to the doc's two, `rAdvertised` and
resending a lost MAX_*):
- **Resends:** a resent MAX_DATA raises `cFlowAdvertised` in `settle`
  too, and a freed stream owes no STOP_SENDING.
- **The lossy link:** run 3d-i's eight tests on it, so that the wire
  check's two rules a retransmission can break stay honest: no STREAM
  after RESET_STREAM, and a RESET_STREAM's final size unchanged.
- **3d-iii's loss witnesses** change from "fails as loss" to "loss
  recovered, nothing stalled". `theirMissing` becomes a count of
  aioquic's retransmissions.
- **Packetisation:** `reordered`'s bound and Q9's interim limit of 1000
  packets move when it changes.
- **The "done" predicate** must not count a probe's packet number as
  unacknowledged once its payload is acknowledged under another number.

**For step 7's list:**
- M4: unidirectional streams, and our streams held back by a peer's
  count, against a real peer. HTTP/3's first three streams exercise
  both at once.
- The 3c audit's note on unread unidirectional data.
- R15 for an HTTP/3 request.

**After the fixes:**
- **Suites:** the core suite passes (288 tests), as do the shell suite
  (47), the whole ngtcp2 differential (24 QUIC tests and 2 TLS) and the
  interop suite (23, with run 18).
- **Repeated runs:** the random stream differential passed 8 runs in a
  row once its last matcher was in place. The whole interop suite
  passed 30 runs in a row.
- **Mutants**, all caught:
  - 5 new core ones;
  - `mutants-ngtcp2`'s 11;
  - the shell's `test/Harness.hs` mutants, 21, three of them updated
    for the reshaped lines;
  - `mutants-interop`'s 10.

### Fable's review of the audit's fixes (2026-12-16)

Fable reviewed `f78c7e3`: no High findings, two Medium, nine Low. Its
own runs agreed with ours, and its mutant counting a frame's whole end
in `beyond` was caught. All are taken.

**M2, the difference seen once.** The `ssAckHeld` fix could not have
explained it: a peer's unidirectional stream has no sending part for an
ACK to finish. Its frames, kept from the failing run, were rebuilt as a
scenario and it reproduced on `f78c7e3`:
- the peer sends a STREAM_DATA_BLOCKED on its unidirectional stream 2,
  then a packet of a RESET_STREAM at final size 0 and one octet of data
  at offset 0;
- ngtcp2 charged the STREAM_DATA_BLOCKED's offset as the stream's
  largest, so the reset is below it: FINAL_SIZE_ERROR, known 4;
- ours ignores the STREAM_DATA_BLOCKED (R5), takes the reset and frees
  the stream at once (R9), and so ignores the data after it;
- known 4's matcher asks that ours took the packet only if no later
  frame is one ours must reject, and counted the data as one.

The matcher now reads ours's held streams after each frame of the
packet (`ssPrefixHeld`, alongside `ssPrefixes`), and a frame on a stream
ours freed earlier in the packet is not one it must reject. The
scenario is an expected-verdict test (known 4). A failing random
scenario now prints the scenario itself, to replay with
`NGTCP2_STREAM_SCENARIO`. 24,000 scenarios after the changes: 1,136
disagreements, none unexplained.

**M1, known 9 held tighter.** Ours's code must be the one its own
windows call for (FLOW_CONTROL_ERROR if the frame is past one, else
FINAL_SIZE_ERROR), as known 8 asks. ngtcp2 must take the packet, or
there must be a later frame in it that ngtcp2 could close on: past its
limits, at odds with a final size, or a BLOCKED frame above what it
sent.

**The Lows:**
- **L1:** a second floor of 2% on both sides closing FINAL_SIZE_ERROR,
  and the first raised to 2%.
- **L2:** the generator resolves the frames against ours after the
  packet's ACK, as the matcher reads it.
- **L3:** the final-size class's last packet goes without its ACK three
  times in four, so the ACK does not free the stream it aims at.
  FINAL_SIZE_ERROR on both sides rose from about 3% to 4-5%.
- **L4:** R6 names the empty-frame exception.
- **L5:** the flake checks use `testTargets`.
- **L6:** a stream run whose acknowledgement allowance reaches 100 ms is
  classified as vacuous, and its label gives the allowance.
- **L7:** `mutants-interop` has R15's mutant: run 18 catches it.
- **L8:** known 2 accepts ngtcp2's two codes the generator can reach,
  0x03 and 0x04.
- **L9:** known 5 is marked retired in the list.

**One more gap, found while checking M1.** With L1's order undone at
the connection's window, the differential passed: the random scenarios
seldom put a STREAM frame past a final size and the connection's window
at once, though the core's unit tests caught it. An expected-verdict
test now does it (data past a fin, within the stream's window, one octet
past the connection's: both FLOW_CONTROL_ERROR). `mutants-ngtcp2` gains
L1 undone at each window, both caught.

**After these fixes:**
- the ngtcp2 differential passes (26 QUIC tests, 2 TLS), 7 runs in a
  row, and both flake checks build without the deprecation warning;
- the interop suite passes (23), with allowances of 40-57 ms;
- with `oursFreed` off, the new known-4 test fails as unexplained;
- mutants: `mutants-ngtcp2` 13 of 13, `mutants-interop`'s two in
  `Stream.hs` (R15's among them) 2 of 2.

**After the commit: CI and a larger survey.** CI's run of `aa60595`
failed on a random scenario (it printed the scenario, as M2 asked):
known 9's new condition on ngtcp2 missed a later frame naming a stream
past ngtcp2's count. A survey of 48,000 scenarios then found two more
matcher gaps: ngtcp2's known 9 closing at a STOP_SENDING on the
server's unopened stream, and a fin past a final size that took ngtcp2
past its lower connection window (FLOW_CONTROL_ERROR) while ours,
within its own, closed FINAL_SIZE_ERROR as R6 says (known 6's second
clause took only ours taking the frame). Neither was a difference of
ours. `theirsCould` now counts a stream past ngtcp2's count and a
stream of the server's, and known 6 takes ours's FINAL_SIZE_ERROR at a
frame at odds with a final size. Each scenario is an expected-verdict
test (30 in all). 96,000 scenarios afterwards: 4,509 disagreements,
none unexplained; `mutants-ngtcp2` 13 of 13.

## Step 4: loss recovery (plan, 2026-12-16; revised after Fable's two reviews)

RFC 9002 at the connection: RTT estimation, loss detection, the probe
timeout, retransmission, congestion control and pacing; the lossy link
Q18 asks for; then path MTU probing (Q12). Fable reviewed the first
draft (`~/src/quic-survey/fable-step4-plan-review.md`: 4 errors, 8
concerns, 13 gaps, 10 suggestions); the decisions it left were surveyed
across nine stacks and decided by the user (both at the end). Fable then
re-reviewed the revision (`fable-step4-plan-rereview.md`: 3 errors, 8
concerns, 11 gaps, 7 suggestions), and the user accepted its seven
recommendations. This text is the plan as revised; "(F n)" marks a
change from the first review's finding n, "(R x)" from the re-review's
finding x (E errors, C concerns, G gaps, S suggestions).

### What is decided already

- **Q11:** RFC 9002 as written: initial RTT 333 ms (`csInitialRtt`,
  kInitialRtt; tests that shorten it keep their meaning only until the
  first sample, F20), the initial window (Section 7.2: ten times the
  datagram size, "while limiting the window to the larger of 14,720
  bytes or twice the maximum datagram size"), packet threshold 3, time
  threshold 9/8, persistent congestion. PTO backoff doubles with no cap.
- **Pacing from the start:** rate 1.25 x cwnd / smoothed RTT; a burst of
  2 ms at the rate, never below the initial window in octets (14,720 at
  1200 octets, 13 packets; 14,520 at 1452) and never above 256 packets
  (F7, R S2). Packets of
  ACKs alone are not paced (Section 7.7: "packets containing only ACK
  frames SHOULD therefore not be paced").
- **Optimistic ACKs:** packet numbers skipped at random, exponentially
  spaced (quinn's spacing); an ACK of a skipped number, or of one never
  sent (`AcknowledgedUnsent`, built), is PROTOCOL_VIOLATION.
- **Randomness** from the shell, never a seeded generator in the core
  ("Randomness", second review ERROR 5).
- **The `Congestion` interface:** a record of functions over a state
  (quinn's `Controller`), so CUBIC drops in later; NewReno now.
- **Probes:** two datagrams on a PTO when the amplification limit
  allows, else one; while the limit blocks a server, no PTO.
- **R13, retransmission from state:** a lost packet's `Carried` records
  are re-emitted from the current state: ranges while their part is not
  reset and the range not acknowledged; RESET_STREAM until
  acknowledged; STOP_SENDING while owed (never for a freed stream, the
  3c audit's finding 4); MAX_DATA, MAX_STREAM_DATA (while the final size
  is unknown, R8) and MAX_STREAMS at the newest limit; a BLOCKED frame
  while still blocked at the same limit; HANDSHAKE_DONE until
  acknowledged.
- **Not supported:** ECN, ACK_FREQUENCY.
- **The lossy link runs the real shells** (part 3.3, the user's
  decision): AWS-LC on both sides. The 2026-12-03 choice (A)'s "scripted
  null TLS is for step 4's lossy simulator" and the 0x016d note are
  superseded.

### The survey (`~/src/quic-survey/`, 2026-12-16)

Two passes over quinn, ngtcp2, neqo, quiche, quic-go, msquic, s2n-quic,
picoquic and lsquic, the second for the decisions below. What bears on
the plan:
- **Retransmission from state** everywhere. CRYPTO: quinn keeps each
  packet's octets; neqo and ngtcp2 keep a send buffer per level with
  `(offset, length)` records, as we will.
- **Lost packets' records:** kept by most (ngtcp2 3 x PTO, at most 256;
  neqo one PTO; msquic two; picoquic 1 s), and a late ACK still marks
  their stream and CRYPTO data acknowledged (ngtcp2, neqo, msquic,
  picoquic). Most also undo a spurious congestion response. quinn and
  s2n-quic keep nothing.
- **Persistent congestion:** no stack does it across spaces; all gate on
  the first RTT sample, ngtcp2 also on confirmation; ngtcp2 and s2n-quic
  reset the RTT estimate.
- **Probes:** neqo, msquic and quic-go do not pace them; quinn, ngtcp2
  and s2n-quic do (quinn `connection/mod.rs:636`: "Loss probes should be
  subject to pacing"; the first survey had quinn on the other side, R G8). ngtcp2 and neqo probe every space with data in
  flight (a server's Initial and Handshake together); five stacks probe
  only the space that fired. Content: new data, else the oldest
  packet's records, else a PING.
- **The early resend** on a duplicate Initial: ngtcp2 and neqo once a
  connection, picoquic each duplicate; the rest never.
- **Skipping:** nearly all skip, mostly in the application space, most
  remembering only the last number; ngtcp2 keeps each as an entry with a
  lost record's lifetime. All but quic-go let skips count in the
  packet threshold.
- **The pacer:** before a sample, the initial RTT; below 1-2 ms msquic,
  s2n-quic and picoquic turn pacing off; bursts are about 10 packets.
- **A count backstop:** only quic-go (20,000 tracked packets: ACKs and
  probes only; 25,000: nothing).
- **PTO-based timers** (idle floor, closing, old keys): six stacks use
  the PTO without backoff.
- **Path MTU:** probes capped by the peer's max_udp_payload_size, a size
  failed after 3 lost probes, probe loss outside congestion control;
  most search, ngtcp2 uses a list; only s2n-quic recalculates the
  initial window (Section 7.2's SHOULD).
- **Lossy tests:** neqo (1% and 10% loss, 0-50 ms delay, 0-10 ms
  jitter, tail-drop links; random seeds logged and replayable), picoquic
  (burst loss, fixed seeds, completion bounded in simulated time).
- **No stack runs Appendix A beside its recovery.**
- **Known faults:** quiche's CVE-2025-4820 and CVE-2025-4821; quic-go's
  CVE-2025-29785 (found by a randomized sent-packet test).

### Parts, each committed when its tests and mutants pass

**4a. RTT, loss detection and the probe timeout,** in three commits
(R S1): **4a-i** `Recovery.hs` (RTT, loss detection, the PTO and its
probes, the one timer), `spLost`, `inFlight`, the new forgettable rule,
`largest_acked` from the frame, the PTO in the waits with the tests it
moves, and the oracle in the core's tests; **4a-ii** skipped numbers
with `Entropy`, the PING once a round trip, and Retry; **4a-iii** the
oracle beside each shell. Each builds and passes on its own; 4a-ii and
4a-iii can swap. `Recovery.hs`, pure:
per connection the RTT, `pto_count`, the congestion and pacer state
(4c); per space `loss_time`, `time_of_last_ack_eliciting_packet` and
`largest_acked`; the sent records stay in `Space` (`spSent`, and a new
`spLost`) (F28).
- **Sent records** gain their size and `inFlight = eliciting || padded`
  (F4). `packet` writes the record before `datagram` pads, and `pad`
  pads the datagram's last packet, so `datagram` patches that packet's
  record (size, `inFlight`) after `pad`; the oracle's sent event comes
  from there (R C5).
- **The forgettable rule changes in 4a-i** (R C4): `spForgettable`
  holds exactly the packets not in flight, the newest 1000, a cap that
  is permanent: the window never bounds ACK-only packets (Section 7:
  they "do not count toward bytes in flight and are not congestion
  controlled") (F3). An in-flight CRYPTO or control packet is never
  forgotten, or its bytes would leave flight by no event. The
  `SpaceTests` case of 1500 packets moves here.
- **RTT (Section 5):** a sample only when the largest acknowledged is
  newly acknowledged and some newly acknowledged packet is
  ack-eliciting; ack_delay subtracted when plausible ("MUST NOT subtract
  the acknowledgment delay from the RTT sample if the resulting value is
  smaller than the min_rtt"), capped at the peer's max_ack_delay only
  after confirmation, as A.7 (F2); not ignored for Initial ACKs (the
  MAY not taken, so A.7 is the oracle unchanged). Not taken either, and
  cited for duvet: ignoring a sample that the delay would take below
  `min_rtt` before confirmation (Section 5.3's MAY; A.7 uses the
  unadjusted sample) (R G5). An ACK in a replayed buffered packet uses
  its arrival time (F16).
- **Largest acknowledged from the frame** (R E2): the per-space
  `largest_acked` is the maximum with the ACK's Largest Acknowledged
  field, as A.7, even when that packet's record is gone (a forgotten
  ACK-only packet, Q9's case) or in `spLost`. "Newly acknowledged",
  for the RTT sample and the controller, means a record found in
  `spSent` only: a packet in `spLost` was removed from A.10's
  `sent_packets`, so its late ACK gives no sample and no
  `OnPacketAcked`; only its `Carried` records act.
- **Loss detection (Section 6.1):** packet threshold counted in packet
  numbers, as A.10 (skips count; F9); time threshold; the loss time per
  space. **A packet declared lost moves to `spLost`**, its bytes leave
  in flight, and an ACK reaching it still acts on its records (RFC 9000
  Section 13.3: "A sender SHOULD avoid retransmitting information from
  packets once they are acknowledged. This includes packets that are
  acknowledged after being declared lost"). Kept until 3 x PTO after
  the loss, at most the newest 256 (ngtcp2's); no congestion undo (F1,
  F5). **The lifetimes' PTO** (lost records, skipped numbers) is one
  value for all spaces: smoothed_rtt + max(4 x rttvar, kGranularity) +
  max_ack_delay, without backoff, as Section 7.6.1 includes
  max_ack_delay "irrespective of the packet number spaces"; otherwise
  on the harness a pre-confirmation PTO of 1 ms would forget a 1-RTT
  record before the peer's 20 ms ACK timer (R C3). Loss is never
  ignored (Section 7.4's MAY not taken, so its MUST NOT holds; R G5).
- **Why the suite passes in 4a with nothing resent** (R S4): the
  reordering tests (`reverseEach 64`) declare loss from the first run,
  but the harness delivers the most complete ACK first in the next
  batch (an ACK at once on reordering), so at most a batch's last packet
  per direction is declared lost, its late ACK comes within two batches
  or at the 20 ms timer, and neither the 256 nor the lifetime is
  reached. A test pins the failure that would follow an early eviction:
  a `Timeout` past the lifetime before the late ACK, and the stream
  never ends. "Declared lost, later acknowledged, nothing resent twice"
  is 4b's test as much as 4a's.
- **PTO (Section 6.2):** the earlier of Initial and Handshake, none for
  application data before confirmation; `pto_count` reset on an ACK
  except at a client in Initial, and to 0 when a space is discarded
  (A.11, F14), increased once per expiry, not per space (R G11); off
  while the amplification limit blocks a server, "blocks" judged per
  probe: armed when the allowance can carry a probe for the PTO's space
  (1200 for an Initial, a header, a PING and the tag otherwise), so a
  server with 600 octets of allowance and Handshake data in flight still
  probes (R G9); when a datagram unblocks it, the passed timer fires in
  the step that takes `DatagramArrived` (A.6, F8b); a client's
  anti-deadlock timer, whose probe is a Handshake packet if it has
  Handshake keys, else an Initial in a datagram padded to 1200 (Section
  6.2.2.1's MUSTs; R G2);
  a space's state dropped with its keys (Section 6.4). Loss and PTO
  timers are off in closing and draining (RFC 9000 Section 13.3:
  connection close signals "are not sent again when packet loss is
  detected"; F21).
- **One timer, two actions (F23):** `Recovery.hs` exports its own
  deadline (the earliest loss time, else the PTO, as A.8). `expire`
  declares losses before the input is applied; `send` sends a probe
  after it.
- **Probes:** one or two datagrams, each coalescing a probe for every
  space with data in flight (Section 6.2.4: "up to two full-sized
  datagrams ... to transmit data from multiple packet number spaces";
  a server's Initial and Handshake together; R G11), not paced and not
  held by the window. Every probe packet is ack-eliciting ("All probe
  packets sent on a PTO MUST be ack-eliciting"): in 4a it carries what
  is owed that is ack-eliciting, with a PING added when nothing owed is
  (R G3); 4b fills it.
- **The PTO everywhere:** `pto` reads the estimate. Closing and
  draining, the idle floor and key update's waits use the PTO without
  backoff (F25). The tests these move are named and updated in 4a-i
  (F20, R G1): `ClosingTests`, `ConnectionTests`, `KeyUpdateTests`, the
  shell's `HandshakeTests`, `ClosingShellTests`, `KeyUpdateShellTests`,
  `ShellTests`, the interop runs, and the ngtcp2 connection
  differential (`ConnDiff.hs`), whose key-update expectations ("within
  a PTO", "three PTOs after") are re-derived: there our PTO goes from
  about 1 s to about 26 ms. On the harness (`csInitialRtt` 10 ms) 3 x
  PTO goes from 165 ms (90 ms before confirmation) to 78 ms (3 ms
  before) after a 0 ns sample.
- **Skipped packet numbers:** in the application space; every skipped
  number remembered (a `Set`) until ACKs pass it or 3 x PTO; an ACK
  range covering one is PROTOCOL_VIOLATION (F9). Forgetting one once
  an ACK passes it is safe only because there is no congestion undo: a
  receiver that acknowledges past the skip and later covers it gains
  only the packets inside the threshold, already declared lost. **If a
  congestion undo on late ACKs is ever added, skipped numbers must be
  kept 3 x PTO after being passed** (R C7). A skip is scheduled
  only when entropy is at hand: the core never waits for it, and with
  none it does not skip (F11). `csSkipPacketNumbers` is test-only, as
  `csFlightCap` (F33).
- **A PING when only ACKs go out,** once a round trip (RFC 9000 Section
  13.2.4).
- **Retry** (client): recovery reset, in-flight records dropped, timers
  and `pto_count` reset (Section 6.3: "Clients that receive a Retry
  packet reset congestion control and loss recovery state, including
  resetting any pending timers"); the Retry round trip **replaces the
  initial RTT** (Section 6.3: "The client MAY use this value in place of
  its default for the initial RTT estimate"): A.4 re-run with it, not a
  sample, so `min_rtt` and the first sample stay unset (F13, R E1).
- **The oracle (F26, F27):** RFC 9002 A.4-A.11 and B.3-B.8
  transliterated in the test suite with A.1's names, fed events (sent,
  datagram received, ACK received with the application-limited verdict,
  timeout, space discarded, confirmed, Handshake keys, the peer's
  max_ack_delay at `TlsDone`, Retry received) and compared after each
  on the RTT variables, `loss_time`, `time_of_last_ack_eliciting_packet`
  and `largest_acked_packet` per space, `pto_count`, the timer and its
  mode, the newly declared lost set and bytes in flight; 4c adds the
  window, ssthresh and the recovery start (R G6). The model's timeout
  runs only when its own timer is at or before now: the harness's
  `Timeout` comes at the minimum of every deadline. Its sentinels are
  `Maybe`, not the pseudocode's zeros (R C8). B.5's
  `IsAppOrFlowControlLimited` is our verdict, fed in, so the branch is
  compared and the predicate is not; B.7 never runs (no ECN).
  Where Appendix A differs from the body or from us, the model follows
  the appendix and the comparison abstracts: probes (A.9 probes one
  space; compared is the timer's firing, its space and `pto_count`),
  lost records (compared as "newly declared"), skipped numbers (counted
  as numbers, as A.10), PMTU probes (outside the lost set compared). Not
  covered, so pinned by their own tests: persistent congestion, probe
  content, pacing, application-limited growth. It runs in the core's
  tests under random event sequences, and beside each shell in the
  harness, fed from `record`'s read-back through one `connRecovery`
  accessor.
- Unit tests for each MUST; mutants for every check.

**4b. Retransmission.**
- **CRYPTO as a `Stream.Send` per level** (F29): octets from TLS kept
  until acknowledged, `CarriedCrypto level offset length` records,
  acknowledged by `sendAcked`, re-emitted by one `sendSlice` that
  streams share. It replaces `cClientHello`, `cryptoQueue`,
  `cryptoNextFrame` and `cryptoResend`; a Retry rebuilds the Initial
  level's part at offset 0.
- **Re-emission** of every `Carried` kind by R13 from `spLost`; a record
  naming a freed stream is ignored; a range a late ACK acknowledged is
  skipped. The resent MAX_DATA raises `cFlowAdvertised` in `settle`. A
  lost range goes before the stream's new data (RFC 9000 Section 13.3:
  "Endpoints SHOULD prioritize retransmission of data over sending new
  data"); across streams the scheduler decides; a test that stream A's
  lost range precedes A's new data (R G4).
- **Probe content:** new data, else the oldest in-flight packet's
  records (taken, so not sent twice), else a PING (Section 6.2.4).
- **The early resend** on a duplicate client Initial: unacknowledged
  CRYPTO at once, within the limit, **once a connection** (Section
  6.2.3: "Doing so at most once for each connection is adequate"); a
  test that the second duplicate draws nothing early (F15).
- **`Probe n` and `ProbeAcked n`:** the application's PING carries a
  number; its acknowledgement is reported; if its packet is lost, a PING
  with the same number goes again (`CarriedPing n`) (F34). `ProbeAcked
  n` is reported once, at the first acknowledgement of either packet;
  the number is echoed, not checked (R G7).

**4c. Congestion control and pacing.**
- **`Congestion`:** on sent, on acknowledged (with application-limited,
  Section 7.8 and B.5's `IsAppOrFlowControlLimited`; F17), on congestion
  event, on persistent congestion, the window. NewReno as Section 7
  (slow start, recovery period, congestion avoidance, minimum window of
  two datagrams); probes not blocked but counted (Section 7.5). Not
  taken: sending one packet on entering recovery (Section 7's "unless"
  and B.6's `MaybeSendOnePacket`), cited for duvet (R G5). On a link of
  no delay every packet of a flush is sent at the recovery start, so
  the recovery period never ends within it and the window does not
  regrow after a loss; window growth after loss is tested on 4d's event
  queue with delay (R C8).
- **Persistent congestion** in the application space only (the MAY:
  "MAY use state for just the packet number space that was
  acknowledged"; Appendix B.8 is per space and the oracle cannot check
  more), gated on the first RTT sample and on confirmation; then
  `min_rtt` reset to the newest sample (Section 5.2: "Endpoints SHOULD
  set the min_rtt to the newest RTT sample after persistent congestion
  is established"). Pinned by Section 7.6.3's example as a table test,
  each condition a mutant (F6).
- **The brakes on `datagram`** (F22): its budget is the least of the
  datagram size, the amplification allowance, the window's room and the
  pacer's tokens; ACK-only packets ignore the last two, never the
  allowance; PTO probes ignore the window and the pacer; a packet is
  checked against the window's room before it is built.
- **A count backstop** (F12, R C1, R C2), beside the window, of which it
  is the count analogue: at 20,000 in-flight records across the spaces,
  nothing ack-eliciting goes but probes; ACKs always go (RFC 9000
  Section 13.2.1's MUST). One tier: quic-go's second (25,000, nothing)
  cannot be reached here, since past the first only ACK-only packets
  (capped at 1000) and probes add records. A test-only knob
  (`csRecordCap`, as `csFlightCap`) lets a test reach it. It is a
  throughput ceiling too: 20,000 x 1452 octets is 29 MB in flight,
  about 2.3 Gbit/s at 100 ms. In 4c, not 4b, because it can hold the
  packet carrying a raised MAX_STREAM_DATA, which `rAdvertised` must
  then cover (R20).
- **The pacer:** quinn's token bucket in `Word64` nanoseconds, waiting
  for a whole burst's tokens; its next send time in the `Deadline`.
  Before the first sample it paces from the initial RTT; with a smoothed
  RTT under 1 ms it does not pace (F7; msquic's, s2n-quic's and
  picoquic's rule; the harness's clock stands still, so its RTT is 0).
  **Bursts are still limited then** (R C6; Section 7.7: "Senders MUST
  either use pacing or limit such bursts"): at most one burst (the
  initial window's octets) per step, the rest after a 1 ms `Deadline`.
  For Q19's pacing on/off comparison this means loopback runs are the
  pacer-off case both times; it needs a delay of 1 ms or more (netem) to
  mean anything.
- **`rAdvertised` (the 3d-ii review's M4):** a stream's limit raised but
  not yet sent is not held against the peer; the test (credit due, no
  packet built, a frame past the old limit is FLOW_CONTROL_ERROR) runs
  under a window hold, a pacer hold and a backstop hold (F30, R C2).

**4d. The lossy link.**
- **First commit: an event queue** in `test/Harness.hs` (F10): datagrams
  in flight as (deliver-at, destination, datagram), merged with both
  sides' deadlines, the clock moving to the earliest event. Events due
  at one time are kept in insertion order (a (time, sequence) key), and
  `fOrder` is applied to the set due at the current time, so a link of
  no delay and no loss reproduces today's batches exactly and the
  `reordered` test's `reverseEach 64` keeps its meaning; every existing
  test passes on it unchanged. `fBound` counts deliveries, not the
  pacer's wake-ups, or becomes a bound on simulated time (R S3).
- **Then the faults, seeded:** loss at 0%, 1% and up to 10%, in bursts
  of at most 3 datagrams (picoquic's); delay 0-50 ms with jitter of
  0-10 ms, which reorders; duplication; a bandwidth limit with a
  tail-drop queue of a few bandwidth-delay products (neqo's ranges). The
  seed is printed on failure and replayed with `HYPERDRIVE_LINK_SEED`.
  `nix flake check` runs a fixed list of seeds; the weekly job runs
  random ones.
- **Properties** (Q18): every stream's data arrives exactly once and in
  order; neither side exceeds a limit the other sent (the harness's
  check); a server never sends past three times what it received before
  validation; and every scenario completes, all its data delivered,
  **before the idle timeout and the handshake deadline**, and within k
  x its lossless simulated time plus m x PTO_max, where PTO_max is
  computed before the run from the link's parameters ((delay + jitter)
  x 3 + 25 ms, doubled at most n times, n fixed per loss rate) (R E3).
  A run that ends by a timeout is a failure with its seed printed; with
  the harness's 10 ms initial RTT the handshake deadline is out of reach
  at 10% loss, so no legitimate ending is excluded. k, m and n are fixed
  in 4d from the lossless runs.
- **The handshake cases left to step 4:** each first flight lost; the
  client's ACK lost while the server is held by the limit; the server
  on its timers alone.
- **3d-i's eight tests** on the lossy link, with the wire rules (no
  STREAM after RESET_STREAM, a RESET_STREAM's final size unchanged).
- **The oracle beside each shell** (4a's), fed from the harness.
- **aioquic:** the driver drops chosen datagrams (seeded), each way
  (R S6). Dropped incoming: `theirMissing` equals the number dropped,
  and aioquic's `packets-lost` is at least the ack-eliciting ones among
  them (F31). Dropped outgoing: the witness is ours, the "done"
  predicate: nothing owed (every dropped packet's records re-sent and
  acknowledged under new numbers), not every number acknowledged; an
  unacknowledged PING-only packet of ours is not a loss. The ACK Delay check of
  3.4's G4: ours as aioquic's qlog decodes it within the driver's
  measured delay, and aioquic's as we decode it within what the driver
  saw (F19).
- **ngtcp2:** a timerless case: a peer ACK with a gap of three declares
  the gap lost, and each server's next packet carries the lost frames
  (a range, MAX_STREAM_DATA at the newest limit, HANDSHAKE_DONE,
  RESET_STREAM); both acknowledge the retransmission. Expected
  differences: probe content, ngtcp2's lost-record lifetime, its skips,
  its frame order (F32). `ConnDiff`'s key-update expectations are
  re-derived in 4a-i (R G1).

**4e. Path MTU probing (Q12).** After confirmation, probes of the fixed
list (1472 over IPv4, 1452 over IPv6), largest first, each at the
smaller of its size and **the peer's max_udp_payload_size** (RFC 9000
Section 18.2: it "does act as an additional constraint on datagram
size"; ngtcp2's rule; a peer advertising 1350 gets a 1350 probe and no
1452, R G10c), each a PING with PADDING marked as a probe. A probe acknowledged raises the path's datagram
size; a size fails after 3 lost probes, or at once when the socket
refuses it (`SendFailed`, which un-records the probe: neither lost nor
in flight; F24). A lost probe is no congestion signal (RFC 9000 Section
14.4) and not counted toward persistent congestion, but its bytes leave
in flight. Unlike a PTO probe it is held by the window and the pacer
(RFC 9000 Section 14.4: "PMTU probes consume congestion window") (R
G10a, b). At a new size, the initial and
minimum windows are recalculated (Section 7.2's SHOULD), the window
raised to the new initial one if it is still at the old, and the
pacer's burst follows (F18). `maxDatagram` becomes the path's size, and
the Initial's 1200 (padding and the `initialCrypto` budget) a separate
constant the tests name; the harness's "no datagram past 1200" becomes
"past the path's size" (R G10d). The lossy link gains an MTU. 4e comes
after 4c, whose windows it recalculates. `IP_PMTUDISC_PROBE` on the socket is step 6's.

### What changes from step 3

- `pto` from the estimate, and every test of closing, draining, the idle
  floor and key update's waits, and `ConnDiff`'s expectations (4a-i,
  F20, R G1).
- `spForgettable` for packets not in flight only (4a-i, R C4). Q9's row
  "sent packets tracked" and the 3c audit's interim note now point here:
  the permanent 1000 for packets not in flight, the window and the count
  backstop for the rest (R S7).
- `maxDatagram` 1200 and the "no datagram past 1200" invariant (4e).
- The interop runs' loss witnesses and "done" predicate (4d).
- `reordered`'s bound and undecryptable count, re-pinned in 4b (when
  retransmissions interleave) and 4c (when the window shapes bursts),
  not 4a (R S5).
- The handshake deadline's note that a client is not held to
  HANDSHAKE_DONE "which nothing retransmits before step 4": kept (the
  deadline is a total; HANDSHAKE_DONE is now resent).

### Interface (public types)

- `Entropy ByteString`, `entropyWanted` (a hint; the core never waits),
  and the first entropy in `NewConn` and `ClientStart`, as
  `docs/quic-interface.hs` has.
- `Probe Word64` and `ProbeAcked Word64` (4b).
- `ConnSettings`: `csPacing :: Bool` (Q19 compares with pacing on and
  off), `csCongestion` (NewReno only); `csSkipPacketNumbers` and
  `csRecordCap` test-only.
- `SendFailed` with 4e; `Sent n` (datagrams the socket did not take,
  counted lost without a congestion response) with the driver in step 6.

### Decided by the user (2026-12-16)

After Fable's review and the second survey, every recommendation was
accepted:
1. Lost packets' records kept for 3 x PTO, at most 256, a late ACK
   acting on them; no congestion undo (recorded for later, measured).
2. Persistent congestion in the application space only, gated on the
   first sample and confirmation, `min_rtt` reset after.
3. Skipped numbers in the application space, all remembered until passed
   or 3 x PTO, counted in the threshold; the setting test-only.
4. Probes not paced; ACK-only packets not paced.
5. Probes in every space with data in flight.
6. The early resend once a connection.
7. The pacer from the initial RTT before a sample, off below 1 ms.
8. Bursts by Q11's rule, worded as the initial window.
9. A count backstop (amended after the re-review: one tier, in 4c).
10. The idle floor, closing and key update's waits on the PTO without
    backoff; old keys still 3 x PTO (part 6).
11. Path MTU: Q12's list, capped by the peer's max_udp_payload_size, 3
    losses fail a size, no congestion response to a probe's loss, the
    windows recalculated at a new size.
12. The lossy link: neqo's ranges with picoquic's bursts of up to 3, a
    bound on simulated completion time, fixed seeds on every push and
    random seeds weekly, each printed for replay.
13. `Probe n` re-sent with the same number when its packet is lost.

Also settled with the plan: the order 4a-4e; the interface above;
path MTU's core half in step 4 and the socket's in step 6.

After Fable's re-review, the user accepted its seven recommendations
(2026-12-16):
1. The Retry round trip replaces the initial RTT; it is not a sample.
2. The count backstop: one tier at 20,000 in-flight records, in 4c
   beside the window, with a test-only knob.
3. The lifetimes of lost records and skipped numbers: 3 x the PTO with
   max_ack_delay, one value for all spaces, without backoff.
4. With pacing off below 1 ms, at most one burst a step.
5. 4d's bound: completion before the idle timeout and the handshake
   deadline, within k x the lossless time plus m x a PTO_max computed
   from the link's parameters.
6. 4a in three commits (4a-i, 4a-ii, 4a-iii).
7. 4e's probes at the smaller of the list's size and the peer's
   max_udp_payload_size.

### Decided by the user for 4a-ii (2026-12-17)

1. **The PING with ACKs goes after a count, not a time:** after 19
   ACK-only 1-RTT packets in a row, the next carries a PING (quic-go's
   19; quiche's 24). The plan's "once a round trip" is RFC 9000 Section
   13.2.4's example, and timed that way two otherwise idle endpoints
   would PING each other without end (each PING draws an ACK, which
   carries a PING of its own), and the idle timeout would never come.
   A count cannot: one PING draws one ACK.
2. **The shell's entropy is AWS-LC's `RAND_bytes`,** bound in
   hyperdrive-tls, with a hook in the shell's configuration so the test
   harness feeds a fixed, seeded sequence.
3. **Replayed buffered packets** (4a-i's "left for later") are fixed
   here: the step runs at the current time, and the packet carries its
   arrival time, for its ACK's RTT sample (F16) and for the ACK Delay we
   report (RFC 9000 Section 13.2.5: "endpoints SHOULD include buffering
   delays caused by unavailability of decryption keys").

### As built: part 4a-i, RTT, loss detection and the PTO (2026-12-17)

Built to the plan above, with the departures below. The core's suite
(hyperdrive-quic-tests), the shells' suite, the ngtcp2 differential (30
tests) and the interop suite (23 tests) pass.

**`Recovery.hs`** (new, pure): the RTT variables, `pto_count`, per space
`loss_time` and the time of the last ack-eliciting packet, and the
timer, changed event for event as Appendix A: `onPacketSent` (A.5),
`onDatagramReceived` (A.6), `onAckReceived` (A.7, A.10),
`onTimeout` (A.9), `onSpaceDiscarded` (A.11), over the sent records in
the spaces (`Space.Spaces`, which replaces `Conn`'s three fields).
Decided while building:
- **The timer is stored,** as A.8 sets it, not recomputed when read: the
  anti-deadlock timer counts from when it was set, and the oracle then
  compares it exactly. Confirmation and new keys do not set it again
  (A does not); confirmation always comes with a discard, which does.
- **A server held by the limit** is a flag set when the last setting
  found no room for the probe of the timer's space; A.6 acts on it.
- **Durations** are whole nanoseconds, each formula rounded down once
  (`(3 a + b) / 4`, `(7 a + b) / 8`, `9 a / 8`), saturating.
- **The ACK Delay** is decoded with the peer's ack_delay_exponent, 3
  until its parameters come.
- **The two MAYs of Section 5.3** (Initial ACKs' delay, a sample below
  min_rtt before confirmation) are not taken, noted in prose, not cited.

**`Space.hs`:** sent records carry their size and whether they are in
flight; counters of the octets and the ack-eliciting packets in flight;
`spLost`; `acknowledge` (the frame's Largest Acknowledged, newly
acknowledged and late records apart), `declareLost`, `pruneLost`,
`packetPadded`. Lost packets are kept only if they carried something: a
late ACK of one of ACKs alone acts on nothing. The sample padding of
RFC 9001 Section 5.4.2 is only ever added to packets of a PING or
HANDSHAKE_DONE (an ACK frame is at least 5 octets), which are
ack-eliciting, so "padded" is the datagram's padding.

**`Connection.hs`:** recovery's events at A's call points: sent after
`pad` (the last packet's record patched), each ACK frame, the timer in
`expire` (off from closing), `DatagramArrived`, `discardLevel`. Probes
are the first datagrams of `send`, filled with what is owed; a PING is
added only to a packet with nothing ack-eliciting, its octet reserved;
an Initial probe only where it may be padded (as Initial CRYPTO).
`pto` and the lost records' lifetime read the estimate. `connRecovery`,
`connSpaces` and `connIdleAt` are exported for the tests (`Deadline` is
now the earliest of the timers, so the idle tests read the idle timer).

**Tests the PTO moved (F20, R G1),** each for the reason given:
- `ConnectionTests.sendAcknowledged`: it acknowledged the last of 1300
  packets first, which now declares the rest lost, past the 256 kept;
  the 21st first instead, and the original order pins the eviction (a
  late ACK frees nothing, until 4b resends).
- `lifeRapidReset`'s churn: its MAX_STREAMS packets are in flight, so
  all 1101 are tracked; 4c's window and count backstop bound them, not
  the 1000 (R C4, R S7). Until 4c a peer that acknowledges nothing grows
  them, as the plan accepted.
- `SpaceTests.forgettableKept` rewritten for the new rule (2500
  packets, one padded); `lostKept` new.
- `ClosingTests`' idle tests read `connIdleAt`.
- `KeyUpdateTests`: `acked`'s ACK is a 10 ms sample, so three PTOs are
  165 ms there; 3072 stays for connections with no sample;
  `waitFromFirst` takes its second ACK 10 ms after its probe (three PTOs
  then 150 ms, all inside the wait); `oursCompleted` checks the
  deadline no later than the old keys' end (the probes' PTO is first).
- Shells: `ClosingShellTests` 78 ms (3 x 26 after the 0 ns samples, as
  the plan said); `stoppedClient` silences the client after its first
  flight and gives it a 5 s idle timeout: its PTO otherwise probes
  without end (no idle timeout, the backoff saturating at the clock's
  end).
- Interop: three PTOs from our connection's estimate at the end
  (`threePtoOf`), since closing and draining take no frames.
- `ConnDiff` unchanged: its known differences are matched by what
  happened, not by time, and it passes.

**New tests:** `RecoveryModel` (A.4-A.11 with A's names, sharing no
code with the core; its departures listed in its header) and
`RecoveryTests`: random sends, ACKs, timeouts, datagrams, discards,
confirmation and keys, compared after every event, with coverage
required (losses on an ACK and on the timer, PTO and anti-deadlock
probes, the limit, later samples); and ten connection tests (the limit
and A.6, the anti-deadlock probe and a Handshake ACK's validation, every
space probed, Application Data only once confirmed, backoff, closing,
the padded Initial in flight, the ACK Delay, the lost records'
lifetime). The shells' reordering runs pass with nothing resent, as R S4
predicted.

**Fable's review of the build** (`~/src/quic-survey/fable-step4a-i-review.md`:
no errors, 7 concerns, 10 gaps, 6 suggestions), and what was done:
- C1, fixed: the timer's time and mode were lazy, a thunk over the
  context whose `ctxCanProbe` holds the whole connection; a PTO fired in
  the step whose packet was the peer's close left it unread for the
  draining period. Forced where it is set; `noTimerThunk` walks the heap.
  (Its own scenario, an ACK and a close in one packet, cannot happen: a
  close stops the packet and its ACK's effect is dropped with it.)
- C2, fixed: a lower level's owed frames could fill a probe datagram
  and crowd out a higher level's probe. A lower level now leaves room
  for the probes of the higher ones (`probesCrowded`); and the probes
  owed go to 0 when a discard empties their levels.
- C3, C4, noted: probes still go after an ACK in the same step empties
  flight (A.9's order: the timer fires before the input), and
  `pto_count` grows at an expiry whose probe the limit stops (A.6's
  shape).
- C5, for 4c: `lifeRapidReset` pins unbounded in-flight records until
  the count backstop re-pins it. C6, noted: a lost record's lifetime is
  measured with the PTO when it is pruned, not when it was lost. C7, for
  4a-ii: replayed packets' steps also stretch RTT samples, not only
  losses.
- G1, fixed: the connection's ACK Delay wiring (`ackDelayWired`), with
  two mutants. The mutants it expected to survive: the equivalent one
  was removed, the confirmed client is now acknowledged in
  `appAfterConfirmed`, `ampBlocked` checks the padded octets in flight
  and leaves at least 600 octets in its partial case. A mutant on
  `sentUpTo`'s bound survived and was removed as equivalent: the
  largest acknowledged packet is never still among the sent ones (its
  ACK removed it, or it was lost or forgotten).
- The other gaps and suggestions (a past PTO deadline at the
  connection, an exported previous-keys deadline for `oursCompleted`,
  comments) are left for the next part's review.

**Mutants:** 80 new, all caught (appended to `hyperdrive-quic/mutants`), and 20 re-anchored
where the code they named changed (the four on what kept a packet from
being forgotten became one: a packet in flight never is).

**Left for later parts:** replayed buffered packets are stepped at
their arrival time, so what that step sends is stamped in the past and
its losses may be declared early by time (4a-ii, with Retry); the
anti-deadlock and probe content are pinned here, their retransmitted
content is 4b's.

### As built: part 4a-ii, skipped numbers, the PING with ACKs, Retry, replays (2026-12-17)

Built to the plan and the three decisions above. The core's suite (310
tests), the shells' (48), the ngtcp2 differential and the interop suite
(23) pass.

**Skipped packet numbers** (`Space.hs`, `drawSkip` in
`Connection.hs`): in the application space, quinn's spacing (the first
skip drawn in [0, 64), then [64, 128), [128, 256), ...), each drawn
from 64 bits of entropy when there are 8 octets at hand; with none,
nothing is skipped until they come (F11). A skip drawn late, after the
numbers sent have passed its range, is drawn from the next number on,
in the first range not passed. The number due is skipped as the
1-RTT packet after it is built, and stamped with its time (not on a
look that builds nothing: Fable's E1 below). Every skipped number is remembered until an ACK
passes it or its lifetime (the lost records', 3 x the PTO with
max_ack_delay) ends; an ACK range over one is PROTOCOL_VIOLATION (the
error is `AcknowledgedSkipped`). Skips count in the packet threshold,
as A.10's numbers do. `csSkipPacketNumbers` (default on) turns it off
for tests.

**Entropy:** `ncEntropy` and `clEntropy` give the first octets;
`entropyWanted` says how many more the core would like (16 kept, two
draws); the shell gives them with **`addEntropy`, a pure function, not
the `Entropy` input the interface had.** As an input, the top-up was a
step of its own before the step it was for, which ran the timers and
sent: interop run 7b's client, created 36 ms before the driver's first
turn with a 30 ms PTO, sent its two probes before the close that turn
asked for, where before the close came first (the close's own step
fired the PTO and then sent nothing but the close). `docs/quic-interface.hs`
follows. The shell's source is AWS-LC's `RAND_bytes`
(`Hyperdrive.TLS.QUIC.randomBytes`); the harness gives SplitMix64
sequences from `suSeed` (the server's, and the next for the client),
through `withEntropySource`.

**The PING with ACKs:** after 19 1-RTT packets of ACKs alone, the next
packet with an ACK is made ack-eliciting the way a probe is (a PING if
nothing owed is ack-eliciting, its octet kept); the count starts again
at any ack-eliciting 1-RTT packet.

**Retry:** the Initial space's records forgotten (`forgetSent`; packet
numbers go on), recovery started again with the round trip from the
earliest Initial sent to the Retry as its initial RTT (`newRecovery`:
not a sample), the probes owed dropped. The timer is set again by the
ClientHello sent once the new Initial keys come.

**Replays:** `PacketOpenedAt` carries a replayed packet's arrival time;
the shell steps it at the current time. The arrival is the packet's
receipt for the ACK it owes (so our ACK Delay counts the wait for
keys) and for its own ACK's RTT sample and loss detection; the rest of
the step (the idle timer, key update's timers, sending) is at the
step's time.

**Tests:** in `RecoveryTests`, "part 4a-ii": the draws and their
ranges, late entropy, skipping off, an ACK of a skipped number, one
passed and forgotten, its lifetime, skips in the packet threshold, the
PING after 19, Retry's reset, a replayed packet's sample and our ACK
Delay; the oracle gained a skip and a Retry (A.4 again with the
Retry's round trip), with coverage required for both. In the shells,
`skips`: 100 PINGs each way with seeded entropy, gaps in each side's
1-RTT numbers, the link clean.

**Fable's review of the build** (`~/src/quic-survey/fable-step4a-ii-review.md`:
one error, six concerns, six gaps, six suggestions), and what was done:
- E1, fixed: the skip was taken on every look at the application space,
  before its key was checked and before a packet was known to be built,
  so on the send loop's last, empty look; stamped then, a skip followed
  by an idle gap longer than its lifetime was forgotten before the
  packet after it went, and an ACK over it accepted. Now taken in the
  commit of the packet after it (`skipWhenSent`).
- C2, fixed: an ACK in a replayed packet of a packet sent after the
  replayed packet arrived (only a peer acknowledging what it cannot
  have received) gives no RTT sample: `since` would give 0 and pin
  min_rtt there (`noSampleFromFuture`).
- C3, fixed: Retry's RTT read lost records that cannot exist before a
  Retry.
- G1 to G3, tested: a skip drawn after its whole range was passed, an
  ACK below a skip keeping it, the Retry's round trip from the first
  Initial and the probes owed dropped with it; each with a mutant.
- C1, decided by the user on Fable's follow-up (2026-12-17): the
  Retry's round trip stays the initial RTT (a replacement, not a
  sample), floored at 10 ms: `rtt = max retryRttFloor (now - first
  Initial sent)`. Of eleven stacks only neqo (no floor) and quic-go (5
  ms, only before a PTO) take the MAY, both as a first sample; the
  others keep their initial RTT. A LAN Retry (0.3 ms) would give a 1.3
  ms PTO, under a loaded server's signing, and spurious Initial probes
  on nearly every such handshake; 10 ms gives a PTO of 30 ms or more,
  is the harness's initial RTT (a Retry changes no wait there), and no
  cap is needed (a slow path overestimates until the first sample).
- C4 (a skip of 0 at the ClientHello's time) went with E1; C5 (one
  top-up an entry, not per replay) and C6 (no shell mutant on the
  replay's arrival, which the harness's clock cannot tell from the
  step's) are noted. Its list for 4a-iii is kept for that part.

**Found by the interop runs after the review:** about one run in ten,
our server's Handshake packet could not be read back by the driver.
TLS's signing took some 26 ms inside the entry that took the
ClientHello, whose packets are all stamped with the entry's time, so
the 30 ms PTO had nearly passed when the flight left; the client's
next datagram found it passed, and the probe went in the step of that
datagram's Initial ACK, sealed with the Handshake keys that the
Finished behind it then discarded. Holding the probes back from a
DatagramArrived step alone did not cure it. Now **probes owed while a
datagram is taken in wait for the Timeout that follows the entry**:
on the receive path (a datagram, its packets, a Retry, and the TLS and
key answers they ask for) a PTO that fires leaves its probes owed,
nothing is sent, and the Deadline is now; other inputs send them at
once, as before. Everything waits with them, or what else is owed
takes their room (the unblocked allowance went to held Initial CRYPTO,
and no probe was left room). A PTO whose probes are owed does not fire
again (the timer, re-armed from the old sends, is often already past).
`probeSize` now covers what `packet` needs to build a probe (the
header, the PING's octet, 4 octets of frame room and the tag): short of
it, the room a lower level left for a higher level's probe was too
small to build one. Twenty interop runs then all passed.

**C1, built:** `retryRttFloor`, 10 ms, applied in `retry` and by the
oracle's Retry; `retryReset` pins a 2 ms Retry at 10 ms, and the shells'
`retries` the floor at the harness's 0 ns.

**Also:** `previousKeysDeadline` pins the previous keys' end as the
Deadline when it is the earliest timer: 4a-i loosened `oursCompleted`'s
check, and the part 6 mutant that drops it from the Deadline survived
until then. The shell's mutant on copying the plaintext out of the
receive buffer survives, but survived already before step 4 (checked at
30e3975): the core copies what it keeps, so the shell's copy is no
longer observable; left for the next audit.

**Mutants:** 35 new, all caught (appended to `hyperdrive-quic/mutants`), one in the shell's
`mutants` (the top-up), three of the shell's re-anchored on `admitted`'s
new argument.

### As built: part 4a-iii, RFC 9002 Appendix A beside each shell (2026-12-17)

**Decided by the user (2026-12-17): a step observer.** One shell call
takes many core steps (the datagram, each packet, TLS's answers, the
replays), and the order of ACKs, sends, discards and confirmation among
them changes what A.7 computes (a client's ACK before or after the
HANDSHAKE_DONE in the same packet is capped by max_ack_delay or not).
Fed per entry from the wire, the model would have to guess which
packets were opened, buffered or dropped, and in what order; so the
shell tells a test-only observer of every core step instead:
`withStepObserver` on the `ShellConfig` (`Observer`: the step's time,
input, the connection after it, its outputs), called in `stepCore`
before the outputs are performed, so nested steps come in the core's
order. Without one, a `Nothing` per step. Three read-only accessors in
the core for it: `connProbesOwed`, `connAllowance`, `connProbeSize`.

**The feeder** (`hyperdrive-quic-shell/test/RecoveryFeed.hs`) gives the
model A's events from what each step was given and sent, never from
loss recovery's own state, and compares after every step
(`RecoveryView`, now shared with the core's random comparison):
- the timer before the input, when the model's has passed and the
  connection is neither closing nor owed a PTO's probes (the core's
  rule; A's probes go at once);
- `DatagramArrived`: A.6, the allowance reckoned with the datagram;
- a packet opened: its ACK frames in order (A.7), at its arrival if
  replayed, the ACK Delay at the peer's exponent (Fable's list, 1);
- a Retry the core took (it asks for new Initial keys): A.4 again with
  the round trip from the first Initial, floored at 10 ms (2);
- the levels the step discarded, after the input and before the sends;
  a client's Initial after its first datagram with a Handshake packet,
  which can carry an Initial probe (found by `dueOnArrival`: applied
  before the sends, the model kept that probe in flight);
- each packet of each `Transmit`: level, number and size (header,
  payload, tag), ack-eliciting from its frames, in flight if
  ack-eliciting or padded (RFC 9002 Section 2), read from the frames, not
  the core's flag.
What A asks of the endpoint (role, confirmation, Handshake keys, the
peer's max_ack_delay) comes from the connection before the step for
the timer and the input, after it for the discards and sends. Whether a
probe fits is the core's judgement (`connProbeSize`, the probe's size
as after the step: it can be an octet off within a step whose packet
numbers lengthen, at a server within that octet of its limit) with the
allowance at that point of the step. Skips need no event (3); the harness's
entropy is untouched (5); C2's guard is now in the model itself, a
stated departure from A.7 (6). Comparison is per step, not per entry
(4). It stops at the first difference, and when the connection closes.

**Where it runs:** every harness test, through `linkProblems`
(`observed`, `watch`, `start`; the two `HandshakeTests` that build their
own links); and every aioquic interop run, with real clocks, through
`runProblems`, which also fails a run whose model compared nothing. The
model and the view are a public sublibrary of hyperdrive-quic,
`recovery-oracle` (test code; the flake builds each package from its own
directory, so the shell cannot reach the core's test directory).

**Tests** (`RecoveryShellTests`): a transfer reordered 64 deep (every
step compared, samples and losses on ACKs counted); the client's first
Initial held (its PTO fires); the server's flight 100 ms after the
client's PTO is due (fired in the datagram's step, the probes owed
until the Timeout, the timer already past again); the server's first
flight unanswered (its PTO probes Initial and Handshake); and a Timeout
the connection did not take as A would, handed to the feeder by hand:
the difference reported once. A deliberate fault (a padded Initial of ACKs
not in flight) was caught by every handshake test.

**The core's random comparison, made sound at the edge of time:** about
one run in 300 the generator's `ToTimer` carried the clock past 2^63
after many backoffs, where the core's times saturate and the model's
Integers do not (Fable's review of 4a-i, G9). The clock is now kept
below 2^62 ns, where no time plus RTTs saturates, and a timer at or
past the largest `Time` is compared as saturated (its space is then
the core's tie broken, and it never fires). 1500 runs passed after.

**Not reached beside the shells:** a client's Handshake ACK before
confirmation (the server discards its Handshake keys at confirmation,
so on a lossless link none comes; `ctxPeerValidated`'s mutant is the
core suite's); an ack_delay_exponent or max_ack_delay other than the
defaults (the harness and aioquic both use them); a replay's arrival
earlier than its step (the harness's clock; Fable's C6). Left out: the
mutant of the `inFlight` flag passed to `onPacketSent`, unreachable
beside the shells (a client sends nothing unpadded and not ack-eliciting
before its first Handshake ACK, where A.8's `now + duration` would
show it); the core's random comparison catches it. Also unreachable,
and handled: a packet the core opens and then refuses whole (an Initial
with an error after a valid ACK, a level discarded earlier in the
datagram) gives the model none of its ACKs.

**Fable's review of the build** (`~/src/quic-survey/fable-step4a-iii-review.md`:
one error in the tree, seven concerns, six gaps, five suggestions). The
feeder's order and environment were found faithful in every case
traced; its point was that the oracle checked what A computes and took
what A does from the connection. What was done:
- E1: an empty `mutants-new` staged in the index, removed.
- C1: a refused packet's ACKs are not given (above). C2, C4: the doc's
  wording (above). C3: the probes-owed gate is now a checked promise: a
  step not taking a datagram in leaves none owed. C5: our own packet
  that does not decode is its own problem. C6: A.6's firings counted.
  C7: the first step's environment is the connection's own.
- G1: after a PTO, the next step that sends has an ack-eliciting packet
  in every space with ack-eliciting packets in flight (RFC 9002 Section
  6.2.4, as the core's random comparison checks), an anti-deadlock
  probe at its level; the server's PTO with two spaces in flight is the
  test (`serverUnanswered`). G2: confirmed implies Handshake keys
  discarded; a server that opened a Handshake packet and a client that
  sent one, their Initial keys. G3: `probeRoom` in the core's tests: a
  server held by the limit given 3 octets at a time; every PTO armed
  fires with a Handshake probe (the mutant that shrank a probe's room by
  5 octets survived both suites before). G4: the Deadline no later than
  the model's timer when no probe is owed. G5: the view (both
  comparisons) holds the numbers still outstanding in flight per space,
  so which packets were declared lost is compared, not only their
  bytes (`spLost` keeps only records that carry something, so it is
  not the measure). G6: the A.6 server with a timer already past is
  4d's, with the other "not reached" cases.
- S1: the `cHandshakeAcked` mutant in the shell's list. S2: `diffView`
  names the fields that differ. S3: the module's header lists the
  connection's inputs. S4: the ceiling's comment. S5: an interop run
  that reaches confirmation must meet an RTT sample.

**Mutants:** 16 new in the shell's `mutants`, all caught: the observer's
call; the feeder's comparison, padding, Initial discard, probes-owed
gate, Retry and A.6; and the core's wiring, which the oracle beside the
shells now catches: the padded record, the Handshake keys in the
context, a PTO probing one space or none, the client's Handshake and
the server's Initial discards, an Initial ACK taken as validation, the
loss timer left out of the Deadline, the probes owed never counted
down. One in the core's (`probeSize`'s room). Two of the shell's
re-anchored (the wire check in `linkProblems`, the feeder's after its
rewrite); the shell's mutant 74 still survives, as before step 4.
Repeated runs: the core's random comparison 500 more times with the
outstanding numbers in its view, all passed.

### As built: part 4b-i, retransmission from state (2026-12-17)

4b is built in two commits, as 4a was: **4b-i** (this) CRYPTO as a
`Stream.Send` per level and every `Carried` kind owed again from state
when its packet is lost; **4b-ii** probe content, the early resend on a
duplicate Initial, and `Probe n`/`ProbeAcked n`.

**CRYPTO as a `Stream.Send` per level** (F29): `cCrypto` in the
connection (not in `Space`: `Stream` imports `Space`), TLS's octets
appended, taken by `cryptoFrames` (what was lost first, then new, as
many frames as fit), acknowledged by `sendAcked` through
`CarriedCrypto offset length` in the level's space, dropped with the
level. Its limit is 2^62 - 1, the largest offset a frame can carry
(`maxBound` overflowed `sendAvailable`'s Int and sent nothing). A Retry
restarts the Initial level's part at offset 0 (`sendRestart`: what was
sent and what was queued, nothing having been acknowledged), replacing
`cClientHello`, `cryptoQueue`, `cryptoResend`, `cryptoNextFrame` and
`cryptoUnsent`. `connCrypto` reads a level's part, for the tests.

**`Stream.Send` gains what is owed again:** `sLost`, ranges sent in
packets declared lost and not acknowledged since, and `sFinLost`.
`sendLost` adds a range less what is acknowledged (`gaps` over
`sRanges` and below `sAcked`), nothing once reset; `sendAcked` removes
what it acknowledges (a late ACK, RFC 9000 Section 13.3); `sendSlice`
cuts the lowest owed range from the octets kept, with the fin only at
the stream's end; `sendWants` counts it; a reset drops it.

**Records owed again** (`lostRecords`, from an ACK's losses and the loss
timer's `LossFired`, after what the same ACK acknowledged): a stream's
range or fin while not reset, back into the schedule; CRYPTO; RESET_STREAM
until "Reset Recvd"; STOP_SENDING unless the peer reset the stream or
everything arrived; MAX_DATA and MAX_STREAM_DATA only if the lost one
was the latest sent (the records now carry the limit: RFC 9000 Section
13.3's "if the packet containing the most recently sent MAX_DATA frame
is declared lost"), MAX_STREAM_DATA not once the final size is known;
the newest MAX_STREAMS of a kind (`cStreamsAgain`); a BLOCKED frame
while still blocked at the same limit (`sendStillBlocked`); HANDSHAKE_DONE
until acknowledged (`cDoneAcked`). A record owed again and then
acknowledged late is owed no more (RESET_STREAM, STOP_SENDING,
MAX_STREAMS, HANDSHAKE_DONE). In `streamFrames` a stream's lost ranges
go before its new data, without the connection's credit (counted when
first sent); across streams the scheduler decides.

**Tests:** `StreamTests` "resent": a model of frames lost (each at most
once) and acknowledged in any order, every slice the original octets at
its offset owing nothing acknowledged, and in the end only what is owed
resent and acknowledged until done; the fin; a reset and a restart.
`ConnectionTests` "retransmission": every 1-RTT packet lost by time
(`loseAll`: a PING at 1 s, its ACK alone at 1.01 s), each kind owed
again from state and not when the state has moved on; CRYPTO at the
Handshake level, less a packet acknowledged late; a loss on the loss
timer. Shell tests (`RecoveryShellTests`, with the oracle beside each
shell): the handshake with any one of its first 12 datagrams lost, both
confirm; a transfer with every fifth datagram lost, every octet echoed
once and in order. The harness's `Flush` gained `fDrop`. The reordering
tests' spurious losses now resend, the oracle agreeing.

**Mutants:** 32 new, all caught after closing gaps the first run found
(CRYPTO lost and acknowledged at the core level, the loss timer, a
resend model that had re-lost every frame at its end, a `loseAll` whose
PING step's outputs were thrown away); 17 re-anchored, two retired as
duplicates of new ones. The equivalent `isNothing (sReset s)` in
`sendStillBlocked` was removed.

**Fable's review of the build** (`~/src/quic-survey/fable-step4b-i-review.md`:
one error, five concerns, nine gaps), and what was done:
- E1, fixed: the resend branch of `streamFrames` sent a fin alone
  whatever the room (`sendSlice` gives one for any room, and the floor's
  guard passed once nothing more was owed), so a 1-RTT packet could
  overrun its room by a few octets, past 1200 or a server's allowance.
  No resend now without room for the frame. Its mutant survives: the
  case needs a lost fin alone owed while a 1-RTT packet has less room
  than a STREAM frame's header (coalesced behind a resent Handshake
  flight), which no test builds; noted for 4d's lossy link.
  [Caught since 4d-iii, by `lostFinsNoRoom`.]
- C1, fixed: the BLOCKED records carry the limit they were sent at, and
  one lost is owed again only if that is still the limit and the latest
  sent (as MAX_DATA's). C2, fixed: an ended connection drops its CRYPTO
  (`end`, as the spaces). C3: a discarded level's CRYPTO dropped, now
  tested. C4, C5 (the floor judged on what is still owed; CRYPTO's
  fixed 8-octet offset in its overhead): noted, harmless.
- G1 to G5, G8, G9, tested, each with a mutant: STOP_SENDING lost after
  everything arrived, and owed again then acknowledged late; MAX_STREAMS
  likewise; STREAM_DATA_BLOCKED lost after a reset (never sent for a
  reset part, RFC 9000 Section 3.3); a fin alone lost; lost and new
  CRYPTO in one packet; the newest MAX_STREAMS no longer owed once sent.
  G6 (Initial CRYPTO under the amplification limit) and G7 (the floor's
  two directions): the shell tests' lost handshake datagrams reach the
  first; the second is with E1's survivor.
- Its S1, for 4b-ii: `lostRecords` on the oldest packet in flight for
  probe content, `sendLost 0 sendNext` for the early CRYPTO resend, and
  `cPing` from a Bool to the probe's number.

### As built: part 4b-ii, probe content, the early resend, `Probe n` (2026-12-18)

**Probe content** (RFC 9002 Section 6.2.4): before each probe datagram,
at each level probed, `probeContent`: if something ack-eliciting is
owed and could be sent (`owesEliciting`: CRYPTO; at the application
level HANDSHAKE_DONE, a `Probe`'s PING, a control frame, stream data the
limits allow), that is the content, new data first; else the records
of the oldest packet in flight are taken (`S.takeOldest`) and owed
again through `recordsAgain` (`lostRecords`' rules, from the state
now); else, as before, a PING. A packet taken is marked (`sentTaken`):
its loss then owes nothing more (`lostRecords` skips it), so a probe's
records are not sent a third time; its acknowledgement still acts on
them. Each probe takes the next packet, of those sent before the
sending began (`takeOldest` is given each level's next number at the
start of `send`): never another probe's packet (Fable's S1 had
`lostRecords` on the oldest packet; marking it is what keeps a later
loss from owing it again).

**The early resend** (RFC 9002 Section 6.2.3), once a connection
(`cEarlyResent`, spent only when something was taken): a server, at
the first client Initial whose CRYPTO is
non-empty and all already received (`S.cryptoDelivered`; past a gap is
out of order, not a duplicate), takes the oldest packet in flight at the
Initial level and at the Handshake level (`S.takeOldest`); their CRYPTO
goes at once, the first datagram rebuilt, within the allowance as
anything sent (first built as every packet in flight; changed after
Fable's C3 and a survey, below). Not at a client (Section 6.2.3's
client case, Handshake or 1-RTT packets before Handshake keys, is not
taken).

**`Probe n` and `ProbeAcked n`** (F34, R G7): `cPing` is the numbers
owed, `cPingsOut` those not yet answered. Each `Probe n` is a PING; the
packet records `CarriedPing n` for each number it carries. The first
newly acknowledged packet carrying an outstanding number answers it
(`ProbeAcked n`, once: a later one gives nothing, and a packet declared
lost and acknowledged late answers nothing, its PING having been owed
again); a lost one is owed again while the number is
outstanding; so are those in a level discarded (`discardLevel`) and in
a client's Initial forgotten at a Retry (`pingsAgain`). A number reused
while outstanding is answered once. The shell passes `ProbeAcked` to
the application. `docs/quic-interface.hs` has both.

**Found on the way:**
- The interop runs (14 and 16, our client): aioquic takes over 30 ms to
  answer its first ClientHello, so our client's handshake PTO (30 ms
  from the 10 ms initial RTT) fired, and its probes now carried the
  ClientHello; aioquic, seeing CRYPTO it had, resent its flight and
  declared it lost (its early resend, each duplicate), which fails the
  loss witness. Each of our two probes had carried it, the second taking
  the first probe's packet: hence the bound above. The interop driver's
  initial RTT is now 100 ms (decided by the user): after a run's first
  sample it no longer matters.
- In the harness, one shell call takes a step per packet received, and
  a server can send a Handshake packet in the step for a client's
  Initial and discard its Handshake keys in the step for the Finished
  coalesced behind it: the shell frees the key, so `readBack` cannot
  open the packet. It is now counted (`lKeyGone`) and not a "packet not
  read back" problem when the model watching the side saw, in the
  entry's steps, a key discarded at or after a step that sent
  (`sealedThenDiscarded`); the step observer still reads its frames
  before they are sealed.
- Tests that assumed a probe is a PING alone: `lostCrypto` (the PTO's
  probes at 1 s take the first two packets' octets; the late ACK is now
  of the last packet), `probesCrowded` (the probes' taken Handshake
  octets go after them), `onlyAcks` (its peer acknowledges every
  ack-eliciting packet, not only those with a PING), the random send
  scenarios' CRYPTO invariant (each piece TLS's octets at its offset,
  together a prefix: a probe sends octets again).

**Tests:** `ConnectionTests` "probes, the early resend and Probe n":
the probes take the oldest packets' records in order, and with the
originals lost each octet is sent twice in all, none three times; a
taken packet whose records were acknowledged gives a PING; one packet
to take, the second probe a PING; new data at the PTO is the first
probe's content; the early resend of both levels, not again at a second
duplicate, not for an Initial without CRYPTO, an empty CRYPTO frame, a
client, or CRYPTO past a gap (which keeps the once); `ProbeAcked` once,
the PING sent again when lost and not once answered; a PING owed again
after a level's discard and after a Retry. 17 new mutants at first, all caught
(one dropped: the Initial padding guard on taking. Not strictly
equivalent, as Fable's C5 notes: the second probe datagram can find the
allowance under 1200 after the first, and then taking marks an Initial
packet whose records are owed in state anyway, sent when the allowance
allows; nothing observable differs); 4 re-anchored, caught.

**Fable's review of the build** (`~/src/quic-survey/fable-step4b-ii-review.md`:
no error, six concerns, eight gaps, five suggestions), and what was done:
- C1, fixed: a reused number could be answered by a late ACK of a packet
  sent before the reuse; only a newly acknowledged packet answers now
  (tested: Probe 7 again before the original's late ACK; a mutant).
- C2, fixed: the once was spent when nothing was in flight; now only on
  a resend (tested: an Initial flight acknowledged, a duplicate, then
  Handshake CRYPTO resent at the next; a mutant).
- C3, changed after a survey (`~/src/quic-survey/notes/step4b-ii-early-resend-survey.md`)
  and decided by the user: the early resend took every packet in flight
  at both levels, as neqo and aioquic (both by reusing a resend-all
  routine; kazu-quic too, at every duplicate). ngtcp2 and haproxy resend
  the oldest packet a level, rebuilding the first datagram; picoquic the
  oldest Initial packet; quinn, quiche, msquic, quic-go, lsquic and
  s2n-quic nothing early. Now the oldest a level: the Handshake octets
  ride in the Initial's padding, and the whole certificate flight no
  longer spends the allowance the duplicate earned and the next probe
  needs; the rest follows the client's ACK. (The Handshake octets ride
  in the padding as far as they fit; the rest of that packet's octets
  go in a second datagram.) Tested (only the oldest
  Handshake packet's octets; the other original, lost, sent again, the
  taken one not) and a mutant. Our client does not react to Handshake
  or 1-RTT packets before its keys (neqo, aioquic, kazu-quic do): left.
- C4, fixed: the harness exemption now needs a discard after a send in
  the entry's steps (from the step observer), not only a level
  discarded during the entry.
- C5: the note above. C6 (`Probe n` accepted while closing): harmless,
  nothing is sent.
- G1, G2, tested with mutants: a packet the early resend took owes
  nothing more when lost; a PING-only packet is not taken ahead of a later
  one with records. G3 to G8 (owesEliciting's HANDSHAKE_DONE and control
  disjuncts, `Probe n` at the Handshake level and a server's discard,
  the early resend's remainder under the allowance, a coalesced
  two-level take, copies lost with originals acknowledged late, the
  interop runs no longer reaching a handshake PTO): noted; 4d's lossy
  link and its random seeds are where most are reached.
- S3 (`cPing` as a set) not taken: it holds the numbers owed, a few.

**Fable's review of the fixes** (`~/src/quic-survey/fable-step4b-ii-fixes-review.md`:
C1 to C4 fixed correctly; no error), and what was done:
- G1: the "CRYPTO past a gap" mutant was thought to survive once C2 kept
  the once; now also tested with the server's Initial in flight and the
  level open (caught).
- G2, noted: the early resend takes the oldest packet with
  `takeOldest maxBound`, so when the server's PTO fired just before the
  duplicate arrived it can take the probe's copy, and the ServerHello
  and first Handshake packet go a third time within milliseconds:
  bounded (once a connection) and allowed by Section 6.2.3.
- G3: `probeNumbered` now checks the late ACK was taken (the connection
  still confirmed) and that the reused 7 is answered by its own PING.
- G4, noted: the harness exemption is per entry (a send, then a
  discard), not per packet and key; a residual blind spot, smaller than
  before.
- S2: a feed's flag is reset when it starts watching (the entries
  `newLink` recorded before). S3, noted: a packet whose only record is
  an answered `CarriedPing` is takeable (a PING probe, one step late).
  S4: the padding wording above.
- Counts after the fixes: 22 mutants in the 4b-ii block and 6
  re-anchored, all 28 caught in one run after the last change.

### Plan: part 4c, congestion control, pacing, the backstop, `rAdvertised` (2026-12-19; revised after Fable's review)

The step 4 plan's "4c." above, decided by the user on 2026-12-16 and
reviewed twice by Fable, is the brief; this is how it goes into the code
as built through 4b-ii. Fable reviewed the first draft
(`~/src/quic-survey/fable-step4c-plan-review.md`: two errors, eleven
concerns, ten gaps, six suggestions); this revision takes all of it, with
the user's three decisions marked; Fable's re-review
(`fable-step4c-plan-rereview.md`: one error, three concerns, five gaps,
four suggestions) is taken too, marked "re-review". Like 4a and 4b it is built in commits
that each build and pass: **4c-i** the window, persistent congestion and
`rAdvertised` (E1: the window is the first hold on the packet carrying a
raised MAX_STREAM_DATA, so `rAdvertised` arrives with it, as the
re-review said); **4c-ii** the pacer and bursts; **4c-iii** the count
backstop.

#### 4c-i: NewReno, the window's brake, persistent congestion, `rAdvertised`

**`Congestion.hs`, new and pure, plain data** (C1: a record of closures
would end `Recovery`'s `deriving (Eq, Show)`, which counterexamples print,
and build a thunk per event; quinn's `Controller` is a trait object
because Rust needs one for dispatch):

    data Congestion = NewReno
      { ccWindow       :: !Int            -- octets
      , ccSsthresh     :: !(Maybe Int)    -- Nothing: infinite
      , ccRecoveryFrom :: !(Maybe Time)   -- congestion_recovery_start_time
      , ccMds          :: !Int            -- max_datagram_size (G2: 4e changes it)
      , ccPending      :: !Int            -- congestion avoidance's remainder
      } deriving (Eq, Show)

with top-level functions `newReno`, `onAcked`, `onCongestionEvent`
and, for 4e, `onMtu` (G2; quinn's `on_mtu_update`). The brief's
swappable algorithm stays as a constructor per algorithm: CUBIC adds
its own. **`csCongestion` is deferred to CUBIC** (G1; decided by the
user, 2026-12-19): with one algorithm it chooses nothing.

Bytes in flight stay where they are (`Space`'s `spInFlight`, summed);
`Congestion` is given the sum when it needs it (the brake, the verdict),
never stores it, so the oracle's existing `bytes_in_flight` comparison
stays the one source (S5).

NewReno as B.2 to B.8: initial window `min (10 * mds) (max 14720 (2 *
mds))` (12,000 at 1200); minimum `2 * mds`; loss reduction 1/2. Slow
start adds each newly acknowledged in-flight packet's octets.
Congestion avoidance is ngtcp2's `pending_add`
(`ngtcp2_cc.c:150-154`): `m = mds * size + pending; pending = m mod
window; window += m div window`, B.5's own sanctioned alternative ("can
use the alternative approach suggested in Section 2.1 of [RFC3465]"),
so not a departure, and the oracle transliterates the same; `pending`
is reset on a window reduction (S3). Nothing grows while app-limited, or
for a packet sent at or before the recovery start. Not taken, cited for
duvet: B.6's `MaybeSendOnePacket` (R G5). ECN: none (B.7 never runs).
`onAcked` takes the newly acknowledged in-flight packets as
`[SentPacket]` (S4: the numbers stay in counterexamples).

**Where it lives:** `Recovery` gains `rCongestion :: !Congestion` (F28).
`Recovery` computes, in one pass over an event's losses (S2), the
congestion event and the persistent-congestion verdict, and hands
`Congestion` both, as quinn's `on_congestion_event(now, sent,
is_persistent_congestion, lost_bytes)`: from `onAckReceived` and from
`onTimeout`'s `LossFired`. The congestion event's time is the newest
**in-flight** lost packet's send time (C10: `detectLost` returns
ACK-only packets too; B.8 acts only `if lost_packet.in_flight`).
`onSpaceDiscarded` takes bytes out of flight with no event (B.9). A PTO
is no event. A late ACK of a lost packet grows nothing (no undo,
decided). The Retry's `newRecovery` makes a fresh window, equal to the
old (nothing of the Initial space is lost before a Retry).

**The app-limited verdict** (Section 7.8, B.5's
`IsAppOrFlowControlLimited`, F17; E2: the first draft's rule matched no
stack and its attribution to quinn was wrong). `send` records why it
stopped in `cSendStop :: SendStop`:

    data SendStop = Drained | Window | Pacer | Burst | Allowance | Records

(`Drained`: nothing ack-eliciting the limits allowed was owed, which
includes flow control and a stream's limit; `Pacer`, `Burst` from 4c-ii,
`Records` from 4c-iii; G3). `datagram` decides once per datagram,
before `fill`, on the in-flight sum then, whether ack-eliciting content
may go (the coalesced packets share that one admission), and passes a
`Bool` to `packet`; with it False, `packet` builds ACKs alone and
reports whether it would have placed an ack-eliciting frame, which is
`Window` (re-review G3). The same flag suppresses the PINGs below. An ACK may grow the
window unless application-limited, and is **not** application-limited
when the last send stopped at `Window`, `Pacer` or `Burst` (re-review C2:
with pacing off, a send stopped by the burst limit would otherwise stop
the window at about two bursts; quinn's
`congestion_blocked`, Section 7.8's pacing clause: "A sender that paces
packets ... might delay sending packets and not fully utilize the
congestion window due to this delay. A sender SHOULD NOT consider
itself application limited if it would have fully utilized the
congestion window without pacing delay"), or, judged on the bytes in
flight before the ACK's removals, in slow start with at least half the
window in flight (s2n-quic's; quic-go's is strict), or in congestion
avoidance with at most three datagrams of room (both; re-review C1).
This is Chromium's rule as quic-go (`reno_sender.go:272-279`) and
s2n-quic (`cubic.rs:669-690`) carry it; ngtcp2's Reno and msquic have no
check. `Allowance` and `Drained` are limited; when a server is held by
both, `Allowance` is judged first (the budget is cut before the window
is looked at). The predicate is exported once by the core
(`Recovery.applicationLimited :: SendStop -> Int -> Congestion -> Bool`,
on the stop reason, the bytes in flight summed before `S.acknowledge`
reduces them, and the window state) and called by the oracle's feeders
on the pre-ACK state (re-review G4); its branches are tested on their
own.

**The brake on `datagram`** (Section 7's MUST NOT, unless a PTO; F22).
**quinn's rules, decided by the user (2026-12-19; C7, C11):** only
ack-eliciting content is checked against the window, and only when a
whole datagram fits: an ack-eliciting packet may be built only if
`inFlight + maxDatagram <= window` (quinn's, `connection/mod.rs:607-615`,
"Assume the current packet will get padded to fill the segment", with
the RFC's equality admitted: quinn blocks at `>=`, one octet stricter;
the boundary a mutant; re-review S1). Not a
partial packet cut to the room left (the first draft's), which sent
small packets at the window's edge; nor ngtcp2's and quic-go's
`inFlight < window`, which overshoots by up to a datagram. A datagram
that cannot carry ack-eliciting content still carries ACKs; a client's
ACK-only Initial is padded and so in flight (RFC 9002 Section 2) and
may take bytes in flight past the window by its padding, rather than
waiting for a probe to carry the ACK (C7). A probe datagram ignores the
window (Section 7.5), counted in flight all the same, and still within
the amplification allowance. The early resend (4b-ii) is an ordinary
datagram, under the window. Under any hold, `packet` adds neither the
PING after `maxAckOnly` ACK-only packets nor the key update's PING with
an ACK (C6): either would make an ACK-only packet ack-eliciting past the
hold; the ACK-only run counter still counts, and the PING goes with the
first packet the hold lets through. A `Probe n`'s PING is content like
CRYPTO or STREAM: held, `cPing` kept, sent when the hold lifts
(re-review G2).

**Persistent congestion** (Section 7.6, decided: the application space
only). C2-C5:
- **The run** is quinn's contiguity: this event's lost packets of the
  application space, by number; a run is a maximal sequence of
  consecutive numbers all lost in this event; any gap (in flight, lost
  earlier, acknowledged, forgotten, or a skipped number) breaks it,
  conservatively (quinn `connection/mod.rs:1707-1759`, which skips
  numbers too, ngtcp2 `ngtcp2_rtb.c:1095-1220`, neqo
  `classic_cc.rs:803-870` all require contiguous numbers). The first
  draft read "none between acknowledged" from `spLost`, which keeps no
  PING-only packet and is capped and pruned (C2). The revision's
  exception for skipped numbers is dropped (re-review E1): `acknowledge`
  drops the skips below an ACK's largest before losses are detected,
  and they are pruned at 3 x PTO, the persistent-congestion duration
  itself, so the core could never see one the oracle was told of.
- **The gate** is on send times, as ngtcp2's: only ack-eliciting packets
  sent strictly after both the first RTT sample (B.8's `>`) and
  confirmation count (C3; ngtcp2 uses `>=`; a mutant each);
  `cConfirmedAt` is recorded and passed in `Context` as `ctxConfirmed ::
  Maybe Time` (re-review S2; the model's `handshakeConfirmed` likewise
  a `Maybe`), exported as `connConfirmedAt` for the feed. The verdict is
  computed on losses from an ACK and from the loss timer alike, as B.8
  (A.9 calls `OnPacketsLost` too) and ngtcp2; quinn only on an ACK
  (re-review S4).
- **The test:** within a run, the first and last such packets' send
  times differ by **more than** `3 * (smoothed + max (4 * rttvar)
  granularity + max_ack_delay)` (C4: 7.6.2 says "exceeds"; 7.6.3's
  example has 7 > 6).
- **Then** the window goes to the minimum, the recovery start is
  cleared, `pending` reset, and **the RTT estimate restarts as
  s2n-quic's** (decided by the user, 2026-12-19; C5): the first-sample
  time is cleared, so the next sample is taken as a first one, setting
  `min_rtt`, `smoothed_rtt` and `rttvar` together. s2n-quic cites
  Section 5.2's SHOULD for exactly this (`rtt_estimator.rs:401-409`);
  ngtcp2 resets all three explicitly; quinn and neqo leave the RTT
  alone. No stack sets `min_rtt` alone. Its consequences, each a test
  (re-review G1): no persistent congestion until a new sample, and then
  only from packets sent after it; until that sample `smoothed_rtt`,
  `rttvar`, `latest_rtt` and the PTO and loss timers keep their values;
  the next sample sets `smoothed = latest`, `rttvar = latest / 2`
  without the ack-delay adjustment (A.7's first branch); on one ACK the
  sample comes first, then the losses, the run gated on the old first
  sample, the restart clearing it after (the core's order and the
  model's agree already).
- **Pinned** by Section 7.6.3's example as a table test, with the equal
  case (span exactly the duration: no declaration) and a skipped number
  breaking a run; each condition a mutant (G10): the duration's three
  terms, the threshold 3, `>` against `>=`, the ack-eliciting filter,
  the contiguity break, the first-sample gate, the confirmation gate,
  the space gate, the RTT restart.

**`rAdvertised`** (the 3d-ii review's M4; E1): `Stream.Recv` gains
`rAdvertised`, the largest MAX_STREAM_DATA sent (the initial limit
first), raised in `settle` when the frame goes; `recvData` and
`recvReset` judge the peer's data and final size against it instead of
`rLimit` (`rLimit` stays the limit to send), as `cFlowAdvertised` for the
connection. `recordsAgain`'s lost MAX_STREAM_DATA is owed again when `v
== rAdvertised r` (S1; the same today, and the brief's wording). Test
(F30, R C2): credit due after `StreamConsumed`, no packet built under a
window hold, then a frame past the old limit is FLOW_CONTROL_ERROR; a
final size past it likewise. The pacer and backstop holds join the test
in 4c-ii and 4c-iii.

**The oracle** (R G6, G8): `RecoveryModel` gains B.2 to B.6 and B.8 with
B's names (`congestion_window`, `ssthresh`,
`congestion_recovery_start_time`, `max_datagram_size`, and `pending` per
B.5's alternative), and Section 7.6.2's persistent congestion written
from the RFC text, not from `Recovery.hs`, with the same run rule and
gates, and the RTT restart in its A.7. Its `OnAckReceived` gains the
app-limited verdict (a `Bool`: the branch is compared, the predicate is
ours, from the core's exported predicate); it is given the
confirmation time (`connConfirmedAt`; the World records `wConfirmedAt`
on `Confirm`). No skipped numbers are needed (re-review E1: a skip
breaks a run in both, as a removed packet in the model's
`sent_packets`). `View` gains four fields, `congestion_window`,
`ssthresh`, `congestion_recovery_start_time` and `pending` (re-review
G5: a remainder mutant shows in the window only after enough ACKs), and
`diffView` their names. Plumbing: `RecoveryTests`' `apply` and `World`
(a stop reason to derive the verdict as the connection would),
`RecoveryFeed.observe` (the predicate on the pre-ACK state), and the
generator's app-limited flips and long silences with coverage asked
for persistent congestion. The core forgets ACK-only records past
`maxForgettable` (1000), which would break a run the model, keeping
every packet, does not: the generators keep ACK-only runs below the
cap, a departure recorded in the model's header (re-review C3).

**Tests that move** (each listed in the commit, with why): core tests
sending past 12,000 octets without an ACK: `sendAcknowledged` (1,300
packets unacknowledged) needs ACKs in rounds; `lifeRapidReset`'s churn
(1,100 MAX_STREAMS packets) is held after ten, the raises then
coalescing at the newest limit, so its "every one tracked" changes
meaning; the pieces-out-of-order cases and the random send scenarios.
Shell: `reordered` and the drop-every-fifth run see the window collapse
to the minimum within a flush and not regrow on a no-delay link (the
brief's R C8), so their `fBound`s are approached by PTO-driven rounds:
re-pinned, or moved to 4d's event queue as the brief already says for
`reordered`. Interop: the initial window binds first, then flow
control. ngtcp2's `ConnDiff`: ngtcp2's own initial window is 12,000;
the scenarios' send sizes are checked before expectations are
re-derived.

**New tests:** slow start; the recovery period (one reduction per round
of losses; a loss of a packet sent before the start ignored); congestion
avoidance's growth over many ACKs (the remainder) and its reset; the
minimum window by halvings (12,000, 6,000, 3,000, 2,400) and a further
loss leaving it there; a late ACK of a lost packet growing nothing; the
app-limited rule's four branches; the brake: ACKs still go with the
window full, a probe goes past it (and is still held by the
amplification allowance at a server), a whole datagram or none, a
client's padded ACK-only Initial past it, coalesced Initial and
Handshake packets sharing one budget; C6's PING suppression (19 ACK-only
packets under a hold, the 20th without a PING, the first after the hold
with one); persistent congestion's table and gates; `min_rtt` after it;
`rAdvertised` as above. Mutants for each.

**duvet:** Section 7's MUST NOT (unless PTO); 7.2's initial window;
7.3.1-7.3.3; 7.5 (probes not blocked); 7.6.1; 7.6.2's MUSTs
(ack-eliciting; the window reduced to the minimum) and the duration;
7.8's two SHOULD NOTs (not fully utilized; pacing delay not application
limiting); 7.6.2's SHOULD NOT before an RTT sample and its MAY (the
acknowledged space's state only: the decided scope; re-review S3);
5.2's persistent-congestion SHOULD; B.6 not taken.

#### 4c-ii: the pacer and bursts

**The pacer** (decided: from the initial RTT before a sample, off below
1 ms): quinn's token bucket in `Recovery`, octets and `Word64`
nanoseconds. Rate `1.25 * window / smoothed_rtt`; capacity a burst:
2 ms at the rate, at least the initial window's octets, at most 256
datagrams (F7, R S2). Tokens refill by `elapsed * 5 * window / (4 *
smoothed)`, `elapsed` capped at a full refill's time before the
multiplication, the product saturating as `Recovery`'s `clamp`, the
tokens clamped at the capacity, and at the new capacity when the window
shrinks (G9, G6; quinn `pacing.rs:70-74`). An ack-eliciting datagram
spends its size; when the bucket is short, `send` stops (`Pacer`).
**The wait is for a burst** (C8; open question 2): the `Deadline` is
when the bucket holds the lesser of the capacity and what is owed, and
never earlier than 1 ms from now; tokens accrued by then are spent in
that burst (quinn waits for the capacity, `pacing.rs:95-105`, its 2 ms
because "framework timers might have 1ms precision"; quic-go floors at
1 ms, `pacer.go:14-16`). Waiting for one datagram's tokens, the first
draft's, wakes every ~48 µs at 25 MB/s. The pacer's `Deadline` is
emitted only when the send stopped at `Pacer` or `Burst` (G4): an idle
connection does not wake. Not paced: ACK-only packets (Section 7.7's
SHOULD), probes (decided). `csPacing :: Bool` (Q19; default on). Under a
100 ms initial RTT the interop runs' first round trips are slower
(150 KB/s before a sample): noted so it is not read as a regression
(S6).

**Bursts with pacing off** (smoothed RTT under 1 ms, or `csPacing`
False; R C6, decided): at most one burst (the initial window's octets)
of ack-eliciting datagrams per step (`Burst`), the rest after a 1 ms
`Deadline`. **The harness is left as it is** (C9; open question 4): it
fires deadlines only on an empty queue, so in a lossless transfer the
next ACK step overtakes the 1 ms `Deadline`, and the limit binds only
when one step frees more than the initial window. It is tested in the
core (a 40,000 window freed in one step: 12,000 go, `Deadline` now +
1 ms, the rest at the `Timeout`) and in one shell scenario with the
peer's ACK withheld. Which existing tests' RTTs change is measured when
4c-ii is built, not predicted (the ACK delay timer at a transfer's tail
already moves the harness clock 20 ms).

**Tests:** the rate, the capacity's bounds, the refill's saturation and
clamping; the burst wait and its 1 ms floor; no pacer `Deadline` with
nothing owed; ACK-only and probes not held; pacing off below 1 ms and
the burst limit; `csPacing False`; `rAdvertised` under a pacer hold.
The oracle does not cover pacing (own tests).

**duvet:** 7.7's MUST ("MUST either use pacing or limit such bursts"),
its SHOULDs (pace; limit bursts to the initial window; ACK-only not
paced).

#### 4c-iii: the count backstop

At 20,000 packets in flight across the spaces, `sum [ M.size (spSent sp)
- Set.size (spForgettable sp) ]` (every sent record not in flight is in
`spForgettable`; both sizes O(1); `spLost` excluded; G5), nothing
ack-eliciting goes but probes (`Records`); ACKs always go (RFC 9000
Section 13.2.1's MUST, cited), with C6's PING suppression.
`csRecordCap :: Maybe Int`, test-only, as `csFlightCap` (decided).
Tests: at the cap, only ACKs and probes; below it again, sending
resumes; `rAdvertised` under a backstop hold.

### As built: part 4c-i, NewReno, the window's brake, persistent congestion, `rAdvertised` (2026-12-19)

As the plan above, revised twice. What the code has, and where it went
past the plan:

**`Congestion.hs`** (new, pure, plain data): NewReno with
`ccWindow`, `ccSsthresh`, `ccRecoveryFrom`, `ccMds`, `ccPending`;
`onAcked` (B.5, `pending_add` in congestion avoidance), 
`onCongestionEvent` (B.6), `onPersistentCongestion`; `SendStop` and
`applicationLimited` (Chromium's rule as quic-go and s2n-quic, with
`Burst`). `Recovery` holds it (`rCongestion`) and feeds it: an ACK's
losses and the loss timer's are a congestion event at the newest lost
packet in flight; the newly acknowledged packets go to `onAcked` lowest
first (congestion avoidance's remainder depends on the order, which B.5
leaves open; the oracle had them lowest first, and the first random run
differed by a few octets); the verdict is taken on the bytes in flight
before the ACK's removals and the window its losses left (B.5 runs in
OnPacketAcked, after OnPacketsLost), from `ctxSendStop`. Persistent congestion
(`persistent`): runs of consecutive numbers in this event's losses, the
ack-eliciting packets sent strictly after the first sample and
confirmation (`ctxConfirmed :: Maybe Time`, `cConfirmedAt`), a span
exceeding three PTO periods with max_ack_delay; then the window to the
minimum and `rFirst` cleared (s2n-quic's restart). On the ACK that
establishes it, B.8 clears the recovery start before B.5 takes the same
ACK, so that ACK's packet grows the collapsed window by its octets in
slow start unless application-limited: as the pseudocode, and the
oracle agrees.

**The brake** (`windowRoom`, quinn's rule with the RFC's equality):
`datagram` decides once whether ack-eliciting content may go
(`elicitOk`, a probe datagram always), and `packet` builds ACKs alone
otherwise, with neither PING (C6), nor HANDSHAKE_DONE, nor a `Probe`'s
PING, nor control, CRYPTO or stream frames. `send` records `cSendStop`
(`sendStop`: something ack-eliciting still owed and the allowance short
of a datagram is `Allowance`, else the window full is `Window`, else
`Drained`).

**`rAdvertised`** in `Stream.Recv`, raised by `settle` as the
MAX_STREAM_DATA goes; `recvData` and `recvReset` judge against it.

**A test-only knob the plan did not have: `csInitialWindow`.** The
stream tests that send megabytes without an ACK (`sendWaiting`,
`sendAcknowledged`, `sendRoomZero`, `sendOthersAck`, `ctlLimits`,
`ctlReset`, the stream model `ctlModel`, and `lifeRapidReset`'s churn)
examine streams' room, which any ACK frees; with the window they could
neither finish nor keep their meaning with ACKs added. They run on
`servingUnwindowed` (a 64 MiB initial window). `lifeRapidReset`'s churn
showed why it is needed: with the window, the MAX_STREAMS raises are
held after ten packets and its peer, opening as if each had arrived,
went past the limit it was sent, and we closed, correctly.

**Tests that moved:** the shell's `asymmetric` (stream 4's first
STREAM_DATA_BLOCKED came at 40 KiB, not 16: the window held the frame
at the first limit until the server's raise made it untrue, so it was
dropped; now each first BLOCKED is checked against the limit its own
data reached, and streams 0 and 2 still at 16 and 8 KiB). The interop
runs 14 and 16 (`ourBlocked`): the same cause, timing-dependent there,
so a first STREAM_DATA_BLOCKED or DATA_BLOCKED may be at a later
doubling of the first limit, or none at all (held, then untrue); when
they go they still rise, and the wire check still holds each to a limit
aioquic sent. Nothing else moved: not the ngtcp2 differential
(30 + 2), the shell's lossy and reordering runs.

**The oracle:** `RecoveryModel` gains B.2 to B.8 with B's names and
Section 7.6.2 written as pairs of candidates with every number between
lost, not as the core's runs; `View` compares `vWindow`, `vSsthresh`,
`vRecovery`, `vPending`. The core's random comparison gains `StopAt`
events (the verdict) and long silences; coverage asked for slow start
and avoidance growth, a congestion event, an application-limited ACK
and persistent congestion (about 1.3% of runs, so `checkCoverage` runs
more of them: the property takes about 8 s).

**New tests:** `CongestionTests` (NewReno: the windows, slow start, the
recovery period, avoidance's remainder and its reset, halvings to the
minimum, no growth when limited, the collapse, the verdict's branches;
persistent congestion on `Recovery`: Section 7.6.3's example scaled to
300 ms units, the boundary at exactly the duration and a nanosecond
more, a gap, the first-sample gate, the confirmation gate, the space,
ack-eliciting ends, the RTT restart's next sample); `ConnectionTests`
"the congestion window": a whole datagram or none at 2,400 and 2,399,
ten at the default, the stop reasons; under the hold ACKs alone with no
PING after forty, a probe past it; a client's padded ACK-only Initial
past a one-datagram window; `rAdvertised` under the hold; a late ACK of
a lost packet growing nothing.

**Mutants:** 42 new (`hyperdrive-quic/mutants`, "Step 4, part 4c-i"),
all caught after the first run's five survivors: a probe datagram held
by the window still carried a probe's PING, so the test now checks the
probe carries the taken octets; HANDSHAKE_DONE and a `Probe`'s PING
under a hold, and a reset's final size against `rAdvertised`, had no
test (`heldContent`, `advertisedHeld`). One dropped as equivalent for
now: `ctxSendStop` forced to `Drained`. Equivalent because every step
ends in `send`, which recomputes `cSendStop`, and a send stopped at the
window leaves less than a datagram of room, which the size branches
already count as fully used; with 4c-ii's `Pacer` and `Burst` the stop
reason decides on its own, and the mutant comes back (Fable's review,
G3, corrected the first reason given here). 22 older mutants re-anchored, all
caught (21 core, 1 of the ngtcp2 differential's). duvet: three
quotations corrected.

**Suites:** core 365, shell 55, interop 23 (three runs in a row), the
ngtcp2 differential 30 + 2, duvet.

**Fable's review of the build** (`~/src/quic-survey/fable-step4c-i-review.md`:
no error, three concerns, four gaps, six suggestions), and what was done:
- C1, fixed: the shell feed judged the verdict on the previous step's
  state, before the step's `expire`; the model is now given the stop
  reason and asks the core's predicate (exported) on its own bytes in
  flight before the ACK and window after its losses, so after `expire`
  as the core.
- C2, fixed: the verdict on the window the ACK's losses left, B.5's
  order (it differed only on the persistent-congestion collapse); a
  mutant.
- C3, tested with mutants: CRYPTO held by the window (a server's
  Handshake flight under a window below a datagram, its ACK going); the
  key update's PING not added to an ACK under the hold (a confidentiality
  limit of 16, ACKs past three quarters with no PING); the window over
  every space (a validated server's Initial and Handshake flight held at
  three datagrams under 3,600: our client sends no stream data before
  confirmation, which discards its Handshake keys, so the 1-RTT case the
  review suggested cannot arise).
- G1, tested: `Allowance` as a stop reason (an unvalidated server); its
  order before `Window` is not reached by a test (a server held by both
  is limited either way until 4c-ii).
- G2, fixed: `ourBlocked` asks for at least one BLOCKED frame in a run.
- G3: the note above corrected.
- Owed, recorded: G4 (the ACK-only run's PING after a hold lifts: the
  first packet after it carries data, so it is ack-eliciting anyway, and
  a test isolating the PING needs a hold with nothing owed) and the
  plan's "a probe past the window still held by the allowance".
- S: the restart's reach, `csInitialWindow`, the `asymmetric`
  relaxation and the oracle's independence confirmed; a windowed
  variant of a long transfer is in the shell runs already.

After: core 368, shell 55, interop 23 (three runs), ngtcp2 30 + 2,
duvet; 6 more mutants (the review's), all caught.

### As built: part 4c-ii, the pacer and the burst limit (2026-12-19)

**The pacer** in `Recovery` (`rTokens`, `rRefilled`; `pacingOn`,
`pacerCapacity`, `pacerRefill`, `pacerSpend`, `pacerReadyAt`), in
Integer arithmetic clamped back to `Int` (G9): rate 1.25 x window /
smoothed_rtt; capacity 2 ms at the rate, at least RFC 9002's initial
window, at most 256 datagrams; full at the first refill; refilled at
the start of every `send`, the elapsed time capped at a full refill's
before multiplying, the tokens capped at the capacity of the window
then. On with `csPacing` (default on) and a smoothed RTT of 1 ms or
more; the initial RTT counts before a sample, so a connection is paced
from its first send.

**The brake** grows from the window to `windowRoom c && paceRoom c`:
with pacing a whole datagram's tokens, without it room for a whole
datagram in this send's burst (`cBurstSent`). An ack-eliciting
datagram, not a probe's, spends its octets of both; ACK-only datagrams
and probes are neither held nor counted (decided). `sendStop` gains
`Pacer` and `Burst` after `Window`; `cPaceAt` is the pacer's time
(`pacerReadyAt`: until the bucket holds its capacity, at least 1 ms) or,
for the burst limit, 1 ms on, and only those two stops set it, so an
idle connection does not wake (G4); `deadline` takes it with the other
timers. A send stopped by the window sets no pacer time: it waits for an
ACK.

**Two choices the plan left open, recorded:**
- **The burst limit's size** is the larger of RFC 9002's initial
  window and a test's `csInitialWindow`, so `servingUnwindowed` (64 MiB,
  and now `csPacing = False`: its initial RTT of 333 ms would pace it at
  256 datagrams a step) still sends megabytes in a step, while a
  connection whose window has grown is held to 12,000 octets a step.
- **The pacer waits for its capacity or the window's room, whichever is
  less** (at least a datagram's): the plan's "what is owed" without a
  scan of every stream, since the window would not let more go. First
  built as the capacity alone, as quinn; Fable's review (C1) showed that
  delays datagrams the window admits, in the first round trip (26 ms
  against 17.5 ms in its example) and after a reduction below the
  initial window.
- **A whole datagram's tokens**, whatever the datagram's size (a short
  tail waits for 1,200): as quinn's whole segment (Fable's review, C2).

**Tests:** `CongestionTests` "the pacer": the capacity's floor, rate
and ceiling; the refill full at first, at the rate, capped, no overflow
over a long gap; the wait of the capacity's time and its 1 ms floor;
pacing on from 1 ms and with the setting. `ConnectionTests` "the pacer
and the burst limit": a burst (nine datagrams, the handshake's having
spent some of the 12,000), held at `Pacer`, the `Deadline` at the
bucket's refill and more than 1 ms on, the next burst then; with pacing
off and the window grown to 24,000, ten datagrams at `Burst`, the
`Deadline` 1 ms on, the window's rest then, and the same with pacing on
but a 0 ns sample turning it off; ACKs go under the pacer's hold, a
probe goes at its PTO (1.5 s, past the hold: the window's test pins
that probes pass a hold), and with nothing owed no `Deadline` within
1 ms; held by the pacer is not application-limited (the window grows by
the octets acknowledged); neither ACKs alone nor a probe spend tokens;
the wait bounded by the window's room; `rAdvertised` under a pacer hold
(F30's second hold).
Nothing in the shell or interop suites moved: they are paced before
their first sample (from the harness's 10 ms initial RTT and the
interop driver's 100 ms, a bucket of the initial window, which the
window binds first), and after it their loopback RTTs are under 1 ms,
where the burst limit's `Deadline` is overtaken by the next ACK, as the
plan said.

**Mutants:** 24 new ("Step 4, part 4c-ii"), all caught after the first
run's three survivors (the tokens' cap, reached only from a partly
spent bucket; ACK-only datagrams and a probe spending tokens, now
`pacerNotSpent`); among them 4c-i's dropped `ctxSendStop` mutant, now
decisive (`pacerGrows`). 6 re-anchored (the `deadline` list and the
brake), all caught.

**Suites:** core 378, shell 55, interop 23 (three runs in a row), the
ngtcp2 differential 30 + 2, duvet.

**Fable's review of the build** (`~/src/quic-survey/fable-step4c-ii-review.md`:
no error, two concerns, six gaps, six suggestions), and what was done:
- C1, changed: the pacer's wait bounded by the window's room (above),
  tested at the connection (`pacerRoomWait`) and in `Recovery`; two
  mutants. C2: recorded above.
- G2, tested: the wait's rounding up, with a rate whose quotient is not
  whole; a mutant. G3, tested: a sub-millisecond sample turns pacing off
  at the connection (`burstLimit` with pacing on). G4: the note above
  corrected (the probe is not under the hold). G5: the ACK-only SHOULD
  cited where it is kept. G6, tested: the clock going backwards refills
  nothing; a mutant.
- Owed, recorded: G1, the plan's shell scenario with the peer's ACK
  withheld (the burst limit binding beside a shell): the core tests pin
  it, and 4d's event queue, with delay, is where the shells reach it.
- S1: the MAY cited at the 256-datagram ceiling, the SHOULD at the burst
  limit. S2 (an equivalent `burstLimit` mutant), S3 (`pacerSpend`'s
  floor unreachable): noted. S4: the note says a window stop sets no
  pacer time. S6: the plan's "lesser of" sentence is what is built now.

After: core 380, shell 55, interop 23 (three runs), ngtcp2 30 + 2,
duvet; 5 more mutants (one re-anchored), all caught.

### As built: part 4c-iii, the count backstop (2026-12-19)

As planned. `Space.packetsInFlight`: the records sent less the
forgettable ones, which are exactly those not in flight (padding takes a
packet out of them), both sizes O(1); lost records kept for a late ACK
are not counted. `recordRoom`: below 20,000 across the three spaces, or
the test-only `csRecordCap`. It joins the brake (`elicitOk`: a probe, or
the window, the pacer and the backstop all with room), so at the cap
nothing ack-eliciting goes but probes, and ACKs go alone without the
PINGs a hold suppresses; `sendStop` says `Records` after the window and
the pacer, which counts as application-limited (no growth while the
count, not the window, holds). RFC 9000 Section 13.2.1's MUST is cited
there.

**Tests:** `SpaceTests` (the count: ack-eliciting and padded, not ACKs
alone, acknowledged ones leaving); `ConnectionTests` "the count
backstop": at a cap of five without window or pacer, five in flight and
`Records`, fifty PINGs answered by ACKs alone with no PING after 19, a
probe past it, sending resumed up to the cap once acknowledged; a
validated server's Initial and Handshake flight held at three packets
(every space counts); `rAdvertised` under a backstop hold, F30's third
and last hold.

**Mutants:** 5 new, all caught after the first run's survivor (the
count over the application space alone: every test filled the cap with
1-RTT packets; now `backstopAcrossSpaces`); 3 re-anchored (the brake),
caught. The tier itself, 20,000, is not reached by a test (it would take
24 MB in flight); its mutant is not in the file.

**Suites:** core 384, shell 55, interop 23 (three runs in a row), the
ngtcp2 differential 30 + 2, duvet.

**Fable's review of the build** (`~/src/quic-survey/fable-step4c-iii-review.md`:
no error, no concern, four gaps, five suggestions), and what was done:
the count's invariant checked through every writer, the overshoot (a
datagram's coalesced packets, two probes a PTO) harmless and now noted
beside `recordRoom` with quic-go's count of ack-eliciting packets
against ours of packets in flight; G1 to G3 tested with mutants (under
the hold the window does not grow; no pacer's `Deadline`; with the
window and the count both binding the stop is the window's); G4 below.

**Part 4c is complete:** the window, the pacer, the burst limit and the
backstop each hold `rAdvertised`'s test. Owed from its three parts, in
one place:
- 4c-i: the PING after 19 ACK-only packets once a hold lifts (G4 of
  that review); a probe past the window still held by the amplification
  allowance.
- 4c-ii: the burst limit beside a shell with the peer's ACK withheld
  (G1 of that review), for 4d's event queue.
- 4c-iii: the 20,000 tier itself (24 MB in flight).

After: core 385, 3 more mutants, all caught.

### Plan: part 4d, the lossy link (2026-12-19; revised after Fable's review)

The step 4 plan's "4d." above (decided by the user on 2026-12-16,
decision 12: neqo's ranges with picoquic's bursts of up to 3, a bound on
simulated completion time, fixed seeds on every push and random seeds
weekly, each printed for replay; the re-review's decision 5, the bound)
is the brief. Fable reviewed the first draft
(`~/src/quic-survey/fable-step4d-plan-review.md`: one error, six
concerns, twelve gaps, five suggestions; its second short check of
4d-ii's text, `fable-step4d-plan-rereview2.md`, is taken too, marked
"second check"); this revision takes all of it,
with two decisions by the user (2026-12-19): picoquic's time-limited
bursts (C3), and a completion bound with a throughput term (C4). Fable's
re-review (`fable-step4d-plan-rereview.md`) is taken too, marked
"re-review", with a third decision by the user: the bound tightened
(re-review C3). It is built in five commits that each build and pass.

#### 4d-i: the event queue, no behaviour change

Today `lQueue :: Seq (End, ByteString)` (internal to `Harness`: no test
reads it; its surface is `deliverNext` and the `held`/`queued` helpers,
S2) holds what is in flight, `lDeadlines` each side's timer; `flushWith`
delivers the whole queue in `fOrder`'s order, with `fDup`, `fLate` and
`fDrop` by a count, and fires the earlier deadline only on an empty
queue, the clock moving to it (`max`, never back).

- **The queue** becomes `Map (Time, Word64) (End, ByteString)`, each
  datagram at its delivery time, a sequence number keeping insertion
  order among equal times; `record` queues at `now + delay`, the delay
  0 on the default link.
- **The rule for what is due (E1 b):** every event at or before `now` is
  due now; among them deliveries first, in insertion order, then late
  copies (`fLate`'s, as today, before any deadline: re-review C1), then
  deadlines in time order; the clock never moves backwards. On a
  delayed link the Map's key is the order. When nothing
  is due, the clock moves to the earliest future event. At delay 0 this
  is today's order exactly, including a test that advances the clock
  past a deadline and then delivers (`dueOnArrival`, `heldInitial`,
  `serverUnanswered`, the key-update tests): the deliveries go before
  the stale deadline, as now.
- **Batches:** the deliveries due now are taken as one batch and ordered
  by `fOrder`; what they send is queued at now (delay 0) and forms the
  next batch; `reordered`'s `reverseEach 64` keeps its meaning.
- **The counter (E1 a):** one counter over deliveries, late copies
  delivered when nothing is due, and timers fired, as today, so
  `fDrop`/`fDup`'s "nth" keeps its numbering (`handshakeLosses` and
  `transferLosses` are pinned to it): a dropped delivery advances it,
  and a late copy delivered inside a batch is not counted (second
  check, G5). On a faulted link (4d-ii)
  `fOrder` is the identity and `fDup`, `fDrop`, `fLate` are off: the
  faults do their work (re-review G5).
- **Proof, beyond "every test passes":** a one-off comparison, run
  before and after and recorded in the as-built, of the delivered
  `(End, length)` sequence and each record's `(rFrom, rEntry, level,
  packet number)` for `reorderedTransfer`, `transferLosses`,
  `handshakeLosses`, `reordered`, and two that advance the clock past a
  deadline and then deliver, `dueOnArrival` and a key-update test
  (re-review G1) (lengths, not bytes: ECDSA signatures vary in length,
  G6).

#### 4d-ii: the faults, seeded, the properties

**The fault model** (`LinkFaults`, per direction), its stages in order
(G3): the MTU first (second check, G1); loss; the bandwidth queue and
serialisation; delay plus jitter
(jitter after the queue is what reorders); duplication last (a
byte-identical copy at its own jitter); and an MTU, default none, a
larger datagram dropped and counted (G11, for 4e).
- **Loss in bursts (C3, decided: picoquic's, time-limited):** the
  loss rate p is the fraction of datagrams lost (neqo's and Mathis's
  meaning): a burst starts with probability `q = p / (2 - p)`, which with
  a mean burst length of 2 makes the lost fraction exactly p (re-review
  E1; `p / 2` gave `p / (1 + p / 2)`, Fable's second check, C2), and the
  state is per direction. The burst's clock is the send time (loss
  comes before the queue), its time limit the count times 1,200 octets'
  serialisation time (second check, G2). A loss
  starts a burst of 1 to 3 datagrams (the uniform draw is ours;
  picoquic's is a configured length, S1), which ends after its count or
  after that many datagrams' serialisation time at the link's rate
  (1 ms on a link without a rate), whichever is first, so a burst
  cannot span a PTO and eat consecutive probes. A fixed loss pattern
  (`LossPattern [Bool]`, picoquic's mask, S1) for the pinned cases.
- **The bandwidth queue (G3):** with a rate, a datagram departs at
  `max now previous + size / rate`; it is dropped if the octets queued
  and not yet departed would exceed the queue, `max (q x BDP) (16 x
  1200)`, with `BDP = rate x 2 x delay` and q = 4, or 1 at the lossy
  points (re-review C3, decided). Without a rate there is no queue
  (re-review G3); the burst's time limit is then 1 ms for the whole
  burst (re-review G4).
- **Ranges** (neqo's 1% and 10% loss, 0 to 50 ms delay, 0 to 10 ms
  jitter, its DSL tail-drop links; 5% and duplication are ours, S1).
  Jitter is paired with the 10 Mbit/s rate at the interior points;
  unlimited rate with jitter reorders whole bursts far past the packet
  threshold, so that corner is liveness-only, without a tight bound
  (G4).

**The grid as data (S3, open question 2):** a list of points, each
with its faults, its bound's k, m, n and its fixed seeds, about 12
points x 3 scenarios x 3 seeds, sized from one measured run to about
30 s of the shell suite; the weekly job runs random seeds over it.

**Randomness (open question 1):** a `QCGen` held in the link, split per
draw, each distribution `unGen` at a fixed size, never one `QCGen` for
two draws; the harness is single-threaded, so draw order is the code's.
A seed's meaning shifts when the core sends a different number of
datagrams; that is inherent. **Replay:** failures print
`scenario/point/seed`, accepted by `HYPERDRIVE_LINK_SEED` (G7).
**Determinism (G6):** the lossy scenarios use the `rsa` certificate
(fixed-length RSA-PSS signatures; ECDSA's DER lengths vary by a few
octets and would shift the draws; `rsa`'s flight is under 3600, so it
is not the amplification case, which uses `rsa5-4096`), and a test runs one seed twice and
compares the delivered sequences. **Random seeds weekly (G8):** the nix
sandbox passes no environment, so `ci.yml`'s scheduled job gains a
`nix develop -c cabal test hyperdrive-quic-shell-tests` step with
`HYPERDRIVE_LINK_RANDOM` set, run `if: success() || failure()` so the
mutation step's result does not skip it; a failing seed's counterexample is its
replay.

**Initial RTT per scenario (G5):** the harness's 10 ms gives spurious
Initial probes on a 50 ms link before the server's flight arrives; the
lossy scenarios use `RTT_initial = max 10 ms (2 x 2 x (delay +
jitter))`, twice the base round trip (the interop driver's reason for
100 ms). It is a `Setup` field threaded to both shells' settings and to
the oracle's feed (`observed` builds the feed from `testSettings`'s
10 ms today, which would differ at the first Timeout: re-review C2).
Simulated time is free on the event queue.

**Completion (C1):** a stop predicate, `fStop :: Link -> IO Bool`
(the interop driver's `stop`), at both sides: `connState == Confirmed`,
`connHeld == (0, 0)` (nothing held), `connSendStop == Drained`, no
bytes in flight in any space, and the app's every stream arrived and
freed (re-review C4: `Drained` alone includes flow-control blocking).
The accessors are there (`connOf`, `connState`, `connHeld`,
`connSendStop`, `connSpace` with `S.bytesInFlight`; the harness imports
`SendStop(..)` for `Drained`: second check, G6). It cannot hold early:
in flight 0 needs the peer's ACK, a loss leaves
the sender owing, and HANDSHAKE_DONE is in flight from the step that
confirms. `shutdown` after a lossy run clears the faults first. The completion time is the clock
when it first holds. The idle timeout and handshake deadline stay off in
these runs and are checked numerically: completion under 30 s, the
handshake confirmed under 10 s (the production values); one scenario
with the timers on shows they fire only when they should. `fUntil`, a
simulated-time limit, is the bound itself; `fBound` is effectively
infinite on a delayed link, where pacing's wake-ups are Timeouts (G9).

**The bound (C2, C4, decided: a throughput term; tightened, re-review
C3, decided):** computed before the run from the link,
`k x max (T_lossless, T_mathis) + m x PTO_max`, where
`RTT_base = 2 x (delay + jitter)`,
`RTT_max = 2 x (delay + jitter + queue / rate)`,
`PTO_max = (3 x max RTT_max RTT_initial + 25 ms) x 2^n` (before the
first sample the PTO is three initial RTTs: re-review C2),
`T_mathis = bytes x RTT_base x sqrt p / (1.22 x 1200)`, `bytes` the
larger direction's octets at the scenario's maximum stream sizes (second
check, C1: both directions of the echo would give 41 s at the loosest
point, over the cap) (NewReno's
throughput at loss p, on the base round trip: when loss dominates the
queue stays short), `T_lossless` the same scenario run first in the
test on the lossless twin of the point, itself bounded by the 30 s cap
and the twin's own `m x PTO_max` (re-review G2; second check, G3).
k = 2, m = 2, n = 1, 2, 3 at 1%, 5%, 10%, with the 1-BDP queue at the
lossy points; at the loosest point (10 Mbit/s, 50 ms, 10 ms jitter, 10%)
that is about 28 s, under the 30 s production cap, so the bound still
checks something there (Fable's figures: 184 s as first decided). The
run's limit `fUntil` is `min bound 30 s`; the liveness-only corner's is
the cap alone (re-review G7). The constants are measured on the fixed
seeds and recorded per point. At delay 0 and jitter 0 the Mathis term
is 0 and the PTO term is the bound, `m x 2^n` PTOs of one round trip
each (about 30 at 10%): loss there costs PTOs, not round trips (second
check, G4).

**Properties, each run:** every stream's octets arrive exactly once and
in order; the harness's checks (the wire check, the amplification
limit, the oracle after every step, every packet read back); completion
within the bound and the two production limits.

**The link's own tests (G2):** all faults 0 gives the default link's
trace; the lost fraction over 10^4 datagrams sent densely (back to back
at the link's rate, so the time limit does not cut bursts short) within
p +- 1%; bursts never
over 3 nor past their time; jitter within its range; the queue's
spacing and its drops; a duplicate byte-identical; the MTU's drops.
**Mutants the properties must catch (G2)**, each failing at some grid
point on the fixed seeds: lost stream ranges not resent, no PTO
backoff, an infinite packet threshold, the window never halved.

**Scenarios:** an echo transfer (the client's four streams of 30 to 60
KiB), a handshake alone, bidirectional streams.

#### 4d-iii: the handshake cases, 4c's owed tests, 3d-i's eight

- **Handshake cases (C5):** each first flight lost (the client's
  Initial; the server's whole first flight); the client's ACK lost while
  the server is held by the amplification limit, with the `rsa5-4096`
  certificate (`threeTimes` shows that flight held; with `ec` the
  server is never held), asserting the server's model at the limit with
  no timer (A.6) until the client's anti-deadlock probe lands; the
  server on its timers alone, asserting its probes bounded by the
  allowance, none past it, then completion when the client's datagrams
  get through; and a Retry with the client's post-Retry Initial lost,
  the token sent again with the probe.
- **4c's owed tests (G1):** the burst limit beside a shell with the
  peer's ACK held back, and window regrowth after a loss, on a delayed
  link; the PING after 19 ACK-only packets once a hold lifts and a probe
  past the window still held by the allowance, as core tests. The
  20,000 tier stays owed: it needs 24 MB in flight and about 100 MB of
  the harness's records (G12).
- **3d-i's eight stream tests (S4, open question 4):** the lossless
  originals stay unchanged; each gains a lossy variant on fixed seeds
  asserting only what loss cannot change (the echoes exact, every stream
  ended and freed, `linkOk`), the counts dropped. The wire check keeps
  reading what each side sent: its rules are the sender's obligations
  (no frame past a limit, no STREAM after RESET_STREAM, a final size
  unchanged), which retransmission does not break.

#### 4d-iv: aioquic's drops

The driver drops chosen datagrams, seeded, each way (G10).
- **Incoming,** in `received` after `readBack` and before `receive`,
  recorded apart with its packets: only 1-RTT datagrams once confirmed,
  and only before the application is done; the witness is that the
  numbers missing from what was delivered (`theirMissing` run over the
  datagrams not dropped, compared as sets: a dropped datagram's own
  record would otherwise fill its gap, re-review G6) equal the dropped
  datagrams' packets, and aioquic's `packets-lost` is at least the
  ack-eliciting ones among them.
- **Outgoing,** in `entryPoint` at `sendTo`, the record kept as sent.
  The "done" predicate becomes nothing owed (in flight 0, `Drained`,
  nothing held, streams freed), not every number acknowledged, with the
  stronger witness that each dropped packet's STREAM ranges and limit
  frames appear in a later acknowledged packet.
- **The runs with drops** change their loss witness from "fails as
  loss" to "loss recovered, nothing stalled"; the others keep failing on
  any loss.
- **The ACK Delay check** (3.4's G4), both halves without the qlog for
  ours: each of our ACKs' delay at most the time from the arrival of
  its largest to its send, plus the longest turn; aioquic's qlog
  `ack_delay` equal to our decode of its field with its
  ack_delay_exponent, and at most the gap between our send of the
  largest and the ACK's arrival.

#### 4d-v: ngtcp2's timerless case

In `StreamDiff` (C6: `ConnDiff` is the key-update differential), a new
event `AckAllBut [i]`, by position in each side's sent list, not by
packet number (ngtcp2 skips numbers, and each side's ACK is built from
its own sent list: re-review C5): one packet unacknowledged and at
least three later ones acknowledged (RFC 9002 A.10: `largest_acked >=
pn + 3`), so each side declares it lost and its next packet carries the
lost frames (a STREAM range, MAX_STREAM_DATA at the newest limit,
RESET_STREAM; HANDSHAKE_DONE at position 0 on both); a fixed scenario
with at least three ack-eliciting echo packets before the first ACK,
and a second ACK of everything to acknowledge the retransmission. No `Wait` in the scenario, so neither
side's time threshold or PTO fires. Expected differences: probe content,
ngtcp2's lost-record lifetime, its skips, its frame order.

**Memory (G12):** a 240 KB echo at 10% loss keeps a few MB of records;
the figures go in the as-built.

### As built: part 4d-i, the event queue (2026-12-19)

`lQueue` is a `Map (Time, Word64) (End, ByteString)`, each datagram at
its delivery time with a sequence number (`lSeq`) keeping the order
queued among equal times; `record` queues each datagram at the clock
(`enqueue`; a delay comes with 4d-ii). `flushWith`: the deliveries due
(at or before the clock) as one batch in `fOrder`'s order, then late
copies, then the earliest deadline if it is before the next delivery
(a delivery first at a tie); with nothing due, the clock moves to the
next delivery; never backwards. One counter numbers deliveries, late
copies and timers, as before. `deliverNext` takes the earliest and moves
the clock to it; `held` and `queued` read the whole queue, as before.

**The proof beyond the suites passing** (the plan's E1): a trace hook
(in `linkProblems` and `shutdown`, behind `HYPERDRIVE_TRACE`, inert when
unset; kept since, with `scripts/harness-trace` to record and compare)
wrote each delivery `(End,
length)` and each record's `(rFrom, rEntry, [(level, packet number)])`
for `reorderedTransfer`, `transferLosses`, `handshakeLosses`,
`reordered`, `dueOnArrival` and the key-update test `updates`, before
and after. Before the change, two runs of `handshakeLosses` differed
only in two datagrams' lengths by one octet (the server's ECDSA
signature, as the plan's G6 said), so the comparison masked lengths;
in the event all six traces were byte-identical before and after.

At a delay of 0 no datagram is ever queued in the future, so the new
branches (a deadline before the next delivery, the clock moving to a
delivery) are not yet reached: 4d-ii's faults reach them, and their
mutants come with it.

**Suites:** shell 55, interop 23; nothing else touches the harness.

### As built: part 4d-ii, the seeded faults and the grid (2026-12-22)

**`LinkFaults`** is the fault model as planned, pure, one direction at a
time (`cross`: a datagram's fate at a time). **The harness:** `Setup`
gains `suFaults` (a seed and each direction's faults) and `suInitialRtt`;
`Flush` gains `fStop` and `fUntil`, and a run whose next event is past
the limit, or whose link goes quiet before `fStop` holds, is a problem.

**The grid** (`LossyLinkTests`) is 15 points, each by three scenarios
and seeds 1, 2 and 3, every run after its lossless twin. The whole group
takes about 6 s, against the 30 s allowed. The largest fraction of its
bound (or of the 30 s cap) that any run of a point used:

| Point | n | Largest fraction | That run | Its limit |
|---|---|---|---|---|
| delay | 1 | 0.23 | 1.07 s | 4.65 s |
| near-1 | 1 | 0.15 | 0.04 s | 0.26 s |
| near-10 | 3 | 0.33 | 0.32 s | 0.96 s |
| far-5 | 2 | 0.28 | 2.98 s | 10.63 s |
| mid-1 | 1 | 0.54 | 2.17 s | 4.03 s |
| mid-5 | 2 | 0.33 | 2.48 s | 7.42 s |
| mid-10 | 3 | 0.36 | 2.50 s | 6.95 s |
| worst | 3 | 0.33 | 9.47 s | 28.50 s |
| jitter | 1 | 0.28 | 3.73 s | 13.35 s |
| duplicates | 1 | 0.46 | 3.26 s | 7.03 s |
| dsl | 1 | 0.37 | 2.05 s | 5.47 s |
| dsl-1 | 1 | 0.56 | 3.93 s | 7.01 s |
| queue | 1 | 0.28 | 0.39 s | 1.40 s |
| everything | 2 | 0.47 | 4.52 s | 9.54 s |
| scrambled | cap | 0.08 | 2.45 s | 30 s |

On the fixed seeds each point must also show that its faults happened
(losses, duplicates, overflows), and that no handshake is confirmed
before the delays allow.

**Three things the plan did not say:**
- "Bidirectional streams" became `BothWays`: two of the client's streams
  echoed and a unidirectional stream from each side, because the core
  refuses a server's bidirectional stream (RFC 9114 Section 6.1).
- `BothWays` runs with small windows (64 KiB the connection, 24 KiB a
  stream), so that MAX_DATA and MAX_STREAM_DATA are among what is lost.
- The `queue` point (10 Mbit/s, 10 ms, a queue of 16 full datagrams, no
  random loss): the 1-BDP queues of the lossy points never overflow on
  the fixed seeds, so nothing had loss from congestion alone (Fable's
  review, M1).

**The loss rate is of dense traffic:** the time limit cuts the bursts of
sparse traffic to one datagram, so its rate is nearer q = p / (2 - p),
5.3% at a nominal 10%.

**A bug in the core, found by a random seed** (`transfer/near-10`, once
in 8,400 runs): a client's PTO came due as the server's flight arrived,
so probes were owed at Initial. Their datagram also carried the client's
first Handshake packet, which discards the Initial keys, and with them
the probes owed, while it is being built. `send` then counted that
datagram as a probe and left -1 owed. Loss recovery's timer fires only
when none are owed, so it never fired again: a lost Finished was not
sent again, and the connection stalled. The count now stops at 0. A
core test (`probesDiscardInitial`) and a link test
(`probeDiscardsInitial`) pin it; the core one gives -1 without the fix.

**Memory:** a passing run's link and records are let go before the next
begins. Kept to the end, as first written, a seed held about 10 MB
(`mid-5`, 40 seeds: 567 MiB), and 2,000 seeds a point, eight points at
once, ran a 91 GB machine out of memory; now `mid-5` takes 21 MiB at 5
seeds and at 40.

**Weekly:** the `mutation` job runs 500 random seeds a point and
scenario, whatever its other steps did.

**Random seeds against the bound:** 2,000 a point and scenario, not cut
off at the bound, all complete, and none is past it; the nearest are
0.86 (dsl-1), 0.74 (mid-1) and 0.73 (everything). An earlier sweep of as
many (the queue point not yet there, `near-10` stopped at its failure)
found one past it: `both-ways/near-10/966952141` ends, every octet
right, at 1.02 s against 0.92 s, four of the client's ACKs lost in four
PTO rounds, one doubling more than the bound's three. That is chance,
not a stall, so at `near-10` alone a random seed is allowed a fourth
doubling (about 1.8 s; decided by the user, 2026-12-22); the fixed seeds
and the other points keep the bound as planned.

**Mutants:** 28 in the shell's list (the plan's four among them) and one
in the core's, all caught. Not reached by the grid: persistent
congestion, whose mutants are the core suite's.

**Fable's review** (`fable-step4d-ii-review.md`): no error in the fix or
the faults. Fixed from it: a run misnamed in `HYPERDRIVE_LINK_SEED`, or
no seeds in `HYPERDRIVE_LINK_RANDOM`, passed without running anything
(S1); the `queue` point (M1); the faults shown to happen (M2); delivery
times in the one-seed-twice test (M3).

### As built: part 4d-iii, the handshake cases, 4c's owed tests, 3d-i's eight (2026-12-22)

Tests only; the core and the shell are unchanged.

**The handshake cases** (`LossCaseTests`, each loss chosen by hand):
- The client's Initial lost: at its PTO (30 ms, three initial RTTs), two
  padded Initials, the ClientHello and then a PING, as 4b-ii decided for
  a second probe with nothing left to take.
- The server's whole first flight lost: sent again at both levels.
- The client's ACKs lost with the `rsa5-4096` certificate: the server at
  the limit, its flight not all sent, no timer; silent until the
  client's anti-deadlock probe, a Handshake packet from a client with
  nothing in flight there, which validates it and lets the rest go.
- The server on its timers alone: PTOs 30 ms on and doubling, three or
  more, its probes going until less than a datagram of the allowance is
  left, then no timer; completed once the client is heard. The client's
  first datagram arrives three times, for the allowance: with one, the
  first PTO's two probes spend it all.
- A Retry, and the client's next Initial lost: both probes go to the
  Retry's connection ID with its token.

**4c's owed tests:**
- In the core: the PING that waited out the window's hold goes with the
  first ACK once it lifts (`pingAfterHold`); a probe past the window is
  held by the amplification allowance all the same
  (`probeHeldByAllowance`).
- Beside a shell: one ACK frees a full window, the others held back, and
  ten datagrams go, the other ten 1 ms on with nothing delivered between
  (`burstHeldBack`); on 10 ms each way, one datagram lost halves the
  window once, exactly, and it then grows by no more than two datagrams
  in any round trip (`windowRegrown`; about one, in fact).
- The 20,000 tier stays owed (G12).

**3d-i's tests on a lossy link:** seven of the eight, each on the grid's
"everything" point with seeds 1, 2 and 3, asking only that everything
arrives exactly and is freed at both ends, with `linkOk`, and that the
link did lose and duplicate something. The eighth, the wire check, reads
made-up records and has no link. "Reordered" reverses what is in flight,
16 at a time, on top of the link's own faults (`reorderQueue`), since few
deliveries on such a link are due at once; that it happened is shown by
datagrams delivered sooner than the link's 25 ms.

**Control frames lost** (Fable's review, G1: on those seeds no
RESET_STREAM, STOP_SENDING or MAX_STREAMS is lost where it matters):
each, with every datagram that carries it at first, is lost by hand
between two shells, sent again and acted on.

**The harness** gains `timerAt`, `fireTimer` and `reorderQueue`.

**4b-i's surviving mutant** (its review's E1) was left for this link, and
the link does not reach it: it survived the whole shell suite with 20
random seeds a point. A core test builds the case instead
(`lostFinsNoRoom`): a lost stream whose resend leaves the packet less and
less room, and two lost fins alone behind it.

**Mutants:** 14 in the shell's list and three in the core's, all caught,
each by the new tests run without the others. The suites: 106 tests in
the shell's, 389 in the core's.

**Fable's review** (`fable-step4d-iii-review.md`): no error, nothing
wrong in the core. It read 4d-ii's test changes made after its review
too. All taken: `serverAlone`'s doubling was unfalsifiable, one PTO
firing (C1); the control frames above (G1); the reversal shown (G2); the
server's own PTO pinned as what sends its flight again (G3); 4d-ii's
check that no handshake is confirmed sooner than the delays allow is now
two round trips, not one (S4).

### As built: part 4d-iv, aioquic's drops (2026-12-22)

**The drops** (`Drops` in the interop driver): one datagram in ten, each
way, in 4d-ii's bursts of one to three within a millisecond, by a seed.
Only datagrams wholly of 1-RTT packets with no close, once our side is
confirmed and until the application is done. A dropped datagram is
recorded with its packets and marked; one of ours goes no further than
the record, one of aioquic's never reaches our shell.

**Runs 19 to 22** are runs 13 to 16 (streams echoed, each side the
client; resets and stops, each side the client) with drops, asking only
what loss cannot change. The loss witness (`lossRecovered`):
- something ack-eliciting was dropped each way;
- the numbers missing from aioquic's packets are those dropped, and no
  more besides than we could not read;
- the 1-RTT packets aioquic declared lost, which the peer now reports by
  number, are all among those dropped, and every ack-eliciting one
  dropped is among them (stronger than the plan's "at least", for which
  a count would have done);
- the same of ours, by our own account: what we declared lost was all
  dropped, and every ack-eliciting packet dropped was declared lost. The
  runs with no drops require that we declared nothing lost;
- none of ours dropped was acknowledged;
- what each of ours dropped carried is in a packet whose acknowledgement
  came after the drop (`notResent`): STREAM ranges and fins, limits (or later
  ones), RESET_STREAM, STOP_SENDING, HANDSHAKE_DONE. Exempt: a stream we
  reset, a limit or STOP_SENDING for a stream whose final size reached
  us, and the BLOCKED frames, which go again only while true. Run 19
  shows it bites, on made-up packets.

The plan had that packet be a later one. That would be wrong: when
aioquic's ACK is dropped, our PTO's probe repeats a packet that did
arrive, and if the probe is dropped too, the next ACK settles both and
nothing goes again. A copy acknowledged before the drop does not count.

In 16 passes of runs 19 to 22, eight with every core kept busy, from 35
to 64 of our packets were dropped a run and from 17 to 61 of aioquic's,
at least 9 of them ack-eliciting each way. The runs took 0.9 to 2.4 s on
the quiet machine and up to 7.2 s on the busy one, of the 20 s limit.

They are done when we owe nothing and no datagram has come or gone for
500 ms, so that aioquic has found its own last losses.

**Our side closes every stream run now but 18,** 100 ms after the last
datagram. aioquic's client used to close 100 ms after its last stream
ended; with four more runs beside them, runs 13 and 17 were still having
their last MAX_STREAMS acknowledged at that point and failed. Run 18
keeps aioquic's close, so that our server still drains with streams just
freed; its client now closes once it has had nothing in flight, no ACK
to send and no datagram for 100 ms (`--settle`), and the run checks how
we drain.

**The ACK Delay check** (3.4's G4), on every stream run:
- ours, decoded, is the time from the largest's arrival to the ACK's
  sending, to the field's unit of 8 µs. The plan allowed the longest
  turn; the driver gives the core the times it records, so nothing need
  be allowed, and a delay of zero is caught too;
- ours again, as aioquic decoded them, by its qlog. This holds because
  our exponent is the default 3: aioquic 1.3.0 reads every peer's field
  with 3, whatever exponent it was sent;
- aioquic's, as we read the field, is what its qlog says it put in, and
  at most the time from our sending the largest to the ACK's arrival.

**A bug in the shell, found by these runs on a busy machine.** An ACK's
delay had passed when the peer's close arrived. The step for the
datagram sealed the ACK, the next step, in the same entry, drained, and
the caller was given the ACK to send, from the draining state, where
RFC 9000 Section 10.2.2 allows nothing. The shell now drops what an
entry sealed before it drained. `closeAsAckDue` failed before the fix.
It failed handshake runs 1 and 2, the driver no longer having the key to
read the packet back, and may be the handshake failure seen once in 290
runs in part 3d-iii, whose output was not kept.

**Checked:** 23 interop mutants, 12 of them new here, and the shell
fix's mutant, all caught. Fable reviewed the build
(`fable-step4d-iv-review.md`) and found no error; all taken but one.
Clearing what is sealed at `Closed` as well as on draining was left out:
no entry can seal a datagram and then end, so no test could show it.

### As built: part 4d-v, ngtcp2's timerless case (2026-12-22)

**The event** `AckAllBut` acknowledges all each server sent but one
packet, never acknowledged after. It names the packet by what it carried
(`Losing`: HANDSHAKE_DONE, a stream's STREAM, RESET_STREAM or
MAX_STREAM_DATA, MAX_DATA, MAX_STREAMS), not by position as planned: our
core sends some ACKs alone, in packets ngtcp2 does not have, so
one position is different content on the two sides. Fixed scenarios
only; the generator never makes one. No `Wait`, so no time threshold or
PTO. Frames may follow the ACK in its packet.

**Three corrections to the plan,** which spoke of echo packets:
- Neither application sent any data, only fins and resets. A scenario
  now has a reply (`scReply`), sent before the fin by both; 0 in the
  random ones.
- ngtcp2 never sent HANDSHAKE_DONE here: its handshake queues it, and
  the shim sets the state after the handshake by hand. The shim now
  queues it the same way.
- The harness saw only the numbers of ngtcp2's packets. The shim now
  keeps the frames of each packet written, read with our decoder, and
  each step has both sides' packets.

With these, the 2,000 random scenarios of the suite and 2,000 more in a
survey still found nothing unexplained. The
key-update differential (`ConnDiff`) uses the same shim, so ngtcp2 now
sends HANDSHAKE_DONE there too; its tests pass as before.

**Ten cases of one packet lost,** each with four later ack-eliciting
packets from each side (a STOP_SENDING answered with a RESET_STREAM,
which frees no stream): HANDSHAKE_DONE; a reply of 600 octets with its
fin; the last packet of a reply of 3000; a fin alone; RESET_STREAM;
MAX_STREAM_DATA; MAX_DATA; MAX_STREAMS; and an older MAX_STREAM_DATA and
an older MAX_DATA, a newer one having been sent. In each, for each side:
- what it sends in the same step, ACKs and padding aside, is what the
  lost packet carried and nothing else, less any superseded limit;
- once everything else is acknowledged, no more of that kind, and the
  stream of the STREAM and RESET_STREAM cases is freed, which needs the
  second copy acknowledged.

The frames of the kind lost are also the same on both sides, except in
three cases: the reply of 3000, which they cut differently, and the two
older limits, as ngtcp2 raises a limit after a quarter of its window and
ours after half.

**The threshold's edge:** with two later packets acknowledged neither
side sends HANDSHAKE_DONE again; with a third, both do. ngtcp2's
threshold is the larger of 3 and half the datagrams in flight, so they
agree only with fewer than eight in flight, as here.

**One difference, from the source, which no case reaches:** when a
MAX_STREAM_DATA is lost and a higher one is due when the next packet is
built, ngtcp2 1.23.0 sends both and ours the higher alone. For MAX_DATA
both send only the higher. The case that tries it has the raise come of
data in the ACK's own packet; ours has sent the lost one again before
the application consumes that data, so both send both. Either is
allowed: the receiver ignores a limit that is not higher.

**Checked:** 26 mutants of this suite, 13 of them new here, and the new
core mutant, all caught. Fable reviewed the build
(`fable-step4d-v-review.md`) and found nothing wrong in the shim or the
harness; all taken. From it: the comparison of the whole packet, not
only the kind lost; the threshold's edge; the fin alone and the older
MAX_DATA; a packet already acknowledged never chosen to be lost. One
mutant could not be caught here, a lost range starting too early, as the
ACK that shows the loss also acknowledges all before it. It showed a gap
in the core's own tests, which now have a test and that mutant.

### Plan: part 4e, path MTU probing, the core's half (2026-12-22; revised after Fable's review and a survey)

Decided before (Q12; "Decided by the user (2026-12-16)", 11): probes of a
fixed list after confirmation, largest first, each at the smaller of its
size and the peer's max_udp_payload_size; three losses fail a size; no
congestion response to a probe's loss; the windows recalculated at a new
size. This section settles what those leave open. P1 to P4 are for the
user. The survey of nine stacks is `~/src/quic-survey/notes/step4e-pmtu-survey.md`;
Fable's review is `~/src/quic-survey/fable-step4e-plan-review.md` (F1 to
F19 below), and its second review, of this revision, is
`~/src/quic-survey/fable-step4e-plan-rereview.md` (its findings are in).

**The state,** new and pure (`PathMtu.hs`), one for the connection's one
path (step 5 moves it into the path's slot, from 1200 again on a new IP
address: GAP-8, still open):

    data PathMtu = PathMtu
      { pmSize       :: !Int                    -- the path's datagram size: 1200 at first
      , pmList       :: ![Int]                  -- sizes still to try, largest first
      , pmLosses     :: !Int                    -- probes of the first of them lost
      , pmOut        :: !(Maybe (Word64, Int))  -- the probe in flight: number, size
      , pmFrom       :: !Word64                 -- probes numbered below this say nothing
      , pmSearchAt   :: !(Maybe Time)           -- after a fall: no probe before this
      , pmBursts     :: !Int                    -- P2's loss events in a row
      , pmLargeAcked :: !(Maybe Word64)         -- the last packet above 1200 acknowledged
      }

One probe is in flight at a time. The list is built at confirmation, when
the peer's parameters are known, and `pmFrom` set to the space's next
number: each size cut to the peer's limit and to
ours (`csMaxDatagram`), those at or below 1200 and repeats dropped.
Section 14.3.1 allows a start at completion; confirmation is Q12's.

An acknowledged probe numbered `pmFrom` or above, late or not, raises
`pmSize` to its size if larger and drops from the list every size not
above it; the list is sorted, so none is left. A lost one counts only if
it is `pmOut` and of the list's first size; the third drops that size.

**P1. The list.** Q12's wording is one size a family (1472 over IPv4,
1452 over IPv6), so any path under Ethernet's 1500 stays at 1200.
Recommended: IP packets of 1500, 1492 (PPPoE), 1420 (WireGuard), 1380
(tunnels: in neqo's table, from a published measurement; ngtcp2 has 1390)
and 1280 (IPv6's minimum), less 28 octets over IPv4 and 48 over IPv6:
1472, 1464, 1392, 1352, 1252; and 1452, 1444, 1372, 1332, 1232. The
family is the remote address's; an IPv4-mapped IPv6 address counts as
IPv4. On a path of only 1200, fifteen probes are lost before the search
ends. None of the nine stacks tries only one size by default.

**P2. A path that shrinks (a black hole).** Nothing decided handles it.
After a raise, a route change to a smaller MTU loses every full
datagram. Recommended: fall to 1200 on either of two signs, both only
with `pmSize` above 1200:
- the PTO has expired three times in a row (lsquic's falls at its third
  timeout too). The fall comes before that expiry's probes are built, so
  they are of 1200. This is the one-way transfer, where no ACK comes;
- four loss events in a row, each with every lost packet in flight but
  MTU probes larger than 1200 and at least one of them newer than
  `pmLargeAcked` (after s2n-quic's rule and quinn's). Lost ACK-only
  packets are not in flight and say nothing. An ACK of a packet above
  1200 numbered past the last, a probe or a late one among them, sets the
  count to 0, and is taken before the losses the same ACK declares. This is a response sent in small chunks:
  the short datagrams are acknowledged, which resets the PTO count, and
  the full ones are lost for ever (F4).

At a fall `pmFrom` becomes the space's next number, `pmOut` is cleared,
the list is built again, and no probe goes for 60 s (quinn's and
s2n-quic's; `pmSearchAt` is only read when a probe is considered, so it
arms no timer). The fall itself leaves the window. After the PTO's sign,
though, the next ACK finds losses over 7 x PTO, more than persistent
congestion's 3, and the window collapses to 2 x 1200; that is Section
7.6.2's MUST (F7). (As built: only when the data lost was sent over some
time; see below.)

**P3. When a probe goes.** At the start of a send, after a PTO's probes
and before the datagrams of what is owed, if: confirmed; the space's next
packet number is 30 or more (`csMtuProbeAfter`, a knob for tests only;
lsquic's rule, and as there ACK-only packets count); none in flight; the PTO count is 0; `pmSearchAt` is past; and the brakes admit
its own size, not `pmSize` (F8): octets in flight plus the size within
the window, the pacer's tokens or the burst's room for the size, and the
record count. Sent, it spends the pacer's tokens and the burst's room, as
any packet and unlike a PTO's probe.
So a short connection pays nothing and a first response keeps its whole
window; a long transfer spends its first 36 kB or so at 1200. It is
opportunistic: a probe held back arms no timer, is not something owed
(`sendStop`), and goes with some later step.

**P4. On by default, with a limit.** `csMaxDatagram :: Int`, the largest
datagram we send; 1200 turns probing off, as ngtcp2's
max_tx_udp_payload_size. Values are held to 1200 to 16383, the most a
two-octet Length can say, which `packet` and `cryptoFrames` assume; their
comments say so (F6). Recommended: 1472 by default, but **not before step
6**. Section 14: "UDP datagrams MUST NOT be fragmented at the IP layer",
and without the don't-fragment bit a probe can be fragmented, put
together and acknowledged. So `defaultConnSettings` has 1200 until step
6's driver sets the bit, and its comment says that a driver must set it
to go higher (F1). HANDOFF lists the change of default under step 6.

**The probe:** a datagram of one 1-RTT packet, PING then PADDING to the
exact size, and nothing else (Section 14.4); no ACK in it. Its own
builder, `probePacket`, since `packet` adds what is owed (F9); it shares
the numbering with its skipped numbers, the header, the confidentiality
limit and the sealing. Its record carries `CarriedMtuProbe size`:
- `takeable` excludes it: a PTO's probe has nothing to take from it, and
  sends new data or a PING, which draws the ACK that shows the loss;
- lost, it owes nothing;
- it arms the PTO and gives RTT samples as any ack-eliciting packet, and
  acknowledged it grows the window.

**Loss:** `onLost` leaves probes out of the congestion event, and out of
the ends of a persistent congestion period (R G10a); a lost probe does
not break the run of numbers, since it was not acknowledged (quinn's).
Its octets leave the bytes in flight.

**A new size, `CC.onMtu`:** `ccMds` changes, and the window becomes the
larger of itself and the new minimum (quinn's; F12). The initial window
is recalculated with it (Section 7.2's SHOULD) where it is still read:
the burst limit and the pacer's floor. The window is not raised to the
new initial one: after 30 packets it has nearly always left the old one,
and the raise would be 2720 octets at most. This replaces "raised if
still at the old" (F18 of the step's plan).

**`maxDatagram` splits** (R G10d): `minDatagram`, 1200, for the Initial's
padding, `initialCrypto` and the probe's room at Initial; `pmSize` for
the budget of `datagram`, `windowRoom`, `paceRoom`, `burstLimit`,
`paceAt` and `sendStop`. The close stays within 1200.

**`SendFailed ![(Level, Word64)] !Int`** (F3, F5): the socket refused a
datagram for its size (EMSGSIZE): its packets, as the shell has them in
the `OutDatagram`, and its size. Ignored once closing.
- First each packet is un-recorded, neither lost nor in flight:
  `Space.unrecord` takes it out of the sent records, of flight and of
  `spForgettable` (else the count backstop is short for ever), and puts its number with the skipped ones, so an ACK of it is the
  connection error Section 13.1 asks for; `Recovery.onPacketUnsent` sets
  the timer again, leaving the time of the last ack-eliciting packet.
  What it carried is owed again (`recordsAgain`). The pacer's tokens, the
  burst's room, the anti-amplification count and the idle timer keep what
  was spent. A packet with no record any more is passed over.
- Then the size. The probe in flight's: that size is dropped at once.
  Any other above 1200: fall as in P2, the list built again and then cut
  to sizes below the refused one; the next fall builds it whole. The 60 s
  are not needed here, but keep one rule. 1200 or less: the path cannot carry QUIC, and the
  connection closes with NO_VIABLE_PATH; Section 14.2 has us cease all
  but probes and CONNECTION_CLOSE, and owing the packets again would
  otherwise send them for ever.

Step 6's `SendFailed` uses the same functions.

**Three commits** (F19), each with its tests, mutants and Fable's review:

*4e-i: the probe.* The size split, `PathMtu.hs`, the probe sent,
acknowledged and lost, `onMtu`, the settings.
- `PathMtuTests`: the list for each family and limit, sorted (a peer at
  1350 gets 1350, then 1252 over IPv4, and nothing above); every
  transition, a larger probe's late ACK with a smaller in flight among
  them.
- Core: the probe's octets; that none goes before confirmation, before 30
  packets, with one in flight, with the PTO count above 0, above the
  peer's limit, or past the window, tokens or burst for its own size; the
  size of every datagram after it; three losses, each with the window and
  ssthresh unchanged; a run "big, probe, big" that is persistent
  congestion and a "probe, big" that is not; a probe across a key update.
- The oracle: a probe flag on its sent packets, `max_datagram_size` as
  state with an event for its change, in the random comparison and beside
  each shell. The feeder takes the size and the probe's number from the
  core, not from the wire. A lost probe is still in the lost set; only
  the congestion event leaves it out.
- The harness sets `csMaxDatagram` to 1472, since the default is 1200
  and its link cannot fragment; the tests that pin sizes set 1200. A new
  invariant: no datagram past the sender's size but its probe.
- `Thunks.hs` gets a row for `PathMtu`.

*4e-ii: `SendFailed` and the fall.* Each case of `SendFailed`, and while
closing; the oracle's `Unsent`; an ACK of an un-recorded number; the fall
by each sign, with every full packet's contents sent again once at 1200;
a lost probe's late ACK before a fall and after it; the 60 s; an idle
timeout long enough for the third expiry (past 7 x PTO).

*4e-iii: the link and a peer.* The lossy link's MTU per direction
(`faMtu`): each side ends at the largest size its direction carries, with
and without loss; the MTU cut in the middle of a one-way transfer, and of
one in small chunks, both of which complete. The random cases draw
`csMaxDatagram` from 1200 and 1472. aioquic: one run with probing on, its
test socket with the don't-fragment bit, the size read from both sides.
The ngtcp2 differentials stay at 1200. Allocation compared for the send
path.

**As built, 4e-i (2026-12-23).** `PathMtu.hs` is the search;
`Connection.mtuProbe` builds the probe; `mtuAcked` and `mtuLost` give the
search its acknowledgements and losses. At an ACK the order is: the
losses and the growth at the old size, then the new size (`onMtu`), then
what the streams and the lost records owe. Where it differs from the plan:
- `pmSearchAt`, `pmBursts` and `pmLargeAcked` come with the fall, in 4e-ii.
- `csMaxDatagram` is not clamped to 1200 to 16383: a limit below 1201
  leaves nothing to try, and no size of the list is above 1472 whatever
  the limit.
- "Confirmed" is no condition of its own: the list is empty until
  confirmation builds it.
- An acknowledged probe empties the list outright. Any larger size was
  given up before a smaller was tried.
- A probe the confidentiality limit refuses only does not go. What is
  owed meets the same limit in the same step, and closes the connection
  if it must.
- The shell tests that name 1200 were left at 1472: each passes, and none
  depends on the size staying 1200. The core tests keep the default, 1200.
- The thunk check is in `PathMtuTests` (every transition, and the state a
  connection holds with a probe in flight), not a row of `Thunks.hs`.
- Beside the plan's tests, "both roles open" checks that both shells end
  at 1472.
- "Acknowledged it grows the window" holds only when the send stopped at
  the window. Most probes go in a send with nothing more to send, which
  is application-limited.

Fable reviewed the build (`~/src/quic-survey/fable-step4e-i-review.md`)
and found nothing wrong in the core; its test findings are taken, among
them that the feeder follows a new size only on the ACK of a probe of it.
Left for later:
- 4e-ii: the harness judges a datagram by the size after the shell's
  whole entry, so a fall inside one would be misreported; judge each step.
  The feeder's check, which allows raises only, must allow the fall.
- 4e-iii: `LinkFaults.fullDatagram` and the Mathis bound still take 1200;
  take the link's MTU.

**As built, 4e-ii (2026-12-23).** `PathMtu.fall`, `lossEvent`,
`largeAcked` and `refused` hold the rules; `Connection.fallBack` is the
fall, reached from `recover` (the third PTO), `mtuLost` (the fourth loss
event) and `sendFailed`. What the plan left open, or has otherwise:
- A loss event of large packets, none newer than the last large packet
  acknowledged, ends the row, as every loss that is no sign does.
- A refusal at 1200 or less closes at once. The packets are not
  un-recorded first, since nothing reads the records after a close.
- A refusal cuts the list to the sizes below it in every case, and ends
  a probe in flight that is not smaller. So the second refusal of a batch
  sent before the fall gives up nothing it should not.
- An ACK in a refused packet is not owed again, as in a lost one: the
  next ACK covers what it did, when one is next due. If the peer has
  nothing more to send, that costs it a PTO. Owing it again needs a flag
  on every sent packet's record, too much for so rare a case.
- "The next ACK finds persistent congestion" holds when the data lost was
  sent over some time. Data sent all at one instant is lost over exactly
  three PTOs, and Section 7.6.1 asks for more; the window is then halved,
  as for any loss.
- The feeder judges each datagram by the size after its step, not the
  shell's whole entry; the harness keeps only the check of the peer's
  limit. The model falls by itself at the third PTO, whatever the core
  did, and follows the core elsewhere only with a sign it saw.
- The harness has a socket that refuses (`socketTakes`): "sockets that
  refuse large datagrams" runs a transfer at 1300 octets, then at 1200.
- The random comparison acknowledges the newest packet alone at times.
  Un-sent packets break up runs of lost numbers, and persistent
  congestion had become too rare for its coverage check.

Fable reviewed the build (`~/src/quic-survey/fable-step4e-ii-review.md`)
and found nothing wrong in the core. Three mutants it expected to survive
did; each has a test now. Two more tests come from its reading: the burst
sign's data sent again once at 1200, and a lost probe's ACK after a fall.

**As built, 4e-iii (2026-12-23).** Tests and the interop runs only; the
library is unchanged.
- A full datagram of the link (`LinkFaults.fullDatagram`) is its MTU, or
  1472 without one; the least queue and a burst's time follow it. The
  Mathis bound takes the size the narrower direction ends at, and the
  lossless twin's limit has time for the probes too large.
- The grid has a point "narrow", 1400 octets down and 1300 up. An odd
  seed searches up to 1472; an even one stays at 1200. The random
  handshake cases and the echo runs draw the limit from the same two
  (no handshake case lasts to a probe).
- `PathMtuShellTests`: over 1400 and 1300 the sides end at 1392 and 1252,
  without loss and with 5%, and only probes are too large, three of each
  size given up. The link is cut to 1200 (`Harness.linkCarries`) a third
  of the way through 900 KiB: put at once, the third PTO falls; put 2000
  octets each 5 ms, whose short datagrams bring ACKs, the four loss
  events do. Each falls once, sends nothing larger after it, and
  completes.
- Interop run 23: our client uploads 4 x 128 KiB to aioquic. One probe
  goes, PING and PADDING in 1472 octets, before any other datagram above
  1200; more than 100 full ones follow, and aioquic reports 1472 as the
  largest received (`largest-received`, new in `scripts/aioquic-peer`).
  Loopback carries any size, so the don't-fragment bit is set in this run
  but not shown to matter; that is the driver's, in step 6. aioquic's own
  datagrams stay at its default, 1200.
- On an idle connection the search goes on by itself, by the PTO after
  each lost probe: at most 15 probes, each with the PTO's PINGs, then
  quiet.

Allocation of the server's shell calls, over 40 MiB sent on one stream,
in bytes a datagram (before is `3bb0a94`):

| data put | before, 1200 | now, 1200 | now, 1472 |
|---|---|---|---|
| 64 KiB at a time, not paced | 58,772 | 61,270 | 61,895 |
| 64 KiB at a time, paced | 58,959 | 61,638 | 61,978 |
| 2000 octets at a time, paced | 68,967 | 72,031 | 72,204 |

So 4e costs about 4% more a datagram at 1200. At 1472 an octet sent
in a bulk transfer costs 15% less than before (42.9 bytes against 50.2). Leaving
`Conn` uncopied where an ACK or a loss changes no path MTU state was
tried: 0.6% of the total in one case and 0.1% in the other, not kept. The
rest of the rise was not traced; the whole figure is for the performance
work.

Fable reviewed the build (`~/src/quic-survey/fable-step4e-iii-review.md`)
and found nothing wrong; the check that nothing larger goes after the
fall is from it. The two guards of the burst sign (one packet newer than
the last large one acknowledged, and the reset at such an ACK) cover for
each other on these links; the core's tests hold each alone.

### Plan: part 4f, loss recovery and congestion control against ngtcp2 (2026-12-23; reviewed twice by Fable)

Step 4's arithmetic is held by one oracle, `RecoveryModel`, and the
oracle's author also wrote the core: a passage of RFC 9002 misread the
same way in both is caught by nothing. aioquic and the lossy link show
that transfers finish, not that the figures are right. ngtcp2 is an
independent reading of the same appendix, and the differential already
runs it. Tests only; the library should not change. F1 to F3 are for the
user. Fable's review is `~/src/quic-survey/fable-step4f-plan-review.md`;
it ran the doubtful cases against ngtcp2, and found no row of the table
to be a mistake of ours.

What follows was read in ngtcp2 1.23.0, the version the differential
shell pins, not in the survey's newer clone.

**F1. One sender and its shadow.** Two servers each sending as they like
choose different packets, so after the first round trip every figure
differs and nothing can be compared. Recommended instead: ngtcp2 sends,
and our loss recovery shadows it. Each packet ngtcp2 writes is recorded
in our `Space` and `Recovery` with its number, size and time; both then
take the same ACKs and the same timer firings, on one explicit clock.
4a-iii does the same with the model beside each shell. What the shadow
leaves out, our connection's own use of `Recovery`, is what 4a-iii holds.

**F2. The known differences go in the model, not in a list of excuses.**
A difference in one event stays in the state: after one excused window,
every later window differs. Recommended: `RecoveryModel` takes a set of
numbered departures (D1 to D10 below), each the smallest change that
makes it do what ngtcp2 does. After every event two things are checked:

- ngtcp2's state is the model's with the departures on;
- our state is the model's with none.

Nothing is masked and nothing is copied across to get back in step. In a
schedule that meets no departure the two models are one, so ours is
ngtcp2's directly; the share of such schedules is a coverage figure. A
schedule meets a departure when the model with it off differs at some
event from the model with all of them on. A
departure must also be needed: with any one off, a named scenario fails.
Without that rule, a mistake of ours could be entered as a departure of
theirs. The rule does not stop a departure wider than ngtcp2's own rule,
so each departure's boundary has mutants too. Each states the section of
RFC 9002 that it departs from or that leaves the choice open.

The model is given one thing read from ngtcp2 rather than worked out from
the shared events: which packets a PTO's write reclaimed (D10), since it
does not know what packets carried. There the comparison shows nothing,
so nothing else may be added to that list.

**Compared after each event,** ngtcp2's from `conn->cstat`, its Reno state
and its list of sent packets: latest, smoothed and least RTT and the
variation; the first sample's time; `pto_count`; the loss time and the
loss detection timer; bytes in flight; the numbers in flight, so which
were declared lost; the window, `ssthresh`, the recovery period's start,
and congestion avoidance's remainder. ngtcp2's unset values, all
UINT64_MAX, are "none"; the least RTT is compared only once there is a
sample. The timer is `cstat.loss_detection_timer`;
`ngtcp2_conn_get_expiry` also counts the lost records' expiry.

**Alike by reading,** so expected to agree with no departure: the RTT
formulas and their rounding, with the delay cut to `max_ack_delay`; the
loss delay, 9/8 of the larger RTT and at least 1 ms; the PTO and its
doubling; slow start by octets; congestion avoidance with a remainder;
the initial window (12,000 at 1200) and the least one; a packet sent at
the instant recovery began is in recovery; acknowledged packets taken
lowest number first.

**The departures expected,** from the source:

| | ngtcp2 1.23.0 | ours |
|---|---|---|
| D1 | the packet threshold is floor(floor(in flight / 1200) / 2), from 3 to 256, in flight taken after the ACK's packets left and before the lost ones do | 3 |
| D2 | an ACK's acknowledged packets raise the window, then its losses halve it | the losses first (A.7), so those packets are in recovery |
| D3 | `ssthresh` is the new window, never under two datagrams | half the old window (B.6); they differ under four datagrams |
| D4 | a write that sent nothing, with room in the window and either avoidance or under half of it in flight, sets a mark at the octets delivered plus those in flight, at least one; packets sent while it stands do not raise the window; an ACK taking the delivered octets strictly past it clears it | judged once at the ACK, from why the last send stopped |
| D5 | persistent congestion at a duration equal to the period, from packets sent at the first sample or later | longer than the period, sent after the sample |
| D6 | its run starts at the newest lost packet and passes over ones lost in earlier events that ngtcp2 still remembers | any run lost in one event |
| D7 | after persistent congestion the RTT is the initial one again at once and the least RTT none, so the next detection and the PTO use it, though the loss time just set stands; the remainder is kept | the old estimate until the next sample, the remainder zero |
| D8 | a late ACK of a packet still remembered as lost counts its octets as delivered, zeroes `pto_count`, runs loss detection, drops the probes owed and sets the timer again; it raises the window only if persistent congestion has cleared the recovery period | nothing: the packet has left A.1's records |
| D9 | a sample only if the ACK's largest is the largest ever acknowledged | if it is newly acknowledged (Section 5.1): an ACK overtaken by a later one can give one |
| D10 | the PTO is armed only for packets no PTO has reclaimed. The write after a firing reclaims, oldest first, until each probe owed carries something, and marks every packet it passed; if nothing is reclaimed and nothing unmarked is left, no probe goes, the timer is off and `pto_count` 0 | for any ack-eliciting packet in flight |

D6 and D8 rest on what ngtcp2 remembers as lost, which the model keeps by
ngtcp2's two rules: a record goes at the start of an event three PTOs
after its loss, before a loss timer due at the same event fires, and at each loss detection the oldest go past D1's
threshold in number.

D10's last clause needs two probes carrying the same data, one of them
acknowledged alone, and then the next PTO.

Not reached, so not entered:
- the least sample of 1 ns, and the samples ngtcp2 ignores before
  confirmation;
- `pto_count` left at up to 2 by an ACK of probes alone: only a PING with
  no data counts as such a probe, and here every probe carries data;
- a run ending in a packet that is not ack-eliciting, for which ngtcp2
  has no condition: here every packet is ack-eliciting;
- skipped numbers. ngtcp2 keeps a record of no octets for each, which can
  arm the loss timer by itself; with the shim's random octets the first
  is packet 93. The shim turns skipping off; ours is held by 4a-ii.

**The shim** (`test-ngtcp2/conn.c`), added beside what the other
differentials use, whose settings stay as they are:
- a server with NewReno (`NGTCP2_CC_ALGO_RENO`; the default is CUBIC), no
  path MTU probes, datagrams of 1200, no idle timeout, no skipped numbers
  (`skip_pkt.next_pkt_num` at INT64_MAX), and flow control windows no
  schedule fills;
- writing apart from expiry, each packet's number and size, and the
  packets reclaimed (the records' flags before and after);
- `ngtcp2_conn_handle_expiry` before every event when it is due, for the
  loss timer and the lost records both; the state above read in one call;
- the peer's packets carry an ACK alone. `payload` adds a PING to each,
  which would make ngtcp2 send ACK-only packets, in none of its records.

ngtcp2 paces only if the application asks it to (`next_ts` stays unset),
and the shim does not.

A write always runs until ngtcp2 sends nothing more; fewer packets come
from queueing less data. How many it sends is ngtcp2's to say: lost data
goes again first, and probes pass the window. Our `ctxSendStop` is then
`Window` when our octets in flight are at or past our window, and
`Drained` otherwise. D4's mark is set there too, from ngtcp2's figures. ngtcp2 never cuts a packet to fit
the window's last octets.

**Schedules.** Events: queue data for n packets and write; queue a short
packet's and write; wait; ACK chosen packets with a chosen delay;
deliver an older ACK late; go to the timer, or past it, and fire. A
passed timer always fires before the next event, on both sides.
- Fixed scenarios, one or more for each departure, and for "alike" only
  the boundaries: a packet sent at the instant recovery began, the loss
  delay at 1 ms, a delay above `max_ack_delay`. Each is short enough for
  its figures to be worked by hand from the RFC and written in the test,
  as a third opinion. D7's runs on to the firing after the reset, which
  loses nothing in ngtcp2; its remainder needs a loss reaching back
  before the current recovery period. D8's has `pto_count` at 1 first.
- Random ones, about 60 events, half of them kept to bulk data, in-order
  ACKs and under eight datagrams in flight at a loss, where the
  departures are rare. Coverage is required of each departure, of
  schedules with none, and of slow start, avoidance, recovery entered and
  left, loss by threshold and by time, second and later PTOs,
  persistent congestion, a loss timer that lost nothing, and a PTO that
  sent nothing. Late ACKs and ACKs of one probe alone come often enough
  for the last.
- `NGTCP2_SURVEY=N`, as the streams have it, runs N random schedules and
  lists what differs; a second variable names departures to turn off.

**Mutants,** in `mutants-ngtcp2`: of `Recovery.hs` and `Congestion.hs`
(each formula of "alike"), of `RecoveryModel.hs` itself, and of each
departure's boundary (D1's clamp, D4's half window and strict clearing,
D5's equality, the lost records' two rules, and so on). The second kind is
the point of the part: today a mutant of the model is caught only by its
disagreeing with the core. All are of a confirmed server's application
space. `applicationLimited` is not checked here: the plain model takes
the core's verdict, and Section 7.8 leaves the test open.

**A disagreement not in the table** is settled by the RFC's text, with
aioquic's `recovery.py` read as a third opinion. If ours is wrong, the
core, the model and a named test change together, as their own commit.

**Not in 4f:** the client's side and the Initial and Handshake spaces
(4a-i's model has them; ngtcp2's shim starts confirmed), ECN, path MTU
probes, skipped numbers, CUBIC, the pacer (RFC 9002 gives no figures to compare).

**F3. When, and in what parts.** Recommended: after the fixes from the
full review of step 4, which may change `Recovery.hs`, and before step 5.
4f-i: the shim, the shadow, the departures and the fixed scenarios.
4f-ii: the random schedules, the survey mode and the mutants. Both run in
the existing `differential-ngtcp2` check, so CI needs nothing new.

**4f-i as built** (2026-12-23). The scenarios found no mistake of ours,
and no departure missing from the table. Four things learned:
- D8's "drops the probes owed" cannot be seen here: the PTO a late ACK
  sets again is already past, so it fires at the next event and owes them
  again. Only ngtcp2's own write depends on it, which the model is told.
- D1's two floors are one, floor(in flight / 2400).
- Ours takes a sample from an overtaken ACK, and by Section 5.1 may: 52 ms
  after 50 gives 50.25 and a variation of 19.25.
- An event that loses nothing is never persistent congestion, whatever is
  remembered; the model with D6 first got this wrong, and Fable's review
  (`~/src/quic-survey/fable-step4f-i-review.md`) found it.

**4f-ii as built** (2026-12-24). 40,000 random schedules, no
disagreement: ngtcp2 is the model with the ten departures, ours the model
with none, after every event. No mistake of ours was found, and the
table needed no eleventh row. In the tests, 1,000 schedules a run, with
`checkCoverage` of each departure met, of none met, and of the classes
the plan names.
- A schedule's events are resolved against the state they find ("the two
  oldest in flight", "a lost one, late"), so that any part of one is
  itself a schedule and it shrinks. An ACK comes a microsecond after the
  event before it: ngtcp2's least RTT sample is 1 ns, and an ACK at the
  instant of the sending, which no path gives, was the one thing the
  survey first turned up. The generator keeps it out.
- The calm half loses packets with under eight datagrams in flight, and
  passes over so few that both wait for the timer. Nearly all of it meets
  no departure; nearly every wild schedule meets one.
- Of D10, only the end of a write is seen to cancel the timer. An ACK
  that leaves nothing but reclaimed packets with the timer set, or a
  cancel with a loss time standing, never came up, and Fable's review
  argues that neither can here.
- Once D10 has cancelled ngtcp2's timer, ours goes on: a PTO fires at
  each later event, with nothing to send. Both are as their models have
  it.
- `NGTCP2_SURVEY=N` runs N/10 schedules, `NGTCP2_WITHOUT='D4 D6'` turns
  departures off, and `NGTCP2_RECOVERY='[...]'` traces one schedule. With
  any one departure off, some of the schedules disagree, as many as meet
  it: from about 5% (D6) to nearly half (D4).
- The mutants, all caught: 38 of `Recovery.hs` and `Congestion.hs`, 27 of
  the model at each departure's boundary, one of the runner's order. Some
  rest on the random schedules alone. Three of ngtcp2's rules can be seen
  by nothing here, and the file says why.
- Fable reviewed it (`~/src/quic-survey/fable-step4f-ii-review.md`): the
  calm half was not calm (two thirds of it met a departure), one mutant
  was caught on one seed in three (a fixed scenario now has a packet
  acknowledged inside a run of losses), and two coverage classes counted
  too few. All taken. Running the mutants again found another that
  rested on the seed, the RFC's period met exactly; it has a fixed
  scenario too.

## ACK ranges the peer has seen (2026-12-24)

*Since part 5d-i of step 5, what is forgotten here is no longer
acknowledged, but it raises no floor: a late packet is taken. What
follows on the floor, the cost, ngtcp2 and path validation is as it was
before that.*

The full review of step 4 (L3) found that every lossy link brings our
ACKs to the cap of 64 ranges in time, and keeps them there: a packet
number lost is a gap for good, since what it carried is sent again under
another. That is about 130 octets in every ACK. Now each packet sent
remembers the Largest Acknowledged of its ACK frame, and once the peer
acknowledges it (or does so after we declared it lost), the received
ranges up to there are dropped and the floor below which everything is a
duplicate rises to it (RFC 9000 Section 13.2.4). 3 MiB echoed with 5%
lost each way: at most 5 ranges in an ACK on the seeds tried, where there
were 64; the test allows 10.

- **The largest received always stays,** though the peer may have seen it
  acknowledged: packet numbers are decoded from it, and each ACK should
  name it (Section 13.2.3).
- **The cost (until 5d-i): a late packet is discarded.** One never received, that
  arrives once we know the peer has our ACK of a later one, is taken for
  a duplicate. The RFC gives this way of doing it (Section 13.2.3's
  "minimum packet number") and its price, "a minimum of 1 RTT of
  reordering" (13.2.4). A sender finds a packet lost after 9/8 of a round
  trip, so nearly always it has been sent again by then. The exception:
  the way from the peer to us, and the peer's delay in acknowledging,
  together under an eighth of the round trip. There the packet is sent
  again once when it need not have been.
- **Others** (Fable's survey, `~/src/quic-survey/fable-l3-review.md`):
  quic-go does the same. quinn, quiche and s2n-quic keep a window of the
  last 128 packets, msquic a second set of ranges, ngtcp2 the gaps; neqo
  and picoquic do not raise a floor for an ACK acknowledged.
- **Against ngtcp2** the key update differential met it at once: a packet
  held and released late, which ngtcp2 takes and we discard. It is a
  known difference there only for a packet never received, at or below
  the largest number in an ACK of ours that the peer has acknowledged.
  It now ends about a quarter of that differential's scenarios early, so
  3,000 are run where there were 2,000.
- **To decide with path validation** (decided: 5d-i)**:** a client that probes a path slower
  than the one it goes on using, by more than about a round trip of the
  old one, has its PATH_CHALLENGE discarded here for as long as the old
  path is busy. RFC 9000 Section 12.3 warns of it: "Any minimum needs to
  account for large variations in round-trip time". Either the gaps are
  then kept apart, as ngtcp2 does, or the limit is accepted, as quic-go
  does.
- **Nothing new is sent for it.** A side that sends only ACKs has one of
  them made ack-eliciting after 19 (`maxAckOnly`), so its ranges are
  dropped too; if that one is lost, at the next.
- The cap of 64 stays, for a peer that skips numbers or never
  acknowledges us.

## Step 5: the endpoint (plan, 2026-12-24; revised after Fable's review)

What stands between the socket and the connections: routing, admission,
Version Negotiation, Retry, stateless reset, connection IDs beyond the
first, and paths (NAT rebinding and address changes). The pure endpoint
and its crypto shell are new; connection IDs and paths are changes to
the core. The socket itself, the dispatcher thread and the inboxes are
step 6. Two surveys were made for this plan:
`~/src/quic-survey/notes/step5-endpoint-survey.md` and
`~/src/quic-survey/notes/step5-ids-paths-survey.md`. Fable reviewed the
first draft (`~/src/quic-survey/fable-step5-plan-review.md`: 3 errors, 7
concerns, 8 gaps, 8 suggestions); "(F n)" marks a change from its
finding n. What was not taken is at the end. It then reviewed the
revision (`fable-step5-plan-rereview.md`: 1 error, 4 concerns, 5 gaps, 4
suggestions); all of those are taken, marked "(R n)".

### What is decided already

- **Q3, routing:** our IDs, and the clients' original IDs by (client
  address, ID), for Initials only and until the connection closes. A
  route is in place before the next datagram, and before an ID is
  announced.
- **Q5, connection IDs:** 8 octets, seven of them random; we offer
  `active_connection_id_limit` 4 and issue up to min(the peer's, 4), at
  the handshake's end and then one for one; at most 4 of the peer's kept
  and at most 8 RETIRE_CONNECTION_ID frames outstanding.
- **Q6, stateless reset:** for short headers of unknown IDs only; the
  token HMAC-SHA256(key, ID) cut to 16 octets; always smaller than its
  trigger. The client's resets are looked for before we answer.
- **Q7, Retry:** above 100 handshakes in progress, or 10 for one address
  or /64; new connections dropped above 1000; a setting that forces it;
  tokens valid for 10 s.
- **Q8:** Version Negotiation only for 1200 octets or more; two token
  buckets; the port rule.
- **Q9:** 10,000 connections, then CONNECTION_REFUSED; one PATH_RESPONSE
  a path; a retired ID's route kept one PTO; 4 paths.
- **Q10, Q14, paths:** three times what a path received until it is
  validated, by a matching PATH_RESPONSE only; other addresses dropped
  before confirmation; the switch at once on a non-probing packet with
  the largest number; both the new and the previously active path
  challenged; back to the old one on failure. `disable_active_migration`
  is not sent.
- **The CVE audit's three** ("Order of work", step 5).

### What this plan changes in them

- **Q3's hash with a random key is not needed.** The first-flight map is
  an ordered `Map`: it compares keys and does not hash them, so chosen
  IDs cannot make it slow. At 10,000 connections a lookup is about 14
  comparisons, for Initials only. Our own IDs are 8 octets, seven of
  them random, so their map is an `IntMap` keyed by the ID as a number.
- **Q5's first octet** (question 1).
- **Q7's token starts with four fixed octets,** not one type octet. A
  token that starts otherwise counts as no token; one that starts so and
  does not open is an invalid Retry token. With one octet, one in 256 of
  the tokens another server gave (a NEW_TOKEN from what ran on this
  address before) would close the connection.
- **Q7's key** is not replaced by an event: the key for each 2 minutes
  is HMAC-SHA256(token key, the period's number), so it follows from the
  time the step is given. This period's and the one before are accepted
  (msquic's way). The token key is from `RAND_bytes` at the start of the
  process, as Q7 says, and cannot be configured or shared: the periods
  are counted on the monotonic clock, which starts again with the machine
  (F1, F18).
- **Q14's "we use a spare client ID if there is one"** no longer holds
  when the client kept its own destination ID, as in NAT rebinding: we
  keep ours too, so spoofed addresses cannot use up the supply (ngtcp2,
  s2n-quic, picoquic) (F22).
- **Q14's "otherwise we keep the current one"** holds only in that case.
  A client that changed its ID is question 3.
- **Q14's challenges:** one at once, two when the timer fires, given up
  at three times the timer. The timer is the larger of the current PTO
  and one from the initial RTT. RFC 9000 Section 9.4 says of it "SHOULD
  be set as described in Section 6.2.1 of [QUIC-RECOVERY] and MUST NOT
  be more aggressive", so the wait doubles, and a constant one, as "again
  at each PTO" reads, is not allowed. Two datagrams for an expired timer
  are what an Initial gets.

### The design

**Where it lives.** `Hyperdrive.QUIC.Endpoint` in `hyperdrive-quic`,
pure, as `endpointStep` of `docs/quic-interface.hs`.
`Hyperdrive.QUIC.Shell.Endpoint` in `hyperdrive-quic-shell`: the keys,
the random octets and the building of replies, as concrete IO (the
connection's shell went the same way). It answers `EMakeIds`,
`EOpenToken` and `EHashToken` at once, so the pure endpoint holds at most
one datagram waiting for an answer.

**A datagram, in order** (each a test and a mutant, since the order is
the defence):
1. The port rule, before anything is parsed.
2. The invariant header (RFC 8999). An unknown version: Version
   Negotiation if the datagram has 1200 octets, never in answer to one,
   echoing IDs of up to 255 octets.
3. One of our IDs, or an original ID from its address in an Initial: to
   that connection.
4. Not routed: its last 16 octets against the client tokens held for the
   address and port, whatever the header's form (Section 10.3: "endpoints
   MUST treat any packet ending in a valid stateless reset token as a
   Stateless Reset, as other QUIC versions might allow the use of a long
   header"). One client socket can hold thousands of connections, so the
   tokens are not compared one by one: the endpoint keeps only
   HMAC(key, token) in an ordered map, and asks its shell for the HMAC of
   the 16 octets, if the address has any token (Section 10.3.1 suggests
   this, and timing then tells nothing of a token) (F7). The key is from
   `RAND_bytes` for each process, and the shell hashes a `PeerToken`'s
   token before the endpoint sees it (R5).
5. A short header of 22 octets or more: a stateless reset. Other long
   headers than an Initial: dropped.
6. An Initial: under 1200 octets, or with a destination ID under 8
   octets and no token of ours, dropped. More than 1000 handshakes:
   dropped before any key is derived or token opened. Then the token,
   then `admit`. Only a datagram's first packet decides, so it draws one
   Retry at most (Section 17.2.5.1), and `admit` never gives a Retry for a
   valid token of ours (Section 8.1.2) (F13).

**Admission.** Accept, Retry, refuse or drop, a pure function. The
1000 and 10,000 hold for validated addresses too (s2n-quic's token goes
round its limiter). Handshakes with and without a valid token are counted
apart for each address (question 4). An IPv4 address mapped into IPv6
counts as the IPv4 one. An address's entry goes at 0, so the map is no
larger than the handshakes in progress.

**Tokens** need no new cipher code: `hd_quic_seal` and `hd_quic_open`
with the period's key and 8 octets from `RAND_bytes` where a packet has
its number. A token is, in the clear, the four fixed octets, the low octet
of the period's number and those 8 octets; then the sealed time and
original ID. A period that is neither this one nor the last is refused
before opening (F4). The bucket allows 1000 Retries a second, so the
chance that a nonce repeats is about 4 in 10^10 a period. A counter, as
first written, would repeat as soon as two shells shared a key, and with
AES-GCM one repeat lets tokens be forged (F1). Bound,
as associated data and so at no cost in octets: our address and port
(R12), the client's address and port, its source ID, the Retry's source ID
and the version. The time is the endpoint's monotonic clock; a time ahead
of now is refused. Nothing is stored for a Retry sent. A token can be used
again for its 10 s, by the same address with the same IDs only, and the
first-flight route sends such a copy to the connection it already made:
that is how we "limit" replay (Section 8.1.4). After a Retry that route
has the Retry's source ID, not the original one: a late copy of the
client's first Initial draws another Retry (F15; not always, see "As
built: part 5b"). A Retry's source ID is
compared with the client's destination ID, and drawn again if equal
(Section 17.2.5.1) (F16). New C: HMAC-SHA256 only.

**Refusals** (CONNECTION_REFUSED, INVALID_TOKEN) take from the bucket
first; then the shell opens the client's Initial and answers only if it
is authentic (quic-go does so for INVALID_TOKEN; we do for both, F23).
Not padded: a CONNECTION_CLOSE is not ack-eliciting, so Section 14.1 does
not ask for it.

**Resets we send:** one octet shorter than a trigger of 43 octets or
fewer, else 42. For the client's resets to pass as packets, Section 10.3
says we "SHOULD ensure that all packets" we send have 22 octets more than
the ID length we ask for, 30 for us. Our packets carry the client's ID,
which browsers mostly leave empty, so the shortest packet of an ACK alone
is 23 octets (1 + 0 + 1 + 5 + 16).
- Ack-eliciting packets, and a CONNECTION_CLOSE, get PADDING up to 30.
  A padded close is in flight by RFC 9002's definition, but nothing
  counts it: a closing connection has no recovery (R13).
- A packet of ACKs alone does not: PADDING would make it count as in
  flight (RFC 9002 Section 2), so the window could hold it back, and its
  loss would be a congestion event though the peer need not acknowledge
  it. Its ACK Delay is written as an 8-octet integer instead, 7 octets
  longer, which reaches 30. Section 16 allows it: only a frame's type must
  be in the shortest form (Section 12.4).

**Connection IDs in the core.**
- Ours: a list of (sequence, ID, state). `WantIds` when the handshake
  completes, and one for each retired. None is asked for while 8 retired
  ones still wait out their PTO (picoquic).
- The peer's: at most 4, each with its token and the path using it.
  Retire Prior To is acted on before the new ID is added (Section 5.1.2).
- The sequence numbers already retired are kept as ranges, at most 16,
  beyond which CONNECTION_ID_LIMIT_ERROR: a repeated or late frame then
  queues one RETIRE and no more. An honest peer numbers without gaps.
- The limit of 8 RETIREs counts those sent and not acknowledged, and is
  checked in the one function every retirement goes through (quinn
  misses it on a path change).
- `Opening` gains the sequence number of our ID the packet came to: for
  RETIRE_CONNECTION_ID naming its own packet's ID, and for paths.
- `Carried` gains a new ID and a retirement, both sent again if lost,
  the first only while the ID is not retired. PATH_CHALLENGE and
  PATH_RESPONSE are never carried.
- **The checks, each with a test and a mutant** (F12). PROTOCOL_VIOLATION:
  NEW_CONNECTION_ID from a client whose IDs are empty (Section 19.15); a
  sequence number, ID or token repeated with other contents; a retirement
  of a number we never issued, or of the ID its own packet came to
  (Section 19.16). FRAME_ENCODING_ERROR: Retire Prior To above the
  sequence number, or an ID's length not 1 to 20 (what the decoder already
  refuses is only tested). A Retire Prior To that covers the ID in use
  moves the path to the new one.
- `PeerToken` when an ID is first used toward an address, and its removal
  when retired. The shell's walk does the same comparison when the first
  packet of a datagram cannot be opened; it reads the last 16 octets
  first, as opening is in place, and only if a token is held. At most 4
  tokens there, compared in full with no early end; that is checked by
  reading, as a test cannot see it.

**Paths in the core.** `Conn` gains up to 4 `Path`s and the active one's
`PathId`. A path has: its addresses, octets received and sent, whether it
is validated, its datagram size and probes, the peer's ID it uses, its
spin bit, the challenges out (at most 3, any of which may be answered, on
any path), the response owed, when it was last used, and its recovery
context.
- **Made by** any authenticated packet from a new address once the
  handshake is confirmed, if it is not a duplicate (anyone can send a copy
  from anywhere, R9), probing packets included, since a client may
  test a path before moving and its PATH_RESPONSE must go there (Section
  8.2.2). A packet that is not probing also moves the connection and
  starts our own validation (F11).
- **Never evicted:** the active path and the last validated one, which is
  what a failed validation goes back to. A second move while the first is
  unvalidated does not replace it.
- **When the old path's validation fails** while the new one is not yet
  validated, the old one stays: Section 9.3.2's "MUST revert to using the
  last validated peer address" needs it. What is then sent there is
  question 5.
- **Validated** is set by a PATH_RESPONSE that matches, and cleared when a
  validation of the path is given up. The octets received and sent then
  count from 0 again, so what may be sent there follows from the flag
  alone: three times what that address has sent since (R3, R8).
- **Waiting for an ID** (question 3): the new address has a slot and its
  octets are counted, but nothing can be sent there, a challenge
  included. A response owed there waits in the path's one place for it:
  Section 8.2.2's MUST gives way to Section 9.5's, recorded (R4). The
  client's packets still restart the idle timer. When an ID comes, the
  move is made then, if no later packet has undone it (F8).
- **A return to a validated path** sends freely at once (Section 9.3's
  MAY), and is challenged again like any switch, so an address since
  given to someone else gets data for three timers at most.
- **The challenge goes before data,** in 1200 octets if three times the
  octets received allow it. Data on an unvalidated path leaves 64 octets
  a repeat in the budget, or a lost challenge could never be repeated
  (picoquic's `migration_rebinding_outage_test`). If the challenge
  answered was a small one, the address is validated and a second,
  full-size validation follows, as Section 8.2.1 requires. Failing that
  one fails the path: ordinary datagrams of 1200 would be lost there too.
- **A PATH_RESPONSE** goes on the path its challenge came on, within that
  path's own budget. On the active path a PING goes with it, the
  non-probing packet Section 9.3.3 asks for.
- **Refused:** a move from another address to loopback, unspecified,
  multicast or broadcast. The rule is a setting, a function of the two
  addresses, as the port rule is (F21).

**Recovery contexts.** RFC 9000 Section 9.4: "Packets sent on the old
path MUST NOT contribute to congestion control or RTT estimation for the
new path".
- The window, pacer, RTT and octets in flight move out of `Recovery` and
  `Space` into a context, and each sent packet names its own. A path with
  another IP address starts with a new one; one where only the port
  changed shares the old path's.
- **A context is fresh** until any packet sent in it is acknowledged, by
  whatever path. A path with another IP address shares the current context
  while that is fresh, and otherwise gets a new one (after ngtcp2,
  `ngtcp2_conn.c:6253`). Without this a client moving among the addresses
  of its /64 gets a new window at each (F6). A restored context with a
  history is not fresh, so a move just after going back never takes over
  an old window and RTT (R1). Sharing a fresh one departs from "MUST NOT
  contribute" above, as ACKs for the old address then count for the new;
  recorded, with this reason.
- A context also holds what persistent congestion needs, the time of its
  first RTT sample (`rFirst`) (R6). It goes when no path and no sent or
  lost record names it (F9).
- Packets of a context not in use are still found lost, by that context's
  RTT, and sent again. An ACK or a loss of one only lowers its own
  context's octets in flight: no RTT sample and no change of window
  anywhere, since the ACK came by another path.
- Going back restores the old context as it was.
- The new context starts at the switch, not at the validation. Section
  9.4 asks for the reset "On confirming a peer's ownership of its new
  address"; ours never holds a value of another path, so there is nothing
  to reset by then.
- The PTO count goes to 0 at a switch: an authenticated packet has just
  come from the new address. An attacker who copies packets can cause it,
  but each such address has only its three times (F10). The PTO then runs
  from the last ack-eliciting packet, with the new context's RTT.
- Challenges on a path that is not active belong to no context: not in
  flight, and their loss no congestion event. Section 9.4 makes an
  exception for the loss of probes only; leaving them out of the window is
  our choice, recorded. They are at most three a validation. (MTU probes
  differ: they are in flight, F2.)
- Responses on a path that is not active are limited by the path's three
  times if it is not validated. If it is, they are in flight in the path's
  own context: else each challenge of 35 octets would draw 1200, with no
  limit (Section 8.2.2 allows the wait: "unless constrained by congestion
  control") (R2).
- The RFC 9002 model beside each shell gets the same event and keeps
  contexts too, written separately.

### Parts, each committed when its tests and mutants pass

- **5a. Connection IDs in the core:** issuing, storing, retiring, the
  spin bit for each ID, the tokens in the shell's walk, `ResetByPeer`,
  the 30 octets. The harness stands in for the endpoint.
- **5b. The pure endpoint:** routes, `admit`, the buckets, the port rule,
  Version Negotiation, reset detection, the counters. Tested against a
  model with random datagrams and events. After every scenario: no
  routes, tokens or counts are left (quinn's check).
- **5c. The endpoint's shell:** HMAC in C, IDs, tokens, Retry, refusals,
  resets. The harness then runs every existing test through a real
  endpoint, and the flow tests of `spike/quic-flows` are replaced.
- **5d-i. The received packet numbers** (question 2), with the ngtcp2 key
  update differential run again (F20).
- **5d-ii. Paths with nothing new:** the per-path fields and recovery
  contexts, with one path. `scripts/harness-trace` must show no
  difference.
- **5d-iii. Validation and migration.** The harness gains a NAT that
  changes the client's address, port only or IP, at any moment, and an
  attacker who copies datagrams from another address.
- **5e-i. Against aioquic:** Retry, a changed connection ID, a changed
  address, path challenges.
- **5e-ii. Against ngtcp2:** which path each side sends on after each
  datagram, its resets and ours, in random schedules. It gets its own
  short plan, as 4f did.

**Tests taken from others first:** neqo's four duplicate Initials;
quic-go's drop and token tables, and more rebindings than IDs; picoquic's
reset loop, spoof followed by silence and a late return, rebinding during
a download with the first response lost, spoofed addresses just before a
true rebinding; ngtcp2's return at each stage of a validation; quiche's
1199 and then 1200 octets, and a reordered non-probing packet that must
not move the connection; Kazu's admission properties.

**Tests from the review** (F17), each with a mutant: two tokens sealed in
one step differ in their nonces; a token opens in the next period and not
in the one after; the same address with another port, and a time ahead of
now, are refused; a bad token in an Initial that is not authentic gets no
answer; no Initial is opened when the bucket is empty; one Retry a
datagram; a packet below the seen set's floor is dropped; a late ACK for
the old path changes no window; three changes of address without an ACK
give no new window; every datagram has at least 30 octets; after every
scenario of 5d-iii no path, challenge, context or retirement is left over.
From the re-review: a change of IP address just after going back starts
with the initial window; when both validations fail no stream data is sent;
a copied packet from a new address takes no slot; a flood of challenges on
a validated path not in use is held by its window.

### Public types

`Hyperdrive.QUIC.Endpoint` as in `docs/quic-interface.hs`, with:
`AdmissionState` counting validated handshakes apart; `EndpointEvent`'s
`WantIds`, `RetireId` and `PeerToken`; `EHashToken` and its answer
`ETokenHashed`; inputs `LocalIds` and `PeerReset`;
outputs `PathNew`, `PathValidated`, `PathActive`, `PathAbandoned`;
`ResetByPeer`; `Opening` with our ID's sequence number. `EndpointShell`
stops being a record over `m`.

### Not in step 5

The socket, dispatcher, inboxes and buffers (step 6); NEW_TOKEN and
0-RTT (0-RTT packets for no connection are dropped); a preferred address;
load balancing and sockets per core; a client that migrates on purpose
(ours is a test peer: it answers challenges, takes and retires IDs, and
is moved by the harness's NAT).

### Questions for the user

Decided 2026-12-24: all five as recommended.

1. **The first octet of our IDs.** Q5 said a configuration number of 0.
   The current QUIC-LB draft (-22, 2026-10-23) says a server with no
   configuration MUST use the reserved value 0b111 in the top three bits
   and the length in the other five: 0xE7 for our 8 octets.
   **Recommended: 0xE7.** The draft also advises such servers to issue
   one ID only and to send `disable_active_migration`, both SHOULDs. They
   matter behind a balancer that falls back to addresses for such IDs, and
   I would not follow them, with a note for deployments (F25).
2. **A packet that arrives late from a slower path.** Since the L3 fix
   it is taken for a duplicate once the peer has our ACK of a later one,
   so a client testing a slower path may never get its answer.
   **Recommended:** keep two sets of ranges, as msquic does: those to
   acknowledge, trimmed as now, and those seen, only bounded (64). ACKs
   stay small, late packets are taken, and the known difference from
   ngtcp2 should shrink. When the seen set is full its lowest range goes
   and the floor rises, as now; trimming the other set no longer touches
   the floor. The other choice is to accept the limit, as
   quic-go does.
3. **A client that moves with a new ID when we have no spare for it.**
   Section 9.5 says we "MUST NOT reuse a connection ID when sending to
   more than one destination address" there. quinn, quiche and s2n-quic
   reuse it all the same. **Recommended: follow the RFC:** stay on the
   old path until the client gives an ID, then move. Clients with empty
   IDs, as browsers mostly have, are not affected.
4. **Handshakes counted apart.** With one count, someone who spoofs an
   address can fill its 10 places, and the true owner, though validated,
   is counted among them. **Recommended:** count those with a valid token
   apart, with their own limit of 100 for an address or /64, refused
   above it. That limit is new; without it one real address could take
   all 1000.
5. **When neither the new address nor the old one answers** (F5). Section
   9.3.2 says we MUST go back to the last validated address, but not how
   much we may send there, and the address may by now be someone else's.
   The first draft sent freely. **Recommended:** go back, but send only a
   PATH_CHALLENGE at each PTO, the wait doubling, until one is answered or
   the idle timeout ends the connection: at most about nine datagrams in
   30 s. They are small ones, as nothing has come from there that would
   allow 1200 octets, and they replace the PTO's usual probes, so no data
   goes out (R7). If the client does send from there, three times that may
   be sent, as on any path not validated. Going on after three timers
   departs from Section 8.2.4's SHOULD, recorded.
   Nobody read does this. quinn (`connection/mod.rs:1223`), ngtcp2
   (`ngtcp2_conn.c:5305`), quiche and kazu go back and send as before,
   without heeding that the old address did not answer either; neqo drops
   both paths and ends the connection (`path.rs:260-294`, `1003`).
   Three times what it sends, Fable's first choice, could wait for ever: a
   client in the middle of a download may have nothing to send. The third
   choice is to close at once.

### Not taken from the review

- **F3, that no packet of ACKs alone is under 30 octets:** it counted our
  8-octet ID, but the packets we send carry the client's.
- **F9's window growth for an old context's late ACK:** contexts not in
  use are left as they were.
- **F11's refusal of a slot when two are free:** Q14's rule for taking one
  stands.
- **F24, the RTT from a challenge:** a MAY; the first ACK on the new path
  gives a sample as soon.

### As built: part 5a (2026-12-24)

`ConnectionIds.hs` holds both tables, ours (`Ours`) and the peer's
(`Peers`), pure and without paths; `Connection.hs` sends and reads the two
frames, and the shell's walk of a datagram looks for the stateless reset.
The harness and the interop driver answer `WantIds` until 5c's endpoint
does. What the plan did not say, or said otherwise:

- **After a Retire Prior To** the ID in use is the lowest live one, not
  always the frame's own: an ID given earlier and still live is as good.
- **`WantIds n` is answered once, with exactly `n` IDs.** Any missing are
  not asked for again. Two retirements in one packet ask twice. 5c must
  keep to this.
- **Long headers** carry the peer's handshake ID as their source
  whichever of its IDs is in use, so that ID is kept (`handshakeId`) and
  compared, retired or not.
- **The preferred_address's ID** is taken as sequence number 1, though the
  address is not used: it counts toward our limit.
- **The spin bit's octet.** With packet-number skipping off the core asks
  for one octet of entropy, not none, so that a new ID draws a new bit.
- **The 30 octets.** `minShort` is 30 because our IDs have 8 octets; it
  must follow if they ever change. An ACK alone is lengthened by its ACK
  Delay's encoding, since PADDING would put it in flight. A packet that
  may need lengthening waits until there is room for 36.
- **The reset's comparison** reads the datagram as it came, not the
  receive buffer that is unmasked in place, so the last 16 octets need no
  copy taken first.

Interop runs 9 and 10 (idle) now expect the end at the later of 1 s and
three PTOs (RFC 9000 Section 10.1); run 10 failed once on a busy machine
with a slow first round trip, both sides being right.

Fable reviewed the build (`~/src/quic-survey/fable-step5a-build-review.md`):
nothing high or medium, seven low. Fixed: the source ID above, the spin
bit's entropy, a lookup that built lists for each packet, and a test for
the room of 36. Recorded: the first two points above, and for **5d**:
`connResetTokens` and the shell's `isReset` must become per path, as
Section 10.3.1 ties a token to the remote address it was used with; so
must the ID in use and the spin bit.

### As built: part 5b (2026-12-24)

`Endpoint.hs`: `endpointStep :: Time -> EInput -> Endpoint -> (Endpoint,
[EOutput])`, pure, with `admit` and `admitUnread` beside it as functions
of the settings and the counts. No shell yet: that is 5c. What the plan
and the sketch did not say, or said otherwise:

- **Questions carry their subject.** `EHashToken`, `EOpenToken`,
  `EPrepare` and `EMakeIds` hold all that is needed to go on, and the
  answer brings it back; the endpoint keeps nothing while it waits, so no
  question can be left behind and `IncomingId` is gone. In return **the
  shell must answer a question before it gives the next input.**
- **The order of checks:** a dropped port; our connections; a client's
  reset; a throttled port's bucket; and only then what may be answered.
  The reset is looked for before Version Negotiation too, since Section
  10.3 has any packet that ends in a valid token be one. It is hashed only
  for 21 octets or more from an address some connection has a token for.
- **A short header to a live ID of ours is routed however short it is.**
  Were it answered with a reset, the reset would give that connection's
  token to whoever sent the packet, and end the connection.
- **Throttled ports limit only datagrams for no connection,** one bucket
  for all of them (10, 10 a second): a client behind such a port keeps
  its connection.
- **Four reply buckets:** Version Negotiation and Retry (each 1000, 1000 a
  second; one for both until 2026-12-28), resets (100, 10 a second) and
  refusals (100, 100 a second).
  There is no tick; a bucket is worked out from the step's time.
- **`Drop`, shutdown and the most connections are decided before a token
  is opened,** so a full server spends nothing on tokens.
- **The limits count the connection being let in:** with the defaults the
  101st handshake draws a Retry, the 11th of an address, and the 1001st
  is dropped. Handshakes with a valid token are counted apart, 100 to an
  address, and one over is refused: it cannot be sent a second Retry.
- **A destination ID under 8 octets is dropped always.** After a Retry the
  ID is our own, of 8.
- **An ID from the shell that routes already, or is not of 8 octets, is
  asked for again.** `EWantIds n` is answered with exactly `n`, as 5a
  needs.
- **A refusal carries the datagram,** for the shell to authenticate before
  it answers. If that fails, the token from the bucket is spent all the
  same.
- **Every datagram has one fate:** a route, a new connection, a reset
  detected, a reply or one `EDropped`. The driver counts the drops.
- **Left to step 6:** `InboxFull` and `BufferBudget`, which are the
  driver's. A `DuringShutdown` cause was not needed.
- **Client-chosen IDs are looked up in an ordered map,** by address and
  ID, not a hashed one (D6): nothing a client picks makes it slow.

The tests hold the endpoint to a separately written model over random
datagrams and events, with a shell that answers at once and at times
wrongly, and check each number by itself, with 109 mutants.

Fable reviewed the build (`~/src/quic-survey/fable-step5b-build-review.md`):
nothing high, two medium, six low. Fixed: the live connections are
counted, where `IM.size` walked the whole table for each Initial; three
thunks that were left when nobody looked at the outputs, one of which held
the first datagram; and tests for the default rates and for what an entry
keeps. Recorded:

- **A late copy of the first Initial after a Retry is not always sent
  another Retry,** as the plan had it (F15). It is admitted by the limits
  of the moment, so once they have relaxed it starts a second connection,
  which the client ignores and the handshake deadline ends. Routing the
  original ID as well would mend only one order of arrival.
- **Resets and refusals shared a bucket (Q8),** so ten spoofed 22-octet
  datagrams a second kept every refusal from being sent. The user decided
  to part them (2026-12-24): refusals have their own. Starving that one
  takes 100 datagrams of 1200 octets a second.
- **An IPv6 /64 is little to an attacker:** ten of them with tokens can
  hold the 1000 handshakes that `dropAbove` allows. The prefix length
  could become a setting, with step 6's configuration.
- **For 5c:** the shell gives up after a few IDs asked for again; its loop
  of questions runs for the owners' events too; it copies `ERoute`'s and
  `EAccepted`'s datagrams for the owner and builds replies before the
  buffer is used again (what the outputs carry are slices); the reset
  key, the token-hash key and the Retry key are drawn apart; and a Retry's
  new ID is compared with the client's.

### As built: part 5c (2026-12-24)

`Hyperdrive.QUIC.Shell.Endpoint` in `hyperdrive-quic-shell`: concrete IO,
owned by one thread. `datagram`, `truncatedDatagram`, `refuseNew` and
`connectionEvent` each run the pure endpoint until it has no question
left and give back `Answer`s: `Deliver`, `Begin`, `Tell`, `Reply`,
`Ignored` or `Unauthentic`. Nothing in an answer is a slice of the
datagram given, so the driver may use its buffer again at once.

- **Three keys, drawn apart at the start:** for our reset
  tokens, for the hashes of the clients', and for the Retry tokens. HMAC
  is AWS-LC's, through one new function of the shim, `hd_quic_hmac_sha256`.
- **Connection IDs** are `0xe7` and seven random octets (Q5). One in use
  already is drawn again; after four draws the shell throws `ShellBug`,
  with the endpoint as it was, since that means a broken source of
  random octets and not bad luck.
- **A Retry's token** is, in the clear, a mark of 4 octets, the low octet
  of its period's number and 8 random octets; then, sealed with
  AES-128-GCM, the time and the client's original ID. Bound to it and not
  in it: both addresses, the client's source ID, the Retry's source ID
  and the version. A period is 120 s and has a key of its own, derived
  from the token key; the last two are kept. A token is good for 10 s.
  Without the mark a token is as none; with it, one that is not good is
  INVALID_TOKEN. Within its 10 s a copy of a token goes to the connection
  it made; if that one has closed, the copy starts another (Section 8.1.4
  asks that replay be limited, and this limits it).
- **A Retry's ID is compared with the client's** and drawn again if they
  are the same (Section 17.2.5.1).
- **Version Negotiation** lists version 1 and a random reserved version.
  `ReplyVersions` now carries the version asked for, so that the reserved
  one is never that: a client must ignore a list that has the version it
  chose (Section 6.2).
- **A refusal** opens the client's first packet before it answers, so
  random octets draw nothing. Its source ID is the one the client sent
  to, as there is no connection to have another.
- **`Fresh` has no entropy:** the connection's shell gives its core that
  before the first step, as it did.

**A defect found in the connection's shell.** `sealPacket` gave the C
function the buffer's size less the header where it wants the whole size,
so a packet that filled its buffer to within its header's length would
have thrown `ShellBug`. No test or
aioquic run met it, as it took a long header of more than 28 octets on the
last packet of a full datagram of 1472. The refusal's buffer is of the
exact size, and did. Fixed, with a test and a mutant.

**The tests run through a real endpoint.** The harness and the aioquic
driver begin their server with `datagram`, give it what arrives the same
way, and give the endpoint the server's events; after a connection's end
the endpoint must hold nothing. Links whose server ID the endpoint would
not make (other lengths, in the handshake property) are still made by
hand, about half of that property's cases. The six recorded traces of
`scripts/harness-trace` are the same as before, but for the lengths that
the server's ECDSA signature varies from run to run.

**The flow tests of `spike/quic-flows` are replaced** by checks on the
real code (they had stopped compiling at 5b):
- An output nobody handles does not compile: both shells and the test
  application name every constructor, under
  `-Werror=incomplete-patterns`.
- `InterfaceTests` runs five links and fails if any constructor of
  `Input` was never given to a connection. The list of constructors is
  from the type itself.
- The endpoint's inputs are all made inside its shell, where a mutant or
  a test of its own covers each.
- HTTP/3's inputs and outputs, stubs in the spike, have no code to check.
  Step 7 extends `InterfaceTests` to them.

52 mutants in the shell and one in the shim, all caught.

Fable reviewed the build (`~/src/quic-survey/fable-step5c-build-review.md`):
nothing high, one medium, eight low. Fixed: no test saw that the Retry
tokens' key is not the reset key, whose HMACs a stateless reset shows to
anyone (a token is now also compared with one sealed by hand); the harness
passed over what the endpoint drops, now a problem until the server's
connection has ended; five mutants more. Recorded:

- **That the clients' tokens are hashed under a key of their own** cannot
  be seen from outside, so no test holds it.
- **For step 6:** a `ShellBug` from the endpoint must end the process, as
  the IDs a connection asked for once are otherwise never given. A
  datagram is copied twice, by the endpoint's shell and then by the
  connection's; the driver's buffers could spare the first. Were there
  more than one endpoint to a process, they would have to share the three
  keys, or a client's token could reach one that does not know it.

### As built: part 5d-i (2026-12-24)

Each space keeps two sets of ranges, as msquic does (question 2): those
to acknowledge, trimmed once the peer has an ACK of ours, and all those
seen, which only the cap of 64 bounds. A duplicate is a packet among those
seen, or at or below the floor, and only the cap raises the floor. So a
packet from a slower path is taken when it comes, acknowledged at once
(it is out of order) and a duplicate after that.

- **Both sets have the cap.** Those to acknowledge are nearly always few,
  but late packets, each by itself, can make more ranges of them than
  there are of those seen. What that cap drops is not acknowledged and
  raises nothing.
- **The cost:** on a lossy link the seen set fills to its 64 ranges and
  stays there, as the one set did before the L3 fix: about 5 KiB for each
  space. A packet above them all, the usual one, is found new at the first,
  though both sets are still walked to count them at each packet. Only a
  packet that adds a range needs that, so step 6 may spare the rest if a
  timing shows it.
  The ACKs stay as small as they were: the lossy transfer's test still
  allows 10 ranges.
- **How late a packet may be:** 64 gaps. At 5% loss that is about 1,300
  packets behind the newest. The length of the peer's packet numbers may
  allow less: one of a single octet is decoded right only within about 128
  of the largest received, and otherwise fails to open.
- **A packet may go unacknowledged** if it comes late and, before we send
  an ACK, the peer acknowledges an older ACK of ours that passed it. Then
  its frames are sent again. The RFC's way of trimming has this price
  (Section 13.2.4), and it was so before.
- **Against ngtcp2** the known difference is gone, with the bookkeeping it
  needed: both take the packet, whether or not the peer has acknowledged
  our ACK of later ones. The key update differential is back to 2,000
  scenarios, and a survey found only the older known differences.
- `scripts/harness-trace` shows no difference from before.

Fable reviewed the build (`~/src/quic-survey/fable-step5d1-build-review.md`):
nothing high or medium, six low. Taken: two mutants (the top of a range
seen, the floor kept when nothing is dropped), a fixed test for the
second, and corrections here. Recorded: were the unacknowledged late packet
above to matter for paths, the lowest number taken since our last ACK
would bound the trimming.

18 mutants new or changed and one of the ngtcp2 comparison, all caught.

### As built: part 5d-ii (2026-12-25)

What belongs to a path has a record of its own, with one path so far:
`Path` in `Connection.hs` (its addresses, the peer's ID in use, the octets
received and sent, whether it is validated, the spin bit, the path MTU
search), and `PathRecovery` in `Recovery.hs`, a recovery context: the RTT,
the window, the pacer, the time of the first RTT sample, and whether any
packet sent in it was acknowledged. `Recovery` holds the context in use,
those put away, by number, and what is the connection's: the PTO's count,
the timer, the loss times and when an ack-eliciting packet was last sent.

- **The switch is built and tested here, but not used.** `onNewAddress`,
  `onReturn` and `forgetContexts` follow "Recovery contexts" above; nothing
  in `Connection.hs` calls them until 5d-iii.
- **The octets in flight stay in `Space`,** counted there by context,
  where the plan moved them out. Every place that takes a packet in or out
  of flight is in `Space`, and so the count cannot part from the packets. A
  context with nothing in flight has no entry.
- **When a context goes:** when no path names it and nothing sent in it is
  in flight. The plan (F9) kept it while a lost record named it too, but a
  lost record needs nothing of it: a late ACK changes no window and samples
  no RTT, and it finds the context gone without harm.
- **A Retry** forgets every packet sent and starts again from context 0,
  the one place a number is used again.
- **Sharing a fresh context** takes over no RTT and no growth, but a window
  that a loss halved before any ACK stays halved, as in ngtcp2. The
  departure from Section 9.4 is now in docs/quic-requirements.tsv.
- **An ACK resets the PTO's count** (RFC 9002 Section 6.2.1) when it newly
  acknowledges any packet, of a context put away too: the count is the
  connection's, and the peer has been heard from.
- **Persistent congestion** needs lost packets of consecutive numbers, all
  of the context in use. A packet of another path between breaks the run,
  as any gap does (step 4, C2), so after a return within the period it may
  not be found. The next loss events still halve the window.
- **For 5d-iii:** a PATH_CHALLENGE on a path not in use is to be out of
  flight, and `Space` counts every ack-eliciting packet in flight: it
  needs a way to record one that is not, which must not arm the PTO.
  `onReturn` answers `Nothing` for a context not kept, which would be a bug
  of ours: `forgetContexts` is to be given every path's.
  `Path` gets its context's number then, as with one path
  nothing would read it. Two paths can share a context and still differ in
  their path MTU, so a loss or an ACK must be told to the search of the
  path the packet was sent on, which its context alone does not name. And
  that `Connection.hs` records packets in the context in use, and counts
  that one's octets, no test can tell yet.

The model of `test-model` has contexts too, written another way: each is a
model of its own, with its own flight counted from the packets sent. The
random comparison is now two properties, without moves and with them, as
moves break up the long runs that persistent congestion needs. `PathTests`
has each rule by itself.

`scripts/harness-trace` shows no difference from before, and the ngtcp2
comparison and the aioquic runs pass unchanged.

Fable reviewed the build (`~/src/quic-survey/fable-step5d2-build-review.md`):
nothing high or medium, nine low. Taken: `onReturn`'s `Nothing`, the model
finding late ACKs by itself, two tests made sharper, the deviation's row,
and the wording and notes above.

87 mutants new or changed, one of the aioquic runs and four of the ngtcp2
comparison, all caught.

### As built: part 5d-iii (2026-12-25)

A server follows its client from address to address. `PathValidation.hs`
is one validation: the challenges out, what is due, the timer.
"Paths: validation and migration" in `Connection.hs` is the rest, as
"Paths in the core" above has it. A path is named by its two addresses;
there is no `PathId`. The endpoint needed nothing new: it routes by our
IDs, and knows a path only by its reset token.

- **Challenges:** one, then two more after a wait, given up after twice
  that wait again. The wait is the larger of the PTO and three initial
  RTTs with the peer's max_ack_delay, so about 3 s in all with nothing
  known of the new path. Section 8.2.4 recommends the same.
- **`PathValidated` means 1200 octets went through.** An address whose
  small challenge was answered is no longer held to three times what it
  sent, but is asked again in 1200 octets, and is the one to go back to
  only after that.
- **The same Destination Connection ID at two addresses** means the
  client did not move, its NAT did, and the two share the client's ID, as
  Section 9.5 allows. Any other address takes an ID not used elsewhere.
- **A path's context:** an answer on a validated path not in use is in
  that path's context and held by its window, so a flood of challenges is
  too. A challenge there, or an answer to an address not validated, is in
  no context: a few octets, or three times what came. Neither arms the
  PTO on its own path. But the answer is in flight, and may arm the
  connection's, whose probe goes to the path in use.
- **A context is shared by paths while nothing sent in it is
  acknowledged,** so three moves in a row give no three windows.
- **Neither address answers** (question 5): the last validated is the one
  in use, no longer validated, and gets one small challenge at each firing
  of a timer that doubles, outside the budget, which is empty. Anything
  from there gives it a budget and an ordinary validation again. Recorded
  as a departure from Section 8.2.4's SHOULD.
- **A datagram of 1200 the socket refuses** fails its path as an unanswered
  validation does. Before, it closed the connection, and it still does if
  the path is the only one.
- **Entropy:** a confirmed server keeps 40 octets, where it kept 16: four
  challenges and a skipped number. With none, a challenge waits.
- **Accepted:** a path that carries small datagrams but
  not 1200 is moved to, fails, and is moved to again at the client's next
  packet. The connection makes no progress until the client's path
  carries 1200 octets, which QUIC requires of it anyway. If this turns
  out to matter, the fix is to count failures and close.
- **No ID to go back with:** a move that fails goes back to an address
  whose ID may have been retired meanwhile. It takes an unused one, or
  with none left the failed address's, a departure from Section 9.5
  recorded as such: retiring that one as well would leave the server
  unable to send anything, even the RETIRE_CONNECTION_ID that gets it
  another. If the client itself retires every ID we have and gives no
  other, nothing can be sent, and the idle timeout ends the connection.
- **Four addresses at most:** for a fifth, the one longest unused goes,
  one being validated or owed an answer only if all are. One always goes:
  refusing the fifth would keep out, for the 3 s a validation takes, a
  client that probed from three addresses and then moved to a fourth.
- **IPv6 flow labels** (Section 9.7) are the driver's, step 6.

**The tests' link has a NAT now.** The server sees the address the NAT
gives, which a test changes at any moment, and a copy of any datagram can
come from anywhere. For every datagram, in the older tests too, the
harness judges three times what was received for each address, that an
address is held for validated only once a challenge sent there was
answered, and that one not in use gets only what validates it. The model
of RFC 9002 beside each server moves with it, working out from the
addresses alone which context is meant. In twelve scenarios the address
changes at each moment of a transfer, twenty times, and on a lossy link;
an attacker copies datagrams, passes them on, or goes silent; the client
is gone for a minute. Each ends with one path, validated, nothing owed,
and the transfer whole. `MigrationTests` has each rule by itself, and
random events against the bounds.

`scripts/harness-trace` shows no difference from before, and the ngtcp2
comparison and the aioquic runs pass unchanged.

Fable reviewed the build (`~/src/quic-survey/fable-step5d3-build-review.md`):
nothing high, one medium, eleven low. The medium one: a move that failed
could retire the last of the client's IDs, and leave the address gone back
to with none. Taken as well: the evicted address chosen by rank, a move
that waits for an ID outliving another's failure, fields that kept hold of
a packet or a thunk, one change of the state for each packet instead of
three, two invariants for the random events, and the requirement rows.
Fable then reviewed the fixes (`fable-step5d3-fixes-review.md`, beside
it): two low findings. An ID taken over by a path to the same address of
the client's, from another of ours, had its reset token forgotten at the
endpoint, which knows tokens by the client's address; a comment in the
tests' model was wrong.

194 mutants new or changed, all caught. 26 of the core's survived at
first: most needed a sharper test, one was code that did nothing, now
gone, and one changed nothing a server could show, and was replaced. Four
of the shell's list went, as the core's tests are where they show, or
nothing there could: whose window a packet's octets count in, the probes
owed at a move, the PING in an answer elsewhere, and a small challenge's
place in the model's sums. A fifth, in the test's own link, never ended.

### As built: part 5e-i (2026-12-26)

Six more runs against aioquic, 24 to 29. No change to the core or the
shell was needed.

- **24, our Retry:** aioquic's client takes it, its next Initial has the
  token and goes to the Retry's ID, and it checks our
  `retry_source_connection_id`. The five-certificate flight then goes at
  once, 7.7 KB, where without the token it waits at 3600 octets (run 2).
- **25 and 29, a changed connection ID:** aioquic's client, then its
  server, goes on to another of our IDs three times while 4 x 128 KiB are
  echoed. It retires each it leaves, and we replace each. Nothing is taken
  for a move.
- **26, a NAT gives aioquic's client another port:** the same ID from
  another address. Our server follows, challenges the new address and the
  one left, asks the new one again in 1200 octets, and keeps to the one ID
  of aioquic's.
- **27, aioquic's client moves** to 127.0.0.2 with another ID, and back
  with a third. Each address has an ID of aioquic's of its own.
- **28, a NAT gives our client another port:** aioquic's server challenges
  the new address, our client answers in 1200 octets, and by aioquic's
  account both addresses are validated and the new one is in use.

In 25 to 29 every octet comes back, and in all six neither side declares
a packet lost.

`scripts/aioquic-peer` has `--step B:ACTIONS`: once so many octets have
come, change the ID, send from another address, or go back. aioquic has
no call for moving its client, so the script gives it a socket of its own
that can. Both it and our driver go on reading the sockets they left, so
that a move by itself loses nothing and the runs can still demand that no
packet is lost. The script takes datagrams in the order the kernel had
them, by its timestamps. At first it read the sockets left first, and half
of runs 26 and 27 failed on a busy machine: of the two challenges a move
sends, the second was taken and acknowledged before the first, late enough
for our server to declare the first lost, as RFC 9002 Section 6.1.2 has
it. Our driver had a fault of the same kind, seen with every core kept
busy: it asked for the old socket's datagrams with a short wait, which
could end before the runtime had looked. It now asks the kernel. With
both corrected the six runs pass 25 times in 25 on such a machine.

**Every run of our server's is now judged by address,** from the
datagrams alone: at most three times what came from each until it is
validated; after a move, only probing packets (RFC 9000 Section 9.1) to
the address left; and
no ID of aioquic's at two of its addresses unless aioquic used one of
ours at both. Made-up records show that each of these is noticed.

What these runs do not reach: aioquic answers every challenge from the
address it is at, not where it was asked, so its answers never show that
the old address still works; it never probes an address before moving
there; and its server challenges only our new address. The link here loses
nothing during a move. 5d-iii's own tests have all of these.

Fable's review (`fable-step5e1-build-review.md`) found no fault in the
server and led to stricter checks of what validates an address. One
finding was about the core: the challenge to the address moved to is in
flight like any packet, so when it was declared lost, even wrongly, as in
the first runs above, the congestion window was halved. Section 9.4 of
RFC 9000 lets a sender make an exception of such packets, and ours now
does, though quinn and ngtcp2 do not: the packet is still in flight, but
its loss is no congestion event and no end of a persistent congestion
period, as with a path MTU probe. There are three at most in a validation,
and whatever else was lost with them counts as before. A PATH_RESPONSE on
the path in use has a PING with it and is no probing packet; its loss
counts.

### Plan: part 5e-ii, paths and resets against ngtcp2 (2026-12-26)

Our reading of RFC 9000 Sections 8.2, 9 and 10.3 is held by our own
tests and by aioquic, whose client answers everything from one place and
never probes. ngtcp2 is an independent reading, whose server follows a
client as ours does. Tests only; the library should not change. What
follows was read in ngtcp2 1.23.0, the version the differential shell
pins, and revised after two reviews by Fable, which ran several of the
cases against it (marked "run" below). F1 to F3 are for the user.

**F1. Two servers, one client, and three kinds of check.** 4f put every
known difference into one model as a departure to be switched on. That
fitted arithmetic with ten small differences. Here the two designs are
unlike: ngtcp2 runs one validation at a time and keeps a list of
addresses validated in the last ten minutes, where ours runs one for each
path and validates again after every move. A model with switches for all
of that would be two servers written out again, ngtcp2's from its own
source, and would show little. Recommended instead:

1. **The same decisions, up to the first known difference.** Both servers
   get the same datagrams at the same times. After each event the
   decisions below must agree. If the event is one of the known
   differences (P1 to P14), both answers must be exactly what its row
   says, and that schedule is compared no further, though both servers
   run on to its end for the second check.
2. **One judge of the wire for both.** Rules from the RFC's text, applied
   to each server's datagrams alone. That ngtcp2 passes is a check of the
   judge, which today only our own server has met. Where a server breaks
   a rule, the rule and the case are written down, and the case must
   occur.
3. **Named scenarios,** one or more for each known difference and for the
   server's half of each of ngtcp2's own tests of paths
   (`server_path_validation`, `recv_path_challenge`,
   `retire_stale_bound_dcid`, `recv_stateless_reset`), with both servers'
   answers written out by hand and the RFC's sentence beside them. These
   say what happens after the first difference, which the comparison does
   not.

**Decisions compared after each event:**
- the path in use, from each side's state; and where stream data goes,
  when both sent some (ngtcp2's two challenges can use up what a new
  address allows, ours' one leaves room);
- whether that path is validated;
- after a move to an address new to both, that it is challenged at once,
  and whether the first challenge is in 1200 octets or fewer;
- a PATH_CHALLENGE answered with its own octets, to where it came from;
- whether a move kept the client's ID or took another. The numbers of the
  IDs are not compared: the two retire at different times.

Not compared, since the RFC leaves them open:
- how many challenges go and when: ngtcp2 two at once and two after a
  wait, ours one and then two; both give up at three waits;
- the size of a challenge cut by the limit: ngtcp2's is bare, ours fills
  what is left;
- when the address left is challenged: ours at the move, ngtcp2 only once
  the new one is validated in full, and never if that fails or the client
  returns first;
- recovery and the window after a move: ngtcp2 starts anew, ours restores
  what a validated path had (Section 9.4), which 5d-iii's model holds;
- ACKs; path MTU probes, off in both.

**Known differences.** Each ends a schedule's comparison. The last column
says what the RFC asks and who departs from it:

| | the event | ngtcp2 1.23.0 | ours | RFC 9000 |
|---|---|---|---|---|
| P1 (run) | the client, having moved from A and been validated at B, returns to A while ngtcp2 still validates A | not followed until that validation ends and another packet comes | followed at once | 9.3 "MUST send subsequent packets to the new peer address": ngtcp2 departs |
| P2 (run) | a non-probing packet from a new address, below the largest number received but above every non-probing one | not followed | followed | open: 9.3 has "the highest-numbered non-probing packet", 9.3.3 a non-probing packet that "increases the maximum received packet number" |
| P3 | a move that needs an ID when there is none unused; then one comes in a packet of probing frames | followed at the client's next non-probing packet | followed when the ID comes | 9.3, 9.5: nothing can be sent until there is one; when to move after that is open |
| P4 | a return to an address ours still holds, whose challenge is then not answered in time | stays: it asked nothing | goes back to the other, or asks on if neither answers | 9.3 "MAY skip validation": both allowed |
| P5 | neither the new address nor the old answers | goes back to the old and sends freely, having asked it nothing | goes back, and sends challenges alone (question 5) | 9.3.2; ours is a recorded departure from 8.2.4's SHOULD |
| P6 | an answer to a challenge of a validation that a later move ended | ignored | validates that address | 8.2.3, and 8.2.4's last paragraph: both allowed |
| P7 | a move with an ID of ours used before, though not by the client's latest packet at an address we hold | keeps the client's ID in use: it takes another only when a packet is the first ever to use an ID of ours, and the address changed | takes an unused one | 9.5: may continue with the current ID after a change of address "with the same Destination Connection ID"; ngtcp2 departs, on our reading of "same" |
| P8 (run) | Retire Prior To covers the ID in use and none is unused | goes on using the retired one, and does not retire it | sends nothing until one comes | 5.1.2 "MUST stop using": ngtcp2 departs |
| P9 | a second challenge from one address while the first's answer waits, for an ID or for the three times limit | answers up to four, newest first; one that cannot go holds up the rest | answers the newest of each path | 8.2.2, 19.17 "MUST": **ours** departs, as decided on 2026-12-02 against floods |
| P10 (run) | a return to an address validated in the last ten minutes that ours no longer holds | followed, no challenge, no limit; with a new ID of ours the one it had is left and never retired | a new path: challenged, three times what came | 9.3 "MAY skip validation": both allowed; 5.1.2 SHOULD retire: ngtcp2 departs |
| P11 (run) | a move to an address that had sent something without a PATH_CHALLENGE before, where the two counts put the first challenge on different sides of 1200 | counts the moving datagram and any that carried a PATH_CHALLENGE | counts all that came | 8: the most allowed is ours; ngtcp2 is stricter |
| P12 (run) | during a validation, Retire Prior To covers the ID of the address left and none is unused | gives the validation up and stays, unvalidated and with no timer | goes on; when it fails, goes back with the ID of the path that failed | 9.3.2 revert, 8.2.4 SHOULD use a timer: ngtcp2 departs; the ID is ours' recorded departure from 9.5 |
| P13 (run) | a move to an address first probed more than three PTO before and again within three PTO of that, by a packet to an ID of ours used before, or with none of the client's unused | the ID bound at the first probe is gone: keeps the one in use, or, if the ID of ours is new, does not follow | the path's own ID | 9.5: open, but for P7's reading |
| P14 | the old address fails its validation in ours while the new one is not yet validated; the client returns to it | validated as it was | challenged, three times what came | 9.3 "MAY skip validation": both allowed |

- **P8** cannot come of a fresh NEW_CONNECTION_ID, whose own ID is then
  unused: it takes a second copy of one already given, with a higher
  Retire Prior To.
- **P9** needs its first answer to be waiting, so it is met with an ID
  wanting or after a move from a new address in a small datagram.
- **A move back to a path ours is still validating,** after its answer
  came late (P6), is the same difference seen later and is not a row.
- Five or more addresses at once are two differences of size (four paths
  in ours; four bound IDs in ngtcp2), so schedules have at most four.

The build may find rows missing; one is added only with its sentence of
the RFC, a scenario that needs it, and Fable's eye. A difference where
ours breaks the text, and that is not already recorded, is a fault of
ours, fixed with a named test as its own commit.

**The judge,** for each server's datagrams, written from the RFC alone and
never from either server's code:
- **three times:** at most three times all the octets that ever came from
  an address (Section 8), unless it is the handshake's, or a challenge
  sent there has been answered in the last ten minutes (9.3 "seen
  recently", 9.3.1). A failed validation does not take that away here,
  so ours' own stricter rule is left to our tests;
- **challenges:** in 1200 octets unless what is left of that limit
  forbids (8.2.1), the data never used twice; an answer only to a
  challenge received, at most once, on the path it came by (8.2.2). The
  client's challenges never repeat their data, so each answer has one;
- **where:** anything but probing frames only to the address of the
  highest-numbered non-probing packet; or to the address used before it,
  while that packet is not the highest-numbered of all (9.3.3's reading),
  while no ID could be had for the new one, or once three waits have
  passed there with no answer (9.3.2);
- **one ID, one address:** the packet that moved the connection must have
  come to the same ID of ours as the client's latest at the address left,
  for its ID to be used at both (9.5);
- **retired IDs:** none used after Retire Prior To covers it or its
  RETIRE_CONNECTION_ID was sent; none retired that was not given; no
  RETIRE_CONNECTION_ID sent again once the client acknowledged one
  (5.1.2, 13.3, 19.16).

Expected breaches: ngtcp2 of the third in P1, the fourth in P7, the fifth
in P8; ours of the fourth in P12. They are allowed by kind, wherever in a
schedule they come: P7's can come at P13's event. An ID left and never
retired (P10) is counted, not judged, as the text is a SHOULD.

**The client** is the test's. It owns the packet numbers, the addresses,
our IDs it uses and what it has received, for each server apart, since
the two send different packets. An event names things by their place
("the newest challenge out at B"), and is resolved for each server; the
datagram's address, ID, number, size and time are the same for both, and
so is whether it is probing. Where one server sent no such challenge, its
client sends PADDING of the same size. ACKs come from the client's
present address and make a packet non-probing; an answer from another
address carries none, or it would move the connection. An address can be
silent: nothing sent there arrives. ngtcp2 makes its own IDs at its first
write, so the client reads both servers' NEW_CONNECTION_IDs and names an
ID by its sequence number.

**One clock, stopped at every timer.** A validation's wait is the larger
of the PTO and an unknown path's on both sides, 1,024 ms here, and the
client's ACKs come at once, so the waits agree. The instants agree only if
both servers write at them: ngtcp2 sends its second challenges at the
first write after a wait, and gives up two waits after that write (run:
a write 76 ms late put its failure off by as much). So the clock goes to
each timer of either side in turn, fires it and writes on both, and a
wait past two stages is several steps. The timers of delayed ACKs are
among them, so stops are many. So is the end of an ID ngtcp2 bound to a
probed address: without a write there, a probe just after it is counted
to the old ID and its answer waits (run). ngtcp2 also neither challenges,
answers nor notices a failure while its window is full: data is a few
datagrams at a time, and the shim reports a full window, which fails the
test.

**Resets, F2.** At each event, with no effect on the schedule, the pairs
of a token and an address at which each server would take a datagram for a
reset: ours the `PeerToken`s told to the endpoint, which looks by the
client's address; ngtcp2's by asking its own check of each ID it was
given. The two sets are not compared, since the two retire at different
times. Each must hold the ID and the address in use, if that ID has a
token (the handshake's has none), and no ID that was never used at that
address or is retired (10.3.1). Then, as a schedule's last event, a
reset itself, made by ngtcp2's writer:
- given to ngtcp2 as a datagram, and to our pure endpoint and then the
  core: both drain and send nothing more;
- the same with one bit of the token wrong, from another address, or of
  20 octets: neither does;
- one of ours, made by the shell with a fixed key and fixed random
  octets, pinned by a test of the shell and read here by ngtcp2, at 21
  octets (run: ngtcp2 drains) and at 42. aioquic does not look for
  resets, so it cannot read one.

Recommended to leave out: resets in the closing state, and a flood of
them, which 5b's tests hold.

**The shim** (`test-ngtcp2/conn.c`), added beside what the other
differentials use, whose settings stay as they are:
- `hdqc_new_paths`: a confirmed server as the others, with no path MTU
  probes, no skipped numbers, no idle timeout, a stream of its own as the
  sender has, and room for its client's IDs;
- a read that is given the client's and our address, and a write that
  reports the path of each datagram, into storage of its own (the present
  one overwrites the path that reads use);
- challenge data, IDs and tokens all distinct, drawn from a counter: with
  the zeros of today any answer matches the first challenge, and P6 could
  not be seen;
- reading its state: the path in use, whether validated, what is being
  validated and how, the fallback, the addresses in its list, the octets
  counted for each, whether the window is full, and the reset pairs.

**Schedules.** About 40 events: a packet from an address, probing or not,
to one of our IDs, in 40 to 1200 octets, in order or held back and
delivered late; an answer to a challenge, from there or elsewhere; a
challenge; an ID given, or given again, with or without Retire Prior To;
data to send; an address silent or not; an ACK; a wait, short, or past one
stage of a validation or all of it.
- **Half are calm,** so that the comparison goes on to the end: every
  move is to an address not seen before, or back to the one left once
  every challenge of either server's has been answered and within three
  PTO of its last packet, so that ours still holds it; nothing is sent
  from an address before the move but a PATH_CHALLENGE; every challenge
  is answered at once from where it was asked; a spare ID is always
  there, and no Retire Prior To. Four addresses give three moves, and a
  return a fourth. A return before the new address has answered belongs
  to the other half, as it leads to P6. Three moves and such a return meet
  no row (run on ngtcp2's side, read on ours).
- **The other half** draw from everything. Most will end at the second
  move, at a row.
- `checkCoverage` requires: schedules compared to the end, with two moves
  or more; each of P1 to P14 met; a validation that succeeds, one in few
  octets asked again in 1200, one that fails; a return during a
  validation; a probe followed by a move; a rebinding with the same ID and
  a move with another. A row too rare for it is met by a schedule steered
  to it.
- Events shrink, as 4f-ii's do. `NGTCP2_SURVEY=N` runs N/10 schedules and
  lists what differs, `NGTCP2_PATHS='[...]'` traces one, and
  `NGTCP2_WITHOUT='P1 P4'` treats rows as unknown.

**Mutants,** in `mutants-ngtcp2`: of "Paths" in `Connection.hs` and of
`PathValidation.hs`, for each decision compared; of each rule of the
judge, which must be caught by made-up records as in 5e-i, since a judge
that lets everything pass fails nothing. Of a row's condition, only one
made wider, which could hide a fault of ours.

**Where a fault of ours could still hide,** and what holds it: after a
schedule's first difference, only the judge and the scenarios look; and a
row that merely says what ours does would excuse it, which is why each
carries the RFC's words.

**Not reached:** the client's side (ngtcp2's client moves only when its
application asks); the preferred address; `disable_active_migration`; ECN;
the window and RTT after a move; the times at which an unused path and its
ID are given up; more than four addresses.

**F3. One part or two.** Recommended: one commit, built in the order shim
and judge, scenarios, random schedules, mutants, unless the scenarios
find a fault of ours, which then goes first by itself. It runs in the
existing `differential-ngtcp2` check, so CI needs nothing new.


### As built: part 5e-ii (2026-12-27)

`test-ngtcp2/PathDiff.hs` (both servers, the client, the comparison and
its rows), `PathJudge.hs` (the judge) and `PathTests.hs`, with
`conn.c`'s shim. The plan said that the library should not change. It
did: the comparison found ten faults of ours.

**The ten faults,** each with a test of its own in `MigrationTests.hs`
(named here) and a mutant. The first four are about which address gets one
of the peer's connection IDs when they are few:
1. A client that moved in the packet that also retired our only ID for
   it, and brought one new: the new ID went to the address left, and the
   client was not followed (`movesWithLast`, `movesWithSpare`). IDs are
   now handed out after a packet's last frame, to the address moved to
   first.
2. An address being validated took an unused ID though no challenge was
   due there, so that a client that then moved elsewhere found none
   (`takenToAsk`).
3. For the same reason: the address about to be left took one just before
   the move (`leftTakesNone`).
4. And an address took one to be asked with while three times what came
   from it allowed no challenge (`noBudget`).
5. A client that left an address which had stopped answering: the
   challenges out there were forgotten, and a late answer to one said
   nothing (`lostThenLeft`).
6. A client that went from address 0 to 1 and on to 2, and whose answer
   from 1 came only then: 1 was validated, but the address to go back to
   was still 0, and 1 was forgotten when it had been silent for three PTOs.
   If 2 then failed, everything went to 0, though Section 9.3.2 has us go
   back to "the last validated peer address" (`answersLate`,
   `answersLater`). A late answer now counts, unless the present address
   to go back to was in use after that one.
7. A failed move when the address to go back to had itself stopped
   answering, while another had answered, if only in few octets: we went
   to the silent one (`oldFailsFew`, `oldAnswersFew`). One that answered now
   comes first.
8. An address that could not be asked when its validation began, for want
   of an ID or of octets, was given up three waits after the beginning,
   perhaps just after its first challenge. The waits now run from that
   challenge (`askedLate`).
9. When the address gone back to takes over the failed one's ID, a third
   address that shared it (a NAT having moved) went on using it, so that
   it served two that were not the same (`sharedTaken`). The third now
   waits for one of its own.
10. An answer in the very packet that moves the client back to where it
   was asked: the address to go back to stayed the one in use before that
   packet, though the client was now at the one just validated
   (`answersMoving`).

**Ten more known differences,** each with its sentence of the RFC in
the comment of its scenario:

| | the event | ngtcp2 1.23.0 | ours | RFC 9000 |
|---|---|---|---|---|
| P15 | a challenge in the packet that moves, or later, while the address is not validated and has octets for one datagram of 1200 and not two | asks with it, and answers with what is left, or when more has come | answers with it, and asks when more has come | 8.2.1 and 8.2.2 want 1200 octets of both, if the limit allows: both allowed |
| P16 | a challenge from a new address while the client has no unused ID | drops it, or holds it before those that came earlier, which then get no answer either (mended later) | answers with the ID in use if the client kept ours, or when an ID comes | 8.2.2 "MUST respond": ngtcp2 departs |
| P17 | a move in the packet that retires all but one of the client's IDs | gives the one left to the address left, and follows at the next packet | followed at once | 9.3 "MUST send subsequent packets to the new peer address": ngtcp2 departs |
| P18 | a return to an address ours still holds, by an ID of ours not used before | takes an unused ID | uses the one it had there | 9.5: open |
| P19 | an answer that validates everything for ours, whose first challenge had 1200 octets, but only the address for ngtcp2, whose had fewer (as P11), which then gets none to its second | goes back | stays | 8.2.3 has ngtcp2 ask again, 9.3.2 go back: both allowed |
| P20 | an answer to a challenge of the validation before the last at the same address | ignored | validates | as P6 |
| P21 | an answer to only one of the two challenges ngtcp2 sent at once, ours having sent one | validated by the one, ours by the other | the same | both allowed |
| P22 | a validation whose second challenges have to wait for octets | its wait doubles at each write that finds none, and it fails later | fails after three waits | 8.2.4 "three times the larger" is RECOMMENDED: ngtcp2 departs |
| P23 | a validation with no octets for its second challenges when they are due | sets no timer again, and gives up when something else wakes it (1.23.0; mended later) | fails after three waits | as P22 |
| P24 | a second answer, now to 1200 octets, from an address the client has left | goes to that address | stays with the client | 9.3 "only changes the address to which it sends packets in response to the highest-numbered non-probing packet": ngtcp2 departs |

P1, P3, P5 to P11, P13, P16 to P18, P22 and P24 are met by more events than the
plan's table says, all of the same cause (P6 also when a move fails, as
ngtcp2 then goes back past the address whose late answer it ignored; P24 also when
ours goes to an address it waited for an ID to follow the client to; P8
also later, when the retired ID it went on with is replaced as the client
moves; P11
also when an answer waited for an ID, and P14 when ngtcp2 has the
address returned to under the ID in use); the conditions are in `met`. Two more endings are no difference in what a
server does. The clocks of the two may give an address up a few
milliseconds apart: they have 20 ms to agree, and if a packet of the
client's comes from there in between, the schedule ends (`Between`). And a
full window, which stops ngtcp2's challenges, ends it as well. Together they may end two schedules in a hundred at most.

**What runs in the check:** 258 lists of records for the judge, made up or
cut down from the surveys; 56 scenarios, with what each server did at the event and by the end written
out; eleven schedules in which ngtcp2 breaks a rule in each of its known
ways, and one in which it takes a retired ID's token; 2000 calm schedules, which all agree to the end; 4000 of anything
and at least 4000 made of a scenario with up to three events put in, each with the
share of what it must reach; and the resets. Surveys
beside them found most of the conditions in `met` and many of the
judge's. They were run over and over, 1.68 million schedules at a time,
until one found nothing more to explain; each of those before it had found a
few, all in the comparison or the judge but for the tenth fault. Even
then, the next run of the check itself met one more of the judge's (an answer
to a validation given up, after the client had called again). It was
mended. The surveys after P15's change (below) went the same way: none to
three schedules in each. A fault of ours, since fixed ("An address given up", below), accounts
for some, and the judge was taught most of the others. Three that it does not know were left:
the client moves while a full window holds back our RETIRE_CONNECTION_ID,
so it cannot know to give another ID; the client's new address is given
up when each of the others had been asked again without an answer, and we go
back to the last that had answered while the client was there; and the address to go
back to fails when it is asked again, its count of octets begins again,
and it is then asked in a small challenge. Ours is right in all three.
The survey after that fix met three more, ours right again: twice the
second kind, and once an address left while its validation was under way,
whose challenges had all gone. So another may still find one: the check's own random schedules are the same
kind, and a rare failure there is to be traced with `NGTCP2_PATHS` before
it is believed or allowed.

**What the judge found of ngtcp2,** beside the plan's three: challenges
and answers in fewer octets than the address allows, as its count begins
again with a validation; an ID retired in a packet sent to that ID, and a
retirement sent again after its acknowledgement; and it goes on taking a
retired ID's token for a reset while an address it may go back to has
that ID. **Of ours:** an ID at two addresses, only from one that was
given up (P12, recorded in 5d-iii); a challenge in few octets to an
address that was given up; and, when no
address answers, the small challenges beyond three times what came that
question 5 of "Step 5: the endpoint" decided on, in few octets until a
packet from there is opened. The judge names those
apart, and lets no other packet of ours past the limit. The core
does not count them against what may go there next, or an address that
returns with a small packet might get nothing; so the sum over an
address's life can pass three times by those challenges' octets.

**What the judge allows because it sees only datagrams.** A server may
have forgotten an address that was quiet, or that was given up, with its
count of octets and its ID, and may have no other ID to say so with; the
same of an address that answered while the client was elsewhere, which it
is done with. It may give the last unused ID to the address just left. It
may remember only the last three challenges to an address; and it may take
an answer for the validation it is in or for the one before, but not for
one given up, nor for one before the validation begun as the client last
called. An answer to a challenge that went in the instant the
validation began, before it, is the earlier one's. When a client has all
its IDs in use retired, any address being validated may get a new one
before the address it is at. When the client's own address is the one that failed, any
validated before will do, the handshake's among them. "The last
validated" may be the last to answer in 1200 octets, or the last of those
that the client was at. An answer to a challenge of 1200 octets that comes
after a small one's may go unnoticed, as a server may have begun again by
then. The address the client was at as the last answer came is one to go
back to. After an address was given up, the wait begins again with the
first challenge there. Each of these was found by a
schedule that ours broke, and traced before it was allowed; each has
made-up records.

**What the judge still lets through,** and only the comparison and
`MigrationTests` hold: the old address not challenged after a move
(Section 9.3.3), unless the new one is validated by then; data to any
address the client has left while the server has no ID for the one it is
at (a server stays where it was, which may be two moves back, and the
datagrams do not say which); and a challenge that came in fewer than 1200
octets and is never answered. Most of the rows check ours only as far as the last column of
the table goes.

**P15, decided by the user (2026-12-27): a response goes at once,** as
large as the three times limit allows. 5d-iii kept 64 octets for each
challenge still to go to an address not yet validated, and held a
response back for them, which Section 8.2.2 does not allow ("MUST NOT
delay"). Now the response goes first, and a challenge that finds no
octets left waits for the client's next datagram; if none comes, that
address could tell us nothing. Data still leaves the challenges their
room. In a commit of its own, with `budget` and three mutants. It has a
price: a client whose every datagram from a new address is small and
carries a PATH_CHALLENGE is never asked there. That address is given up
every three waits and made again, and takes an ID of the client's each
time.

The comparison, held to that, found two more faults:
11. A datagram's octets are counted before its packets are opened, and a
   challenge of ours that waited for octets went at that moment, and took
   all of them: a PATH_CHALLENGE in the datagram was then not answered.
   Nothing is sent now between the two, if the datagram came from an
   address being validated (`unread` in `step`; also in `budget`).
12. The address gone back to takes over the failed one's ID when there is
   no other (fault 9). A third address, at which the client used the
   same ID of ours as at the one gone back to, then shared it, though it
   had been the failed one's too. The third now waits for an ID of its
   own, unless the client moves there (`sharedTaken`). Section 9.5 would
   let it share; we are the stricter, at the cost of a late answer to a
   probe when the client has given no ID to spare.

Fourteen more allowances of the judge's came with it, one more of the
comparison's under P8 and one under P14, and a wider one under P16, from the surveys and from Fable's search
(`fable-p15-review.md`): the packets are not wrong, but come at moments
the judge had not seen. One condition of the comparison went, for an answer
that ours held back while another stood before it in ngtcp2: nothing
meets it now, in 370,000 schedules that looked for it. One of the judge's
went likewise (the last address to answer in 1200 octets).

**Small things of ours, left:** an address that answers in 1200 octets
after the client has left it is forgotten when quiet, if the present one
was validated in full already; of several that answered in few octets we
go back to them in the order the client left them; a client that answers
a small and a large challenge in one packet, the small one first, is
asked once more; so is one whose answer comes in the packet whose octets
let three newer challenges go.

**An address given up, with no other to go back to,** was asked in small
challenges even when enough had come from there for one of 1200 octets,
which Section 8.2.1 asks for ("MUST"). The surveys found it: a probe from
the address, after it had failed and before the client's own did. It is
now asked in 1200 octets while there is room, and what is within the
budget is counted; only what goes past it is not, as before.

**The stream comparison,** older than this part, had seven gaps in how it
knows its differences, which the surveys met. Two are of difference 4
(ngtcp2 charges STREAM_DATA_BLOCKED to flow control): a frame that ours
closes at as well, for its final size, and data past a window on a stream
that ours had freed. Two are of difference 9 (ngtcp2 frees a stream before
we do): the later frame that ngtcp2 closes at may be a MAX_STREAM_DATA or
a STOP_SENDING, and either may name a unidirectional stream of the
client's. The fifth: in a packet that both closes and frees, frames on a
unidirectional stream of the client's that had ended earlier in the packet
are ignored. The sixth, of difference 4 again: data after a reset, on a
stream that both sides had freed at it, is not of the connection's sum.
The seventh, of difference 9: nor is it past that stream's window.
Ours was right each time; they are mended in a commit of their own, with
the scenarios kept.

The last survey also met one in the codecs' comparison:
`disable_active_migration` with its zero length written in two octets,
which RFC 9000 allows (Section 16) and ngtcp2 refuses. It is in `Known.hs`.

**Resets:** at each step of each schedule, the token of the ID in use is
taken from the address in use, and none of an ID that was never used
there; ours takes none of a retired ID. Six tests give a reset itself to
both, ngtcp2's and ours.

**Mutants:** 279 in `mutants-ngtcp2` for this part (and nine for the stream
comparison's seven gaps, and one for the codecs' new row), besides those of
the ten faults. Each was caught, though not all in one run: those of the
judge were run again after its last change, and the six that then survived
once more, with records made for them. In the
first full run 45 of 228 survived. Most were allowances of the judge that no
made-up record needed: thirty more records, cut down from the surveys'
schedules or found by a random search beside the changed judge, now tell
them apart. Four conditions did nothing beside the ones
after them, and were taken out. The
judge keeps one more, the address validated last, because it says what the
RFC says, though nothing found tells it from the rest. Five mutants of
`PathDiff.hs` were dropped, on guards that narrow a known difference: only
a fault of ours would trip them, so no schedule of a right server can.

`NGTCP2_PATHS='[...]'` traces a schedule, and `NGTCP2_WITHOUT` now takes
rows as well. Two mistakes in the surveys, for whoever writes the next: the
first version kept every schedule, and three at once took all of the
machine's memory (now the shortest of each kind); and `generate` draws at
size 30, so that the first surveys, which found nothing more, had looked
at short schedules only, while the tests, which grow to 100, still failed
now and then. A survey now goes through the tests' sizes.

### A client that keeps no rule (2026-12-28)

The other tests ask what the server does with this or that. These ask only
that its own rules hold, whatever comes. There are two, both `HostileTests`.

**The core's** is a client that holds the keys: packets that open, with any
frames, at any level, in any order, from any of several addresses, before
the handshake is complete, after it, and while the server closes. TLS, the
endpoint and the application are played by the test, and keep to their side
of the interface. What must hold: every step ends, with no exception; the
timers come to rest, and a client gone silent is forgotten; no key is used
that is gone, or left when all is over; what is held is bounded and counted
right; an address not validated is sent at most three times what came from
it; the application is never blamed.

**The shell's** is the server whole but for the socket, with real TLS and
several clients, before a network that delivers, loses, alters, cuts, joins
and repeats, from any address. Packets are also sealed with a client's own
keys around frames it would never send, or around no frames. The same must
hold, and: loss recovery is what RFC 9002 Appendix A says; the endpoint
names no connection that has ended; and once all are silent nothing is left,
no TLS, no key, nothing in the endpoint.

**What is kept** has a property for each of 14 habits (challenges, requests
reset, moves never answered, ACKs with holes, no ACKs at all, and so on):
after 6000 turns no more octets are reachable from the connection than after
3000, within a tenth, and there is no thunk in it. Octets are counted with a
`ByteString`'s whole buffer.

**Found, and mended.** The first four came of one thing: the shell answers
`TlsProvide` and `DeriveNextKeys` in place, before it performs the rest of
the step's outputs.

- A `Deadline` in a step that asks for keys was performed after the
  answer's, and so was the timer: 10 s, where loss detection's was 26 ms.
- Packets of that step left after the answer's, behind them in number; and a
  path moved to was told of after the connection had closed.
- Of two keys asked for, the first's answer could send, reach the key's
  limit and close; the second then named a key already freed. The real shell
  would have derived from it.
- A Finished with one more CRYPTO frame behind it in the packet gave two
  `TlsProvide`: the shell freed TLS at the first, and raised `ShellBug` at
  the second. **A client could do this at will**, and once the driver is
  there a `ShellBug` is fatal.
- Keys that TLS gave as the connection closed were never discarded.
- What a sent packet carried was kept unevaluated, and with it the
  connection it was made from.

So: what asks comes last of a step's outputs; a step that asks sends nothing
and gives no `Deadline`, and nor does the first of two answers; CRYPTO of one
packet goes to TLS in one piece; and a step that closes asks for nothing.

The audit of step 5 against the published advisories (docs/advisories.md,
rows D1 to D6) found one more, the shape of msquic CVE-2026-62815: a path
dropped to make room could close the connection, and the new path was made
all the same.

**How far they went:** 1,400,000 attacks on the core and 1,280,000 on the shell
without a failure, after the last change to either. The tests run 100 of each every
time. What code the core's whole suite never runs is derived instances, error
strings, unused selectors and guards that cannot be reached. One line that
could be was found so, a Handshake CRYPTO duplicate at a server, and has its
test now.

**Fable's review of the whole of step 5** then found four small things,
none a hole:

- the shell's test fed loss recovery's model nothing when a path was given
  up in silence (the test's gap; mended, with the case);
- 31 packets that cannot be opened fit a datagram, and each was a step of
  the core, about nine times the work of an honest datagram. Now only the
  first is a step, which may set free what waited for it; the later ones
  are counted;
- the hostile clients' own rules were loose in places. They are tighter: at
  most three times what came, whatever closes, but for an address that the
  closing step's packet validated; every 1-RTT key has its next;
  a connection has a timer or has ended; and five more habits;
- `InitialKeys`, which a client asks for at a Retry, is now among what is
  asked for last.

The tighter rules were at first too tight: a datagram left after another was
dropped may be a probe of the path MTU, a loss probe already due, what the
burst limit held back, or a path response that now goes small. Each was
looked at, does no harm, and is allowed by name.

One of them says something of the server: a send that the burst limit or the
pacer stops, with less than a datagram left of what the address may be sent,
is put down to the address (`Allowance` is judged first), and sets no timer
to go on. The few octets go with the next packet to come or the next timer.
After the burst limit there is one of the two, for a burst has just gone.
The pacer may be short from an earlier send, with nothing in flight; but an
address with a limit is not validated, so the wait ends with its
validation's timer, or before confirmation with the client's probes. Left so.

Wide runs of both tests (2,000,000 attacks on the core, 800,000 on the
shell) found that send, and one gap in the shell's judge: it looked at the
paths before and after a call, so it did not see an address validated in the
very step that closed the connection and forgot it. It now looks after every
step. A wider run found one more, in the model of RFC 9002 beside the shell:
the path's ID retired and another taken in one step sets the timer again, in
the core and now in the model.

**The paths' comparison** was changed for what longer surveys met, always in
the judge or in how a difference is known, never the server: P11 where
ngtcp2 still waits; P14 where the address is held by the ID in use, or where
the packet itself retires that ID; P15 not at an address of ngtcp2's list;
and the judge now remembers an address that answered in 1200 octets after it
answers in fewer, and that a second validation given up takes the address's
ID with it as the first did. Five conditions of the judge and of the known
differences were not needed by any schedule, their mutants surviving; they
are gone, which makes both stricter. The last three gaps were in what the judge
remembers: an address that answered in 1200 octets once the client had left
it is the one to go back to, if it was left later than the one before it; an
answer that may have come too late may still have begun a validation; and P14
is not a return to an address that ngtcp2 holds unvalidated and has asked.
5,600,000 schedules after that met nothing unexplained. The key-update
comparison knows that both end idle, in silence, after 30 s.

**Mutants of the shell that survived.** Run again whole, five of its mutants
were not caught, three of them in what was pushed before. Each was a gap in
the tests, and has its test now: a packet's plaintext is copied out of the
receive buffer before the next datagram comes; a 1-RTT packet read early is
kept until the datagram is done with, for the buffer still holds the
datagram's other packets; and loss recovery's timer is set again when an
address at its limit is proved by an answer from another address, though
nothing is sent then.

**Version Negotiation and Retry** shared one allowance of 1000 a second, so
a flood of either could empty it for the other. Each has its own now. What
that ends is the flood of unknown versions that kept clients from a Retry; a
flood of forged Initials, enough to have the server ask for Retry, still
empties Retry's own.

**Left as it is:** a Retry token can be used again within its 10 seconds,
bounded by the limit for each address prefix.

## Step 6: the UDP driver (plan, 2026-12-28; revised after Fable's two reviews)

Fable's review is `~/src/quic-survey/fable-step6-plan-review.md`; "(F n)"
marks what it changed, and "(G n)" what the review of the revised plan did
(`fable-step6-plan-rereview.md` there). Three surveys were made for the
plan: `~/src/quic-survey/step6-survey-udp.md` (sockets, with experiments),
`step6-survey-dispatch.md` (dispatcher, owners, timers, closing) and
`step6-survey-interop.md` (the interop runner, qlog, h3spec). "(U)", "(D)"
and "(I)" say which one a decision rests on. Nothing is built.

Step 6 ends with a server on a real socket that other people's clients
can fetch files from, over HTTP/0.9 in test code. HTTP/3 is step 7, and
so is anything a user of `hyperdrive-server` sees: `withServer` and
`Alt-Svc` do not change here.

### What is decided already

- One dispatcher thread for each socket, one owner thread for each
  connection, a handler thread for each request; 32 datagrams a wake-up,
  256 an inbox, 64 MiB for all inboxes (Q3).
- GHC's timer manager, one registration for each owner, made again only
  when the deadline moves earlier (Q15). (Since 2026-12-29 a timer queue of
  our own: "The timers", below.)
- A dual-stack socket through our own C binding, one datagram a call; the
  owner calls `sendmsg` itself (Q16).
- PROBE through both socket options (Q12); `contextPeer` from the
  validated path in use (Missing decision 16); qlog off by default (14).
- The lists under "Order of work", item 6.

### What this plan changes in them

1. **A closing connection does not keep its owner** (Q9, Missing decision
   15; question 1). The endpoint answers for it from a small stand-in.
2. **A bug met on one datagram does not end the server** (item 6's
   "fatal"; question 2).
3. **An owner whose send is refused with EAGAIN goes on reading** (Q16
   had `threadWaitWrite` alone, which hears nothing meanwhile).
4. **Sending has a limit a turn too:** 32 datagrams, with a look at the
   inbox between them.
5. **No pool of buffers, and no `Sent n`.** The endpoint's shell copies
   each datagram it routes, so the dispatcher needs one buffer, used
   again at each receive. With one datagram a `sendmsg`, it was either
   sent or not, so nothing can be sent in part. `Sent n` comes with GSO
   (step 9). Q16's "no copy between the socket and the protection call"
   is wrong of what is built, which copies twice; its text is corrected,
   and sparing a copy waits for step 9's timings.
6. **`max_udp_payload_size` is 2048**, the buffer's size (Q12 left it to
   here). A longer datagram is cut (MSG_TRUNC), dropped and counted. With
   64 KiB buffers an inbox of 256 could hold 16 MiB, a quarter of the
   budget; with these, 512 KiB. Clients send at most about 1500.
7. **IPv6 flow labels need no code:** with `sin6_flowinfo` 0 Linux sets
   one from a hash of the addresses (U).
8. **The design's note that "AES wins on AES hardware"** is wrong of
   AWS-LC 5.12.0: there the client's order decides (I). Corrected.

### The core and the shell (part 6a)

**What a closing connection holds.** `enterClosing` and `enterDraining`
keep `cStreams`, `cSends`, `cCrypto` and the spaces, `end` the first two,
though none can be used again: up to 2 MiB of response data for 3 PTO, or
20 GB for 10,000 connections. Found by the survey and confirmed by
reading. All three free them. Of the spaces, closing keeps the numbers
received, by which it still decodes packets (`Space.receivedOnly`; one
that comes twice counts twice toward the doubling); draining and the end keep nothing. The close's
reason is evaluated when it is kept: as a thunk it held the whole
connection as it was, which the test of this found. Whatever still looks at a stream after that
(a late `StreamConsumed`, `StreamRelease`) is already passed over in
those states; a test gives every input there.

**Packet numbers for `SendFailed`.** The input wants the refused
datagram's packets, and the shell gives only octets. Its `Sent` becomes

```haskell
data Outgoing = Outgoing
  { outPath    :: !PathInfo
  , outOctets  :: !ByteString
  , outPackets :: ![(Level, Word64)]   -- none for a CONNECTION_CLOSE
  }
type Sent = ([Outgoing], [Output])
```

`OutPacket` gets its level for this, so that the shell need not parse
headers it has just written (F21). The harness's own way of finding the
numbers goes, so the driver and the tests use the same one.

**The hand-over.** On entering closing or draining the core says to the
endpoint, beside `ClosingUntil` or `DrainingUntil` (which both say why, for the
application: question 4),

```haskell
ConnClosing !Time !PathInfo !Int         -- closing: until when, the
                                         -- address, the octets that may
                                         -- still go there unanswered
             !ByteString                 -- the close, sealed
ConnDraining !Time
```

The core leaves the last empty, and the connection's shell puts the
sealed close there: so whoever carries the event to the endpoint has all
of it. (Whether the close had gone was to be told as well. It changes
nothing: the first datagram from the address draws it either way.) The
core's own closing and draining states stay as they are: a client uses
them, and the comparisons with ngtcp2 are of them. A server's driver ends
the shell at that point.

**Refusing a handshake at shutdown** needs an input the core lacks:
`Shutdown` is the application's close, which in an Initial or Handshake
packet reads APPLICATION_ERROR. `RefuseHandshake` closes a connection whose
handshake is not complete with CONNECTION_REFUSED, which says what
happened, as quic-go's does (F23); after that it does nothing. A second
input, `ServerFailed`, closes with INTERNAL_ERROR, at any time before
closing: for when the code around the connection has thrown.

### The endpoint's stand-ins (part 6b)

On `ConnClosing` the endpoint puts a stand-in in the connection's place:
the sealed octets (under 1200), the address, the end, a count of
datagrams, and what may still be sent. `ConnDraining` leaves one that
answers nothing.

- **All its routes stay until the stand-in ends:** our IDs, and the
  client's first ID too (F1). Most closes come during the handshake, while
  the client still repeats its Initial to that ID; without the route the
  repeat would begin a second connection, and the close not be sent again.
- **Everything else goes at once:** its place among the 10,000 live, the
  handshakes and those of its address. So the most there can be is 10,000
  live and 10,000 stand-ins.
- **The peer's reset tokens stay** too, a few hashes, so that a stateless
  reset is still known and makes the stand-in silent, as the core's closing
  state does (G14).
- **They are kept apart from the connections** (F10): an event of the
  connection's that the dispatcher finds after the hand-over, `WantIds`
  say, finds no connection and changes nothing. One before it is applied
  before it, IDs and all, as the inbox is in order.
- **Answers** go after the 1st, 2nd, 4th, 8th ... datagram, to the address
  the connection last used, and to no other; datagrams from elsewhere are
  dropped, and count neither for the doubling nor for the limit (G15) ("MUST
  either discard packets received from an unvalidated address or limit ...",
  Section 10.2.1). A close not yet sent, for the amplification limit or
  because the socket would not take it (F9), goes with the first datagram
  that allows it. The answer is an `Answer` of its own,
  `AnswerClose`, with the handle: when the dispatcher drops one for EAGAIN
  it says so with `closeUnsent`, and the close then counts as not sent (G7).
  That holds once for each close given; said again it changes nothing. An
  owner whose own close met EAGAIN says so the same way, after its
  `ConnClosing` (6d-i): before it there is no stand-in to tell.
  One that a doubling called for and the limit held back stays owed too.
- **Three times what comes in is the limit, always.** The read keys are
  gone, and "such endpoints MUST limit the cumulative size of packets it
  sends to three times the cumulative size of the packets that are
  received and attributed to the connection". That could be counted over
  the connection's whole life; we count from the hand-over, which is
  stricter, beginning with what the core said was left on an unvalidated
  address and with nothing on a validated one. An answer is still allowed
  in the usual case: a 1-RTT close is about 45 octets, and the smallest
  1-RTT packet of the client's allows 63. A longer one, with a reason phrase,
  waits for a few datagrams.
- **None of the client's IDs to send to:** it retired the one in use and
  gave no other. The close names the retired ID, so the core hands over
  `ConnDraining`, and the stand-in is silent (Section 5.1.2). So is one
  whose hand-over has no octets.
- **What is lost:** the client's own CONNECTION_CLOSE cannot be read, so
  closing never becomes draining: a few more answers, which the doubling
  bounds.
- **At most 10,000 stand-ins**, about 13 MB; at the bound the one that ends
  soonest goes. A flood of connections that fail can so push out others'
  stand-ins, whose clients then get a stateless reset while there is
  allowance for one (10 a second), or nothing, and time out (F25). It
  costs them no more than a lost close does. Those of established
  connections go first, as theirs end within a few hundred ms and a failed
  handshake's after 3 s (G11).
- **No timer.** They are kept in the order of their ends, which is not that
  of their making (3 PTO is from under 1 s to many), in a map by end and
  handle (F4). The endpoint's next entry of any kind takes away those that
  are past, at most 64 at a time (G12); one past and not yet taken away
  answers nothing. A server that hears nothing keeps at most the 13 MB.
  Tests that say the endpoint holds nothing move the clock first.
- **After a stateless reset** from the peer the connection drains, as any
  that ends by the peer's hand: "the endpoint MUST enter the draining
  period and not send any further packets on this connection" (Section
  10.3.1).

### The socket (part 6c)

`Hyperdrive.Server.UDP` over `cbits/hd_udp.c`, in `hyperdrive-server` as the
package outline has it. The rest of the driver sees a record of functions,
so that tests can give it any errno:

```haskell
data UdpSocket = UdpSocket
  { recvOne     :: IO Received       -- Got path octets | Refused why |
                                     -- NothingNow | RecvFailed errno
  , sendOne     :: PathInfo -> ByteString -> IO SendResult
                                     -- Gone | WouldBlock | TooLarge |
                                     -- SendFailed errno
  , onReadable  :: IO () -> IO (IO ())
  , onWritable  :: IO () -> IO (IO ())  -- as 'Transport' has them
  , kernelDrops :: IO Word64         -- for want of room in its buffer
  , closeUdp    :: IO ()
  , udpFacts    :: UdpFacts          -- the address bound, buffer sizes as
                                     -- read back, whether DF is set
  }
```

- **Opening.** Fatal: `socket`, `bind`, V6ONLY off for a dual-stack
  listener, and PKTINFO on a wildcard address, without which replies leave
  from the wrong one. Not fatal, one line logged: MTU_DISCOVER, buffer
  sizes. Both families' options go on the IPv6 socket, as each rules only
  its own (U, measured). No RECVERR, and no REUSEPORT, which would split
  packets between two processes unseen. IPV6_DONTFRAG is not set: beside
  PROBE it made no difference (U). Where the system has no IPv6 at all
  (EAFNOSUPPORT, as in some containers), a listener on the wildcard
  address opens an IPv4 socket instead, and logs it (F17).
- **Path MTU:** `csMaxDatagram` is 1472 if every family the socket serves
  has don't-fragment set, else 1200. The default stays 1200.
- **Buffers:** 7 MiB asked for each way, by RCVBUFFORCE and SNDBUFFORCE and
  then the plain options, read back and logged (G2). SO_RXQ_OVFL gives the
  kernel's own count of drops.
- **Receiving.** Mapped addresses are unmapped. Dropped and counted: no
  octets, MSG_TRUNC, MSG_CTRUNC, source port 0, PKTINFO missing where it was
  asked for (G16), a multicast or broadcast destination. The control buffer
  has 256 octets, since an IPv4 datagram on such a socket brings both
  families' PKTINFO.
- **Sending** from the path's local address, by one control message with
  interface index 0; the peer's scope is kept for link-local addresses;
  none when bound to one address.
- **Closing** is by `closeFdWith`, never C's `close` alone, which would
  leave registrations behind in GHC's event managers to fire for whatever
  next has the number (F5).
- **Other systems** build behind `#ifdef`: with no don't-fragment bit, no
  probes. Only Linux is tested, and the documentation says so.

**As built** (2026-12-28), where it says more than the plan:

- What opening asks of the system is a record too (`System`), so tests
  refuse each option in turn. `bind` is last: a datagram that arrived
  before the options were set would lack what they ask for.
- The octets of `Got` are the receive buffer's own and stand until the next
  `recvOne`; the endpoint's shell copies what it keeps.
- A link-local peer's scope is kept inside its address, in the second 32
  bits, as BSD's kernels do; they are always zero in such an address (RFC
  4291, Section 2.5.6), and one in which they are not is refused
  (`OddLinkLocal`). So the core tells the same address on two links apart
  and knows nothing of scopes.
- IPv4 broadcast and multicast are told by one check: PKTINFO's
  `ipi_spec_dst`, the address to answer from, differs from `ipi_addr`, the
  one written to. IPv6 multicast is ff00::/8. A socket bound to one address
  is written to at no other, so it needs neither check nor PKTINFO.
- The kernel's count of drops comes with the next datagram queued after the
  loss, and is of 32 bits; `kernelDrops` carries it on past them.
- Flow labels (RFC 9000 Section 9.7) are Linux's own, asked for by
  IPV6_AUTOFLOWLABEL, as an operator's 2 in `net.ipv6.auto_flowlabels`
  labels only the sockets that ask. With 0 none can, and that is logged.
- **A source that is no other host's is refused** (`NoSuchPeer`; Fable's
  review, finding 1). Linux drops such IPv4 datagrams itself but not IPv6
  ones, and sends what is written to `::` to the host itself, so a forged
  source had us write to local ports that no one outside can reach. By
  IPv6 any port of the address written to is refused too (second review,
  finding 1, proved from the wire): the kernel names the same interface
  for such a forgery as for a client on this host, so they cannot be told
  apart. The price is that a client on the host reaches the server by
  `::1`, by IPv4 or from another address, not from the same IPv6 address;
  and one bound to loopback cannot write to another address of ours.
- **Left open:** a source forged as *another* of the host's IPv6 addresses
  is still answered, to a local port, within the limit of three times
  its octets. The host's firewall can drop those (nftables, before
  routing: `fib saddr type local iif != "lo" drop`). The documentation of
  `Hyperdrive.Server.QUIC` says so (6d-iii).
- A datagram from a global address to one of our link-local ones is
  received but cannot be answered (EINVAL), as our address's scope is not
  kept.
- An error of finding 6's kind, a socket lost to an asynchronous exception,
  is kept off by the caller's `bracket`; and `closeUdp` only once no thread
  is in `recvOne` or `sendOne` (finding 7): 6d-iii does both, and tests
  them.
- The tests that need interfaces of their own run in a network namespace:
  the test program starts itself again under `unshare -Urn`. Where a
  system does not allow that (Ubuntu's AppArmor) the test fails, unless
  HYPERDRIVE_NO_NAMESPACE=1 leaves them out. CI's workflow lifts the
  restriction.

### The inboxes (part 6d-i)

An owner's inbox is an `IORef` beside an `MVar`, as HTTP/2's (V1-V6), with
two parts:

- **datagrams**, bounded: 256, or max(16, what the budget allows each
  live connection) when the budget is short, within 64 MiB over all, a
  hard limit. The newest is dropped and counted (`InboxFull`,
  `BufferBudget`);
- **everything else**, never refused: the handlers' inputs, `Tell`'s,
  shutdown. Each handler has at most one write waiting, and the endpoint's
  answers follow requests, so this is bounded by the streams.

Closing an inbox gives its octets back to the budget and refuses what
comes later, in one atomic step; the dispatcher can still be holding a
datagram for an owner that has just ended. Such datagrams are counted.

**Datagrams that the socket would not take** (EAGAIN) are held by their
owners, and all owners meet it together, as it is one socket: 256 each
would be 3.7 GB for 10,000 (F3). They have a budget of their own, 16 MiB
for all; what does not fit is let go. A budget shared with the inboxes
would let slow sending stop receiving.

The dispatcher's inbox, for `ToEndpoint` events, has no bound: a dropped
`ConnClosed` would be a leak, and an owner waiting on the dispatcher could
stop it. It is emptied before every datagram, so it holds what the owners
said during one.

### The owner (parts 6d-i and 6d-ii)

`Hyperdrive.Server.QUIC.Owner`. The dispatcher forks it, masked, with its
inbox already in the map; if the fork itself fails the dispatcher posts
`ConnClosed` (F24). The owner makes the shell (`newServer`), so TLS work is
never the dispatcher's. Its turn:

1. **the monotonic clock** (`getMonotonicTimeNSec`), read once, here, and
   given to every entry of the turn (G1). An older reading would spoil the
   round-trip times, and a reading only after a wait would let a client that
   never pauses put its deadlines off, as kazu's and tokio-quiche's could
   be;
2. everything in the inbox's second part;
3. at most 32 datagrams;
4. `Timeout` if the last `Deadline` has passed by that clock, and `runTick`
   if the application's has. One that passes during the turn is seen in the
   next;
5. sending: at least one datagram, at most 32, stopping when the inbox has
   something; then `yield` if any are left;
6. with nothing to do, the wait, as HTTP/2's (`Wait.hs`): empty the
   `MVar`, look at both parts of the inbox, arm what is to wake it, take
   the `MVar`, cancel. Three things fill it: the inbox, the timer, and a
   socket that takes data again. The timer is armed for the earliest of the
   connection's deadline, the application's, and the 100 ms of the oldest
   datagram held for EAGAIN (G3); one already past fires at once.

- **The timer** is one registration, moved with `updateTimeout` when the
  deadline becomes earlier, and made anew only once it has fired, which its
  callback notes in a flag, as `updateTimeout` on one that has fired does
  nothing and says nothing (G20). A wake that finds no deadline passed does
  nothing.
- **The event manager,** read in GHC 9.14.1's source (F12): each capability
  has its own, and a one-shot registration costs a system call. A
  registration still waiting is kept, not made twice (G20). When the socket
  takes data again every owner waiting on it wakes. That is for EAGAIN only,
  which 7 MiB of buffer should make rare; both are counted, for step 9.
- **Outputs.** The last `Deadline` of an entry counts; none means no timer.
  A `Deadline` not after `now` straight after a `Timeout` waits 1 ms and is
  counted: it would be a bug of the core's, and must not spin. The same
  holds for the application's after a `runTick` (G5). Deadlines are rounded
  up to 1 ms, never down, as an early `Timeout` does nothing. How late the
  timer comes is counted, for step 9: the pacer's burst is 2 ms at its rate.
- **EAGAIN.** The datagram and those behind it are kept, 256 at most and
  within their budget, the newest let go first, and the owner waits for
  the socket, the inbox and the timer together. What has waited 100 ms is
  let go as lost, and counted: no buffer that drains at all takes so long,
  and older data would only make the round-trip times wrong. Loss recovery
  sees no difference from a loss in the network (F14). When the connection
  moves (`PathActive`), what is held for the address it left goes (F26).
- **EMSGSIZE** is `SendFailed`, with the packets' numbers. The core knows
  a probe from an ordinary datagram. No other error but EBADF and ENOTSOCK
  says more than that one datagram is lost: counted by errno.
- **Closing.** On `ClosingUntil`: all handlers are woken with the
  connection's end; datagrams kept from before the close are let go, and the
  close is sent, ahead of anything held (G19); the hand-over goes to the
  endpoint; the shell is closed; the owner ends. On `DrainingUntil` nothing
  more is sent, whatever is held. On `Closed`, which alone comes for an idle
  timeout: the handlers are woken and the endpoint told.
- **In a `finally`:** the inbox closed, `ConnClosed` posted unless a
  hand-over was, the shell closed, the timer unregistered, `runEnd` called
  if it was not (with `Broke`), the handlers given their grace and then killed as HTTP/2's
  are, the live count lowered. If the shell threw, nothing is sent: its
  state cannot be trusted, and the client gets a stateless reset once the
  routes are gone.
- **Handshake steps** take the semaphore that TCP's take (T5), so that
  signatures do not hold every capability. A permit is held for one call
  of the shell and never over a wait, a `yield` or a send, and the
  dispatcher never takes one, so it cannot lock (F15). An owner waiting
  for one is late for its timer by tens of ms with 1000 handshakes.
- **`contextPeer`:** the owner keeps one address, the path in use if
  validated, else the last that was; path events change it and are not
  kept.

**The application's side**, which test code uses now and HTTP/3 in step 7.
It is internal, said so in its module, and may change in step 7: nothing
outside the repository is to be written against it (F2, F16).

```haskell
data Protocol = Protocol
  { protocolALPN    :: !ByteString      -- one; it goes into the shell's settings
  , protocolBug     :: !Word64          -- the close's code when one of these throws
  , protocolStopped :: !Word64          -- the close's code when the shutdown's grace is over
  , protocolStart   :: Connection -> Time -> IO (Running, Said) }  -- the handshake is complete
data Running = Running                  -- all in the owner's thread, with the turn's time; none may wait
  { runEvent :: Time -> Event -> IO Said
  , runTick  :: Time -> IO Said         -- its deadline has passed, or 'wake' was called
  , runStop  :: Time -> IO Said         -- shutdown has begun; at most once
  , runEnd   :: Ended -> IO () }        -- once, and the last; wakes every handler
data Said = Said ![Action] !(Maybe Time) -- for the connection; its deadline from now on
data Ended
  = Ended !CloseReason
  | Broke                               -- the shell threw, or the owner was killed
data Connection = Connection
  { wake  :: IO ()                      -- from any thread, at any time; never waits
  , fork  :: IO () -> IO ()             -- starts a handler, which the owner can kill; from its thread only
  , peer  :: IO SockAddr
  , local :: !SockAddr }

data Event
  = Opened       !StreamId
  | Arrived      !StreamId !ByteString !Bool   -- octets, and whether they are the last
  | WasReset     !StreamId !Word64
  | WasStopped   !StreamId !Word64             -- STOP_SENDING
  | Writable     !StreamId !Int                -- the answer to a 'Send': this much more
  | Acknowledged !StreamId !Int
  | PeerAllows   !StreamKind !Word64           -- streams we may open
  | ProbeCame    !Word64
data Action
  = Send       !StreamId ![ByteString] !Bool
  | Reset      !StreamId !Word64
  | Stop       !StreamId !Word64
  | Consumed   !StreamId !Int
  | Release    !StreamId
  | Prioritise !StreamId !Priority
  | Ping       !Word64
  | Close      !Word64 !ByteString
```

This is what the user decided on 2026-12-28 (question 4), after the survey
`~/src/quic-survey/step6-survey-h3-boundary.md`; "(H n)" is its section 5.n.
A pure HTTP/3 core fits in `Running`: its own deadline (Q15's
`H3Deadline`), the streams it opens at the start in `protocolStart`'s
`Said`, a GOAWAY from `runStop`, and what handlers tell it, in an inbox of
its own, after `wake`.

- **`Event` and `Action` are narrower than the core's `Output` and
  `Input`,** so a protocol cannot say `Timeout` or `Tls`, and need not pass
  over what it is never given. The owner turns the one into the other in two
  functions without a wildcard, so that an output added later has to be
  decided on (H 10).
- **`ProtocolMisuse` is the owner's** to report, through
  `settingsOnException`: it comes together with the close, so the protocol
  could do nothing with it (H 9; G8 had given it to `runEvent`).
- **Every call is given the turn's time** (G1), as a request's time limit
  starts with its first event (H 2).
- **Why it ended is known when closing starts** (H 1): `ClosingUntil` and
  `DrainingUntil` carry what `Closed` will say (built with 6a), as the owner
  is gone by then. `Broke` is for the two ends that have no such reason.
- **The code after the grace is the protocol's** (`protocolStopped`):
  H3_NO_ERROR for HTTP/3, 0 for HTTP/0.9 (H 3; haproxy had that bug).
- **Each `Said` states the deadline anew;** `Nothing` is none, as with the
  core's (G5).
- **What comes before `HandshakeCompleted` is kept** (H 4). The core tells
  the peer's stream limits just before it, in the same list. The owner keeps
  the events from before it, calls `protocolStart` there, applies its
  `Said`, and then gives the kept ones and the later ones in order. If
  `protocolStart` throws there is no `Running`: the connection closes with
  `protocolBug`, no `runEnd` is called, and the threads already forked are
  ended. If shutdown has begun by then, `runStop` follows at once.
- **Order.** The `Said` of one event is applied before the next is given;
  outputs which that makes go to the end of the queue. After `ClosingUntil`,
  `DrainingUntil` or `Closed`, whichever is first, only `runEnd` is called.
- **`wake` sets a flag** and fills the owner's `MVar`; it has no entry in the
  inbox, and after the end it does nothing. A handler writes to the
  application's inbox first and wakes after. The owner clears the flag
  before `runTick` reads that inbox, as tokio-quiche does: the other way
  round a wake is lost. The flag counts as "something in the inbox" in the
  turn's steps 5 and 6, or a handler would wait for 32 datagrams.
- **`runTick` does both** each time: it looks at the application's inbox
  and at its deadline (G10). At most once a turn, at its step 4.
- **There is no `post`** by which a handler's input goes round the
  application's core (H 5). HTTP/3 may not use one (G9), so step 6 would test
  a way that step 7 does not take. The HTTP/0.9 responder has a small inbox
  of its own.
- **Handlers are started with `fork`,** so the owner has their threads and
  can end them as HTTP/2's does (G4). It is masked: the thread is in the
  owner's table before it can be interrupted, and leaves it in a `finally`
  of the owner's wrapper, which also reports what escapes a handler. Only
  the owner's thread calls it, so none is made once the owner has begun to
  kill them.
- **`runEnd` sets a state that stays,** which every read and write of a
  handler looks at first, and then wakes them: one that begins to wait
  after it sees it (kazu quic's #243 and #244 were this). It is called
  before the shell is closed and before the grace. A flag set before the
  call keeps the `finally` from calling again one that threw. Handlers never
  hold the shell.
- **If one of these throws,** the connection closes with `protocolBug` and
  it is reported; the shell is sound, so the close is sent. After that only
  `runEnd` is called, itself under `try`. An asynchronous exception is not
  caught here: it ends the owner (G18).

**Left to step 7,** which may change these types: an event for a stream
whose octets and FIN are all acknowledged, without which HTTP/3 cannot know
that its last response arrived before it closes (H 6); a list of protocols,
chosen by the ALPN agreed (H 7); and what HTTP/3 does with a peer that
allows fewer than three unidirectional streams (H 8; closing with
H3_GENERAL_PROTOCOL_ERROR is recommended there).

There is no queue of connections to accept, so none can end while waiting
in one (HAProxy CVE-2026-158572).

**Part 6d-i as built** (2026-12-28; `Hyperdrive.Server.QUIC.Inbox`, `Turn`,
`Clock` and `Counters`), where it says more than the plan:

- **A waiting datagram costs its octets and 256 more,** in both budgets,
  about what its path, its `ByteString` and its place in the queue take. By
  octets alone 10,000 inboxes of 256 datagrams of 21 octets would count as
  54 MB and take 640.
- **The budget is short when half of it is used.** From then on an inbox
  holds what an equal share of the whole pays for, 16 datagrams at least;
  the live connections are counted beside the budget, by whoever starts and
  ends them (6d-ii).
- **An empty inbox may take room from a sixteenth more** (Fable's review,
  finding 4): the shares bind only from about 114 connections on, so that
  many full inboxes of large datagrams would have used all 64 MiB and shut
  out everyone else. The hard limit is 68 MiB with it, and the last 4 are
  one datagram each for connections whose owners keep up.
- Room is taken from the budget before the inbox is looked at, and given
  back if the datagram is not put there. The other way round, an inbox
  closed in between would give back what was not yet taken.
- **A stateless reset is told once** while it waits: it is the one thing in
  the inbox's second part that a peer could repeat without bound.
- **More than 1024 datagrams unsent: none are taken in** until there are
  fewer; and with more than 32 unsent, sending does not stop because
  something came. The plan's rule alone, one datagram sent for as many as 32
  read, would let a client that never pauses have our answers pile up.
- What is above the connection is two functions here (`Above`), given each
  output and a tick, and answering with inputs and a deadline. 6d-ii's
  `Running` goes on top. The inputs are applied before the next output is
  given, and what they put out comes after the outputs already there.
- `wakeAbove` sets a flag and then fills the `MVar`; the turn clears it
  before the tick, so a wake during the tick makes another.
- The timer waits an hour at most, as a deadline can be the end of time,
  which GHC's timer manager would take for the past. A deadline
  that is only put off is not told to the timer: it goes off at the old time,
  finds nothing passed, and is set again.
- A turn that ends the connection sends the close, posts the hand-over, and
  then, if the socket took no close, `CloseUnsent`. Of two hand-overs in one
  entry (we closed, and then read the peer's close) the last is posted.
- The loop ends with the hand-over; `dropHeld` then gives back the held
  datagrams' room, the timer and the wait for the socket, and `closeInbox`
  the inbox's. Calling both, however the owner ended, is 6d-ii's `finally`.
- **An owner can be killed at any point,** so each step that takes something
  and the note of it are under one mask, none over anything that waits.
  `handedOver` says whether the endpoint was told of the end: 6d-ii's
  `finally` posts `ConnClosed` only if not, as after a `ConnClosing` it
  would take the stand-in down.
- Fable reviewed it (`fable-step6d1-build-review.md`): no fault that this
  part can reach. Its five findings are settled: the test that a wake
  between `arm`'s two steps is not lost, a note for each timer of whether it
  has fired, the masks, the sixteenth, and a test that did not show its
  claim.

**Part 6d-ii as built** (2026-12-28; `Hyperdrive.Server.QUIC.Owner` and
`Protocol`), where it says more than the plan:

- **`startOwner` does what follows a failed fork itself:** it closes the
  inbox, posts `ConnClosed`, reports the exception and gives Nothing. The
  dispatcher has only to put the inbox in its map first.
- **Only received datagrams take a permit,** and only until the handshake
  is complete, not every call of the shell: no input makes TLS do anything.
  So a timer, a shutdown or a client's second flight of ACKs never waits
  for others' signatures, but for the datagrams before it in the turn. The
  turn's time is read before that wait, so under load the first round-trip
  time can come out too long, never too short.
- **`HandshakeCompleted` is given to what is above** as well as to the
  endpoint: it is where the protocol starts.
- **What a call says is looked at before it is applied,** all that the
  connection would look at: the list, each action, each chunk, the
  deadline. A thunk that throws is then the protocol's mistake, and the
  connection closes with `protocolBug`; found by the shell it would have
  broken the connection.
- **After a `Close`, a throw or `protocolStopped` only `runEnd` is called,**
  also when events were waiting behind the one that was answered.
- **At a tick** `runStop` comes before `runTick`, and what the two say is
  applied as one. A shutdown that begins before the protocol has started is
  seen by the tick of the turn it starts in, so nothing looks for it there.
- **The owner outlives the connection** by its handlers' grace. By then the
  endpoint is told, and the shell, the inbox and the held datagrams are
  gone; what is left is a thread with a table. The wait ends when the last
  handler has gone, at the grace's end, or when the shutdown's grace is
  over. A handler that has not ended is then killed, by a thread of its
  own, as one that masks would hold up the rest. If `protocolStart` threw
  there is no grace: nothing could tell the handlers of the end.
- **`ownersLive` counts the owners until then.** The endpoint's limit of
  10,000 does not count those in their grace, so clients that open and close
  could have more threads than that. 6d-iii's dispatcher tells the endpoint
  of this count too, which refuses a connection by it.
- **An owner can be killed** in its turns, and in each wait of its clean-up;
  the links of the clean-up are each tried whatever became of the one
  before, so a second kill does not leave a key behind.
- **The permits are each server's own,** not those that TCP's take, as the
  plan has it: a process that runs both can make twice as many signatures
  at once, four for each capability. Whoever runs the two together (step 7)
  can share them.
- **`fork` throws in any thread but the owner's,** as nobody would kill a
  handler started after the end.
- **An owner's reports** are made on its thread and are not limited, as
  HTTP/2's are: one that hangs holds up that connection only, and what a
  connection can cause ends it.
- **For step 7:** `runEnd` is given no time, unlike the other calls.
- **Not reported:** a handler's `ConnectionClosed`, and what was thrown to a
  thread from outside. A stack or heap overflow is, though it comes that way.

**The timers** (2026-12-29; `Hyperdrive.Server.TimerQueue` and `EditRef`, over
`cbits/hd_wake.c`). The tests of 6d-ii found that every timer of the process
could stop for 1.3 s, and a small program for 2 s
(`step6-timer-convoy.md`). GHC's timer manager keeps all timers in one
`IORef`, changed with `atomicModifyIORef'`, which puts in a thunk and
evaluates it after. A thread that loses its capability in between holds up
the next to change the queue, that one the next, and the timer thread behind
them; once they can go on, each may wait a time slice of 20 ms for its turn.
With busy CPUs the chain grows faster than it shrinks. It is GHC's #9809,
mended in its `master` on 2026-11-12, and in no release. Loss recovery
cannot work so, and nor can the timeouts that protect HTTP/1.1 and HTTP/2.
The user decided on a queue of our own, for both.

- **`editRef` evaluates the new value first,** and puts it in only if the
  old one is still there. A thread that is stopped in the middle holds up
  nobody: the others go on, and it begins again. It is also used for the
  registry of connections' timers and the count of socket errors, which
  many threads change too.
- **One thread for each server,** which sleeps in poll(2) until the first
  timer is due. Whoever puts in an earlier one writes an octet to a pipe
  that it polls too. The call is a `safe` one, so it holds no capability.
  Nothing in it is Linux's alone.
- **A timer's action runs on that thread,** and must be quick; one that
  throws stops no other. It is not masked: a masked thread's stack overflows
  without an end (Fable's review).
- **An edit can come too late again and again** if others change the queue
  without a pause, the timer thread's too. Each owner changes it a few times
  a round trip at most. With 32 threads that did nothing else (800,000 timers
  made and cancelled a second) the longest sleep of 1 ms took 54 ms; a test
  does the same with a thread for each capability.
- **Never early,** and rounded up to a millisecond, as poll counts them.
  Late by as long as the thread waits for a capability, and then the thread
  it wakes: 60 to 80 ms at worst with every CPU overloaded, in 24 runs in
  which GHC's was 40 to 60 at worst in most and 940 and 1,340 ms in two.
- **At the queue's end what is left goes off,** and a later `sleep` or
  `expiry` does not wait. A shutdown begun by another thread could still be
  waiting out its grace as `withServer` returns; it would wait for ever.
- **The pipe is closed by a finalizer,** once nobody can write to it. Closed
  at the end, a thread that had just changed the queue could write its octet
  to a connection that had been given the number since.
- **Used by** the clock of the QUIC owners, the ticker of HTTP/1.1 and
  HTTP/2, the shutdown's graces, and the pause after a failed `accept`.
  `withTimers` makes the queue, and `timersQueue` gives it to 6d-iii.
- **Still GHC's:** `settingsHandlerTimeLimit`, which is
  `System.Timeout.timeout` around the application, and whatever the
  application uses itself. Such a call can also hold up the thread that
  makes it.
- **Tests** that use GHC's timers to measure time run apart from the
  owners' and the turns', which keep the CPUs busy: `timeout` alone held
  one up for 460 ms there. One test holds GHC's timer thread for 0.9 s, and
  our timers go on.
- Fable reviewed it (`fable-timers-build-review.md`): no error. Its three
  suggestions are taken, and those of its notes that change something.

### The dispatcher, failures and shutdown (part 6d-iii)

`Hyperdrive.Server.QUIC`: `withQuic :: Settings -> QuicSettings -> Protocol
-> (QuicServer -> IO a) -> IO a`. Its loop: the inbox; one datagram; the
answers; and only after `NothingNow` a wait for either, which cancels the
other's registration when it ends (F27). After 32 datagrams it yields. A
`Reply` that meets EAGAIN is dropped and counted: the dispatcher never waits
to send. It reads the clock for each datagram (G26).

**Failures**

- **Receiving:** EINTR again at once; any other error is counted, logged
  at a limited rate, and followed by a wait of 1 ms, doubling to 100 ms,
  until a receive succeeds. After 10 s of nothing else, or at once on
  EBADF, ENOTSOCK, EINVAL or EFAULT, the dispatcher fails.
- **A throw while the endpoint handles a datagram:** the endpoint is as it
  was, so the datagram is dropped, counted as a bug and reported through
  `settingsOnException` at most once a second (question 2).
- **A throw while it applies a connection's event** is fatal: IDs asked
  for once would never come, or a route never go. So is a failure of the
  entropy source, wherever it is met. That includes four IDs drawn in a
  row that were all taken, which only a broken source gives: it is a
  `ShellBug` now. The shell wraps both in one exception type of their own,
  and the dispatcher goes by the type (F11, G17).
- **When the dispatcher fails** its own thread closes down (F5, G6). It
  calls `settingsOnException` at once and stops receiving; closes every
  owner with the transport's INTERNAL_ERROR, handshakes too, by an input
  beside `RefuseHandshake` (G21); waits for them as in a forced shutdown, going on
  emptying its own inbox; closes the socket; and then throws the failure to
  `withQuic`'s thread, which is most often blocked in the action it was
  given. If that has just ended, `withQuic` finds the failure as it cleans
  up, and throws it. The socket is closed by whoever takes it from an
  `MVar`, so once, though an orderly stop may be running: a second close
  could hit whatever next has the number. kazu's dispatcher died in
  silence, the socket still bound.

**Shutdown**, in the stages the server has: at `beginShutdown` the endpoint
refuses new connections, those still in their handshake close (question 3),
and the others are told by `runStop`. When the grace is over all are given
`Shutdown` with `protocolStopped`. The server waits for the owners, each of
which has then sent its close, not for the 3 PTO, which can be longer than
the second allowed. Then
the dispatcher is stopped and waited for, and only then is the socket
closed. A connection begun as shutdown begins learns of it because it joins
`Timers` before it looks; that flag is what owners act on, and it wakes them
all (G25).

**For whoever deploys it** the documentation says: datagrams from source
ports below 1024 are dropped by default; which buffer sizes to allow; and
that IPv6 flow labels are the kernel's (`auto_flowlabels`).

**Counters** in one record, read by tests and by whoever wants them:
datagrams in and out, every `DropCause`, errnos, the kernel's drops,
EAGAIN, datagrams let go, late timers, bugs; and of stand-ins those made,
pushed out and ended, their answers, and those the limit refused (G13).
`StandInTotals` has the first three; the driver counts the answers
(`AnswerClose`) and the refusals (`Ignored ClosedLimit`).

**Part 6d-iii as built** (2026-12-29; `Hyperdrive.Server.QUIC` and
`QUIC.Dispatcher`), where it says more than the plan:

- **`EndpointFailed`** is the type the dispatcher goes by. The shell wraps in
  it a failure of the entropy source wherever it is met, four IDs in a row
  that were taken, and whatever is thrown while anything but a datagram is
  handled. An exception thrown from outside is not wrapped.
- **The endpoint is told how many owners live** (`ownersAlive`, an `EOwners`),
  each time the dispatcher finds the number changed, and refuses a new
  connection by the larger of that and its own count. So those whose
  handlers have their grace count among the 10,000.
- **Commands go from the server to the dispatcher in order:** serve, refuse,
  stop. It says when it refuses, and no owner starts after that: a wait
  for the owners to end that began earlier could miss one.
- **A forced end waits a second for the owners, kills those left, and waits a
  second more.** It takes them from `ownersThreads`, and kills each from a
  thread of its own, as `killThread` waits for one that masks. If an owner
  is there even then, the socket is closed when the last one has gone: its
  descriptor's number could be another file's by the time it sends.
- **While it fails the dispatcher does not empty its mail,** as the plan had
  it do. What the owners say to it is bounded, as they receive nothing any
  more, and there is no endpoint left to tell.
- **The wait after a failed receive** does nothing else, the mail included:
  it is 100 ms at most, and the loop looks at both after it.
- **`quicCounts` has beside the plan's** what became of each datagram given
  to a connection, and four numbers of now: owners, connections that have
  not closed, octets in the inboxes, octets held for the socket.
- **Reports are made by threads of their own,** one at a time and one a second
  at most for bugs and for errors of receiving, so whoever is told cannot
  hold up the dispatcher.
- **The action is interrupted by `QuicFailed`,** an asynchronous exception,
  and only while it runs; `withQuic` throws what the failure was, also if
  the action caught the interruption and returned.
- **An interrupted shutdown goes on at once to its forced part,** which cannot
  be interrupted and takes two seconds at most for each of its two waits.
- **Several timers met in one turn.** A test found deadlines set in the past,
  one or two in some runs. It is no fault of the core's: a `Timeout` meets
  one of loss recovery's timers, and if it is late the next may have passed
  too (each packet number space's losses, then the PTO). The turn now gives
  up to five, and only a sixth is counted as a bug and waits 1 ms.
- **Near `retryAbovePerPrefix`** a client's first flight of two datagrams can
  be split: the first draws a Retry, and the second, with the count just
  below 10 again, is admitted. That connection is nobody's, and ends by
  its handshake timeout, 10 s. It is counted among the client's own
  prefix, and shutdown closes it, so it is left as it is. The same can
  happen at `maxConnections`: the first datagram is refused, a connection
  ends, and the second is admitted. It has a place for 10 s.
- **Residency** is tested with 1,500 connections, not 10,000: the last 1,200
  may add 400 octets each, where one that is kept takes tens of thousands.
- **What 6c left open** is met. The socket is closed under the rule of its
  finding 7, and tested; and how to drop a source forged as another of the
  host's IPv6 addresses is in the documentation of `Hyperdrive.Server.QUIC`.

**Three more checks of 6d** (2026-12-30), as after steps 4 and 5:

- **The published advisories, read again for the driver**
  (`~/src/quic-survey/step6-advisories.md`; docs/advisories.md, rows D6 to D9
  and "Found by the third reading"). None applies. One small fault of ours
  on the way: if no thread could be made for a connection, the report of that
  was made on the dispatcher's thread, which whoever is told could hold up. A
  thread of its own makes it now. And what frees a path that the
  core forgets had no test. Step 7 got three more obligations.
- **Attacks on the whole server** (`HostileTests`): its real threads on four
  capabilities, over a socket that refuses, blocks and wakes for no reason, with
  clients whose datagrams are lost, repeated, altered, cut and held back, that
  move, vanish and leave, and among forged and replayed datagrams; a protocol
  that throws, hangs and leaves handlers behind; and one of five ends, after the
  attack or at any moment of it. Then no thread, handler or octet may be left,
  each connection's protocol was called in order, by one thread, and told how it
  ended, each client was closed only for a reason it can have earned, bugs and
  failures were reported and counted, no client has had octets not its own, and
  one that behaves was served before the attack, and during and after it where
  the end waits for the moves. It found no fault of the server's. It sees from
  outside only: alone it catches 47 of the 148 mutants of `Owner`, `Dispatcher` and
  `QUIC.hs`, which have tests of their own.
- **The C under sanitizers** (`scripts/sanitize-c`; in the weekly `mutation` job of
  `ci.yml`): both packages' suites under AddressSanitizer, LeakSanitizer and
  UndefinedBehaviorSanitizer, and `scripts/c-edges.c`, which calls the functions
  that take a buffer with sizes at random, right and wrong, on buffers that end
  at a page that cannot be touched; the others have the suites only. No fault
  found.

### Tests against other people's clients (parts 6e to 6g)

**6e, every day.** The HTTP/0.9 responder is test code, with a handler
thread for each request, as HTTP/3 will have: it waits for the FIN, takes
4 KiB at most and only `[0-9A-Za-z./_-]`, refuses `..`, and answers an
error by resetting that stream. A request not complete in 10 s is reset
too. No handler runs until the FIN has come, so requests that never end
hold no threads. For a real server the time limit and the least rate for a
stream (Q13; `docs/advisories.md` D9) are HTTP/3's, in step 7, and that
row will say so (F7). With it:

- our own client shell, over loopback;
- ngtcp2's example client, in two unprivileged network namespaces with
  `netem` between: transfer, loss, ChaCha20, Retry, key update, a client
  whose address changes, a path of a smaller MTU, IPv6. That it speaks
  HTTP/0.9 to a server was not known (G22); it does;
- h3spec 0.1.15's cases for QUIC servers (I). That it works against a server
  without HTTP/3 was not known either; it does.

**Part 6e as built** (2026-12-30; `hyperdrive-server/hq`,
`scripts/interop-clients`, flake check `interop-clients`). Both unknowns are
settled: ngtcp2's client, built with its HTTP/0.9 codec
(`nix/ngtcp2-hq-client.nix`; nixpkgs' 1.23.0), gets files from our server,
and h3spec needs no HTTP/3 for its QUIC cases.

- **The responder** (`HTTP09.hs`) is in the test suite, where it is driven
  with events and times that the test makes up, and in `hyperdrive-hq`, a
  program behind the flag `interop`, which 6g's image can use. A handler
  has a slot for one piece; the connection takes it when the last `Send`
  was answered.
- **The script** gives each case a server, two namespaces and a pair of
  interfaces of its own, so that cases run at once. A case compares the
  files, asks of the server's counts that nothing went wrong, nothing is
  left and no datagram was too long for the socket, and looks in the logs for what it is about, as a transfer would pass
  without it: a Retry, packets of the next key phase both ways, the client's
  address at the request's beginning and end, the size that the MTU search
  must find.
- **15 cases:** transfer, multiplexing (1000 requests), loss, disorder
  (reordered and doubled), ChaCha20, AES-256, Retry, key update, a new port
  and a new address the client knows nothing of, a migration, an MTU of 1300
  and of 1500, IPv6, h3spec. No fault of ours was found. h3spec: 43 of 44;
  the other is CRYPTO in 0-RTT, which we do not offer.
- **The small MTU** needs many small files: a probe goes only with nothing in
  flight, and 12 are lost before the search is down to 1252. A single file of
  3 MB gives it ten such moments. The client's `--no-pmtud` is so that only
  our side's search meets the limit.
- **Fable's review** (`~/src/quic-survey/step6e-review.md`): no error. Of 13
  faults put into the core, the shell and the C, the cases caught seven. Four
  more are caught by what was then added: a wrong PATH_RESPONSE, one
  connection ID kept on two paths, a lost MTU probe believed, IPv6's probes
  sized for IPv4. Losses found only by time and a repeated packet taken as new
  do not show at a client; the harness's tests are for those.
- It needs the kernel's `sch_netem`, which CI loads first.
- `scripts/mutation-test` now stops when `MUTATION_TEST_OPTIONS` matches no
  test: before, every mutant "survived".

**6f, qlog and a key log.** qlog in the drafts' current form (main schema
and events, both -16), JSON text sequences, the Core events. Events are
recorded after validation; ranges, frames and parameters have caps, as
ngtcp2's two CVEs were peers' values overflowing its writer. A bounded
queue leads to one writer, which drops and counts when it falls behind;
files have a size, a number, and names from our IDs, created exclusively;
the first write error ends it for good. The key log needs one function
more in the TLS shim. Both are off unless asked for in `QuicSettings`; the
key log's setting says that it gives away every connection's contents.

**Part 6f, the plan in detail** (2027-01-01; revised the same day after
Fable's review, `step6f-plan-review.md`, and its review of the revision,
`step6f-plan-rereview.md`; where the work changed it, it is given as built).

- **Two halves.** What a connection's log says is pure, in the core's
  package (`Hyperdrive.QUIC.Qlog`): from a step's time, input, connection
  after it and outputs, and the log's own state, to the events' octets. It
  takes nothing from the core that is not already read by the tests, and
  the core does not know of it. Where the octets go is the server's
  (`Hyperdrive.Server.QUIC.Log`).
- **The hook** is the observer that the shell already has for the harness's
  model. The owner adds its own to whatever observer is there, for each
  connection, if a log was asked for and there is room for one more. Off,
  it costs the one comparison a step that it costs now. What an observer
  throws ends the connection, so the log's catches it: that log ends, with
  one report to the server, and the connection goes on.
- **The first events** (version_information, connection_started, our
  parameters_set) are written at the first step that is observed, which
  takes TLS's Initial keys, in the same moment as the connection is made.
- **What is logged:** the Core events of the QUIC draft
  (version_information, parameters_set, packet_sent, packet_received,
  recovery_metrics_updated, packet_lost), and of Base: connection_started,
  connection_closed, packet_dropped, packet_buffered, key_updated,
  key_discarded and tuple_assigned. Left out: what the endpoint sends and
  drops where there is no connection, or none any more (Retry, Version
  Negotiation, stateless resets, and the close repeated by a stand-in),
  the frames of a packet lost (they are in its packet_sent), mtu_updated
  (a probe is marked as one), and congestion_state_updated (Base), which
  recovery_metrics_updated's window and threshold give. What has no event
  there is a `loglevel:warning`: a datagram refused by the socket for its
  size, and what was left out of an event or of the log.
- **A packet is received** once the core took it: one that is a duplicate,
  forged, late or from a wrong address is a packet_dropped. There is one for
  each `Dropped` the core or the shell gives, and for nothing else. The shell
  tells the observer of the drops that it only counts (those after the
  first in a datagram), so that all are in the order in which they were,
  those after the peer's close too.
- **Losses** are found from the spaces before and after the step: a packet
  that was there, numbered no higher than the largest acknowledged, and is
  there no more, was acknowledged by this step's ACKs, refused by the
  socket, or lost. Packets not in flight are lost by the same rule (RFC
  9002 A.10); but once 1000 of them are tracked the core forgets the oldest
  as it sends another, and no loss of such a packet is told. What the timer
  declares comes before the step's input, which can close the connection and
  leave nothing to see it by, so it is found again with the core's own
  function. None is lost of a level whose keys are discarded, nor by the ACK
  in a step that closes the connection. The trigger is the packet threshold
  if the number is that far back, or else the time's. (Fable would have the
  core keep what it declared. This needs nothing of the core. It looks only
  if fewer packets are tracked than were and were sent, and then at those up
  to the largest acknowledged, as the core does on an ACK.) The harness
  compares them with its model's, in every test over a link, but for the step
  that closes, where the model has stopped: a test of the log's own has that.
- **What is never in a log:** keys, tokens, reset tokens, and the octets of
  streams and of CRYPTO. Lengths are. IP addresses and connection IDs are in
  it, and the setting says so.
- **key_discarded** is written for a level's keys. It is not for those of
  the generation before a key update, nor for what is freed as the
  connection ends.
- **A peer's text** is only the reason phrase of its close: every control
  character, quote and backslash in it is escaped, so that it cannot end a
  record and begin another; one that is not UTF-8 is logged in hex. Integers
  from 2^53 are strings.
- **Caps:** 64 frames a packet, 64 ranges an ACK, the rest counted in a
  warning. Everything else in an event has a size of its own, or is no
  longer than the packet it came in.
- **Encoded on the owner's thread,** to octets of exact size, since an event
  not yet evaluated would hold packets and connections. They go to one
  queue for the server, bounded in octets (8 MiB). When it is full, a
  step's events are dropped, and the steps are counted: in the connection's
  log, as a warning with the number when there is room again or at its end,
  and in `QuicCounts`.
  Whether there is room is asked before a step is encoded.
- **One writer thread,** which makes, writes and closes the files. A file is
  `<original ID>_server_<32 hex digits>.sqlog`, as the draft has it: the
  client's first Destination Connection ID, at most 40 hex digits, which is
  the group_id too, and 128 random bits of ours. It is made exclusively, with
  mode 0600, and no symbolic link is followed. What is to be written waits in
  the writer until all that was in the queue has been taken, or the file ends.
- **Limits,** in the settings: the files from the start to the end of the
  server (1000), those open at once (64: a process may often have only 1024
  descriptors, the server's sockets among them), the octets of each (64 MiB)
  and of all (1 GiB). After the last whole step within them comes a warning
  that the log ends there. A connection for which there is no file is not
  logged, which is counted.
- **The first write error ends logging** for the server's life, with one
  report, and what is queued is thrown away. The connections go on.
- **The key log:** a flag of the TLS configuration, which sets the library's
  callback. It puts the line in the session's buffer in C (4 KiB, made for
  the first line, so that a session without it has none; the five lines
  there are take less than 1 KiB, and what does not fit is left out). The
  shell takes it after every call of TLS for the handshake, one that failed
  too, and gives it to a function of its configuration (`withKeyLog`). The writer adds it to
  the file, which is opened for appending with mode 0600, no symbolic link
  followed. The buffer is wiped when taken and when freed; the line is then
  on Haskell's heap, which is not, until it is written. Lines are not under
  the queue's limit for events, but have one of their own (1 MiB, and in the
  file 64 MiB from the start of the server), so that a busy log does not
  lose keys; those past it are dropped and counted.
- **At shutdown** the writer finishes what is queued after the last owner has
  gone, and has 2 s for it. Then it is left where it is, not killed: a
  thread in a write to a disk that hangs takes no exception, and who kills
  it would wait with it.
- **Tests:** every event against the draft's definitions, as a table of
  fields and types that an encoder's output is parsed with; each record one
  line of JSON; hostile values (largest integers, reasons of every octet, 700
  ranges, 1200 PINGs); the log beside every link of the harness, its
  packets against the wire's and its losses against the model's; the
  writer with a full queue, a full disk (`/dev/full`), each limit, a
  directory that is not there, a symbolic link; an encoder that throws; a
  datagram with drops around a good packet and after a close; a forged
  record in a reason phrase; no secret in any log; the key log's secrets
  against the keys in use, and after a handshake that fails. By hand, once:
  real logs against the drafts' own CDDL.

**Part 6f as built** (2027-01-01; `Hyperdrive.QUIC.Qlog`,
`Hyperdrive.Server.QUIC.Log`, `withKeyLog` and `addStepObserver` in the
shell, `keepKeyLog` in the TLS package). `quicQlog` and `quicKeyLog` in
`QuicSettings` turn them on; `hyperdrive-hq` does for `QLOGDIR` and
`SSLKEYLOGFILE`, as the interop runner sets them.

- **The writer's `open` and `close` are foreign calls of our own,** declared
  safe. The unix package's are not: a directory on a file system that hangs,
  or a FIFO that no one reads, held up every thread of the server, and the
  connections with them. A test with a FIFO found it.
- **No path is told as given up as the connection ends.** The core has none
  then, and the first real logs had a tuple_assigned after their
  connection_closed.
- **Real logs:** the 15 cases of `interop-clients` pass with both logs on. All
  64,600 events of the 58 logs are as the test suite's table of the drafts has
  them, and, as that table is ours, as the drafts' own CDDL has them too, by
  the `cddl` tool, with each event's data against its own name's type. The key
  log has TLS 1.3's five kinds of line for each of 69 sessions.
- **Mutants** found what the tests had left open in the events: losses at the
  very time or threshold, of a probe of the path MTU or as the connection
  closes, our own ACK delay exponent, who began an update of the read keys, a
  packet's key phase in the step that updates, one frame or range too many.
  Each has a test now.
- **Fable's review** (`~/src/quic-survey/step6f-review.md`): the build was
  sound, with no forged record, no secret in a log and nothing done per step
  when off; its findings are settled. What is logged once (a path's name, the
  peer's parameters, the close) was lost for good if its step found the queue
  full: it is now logged with the next step that is. The first step's events
  are in one piece with the header, so that there is no log without them. The
  check of which packets an ACK covers was quadratic in what the peer sends,
  and is one pass now. A packet after the connection's end is dropped with
  its own reason. No probe is marked in a step that takes in a datagram, as
  none is sent there; the test for that found that a path's own challenges,
  which go before a PTO's probes, were marked in their place. Files are
  tested to be closed in a program that is started. A second review, of these
  changes (`step6f-rereview.md`), found no error in them.
- **Not seen in qvis,** the usual viewer: building it means running other
  people's npm code here, which was not allowed.

**6g, the interop runner.** An image made by nix, and a job weekly and on
demand, from `master` as the others are, with the runner and the clients'
images at fixed versions. Clients: ngtcp2, picoquic, aioquic, kwik, rama,
quic-go.

- **Expected to pass:** handshake, longrtt, transfer, chacha20,
  multiplexing, retry, blackhole, keyupdate, amplificationlimit,
  transferloss, transfercorruption, handshakeloss, handshakecorruption,
  rebind-port, rebind-addr, ipv6.
- **What those need of us** (F6): source ports below 1024 allowed, or 1.6%
  of the rebinds would fail; for the two multiconnect cases, 180 s for the
  handshake and no path MTU probes; the image sets its own routes; a key
  file with an EC PARAMETERS block first, read or skipped; and the cases
  for which the runner tells the server only "transfer" work with one
  configuration.
- **Answered 127, "not supported":** resumption, zerortt, ecn, v2,
  connectionmigration, and http3 until step 7.
- goodput and crosstraffic wait for step 9.
- A file says what each client is expected to do in each case, with the
  reason for a failure; the job fails on any difference, better or worse.
  handshakeloss and handshakecorruption fail now and then for every
  server, so a failure there is run once more before it counts.

**Part 6g as built** (2027-01-01; `nix/interop-image.nix`,
`nix/interop-runner.nix`, `scripts/interop-runner`,
`scripts/interop-expected`). All 16 cases expected to pass do, with each of
the six clients, and the other six are answered 127: 132 results.
Three whole runs on one machine gave that, two of them with one
`handshakecorruption` run a second time.

- **The image** is 41 MB. Its script turns TESTCASE into options of
  `hyperdrive-hq`: `any-port` always, `retry`, and `patient` (180 s for the
  handshake and for a silent client, no path MTU probes) for the two
  multiconnect cases. The others
  are all "transfer" to it, with the one configuration.
- **A SIGTERM ends the server in order,** with its counts said, and with
  status 143: the runner goes on to judge a case if client or server ends with
  0, so a server that did would speak for a client that failed.
- **The script** runs rootless podman here and in CI alike, with the runner
  at commit 1458e18 and the images by digest. Every client has a store and
  networks of its own, so that all run at once: about 9 minutes, where one
  after another they would take 45. It fails a case that succeeded if the
  server reported an exception or a bug.
- **The runner is changed** as little as podman wants (`interop-runner.nix`
  says how), and fetches no image itself: it cleaned up with one of its own.
- **The key file** with its EC PARAMETERS first is read as it is: the TLS
  package has a test of that.
- **The job** is two in `weekly.yml` on `master`: the image, built once, and
  one job for each client. New digests go in `nix/interop-images.json` by
  hand, so that a failure is ours or the new image's, never a mystery. The
  jobs have not run on GitHub yet.
- **What failed now and then,** once each, in some 340 cases:
  - ngtcp2, `handshakecorruption`: one handshake of 50 never ended. Its log
    was not kept. What was on the link fits our idle timeout: 30 s, where a
    client's probes come further apart than that after some losses. So the
    timeout is 180 s in these cases now, as the handshake's is; that it was
    the cause is a guess.
  - quic-go, `handshakeloss`: its own limit of 10 s for a handshake. It had
    all but the last 29 octets of our ServerHello after 1.2 s, both of its ACKs
    were lost, and we had no round-trip time but the first guess, so our probes went 1, 2 and
    4 s apart, though its own PINGs arrived all the while. By RFC 9002; but a
    server that took such PINGs as a reason to send again (ours does, once a
    connection, 4b-ii) would have got through.
  - kwik, `handshakecorruption`, after the change above: 49 of 50 files came.
    Why was not found.
  - docker compose, over podman, waited for containers that had all ended,
    until the time was up. The script knows this by the log, and runs such a case again.
- **A server that sends no Retry,** made for the purpose, fails `retry` and
  passes `handshake`, and the script says so.
- **Fable's review** (`~/src/quic-survey/step6g-review.md`): no error in the
  results above. Settled: a fault that our server reports in a multiconnect
  case is no longer forgiven by the second run; a server that ends without its
  counts is a failure; one client's trouble with podman leaves the others'
  results; an interrupted run leaves no service behind.

### Parts, each committed when its tests and mutants pass

- **6a, the core and the shell:** freeing at closing; `Outgoing`; the
  hand-over's outputs; `RefuseHandshake` and the close for a server's failure.
  *Tests:* what a closing, a draining and an ended connection hold, measured
  with 1 MiB owed on a stream; every input given in those states; the
  numbers of a datagram against what the client opens, coalesced and not.
  *Mutants:* each field kept; numbers of the wrong level.
- **6b, the stand-ins:** (built with 6a, 2026-12-28) *Tests:* against a model over random datagrams,
  addresses and times: the limit of three, the doubling, silence when
  draining, the end, the bound, with 10,001 of different ends. haproxy's
  bugs in its own (D, Q3) are met thus: members left unset, by the test for
  thunks; endless wake-ups, by having no timer; the idle timeout while
  closing, by the stand-in having only its end. Beside a core in its closing
  state, for datagrams of one good packet that is no close, from one
  validated address: the same answers (elsewhere they differ by rule: the
  core counts packets that open, F8). A client's Initial repeated after the
  close draws the close and no second connection (F1). And a real client
  that lost the close, which gets it from the stand-in. A dropped reply, and
  an answer owed to one address with datagrams from another. *Mutants:*
  every check. The comment on `esRetries` is made exact here: a flood of
  unknown versions no longer empties it, one of forged Initials does (F30).
- **6c, the socket:** *Tests:* on real sockets, both families and mapped:
  the local address a datagram came to is the one the answer leaves from
  (127.0.0.2 and the like); no octets, too many; each option read back;
  in a network namespace with a small MTU, that a probe is refused and
  never fragmented; a forged ICMP message changes nothing. *Mutants:* each
  option, each drop.
- **6d-i, the inboxes and the owner's turn** (F19), over the fake socket and
  a clock the test moves. *Tests:* every errno; a full inbox for ever, with
  the handshake still ending at 10 s and something still sent; a deadline
  that passes during the 32nd datagram, met in the next turn; an ACK after a
  long wait, with its true round-trip time; 100 ms held on an idle
  connection; EAGAIN with a timer and with shutdown; the limits of 32,
  counted in the fake socket's calls, and those of 100 ms and 1 ms by the
  clock (F20); a datagram put in an inbox between any two steps of its
  closing, by a hook there; both budgets back at zero after any end.
- **6d-ii, an owner's life:** the application's side, closing and the
  hand-over, the `finally`, the semaphore, `contextPeer`. *Tests:* an
  exception, ordinary and asynchronous, at each place an owner can meet
  one, with no key, timer, thread or octet left; a handler blocked on a
  write or a read woken at closing; the address through a migration that
  succeeds and one that fails.
- **6d-iii, dispatcher, failures, shutdown.** *Tests:* over loopback with
  our client: many connections at once, each with several streams; the
  dispatcher's death reaching all three places, with the socket closed last
  and once, and `withQuic`'s thread blocked in its action; an owner's bug
  ending one connection and no other; shutdown in each stage, with
  handshakes in progress, with a connection beginning; residency after
  10,000 short connections, and thread and descriptor counts.
- **6e, 6f, 6g** as above.

Advisories met here beside those in `docs/advisories.md` (F7, G27): haproxy
7183, one bad datagram ending the emptying (question 2); kazu 170, a closed
inbox still written to (6d-i); picoquic CVE-2025-24946 and lsquic
CVE-2025-24947, hash floods on first IDs, whose map stays ordered though
stand-ins keep them longer (6b).

Fable reviews 6a with 6b, 6c, 6d-i, 6d-ii with 6d-iii, 6e, 6f, and 6g.
After 6d the survey of advisories is looked through again for the driver's
sake, as after steps 4 and 5.

Without a go-ahead no timing is made: allocation for each datagram, in and
out, and residency for each connection are counted in 6d-iii.

### Not in step 6

HTTP/3 and `Alt-Svc` (step 7); GSO, GRO, `recvmmsg`, sockets for each
core, the timer wheel, where the dispatcher's thread is bound, room for a
stream's data that grows with the window (a download now stops near
168 Mbit/s at 50 ms), all step 9; ECN. GRO's buffers will want
`max_udp_payload_size` unsent again (F18). Retry's one allowance of 1000 a
second can be emptied by forged Initials, 1.2 MB/s of them, which then
keeps new clients out while more than 100 handshakes are in progress; a
share for each prefix would be the next step (F29).

### Questions for the user

**Decided by the user (2026-12-28):** 1 to 3 as recommended. 4 after a
survey of how nine others join HTTP/3 to their transport
(`~/src/quic-survey/step6-survey-h3-boundary.md`): with the changes it
recommended for now, which "The application's side" has.

1. **Who answers for a closing connection?** Q9 says its owner, counted
   among the 10,000 until 3 PTO have passed, about 3 s for a handshake that
   failed. **Recommended: the stand-in.** quic-go, haproxy and lsquic keep
   something as small; msquic, s2n, neqo and picoquic keep the whole
   connection but no thread for it; quinn keeps its task too, and has no cap
   to count it in (G24). The cost is new code in the endpoint, where
   haproxy's own had bugs; that a client's close is no longer read once ours
   is sent; and that a flood of connections that fail can push out others'
   stand-ins, so that a client whose close was lost waits for its own
   timeout. (To refuse new stand-ins at the bound instead would favour the
   flood's, which came first.) The other choice keeps the owner, with its
   streams freed, and leaves out 6b.
2. **A bug in the endpoint, met on one datagram.** Item 6 says fatal.
   **Recommended:** drop it, count it, report it, go on; fatal only for a
   connection's event or for entropy, a broken source included. Otherwise
   whoever finds such a datagram can stop the server at will. The other
   choice makes a bug impossible to miss.
3. **Handshakes in progress when shutdown begins.** **Recommended:** close
   them at once with CONNECTION_REFUSED, as quic-go does; they have asked
   for nothing yet. The client sees an error, unless it can fall back to
   TCP. The other choice lets them finish and use what is left of the grace.
4. **`Protocol`, `Running` and `Connection`,** which HTTP/3 will stand on.
   **Recommended:** as first planned, internal until step 7 has used them. The
   other choice is to settle HTTP/3's own needs first, on paper, and fix
   the types once.

### Not taken from the review

- **F22, keep nothing after a peer's stateless reset,** as quic-go does:
  Section 10.3.1 has a MUST for the draining period.
- **F9's first answer free of the limit** on a validated path: the MUST in
  Section 10.2.1 has no such exception, and the usual close fits.
- **F25's order of eviction,** those that have answered most first: ends
  are at most seconds apart, and it would want a second order kept.

Of the second review all is taken but G23, no Retry in the multiconnect
cases: Retry is allowed there, and testing it under loss is a gain.

## Step 7: HTTP/3 and QPACK (plan, 2027-01-02; revised after Fable's two reviews)

Fable's review is `~/src/quic-survey/step7-plan-review.md`; "(F n)" marks what it
changed, and "(G n)" what the review of the revised plan did
(`step7-plan-rereview.md` there; "(H1)" to "(H4)" are its third look). The survey made for the plan is `~/src/quic-survey/step7-survey.md`; "(S n)" is its
section n. It looked at quic-go, haproxy, nghttp3, h3, quiche, lsquic, kazu's
and neqo, and for `Alt-Svc` at Caddy, hypercorn and nginx too. Nothing is built.

Step 7 ends with `withServer` serving the same `Application` over HTTP/3 beside
HTTP/1.1 and HTTP/2, to other people's clients, browsers among them.

### What is decided already

- **Q17:** static QPACK only; the limit on field sections; two GOAWAYs; the
  codes for cancelling; unknown streams and frames; one control stream; RFC 9218
  with the scheduler in the QUIC core.
- **Q9, Q13, Q13a:** the budget; 1 MiB a stream and 2 MiB a connection of
  response data; 100 request streams, 8 unidirectional ones; the HTTP/2 timers.
- **Missing decisions** 2 (`Release`), 7, 8 (no push), 9 (left to here), 10
  (`Alt-Svc` from the listener that is bound), 16 (`contextPeer`).
- **"Decided after checking every requirement",** Streams and HTTP/3.
- **HTTP/2's own rules** (`http2-core-design.md`, C2 to C13), wherever HTTP/3 has
  no reason to differ: what the core answers by itself, `Expect`, responses
  without content, lengths that do not match, priorities (P4, P5, P9, P10).

### What this plan changes in them

1. **A stream that has used up its minimum rate may live on the connection's** (Q13a;
   C8). By HTTP/2's rule, streams that only wait for their turn are ended. See
   "Time", and question 4.
2. **Our SETTINGS go out when the handshake completes** (Q17: "without waiting
   for the handshake to be confirmed"). At a server the two are the same moment.
   What Q17 had in mind is a server's data before the client's Finished, which
   the core refuses (`BeforeHandshake`). Nothing waits for it: a client's first
   request does not need our SETTINGS, and it goes out with its Finished.
3. **No list of protocols** (H 7). One server speaks one protocol; the
   interop runner names its case before the server starts.
4. **`runEnd` stays without a time.** Nothing that HTTP/3 does there needs one.
5. **Errors of QPACK are of two kinds** (F16); Q17 did not say which is which. See
   "QPACK".
6. **A client may set its table's capacity to 0** (F2). Q17 makes every instruction
   on the encoder stream an error, but RFC 9204 Section 4.3.1 allows a capacity
   "lower than or equal to the limit", and ours is 0.
7. **A client that allows us fewer than three unidirectional streams is served**
   (F15; H 8 would have closed). We open one. It is opened when the client allows it.
8. **HTTP/3 has timers of its own** in `withServer`, not TCP's ("Operations and failure modes", CONCERN 15).
   Their flags for the shutdown are then its own too, so that its failure cannot end
   TCP's connections (F12).
9. **There is no second hundred of slots** (C6) for streams reset while their
   handlers run (F21). The credit for a request comes back when its handler has
   returned (Missing decision 2). A browser that leaves a page with 100 slow handlers
   waits for them before it can ask for more, where HTTP/2 lets it have 100 others.
   It is not refused, and handlers see the abort at their next read or write.
10. **HTTP/3 has no timer of its own for a connection without requests** (Q13a, "the
   HTTP/2 rules"). See "Time".

### The driver: from a handler to a QUIC stream

This is settled first, as the rest stands on it. There are three layers, in the
owner's thread but for the last:

```
QUIC core  --Event-->  HTTP/3 core (pure)  --Output-->  driver  --box, MVar-->  handler
           <-Action--                      <--Input---          <--inbox, wake-
```

**The types.** `Event` and `Action` move from `Hyperdrive.Server.QUIC.Protocol`
to a module of `hyperdrive-quic`, `Hyperdrive.QUIC.Application`, so that
`hyperdrive-http3` can use them without the server. `Protocol`, `Running`,
`Said` and `Connection`, which have IO in them, stay.

```haskell
-- Hyperdrive.HTTP3.Connection, in hyperdrive-http3
step :: Time -> [Input] -> Conn -> (Conn, [Output])
nextDeadline :: Conn -> Maybe Time

data Input
  = FromQuic     !Event
  | Respond      !StreamId !ResponseHead
  | WriteBody    !StreamId !ByteString
  | EndBody      !StreamId !Fields
  | Abort        !StreamId
  | WantContent  !StreamId
  | Consumed     !StreamId !Int
  | HandlerDone  !StreamId
  | Shutdown
  | TimedOut
data Output
  = ToQuic         !Action
  | NewRequest     !StreamId !RequestHead
  | Content        !StreamId !ByteString
  | RequestEnd     !StreamId !Fields
  | RequestAborted !StreamId !AbortReason
  | Writable       !StreamId
```

The names and meanings are those of HTTP/2's core, so that one handler side
serves both.

**One handler side for both.** What `Server/HTTP2.hs` has for handlers moves to
`Hyperdrive.Server.Handler`: the box, `addPiece`, `runHandler`, reading content
and trailers, `write`, `sendResponse`, the time limit and its 503. It is given a
record of what it may say (`respond`, `writeBody`, `endBody`, `abort`,
`wantContent`, `consumed`), each of which puts an input in the protocol's inbox
and wakes the owner. HTTP/2 does the same as before; its tests and mutants show
it. This is a commit of its own, before anything of HTTP/3 needs it.

**From the handler down.**

1. The handler adds its inputs to the connection's inbox, an `IORef` changed with
   `editRef`, and then calls `wake`. A response with its content at hand adds
   `Respond`, `WriteBody` and `EndBody` at once and waits for nothing.
2. The owner's `runTick` empties the inbox and gives it to `step` in one call.
3. `step` puts the octets each stream has to send in that stream's entry, and only
   at the end of the call makes one `Send` of them for each stream. So a small
   response is one `Send`, with its head, its DATA frame and the fin.
   The order for a stream is always `Send`, then `Reset` or `Stop`, then `Release`, and
   `Prioritise` after the `Send` that opens our control stream: the other way round
   is a misuse, or ignored (F14). A reset in the same call drops what was to be
   sent.
4. The QUIC core answers a `Send` without fin with one `Writable`: at once if it has
   room, else when acknowledgements make some. Until then `step` makes no other
   `Send` for the stream, which would be a misuse, and keeps what comes: a
   100 or a head, one write, and the end.
   **A large write goes to QUIC in pieces** of at most 64 KiB, one for each `Writable`
   (F3). A `Send` is taken whatever its size, and counts in the connection's 2 MiB;
   5 MiB at once would leave every other stream without room until 3 of them were
   acknowledged. (QUIC answers all the streams that wait at once, so 100 of them can
   take it to 8.4 MiB for a moment, G13.) These pieces are never copied for being a
   small part of their buffer: that rule is for what the application hands over.
5. When QUIC answers the `Send` that had the last of the write, `step` says
   `Writable`, and the driver lets the handler go on. The answer to a head or to a
   100 alone is not passed on, as no handler waits for it.
6. A `Send` with the fin has no answer, and nobody waits for one.

**What ends a wait.** Every wait of a handler is on its box, and ends with content,
the end, `Writable`, or `RequestAborted`. After a reset of ours, QUIC sends no
`Writable`, and after the client's STOP_SENDING none either. So `step` says
`RequestAborted` in the same call that resets, or that hears of it, for every
stream whose handler has not returned. When the connection ends, `runEnd` sets a
mark that stays, puts the abort in every box, and wakes each one. A handler that
begins to wait afterwards looks at the mark first. Those that started are then
given `settingsHandlerGrace`, as now.

**From the client up.** An `Arrived` goes to the stream's parser at once. Content
becomes `Content`, joined to small pieces in the box by `addPiece`. The client
gets credit back (`Consumed`) for content when the handler has taken it, and for
all else (frame headers, heads, frames that are skipped) when the parser is done
with it. A head that is not complete keeps its credit, which bounds what 100
of them can hold by the connection's window of 1 MiB. A client that has more than 32
heads of the full size under way at once, none of them whole, would wait for
their 30 s (F23). Giving credit sooner would allow 3.2 MiB a connection instead.

**DATA frames.** One for each write, whatever its size (S 4); a file is written
16 KiB at a time. Turns between streams do not depend on it, as QUIC takes them
by the packet. The frame's header and a payload of up to 1 KiB are copied into one
string. A payload that is a slice of under a quarter of its buffer is copied too,
as it is kept until it is acknowledged (L-11). A frame is never begun without its
whole payload at hand, so a handler that fails leaves none cut short.

**When a stream is over.**

- `Release` goes out once for each request stream: when its handler has returned
  and the `Send` with the fin, or the `Reset`, **has been given to QUIC** (F4), or the
  client's STOP_SENDING has come, after which we give neither (G5). An end
  that `step` still keeps does not count: QUIC would call it a misuse. For a request
  that never had a handler, the same without the first condition.
- As soon as the handler has returned, if the request has not come to its end, `Stop` with
  H3_NO_ERROR, or with the code of the reset if there was one; for a request that `step`
  answers itself, with the answer. QUIC needs this to let go of the stream (3d, M4).
  haproxy turned it off because of its own stream layer (S 5); ours sends the fin all the
  same, and a test holds it to that. It does not wait for `Release`, which a long
  response puts off: an upload that nobody reads would keep the connection's window full
  meanwhile (G4).
- The entry in `step` goes when it is released and our part is over: `Finished`, our
  `Reset`, or the client's STOP_SENDING, which can come after our fin and then no
  `Finished` does (F5). The
  driver's goes with `HandlerDone`. Events that come later find no entry and are
  ignored.

**A new event, `Finished !StreamId`** (H 6): all octets and the fin of our part are
acknowledged. The core says it once, where `sendDone` becomes true; not after a
reset. HTTP/3 needs it to close a connection only after its last response has
arrived.

**Unidirectional streams of the client are never released:** QUIC gives their credit
back itself, and a `Release` is a misuse (F11). `step` only forgets them.

**If a handler cannot start,** because the fork fails, the request is answered as if
its handler had thrown: a 500.

### QPACK (`Hyperdrive.QPACK.*`)

- **Our own encoder and decoder streams are not opened** (Missing decision 9).
  RFC 9204 Section 4.2 lets an endpoint leave out the encoder's if it will not
  use it, and the decoder's if its table's capacity is 0. quic-go and haproxy
  open neither (S 1).
- **The client's two are accepted, each once.** On its encoder stream a
  Set Dynamic Table Capacity of 0 is passed over, and all else is
  QPACK_ENCODER_STREAM_ERROR (F2). Its decoder stream is read: a Stream
  Cancellation is allowed, and not charged, since a client with a table of its own has
  to send one for each stream it gives up (Section 2.2.2.2; F10). A Section
  Acknowledgment or an Insert Count Increment is QPACK_DECODER_STREAM_ERROR, as
  we never insert (Sections 4.4.1, 4.4.3).
- **The decoder** takes a whole field section and counts the decoded size (name,
  value and 32 a field) and the fields as it goes. Past 32 KiB or 100 fields it
  stops and says so: 431 for a head, a reset with H3_EXCESSIVE_LOAD for trailers (F18).
  A string's length is judged against the octets that came before anything is
  allocated, so what a Huffman-coded one takes is at most 8/5 of them, 52 KiB for a
  section of 32 KiB.
- **Its errors** (F16). For the connection, QPACK_DECOMPRESSION_FAILED: an index outside
  the static table (Section 3.1), a Required Insert Count that is not 0 (4.5.1.1), a
  Sign bit of 1 with it (4.5.1.2), any reference to the dynamic table, a fault in
  Huffman's coding, and a string or integer that runs past the section's end. For the
  stream, with the same code: an integer over 62 bits (7.4). A string longer than
  we accept is a section longer than we accept, so 431.
- **The encoder** uses the static table for whole fields and for names, and Huffman
  where it is shorter. `neverIndexedNames` get the N bit, as in HPACK; the list is now in
  hyperdrive-hpack-codec, for both.

### Frames and streams (`Hyperdrive.HTTP3.Frame`)

- **The parser** is given octets as they come, at any cut, and holds at most one
  frame's header (16 octets) beside a payload it has agreed to keep. A length is
  judged when it is read, before any of the payload:

| frame | kept | too long |
|---|---|---|
| HEADERS, a head | to 32 KiB | 431, without reading it |
| HEADERS, trailers | to 32 KiB | reset, H3_EXCESSIVE_LOAD |
| DATA | no, passed on | over what `content-length` leaves: H3_MESSAGE_ERROR at once |
| SETTINGS, PRIORITY_UPDATE | to 1 KiB | H3_EXCESSIVE_LOAD |
| GOAWAY, MAX_PUSH_ID, CANCEL_PUSH | to 8 octets | H3_FRAME_ERROR |
| unknown | no, skipped | never |

  32 KiB is enough for every head that we would accept, unless its encoder uses
  Huffman where that is longer: each field counts 32 octets more than it has, which
  is more than its representation adds. quic-go does this too (S 2). The credit for
  what comes on a unidirectional stream goes back as it comes, as no more than
  that 1 KiB is ever kept.
- **Request streams:** HEADERS, DATA any number of times, HEADERS, with unknown
  frames between. Anything else known is H3_FRAME_UNEXPECTED for the connection,
  and so are HTTP/2's types (0x02, 0x06, 0x08, 0x09). After our 2xx to a CONNECT, of the
  known types only DATA may come (RFC 9114 Section 4.4).
- **The head** goes through `requestFromFields`, as HTTP/2's does: malformed is a
  reset and `Stop` with H3_MESSAGE_ERROR, refused is a response.
- **Unidirectional streams:** the type is read first. Control and QPACK streams
  once each, a second one H3_STREAM_CREATION_ERROR; a client's push stream the
  same; others get `Stop` with H3_STREAM_CREATION_ERROR and are forgotten. One
  that ends or is reset before its type is whole is let go (RFC 9114 Section 6.2).
  When a control or QPACK stream ends, is reset, or ours is stopped, the
  connection closes with H3_CLOSED_CRITICAL_STREAM.
- **Our control stream** is opened at the first `PeerAllows` of one, which the owner gives
  right after the start (F15), at urgency 0, with SETTINGS: the field section limit and
  one reserved setting. The QPACK settings are at their defaults, 0, and left out.
- **The client's control stream** (F19): a first frame that is not SETTINGS is
  H3_MISSING_SETTINGS, a second SETTINGS H3_FRAME_UNEXPECTED, an identifier that comes
  twice or is one of HTTP/2's (0x02 to 0x05) H3_SETTINGS_ERROR. DATA, HEADERS and
  PUSH_PROMISE there are H3_FRAME_UNEXPECTED, CANCEL_PUSH and a smaller MAX_PUSH_ID
  H3_ID_ERROR, and a PRIORITY_UPDATE for a push (0xF0701) always H3_ID_ERROR (F17).
- **The client's SETTINGS are not waited for,** and have no timer: no one has one
  (S 3), and QUIC's idle time ends a silent connection. Until they come there is no limit
  on our heads, its default; from then on a longer head becomes a 500, as decided.
- **Random octets** for the reserved setting and codes come from a small generator
  in `Conn`, seeded once in `protocolStart`. One H3_NO_ERROR in 32 is replaced by a
  reserved code; `H3.Config` has the number, so that tests can have it always or never
  (F22).

### Cancelling

| what happens | to QUIC | to the handler |
|---|---|---|
| client resets its request before the end, and our response is not whole in QUIC, and we had not said `Stop` | reset H3_REQUEST_CANCELLED | aborted |
| the same, before the head is whole | reset H3_REQUEST_REJECTED | there is none |
| client resets its request when our response is whole in QUIC, or after our `Stop` | nothing: the response goes on | content ends with an abort, if it still reads |
| client stops our response, at any time before `Finished` | QUIC resets; `Stop` H3_REQUEST_CANCELLED if the request is unfinished | aborted |
| fin before the head | reset H3_REQUEST_INCOMPLETE | there is none |
| fin inside a frame | the connection closes, H3_FRAME_ERROR | aborted |
| fin short of `content-length`, or content past it | reset (and `Stop`) H3_MESSAGE_ERROR | aborted |
| handler throws before its response | 500 | |
| handler throws after, or writes the wrong length | reset and `Stop` H3_REQUEST_CANCELLED | |
| a stream at or past our last GOAWAY | reset and `Stop` H3_REQUEST_REJECTED | there is none |
| time (below) | reset and `Stop` H3_REQUEST_CANCELLED | aborted |

The third row is there because a client has to answer our `Stop` with a reset (RFC 9000
Section 3.5). Were our response reset for it, a 413 sent before the upload was read
would be lost (F5).

A client may reset the request after we have all of it; QUIC does not tell (R15),
and nothing is lost.

### Priorities

As HTTP/2's (P4, P5, P9, P10), with the result given to QUIC as `Prioritise`.
A PRIORITY_UPDATE for a stream that is not open yet is kept until it is, the latest
for each. The ID must be one the client could open: our first limit and a stream
more for each `Release`, which is a little more than QUIC allows (F17). Beyond that, or for no request stream, it is H3_ID_ERROR
(RFC 9218 Section 7.2), so at most 100 are kept. One that does not parse is ignored
and charged, as in HTTP/2; the RFC only allows an error.

### Shutdown and closing

There is one way to end, used by `runStop`, and after a client's GOAWAY once it has no
requests left:

1. GOAWAY with 2^62−4, and a `Ping`. Requests are still served.
2. When the `Ping` is acknowledged, or after 1 s: GOAWAY with the first stream
   that has not been opened. Later ones are rejected.
3. When every request stream before that is over and released, **and all octets of our
   control stream are acknowledged:** `Close` with H3_NO_ERROR. What `step` keeps of it, or
   a control stream that the client has not allowed yet, counts as not acknowledged.
   This wait ends by itself after 1 s, or four times what the `Ping` took if that is
   longer (4 s if it was never acknowledged), counted from the later of step 2 and the last request's end (G9). Closing
   drops whatever QUIC has not sent, so without the wait an idle connection's second
   GOAWAY would never leave, and the client could not know that a request it had just
   sent is safe to repeat (F1).
4. If the shutdown's grace is over first, the owner closes with
   `protocolStopped`, H3_NO_ERROR, as built.

A client's GOAWAY with a larger ID than its last is H3_ID_ERROR.

### Time

- **A head** must be whole 30 s after its stream opened, else it is reset with
  H3_REQUEST_REJECTED, which lets the client try again. This is total, as in
  HTTP/2, and also bounds a stream that is opened and never used.
- **A connection without requests** has no timer in HTTP/3. In HTTP/2 a client's PING
  restarts that timer, so a client that wants to keep its connection can (C8). QUIC's
  idle time of 30 s does just that by itself: only what the client sends restarts it, and
  our first packet after that (G12). A timer here could not see the PINGs, and would end
  such connections all the same (F13; the first draft had one). The end is silent, as
  QUIC's is. An idle timeout of 0 in `http3Quic`, which means none, fails the start.
- **The minimum rate, as it is in HTTP/2.** Each stream has an allowance, which drains at
  240 octets a second while the client holds the stream up. HTTP/2's core cannot tell
  that from waiting behind a more urgent stream. Seen on the core as it is (survey,
  last section): a small response of low urgency is reset after 5 s, while the client
  takes another at 32 KB/s. HTTP/3 would have it more often, as it counts what is
  acknowledged, and up to 2 MiB wait their turn.
- **A stream is held up** while octets or a fin that we have for the client are not
  acknowledged, in QUIC or kept in `step`, or while its handler waits for content (a 100
  that is owed goes then, or never, if the response has begun). So a handler that computes, or has nothing to say for an hour, is not
  timed (G1). **Moved** are octets of request streams that are acknowledged, or arrive.
- **What is added is a reserve for the connection** (F7 to F9, G6, G7):
  - Each octet moved adds one to its stream's own allowance, as in C8, and one to the
    reserve. The reserve begins at 0 and holds 72,000 at most.
  - A stream that is held up and whose own allowance is empty draws 240 a second from the
    reserve. When it moves octets it has an allowance again, and uses that first.
  - Streams whose handler has returned, and all of whose octets are in QUIC, **draw as
    one,** however many. They hold no thread, and QUIC's 2 MiB bound their octets. One
    with octets kept in `step` draws for itself, as nothing bounds those (G3).
  - The reserve does not go below 0. When it is empty, as many streams are reset as are
    needed for the rest to draw no more than the rate at which octets were moved over
    the last 5 s: the core keeps five counts, one a second, and takes a fifth of their
    sum. One second would take a burst of acknowledgements, or one lost packet, for a
    slower link (H2). Those that have drawn the most since they began go first, of
    equals the highest ID. Those that draw as one count as 240, and go last, together:
    only when no other draws and less than 240 a second was moved (H1). If the reserve is
    still empty a second later, the same again.
- **A stream held up with no octet moved for 5 minutes** is reset, as in C8, whatever the
  others do, but not one of those that draw as one (G2).
- **What this does, and what not:**
  - A stream behind a busy one is paid for by the busy one. A client that moves nothing
    has all its streams reset at 5 s, as now.
  - A link that moves L octets a second carries L/240 handlers that wait. On 150 kbit/s
    that is 78: of 100 that all wait at once some 20 are still reset, where now nearly all
    are. Images whose handlers have returned all arrive.
  - A handler that waits 5 minutes for its turn is still reset.
  - To hold a handler costs 120 octets a second, where it was 240, if they move on its own
    stream, as they count twice; 240 if on another.
  - In HTTP/2, where it is built (http2-core-design.md, C8), nothing draws as one, and
    moved are octets handed to the driver. Of 100 large files at 150 kbit/s none is reset,
    as few handlers get to write again; of 100 uploads, 6.
  - As built there: "drawn the most" is drawn the longest without a break, and the counts
    are of this second so far and the five before it, divided by the 5 to 6 s they cover.
    The rest may draw six fifths of that, so that one second without an octet resets few.
    With five counts, the last 4 s alone would at times decide.

HTTP/2 gets the same rule first, as a change of its own (question 4).

### The budget

As C10: a burst of 1,000 and 100 a second; at the end of it, H3_EXCESSIVE_LOAD. Each
costs one: a request we refuse or answer ourselves; a stream error of ours; a
client's reset or stop before QUIC has our response whole, unless the reset answers our `Stop`; an empty DATA frame; a
PRIORITY_UPDATE that changes nothing, does not parse, or is for a stream that is
over; a MAX_PUSH_ID or GOAWAY that says the same again; a
unidirectional stream that ends before its type. Not charged, as Q9 has it: unknown
frames, streams and settings. nghttp3 charges those (S 8), but browsers send them on
purpose, and here each is bounded by its own octets.

### The server

**One `withServer` for all three.** `Settings` gets one field:

```haskell
  , settingsHTTP3 :: !(Maybe HTTP3Settings)   -- Nothing: no HTTP/3. By default on,
                                              -- where settingsTLS is set

data HTTP3Settings = HTTP3Settings
  { http3Core   :: !H3.Config
  , http3Quic   :: !QuicSettings
  , http3AltSvc :: !(Maybe AltSvc) }
data AltSvc = AltSvc
  { altSvcMaxAge :: !Int                 -- seconds
  , altSvcPort   :: !(Maybe PortNumber) } -- Nothing: the one that is bound
```

- **The same host and port number** for UDP as for TCP. With port 0, TCP is bound
  first, and UDP to the number it got; if that is taken, both are tried again, ten
  times at most. A UDP port that cannot be bound fails the start. (With no host given,
  QUIC listens on both families, and TCP as now on the first address that the system
  names, 0.0.0.0 on Linux.)
- **QUIC runs in a thread of its own,** inside `withQuicOver`, whose action only waits to
  be told to stop. So what is built there for failures stays as it is: a
  `QuicFailed` interrupts that thread, and not the user's action. What that needs (G8):
  - TCP is bound, then QUIC started, and TCP accepts only when QUIC has said that it is
    ready, with its port, or what it failed with. That exception is thrown by
    `withServer`. If anything fails after QUIC's start, QUIC is stopped first.
  - The thread is forked with its exceptions unmasked, as `bracket`'s first argument
    runs masked.
  - To be told to stop is a `TVar`, and its end another, set in a `finally`: telling a
    thread that has gone does nothing, and all who wait for it are woken.
  - `serverShutdown` a second time waits for the same end, for TCP's side too, which now
    returns at once. An interrupt while it waits makes QUIC hurry: `withQuicOver` gives its
    `hurry` out for that, as `quicHurry` (H3).
  - The thread catches what `withQuicOver` throws again after a failure, which has been
    reported by then.
  - `Alt-Svc` goes off first of all, in the thread's own handler for the failure.
- **Shared:** the certificate and key, read once, and the permits for handshake steps
  (T5), both given to `withQuicOver`. **Not shared:** the timers (above), and the limit on
  connections, which each listener has for itself (Q9).
- **Shutdown** begins for both at once: QUIC's thread is told, then TCP is stopped as now,
  then QUIC's thread is waited for. One grace for both, not one after the other.
- **`Context`:** `contextPeer` is read when the head is whole (16), `contextSecure` is
  True.

**If the QUIC side fails while running,** it is reported to `settingsOnException`, its
connections close, `Alt-Svc` is no longer sent, and TCP goes on (question 3).

**`Alt-Svc`** is added to an application's responses over HTTP/1.1 and HTTP/2 on the
server's TLS listener while QUIC runs: `h3=":443"; ma=86400`. Not if the application has
set the field, and not on a 421, where clients must ignore it. Not over HTTP/3, as with
Caddy, nor on the responses that the cores write by themselves. During a shutdown and
after a failure it is left out. (`clear` would make clients forget other, sound servers
behind the same name too, F20; they stop trying a dead port by themselves.) The value is
made once and kept in an `IORef`. **Behind a port mapping** the port that is bound is the
wrong one to name, and nothing would show it: browsers try, fail, and stay with TCP.
`altSvcPort` is for that, as `Port` is in quic-go (S 11), and the deployment notes say so.

### Parts, each committed when its tests and mutants pass

- **Before all** (question 4): the reserve in HTTP/2. *Tests:* the
  starved stream; the slow link, with the number that is reset, also with an ACK lost; C8's as they are.
  *Mutants:* each line of the rule.
- **7a, QPACK and frames.** *Tests:* RFC 9204's Appendix B.1; the static table
  against the RFC's text; round trips; every cut of the input gives the same; the QIF
  corpus's files made without a dynamic table, and its header lists through our encoder;
  limits at the octet; what is allocated for a declared length of 2^62. Against
  nghttp3 (1.18 is in nixpkgs), as HPACK's was against nghttp2: our sections
  decoded by it, its by us, damaged ones judged the same. *Mutants:* each check, each
  prefix length, each limit.
  *As built (2027-01-02):* `hyperdrive-http3`, with `Hyperdrive.QPACK.Static`, `Decode` and
  `Encode`, and `Hyperdrive.HTTP3.Frame` and `Error`. The reader tells a frame's type and
  length, and the core then says `keep`, `pass` or `skip`, so the table above stays in
  the core. A payload that is kept is copied as it comes, in pieces that double in
  size, so that it holds no datagram and one that comes an octet at a time costs
  no list; one that comes whole is a slice, and so are the fields decoded from it, so
  7c-ii has to decide what a request copies of them. nghttp3 agrees on sections whole and damaged (20,000 in the test, 200,000 in a survey), but for a limit
  of its own: names over 256 octets, or over 160 when Huffman-coded. The QIF corpus
  (an input of the flake) has 201 files made without a dynamic table, by h2o, ls-qpack,
  nghttp3, qthingey and quinn: all decode to their lists, and ours are no longer. Of the files
  made with a table, just the sections that use it are refused. `scripts/differential-nghttp3`.
- **7b, the core's side of it.** `Hyperdrive.QUIC.Application`, said there to be internal
  as `Protocol` is; `Finished` in the QUIC core. *Tests:* `Finished` once, for each order
  of acknowledgements, never after a reset or a stop, also for a stream freed in the
  same step. *Mutants:* those of `Finished`.
  *As built (2027-01-02):* the core's output is `StreamFinished`, told after the step's
  `StreamAcknowledged`s, before the `StreamWritable`s, and before the stream is freed. A
  STOP_SENDING that comes after it is ignored and not told, as is our own reset, so a
  sending part ends for the application in exactly one of `Finished`, `WasStopped` and
  a `Reset` of its own. `Hyperdrive.QUIC.Application` has `Event` and `Action`, and the
  server's `Protocol` exports them as before.
- **7c-i, streams without requests.** Stream types, the control stream, SETTINGS, the
  QPACK streams, the parser's errors. *Tests:* each rule of "Frames and streams", at every
  cut; the real QUIC core below, so that a misuse fails the test. *Mutants:* each row,
  `Send` and `Prioritise` the other way round.
  *As built (2027-01-02):* `Hyperdrive.HTTP3.Connection`, which rejects every request until
  7c-ii. The tests' `Below` is the QUIC core with a client of frames, no TLS and no
  timers, which 7d has to add. A frame of no meaning before the client's SETTINGS is H3_MISSING_SETTINGS,
  as any other type is. What comes of a PRIORITY_UPDATE and of the client's GOAWAY, the
  charges, and the reserved codes for H3_NO_ERROR are left to 7c-ii and 7d.
- **7c-ii, requests and responses.** Heads, content, trailers, responses, `Expect`, credit,
  `Release`. *Tests:* a model of RFC 9114 Section 4.1's sequences, over random frames,
  cuts, and lists of handlers' inputs in one call, with the connection's 2 MiB full
  now and then, so that heads, ends and GOAWAYs are kept; 5 MiB in one write
  beside a stream of small ones; credit: after any request, however it ended, the
  client's windows are whole again; 40 heads of 32 KiB at once; nothing left in the
  map. nghttp3's client as the other side, in memory. *Mutants:* `Release` at `EndBody`,
  each piece of the order, each place that gives credit,
  `Stop` put off to `Release`, no `Release` after the client's STOP_SENDING.
  *As built (2027-01-02):* in `Hyperdrive.HTTP3.Connection`, whose inputs and outputs for
  handlers are copies of HTTP/2's until 7e-i. `ProtocolMisuse` is new: what the driver did
  wrong, before the connection closes with H3_INTERNAL_ERROR. What a stream says to QUIC is put together
  at the end of a `step`, `Send`, `Reset`, `Stop`, `Release` in this order, a `Send` of
  64 KiB at most and one unanswered at a time. `RequestEnd` is said at the fin, not at the
  trailers. The credit for a field section is held until it is whole, so what
  heads may hold is bounded by the connection's credit. Of what comes, a slice is copied
  if it is less than a quarter of its buffer, and so is what a handler writes
  (`Hyperdrive.HTTP3.Slice`). Trailers larger than the client wants break the response
  off, and a larger head becomes a 500. nghttp3's client, in
  `scripts/differential-nghttp3`, understands us and is understood. Fable's review
  (`step7c-ii-review.md`) found no error. From it: a CONNECT is a tunnel only after
  a 2xx, and a default authority is not used (RFC 9114 Section 4.3.1). It objects to F23 above, by which
  a client that sends more than 32 large heads side by side waits for 7d's 30 s with no way
  on: that is kept as decided, and the other ways are to give the credit as the octets come, at 3.2 MiB a
  connection, or to hold it only up to half the window. For 7e: a log line for a
  response head that became a 500, and the box's joining of DATA frames of one octet, without which
  they hold about a hundred times the window. A handler that keeps one field of a head
  keeps up to 32 KiB. A tunnel cannot yet say H3_CONNECT_ERROR (Section 4.4). Left to 7d, besides
  what is there: the reserved code for a close with H3_NO_ERROR.
- **7d, cancelling, closing, priorities, time, the budget.** *Tests:* each row
  of "Cancelling", before and after each state; GOAWAY with requests that cross it; no
  close before the last response, nor on an idle connection before the second GOAWAY, is
  acknowledged, with its packet lost; the starved stream above, the 100 images, 30 images beside 40 waiting handlers at 56 kbit/s, and a handler that is silent for an hour, not
  reset; a response kept in `step` that draws for itself; a drip on each of 100 streams, and a fin that is never acknowledged, which are;
  each charge; a PRIORITY_UPDATE at the edge of our count and of QUIC's. *Mutants:* each
  row, each time, each charge, the wait for the control stream.
  *As built (2027-01-02):* the minimum rate is `Hyperdrive.HTTP3.Clocks`, a copy of
  HTTP/2's with the streams that draw as one; a model that counts each millisecond agrees with it.
  The tests' `Below` has time now, QUIC's deadlines and ours, and a slow link whose queue
  drops packets. `step` takes `Shutdown` and `TimedOut`, and `nextDeadline` says when that
  is due; one that comes early does nothing. Where the plan left it open:
  - When the PING's answer comes, the last GOAWAY is due at once, and is written at the
    `TimedOut` that the owner then gives, after all that the datagram had: requests in it
    are served. A stream at or past it is rejected, which costs one when the
    client has acknowledged that GOAWAY, and nothing before.
  - The octets of a request's head count as moved, so a response that the client never
    takes has 5 s and a little more.
  - Closing at a shutdown's end can overtake a reset that QUIC's pacer holds back. The
    client has then no end of that response, and an end of the connection.
  - Of the 40 handlers that wait beside 30 images at 56 kbit/s, which carry 29, up to 12 are reset in the first
    20 s. The images all arrive.
  - HTTP/2's limit of requests on one connection (`configMaxRequests`) has no counterpart.
  - Fable's review (`step7d-review.md`) found one error: a handler that began its response
    and then waited for content that a client had announced with `Expect` was never
    timed. For 7e: nobody tells handlers yet when QUIC itself ends the connection.
  - For 7e-ii's driver: every `runEvent` and `runTick` returns `nextDeadline`; `runTick` gives `TimedOut` when
    that is at or before the time it was called with, and uses that time, no later reading.
  - `configMaxRequestStreams` has to be what QUIC was told, as a PRIORITY_UPDATE past it is
    H3_ID_ERROR; 7e-ii sets both from one value.
- **7e-i, one handler side for both.** `Hyperdrive.Server.Handler`, used by HTTP/2, right
  before its second user. *Tests:* HTTP/2's own and `h2spec` unchanged, and its
  allocations for each request counted before and after; the mutants follow their code.
  *As built (2027-01-02):*
  - The record is `Side s i`, for streams named `s` and inputs `i`. Its functions are the core's own
    constructors, and one more, `post`, gives the owner a list of them and wakes it; so a response
    with its content at hand is still one change of the inbox and one wake. Nothing else in the
    module knows a protocol, and it imports neither core.
  - The owner tells a handler things with `tell` and one of `content`, `requestEnd`, `aborted` and
    `writable`. Of a core's `AbortReason` a handler needs one bit, whether the content was not as
    declared (`Cut`), so the cores keep their own types, whose error codes differ.
  - Bytes allocated for each request over loopback, a client of little allocation included, before and
    after: a GET 37,500 and 37,050; a POST of four small pieces 55,500 and 55,600; a stream of ten writes
    166,900 and 167,200. The server's tests pass, and `h2spec` in plain and over TLS fails only what it
    is expected to.
  - `test/HandlerTests.hs` runs a handler with the test as its owner, no protocol and no socket: each thing
    that can end a read or a write, put before the handler's look at its box, between that and its wait, and
    during the wait. It serves HTTP/3 as it is.
  - Fable's review (`step7e-i-review.md`) found no error. From it: the record has `sideDate` and not the
    connection's `Timer`, which a protocol over QUIC is not given; six mutants; a test that a wake which is
    not the answer ends no wait. For 7e-ii: the driver puts a
    stream in its map in the call that forks its handler, and takes it out at `HandlerDone` alone, never
    at `RequestAborted`.
  - `bench/local.project`, with which `h2spec` and others build their server, did not know of the QUIC
    packages that hyperdrive-server uses, so they did not build; it does now.
- **7e-ii, the driver and the server.** `Hyperdrive.Server.HTTP3`, `withServer`, `Alt-Svc`.
  *Tests:* over loopback with our client: the same applications as HTTP/2's tests, with
  the same results; a handler blocked in a read and in a write, woken by each thing
  that can end its wait, the connection's end among them, at every point between its
  look and its wait; 1 MiB in frames of one octet, and what the heap grows by;
  residency after 10,000 connections of a few requests; the port, the start that
  fails; the failure of QUIC, with TCP busy, and a shutdown within a second of it; a
  shutdown with either side idle and the other busy, which takes one grace and cuts
  none; `Alt-Svc` in each state. *Mutants:* each wake, each place that frees.
  *As built (2027-01-02):*
  - `Server/HTTP3.hs` is the driver: the core's state, an inbox for what handlers say, and a map of the
    handlers' boxes. `Server/Beside.hs` is QUIC's thread beside the TLS listener, and the `Alt-Svc`
    field. `QuicSettings` moved to `Server/QUIC/Settings.hs`, as `Settings` has it within it now.
  - `withQuicOver` loads the certificate itself and calls `withQuicBeside`, which is given `Credentials`:
    the chain, the key and the handshake permits, which the TLS listener uses too. `openQuic` opens the
    socket; `startServer` takes the function that does, so that the tests can give one that fails.
  - **A server with `settingsTLS` now has a UDP port too**, unless `settingsHTTP3` is Nothing.
  - The certificate is read before TCP's port is bound, and no longer after.
  - `Alt-Svc` is put on by wrapping the application for the TCP side, so what the cores answer by themselves
    (and a handler's 500 or 503) goes without.
  - `configMaxRequestStreams` is what QUIC is told, whatever `http3Quic` says of bidirectional streams.
  - A handler that cannot be started is reported, and its request answered with 500 by the core, which is
    told that the handler is done.
  - Nothing is kept of 300,000 requests to one connection (driven by hand, once; the suite has 5,000 over
    loopback), nor of 10,000 connections of three requests (once; the suite has 1,500).
    Content of 1 MiB in frames of one octet, to a handler that does not read, holds about 1 MB.
  - Bytes allocated for each GET: 28,500 in the driver, the core and the handler. Over loopback, one request at a
    time and with our own QUIC client in the same process, 581,500; with a protocol that only sends 60 octets back,
    530,300. So QUIC and the client are most of it: for step 8. HTTP/2's numbers are as in 7e-i.
  - Two properties of the test client, not of the server, looked like faults: the TLS listener lingers until
    the client closes its side (`timeoutLinger`), and a client that ends before its close is sent
    leaves the server to its idle timeout.
  - `settingsOnException` runs in the connection's thread for what the driver reports; by the code, if it throws
    there the connection ends. No test shows it.
  - Fable's review (`step7e-ii-review.md`) found no error in the driver. From it: a stop that is interrupted
    goes on at once to its forced part on TCP's side too (an older gap: connections were left running);
    `Alt-Svc` goes off as soon as QUIC has failed (`quicFailed`), and not when its thread is interrupted for it, which is
    up to two seconds later; `startServer` masks itself; the retry with another port is tested on the
    server itself. Left as it was: a TCP connection accepted in the moment of an interrupted stop may not be in
    the list of those to kill, and ends by itself at its next idle moment.
  - Left for 7f: a log line for a response head that became a 500, and H3_CONNECT_ERROR from a tunnel
    (the first is built there, the second waits for tunnels).
- **7f, other people's clients, and attacks.** In `scripts/interop-clients`: ngtcp2's
  HTTP/3 client, curl (8.23 with HTTP/3 is in nixpkgs), aioquic, and h3spec's cases for
  HTTP/3 servers. In the interop runner: `http3`, for each client that has it. Browsers
  by hand, with the user: Firefox and Chrome, by `Alt-Svc`. curl sends a large POST to a
  handler that answers 413 at once, and must show the 413. `HostileTests` gets HTTP/3
  clients that misbehave. Attacks by name, from `docs/advisories.md` D9 to D13: a request
  that never ends, a slow reader, resets faster than handlers end, a QPACK bomb, a
  length of 2^62, an authority with userinfo, CR and LF in a value, a fin short of
  `content-length`, streams finished and cancelled at once, unidirectional streams
  without end. duvet for RFCs 9114, 9204 and 9218's HTTP/3 parts is closed here; each
  part before cites what it builds. `InterfaceTests`
  gets HTTP/3's rows, and `quic-interface.hs` the types above.
  *As built (2027-01-02):*
  - `scripts/interop-clients` has six cases for HTTP/3: ngtcp2's client and aioquic over links that delay and
    lose, curl by itself and from HTTP/2 by `Alt-Svc`, curl's large POST that is answered 413 at once, and h3spec.
    All pass. Of h3spec's 42 HTTP/3 examples three expect something else than we do, and are listed in the script with why:
    a request without an authority is answered 400, a GOAWAY of 2^30 octets is H3_FRAME_ERROR, and
    an encoder stream that is cut short is QPACK_ENCODER_STREAM_ERROR.
  - In the interop runner `http3` passes with ngtcp2, picoquic, aioquic, kwik, rama and quic-go.
  - The attacks by name are in `test/H3AttackTests.hs`, not in `HostileTests`, which attacks QUIC itself; with them
    clients that do anything, 40 rounds in the suite and 1,000 by hand, once.
  - h3spec found one fault, in step 6's dispatcher: a server that stopped did so before it had heard that its last
    connections were over, so `countConnections` was not 0 at the end.
  - A response larger than the client takes (`SETTINGS_MAX_FIELD_SECTION_SIZE`) is reported to `settingsOnException` as
    `ResponseTooLargeForClient`, once for a connection, or a client that takes next to nothing could fill the log.
    The core says it for each (`TooLargeForClient`), for a head and for trailers.
  - Tunnels are not built for any version (`TunnelNotSupported`), so nothing can say H3_CONNECT_ERROR yet. It is
    to come with them.
  - HTTP/3's rows of "the interface, checked" are in hyperdrive-http3's own `InterfaceTests`, as
    hyperdrive-quic-shell does not know that package: the core says each of its outputs, each reason for an abort and each
    action, and QUIC tells it each event.
  - duvet: every MUST and SHOULD for HTTP/3 of RFCs 9114, 9204 and 9218 is cited or has a written exception. Some have
    a citation in the source and none in a test. The exceptions of RFC 9218 had named a local file as their
    target and did not count; they do now.
  - The citations of RFC 9204 Sections 2.2.3, 3.1 and 3.2.2 are at the line that refuses every encoder instruction. That
    does what they ask while the table's capacity is 0: step 9 has to cite them anew.
  - Fable's review (`step7f-review.md`) found no error. From it: the slow reader's test had two defences in force at
    once and is two tests now; HAProxy's CVE-2026-155439 is of row D13 and not D9; 2,000 streams of unknown types
    on a whole server; `Server/HTTP3.hs` does not compile if it leaves out one of the core's outputs.
  - Left: the browsers, by hand with the user.

Fable reviews each part; then the advisories are read once more for HTTP/3's sake, as
after steps 4 to 6. 7a and 7b do not depend on each other, and 7e-i on none of the others.

As before, no timing without a go-ahead: allocation for each request and residency
for each connection are counted in 7e.

### Not in step 7

Benchmarks (step 8). A dynamic table for QPACK (step 9). 0-RTT and tickets. Push.
Extended CONNECT, WebSocket over HTTP/3 (RFC 9220) and datagrams (RFC 9297). HTTP/3's
events in qlog: the QUIC ones show the streams, and the runner asks for no more.
The `HTTPS` DNS record is for whoever deploys; the notes say how. Gathering a handler's
`Consumed` reports: counted in 7e, and changed only if that shows a need.

### Questions for the user

**Answered (2027-01-02):** 2, 3 and 4 as recommended, by the user. On 1 the user asked
whether it matters while nobody uses this code. It does not much, so HTTP/3 is **on**
wherever `settingsTLS` is set, and `Nothing` turns it off; without TLS the setting does
nothing. This default was chosen for the user, not by them, and is looked at again before a
release.

1. **`settingsHTTP3`, and is it on by default?** **Recommended:** the field above, and
   `Nothing`, off, until the benchmarks of step 8. HTTP/3 opens a UDP port that a
   firewall may not expect, and it is new. nginx and haproxy want it asked for; Caddy has
   it on. The other choice is on wherever `settingsTLS` is set, as HTTP/2 is. Either way
   a UDP port that cannot be bound fails the start, and `QuicSettings` and the HTTP/3
   core's `Config` become part of the public `Settings`, as HTTP/2's `Config` is.
2. **`Alt-Svc` by itself?** **Recommended:** yes, when HTTP/3 is on, with `ma` of a day,
   nginx's example and the RFC's default. Caddy and hypercorn add it too, with 30
   days and an hour. Without it no browser finds HTTP/3, unless DNS says so. Behind a
   port mapping `altSvcPort` has to be set, or HTTP/3 is silently never used. With a
   long `ma`, clients go on trying for as long after HTTP/3 is turned off. The other
   choice leaves it to the application, as quic-go does.
3. **If QUIC fails while the server runs,** **recommended:** report it, stop sending
   `Alt-Svc`, and go on over TCP. The other choice ends `withServer`, so that whatever
   watches the process starts it again with HTTP/3.
4. **The connection's reserve for the minimum rate** ("Time"). The rule as it is, which
   Q13a had taken over for HTTP/3, resets streams that only wait behind more urgent
   ones. **Recommended:** the reserve in both, HTTP/2 first, as a fix of its own. It is
   more to understand than the old rule, does not help every slow link, and can halve what
   a client pays to hold a handler; in HTTP/3, 240 octets a second then hold up to 2 MiB of
   responses whose handlers have returned. The other choices: HTTP/3 alone; or the old rule in
   both, which is simple, and wrong for pages on slow links; or a higher grace than 5 s,
   which moves the fault and makes silent clients cheaper.

Two things changed without being asked, since they follow from what was decided, but are
easily turned round: HTTP/3 has no timer for a connection without requests (change 10), and
a client with fewer than three unidirectional streams is served (change 7).

### Not taken from the review

- **F23, credit for a head as it is buffered:** three times the memory for a client
  that no one has seen. A test shows what happens.
- **F18, 431 for trailers that are too long:** the handler is at work by then, and the
  response is its own.
- **F12's (e), one meaning for no host:** TCP's is a change of behaviour, and harmless as
  it is.
