# Independent review: space leaks and unbounded memory (2026-12-07)

Branch `rfc9110-core` at 96ed371. The working tree had uncommitted changes
to `hyperdrive-quic/src/Hyperdrive/QUIC/Space.hs` (CRYPTO reassembly,
being rewritten in another session), its tests, `docs/quic-design.md` and
two `mutants` files. The CRYPTO functions `cryptoReceived`, `uncovered`
and `joined` were treated as in flux: they are only mentioned where a
point applies to any version of them.

## What was read and run

**Read** (the `src/` of each package, plus the C shim):
- `hyperdrive-quic`: `Connection.hs`, `Connection/Types.hs`, `Space.hs`,
  `Keys.hs`, `Time.hs`, and the transport parameter defaults.
- `hyperdrive-quic-shell`: `Shell.hs`.
- `hyperdrive-http2`: the state types, `step`, `advance`, `joined`,
  `joinedFor`, field blocks, PRIORITY_UPDATE, timers, resets and stream
  removal in `HTTP2/Connection.hs`; the HPACK `Decode.hs`, `Encode.hs`
  and `Table.hs`.
- `hyperdrive-server`: `Server.hs`, `Server/Connection.hs`,
  `Server/HTTP2.hs`, `Server/TLS.hs`, `Server/Timer.hs` and
  `Server/Transport.hs`.
- `hyperdrive-tls`: `TLS.hs`, `TLS/QUIC.hs`, and the buffer and
  free paths of `cbits/hd_tls.c`.
- `hyperdrive-http1/HTTP1/Connection.hs` (state and buffering) and
  `hyperdrive-schedule/Schedule.hs`.
- A grep over every package for lazy maps, `modifyIORef`, `foldl`,
  `++ [x]`, `forkIO` and ForeignPtr use.
- `docs/quic-design.md` (idle timeout and Q9 limits) and the earlier
  `coverage-2026-12-07.md`.

**Ran.** Each program below was compiled with `ghc -O1` against the
package sources, in `nix develop` (GHC 9.14.1). They are in the scratchpad
directory `/tmp/claude-1000/-home-stepcut-projects-haskell-hyperdrive/556ef985-9585-4d06-913b-6cbb6cdf86b2/scratchpad/space-leaks/`.
Each reads `gcdetails_live_bytes` after a `performGC`, and keeps the final
state alive past the measurement.
- `KeysLeak.hs`: `Keys.opened Current` on packet numbers 1..N.
- `ConnLeak.hs`: a confirmed server `Conn`, as `ConnectionTests.serverDone`
  builds it (address validated), fed N 1-RTT packets through `step`.
  Two runs: one with PADDING only, one with PING.
- `HpackPin.hs`: `decodeBlock` on 200 blocks. Each block is a
  literal-with-indexing field sliced from a fresh buffer of a given size,
  as a receive chunk would be.
- `Concat.hs`: checks that `B.concat` of one piece returns that piece
  without copying it (bytestring 0.12.2). It does.

**Not run:** no mutation testing, flake check, benchmarks or interop. The
only change to the repository is this file.

## Summary

| Severity | First pass | Second pass | Findings |
|---|---|---|---|
| A. Peer-triggerable, unbounded | 2 | 0 | L-1 (new), L-2 (refines coverage Q-2) |
| B. Peer-triggerable, bounded but amplified | 2 | 1 | L-3 (new), L-4 (refines coverage Q-1, in flux), L-13 |
| C. Time-driven, or resources held until GC | 3 | 0 | L-5, L-6, L-7 |
| D. A constant cost: laziness (first pass); allocation and CPU (second pass) | 5 | 2 | L-8 to L-12, L-14, L-15 |

The second pass is the last section of this file.

---

## A. Peer-triggerable, unbounded growth

### L-1. 1-RTT key bookkeeping builds a thunk chain, one link per packet received. CONFIRMED (new).

- **Where:** `hyperdrive-quic/src/Hyperdrive/QUIC/Keys.hs:225-226`, in
  `opened`, the `Current` case:
  ```haskell
  Right (ks { kOneRtt = o { rLowest = Just (maybe pn (min pn) (rLowest o))
                          , rHighest = Just (maybe pn (max pn) (rHighest o)) } }, [])
  ```
  The same shape is at :222 (`rPrevHighest`). At :234 a key update moves
  the `rHighest` chain into `rPrevHighest`.
- **How it accumulates:**
  - The fields are `!(Maybe Word64)`, so only the `Just` cell is forced.
    Its contents are a thunk that refers to the previous `Maybe`.
  - Nothing on the common path forces them:
    - `chooseRead` (:186) returns at `phase == rPhase o` before it reads
      `rLowest`.
    - `opened Current` reads only `rPrevHighest`.
    - `rHighest` is read only for a packet of the next key phase (:228).
    - `Keys`' `Eq` and `Show` are not used in production.
  - So every 1-RTT packet that opens in the current phase adds two links.
  - This happens on every connection for its whole life, without any
    attack. A peer can also drive it as fast as it can send minimal 1-RTT
    packets.
- **Evidence:**
  - `KeysLeak`: live bytes were 114,864 after 1,000 packets, 11,202,864
    after 100,000, and 112,002,864 after 1,000,000. That is 112 bytes per
    packet, linear.
  - `ConnLeak pad` (PADDING only, so no ACK is owed): the whole
    connection grows by the same 112 bytes per packet. That is 112 MB after
    1M packets, from about 30 MB of minimal packets from the peer.
- **Second cost:**
  - The first packet in the next key phase forces the whole chain at
    once: N nested `maybe`/`max` calls, with stack depth O(N).
  - GHC's default stack limit (80% of RAM) means it does not crash, but it
    is a long pause on the connection's thread. Run with a `-K` limit, it
    would be a stack overflow.
- **Fix:**
  - Write `Just $! maybe pn (min pn) (rLowest o)` (and likewise at :222
    and :226).
  - Or keep the three as plain `Word64` with an "unset" flag, or as a
    strict-maybe type.
- **Suggested test:** fold `opened Current` over 10^5 packet numbers, and
  check that the result is in normal form. `ghc-heap`'s `unpackClosure#`
  or a `deepseq` of the result in constant stack (`+RTS -K1k`) both show
  it. Or assert on live bytes in a small heap test, as `KeysLeak` does.

### L-2. ACK-only sent packets: confirmed and measured. CONFIRMED (refines coverage Q-2).

- **Where:** `Space.hs:209-212` (`packetSent`), called from
  `Connection.hs:1058-1060` for every packet built, ACK-only ones
  included.
- **How it accumulates:**
  - The peer sends ack-eliciting packets (PING, or any frame step 2
    ignores, such as STREAM) and never sends an ACK frame.
  - We send an ACK after every second packet (`Space.hs:172`), and each
    one stays in `spSent` for good.
- **Evidence:**
  - `ConnLeak ping`: live bytes were 1.76 MB after 10k packets, 17.2 MB
    after 100k and 172 MB after 1M.
  - Subtracting L-1's 112 bytes per packet leaves 60 bytes per inbound
    PING. That is about 120 bytes per `spSent` entry: the map node, the
    `SentPacket` and its boxed fields.
  - `connSent` reached 19.4 MB, so about 500k ACK-only packets were built
    and recorded.
- **Refinement for the fix:**
  - Q9's "newest 1000 ACK-only" needs either a count of the ACK-only
    entries, or a separate structure for them.
  - Ack-eliciting entries are not bounded either until loss detection
    (step 4) declares them lost. A peer that acknowledges nothing holds
    every HANDSHAKE_DONE and Probe PING we send. That is bounded by our own
    sending, but it should be bounded explicitly when step 4 lands.
  - Our own `Probe` (an application PING) also adds an entry per call.

---

## B. Peer-triggerable, bounded but amplified

### L-3. HPACK's dynamic table holds the receive chunks, not copies of its entries. CONFIRMED (new).

- **Where:** `hyperdrive-http2/src/Hyperdrive/HPACK/Table.hs:172`:
  ```haskell
  in t' { dtEntries = Entry (B.copy n) (B.copy v) <| dtEntries t' , ...
  ```
- **The mechanism:**
  - `Data.Sequence` is lazy in its elements, so `Entry (B.copy n) (B.copy v)`
    is stored unevaluated.
  - The thunk holds `n` and `v`. For non-Huffman literals these are
    `unsafeTake` slices of the field block (`Decode.hs:199`).
  - The field block of a single HEADERS frame is itself a slice of the
    receive chunk: `HTTP2/Connection.hs:1145` concatenates one fragment,
    and `B.concat [x]` returns `x` uncopied (checked).
  - The thunk is forced only if the entry is looked up (`lookupIndex`) or
    evicted (`evictTo`). An entry the client never references keeps its
    whole chunk alive. The `B.copy` was meant to prevent exactly that.
- **How large:**
  - About `table size / 33` entries (124 with the default 4096), each
    pinning a different chunk.
  - Chunks are up to 16 KiB from `transportTryRecv`, and up to 64 KiB from
    the large receive after a full one (`Server/HTTP2.hs:212`).
  - Over TLS, a large record buffer is kept whole (`TLS.hs:255`).
- **Evidence:**
  - `HpackPin`, 200 blocks, table at 4096 octets: live bytes were 70 KB
    with 100-octet chunks, 1.79 MB with 16 KiB chunks, and 7.09 MB with
    64 KiB chunks.
  - So a 4 KiB HPACK budget held about 7 MB per connection. A client gets
    this by sending one field with incremental indexing per HEADERS frame,
    each frame in a receive filled out by DATA or other frames.
  - It is bounded per connection, but it multiplies the connection cap
    by about 1700.
- **Fix:**
  - Force the entry before inserting it: `let !e = Entry (B.copy n) (B.copy v) in e <| ...`.
  - Or use `Seq.<|` through `($!)`.
  - The encoder's table (`Encode.hs`, same `insertEntry`) has the same
    laziness. There it holds application strings, which is harmless but
    is fixed by the same change.
- **Suggested test:** insert from a slice of a large buffer, `performGC`,
  and compare live bytes. Or check with `ghc-heap` that the `Seq` element
  is a constructor, not a thunk.

### L-4. Held CRYPTO pieces are slices of a packet's plaintext. CONFIRMED by reading; the code is in flux (refines coverage Q-1).

- **Where:** whatever version of `cryptoReceived`/`uncovered`/`joined`
  lands.
  - The shell copies each packet's plaintext once (`Shell.hs:410`).
  - `uncovered` cuts held parts out of it with `B.take`/`B.drop`
    (`Space.hs:311`).
  - `joined` copies only when a piece has a neighbour. Its
    `B.concat [empty, b, empty]` returns `b` itself.
- **Effect:**
  - The new octet cap (16 KiB) bounds what is counted, not what is held.
  - 4096 one-octet pieces, each from its own approximately 1.2 KB
    Initial, pin about 5 MB per level, against 16 KiB counted. This is
    before address validation, from unauthenticated Initials.
- **Fix:** `B.copy` each piece as it is stored in `spCryptoPieces`, unless
  it is joined (which copies already). Keep the 4096-piece cap.

---

## C. Time-driven growth, and resources held until GC

### L-5. TLS sessions on TCP are never freed explicitly. CONFIRMED by reading (the size is SUSPECTED).

- **Where:**
  - `Server/TLS.hs:115` makes the session.
  - `Server/Connection.hs:116-142` (`serveConnectionTLS`) closes only the
    socket.
  - `tlsTransport`'s `transportClose` (`Server/TLS.hs:249`) does not free
    the session.
  - No call to `TLS.freeSession` exists outside the QUIC shell.
- **Mechanism:**
  - The C `hd_tls` is freed only by its ForeignPtr finalizer
    (`TLS.hs:179`), which runs after a major GC finds the session dead.
  - The C side is invisible to GHC's heap accounting:
    - the `SSL`;
    - its memory BIOs, whose capacity stays at the largest seen: input up
      to `maxBuffered` (128 KiB), output up to `maxEncrypted` (64 KiB) of
      ciphertext;
    - the per-level `hd_buf`s.
  - A server with a small Haskell heap and high connection churn does few
    major GCs, so dead sessions pile up in C between them.
- **How large:** up to (connections closed between major GCs) × (one
  session's C footprint, tens to hundreds of KB). It is bounded by GC
  cadence, not by design.
- **Fix:**
  - Call `TLS.freeSession sess` in `serveConnectionTLS`'s `finally`, after
    `transportClose`. Also call it in `handshakeTLS` when the handshake
    fails or times out.
  - Every user of the session has finished by then: the HTTP/1.1 driver
    runs in that thread, and the HTTP/2 driver kills its handlers in its
    own `finally`, and handlers never touch the transport.

### L-6. The QUIC shell does not free TLS when the connection ends. CONFIRMED by reading.

- **Where:** `Shell.hs:267`. `Closed _ -> pure (out o st)` only passes the
  output on.
- **What is affected:**
  - TLS is freed early only at a server's `HandshakeConfirmed` (:243-249).
  - A server connection that ends before confirmation (a handshake that
    fails, idles out or is closed) keeps its `Session` until someone calls
    `closeShell`, or until a GC finalizer runs.
  - So does every client connection.
  - Keys are fine: the core discards every key at `end`.
- **The core too:** `Connection.hs:413-420` (`end`) clears keys and
  `cBuffered` but not the three `Space`s. Whoever holds an `Ended` `Conn`
  until it handles `ConnClosed` also holds its `spSent` (see L-2) and
  CRYPTO buffers.
- **Fix:**
  - Have the shell free TLS (`freeAll`) when it performs `Closed`.
  - Have `end` reset the spaces (`S.newSpace`), as `discardLevel` does.
  - Step 5's endpoint should still drop the `Shell` at `ConnClosed`.

### L-7. With `defaultConnSettings`, a QUIC connection can live forever. SUSPECTED (a design gap until part 5).

- **Where:**
  - `TransportParameters.hs:56` sets `tpMaxIdleTimeout = 0`.
  - `defaultConnSettings` (`Connection/Types.hs:86-94`) keeps it.
  - `idleTimeout` (`Connection.hs:384-388`) is `Nothing` when neither side
    advertises one.
  - The handshake timeout is not built yet (part 5).
- **Effect:**
  - A peer that advertises 0, or one that sends a single Initial and goes
    silent, holds its connection indefinitely if the endpoint uses the
    defaults: the core, the TLS session, its keys, and L-1's chain.
  - Only the interop driver sets Q13's 30 s
    (`hyperdrive-quic-shell/interop/Driver.hs:156`).
  - `docs/quic-design.md:3487` says `defaultConnSettings` was deliberately
    left unchanged. That is fine for tests, but risky as the default of a
    library.
- **Fix:** make Q13's 30 s the default in `defaultConnSettings` (tests
  that want none can set 0). Treat the handshake timeout as a blocker
  before any deployment.

---

## D. Laziness at a constant cost

None of these grows with time or with the peer's behaviour. Each holds a
little more than it needs, or holds it a step longer.

- **L-8. `Keys` pairs:**
  - `kInitial`/`kHandshake :: !(Maybe KeyId, Maybe KeyId)` have lazy
    components.
  - `installRead`/`installWrite` (`Keys.hs:93-100`) store
    `snd (kInitial ks)`, a thunk holding the previous `Keys`.
  - There are a few links at most, since keys are installed a handful of
    times.
  - Fix: strict pair fields, or two `!(Maybe KeyId)` fields.
- **L-9. `Space` thunks:**
  - `spFloor = Just (maximum …)` (`Space.hs:126`) holds the dropped
    ranges until the next packet.
  - `spLargestAcked = max …` (:229) with a `Nothing` before it stores
    `Just (fst <$> lookupMax acked)` unevaluated. It holds the map of
    packets just acknowledged until the next ACK.
  - `spFirstUnackedAt = Just (maybe now id …)` (:112) is forced by every
    step's `deadline`.
  - Fix: `Just $!` in each.
- **L-10. HTTP/2 `cControlEnds`:**
  - `HTTP2/Connection.hs:1754` stores `scanl (+) …` elements unevaluated.
  - They refer to `map B.length frames`, so control frames already handed
    to the driver stay alive until `dropWritten` (:1774) forces them.
  - This is bounded by `configMaxControlFrames`.
  - Fix: `Seq.fromList $!! …`, or force each element.
  - Also `cSettingsSent`'s `map (const (now + …))` (:709): trivial.
- **L-11. Header values handed to the application are slices of the
  receive chunk:**
  - In HTTP/1.1 they are slices of `cBuffer`. In HTTP/2 they are
    non-Huffman literals, sliced as in L-3.
  - An application that keeps a header value (a session table keyed by a
    cookie, say) pins up to 16 to 64 KiB per value.
  - This is not the server's growth. Either document it in the
    `Request` API ("copy what you keep"), or copy field values when the
    request is built.
- **L-12. Small appends that are fine at today's sizes:**
  - `envPending`'s `(++ [o])` (`Server/Connection.hs:223`).
  - `stReplays ++ ps` (`Shell.hs:261`, at most 10).
  - `StructuredField.hs:225` (`m ++ [(k, v)]`, quadratic in the number of
    dictionary members, bounded by the field's size).

---

## Checked and fine

- **The QUIC connection core's step (`S` monad):**
  - The state is threaded lazily, but `Conn`'s fields are all strict.
  - The shell stores it in the strict `stConn`, and the HTTP/2 driver
    writes its `Conn` with `$!`.
  - At most one step's thunk is ever pending.
- **QUIC's received-range bookkeeping:** at most 64 ranges, with the floor
  (`Space.hs:120-126`). The spine is forced by `length` every packet.
- **QUIC's early 1-RTT buffer (`cBuffered`):**
  - Capped at `csBufferedMax` (10).
  - Its entries are exact copies (`Shell.hs:390`).
  - Cleared on closing, draining and end.
- **QUIC's outgoing CRYPTO:** `spCryptoOut` is strict, and drained as
  frames are built.
- **QUIC's state counters:** `cDiscarded` (at most 3 levels), and
  `cReceived`, `cSent`, `cAnswerCount`, `kFailed` and `wSealed` (all
  strict).
- **The QUIC shell's state:**
  - The receive and send buffers are reused, growing only to the largest
    datagram.
  - `stOut` and `stOutputs` are reset on every entry.
  - Packet keys are freed explicitly (`finalizeForeignPtr`) on
    `KeysDiscard`, and all of them on an exception (`freeAll`).
- **The TLS shim's per-level output buffers (`hd_buf`):** emptied by
  `quicTake` on every provide, so bounded by one flight.
- **HTTP/2 stream table (`cStreams`):**
  - Removed on stream end, or when the handler returns for `ClosedHeld`.
  - Held streams are capped by `configMaxHeldStreams` (:1207), which
    covers rapid reset.
- **HTTP/2's other per-connection collections:**
  - Timers (`cTimers`) are removed in `forget`.
  - PRIORITY_UPDATEs for idle streams (`gUpdates`) are capped by
    MAX_CONCURRENT_STREAMS (:969) and pruned on open (:1194).
  - Resets (`cResetByUs`) are capped at `configResetsKept` (:1766-1770).
  - Control frames are capped.
  - Response buffering is capped per stream and per connection (`full`,
    :1606).
- **HTTP/2 input buffering (`cMore`, `cBuffer`):** consumed down to one
  incomplete frame on every `Received`. CONTINUATION fragments are
  bounded by 4 × MAX_HEADER_LIST_SIZE and the total block timer.
- **The HTTP/2 driver:**
  - The output queue holds only what the core emitted, and the write
    timeout covers it.
  - Request content (`boxContent`) is bounded by the stream window.
  - The stream map drops entries on `HandlerDone`.
  - Handlers are killed after the grace period, and every
    `atomicModifyIORef` is strict.
- **The HTTP/1.1 core and driver:**
  - `cBuffer` holds at most a head (with limits) or a frame of the body.
  - The output is flushed past 16 KiB.
  - Every IORef is written evaluated (`$!` and `modifyIORef'`).
  - The linger drain is capped at 1 MiB.
- **Timers:**
  - The registry entry is removed by `bracket`.
  - The ticker thread is killed by `withTimers`' `bracket`.
  - Updates use `atomicModifyIORef'`.
- **Accepting connections:**
  - The `threads` map entry is removed in `finally`, and so is the `live`
    count.
  - The socket is closed in `serveConnection`'s `finally`.
- **TCP and TLS receive copies:**
  - TCP receive (`recvInto`) copies exactly what arrived.
  - TLS `receive` copies small records and keeps whole only a record that
    fills most of its buffer.
- **The scheduler (`hyperdrive-schedule`):** strict maps and
  `IntMap.Strict`, and `Level`'s fields are strict.
- **The HPACK decoder's other inputs:** the table is bounded by its size
  setting, and Huffman output is a fresh, exact copy
  (`Huffman.hs:137`). Apart from L-3, that part is fine.

---

## Second pass (2026-12-07): HTTP/1.1 parsing, HTTP/2 frames, semantics

### What was read and run

**Read:**
- `hyperdrive-http1`: all of `HTTP1/Head.hs`, `Chunked.hs`, `Framing.hs`
  and `Target.hs`, and again the parts of `HTTP1/Connection.hs` that
  store what they return: `Conn`, `RequestSide`, `Exchange`, `step`,
  `readHead`, `startRequest`.
- `hyperdrive-http2/HTTP2/Frame.hs`, and the core's handling of each
  frame type: DATA (`d'` and C3), PING, GOAWAY, PRIORITY_UPDATE, SETTINGS,
  and field blocks (`fieldBlock`).
- `hyperdrive-semantics`: every module's types and constructors, with
  attention to what is copied (nothing is) and to what is kept in
  records. `Priority.hs`, `ControlData.hs`, `Message.hs` and
  `StructuredField.hs` were read in more detail.
- `hyperdrive-abnf`: checked which packages import it at runtime (none of
  the server's) and its `Recognize.hs` maps.

**Ran** (sources in the same scratchpad directory, `ghc -O1`):
- `H1Drip.hs`: a 31,977-octet request head, with 90 fields, fed to the
  HTTP/1.1 core's `step` in pieces of 4096, 64 and 1 octets. It reads
  `allocated_bytes` around the feeding.
- `SfDict.hs`: `parsePriorityParams` on a dictionary of 1,000, 3,000 and
  6,000 distinct keys, reading `allocated_bytes`. Per the standing rule,
  no wall-clock timing was taken.

### B. Peer-triggerable, bounded but amplified

#### L-13. HTTP/2 request fields keep their receive chunk for as long as the handler runs, outside C3's bound. CONFIRMED by reading (L-3's experiment shows the same slices).

- **Where:**
  - `HTTP2/Connection.hs:1145`: `block = B.concat (reverse (bFragments b))`
    copies nothing for a single HEADERS frame.
  - `HPACK/Decode.hs:199`: non-Huffman names and values are
    `unsafeTake` slices of that block.
  - From there they reach `RequestHead` and `controlFields`/`controlTarget`
    (`ControlData.hs`), then the handler's `Request`
    (`Server/HTTP2.hs:367-382`). Nothing in `hyperdrive-semantics`
    copies.
  - Request trailers follow the same path into `boxEnd`.
- **Mechanism:**
  - The header block of one HEADERS frame is a slice of the receive
    chunk: 16 KiB, up to 64 KiB after a full receive
    (`Server/HTTP2.hs:212`), or a large TLS record buffer kept whole.
  - Any field that is a plain literal keeps that whole chunk alive for
    as long as the `Request` is reachable, which is the handler's whole
    life.
  - The core deliberately copies DATA slices under a quarter of their
    buffer, "so that a client cannot pin more than four times its window"
    (C3, `HTTP2/Connection.hs:1023-1025`). Field blocks get no such rule.
- **How large:**
  - Per connection: (running handlers) × (chunk size).
  - Handlers are bounded by 100 concurrent streams plus 100 held ones
    (`configMaxConcurrentStreams`, `configMaxHeldStreams`). That is about
    200 × 64 KiB ≈ 12.5 MiB per connection, held while handlers are slow
    (long polls, slow upstreams).
  - A client can get there with tiny requests: one small HEADERS per
    receive, the rest of each receive filled with frames that cost
    little. Its rapid-reset form (HEADERS, then RST_STREAM) leaves the
    handler running and the chunk held.
  - The legitimate worst case, 200 streams × 32 KiB
    (`configMaxHeaderListSize`), is 6.25 MiB, so this is about twice the
    budget. Against the octets of fields actually sent, it can be
    several hundred times as much.
- **Fix:**
  - In `fieldBlock`, apply C3's rule to the block:
    `block = let b = B.concat … in if 4 * B.length b < cSource c then B.copy b else b`.
  - This also bounds what L-3's lazy table entries can hold, to the
    copied block. L-3's own fix (forcing the entry) is still wanted.
- **Suggested test:**
  - Decode a small block sliced from a 64 KiB buffer through the core,
    drop everything but the resulting `NewRequest`, `performGC`, and
    bound the live bytes.
  - Or check, as `DataTests` presumably does for DATA, that the
    `ByteString`s in the field values do not share the input's buffer.

### D. A constant cost: allocation and CPU, not retention

#### L-14. The HTTP/1.1 core reassembles a head by copying the whole buffer on every receive. CONFIRMED.

- **Where:** `HTTP1/Connection.hs:213`:
  `Received bs -> advance c { cBuffer = if B.null (cBuffer c) then bs else cBuffer c <> bs }`.
- **Mechanism:**
  - The search for the end of the head resumes where it stopped
    (`HeadIncomplete n`), so searching is linear.
  - But each receive copies everything buffered so far. A head that
    arrives in k-octet pieces costs O(n²/k) in allocation.
- **Evidence (`H1Drip`):** a 31,977-octet head allocated 0.8 MB in
  4096-octet pieces, 12 MB in 64-octet pieces, and 720 MB in 1-octet
  pieces.
- **What it costs:**
  - Live memory stays at most about 40 KiB, because the limits are
    enforced, so this is GC and CPU churn, not retention.
  - A client drives it by dripping its head within the head timeout.
  - The same happens, smaller, for a chunk-size line (at most 1,088
    octets) and for a trailer section (8 KiB).
  - The HTTP/2 core avoids exactly this with `cMore`/`joinedFor`
    (`HTTP2/Connection.hs:640-670`).
- **Fix:**
  - Keep received pieces in a list, as `cMore` does, and join them once
    `indexCRLFCRLF` finds the end. The search can run per piece, with the
    3 octets carried over the boundary.
  - Or grow the buffer geometrically and copy into its spare room.
- **Suggested test:** an allocation bound (`allocated_bytes`) for a 32 KiB
  head fed one octet at a time.

#### L-15. Inserting into a Structured Field dictionary compares against every key already there. CONFIRMED by reading (CPU only).

- **Where:** `StructuredField.hs:221-225` (`insertOrdered`). Each new key
  is checked with `any ((== k) . fst) m` over the keys already there,
  then appended with `m ++ [(k, v)]`.
- **Reached from:**
  - a request's `priority` field (up to `configMaxHeaderListSize`,
    32 KiB);
  - every PRIORITY_UPDATE value (up to a frame, 16 KiB), through
    `parsePriorityParams` (`HTTP2/Connection.hs:922`, :1301, :1530).
- **Evidence (`SfDict`):**
  - Allocation is linear: 0.35 MB, 1.06 MB and 2.11 MB for 1,000, 3,000
    and 6,000 keys. So it holds nothing.
  - The comparisons are quadratic by reading: about 18 million
    `ByteString` comparisons for the 6,000 keys that fit in 35 KB.
  - Not timed, per the rule on timing runs.
- **Fix:** keep a `Set` (or `HashSet`) of the keys seen alongside the
  ordered list, or build a `Map` from key to position and order it at
  the end.
- **Mitigation already there:** PRIORITY_UPDATE frames are charged
  against the nuisance budget.

### Checked and fine (second pass)

- **The HTTP/1.1 head parser's resumable state:**
  - It is only an `Int`: `HeadIncomplete` and `AwaitingHead`.
  - Its input is bounded: an error is reported once 8 KiB of request line
    or 32 KiB of field section is exceeded (`firstHeadError`), before the
    end is found.
  - Field names that are not already in lower case are copied, or
    replaced by the one shared copy of a well-known name (`lowerName`).
  - Values, the target and the method are slices of `cBuffer`, as L-11
    says. For HTTP/1.1 that is one receive (≤ 16 KiB) or one joined head
    per request in progress, so nothing is amplified.
- **The chunked decoder:**
  - Its state is two `Int`s and a `Word64`.
  - Chunk extensions are checked and dropped, counting only their length.
  - The trailer section is bounded by `maxTrailerSection` while
    incomplete, and is handed over (as slices) only with `RequestEnd`.
- **`Framing.hs` and `Target.hs`:**
  - They return small strict values (`RequestFraming`, `Target`).
  - The connection keeps only the `Exchange`: version, method (a slice),
    and three `Bool`s. It is replaced on each request.
  - `cBuffer = B.drop used …` gives the empty string when the buffer is
    used up, so an idle connection holds no chunk.
- **HTTP/2 frames:**
  - DATA payloads are copied when under a quarter of their buffer (C3).
  - GOAWAY debug data is dropped.
  - A PING's 8 octets are copied into the ACK by `renderPing`'s `<>`.
  - A PRIORITY_UPDATE value is parsed into the strict `PriorityParams`
    (`!(Maybe Int)`, `!(Maybe Bool)`, whose `Int` refers only to an
    evaluated `Integer`), so the frame's octets are not kept in
    `gUpdates`.
  - The SETTINGS list is used once.
  - `UnknownFrame` and `PushPromiseFrame` keep no payload.
  - The only frame octets the core keeps across steps are
    `bFragments`/`bLength` (bounded by 4 × MAX_HEADER_LIST_SIZE and the
    block timer) and, through L-3 and L-13, the field block.
- **`hyperdrive-semantics`:**
  - `Request`, `Response`, `RequestControl`, `Authority`, `Target` and
    `HttpVersion` have strict fields.
  - `Fields` is a `Seq` of pairs that are already evaluated.
  - No module keeps state (one `IORef` per in-memory body in
    `Message.hs:165`, used up as it is read).
  - Values are not copied anywhere (see L-11 and L-13 for what that
    means).
- **`hyperdrive-abnf`:** no server package imports it at runtime (it is
  used by tests and tools). Its `Recognize.hs` uses `Data.Map.Strict`
  and `Data.IntMap.Strict`.
