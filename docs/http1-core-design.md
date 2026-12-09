# HTTP/1.1 core: design proposal

Status (2026-11-17): D2, D4 and D9 decided as recommended; the other
recommendations stand unless revisited. Nothing here is implemented
yet, apart from framing (`Hyperdrive.HTTP1.Framing`).

## Constraints already decided

- The protocol core is pure (sans-IO): it never touches a socket, a
  clock or a thread. An IO driver feeds it bytes and events and carries
  out what it asks. The core is tested without IO; the driver is
  optimized separately.
- Applications see only `Request` and `Response` from
  `hyperdrive-semantics`. Request bodies are read with `readChunk`;
  response content is bytes, a file or a `ContentStream`. No streaming
  library.
- Framing is decided by `requestFraming` and `responseFraming`, and
  ambiguous framing is rejected and the connection closed.
- Protocol fields (`Connection`, `Transfer-Encoding`, `Content-Length`,
  `TE`, `Upgrade`, ...) are interpreted by the core and never reach the
  application.

## Proposed shape

One function, folding inputs into a connection state and producing
outputs:

```haskell
data Conn                        -- the state of one connection; pure
newConn :: Config -> Conn

step :: Input -> Conn -> (Conn, [Output])

data Input
  = Received ByteString          -- bytes from the socket
  | PeerClosed                   -- the client closed its side
  | Respond ResponseHead         -- the application's response: status, fields, framing payload
  | WriteBody ByteString         -- a chunk of response content
  | EndBody Fields               -- end of the content, with trailers
  | WantBody                     -- the application started reading the request body
  | TimedOut                     -- the driver's timer for the current phase expired
  | Shutdown                     -- finish the current exchange, then close

data Output
  = RequestHead RequestHead      -- a request arrived: version, method, target, fields, framing
  | RequestData ByteString       -- part of its body: a slice of the bytes received (a copy when small, L-11)
  | RequestEnd Fields            -- the end of its body, with trailers
  | Send [ByteString]            -- write these, in order (one writev)
  | NeedInput                    -- nothing more until the next input
  | Close                        -- close the connection after sending what was asked, in
                                 -- stages: half-close, then read until the client closes
                                 -- or a short timer expires (RFC 9112 Section 9.6)
```

The driver is a loop: read from the socket when the core wants input
and the application has asked for body data, feed `Received`, act on
the outputs, and turn the application's `Response` into `Respond`,
`WriteBody` and `EndBody`. `RequestBody`'s `readChunk` is backed by
`RequestData` and `RequestEnd`.

Why one `step` rather than separate receive and send functions (as h11
does): every behaviour is then a sequence of inputs and a sequence of
outputs, which is what model-based tests generate and check, and the
driver is a single loop. The cost is a sum type for inputs; a thin
convenience layer can still offer `receive`/`send` names.

Performance: input is not copied, except a small head, trailers or
body piece in a large buffer (L-11, below). Body data is handed out as
slices of what was received, and response content is passed through
untouched, with chunked framing added as small separate buffers around
it, so a response is one vectored write. The core keeps only the
unparsed tail of the input.

## Decisions to make

Each has a recommendation. The ones marked **(decided)** were agreed
with the user on 2026-11-17.

**D1. One `step`, or receive/send halves.** Recommended: one `step`,
for testing and a single driver loop (above).

**D2. Pipelining (decided: one request at a time).** A client may send the next request before the
response to the previous one. Options: (a) parse requests one at a
time: after a request's head, the next is not parsed until its response
has been sent (as h11 does); pipelined requests still work, served in
order. (b) Parse ahead and queue heads, to let the application work on
several at once. Recommended: (a). (b) adds buffering, fairness and
error ordering questions for a feature browsers do not use.

**D3. Who writes error responses.** When a request is malformed
(framing, a bad request line, limits), something must send 400, 413,
414, 431 or 501 and close. Recommended: the core, as a minimal
response (`Content-Length: 0`, `Connection: close`), so that every
protocol error path is pure and tested. An optional hook could let the
application supply a body later.

**D4. Limits (decided: the defaults below).** The core enforces limits on the request line,
the length of a field line, the size of the header section, the number
of fields, chunk sizes and chunk extensions, and the trailer section,
answering with 414, 431 or 400 (RFC 9112 Section 3, RFC 9110 Sections
4.1 and 5.4, RFC 6585). Body size is left to the application (it sees
`bodyLength` and reads with `readChunk`). Recommended defaults, close
to common servers: request line 8 KiB, field section 32 KiB, 100
fields, trailer section 8 KiB, chunk extensions 1 KiB.

**D5. Persistence.** HTTP/1.1 connections stay open unless either side
sends `Connection: close`, the framing was rejected, the response is
close-delimited, or the driver asks (`Shutdown`). Recommended: HTTP/1.0
requests always get `Connection: close` and the connection is closed.
HTTP/1.0 persistence (`Connection: keep-alive`) is an old extension
whose implementations RFC 9112 Appendix C.2.2 describes as faulty in
practice, and supporting it adds framing cases for little benefit.

**D6. Responding before the body is read.** An application may respond
(for example 413, or a redirect) without reading the request body.
Options: (a) after the response, read and discard the rest of the body
up to a limit, then reuse the connection, or close if the limit is
exceeded; (b) always close. Recommended: (a) with a limit of 64 KiB,
which keeps connections alive for small bodies without letting a
client make the server read gigabytes. Either way, closing must be
staged: closing a socket with unread data in it can make TCP send a
reset that destroys the response before the client reads it (RFC 9112
Section 9.6). RFC 9110 Section 15.5.14 allows closing after a 413.

**D7. `Expect: 100-continue`.** Recommended: the core sends `100
Continue` when the application first asks for the body (`WantBody`),
and only if no final response has started and the request is HTTP/1.1.
If the application responds without reading the body, no 100 is sent,
and D6 applies (RFC 9110 Section 10.1.1).

**D8. Timeouts.** The core has no clock. Recommended: it reports its
phase (waiting for a request, reading a head, reading a body, writing a
response, idle between requests), the driver runs a timer per phase
with configured durations, and feeds `TimedOut` when one expires. The
core then decides: close quietly when idle or before any byte of a
request, send 408 when part of a head has arrived (a slow-header
attack), and close when a body stalls.

**D9. Trailers when the client did not send `TE: trailers` (decided:
send them, and tell the application).**
RFC 9110 Section 10.1.4: the client is "willing to accept trailer
fields" if it sends it; Section 6.5.1: a server "SHOULD NOT generate
trailer fields that it believes are necessary for the user agent to
receive" otherwise. Options: (a) always send the declared trailers
(every HTTP/1.1 client must parse a trailer section, so it is harmless
on the wire); (b) drop them unless the client sent `TE: trailers`;
(c) send them, and tell the application whether the client asked, as
a version-independent property of `Request`. Recommended: (c). The
application knows whether its trailers are necessary; the core does
not. HTTP/2 and HTTP/3 carry the same signal (`TE: trailers` is the
one `TE` value they allow).

Implemented: `requestAcceptsTrailers` and `setAcceptsTrailers` on
`Request` (`mkRequest` leaves it `False`), and `acceptsTrailers` in
`Hyperdrive.HTTP1.Framing`, which reads it from `TE`. A `TE` that is
not a valid list counts as no `trailers` member rather than an error,
and `Connection: TE` is not required.

**D10. Upgrade and CONNECT.** Recommended for now: `Upgrade` in a
request is ignored (the response is a normal one), and CONNECT gets
whatever the application responds except 2xx, which `checkResponseFor`
already rejects. Upgrades (WebSocket) come later as extended CONNECT
(design notes, M7).

**D11. The request head.** Recommended: the core hands over the
version, the method, the reconstructed `Target` (from the
request-target and `Host`, design notes P2), the fields with protocol
fields removed, and the framing, ready for `mkRequest`; and rejects a
request whose `Host` is missing, repeated or disagrees with an
absolute-form target (RFC 9112 Section 3.2).

Implemented (`Hyperdrive.HTTP1.Target`) with one change: a `Host` that
disagrees with an absolute-form target is not rejected, since RFC 9112
Section 3.2.2 says an origin server "MUST ignore the received Host
header field" then. It is still required (HTTP/1.1), single and valid,
as Section 3.2 requires of every request, and is removed from the
fields, so the application never sees a host that routing did not use.
An absolute-form `https` target over an unsecured connection, or one
with any scheme other than `http` and `https`, gets 421 (RFC 9110
Section 7.4). A request with no `Host` (HTTP/1.0) or an empty one uses
a configured default authority, or is rejected if there is none (RFC
9112 Section 3.3).

## `step`: state and transitions (Q1 to Q5 decided as recommended, 2026-11-18)

Implemented in `Hyperdrive.HTTP1.Connection`. Details settled while
implementing it:

- The output announcing a request is `NewRequest RequestHead` (a
  constructor `RequestHead` would clash with the record's).
- A request without a body (`reqBodyLength = Just 0`) gets no
  `RequestData` or `RequestEnd`: the driver answers `readChunk` itself.
  After `RequestEnd` it does the same. `WantBody` then is misuse.
- For a `Content-Length` body, `RequestEnd` comes with the last
  `RequestData`; for chunked, on the `WantBody` after it.
- A final response sent while a `100-continue` request's body is unread
  and no 100 was sent closes the connection: the client may never send
  the body, so the rest of the input cannot be told apart.
- `Connection` options must be tokens; anything else is 400.

The reference-model test below is `prop_model` in
`test/ConnectionTests.hs`; it compares scripts that read all of a body
or none of it, since how much a partial read gets depends on how the
input arrived.

Everything `step` needs underneath now exists: `parseRequestHead`,
`requestFraming`, `reconstructTarget`, `acceptsTrailers`,
`decodeChunked` and `responseFraming`. This section fixes what `step`
does with them. Questions for the user are marked **Q**.

### Types

```haskell
data Config = Config
  { headLimits    :: Limits          -- D4
  , chunkLimits   :: ChunkedLimits   -- D4
  , targetContext :: TargetContext   -- scheme of the connection, default authority
  , discardLimit  :: Word64          -- D6: 64 KiB
  }

-- what the driver passes on to mkRequest and the application
data RequestHead = RequestHead
  { headVersion, headMethod, headTarget
  , headFields          :: Fields    -- protocol fields and Host removed
  , headBodyLength      :: Maybe Word64  -- Just 0: no body; Nothing: chunked
  , headAcceptsTrailers :: Bool }    -- D9

-- what the driver makes of the application's Response
data ResponseHead = ResponseHead
  { respStatus   :: Status            -- final, never 1xx (M5)
  , respFields   :: Fields            -- no protocol fields; the driver adds Date (M4)
  , respLength   :: Maybe Word64      -- Nothing: unknown
  , respTrailers :: [FieldName]       -- declared, for the Trailer field (M6)
  , respHasContent :: Bool }          -- False for ContentNone
```

Inputs and outputs are as in "Proposed shape" above, with three
changes:

- **Q1. `WantBody` means "the application wants the next chunk"**,
  one per `readChunk`, not "it started reading". The core answers each
  with one `RequestData` (from what it holds, or after `NeedInput`),
  or `RequestEnd`. That is the flow control: the core never asks for
  bytes nobody wants, so its buffer stays bounded (by one read plus the
  head limits) however large the body is.
- **New output `RequestAborted`**: the body will not arrive in full
  (the client closed, the chunked coding was invalid, or the body timed
  out). `readChunk` throws `IncompleteBody`.
- **New input `Abort`**: the application failed while sending a
  response (an exception, or `ContentStream` wrote more or less than
  it declared). The core answers with `Close`, never ending the body
  normally, so a truncated response cannot pass for a complete one.

`phase :: Conn -> Phase` tells the driver which timer to run (D8).

### States

The connection is a request side and a response side, plus flags:

```
request side:   AwaitingHead buffer searched     -- includes "no bytes yet" (idle)
                ReadingBody  BodyState           -- Remaining n | Chunked Decoder
                Discarding   BodyState budget    -- D6, after the response
                RequestDone                      -- body read; next head waits (D2)
response side:  AwaitingResponse | SendingBody SendState | ResponseDone
flags:          keepAlive, continueSent / expects100, peerClosed, closing
```

D2 holds by construction: the request side leaves `RequestDone` for
`AwaitingHead` only when the response side reaches `ResponseDone`, and
only then are the buffered bytes (a pipelined request) parsed.

### Transitions

**Reading a head** (`Received`, or bytes left over from the previous
request): append, `parseRequestHead`.
- Incomplete: `NeedInput`.
- Any error, from the head, `requestFraming`, `reconstructTarget`, or
  the checks below: a minimal error response (D3: status line,
  `Content-Length: 0`, `Connection: close`) and `Close`. Nothing reaches
  the application.
- Complete: remove protocol fields, decide `keepAlive` (D5: false for
  HTTP/1.0 or `Connection: close`), emit `RequestHead`, go to
  `ReadingBody` (or `RequestDone` if there is no body).
- Checks that are new in `step`:
  - **Q2.** A CONNECT request with `Content-Length` or
    `Transfer-Encoding`: 400. RFC 9110 Section 9.3.6 gives CONNECT
    content no meaning, and M10 delivers an empty body anyway.
  - **Q3.** `Expect` with anything other than `100-continue`: 417
    (Expectation Failed), which RFC 9110 Section 10.1.1 allows. In an
    HTTP/1.0 request `100-continue` is ignored, as it requires.

**Reading a body**: on `WantBody`, deliver from the buffer (a slice,
or a copy when small next to the buffer, L-11 below), or `NeedInput` and deliver on the next `Received`. The
first `WantBody` sends `100 Continue` if the request expects it and no
response has started (D7). At the end, `RequestEnd` with the trailers
(empty for `Content-Length`). An invalid chunked body, or `PeerClosed`
or `TimedOut` before the end: `RequestAborted`, `keepAlive` off, and
an error response (400, or 408 for a timeout) if none has started,
else `Close`.

**Responding** (`Respond`): `responseFraming` from the request's
version and method, then one `Send` of the status line (always
`HTTP/1.1`, RFC 9110 Section 6.2), the fields, the framing fields,
`Trailer` if chunked with declared trailers, and `Connection: close`
if the connection will close. `WriteBody` adds the bytes, with chunk
framing for chunked (an empty write sends nothing, since an empty
chunk would end the body), and nothing for `HeaderOnly` (HEAD, 204,
304). `EndBody`: the last chunk and trailers for chunked; for
`Content-Length`, `Close` instead if fewer bytes were written; for a
close-delimited body, `Close`. Writing more than `Content-Length`
declared is `Abort`.

**After the response**:
- request body fully read and `keepAlive`: back to reading a head,
  starting with the bytes already buffered;
- body not fully read (the application responded first): `Discarding`
  up to `discardLimit` more octets, then as above, or `Close` if the
  body is longer (D6);
- otherwise `Close`.

`Close` is staged by the driver: send what is queued, half-close,
read and discard until the client closes or a short timer expires,
then close (RFC 9112 Section 9.6). After `Close`, every input is
ignored.

**Other inputs**:
- `PeerClosed`: idle or mid-head, `Close` (no response: there is no
  request). During a body, see above. Once the request is complete,
  finish the response, then `Close` (a client may half-close after
  sending its request).
- `TimedOut`: idle, `Close`; mid-head, 408 and `Close`; during a body,
  as above. Waiting for the application or writing is the driver's
  business, not a protocol timeout.
- `Shutdown`: idle, `Close`; otherwise `keepAlive` off, so the current
  response carries `Connection: close` (if not yet sent) and the
  connection closes after it.

**Q4. Misuse by the driver** (`WriteBody` before `Respond`, two
`Respond`s, `WantBody` with no body): `Close`, and a `ProtocolMisuse`
output naming it, so tests and logs see the bug rather than a silent
close. These are bugs in hyperdrive's own driver, never the
application's or the client's.

**Q5. Error response bodies**: empty (`Content-Length: 0`), as D3
recommends. A short `text/plain` reason would help someone debugging
with curl, and costs nothing in safety. Recommended: keep them empty
for now; an application hook can come later (D3).

### Tests

- **Model**: a reference function on the *whole* input at once, with
  no incremental state: split the bytes into requests with the same
  parsers used once over each message, and compute the outputs a
  scripted application (which responds with given heads and bodies,
  reads all, part or none of each body) should see. `step` driven
  with the same bytes split at arbitrary points must give the same
  requests, the same body bytes (chunk boundaries aside) and the same
  sent bytes.
- **Read-back**: everything `Send` produces, parsed by an independent
  client-side response parser, is exactly one response per request, in
  order, with the bodies and trailers written (extending the existing
  response framing test).
- **Properties**: nothing after `Close`; no `RequestHead` while a
  response is unfinished; buffered input never exceeds one read plus
  the head limits; every byte of input is used exactly once, by a
  head, a body or discarding.
- Mutation testing as for the parsers.

## Testing

- The parser of request lines and fields against RFC 9112's grammar,
  with the existing tools: exhaustive short inputs, generated valid
  strings and near misses, alternative coverage.
- `step` with model-based tests: generate sequences of inputs
  (requests split at every byte boundary, pipelined, with bodies,
  trailers, errors and timeouts), run them through `step` and through a
  simple reference model of the RFC's connection rules, and compare the
  outputs.
- The bytes the core sends, read back by an independent client-side
  parser, as the response framing tests do.
- Differential tests against llhttp, h11, hyper and nginx on the same
  inputs (the HTTP Garden), and the llhttp and HTTP Garden corpora.

## Differential tests against llhttp (2026-11-24)

`hyperdrive-http1/test-llhttp`, behind the cabal flag `llhttp` (off by
default, since it needs llhttp's C library), run by
`scripts/differential-llhttp` in the shell `.#llhttp`. Generated
sessions of one to three requests, a quarter of them damaged and all of
them split at random points, are given to llhttp 9.4.3 (through a small
C shim that records its callbacks) and to `step` under a simulated
driver. The requests that both take in full must be the same: method,
target as sent, version, every field line, body and trailers. Where one
takes a request that the other does not, the reason must be one the
test knows, by name; anything else fails. What follows the last
complete request is not compared, since hyperdrive reads a head only
when all of it has arrived and llhttp refuses as soon as it can.
`LLHTTP_SURVEY=n` prints every kind of difference in `n` sessions with
its count and shortest example.

In 100,000 sessions about 9,900 differ, and none in framing: no request
that both take is read differently, and neither awaits more of a
request that the other has finished. (llhttp leaves the whitespace
after a field's value in it; the test trims it.)

hyperdrive takes, llhttp refuses:

| what | llhttp's error | |
|---|---|---|
| a method llhttp has no name for (`get`, `X-Custom`) | `INVALID_METHOD` | methods are open (RFC 9110 Section 9.1) |
| HTTP/1.2 and above | `INVALID_VERSION` | to be read as 1.1 (Section 2.5) |
| `Content-Length` repeated, or a list, with one value (`5, 5`) | `UNEXPECTED_`, `INVALID_CONTENT_LENGTH` | allowed (Section 8.6) |
| `Transfer-Encoding` with whitespace after it, or an empty element (`,chunked`) | `INVALID_TRANSFER_ENCODING` | allowed (Sections 5.5, 5.6.1.2) |
| whitespace around a chunk extension (`8 ;a`, `2; a=b`) | `INVALID_CHUNK_SIZE`, `STRICT` | BWS (RFC 9112 Section 7.1.1) |

llhttp takes, hyperdrive refuses (`stricter` in the test lists them by
error): a line feed or carriage return alone before the request line; a
request line without a version, and versions 0.9 and 2.0; everything
about `Host` and the target's form, which llhttp does not look at;
`Transfer-Encoding` in HTTP/1.0; transfer codings other than `chunked`
(501); a chunk extension with an empty value; a body or a bad
`Transfer-Encoding` with CONNECT, whose framing llhttp does not read;
an expectation other than `100-continue` (417); a `Connection` field
that is not a list of tokens.

The first run found two more leniencies, which were then removed
(decided 2026-11-24). Both are to be looked at again when the HTTP
Garden's servers are added to these tests, which will show what the
others do with the same requests:

- `Content-Length` was read as a list in the form a recipient accepts,
  with empty elements, so `5,` and an empty `Content-Length` line
  beside a `5` were 5. Now a list without empty elements is required
  (`InvalidContentLength` otherwise): `5, 5` and repeated lines are
  still taken, as RFC 9112 Section 6.3 allows.
- A trailer section's `Content-Length` and `Transfer-Encoding` were
  given to the application with the other trailers. They did not
  change the framing, but a sender must not put them there (RFC 9110
  Section 6.5.1), and they would mislead whoever merged trailers into
  the header fields later. Now the body is invalid
  (`FramingFieldInTrailers`): 400, and the connection is closed.

## Known smuggling payloads (2026-11-30)

`hyperdrive-http1/test/SmugglingTests.hs` runs 573 named payloads
through the connection core, each whole and one octet at a time (the
two must agree), and checks what the core serves and answers:

- 74 payloads of our own, one for each class of HTTP/1.1 bug in the
  HTTP Garden's list of bugs found in other servers and proxies
  (TROPHIES.md of github.com/narfindustries/http-garden, each case
  naming its bug's number). The Garden is GPL-3.0: neither its code nor
  its payload strings are used (the user's decision, 2026-11-30), only
  the classes of bug;
- a catalogue of 499 from PortSwigger's research (James Kettle's desync
  papers of 2019, 2021, 2022 and 2025, the Web Security Academy), the
  HTTP Request Smuggler extension's and smuggler.py's obfuscations of
  Transfer-Encoding and Content-Length (every prefix and suffix octet),
  "Funky chunks" (2025), and the published payloads of parser CVEs in
  llhttp, h11, hyper, Netty, Go, Puma, Gunicorn and Waitress.

Every outcome was checked against RFC 9112 and RFC 9110 before it was
recorded; none was a defect. Where the catalogue expected otherwise:
`100 Continue` is sent before a body that came with its head (a MAY);
a transfer coding other than chunked alone gets 400, not 501, since
chunked is then not final (Section 6.3, a MUST, before Section 6.1's
SHOULD); an HTTP/1.0 request without Host is refused when no default
authority is configured (Section 3.3). A head that cannot be valid is now refused as soon as the octet that
shows it arrives (2026-12-01; before, only when the head was complete
or at the head timeout, so `GET /` with no version, or a field line
without a colon, held the connection for 30 s): `firstHeadError` in
`Hyperdrive.HTTP1.Head` reports the error whose octet comes first (a
bare LF at itself, a bare CR at the octet after it, a limit at the
octet past it, an invalid line at its LF, a version not served at the
end), and the parse of a complete head reports the same one, so reading
in pieces still agrees with reading at once (also with limits small
enough that a limit and a bad octet compete). Each read resumes at the
line that was unfinished, so a client sending one octet at a time does
not have every line parsed again. The pause-based desync (Kettle,
2022: a client stops mid-body past the server's timeout, then sends the
rest as a request) is tested in the core: the timeout closes the
connection, whether the body was being read or discarded, and the late
octets are never read as a request.

The two refusals above, to be looked at again with the Garden: an empty
`Content-Length` element and framing fields in trailers are the classes
of the Garden's bugs 16, 38 and 42 and transducer bugs 5 and 11 (empty Content-Length
read as 0 or as "read until close"), and the catalogue's D14 and H01-H02.
Refusing them is what avoids those bugs, so both stay.

Not yet done: the Garden's differential runs, which compare servers'
parses of the same bytes. They need Docker and an echo handler of ours
(each request's parse returned as base64 JSON); its fuzzer is no longer
in the repository, so the runs are by hand (its REPL), or a generator
of ours from its mutation operators.

## Differential tests against h11 and Go (2026-12-01)

`scripts/differential-http1` sends the same generated sessions (the
llhttp tests' generator: valid requests, the known obfuscations of the
framing fields and of chunked bodies, damage) to hyperdrive and to two
other parsers, each an oracle program in `scripts/oracles` reading
connection inputs on stdin: h11 (python-hyper; `h11-oracle.py` drives
its server state machine, answering each request so that it goes on to
the next) and Go's `net/http` (`go/main.go`, `ReadRequest` and the whole
body). The property that matters is that a request both read has the
same method, target and body: a parser in front of hyperdrive framing
it otherwise is a desync. In 100,000 sessions: none, for either.

Where hyperdrive read more requests than the other parser (about 1.2%
for h11, 1.6% for Go; it stopped or refused, which is safe), the
request it did not read has something RFC 9112 allows, counted by kind:
an empty line before the request line (Section 2.2, which says to
ignore it), an empty element in a Transfer-Encoding list (RFC 9110
Section 5.6.1), a chunk-size with leading zeros or whitespace before a
chunk extension (Section 7.1.1), and, for Go, a Content-Length list or
repeated lines of equal values (Section 6.3). Where the other parser
read more, hyperdrive refused: its strict choices (bare LF, obs-fold,
Content-Length with Transfer-Encoding, and the rest above).

Not done: proxies in front of hyperdrive (nginx, HAProxy, Envoy, Caddy
from nixpkgs), each forwarding the same payloads, to check that the
requests reaching hyperdrive are the ones the proxy meant to forward.

## A head received in pieces, joined once a line (2026-12-07)

`step` joined every receive to the buffer (`cBuffer c <> bs`). The search
for the head's end and `firstHeadError` resume where they stopped
(2026-12-01), but the join copied everything buffered on every receive,
so a head that arrives in small pieces cost O(n²) in allocation: 534 MB
for a 32 KiB head one octet at a time (space-leak review L-14). Live
memory stayed within the limits; the cost was GC and CPU, driven by a
client dripping its head within the head timeout.
- **The fix:** once a head is found incomplete, the core is in
  `HeadHeld`. A piece is held, not joined, when it has no CR or LF and
  the length stays within `quietLength`:
  - the request line's limit while it is unfinished, then the field
    section's;
  - no room at all when the buffer ends in CR, since the next octet
    shows a bare CR or ends a line.

  Such octets cannot end the head or show an error, so parsing them
  later gives the same result at the same octet. Any other piece joins
  the pieces held to the buffer once, and the search resumes as before.
  The peer's close ends the connection without joining them.
- **Held pieces:** each is copied, holding no receive buffer. A piece is
  merged with the newer pieces before it while they are no longer than
  it, so they halve in length from the oldest. A few dozen pieces stay
  however small the receives.
- **Cost:** at most two joins a line, at its CR and at its LF, plus the
  merges. The same head now
  allocates 19 MB, about 580 octets for each octet received, most of it
  the step itself. A head in one read is unchanged: nothing was
  buffered, so nothing is joined.
- **Tests:**
  - A differential test, with the default and the tight limits, gives
    the core generated heads and near misses in random pieces or one
    octet at a time. After every piece it compares the core's outputs
    and phase with a fresh core given all the input so far in one
    receive, which holds nothing. They must agree up to the piece at
    which the head ends or is refused.
  - An allocation bound of 64 MB for the 32 KiB head one octet at a
    time.
- **Mutants:** nine, on each limit, the CR and LF checks, the order of
  merging and joining, and an empty buffer staying idle; all are caught.
  The mutant on skipping empty lines was rewritten for
  `emptyLinesBefore`, which `quietLength` shares with the parser.
- **Empty lines before the request line** (2026-12-08, Fable's review
  of the fixes). Section 2.2 has a server ignore at least one; they
  were kept in the buffer until the head ended, with no limit, so a
  client sending only CRLFs grew the buffer for as long as the head
  timeout allowed, and each one joined all of it.
  - Once a head is found incomplete, the empty lines before it are
    dropped from the buffer, and the search's place moved back by as
    much. The head stays held, so its phase is still reading a head,
    and the head timeout still refuses it with 408.
  - A test sends 20,000 empty lines an octet at a time: under 64 MB
    allocated (about 800 MB kept and joined before), still reading a
    head, 408 when timed out, and a request after them read. Two
    mutants, not dropping them and not moving the search's place; both
    are caught.

## Small heads, trailers and body pieces in a large buffer, copied (2026-12-09)

The method, target, field names and values handed to the application
were slices of the receive, and so were trailers and body pieces. An
application that keeps one (a session table keyed by a cookie, say, or
a small JSON body) kept the whole receive alive with it: the body or
the requests pipelined after the head, up to 16 KiB a value
(space-leak review L-11).
- **The fix:** the core records the size of the buffer `cBuffer` is a
  slice of (`cSource`): a receive, or a buffer joined from several.
  - A head under a quarter of it is copied once, and every slice of the
    head is moved onto the copy by its offset (`movedOnto`), so the head
    is not parsed again. Names already copied when lowered, and shared
    well-known names, are left as they are. Trailers follow the same
    rule.
  - A body piece under a quarter of it is copied, as HTTP/2 copies DATA
    (C3); HTTP/2 copies a field block by the same rule (L-13).
- **When it copies:** a request received alone is most of its receive,
  so it is not copied, and neither is a body piece that is most of its
  receive.
  - Over plain TCP the receive is already an exact copy out of the
    connection's buffer (`recvInto`), so such a head keeps only itself.
  - Over TLS a record of 8 KiB or more is handed over as a slice of
    the 16 KiB record buffer (smaller ones are copied), so the bound
    there is 8 times what is kept rather than 4.
  - A head received with its body, or pipelined, or joined with its
    body from several receives, is copied; so is a small body pipelined
    with other requests.
- **Cost, in allocation through the core** (a 293-octet browser-like
  GET, no body): 4,071 octets a request alone before, 4,151 after;
  3,566 octets a request when 16 are pipelined in one receive before,
  4,430 after (the copy and the moved slices). Time not measured.
- **Tests:** each slice handed to the application is checked by the
  size of the allocation it is in, so a buffer joined from several
  receives is covered too.
  - A request alone keeps its slices of the receive.
  - Copied, into at most 100 octets: 8 pipelined heads, a head with a
    16,000-octet body, a head joined from two receives the second with
    the body, a head received after a leftover while a response is
    pending, and trailers after a 16,000-octet chunk.
  - A 5-octet body, by length or chunked, pipelined with 7 requests:
    copied; a 16,000-octet body with its head: kept.
- **Mutants:** fourteen, all caught:
  - never or always copying a head, a body piece; trailers never;
  - the source not recorded for a first receive, an appended one, or a
    joined head (the last two found by Fable's review, which an earlier
    test checking sharing with the input could not see);
  - the method, target, names, values, a chunk or a Content-Length
    piece left on the old buffer.
- **Without a mutant:**
  - The strictness of the moved values (bang patterns, so that no thunk
    keeps the old buffer): the test forces each value before looking at
    it. Every type involved is a newtype or strict, so the risk left is
    a slice not moved, which the test sees.
  - A join after only empty receives gives the buffer back unchanged,
    and keeps the recorded size rather than taking the buffer's length
    as a new one's. The server never passes an empty receive (it means
    the peer closed), so only a direct user of the core reaches it.
- **One copy per head:** the copy is made by the caller and passed to
  `movedOnto`, so that it is shared by every slice however GHC compiles
  `movedOnto`.
