# The server: IO driver for HTTP/1.1 (S1 to S7 decided as recommended, 2026-11-18)

Implemented in `hyperdrive-server` (`Hyperdrive.Server`,
`Hyperdrive.Server.Connection`). Changes from the draft below:

- Timers are coarse (`Hyperdrive.Server.Timer`): each connection sets
  its deadline in its own `IORef`, and one ticker thread per server
  checks them every `settingsTimerResolution` (100 ms), waking an
  expired wait through its STM flag and making an expired write fail
  by shutting the socket down (`transportAbort`). The first version
  registered every wait and every write with GHC's timer manager, and
  threads queued on its lock: 34k requests a second against warp's
  595k (docs/benchmarks.md). `registerDelay` was never an option, since
  its timers cannot be cancelled. The ticker sleeps on a timer queue of the
  server's own since 2026-12-29, as GHC's can stop for seconds on busy CPUs
  ("The timers" in docs/quic-design.md).
- `serveConnection` takes the shutdown signal as an `STM ()` argument;
  `runServer` and `withServer` (which returns a `Server` with its port
  and a shutdown action) are built on it.
- A shutdown that arrives while the application works is checked for
  (without blocking) just before the response head is sent, so that
  the response says `Connection: close`.
- What the core said before closing (a 400 when a body turns out
  invalid, say) is sent even if the application then fails on the
  closed connection.
- The tests share the session generators, client reader and reference
  model with `hyperdrive-http1`'s through its public sub-library
  `hyperdrive-http1:testing`.

The protocol core (`Hyperdrive.HTTP1.Connection.step`) is pure and
done. This document proposes the IO around it: sockets, timers, running
the application, and turning `Request`/`Response` into `step`'s inputs
and outputs. Questions for the user are marked **S**.

## Shape

A new package, **`hyperdrive-server`** (S1), depending on
`hyperdrive-http1`, `hyperdrive-semantics`, `network`, `stm` and
`bytestring`. HTTP/2 and HTTP/3 drivers, and ALPN, will live here
later, so the protocol packages stay free of IO.

```haskell
type Application = Context -> Request -> IO Response          -- S2

data Context = Context                                         -- M8
  { contextPeer   :: SockAddr
  , contextLocal  :: SockAddr
  , contextSecure :: Bool }

runServer       :: Settings -> Application -> IO ()     -- listen, accept, serve until shut down
serveConnection :: Settings -> Transport -> Context -> Application -> IO ()

-- what a connection is carried over: a socket now, TLS later (S5)
data Transport = Transport
  { transportRecv          :: IO ByteString        -- "" at end of input
  , transportSendMany      :: [ByteString] -> IO ()
  , transportWaitReadable  :: IO (STM ())          -- see Waiting
  , transportShutdownWrite :: IO ()
  , transportClose         :: IO () }
```

`serveConnection` is the whole driver for one connection; `runServer`
is the accept loop around it. Tests use `serveConnection` with an
in-memory transport as well as real sockets.

## One thread per connection

Each connection runs in one Haskell thread (cheap in GHC, as warp
does). The application's handler runs in that same thread, and so do
`readChunk` and a `ContentStream`'s write and flush. So the
connection's `Conn` lives in an `IORef` that only one thread touches:
no locks, and the order of `step` inputs is the order things happen.

The loop: feed `step`, act on each output in order:

| output | driver does |
|---|---|
| `NewRequest h` | build the `Request` (`mkRequest`, `setAcceptsTrailers`), run the handler, send its `Response` |
| `RequestData b`, `RequestEnd t`, `RequestAborted` | answer the pending `readChunk` (or `readTrailers`) |
| `Send bs` | add to the write buffer (see Writing) |
| `NeedInput` | flush, wait for input (see Waiting), feed `Received` or `PeerClosed` |
| `Close` | flush, then lingering close (RFC 9112 Section 9.6) |
| `ProtocolMisuse m` | a bug in the driver: log it; `Close` follows |

`readChunk` feeds `WantBody` and loops until the answer arrives;
after `RequestEnd` it returns `""`, and after `RequestAborted` it
throws `IncompleteBody`, as `RequestBody` documents. A body with
`reqBodyLength = Just 0` never touches `step`. `readChunk` after the
exchange has ended throws `IncompleteBody`.

Responding: `checkResponseFor`, then `Respond` with a `ResponseHead`
(the driver adds `Date`, see below), then the content:
`ContentBytes` is one `WriteBody`; `ContentFile` is read in pieces
and written (S6); `ContentStream` gets write and flush callbacks that
feed `WriteBody` and flush, and its trailers go through
`checkTrailers` before `EndBody`. If the length written differs from
the one declared, or the stream throws, the driver feeds `Abort`.

**S3. Exceptions from the handler.** Before the response has
started: a minimal 500 (`Content-Length: 0`), and the connection is
kept if `step` allows it (the unread body is discarded as usual).
After it started: `Abort`, which closes. Either way the exception goes
to a `settingsOnException` hook (default: print to stderr).
Asynchronous exceptions (the thread being killed) are rethrown after
closing the socket.

## Waiting: timers and shutdown without asynchronous exceptions

Every wait for input is one STM transaction over three things:

```haskell
atomically $ (Readable <$ readable) `orElse` (TimerFired <$ expired) `orElse` (ShuttingDown <$ shutdown)
```

- `readable` from `threadWaitReadSTM` on the socket's descriptor (the
  transport's `transportWaitReadable`);
- `expired` from `registerDelay`, armed by phase (D8);
- `shutdown`, a `TVar` the server sets when it is asked to stop.

Then the driver calls `recv` (which does not block, since data or end
of input is there), or feeds `TimedOut`, or feeds `Shutdown`. **S4:**
protocol timeouts and the graceful stage of shutdown use no
asynchronous exceptions, so they never land in the middle of the
application's code or of a `step`; they are only noticed where the
driver waits. Asynchronous exceptions are kept for the two cases
where interrupting the application is the point: the end of the
shutdown grace period, and the optional handler time limit (below). The cost is a
transaction and a timer registration per wait, to be measured
against `System.Timeout` and warp's timer manager once there are
benchmarks.

Timers by phase (`phase` from `step`), with proposed defaults (S7):

| phase | timer | default |
|---|---|---|
| `Idle` | from the end of the last response to the first byte | 60 s |
| `ReadingHead` | from the first byte to the end of the head, total (slowloris) | 30 s |
| `ReadingBody` | since the last bytes arrived (a large upload may take long, but must keep moving); since 2026-12-23 a minimum rate too, at the end of this document | 30 s |
| `DiscardingBody` | total | 5 s |
| writing | per flush, while the client does not read | 30 s |
| lingering close | after half-closing | 2 s |

A write cannot wait in the same transaction (sending blocks in
`network`), so the write timeout is `System.Timeout.timeout` around
each flush; on expiry the connection is closed.

Shutdown (`runServer`'s stop action) has two stages:

1. Graceful: stop accepting, set the `shutdown` TVar. An idle
   connection closes at once; a busy one finishes its exchange and
   closes (D8).
2. Forced: when the grace period (default 30 s) ends, every connection
   thread still running is killed (`throwTo`). Since the handler runs
   in its connection's thread, this also stops a handler that is stuck
   in a loop or waiting forever. The driver closes the socket, and
   `runServer` returns, so the application can be restarted in-process
   or by a supervisor.

Two limits of GHC apply here, as for every Haskell server: a loop that
never allocates never reaches a point where an asynchronous exception
is delivered (compile the application with `-fno-omit-yields` to
prevent that, at a small cost), and a thread blocked in a foreign call
cannot be interrupted until the call returns. Ending the process is
the remaining remedy for both, and works regardless.

**Handler time limit** (optional, off by default): a setting that
limits how long a handler may run. When it expires, the connection's
thread is interrupted with an asynchronous exception: if the response
has not started, a 503 (Service Unavailable) is sent and the
connection closed; otherwise the response is aborted. It is opt-in
because it interrupts application code at an arbitrary point, which an
application must be written to tolerate (with `bracket` and the like).

## Writing

`Send` outputs are collected in a list and written with one
`sendMany` (`writev`), so a small response is one system call. The
socket transport copies a write of 2048 bytes or less into one buffer
and sends it with one `send`, which costs less in the kernel than a
`writev` of a head and a body; what the socket does not take is sent
the ordinary way. The
buffer is flushed before waiting for input, when the response ends,
when a `ContentStream` flushes, and when it holds more than 16 KiB.
`TCP_NODELAY` is set, since the driver does its own coalescing.

`Date` (required with a clock, RFC 9110 Section 6.6.1, M4) comes from
a value the server refreshes once a second, so formatting a date is
not on every response's path.

## The accept loop

`runServer` binds (`settingsHost`, `settingsPort`, or a given socket),
accepts, sets `TCP_NODELAY`, and forks a thread per connection with
`forkIOWithUnmask`, registered so that shutdown can wait for it.
Accept errors from running out of descriptors (`EMFILE`, `ENFILE`)
pause accepting briefly rather than spin or stop. A limit on
connections is a setting: at it, accepting waits. Its default is 10,000
(decided 2026-11-25, after the HTTP/2 attack survey: every other limit
is per connection, so this is what bounds them together; Envoy's edge
guidance is 10,000 a listener, nginx's default 512 a worker, h2o's
1,024).

With `settingsPinConnections` (default: off) the thread is forked with
`forkOnWithUnmask` on the capabilities in turn, and stays on its
capability. That saves waking threads across capabilities when
requests are small and alike (docs/benchmarks.md, 2026-11-24), but the
scheduler can no longer move a connection to an idle capability, so a
handler that computes for long delays the other connections on its
own: a setting for servers whose handlers are short, not the default.

## Running it: the allocation area

A request is served out of memory allocated for it and dropped at
once, so the size of the allocation area (`+RTS -A`) decides whether
that memory is in the cache. An area about the size of one core's L2
cache is the one to start from (`-A1m` on the machine the benchmarks
are run on): against `-A32m` it took 18% off the user time of a
minimal request and 24% off a browser's, and warp gained as much
(docs/benchmarks.md, 2026-11-24). It is the application's setting to
make (`-with-rtsopts`, or on the command line), not the library's, and
worth measuring on the machine and the load it will have.

## Not in this step

- **TLS** (S5): the `Transport` record leaves room for it. HTTP/2 needs
  it in practice (ALPN), so it comes with HTTP/2.
- **`sendfile`** (S6): files are read and written in 64 KiB pieces
  first; a zero-copy path once benchmarks say it matters, using
  Happstack's `sendfile` package (https://github.com/Happstack/sendfile),
  which we maintain and can change as needed.
- **Benchmarks** against warp come right after: `wrk`-style small
  responses, pipelining, large bodies, many idle connections. No
  tuning before measuring.

## Testing

- **In-memory transport**: the session generators of
  `ConnectionTests` (valid, damaged, split at random points), run
  through `serveConnection` with a scripted `Application`, must give
  the same requests and the same bytes as the simulated driver there
  (which already agrees with the reference model). This tests the
  driver's handling of outputs, `Request`/`Response` conversion and
  body reading.
- **Real sockets**: the same sessions over loopback, written with
  random splits and small delays, and read back with the client-side
  reader.
- **Timers and shutdown**: short timeouts, checked by phase: a stalled
  head gets 408, an idle connection closes quietly, shutdown closes
  idle connections at once and busy ones after their response.
- **Handler failures**: exceptions before and after the response
  starts, streams that write too much or too little, bad trailers.
- Mutation testing of the driver modules, as for the core.

## Questions

- **S1.** A new package `hyperdrive-server` for all IO. Recommended.
- **S2.** `Application = Context -> Request -> IO Response`, with the
  peer and local addresses and whether the connection is secured
  (design note M8). Recommended over putting them in `Request`, which
  is version-independent and built without IO.
- **S3.** Handler exceptions: 500 before the response starts (keeping
  the connection), `Abort` after. Recommended.
- **S4.** Timeouts and shutdown through STM waits, never asynchronous
  exceptions. Recommended.
- **S5.** Cleartext only in this step; TLS with HTTP/2. Recommended.
- **S6.** Files read and written in pieces first; `sendfile` after
  benchmarks. Recommended.
- **S7.** The timeout defaults in the table above (close to nginx's and
  warp's). Recommended.

## Timers, limits and defaults tested (2026-12-07)

The coverage audit (S-2, S-3, and its list of defaults) found these
untested, or tested without a mutant:
- **S7's phases:** a body trickled for four times the body timeout is
  read whole, since that timer restarts on progress. An unread body
  trickled after the response is cut off at the discard timeout, since
  that timer is total.
- **The connection limit** has a mutant: accepting without waiting is
  caught by the existing test.
- **The defaults:** S7's timeouts, T4's handshake timeout, the shutdown
  grace (30 s), the connection limit (10,000), the handler grace (5 s,
  C2 and V4), and T2's groups and versions are written out in a test
  from this document and tls-design.md.
- **The HTTP/2 driver:** the handler time limit answers 503 on that
  stream alone, or resets it once its response has started (V4).
  Content shorter than declared is `IncompleteBody` to the handler.
- **Not mutated:** the driver's Abort when a handler fails after its
  response started. The core's `handlerDone` resets such a stream all
  the same (D10 case 4), so the mutant survived and was removed.
- **The timer resolution (decided 2026-12-08):** `deadlineIn` counts
  from the ticker's last clock, so a deadline can be early by as much as
  the ticker is late (audit, "Where the docs and the code disagree",
  item 14). Reading the clock for every deadline would cost every
  request, so only the TLS handshake's deadline, which made T4's test
  flaky, is counted from a clock read at accept (`deadlineFrom`). The
  other timeouts keep the coarse clock; the docs now say they can be
  early by the ticker's lateness, not that they never are.

## TCP_NODELAY untested (2026-12-08)

The server sets `TCP_NODELAY` on each socket it accepts (`Server.hs`),
so that small writes are not held back by Nagle's algorithm. The
coverage audit found no test. None is written. The socket is made and
used inside the accept loop, which no test reaches. Testing it would
need either a hook exported from `Server.hs`, or a timing test of the
delay Nagle adds, which needs a quiet machine. The line stays as it is,
read in review.

## A minimum rate for request bodies (2026-12-23)

The CVE audit found that S7's body timeout, which restarts whenever
octets arrive, let one octet every 29 s hold a connection and its handler
for as long as the declared length lasted (R.U.D.Y., CVE-2007-6750):
about 345 octets a second in all held the 10,000 connections of the
default limit. HTTP/2 had the same gap and closed it with a minimum rate
(C8, http2-core-design.md). HTTP/1.1 now has the same one: 240 octets a
second after 5 s (`settingsBodyMinRate`, `settingsBodyMinRateGrace`; a
rate of 0 turns it off), beside the body timeout.
- Each request has an amount of waiting it is allowed, 5 s to begin with.
  Waiting for the client spends it; a handler not reading does not. Each
  octet that arrives while we wait earns 1/240 s, up to the body timeout's
  worth, so that a fast start cannot pay for a slow drip.
- The whole wait is charged, though the coarse timers let it overrun by up
  to two ticks. The first version charged only what the wait was allowed,
  and Fable's review held a connection with 14 octets a second.
- Octets are counted as received, chunked framing included.
- So a client that stalls before it has sent much is cut off after about
  5 s where it had 30 s. When it has nothing left, the request ends as at
  the body timeout, with a 408 if the response has not started.

The review also found an older fault: a shutdown begun while a handler
waited for a body gave it `IncompleteBody`, and the client a 500. The
handler now goes on waiting, and the response says the connection closes.
