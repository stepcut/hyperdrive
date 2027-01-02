# Handoff (updated 2026-12-30, steps 1 to 5 done, step 6 under way)

Read this first, then `git log`. It is committed with part 5
(2026-12-10); keep it current as each step lands.
It is a snapshot of where things stand, not a history: the history is
in `git log` and in each design note's "As built" and "Decided by the
user" sections.

**Goal:** a Haskell HTTP/1.1, /2, /3 server built from the ground up,
faster than warp/Kazu Yamamoto's stack and with stronger evidence of
spec conformance. Branch `rfc9110-core`, pushed through
the three more checks of 6d, and 6e with this file's update.
CI (`.github/workflows`) runs `nix flake check` on every push, about
18 min since fbeb35b. The "silent" runs that hit the job's 90-minute
limit were haddock deadlocking on a dependency (StateVar, tasty-hunit;
GHC 9.14 has nothing in the binary cache, so CI builds every
dependency): since fbeb35b only our packages build documentation, which
keeps the check that ours builds. A failing run keeps its build
directories and uploads any interop logs (untried until a run fails). `advisories.yml` fails for a security
advisory about a dependency that `.github/advisories-accepted.txt` does
not name; it runs on every push too. The weekly jobs (Mondays 06:00 UTC,
or `gh workflow run weekly.yml --ref master`) are in `weekly.yml` **on
`master`**, which checks this branch out: all the mutants, in parts, the
ngtcp2 and interop ones, the lossy link on random seeds, and the
advisories. GitHub takes schedules from the default branch only, so the
mutation job in this branch's `ci.yml` never ran (found 2026-12-23).

## Start here

HTTP/1.1, HTTP/2 and TLS are built, hardened and benchmarked. **The
main line is HTTP/3. QUIC step 2 (the handshake, parts 1-6, to
2026-12-10), step 3 (streams and flow control, 2026-12-10 to 12-16) and
step 4 (loss recovery, to 2026-12-24) and step 5 (the endpoint, to
2026-12-28) are done. Step 6, the UDP driver, is planned** (the last
section of docs/quic-design.md, 2026-12-28), from three surveys, reviewed
twice by Fable (`fable-step6-plan-review.md`, `-rereview.md`); the user
decided questions 1 to 3 as recommended. Question 4, the types HTTP/3 will
stand on, was decided the same day after a survey of nine others
(`step6-survey-h3-boundary.md`): "The application's side" in the plan has
them, built in part 6d-ii; `ClosingUntil` and `DrainingUntil` carry the
reason already. **Parts 6a (freeing at closing, `Outgoing`,
the hand-over, `RefuseHandshake`, `ServerFailed`) and 6b (the endpoint's
stand-ins for closed connections) are built** (2026-12-28) and reviewed by
Fable (`fable-step6ab-build-review.md`; its six findings are fixed).
**Part 6c, the socket, is built** (2026-12-28; `Hyperdrive.Server.UDP` over
`hyperdrive-server/cbits/hd_udp.c`; "As built" in the plan). Its tests make
a network namespace, and fail where the system lets them make none:
`ci.yml` lifts Ubuntu's restriction, and `weekly.yml` on `master` does too.
Fable reviewed it twice (`fable-step6c-build-review.md`, `-2.md`).
**Part 6d-i, the inboxes and the owner's turn, is built** (2026-12-28;
`Hyperdrive.Server.QUIC.*`; "Part 6d-i as built" in the plan) and reviewed
by Fable (`fable-step6d1-build-review.md`; its five findings are settled).
**Part 6d-ii, an owner's life, is built** (2026-12-28; `Owner.hs` and
`Protocol.hs`, with the types of question 4; "Part 6d-ii as built" in the
plan).
**The server has a timer queue of its own** (2026-12-29;
`Hyperdrive.Server.TimerQueue`; "The timers" in the plan): GHC's can stop
for more than a second when the CPUs are busy (its #9809). An `IORef` that
many threads change is changed with `editRef`, not `atomicModifyIORef'`.
Reviewed by Fable (`fable-timers-build-review.md`): no error.
**Part 6d-iii, the dispatcher, failures and shutdown, is built** (2026-12-29;
`Hyperdrive.Server.QUIC` and `QUIC.Dispatcher`; "Part 6d-iii as built" in the
plan). Fable reviewed it together with 6d-ii
(`step6d-review.md`): no error; its findings are settled. **Three more checks of
6d** (2026-12-30; "Three more checks of 6d" in the plan): the advisories read for the
driver, attacks on the whole server (`HostileTests`), and the C under sanitizers
(`scripts/sanitize-c`). **Part 6e, other
people's clients, is built** (2026-12-30; "Part 6e as built" in the plan): an
HTTP/0.9 responder (`hyperdrive-server/hq`), and `scripts/interop-clients` with
ngtcp2's client in 14 cases and h3spec's QUIC cases, each in network namespaces of its own.
Fable reviewed it (`step6e-review.md`): no error; its findings are settled.
**Part 6f, qlog and a key log, is built** (2027-01-01; "Part 6f as built" in the
plan): `quicQlog` and `quicKeyLog` in `QuicSettings`, both off unless asked for.
Fable reviewed it twice (`step6f-review.md`, `step6f-rereview.md`); its findings are settled.
**Part 6g, the interop runner, is built** (2027-01-01; "Part 6g as built" in
the plan): `scripts/interop-runner` runs the server against ngtcp2, picoquic,
aioquic, kwik, rama and quic-go, and all did as `scripts/interop-expected` has it.
Its job for `weekly.yml` on `master` has not run yet.
**Step 7, HTTP/3 and QPACK, is planned** (2027-01-02; the last section of
docs/quic-design.md), after a survey (`step7-survey.md`) and two reviews by Fable
(`step7-plan-review.md`, `step7-plan-rereview.md`, with a third look at its end). Its four questions are
answered (2027-01-02, in the plan); HTTP/3 will be on by default where there is TLS, to be
looked at again before a release. First came a fix of HTTP/2's minimum
rate, which reset a stream that only waited behind a more urgent one (question 4): the
connection's reserve (C8 in http2-core-design.md), built 2027-01-02. 7a (QPACK and the frames, `hyperdrive-http3`)
was built the same day, 7b (`StreamFinished`, and
`Hyperdrive.QUIC.Application`), 7c-i (HTTP/3's streams without requests,
`Hyperdrive.HTTP3.Connection`), 7c-ii (requests and responses), 7d (shutdown,
priorities, time and the budget) 7e-i (`Hyperdrive.Server.Handler`, which HTTP/2 now
uses) and 7e-ii (the driver, `Hyperdrive.Server.HTTP3`, and one `withServer` for all three
protocols, with `Alt-Svc`) after it, and 7f: other people's clients (ngtcp2, curl, aioquic, h3spec, and six in the
interop runner), attacks by name (`H3AttackTests`), and the RFCs' citations. So step 7 is done but for the
browsers, by hand with the user. Next is step 8, the benchmarks.
The aioquic runs go all at once, and on a
machine busy with mutants some then outlast the 5 s their peer is given:
`scripts/interop-aioquic -j 3` there.

The weekly run of 2026-12-28 (on 92030cd) failed by seven mutants. Three
are settled: a duplicate's did not compile (mended in 241d303), one is no
longer there, and one was no difference, so its check is out of the code (a
datagram from another path). Three have had a test of their own since
241d303, two hours after the commit that run tested: "the path to go back
to keeps its slot", "loss recovery's timer is set again as the budget
goes" and "the plaintext is copied out of the receive buffer". The last,
`mutants-ngtcp2`'s "with none between them acknowledged", had a scenario
that spanned the period exactly, by mistake, so only the random schedules
caught it, at times; it now spans more.

Step 5's plan is "Step 5: the endpoint" there, its five questions decided
by the user as recommended. **Part 5a,
connection IDs in the core, is built** (2026-12-24) and reviewed by Fable
(`fable-step5a-build-review.md`; its "As built" says what 5c and 5d must
heed). **Part 5b, the pure endpoint (`Endpoint.hs`), is built** (2026-12-24)
and reviewed by Fable (`fable-step5b-build-review.md`; its "As built" has
a list for 5c). **Part 5c, the endpoint's shell
(`Shell/Endpoint.hs`), is built** (2026-12-24): every two-shell and
aioquic test now runs through it. Fable reviewed it
(`fable-step5c-build-review.md`; its "As built" has notes for step 6).
**Part 5d-i, the received packet numbers
(`Space.hs`: those seen apart from those to acknowledge), is built**
(2026-12-24) and reviewed by Fable
(`fable-step5d1-build-review.md`). **Part 5d-ii, the per-path fields
and recovery contexts with one path, is built** (2026-12-25) and
reviewed by Fable (`fable-step5d2-build-review.md`). **Part 5d-iii,
validation and migration, is built** (2026-12-25; `PathValidation.hs`,
and "Paths" in `Connection.hs`) and reviewed by Fable
(`fable-step5d3-build-review.md`). **Part 5e-i, the runs against aioquic
of Retry, connection IDs and addresses, is built** (2026-12-26), and
reviewed by Fable (`fable-step5e1-build-review.md`). **Part 5e-ii,
paths and resets against ngtcp2, is built** (2026-12-27;
`test-ngtcp2/PathDiff.hs`, `PathJudge.hs`, `PathTests.hs`): two servers
hear one client that moves, 24 known differences, and a judge that holds
each to the RFC. It found ten faults of ours, in who gets the client's
connection IDs, which address a failed move goes back to, and when a
validation is given up, fixed
first, in a commit of their own. Reviewed three times by
Fable (`fable-step5e2-build-review.md`, `fable-step5e2-rereview.md`,
`fable-step5e2-review3.md`). A PATH_RESPONSE then came to go before
our own challenges (P15, the user's decision), which showed two more
faults, fixed with it. **Three more checks before step 6** (2026-12-28;
40df3c2 to 5401837): larger surveys of the stream and path comparisons,
hostile clients with an audit of the advisories for step 5
(`cve-audit-step5-2026-12-28.md`), and a review of the whole step. Then
Version Negotiation and Retry got a rate limit each (be10e66).

Step 3, in docs/quic-design.md from "Step 3: streams and flow control"
(decisions R1-R15 there; each part has a plan, an "As built" and
Fable's review):
- **3a, 3b-i, 3b-ii:** receiving, sending, and the control frames
  (MAX_*, *_BLOCKED, RESET_STREAM, STOP_SENDING) in the core
  (`Stream.hs`, `Connection.hs`).
- **3c:** stream lifetime: freeing, MAX_STREAMS, the application's
  `StreamRelease`; Fable's audit of 3c.
- **3d, the cross-checks:** 3d-i two shells over a harness that holds
  both directions to the limits each side sent; 3d-ii a stream
  differential against ngtcp2 (`test-ngtcp2/StreamDiff.hs`, random
  scenarios with nine numbered known differences, each from ngtcp2's
  source); 3d-iii runs 13-18 against aioquic over loopback UDP.
- **Fable's audit of all of 3d** (f78c7e3) and its review (aa60595).
  The user decided that a frame past both a final size and a window is
  FLOW_CONTROL_ERROR, for STREAM and RESET_STREAM alike (R6).

After the audit, CI and larger surveys (96,000 scenarios) found three
gaps in the stream differential's matchers, none a difference of ours;
each is closed and pinned by an expected-verdict test (55535ba, 30
tests). Nothing is resent yet: every test link is lossless, and loss is
witnessed (a run with a lost packet fails as "loss").

**Step 4 is done** (docs/quic-design.md, "Step 4: loss recovery",
planned in e4bc206 and reviewed twice by Fable). **Part 4a-i is built**
(2026-12-17): `Recovery.hs` (RTT, loss detection, the PTO, A.4-A.11
event for event), lost records in `spLost`, in-flight bookkeeping, the
PTO from the estimate everywhere; RFC 9002 Appendix A as an oracle in
the core's tests (`RecoveryModel.hs`, `RecoveryTests.hs`). Fable reviewed
the build (`~/src/quic-survey/fable-step4a-i-review.md`); its C1, C2 and
G1 were fixed. **Part 4a-ii is built** (2026-12-17): skipped packet
numbers from the shell's entropy (AWS-LC's `RAND_bytes`; the harness's
seeded), a PING after 19 ACK-only packets, Retry's reset with its round
trip (floored at 10 ms) as the initial RTT, replayed packets' arrival
time; and, from the interop runs, a PTO's probes owed while a datagram
is taken in wait for the Timeout after the entry. Fable reviewed it
(`fable-step4a-ii-review.md`, with a "C1 follow-up"). **Part 4a-iii is built** (2026-12-17):
RFC 9002 Appendix A beside each shell, fed by a test-only step observer
in the shell (`withStepObserver`, decided by the user) and compared
after every core step, in every harness test and every aioquic run;
with Fable's review (`fable-step4a-iii-review.md`), it also checks what
A does: the probes go, keys are discarded when RFC 9001 says, the
Deadline wakes the shell in time. **Part 4b-i is built** (2026-12-18):
retransmission from state (RFC 9000 Section 13.3): CRYPTO as a
`Stream.Send` per level (`cCrypto`), a lost packet's records owed again
from what is current (only the newest MAX_DATA, MAX_STREAM_DATA,
MAX_STREAMS and BLOCKED frames, each record carrying its value), lost
stream ranges sent before new data without spending credit, and a late
ACK clearing what was owed again. Fable reviewed the build
(`fable-step4b-i-review.md`); all taken, its E1 guard's mutant survived
(caught since 4d-iii). The full core mutant run, 543 of 543 caught.
**Part 4b-ii is built** (2026-12-18): a probe's content (new data,
else the oldest packet's records, taken and marked so its loss owes
nothing more, else a PING), the server's early resend on a duplicate
client Initial (once a connection, the oldest packet a level, as
ngtcp2 and haproxy, decided by the user after a survey), and `Probe n`/`ProbeAcked n`
(`CarriedPing n`, answered once by a newly acknowledged packet). The
interop driver's initial RTT is now 100 ms (decided by the user: aioquic
answers its first ClientHello slowly, and a probe carrying the
ClientHello made it declare loss). Fable reviewed the build
(`fable-step4b-ii-review.md`): no error; C1, C2, C4 fixed, C3 by the
survey. See each
part's "As built". **Part 4c is planned** (reviewed and re-reviewed by
Fable, decisions by the user 2026-12-19) **and 4c-i built**
(2026-12-19): NewReno (`Congestion.hs`), quinn's window rules, the
application-limited verdict, persistent congestion with s2n-quic's RTT
restart, `rAdvertised`, the oracle with Appendix B; Fable reviewed the
build (`fable-step4c-i-review.md`). **Part 4c-ii is built**
(2026-12-19): the pacer (quinn's bucket, its wait bounded by the
window's room) and, with pacing off or under 1 ms, a burst a step;
`csPacing`; Fable reviewed it (`fable-step4c-ii-review.md`). **Part
4c-iii is built** (2026-12-19): the count backstop at 20,000 packets in
flight, `csRecordCap` for tests. Part 4c is complete; its owed tests
are listed in one place under "Part 4c is complete" in the design note.
**Part 4d is planned** (2118179: reviewed, re-reviewed and checked a
third time by Fable; the user decided picoquic's time-limited loss
bursts and a completion bound with a throughput term, then its
tightening) **and 4d-i built** (2026-12-19, d5d4922): the harness's
event queue, with no behaviour change, proved by
`scripts/harness-trace` (six tests' delivery and packet-number traces
byte-identical before and after). **Part 4d-ii is built** (2026-12-22):
the seeded faults, a grid of 15 links by three scenarios, each run over
within its bound; replay a failure with `HYPERDRIVE_LINK_SEED`, run
random seeds with `HYPERDRIVE_LINK_RANDOM`. A random seed found a bug in
the core (probes owed went to -1 and the loss timer never fired again),
fixed; Fable reviewed the build (`fable-step4d-ii-review.md`). **Part
4d-iii is built** (2026-12-22), tests only: `LossCaseTests` (handshake
losses chosen by hand, 4c's owed shell tests), 3d-i's stream tests on a
lossy link, control frames lost by hand, and core tests for 4b-i's
surviving mutant and 4c-i's G4; Fable reviewed it
(`fable-step4d-iii-review.md`), all taken. **Part 4d-iv is
built** (2026-12-22): interop runs 19 to 22, a tenth of the datagrams
dropped each way, what was lost shown to be recovered; the ACK Delay
check on every stream run; our side now closes every stream run but
18. Fable reviewed it (`fable-step4d-iv-review.md`). The runs found a bug in the shell, fixed: an ACK sealed in the entry that
then drained was given to the caller to send. **Part 4d-v is built**
(2026-12-22), tests only: the ngtcp2 differential loses one packet on
each side by the packet threshold alone, and both send again just what
it carried; Fable reviewed it (`fable-step4d-v-review.md`), all taken.
That ends 4d. **Part 4e-i is built** (2026-12-23): path MTU probes, five
sizes to try, largest first, once the handshake is confirmed and 30
packet numbers used; a probe's loss is no sign of congestion. Off by
default (`csMaxDatagram` is 1200) until step 6; the shell tests run with
1472. Fable reviewed it (`fable-step4e-i-review.md`). **Part 4e-ii is
built** (2026-12-23): `SendFailed`, for a datagram the socket refused, and
the fall to 1200 when the path shrinks (three PTOs in a row, or four loss
events of large packets alone); 60 s later the search starts again.
Fable reviewed it (`fable-step4e-ii-review.md`). **Part 4e-iii is built**
(2026-12-23), tests only: the lossy link's MTU, the link cut to 1200 in a
transfer, interop run 23, and allocation (about 4% more a datagram at
1200 since 4d; 15% less an octet at 1472).
Fable reviewed it (`fable-step4e-iii-review.md`). **Part 4f-i is
built** (2026-12-23; docs/quic-design.md, "Plan: part 4f"), tests only:
ngtcp2 sends and our loss recovery and NewReno shadow it
(`test-ngtcp2/RecoveryDiff.hs`); ngtcp2's state is `RecoveryModel`'s with
ten numbered departures from RFC 9002, each shown to be needed, ours is
the model's with none, and both match figures worked by hand. No mistake
of ours was found. Fable reviewed it (`fable-step4f-i-review.md`), all
taken. **Part 4f-ii is built** (2026-12-24), tests only: random schedules
of the same comparison (40,000 surveyed, no disagreement, nothing to add
to the table), `NGTCP2_SURVEY` and `NGTCP2_WITHOUT` for them, and 66
mutants in `mutants-ngtcp2`, all caught. Fable reviewed it
(`fable-step4f-ii-review.md`), all taken.

**The full mutation run** was the weekly run of 2026-12-24 at eba8df0;
the mutants it found surviving have tests since df511ec and bdbafbe. The
full review's L3 (ACK ranges the peer has seen) is fixed in 0939e9b; L4,
L5 and L7 were left.

**Next, in order** (the plan is "Order of work" in docs/quic-design.md):
1. **Step 5: the endpoint** (routing, Version Negotiation, Retry,
   stateless reset, connection IDs, paths), in parts 5a to 5e, is done.
2. Now step 6, the UDP driver and interop runner, in parts 6a to 6g (the
   driver sets the don't-fragment bit, and only then does `csMaxDatagram`'s
   default become 1472), step 7
   HTTP/3 and QPACK (with the 3d audit's step 7 list: M4,
   unidirectional streams and a peer's stream count against a real
   peer), step 8 benchmarks against Kazu's stack and tokio-quiche.

**The CVE audit** (2026-12-23, docs/advisories.md) matched 960 published
advisories, in 85 classes, with our code. Its two gaps are fixed; what it
asks of steps 5, 6 and 7 is in "Order of work".

**Open, small:**
- A handshake failure of the interop suite, once in about 290 runs
  (part 3d-iii): probably the shell's ACK sent on draining, fixed in
  4d-iv, which failed runs 1 and 2 the same way; its output was not
  kept, so this is not certain.
- The CI log upload is untried until a run fails.
- Still owed: the test of the 20,000-packet tier; what change M1 of step
  4's review did to speed (a timing).

**Other candidates the user has been offered (2026-12-09):**
- Re-measure HTTP/1.1, HTTP/2 and TLS against warp: the last timings
  are from 2026-11-30, and about 20 commits since then added copies,
  holds and checks (timings: ask first).
- The open performance items below.
- The third blind review of `hyperdrive-semantics` (2026-12-17,
  30e3975) left notes open: C5 to C7, A1 to A12, G1 to G6, and whether
  the shared mapping meets RFC 9114's own `:authority`/`Host` and
  `:path` rules (`ThirdReviewTests.notes.md`'s table).

## The process that has worked

For each step: a plan section in the design note (checked against the
RFC text and, where useful, a narrow survey of other servers'
source in `~/src/quic-survey/`), **Fable reviews the plan**, the user
decides the open questions, then build with duvet citations, tests
(model-based where possible) and mutants for every check, **Fable
reviews the change**, fixes applied, commit when the user says, push
when the user says. Fable's reviews are kept in `~/src/quic-survey/`
(QUIC) or summarized in the note. Fable is run as an Agent with
`model: fable`; it must not edit, commit or push.

## The reviews of 2026-12-07 (both closed)

- **Coverage audit** (`docs/independent-review/coverage-2026-12-07.md`):
  decisions and survey results without a test or mutant. Its gaps were
  closed in 96adf0f, 66b6f87, d5439a1, 86a204a and the QUIC commits of
  12-08; P7, P8 and P10 were built in c83e5ad.
- **Space-leak review** (`docs/independent-review/space-leaks-2026-12-07.md`,
  L-1 to L-14): all fixed. L-8 to L-10 were found and tested by walking
  the heap (`Thunks.hs` in hyperdrive-quic's `test-model`, for its shell too, and hyperdrive-http2's
  tests, `thunkPaths`/`thunkPathsForcing`); L-11 (c5144fb) copies small
  HTTP/1.1 heads, trailers and body pieces out of large buffers, as
  HTTP/2 does (C3, L-13).

Decisions the user made during them, each recorded in its note:
- Host names: `HostNames` policy in `TargetContext`, underscores
  allowed in host names; field names with underscores dropped by
  default (`UnderscoreFields`), 400 on both protocols when refused.
- QUIC: Q13's windows in the core's defaults (idle 30 s, 1 MiB
  connection and bidi windows, 4 KiB uni, 100 bidi and 8 uni streams).
- The TLS handshake deadline counted from a clock read at accept
  (`serveConnectionTLS` takes the accept time; `Timer.deadlineFrom`).
- HTTP/2: small DATA held for the credit owed (`configHoldDelay`,
  200 ms; 0 never holds; C5). It ended the `prop_kinds` flake, a
  nuisance-budget false positive.

## Where things stand

**Packages** (all in `cabal.project` and the flake):
- `hyperdrive-abnf`: RFC 5234 ABNF parser/printer, quasiquoter,
  recognizer, generator of valid strings and near misses, the RFC
  9110/9112/3986 appendix grammars verbatim. Test oracle only, never
  cited for server MUSTs.
- `hyperdrive-semantics`: version-independent HTTP semantics (methods,
  fields, field syntax, status, URI subset, targets, SafePath,
  Request/Response, `ControlData` for HTTP/2 and /3 pseudo-headers,
  RFC 9651 structured fields).
- `hyperdrive-http1`: sans-IO HTTP/1.1 (docs/http1-core-design.md).
  Public sub-library `hyperdrive-http1:testing` (session generators,
  response reader, reference model).
- `hyperdrive-hpack-codec`: HPACK's integer and Huffman codecs, shared
  with QPACK (Q1).
- `hyperdrive-schedule`: the RFC 9218 scheduler (`Hyperdrive.Schedule`,
  `Hyperdrive.Priority`), shared by HTTP/2 and HTTP/3.
- `hyperdrive-http2`: HPACK, frames, the sans-IO HTTP/2 core
  (docs/http2-core-design.md, docs/priorities-design.md).
- `hyperdrive-http3`: QPACK without a dynamic table, HTTP/3's frames and error
  codes, and the sans-IO connection core (docs/quic-design.md, "Step 7", parts 7a and 7c).
- `hyperdrive-tls`: TLS over AWS-LC through a C shim (`cbits/hd_tls.c`,
  `cbits/hd_quic.c`), `Hyperdrive.TLS` and `Hyperdrive.TLS.QUIC`
  (docs/tls-design.md). OpenSSL 3.5 (T9) is postponed until after
  HTTP/3 (the user, 2026-11-30).
- `hyperdrive-quic`: the sans-IO QUIC core: codecs, keys, spaces,
  the connection's `step` through the handshake, key update, streams,
  flow control and closing (docs/quic-design.md,
  docs/quic-interface.hs, docs/quic-survey.md).
- `hyperdrive-quic-shell`: the IO shell around the core and TLS, a
  test-only UDP driver, a two-shell harness (`test/Harness.hs`), and
  interop runs against aioquic (`scripts/interop-aioquic`, flake check
  `interop-aioquic`).
- `hyperdrive-server`: the IO driver (docs/server-design.md,
  docs/http2-driver-design.md): thread per connection, HTTP/1.1, h2c,
  TLS with ALPN, `Hyperdrive.Server.HTTP2`, `Hyperdrive.Server.TLS`, and
  `Hyperdrive.Server.Handler`, what a handler does on HTTP/2 and will on HTTP/3.
- `bench/` (`hyperdrive-bench`): the same app on hyperdrive, warp and
  ntex, and `bench-driver` (in process). See docs/benchmarks.md, "How
  to measure".

**Outside checks:** h2spec 141/146 cleartext, 142/146 over TLS (the
rest expected, `scripts/h2spec-expected.txt`); tlsfuzzer
(`scripts/tlsfuzzer`, every failure listed with its reason); llhttp,
h11 and Go differentials for HTTP/1.1; nghttp2 for HPACK and frames;
ngtcp2 for the QUIC codecs, key derivation, the connection, its
streams, loss recovery, and paths and resets (flake checks `differential-ngtcp2` and
`differential-ngtcp2-tls`); aioquic for the QUIC handshake, closing,
key update, streams, Retry, connection IDs and addresses (runs 1-29). The differentials sit behind cabal flags and
their own nix shells (each script's header says how to run it).

**Performance** (docs/benchmarks.md has every timing and method):
HTTP/1.1 small requests level with warp on GHC 9.14 (ahead on 9.10);
HTTP/2 small requests 6-16x
warp's; over TLS, HTTP/1.1 about 2.8-2.9x warp-tls, handshakes
2.6-2.8x, h2 4.3-19x; ntex (Rust) 11-20% ahead of us on HTTP/1.1.
All measured before the reviews of 2026-12-07; see "Other candidates".
Open:
- HTTP/2 small requests 3.6-7% slower than before RFC 9218; the
  scheduler's extra 1.6 KB a small request; perhaps a cheaper path
  when all streams share one priority.
- About 60 µs more kernel time an upload over HTTP/2, unexplained.
- HTTP/2 m1 over TLS: 9.1 µs user against ~6.5 cleartext (AWS-LC's
  per-call machinery ~4k instructions, our transport ~2.3k).
- L-11's copy: allocation through the HTTP/1.1 core 3,566 -> 4,430
  octets a request with 16 pipelined (4,071 -> 4,151 alone); not timed.

## Later

- Speed experiments for a large gain (a loop per core, io_uring, ...):
  docs/benchmarks.md, "Experiments for later". Not soon (the user,
  2026-11-24).
- The HTTP Garden, and with it two refusals llhttp found (an empty
  `Content-Length` list element; framing fields in trailers).
- `sendfile` via Happstack's package (the user maintains it); more
  differential URI tests.
- A dispatcher for several sites on one host without nginx (the user,
  2026-11-25): one process owns :80/:443, reads the `Host` line or the
  ClientHello's SNI, and passes the socket with the octets read to the
  site's own hyperdrive process (`SCM_RIGHTS`). Needs a "serve this
  accepted socket, starting with these octets" entry point; sites
  answer 421 for authorities they don't serve; HTTP/3 sites advertise
  their own UDP port with `Alt-Svc`.
- After HTTP/3, each measured: the timer wheel, CUBIC, GSO/GRO and
  `recvmmsg`, sockets per core, QPACK's dynamic table, flow-control
  auto-tuning (docs/quic-design.md, "Order of work", item 9).

## Working agreements

- A separate commit per step; no AI attribution lines (no
  Co-Authored-By, no "Generated with"); confirm before pushing.
- Commit only when the user says so; representation, API and
  behaviour changes of the public types are the user's decision.
- Run long checks only when a change could affect them; say what was
  skipped. When starting a long run, give the wall-clock finish time.
- **Timings wait for the user's go-ahead** (they quiet the machine
  first); allocation counts are fine anytime. Judge performance
  changes by measurement, and revert ones that measure worse.
- Don't suggest stopping because of the hour; ask what's next.
- Copy RFC citations from the RFC text (grep
  `.duvet/specifications/`), never from memory.
- No placeholder hacks.
- On disagreements with other implementations, investigate what is
  actually correct rather than assume either side.
- Timing method that has worked: build the baseline in a worktree
  (`git worktree add /tmp/before <commit>`, `bench/local.project`),
  copy each `bench-driver`, and run `scripts/compare-builds
  base=... new=...` (5 rounds per kind, pinned to one core); report
  means and rounds won. Over sockets: `nix develop .#bench -c
  scripts/compare-servers base=... new=...`; HTTP/2: `scripts/compare-h2`.

## Decisions and what was ruled out

- Strict ByteString, no streaming library in the core: it belongs to
  the combinator layer and plain IO is fastest.
- Sans-IO protocol cores: testable without IO, the driver optimized
  separately.
- No dependency on Kazu's quic/http2/http3 packages: the aim is to beat
  them.
- Every HTTP/2 decision is made with HTTP/3 in mind; D4 option A (an
  owner thread per connection, a thread per handler); D3 TLS through
  our own C shim over AWS-LC.
- A check belongs to the layer that hands data to another system (RFC
  3986 7.3); see the table in docs/design-notes.md.
- `pathSegments` decodes faithfully, and `SafePath` makes file names.
  Dotfiles, UTF-8 and case policy go in the file server.
- `Host` and framing fields are never in a Request/Response.
- Bad field values are rejected, not repaired; userinfo is an error;
  ports above 65535 are rejected; duplicates are errors
  (`lookupSingleton`, `lookupParameter`).
- With an absolute-form target, a disagreeing `Host` is ignored (RFC
  9112 3.2.2 MUST), not rejected; it is still required, single, valid.
- Timeouts and graceful shutdown never use asynchronous exceptions;
  the shutdown grace period's end, the handler time limit and a dead
  HTTP/2 connection's handlers (after 5 s) do.
- RFC 952/1035/1123 aren't in duvet (it can't parse their headings);
  their quotes are plain comments.
- The old packages (`hyperdrive/`, `hyperdrive-core/`,
  `hyperdrive-parser-abnf/`, `attic/`, `experiments/`, `Test/`) are
  stale (GHC 8.4) and not in `cabal.project`.

## Lessons worth keeping

- `checkCoverage` only works at the top of a property; `once` runs at
  size 0 (use `resize`).
- RFC 9110 Appendix A has lists already expanded in the sender form;
  recipient-form tests must define `#` rules locally.
- A lazy value in long-lived state can chain every earlier state.
  `writeIORef ref st { .. }` stores a thunk even when every field is
  strict; use `$!`. A strict `Maybe T` field makes only the `Just`
  strict (`Just $!`). `Data.Sequence` is lazy in its elements.
- Selector thunks (`fst p` stored lazily) are removed by the GC once
  the pair is evaluated, so mutants for them are nondeterministic;
  omit them with a comment in the mutants file.
- A ByteString slice keeps its whole buffer alive. HTTP/2 (C3, L-13)
  and HTTP/1.1 (L-11) copy a slice under a quarter of its source.
  `B.concat` and `<>` return an argument unchanged when the others are
  empty, which a copy rule must allow for.
- GHC's timer manager and STM over shared `TVar`s were bottlenecks at
  hundreds of thousands of requests a second. `timeout` in a test can hold
  up its caller for half a second when other tests keep the CPUs busy: a
  test that measures time runs apart from those (`test/Main.hs`).
- Profiling builds distort small functions: use them for proportions.
- Allocation and time disagree often enough that both are needed.
  Allocation counts include pinned byte arrays. A scratch program
  timing allocation needs `-fno-full-laziness -fno-cse`, or GHC floats
  the work out of the loop. With both flags at `-O1`, GHC 9.14.1 can
  miscompile (Core Lint fails after "Float inwards"; at run time
  `internal error: stg_ap_pp_ret`): then use `-fno-full-laziness` alone.
  A program whose loop is the connection itself needs neither.
- Local loops in a function GHC inlines, or that capture a pointer,
  can become closures allocated on every call; fix with top-level
  loops taking everything as arguments. `-ddump-simpl` shows it.
- perf's percentages round small Haskell symbols to 0.00% and leave
  local labels unnamed: use `scripts/perf-summary`.
- `B.split` of an empty string is `[]`, not `[""]`.
- In Haskell strings, `"\x1Fb"` is one character; write `"\x1F\&b"`.
- Cabal does not rebuild for changed `-ddump-*` flags: delete the build
  directory.
- `duvet report --ci | tail -1` hides failures: check its exit status
  or grep for "could not find". Duvet only sees a `-- =` citation on
  its own line.
- Mutants are one `-` line and one `+` line; the `-` text, whitespace
  removed, must occur exactly once in the file, and a new line that
  contains an existing mutant's text makes that mutant STALE. After
  editing code, run `scripts/check-mutant-anchors` (every `*/mutants*`
  file, in seconds). It found two anchors stale since 6a74321, fixed
  and caught in this update's commit; a STALE mutant is silently not
  run.
- A differential's matcher tightened to stop hiding bugs can start
  rejecting real known differences: after tightening one, run a large
  survey (`scripts/stream-survey-replay 48000`), not only the 2,000 of
  one CI run.
- Haddock can deadlock (0% CPU) building a dependency; CI's watchdog
  (`ps` every 5 minutes) is what showed it.
- `scripts/mutation-test` runs every buildable test suite of a
  package; a suite behind a flag must say `buildable: False`.
- The server's tests read `test/data/*.pem` relative to the package:
  run `hyperdrive-server-tests` from `hyperdrive-server/`, or 15 TLS
  tests fail with "does not exist".
- In the HTTP/2 core tests, `serve` reports its own output as written;
  continue with `feedAll (c, [])` or `from (c, [])`.
- Tasty: `-p "/a/ || /b/"` selects either; two `-p` flags must both
  match.
- hyperdrive reads a head only when all of it has arrived, and llhttp
  refuses as soon as it can: a differential test compares only the
  requests both finish.
- A `timeout` around a blocking `recvFrom` can lose the datagram it
  has just taken from the kernel: put only the wait for readability
  under the timeout (the driver's `recvWithin`, 3d-iii).
- A differential's matcher of known differences can hide a bug: hold
  each to the narrowest condition, give each an expected-verdict test,
  and check with core mutants that the comparison (not only the unit
  tests) catches them. A random counterexample must print the whole
  scenario, not only the failing step, or it cannot be replayed.
- A difference explained by belief is not explained: replay it before
  dropping a matcher (the 3d audit's "seen once", which was known 4).
- Changing the QUIC shell harness's link (`Harness.hs`'s queue or
  `flushWith`): `nix develop -c scripts/harness-trace record A` on the
  commit before, `record B` after, `compare A B`. Datagram lengths are
  masked (the server's ECDSA signature varies by an octet a run); the
  order and every packet number must match. The hook is
  `HYPERDRIVE_TRACE`, inert when unset.
- Fable's reviews of the step 4 parts are in `~/src/quic-survey/`
  (`fable-step4*-review.md`, `-rereview.md`), the C3 survey of the early
  resend in `notes/step4b-ii-early-resend-survey.md`.
- The intermittent hang of hyperdrive-tls-tests (threads
  `BlockedOnBlackHole`) was a GHC 9.10 RTS bug; it does not happen on
  9.14.1, which the project uses since 271d0a7.

## Commands (from the repository root)

- `nix develop -c cabal test all --offline` runs the tests; `nix flake
  check` runs the tests and duvet's CI check.
- `nix develop -c duvet report --ci`; commit `.duvet/snapshot.txt` when
  coverage changes. `scripts/duvet-exceptions` and
  `scripts/duvet-quic-exceptions` regenerate exceptions; review the diff.
- `nix develop -c scripts/mutation-test [-j N] [--only File.hs]
  [--mutants FILE] [PACKAGE-DIR ...]`. New mutants go in
  `PKG/mutants-new` (`--mutants mutants-new`), then are appended to
  `PKG/mutants` once caught. `MUTATION_TEST_TIMEOUT` marks hung runs.
- A build at `-O0` goes in its own build directory:
  `--builddir=<dir> --disable-optimization`.
- Benchmarks: `nix develop .#bench -c scripts/bench`, `scripts/bench-cpu`,
  `scripts/compare-servers`, `scripts/compare-h2`, `scripts/compare-builds`;
  `scripts/h2-core-measure` (HTTP/2 core allocation and instructions,
  no quiet machine needed); `scripts/profile-h2`,
  `scripts/profile-servers`, `scripts/profile-socket`,
  `scripts/syscall-counts`, `scripts/ticky-thunks`.
- Conformance and differentials: `nix develop .#h2spec -c scripts/h2spec`
  (`TLS=1` for TLS); `nix develop .#tlsfuzzer -c scripts/tlsfuzzer`;
  `scripts/differential-llhttp`, `scripts/differential-nghttp2`,
  `scripts/differential-nghttp3`,
  `scripts/differential-ngtcp2`, `scripts/differential-http1`;
  `scripts/interop-aioquic [--mutants]`; the server against ngtcp2's client and
  h3spec: `nix develop .#interop-clients -c scripts/interop-clients [CASE ...]`; the quic-interop-runner:
  `nix develop .#interop-runner -c scripts/interop-runner [-c CLIENT] [-t CASE] ...` (9 minutes for
  all; 4.5 GB of images in `~/.cache/hyperdrive-interop`, which `--clean` removes); the C under sanitizers:
  `scripts/sanitize-c [--edges [ROUNDS [SEED]]]`; `scripts/harness-trace
  record DIR` / `compare A B` (the QUIC shell harness's order, before
  and after a change to it). `*_SURVEY=N` in front of a
  differential lists every kind of difference (the stream survey runs
  N/10 scenarios); `NGTCP2_STREAM_SCENARIO='Scenario {...}'
  scripts/differential-ngtcp2` replays one stream scenario step by
  step, and `NGTCP2_PATHS='[...]'` one schedule of a moving client;
  `scripts/stream-survey-replay N` (or `--from FILE`) surveys N
  stream scenarios and replays each unexplained one.
- `scripts/check-mutant-anchors [FILE ...]`: every mutant's anchor
  occurs exactly once (no build).
- `scripts/http2-core-repl [FILE.ghci]`: GHCi on the HTTP/2 core with
  StreamTests' harness in scope.
- The QUIC interface's checks are `InterfaceTests` in
  hyperdrive-quic-shell, and HTTP/3's the module of that name in hyperdrive-http3; the sketch type-checks with
  `nix develop -c ghc -fno-code docs/quic-interface.hs`.
- `HYPERDRIVE_UPDATE_EXPECTED=1 cabal test --test-options='-p /reviewed/'`
  (in `hyperdrive-semantics/`) rewrites the WPT expected differences.
- CI: `gh run list --branch rfc9110-core`, `gh run watch <id>`.
- If the `changeo` substituter is unreachable, add `--option
  substituters "https://cache.nixos.org https://cache.iog.io"`.

## Outside the repository

- `~/src/quic-survey/`: the QUIC survey (14 projects pinned, notes,
  `SYNTHESIS.md`), the requirement classification, and every Fable
  review of the QUIC plans.
- `~/.claude/settings.json` sets `"model": "claude-opus-5-6"`;
  `~/.emacs` has `C-c a f` for a Fable agent-shell session.
- No timing worktrees or build copies are left in `/tmp` (removed
  2026-12-09). `dist-ticky/` in the repository is a ticky
  build, ignored like the other `dist-*` directories.
- Disk: Nix copies only the tracked files (17 MB) of a git repository
  into `/nix/store`, but the whole directory, `dist-*` and all (over
  800 MB, again after every change), for a `path:` reference, for
  `builtins.getFlake` of a bare path, and for any directory without a
  `.git`. So use `.#…` or `builtins.getFlake "git+file://$PWD"`, and make
  copies to build in (reviews included) with `scripts/work-copy DIR`,
  not `cp` or `rsync --exclude .git`.
- The kernel profiling settings (`perf_event_paranoid` 1,
  `kptr_restrict` 0, `/sys/kernel/tracing` opened) may still be set
  from 2026-11-20; a reboot restores the defaults.
