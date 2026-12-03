<!-- Copied from ~/src/quic-survey/SYNTHESIS.md on 2026-12-02. Paths are relative to a directory of shallow clones at these tags:
     quiche 0.30.1 7ccccc7b7f4b https://github.com/cloudflare/quiche
     ngtcp2 v1.26.0 6a22a4d7a111 https://github.com/ngtcp2/ngtcp2
     nghttp3 v1.19.0 dc83309ca5fd https://github.com/ngtcp2/nghttp3
     picoquic v2026.12.01.b2d08c8 b2d08c8fa5d2 https://github.com/private-octopus/picoquic
     lsquic v4.12.1 09c914f499f7 https://github.com/litespeedtech/lsquic
     msquic v2.6.4 4504c5356494 https://github.com/microsoft/msquic
     haproxy v3.4.0 64a335366dc1 https://github.com/haproxy/haproxy
     quinn quinn-proto-0.11.19 8192ed399a26 https://github.com/quinn-rs/quinn
     h3 h3-v0.0.8 22c1aa3f44d1 https://github.com/hyperium/h3
     s2n-quic v1.92.0 d7b71409c3bb https://github.com/aws/s2n-quic
     neqo v0.36.0 e1666352c12a https://github.com/mozilla/neqo
     quic-go v0.66.0 d08d86670a1b https://github.com/quic-go/quic-go
     kazu-quic v0.3.27 c588a98bfdb1 https://github.com/kazu-yamamoto/quic
     kazu-http3 v0.1.12 db036ade07bc https://github.com/kazu-yamamoto/http3
     Regenerate the clones with `git clone --depth 1 --branch TAG URL NAME`. -->

# QUIC / HTTP/3 server survey: synthesis

Built from `notes/*.md` (one per implementation) and `notes/attacks.md`, at the
commits in `PINNED.txt`. Every value and citation is copied from the notes; the
only new material is in "Contradictions and doubtful claims", where cited lines
were opened in the source trees (read only; nothing built or run).

Conventions:
- **not found**: the note says it searched and did not find it.
- **—**: the note does not cover this point. Nothing was filled in from memory.
- **n/a**: not applicable (no HTTP/3 layer, or the feature is absent upstream).
- Column/row order everywhere: quiche, ngtcp2 (+nghttp3), picoquic, lsquic,
  msquic, haproxy, quinn (+hyperium h3), s2n-quic, neqo, quic-go, kazu
  (Kazu Yamamoto's `quic` + `http3`).
- quinn's abbreviations are expanded (`qp/` = `quinn/quinn-proto/src/`,
  `qu/` = `quinn/quinn/src/`, `udp/` = `quinn/quinn-udp/src/`, `h3/` =
  `h3/h3/src/`).
- Other notes cite some paths relative to a source root. Short paths in a
  row resolve against that implementation's roots:

| impl | roots for short paths |
|---|---|
| quiche | core `quiche/quiche/src/` (`lib.rs`, `cid.rs`, `path.rs`, `recovery/`, `h3/`, `stream/`); tokio-quiche `quiche/tokio-quiche/src/` (`router/` = `quic/router/`, `worker.rs` = `quic/io/worker.rs`, `gso.rs` = `quic/io/gso.rs`, `settings/`, `http3/`); apps `quiche/apps/src/` |
| ngtcp2 | `ngtcp2/lib/`, `ngtcp2/examples/` (`server.cc`, `server_base.h`, `shared.cc`, `util.cc`), `ngtcp2/crypto/`; nghttp3 `nghttp3/lib/`; `ngtcp2.h` = `ngtcp2/lib/includes/ngtcp2/ngtcp2.h` |
| picoquic | `picoquic/picoquic/`; `h3zero*` = `picoquic/picohttp/` |
| lsquic | `lsquic/src/liblsquic/`; `lsquic.h` = `lsquic/include/lsquic.h` |
| msquic | `msquic/src/core/`; `datapath_*` = `msquic/src/platform/` |
| haproxy | `haproxy/src/`, `haproxy/include/haproxy/` |
| s2n-quic | transport `s2n-quic/quic/s2n-quic-transport/src/`, core `s2n-quic/quic/s2n-quic-core/src/`, platform `s2n-quic/quic/s2n-quic-platform/src/`, provider `s2n-quic/quic/s2n-quic/src/provider/` |
| neqo | `neqo/neqo-transport/src/` unless prefixed (`neqo-http3/`, `neqo-qpack/`, `neqo-bin/`, `neqo-udp/`) |
| quic-go | `quic-go/` |
| kazu | `kazu-quic/Network/QUIC/`; HTTP/3 files under `kazu-http3/Network/` |

Library vs. driver defaults differ for several stacks (quiche core vs
tokio-quiche/apps; ngtcp2 lib vs example server; picoquic library vs config;
neqo library vs neqo-bin). Tables say which one a value is.

---

# A. Architecture and I/O

## Q1. Threading and packet routing

| impl | model | sockets / kernel steering | CID → connection lookup | fit to "one owner per connection" |
|---|---|---|---|---|
| quiche | core: no threads. tokio-quiche: one router task per socket; one `IoWorker` task per connection owns the `Connection` (`worker.rs:394-565`) | SO_REUSEPORT/BPF: not found; several sockets accepted, steering left to caller (`quiche/tokio-quiche/src/lib.rs:172-185`) | `BTreeMap<CidOwned, mpsc::Sender>` (`quic/connection/map.rs:94-128`); per-conn queue 2048, `try_send`, **dropped when full** (`router/mod.rs:256-271`; `worker.rs:73`) | exact match (tokio-quiche) |
| ngtcp2 | lib: no threads; example: single-thread libev (`server.cc:3278`) | one socket per address, SO_REUSEADDR (`server.cc:1430-1460`); REUSEPORT/BPF not found | `handlers_.find(dcid_key)` (`server.cc:1764-1766`) | `ngtcp2_conn` is a plain object; maps directly |
| picoquic | one network thread per `picoquic_quic_t` context, API not thread-safe (`picoquic/doc/parallel.md:3,118`) | `SO_REUSEPORT` with `is_port_shared` (`sockloop.c:693-698`); CID/eBPF steering "not yet implemented" (`doc/parallel.md:312`) | siphash tables with random seed (`quicctx.c:741-750`, `:294,322-323,354-355,774`) | one thread owns many connections |
| lsquic | one engine, one thread, no locks (`lsquic_engine.c:146-158`) | none in library; not found | `conns_hash`, seeded `RAND_bytes` (`lsquic_engine.c:245`, `:737-739`) | engine owns all its connections; one engine per thread/process needed |
| msquic | worker thread per processor (`msquic/docs/Execution.md:77-79`) | one socket per CPU + `SO_REUSEPORT` (`datapath_epoll.c:1087-1090`, `:722-748`), CBPF `cpu % n` (`datapath_linux.c:195-237`) | hash partitioned by 2-byte partition ID in the CID, RW lock per partition (`lookup.c:17-22`, `:336-391`); long headers by remote addr + client SCID (`binding.c:1525-1531`) | ops queued to a connection, drained serially by one worker (`connection.c:10-19`); app callbacks inline on that worker (`Execution.md:59-62`) |
| haproxy | per-thread event loop; connection owned by one thread (`quic_conn.c:1344-1361`; assert `quic_rx.c:2481-2483`) | `shards` sockets with `SO_REUSEPORT` (`sock_inet.c:393-398`); BPF not found; **connected UDP socket per connection, default on** (`cfgparse-quic.c:38`; `quic_sock.c:906-982`) | global CID table, 256 rwlock ebtrees, entry holds owner tid; datagram copied to owner's mpring (`quic_cid.c:16-40`, `:340-391`; `quic_sock.c:400-431`) | owner is a shared worker thread |
| quinn | one `EndpointDriver` task per socket; one `ConnectionDriver` task per connection (`quinn/quinn/src/endpoint.rs:152-160`; `quinn/quinn/src/connection.rs:65-73`) | one socket per Endpoint; SO_REUSEPORT/BPF: not found | SipHash map for initial DCIDs, FxHashMap for local CIDs (`quinn/quinn-proto/src/endpoint.rs:991-1021`); forwarded over **unbounded** mpsc (`quinn/quinn/src/endpoint.rs:823-832`, `:601-628`) | very close (one owner task per conn + one dispatcher) |
| s2n-quic | RX/TX tasks with rings; **one EventLoop task owns the endpoint and all connections** (`s2n-quic-platform/src/io/tokio.rs:207-329`) | `with_reuse_port()` (`io/tokio/builder.rs:241-248`); XDP/BPF modules exist, not examined | SipHash-1-3 `ConnectionIdMapper` (`connection/connection_id_mapper.rs:44-56`) | endpoint owns all; a panic is endpoint-wide |
| neqo | neqo-bin: one thread, `current_thread` tokio (`neqo-bin/src/bin/server.rs:10`) | one socket per address; REUSEPORT/BPF: none found | **linear scan of a Vec** (`server.rs:457-464`); output polls every connection (`server.rs:552-574`) | `Connection` is self-contained; `Server` demux is not suited |
| quic-go | one reader goroutine per socket (`transport.go:427-434`); goroutine per connection + send goroutine (`connection.go:572-755`, `:586-590`) | SO_REUSEPORT/BPF: not found | `map[ConnectionID]` under `sync.Mutex` (`transport.go:148`, `:805-829`); per-conn ring of 256 (`received_packet_queue.go:37-54`) | one owner goroutine; app calls take mutexes (`framer.go:62-63`) |
| kazu | dispatcher thread per socket (`Server/Reader.hs:299-307`); ~9 threads per connection (`Server/Run.hs:271-313`; `Connection/Misc.hs:389-433`) | `SO_REUSEPORT` deliberately not set on Linux (`Socket.hs:37-68`); no BPF | `IORef (Map CID Connection)` (`Server/Reader.hs:75,179-195`); STM `TQueue` per conn, 4096 packets, 64 MiB server-wide `TVar` budget (`Types/Queue.hs:24-32,41-68`) | none: state split over ~70 IORef/TVar fields mutated by several threads (`Connection/Types.hs:275-387`) |

Pattern: Nobody steers by CID in the kernel. Only msquic steers at all (per-CPU
REUSEPORT + CBPF, then a partition ID in the CID). Per-connection ownership
exists in tokio-quiche, quinn and quic-go (a task or goroutine per connection
behind a per-socket dispatcher). Of these, only tokio-quiche bounds the dispatcher→connection
queue and drops on overflow; quinn's channel is unbounded. picoquic, lsquic,
s2n-quic and neqo put all connections under one thread per engine. haproxy
uses a connected socket per connection.

## Q2. Sans-IO core

| impl | sans-IO? | time injected? | API shape (server) |
|---|---|---|---|
| quiche | yes for I/O | **no**: `Instant::now()` inside (`lib.rs:3059`, `:4015`, `:7241`) | `accept`, `recv(buf, RecvInfo)`, `send`/`send_on_path` → one datagram, `timeout`/`on_timeout` (`lib.rs:1690`, `:2916-2996`, `:4003-4146`, `:7187-7240`) |
| ngtcp2 | yes | yes | `ngtcp2_accept`, `ngtcp2_conn_read_pkt(…, ts)`, `writev_stream`/`write_aggregate_pkt2`, `get_expiry2`/`handle_expiry` (`ngtcp2.h:4229`, `:4293`, `:4760`, `:4793`); callbacks for crypto/CIDs/streams |
| picoquic | yes | yes (µs; can be simulated, `quicctx.c:677,697`) | `picoquic_incoming_packet_ex(…, current_time)` (`packet.c:2455`), `picoquic_prepare_next_packet_ex` (`sender.c:3935`), `picoquic_get_next_wake_delay` (`quicctx.c:1637,1659`) |
| lsquic | mostly | **no**: `lsquic_time_now()` (`lsquic_util.c:72-80`), also in flow control (`lsquic_sfcw.c:104`) | `lsquic_engine_packet_in`, `process_conns`, `earliest_adv_tick`; output via `ea_packets_out` callback (`lsquic.h:1301-1329`, `:1619-1630`) |
| msquic | **no** | no | core calls datapath to send (`binding.c:1855`; `packet_builder.c:271-272`); owns threads and timers |
| haproxy | **no** | no | `quic_dgram_parse` (`quic_rx.c:2411`); `qc_send` calls `sendmsg` (`quic_tx.c:892`) |
| quinn | yes ("performs no I/O whatsoever", `quinn/quinn-proto/src/endpoint.rs:41-44`) | yes | `Endpoint::handle(now, …) -> DatagramEvent`; `Incoming` accept/refuse/retry/ignore; `Connection::handle_event/handle_timeout/poll_transmit/poll_timeout/poll` (`quinn/quinn-proto/src/connection/mod.rs:101-132`); seeded RNG (`quinn/quinn-proto/src/endpoint.rs:827-828`) |
| s2n-quic | partly | generic clock | no public feed-datagram API; endpoint pulls RX rings and pushes TX rings (`endpoint/stateless_reset.rs:56-62`) |
| neqo | yes | yes | `Connection::process(Option<Datagram>, now) -> Output{None, Datagram, Callback}` (`connection/mod.rs:1312-1320`, `:105-113`); `process_multiple` returns GSO batch |
| quic-go | no overall; inner components yes | inner components take `now` | `SentPacketHandler`, `SendAlgorithm`, `packetPacker` (`internal/ackhandler/sent_packet_handler.go:288,422,1003,1118`) |
| kazu | **no** | no | threads + STM; seams are `Send`/`Recv` closures and `Hooks` (`Connection/Types.hs:282-283`; `Config.hs:30-42`) |

Pattern: ngtcp2, picoquic, quinn and neqo are sans-IO with time passed in.
quiche and lsquic are sans-IO for I/O but read the clock themselves. msquic,
haproxy, quic-go and kazu are not sans-IO, and s2n-quic is in between. The
three with the best deterministic test harnesses (picoquic, quinn, neqo) are
all in the time-injected group.

## Q3. UDP syscalls and socket options (server driver as shipped)

| impl | receive | send | GSO | GRO | ECN | pacing | PKTINFO / dual-stack | DF |
|---|---|---|---|---|---|---|---|---|
| quiche (tokio-quiche) | `recvmsg`, 1 per call (`router/mod.rs:473-483`); mmsg exists but unused (`quiche/datagram-socket/src/mmsg.rs:33-35`) | `sendmsg` (`gso.rs:121-195`) | on, ≤64 segs / 65507 B (`gso.rs:52`, `:77`) | on (`socket/capabilities.rs:222-227`) | **never sent** (`lib.rs:4676`) | core CUBIC does not pace (`recovery/congestion/recovery.rs:668-670`); tokio-quiche `enable_pacing` false (`settings/quic.rs:229-233`) | only with FREEBIND/TRANSPARENT (`capabilities.rs:291-302`) | `PMTUDISC_PROBE` (`capabilities.rs:271-289`) |
| ngtcp2 (example) | `recvmsg`, ≤64 per event (`shared.h:104`; `server.cc:1653-1662`); mmsg not found | `sendmsg` | on (`server.cc:2302-2312`) | on (`shared.cc:152-159`) | on; lib runs §13.4 validation (`shared.cc:92-98`; `ngtcp2_conn.c:1045-1110`) | internal pacer; SO_TXTIME not found (`ngtcp2_conn.c:11646`) | on (`server.cc:1441-1455`) | `PMTUDISC_PROBE` (`shared.cc:105-127`) |
| picoquic (sockloop) | `recvmmsg` 32 × 1536 B (`sockloop.c:400-421,487-552`) | `sendmsg` only; no sendmmsg (`sockloop.c:2853,2888`) | on if compiled (`sockloop.c:146-150`) | not found | on, mark from CC (`sockloop.c:2938`; `picosocks.c:164-238`) | internal; SO_TXTIME not found | on; V6ONLY, separate v4/v6 sockets (`picosocks.c:77-110`) | `PMTUDISC_PROBE` (`picosocks.c:249-266`) |
| lsquic | library: none; example `recvmsg` or `recvmmsg -j` (`bin/test_common.c:581`, `:714`) | example `sendmsg` or `sendmmsg -g` (`:1780`, `:1588`); out batch 32, 4..1024 adaptive (`lsquic_engine.c:104-108`) | not found | not found | **off** (`lsquic.h:408`) | internal, on, 10-token burst (`lsquic.h:388`; `lsquic_pacer.c:32`) | example: PKTINFO (`test_common.c:944-975`) | example `PMTUDISC_PROBE` (`test_common.c:1025-1054`) |
| msquic | `recvmmsg`: ≈53 msgs, or 1 × 64 KiB with GRO (`datapath_epoll.c:1794,1869-1875`; `datapath_linux.h:32`) | `sendmsg`+GSO, else `sendmmsg` (`datapath_epoll.c:2293-2398`) | on (probed, `datapath_linux.c:148-153`) | on (`datapath_epoll.c:675-693`) | receive on; **sending ECT off** (`quicdef.h:540`) | internal, on; skipped RTT < 1 ms (`quicdef.h:406-416`) | AF_INET6 `V6ONLY=0` + PKTINFO (`datapath_epoll.c:476-494`, `:570-588`) | `PMTUDISC_PROBE` + `IPV6_DONTFRAG` (`datapath_epoll.c:498-558`) |
| haproxy | `recvmsg`, 1 (`quic_sock.c:335`); mmsg not found | `sendmsg` (`quic_sock.c:781`) | on, ≤52 dgrams (`cfgparse-quic.c:37`; `quic_tx-t.h:8-17`) | not found | not found; ACK_ECN counts ignored (`quic_rx.c:904-905`) | internal, on (`quic_pacing.c:20-58`) | PKTINFO (`proto_quic.c:479-487`); generic V6ONLY (`sock_inet.c:438-448`) | not found |
| quinn (quinn-udp) | `recvmmsg` 32 (`quinn/quinn-udp/src/unix.rs:465-485`, `:806`) | `sendmsg` per Transmit; no sendmmsg (`quinn/quinn-udp/src/unix.rs:299-333`) | on, 64 segs; quinn caps 10 per transmit (`quinn/quinn-udp/src/unix.rs:824-856`; `quinn/quinn/src/connection.rs:1029-1032`) | on, 64 (`quinn/quinn-udp/src/unix.rs:1010-1027`) | on, ECT(0) with validation (`quinn/quinn-proto/src/connection/paths.rs:73`; `quinn/quinn-proto/src/connection/mod.rs:1563-1578`) | internal token bucket; SO_TXTIME not found | on (`quinn/quinn-udp/src/unix.rs:141,176`) | `PMTUDISC_PROBE` + `IPV6_DONTFRAG` (`quinn/quinn-udp/src/unix.rs:133-183`) |
| s2n-quic | `recvmmsg` if detected (`io/tokio/task.rs:11-16`); RX ring 8 MiB / payload (`tokio.rs:198-205`) | `sendmmsg` if detected | on, 10 default, max 64 (`features/gso.rs:86-97`) | on (`tokio.rs:156-161`) | on (`tokio.rs:172-184`) | internal; SO_TXTIME not found | `configure_pktinfo` (`tokio.rs:170`) | `PMTUDISC_PROBE` (`syscall.rs:130-172`) |
| neqo | via quinn-udp; Linux 1 × 64 KiB buffer relying on GRO (`neqo-udp/src/lib.rs:31-49`) | quinn-udp `try_send` | on (`neqo-udp/src/lib.rs:69`) | relied on (`neqo-udp/src/lib.rs:31-49`) | both directions (`neqo-udp/src/lib.rs:67`, `:205`) | internal; SO_TXTIME not found | **not used** for replies (`neqo-udp/src/lib.rs:70`, `:202-206`) | whatever quinn-udp sets; nothing in neqo |
| quic-go | `recvmmsg` batch 8, 1452-B buffers (`internal/udp/conn_linux.go:27`; `internal/udp/conn_oob.go:142-159`) | `sendmsg`; no sendmmsg (`conn_oob.go:226-249`) | on Linux ≥5, 20 KiB buffer (`conn_linux.go:72-90`; `internal/protocol/protocol.go:115`) | not found | on Linux ≥5 (`conn_linux.go:128`) | internal; SO_TXTIME not found | only if bound to unspecified addr (`conn_oob.go:65-79`) | `PMTUDISC_PROBE` (`conn_linux.go:163-186`) |
| kazu | `recvFromWith sock 2048`, one per datagram (`Server/Reader.hs:328`) | `sendTo` per datagram (`Server/Run.hs:355-358`; `Sender.hs:55-59`) | not found | not found | not found (`Packet/Frame.hs:267-277`) | **no pacer**: not found | two sockets, not PKTINFO (`Config.hs:262`; `Socket.hs:60-72`) | not found |

Pattern: GSO is on by default in 9 of 11 (not lsquic, not kazu). GRO is on in
6 (quiche/tokio-quiche, ngtcp2 example, msquic, quinn, s2n-quic, neqo).
Everyone with DF uses `IP_PMTUDISC_PROBE`. Nobody uses SO_TXTIME by default
(only quiche's drivers support it). Receive batches range from 1 (quiche,
haproxy, kazu) to ≈53 (msquic). ECN sending is off or absent in quiche,
lsquic, msquic, haproxy and kazu.

## Q4. Timers

| impl | per-connection | across connections | granularity |
|---|---|---|---|
| quiche | one deadline; **no delayed-ACK timer** (`lib.rs:7187-7217`) | tokio-quiche: one `sleep` per IoWorker (`worker.rs:398-401`); apps: O(n) scan (`quiche-server.rs:185-189`) | 1 ms (`recovery/mod.rs:87`) |
| ngtcp2 | one expiry = min of 8 timers (`ngtcp2_conn.c:11638-11646`) | example: libev timer per handler (`server.cc:354`) | 1 ms (`ngtcp2_rcvry.h:38`) |
| picoquic | `next_wake_time` per conn | red-black tree by wake time + ready list (`quicctx.c:1514-1635`) | 1 ms (`picoquic_internal.h:65`) |
| lsquic | fixed alarm array, linear scan (`lsquic_alarmset.c:84-104`) | binary min-heap (`lsquic_attq.c:3-8`) | pacer 1000 µs (`lsquic.h:391`) |
| msquic | 7 timer types (`operation.h:191-203`) | **timer wheel** per worker (`timer_wheel.c:9-40`) | platform resolution + 1 ms (`library.c:501`) |
| haproxy | two tasks per conn (`quic_conn.c:1663-1683`, `:1687-1752`) | per-thread ebtree | 1 ms (`quic_loss-t.h:33`) |
| quinn | 9-slot `TimerTable`, linear min (`quinn/quinn-proto/src/connection/timer.rs:3-60`) | tokio timer per connection task (`quinn/quinn/src/connection.rs:1186-1227`) | 1 ms (`quinn/quinn-proto/src/lib.rs:334`) |
| s2n-quic | aggregated `timers` | intrusive RB-tree by expiry (`connection/connection_container.rs:62-64`, `:375`, `:393`); one Sleep per endpoint, rounded to ms (`io/tokio/clock.rs:55-111`) | 1 ms (`recovery/rtt_estimator.rs:26`) |
| neqo | min over a small vector (`connection/mod.rs:1173-1246`) | Server: full scan (`server.rs:559-573`) | 1 ms (`rtt.rs:25`) |
| quic-go | one `time.Timer`, min of 5 deadlines (`connection.go:578`, `:867-909`) | Go runtime heap | 1 ms (`internal/protocol/params.go:118-120`) |
| kazu | GHC `registerTimeout` per loss timer, 10 ms re-arm debounce (`Recovery/Timer.hs:116-140`); `registerDelay` per receive wait (`Receiver.hs:105-128`) | GHC TimerManager | **10 ms timer, 20 ms kGranularity** (`Recovery/Constants.hs:8-24`) |

Pattern: The consensus is one deadline per connection and 1 ms granularity.
Cross-connection structures vary: heap, RB-tree, wheel (msquic only) or the
runtime's timer. kazu is the outlier with 10/20 ms.

## Q5. Building outgoing packets

| impl | coalescing | Initial padding | per-wakeup / burst bound |
|---|---|---|---|
| quiche | Initial→Handshake→1-RTT; nothing after 1-RTT (`lib.rs:4077-4118`) | any datagram with an Initial → 1200 (`lib.rs:4126-4134`) | tokio-quiche: GSO ≤64 segs or 65507 B; drain incoming every 128 sent (`worker.rs:77`; `gso.rs:52,77`); legacy CC capped at `send_quantum` = IW (`recovery/congestion/mod.rs:159`) |
| ngtcp2 | yes (`ngtcp2_conn.h:101-117`) | — | GSO buffer ≤ `send_quantum` = max(min(64 KiB, 1 ms at pacing rate), 10 MTU) (`ngtcp2_cc.c:60-84`) |
| picoquic | yes while ≥256 B remain (`sender.c:3710`) | 1200 (`sender.c:3779-3795`) | recv ≤32, send ≤10 calls per loop (`picoquic_packet_loop.h:35,37`) |
| lsquic | Initial/HS/0-RTT (`lsquic_engine.c:2884-2899`) | datagram padded to 1200 (`lsquic_mini_conn_ietf.c:940-974`) | per-conn quota: not found; cwnd, pacer, batch size |
| msquic | yes; new datagram if <64 B left (`packet_builder.c:226-248`) | to path MTU or amplification allowance (`packet_builder.c:330-347`); Initial ≥1240 (`quicdef.h:282`) | soft 40 datagrams per flush (`quicdef.h:195-199`) |
| haproxy | yes (`quic_tx.c:612-876`) | 1200 if ack-eliciting Initial (`quic_tx.c:699-726`) | ≤52 GSO dgrams; pacer credit ≥2 (`quic_tx.c:828-840`; `quic_pacing.c:27-51`) |
| quinn | yes; stops after short header (`quinn/quinn-proto/src/connection/mod.rs:530-916`, `:788`) | ack-eliciting server Initial to `min_mtu` (`quinn/quinn-proto/src/connection/mod.rs:791-792`) | 20 datagrams per wake; 10 per transmit (`quinn/quinn/src/connection.rs:1081-1087`, `:1343`, `:1350`) |
| s2n-quic | yes (`connection/transmission.rs:160-215`) | padded datagram | 10 datagrams per wake (`transmission.rs:152-153`; `recovery/mod.rs:41`) |
| neqo | yes (`connection/mod.rs:2816-2818`) | — | `max_datagrams` per batch; one connection's batch per Server call (`server.rs:565`) |
| quic-go | yes if >128 B remain (`packet_packer.go:382`, `:412`) | **only ack-eliciting** Initials (`packet_packer.go:334-344`) | stop on 8-slot send queue, pacer, or pending receives (`connection.go:2695-2713`); ≤32 rx per loop (`connection.go:1015-1053`) |
| kazu | handshake CRYPTO of several levels, ≤1024 B (`Sender.hs:261-314,541-582`) | last packet padded (`Sender.hs:166-200`) | none (`Sender.hs:363-387`); stream payload ≤1040 B/packet (`Sender.hs:586-590`) |

Pattern: Everyone coalesces long-header packets. Padding is either
unconditional (quiche, picoquic, lsquic, msquic) or only for ack-eliciting
Initials (haproxy, quinn, quic-go). Burst bounds range from 10 datagrams
(s2n-quic, picoquic send calls) to 40-64. kazu has no bound.

---

# B. Connection IDs, routing, stateless operation

## Q6. Connection IDs

| impl | length (server default) | generation | QUIC-LB | `active_connection_id_limit` offered | CIDs issued | peer CIDs held | pending RETIRE cap |
|---|---|---|---|---|---|---|---|
| quiche | app-chosen; tokio-quiche 20 (`quic/connection/id.rs:50-63`) | random; pluggable trait (`id.rs:33-48`); apps first SCID = HMAC(key, ODCID) (`quiche-server.rs:167-169`) | not found | **2** (`transport_params.rs:213`) | min(peer, local) − active = 1 extra (`lib.rs:7527-7534`) | local limit, ≥2 (`cid.rs:270-273`, `:296-304`) | 3 × limit (`cid.rs:43`, `:306-315`) |
| ngtcp2 | example 18 (`server.cc:62`) | random | not found | lib 2, example 7 (`ngtcp2.h:1294`; `server.cc:834`); local capped at 8 | min(8, peer) − in flight (`ngtcp2_conn.h:85`; `ngtcp2_conn.c:3326-3346`) | unused 8, bound 4 (`ngtcp2_dcidtr.h:41-49`) | retired 2 (`ngtcp2_dcidtr.h:41-49`) |
| picoquic | 8 (`quicctx.c:698`) | random + optional rewrite callback (`quicctx.c:1736-1755`) | **yes** (`picoquic_lb.h`; `sockloop.c:3786-3798`) | 8 (`quicctx.c:1451`) | < peer limit, ≤8, while <8 retired (`sender.c:2319-2322`) | ≤ limit + retired, ≤ 2×limit (`quicctx.c:3331-3333`) | local retired 8 (`picoquic_internal.h:110`) |
| lsquic | 8 (`lsquic.h:394`) | `RAND_bytes`; `ea_generate_scid` (`lsquic_conn.c:252-257`) | not found | 8 (`lsquic_enc_sess_ietf.c:633`) | min(peer, 8), **≤60/min** (`lsquic_full_conn_ietf.c:2182-2226`) | 8 (`lsquic_full_conn_ietf.c:6407-6413`) | 24 then abort (`:2300-2305`) |
| msquic | 9; 14 with LB (`library.h:467-512`) | [ServerID][PartitionID 2 B][random], plaintext | not found | 4 (`connection.c:2384`) | min(4, peer) (`connection.c:113`, `:3016-3020`) | 4 (`connection.c:5187-5198`) | 32 local / 32 remote, silent abort (`connection.c:1002`, `:1068`) |
| haproxy | 8 (`quic_conn-t.h:59-62`) | first = XXH64(ODCID ‖ addr ‖ seed) (`quic_cid.c:57-117`); then `RAND_bytes` | hook only, NULL by default (`quic_cid.c:188-209`) | 8 (`quic_tp.c:105`) | 4 total (`quic_conn.c:480-525`) | **none stored** (NEW_CONNECTION_ID ignored, `quic_rx.c:1060-1062`) | n/a (RETIRE replaced 1:1, `quic_rx.c:1063-1119`) |
| quinn | 8 (`quinn/quinn-proto/src/cid_generator.rs:95-168`) | 3 random + 5 B keyed FxHash (spoofable check) | not shipped (`quinn/quinn-proto/src/config/mod.rs:69-76`) | 5 (`quinn/quinn-proto/src/transport_parameters.rs:164-169`) | min(peer, 8) (`quinn/quinn-proto/src/lib.rs:327`) | 5 (`quinn/quinn-proto/src/cid_queue.rs:125`) | 50 (`quinn/quinn-proto/src/connection/spaces.rs:342-353`, `:380`) |
| s2n-quic | **16** (`provider/connection_id.rs:51-69`) | random; generator sees remote addr | not found | 3 (`endpoint/initial.rs:212-223`) | min(3, peer) (`connection/local_id_registry.rs:35`, `:321-328`) | 3 (`connection/peer_id_registry.rs:611`) | 6 (`peer_id_registry.rs:52`) |
| neqo | neqo-bin 10 (`neqo-bin/src/server/mod.rs:598`) | random, "No effort is made to prevent collisions" (`cid.rs:204-234`) | not found | 8 (`cid.rs:451`) | min(8, peer), after handshake (`cid.rs:556-560`) | <8 (`connection/mod.rs:3527-3541`) | 16 (`cid.rs:451-456`) |
| quic-go | **4** (`internal/protocol/params.go:101-103`) | `crypto/rand` (`internal/protocol/connection_id.go:45-50`); pluggable | not found | 4 (`connection.go:349-354`) | min(peer, 6) (`conn_id_generator.go:76-92`) | <4 (`conn_id_manager.go:65-77`) | via 16384 control-frame cap (`framer.go:16-19`) |
| kazu | 8 (`Types/CID.hs:42-62`) | **`System.Random` (not a CSPRNG)** (`Utils.hs:43-47`) | not found | 5 (`Parameters.hs:354`) | 1 after handshake, more on demand (`Server/Run.hs:435-448`) | 5 (`Receiver.hs:896-901`) | 16384 control-frame cap + 32/s path/CID frames (`Connection/RateControl.hs:51-67`) |

Pattern: Server CIDs are 4-20 bytes, and 8 is the mode (picoquic, lsquic,
haproxy, quinn, kazu). Offered `active_connection_id_limit` runs from 2
(quiche) to 8, mostly 4-8. Only picoquic implements QUIC-LB, and only msquic
encodes routing data by default. Every stack except haproxy (which stores no
peer CIDs) caps the RETIRE backlog, at 2-50 entries or via a generic control
cap. kazu's non-cryptographic CID RNG is the outlier.

## Q7. Stateless reset

| impl | sent by default? | token derivation | trigger minimum | reset size | rate limit |
|---|---|---|---|---|---|
| quiche | **never** (core; tokio-quiche `worker.rs:365-366`) | random per CID | n/a | n/a | n/a |
| ngtcp2 | yes (example) | HKDF-SHA256(static secret, salt = CID, "stateless_reset") (`crypto/shared.c:932-946`) | ≥ 18 + 21 B (`server.cc:1776-1779`) | smaller than trigger if ≤43 B, else fixed (`server.cc:2079-2091`) | token bucket 100, +1/s (`server_base.h:185`; `server.cc:2054-2060`) |
| picoquic | yes | SHA-256(seed ‖ CID struct)[..16], plain hash (`tls_api.c:3261-3287`) | >39 B, ≤1536 B (`picoquic.h:152-154`) | ≥1 B shorter (`packet.c:1118-1124`) | 1 per 100 ms per context (`picoquic_internal.h:90`) |
| lsquic | **off** (`lsquic.h:366-370`) | HKDF-Expand(PRK, info = CID) (`lsquic_tokgen.c:103-105`, `:210-223`) | >21 B | random 21..min(61, in − 1) (`lsquic_pr_queue.c:281-301`) | 1 queued per DCID; queue 10000 / 1024 (`lsquic_pr_queue.c:314-319`) |
| msquic | yes | HMAC-SHA256(key, CID)[..16] per partition (`library.c:2858-2882`) | >21 B (`binding.c:1174-1177`) | 41 + 0..7 B, < trigger (`binding.c:956-1000`) | 1 per remote addr per 100 ms; 100/binding; 16/worker; none when overloaded (`binding.c:687-745`; `worker.c:418-430`) |
| haproxy | yes, also for long-header non-Initial (`quic_rx.c:1898-1905`) | HKDF-SHA256(cluster_secret, salt = CID, "stateless token") (`quic_conn.c:412-431`) | >21 B (`quic_conn-t.h:184`) | 1 B shorter if ≤43, else 21 (`quic_tx.c:1200-1267`) | not found |
| quinn | yes | HMAC-SHA256(random per-process key, CID)[..16] (`quinn/quinn-proto/src/token.rs:369-378`; `quinn/quinn-proto/src/config/mod.rs:177-190`) | CID must pass `validate` (`quinn/quinn-proto/src/endpoint.rs:259-271`) | strictly smaller, ≥21 (`quinn/quinn-proto/src/endpoint.rs:291-326`) | 1 per 20 ms per endpoint (`quinn/quinn-proto/src/config/mod.rs:64,137-150`) |
| s2n-quic | **off** (`provider/stateless_reset_token.rs:22-24`, `:69-80`) | user must supply | ≈42 B (`packet/stateless_reset.rs:28-35`) | < trigger | queue 1024; time limit not found (`endpoint/stateless_reset.rs:31-43`) |
| neqo | **never** (`server.rs:466-470`) | random (`stateless_reset.rs:28-32`) | n/a | n/a | n/a |
| quic-go | only if `StatelessResetKey` set (`transport.go:667-670`) | HMAC-SHA256(key, CID)[..16] (`stateless_reset.go:22-44`) | >42 B (`transport.go:672-676`) | exactly 42 (`transport.go:687-704`) | 4-slot queue; per-address: not found (`transport.go:404`, `:678-684`) |
| kazu | yes | HKDF-SHA256, key from `getStdRandom` (`Types/CID.hs:92-103`) | ≥21 B | half trigger, ≤1280, −1 if ≤43 (`Connection/RateControl.hs:78-98`) | 20/s per server (`Connection/RateControl.hs:69-71`) |

Pattern: 5 of 11 do not send resets by default (quiche, lsquic, s2n-quic, neqo,
and quic-go without a key). The senders derive tokens with a keyed
HMAC/HKDF; picoquic's plain hash is the exception. Reset sizes are always
smaller than the trigger. Rate limits run from about 1/s sustained (ngtcp2
bucket of 100, +1/s) to 50/s (quinn), or are queue-only (quic-go, s2n-quic),
or absent (haproxy).

## Q8. Retry and NEW_TOKEN

| impl | when Retry | token crypto | bound to | Retry lifetime | key rotation | NEW_TOKEN | replay protection |
|---|---|---|---|---|---|---|---|
| quiche (tokio-quiche) | **always** by default (`settings/quic.rs:154-159`; `router/acceptor.rs:240-248`) | HMAC-SHA256 tag ‖ IP ‖ ODCID, not encrypted (`quic/addr_validation_token.rs:37-38`, `:56-81`) | IP, not port | **no expiry** | none | not implemented (`lib.rs:4435-4443`) | — |
| ngtcp2 (example) | off unless `--validate-addr` (`server_base.h:81`); lib forces Retry if a token-less ClientHello spans several Initials (`ngtcp2_conn.c:10427-10433`) | AES-128-GCM, HKDF per-token salt (`crypto/shared.c:1195-1271`) | remote sockaddr; AAD version ‖ retry SCID | 10 s (`server.cc:2140-2143`) | none (`server.cc:3273`) | yes, 3600 s (`server.cc:402-420`, `:2186-2189`) | — |
| picoquic | ≥64 half-open, or forced, or blocked port (`packet.c:168-171`; `picoquic_internal.h:100`) | AES-128-GCM (`tls_api.c:3344-3383`) | IP (AAD), not port | 2 min; NEW_TOKEN 24 h (`picoquic_internal.h:70-71`) | 2 key slots (`tls_api.c:2870-2915`) | yes (`sender.c:2358-2366`) | splay tree ≤32×max_connections (`tls_api.c:3515-3519`) |
| lsquic | **never** in release builds (`lsquic_engine.c:1557-1598`, `:831-858`) | AES-128-GCM (`lsquic_tokgen.c:698-783`) | Retry IP+port; resume IP (`lsquic_tokgen.c:579-626`) | 10 s; resume 24 h (`lsquic.h:414`; `lsquic_tokgen.c:348`, `:516`) | not found | once per connection (`lsquic_full_conn_ietf.c:1557-1558`) | Bloom pages for resume tokens (`lsquic_tokgen.c:328-457`) |
| msquic | handshake memory ≥ 65/65535 of RAM (`binding.c:1273-1310`; `quicdef.h:163`) | AES-256-GCM (`binding.c:1042-1085`) | IP + port (`packet.c:519-560`) | 30-60 s | every 30 s (`partition.c:145-180`; `quicdef.h:438`) | **not supported** (`packet.c:528-533`) | not found |
| haproxy | half-open ≥100 per frontend, or forced (`quic_tune-t.h:20`; `quic_rx.c:1813-1830`) | AES-128-GCM, HKDF(cluster_secret, per-token salt) (`quic_retry.c:84-164`) | AAD version ‖ addr:port ‖ client SCID (`quic_retry.c:60-75`) | ±10 s (`quic_conn-t.h:92`) | none | always, **7 days**, IP only (`quic_token.h:41`; `quic_token.c:14-86`) | not found |
| quinn | application decides via `Incoming::retry` (`quinn/quinn-proto/src/endpoint.rs:748-751`) | AES-256-GCM, HKDF(master, random nonce) (`quinn/quinn-proto/src/token.rs:216-244`) | IP + port | 15 s (`quinn/quinn-proto/src/config/mod.rs:242`) | none (`quinn/quinn-proto/src/config/mod.rs:274-278`) | 2 per conn, IP only, 2 weeks (`quinn/quinn-proto/src/config/mod.rs:524-536`) | Bloom token log, 10 MiB (`quinn/quinn-proto/src/bloom_token_log.rs:15-53`) |
| s2n-quic | **never** unless `max_inflight_handshake_limit` set (`provider/endpoint_limits.rs:201-246`) | HMAC-SHA256, **not encrypted** (`provider/address_token/default.rs:228-253`) | IP + port + client SCID | ≈2 s | every 1 s (`default.rs:142-180`) | no (`default.rs:9`) | exact set of HMACs, 16 Ki, fails closed (`default.rs:24-71`) |
| neqo | `Never` by default (`server.rs:154`) | NSS SelfEncrypt AES-128-GCM (`addr_valid.rs:85-91`) | Retry IP + port; NEW_TOKEN IP (`addr_valid.rs:93-117`) | 5 s; NEW_TOKEN 24 h (`addr_valid.rs:125-126`) | none, TODO (`addr_valid.rs:128`) | when connected (`neqo-http3/src/connection_server.rs:276-280`) | — |
| quic-go | only via `VerifySourceAddress` callback, nil by default (`transport.go:120-129`; `server.go:762-772`) | AES-256-GCM, HKDF per-token salt (`internal/handshake/token_protector.go:27-78`) | **IP only** (`token_generator.go:171-177`) | 10 s; NEW_TOKEN 24 h (`config.go:17-23`; `transport.go:108-113`) | not found | at handshake and after every migration (`connection.go:986-991`, `:1321-1327`) | — |
| kazu | off; automatic over 1000 handshakes or 100 per address (/64) (`Config.hs:202-216,265-268`; `Server/Reader.hs:121-151`) | `crypto-token` TokenManager over CBOR (`Packet/Token.hs:31-89`) | IP, not port | **7200 s** (Retry and NEW_TOKEN) (`Config.hs:271`) | — | every handshake (`Server/Run.hs:444-448`) | not found |

Pattern: Load-triggered Retry is the most common policy (picoquic 64 half-open,
haproxy 100, msquic memory, kazu 1000/100). quiche's driver always retries.
lsquic and neqo never do; quinn, s2n-quic and quic-go leave it to the app.
Retry lifetimes run from about 2 s to 2 min. quiche (none) and kazu (2 h)
are outliers. Explicit key rotation exists only in picoquic, msquic and s2n-quic.

## Q9. Version negotiation

| impl | versions | VN only for ≥1200 B | greased version | rate limit | compatible VN (RFC 9368) |
|---|---|---|---|---|---|
| quiche | v1 only (`lib.rs:439-442`) | — | **no** (`packet.rs:737-754`) | — | n/a (v1 only) |
| ngtcp2 | v1, v2 (`ngtcp2_pkt.c:2486-2494`) | — | yes, FNV-1a derived (`server.cc:1908-1950`) | — | yes (`server.cc:798-805`) |
| picoquic | v1, v2, v2 draft, drafts 27-29 (`quicctx.c:129-249`) | yes (`packet.c:2241-2248`) | yes (`packet.c:1006-1080`) | stateless queue 32 (`quicctx.c:1275`) | yes (`transport.c:180-260`) |
| lsquic | draft-29, v1, v2 (`lsquic.h:76-91`) | **no check found** (`lsquic_engine.c:1528-1535`) | — | request queue dedupe, 10000 (`lsquic_pr_queue.c:305-319`) | version_information sent (`lsquic_enc_sess_ietf.c:680-687`) |
| msquic | v2, v1, 0xabcd0000, draft-29 (`version_neg.c:31-36`) | yes (`binding.c:1220-1243`) | yes (`binding.c:862-940`) | shared stateless limiter (`binding.c:687-745`) | implemented, default off (`quicdef.h:493`) |
| haproxy | draft-29, v1, v2 (`quic_conn.c:73-123`) | **no**; VN before the size check (`quic_rx.c:1995-2007` vs `:2106-2119`) | — | **none** ("TODO", `quic_tx.c:1140`) | decoded; `preferred_version` never assigned (`quic_tp.c:200-255`; `quic_conn.c:132`) |
| quinn | v1 + drafts 0xff00001d-22; **no v2** (`quinn/quinn-proto/src/lib.rs:160-168`) | yes (`quinn/quinn-proto/src/endpoint.rs:184-187`) | yes (`quinn/quinn-proto/src/endpoint.rs:190-203`) | — | — |
| s2n-quic | v1 only (`endpoint/version.rs:26-28`) | yes (`version.rs:132`) | — | queue 1024 (`version.rs:65-71`) | n/a (v1 only) |
| neqo | v2, v1 (+draft-29 feature) (`version.rs:15-23`) | yes (`server.rs:472-515`) | yes (`packet/mod.rs:188-216`) | not rate-limited | yes (`version.rs:103-111`) |
| quic-go | v1, v2 (`internal/protocol/version.go:26-32`) | yes (`server.go:470-481`) | yes (`internal/wire/version_negotiation.go:35-53`) | 4-slot reply queue (`server.go:286-289`) | not found |
| kazu | v2, v1 (`Config.hs:245`) | yes (`Server/Reader.hs:407-416`) | yes | **not rate-limited** | yes (`Server/Run.hs:241-247`; `Receiver.hs:207-248`) |

Pattern: v1 is universal and v2 is in 8 of 11 (all but quiche, quinn and
s2n-quic). The ≥1200-byte gate is common, but haproxy lacks it and
lsquic's check was not found. Greasing is common; quiche does not grease.
VN is unrate-limited in haproxy, neqo and kazu.

---

# C. Attack defenses and limits

## Q10. Anti-amplification

| impl | factor | scope | undecryptable/invalid bytes count? | new paths |
|---|---|---|---|---|
| quiche | 3, configurable (`lib.rs:458`, `:699`) | per path | yes, even invalid packets (`lib.rs:2928-2941`) | budget = first datagram × 3 (`lib.rs:9312`) |
| ngtcp2 | 3 (`ngtcp2_conn.c:3134-3145`) | per DCID/path | — | applied (`ngtcp2_conn.c:5390`) |
| picoquic | 3 (`sender.c:1938-1943`) | handshake + per tuple (`paths.c:111-121`) | counted once per datagram (`packet.c:2301-2306`) | 3×, 64 B reserve per remaining challenge (`paths.c:123-132`) |
| lsquic | mini conn 3 (`es_amp_factor`) (`lsquic_mini_conn_ietf.c:790-797`); **full conn before validation 2.5, hard-coded** (`lsquic_send_ctl.c:2386-2402`) | mini/full conn; per path credit | yes (`lsquic_engine.c:3202-3213`) | 3× per path (`lsquic_full_conn_ietf.c:4535-4640`) |
| msquic | 3 per datagram (`connection.c:5892-5897`) | per path | yes, counted before decryption | allowance starts at 0 (`path.c:23-53`) |
| haproxy | 3 (`quic_tx.h:96-98`) | per connection (single path) | only datagrams attached to the conn (`quic_rx.c:2521-2525`) | n/a (no migration) |
| quinn | 3 (`quinn/quinn-proto/src/connection/paths.rs:157-161`) | per path; overshoot ≤1 datagram (`quinn/quinn-proto/src/connection/mod.rs:590-595`) | — | unvalidated (`quinn/quinn-proto/src/connection/paths.rs:126`) |
| s2n-quic | 3, configurable (`path/mod.rs:212-234`; `connection/limits.rs:39`) | per path | — | per path |
| neqo | 3 (`path.rs:1202-1222`) | per path; no ACK while blocked (`connection/mod.rs:1183-1186`) | — | per path |
| quic-go | 3 (`internal/ackhandler/sent_packet_handler.go:25`) | per connection | per whole datagram (`connection.go:1060`) | **no per-path 3× found** |
| kazu | 3 (`Connection/State.hs:183-196`) | per path | yes (`Receiver.hs:296-311`) | per path |

Pattern: The factor is 3 everywhere except lsquic's full connection (2.5).
Accounting is per path in 9 of 11; haproxy and quic-go account per
connection, and quic-go has no per-path budget for new paths.

## Q11. Limits

### Q11a. Endpoint-level

| impl | concurrent connections | half-open / handshaking | handshake timeout | undecryptable packets buffered |
|---|---|---|---|---|
| quiche | no cap; tokio-quiche accept queue 1024 (`settings/quic.rs:490-495`) | no cap | tokio-quiche: off (`settings/quic.rs:261-270`) | 10 (0-RTT) (`lib.rs:485`) |
| ngtcp2 | none found | none found | none (`ngtcp2_settings.c:51`) | 4 (`ngtcp2_conn.h:73`) |
| picoquic | app default 256 → SERVER_BUSY (`packet.c:117-121`; `config.c:1134`) | no hard cap; >64 → Retry (`packet.c:168`) | 30 s (`sender.c:3385-3393`) | 10 (`picoquic_internal.h:95`) |
| lsquic | none in library | **1,000,000** (`lsquic.h:352`) | 10 s (`lsquic.h:327`) | 1 unvalidated / 2 validated; 32 pending promotion (`lsquic_mini_conn_ietf.h:112-113`) |
| msquic | no hard cap (Retry on memory; Initials dropped at 250 ms worker delay, `binding.c:1329-1333`) | no hard cap | 10 s (`quicdef.h:333`) | 15 per PN space (`quicdef.h:228`) |
| haproxy | global maxconn (`quic_conn.c:1103-1115`) | backlog/2 per listener (default backlog 1024) (`quic_sock.c:1071-1083`) | `timeout client-hs` (`quic_conn.c:1843-1853`) | — |
| quinn | no cap (`quinn/quinn-proto/src/endpoint.rs:949-955`) | 65536 `Incoming`; 10 MiB each / 100 MiB total buffered (`quinn/quinn-proto/src/config/mod.rs:251-253`) | none separate (idle timer) | 10 MiB per Incoming (bytes) |
| s2n-quic | no default cap | no default cap (hook sees both counts) | 10 s (`connection/limits.rs:23`) | — |
| neqo | not found | not found | none found | — |
| quic-go | none found | none found; 5 s handshake idle, 10 s total (`config.go:17-19`) | 10 s | 32 (`internal/protocol/params.go:12`) |
| kazu | `scMaxConnections` default 0 = unlimited (`Config.hs:197-201,266`) | 1000 total, 100 per address /64 (`Config.hs:202-216`) | 10 s (`Types/Constants.hs:56-58`) | 32 per level (`Types/Constants.hs:89-94`) |

### Q11b. Per connection

| impl | streams offered bidi / uni | out-of-order stream data | CRYPTO buffer | ACK ranges tracked | pending control frames | PATH_RESPONSE queue |
|---|---|---|---|---|---|---|
| quiche | core 0/0; drivers 100/100 (`transport_params.rs:208-209`; `settings/quic.rs:445-447`) | flow control only; **no fragment cap** (`stream/recv_buf.rs:53`) | 64 KiB offset per epoch (`lib.rs:509`) | 68 (`lib.rs:463`) | no general cap found | 3 (`lib.rs:475`) |
| ngtcp2 | lib 0/0; example 100/3 (`server_base.h:113-116`) | "flow control only" per note; **but see Contradictions (4000-gap cap)** | 65536 gap offset (`ngtcp2_conn.h:78`) | 32 (`ngtcp2_pkt.h:94`) | — | ring of 4 (`ngtcp2_conn.h:323`) |
| picoquic | 512/512 (`quicctx.c:1445-1446`) | flow control only (`frames.c:195-204`) | 16384 gap (`picoquic.h:155`) | 128 (`picoquic_internal.h:126`) | **no cap** (`quicctx.c:4805-4835`) | 1 per tuple, overwritten (`frames.c:5047-5048`) |
| lsquic | 100/3 (`lsquic.h:302-304`) | flow control + adaptive reassembler (>1000 frames etc.) (`lsquic_di_nocopy.c:10-96`) | 6 KiB (mini conn) (`lsquic_mini_conn_ietf.h:130`) | 10 / 10 / 1000 (Init/HS/App) (`lsquic_full_conn_ietf.c:1300-1302`) | STOP_SENDING 1 per stream | latest per path, 4 paths (`lsquic_full_conn_ietf.c:5190-5199`) |
| msquic | **0/0** (app must set) (`settings.c:84-89`) | window + 1 MiB of range structures (`recv_buffer.c:290`, `:792-806`) | 32 KiB (`crypto.c:146-152`) | 128 (`quicdef.h:258-261`) | no generic cap | 1 slot per path, overwritten (`connection.c:5283-5285`) |
| haproxy | 100/3 (`quic_tune-t.h:24`; `quic_tp.c:59-60`) | flow control + ncbuf gap-size rule (`mux_quic.c:2052-2080`) | 16 KB per level (`quic_conn.h:148-162`) | 32 (`quic_ack-t.h:21`) | not found | none sent (`quic_rx.c:1121-1124`) |
| quinn | 100/100 (`quinn/quinn-proto/src/config/transport.rs:373-374`) | 1.25 MB window + 1024 chunks (`quinn/quinn-proto/src/connection/assembler.rs:200-224`, `:357-372`) | 16 KiB (`quinn/quinn-proto/src/config/transport.rs:393`) | 64 (`quinn/quinn-proto/src/connection/spaces.rs:801-803`) | — (retire 50) | 16, one per remote (`quinn/quinn-proto/src/connection/paths.rs:362-386`) |
| s2n-quic | 100/100 (`transport/parameters/mod.rs:711`, `:748`) | flow control; chunk cap not found | 128 KiB (`space/crypto_stream.rs:46`) | 10 (`ack/settings.rs:17`) | — | not found beyond path cap |
| neqo | 100/100; bin 16/16 (`connection/params.rs:37-43`) | flow control + `MAX_GAPS` 4096 (`recv_stream.rs:207-229`) | 64 KiB (`crypto.rs:1541-1603`) | 128 (`tracking.rs:171-174`) | no explicit cap | 4, oldest dropped (`path.rs:620`, `:854-859`) |
| quic-go | 100/100 (`internal/protocol/params.go:33-37`) | 4096 gaps (`frame_sorter.go:12-18`) | 16 KiB (`internal/protocol/params.go:75-76`) | 64 (`internal/protocol/params.go:93-99`) | **16384 then close** (`framer.go:16-19`, `:135-139`) | 256 (`framer.go:17`) |
| kazu | 64/10 (`Parameters.hs:341-352`) | 1024 fragments (`Types/Constants.hs:74-85`) | 64 KiB per level (`Types/Constants.hs:62-70`) | 64-byte ACK frame (`Sender.hs:335-339`) | 16384 then close (`Connection/RateControl.hs:61-67`) | 10/s (`Connection/RateControl.hs:56-59`) |

Pattern: Only picoquic (256) and haproxy (maxconn) cap connections by
default (kazu's cap defaults to unlimited; msquic reacts to memory and
queue delay instead). Half-open limits run from none to 1,000,000
(lsquic). The CRYPTO cap is universal, from 6 KiB to 128 KiB. ACK-range
tracking is capped everywhere, from 10 (s2n-quic) to 1000 (lsquic app space).
Gap or piece caps on stream reassembly are absent in quiche, picoquic and
s2n-quic per their notes. Pending control frames are capped generically only
in quic-go and kazu (16384). Streams offered by default run from 0
(msquic, quiche core, ngtcp2 lib) to 512 (picoquic); 100 bidi is the mode.

## Q12. CVEs and advisories (condensed)

- **quiche** (10 GHSA, 2023-12..2026-11, https://github.com/cloudflare/quiche/security/advisories): CVE-2023-6193 PATH_RESPONSE queue (now 3, `lib.rs:475`); CVE-2024-1410 RETIRE backlog (3×limit, `cid.rs:43`); CVE-2024-1765 1-RTT CRYPTO (64 KiB, `lib.rs:509`); CVE-2025-4820 optimistic ACK (PN skip, `packet.rs:1048-1121`); CVE-2025-4821 ACK of never-sent PNs (`lib.rs:8545-8555`); CVE-2025-7054 retire loop across paths (`cid.rs:566-575`); CVE-2026-11941 FFI UAF; CVE-2026-12523 H3 pre-allocation / QPACK vs MAX_FIELD_SECTION_SIZE (`h3/stream.rs:41`); CVE-2026-12707 unbounded PathEvent queue; CVE-2026-12708 tokio-quiche H3 datagram flow map.
- **ngtcp2**: CVE-2024-52811 (ACK → qlog heap overflow) and CVE-2026-40170 (TP → qlog stack overflow), both qlog-only (https://github.com/ngtcp2/ngtcp2/security/advisories). nghttp3: none.
- **picoquic**: no GitHub advisories. CVE-2020-24944 (infinite loop in frame decode), CVE-2025-24946 (hash-DoS on CID table; now siphash `quicctx.c:294,322,354,774`), CVE-2026-129135 (TIME_STAMP overflow, extension off by default).
- **lsquic**: CVE-2025-54939 QUIC-LEAK pre-handshake leak (4.3.1); CVE-2025-24947 hash-DoS (XXH32 → rapidhash, `lsquic_engine.c:737-739`); CVE-2024-25678 DCID validation; CVE-2022-30592 QPACK MAX_TABLE_CAPACITY; GHSA-fg6p-g89q-65wr path slot overwrite → ~209× amplification (4.11.2). CHANGELOG-only GHSAs: q722 (ACK-range merges), hgqg (path-probe amplification), 453c (stale path validation), 5vg5 (QPACK blocked streams).
- **msquic** (13 GHSA): TP-decode leaks (CVE-2023-36435, CVE-2024-26190); VN handling (CVE-2023-38171, CVE-2026-88236); ACK parse underflow (CVE-2026-32179); path UAFs (CVE-2026-62815, CVE-2026-105512 PathsCount underflow); RETIRE_CONNECTION_ID UAFs (CVE-2026-85790, GHSA-67g9 0-RTT); IPv6 send underflow → heap OOB write (CVE-2026-105016); all-zero PATH_RESPONSE amplification bypass (CVE-2026-103577); ALPN UAF (CVE-2026-100219).
- **haproxy**: CVE-2026-26081 NEW_TOKEN length underflow; CVE-2026-26080 truncated frame-type varint loop; **CVE-2026-90678 H3→H1 request smuggling, affects the pinned 3.4.0**; CVE-2024-49214 0-RTT spoofed IP bypassing ACLs.
- **quinn / h3** (RustSec, all fixed ≤0.11.19; h3: none): panics on unknown frame (CVE-2023-42805), retry cleanup (CVE-2024-45311), TP values (CVE-2026-31812), zero-length STREAM, min/max_ack_delay clamp, datagram accounting; memory: gapped STREAM fragments (CVE-2026-25800) + bypass (GHSA-qfwj), RETIRE queue bypass (GHSA-hmxj), zero-length DATAGRAM (GHSA-2hv7); stream-limit bypass via MAX_STREAM_DATA (GHSA-53rm); client-only long Retry token (GHSA-wppq).
- **s2n-quic**: CVE-2026-94450 Retry assertion shuts endpoint; CVE-2026-10740 unbounded CRYPTO (now 128 KiB); GHSA-475v streams beyond limits; GHSA-rfhg migration + duplicate NEW_CONNECTION_ID; GHSA-hxq4 empty datagram; GHSA-gj4j VN/close panic. Four are "one datagram shuts the endpoint".
- **neqo**: CVE-2024-2613 ACK OOM; CVE-2025-6703 MAX_DATA varint panic; GHSA-56c6 (High) server panic on received NEW_TOKEN; GHSA-hvhj Retry underflow (client); GHSA-95mj token ciphertext length; GHSA-mj42 QPACK literal length; GHSA-mfv9 STOP_SENDING+STREAM panic; GHSA-6w86 QPACK index overflow.
- **quic-go** (8 GHSA): CVE-2023-46239 handshake-space panic; CVE-2023-49295 PATH_CHALLENGE flood (256 cap); CVE-2024-22189 RETIRE flood (16384 control cap); CVE-2024-53259 ICMP PTB (→ `PMTUDISC_PROBE`); CVE-2025-29785 path-probe loss panic; CVE-2025-59530 client HANDSHAKE_DONE; CVE-2025-64702 and CVE-2026-40898 QPACK header expansion (headers, trailers).
- **kazu**: no CVE/GHSA. ChangeLog security releases 0.3.26 (unauthenticated-peer fixes, Nankai AOSP Lab) and 0.3.17, plus earlier bounding fixes (`kazu-quic/ChangeLog.md:13-24`, `:265-268`, `:150-440`).

Pattern: The dominant classes across all stacks are (1) unbounded peer-driven
queues (PATH_RESPONSE, RETIRE, CRYPTO, fragments, path events, datagrams) and
(2) panics, UAFs or underflows from peer-supplied lengths and indices,
clustered in path and CID-lifetime code (msquic, quiche, lsquic, s2n-quic).
haproxy is the only stack whose pinned version carries a known unfixed advisory.

## Q13. ACK frequency, PING floods, small frames, idle/slowloris

| impl | peer ACK_FREQUENCY | own ACK cadence | PING limit | small STREAM frames | idle timeout | handshake / app-level slowloris timers |
|---|---|---|---|---|---|---|
| quiche | not supported (`frame.rs:331-333`) | ACK on next send after any ack-eliciting packet; no delay timer (`lib.rs:4652-4691`) | none (`lib.rs:8519`) | no fragment cap | **core 0 = none** (`transport_params.rs:201`); apps 30 s; tokio-quiche 56 s | tokio-quiche handshake timeout off; optional `post_accept_timeout` (`http3/settings.rs:46-61`) |
| ngtcp2 | not found | every 2 ack-eliciting or CE, else max_ack_delay (`ngtcp2_settings.c:49`; `ngtcp2_conn.c:10069-10073`) | none; glitch limiter 10000 burst, 330/s (`ngtcp2_settings.h:36-39`) | 256 vectors per frame | lib 0; example 30 s (`server_base.h:77`) | handshake timeout none |
| picoquic | offered (min_ack_delay 1 ms); no upper bound (`frames.c:5636-5672`) | gap 2-32 (64 BBR/CUBIC), delay RTT/4 ≤10 ms (`frames.c:2991-3058`) | none found | flow control only | 30 s, max(idle, 3 RTO) (`sender.c:3368-3384`) | handshake 30 s; h3zero none |
| lsquic | on; min_ack_delay 10 ms; no upper bound (`lsquic_full_conn_ietf.c:6787-6861`) | every 2, or immediately on CE/gap/reorder; else max(1 ms, min(mad, srtt/4)) (`:87-89`, `:7205-7253`) | none | adaptive reassembler | 30 s (`lsquic.h:312`) | handshake 10 s; **no-progress 60 s** (app progress only) (`lsquic.h:501-502`) |
| msquic | always accepted; thresholds ≤255; no delay bound (`connection.c:5437-5496`) | every 2 (`quicdef.h:118`) | none | flow control + range caps | 30 s; disconnect if oldest unacked >16 s (`quicdef.h:313`, `:328-333`) | handshake idle 10 s; none at app level |
| haproxy | not found | every 2, else 20 ms (`quic_rx-t.h:15-20`) | none (glitch counter off) | ncbuf gap rule | 30 s (`quic_conn.c:1714-1724`) | `timeout client-hs`, `http-request`, `http-keep-alive` (`mux_quic.c:336-401`) |
| quinn | accepted; thresholds unbounded (`quinn/quinn-proto/src/connection/ack_frequency.rs:122-149`) | every 2nd, or reorder, or 25 ms (`quinn/quinn-proto/src/connection/spaces.rs:651`, `:718-721`) | none | 1024-chunk cap | 30 s (`quinn/quinn-proto/src/config/transport.rs:376`) | none separate; app slowloris bounded only by stream limits and idle |
| s2n-quic | not implemented (`ack/ack_manager.rs:328-332`) | **every 10th**, or reorder/CE, else 25 ms (`ack/ack_manager.rs:298-352`) | none | flow control only | 30 s (`transport/parameters/mod.rs:481`) | handshake 10 s |
| neqo | accepted (`connection/mod.rs:3619-3632`); also sends it | every 2nd (`tracking.rs:168-170`) | none; each PING → immediate ACK (`connection/mod.rs:3437-3443`) | MAX_GAPS | 30 s (`connection/params.rs:227`) | none found |
| quic-go | not supported (`connection.go:525-529`) | every 2 (`received_packet_tracker.go:82`) | none; ≤32 packets per loop | 4096 gaps; frames <128 B copied out (`internal/protocol/params.go:66-69`) | 30 s; handshake idle 5 s (`internal/protocol/params.go:78-85`) | H3 `ReadHeaderTimeout` / `IdleTimeout`, default off (`http3/server.go:183-191`) |
| kazu | not found | every 2nd or 20 ms (`Connection/Misc.hs:229-240`) | none | 1024 fragments | 30 s; only decrypted packets restart it (`Receiver.hs:98-104`) | handshake 10 s; time-manager per handler (`kazu-http3/Network/HTTP3/Context.hs:298-308`) |

Pattern: No stack rate-limits PING. Everyone that accepts ACK_FREQUENCY
(picoquic, lsquic, msquic, quinn, neqo) leaves the requested delay
unbounded. "Every 2nd" is the consensus ACK cadence; s2n-quic (10th) and
quiche (every send) are the outliers. 30 s idle is near-universal, but the
quiche and ngtcp2 libraries default to none. Only lsquic (no-progress 60 s),
haproxy and kazu (and quic-go when opted in) have app-level slowloris timers.

---

# D. Loss recovery and congestion control

## Q14. Congestion controllers

| impl | offered | default | pluggable |
|---|---|---|---|
| quiche | Reno, CUBIC, BBRv2 (gcongestion) (`recovery/mod.rs:389-440`) | CUBIC (`lib.rs:672`) | no, crate-private (`recovery/mod.rs:177-201`) |
| ngtcp2 | Reno, CUBIC, BBR (v2 draft) (`ngtcp2.h:1745-1757`) | CUBIC (`ngtcp2_settings.c:47`) | internal `ngtcp2_cc` struct; select by `cc_algo` (`ngtcp2_cc.h:215-270`) |
| picoquic | newreno, cubic, dcubic, fast, bbr (v3-style), prague, bbr1, c4 (`register_all_cc_algorithms.c:40-51`) | library NewReno (`picoquic.h:1882`); app/config **BBR** (`config.c:915-925`) | public struct of callbacks (`picoquic.h:1861-1880`) |
| lsquic | Cubic, BBRv1, BBR-Copilot, BBRv3; no NewReno (`lsquic.h:444-461`) | **BBRv1** | vtable `cong_ctl_if` (`lsquic_cong_ctl.h:35-120`) |
| msquic | CUBIC; BBR preview only (`msquic/src/inc/msquic.h:527-533`); no NewReno | CUBIC (`quicdef.h:525`) | internal vtable `QUIC_CONGESTION_CONTROL` (`congestion_control.h:85-160`) |
| haproxy | newreno, cubic, bbr (v3), nocc (`quic_cc.c:30`) | CUBIC | vtable `quic_cc_algo` (`quic_cc-t.h:129-153`) |
| quinn | CUBIC, NewReno, BBR (experimental) | CUBIC (`quinn/quinn-proto/src/config/transport.rs:400`) | **public** `Controller` trait + factory (`quinn/quinn-proto/src/congestion.rs:16-103`) |
| s2n-quic | CUBIC, BBR (v2-style) (`provider/congestion_controller.rs:27-30`) | CUBIC | sealed trait; unstable feature (`recovery/congestion_controller.rs:131-263`) |
| neqo | NewReno, Cubic; slow start Classic/HyStart/Search (`cc/mod.rs:107-127`) | Cubic, Classic slow start | enum dispatch (`cc/mod.rs:133-157`) |
| quic-go | **NewReno only** (`internal/congestion/reno_sender.go`) | NewReno | not public (`internal/congestion/interface.go:9-20`) |
| kazu | **NewReno only** (`Recovery/LossRecovery.hs:171-201`) | NewReno | no |

Pattern: CUBIC is the default in 7 of 11. lsquic and picoquic's config default
to BBR; quic-go and kazu ship only NewReno. Only quinn and picoquic expose a
public CC interface, and only quinn keeps pacing outside the controller.

## Q15. RFC 9002 choices

| impl | initial RTT | initial window | packet / time threshold | PTO backoff cap | persistent congestion | HyStart++ | pacing default | ECN reaction |
|---|---|---|---|---|---|---|---|---|
| quiche | 333 ms (`lib.rs:451`) | 10 × MSS (`lib.rs:501`) | 3, adaptive ≤20 / 9/8 → 5/4 (`recovery/mod.rs:53-55`, `:60`, `:73`) | **none** (`recovery/congestion/recovery.rs:460`) | **not found** | on (`lib.rs:682`) | BBR2 only; CUBIC unpaced | none |
| ngtcp2 | 333 ms (`ngtcp2.h:439`) | min(10 MSS, max(2 MSS, 14720)) (`ngtcp2_cc.c:38-41`) | 3 (`ngtcp2_rcvry.h:35`) / — | pto_count ≤30 (`ngtcp2_conn.c:13679`) | threshold 3 (`ngtcp2_cc.h:37`) | yes (`ngtcp2_cc.c:278`) | internal, on (`ngtcp2_cc.c:43-84`) | CE → congestion event (`ngtcp2_rtb.c:802-809`) |
| picoquic | **250 ms** (`picoquic_internal.h:55`) | 10 × 1536 = 15360 (`picoquic_internal.h:92`) | 3 / RACK min(srtt/4, 5 ms) + mad (`loss_recovery.c:575-597`) | ~×1.19 after 2, n ≤18; ≤1 s pre-HS, ≤2 s after (`timing.c:42-84`) | 3 (`picoquic_internal.h:66`) | RTT-exit; HyStart++ constants used (`cc_common.c:222-231`) | leaky bucket (`pacing.c:28-36`) | CE treated as loss (`newreno.c:151-158`) |
| lsquic | — | **32 × 1460** (Cubic) / 32 pkts (BBR) (`lsquic_cubic.c:47`; `lsquic_bbr.c:71`) | 3 adaptive / **1·srtt** (`lsquic_send_ctl.c:72`, `:1777-1789`) | **no PTO**: TLP/RTO, 2^10, ≤60 s (`lsquic_send_ctl.c:66-71`, `:813-814`) | not found | none (`lsquic_cubic.c:122`) | on, 10 burst (`lsquic_pacer.c:32`) | ECN off; optional hook |
| msquic | 333 ms (`quicdef.h:30`) | 10 pkts (`quicdef.h:48`) | 3 / 9/8 (`quicdef.h:74`, `:80`) | none; 16 s disconnect clamp (`loss_detection.c:326-359`) | **3 consecutive PTOs** (`loss_detection.c:1051-1066`) | implemented, **off** (`quicdef.h:545-606`) | on (`quicdef.h:411`) | CE once per epoch (`cubic.c:756-784`) |
| haproxy | 333 ms (`quic_loss-t.h:34`) | min(10 MSS, max(2 MSS, 14720)) (`quic_cc.h:89-95`) | 3 + 50% dynamic / 9/8 (`quic_loss.c:192-199`, `:174-175`) | **none**, and only rttvar term doubled (`quic_loss.c:93-95`) | implemented (`quic_loss.c:306-314`) | implemented, **off** | on | none |
| quinn | 333 ms (`quinn/quinn-proto/src/config/transport.rs:384`) | 12000 B (`quinn/quinn-proto/src/congestion/cubic.rs:264-268`) | 3 / 9/8 (`quinn/quinn-proto/src/config/transport.rs:382-383`) | exponent ≤16 (`quinn/quinn-proto/src/connection/mod.rs:1832`) | 3 PTOs, RFC §7.6 (`quinn/quinn-proto/src/connection/mod.rs:1703-1750`) | **not implemented** | token bucket (`quinn/quinn-proto/src/connection/pacing.rs:7-170`) | CE → congestion event (`quinn/quinn-proto/src/connection/mod.rs:1602-1607`) |
| s2n-quic | 333 ms (`recovery/rtt_estimator.rs:17`) | min(10 MDS, max(14720, 2 MDS)) (`recovery/cubic.rs:531-543`) | 3 (`recovery/loss.rs:13`) / — | none fixed; close on overflow (`space/mod.rs:374-377`) | 3 (`recovery/rtt_estimator.rs:32`) | HyStart default; HyStart++ via env var (`recovery/hybrid_slow_start.rs:5-30`) | on; off for RTT <2 ms (`recovery/pacing.rs:14-33`) | CE → congestion event (`recovery/cubic.rs:424-440`) |
| neqo | **100 ms** (`rtt.rs:27`) | min(10 mtu, max(2 mtu, 14720)) (`cc/classic_cc.rs:30`) | 3 / 9/8 (`recovery/mod.rs:35`; `rtt.rs:170-175`) | shift ≤24, ≤1 h (`recovery/mod.rs:854-867`) | 3 (`cc/classic_cc.rs:31`) | implemented, **off** (`cc/hystart.rs:65-77`) | on (`connection/params.rs:206`) | CE congestion event (`cc/classic_cc.rs:550-561`) |
| quic-go | **100 ms** (`internal/utils/rtt_stats.go:10-18`) | **32 × 1280** (`internal/congestion/reno_sender.go:18`) | 3, disabled after spurious / 9/8 → ≤16/8 (`sent_packet_handler.go:18-23`) | **60 s** (`sent_packet_handler.go:28-29`) | **not implemented** (`hybrid_slow_start.go:104-106`) | not HyStart++ (Chromium HybridSlowStart) | on (`reno_sender.go:291-298`) | CE congestion event (`sent_packet_handler.go:486-491`) |
| kazu | 333 ms (`Recovery/Types.hs:151-152`) | **4 × max packet** (`Recovery/Constants.hs:26-35`) | 3 / 9/8 (`Recovery/Constants.hs:11-19`) | **none** (`Recovery/Persistent.hs:35-36`) | 3 × PTO (`Recovery/Constants.hs:41-44`) | not found | **no pacer** | none |

Pattern: The RFC defaults (333 ms, the 14720 IW formula, 3 / 9/8) are the
majority. Outliers: initial RTT 250 ms (picoquic) or 100 ms (neqo, quic-go);
IW 32 packets (lsquic, quic-go) or 4 (kazu); lsquic has no PTO at all. PTO
backoff is uncapped in quiche, msquic, haproxy and kazu. Persistent
congestion is missing in quiche and quic-go and simplified in msquic.
HyStart++ is on by default in quiche and used in ngtcp2's CUBIC/Reno path.
msquic, haproxy and neqo implement it but leave it off, and quinn, lsquic
and kazu lack it. Pacing is on by
default everywhere except quiche-CUBIC and kazu.

## Q16. Path MTU

| impl | initial send size | ceiling / advertised `max_udp_payload_size` | DPLPMTUD default | method |
|---|---|---|---|---|
| quiche | core 1200; drivers 1350 (`lib.rs:468-469`; `settings/quic.rs:455-462`) | TP 65527 (`transport_params.rs:203`) | **off** (`lib.rs:680`) | binary search, 3 probes (`pmtud.rs:8`, `:22-27`) |
| ngtcp2 | 1200 (`ngtcp2.h:322`) | max tx 1452 (`ngtcp2_settings.c:50`); TP 65527 | **on** (`ngtcp2_settings.c:36`) | fixed list 1406/1342/1232/1444, 3 tries (`ngtcp2_pmtud.c:32-43`) |
| picoquic | 1252 v4 / 1232 v6 (`picoquic.h:150-151`) | 1440 (`quicctx.c:1448`) | basic (probe when worthwhile) (`picoquic.h:279-284`) | peer max, then 1500, 1400, bisect (`sender.c:1250-1289`) |
| lsquic | 1252 / 1232 (`lsquic_packet_ietf.h:5-6`) | TP not sent (`lsquic.h:484`) | **on** (`lsquic.h:493`) | 1500 first then binary (`lsquic_full_conn_ietf.c:8144-8263`) |
| msquic | 1240 UDP payload (`quicdef.h:282-291`) | 1500; TP from interface MTU (`connection.c:2374-2378`) | **on** after validation (`path.c:210-218`) | +80 B steps, tries 1500 (`mtu_discovery.c:7-25`) |
| haproxy | 1252 / 1232 fixed (`quic_conn-t.h:53-54`) | 2048 (`proto_quic.h:28`) | **not found** | — |
| quinn | 1200 (`quinn/quinn-proto/src/config/transport.rs:385-386`) | upper 1452; TP 1472 (`quinn/quinn-proto/src/config/mod.rs:60`) | **on** (`quinn/quinn-proto/src/config/transport.rs:641-755`) | binary search, 600 s, 60 s black-hole cooldown (`quinn/quinn-proto/src/connection/mtud.rs:526-528`) |
| s2n-quic | 1228 IP (`path/mtu.rs:158-160`) | 1500 | **on** (`path/mtu.rs:96-126`) | RFC 8899, 3 probes, 600 s raise |
| neqo | 1280 − headers (`pmtud.rs:325-328`) | TP not sent (65527) | lib **off**, neqo-bin on (`connection/params.rs:207`; `neqo-bin/src/lib.rs:289`) | table 1280…65535 (`pmtud.rs:21-33`) |
| quic-go | 1280, 1200 fallback (`internal/protocol/params.go:5-6`; `connection.go:2961-2983`) | **1452 hard cap**, TP 1452 (`internal/protocol/protocol.go:111-112`) | **on** after confirmation (`connection.go:1009-1011`) | binary search, every 5 RTT (`mtu_discoverer.go:16-22`) |
| kazu | max(1200, client's first datagram) ≤1472/1452 (`Server/Run.hs:398-408`; `Common.hs:26-28`) | 2048 | **none** | — |

Pattern: Initial sizes are 1200-1280. DPLPMTUD is on by default in 6 of 11
(ngtcp2, lsquic, msquic, quinn, s2n-quic, quic-go) and off or absent in quiche
(library), neqo (library), haproxy and kazu. Ceilings cluster at 1452-1500.

---

# E. Transport parameters and flow control

## Q17. Server transport-parameter defaults

| impl (layer) | max_idle_timeout | initial_max_data | stream_data bidi_remote / bidi_local / uni | max_streams bidi / uni | max_udp_payload_size | ack_delay_exponent | max_ack_delay | disable_active_migration | auto-tuning |
|---|---|---|---|---|---|---|---|---|---|
| quiche core (`transport_params.rs:201-212`) | **0 (none)** | 0 | 0 / 0 / 0 | 0 / 0 | 65527 | 3 | 25 ms | false | yes: double if update <2 RTT apart; ≤16 MiB stream / 24 MiB conn (`flowcontrol.rs:30-36`, `:112-125`) |
| quiche tokio-quiche (`settings/quic.rs:435-467`) | 56 s | 10,000,000 | 1,000,000 each | 100 / 100 | 1350 | 3 | 25 ms | true | same |
| ngtcp2 lib (`ngtcp2_transport_params.c:48`) | 0 | 0 | 0 / 0 / 0 | 0 / 0 | 65527 (`ngtcp2.h:1268`) | 3 | 25 ms | 0 | only if `max_window` set (default off) |
| ngtcp2 example (`server_base.h`) | 30 s | 1 MiB | 256 KiB / 0 / 256 KiB | 100 / 3 | 65527 | 3 | 25 ms | 0 | yes, 6 MiB caps (`server_base.h:119-122`) |
| picoquic (`quicctx.c:1438-1457`) | 30000 ms | 1 MiB | **65635** / 2 MiB / 65535 | 512 / 512 | 1440 | 3 | **10 ms** | 0 | yes, ~×2-3, **no ceiling** (`cc_common.c:266-279`) |
| lsquic (`lsquic.h:289-307`) | 30 s | 1.5 MiB | 1 MiB / 0 / 12 KiB | 100 / 3 | not sent | 3 | 25 ms | not sent | **off** (`lsquic.h:569-591`) |
| msquic | 30000 ms (`quicdef.h:328`) | 16 MiB (`quicdef.h:253`) | 64 KiB each (`settings.c:96-107`) | **0 / 0** | from MTU (1472) | **8** (`connection.c:2400-2403`) | 25 ms + timer res. | not sent | per stream yes; connection slides (`stream_recv.c:767-853`) |
| haproxy (`quic_tp.c`) | 30000 ms | ≈1.6 MB | ≈1.47 MB / ≈16 KB / ≈16 KB | 100 / 3 | 2048 | 3 | 25 ms (timer 20 ms) | **1, always** (`quic_tp.c:100-103`) | **none** (`mux_quic.c:1353-1411`) |
| quinn (`quinn/quinn-proto/src/config/transport.rs:364-407`) | 30000 ms | **VarInt::MAX** | 1,250,000 each | 100 / 100 | 1472 | 3 (not sent) | 25 ms (not sent) | false | **none** (`quinn/quinn-proto/src/connection/streams/recv.rs:112-126`) |
| s2n-quic (`transport/parameters/mod.rs`) | 30 s | 3,750,000 | 3.75 MB each | 100 / 100 | — | 3 | 25 ms | enabled | not found |
| neqo (`connection/params.rs:186-218`) | 30 s | 2 MiB | 1 MiB each | 100 / 100 | not sent (65527) | not sent (3) | **20 ms** | false | yes; ≤10 MiB / 20 MiB (`fc.rs:355-434`) |
| quic-go (`connection.go:336-363`) | 30 s | 768 KiB | 512 KiB each | 100 / 100 | 1452 | 3 | **26 ms** | not sent | yes, doubling; ≤6 MiB / 15 MiB (`flow_controller_base.go:41-80`) |
| kazu (`Parameters.hs:341-357`) | 30000 ms | 16 MiB | 256 KiB each | 64 / 10 | 2048 | 3 | 25 ms | False | **not found** |

Pattern: Shipped servers converge on 30 s idle, 100 bidi streams and 25 ms
max_ack_delay with exponent 3. The library defaults of quiche, ngtcp2 and
msquic are zero windows or zero streams, so the application must set them.
Request-stream windows range from about 64 KB (picoquic, msquic) to 3.75 MB
(s2n-quic). Connection windows range from 768 KiB to unlimited (quinn).
6 stacks auto-tune (ngtcp2 opt-in, msquic per stream only) and 5 do not. haproxy alone always sends
disable_active_migration.

---

# F. Migration and paths

## Q18. Migration

| impl | NAT rebinding | full migration | when the active path switches | CC/RTT on port-only change | preferred_address | path cap |
|---|---|---|---|---|---|---|
| quiche | yes | yes | **immediately**, non-probing largest PN, before validation (`lib.rs:3809-3823`) | new path state each time (`lib.rs:9281-9321`) | not implemented (`transport_params.rs:194`) | ≤ active_conn_id_limit (2) (`path.rs:795-812`) |
| ngtcp2 | yes | yes | non-probing packet creates DCID entry, starts validation (`ngtcp2_conn.c:9038`, `:9150-9172`) | kept (`ngtcp2_conn.c:9150-9172`) | supported (`server.cc:852-882`) | 8 validation entries (`ngtcp2_pv.h:39`) |
| picoquic | yes | yes | after validation; **immediately on NAT rebinding**, then challenge old tuple (`paths.c:1069-1094`) | kept (`paths.c:1022-1066`) | supported (`config.c:936-937`) | 8 paths (`paths.c:850`); also multipath |
| lsquic | yes | yes | only on a **validated** path (`lsquic_full_conn_ietf.c:7072-7124`) | kept with `es_optimistic_nat` (`:5267-5298`) | can advertise (`lsquic.h:1223-1232`) | 4 slots (`:160`) |
| msquic | yes (after handshake confirmed, `path.c:255-260`) | yes | non-probing new largest PN (`connection.c:5684-5700`) | MTU and RTT reset for new path (`path.c:31-34`) | never offered | 4 (`quicdef.h:388`) |
| haproxy | **no**: datagrams from a new address dropped (`quic_conn.c:1420-1423`) | no | n/a | n/a | not sent | single path |
| quinn | yes | yes | non-probing largest PN; restore old on failure (`quinn/quinn-proto/src/connection/mod.rs:3043-3058`, `:1223-1230`) | kept **only for IPv4 same-IP** (`quinn/quinn-proto/src/connection/mod.rs:3066-3083`) | supported (`quinn/quinn-proto/src/config/mod.rs:297-311`) | — |
| s2n-quic | yes | yes (validator provider can deny) | — | **always reset**; keep-on-port-change is TODO (`path/manager.rs:397-427`) | not found | 5, indices never reused (`path/manager.rs:38`, `:388-394`) |
| neqo | yes | yes | **immediately**, before validation (`path.rs:316-344`) | — | only if configured (`connection/params.rs:93-102`) | 15 (`path.rs:38`) |
| quic-go | yes | yes | only after validation **and** a non-probing packet (`path_manager.go:85`; `connection.go:1314-1319`) | **reset** (port-only = new path) (`sent_packet_handler.go:1251-1280`; `path_manager.go:197-207`) | not sent | 3, 5 s eviction (`path_manager.go:20-29`) |
| kazu | yes | yes | migration thread challenges new and old paths; reverts on failure (`Receiver.hs:353-357,477-515`) | — | none; rejects a client's (`Handshake.hs:305-309`) | — |

Pattern: 10 of 11 follow NAT rebinding and client migration; haproxy drops
both. Switch timing splits three ways: before validation (quiche, neqo,
picoquic for rebinding), after validation (lsquic, quic-go), or switch with
revert on failure (quinn, kazu). Keeping CC on a port-only change is common
(ngtcp2, picoquic, lsquic, quinn-IPv4), but msquic, s2n-quic and quic-go reset
it. Path caps run from 1 to 15.

---

# G. HTTP/3 and QPACK

## Q19. QPACK

| impl | QPACK_MAX_TABLE_CAPACITY offered | BLOCKED_STREAMS offered | encoder uses dynamic table? | policy | Huffman |
|---|---|---|---|---|---|
| quiche | 0 (not sent) (`h3/mod.rs:599-609`) | 0 | **no** (`h3/qpack/encoder.rs:46-84`) | static index / static name / literal | when shorter (`h3/qpack/encoder.rs:150-160`) |
| ngtcp2/nghttp3 | lib 0; example 4096 (`nghttp3/lib/nghttp3_settings.c:41`; `ngtcp2/examples/http3_server_proto_codec.cc:762-764`) | lib 0; example 100 | **yes**, ≤ min(peer, 4096) (`nghttp3_qpack.c:941-944`) | per-header rules; never authorization or short cookie; >3/4 table never; draining oldest 1/8 (`nghttp3_qpack.c:1307-1440`) | — |
| picoquic (h3zero) | 0, explicit (`h3zero_common.c:2174-2182`) | 0 | **no** (`h3zero.c:30-32`) | static + literals | — |
| lsquic | 4096 (`lsquic.h:399-400`) | 100 | **yes**, min(4096, peer) (`lsquic_qenc_hdl.c:414-420`) | inside ls-qpack: not inspected | — |
| msquic | n/a (no HTTP/3) | n/a | n/a | n/a | n/a |
| haproxy | 0 (`h3.c:128-131`) | 4096 (moot) | **no** | static; literal names | **no Huffman encoding** (`qpack-enc.c:272-300`) |
| quinn / h3 | 0 (not sent) (`h3/h3/src/config.rs:72-135`) | 0 | **no** (`h3/h3/src/qpack/encoder.rs:192-214`) | static | always, even when longer (`h3/h3/src/qpack/prefix_string/mod.rs:62-69`) |
| s2n-quic | n/a (PoC adapter to h3) | n/a | n/a | n/a | n/a |
| neqo | 65536 lib; 16384 bin (`neqo-qpack/src/lib.rs:43-53`; `neqo-bin/src/lib.rs:51-58`) | 20 lib; 10 bin | **yes** (`neqo-qpack/src/encoder.rs:110-135`) | inserts headers whose name is in neither table; name-only match not inserted (`neqo-qpack/src/encoder.rs:412-507`) | always (`neqo-http3/src/connection.rs:385-388`) |
| quic-go | 0 (not sent) (`http3/server.go:505-512`) | 0 | **no** (`http3/conn.go:260-271`) | static + literals | not inspected |
| kazu | 4096 (`kazu-http3/Network/QPACK.hs:486-495`) | 100 | **yes**, min(4096, peer) (`QPACK.hs:139-146`) | insert on **second** sighting (LRU) (`QPACK/HeaderBlock/Encode.hs:278-300`) | on |

Pattern: Static-only QPACK, advertising capacity 0, is the majority of
HTTP/3 servers: quiche, picoquic, haproxy, h3 and quic-go. Dynamic-table
encoders (nghttp3, lsquic, neqo, kazu) all cap the table at ≤ min(peer, local)
with local 4096 (neqo 16-64 KiB), and only use blocking within the peer's
blocked-streams limit.

## Q20. HTTP/3 settings, GOAWAY, cancellation, unknowns

| impl | MAX_FIELD_SECTION_SIZE sent | inbound header limit | GOAWAY | cancellation codes | unknown uni stream |
|---|---|---|---|---|---|
| quiche | 32,768 (`h3/mod.rs:347`, `:601`) | 1.5× encoded budget (`h3/stream.rs:209-213`) | single; app closes QUIC; no two-phase (`h3/mod.rs:2212-2278`) | tokio-quiche: STOP_SENDING / RESET with H3_REQUEST_CANCELLED (`http3/driver/mod.rs:596-609`) | drained (`h3/stream.rs:280`) |
| nghttp3 | always; default 2^62−1 (unlimited) (`nghttp3_settings.c:51`) | — | **two-phase** 2^62−4 then last+4 (`nghttp3_conn.c:2616-2664`) | reject = STOP_SENDING + RESET H3_REQUEST_REJECTED (`nghttp3_conn.c:2666-2674`) | STOP_SENDING H3_STREAM_CREATION_ERROR, rate-limited (`nghttp3_conn.c:669-680`) |
| picoquic (h3zero) | 0x10000 (`h3zero.h:58`) | 0x10000 → H3_EXCESSIVE_LOAD (`h3zero_common.c:466-469`) | **never sent**; received is skipped | reset with code **0** (`h3zero_common.c:2067-2087`) | — (push discarded) |
| lsquic | not sent (default 0) (`lsquic_hcso_writer.c:158-189`) | 64 KiB (HTTP/1.x shim) | one-shot, **highest received ID**; none if no request (`lsquic_full_conn_ietf.c:3283-3326`) | STOP_SENDING H3_NO_ERROR; RESET echoes peer's code (`lsquic_stream.c:1326-1350`); REQUEST_CANCELLED unused | STOP_SENDING H3_STREAM_CREATION_ERROR (`lsquic_full_conn_ietf.c:10040-10053`) |
| msquic | n/a | n/a | n/a | n/a | n/a |
| haproxy | 2^62−1 (`h3.c:131`) | bufsize → H3_EXCESSIVE_LOAD (`h3.c:1893-1912`) | single (largest_bidi_r), close when done (`h3.c:3281-3342`) | local abort H3_REQUEST_CANCELLED; normal pre-HEADERS close code 0 (`h3.c:3165-3197`) | reading aborted (`h3.c:270-278`) |
| quinn / h3 | VarInt::MAX (`h3/h3/src/config.rs:137-146`) | checked after whole frame buffered (`h3/h3/src/proto/frame.rs:95-135`) | single, last + max_requests (`h3/h3/src/server/connection.rs:160-167`) | dropped RecvStream STOP_SENDING **code 0** (`quinn/quinn/src/recv_stream.rs:561`); REQUEST_CANCELLED client-only | STOP_SENDING H3_STREAM_CREATION_ERROR (`h3/h3/src/connection.rs:479-496`) |
| s2n-quic | n/a (h3 adapter) | n/a | n/a | n/a | n/a |
| neqo | **not sent** | 384 KiB (`neqo-http3/src/frames/hframe.rs:18-24`) | same ID to every conn; no two-phase (`neqo-http3/src/server.rs:382-401`) | app-chosen (`neqo-http3/src/connection.rs:1121-1160`) | STOP_SENDING H3_STREAM_CREATION_ERROR (`neqo-http3/src/connection.rs:833-845`) |
| quic-go | 1 MiB (`http3/server.go:505-517`) | decoded size counted incrementally → 431 (`http3/headers.go:101-107`) | single, last + 4 (`http3/server.go:576-592`) | H3_REQUEST_CANCELLED for incomplete response / unread body (`http3/server_conn.go:206-210`; `http3/body.go:87`) | STOP_SENDING H3_STREAM_CREATION_ERROR (`http3/conn.go:281-283`) |
| kazu | 32768 (`kazu-http3/Network/HTTP3/Control.hs:42-47`) | → 431 (`HTTP3/Server.hs:318-329`) | **two GOAWAYs a PTO apart** (`HTTP3/Server.hs:63-133`) | client reset → H3_REQUEST_CANCELLED; never-started → H3_REQUEST_REJECTED (`HTTP3/Server.hs:95-115,253-285`) | STOP_SENDING H3_STREAM_CREATION_ERROR (`HTTP3/Context.hs:185-221,258-282`) |

Pattern: Two-phase GOAWAY is implemented only in nghttp3 and kazu; the rest
send a single GOAWAY (picoquic none). Advertised field-section limits range
from 32 KiB to "unlimited" (nghttp3, haproxy, h3); neqo and lsquic don't send one.
The consensus for unknown uni streams is STOP_SENDING(H3_STREAM_CREATION_ERROR).
Reset codes are inconsistent: code 0 in picoquic, h3/quinn and lsquic (in
some paths).

## Q21. Priorities (RFC 9218)

| impl | supported | PRIORITY_UPDATE | scheduler |
|---|---|---|---|
| quiche | yes (`h3/mod.rs:856-935`) | validated, size ≤256 (`h3/mod.rs:3289-3340`) | transport urgency (`lib.rs:6317`) |
| nghttp3 | yes (`nghttp3.h:3280`) | parsed (`nghttp3_conn.c:827-842`) | `nghttp3_tnode.h` |
| picoquic | not found (`h3zero.h:70-79`) | not found | numeric transport priorities (`picoquic.h:1545-1590`) |
| lsquic | yes, on (`lsquic.h:481`) | parsed; buffered for unopened streams (`lsquic_full_conn_ietf.c:9662-9760`) | `lsquic_hpi.c` |
| msquic | n/a | n/a | 8 packets/stream round-robin (`quicdef.h:205`) |
| haproxy | not found (`h3.h:75-86`) | discarded as unknown | — |
| quinn / h3 | not supported in h3 | ignored as unknown (`h3/h3/src/frame.rs:235-243`) | quinn-proto i32 priority (`quinn/quinn-proto/src/connection/streams/mod.rs:355-369`) |
| s2n-quic | n/a | n/a | — |
| neqo | parsed; surfaced to the app only (`neqo-http3/src/connection_server.rs:377-392`) | event | transport levels, app maps |
| quic-go | yes (`http3/priority.go:7-45`) | reprioritizes (`http3/server_conn.go:238-245`) | 8 urgency levels (`framer.go:67-73`); default incremental **true** |
| kazu | not found (`kazu-http3/Network/HTTP3/Frame.hs:31-60`) | not found | single FIFO (`Connection/Types.hs:623-638`) |

Pattern: 4 of 9 HTTP/3 stacks schedule by RFC 9218 (quiche, nghttp3, lsquic,
quic-go). neqo parses but leaves it to the app. picoquic, haproxy, h3 and
kazu ignore it.

## Q22. Extended CONNECT, WebTransport, datagrams

| impl | Extended CONNECT | WebTransport | H3 datagrams (RFC 9297) | QUIC DATAGRAM (RFC 9221) |
|---|---|---|---|---|
| quiche | setting (`h3/mod.rs:645-654`) | not found | yes (`h3/frame.rs:46-47`) | yes (`dgram.rs`) |
| ngtcp2/nghttp3 | setting (`nghttp3_stream.c:356-372`) | not found | setting | TP supported |
| picoquic | yes | yes, 1 session (`picohttp/webtransport.c`) | yes | yes; also MASQUE (`picohttp/picomask.c`) |
| lsquic | compile-time option, off (`lsquic/CMakeLists.txt:15`) | same | same | available, off (`lsquic.h:475`) |
| msquic | not present | not present | not present | yes, receive off (`quicdef.h:453`) |
| haproxy | **CONNECT refused** (`h3.c:840-858`) | not found | not found | not found |
| quinn / h3 | opt-in (`h3/h3/src/config.rs:115-122`) | draft (`h3/h3-webtransport/src/server.rs`) | yes (`h3/h3-datagram/src/`) | yes, on (`quinn/quinn-proto/src/config/transport.rs:395`) |
| s2n-quic | via h3 PoC | via h3 PoC | via h3 PoC | provider (`provider/datagram.rs`) |
| neqo | yes, off | yes, off | yes, on | yes (`connection/params.rs:91`); also CONNECT-UDP |
| quic-go | yes, always advertised (`http3/server.go:509`) | not in tree | yes (`http3/capsule.go`) | yes (`connection.go:359-363`) |
| kazu | not found | not found | not found | yes, off (`Config.hs:186,260`) |

Pattern: QUIC DATAGRAM is everywhere except haproxy. Extended CONNECT and H3
datagrams are common. WebTransport appears in picoquic, h3 and neqo (and
lsquic behind a build flag).

---

# H. Testing

## Q23. Testing and assurance

| impl | interop runner | fuzzing | deterministic sim / time | model checking / formal | notable extras |
|---|---|---|---|---|---|
| quiche | `quiche-qns` (`quiche/Dockerfile:40-42`) | libFuzzer; `fuzzing` feature nulls AEAD/HP (`crypto/mod.rs:93-96`) | Pipe harness; time not injectable | not found | h3i rule-bending client (`quiche/h3i/README.md:1-13`) |
| ngtcp2 | `ngtcp2/interop/` | libFuzzer (`ngtcp2/fuzz/`, `nghttp3/fuzz/`) | link simulator (`ngtcp2/examples/sim.h:90-111`) | not found | — |
| picoquic | yes (`README.md:51-54`) | in-suite mutation hook (`picoquic.h:568-574`); no libFuzzer | simulated time + link sim with AQM (`picoquic/picoquic_utils.h:318-350`) | not found | golden qlog traces |
| lsquic | `lsquic/qir/` | AFL mode (`test_h3_framing.c:889-893`) | regex packet loss (debug) (`lsquic_engine.c:831-849`) | not found | libfiu allocation faults; random alternate implementation |
| msquic | interop server tool | recvfuzz on encrypted packets; OSS-Fuzz (`msquic/src/tools/recvfuzz/recvfuzz.cpp:6-20`) | datapath fault hooks (`msquic/src/test/lib/TestHelpers.h:771-1070`); WAN emulation | not found | spinquic stress with alloc failure |
| haproxy | in CI vs chrome/picoquic/quic-go/ngtcp2 (`.github/workflows/quic-interop-aws-lc.yml:41-50`) | not found | `dev/udp/udp-perturb.c` proxy | not found | — |
| quinn / h3 | not in tree | cargo-fuzz (4), CI runs them as tests (`quinn/.github/workflows/rust.yml:109`); h3 only `fuzz_varint` | Pair simulator, virtual clock, seeded RNG (`quinn/quinn-proto/src/tests/util.rs:29-190`) | not found | h3spec + duvet (`h3/ci/h3spec.sh`) |
| s2n-quic | `s2n-quic-qns` | bolero (~57 files) | s2n-quic-sim, turmoil | **Kani (~41 proofs)** | differential tests vs model; duvet |
| neqo | qns | 12 cargo-fuzz targets; `disable-encryption` (`neqo/neqo-transport/Cargo.toml:45-51`) | composable sim (`neqo/test-fixture/src/sim/`) | not found | cargo-mutants in CI |
| quic-go | `interop/` | OSS-Fuzz native fuzzers | simnet + `synctest` | not found | MITM forged-packet tests |
| kazu | not found | not found | relay with drops (`kazu-quic/test/IOSpec.hs:229-250`) | not found | h3spec, QIF corpus |

Pattern: Interop runner endpoints and fuzzing are near-universal; kazu has
neither in-tree, and haproxy has no fuzzing. Deterministic simulation needs
injected time and RNG: picoquic, quinn, neqo, quic-go (synctest) and ngtcp2
have it. Only s2n-quic does formal (Kani) or differential checking.

## Q24. Design notes (most decision-relevant item per note)

- **quiche**: drop-on-full bounded queue per connection task (`router/mod.rs:256-271`). Time is not injected (`lib.rs:3059`). The library defaults are unsafe for a server (idle 0, windows 0) (`transport_params.rs:201-209`). Six of ten advisories were unbounded queues.
- **ngtcp2**: pure sans-IO with one expiry (`ngtcp2_conn.c:11638-11646`). "Glitch" rate limiters instead of per-frame counters (`ngtcp2_settings.h:36-39`). Retry forced only for multi-Initial ClientHellos (`ngtcp2_conn.c:10427-10433`). Both CVEs were in qlog.
- **picoquic**: blocked reflection source ports (`picoquic/port_blocking.c:20-60`). SERVER_BUSY close at the connection cap (`packet.c:1251-1290`). Retry above 64 half-open. Flow-control growth is unbounded by default.
- **lsquic**: mini/full connection split. Evanescent connections for stateless replies (`lsquic_pr_queue.c:246-519`). No-progress timeout. CID issuance limited to 60/min. Reassembler adapts to adversarial input.
- **msquic**: CID-embedded partition ID + per-CPU REUSEPORT/CBPF. Retry under memory pressure. One shared stateless-response limiter. Advisories cluster in path-array and CID-lifetime bookkeeping; use stable path IDs (`path.c:291-304`).
- **haproxy**: first CID = keyed hash of ODCID (no ODCID table) (`quic_cid.c:57-117`). Connected socket per connection. Lightweight `quic_conn_closed` (`quic_conn.c:1522-1531`). Many gaps (no migration, no PATH_RESPONSE).
- **quinn**: endpoint/connection split via events. `Incoming` as a first-class accept/refuse/retry/ignore value; the first Initial is decrypted only in accept (`quinn/quinn-proto/src/endpoint.rs:605-622`). Unbounded dispatcher channels are the weakness.
- **s2n-quic**: provider-per-policy with conservative defaults. One task per endpoint, so a panic is endpoint-wide. ACK every 10th packet. 5 paths, never reused.
- **neqo**: `process_multiple` returns a GSO-ready batch (`connection/mod.rs:2696-2792`). Saved-datagram pattern. The Server demux (linear scan, no reset, no limits) is not production.
- **quic-go**: bounded queues everywhere, drop on overflow. Control-frame cap kills the connection. Tokens bound to IP only. Stream credit released by the app (`RequireStreamCreditRelease`).
- **kazu**: per-/64 handshake accounting; server-wide receive byte budget; combined per-second path/CID frame limits. Weaknesses: non-CSPRNG, ~9 threads per connection, 1040-byte stream payload cap, 20 ms granularity, IW 4.

---

# Attacks

Condensed from `notes/attacks.md`; bounds and citations copied from there and
from the implementation notes.

| attack | defence | advisories (impl) | bounds used by careful implementations | sources |
|---|---|---|---|---|
| NEW_CONNECTION_ID / RETIRE_CONNECTION_ID flood (Retire Prior To + throttled cwnd) | cap queued RETIRE frames (or all control frames), close on overflow | quic-go CVE-2024-22189; quiche CVE-2024-1410, CVE-2025-7054; quinn GHSA-hmxj-32vh-65vr; msquic CVE-2026-85790, GHSA-67g9-c3p9-jmv7 | quiche 3×limit (`quiche/quiche/src/cid.rs:43`); quinn 50 (`quinn/quinn-proto/src/connection/spaces.rs:380`); neqo 16 (`neqo/neqo-transport/src/cid.rs:456`); lsquic 24 (`lsquic_full_conn_ietf.c:2300`); msquic 8×limit = 32 (`msquic/src/core/connection.c:1002,1068`); s2n-quic 6 (`peer_id_registry.rs:52`); quic-go 16384 control frames (`quic-go/framer.go:16-19`); kazu 16384 + 32/s path/CID frames (`kazu-quic/Network/QUIC/Connection/RateControl.hs:51-67`); lsquic also limits issuance to 60/min | https://seemann.io/posts/2024-03-19---exploiting-quics-connection-id-management/ |
| PATH_CHALLENGE flood → PATH_RESPONSE queue | cap or overwrite queued responses | quic-go CVE-2023-49295; quiche CVE-2023-6193; quicly CVE-2023-50247 | quiche 3 (`quiche/quiche/src/lib.rs:475`); ngtcp2 ring 4 (`ngtcp2/lib/ngtcp2_conn.h:323`); neqo 4; quinn 16, one per remote; quic-go 256; picoquic/msquic/lsquic one slot per path/tuple, overwritten; kazu 10/s | https://seemann.io/posts/2023-12-18---exploiting-quics-path-validation/ |
| Optimistic ACK (RFC 9000 §21.4) | skip packet numbers; ACK of a skipped PN, or of a PN above the largest sent, is PROTOCOL_VIOLATION | quiche CVE-2025-4820, CVE-2025-4821 | quic-go period 256 doubling to 128 Ki (`quic-go/internal/ackhandler/packet_number_generator.go:8-16`); quiche CWND-scaled random interval (`quiche/quiche/src/packet.rs:1048-1121`); quinn exponentially spaced, first within 0..64 (`quinn/quinn-proto/src/connection/spaces.rs:833-921`); msquic, ngtcp2, s2n-quic, picoquic, lsquic also skip; kazu: never-sent check only (`kazu-quic/Network/QUIC/Receiver.hs:648-655`) | RFC 9000 §21.4, §13.1 |
| ACK frames: range count, memory, CPU | bound tracked ranges; validate before use (and before logging); no pre-allocation from a range count; no O(n×m) processing | neqo GHSA-5m9j-vr32-g7j5; ngtcp2 CVE-2024-52811; quiche CVE-2025-4821; quicly GHSA-9gwh-cwmc-grjp; msquic CVE-2026-32179 | tracked ranges: s2n-quic 10, ngtcp2 32, haproxy 32, quinn 64, quic-go 64, quiche 68, picoquic 128, msquic 128, neqo 128, lsquic 1000; quinn intersects incoming ACKs with sent packets only (`quinn/quinn-proto/src/connection/mod.rs:1490-1497`) | advisories as listed |
| Stream fragmentation / reassembly (RFC 9000 §21.7) | cap pieces or gaps, not just bytes; credit flow control by largest offset | quinn GHSA-4w2j-m93h-cj5j + bypass GHSA-qfwj-vfxf-92j2, GHSA-465w-v9q3-7j98, GHSA-53rm-773f-4q8c; quicly CVE-2026-44433; s2n-quic GHSA-475v-pq2g-fp9g | quinn 1024 chunks (`quinn/quinn-proto/src/connection/assembler.rs:361`); quic-go 4096 gaps (`quic-go/frame_sorter.go:13-15`); neqo 4096 extra gaps; ngtcp2 4000 gaps or 128 + span/256 (see Contradictions); kazu 1024 fragments; quic-go copies frames <128 B | RFC 9000 §21.7, §21.8 |
| CRYPTO buffer exhaustion (incl. post-handshake 1-RTT CRYPTO) | cap per-epoch CRYPTO offset/gap; CRYPTO_BUFFER_EXCEEDED | quiche CVE-2024-1765; s2n-quic CVE-2026-10740 | lsquic 6 KiB (mini), picoquic 16 KiB, quic-go 16 KiB, quinn 16 KiB, haproxy 16 KB, msquic 32 KiB, quiche 64 KiB, ngtcp2 64 KiB, neqo 64 KiB, kazu 64 KiB, s2n-quic 128 KiB | RFC 9000 §7.5 |
| Amplification / reflection / request forgery (handshake, migration, VN) | 3× per path, counting undecryptable bytes; validate only on matching PATH_RESPONSE or handshake; VN only for ≥1200 B; never move the path on an undecryptable packet; block reflection source ports | msquic CVE-2026-103577, CVE-2026-105512; lsquic GHSA-fg6p-g89q-65wr (209×) | factor 3 (lsquic full conn 2.5); port blocklists in picoquic (`picoquic/port_blocking.c:20-60`), msquic (`msquic/src/core/binding.c:1434-1473`), s2n-quic (drop list + 10/s throttle, `provider/endpoint_limits.rs:34-35,216-228`), ngtcp2 example (`ngtcp2/examples/util.cc:360-371`); quic-go max 3 paths, 5 s eviction | QUICforge (NDSS 2023) https://www.ndss-symposium.org/ndss-paper/quicforge-client-side-request-forgery-in-quic/; RFC 9000 §8.1, §9.3.1, §21.5 |
| Stateless reset loops / oracle | reset smaller than trigger; keyed derivation from a secret CSPRNG key; rate limit | quicly CVE-2026-44434 (zero-initialised token slots) | ngtcp2 bucket 100 +1/s; picoquic 10/s; kazu 20/s; quinn 1 per 20 ms; msquic 1 per addr per 100 ms + 100/binding + 16/worker; quic-go fixed 42 B, 4-slot queue | RFC 9000 §10.3, §21.11 |
| Version negotiation (downgrade, parsing) | RFC 9368 compatible VN; robust VN/Retry parsing; servers ignore VN | msquic CVE-2023-38171, CVE-2026-88236; s2n-quic GHSA-gj4j-vp5f-86cf; neqo GHSA-hvhj-4r52-8568 (client) | quic-go drops VN at the server (`quic-go/server.go:430-440`); kazu RFC 9368 (`kazu-quic/Network/QUIC/Receiver.hs:207-248`) | RFC 9000 §21.12; RFC 9368 |
| QPACK / field-section bombs | limit **decoded** field-section size; never pre-allocate from declared lengths; bound blocked streams | quic-go CVE-2025-64702, CVE-2026-40898; quiche CVE-2026-12523, CVE-2026-12708; neqo GHSA-6w86-wgwq-rgq8, GHSA-mj42-367w-cf98; lsquic CVE-2022-30592, GHSA-5vg5 | quic-go 1 MiB decoded, incremental → 431 (`quic-go/http3/headers.go:86-107`); quiche 4096-B alloc chunks + 1.5× (`quiche/quiche/src/h3/stream.rs:41,209-213`); neqo 384 KiB; kazu decoded limit + 200-field cap (`kazu-http3/Network/QPACK/HeaderBlock/Decode.hs:80-84`) | RFC 9204 §7; RFC 9114 §10.5.1 |
| HTTP/3 control-stream / request-stream abuse | SETTINGS first and once; one control stream; cap frame sizes before buffering; GOAWAY IDs non-increasing | quiche CVE-2026-12523; haproxy CVE-2026-90678 (truncated DATA → H1 smuggling) | kazu 64 KiB control frames (`kazu-http3/Network/HTTP3/Context.hs:124-128`); quic-go SETTINGS 8 KiB; neqo SETTINGS 4 KiB; h3 buffers whole frames before checks (weakness) | RFC 9114 §6.2.1, §7.2.4, §5.2, §10.5 |
| Handshake / unauthenticated-state exhaustion, slowloris | bound per-Initial state; handshake deadline; idle timer restarted only by authenticated packets; per-source and global handshake limits | kazu 0.3.26 / 0.3.17; s2n-quic GHSA-hxq4-mx37-fqvg, CVE-2026-94450; quinn CVE-2024-45311, CVE-2026-31812; msquic CVE-2023-36435, CVE-2024-26190, CVE-2026-100219; lsquic CVE-2025-54939 | quic-go 1024 server / 256 per-conn / 32 undecryptable packets, 5 s handshake idle; kazu 1000 handshakes, 100 per /64, 10 s, 64 MiB global receive budget; quinn 65536 Incoming, 100 MiB buffered | RFC 9000 §21.2, §21.6, §21.9 |
| ICMP PTB / PMTU injection | `IP_PMTUDISC_PROBE` + DPLPMTUD | quic-go CVE-2024-53259 | `IP_MTU_DISCOVER = IP_PMTUDISC_PROBE` (`quic-go/internal/udp/conn_linux.go:163-170`); same in quiche drivers, ngtcp2, picoquic, lsquic, msquic, quinn, s2n-quic; kazu and haproxy set nothing | advisory GHSA-px8v-pp82-rcvr |

---

# Peer-driven queues and their bounds

Bounds as stated in the notes (library defaults unless the note only gives a
driver value). "unbounded" only where a note says no cap exists; "—" where
the note does not say.

| resource | quiche | ngtcp2 | picoquic | lsquic | msquic | haproxy | quinn | s2n-quic | neqo | quic-go | kazu |
|---|---|---|---|---|---|---|---|---|---|---|---|
| PATH_RESPONSE queue | 3 (`quiche/quiche/src/lib.rs:475`) | ring 4 (`ngtcp2/lib/ngtcp2_conn.h:323`) | 1 per tuple, overwritten (`frames.c:5047-5048`) | latest per path, 4 paths (`lsquic_full_conn_ietf.c:5190-5199`) | 1 per path, overwritten (`connection.c:5283-5285`) | none sent (`quic_rx.c:1121-1124`) | 16 (`quinn/quinn-proto/src/connection/paths.rs:362-386`) | not found | 4, oldest dropped (`path.rs:620`) | 256 (`quic-go/framer.go:17`) | 10/s (`RateControl.hs:56-59`) |
| peer CIDs stored (NEW_CONNECTION_ID) | local limit (2) (`cid.rs:270-273`) | 8 unused / 4 bound (`ngtcp2_dcidtr.h:41-49`) | ≤ limit + retired, ≤16 (`quicctx.c:3331-3333`) | 8 (`lsquic_full_conn_ietf.c:6407-6413`) | 4 (`connection.c:5187-5198`) | 0, ignored (`quic_rx.c:1060-1062`) | 5 (`quinn/quinn-proto/src/cid_queue.rs:125`) | 3 (`peer_id_registry.rs:611`) | 8 (`connection/mod.rs:3527-3541`) | 4 (`conn_id_manager.go:73-75`) | 5 (`Receiver.hs:896-901`) |
| pending RETIRE_CONNECTION_ID | 3×limit = 6 (`cid.rs:43`, `:306-315`) | 2 retired (`ngtcp2_dcidtr.h:41-49`) | local retired 8 (`picoquic_internal.h:110`) | 24 (`lsquic_full_conn_ietf.c:2300-2305`) | 32 (`connection.c:1068`) | n/a (1:1) | 50 (`quinn/quinn-proto/src/connection/spaces.rs:380`) | 6 (`peer_id_registry.rs:52`) | 16 (`cid.rs:456`) | via 16384 control cap (`framer.go:18`) | via 16384 control cap + 32/s (`RateControl.hs:51-67`) |
| out-of-order stream data, bytes | flow control; ≤16 MiB/stream, 24 MiB/conn (`stream/mod.rs:53`; `lib.rs:490`) | flow control | flow control; windows grow without ceiling by default (`cc_common.c:266-279`) | flow control, 1 MiB / 1.5 MiB | stream window; conn 16 MiB | flow control (≈1.47 MB stream) | 1.25 MB/stream; conn **VarInt::MAX** (`quinn/quinn-proto/src/config/transport.rs:377-378`) | 3.75 MB | 1 MiB, auto-tuned ≤10 MiB | 512 KiB, auto-tuned ≤6 MiB | 256 KiB |
| out-of-order stream data, pieces | **unbounded** (`stream/recv_buf.rs:53`) | note: none; source shows 4000 gaps (see Contradictions) | unbounded (flow control only) (`frames.c:195-204`) | adaptive: switches to hashed 4 KiB blocks >1000 frames (`lsquic_di_nocopy.c:10-96`) | 1 MiB of range structures (`recv_buffer.c:290`) | ncbuf gap-size rule (`mux_quic.c:2052-2080`) | 1024 chunks (`quinn/quinn-proto/src/connection/assembler.rs:361`) | not found | 4096 extra gaps (`recv_stream.rs:207-229`) | 4096 gaps (`frame_sorter.go:12-18`) | 1024 (`Types/Constants.hs:74-85`) |
| CRYPTO buffer per epoch | 64 KiB (`lib.rs:509`) | 65536 (`ngtcp2_conn.h:78`) | 16384 gap (`picoquic.h:155`) | 6 KiB mini conn (`lsquic_mini_conn_ietf.h:130`) | 32 KiB (`crypto.c:146-152`) | 16 KB (`quic_conn.h:148-162`) | 16 KiB (`quinn/quinn-proto/src/config/transport.rs:393`) | 128 KiB (`space/crypto_stream.rs:46`) | 64 KiB (`crypto.rs:1541-1603`) | 16 KiB (`params.go:75-76`) | 64 KiB (`Types/Constants.hs:62-70`) |
| ACK ranges tracked | 68 (`lib.rs:463`) | 32 (`ngtcp2_pkt.h:94`) | 128 (`picoquic_internal.h:126`) | 10/10/1000 (`lsquic_full_conn_ietf.c:1300-1302`) | 128 (`quicdef.h:258-261`) | 32 (`quic_ack-t.h:21`) | 64 (`quinn/quinn-proto/src/connection/spaces.rs:801-803`) | 10 (`ack/settings.rs:17`) | 128 (`tracking.rs:171-174`) | 64 (`params.go:93-99`) | 64-B ACK frame; 4096-PN dup window (`Sender.hs:335-339`; `Connection/PacketNumber.hs:39-55`) |
| sent-packet tracking | 22,000 then close (`lib.rs:503-506`) | — | packet pool 0x2000 (`sender.c:236`) | — | — | per-frame retransmit limit 10 (`quic_tune-t.h:11`) | non-ack-eliciting tail 1000 (`quinn/quinn-proto/src/connection/spaces.rs:225-253`) | — | PING if >200 unacked (`recovery/mod.rs:41-46`) | 20,000 new data / 25,000 all (`params.go:52-60`) | — |
| pending control frames | no general cap (flags / bounded sets) | — | **no cap** (`quicctx.c:4805-4835`) | — | no generic cap | not found | — | — | no explicit cap | 16384 then close (`framer.go:16-19`) | 16384 then close (`RateControl.hs:61-67`) |
| undecryptable packets buffered | 10 (`lib.rs:485`) | 4 (`ngtcp2_conn.h:73`) | 10 (`picoquic_internal.h:95`) | 1 / 2; 32 pending promotion (`lsquic_mini_conn_ietf.h:112-113`) | 15 per space (`quicdef.h:228`) | — | 10 MiB per Incoming, 100 MiB total (`quinn/quinn-proto/src/config/mod.rs:252-253`) | — | — | 32 (`params.go:12`) | 32 per level (`Types/Constants.hs:89-94`) |
| half-open connections | **none** (tokio-quiche accept queue 1024) | none found | none (Retry above 64) (`packet.c:168`) | 1,000,000 (`lsquic.h:352`) | none (Retry by memory) | backlog/2 per listener (`quic_sock.c:1071-1083`) | 65536 Incoming (`quinn/quinn-proto/src/config/mod.rs:251`) | none by default | not found | none found (time-bounded 5 s / 10 s) | 1000, 100 per /64 (`Config.hs:202-216`) |
| streams (peer-initiated, bidi / uni) | core 0/0; drivers 100/100 | lib 0/0; example 100/3 | 512/512 | 100/3 | 0/0 (app sets); concurrent | 100/3 | 100/100 | 100/100 | 100/100 | 100/100 | 64/10 |

---

# Contradictions and doubtful claims

## Between notes, or within a note

1. **ngtcp2 reassembly: the note says "bounded by flow control only" (ngtcp2.md
   Q11), but the source has a gap cap.** `ngtcp2/lib/ngtcp2_strm.c:123-133`
   (`strm_rob_heavily_fragmented`: `ngap >= 4000 || ngap > 128 + span /
   NGTCP2_MIN_STREAM_DATALEN`, with `NGTCP2_MIN_STREAM_DATALEN` = 256 at
   `ngtcp2/lib/ngtcp2_pkt.h:141`). Exceeding it returns `NGTCP2_ERR_INTERNAL`
   (`ngtcp2_strm.c:156-158`). quinn's assembler comment also says "ngtcp2 uses
   a threshold of 4000" (`quinn/quinn-proto/src/connection/assembler.rs:217`).
   attacks.md §5 lists ngtcp2's gap cap as "not verified".
2. **neqo ACK advisory fix version.** attacks.md §4 says GHSA-5m9j-vr32-g7j5 was
   "fixed neqo-transport 0.6.9"; neqo.md Q12 says "neqo 0.7.0 / Firefox 124".
   Not resolved here (no web access used).
3. **attacks.md §5 says lsquic/msquic/picoquic gap caps are "not verified".**
   lsquic.md documents the adaptive reassembler (`lsquic_di_nocopy.c:10-96`)
   and msquic.md a 1 MiB range-structure cap (`recv_buffer.c:290`).
   picoquic.md confirms there is none ("flow control only").
4. **attacks.md §1, picoquic: "peer-side cap not verified".** picoquic.md cites
   it, and I confirmed it: `picoquic/picoquic/quicctx.c:3331-3332` (≤ limit +
   retired, ≤ 2×limit → CONNECTION_ID_LIMIT_ERROR).
5. **attacks.md §2, picoquic: "suppresses repeated PATH_RESPONSE
   (`frames.c:3605`)".** That line decides whether a *sent* PATH_RESPONSE is
   retransmitted (`picoquic_should_repeat_path_response_frame`), and it does
   not bound a queue. The bound is the single per-tuple slot that a new
   challenge overwrites (`frames.c:5047-5048`), as picoquic.md says.
6. **attacks.md §15 lists quinn GHSA-6pp4-4cxf-xf88 (`recv_single()` spin);
   quinn.md's advisory table does not.** quinn.md scoped its table to
   quinn-proto RustSec entries. `recv_single` is in quinn-udp
   (`quinn/quinn-udp/src/unix.rs:553`, with regression tests at `:1088`,
   `:1119`), so the advisory is plausibly quinn-udp's. That makes quinn.md's
   "every advisory is fixed by 0.11.19" incomplete for the I/O crate. quiche
   also has a `recv_single` (`quiche/quiche/src/lib.rs:3056`), so the name
   alone does not identify the project; the GHSA page was not fetched.
7. **attacks.md §15 describes msquic CVE-2026-62815 as "RCE (… unspecified)",
   while msquic.md Q12 gives it as a path-creation UAF ("Guard path
   promotion").** The two descriptions differ in specificity, not in fact.
8. **Seemann URL forms differ.** picoquic.md uses
   `…/2024-03-19-exploiting-quics-connection-id-management` and attacks.md uses
   `…/2024-03-19---exploiting-…`. At most one is correct; not checked.
9. **neqo doc comment vs code** (neqo.md Q17, confirmed):
   `INITIAL_LOCAL_MAX_DATA` is documented as "16 times" the stream window
   (`neqo/neqo-transport/src/connection/params.rs:63`), but the code uses
   `CONNECTION_FACTOR = 2` (`:52`, `:70`).
10. **picoquic `initial_max_stream_data_bidi_remote = 65635`** (picoquic.md
    Q17, confirmed at `picoquic/picoquic/quicctx.c:1442`). This looks like a
    typo for 65535, and it is the server's request-stream window.
11. **msquic quicdef.h comment typo:** `QUIC_MAX_RANGE_ALLOC_SIZE 0x100000 //
    1084576` (`msquic/src/core/quicdef.h:258`); 0x100000 is 1048576.
    Cosmetic, but msquic.md's "1 MiB" is the correct reading.
12. **ngtcp2 ACK ranges "32"** (ngtcp2.md) is `NGTCP2_MAX_ACK_RANGES`, but the
    tracker stores `NGTCP2_MAX_ACK_RANGES + 1` = 33 entries
    (`ngtcp2/lib/ngtcp2_acktr.h:41`). The difference is minor.
13. **lsquic GOAWAY semantics.** lsquic.md flags that lsquic sends the highest
    *received* request ID (`lsquic_full_conn_ietf.c:3302-3305`, confirmed).
    Under RFC 9114 §5.2 that ID itself would count as rejected. This is a
    behavioural doubt about lsquic, not a note error.
14. **haproxy migration check uses its own parameter.** haproxy.md says
    `qc_handle_conn_migration` tests the listener's own
    `disable_active_migration` (`haproxy/src/quic_conn.c:1420`, confirmed)
    while quoting RFC text about the peer's. This is a doubt about haproxy's
    logic, and the note is right.

## Spot-checks of cited lines (read in the source trees)

Result legend: **pass** = the cited line says what the note claims;
**imprecise** = the claim holds but the citation is loose; **fail** = the line
contradicts the claim.

| # | claim (note) | cited location | result |
|---|---|---|---|
| 1 | quiche reads `Instant::now()` in recv/send (quiche) | `quiche/quiche/src/lib.rs:3059`, `:4015` | pass |
| 2 | quiche TP defaults idle 0, windows 0, streams 0, limit 2 | `quiche/quiche/src/transport_params.rs:201-213` | pass |
| 3 | quiche MAX_ACK_RANGES 68 | `quiche/quiche/src/lib.rs:463` | pass |
| 4 | quiche PATH_CHALLENGE queue 3 | `quiche/quiche/src/lib.rs:475`; `path.rs:440-447` | pass (extra challenges discarded) |
| 5 | quiche 10 undecryptable, 22,000 sent packets, 64 KiB CRYPTO | `quiche/quiche/src/lib.rs:485`, `:505-506`, `:509` | pass |
| 6 | quiche retired-CID bound 3×limit | `quiche/quiche/src/cid.rs:43`, `:306-315` | pass |
| 7 | attacks.md quiche challenge queue at `path.rs:263,306` | `quiche/quiche/src/path.rs:263`, `:306` | pass (constructor parameter and max_len) |
| 8 | quiche ACK of never-sent PN → InvalidAckRange | `quiche/quiche/src/lib.rs:8545-8555` | pass |
| 9 | quiche switches path on non-probing largest PN, no validation check | `quiche/quiche/src/lib.rs:3809-3823` | pass |
| 10 | quiche: no fragment-count cap in RecvBuf | `quiche/quiche/src/stream/recv_buf.rs:53` (+ grep of file) | pass |
| 11 | ngtcp2 buffered rx pkts 4, CRYPTO 65536, SCID pool 8, token 512 | `ngtcp2/lib/ngtcp2_conn.h:73`, `:78`, `:85`, `:98` | pass |
| 12 | ngtcp2 ACK ranges 32 | `ngtcp2/lib/ngtcp2_pkt.h:94`; `ngtcp2_acktr.h:41` | pass (tracker holds 33) |
| 13 | ngtcp2 PATH_CHALLENGE ring 4 | `ngtcp2/lib/ngtcp2_conn.h:323` | pass |
| 14 | ngtcp2 defaults: CUBIC, ack_thresh 2, 1452, no handshake timeout | `ngtcp2/lib/ngtcp2_settings.c:47-51` | pass |
| 15 | ngtcp2 glitch limiter 10000 / 330 per s | `ngtcp2/lib/ngtcp2_settings.h:36-39` | pass |
| 16 | ngtcp2 example reset bucket 100 | `ngtcp2/examples/server_base.h:185`; `server.cc:2054-2058` | pass |
| 17 | ngtcp2 forces Retry for multi-packet ClientHello without token | `ngtcp2/lib/ngtcp2_conn.c:10426-10433` | pass |
| 18 | ngtcp2 IW = min(10 MSS, max(2 MSS, 14720)) | `ngtcp2/lib/ngtcp2_cc.c:38-41` | pass |
| 19 | ngtcp2 reset token HKDF(secret, salt=CID, "stateless_reset") | `ngtcp2/crypto/shared.c:932-946` | pass |
| 20 | ngtcp2 out-of-order stream data "flow control only" | (no citation; searched `ngtcp2/lib/ngtcp2_strm.c`) | **fail**: gap cap at `ngtcp2_strm.c:123-133` (item 1 above) |
| 21 | picoquic TP defaults incl. 65635, 512/512, limit 8 | `picoquic/picoquic/quicctx.c:1438-1457` | pass |
| 22 | picoquic reset 100 ms, undecryptable 10, half-open 64, stateless queue 32, retired 8, SACK 128 | `picoquic/picoquic/picoquic_internal.h:90-126` | pass |
| 23 | picoquic peer CID cap | `picoquic/picoquic/quicctx.c:3331-3333` | pass |
| 24 | picoquic CRYPTO gap 16384; initial MTU 1252/1232; reset min 39 | `picoquic/picoquic/picoquic.h:150-155` | pass |
| 25 | picoquic Retry when half-open ≥ threshold | `picoquic/picoquic/packet.c:168-171` | pass |
| 26 | picoquic PATH_RESPONSE one slot per tuple | `picoquic/picoquic/frames.c:5047-5048` | pass |
| 27 | attacks.md picoquic "suppresses repeated PATH_RESPONSE" | `picoquic/picoquic/frames.c:3605` | imprecise (retransmission decision, not a queue bound; item 5) |
| 28 | lsquic max inchoate 1,000,000 | `lsquic/include/lsquic.h:352` | pass |
| 29 | lsquic stateless reset off; honour off | `lsquic/include/lsquic.h:364-370` | pass |
| 30 | lsquic ECN off | `lsquic/include/lsquic.h:408` | pass |
| 31 | lsquic full-conn amplification 2.5× | `lsquic/src/liblsquic/lsquic_send_ctl.c:2386-2402` | pass |
| 32 | lsquic retire cap 24, abort | `lsquic/src/liblsquic/lsquic_full_conn_ietf.c:2300-2305` | pass (CONNECTION_ID_LIMIT_ERROR) |
| 33 | lsquic peer CIDs > 8 → error | `lsquic/src/liblsquic/lsquic_full_conn_ietf.c:6407-6413` | pass |
| 34 | lsquic GOAWAY carries highest received ID | `lsquic/src/liblsquic/lsquic_full_conn_ietf.c:3300-3305` | pass |
| 35 | lsquic ACK history 10/10/1000 | `lsquic/src/liblsquic/lsquic_full_conn_ietf.c:1300-1302` | pass |
| 36 | msquic ack_delay_exponent 8 | `msquic/src/core/quicdef.h:432`; `connection.c:2400-2403` | pass |
| 37 | msquic range caps (128 ACK sub-ranges, 1 MiB alloc) | `msquic/src/core/quicdef.h:258-261` | pass (comment typo, item 11) |
| 38 | msquic reset token = hash(CID) per partition, first 16 B | `msquic/src/core/library.c:2858-2882` | pass (HMAC keying is in `partition.c`, not opened) |
| 39 | msquic optimistic-ACK detection via skipped PN | `msquic/src/core/loss_detection.c:1324-1332` | pass |
| 40 | msquic retired CID caps 8×limit (=32), silent abort | `msquic/src/core/connection.c:1002-1009`, `:1068-1075` | pass |
| 41 | msquic Retry by memory fraction 65/65535 | `msquic/src/core/binding.c:1306-1309`; `quicdef.h:163` | pass |
| 42 | msquic peer streams default 0 | `msquic/src/core/settings.c:84-89` | pass |
| 43 | msquic PATH_RESPONSE single slot overwritten | `msquic/src/core/connection.c:5283-5285` | pass |
| 44 | msquic min_ack_delay "always sent" | `msquic/src/core/connection.c:2380-2393` | pass (flag always set; value 0 under polling execution) |
| 45 | haproxy drops datagrams on its own disable_active_migration | `haproxy/src/quic_conn.c:1420-1423` | pass |
| 46 | haproxy server TP disable_active_migration = 1, limit 8 | `haproxy/src/quic_tp.c:100-105` | pass |
| 47 | haproxy ACK ranges 32 | `haproxy/include/haproxy/quic_ack-t.h:21` | pass |
| 48 | haproxy ignores NEW_CONNECTION_ID and PATH_* frames | `haproxy/src/quic_rx.c:1060-1062`, `:1121-1124` | pass |
| 49 | haproxy VN not rate-limited | `haproxy/src/quic_tx.c:1140` | pass |
| 50 | haproxy Retry threshold 100 | `haproxy/include/haproxy/quic_tune-t.h:20` | pass |
| 51 | haproxy GSO, pacing, sock-per-conn on by default | `haproxy/src/cfgparse-quic.c:37-38` | pass |
| 52 | quinn TransportConfig defaults (VarInt::MAX, 100/100, 16 KiB CRYPTO, CUBIC, 333 ms) | `quinn/quinn-proto/src/config/transport.rs:364-407` | pass |
| 53 | quinn pending retired CIDs 50 | `quinn/quinn-proto/src/connection/spaces.rs:342-353`, `:380` | pass |
| 54 | quinn assembler MAX_CHUNKS 1024, compact at 2048 | `quinn/quinn-proto/src/connection/assembler.rs:215-219`, `:361`, `:373` | pass |
| 55 | quinn PATH_RESPONSE 16, one per remote | `quinn/quinn-proto/src/connection/paths.rs:362-386` | pass |
| 56 | quinn keeps CC only for IPv4 same-IP | `quinn/quinn-proto/src/connection/mod.rs:3066-3072` | pass |
| 57 | s2n-quic ACK every 10th packet | `s2n-quic/quic/s2n-quic-transport/src/ack/ack_manager.rs:326-334` | pass |
| 58 | s2n-quic CRYPTO 128 KiB | `s2n-quic/quic/s2n-quic-transport/src/space/crypto_stream.rs:46` | pass |
| 59 | s2n-quic stateless reset disabled by default | `s2n-quic/quic/s2n-quic/src/provider/stateless_reset_token.rs:22-24`, `:78` | pass |
| 60 | s2n-quic ACK ranges 10; PING every 4 | `s2n-quic/quic/s2n-quic-core/src/ack/settings.rs:13`, `:17` | pass |
| 61 | s2n-quic MAX_ALLOWED_PATHS 5 | `s2n-quic/quic/s2n-quic-transport/src/path/manager.rs:38` | pass |
| 62 | neqo linear CID scan; no stateless reset | `neqo/neqo-transport/src/server.rs:457-470` | pass |
| 63 | neqo ValidateAddress::Never default | `neqo/neqo-transport/src/server.rs:154` | pass |
| 64 | neqo initial RTT 100 ms, granularity 1 ms | `neqo/neqo-transport/src/rtt.rs:25-27` | pass |
| 65 | neqo max_ack_delay 20 ms, ACK tolerance 1 | `neqo/neqo-transport/src/tracking.rs:161`, `:170` | pass |
| 66 | neqo token lifetimes 5 s / 24 h; rotation TODO | `neqo/neqo-transport/src/addr_valid.rs:125-128` | pass |
| 67 | quic-go maxPathResponses 256, maxControlFrames 16384 | `quic-go/framer.go:16-19`, `:125-139` | pass |
| 68 | quic-go 1452 B receive buffers (truncation) | `quic-go/internal/protocol/protocol.go:112`; `internal/udp/conn_oob.go:149` | pass |
| 69 | quic-go IW 32, β 0.7 | `quic-go/internal/congestion/reno_sender.go:16-18` | pass |
| 70 | quic-go reset only with key, >42 B, queue | `quic-go/transport.go:667-684` | pass |
| 71 | quic-go maxPaths 3, 5 s eviction | `quic-go/path_manager.go:20-29` | pass |
| 72 | kazu CIDs from `System.Random.randomIO` | `kazu-quic/Network/QUIC/Utils.hs:21`, `:43-47` | pass |
| 73 | kazu stream payload ≤ 1200 − 160 = 1040 | `kazu-quic/Network/QUIC/Sender.hs:589-590`; `Types/Constants.hs:11`, `:15` | pass (cited range `:586-590` also includes an unrelated `threshold`; imprecise) |
| 74 | kazu timer 10 ms, kGranularity 20 ms, IW 4× | `kazu-quic/Network/QUIC/Recovery/Constants.hs:8-35` | pass |
| 75 | kazu RecvQ 4096 per conn, 64 MiB shared TVar | `kazu-quic/Network/QUIC/Types/Queue.hs:24-32`, `:62-67` | pass |
| 76 | kazu 32/s path+CID frames, 10/s PATH_RESPONSE, 16384 control, 20/s resets | `kazu-quic/Network/QUIC/Connection/RateControl.hs:51-71` | pass |

Totals: 76 checks. One **failed** (#20, ngtcp2 reassembly "flow control only").
Two were **imprecise** citations whose claims still hold (#27, #73). The
rest pass.
