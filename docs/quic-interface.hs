{- | The interfaces of docs/quic-design.md, written as Haskell so that the
compiler checks them and every behaviour the note promises can be traced
to a constructor (the table in the note, "The interface, checked").

Types only. Where step 2 built a piece (the connection core's
handshake and the connection's shell), its shape here is the built one,
brought up to date in part 3.3d (2026-12-05), and HTTP/3's is that of part
7f (2027-01-02); the rest (paths) is still the design. Check with:

  nix develop -c ghc -fno-code -Wall docs/quic-interface.hs

Type-checking shows the pieces fit; it can't show that every input has a
producer and every output a consumer. For what is built, the shells'
compilation and InterfaceTests in hyperdrive-quic-shell check that (part
5c); before, the flow tests of a spike did.

Shape (Q2, decided 2026-12-02):

* The connection core, the endpoint and HTTP/3 are pure values with a
  step that takes the time and an input, as HTTP/1.1's and HTTP/2's cores
  are. They hold all protocol logic, including which key opens a packet,
  packet-number recovery and key phases.
* The connection's shell, in its own package `hyperdrive-quic-shell`
  (part 3, D3), does the cryptography and TLS through `hyperdrive-tls`
  and AWS-LC, and nothing else. It is concrete IO, not a record of
  operations with a null version for tests (decided 2026-12-04, part
  3.3): the core's tests run without crypto, and the shell's with
  AWS-LC on both sides. The endpoint's shell is in the same package
  and of the same kind (part 5c).
* Randomness comes from `RAND_bytes`, through the shells.
* Time is monotonic nanoseconds, stamped by the dispatcher when
  `recvmsg` returns, and passed to every step.
-}
module QuicInterface where

import Control.Exception (SomeException)
import Data.ByteString (ByteString)
import Data.Word (Word8, Word16, Word32, Word64)

------------------------------------------------------------------------
-- From the other packages, abstract here

data Packet         -- Hyperdrive.QUIC.Packet: a packet as parsed, header protection still on
data ConfigSettings -- Hyperdrive.TLS: certificates, groups, suites, ALPN
data TLSError       -- Hyperdrive.TLS

------------------------------------------------------------------------
-- Common types

-- | Monotonic time in nanoseconds. Every step takes it (third review
-- CONCERN 3); only the deadline handed to the timer is rounded up to 1 ms.
newtype Time = Time Word64 deriving (Eq, Ord, Show)

-- | An IP address and port, IPv4-mapped IPv6 addresses already unmapped.
data Address = Address { addrIP :: IP, addrPort :: Word16 } deriving (Eq, Ord, Show)
data IP = IPv4 Word32 | IPv6 Word64 Word64 deriving (Eq, Ord, Show)

-- | The two ends of a path: ours from IP_PKTINFO, theirs from recvmsg.
-- Datagrams arrive with addresses, not path IDs: the core decides which
-- path an address belongs to, and gives a new address a path only for a
-- packet that authenticates (Q10; third review ERROR 1).
data PathInfo = PathInfo { pathLocal :: Address, pathRemote :: Address }
  deriving (Eq, Ord, Show)

newtype ConnectionId = ConnectionId ByteString deriving (Eq, Ord, Show)
newtype ResetToken = ResetToken ByteString deriving (Eq, Ord, Show)   -- 16 octets
newtype StreamId = StreamId Word64 deriving (Eq, Ord, Show)
newtype ErrorCode = ErrorCode Word64 deriving (Eq, Show)

-- | An encryption level, named by its packet-number space. No 0-RTT
-- (excluded).
data SpaceKind = InitialSpace | HandshakeSpace | ApplicationSpace deriving (Eq, Ord, Show, Enum, Bounded)
type Level = SpaceKind

-- | RFC 9218's two parameters, from `hyperdrive-schedule` (Q1).
data Priority = Priority { urgency :: Word8, incremental :: Bool } deriving (Eq, Show)

------------------------------------------------------------------------
-- Keys

-- | One direction's packet-protection keys held in C (key, IV,
-- header-protection key), named by a number the shell allocates from a
-- counter in its key table and reports in `TlsKeys` and `KeysDerived`.
-- Haskell never sees the secrets (Q4). The core keeps the names for
-- every level and 1-RTT generation and chooses among them; the shell
-- only uses the one it is given, so key-phase logic stays in the pure
-- core (third review ERROR 3).
newtype KeyId = KeyId Word64 deriving (Eq, Ord, Show)

data Direction = Read | Write deriving (Eq, Show)

-- | A 1-RTT read key's generation relative to the current one (RFC 9001
-- Section 6.5).
data Generation = Previous | Current | Next deriving (Eq, Show)

------------------------------------------------------------------------
-- What passes between the core and the shell

-- | What TLS answered. The shell turns AWS-LC's callbacks into these:
-- the keys it made, then what it wrote, then whether it completed (the
-- order AWS-LC gives them).
data TlsEvent
  = TlsSend Level ByteString                   -- handshake octets to send in CRYPTO frames
  | TlsKeys Level Direction KeyId              -- keys installed in C
  | TlsDone ByteString ByteString              -- the ALPN agreed, the peer's transport parameters (raw)
  | TlsAlert Word8                             -- becomes 0x0100 + alert (RFC 9001 §4.8)
  | TlsFailed                                  -- a failure without an alert: 0x0128
  deriving (Show)

-- | A plaintext packet the core built, for the shell to seal: the AEAD
-- over the payload with the header as associated data, then header
-- protection (RFC 9001 §5.3, §5.4).
data OutPacket = OutPacket
  { outLevel    :: Level                       -- for `SendFailed`, with the number
  , outKey      :: KeyId
  , outNumber   :: Word64
  , outHeader   :: ByteString                  -- unprotected, up to and including the packet number
  , outPnOffset :: Int                         -- where the packet number starts in the header
  , outPayload  :: ByteString                  -- frames, padding included; the tag is added in sealing
  } deriving (Show)

-- | One datagram: its packets, coalesced in order.
newtype OutDatagram = OutDatagram [OutPacket] deriving (Show)

-- | Before header protection is removed (`admitPacket`): the key to
-- remove it with, or why the packet goes no further.
data Admit
  = Unmask KeyId
  | Buffer                                     -- 1-RTT before its keys: given back as `PacketBuffered` (Q9: at most 10)
  | Refuse DropReason
  deriving (Eq, Show)

-- | What a packet was opened as: given back with `PacketOpened` or
-- `PacketUndecryptable`.
data Opening = Opening
  { opLevel      :: Level
  , opNumber     :: Word64                     -- the full packet number (RFC 9000 Appendix A.3)
  , opGeneration :: Generation
  , opFirst      :: Word8                      -- the first octet, header protection removed
  , opScid       :: ConnectionId               -- a long header's Source Connection ID; empty for 1-RTT
  } deriving (Eq, Show)

-- | After header protection is removed (`planOpen`): the key to open
-- with, or why to drop.
data OpenPlan
  = OpenWith KeyId Opening
  | DropPacket DropReason
  deriving (Eq, Show)

------------------------------------------------------------------------
-- The connection core (pure)

data Conn                                      -- abstract

-- | Everything a server connection starts with, from the endpoint's
-- acceptance (third review ERROR 4).
data NewConn = NewConn
  { ncHandle       :: ConnHandle
  , ncPath         :: PathInfo
  , ncOurId        :: (ConnectionId, ResetToken)  -- our first ID, already routed
  , ncOriginalDcid :: ConnectionId                -- original_destination_connection_id (RFC 9000 §7.3)
  , ncRetryScid    :: Maybe ConnectionId          -- retry_source_connection_id, after a Retry
  , ncClientScid   :: ConnectionId
  , ncValidated    :: Bool                        -- the address came with a valid Retry token
  , ncEntropy      :: ByteString                  -- the first entropy (skipped packet numbers, ...); built in 4a-ii
  } deriving (Show)

-- | A client connection, for tests (step 2, part 3).
data ClientStart = ClientStart
  { clPath       :: PathInfo
  , clDcid       :: ConnectionId                  -- random, at least 8 octets (RFC 9000 §7.2)
  , clScid       :: ConnectionId
  , clServerName :: ByteString
  } deriving (Show)

-- | Settings the core needs (limits, windows, timeouts of Q9, Q13),
-- and the initial RTT, 333 ms unless a test shortens it (RFC 9002
-- §6.2.2; part 4).
data ConnSettings = ConnSettings deriving (Show)

-- | A server connection. Its first output is `InitialKeys`.
newConn :: ConnSettings -> Time -> NewConn -> (Conn, [Output])
newConn = undefined

-- | A client connection, for tests: `InitialKeys`, then an empty
-- `TlsProvide` that makes TLS write the ClientHello. `Left` for a
-- Destination Connection ID under 8 octets.
newClient :: ConnSettings -> Time -> ClientStart -> Either String (Conn, [Output])
newClient = undefined

-- | Our transport parameters, encoded, which the shell gives TLS before
-- its first step.
ourTransportParameters :: Conn -> ByteString
ourTransportParameters = undefined

-- | The connection's pure step.
step :: Time -> Input -> Conn -> (Conn, [Output])
step = undefined

-- | Before header protection is removed: the path it came by (step 5,
-- part 5d-iii: whether a peer may be there), the datagram's size, the
-- Destination Connection ID of its first packet, and the packet as
-- parsed. Which key unmasks it, whether it waits for keys, or why it is
-- dropped (no keys, keys discarded, not our ID, a short Initial
-- datagram, a duplicate Retry's, and so on).
admitPacket :: Conn -> PathInfo -> Int -> ByteString -> Packet -> Admit
admitPacket = undefined

-- | After header protection is removed: the packet, its first octet,
-- and the truncated packet number and its length. The full packet
-- number (RFC 9000 Appendix A.3) and the key, by key phase for 1-RTT
-- (RFC 9001 §6.5); or why to drop (wrong path, before confirmation).
planOpen :: Conn -> Packet -> Word8 -> Word64 -> Int -> OpenPlan
planOpen = undefined

-- | The shell tops the core's entropy up by this many octets before a
-- step ('addEntropy'), so no step waits for randomness. Tests feed a
-- fixed sequence. Built in step 4, part 4a-ii.
entropyWanted :: Conn -> Int
entropyWanted = undefined

-- | Random octets for the core, before a step and not as a step's input:
-- a step of its own would run the timers and send before the input it
-- was for (4a-ii).
addEntropy :: ByteString -> Conn -> Conn
addEntropy = undefined

------------------------------------------------------------------------
-- The connection's shell (hyperdrive-quic-shell: IO over AWS-LC)

-- | The TLS configuration and the core's settings, made once and shared
-- by connections. TLS's ALPN list is the core's, so the two cannot
-- disagree.
data ShellConfig                               -- abstract

newShellConfig :: ConfigSettings -> ConnSettings -> IO (Either TLSError ShellConfig)
newShellConfig = undefined

-- | A connection: the core, its TLS session, its keys by `KeyId`, one
-- receive buffer reused for every datagram (whatever the core keeps is
-- copied out first), and the replays waiting for the datagram being
-- read to be done.
data Shell                                     -- abstract

-- | What every entry point gives back: the datagrams to send, in order,
-- and the outputs the shell does not consume. The shell performs
-- `InitialKeys`, `TlsProvide`, `DeriveNextKeys`, `KeysDiscard`,
-- `HandshakeConfirmed`, `Transmit` (sealed into the datagrams) and
-- `Replay` itself, stepping the core with each answer, so each
-- packet's outputs, TLS included, are done before the next packet of
-- its datagram is admitted.
type Sent = ([Outgoing], [Output])

-- | A datagram to send, with its packets for `SendFailed`; none for a
-- CONNECTION_CLOSE.
data Outgoing = Outgoing
  { outPath :: PathInfo, outOctets :: ByteString, outPackets :: [(Level, Word64)] }

-- | A server connection: `newConn`, our transport parameters into TLS,
-- then its first outputs performed.
newServer :: ShellConfig -> Time -> NewConn -> IO (Shell, Sent)
newServer = undefined

-- | A client connection, for tests, with the server's name for SNI.
-- (`Hyperdrive.QUIC.Shell.newClient`; primed here, where the core's has
-- the name.)
newClient' :: ShellConfig -> Time -> ClientStart -> IO (Either String (Shell, Sent))
newClient' = undefined

-- | A datagram on the connection's path: `DatagramArrived`, then each
-- packet in turn. Parser discards and the core's refusals become
-- `PacketDropped` if the datagram's first packet, and are only counted
-- (`Dropped`) if a later one; a 1-RTT packet before its keys `PacketBuffered` (a
-- copy, still protected); a Retry with a good integrity tag (RFC 9001
-- §5.8) `RetryReceived`; the rest `PacketOpened` or
-- `PacketUndecryptable`. The walk goes on past a packet it cannot use
-- (RFC 9000 §12.2).
receive :: Shell -> Time -> PathInfo -> ByteString -> IO Sent
receive = undefined

-- | Any other input: `Timeout`, `Probe`, `Shutdown`, and later the
-- endpoint's, HTTP/3's and the driver's.
input :: Shell -> Time -> Input -> IO Sent
input = undefined

-- | Frees TLS and every key still held.
closeShell :: Shell -> IO ()
closeShell = undefined

data Input
  -- Datagrams, through `receive`. Every frame of a packet is decoded
  -- and checked before any is acted on (second review CONCERN 12).
  = DatagramArrived PathInfo Int                 -- size: amplification credit for a path we already have (Q10)
  | PacketOpened PathInfo Opening ByteString     -- plaintext frames
  | PacketUndecryptable PathInfo Opening
      -- counts toward the integrity limit (Q4). The stateless-reset
      -- comparison (RFC 9000 §10.3.1, step 5) is the shell's: the
      -- datagram's last 16 octets against the client's reset tokens,
      -- where the walk gives this, `PacketDropped TooShortToSample`, or
      -- `PacketDropped WrongConnectionId`, as ngtcp2, quinn, quiche and
      -- picoquic check it; a match becomes `PeerReset`
  | PacketDropped DropReason                     -- a parser discard, or `admitPacket`'s or `planOpen`'s refusal, of a datagram's first packet: counted
  | PacketBuffered PathInfo Time ByteString      -- a 1-RTT packet's octets, still protected, and when it arrived
  | RetryReceived ConnectionId ByteString        -- a Retry whose tag the shell checked: its Source Connection ID, its token
  | PeerReset                                    -- the client's reset token matched (Q6)
  -- Crypto, from the shell
  | Tls [TlsEvent]
  | KeysDerived KeyId KeyId                      -- old, next: the answer to `DeriveNextKeys`
  -- Timers and randomness
  | Timeout
  -- From the endpoint
  | LocalIds [(ConnectionId, ResetToken)]        -- more of our IDs, already routed (answers `WantIds`)
  -- From HTTP/3 (or the test-only HTTP/0.9 responder)
  | StreamSend StreamId [ByteString] Bool        -- fin
  | StreamConsumed StreamId Int                  -- credit given back as the handler reads (D6)
  | StreamRelease StreamId
      -- exactly once per peer bidirectional stream (R9: unidirectional
      -- streams get none), when its handler returns or HTTP/3 refuses
      -- it, after our response ended (a fin or StreamReset); HTTP/3
      -- sends StopSending first if the body is unread (part 3c). The
      -- stream is freed once both parts are terminal, and MAX_STREAMS
      -- rises (Missing 2; third review CONCERN 2)
  | StreamReset StreamId ErrorCode               -- our RESET_STREAM: what is held dropped; may open our next stream (R10)
  | StopSending StreamId ErrorCode               -- the application reads no more: credit back, the frame
                                                 -- unless all arrived or the peer reset (R2, part 3b-ii)
  | StreamPriority StreamId Priority             -- RFC 9218 (Q17); ignored for a stream not open (R18)
  | Probe Word64
      -- the application's PING, with a number: one ack-eliciting packet
      -- at the highest level with keys (as quinn's `ping`), not loss
      -- recovery's probe; answered by `ProbeAcked` with the number, at
      -- the first acknowledgement of a PING carrying it, for GOAWAY's
      -- round trip (Q17); its PING sent again while its packets are lost
      -- (step 4, part 4b-ii)
  -- From the driver
  | Sent PathInfo Int                              -- datagrams of the last Transmit written; the rest count as lost
  | SendFailed PathInfo [(Level, Word64)] Int    -- too large for the socket: the packets' numbers, and its octets
  | Shutdown ErrorCode ByteString                -- an application close (0x1d): its code and reason (part 4)
  | RefuseHandshake                              -- the server stops: CONNECTION_REFUSED before the handshake is complete (6a)
  | ServerFailed                                 -- the code around the connection threw: INTERNAL_ERROR (6a)
  deriving (Show)


-- | A stream used against R12 (part 3b-i) or the stream rules (part
-- 3b-ii): closed with INTERNAL_ERROR. Inputs once closing are ignored
-- before any of these is looked for.
data Misuse
  = SentBeforeWritable StreamId                  -- octets while a send waits for its `StreamWritable`
  | SentAfterEnd StreamId                        -- a send after the fin or our reset
  | NotOpened StreamId                           -- past the next of its type, ours, or the peer's not opened
  | ReceiveOnly StreamId                         -- a send or reset on the peer's unidirectional stream
  | SendOnly StreamId                            -- `StopSending` on our unidirectional stream
  | ServerBidirectional StreamId                 -- a server's own bidirectional stream (RFC 9114 §6.1)
  | BeforeHandshake StreamId                     -- our stream before `TlsDone`: the peer's limits unknown
  | CodeTooLarge ErrorCode                       -- past 2^62 - 1: no frame carries it
  | NotReleasable StreamId                       -- StreamRelease for ours or the peer's unidirectional stream (3c)
  | ReleasedTwice StreamId                       -- a second StreamRelease
  | ReleasedOpen StreamId                        -- StreamRelease before our sending part ended
  deriving (Eq, Show)

data StreamKind = Bidirectional | Unidirectional deriving (Eq, Ord, Show)

data Output
  = Transmit PathInfo [OutDatagram]
      -- all but the last of one size: GSO's rule (Q16).
      -- A path is named by its two addresses throughout (step 5)
      -- A step's key discards come after its `Transmit`, so the
      -- coalesced Initial that a client's first Handshake packet
      -- follows is sealed before its keys go (part 3.3c)
  | Deadline Time                                -- the earliest of every timer (Q2)
  | InitialKeys ConnectionId
      -- answered with `Tls` and both Initial keys for the role: at
      -- `newConn`, and at a client after a Retry, from its Source
      -- Connection ID (RFC 9001 §5.2), then the step's last output
  | TlsProvide Level ByteString                  -- CRYPTO octets for TLS, in order: one at most a packet, its last output
  | DeriveNextKeys KeyId                         -- answered with `KeysDerived` (Q4); last too
  | KeysDiscard KeyId                            -- Initial, Handshake, old 1-RTT (RFC 9001 §4.9, §6.5)
  | HandshakeConfirmed                           -- at a server, the shell frees TLS (Q4)
  | Replay [(PathInfo, Time, ByteString)]
      -- buffered 1-RTT packets, once their keys are in and the
      -- handshake complete: the shell admits each again after the
      -- datagram being read is done
  -- Paths
  | PathNew PathInfo                             -- heard from
  | PathValidated PathInfo                       -- and it carries 1200 octets
  | PathActive PathInfo                          -- every switch and revert (contextPeer, Missing 16)
  | PathAbandoned PathInfo
  -- Streams
  | StreamOpened StreamId
  | StreamData StreamId ByteString Bool          -- a copy, never a pooled buffer (Q3)
  | StreamWritable StreamId Int                  -- room, counting data not yet acknowledged (Q9)
  | StreamAcknowledged StreamId Int              -- octets acknowledged (Q13a)
  | StreamFinished StreamId                      -- all of it and the fin acknowledged, once (step 7, part 7b)
  | StreamResetByPeer StreamId ErrorCode
  | StreamStopSending StreamId ErrorCode
      -- the peer's STOP_SENDING: RESET_STREAM owed with its code, and a
      -- send waiting for room answered; a send or reset after it is
      -- ignored (R4, part 3b-ii)
  | PeerStreamLimit StreamKind Word64            -- streams of a kind we may open: at `TlsDone`, on each raise (R3)
  | ProbeAcked Word64                            -- a `Probe`'s PING acknowledged: its number, once (step 4, part 4b-ii)
  | ProtocolMisuse Misuse                        -- the application's bug; the connection closes (R12, part 3b-i)
  -- Counted drops inside the connection (third review, part of CONCERN 16)
  | Dropped DropReason
  -- To the endpoint, through the dispatcher's inbox
  | ToEndpoint EndpointEvent
  -- Closing (RFC 9000 §10.2): the owner keeps running until `Closed`.
  -- Our close is built once, sealed by the shell, which keeps its
  -- octets, then every write key is discarded; each answer in the
  -- closing state is those octets again (part 4 review S1)
  | SealClose OutDatagram
  | SendClose PathInfo
  | ClosingUntil Time CloseReason                -- we closed, and why; the connection ends then
  | DrainingUntil Time CloseReason               -- the peer closed; what `Closed` will say, our own close if it was first
  | Closed CloseReason                           -- the end: every key gone
  deriving (Show)

-- | Why a connection ended (part 4: a sum, so that an application close
-- is not taken for a transport one).
data CloseReason
  = ClosedByUs CloseCode ByteString
  | ClosedByPeer CloseCode ByteString
  | IdleTimeout                                  -- silently (RFC 9000 §10.1)
  | HandshakeTimeout                             -- T4 (part 5)
  | ResetByPeer                                  -- the client's reset token matched (step 5)
  deriving (Show)

-- | A CONNECTION_CLOSE's code: of type 0x1c, with the frame type that
-- caused it (0 when none), or of type 0x1d.
data CloseCode
  = TransportCode ErrorCode Word64
  | ApplicationCode ErrorCode
  deriving (Show)

data DropReason
  = NoKeysYet
  | KeysDiscarded
  | Undecryptable
  | BufferedKeysFull
  | DuplicatePacket
  | WrongConnectionId     -- not ours, not the datagram's first, or not the peer's first (RFC 9000 §7.2, §12.2)
  | ShortInitialDatagram  -- at a server, an Initial in a datagram under 1200 octets (§14.1)
  | TokenFromServer       -- at a client, a server Initial with a token (§17.2.2)
  | ForgeableInitial      -- an Initial with an error: dropped, since anyone can forge one
  | RetryDiscarded        -- a Retry the client may not act on, or whose tag is wrong (§17.2.5)
  | AfterClose
  | TooShortToSample      -- no whole header-protection sample (RFC 9001 §5.4.2): not counted toward the integrity limit
  | Unparseable Discard   -- the parser's other discards
  | UnknownVersion        -- not version 1, or Version Negotiation (RFC 9000 §5.2.1)
  | EarlyMove             -- from another address before the handshake is confirmed (§9)
  | UnknownServer         -- at a client, from an address not the server's (§9)
  | RefusedAddress        -- from an address the client may not move to: `csPathRule` (§21.5.6)
  deriving (Eq, Show)

-- | The parser's discards (Hyperdrive.QUIC.Packet) other than its
-- `TooShortToSample`, which the shell gives as the `DropReason` of that
-- name.
data Discard = Truncated | FixedBitZero | ConnectionIdTooLong
  deriving (Eq, Show)

------------------------------------------------------------------------
-- The endpoint (pure, owned by the dispatcher thread)

-- | One per listening socket, or one shared by a process's sockets per
-- core (Q3). Its caps and counts are per endpoint. Owners never touch
-- it: they post their events to the dispatcher's inbox and wake the
-- dispatcher, which waits for the socket *or* its inbox, so events are
-- applied even when no datagram arrives (third review ERROR 2).
--
-- Built in step 5, part 5b (Hyperdrive.QUIC.Endpoint), as it is here.
-- The shell answers a question before it gives the next input.
data Endpoint                                  -- abstract

newEndpoint :: EndpointSettings -> Time -> Endpoint
newEndpoint = undefined

endpointStep :: Time -> EInput -> Endpoint -> (Endpoint, [EOutput])
endpointStep = undefined

data EInput
  = EDatagram PathInfo ByteString                 -- the endpoint parses the invariant header (RFC 8999)
  | ETruncated PathInfo                           -- MSG_TRUNC: counted and dropped
  | EShutdown                                     -- refuse new connections
  | EOwners Int                                   -- the connections with a thread, closed ones too (6d-iii)
    -- the shell's answers
  | ETokenHashed PathInfo ByteString TokenHash
  | ETokenOpened Incoming TokenCheck
  | EPrepared Admitted Fresh
  | EIdsMade IdsWanted [(ConnectionId, ResetToken)]
    -- from the owners
  | EHandshakeCompleted ConnHandle                -- leaves the handshakes-in-progress count
  | EConnClosing ConnHandle HandOver              -- we closed it: a stand-in answers for it from now on (6b)
  | EConnDraining ConnHandle Time                 -- the peer did, or it left us no ID to send to: one that answers nothing, until then
  | EConnClosed ConnHandle                        -- routes, tokens and counts removed
  | EWantIds ConnHandle Int                       -- answered with `EGiveIds`
  | ERetireId ConnHandle ConnectionId             -- one PTO after the client retires it (Q9)
  | EPeerToken ConnHandle Address TokenHash Bool
      -- add/remove a client's reset token, hashed, for the remote address
      -- it is used with: RFC 9000 §10.3.1 forbids checking tokens of IDs
      -- not used or retired (third review CONCERN 1)
  | ECloseUnsent ConnHandle                       -- the last `EAnswerClose` for it did not go, or the connection's own close (6b)

-- | What a connection of ours that closes leaves its stand-in: the
-- core's `ConnClosing`.
data HandOver = HandOver
  { hoUntil  :: Time
  , hoPath   :: PathInfo                          -- the only address answered
  , hoLeft   :: Int                               -- what may still go there unanswered; maxBound if validated
  , hoOctets :: ByteString }                      -- the close, sealed; if empty, nothing is answered

data EOutput
  = ERoute ConnHandle PathInfo ByteString          -- to an owner's inbox (bounded, Q3)
  | EAccepted ConnHandle NewConn ByteString        -- start an owner with `newConn`, then this first datagram
  | EGiveIds ConnHandle [(ConnectionId, ResetToken)] -- into the owner's inbox as `LocalIds` (third review ERROR 2)
  | EResetDetected ConnHandle                      -- into the owner's inbox as `PeerReset`
  | ESend PathInfo StatelessReply                  -- the endpoint shell builds and seals it
  | EAnswerClose ConnHandle PathInfo ByteString    -- a closed connection's close, to send as it is (6b)
  | EDropped DropCause                             -- counted (CONCERN 16)
    -- questions, which carry what is needed to go on
  | EHashToken PathInfo ByteString                 -- the datagram's last 16 octets
  | EOpenToken Incoming                            -- bound to the address (Q7)
  | EPrepare Admitted                              -- an ID, the spin bit's draw and entropy
  | EMakeIds IdsWanted

-- | The endpoint's shell (part 5c): concrete IO over AWS-LC, as the
-- connection's. It holds the endpoint and its three keys (reset tokens,
-- hashes of the clients' tokens, Retry tokens), answers every question
-- before it returns, and builds the replies. An endpoint is owned by one
-- thread.
data EndpointShell

-- | What an entry point gives back; nothing in it is a slice of the
-- datagram given.
data Answer
  = Deliver ConnHandle PathInfo ByteString         -- a datagram for this connection
  | Begin ConnHandle NewConn ByteString            -- start it, then give it this datagram
  | Tell ConnHandle Input                          -- `LocalIds` or `PeerReset`
  | Reply PathInfo ByteString                      -- to send
  | AnswerClose ConnHandle PathInfo ByteString     -- a closed connection's close; if it does not go, `closeUnsent` (6b)
  | Ignored DropCause
  | Unauthentic                                    -- an Initial to be refused that does not open: no answer

newEndpointShell :: EndpointSettings -> Time -> IO EndpointShell
newEndpointShell = undefined

closeEndpointShell :: EndpointShell -> IO ()
closeEndpointShell = undefined

datagram :: EndpointShell -> Time -> PathInfo -> ByteString -> IO [Answer]
datagram = undefined

truncatedDatagram :: EndpointShell -> Time -> PathInfo -> IO [Answer]
truncatedDatagram = undefined

refuseNew :: EndpointShell -> Time -> IO [Answer]
refuseNew = undefined

connectionEvent :: EndpointShell -> Time -> ConnHandle -> EndpointEvent -> IO [Answer]
connectionEvent = undefined

-- | The last `AnswerClose` for this one did not go: it is owed again.
closeUnsent :: EndpointShell -> Time -> ConnHandle -> IO [Answer]
closeUnsent = undefined

-- | How many connections have a thread, those that have closed among them
-- (6d-iii): `EOwners`.
ownersAlive :: EndpointShell -> Time -> Int -> IO [Answer]
ownersAlive = undefined

-- | The endpoint cannot go on: the source of random octets failed, or a
-- connection's event could not be applied. Anything else that `datagram`
-- throws costs that datagram, no more (6d-iii).
newtype EndpointFailed = EndpointFailed SomeException

-- | Of the stand-ins, since the start.
shellStandIns :: EndpointShell -> IO StandInTotals
shellStandIns = undefined

data StandInTotals = StandInTotals
  { standInsMade, standInsPushedOut, standInsEnded :: Int }

-- | What a connection's core tells the endpoint; the owner adds its
-- handle and hashes the token (R5).
data EndpointEvent
  = WantIds Int                                   -- answered with `EGiveIds`
  | RetireId ConnectionId                         -- one PTO after the client retires it (Q9)
  | PeerToken PathInfo ResetToken Bool
  | HandshakeCompleted                            -- the frame is HANDSHAKE_DONE
  | ConnClosing Time PathInfo Int ByteString
      -- until when, where, octets that may still go there, and the
      -- close sealed, which the connection's shell puts there: the core leaves it empty (6a)
  | ConnDraining Time
  | ConnClosed
  deriving (Show)

newtype ConnHandle = ConnHandle Int deriving (Eq, Ord, Show)

newtype TokenHash = TokenHash ByteString deriving (Eq, Ord, Show)

-- | An Initial for no connection.
data Incoming = Incoming
  { inPath :: PathInfo, inDcid :: ConnectionId, inScid :: ConnectionId
  , inToken :: ByteString, inDatagram :: ByteString }

data TokenCheck
  = NoToken                                        -- also a token not of the Retry type (§8.1.3)
  | RetryTokenValid ConnectionId                   -- the original DCID
  | RetryTokenInvalid
  deriving (Show)

data Admitted = Admitted Incoming (Maybe ConnectionId)  -- the original DCID, after a Retry
data Fresh = Fresh { freshId :: (ConnectionId, ResetToken), freshSpin :: Bool, freshEntropy :: ByteString }
data IdsWanted = IdsWanted { idsFor :: ConnHandle, idsMissing :: Int, idsMade :: [(ConnectionId, ResetToken)] }

data EndpointSettings = EndpointSettings
  { esAdmission :: AdmissionSettings
  , esPortRule  :: Word16 -> PortVerdict           -- Q8
  , esVersions  :: BucketSettings                  -- Version Negotiation
  , esRetries   :: BucketSettings                  -- Retry
  , esResets    :: BucketSettings                  -- stateless resets
  , esRefusals  :: BucketSettings                  -- CONNECTION_REFUSED and INVALID_TOKEN
  , esThrottled :: BucketSettings                  -- datagrams for no connection from throttled ports
  , esStandIns  :: Int                             -- closed connections answered for (6b: 10,000)
  }
data PortVerdict = PortAllow | PortThrottle | PortDrop
data BucketSettings = BucketSettings { bucketSize :: Word32, bucketPerSecond :: Word32 }

-- | The admission policy, pure, with its own tests and mutants: what is
-- decided before the token is opened, and the rest.
admitUnread :: AdmissionSettings -> AdmissionState -> Maybe Admission
admitUnread = undefined

admit :: AdmissionSettings -> AdmissionState -> TokenCheck -> Admission
admit = undefined

data Admission
  = Accept | SendRetry | Reject | Drop          -- `Reject` was `Refuse`, which `Admit` now has
  | CloseInvalidToken                              -- RFC 9000 §8.1.2 (third review CONCERN 5)
  deriving (Eq, Show)

data AdmissionSettings = AdmissionSettings        -- third review CONCERN 5
  { maxConnections          :: Int                 -- per endpoint (Q9)
  , retryAbove              :: Int                 -- handshakes in progress (Q7: 100)
  , retryAbovePerPrefix     :: Int                 -- one IPv4 address or IPv6 /64 (Q7: 10)
  , validatedAbovePerPrefix :: Int                 -- the same, with a valid token (100)
  , dropAbove               :: Int                 -- handshakes in progress (Q7: 1000)
  , alwaysRetry             :: Bool                -- the setting that forces Retry (Q7)
  } deriving (Show)

data AdmissionState = AdmissionState
  { liveConnections      :: Int
  , handshakesInProgress :: Int
  , handshakesForPrefix  :: Int                    -- without a valid token
  , validatedForPrefix   :: Int                    -- with one
  , shuttingDown         :: Bool
  } deriving (Show)

data StatelessReply
  = ReplyVersions Word32 ByteString ByteString     -- the version asked for, and the client's IDs, up to 255 octets
  | ReplyRetry ConnectionId ConnectionId           -- original DCID, client SCID; the new SCID is the shell's
  | ReplyReset ConnectionId Int                    -- the trigger's DCID; size
  | ReplyRefuse ByteString ErrorCode          -- the datagram, authenticated first; CONNECTION_REFUSED or INVALID_TOKEN

data DropCause
  = PortRule | ThrottledPort | BucketEmpty
  | TruncatedDatagram | NotQuic | StrayVersionNegotiation
  | ShortUnknownVersion | ShortInitial | ShortConnectionId | NoConnection
      -- `TruncatedDatagram` and `NotQuic` were `Truncated` and
      -- `Unparseable`, names the connection's `Discard` and
      -- `DropReason` now have
  | HandshakesFull
  | ClosedQuiet | ClosedElsewhere | ClosedLimit | ClosedReset
      -- a stand-in's (6b): none due, another address, the limit of
      -- three, the peer's stateless reset
      -- and the driver's own (step 6): a full inbox, the buffer budget
  deriving (Eq, Show, Enum, Bounded)

------------------------------------------------------------------------
-- What a protocol above QUIC sees (Hyperdrive.QUIC.Application, part 7b)

data Event
  = Opened StreamId
  | Arrived StreamId ByteString Bool             -- octets, and whether they are the last
  | WasReset StreamId Word64
  | WasStopped StreamId Word64
  | Writable StreamId Int                        -- the answer to a `Send`: room for this much more
  | Acknowledged StreamId Int
  | Finished StreamId                            -- all sent and its end acknowledged
  | PeerAllows StreamKind Word64
  | ProbeCame Word64
  deriving (Show)

data Action
  = Send StreamId [ByteString] Bool
  | Reset StreamId Word64
  | Stop StreamId Word64
  | Credit StreamId Int                          -- `Consumed` there
  | Release StreamId
  | Prioritise StreamId Priority
  | Ping Word64
  | Close Word64 ByteString
  deriving (Show)

------------------------------------------------------------------------
-- HTTP/3 (pure), above the QUIC core (Hyperdrive.HTTP3.Connection, parts
-- 7c and 7d). As built; its `Conn`, `step`, `Input`, `Output` and misuses
-- have an H3 before them here, and heads and fields are abstract

data H3                                          -- abstract
data Fields                                      -- Hyperdrive.Semantics.Field
instance Show Fields where show _ = "Fields"
data RequestHead                                 -- the checked request, and whether content may follow
instance Show RequestHead where show _ = "RequestHead"
data ResponseHead                                -- status, fields, whether there is content, its length
instance Show ResponseHead where show _ = "ResponseHead"

h3Step :: Time -> [H3Input] -> H3 -> (H3, [H3Output])
h3Step = undefined

-- | The owner waits for the earlier of this and QUIC's.
h3Deadline :: H3 -> Maybe Time
h3Deadline = undefined

data H3Input
  = FromQuic Event
  | Respond StreamId ResponseHead
  | WriteBody StreamId ByteString                -- no other before its `MayWrite`
  | EndBody StreamId Fields                      -- with trailers
  | Abort StreamId                               -- the handler failed after responding
  | WantContent StreamId                         -- the handler read with nothing queued
  | Consumed StreamId Int                        -- the handler took this much: becomes `Credit`
  | HandlerDone StreamId
  | H3Shutdown
  | TimedOut                                     -- `h3Deadline` has passed
  deriving (Show)

data H3Output
  = ToQuic Action
  | NewRequest StreamId RequestHead
  | Content StreamId ByteString
  | RequestEnd StreamId Fields
  | RequestAborted StreamId AbortReason          -- once at most, and not after the handler returned
  | MayWrite StreamId                            -- `Writable` there
  | TooLargeForClient StreamId                   -- a response larger than the client takes, for a log
  | H3ProtocolMisuse H3Misuse                    -- the driver's bug
  deriving (Show)

data AbortReason
  = ResetByClient ErrorCode
  | ResetByServer ErrorCode
  | StreamTimedOut
  | ContentNotAsDeclared
  | ConnectionEnded
  deriving (Show)

data H3Misuse = ConsumedMoreThanQueued | RespondTwice | BodyBeforeRespond | WroteBeforeWritable
  deriving (Show)
