{- | The interfaces of docs/quic-design.md, written as Haskell so that the
compiler checks them and every behaviour the note promises can be traced
to a constructor (the table in the note, "The interface, checked").

Types only; nothing here is implemented. Check with:

  nix develop -c ghc -fno-code -Wall docs/quic-interface.hs

Type-checking shows the pieces fit; it can't show that every input has a
producer and every output a consumer. The flow tests of the spike (the
note's order of work, step 0) check that.

Shape (Q2, decided 2026-12-02):

* The connection core, the endpoint and HTTP/3 are pure values with a
  step that takes the time and an input, as HTTP/1.1's and HTTP/2's cores
  are. They hold all protocol logic, including which key opens a packet,
  packet-number recovery and key phases.
* Two thin shells in `hyperdrive-quic` do the cryptography through the C
  shim, and nothing else: `Shell` for a connection, `EndpointShell` for
  the endpoint. Tests use `NullCrypto` versions that still rewrite
  buffers in place.
* Randomness comes from `RAND_bytes`, through the shells.
* Time is monotonic nanoseconds, stamped by the dispatcher when
  `recvmsg` returns, and passed to every step.
-}
module QuicInterface where

import Data.ByteString (ByteString)
import Data.Word (Word8, Word16, Word32, Word64)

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

-- | Stable for the connection's life, never an index into a shifting
-- array (Q14). Assigned by the core, announced with `PathNew`.
newtype PathId = PathId Word32 deriving (Eq, Ord, Show)

newtype ConnectionId = ConnectionId ByteString deriving (Eq, Ord, Show)
newtype ResetToken = ResetToken ByteString deriving (Eq, Ord, Show)   -- 16 octets
newtype StreamId = StreamId Word64 deriving (Eq, Ord, Show)
newtype ErrorCode = ErrorCode Word64 deriving (Eq, Show)
newtype PacketNumber = PacketNumber Word64 deriving (Eq, Ord, Show)

-- | No 0-RTT (excluded).
data Level = Initial | Handshake | OneRtt deriving (Eq, Ord, Show, Enum, Bounded)

-- | RFC 9218's two parameters, from `hyperdrive-schedule` (Q1).
data Priority = Priority { urgency :: Word8, incremental :: Bool } deriving (Eq, Show)

------------------------------------------------------------------------
-- Keys

-- | A handle to one direction's packet-protection key held in C (key,
-- IV, header-protection key). Haskell never sees the secrets (Q4). The
-- core keeps the handles for every level and 1-RTT phase and chooses
-- among them; the shell only uses the handle it is given, so key-phase
-- logic stays in the pure core (third review ERROR 3).
newtype KeyHandle = KeyHandle Word64 deriving (Eq, Show)

data Direction = Read | Write deriving (Eq, Show)

------------------------------------------------------------------------
-- The connection's crypto shell

-- | The shell's operations. In production they call the C shim; in
-- tests `NullCrypto` implements them in Haskell, rewriting the buffer
-- in place (XOR with a fixed mask) so that code keeping references into
-- a pooled buffer is caught (second review CONCERN 6).
data Shell m = Shell
  { headerMask   :: KeyHandle -> ByteString -> m ByteString          -- 5-octet mask from the 16-octet sample
  , aeadOpen     :: KeyHandle -> PacketNumber -> ByteString -> ByteString -> m (Maybe ByteString)
      -- header (AAD), ciphertext; opened in place
  , sealPacket   :: OutPacket -> m ByteString
      -- one packet: the AEAD seal, then header protection, two C calls;
      -- the glue joins a datagram's packets in order (Q4, decided
      -- 2026-12-03 after Fable's review of step 1: a C call costs 2-5 ns
      -- against about 280 ns of sealing, so a batch call is not worth
      -- its C logic until GSO measurements say otherwise)
  , nextKeys     :: KeyHandle -> m KeyHandle                          -- RFC 9001 §6, "quic ku"
  , discardKeys  :: KeyHandle -> m ()
  , setTransportParameters :: ByteString -> m ()
      -- ours, encoded by the core, before TLS reads the ClientHello
      -- (the shim has `hd_tls_quic_set_transport_params`,
      -- hyperdrive-tls/cbits/hd_tls.h:48; third review ERROR 4)
  , tlsProvide   :: Level -> ByteString -> m [TlsEvent]               -- CRYPTO octets into TLS
  , tlsFree      :: m ()                                              -- at confirmation (Q4)
  , randomBytes  :: Int -> m ByteString                               -- RAND_bytes
  }

-- | What TLS answered. The shell turns AWS-LC's callbacks into these.
data TlsEvent
  = TlsSend Level ByteString                   -- handshake octets to send in CRYPTO frames
  | TlsKeys Level Direction KeyHandle          -- keys installed in C
  | TlsDone ByteString ByteString              -- ALPN, the client's transport parameters (raw)
  | TlsAlert Word8                             -- becomes 0x0100 + alert (RFC 9001 §4.8)
  deriving (Show)

-- | A plaintext packet the core built; `sealPacket` protects it.
data OutPacket = OutPacket
  { outKey     :: KeyHandle
  , outNumber  :: PacketNumber
  , outHeader  :: ByteString                   -- unprotected header
  , outPayload :: ByteString                   -- frames, padding included
  } deriving (Show)

-- | One datagram: its packets, coalesced.
newtype OutDatagram = OutDatagram [OutPacket] deriving (Show)

-- | What the core decided after the header mask was removed: the full
-- packet number (RFC 9000 Appendix A.3) and the key to try.
data OpenPlan
  = OpenWith KeyHandle PacketNumber
  | DropPacket DropReason
  deriving (Eq, Show)

------------------------------------------------------------------------
-- The connection core (pure)

data Conn                                      -- abstract

-- | Everything a connection starts with, from the endpoint's acceptance
-- (third review ERROR 4).
data NewConn = NewConn
  { ncHandle       :: ConnHandle
  , ncPath         :: PathInfo
  , ncOurId        :: (ConnectionId, ResetToken)  -- our first ID, already routed
  , ncOriginalDcid :: ConnectionId                -- original_destination_connection_id (RFC 9000 §7.3)
  , ncRetryScid    :: Maybe ConnectionId          -- retry_source_connection_id, after a Retry
  , ncClientScid   :: ConnectionId
  , ncValidated    :: Bool                        -- the address came with a valid Retry token
  , ncEntropy      :: ByteString                  -- the first entropy (skipped packet numbers, ...)
  } deriving (Show)

-- | Settings the core needs (limits, windows, timeouts of Q9, Q13).
data ConnSettings = ConnSettings deriving (Show)

newConn :: ConnSettings -> Time -> NewConn -> Conn
newConn = undefined

-- | Our transport parameters, encoded, for `setTransportParameters`.
ourTransportParameters :: Conn -> ByteString
ourTransportParameters = undefined

-- | The connection's pure step.
step :: Time -> Input -> Conn -> (Conn, [Output])
step = undefined

-- | Between header-mask removal and AEAD open: which key, which packet
-- number, or why to drop (wrong path, before confirmation, no keys).
planOpen :: Conn -> PathInfo -> Level -> ByteString -> OpenPlan
planOpen = undefined

-- | The shell tops the core's entropy up to this many octets before a
-- step, so no step waits for randomness. Tests feed a fixed sequence.
entropyWanted :: Conn -> Int
entropyWanted = undefined

-- | The shell's glue: split a datagram into packets, remove header
-- protection, `planOpen`, open, and step the core with each outcome.
receive :: Monad m => Shell m -> Time -> PathInfo -> ByteString -> Conn -> m (Conn, [Output])
receive = undefined

-- | The shell's glue for the outputs that need crypto: seal each
-- `Transmit`, run `TlsProvide`, `DeriveNextKeys` and `KeysDiscard`, and
-- step the core with the results. Returns the datagrams to send.
perform :: Monad m => Shell m -> Time -> [Output] -> Conn -> m (Conn, [Output], [(PathId, [ByteString])])
perform = undefined

data Input
  -- Datagrams, through `receive`. Every frame of a packet is decoded
  -- and checked before any is acted on (second review CONCERN 12).
  = DatagramArrived PathInfo Int                 -- size: amplification credit for a path we already have (Q10)
  | PacketOpened PathInfo Level PacketNumber ByteString      -- plaintext frames
  | PacketUndecryptable PathInfo Level Bool ByteString
      -- counts toward the integrity limit (Q4); first packet of its
      -- datagram?, and the datagram's last 16 octets, compared with the
      -- client's reset tokens (RFC 9000 §10.3.1)
  | PeerReset                                    -- the endpoint matched the client's token (Q6)
  -- Crypto, through `perform`
  | Tls [TlsEvent]
  | KeysDerived KeyHandle KeyHandle              -- old, next: the answer to `DeriveNextKeys`
  -- Timers and randomness
  | Timeout
  | Entropy ByteString
  -- From the endpoint
  | LocalIds [(ConnectionId, ResetToken)]        -- more of our IDs, already routed (answers `WantIds`)
  -- From HTTP/3 (or the test-only HTTP/0.9 responder)
  | StreamSend StreamId [ByteString] Bool        -- fin
  | StreamConsumed StreamId Int                  -- credit given back as the handler reads (D6)
  | StreamRelease StreamId
      -- exactly once per peer-initiated stream: when its handler
      -- returns, or when HTTP/3 refuses or abandons it without one
      -- (Missing 2; third review CONCERN 2)
  | StreamReset StreamId ErrorCode
  | StopSending StreamId ErrorCode
  | StreamPriority StreamId Priority             -- RFC 9218 (Q17)
  | Probe Word64                                 -- ack-eliciting PING; `ProbeAcked` answers (GOAWAY's round trip)
  -- From the driver
  | Sent PathId Int                              -- datagrams of the last Transmit written; the rest count as lost
  | SendFailed PathId SendError
  | Shutdown ErrorCode
  deriving (Show)

data SendError = MessageTooLarge | OtherSendError deriving (Eq, Show)

data Output
  = Transmit PathId [OutDatagram]                -- all but the last of one size: GSO's rule (Q16)
  | Deadline Time                                -- the earliest of every timer (Q2)
  | TlsProvide Level ByteString                  -- CRYPTO octets for TLS, in order
  | DeriveNextKeys KeyHandle                     -- answered with `KeysDerived` (Q4)
  | KeysDiscard KeyHandle                        -- Initial, Handshake, old 1-RTT (RFC 9001 §4.9, §6.5)
  | HandshakeConfirmed                           -- the shell frees TLS (Q4)
  -- Paths
  | PathNew PathId PathInfo
  | PathValidated PathId
  | PathActive PathId                            -- every switch and revert (contextPeer, Missing 16)
  | PathAbandoned PathId
  -- Streams
  | StreamOpened StreamId
  | StreamData StreamId ByteString Bool          -- a copy, never a pooled buffer (Q3)
  | StreamWritable StreamId Int                  -- room, counting data not yet acknowledged (Q9)
  | StreamAcknowledged StreamId Int              -- octets acknowledged (Q13a)
  | StreamResetByPeer StreamId ErrorCode
  | StreamStopSending StreamId ErrorCode         -- RESET_STREAM already sent with the client's code
  | ProbeAcked Word64
  -- Counted drops inside the connection (third review, part of CONCERN 16)
  | Dropped DropReason
  -- To the endpoint, through the dispatcher's inbox
  | ToEndpoint EndpointEvent
  -- Closing (RFC 9000 §10.2): the owner keeps running until `Closed`
  | Closing Time
  | Draining Time
  | Closed CloseReason
  deriving (Show)

data CloseReason = CloseReason
  { closedBy    :: Side
  , closeCode   :: ErrorCode
  , closeFrame  :: Maybe Word64
  , closePhrase :: ByteString
  } deriving (Show)

data Side = Us | Peer | Idle | Stateless deriving (Eq, Show)

data DropReason
  = NoKeysYet | KeysDiscarded | Undecryptable | WrongPath
  | BeforeConfirmation | BufferedKeysFull
  deriving (Eq, Show)

------------------------------------------------------------------------
-- The endpoint (pure, owned by the dispatcher thread)

-- | One per listening socket, or one shared by a process's sockets per
-- core (Q3). Its caps and counts are per endpoint. Owners never touch
-- it: they post `EndpointEvent`s to the dispatcher's inbox and wake the
-- dispatcher, which waits for the socket *or* its inbox, so events are
-- applied even when no datagram arrives (third review ERROR 2).
data Endpoint                                  -- abstract

endpointStep :: Time -> EInput -> Endpoint -> (Endpoint, [EOutput])
endpointStep = undefined

data EInput
  = EDatagram PathInfo ByteString                 -- the endpoint parses the invariant header (RFC 8999)
  | ETruncated PathInfo                           -- MSG_TRUNC: counted and dropped
  | ETokenOpened IncomingId TokenCheck            -- the shell's answer to `EOpenToken` (third review CONCERN 4)
  | EIdsMade ConnHandle [(ConnectionId, ResetToken)]  -- the shell's answer to `EMakeIds`
  | EEvent ConnHandle EndpointEvent               -- from an owner
  | ETick                                         -- token buckets
  | EShutdown                                     -- refuse new connections
  deriving (Show)

data EOutput
  = ERoute ConnHandle PathInfo ByteString          -- to an owner's inbox (bounded, Q3)
  | EAccepted NewConn PathInfo ByteString          -- start an owner with `newConn`, then this first datagram
  | EGiveIds ConnHandle [(ConnectionId, ResetToken)] -- into the owner's inbox as `LocalIds` (third review ERROR 2)
  | EMakeIds ConnHandle Int                        -- ask the shell for IDs and their tokens
  | EOpenToken IncomingId PathInfo ByteString      -- ask the shell to open a token (bound to the address, Q7)
  | ESend PathInfo StatelessReply                  -- the endpoint shell builds and seals it
  | EResetDetected ConnHandle                      -- into the owner's inbox as `PeerReset`
  | EDropped DropCause                             -- counted (CONCERN 16)
  deriving (Show)

-- | The endpoint's crypto shell (third review, part of CONCERN 1): the
-- reset key and the token key live in C, and the pure endpoint asks.
data EndpointShell m = EndpointShell
  { makeIds      :: Int -> m [(ConnectionId, ResetToken)]
      -- RAND_bytes for the seven random octets, HMAC-SHA256(key, ID)
      -- for each token (Q5, Q6)
  , resetTokenFor :: ConnectionId -> m ResetToken                    -- for a stateless reset we send
  , openToken    :: PathInfo -> ByteString -> m TokenCheck           -- AES-GCM, type octet first (Q7)
  , buildReply   :: PathInfo -> StatelessReply -> m ByteString
      -- VN as is; Retry with its token sealed and its integrity tag
      -- (RFC 9001 §5.8); reset with its token; refusals and
      -- INVALID_TOKEN closes sealed with Initial keys
  }

-- | What owners tell the endpoint.
data EndpointEvent
  = WantIds Int                                   -- answered with `EGiveIds`
  | RetireId ConnectionId                         -- one PTO after the client retires it (Q9)
  | PeerToken PathInfo ResetToken Bool
      -- add/remove a client reset token for the remote address it is
      -- used with. Added when we first send with that client ID, again
      -- for each new remote address, removed when the ID is retired:
      -- RFC 9000 §10.3.1 forbids checking tokens of IDs not used or
      -- retired (third review CONCERN 1)
  | HandshakeDone                                 -- leaves the handshakes-in-progress count
  | ConnClosed                                    -- routes, tokens and counts removed
  deriving (Show)

newtype ConnHandle = ConnHandle Word64 deriving (Eq, Ord, Show)
newtype IncomingId = IncomingId Word64 deriving (Eq, Ord, Show)

data IncomingInfo = IncomingInfo
  { incomingDcid  :: ConnectionId                 -- routable for Initials until the connection closes
  , incomingScid  :: ConnectionId
  , incomingToken :: TokenCheck
  } deriving (Show)

data TokenCheck
  = NoToken
  | RetryTokenValid ConnectionId ConnectionId      -- the original DCID, our Retry SCID
  | RetryTokenInvalid
  | OtherTokenIgnored                              -- a token not of the Retry type: no token (§8.1.3)
  deriving (Show)

-- | The admission policy, pure, with its own tests and mutants.
admit :: AdmissionSettings -> AdmissionState -> PathInfo -> IncomingInfo -> Admission
admit = undefined

data Admission
  = Accept | SendRetry | Refuse | Drop
  | CloseInvalidToken                              -- RFC 9000 §8.1.2 (third review CONCERN 5)
  deriving (Eq, Show)

data AdmissionSettings = AdmissionSettings        -- third review CONCERN 5
  { maxConnections       :: Int                    -- per endpoint (Q9)
  , retryAbove           :: Int                    -- handshakes in progress (Q7: 100)
  , retryAbovePerPrefix  :: Int                    -- one IPv4 address or IPv6 /64 (Q7: 10)
  , dropAbove            :: Int                    -- handshakes in progress (Q7: 1000)
  , alwaysRetry          :: Bool                   -- the setting that forces Retry (Q7)
  } deriving (Show)

data AdmissionState = AdmissionState
  { liveConnections      :: Int
  , handshakesInProgress :: Int
  , handshakesForPrefix  :: Int
  , shuttingDown         :: Bool
  } deriving (Show)

data StatelessReply
  = VersionNegotiation ConnectionId ConnectionId
  | Retry ConnectionId ConnectionId ConnectionId  -- original DCID, new SCID (random), client SCID
  | StatelessReset ConnectionId Int               -- the trigger's DCID; size
  | RefuseConnection ConnectionId ConnectionId ErrorCode   -- CONNECTION_REFUSED, or INVALID_TOKEN
  deriving (Show)

data DropCause
  = PortRule | ThrottledPort | BucketEmpty | InboxFull | BufferBudget
  | Truncated | Unparseable | ShortUnknownVersion | NoConnection
  | HandshakesFull | DuringShutdown
  deriving (Eq, Show, Enum, Bounded)

------------------------------------------------------------------------
-- HTTP/3 (pure), above the QUIC core

data H3                                          -- abstract

h3Step :: Time -> H3Input -> H3 -> (H3, [H3Output])
h3Step = undefined

data H3Input
  = FromQuic Output                              -- the stream outputs of the QUIC core
  | H3Tick                                       -- per-stream timers (Q13a)
  | H3Entropy ByteString                         -- grease (§7.2.4.1, §8.1)
  | HandlerResponse StreamId ByteString          -- the response head
  | HandlerBody StreamId ByteString
  | HandlerEnd StreamId ByteString               -- trailers
  | HandlerConsumed StreamId Int                 -- the handler read request data: becomes `StreamConsumed` (third review ERROR 5)
  | HandlerDone StreamId                         -- becomes `StreamRelease`
  | H3Shutdown
  deriving (Show)

data H3Output
  = ToQuic Input                                 -- stream inputs of the QUIC core
  | NewRequest StreamId ByteString               -- the checked head (a `Request` in the real type)
  | RequestData StreamId ByteString
  | RequestEnd StreamId
  | RequestAborted StreamId
  | ResponseWritable StreamId Int
  | H3Deadline Time                              -- the owner waits for the earlier of this and QUIC's
  deriving (Show)
