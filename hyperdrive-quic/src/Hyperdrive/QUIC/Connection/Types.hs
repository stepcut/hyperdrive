-- | The connection core's types (docs/quic-interface.hs, with step 2
-- part 3's changes: docs/quic-design.md, "Step 2, part 3"). Only what
-- step 2 uses is here; later steps add the rest of the interface's
-- constructors (streams, paths, timers of loss recovery).
module Hyperdrive.QUIC.Connection.Types
  ( -- * Common
    Level
  , Direction(..)
  , StreamId(..)
  , StreamKind(..)
  , ConnectionId(..)
  , ResetToken(..)
  , Address(..)
  , IP(..)
  , PathInfo(..)
  , PathRule(..)
  , defaultPathRule
    -- * Starting
  , ConnSettings(..)
  , defaultConnSettings
  , NewConn(..)
  , ClientStart(..)
    -- * Receiving
  , Admit(..)
  , Opening(..)
  , OpenPlan(..)
  , DropReason(..)
    -- * Sending
  , OutPacket(..)
  , OutDatagram(..)
  , datagramSize
    -- * Steps
  , TlsEvent(..)
  , Input(..)
  , Output(..)
  , Misuse(..)
  , EndpointEvent(..)
  , CloseReason(..)
  , CloseCode(..)
  , State(..)
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Bits (shiftR, (.&.))
import Data.Word (Word16, Word32, Word64, Word8)
import Hyperdrive.Priority (Priority)
import Hyperdrive.QUIC.Error (TransportError)
import Hyperdrive.QUIC.Frame (StreamKind(..))
import Hyperdrive.QUIC.Keys (Generation, KeyId)
import Hyperdrive.QUIC.Packet (Discard)
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters (TransportParameters(..), defaultTransportParameters)

-- | An encryption level: Initial, Handshake or 1-RTT (no 0-RTT), named
-- by its packet-number space.
type Level = SpaceKind

data Direction = Read | Write
  deriving (Eq, Show)

newtype ConnectionId = ConnectionId ByteString
  deriving (Eq, Ord, Show)

newtype ResetToken = ResetToken ByteString   -- ^ 16 octets
  deriving (Eq, Ord, Show)

data Address = Address { addrIP :: !IP, addrPort :: !Word16 }
  deriving (Eq, Ord, Show)

data IP = IPv4 !Word32 | IPv6 !Word64 !Word64
  deriving (Eq, Ord, Show)

-- | Ours from IP_PKTINFO, theirs from recvmsg: the two addresses of a
-- path, and what names it. A connection has up to four (step 5, part
-- 5d-iii).
data PathInfo = PathInfo { pathLocal :: !Address, pathRemote :: !Address }
  deriving (Eq, Ord, Show)

-- | Whether a peer at one address may move to another (step 5, part
-- 5d-iii): the address in use, the new one.
newtype PathRule = PathRule (Address -> Address -> Bool)

instance Show PathRule where
  show _ = "PathRule"

-- | No move to an address that names no other host: unspecified,
-- multicast or broadcast, or loopback, unless the peer is at a loopback
-- address already.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-21.5.6
-- # Endpoints SHOULD NOT allow
-- # connections or migration to a loopback address if the same service
-- # was previously available at a different interface or if the address
-- # was provided by a service at a non-loopback address.
defaultPathRule :: PathRule
defaultPathRule = PathRule $ \from to -> case kind (addrIP to) of
  Ordinary -> True
  Loopback -> kind (addrIP from) == Loopback
  Nowhere -> False
  where
    kind ip = case ip of
      IPv4 w -> v4 (w `shiftR` 24)
      IPv6 0 0 -> Nowhere
      IPv6 0 1 -> Loopback
      IPv6 0 lo | lo `shiftR` 32 == 0xffff -> v4 ((lo .&. 0xffffffff) `shiftR` 24)
      IPv6 hi _ | hi `shiftR` 56 == 0xff -> Nowhere
      IPv6 _ _ -> Ordinary
    v4 first
      | first == 127 = Loopback
      | first == 0 || first >= 224 = Nowhere
      | otherwise = Ordinary

-- | What an address is to 'defaultPathRule'.
data AddressKind = Ordinary | Loopback | Nowhere
  deriving (Eq)

------------------------------------------------------------------------
-- Starting

-- | What the core needs to know that is not the peer's (Q9, Q13).
data ConnSettings = ConnSettings
  { csAlpn            :: ![ByteString]          -- ^ offered (client) or accepted (server), ours first
  , csParameters      :: !TransportParameters   -- ^ Q13's values; the connection IDs are filled in
  , csBufferedMax     :: !Int                   -- ^ early 1-RTT packets held (Q9: 10)
  , csAckDelay        :: !Duration              -- ^ the 1-RTT ACK timer (Q11: 20 ms)
  , csAmplification   :: !Int                   -- ^ before validation, at most this times what was received (3)
  , csFlightCap       :: !(Maybe Int)           -- ^ for tests only: a lower cap on unvalidated sending
  , csPacing          :: !Bool                  -- ^ pace ack-eliciting packets (RFC 9002 Section 7.7; Q19 compares on and
                                                --   off); off, or below 1 ms of smoothed RTT, bursts are limited (4c-ii)
  , csRecordCap       :: !(Maybe Int)           -- ^ for tests only: a lower count backstop than 20,000 packets in flight (4c-iii)
  , csInitialWindow   :: !(Maybe Int)           -- ^ for tests only: an initial congestion window in octets in place of
                                                --   RFC 9002's, so a test of streams' room can set the window aside (4c)
  , csInitialRtt      :: !Duration              -- ^ the RTT before any sample (RFC 9002 Section 6.2.2: 333 ms);
                                                --   tests shorten it, and with it every PTO
  , csHandshakeTimeout :: !(Maybe Duration)     -- ^ the handshake's deadline from the connection's creation
                                                --   (T4, part 5): 10 s; 'Nothing' is none, 0 ends at once;
                                                --   a deadline past the clock's last time is never
  , csConfidentialityLimit :: !Word64           -- ^ 1-RTT packets one key may seal (RFC 9001 Section 6.6): 2^23,
                                                --   AES-GCM's, for every suite; an update starts at 3/4 (part 6)
  , csIntegrityLimit :: !Word64                 -- ^ packets that may fail to open in a connection: 2^36,
                                                --   ChaCha20-Poly1305's, for every suite; one more closes
  , csSkipPacketNumbers :: !Bool                -- ^ for tests only: False skips no packet number, whatever the
                                                --   entropy (step 4, part 4a-ii)
  , csMaxDatagram :: !Int                       -- ^ the largest datagram we send, once path MTU probes find that the
                                                --   path carries it (4e); 1200 sends none, and none is above Ethernet's
                                                --   1472, whatever this is. A shell that sets more than 1200 must set
                                                --   the don't-fragment bit: see 'defaultConnSettings'
  , csMtuProbeAfter :: !Word64                  -- ^ for tests only: the application packet number from which path MTU
                                                --   probes go (4e: 30, so a short connection sends none)
  , csPathRule :: !PathRule                     -- ^ the addresses a client may move to (step 5, part 5d-iii)
  } deriving (Show)

-- | Q9's and Q13's values where the core has them, a server's. The
-- transport parameters (Q13):
--
-- * idle timeout 30 s, not the RFC's default of none: with none, a peer
--   that goes silent holds its connection for ever (space-leak review
--   L-7); a test that wants none sets 0;
-- * 1 MiB for the connection and for each bidirectional stream,
--   whoever opens it, as HTTP/2's windows (D6); 4 KiB for each
--   unidirectional stream;
-- * 100 bidirectional and 8 unidirectional streams (Q9).
--
-- The handshake's deadline is 10 s from the connection's creation, as
-- T4's on TCP: a peer that keeps sending valid Initials restarts the
-- idle timer, but cannot hold a handshake open past it (part 5).
--
-- The peer may give us 4 connection IDs at once
-- (@active_connection_id_limit@): one to move to and more in reserve.
--
-- The RFC's defaults for these are 0, which lets the client open no
-- stream and send nothing. @max_ack_delay@ 25 ms and
-- @ack_delay_exponent@ 3 are the RFC's defaults and are not sent.
--
-- 'csMaxDatagram' is 1200 until a driver sets the don't-fragment bit
-- (step 6; then 1472): without the bit a path MTU probe can be
-- fragmented, put together and acknowledged (RFC 9000 Section 14: "UDP
-- datagrams MUST NOT be fragmented at the IP layer").
defaultConnSettings :: ConnSettings
defaultConnSettings = ConnSettings
  { csAlpn = [B.pack [0x68, 0x71, 0x2d, 0x69, 0x6e, 0x74, 0x65, 0x72, 0x6f, 0x70]]   -- "hq-interop"
  , csParameters = defaultTransportParameters
      { tpMaxIdleTimeout = 30000
      , tpInitialMaxData = 1048576
      , tpInitialMaxStreamDataBidiLocal = 1048576
      , tpInitialMaxStreamDataBidiRemote = 1048576
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
      -- # These transport parameters SHOULD also provide at least 1,024
      -- # bytes of flow-control credit to each unidirectional stream.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
      -- # Because the contents of the control stream are used to manage the
      -- # behavior of other streams, endpoints SHOULD provide enough
      -- # flow-control credit to keep the peer's control stream from
      -- # becoming blocked.
      , tpInitialMaxStreamDataUni = 4096
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.1
      -- # In order to permit these streams to open, an HTTP/3 server SHOULD
      -- # configure non-zero minimum values for the number of permitted
      -- # streams and the initial stream flow-control window.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.1
      -- # So as to not unnecessarily limit parallelism, at least 100 request
      -- # streams SHOULD be permitted at a time.
      , tpInitialMaxStreamsBidi = 100
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
      -- # Therefore, the transport parameters sent by both clients and
      -- # servers MUST allow the peer to create at least three
      -- # unidirectional streams.
      , tpInitialMaxStreamsUni = 8
      , tpActiveConnectionIdLimit = 4 }
  , csBufferedMax = 10
  , csAckDelay = milliseconds 20
  , csAmplification = 3
  , csFlightCap = Nothing
  , csPacing = True
  , csRecordCap = Nothing
  , csInitialWindow = Nothing
  , csInitialRtt = milliseconds 333
  , csHandshakeTimeout = Just (milliseconds 10000)
  , csConfidentialityLimit = 2 ^ (23 :: Int)
  , csIntegrityLimit = 2 ^ (36 :: Int)
  , csSkipPacketNumbers = True
  , csMaxDatagram = 1200
  , csMtuProbeAfter = 30
  , csPathRule = defaultPathRule }

-- | A server connection, from the endpoint's acceptance.
data NewConn = NewConn
  { ncPath         :: !PathInfo
  , ncOurId        :: !(ConnectionId, ResetToken)  -- ^ our first ID, already routed
  , ncOriginalDcid :: !ConnectionId                -- ^ the client's first Destination Connection ID
  , ncRetryScid    :: !(Maybe ConnectionId)        -- ^ our Retry's Source Connection ID, after a Retry
  , ncClientScid   :: !ConnectionId
  , ncValidated    :: !Bool                        -- ^ the address came with a valid Retry token
  , ncSpin         :: !Bool                        -- ^ the spin bit, random: see 'clSpin'
  , ncEntropy      :: !ByteString                  -- ^ the first random octets, for skipped packet numbers
                                                   --   (step 4, part 4a-ii); then 'addEntropy' as 'entropyWanted' asks
  } deriving (Eq, Show)

-- | A client connection (for tests).
data ClientStart = ClientStart
  { clPath       :: !PathInfo
  , clDcid       :: !ConnectionId   -- ^ random, at least 8 octets (RFC 9000 Section 7.2)
  , clScid       :: !ConnectionId
  , clServerName :: !ByteString
  , clSpin       :: !Bool           -- ^ the spin bit of every 1-RTT packet: random, drawn by the
                                    --   caller for the connection ID (the spin bit disabled, RFC 9000
                                    --   Section 17.4)
  , clEntropy    :: !ByteString     -- ^ as 'ncEntropy'
  } deriving (Eq, Show)

------------------------------------------------------------------------
-- Receiving

-- | Before header protection is removed: the key to remove it with, or
-- why the packet goes no further.
data Admit
  = Unmask !KeyId
  | Buffer                  -- ^ a 1-RTT packet before its keys: give it back as 'PacketBuffered'
  | Refuse !DropReason
  deriving (Eq, Show)

-- | What a packet was opened as: given back with 'PacketOpened'.
data Opening = Opening
  { opLevel      :: !Level
  , opNumber     :: !Word64
  , opGeneration :: !Generation
  , opFirst      :: !Word8        -- ^ the first octet, header protection removed
  , opScid       :: !ConnectionId -- ^ a long header's Source Connection ID; empty for 1-RTT
  , opOurSequence :: !Word64      -- ^ the sequence number of the ID of ours it came to; 0 for a client's
                                  --   first Destination Connection ID, or a Retry's (step 5, part 5a)
  } deriving (Eq, Show)

data OpenPlan
  = OpenWith !KeyId !Opening
  | DropPacket !DropReason
  deriving (Eq, Show)

data DropReason
  = NoKeysYet
  | KeysDiscarded
  | Undecryptable
  | BufferedKeysFull
  | DuplicatePacket
  | WrongConnectionId     -- ^ not ours, not the datagram's first, or not the peer's first (RFC 9000 Sections 7.2, 12.2)
  | ShortInitialDatagram  -- ^ at a server, an Initial in a datagram under 1200 octets (Section 14.1)
  | TokenFromServer       -- ^ at a client, a server Initial with a token (Section 17.2.2)
  | ForgeableInitial      -- ^ an Initial with an error: dropped, since anyone can forge one
  | RetryDiscarded        -- ^ a Retry the client may not act on (Section 17.2.5)
  | AfterClose
  | TooShortToSample      -- ^ no whole header-protection sample (RFC 9001 Section 5.4.2):
                          --   never reached the AEAD, so not counted toward the integrity limit
  | Unparseable !Discard  -- ^ the parser's other discards: truncated, Fixed Bit zero, an ID over 20 octets
  | EarlyMove             -- ^ from another address than the peer's before the handshake is confirmed (Section 9)
  | UnknownServer         -- ^ at a client, from an address that is not the server's (Section 9)
  | RefusedAddress        -- ^ from an address the client may not move to ('csPathRule')
  | UnknownVersion        -- ^ not version 1, or Version Negotiation (RFC 9000 Section 5.2.1)
  deriving (Eq, Show)

------------------------------------------------------------------------
-- Sending

-- | A packet the core built, for the shell to seal: the AEAD over the
-- payload with the header as associated data, then header protection
-- (RFC 9001 Sections 5.3, 5.4).
data OutPacket = OutPacket
  { outLevel    :: !Level         -- ^ with its number, what 'SendFailed' names it by
  , outKey      :: !KeyId
  , outNumber   :: !Word64
  , outHeader   :: !ByteString    -- ^ unprotected, up to and including the packet number
  , outPnOffset :: !Int           -- ^ where the packet number starts in the header
  , outPayload  :: !ByteString    -- ^ frames and padding; the 16-octet tag is added in sealing
  } deriving (Eq, Show)

-- | One UDP datagram: its packets, coalesced in order.
newtype OutDatagram = OutDatagram [OutPacket]
  deriving (Eq, Show)

-- | The datagram's size once sealed.
datagramSize :: OutDatagram -> Int
datagramSize (OutDatagram ps) = sum [ B.length (outHeader p) + B.length (outPayload p) + 16 | p <- ps ]

------------------------------------------------------------------------
-- Steps

-- | What TLS answered, through the shell.
data TlsEvent
  = TlsSend !Level !ByteString           -- ^ handshake octets to send in CRYPTO frames
  | TlsKeys !Level !Direction !KeyId     -- ^ keys installed (by the shell, which numbers them)
  | TlsDone !ByteString !ByteString      -- ^ the ALPN agreed, the peer's transport parameters
  | TlsAlert !Word8                      -- ^ 0x0100 + alert (RFC 9001 Section 4.8)
  | TlsFailed                            -- ^ a failure without an alert: 0x0128
  deriving (Eq, Show)

-- | A stream's ID (RFC 9000 Section 2.1): its two low bits are its
-- initiator and its direction.
newtype StreamId = StreamId Word64
  deriving (Eq, Ord, Show)

data Input
  = DatagramArrived !PathInfo !Int                    -- ^ its size, before anything else
  | PacketOpened !PathInfo !Opening !ByteString       -- ^ the plaintext frames
  | PacketOpenedAt !Time !PathInfo !Opening !ByteString
                                                      -- ^ a buffered packet, replayed: its arrival time, for its
                                                      --   ACK's RTT sample and the delay our ACK reports (4a-ii)
  | PacketUndecryptable !PathInfo !Opening
  | PacketDropped !DropReason                         -- ^ counted
  | PacketBuffered !PathInfo !Time !ByteString        -- ^ a 1-RTT packet's octets, still protected, and when it arrived
  | RetryReceived !ConnectionId !ByteString           -- ^ a Retry whose tag the shell checked: its Source Connection ID, its token
  | Tls ![TlsEvent]
  | KeysDerived !KeyId !KeyId                         -- ^ the old, the next
  | Timeout
  | SendFailed !PathInfo ![(Level, Word64)] !Int      -- ^ the socket refused a datagram for its size (EMSGSIZE): its
                                                      --   path, its
                                                      --   packets' levels and numbers, and its size. They are sent
                                                      --   again in smaller datagrams, or, refused at 1200 or under,
                                                      --   the path has failed: the connection closes if it has
                                                      --   no other (4e-ii, 5d-iii)
  | Shutdown !Word64 !ByteString                      -- ^ an application close (0x1d): its code and reason
  | RefuseHandshake                                   -- ^ a server shutting down: a connection whose handshake is
                                                      --   not complete is closed with CONNECTION_REFUSED; nothing
                                                      --   after that (step 6, part 6a)
  | ServerFailed                                      -- ^ the server around the connection failed: closed with
                                                      --   INTERNAL_ERROR
  | StreamSend !StreamId ![ByteString] !Bool          -- ^ octets to send on a stream, and whether they end it:
                                                      --   answered by one 'StreamWritable', unless they end it
  | StreamConsumed !StreamId !Int                     -- ^ the application consumed this much of a stream's data:
                                                      --   credit back (Q13, D6)
  | Probe !Word64                                     -- ^ the application's PING, with a number: one ack-eliciting
                                                      --   packet at the highest level with keys (as quinn's @ping@),
                                                      --   not loss recovery's probe; answered by 'ProbeAcked' with
                                                      --   the number, sent again if lost (step 4, part 4b-ii)
  | StreamReset !StreamId !Word64                     -- ^ our RESET_STREAM, with its code: what is held is dropped (R10)
  | StopSending !StreamId !Word64                     -- ^ our STOP_SENDING, with its code: the application reads no
                                                      --   more, and the stream's credit comes back (R2)
  | StreamPriority !StreamId !Priority                -- ^ the stream's priority for sending (RFC 9218, R18)
  | StreamRelease !StreamId                           -- ^ the handler is done with a peer's bidirectional stream:
                                                      --   once, after our sending part ended (a fin or a reset);
                                                      --   read no more, as 'StopSending' but with no frame; the
                                                      --   stream freed once both parts are terminal (part 3c)
  | LocalIds ![(ConnectionId, ResetToken)]            -- ^ the endpoint's answer to 'WantIds': the next IDs of ours
  | PeerReset                                         -- ^ a datagram the shell found to be a stateless reset: its first
                                                      --   packet did not open and it ends with a token of
                                                      --   'connResetTokens' (step 5, part 5a)
  deriving (Eq, Show)

data Output
  = Transmit !PathInfo ![OutDatagram]
  | Deadline !Time
  | InitialKeys !ConnectionId                         -- ^ answered with 'Tls' and both Initial keys
  | TlsProvide !Level !ByteString                     -- ^ CRYPTO octets for TLS, in order
  | DeriveNextKeys !KeyId                             -- ^ answered with 'KeysDerived'
  | KeysDiscard !KeyId
  | HandshakeConfirmed                                -- ^ at a server, the shell frees TLS
  | Replay ![(PathInfo, Time, ByteString)]            -- ^ buffered 1-RTT packets, through the shell's 'replay'
  | ToEndpoint !EndpointEvent
  | Dropped !DropReason
  | SealClose !OutDatagram                           -- ^ our CONNECTION_CLOSE: sealed by the shell and kept,
                                                     --   not sent; every write key is discarded after it
  | SendClose !PathInfo                              -- ^ send the kept close (RFC 9000 Section 10.2.1)
  | ClosingUntil !Time !CloseReason                  -- ^ we closed, and why; the connection ends then
  | DrainingUntil !Time !CloseReason                 -- ^ the peer closed; the connection ends then. With what
                                                     --   'Closed' will say: our own close, if that came first
  | Closed !CloseReason                              -- ^ the end: every key gone
  | StreamOpened !StreamId                           -- ^ a stream the peer opened, lowest first
  | StreamData !StreamId !ByteString !Bool           -- ^ in order, a copy (Q3); with the fin
  | StreamResetByPeer !StreamId !Word64              -- ^ its RESET_STREAM's application error code
  | StreamWritable !StreamId !Int                    -- ^ the answer to a 'StreamSend': send again, this much
                                                     --   room left (Q9's bounds, R12)
  | StreamAcknowledged !StreamId !Int                -- ^ this many more of a stream's octets acknowledged, as a
                                                     --   prefix (Q13a)
  | StreamFinished !StreamId                         -- ^ every octet of our sending part and its fin acknowledged:
                                                     --   once, after the step's 'StreamAcknowledged' if it has one, and never of
                                                     --   a part that was reset, by us or at the peer's STOP_SENDING
                                                     --   (step 7, part 7b)
  | ProtocolMisuse !Misuse                           -- ^ the application's bug: the connection closes with
                                                     --   INTERNAL_ERROR (as HTTP/2's)
  | StreamStopSending !StreamId !Word64              -- ^ the peer's STOP_SENDING, with its code: the stream is
                                                     --   reset with it, and a send waiting is answered (R4)
  | PeerStreamLimit !StreamKind !Word64              -- ^ how many streams of a kind the peer lets us open: at
                                                     --   the handshake's completion, and as it raises it (R3)
  | PathNew !PathInfo                                -- ^ the peer was heard from another address (part 5d-iii)
  | PathValidated !PathInfo                          -- ^ the peer is at that address, and the path carries 1200 octets
  | PathActive !PathInfo                             -- ^ everything goes there from now on
  | PathAbandoned !PathInfo                          -- ^ forgotten: failed, or no longer used
  | ProbeAcked !Word64                               -- ^ a 'Probe''s PING acknowledged: its number, once while
                                                     --   it is outstanding (for GOAWAY's round trip, Q17)
  deriving (Eq, Show)

-- | An input that makes no sense in the connection's state: the
-- application's bug (as HTTP/2's and HTTP/1.1's). The connection
-- closes with INTERNAL_ERROR.
data Misuse
  = SentBeforeWritable !StreamId     -- ^ octets sent before the last 'StreamSend' was answered (R12, as HTTP/2's C5)
  | SentAfterEnd !StreamId           -- ^ a 'StreamSend' after one that ended the stream, or after our 'StreamReset'
  | NotOpened !StreamId              -- ^ a stream of ours past the next of its type, or the peer's not yet opened
                                     --   (never one freed)
  | ReceiveOnly !StreamId            -- ^ a 'StreamSend' or 'StreamReset' on the peer's unidirectional stream
  | SendOnly !StreamId               -- ^ a 'StopSending' on our unidirectional stream
  | ServerBidirectional !StreamId    -- ^ a server's own bidirectional stream: RFC 9114 Section 6.1 forbids it
  | BeforeHandshake !StreamId        -- ^ a stream of ours before the handshake completed: the peer's limits unknown
  | CodeTooLarge !Word64             -- ^ an error code past 2^62 - 1, which no frame can carry
  | NotReleasable !StreamId          -- ^ a 'StreamRelease' for a stream of ours or the peer's unidirectional
                                     --   stream: only the peer's bidirectional streams are released (R9)
  | ReleasedTwice !StreamId          -- ^ a second 'StreamRelease'
  | ReleasedOpen !StreamId           -- ^ a 'StreamRelease' before our sending part ended
  deriving (Eq, Show)

data EndpointEvent
  = HandshakeCompleted   -- ^ the interface's HandshakeDone, renamed: the frame has that name
  | ConnClosed
  | WantIds !Int         -- ^ make so many connection IDs of ours, as long as the handshake's, each with
                         --   its reset token, and route them here: answered by one 'LocalIds' with
                         --   exactly as many: any missing are not asked for again (part 5a)
  | RetireId !ConnectionId
                         -- ^ one of our IDs no longer routes here: the peer retired it a PTO ago (part 5a)
  | PeerToken !PathInfo !ResetToken !Bool
                         -- ^ the reset token of a peer's ID that came into use on a path (True) or
                         --   out of it: a stateless reset may come under no ID we know (part 5a)
  | ConnClosing !Time !PathInfo !Int !ByteString
                         -- ^ we closed, and the close is sealed: until when it is to answer, the
                         --   peer's address, the octets that may still go there with no more from
                         --   it, and its sealed octets, which the
                         --   shell puts there: none from the core (step 6, parts 6a and 6b)
  | ConnDraining !Time   -- ^ the peer closed, or we did with none of its IDs to send the close to:
                         --   until when its packets are to be dropped
  deriving (Eq, Show)

-- | Why a connection ended.
data CloseReason
  = ClosedByUs !CloseCode !ByteString     -- ^ the code and reason we sent
  | ClosedByPeer !CloseCode !ByteString   -- ^ the peer's CONNECTION_CLOSE
  | IdleTimeout                           -- ^ silently (RFC 9000 Section 10.1)
  | HandshakeTimeout                      -- ^ silently: not completed by 'csHandshakeTimeout' (part 5)
  | ResetByPeer                           -- ^ the peer's stateless reset (RFC 9000 Section 10.3.1): it has lost the connection
  deriving (Eq, Show)

-- | A CONNECTION_CLOSE's code: of type 0x1c, with the frame type that
-- caused it (0 when none), or of type 0x1d.
data CloseCode
  = TransportCode !TransportError !Word64
  | ApplicationCode !Word64
  deriving (Eq, Show)

-- | RFC 9001 Section 4.1.1 and 4.1.2: a server confirms when TLS
-- completes; a client completes then, and confirms on HANDSHAKE_DONE.
-- Closing and draining (RFC 9000 Section 10.2) last until the end.
data State = Handshaking | Complete | Confirmed | Closing | Draining | Ended
  deriving (Eq, Ord, Show)
