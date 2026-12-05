-- | The connection core's types (docs/quic-interface.hs, with step 2
-- part 3's changes: docs/quic-design.md, "Step 2, part 3"). Only what
-- step 2 uses is here; later steps add the rest of the interface's
-- constructors (streams, paths, timers of loss recovery).
module Hyperdrive.QUIC.Connection.Types
  ( -- * Common
    Level
  , Direction(..)
  , ConnectionId(..)
  , ResetToken(..)
  , Address(..)
  , IP(..)
  , PathInfo(..)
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
  , EndpointEvent(..)
  , CloseReason(..)
  , Side(..)
  , State(..)
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Word (Word16, Word32, Word64, Word8)
import Hyperdrive.QUIC.Error (TransportError)
import Hyperdrive.QUIC.Keys (Generation, KeyId)
import Hyperdrive.QUIC.Packet (Discard)
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters (TransportParameters, defaultTransportParameters)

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

-- | Ours from IP_PKTINFO, theirs from recvmsg. Step 2 has one path.
data PathInfo = PathInfo { pathLocal :: !Address, pathRemote :: !Address }
  deriving (Eq, Ord, Show)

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
  } deriving (Eq, Show)

defaultConnSettings :: ConnSettings
defaultConnSettings = ConnSettings
  { csAlpn = [B.pack [0x68, 0x71, 0x2d, 0x69, 0x6e, 0x74, 0x65, 0x72, 0x6f, 0x70]]   -- "hq-interop"
  , csParameters = defaultTransportParameters
  , csBufferedMax = 10
  , csAckDelay = milliseconds 20
  , csAmplification = 3
  , csFlightCap = Nothing }

-- | A server connection, from the endpoint's acceptance.
data NewConn = NewConn
  { ncPath         :: !PathInfo
  , ncOurId        :: !(ConnectionId, ResetToken)  -- ^ our first ID, already routed
  , ncOriginalDcid :: !ConnectionId                -- ^ the client's first Destination Connection ID
  , ncRetryScid    :: !(Maybe ConnectionId)        -- ^ our Retry's Source Connection ID, after a Retry
  , ncClientScid   :: !ConnectionId
  , ncValidated    :: !Bool                        -- ^ the address came with a valid Retry token
  } deriving (Eq, Show)

-- | A client connection (for tests).
data ClientStart = ClientStart
  { clPath       :: !PathInfo
  , clDcid       :: !ConnectionId   -- ^ random, at least 8 octets (RFC 9000 Section 7.2)
  , clScid       :: !ConnectionId
  , clServerName :: !ByteString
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
  | UnknownVersion        -- ^ not version 1, or Version Negotiation (RFC 9000 Section 5.2.1)
  deriving (Eq, Show)

------------------------------------------------------------------------
-- Sending

-- | A packet the core built, for the shell to seal: the AEAD over the
-- payload with the header as associated data, then header protection
-- (RFC 9001 Sections 5.3, 5.4).
data OutPacket = OutPacket
  { outKey      :: !KeyId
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

data Input
  = DatagramArrived !PathInfo !Int                    -- ^ its size, before anything else
  | PacketOpened !PathInfo !Opening !ByteString       -- ^ the plaintext frames
  | PacketUndecryptable !PathInfo !Opening
  | PacketDropped !DropReason                         -- ^ counted
  | PacketBuffered !PathInfo !Time !ByteString        -- ^ a 1-RTT packet's octets, still protected, and when it arrived
  | RetryReceived !ConnectionId !ByteString           -- ^ a Retry whose tag the shell checked: its Source Connection ID, its token
  | Tls ![TlsEvent]
  | KeysDerived !KeyId !KeyId                         -- ^ the old, the next
  | Timeout
  | Shutdown !TransportError
  | Probe                                             -- ^ the application's PING: one ack-eliciting packet at the
                                                      --   highest level with keys (as quinn's @ping@), not
                                                      --   loss recovery's probe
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
  | Closed !CloseReason
  deriving (Eq, Show)

data EndpointEvent
  = HandshakeCompleted   -- ^ the interface's HandshakeDone, renamed: the frame has that name
  | ConnClosed
  deriving (Eq, Show)

data CloseReason = CloseReason
  { closedBy    :: !Side
  , closeCode   :: !TransportError
  , closeFrame  :: !(Maybe Word64)
  , closePhrase :: !ByteString
  } deriving (Eq, Show)

data Side = Us | Peer | Idle | Stateless
  deriving (Eq, Show)

-- | RFC 9001 Section 4.1.1 and 4.1.2: a server confirms when TLS
-- completes; a client completes then, and confirms on HANDSHAKE_DONE.
data State = Handshaking | Complete | Confirmed | Ended
  deriving (Eq, Ord, Show)
