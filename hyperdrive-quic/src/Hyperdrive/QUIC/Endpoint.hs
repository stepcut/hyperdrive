-- | The endpoint: what stands between the socket and the connections
-- (docs/quic-design.md, "Step 5: the endpoint", part 5b). It routes
-- each datagram to its connection, admits new ones, and decides on the
-- replies that keep no state: Version Negotiation, Retry, stateless
-- resets and refusals. For a connection that has closed it answers
-- itself, from a stand-in (step 6, part 6b).
--
-- Pure, and owned by one thread. What needs a key or random octets it
-- asks of its shell with an output, and the shell answers with an input
-- before it gives the next one. A question carries all that its answer
-- is about, so nothing is held meanwhile.
--
-- Every datagram has one fate: 'ERoute', 'EAccepted', 'ESend',
-- 'EAnswerClose', 'EResetDetected' or 'EDropped', after any questions.
module Hyperdrive.QUIC.Endpoint
  ( -- * Settings
    EndpointSettings(..)
  , defaultEndpointSettings
  , AdmissionSettings(..)
  , defaultAdmissionSettings
  , BucketSettings(..)
  , PortVerdict(..)
  , defaultPortRule
    -- * The endpoint
  , Endpoint
  , newEndpoint
  , endpointStep
  , EndpointCounts(..)
  , endpointCounts
  , StandInTotals(..)
  , standInTotals
    -- * Steps
  , ConnHandle(..)
  , HandOver(..)
  , EInput(..)
  , EOutput(..)
  , StatelessReply(..)
  , DropCause(..)
    -- * Questions to the shell
  , Incoming(..)
  , TokenCheck(..)
  , Admitted(..)
  , Fresh(..)
  , IdsWanted(..)
  , TokenHash(..)
    -- * Admission
  , AdmissionState(..)
  , Admission(..)
  , admitUnread
  , admit
  ) where

import Control.Monad ((<$!>))
import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Word (Word16, Word32, Word64)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error (TransportError, connectionRefused, invalidToken)
import Hyperdrive.QUIC.Packet
import Hyperdrive.QUIC.Time

------------------------------------------------------------------------
-- Settings

data EndpointSettings = EndpointSettings
  { esAdmission :: !AdmissionSettings
  , esPortRule  :: !(Word16 -> PortVerdict)  -- ^ by the source port (Q8)
  , esVersions  :: !BucketSettings   -- ^ Version Negotiation: it answers 1200 octets with fewer
  , esRetries   :: !BucketSettings   -- ^ Retry: so does it, but a client that comes during a flood of unknown
                                     --   versions needs one; a flood of forged Initials does empty this
  , esResets    :: !BucketSettings   -- ^ stateless resets, apart: 22 octets draw one, so a flood of them is
                                     --   cheap, and must not starve the others
  , esRefusals  :: !BucketSettings   -- ^ CONNECTION_REFUSED and INVALID_TOKEN: they answer 1200 octets too,
                                     --   but cost the shell more than a Retry
  , esThrottled :: !BucketSettings   -- ^ datagrams for no connection from the throttled ports, together
  , esStandIns  :: !Int              -- ^ closed connections answered for; one more, and that which ends
                                     --   soonest goes
  }

defaultEndpointSettings :: EndpointSettings
defaultEndpointSettings = EndpointSettings
  { esAdmission = defaultAdmissionSettings
  , esPortRule = defaultPortRule
  , esVersions = BucketSettings 1000 1000
  , esRetries = BucketSettings 1000 1000
  , esResets = BucketSettings 100 10
  , esRefusals = BucketSettings 100 100
  , esThrottled = BucketSettings 10 10
  , esStandIns = 10000 }

-- | How many of each there may be. "Above" counts the connection being
-- admitted: with 'retryAbove' 100, the 101st handshake draws a Retry.
data AdmissionSettings = AdmissionSettings
  { maxConnections          :: !Int   -- ^ from acceptance to 'EConnClosed'; then CONNECTION_REFUSED (Q9)
  , retryAbove              :: !Int   -- ^ handshakes in progress (Q7)
  , retryAbovePerPrefix     :: !Int   -- ^ those without a valid token from one IPv4 address or IPv6 /64 (Q7)
  , validatedAbovePerPrefix :: !Int   -- ^ those with one: refused above it (step 5, question 4)
  , dropAbove               :: !Int   -- ^ handshakes in progress: dropped unread above it (Q7)
  , alwaysRetry             :: !Bool
  } deriving (Eq, Show)

defaultAdmissionSettings :: AdmissionSettings
defaultAdmissionSettings = AdmissionSettings
  { maxConnections = 10000
  , retryAbove = 100
  , retryAbovePerPrefix = 10
  , validatedAbovePerPrefix = 100
  , dropAbove = 1000
  , alwaysRetry = False }

-- | A token bucket: how many it holds, full at the start, and how many
-- come back a second.
data BucketSettings = BucketSettings { bucketSize :: !Word32, bucketPerSecond :: !Word32 }
  deriving (Eq, Show)

data PortVerdict = PortAllow | PortThrottle | PortDrop
  deriving (Eq, Show)

-- | Ports below 1024 belong to services, never to clients; the others
-- named are known reflectors that a client may have by chance (Q8, as
-- s2n-quic).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-21.5.6
-- # Endpoints MAY
-- # choose to avoid sending datagrams to these ports or not send
-- # datagrams that match these patterns prior to validating the
-- # destination address.
defaultPortRule :: Word16 -> PortVerdict
defaultPortRule p
  | p < 1024 = PortDrop
  | p `elem` [1900, 3702, 5353, 5355, 11211] = PortThrottle
  | otherwise = PortAllow

------------------------------------------------------------------------
-- Steps

-- | A connection, by the endpoint's number for it: never used again.
newtype ConnHandle = ConnHandle Int
  deriving (Eq, Ord, Show)

data EInput
  = EDatagram !PathInfo !ByteString
  | ETruncated !PathInfo                            -- ^ longer than the buffer it was read into (MSG_TRUNC)
  | EShutdown                                       -- ^ refuse new connections from now on
  | EOwners !Int
    -- ^ so many connections have a thread, now, those among them that have
    -- closed and whose handlers are still at work. They count toward
    -- 'maxConnections', or clients that open and close could have any
    -- number of them
    -- The shell's answers
  | ETokenHashed !PathInfo !ByteString !TokenHash   -- ^ to 'EHashToken'
  | ETokenOpened !Incoming !TokenCheck              -- ^ to 'EOpenToken'
  | EPrepared !Admitted !Fresh                      -- ^ to 'EPrepare'
  | EIdsMade !IdsWanted ![(ConnectionId, ResetToken)] -- ^ to 'EMakeIds'
    -- From the connections: the core's 'EndpointEvent's
  | EHandshakeCompleted !ConnHandle
  | EConnClosing !ConnHandle !HandOver              -- ^ we closed it: a stand-in answers for it from now on
  | EConnDraining !ConnHandle !Time                 -- ^ the peer did: one that answers nothing, until then
  | EConnClosed !ConnHandle                         -- ^ its routes, tokens and counts go
  | EWantIds !ConnHandle !Int                       -- ^ answered by one 'EGiveIds' with exactly as many
  | ERetireId !ConnHandle !ConnectionId
  | EPeerToken !ConnHandle !Address !TokenHash !Bool
                                                    -- ^ a 'PeerToken', its token hashed by the shell: the
                                                    --   endpoint never has one in the clear (R5)
  | ECloseUnsent !ConnHandle                        -- ^ the last 'EAnswerClose' for this one did not go,
                                                    --   or, after 'EConnClosing', the connection's own close
  deriving (Eq, Show)

-- | What a connection of ours that closes leaves its stand-in: the
-- core's 'ConnClosing'.
data HandOver = HandOver
  { hoUntil  :: !Time
  , hoPath   :: !PathInfo     -- ^ the address it last used: the only one answered
  , hoLeft   :: !Int          -- ^ what may still go there unanswered; the greatest Int if it is validated
  , hoOctets :: !ByteString   -- ^ the close, sealed; if empty, nothing is answered
  } deriving (Eq, Show)

data EOutput
  = ERoute !ConnHandle !PathInfo !ByteString
  | EAccepted !ConnHandle !NewConn !ByteString      -- ^ start a connection, then give it this first datagram
  | EGiveIds !ConnHandle ![(ConnectionId, ResetToken)] -- ^ 'LocalIds', already routed
  | EResetDetected !ConnHandle                      -- ^ 'PeerReset'
  | ESend !PathInfo !StatelessReply                 -- ^ the shell builds and sends it
  | EAnswerClose !ConnHandle !PathInfo !ByteString  -- ^ a closed connection's close, to send as it is
  | EDropped !DropCause
    -- Questions
  | EHashToken !PathInfo !ByteString                -- ^ the keyed hash of the datagram's last 16 octets
  | EOpenToken !Incoming                            -- ^ is its token a Retry's of ours, and good?
  | EPrepare !Admitted                              -- ^ what a new connection needs
  | EMakeIds !IdsWanted                             -- ^ 'idsMissing' new IDs, with their reset tokens
  deriving (Eq, Show)

data StatelessReply
  = ReplyVersions !Word32 !ByteString !ByteString   -- ^ Version Negotiation: the version the client asked for,
                                                    --   which it must not list, and the client's destination
                                                    --   and source IDs, up to 255 octets each
  | ReplyRetry !ConnectionId !ConnectionId          -- ^ the same of its Initial; the shell draws our new ID
  | ReplyReset !ConnectionId !Int                   -- ^ a stateless reset: the ID it answers, and its size
  | ReplyRefuse !ByteString !TransportError         -- ^ a CONNECTION_CLOSE for the Initial that starts this
                                                    --   datagram, if the shell finds it authentic
  deriving (Eq, Show)

data DropCause
  = PortRule
  | ThrottledPort
  | BucketEmpty
  | TruncatedDatagram
  | NotQuic
  | StrayVersionNegotiation
  | ShortUnknownVersion
  | ShortInitial             -- ^ an Initial in a datagram under 1200 octets
  | ShortConnectionId        -- ^ a client's first ID under 8 octets
  | NoConnection
  | HandshakesFull
    -- For a connection that has closed
  | ClosedQuiet              -- ^ no answer is due, or none ever
  | ClosedElsewhere          -- ^ from another address than it last used
  | ClosedLimit              -- ^ an answer is due, but is more than three times what has come
  | ClosedReset              -- ^ the peer's stateless reset: no answers from now on
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A client's Initial for no connection we have. Its IDs and token are
-- slices of the datagram.
data Incoming = Incoming
  { inPath     :: !PathInfo
  , inDcid     :: !ConnectionId
  , inScid     :: !ConnectionId
  , inToken    :: !ByteString
  , inDatagram :: !ByteString
  } deriving (Eq, Show)

-- | A token of ours is bound to the Retry's source ID, the Initial's
-- destination ID, so only the original one is new here.
data TokenCheck
  = NoToken                          -- ^ or one that is not a Retry's of ours (RFC 9000 Section 8.1.3)
  | RetryTokenValid !ConnectionId    -- ^ the client's original Destination Connection ID
  | RetryTokenInvalid
  deriving (Eq, Show)

-- | A connection to start: its Initial, and the original ID if it came
-- with a valid token.
data Admitted = Admitted !Incoming !(Maybe ConnectionId)
  deriving (Eq, Show)

-- | The random parts of a 'NewConn'.
data Fresh = Fresh
  { freshId      :: !(ConnectionId, ResetToken)
  , freshSpin    :: !Bool
  , freshEntropy :: !ByteString
  } deriving (Eq, Show)

data IdsWanted = IdsWanted
  { idsFor     :: !ConnHandle
  , idsMissing :: !Int
  , idsMade    :: ![(ConnectionId, ResetToken)]  -- ^ routed already, given with the rest
  } deriving (Eq, Show)

-- | A client's reset token through a keyed hash of the shell's.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # When comparing a datagram to stateless reset token values, endpoints
-- # MUST perform the comparison without leaking information about the
-- # value of the token.
newtype TokenHash = TokenHash ByteString
  deriving (Eq, Ord, Show)

------------------------------------------------------------------------
-- Admission

data AdmissionState = AdmissionState
  { liveConnections      :: !Int
  , handshakesInProgress :: !Int
  , handshakesForPrefix  :: !Int    -- ^ without a valid token
  , validatedForPrefix   :: !Int    -- ^ with one
  , shuttingDown         :: !Bool
  } deriving (Eq, Show)

data Admission = Accept | SendRetry | Reject | Drop | CloseInvalidToken
  deriving (Eq, Show)

-- | What is decided before a new connection's token is opened, so that
-- nothing is spent on it; Nothing to go on.
admitUnread :: AdmissionSettings -> AdmissionState -> Maybe Admission
admitUnread s st
  | handshakesInProgress st >= dropAbove s = Just Drop
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.2
  -- # If a server refuses to accept a new connection, it SHOULD send an
  -- # Initial packet containing a CONNECTION_CLOSE frame with error code
  -- # CONNECTION_REFUSED.
  | shuttingDown st || liveConnections st >= maxConnections s = Just Reject
  | otherwise = Nothing

-- | The rest, with the token opened.
admit :: AdmissionSettings -> AdmissionState -> TokenCheck -> Admission
admit s st check = case check of
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.2
  -- # Instead, the
  -- # server SHOULD immediately close (Section 10.2) the connection with an
  -- # INVALID_TOKEN error.
  RetryTokenInvalid -> CloseInvalidToken
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.2
  -- # In response to processing an Initial packet containing a token that
  -- # was provided in a Retry packet, a server cannot send another Retry
  -- # packet; it can only refuse the connection or permit it to proceed.
  --
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.3
  -- # If the validation succeeds, the server SHOULD then allow
  -- # the handshake to proceed.
  RetryTokenValid _
    | validatedForPrefix st >= validatedAbovePerPrefix s -> Reject
    | otherwise -> Accept
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.3
  -- # If the token is invalid, then the
  -- # server SHOULD proceed as if the client did not have a validated
  -- # address, including potentially sending a Retry packet.
  NoToken
    | alwaysRetry s || handshakesInProgress st >= retryAbove s
        || handshakesForPrefix st >= retryAbovePerPrefix s -> SendRetry
    | otherwise -> Accept

-- | Whose handshakes are counted together: an IPv4 address, also when it
-- comes mapped into IPv6, or an IPv6 /64.
data Prefix = Prefix4 !Word32 | Prefix6 !Word64
  deriving (Eq, Ord)

prefixOf :: Address -> Prefix
prefixOf a = case addrIP a of
  IPv4 v4 -> Prefix4 v4
  IPv6 0 lo | lo `shiftR` 32 == 0xffff -> Prefix4 (fromIntegral lo)
  IPv6 hi _ -> Prefix6 hi

------------------------------------------------------------------------
-- Buckets

-- | What a bucket held at a time, in thousand-millionths of a token: a
-- rate a second is then as many of them a nanosecond.
data Bucket = Bucket !Word64 !Time

fullBucket :: BucketSettings -> Time -> Bucket
fullBucket s = Bucket (bucketCap s)

bucketCap :: BucketSettings -> Word64
bucketCap s = fromIntegral (bucketSize s) * oneToken

oneToken :: Word64
oneToken = 1000000000

-- | Take one token, if there is one.
takeToken :: BucketSettings -> Time -> Bucket -> Maybe Bucket
takeToken s now (Bucket held at)
  | level < oneToken = Nothing
  | otherwise = Just (Bucket (level - oneToken) (max now at))
  where
    Duration elapsed = since now at
    rate = fromIntegral (bucketPerSecond s)
    room = bucketCap s - held
    -- the product is at most the room, so it cannot overflow
    level | rate > 0 && elapsed > room `div` rate = bucketCap s
          | otherwise = held + elapsed * rate

------------------------------------------------------------------------
-- The endpoint

data Endpoint = Endpoint
  { eSettings   :: !EndpointSettings
  , eNext       :: !Int                              -- ^ the next connection's handle
  , eConns      :: !(IM.IntMap Entry)                -- ^ by handle
  , eLive       :: !Int                              -- ^ how many: 'IM.size' walks the whole map
  , eOurIds     :: !(IM.IntMap Int)                  -- ^ our IDs, as numbers, to handles
  , eFirst      :: !(M.Map (Address, ByteString) Int)
      -- ^ by the client's address and the ID its first flight goes to:
      -- its original one, or our Retry's. Ordered, not hashed: a client
      -- chooses these IDs, and cannot make a lookup slow (D6)
  , eTokens     :: !(M.Map Address (M.Map TokenHash Int))
      -- ^ the clients' reset tokens in use, by the address they are used
      -- toward; no address without any
  , eHandshakes :: !Int
  , ePrefixes   :: !(M.Map Prefix InProgress)        -- ^ no prefix without any
  , eVersions   :: !Bucket
  , eRetries    :: !Bucket
  , eResets     :: !Bucket
  , eRefusals   :: !Bucket
  , eThrottled  :: !Bucket
  , eShutdown   :: !Bool
  , eOwners     :: !Int                              -- ^ as last told
  , eStandIns   :: !(IM.IntMap StandIn)              -- ^ by the handle of the connection each stands for
  , eEnds       :: !(S.Set End)                      -- ^ theirs, the soonest first
  , eTotals     :: !StandInTotals }

-- | A prefix's handshakes in progress: without a valid token, and with.
data InProgress = InProgress !Int !Int

-- | What is to be undone when a connection closes.
data Entry = Entry
  { enIds       :: ![Int]                       -- ^ its IDs in 'eOurIds'
  , enFirst     :: !(Address, ByteString)       -- ^ its key in 'eFirst'
  , enHandshake :: !(Maybe Bool)                -- ^ in progress, and whether with a valid token
  , enTokens    :: !(S.Set (Address, TokenHash)) }

-- | What answers for a connection that has closed (step 6, part 6b).
-- The routes are the connection's still, the ID its first flight goes to
-- among them: a client that has not heard repeats its Initial, which
-- without the route would begin a second connection.
data StandIn = StandIn
  { siEntry  :: !Entry                -- ^ its routes and tokens; 'enHandshake' says nothing here
  , siUntil  :: !Time
  , siClose  :: !(Maybe Close) }     -- ^ Nothing: it answers nothing

data Close = Close
  { coPath   :: !PathInfo
  , coOctets :: !ByteString
  , coLeft   :: !Int                 -- ^ octets that may be sent now
  , coHeard  :: !Int                 -- ^ datagrams from its address
  , coOwed   :: !Bool                -- ^ one goes as soon as 'coLeft' allows
  , coGiven  :: !Bool }              -- ^ one was given to send, and may still be said not to have gone

-- | When a stand-in ends, and whose it is.
data End = End !Time !Int
  deriving (Eq, Ord)

-- | Of the stand-ins, since the start.
data StandInTotals = StandInTotals
  { standInsMade      :: !Int
  , standInsPushedOut :: !Int   -- ^ for others, before their time
  , standInsEnded     :: !Int
  } deriving (Eq, Show)

standInTotals :: Endpoint -> StandInTotals
standInTotals = eTotals

newEndpoint :: EndpointSettings -> Time -> Endpoint
newEndpoint s now = Endpoint
  { eSettings = s
  , eNext = 0
  , eConns = IM.empty
  , eLive = 0
  , eOurIds = IM.empty
  , eFirst = M.empty
  , eTokens = M.empty
  , eHandshakes = 0
  , ePrefixes = M.empty
  , eVersions = fullBucket (esVersions s) now
  , eRetries = fullBucket (esRetries s) now
  , eResets = fullBucket (esResets s) now
  , eRefusals = fullBucket (esRefusals s) now
  , eThrottled = fullBucket (esThrottled s) now
  , eShutdown = False
  , eOwners = 0
  , eStandIns = IM.empty
  , eEnds = S.empty
  , eTotals = StandInTotals 0 0 0 }

-- | What the endpoint holds: all 0 once every connection has closed, and
-- the stand-ins' time is past.
data EndpointCounts = EndpointCounts
  { countConnections :: !Int
  , countIds         :: !Int
  , countFirst       :: !Int
  , countTokens      :: !Int   -- ^ the addresses that have any
  , countHandshakes  :: !Int
  , countPrefixes    :: !Int
  , countKept        :: !Int   -- ^ the IDs and tokens kept with the connections, to undo at their end,
                               --   and with the stand-ins
  , countStandIns    :: !Int
  } deriving (Eq, Show)

endpointCounts :: Endpoint -> EndpointCounts
endpointCounts e = EndpointCounts
  { countConnections = eLive e
  , countIds = IM.size (eOurIds e)
  , countFirst = M.size (eFirst e)
  , countTokens = M.size (eTokens e)
  , countHandshakes = eHandshakes e
  , countPrefixes = M.size (ePrefixes e)
  , countKept = sum [ length (enIds en) + S.size (enTokens en) | en <- IM.elems (eConns e) ++ map siEntry (IM.elems (eStandIns e)) ]
  , countStandIns = S.size (eEnds e) }

endpointStep :: Time -> EInput -> Endpoint -> (Endpoint, [EOutput])
endpointStep now input e0 = case input of
  EDatagram path bs -> arrived now path bs e
  ETruncated _ -> (e, [EDropped TruncatedDatagram])
  EShutdown -> (e { eShutdown = True }, [])
  EOwners n -> (e { eOwners = n }, [])
  ETokenHashed path bs h -> case M.lookup (pathRemote path) (eTokens e) >>= M.lookup h of
    Just c
      | Just s <- IM.lookup c (eStandIns e) -> (e { eStandIns = IM.insert c s { siClose = Nothing } (eStandIns e) }, [EDropped ClosedReset])
      | otherwise -> (e, [EResetDetected (ConnHandle c)])
    Nothing -> unrouted now path bs e
  ETokenOpened inc check -> decide now inc check e
  EPrepared admitted fresh -> accept admitted fresh e
  EIdsMade wanted made -> idsArrived wanted made e
  EHandshakeCompleted h -> (onEntry h handshakeOver e, [])
  EConnClosing h ho -> (onEntry h (replaced (hoUntil ho) (closeOf ho)) e, [])
  EConnDraining h until' -> (onEntry h (replaced until' Nothing) e, [])
  EConnClosed h -> (onEntry h closed e, [])
  EWantIds h n
    | known h -> (e, [EMakeIds (IdsWanted h n [])])
    | otherwise -> (e, [])
  ERetireId h cid -> (onEntry h (retire cid) e, [])
  EPeerToken h addr t inUse -> (onEntry h (peerToken addr t inUse) e, [])
  ECloseUnsent (ConnHandle c) -> (e { eStandIns = IM.adjust unsent c (eStandIns e) }, [])
  where
    !e = swept now e0
    known (ConnHandle c) = IM.member c (eConns e)

------------------------------------------------------------------------
-- A datagram

-- | The checks in order, the order being the defence: the port before
-- anything is read; then our connections; then the clients' resets; and
-- only then what may be answered.
arrived :: Time -> PathInfo -> ByteString -> Endpoint -> (Endpoint, [EOutput])
arrived now path bs e
  | esPortRule (eSettings e) (addrPort remote) == PortDrop = (e, [EDropped PortRule])
  | Just c <- routeOf remote bs e = case IM.lookup c (eStandIns e) of
      Nothing -> (e, [ERoute (ConnHandle c) path bs])
      Just s -> standsIn now path (B.length bs) c s e
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
  -- # However, the comparison MUST be performed
  -- # when the first packet in an incoming datagram either cannot be
  -- # associated with a connection or cannot be decrypted.
  --
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3
  -- # However, endpoints MUST treat any packet ending in a
  -- # valid stateless reset token as a Stateless Reset, as other QUIC
  -- # versions might allow the use of a long header.
  --
  -- The second case, a packet that cannot be decrypted, is the
  -- connection's. A stand-in has no keys, and what comes under an ID of
  -- ours is its connection's: a reset has random octets there.
  | B.length bs >= smallestReset, M.member remote (eTokens e) = (e, [EHashToken path bs])
  | otherwise = unrouted now path bs e
  where remote = pathRemote path

-- | The connection a datagram's first packet belongs to. A short header
-- to an ID of ours is that connection's however short the packet: a
-- reset in answer would give its token to whoever sent it.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2
-- # If
-- # the packet has a non-zero-length Destination Connection ID
-- # corresponding to an existing connection, QUIC processes that packet
-- # accordingly.
routeOf :: Address -> ByteString -> Endpoint -> Maybe Int
routeOf remote bs e
  | B.null bs = Nothing
  | not (isLong bs) = ours (shortDcid bs)
  | otherwise = case parsePacket ourIdLength bs 0 of
      Parsed p
        | Just c <- ours (packetDcid p) -> Just c
        | packetType p == Initial -> M.lookup (remote, packetDcid p) (eFirst e)
      _ -> Nothing
  where ours cid = idNumber cid >>= \k -> IM.lookup k (eOurIds e)

-- | A datagram for no connection, and no client's reset.
unrouted :: Time -> PathInfo -> ByteString -> Endpoint -> (Endpoint, [EOutput])
unrouted now path bs e
  | esPortRule (eSettings e) (addrPort (pathRemote path)) == PortThrottle
  = case takeToken (esThrottled (eSettings e)) now (eThrottled e) of
      Nothing -> (e, [EDropped ThrottledPort])
      Just b -> answer now path bs e { eThrottled = b }
  | otherwise = answer now path bs e

answer :: Time -> PathInfo -> ByteString -> Endpoint -> (Endpoint, [EOutput])
answer now path bs e
  | B.null bs = dropped NotQuic
  | not (isLong bs) = short
  | otherwise = case parsePacket ourIdLength bs 0 of
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-6.1
      -- # An endpoint MUST NOT send a Version Negotiation packet
      -- # in response to receiving a Version Negotiation packet.
      VersionNegotiationReceived -> dropped StrayVersionNegotiation
      OtherVersion version dcid scid
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.2
        -- # Servers MUST drop smaller packets that specify unsupported versions.
        | size < smallestInitial -> dropped ShortUnknownVersion
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.2
        -- # If a server receives a packet that indicates an unsupported version
        -- # and if the packet is large enough to initiate a new connection for
        -- # any supported version, the server SHOULD send a Version Negotiation
        -- # packet as described in Section 6.1.
        | otherwise -> negotiate now path (ReplyVersions version dcid scid) e
      Discarded _ -> dropped NotQuic
      Parsed p
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.2
        -- # Clients are not able to send Handshake packets prior to
        -- # receiving a server response, so servers SHOULD ignore any such
        -- # packets.
        --
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.2
        -- # Servers MUST drop incoming packets under all other circumstances.
        | packetType p /= Initial -> dropped NoConnection
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
        -- # A server MUST discard an Initial packet that is carried in a UDP
        -- # datagram with a payload that is smaller than the smallest allowed
        -- # maximum datagram size of 1200 bytes.
        | size < smallestInitial -> dropped ShortInitial
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-7.2
        -- # This Destination Connection ID MUST be at least 8 bytes in
        -- # length.
        --
        -- After a Retry too: the ID is then ours, of 8.
        | B.length (packetDcid p) < 8 -> dropped ShortConnectionId
        | otherwise -> newcomer now Incoming
            { inPath = path
            , inDcid = ConnectionId (packetDcid p)
            , inScid = ConnectionId (packetScid p)
            , inToken = packetToken p
            , inDatagram = bs } e
  where
    size = B.length bs
    dropped cause = (e, [EDropped cause])
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.3
    -- # An endpoint MUST ensure that every Stateless Reset that it sends is
    -- # smaller than the packet that triggered it, unless it maintains state
    -- # sufficient to prevent looping.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3
    -- # An
    -- # endpoint that sends a Stateless Reset in response to a packet that is
    -- # 43 bytes or shorter SHOULD send a Stateless Reset that is one byte
    -- # shorter than the packet it responds to.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3
    -- # An endpoint MUST NOT send a Stateless Reset that is three times or
    -- # more larger than the packet it receives to avoid being used for
    -- # amplification.
    short
      | not (testBit (BU.unsafeIndex bs 0) 6) = dropped NotQuic
      | size <= smallestReset = dropped NoConnection
      | otherwise = reset now path (ReplyReset (ConnectionId (shortDcid bs)) (min 42 (size - 1))) e

-- | The least a stateless reset has: 5 octets that pass for a short
-- header and its packet, then the token.
smallestReset :: Int
smallestReset = 21

-- | The least datagram a client's Initial comes in.
smallestInitial :: Int
smallestInitial = 1200

------------------------------------------------------------------------
-- A new connection

-- | Only a datagram's first packet comes here, so it draws one Retry at
-- most.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.1
-- # A server MUST NOT send more than one Retry
-- # packet in response to a single UDP datagram.
newcomer :: Time -> Incoming -> Endpoint -> (Endpoint, [EOutput])
newcomer now inc e = case admitUnread (esAdmission (eSettings e)) (admissionState inc e) of
  Just verdict -> verdictOn now inc Nothing verdict e
  Nothing
    | B.null (inToken inc) -> decide now inc NoToken e
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.3
    -- # When a server receives an Initial packet with an address validation
    -- # token, it MUST attempt to validate the token, unless it has already
    -- # completed address validation.
    | otherwise -> (e, [EOpenToken inc])

decide :: Time -> Incoming -> TokenCheck -> Endpoint -> (Endpoint, [EOutput])
decide now inc check e = verdictOn now inc original (admit (esAdmission (eSettings e)) (admissionState inc e) check) e
  where
    original = case check of
      RetryTokenValid odcid -> Just odcid
      _ -> Nothing

verdictOn :: Time -> Incoming -> Maybe ConnectionId -> Admission -> Endpoint -> (Endpoint, [EOutput])
verdictOn now inc original verdict e = case verdict of
  Accept -> (e, [EPrepare (Admitted inc original)])
  SendRetry -> retry now (inPath inc) (ReplyRetry (inDcid inc) (inScid inc)) e
  Reject -> refuse now (inPath inc) (ReplyRefuse (inDatagram inc) connectionRefused) e
  CloseInvalidToken -> refuse now (inPath inc) (ReplyRefuse (inDatagram inc) invalidToken) e
  Drop -> (e, [EDropped HandshakesFull])

admissionState :: Incoming -> Endpoint -> AdmissionState
admissionState inc e = AdmissionState
  { liveConnections = max (eLive e) (eOwners e)
  , handshakesInProgress = eHandshakes e
  , handshakesForPrefix = without
  , validatedForPrefix = with
  , shuttingDown = eShutdown e }
  where InProgress without with = M.findWithDefault (InProgress 0 0) (prefixOf (pathRemote (inPath inc))) (ePrefixes e)

-- | Route and count the connection, then start it. What is kept of the
-- datagram is copied, or its buffer would live as long as the
-- connection.
accept :: Admitted -> Fresh -> Endpoint -> (Endpoint, [EOutput])
accept admitted@(Admitted inc original) fresh e = case freshNumber (fst (freshId fresh)) e of
  Nothing -> (e, [EPrepare admitted])
  Just k ->
    ( e { eNext = c + 1
        , eLive = eLive e + 1
        , eConns = IM.insert c Entry
            { enIds = [k], enFirst = key, enHandshake = Just validated, enTokens = S.empty } (eConns e)
        , eOurIds = IM.insert k c (eOurIds e)
        , eFirst = M.insert key c (eFirst e)
        , eHandshakes = eHandshakes e + 1
        , ePrefixes = M.insertWith plus (prefixOf remote) (one validated) (ePrefixes e) }
    , [ EAccepted (ConnHandle c) NewConn
          { ncPath = inPath inc
          , ncOurId = freshId fresh
          , ncOriginalDcid = maybe (ConnectionId dcid) id original
          , ncRetryScid = ConnectionId dcid <$ original
          , ncClientScid = ConnectionId (B.copy scid)
          , ncValidated = validated
          , ncSpin = freshSpin fresh
          , ncEntropy = freshEntropy fresh } (inDatagram inc) ] )
  where
    c = eNext e
    remote = pathRemote (inPath inc)
    !validated = original /= Nothing
    ConnectionId scid = inScid inc
    ConnectionId dcidSlice = inDcid inc
    !dcid = B.copy dcidSlice    -- now, or the key holds the datagram until it is compared
    key = (remote, dcid)
    plus (InProgress a b) (InProgress a' b') = InProgress (a + a') (b + b')

one :: Bool -> InProgress
one validated = if validated then InProgress 0 1 else InProgress 1 0

------------------------------------------------------------------------
-- Replies

-- | Version Negotiation, within its bucket.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-6.1
-- # A server MAY limit the number of Version Negotiation packets it
-- # sends.
negotiate :: Time -> PathInfo -> StatelessReply -> Endpoint -> (Endpoint, [EOutput])
negotiate now path r e = case takeToken (esVersions (eSettings e)) now (eVersions e) of
  Nothing -> (e, [EDropped BucketEmpty])
  Just b -> (e { eVersions = b }, [ESend path r])

-- | Retry, within its own.
retry :: Time -> PathInfo -> StatelessReply -> Endpoint -> (Endpoint, [EOutput])
retry now path r e = case takeToken (esRetries (eSettings e)) now (eRetries e) of
  Nothing -> (e, [EDropped BucketEmpty])
  Just b -> (e { eRetries = b }, [ESend path r])

-- | Stateless resets, within theirs.
reset :: Time -> PathInfo -> StatelessReply -> Endpoint -> (Endpoint, [EOutput])
reset now path r e = case takeToken (esResets (eSettings e)) now (eResets e) of
  Nothing -> (e, [EDropped BucketEmpty])
  Just b -> (e { eResets = b }, [ESend path r])

-- | Refusals, within theirs.
refuse :: Time -> PathInfo -> StatelessReply -> Endpoint -> (Endpoint, [EOutput])
refuse now path r e = case takeToken (esRefusals (eSettings e)) now (eRefusals e) of
  Nothing -> (e, [EDropped BucketEmpty])
  Just b -> (e { eRefusals = b }, [ESend path r])

------------------------------------------------------------------------
-- The stand-ins

-- | A datagram for a connection that has closed. The close goes after
-- the 1st, the 2nd, the 4th, the 8th ... from its address, and one that
-- could not go then with the first after it that lets it.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # An endpoint in the closing
-- # state sends a packet containing a CONNECTION_CLOSE frame in response
-- # to any incoming packet that it attributes to the connection.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # An endpoint SHOULD limit the rate at which it generates packets in
-- # the closing state.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # To avoid being used for an amplification attack,
-- # such endpoints MUST limit the cumulative size of packets it sends to
-- # three times the cumulative size of the packets that are received and
-- # attributed to the connection.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # An endpoint in the closing state MUST either discard
-- # packets received from an unvalidated address or limit the cumulative
-- # size of packets it sends to an unvalidated address to three times the
-- # size of packets it receives from that address.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.2
-- # While otherwise identical to the closing state, an
-- # endpoint in the draining state MUST NOT send any packets.
standsIn :: Time -> PathInfo -> Int -> Int -> StandIn -> Endpoint -> (Endpoint, [EOutput])
standsIn now path size c s e = case siClose s of
  Just cl
    | siUntil s <= now -> (e, [EDropped ClosedQuiet])   -- past, and not yet swept
    | pathRemote path /= pathRemote (coPath cl) -> (e, [EDropped ClosedElsewhere])
    | not owed -> (keeping heard, [EDropped ClosedQuiet])
    | octets > coLeft heard -> (keeping heard, [EDropped ClosedLimit])
    | otherwise -> ( keeping heard { coLeft = coLeft heard - octets, coOwed = False, coGiven = True }
                   , [EAnswerClose (ConnHandle c) (coPath cl) (coOctets cl)] )
    where
      octets = B.length (coOctets cl)
      n = coHeard cl + 1
      owed = coOwed cl || n .&. (n - 1) == 0
      heard = cl { coLeft = coLeft cl + 3 * size, coHeard = n, coOwed = owed }
  Nothing -> (e, [EDropped ClosedQuiet])
  where keeping cl = e { eStandIns = IM.insert c s { siClose = Just $! cl } (eStandIns e) }

-- | A stand-in's start. The connection's keys go with it, and its close
-- is what is sent each time. On a validated address the limit is counted from
-- here, with nothing to begin with: that is stricter than over the
-- connection's life, and needs nothing kept. Without a close's octets
-- there is nothing to answer with, and it is silent.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # An endpoint MAY drop packet protection keys when entering the closing
-- # state and send a packet containing a CONNECTION_CLOSE frame in
-- # response to any UDP datagram that is received.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # To minimize the state that an endpoint
-- # maintains for a closing connection, endpoints MAY send the exact same
-- # packet in response to any received packet.
closeOf :: HandOver -> Maybe Close
closeOf ho
  | B.null (hoOctets ho) = Nothing
  | otherwise = Just $! Close
      { coPath = hoPath ho
      , coOctets = hoOctets ho
      , coLeft = if hoLeft ho == maxBound then 0 else hoLeft ho
      , coHeard = 0
      , coOwed = False     -- the first datagram draws one, whether or not the connection's own went
      , coGiven = True }   -- the connection's own

-- | The socket would not take the last close given to send, an answer or
-- the connection's own: it is owed again, and was not sent. Said a second
-- time of the same one it changes nothing, as its octets would then be
-- allowed twice.
unsent :: StandIn -> StandIn
unsent s = s { siClose = again <$!> siClose s }
  where
    again cl
      | coGiven cl = cl { coLeft = coLeft cl + B.length (coOctets cl), coOwed = True, coGiven = False }
      | otherwise = cl

-- | A stand-in in a connection's place. The routes and the peer's reset
-- tokens stay; its place among the live and the handshakes goes at once.
-- What comes from the connection after this finds none, and changes
-- nothing.
replaced :: Time -> Maybe Close -> Int -> Entry -> Endpoint -> Endpoint
replaced until' close c en e0 = pushed e
  { eStandIns = IM.insert c (StandIn en until' close) (eStandIns e)
  , eConns = IM.delete c (eConns e), eLive = eLive e - 1
  , eEnds = S.insert (End until' c) (eEnds e)
  , eTotals = (eTotals e) { standInsMade = standInsMade (eTotals e) + 1 } }
  where
    !e = handshakeOver c en e0
    pushed e1 = case S.lookupMin (eEnds e1) of
      Just soonest | S.size (eEnds e1) > esStandIns (eSettings e1) ->
        let e2 = dismissed soonest e1
        in e2 { eTotals = (eTotals e2) { standInsPushedOut = standInsPushedOut (eTotals e2) + 1 } }
      _ -> e1

-- | Without the stand-ins whose time is past, at most 64 at a time: no
-- entry pays for 10,000 after a quiet spell. There is no timer for them.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2
-- # Once its closing or draining state ends, an endpoint SHOULD discard
-- # all connection state.
swept :: Time -> Endpoint -> Endpoint
swept now = go (64 :: Int)
  where
    go n e = case S.lookupMin (eEnds e) of
      Just end@(End t _) | n > 0, t <= now ->
        let e1 = dismissed end e
        in go (n - 1) e1 { eTotals = (eTotals e1) { standInsEnded = standInsEnded (eTotals e1) + 1 } }
      _ -> e

dismissed :: End -> Endpoint -> Endpoint
dismissed end@(End _ c) e = case IM.lookup c (eStandIns e) of
  Nothing -> e { eEnds = S.delete end (eEnds e) }
  Just s -> (forgotten c (siEntry s) e) { eStandIns = IM.delete c (eStandIns e), eEnds = S.delete end (eEnds e) }

------------------------------------------------------------------------
-- From the connections

-- | Nothing for a connection already closed.
onEntry :: ConnHandle -> (Int -> Entry -> Endpoint -> Endpoint) -> Endpoint -> Endpoint
onEntry (ConnHandle c) f e = maybe e (\en -> f c en e) (IM.lookup c (eConns e))

handshakeOver :: Int -> Entry -> Endpoint -> Endpoint
handshakeOver c en e = case enHandshake en of
  Nothing -> e
  Just validated -> e
    { eConns = IM.insert c en { enHandshake = Nothing } (eConns e)
    , eHandshakes = eHandshakes e - 1
    , ePrefixes = M.update (less validated) (prefixOf (fst (enFirst en))) (ePrefixes e) }
  where
    less validated (InProgress a b) = case one validated of
      InProgress x y | a == x && b == y -> Nothing
                     | otherwise -> Just (InProgress (a - x) (b - y))

closed :: Int -> Entry -> Endpoint -> Endpoint
closed c en e0 = (forgotten c en e) { eConns = IM.delete c (eConns e), eLive = eLive e - 1 }
  where e = handshakeOver c en e0

-- | Without a connection's routes and its peer's reset tokens.
forgotten :: Int -> Entry -> Endpoint -> Endpoint
forgotten c en e = e
  { eOurIds = foldr IM.delete (eOurIds e) (enIds en)
  , eFirst = M.delete (enFirst en) (eFirst e)
  , eTokens = foldr (forget c) (eTokens e) (S.toList (enTokens en)) }

-- | Drop a token of a connection's, unless another from the same address
-- has given the same one since.
forget :: Int -> (Address, TokenHash) -> M.Map Address (M.Map TokenHash Int) -> M.Map Address (M.Map TokenHash Int)
forget c (addr, t) = M.update (\ts -> nonEmpty (M.update (\c' -> if c' == c then Nothing else Just c') t ts)) addr
  where nonEmpty ts = if M.null ts then Nothing else Just ts

retire :: ConnectionId -> Int -> Entry -> Endpoint -> Endpoint
retire (ConnectionId cid) c en e = case idNumber cid of
  Just k | k `elem` enIds en -> e
    { eConns = IM.insert c en { enIds = ids } (eConns e)
    , eOurIds = IM.delete k (eOurIds e) }
    where !ids = strictly (filter (/= k) (enIds en))
  _ -> e

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # An endpoint MUST NOT check for any stateless reset tokens associated
-- # with connection IDs it has not used or for connection IDs that have
-- # been retired.
peerToken :: Address -> TokenHash -> Bool -> Int -> Entry -> Endpoint -> Endpoint
peerToken addr t inUse c en e
  | inUse = e
      { eConns = IM.insert c en { enTokens = S.insert (addr, t) (enTokens en) } (eConns e)
      , eTokens = M.insertWith M.union addr (M.singleton t c) (eTokens e) }
  | otherwise = e
      { eConns = IM.insert c en { enTokens = S.delete (addr, t) (enTokens en) } (eConns e)
      , eTokens = forget c (addr, t) (eTokens e) }

-- | Route the IDs, then give them to their connection. One that routes
-- already is made again: it never happens with 56 random bits, but the
-- route would be another connection's.
idsArrived :: IdsWanted -> [(ConnectionId, ResetToken)] -> Endpoint -> (Endpoint, [EOutput])
idsArrived wanted made e0 = case IM.lookup c (eConns e0) of
  Nothing -> (e0, [])
  Just _
    | missing > 0 -> (e, [EMakeIds wanted { idsMissing = missing, idsMade = routed }])
    | otherwise -> (e, [EGiveIds (idsFor wanted) (reverse routed)])
  where
    ConnHandle c = idsFor wanted
    (e, missing, routed) = foldl route (e0, idsMissing wanted, idsMade wanted) made
    route acc@(ep, n, done) new
      | n > 0, Just k <- freshNumber (fst new) ep =
          ( ep { eOurIds = IM.insert k c (eOurIds ep)
               , eConns = IM.adjust (\en -> let !ids = enIds en in en { enIds = k : ids }) c (eConns ep) }
          , n - 1, new : done )
      | otherwise = acc

------------------------------------------------------------------------
-- Connection IDs

-- | Ours are 8 octets (Q5).
ourIdLength :: Int
ourIdLength = 8

-- | An ID of our length, as a number.
idNumber :: ByteString -> Maybe Int
idNumber cid
  | B.length cid == ourIdLength = Just (fromIntegral (B.foldl' (\n b -> n `shiftL` 8 .|. fromIntegral b) (0 :: Word64) cid))
  | otherwise = Nothing

-- | The number of a new ID, if it is of our length and routes nowhere.
freshNumber :: ConnectionId -> Endpoint -> Maybe Int
freshNumber (ConnectionId cid) e = case idNumber cid of
  Just k | IM.notMember k (eOurIds e) -> Just k
  _ -> Nothing

isLong :: ByteString -> Bool
isLong bs = testBit (BU.unsafeIndex bs 0) 7

-- | What would be our ID in a short header; less, if the datagram is
-- shorter than that.
shortDcid :: ByteString -> ByteString
shortDcid bs = B.take ourIdLength (B.drop 1 bs)

strictly :: [a] -> [a]
strictly xs = foldr seq xs xs
