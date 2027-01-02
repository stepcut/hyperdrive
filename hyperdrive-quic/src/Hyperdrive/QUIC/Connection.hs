{-# LANGUAGE MultiWayIf #-}
-- | The connection core: pure, a step from the time and an input to the
-- new state and outputs (docs/quic-design.md, Q2; step 2, part 3).
-- Receiving is part 3.1's, sending part 3.2's: every step but one that
-- asks TLS for something ends by sending what is owed (review E4).
--
-- The shell's glue for a received datagram, per packet: 'admitPacket'
-- (which key removes the header protection, or why the packet goes no
-- further), the mask, 'planOpen' (the full packet number and the key
-- to open with), the AEAD, then 'step' with 'PacketOpened'. A packet's
-- 'TlsProvide' is performed before the next packet is admitted, so a
-- Handshake packet coalesced after an Initial finds its keys (review
-- E1).
module Hyperdrive.QUIC.Connection
  ( Conn
  , newConn
  , newClient
  , ourTransportParameters
  , admitPacket
  , planOpen
  , step
    -- * What the shell and the tests read
  , connRole
  , connState
  , connOriginalDcid
  , connOurId
  , connPeerId
  , connOurIds
  , connPeerIds
  , connResetTokens
  , connPeerParameters
  , connSpace
  , connKeys
  , connReceived
  , connValidated
  , connDiscarded
  , connBuffered
  , connSent
  , connHeld
  , connCredit
  , connMentions
  , connRecovery
  , connSpaces
  , connProbesOwed
  , whileReceiving
  , connConfirmedAt
  , connSendStop
  , connPathMtu
  , PathView(..)
  , connPaths
  , connCrypto
  , connAllowance
  , connProbeSize
  , connIdleAt
  , entropyWanted
  , addEntropy
  , takeFitting
  ) where

import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, when, (<$!>))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Bits (shiftL, (.&.))
import Data.List (find, minimumBy, nub, sortOn)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Ord (comparing)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import Data.Word (Word64, Word8)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.ConnectionIds (Ours, Peers)
import qualified Hyperdrive.QUIC.ConnectionIds as I
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame (Frame, FrameError(..), decodeFrames, encodeAckLongDelay, encodeFrame, encodeStreamLast, encodeStreamPieces,
                               maxOffset, streamFrameOverhead, streamLastOverhead)
import qualified Hyperdrive.QUIC.Frame as F
import Hyperdrive.QUIC.Keys (KeyAction(..), KeyId, Keys, ReadChoice(..))
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..), decodePacketNumber, keyPhase, longHeader,
                               packetNumberLengthFor, reservedBitsClear, shortHeader)
import Hyperdrive.QUIC.Congestion (SendStop(..))
import Hyperdrive.QUIC.PathMtu (PathMtu(..), minDatagram)
import qualified Hyperdrive.QUIC.PathMtu as PM
import qualified Hyperdrive.QUIC.PathValidation as PV
import qualified Hyperdrive.QUIC.Congestion as CC
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (Received(..), Space, SpaceKind(..), Spaces)
import qualified Hyperdrive.QUIC.Space as S
import qualified Hyperdrive.QUIC.Stream as St
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Hyperdrive.Priority (Priority)
import Hyperdrive.Schedule (Schedule)
import qualified Hyperdrive.Schedule as Sch

-- | What belongs to one path (docs/quic-design.md, "Step 5: the
-- endpoint", "Paths in the core"). Its recovery context is in
-- 'cRecovery', by 'pContext'.
data Path = Path
  { pInfo          :: !PathInfo
  , pPeerId        :: !ConnectionId          -- ^ the Destination Connection ID we send to: of 'cPeerIds', the one of 'pNumber'
  , pNumber        :: !(Maybe Word64)        -- ^ its sequence number; without one nothing is sent here (part 5d-iii)
  , pTaken         :: !Bool                  -- ^ whether that was a failed path's before ('pathFailed')
  , pContext       :: !S.ContextId           -- ^ the recovery context; none until the path is first in use
  , pOurSeq        :: !Word64                -- ^ the ID of ours that the last packet from here came to
  , pUsedAt        :: !Time                  -- ^ when that was
  , pReceived      :: !Int                   -- ^ octets received, for the amplification limit
  , pSent          :: !Int                   -- ^ octets sent, likewise
  , pValidated     :: !Bool                  -- ^ the peer's address (RFC 9000 Section 8.1)
  , pSpin          :: !Bool                  -- ^ the spin bit we send, random for the connection ID
  , pMtu           :: !PathMtu               -- ^ the datagrams the path carries, and the search for larger (4e)
  , pValidation    :: !(Maybe PV.Validation) -- ^ the validation running
  , pOwes          :: !(Maybe ByteString)    -- ^ the last PATH_CHALLENGE's data, its response owed
  , pActiveFrom    :: !Word64                -- ^ the 1-RTT packets that say something of 'pMtu': from this number on
  , pHome          :: !Bool                  -- ^ of the paths fully validated, the last in use, which a failed move goes back to
  }

data Conn = Conn
  { cRole          :: !Role
  , cSettings      :: !ConnSettings
  , cState         :: !State
  , cPath          :: !Path                  -- ^ the path in use (step 5, part 5d-ii)
  , cOthers        :: ![Path]                -- ^ a server's others, at most 'maxPaths' less one, the last left before those left earlier (part 5d-iii); a new one goes first, but was never in use nor validated
  , cAside         :: !(Maybe (PathInfo, Int)) -- ^ the last datagram from an address that is no path yet: its octets
  , cMoving        :: !(Maybe PathInfo)      -- ^ the peer moved there, and we have no ID of its to follow with
  , cNonProbing    :: !(Maybe Word64)        -- ^ the largest number of a 1-RTT packet that was not probing
  , cSpaces        :: !Spaces
  , cRecovery      :: !R.Recovery            -- ^ the RTT, loss detection and the PTO (step 4, part 4a)
  , cHandshakeAcked :: !Bool                 -- ^ a Handshake ACK received: at a client, the server has validated us
  , cProbes        :: !Int                   -- ^ probe datagrams owed after a PTO
  , cProbeSpaces   :: ![Level]               -- ^ the levels each carries a probe at
  , cEntropy       :: !ByteString            -- ^ random octets from the shell, not yet used (4a-ii)
  , cAckOnlyRun    :: !Int                   -- ^ 1-RTT packets of ACKs without anything ack-eliciting, in a row
  , cKeys          :: !Keys
  , cDiscarded     :: ![Level]               -- ^ levels whose keys are gone (RFC 9001 Section 4.9)
  , cOurId         :: !ConnectionId          -- ^ our Source Connection ID in the handshake
  , cOurIds        :: !Ours                  -- ^ our IDs, 'cOurId' the first (step 5, part 5a)
  , cPeerIds       :: !Peers                 -- ^ the peer's, from the handshake's completion (part 5a)
  , cOriginalDcid  :: !ConnectionId          -- ^ the client's first Destination Connection ID
  , cRetryScid     :: !(Maybe ConnectionId)
  , cResetToken    :: !(Maybe ResetToken)    -- ^ a server's, for its parameters
  , cPeerKnown     :: !Bool                  -- ^ the peer's Source Connection ID is fixed (RFC 9000 Section 7.2)
  , cRetrySeen     :: !Bool                  -- ^ a client acted on a Retry
  , cToken         :: !ByteString            -- ^ a client's Initial token, from a Retry
  , cCrypto        :: !(M.Map Level St.Send)  -- ^ each level's CRYPTO from TLS, kept until acknowledged (step 4,
                                             --   part 4b, F29; a client's Initial is sent again after a Retry, review E5)
  , cBuffered      :: ![(PathInfo, Time, ByteString)]   -- ^ early 1-RTT packets, newest first
  , cPeerParams    :: !(Maybe TransportParameters)
  , cTlsDone       :: !Bool
  , cTlsFreed      :: !Bool                  -- ^ a server freed TLS at confirmation
  , cSendDone      :: !Bool                  -- ^ a server's HANDSHAKE_DONE still to send
  , cDoneAcked     :: !Bool                  -- ^ a server's HANDSHAKE_DONE acknowledged: not sent again (4b)
  , cGotDone       :: !Bool                  -- ^ a client received HANDSHAKE_DONE
  , cPing          :: ![Word64]              -- ^ the numbers of 'Probe's whose PING is owed (again, if lost)
  , cPingsOut      :: !(Set.Set Word64)      -- ^ the numbers of 'Probe's not yet acknowledged (4b-ii)
  , cEarlyResent   :: !Bool                  -- ^ a server's early resend on a duplicate Initial was made (4b-ii)
  , cConfirmedAt   :: !(Maybe Time)          -- ^ when the handshake was confirmed (4c: persistent congestion's gate)
  , cSendStop      :: !SendStop              -- ^ why the last send stopped (4c: the application-limited verdict)
  , cBurstSent     :: !Int                   -- ^ ack-eliciting octets sent in this send, for the burst limit (4c-ii)
  , cPaceAt        :: !(Maybe Time)          -- ^ when the pacer or the burst limit lets the next datagram go (4c-ii)
  , cNow           :: !Time                  -- ^ the step's time
  , cIdleFrom      :: !Time                  -- ^ when the idle timer last restarted (RFC 9000 Section 10.1)
  , cStarted       :: !Time                  -- ^ the connection's creation: the handshake's deadline counts from it (part 5)
  , cElicitingSent :: !Bool                  -- ^ an ack-eliciting packet sent since the last packet processed
  , cEnd           :: !(Maybe Time)          -- ^ when closing or draining ends
  , cEndReason     :: !(Maybe CloseReason)   -- ^ what 'Closed' will say
  , cCloseSize     :: !Int                   -- ^ the sealed close's size; 0 if none
  , cCloseSent     :: !Bool                  -- ^ it has gone at least once
  , cEntryDatagram :: !Bool                  -- ^ still in the datagram that closing was entered in
  , cAnswerCount   :: !Int                   -- ^ packets counted toward the closing state's answers
  , cPreviousUntil :: !(Maybe Time)          -- ^ when the previous 1-RTT read keys go (part 6)
  , cPhaseAcked    :: !(Maybe Time)          -- ^ when a packet of the current write generation was first acknowledged
  , cStreams       :: !(M.Map Word64 St.Recv) -- ^ the peer's streams' receiving parts (step 3, part 3a)
  , cPeerNext      :: !(Word64, Word64)      -- ^ the index of the peer's next bidirectional and unidirectional stream
  , cFlowReceived  :: !Word64                -- ^ the sum of the streams' largest received offsets (Section 4.1)
  , cFlowLimit     :: !Word64                -- ^ our MAX_DATA, raised as credit comes back: the initial one first
  , cFlowAdvertised :: !Word64               -- ^ the MAX_DATA we have sent, which the peer's data is judged
                                             --   against (R20): raised as the frame goes into a packet
  , cFlowCredited  :: !Word64                -- ^ connection credit given back
  , cMaxDataDue    :: !Bool                  -- ^ a raised MAX_DATA to send
  , cStreamDataDue :: !(Set.Set Word64)      -- ^ streams with a raised MAX_STREAM_DATA to send
  , cStreamPieces  :: !Int                   -- ^ out-of-order pieces held across the streams (Q9, R17)
  , cSends         :: !(M.Map Word64 St.Send) -- ^ the streams' sending parts (part 3b-i)
  , cSchedule      :: !(Schedule Word64)      -- ^ the streams with something their own limits let them send
  , cWaiting       :: !(Set.Set Word64)       -- ^ streams whose last 'StreamSend' is not yet answered (R12)
  , cHeld          :: !Int                    -- ^ octets held across the sending parts (Q9)
  , cSentData      :: !Word64                 -- ^ new octets sent on all streams: the sum of their offsets
  , cSendLimit     :: !Word64                 -- ^ the peer's limit on that sum: its initial_max_data, raised by MAX_DATA
  , cOurNext       :: !(Word64, Word64)       -- ^ the index of our next bidirectional and unidirectional stream (3b-ii)
  , cOurLimit      :: !(Word64, Word64)       -- ^ the peer's limits on them: its initial_max_streams, raised by MAX_STREAMS
  , cResetDue      :: !(Set.Set Word64)       -- ^ streams whose RESET_STREAM is owed
  , cStopDue       :: !(M.Map Word64 Word64)  -- ^ streams whose STOP_SENDING is owed, with its code
  , cStreamBlockedDue :: !(Set.Set Word64)    -- ^ streams whose STREAM_DATA_BLOCKED is owed
  , cDataBlockedAt :: !(Maybe Word64)         -- ^ the connection's limit a DATA_BLOCKED was last sent at
  , cStreamsBlockedAt :: !(Maybe Word64, Maybe Word64)   -- ^ the limits a STREAMS_BLOCKED was last sent at, by kind
  , cPeerLimit     :: !(Word64, Word64)       -- ^ the MAX_STREAMS we have sent, by kind: our initial_max_streams first (3c)
  , cStreamsAgain  :: !(Bool, Bool)           -- ^ the newest MAX_STREAMS of a kind went in a packet declared lost (4b)
  , cPeerFreed     :: !(Word64, Word64)       -- ^ the peer's streams freed, by kind
  , cLimitClose    :: !Bool                  -- ^ the confidentiality limit refused a packet: close after sending;
                                             --   set and acted on in one step, never read once closing
  }

------------------------------------------------------------------------
-- The step's bookkeeping: the connection, and the outputs so far

newtype S a = S (Conn -> (a, Conn, [Output] -> [Output]))

instance Functor S where
  fmap f (S g) = S $ \c -> let (a, c', o) = g c in (f a, c', o)

instance Applicative S where
  pure a = S $ \c -> (a, c, id)
  S f <*> S g = S $ \c -> let (h, c1, o1) = f c; (a, c2, o2) = g c1 in (h a, c2, o1 . o2)

instance Monad S where
  S g >>= k = S $ \c -> let (a, c1, o1) = g c; S h = k a; (b, c2, o2) = h c1 in (b, c2, o1 . o2)

run :: S () -> Conn -> (Conn, [Output])
run (S g) c = let ((), c', o) = g c in (c', o [])

get :: S Conn
get = S $ \c -> (c, c, id)

modify :: (Conn -> Conn) -> S ()
modify f = S $ \c -> ((), f c, id)

emit :: Output -> S ()
emit o = S $ \c -> ((), c, (o :))

-- | What an action emits, held back for the caller to emit.
held :: S a -> S (a, [Output])
held (S g) = S $ \c -> let (a, c', o) = g c in ((a, o []), c', id)

------------------------------------------------------------------------
-- Starting

blank :: Role -> ConnSettings -> Time -> PathInfo -> ConnectionId -> ConnectionId -> ConnectionId -> Bool -> ByteString -> Conn
blank role settings now path ours peer original spin entropy = drawSkip $ Conn
  { cRole = role, cSettings = settings, cState = Handshaking
  , cPath = (newPath path peer 0 now) { pNumber = Just 0, pContext = S.firstContext, pSpin = spin, pHome = True }
  , cOthers = [], cAside = Nothing, cMoving = Nothing, cNonProbing = Nothing
  , cSpaces = S.newSpaces, cRecovery = R.newRecovery (csInitialRtt settings) (congestionFor settings), cHandshakeAcked = False
  , cProbes = 0, cProbeSpaces = [], cEntropy = B.copy entropy, cAckOnlyRun = 0, cKeys = K.noKeys, cDiscarded = []
  , cOurId = ours, cOurIds = I.newOurs ours, cPeerIds = I.noPeers, cOriginalDcid = original, cRetryScid = Nothing
  , cResetToken = Nothing, cPeerKnown = False, cRetrySeen = False, cToken = B.empty
  , cCrypto = M.fromList [ (l, St.newSend cryptoLimit) | l <- [InitialSpace, HandshakeSpace, ApplicationSpace] ]
  , cBuffered = []
  , cPeerParams = Nothing, cTlsDone = False, cTlsFreed = False, cSendDone = False, cDoneAcked = False, cGotDone = False, cPing = []
  , cPingsOut = Set.empty, cEarlyResent = False, cConfirmedAt = Nothing, cSendStop = Drained
  , cBurstSent = 0, cPaceAt = Nothing
  , cNow = now, cIdleFrom = now, cStarted = now, cElicitingSent = False, cEnd = Nothing, cEndReason = Nothing
  , cCloseSize = 0, cCloseSent = False, cEntryDatagram = False, cAnswerCount = 0
  , cPreviousUntil = Nothing, cPhaseAcked = Nothing, cLimitClose = False
  , cStreams = M.empty, cPeerNext = (0, 0), cFlowReceived = 0
  , cFlowLimit = tpInitialMaxData (csParameters settings), cFlowAdvertised = tpInitialMaxData (csParameters settings)
  , cFlowCredited = 0
  , cMaxDataDue = False, cStreamDataDue = Set.empty, cStreamPieces = 0
  , cSends = M.empty, cSchedule = Sch.empty, cWaiting = Set.empty, cHeld = 0, cSentData = 0, cSendLimit = 0
  , cOurNext = (0, 0), cOurLimit = (0, 0), cResetDue = Set.empty, cStopDue = M.empty, cStreamBlockedDue = Set.empty
  , cDataBlockedAt = Nothing, cStreamsBlockedAt = (Nothing, Nothing)
  , cPeerLimit = (tpInitialMaxStreamsBidi (csParameters settings), tpInitialMaxStreamsUni (csParameters settings))
  , cPeerFreed = (0, 0), cStreamsAgain = (False, False) }

-- | An address heard from: the peer's ID we send to for now, the ID of
-- ours it sent to, and when.
newPath :: PathInfo -> ConnectionId -> Word64 -> Time -> Path
newPath info peer cameTo now = Path
  { pInfo = info, pPeerId = peer, pNumber = Nothing, pTaken = False, pContext = S.noContext, pOurSeq = cameTo, pUsedAt = now
  , pReceived = 0, pSent = 0, pValidated = False, pSpin = False, pMtu = PM.newPathMtu
  , pValidation = Nothing, pOwes = Nothing, pActiveFrom = 0, pHome = False }

-- | The path in use changed.
onPath :: (Path -> Path) -> Conn -> Conn
onPath f c = c { cPath = f (cPath c) }

-- | A server connection. Its Initial keys come from the client's
-- original Destination Connection ID, or after a Retry from the Retry's
-- Source Connection ID (RFC 9001 Section 5.2).
newConn :: ConnSettings -> Time -> NewConn -> (Conn, [Output])
newConn settings now nc =
  let (ours, !token) = ncOurId nc
      c = (onPath (\p -> p { pValidated = ncValidated nc })
            (blank Server settings now (ncPath nc) ours (ncClientScid nc) (ncOriginalDcid nc) (ncSpin nc) (ncEntropy nc)))
            { cRetryScid = ncRetryScid nc, cResetToken = Just token
            , cPeerKnown = True }
  in (c, [InitialKeys (maybe (ncOriginalDcid nc) id (ncRetryScid nc))])

-- | A client connection, for tests. TLS starts with an empty provide,
-- which makes AWS-LC write the ClientHello (review G2).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.2
-- # This Destination Connection ID MUST be at least 8 bytes in length.
newClient :: ConnSettings -> Time -> ClientStart -> Either String (Conn, [Output])
newClient settings now cs
  | let ConnectionId d = clDcid cs, B.length d < 8 = Left "a Destination Connection ID under 8 octets"
  | otherwise = Right
      ( blank Client settings now (clPath cs) (clScid cs) (clDcid cs) (clDcid cs) (clSpin cs) (clEntropy cs)
      , [InitialKeys (clDcid cs), TlsProvide InitialSpace B.empty] )

-- | Our transport parameters, for the shell to give TLS before the
-- handshake starts.
ourTransportParameters :: Conn -> ByteString
ourTransportParameters c = encodeTransportParameters tp []
  where
    ConnectionId ours = cOurId c
    ConnectionId original = cOriginalDcid c
    base = csParameters (cSettings c)
    tp = case cRole c of
      Server -> base
        { tpOriginalDestinationConnectionId = Just original
        , tpInitialSourceConnectionId = Just ours
        , tpStatelessResetToken = fmap (\(ResetToken t) -> t) (cResetToken c)
        , tpRetrySourceConnectionId = fmap (\(ConnectionId r) -> r) (cRetryScid c) }
      Client -> base
        { tpOriginalDestinationConnectionId = Nothing, tpStatelessResetToken = Nothing
        , tpRetrySourceConnectionId = Nothing, tpPreferredAddress = Nothing
        , tpInitialSourceConnectionId = Just ours }

------------------------------------------------------------------------
-- Receiving: before and after header protection

levelOf :: PacketType -> Maybe Level
levelOf t = case t of
  Initial -> Just InitialSpace
  Handshake -> Just HandshakeSpace
  OneRtt -> Just ApplicationSpace
  _ -> Nothing

packetTypeOf :: Level -> PacketType
packetTypeOf l = case l of
  InitialSpace -> Initial
  HandshakeSpace -> Handshake
  ApplicationSpace -> OneRtt

-- | Whether a packet goes on to have its header protection removed, and
-- with which key. The addresses its datagram came by and its size, the
-- Destination Connection ID of its first packet, and the packet as parsed
-- (review G5, S3).
admitPacket :: Conn -> PathInfo -> Int -> ByteString -> Packet -> Admit
admitPacket c info size firstDcid p
  | cState c >= Draining = Refuse AfterClose
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
  -- # An endpoint in the closing state MUST either
  -- # discard packets received from an unvalidated address or limit the
  -- # cumulative size of packets it sends to an unvalidated address to
  -- # three times the size of packets it receives from that address.
  | elsewhere, cState c == Closing = Refuse AfterClose
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-9
  -- # If a client receives packets from an unknown server address, the
  -- # client MUST discard these packets.
  | elsewhere, cRole c == Client = Refuse UnknownServer
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-9
  -- # An endpoint MUST
  -- # NOT initiate connection migration before the handshake is confirmed,
  -- # as defined in Section 4.1.2 of [QUIC-TLS].
  | elsewhere, cState c /= Confirmed = Refuse EarlyMove
  | isNothing (pathAt info c), not (allowed (pathRemote (pInfo (cPath c))) (pathRemote info)) = Refuse RefusedAddress
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-12.2
  -- # Receivers
  -- # SHOULD ignore any subsequent packets with a different Destination
  -- # Connection ID than the first packet in the datagram.
  | packetDcid p /= firstDcid = Refuse WrongConnectionId
  | not ours = Refuse WrongConnectionId
  | otherwise = case levelOf (packetType p) of
      Nothing -> Refuse NoKeysYet   -- 0-RTT: no keys (RFC 9001 Section 5.7); a Retry goes to 'RetryReceived'
      Just lvl
        | lvl `elem` cDiscarded c -> Refuse KeysDiscarded
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
        -- # A server MUST discard an Initial packet that is carried in a UDP
        -- # datagram with a payload that is smaller than the smallest allowed
        -- # maximum datagram size of 1200 bytes.
        | cRole c == Server, lvl == InitialSpace, size < 1200 -> Refuse ShortInitialDatagram
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.2
        -- # Initial packets sent by the server MUST set the Token Length field
        -- # to 0; clients that receive an Initial packet with a non-zero Token
        -- # Length field MUST either discard the packet or generate a
        -- # connection error of type PROTOCOL_VIOLATION.
        | cRole c == Client, lvl == InitialSpace, not (B.null (packetToken p)) -> Refuse TokenFromServer
        | wrongSource lvl -> Refuse WrongConnectionId
        | lvl == ApplicationSpace, cState c == Handshaking ->
            if length (cBuffered c) >= csBufferedMax (cSettings c) then Refuse BufferedKeysFull else Buffer
        | otherwise -> maybe (Refuse NoKeysYet) Unmask (K.maskKey lvl (cKeys c))
  where
    elsewhere = info /= pInfo (cPath c)
    PathRule allowed = csPathRule (cSettings c)
    ConnectionId our = cOurId c
    ConnectionId original = cOriginalDcid c
    dcid = packetDcid p
    -- a server takes Initials sent to the client's original ID, or to the
    -- Retry's, until it has answered
    -- a short header's may be any of our IDs, one retired within the PTO
    -- among them; a long header's is the handshake's
    ours = (if packetType p == OneRtt then isJust (I.sequenceOf dcid (cOurIds c)) else dcid == our)
      || (cRole c == Server && packetType p == Initial
          && (dcid == original || Just (ConnectionId dcid) == cRetryScid c))
    -- the handshake's, whichever of the peer's is in use now
    ConnectionId peer = fromMaybe (pPeerId (cPath c)) (I.handshakeId (cPeerIds c))
    wrongSource lvl = lvl /= ApplicationSpace && cPeerKnown c && packetScid p /= peer
      && (cRole c == Client || lvl == InitialSpace)
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-7.2
    -- # Once a
    -- # client has received a valid Initial packet from the server, it MUST
    -- # discard any subsequent packet it receives on that connection with a
    -- # different Source Connection ID.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-7.2
    -- # if
    -- # subsequent Initial packets include a different Source Connection ID,
    -- # they MUST be discarded.

-- | After header protection is removed: the first octet, and the
-- truncated packet number and its length. The full packet number
-- (RFC 9000 Appendix A.3) and the key, by key phase and packet number
-- for 1-RTT (RFC 9001 Section 6.5).
planOpen :: Conn -> Packet -> Word8 -> Word64 -> Int -> OpenPlan
planOpen c p first truncated pnLen = case levelOf (packetType p) of
  Nothing -> DropPacket NoKeysYet
  Just lvl ->
    let pn = decodePacketNumber (S.largestReceived (spaceOf lvl c)) truncated (8 * pnLen)
        phase = lvl == ApplicationSpace && keyPhase first
    in case K.chooseRead lvl phase pn (cKeys c) of
         ReadWith k gen -> OpenWith k (Opening lvl pn gen first (ConnectionId (packetScid p))
                                            (fromMaybe 0 (I.sequenceOf (packetDcid p) (cOurIds c))))
         NoReadKey -> DropPacket NoKeysYet

------------------------------------------------------------------------
-- The step

-- | The inputs of a datagram taken in, and the answers they ask for: no
-- PTO's probe is sent in such a step.
whileReceiving :: Input -> Bool
whileReceiving i = case i of
  DatagramArrived {} -> True
  PacketOpened {} -> True
  PacketOpenedAt {} -> True
  PacketUndecryptable {} -> True
  PacketDropped {} -> True
  PacketBuffered {} -> True
  RetryReceived {} -> True
  Tls {} -> True
  KeysDerived {} -> True
  _ -> False

step :: Time -> Input -> Conn -> (Conn, [Output])
step now input c
  | cState c == Ended = (c, droppedAtEnd)
  | otherwise = run steps c { cNow = now }
  where
    steps = do
      expire now
      ended <- (== Ended) . cState <$> get
      if ended then mapM_ emit droppedAtEnd else do
        ((), outs) <- held (input' now input)
        mapM_ emit (filter (not . asks) outs)
        c1 <- get
        -- closing sends only its close, from the packet path (part 4
        -- review E4); draining sends nothing
        -- a PTO's probes owed while a datagram is taken in wait for the
        -- Timeout that follows the shell's entry (the Deadline is then
        -- now, 'deadline'): after every packet of the datagram, its ACKs
        -- and any confirmation that discards a level's keys (found by the
        -- interop runs: a Handshake probe sealed after the client's
        -- Initial ACK, then the keys discarded by the Finished behind it
        -- in the same datagram). Everything waits with them, or what else
        -- is owed would take the room the probes need first. Other inputs
        -- send them at once.
        ((), sent) <- held $ do
          when (cState c1 < Closing && not (any asks outs || another c1) && not (unread c1) && (not (whileReceiving input) || cProbes c1 == 0)) (send now)
          -- after the Transmit, whose packets were sealed with the keys
          -- the close discards (part 6, review 5)
          c2 <- get
          when (cLimitClose c2 && cState c2 < Closing) (closeUs aeadLimitReached Nothing "confidentiality limit")
        mapM_ emit (filter (not . asks) sent)
        c3 <- get
        -- one that closes asks for nothing: the keys to derive from are
        -- gone, and TLS has no more to say
        let asked = if cState c3 < Closing then filter asks (outs ++ sent) else []
        unless (cState c3 == Ended || not (null asked) || another c3) (deadline now)
        mapM_ emit asked
    droppedAtEnd = case input of
      PacketOpened {} -> [Dropped AfterClose]
      PacketOpenedAt {} -> [Dropped AfterClose]
      PacketDropped r -> [Dropped r]
      _ -> []
    -- a datagram whose packets are yet to come, from an address being
    -- validated: a PATH_CHALLENGE in it is answered out of the octets it
    -- brought, so nothing else takes them first. The first packet is a
    -- step, dropped or not, so what is owed waits for no more than that
    unread c = case input of
      DatagramArrived path _ -> maybe False (\p -> not (pValidated p) && isJust (pValidation p)) (pathAt path c)
      _ -> False
    -- the step that takes the shell's answer sends instead: keys are
    -- installed and discarded there, so no packet is sealed with a key
    -- that goes (review E4). The shell answers every 'TlsProvide' with a
    -- 'Tls' step, events or none, and every 'DeriveNextKeys' with a
    -- 'KeysDerived' step, before it performs the rest of these outputs.
    -- So what asks comes last of all: a Transmit after it would leave
    -- after that step's, its packet numbers behind theirs, and a path
    -- moved to would be told of after that step's close. A Deadline
    -- here, older than that step's, would be the last of the entry and
    -- so the timer (all three found by the hostile client; the timer was
    -- 10 s, the handshake's, where loss detection's was 26 ms). Of two
    -- keys asked for, the first's answer sends nothing either
    -- ('another'): it might close, freeing the key the second is to be
    -- derived from.
    asks o = case o of
      TlsProvide {} -> True
      DeriveNextKeys {} -> True
      -- a client's, for a Retry's ID
      InitialKeys {} -> True
      _ -> False
    another c = case input of
      KeysDerived {} -> cState c < Closing && K.derivesDue (cKeys c)
      _ -> False

input' :: Time -> Input -> S ()
input' now input = case input of
  DatagramArrived path n -> do
    -- of an address that is no path, kept until a packet makes it one
    modify (\c -> (if isJust (pathAt path c) then overPath path (\p -> p { pReceived = pReceived p + n }) c
                                             else c { cAside = Just (path, n) }) { cEntryDatagram = False })
    -- a server the amplification limit held: its timer again, and fired
    -- now if it has passed (RFC 9002 A.6, step 4 F8b). One from another
    -- path leaves it held, as the path in use may send no more for it
    c0 <- get
    when (cState c0 < Closing) $ recover (\ctx sps r -> R.onDatagramReceived ctx now sps r)
  PacketOpened path op payload -> packetIn now path op payload
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-13.2.5
  -- # However, endpoints SHOULD include buffering
  -- # delays caused by unavailability of decryption keys, since these delays
  -- # can be large and are likely to be non-repeating.
  PacketOpenedAt arrival path op payload -> packetIn arrival path op payload
  PacketUndecryptable _ _ -> do
    modify (\c -> c { cKeys = K.failedDecryption (cKeys c) })
    emit (Dropped Undecryptable)
    c <- get
    -- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
    -- # In addition to counting packets sent, endpoints MUST count the number
    -- # of received packets that fail authentication during the lifetime of a
    -- # connection.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
    -- # If the total number of received packets that fail
    -- # authentication within the connection, across all keys, exceeds the
    -- # integrity limit for the selected AEAD, the endpoint MUST immediately
    -- # close the connection with a connection error of type
    -- # AEAD_LIMIT_REACHED and not process any more packets.
    --
    -- Read as decided in part 6 (2026-12-10): the close, then the
    -- closing state, which processes nothing and answers with the close
    -- as sealed, under the limit, so the key seals nothing more; not
    -- stateless resets, which are the endpoint's, carry no code, and
    -- none of eleven surveyed stacks sends here
    -- (~/src/quic-survey/notes/step2-part6-aead-limit-survey.md).
    --
    -- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
    -- # If a key update is not possible or
    -- # integrity limits are reached, the endpoint MUST stop using the
    -- # connection and only send stateless resets in response to receiving
    -- # packets.
    when (cState c < Closing && K.failedDecryptions (cKeys c) > csIntegrityLimit (cSettings c)) $
      closeUs aeadLimitReached Nothing "integrity limit"
  PacketDropped r -> emit (Dropped r)
  PacketBuffered path t bs -> do
    c <- get
    if cState c >= Closing then emit (Dropped AfterClose)
    else if length (cBuffered c) >= csBufferedMax (cSettings c)
      then emit (Dropped BufferedKeysFull)
      else modify (\c' -> c' { cBuffered = (path, t, bs) : cBuffered c' })
  RetryReceived scid token -> do
    st <- cState <$> get
    if st >= Closing then emit (Dropped RetryDiscarded) else retry scid token
  Tls events -> do
    mapM_ tlsEvent events
    replayIfReady
  KeysDerived old new -> do
    st <- cState <$> get
    -- the next generation is not wanted once closing has begun
    if st >= Closing then emit (KeysDiscard new)
    else modify (\c -> c { cKeys = K.keysDerived old new (cKeys c) })
  Timeout -> pure ()   -- the timers are 'expire''s
  -- a PING each time; a number outstanding is answered once, at the
  -- first acknowledgement of a PING carrying it (the number is echoed,
  -- not checked; R G7)
  Probe n -> modify (\c -> c { cPing = if n `elem` cPing c then cPing c else cPing c ++ [n], cPingsOut = Set.insert n (cPingsOut c) })
  SendFailed path pkts size -> unlessClosing (sendFailed now path pkts size)
  StreamConsumed (StreamId sid) n -> do
    c <- get
    case M.lookup sid (cStreams c) of
      -- a stream unknown, or no longer anyone's to consume, is ignored
      Nothing -> pure ()
      Just r -> do
        let (credit, raised, r') = St.recvConsumed (fromIntegral (max 0 n)) r
        modify (\c' -> freeIfEnded sid (creditBack credit c'
                         { cStreams = M.insert sid r' (cStreams c')
                         , cStreamDataDue = maybe id (const (Set.insert sid)) raised (cStreamDataDue c') }))
  StreamSend (StreamId sid) ds fin -> unlessClosing (streamSend sid ds fin)
  StreamReset (StreamId sid) code -> unlessClosing (withCode code (streamReset' sid code))
  StopSending (StreamId sid) code -> unlessClosing (withCode code (stopSending sid code))
  StreamPriority (StreamId sid) p -> unlessClosing (streamPriority sid p)
  StreamRelease (StreamId sid) -> unlessClosing (streamRelease sid)
  LocalIds ids -> unlessClosing (modify (\c -> c { cOurIds = I.issue ids (cOurIds c) }))
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
  -- # If the last 16 bytes of the datagram are identical in value to a
  -- # stateless reset token, the endpoint MUST enter the draining period
  -- # and not send any further packets on this connection.
  PeerReset -> enterDraining ResetByPeer
  Shutdown code phrase -> unlessClosing (withCode code (enterClosing (ApplicationCode code) phrase))
  -- after the handshake there is a connection, which HTTP/3 ends itself
  RefuseHandshake -> do
    c <- get
    when (cState c < Complete) $ closeUs connectionRefused Nothing "the server is shutting down"
  ServerFailed -> unlessClosing (closeUs internalError Nothing "the server failed")

-- | A packet opened, which arrived at the time given: the step's, or a
-- replayed one's own (step 4, part 4a-ii; decided 2026-12-17). The
-- arrival is when it was received for its acknowledgement's timing and
-- for its own ACK's RTT sample (F16); the rest is at the step's time.
packetIn :: Time -> PathInfo -> Opening -> ByteString -> S ()
packetIn arrival path op payload = do
  st <- cState <$> get
  case st of
    Closing -> closingPacket op payload
    Draining -> emit (Dropped AfterClose)
    _ -> opened arrival path op payload

-- | The application's inputs once closing are ignored before any misuse
-- is looked for: they can cross our close, and the connection is closed
-- once (F12).
unlessClosing :: S () -> S ()
unlessClosing act = do
  st <- cState <$> get
  when (st < Closing) act

-- | An error code a frame can carry: at most 2^62 - 1, else misuse
-- (F13): 'encodeVarint' would write another value.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-20
-- # QUIC transport error codes and application error codes are 62-bit
-- # unsigned integers.
withCode :: Word64 -> S () -> S ()
withCode code act
  | code > maxOffset = misuse (CodeTooLarge code)
  | otherwise = act

-- | Where an application's input for a stream lands, by the one rule
-- for every stream input (F6): the ID's index against the next of its
-- type, ours or the peer's. Below it, in the tables or not (freed in
-- 3c, so an input that crosses a stream's end is not misuse; only
-- 'StreamRelease' treats 'Gone' as misuse, a second release); our next
-- stream; or past what is open.
data Place = Here | Gone | Next | Beyond

place :: Conn -> Word64 -> Place
place c sid
  | idx < next = if M.member sid (cSends c) || M.member sid (cStreams c) then Here else Gone
  | ours && idx == next = Next
  | otherwise = Beyond
  where
    ours = ourStream c sid
    idx = St.streamIndex sid
    next = byKind (kindOf sid) (if ours then cOurNext c else cPeerNext c)

-- | A stream's kind, by its ID.
kindOf :: Word64 -> StreamKind
kindOf sid = if St.isUnidirectional sid then Unidirectional else Bidirectional

-- | A pair's bidirectional or unidirectional half.
byKind :: StreamKind -> (a, a) -> a
byKind k (b, u) = if k == Bidirectional then b else u

-- | The new half forced: a counter raised one at a time ('cPeerFreed')
-- is not left a chain of additions (the 3c audit, finding 2).
setKind :: StreamKind -> a -> (a, a) -> (a, a)
setKind k x (b, u) = x `seq` if k == Bidirectional then (x, u) else (b, x)

-- | Our stream of a kind with this index.
ourId :: Conn -> StreamKind -> Word64 -> Word64
ourId c k idx = (idx `shiftL` 2) + (if cRole c == Server then 1 else 0) + (if k == Unidirectional then 2 else 0)

-- | A stream of ours past the peer's MAX_STREAMS: created, its octets
-- taken and answered, but nothing naming it is sent until the limit
-- admits it (R3, F1).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.6
-- # Endpoints MUST NOT exceed the limit set by their peer.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.11
-- # An endpoint MUST NOT open more streams than permitted by the current
-- # stream limit set by its peer.
heldBack :: Conn -> Word64 -> Bool
heldBack c sid = ourStream c sid && St.streamIndex sid >= byKind (kindOf sid) (cOurLimit c)

-- | The misuse in naming a stream of ours at all: a server's
-- bidirectional type (RFC 9114 Section 6.1 forbids it, and HTTP/3 is
-- our only caller), or before the handshake, when the peer's limits are
-- unknown (F8).
oursMisuse :: Conn -> Word64 -> Maybe Misuse
oursMisuse c sid
  | not (ourStream c sid) = Nothing
  | cRole c == Server && not (St.isUnidirectional sid) = Just (ServerBidirectional (StreamId sid))
  | not (cTlsDone c) = Just (BeforeHandshake (StreamId sid))
  | otherwise = Nothing

-- | A stream's sending part, for 'StreamSend' and 'StreamReset': there;
-- our next stream, opened for it (R10: a reset may be its first frame);
-- Nothing if gone; or the misuse.
sendingPart :: Word64 -> S (Either Misuse (Maybe St.Send))
sendingPart sid = do
  c <- get
  case oursMisuse c sid of
    Just m -> pure (Left m)
    Nothing
      | not (ourStream c sid), St.isUnidirectional sid -> pure (Left (ReceiveOnly (StreamId sid)))
      | otherwise -> case place c sid of
          Beyond -> pure (Left (NotOpened (StreamId sid)))
          Gone -> pure (Right Nothing)
          Here -> pure (Right (M.lookup sid (cSends c)))
          Next -> do
            openOurs sid
            Right . M.lookup sid . cSends <$> get

-- | Our next stream of its kind, opened: no 'StreamOpened' for it. Its
-- sending part within the peer's limit for the streams we open; a
-- bidirectional one's receiving part with our window for them (F14).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # This limit applies to
-- #       newly created bidirectional streams opened by the endpoint that
-- #       receives the transport parameter.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # This limit applies to newly created unidirectional
-- #       streams opened by the endpoint that receives the transport
-- #       parameter.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # This limit applies to
-- #       newly created bidirectional streams opened by the endpoint that
-- #       sends the transport parameter.
openOurs :: Word64 -> S ()
openOurs sid = modify $ \c ->
  let k = kindOf sid
      peer f = maybe 0 f (cPeerParams c)
      limit = peer (if k == Unidirectional then tpInitialMaxStreamDataUni else tpInitialMaxStreamDataBidiRemote)
      window = tpInitialMaxStreamDataBidiLocal (csParameters (cSettings c))
  in c { cSends = M.insert sid (St.newSend limit) (cSends c)
       , cStreams = if k == Unidirectional then cStreams c else M.insert sid (St.newRecv window) (cStreams c)
       , cOurNext = setKind k (St.streamIndex sid + 1) (cOurNext c) }

-- | The application's octets for a stream (R12, as HTTP/2's C5): taken
-- whatever their size, and answered by one 'StreamWritable', at once
-- while the stream and the connection hold less than Q9's bounds, else
-- when acknowledgements free room. While a send waits for its answer
-- only the fin may come, without octets. Our next stream opens with
-- its first send. Nothing may follow the fin or our reset; after the
-- peer's STOP_SENDING a send is ignored, since it can cross
-- 'StreamStopSending' (R4):
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.5
-- # An endpoint MUST NOT send data on a stream at or beyond the final
-- # size.
streamSend :: Word64 -> [ByteString] -> Bool -> S ()
streamSend sid ds fin = do
  found <- sendingPart sid
  c <- get
  let octets = any (not . B.null) ds
      waiting = sid `Set.member` cWaiting c
  case found of
    Left m -> misuse m
    Right Nothing -> pure ()
    Right (Just s)
      | St.sendFin s -> misuse (SentAfterEnd (StreamId sid))
      | St.sendStopped s -> pure ()
      | isJust (St.sendResetCode s) -> misuse (SentAfterEnd (StreamId sid))
      | waiting && (octets || not fin) -> misuse (SentBeforeWritable (StreamId sid))
      | otherwise -> do
          let s1 = St.sendAppend ds fin s
              blocked = St.sendBlocked s1
              s' = fromMaybe s1 blocked
              c1 = c { cSends = M.insert sid s' (cSends c)
                     , cHeld = cHeld c + St.sendHeld s' - St.sendHeld s
                     , cSchedule = if St.sendWants s' && not (heldBack c sid)
                                     then Sch.insert sid (St.sendPriority s') (cSchedule c) else cSchedule c
                     , cWaiting = Set.delete sid (cWaiting c)
                     -- appended to a stream already at its limit (F3)
                     , cStreamBlockedDue = maybe id (const (Set.insert sid)) blocked (cStreamBlockedDue c) }
              room = roomOf sid c1
          modify (const c1)
          if fin then pure ()
          else if room > 0 then emit (StreamWritable (StreamId sid) room)
          else modify (\c' -> c' { cWaiting = Set.insert sid (cWaiting c') })

-- | Our 'StreamReset' (R10): on a sending part not yet reset or done,
-- 'resetPart'; our next stream opens with it. After the part is done
-- or reset, ignored.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.1
-- # An endpoint MAY send a RESET_STREAM as the first frame that mentions
-- # a stream; this causes the sending part of that stream to open and
-- # then immediately transition to the "Reset Sent" state.
streamReset' :: Word64 -> Word64 -> S ()
streamReset' sid code = do
  found <- sendingPart sid
  case found of
    Left m -> misuse m
    Right (Just s) | isNothing (St.sendResetCode s), not (St.sendDone s) -> do
      c <- get
      let (c', outs) = resetPart (St.sendReset code) sid s c
      modify (const c')
      mapM_ emit outs
    _ -> pure ()

-- | A sending part reset, ours or at the peer's STOP_SENDING (R10, R4,
-- F2): what it held leaves the connection's count once, here, and its
-- later ACKs free nothing; it leaves the schedule and the waiting set
-- (its own send is not answered), its owed STREAM_DATA_BLOCKED is
-- dropped (F5), RESET_STREAM is owed, and the streams waiting for room
-- that now have some are answered.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.4
-- # After sending a RESET_STREAM, an endpoint ceases transmission and
-- # retransmission of STREAM frames on the identified stream.
resetPart :: (St.Send -> St.Send) -> Word64 -> St.Send -> Conn -> (Conn, [Output])
resetPart how sid s c = answerWaiting c
  { cSends = M.insert sid (how s) (cSends c)
  , cHeld = cHeld c - St.sendHeld s                        -- once
  , cSchedule = Sch.delete sid (cSchedule c)               -- nothing more to send
  , cWaiting = Set.delete sid (cWaiting c)                 -- not answered
  , cStreamBlockedDue = Set.delete sid (cStreamBlockedDue c)   -- F5
  , cResetDue = Set.insert sid (cResetDue c) }

-- | Our 'StopSending' (R2, F4): the application reads no more, so the
-- stream's held data goes and its credit comes back, whatever its
-- state; no more 'StreamData'. The frame is owed unless the peer reset
-- the stream or every octet has arrived. A second, one after the
-- peer's reset, or one after the release (3c; so HTTP/3 sends it
-- first): ignored. It never opens a stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # If the stream is in the "Recv" or "Size Known" state, the transport
-- # SHOULD signal this by sending a STOP_SENDING frame to prompt closure
-- # of the stream in the opposite direction.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # STOP_SENDING SHOULD only be sent for a stream that has not been reset
-- # by the peer.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # However, once
-- # either all stream data or a RESET_STREAM frame has been received for
-- # the stream -- that is, the stream is in any state other than "Recv"
-- # or "Size Known" -- sending a STOP_SENDING frame is unnecessary.
stopSending :: Word64 -> Word64 -> S ()
stopSending sid code = do
  c <- get
  case oursMisuse c sid of
    Just m -> misuse m
    Nothing
      | ourStream c sid, St.isUnidirectional sid -> misuse (SendOnly (StreamId sid))
      | otherwise -> case place c sid of
          Here -> case M.lookup sid (cStreams c) of
            Just r | not (St.recvStopped r) -> do
              let (credit, r') = St.recvStop r
              modify $ \c' -> freeIfEnded sid $ creditBack credit c'
                { cStreams = M.insert sid r' (cStreams c')
                , cStreamDataDue = Set.delete sid (cStreamDataDue c')
                , cStreamPieces = cStreamPieces c' - St.recvPieces r
                , cStopDue = if St.recvComplete r then cStopDue c' else M.insert sid code (cStopDue c') }
            _ -> pure ()
          Gone -> pure ()
          _ -> misuse (NotOpened (StreamId sid))

-- | The handler is done with a peer's bidirectional stream (3c, F3 of
-- Fable's review of the plan, for the order of the checks): only those
-- are released (R9); not before the peer opened it; once; and only
-- after our sending part ended, by a fin or a reset. Its receiving part
-- then reads no more, as after our 'StopSending' (R2): the credit for
-- what was received and not consumed back at once, later octets' as
-- they arrive; but no STOP_SENDING, which HTTP/3 sends first when it
-- wants the rest of the body stopped. Freed at once if both parts are
-- already terminal. A freed stream of this kind was released, so 'Gone'
-- is a second release.
streamRelease :: Word64 -> S ()
streamRelease sid = do
  c <- get
  if ourStream c sid || St.isUnidirectional sid then misuse (NotReleasable (StreamId sid))
  else case place c sid of
    Here -> case (M.lookup sid (cStreams c), M.lookup sid (cSends c)) of
      (Just r, Just s)
        | St.recvReleased r -> misuse (ReleasedTwice (StreamId sid))
        | not (St.sendFin s || isJust (St.sendResetCode s)) -> misuse (ReleasedOpen (StreamId sid))
        | otherwise -> do
            let (credit, r') = St.recvRelease r
            -- spelt apart from 'stopSending''s like lines, for the mutants' anchors
            modify $ \now -> freeIfEnded sid $ creditBack credit now
              { cStreams = M.insert sid r' (cStreams now)
              , cStreamDataDue = Set.delete sid (cStreamDataDue now)
              , cStreamPieces = cStreamPieces now - St.recvPieces r }
      -- a peer's bidirectional stream has both parts until it is freed
      _ -> pure ()
    Gone -> misuse (ReleasedTwice (StreamId sid))
    _ -> misuse $ NotOpened (StreamId sid)

-- | A stream freed once it has ended (3c; missing decision 2, R9): each
-- part it has terminal (a sending part at "Data Recvd" or "Reset Recvd",
-- a receiving part by 'St.recvEnded'), and a peer's bidirectional
-- stream released too. A peer's stream freed raises the limit owed for
-- its kind by one (MAX_STREAMS). Inputs and frames for it are then
-- ignored ('place''s 'Gone', R1).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.4
-- # The simplest
-- # model presents the stream as "open" when either sending or receiving
-- # parts are in a non-terminal state and "closed" when both sending and
-- # receiving streams are in terminal states.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.4
-- # Both endpoints MUST maintain flow control state
-- # for the stream in the unterminated direction until that direction
-- # enters a terminal state.
freeIfEnded :: Word64 -> Conn -> Conn
freeIfEnded sid c
  | ended = (forgetStream sid c)
      { cPeerFreed = if ourStream c sid then cPeerFreed c else setKind k (byKind k (cPeerFreed c) + 1) (cPeerFreed c) }
  | otherwise = c
  where
    k = kindOf sid
    receiving = M.lookup sid (cStreams c)
    sending = M.lookup sid (cSends c)
    released = ourStream c sid || St.isUnidirectional sid || maybe False St.recvReleased receiving
    ended = (isJust receiving || isJust sending) && released
            && all St.recvEnded receiving && all (\s -> St.sendDone s || St.sendResetRecvd s) sending

-- | After a frame for a stream: freed if it has ended.
freeing :: Word64 -> Either Stop (Conn, [Output]) -> Either Stop (Conn, [Output])
freeing sid = fmap (\(c, outs) -> (freeIfEnded sid c, outs))

-- | A stream's state gone: out of every table and set that can name it
-- (Fable's 3b-ii review, finding 3), and what it held out of the
-- connection's counts, unconditionally (F12).
forgetStream :: Word64 -> Conn -> Conn
forgetStream sid c = c
  { cSends = M.delete sid (cSends c), cStreams = M.delete sid (cStreams c)
  , cSchedule = Sch.delete sid (cSchedule c), cWaiting = Set.delete sid (cWaiting c)
  , cResetDue = Set.delete sid (cResetDue c), cStopDue = M.delete sid (cStopDue c)
  , cStreamBlockedDue = Set.delete sid (cStreamBlockedDue c), cStreamDataDue = Set.delete sid (cStreamDataDue c)
  , cHeld = cHeld c - maybe 0 St.sendHeld (M.lookup sid (cSends c))
  , cStreamPieces = cStreamPieces c - maybe 0 St.recvPieces (M.lookup sid (cStreams c)) }

-- | The newest limit on the peer's streams of a kind: ours at the start,
-- one more for each freed, at most 2^60. A MAX_STREAMS is owed while
-- it is above the one sent (F1: capped before the comparison).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.6
-- # Implementations might choose
-- # to increase limits as streams are closed, to keep the number of
-- # streams available to peers roughly consistent.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.11
-- # The limit includes streams that have been closed as
-- # well as those that are open.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.11
-- # Maximum Streams:  A count of the cumulative number of streams of the
-- #    corresponding type that can be opened over the lifetime of the
-- #    connection.  This value cannot exceed 2^60, as it is not possible
-- #    to encode stream IDs larger than 2^62-1.
peerLimitNewest :: Conn -> StreamKind -> Word64
peerLimitNewest c k = min F.maxStreamCount (initial + byKind k (cPeerFreed c))
  where
    params = csParameters (cSettings c)
    initial = byKind k (tpInitialMaxStreamsBidi params, tpInitialMaxStreamsUni params)

-- | The application's priority for a stream (R18), kept in its sending
-- part for every insertion into the schedule; one in the schedule moves
-- at once. For a stream without a sending part, or not opened (HTTP/3
-- holds those): ignored. A reset or done part is never scheduled again,
-- so its priority is kept unused.
streamPriority :: Word64 -> Priority -> S ()
streamPriority sid p = do
  c <- get
  forM_ (M.lookup sid (cSends c)) $ \s ->
    modify (const c { cSends = M.insert sid (St.sendSetPriority p s) (cSends c)
                    , cSchedule = if Sch.member sid (cSchedule c) then Sch.insert sid p (cSchedule c) else cSchedule c })

-- | Whether we initiated a stream, by its ID and our role.
ourStream :: Conn -> Word64 -> Bool
ourStream c sid = (St.initiator sid == St.ByServer) == (cRole c == Server)

-- | Q9's bounds on what is held until acknowledged: 1 MiB a stream, 2
-- MiB a connection.
maxStreamHeld, maxConnHeld :: Int
maxStreamHeld = 1048576
maxConnHeld = 2097152

-- | The room a stream has: the lesser of its own and the connection's.
roomOf :: Word64 -> Conn -> Int
roomOf sid c = min (maxStreamHeld - maybe 0 St.sendHeld (M.lookup sid (cSends c))) (maxConnHeld - cHeld c)

-- | The application's bug: told, and the connection closed with
-- INTERNAL_ERROR.
misuse :: Misuse -> S ()
misuse m = do
  emit (ProtocolMisuse m)
  closeUs internalError Nothing "the application misused a stream"

closeUs :: TransportError -> Maybe Word64 -> String -> S ()
closeUs code ft why = enterClosing (TransportCode code (fromMaybe 0 ft)) (bytes why)
  where bytes = B.pack . map (fromIntegral . fromEnum)

------------------------------------------------------------------------
-- Closing, draining, idle (part 4)

-- | The probe timeout without backoff, from the RTT estimate, with the
-- peer's max_ack_delay once confirmed: for closing, draining, the idle
-- floor and key update's waits (step 4, decided by the user, 10).
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.1
-- # When the PTO is armed for Initial or Handshake packet number spaces,
-- # the max_ack_delay in the PTO period computation is set to 0, since
-- # the peer is expected to not delay these packets intentionally; see
-- # Section 13.2.1 of [QUIC-TRANSPORT].
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.1
-- # The PTO period MUST be at least kGranularity to avoid the timer
-- # expiring immediately.
pto :: Conn -> Duration
pto c = R.ptoPeriod (if cState c == Confirmed then peerMaxAckDelay c else Duration 0) (cRecovery c)

-- | The peer's max_ack_delay: 25 ms until its parameters say otherwise
-- (RFC 9000 Section 18.2).
peerMaxAckDelay :: Conn -> Duration
peerMaxAckDelay c = milliseconds (maybe 25 tpMaxAckDelay (cPeerParams c))

-- | How long lost packets' records are kept: three PTOs, with the
-- peer's max_ack_delay in every space, without backoff (step 4, R C3):
-- one value for all spaces, as RFC 9002 Section 7.6.1 counts
-- max_ack_delay "irrespective of the packet number spaces"; a PTO
-- without it would forget a 1-RTT record before the peer's ACK timer.
lostLifetime :: Conn -> Duration
lostLifetime c = let Duration d = R.ptoPeriod (peerMaxAckDelay c) (cRecovery c) in Duration (if d > maxBound `div` 3 then maxBound else 3 * d)

-- | What loss recovery needs to know of the connection.
recoveryContext :: Conn -> R.Context
recoveryContext c = R.Context
  { R.ctxServer = cRole c == Server
  , R.ctxConfirmed = cConfirmedAt c
  , R.ctxSendStop = cSendStop c
  , R.ctxHandshakeKeys = isJust (K.writeKey HandshakeSpace (cKeys c)) && HandshakeSpace `notElem` cDiscarded c
  , R.ctxPeerValidated = cRole c == Server || cHandshakeAcked c || cState c == Confirmed
  , R.ctxMaxAckDelay = peerMaxAckDelay c
  , R.ctxCanProbe = \lvl -> allowance c >= probeSize c lvl }

-- | The room a probe at a level needs: an Initial padded to 1200, else
-- what 'packet' needs to build one: a header, the PING's octet it keeps,
-- the 4 octets of frame room it asks for at least, and the tag (step 4,
-- R G9; short of it, a probe the lower levels left room for could not
-- be built).
probeSize :: Conn -> Level -> Int
probeSize c lvl
  | lvl == InitialSpace = minDatagram
  | lvl == ApplicationSpace = max minShortRoom least
  | otherwise = least
  where least = let (pn, pnLen) = numbered (spaceOf lvl c)
                in B.length (packetHeader c lvl False pnLen pn (pnLen + 2)) + 1 + 4 + tagLength

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2
-- # These states SHOULD persist for at least three
-- # times the current PTO interval as defined in [QUIC-RECOVERY].
threePto :: Conn -> Duration
threePto c = let Duration d = pto c in Duration (3 * d)

-- | The effective idle timeout, if any.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
-- # Each endpoint advertises a max_idle_timeout, but the effective value
-- # at an endpoint is computed as the minimum of the two advertised
-- # values (or the sole advertised value, if only one endpoint advertises
-- # a non-zero value).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
-- # To avoid excessively small idle timeout periods, endpoints MUST
-- # increase the idle timeout period to be at least three times the
-- # current Probe Timeout (PTO).
idleTimeout :: Conn -> Maybe Duration
idleTimeout c =
  case filter (/= 0) [tpMaxIdleTimeout (csParameters (cSettings c)), maybe 0 tpMaxIdleTimeout (cPeerParams c)] of
    [] -> Nothing
    ms -> Just (max (milliseconds (minimum ms)) (threePto c))

idleAt :: Conn -> Maybe Time
idleAt c = addDuration (cIdleFrom c) <$> idleTimeout c

-- | The handshake's deadline, while the handshake is not complete: a
-- total from the connection's creation, which packets do not restart,
-- so a peer that keeps the idle timer going cannot hold a handshake
-- open (part 5; RFC 9000 Section 21.6). A client is held only to
-- completion, not to HANDSHAKE_DONE, which nothing resends before
-- loss recovery.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-21.6
-- # QUIC deployments SHOULD provide mitigations for the Slowloris
-- # attacks, such as increasing the maximum number of clients the server
-- # will allow, limiting the number of connections a single IP address is
-- # allowed to make, imposing restrictions on the minimum transfer speed
-- # a connection is allowed to have, and restricting the length of time
-- # an endpoint is allowed to stay connected.
handshakeAt :: Conn -> Maybe Time
handshakeAt c
  | cState c < Complete = addDuration (cStarted c) <$> csHandshakeTimeout (cSettings c)
  | otherwise = Nothing

-- | The timers that have passed: closing's or draining's end, or the
-- idle timeout or the handshake's deadline, which close silently.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
-- # If a max_idle_timeout is specified by either endpoint in its
-- # transport parameters (Section 18.2), the connection is silently
-- # closed and its state is discarded when it remains idle for longer
-- # than the minimum of the max_idle_timeout value advertised by both
-- # endpoints.
expire :: Time -> S ()
expire now = do
  c0 <- get
  -- = https://www.rfc-editor.org/rfc/rfc9001#section-6.5
  -- # After this period, old read keys and their corresponding secrets
  -- # SHOULD be discarded.
  case cPreviousUntil c0 of
    Just t | cState c0 < Closing, now >= t -> do
      let (keys', actions) = K.discardPrevious (cKeys c0)
      modify (\c' -> c' { cKeys = keys', cPreviousUntil = Nothing })
      mapM_ keyAction actions
    _ -> pure ()
  -- our IDs the peer retired a PTO ago: the endpoint routes them no
  -- more, and is asked for those held back while too many waited
  when (cState c0 < Closing) $ do
    let (gone, ours) = I.expired now (cOurIds c0)
    unless (null gone) $ do
      modify (\c' -> c' { cOurIds = ours })
      mapM_ (emit . ToEndpoint . RetireId) gone
      askForIds
  c <- get
  -- both silent; the earlier one's reason, and on a tie the deadline's
  -- (sortOn is stable)
  let timers = sortOn fst [ (t, r) | (Just t, r) <- [(handshakeAt c, HandshakeTimeout), (idleAt c, IdleTimeout)] ]
  case cState c of
    st | st == Closing || st == Draining, Just e <- cEnd c, now >= e ->
           end (fromMaybe IdleTimeout (cEndReason c))
       | st < Closing, (t, r) : _ <- timers, now >= t -> end r
       -- loss detection's timer, off once closing (F21): losses are
       -- declared before the input, a probe is sent after it ('send')
       --
       -- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
       -- # *  Connection close signals, including packets that contain
       -- #    CONNECTION_CLOSE frames, are not sent again when packet loss is
       -- #    detected.
       --
       -- Not while a PTO's probes are still owed (they wait for a
       -- Timeout step): the timer, re-armed from the old send times,
       -- would fire again for the same probes.
       | st < Closing, cProbes c == 0 -> recover (\ctx sps r -> R.onTimeout ctx now sps r)
       | otherwise -> pure ()
  unlessClosing pathTimers

-- | One of loss recovery's events that can fire its timer: losses are
-- declared (and, from part 4b, their frames owed again), probes owed.
recover :: (R.Context -> Spaces -> R.Recovery -> (R.Fired, Spaces, R.Recovery)) -> S ()
recover event = do
  c <- get
  let (fired, sps, r) = event (recoveryContext c) (cSpaces c) (cRecovery c)
  modify (\c' -> c' { cSpaces = sps, cRecovery = r })
  -- an ACK prunes its own space (R.onAckReceived); a space that receives
  -- none but has packets in flight is pruned here, as the timer fires
  -- (the full review of step 4, L1). With nothing in flight no timer
  -- need fire: what stays then is at most 'S.maxLost' records and the
  -- skipped numbers
  when (fired /= R.NotDue) $ modify (\c' -> c' { cSpaces = S.overSpaces (S.pruneLost (cNow c') (lostLifetime c')) (cSpaces c') })
  case fired of
    R.NotDue -> pure ()
    R.LossFired lvl lost -> modify (lostRecords lvl lost)
    -- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.4
    -- # An endpoint MAY send up to two full-sized datagrams containing
    -- # ack-eliciting packets to avoid an expensive consecutive PTO
    -- # expiration due to a single lost datagram or to transmit data from
    -- # multiple packet number spaces.
    --
    -- The third in a row falls to 1200 first, so its probes are of that.
    -- They go even if the datagram whose arrival fired the timer
    -- acknowledges all in flight: Section 6.2.4's probe is a MUST once
    -- the timer expires.
    R.ProbeFired lvls -> modify (\c' -> (if R.ptoCount r >= PM.maxPtos then fallBack c' else c') { cProbes = 2, cProbeSpaces = lvls })
    -- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.2.1
    -- # When the PTO fires, the client MUST send a Handshake packet if it
    -- # has Handshake keys, otherwise it MUST send an Initial packet in a UDP
    -- # datagram with a payload of at least 1200 bytes.
    R.AntiDeadlockFired lvl -> modify (\c' -> c' { cProbes = 1, cProbeSpaces = [lvl] })

-- | The connection's end: every key freed (review G7), then 'Closed'
-- and the endpoint told.
end :: CloseReason -> S ()
end reason = do
  c <- get
  let (keys', actions) = K.discardAll (cKeys c)
  -- whoever holds the ended connection does not hold what it had to
  -- send (space-leak review L-6)
  modify (\c' -> (emptied c') { cState = Ended, cKeys = keys', cEnd = Nothing, cSpaces = S.newSpaces })
  mapM_ keyAction actions   -- every key freed
  emit (Closed reason)
  emit (ToEndpoint ConnClosed)

-- | One path, and nothing held to send, to send again or to give to the
-- application: a connection that closes or drains does none of it, and
-- does so for three PTOs (step 6, part 6a). Its spaces are its callers':
-- closing still opens packets, by the numbers received.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2
-- # A CONNECTION_CLOSE frame
-- # causes all streams to immediately become closed; open streams can be
-- # assumed to be implicitly reset.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # In the closing state, an endpoint retains only enough information to
-- # generate a packet containing a CONNECTION_CLOSE frame and to identify
-- # packets as belonging to the connection.
emptied :: Conn -> Conn
emptied c = (onePath c)
  { cBuffered = [], cCrypto = M.empty, cPing = [], cPingsOut = Set.empty
  , cStreams = M.empty, cStreamPieces = 0, cSends = M.empty
  , cHeld = 0, cSchedule = Sch.empty, cWaiting = Set.empty
  , cStreamDataDue = Set.empty, cResetDue = Set.empty, cStopDue = M.empty, cStreamBlockedDue = Set.empty }

-- | Our CONNECTION_CLOSE, and the closing state. The close is built at
-- every level it goes in, sealed once by the shell ('SealClose'), and
-- every write key is discarded after it; it is sent now if the
-- amplification limit lets the whole datagram go, else with the first
-- answer that does (part 4 review C2).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2
-- # After sending a CONNECTION_CLOSE frame, an endpoint immediately
-- # enters the closing state; see Section 10.2.1.
enterClosing :: CloseCode -> ByteString -> S ()
enterClosing code phrase0 = do
  c <- get
  when (cState c < Closing) $ do
    let phrase = B.take maxPhrase phrase0
    built <- catMaybes <$> mapM (closePacket code phrase) (closeLevels c)
    if null built then end (ClosedByUs code phrase) else do
      c' <- get
      let dg = OutDatagram (map finish (pad (cRole c') built))
          until' = addDuration (cNow c') (threePto c)
          !reason = ClosedByUs code phrase   -- held until the end: evaluated, not the connection it came from
          (keys', actions) = K.discardForClosing (cKeys c')
      emit (SealClose dg)
      modify (\c'' -> (emptied c'') { cState = Closing, cKeys = keys', cSpaces = S.overSpaces S.receivedOnly (cSpaces c''), cEnd = Just until'
                          , cEndReason = Just reason, cCloseSize = datagramSize dg
                          , cEntryDatagram = True, cAnswerCount = 0 })
      mapM_ keyAction actions   -- the write keys, after the close is sealed
      sendClose
      emit (ClosingUntil until' reason)
      after <- get
      -- the close is addressed to an ID the peer has retired, if it took
      -- back the one in use and gave no other: nobody may send it then
      --
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.2
      -- # Upon receipt of an increased Retire Prior To field, the peer MUST
      -- # stop using the corresponding connection IDs and retire them with
      -- # RETIRE_CONNECTION_ID frames before adding the newly provided
      -- # connection ID to the set of active connection IDs.
      let silent = isNothing (pNumber (cPath after))
      emit (ToEndpoint (if silent then ConnDraining until'
                                  else ConnClosing until' (pInfo (cPath after)) (pathAllowance after (cPath after)) B.empty))

-- | A reason phrase is for people; it is cut so that the close fits.
maxPhrase :: Int
maxPhrase = 200

-- | The levels our close goes in.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # After the handshake is confirmed (see
-- # Section 4.1.2 of [QUIC-TLS]), an endpoint MUST send any
-- # CONNECTION_CLOSE frames in a 1-RTT packet.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # Prior to confirming the handshake, a peer might be unable to
-- # process 1-RTT packets, so an endpoint SHOULD send a
-- # CONNECTION_CLOSE frame in both Handshake and 1-RTT packets.  A
-- # server SHOULD also send a CONNECTION_CLOSE frame in an Initial
-- # packet.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # Under these circumstances, a server SHOULD send a CONNECTION_CLOSE
-- # frame in both Handshake and Initial packets to ensure that at least
-- # one of them is processable by the client.
--
-- A client with Handshake keys sends no Initial (part 4 review E5):
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.1
-- # Endpoints MUST
-- # NOT send Initial packets after this point.
closeLevels :: Conn -> [Level]
closeLevels c
  | cState c == Confirmed = filter has [ApplicationSpace]
  | cRole c == Server = filter has [InitialSpace, HandshakeSpace, ApplicationSpace]
  | has HandshakeSpace = filter has [HandshakeSpace, ApplicationSpace]
  | otherwise = filter has [InitialSpace]
  where has l = isJust (K.writeKey l (cKeys c)) && l `notElem` cDiscarded c

-- | The close at one level.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # A CONNECTION_CLOSE of type 0x1d MUST be replaced by a
-- # CONNECTION_CLOSE of type 0x1c when sending the frame in Initial or
-- # Handshake packets.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # Endpoints MUST clear the value of the
-- # Reason Phrase field and SHOULD use the APPLICATION_ERROR code when
-- # converting to a CONNECTION_CLOSE of type 0x1c.
closeFrame :: CloseCode -> ByteString -> Level -> Frame
closeFrame code phrase lvl = case code of
  ApplicationCode e
    | lvl == ApplicationSpace -> F.ConnectionClose e Nothing phrase
    | otherwise -> let TransportError a = applicationError in F.ConnectionClose a (Just 0) B.empty
  TransportCode (TransportError e) ft -> F.ConnectionClose e (Just ft) phrase

closePacket :: CloseCode -> ByteString -> Level -> S (Maybe Built)
closePacket code phrase lvl = do
  c <- get
  case K.writeKey lvl (cKeys c) of
    Nothing -> pure Nothing
    Just (key, phase) -> do
      let sp = spaceOf lvl c
          (pn, pnLen) = numbered sp
          frames = encodeFrame (closeFrame code phrase lvl)
          -- long enough to be answered by a stateless reset ('minShort')
          short = if lvl == ApplicationSpace then minShort - B.length (packetHeader c lvl phase pnLen pn 0) - tagLength else 0
          payload = frames <> B.replicate (max (4 - pnLen) short - B.length frames) 0
          size = B.length (packetHeader c lvl phase pnLen pn (B.length payload + tagLength)) + B.length payload + tagLength
          sp' = S.packetSent (R.contextInUse (cRecovery c)) (cNow c) False (if lvl == ApplicationSpace then Just (K.writeGeneration (cKeys c)) else Nothing) size sp
      modify $ \c' -> (setSpace lvl sp' c')
        { cKeys = (if lvl == ApplicationSpace then K.sealed else id) (cKeys c') }
      pure (Just (Built lvl key pn pnLen (packetHeader c lvl phase pnLen pn) payload False))

-- | The kept close, if it has been built and the amplification limit
-- lets it go.
sendClose :: S ()
sendClose = do
  c <- get
  when (cCloseSize c > 0 && cCloseSize c <= pathAllowance c (cPath c)) $ do
    modify (\c' -> (sentOctets (cCloseSize c') c') { cCloseSent = True })
    emit (SendClose (pInfo (cPath c)))

-- | A packet that opened while we are closing: the peer's close moves us
-- to draining; anything else counts toward an answer, which goes after
-- the 1st, 2nd, 4th, 8th, ... packet counted. The packets of the
-- datagram closing began in are not counted (part 4 review S6), and
-- nothing in the packet is acted on.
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
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.2
-- # An endpoint MAY enter the draining state from the closing state if it
-- # receives a CONNECTION_CLOSE frame, which indicates that the peer is
-- # also closing or draining.
closingPacket :: Opening -> ByteString -> S ()
closingPacket op payload =
  case decodeFrames (packetTypeOf (opLevel op)) payload of
    Left _ -> emit (Dropped AfterClose)
    Right fs
      | (r : _) <- [ peerClose e ft why | F.ConnectionClose e ft why <- fs ] -> enterDraining r
      | otherwise -> do
          c <- get
          if not (cCloseSent c) then sendClose
          else unless (cEntryDatagram c) $ do
            let n = cAnswerCount c + 1
            modify (\c' -> c' { cAnswerCount = n })
            when (n .&. (n - 1) == 0) sendClose

peerClose :: Word64 -> Maybe Word64 -> ByteString -> CloseReason
peerClose e ft why = ClosedByPeer (maybe (ApplicationCode e) (TransportCode (TransportError e)) ft) why

-- | The peer's CONNECTION_CLOSE: every key goes, nothing more is sent.
-- From closing, the end stays closing's.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.2
-- # While otherwise identical to the closing state, an
-- # endpoint in the draining state MUST NOT send any packets.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.2
-- # In this case, the draining state ends
-- # when the closing state would have ended.
enterDraining :: CloseReason -> S ()
enterDraining reason = do
  c <- get
  when (cState c < Draining) $ do
    let fromClosing = cState c == Closing
        until' = if fromClosing then fromMaybe (cNow c) (cEnd c) else addDuration (cNow c) (threePto c)
        -- our own close, if it came first, is what ended the connection
        !why = if fromClosing then fromMaybe reason (cEndReason c) else reason
        (keys', actions) = K.discardAll (cKeys c)
    modify (\c' -> (emptied c') { cState = Draining, cKeys = keys', cSpaces = S.newSpaces, cEnd = Just until'
                      , cEndReason = Just why })
    mapM_ keyAction actions   -- every key, at once
    emit (DrainingUntil until' why)
    emit (ToEndpoint (ConnDraining until'))

-- | The earliest timer: closing's or draining's end; otherwise the ACK
-- timer, the idle timeout, the handshake's deadline, old keys' end, a
-- retired ID's, loss detection's timer and the paths'.
deadline :: Time -> S ()
deadline now = do
  c <- get
  let ackAt = case S.ackOwed (csAckDelay (cSettings c)) (spaceOf ApplicationSpace c) of
        S.AckAt t | t > now, ApplicationSpace `notElem` cDiscarded c -> Just t
        _ -> Nothing
      timers
        | cState c >= Closing = [cEnd c]
        | otherwise = [ackAt, idleAt c, handshakeAt c, cPreviousUntil c, I.nextExpiry (cOurIds c), fst <$> R.lossTimer (cRecovery c), probesAt, cPaceAt c]
                        ++ concat [ [PV.wakeAt <$> pValidation p, unusedAt c p] | p <- paths c ]
      -- probes owed go at the next Timeout, at once
      probesAt = if cProbes c > 0 then Just now else Nothing
  case [ t | Just t <- timers ] of
    [] -> pure ()
    ts -> emit (Deadline (minimum ts))

keyAction :: KeyAction -> S ()
keyAction a = emit $ case a of
  DeriveNext k -> DeriveNextKeys k
  Discard k -> KeysDiscard k

spaceOf :: Level -> Conn -> Space
spaceOf l = S.spaceIn l . cSpaces

setSpace :: Level -> Space -> Conn -> Conn
setSpace l sp c = c { cSpaces = S.withSpace l sp (cSpaces c) }

-- | A level's keys and space gone (RFC 9001 Section 4.9): its owed ACK,
-- its sent packets and its CRYPTO with it.
discardLevel :: Level -> S ()
discardLevel lvl = do
  c <- get
  unless (lvl `elem` cDiscarded c) $ do
    let (keys', actions) = K.discardLevel lvl (cKeys c)
    -- a 'Probe''s PING in a packet of the level is owed again: neither
    -- acknowledged nor lost, it would never be answered (4b-ii)
    modify (pingsAgain (spaceOf lvl c))
    modify (\c' -> setSpace lvl (S.newSpace lvl) c' { cKeys = keys', cDiscarded = lvl : cDiscarded c', cCrypto = M.delete lvl (cCrypto c') })
    modify (\c' -> c' { cRecovery = R.onSpaceDiscarded (recoveryContext c') (cNow c') lvl (cSpaces c') (cRecovery c')
                      , cProbeSpaces = filter (/= lvl) (cProbeSpaces c')
                      , cProbes = if all (== lvl) (cProbeSpaces c') then 0 else cProbes c' })
    mapM_ keyAction actions

------------------------------------------------------------------------
-- Randomness and skipped packet numbers (step 4, part 4a-ii)

-- | How many random octets the core would like: the shell tops it up
-- with 'addEntropy' before a step. A hint: the core never waits, and
-- without them it skips no packet number. Each skip draws 8 octets, and
-- skips grow exponentially rarer, so after the first few this is
-- almost always 0. A new ID of the peer's draws one, for its spin bit
-- ('claims'), with skipping off too; and at a server a PATH_CHALLENGE
-- draws 8 ('pathPackets'), once the peer may move.
entropyWanted :: Conn -> Int
entropyWanted c
  | cState c < Closing = max 0 (kept - B.length (cEntropy c))
  | otherwise = 0
  where kept | cRole c == Server, cState c == Confirmed = pathEntropy
             | csSkipPacketNumbers (cSettings c) = entropyKept
             | otherwise = 1

-- | Random octets for the core, given before a step, not as a step's
-- input: a step of its own would run the timers and send, before the
-- input it was for (found with 4a-ii's interop run 7b, where a PTO's
-- probes went ahead of the close the next input asked for).
addEntropy :: ByteString -> Conn -> Conn
addEntropy bs c = drawSkip c { cEntropy = cEntropy c <> B.copy bs }

-- | The octets of entropy kept at hand: two draws.
entropyKept :: Int
entropyKept = 16

-- | And with paths to validate: what one step may draw, two challenges
-- on each of two paths, with a skip.
pathEntropy :: Int
pathEntropy = 40

-- | The next packet number to skip, drawn if none is and there is
-- entropy; with none, nothing is skipped until it comes (F11). In the
-- application space only, where costly transfers happen (as quinn).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-21.4
-- # An endpoint MAY skip packet numbers when sending
-- # packets to detect this behavior.
drawSkip :: Conn -> Conn
drawSkip c
  | not (csSkipPacketNumbers (cSettings c)) = c
  | isJust (S.nextSkip sp) = c
  | B.length (cEntropy c) < 8 = c
  | otherwise =
      let (bits, rest) = B.splitAt 8 (cEntropy c)
          r = B.foldl' (\acc w -> acc `shiftL` 8 + fromIntegral w) 0 bits
      in setSpace ApplicationSpace (S.scheduleSkip r sp) c { cEntropy = rest }
  where sp = spaceOf ApplicationSpace c

------------------------------------------------------------------------
-- A packet opened

-- | Why the processing of a packet stopped.
data Stop
  = Fail !TransportError !(Maybe Word64) !String
  | PeerClosed !CloseReason

opened :: Time -> PathInfo -> Opening -> ByteString -> S ()
opened arrival path op payload = do
  c <- get
  let lvl = opLevel op
      now = cNow c
  if lvl `elem` cDiscarded c then emit (Dropped KeysDiscarded) else
    case received now arrival op payload c of
      Left (PeerClosed reason) -> enterDraining reason
      Left (Fail code ft why)
        -- an Initial is not authenticated: dropped, so a forged one cannot
        -- end the connection (step 2's precedence; review C3)
        | lvl == InitialSpace -> emit (Dropped ForgeableInitial)
        | otherwise -> closeUs code ft why
      Right Nothing -> emit (Dropped DuplicatePacket)
      Right (Just (c', outs, frames)) -> do
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
        -- # An endpoint restarts its idle timer when a packet from its peer is
        -- # received and processed successfully.
        modify (const c' { cIdleFrom = now, cElicitingSent = False })
        mapM_ emit outs
        -- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.1
        -- # Thus, a client MUST discard Initial keys when it first sends a
        -- # Handshake packet and a server MUST discard Initial keys when it first
        -- # successfully processes a Handshake packet.
        when (cRole c == Server && lvl == HandshakeSpace) $ do
          modify (onPath (\p -> p { pValidated = True }))
          discardLevel InitialSpace
        confirmIfDone
        when (lvl == ApplicationSpace) $ unlessClosing (packetOn path op frames)

-- | The packet's whole effect, or why it stops; Nothing for a duplicate.
-- Pure, so a dropped Initial leaves nothing behind. With the frames, for
-- what they mean to the packet's path ('packetOn').
received :: Time -> Time -> Opening -> ByteString -> Conn -> Either Stop (Maybe (Conn, [Output], [Frame]))
received now arrival op payload c = do
  let lvl = opLevel op
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
  -- # An endpoint MUST treat receipt of a packet that has a non-zero value
  -- # for these bits after removing both packet and header protection as
  -- # a connection error of type PROTOCOL_VIOLATION.
  unless (reservedBitsClear (opFirst op)) $ Left (Fail protocolViolation Nothing "reserved bits set")
  frames <- either (\e -> Left (Fail (frameErrorCode e) (Just (frameErrorType e)) (frameErrorReason e))) Right
              (decodeFrames (packetTypeOf lvl) payload)
  case S.receivePacket arrival (opNumber op) (any S.isAckEliciting frames) (spaceOf lvl c) of
    Duplicate -> Right Nothing
    Fresh sp -> do
      -- the generation that sealed it, from the keys before 'opened'
      let carrying = if lvl == ApplicationSpace then Just (K.generationOf (opGeneration op) (cKeys c)) else Nothing
      c1 <- if lvl == ApplicationSpace
              then case K.opened (opGeneration op) (opNumber op) (cKeys c) of
                     Left _ -> Left (Fail keyUpdateError Nothing "key update")
                     Right (keys', actions) -> Right (rotated keys' c, map toOutput actions)
              else Right (c, [])
      let (c2, outs0) = c1
          c3 = setSpace lvl sp (firstServerInitial lvl c2)
      (c4, outs) <- foldFrames arrival lvl carrying (opOurSequence op) frames c3
      Right (Just (c4, outs0 ++ provideOnce outs, frames))
  where
    -- CRYPTO of several frames in one piece, after all else the packet
    -- asks for: the first piece may be the one that completes the
    -- handshake, and the shell then frees TLS, or closes, before it
    -- comes to a second (found by the hostile client: a Finished, and
    -- one more CRYPTO frame behind it in the packet)
    provideOnce outs = case [ (l, d) | TlsProvide l d <- outs ] of
      pieces@((l, _) : _ : _) -> filter (not . provides) outs ++ [TlsProvide l (B.concat (map snd pieces))]
      _ -> outs
    provides o = case o of
      TlsProvide {} -> True
      _ -> False
    toOutput a = case a of
      DeriveNext k -> DeriveNextKeys k
      Discard k -> KeysDiscard k
    -- the read phase advanced: the previous keys go three PTOs after
    -- this first packet under the new ones, re-armed by each update;
    -- if the write phase advanced too (the peer started it), the new
    -- generation has no acknowledgement yet
    --
    -- = https://www.rfc-editor.org/rfc/rfc9001#section-6.1
    -- # An endpoint SHOULD
    -- # retain old keys for some time after unprotecting a packet sent using
    -- # the new keys.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9001#section-6.5
    -- # An endpoint SHOULD retain old read keys for no more than three times
    -- # the PTO after having received a packet protected using the new keys.
    rotated keys' c'
      | opGeneration op /= K.Next = c' { cKeys = keys' }
      | otherwise =
          c' { cKeys = keys'
             , cPreviousUntil = Just (addDuration now (threePto c'))
             , cPhaseAcked = if K.writeGeneration keys' /= K.writeGeneration (cKeys c') then Nothing else cPhaseAcked c' }
    -- a client takes the server's Source Connection ID from its first
    -- Initial (RFC 9000 Section 7.2)
    firstServerInitial lvl c'
      | cRole c' == Client, lvl == InitialSpace, not (cPeerKnown c') =
          (onPath (\p -> p { pPeerId = opScid op }) c') { cPeerKnown = True }
      | otherwise = c'

-- | The frames in order; for 1-RTT, with the generation of the keys
-- that sealed their packet, and the sequence number of the ID of ours it
-- came to.
foldFrames :: Time -> Level -> Maybe Word64 -> Word64 -> [Frame] -> Conn -> Either Stop (Conn, [Output])
foldFrames arrival lvl carrying cameTo = go []
  where
    go acc [] c = Right (c, reverse acc)
    go acc (f : fs) c = frame arrival lvl carrying cameTo f c >>= \(c', outs) -> go (reverse outs ++ acc) fs c'

-- | A frame of a packet that arrived at the time given.
frame :: Time -> Level -> Maybe Word64 -> Word64 -> Frame -> Conn -> Either Stop (Conn, [Output])
frame arrival lvl carrying cameTo f c = case f of
  F.Padding _ -> Right (c, [])
  F.Ping -> Right (c, [])
  F.Ack largest delay ranges _ ->
    let c0 = if lvl == HandshakeSpace then c { cHandshakeAcked = True } else c
        scale = maybe 3 tpAckDelayExponent (cPeerParams c0)
    in case R.onAckReceived (recoveryContext c0) arrival lvl largest (R.decodeAckDelay scale delay) ranges
              (lostLifetime c0) (cSpaces c0) (cRecovery c0) of
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-13.1
    -- # An endpoint SHOULD treat receipt of an acknowledgment for a packet it
    -- # did not send as a connection error of type PROTOCOL_VIOLATION, if it
    -- # is able to detect the condition.
    Left _ -> Left (Fail protocolViolation (Just 0x02) "an ACK of a packet never sent")
    -- what the newly acknowledged and the late acknowledged carried acts
    -- alike; only the newly acknowledged are RTT samples (R E2)
    Right (R.AckOutcome newly late lost, sps, r)
      | let acked = newly ++ late
      -- = https://www.rfc-editor.org/rfc/rfc9001#section-6.2
      -- # An endpoint that receives an acknowledgment that is carried in a
      -- # packet protected with old keys where any acknowledged packet was
      -- # protected with newer keys MAY treat that as a connection error of
      -- # type KEY_UPDATE_ERROR.
      , Just g <- carrying, any (\p -> maybe False (> g) (S.sentKeyGen p)) acked ->
          Left (Fail keyUpdateError (Just 0x02) "an ACK under old keys of a packet under newer ones")
      | otherwise ->
          let acked = newly ++ late
              gen = K.writeGeneration (cKeys c)
              first = isNothing (cPhaseAcked c) && any (\p -> S.sentKeyGen p == Just gen) acked
              -- what was acknowledged first, so that a range both
              -- acknowledged and lost is not owed again
              (c1, outs) = streamsAcked lvl newly acked $ mtuAcked acked c0 { cSpaces = sps, cRecovery = r, cPhaseAcked = if first then Just (cNow c) else cPhaseAcked c }
          in Right (lostRecords lvl lost c1, outs)
  F.Crypto off d -> case S.cryptoReceived off d (spaceOf lvl c) of
    Left S.CryptoBufferExceeded -> Left (Fail cryptoBufferExceeded (Just 0x06) "CRYPTO past 16 KiB held")
    Left _ -> Left (Fail protocolViolation (Just 0x06) "CRYPTO past the end of a level TLS has left")
    Right (new, sp)
      -- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.3
      -- # To speed up handshake completion under these conditions, an endpoint
      -- # MAY, for a limited number of times per connection, send a packet
      -- # containing unacknowledged CRYPTO data earlier than the PTO expiry,
      -- # subject to the address validation limits in Section 8.1 of
      -- # [QUIC-TRANSPORT].  Doing so at most once for each connection is
      -- # adequate to quickly recover from a single packet loss.
      --
      -- A server, at the first Initial CRYPTO all of which it had already
      -- received: the oldest packet in flight at the Initial and at the
      -- Handshake level is owed again at once (taken, as a probe's
      -- content), within the allowance as anything sent (4b-ii).
      | B.null new, lvl == InitialSpace, cRole c == Server, not (cEarlyResent c), not (B.null d)
      , off + fromIntegral (B.length d) <= S.cryptoDelivered (spaceOf lvl c) ->
          Right (earlyResend (setSpace lvl sp c), [])
      | B.null new -> Right (setSpace lvl sp c, [])
      -- = https://www.rfc-editor.org/rfc/rfc9001#section-6
      -- # Endpoints MUST treat the
      -- # receipt of a TLS KeyUpdate message as a connection error of type
      -- # 0x010a, equivalent to a fatal TLS alert of unexpected_message; see
      -- # Section 4.8.
      --
      -- A server freed TLS at confirmation and sends no session
      -- tickets, so the only TLS message a client can send in 1-RTT is a
      -- KeyUpdate; a client keeps TLS, for the server's tickets (review C2).
      | lvl == ApplicationSpace && cTlsFreed c -> Left (Fail (cryptoError 0x0a) (Just 0x06) "TLS after the handshake")
      | otherwise -> Right (setSpace lvl sp c, [TlsProvide lvl new])
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.20
  -- # A
  -- # server MUST treat receipt of a HANDSHAKE_DONE frame as a connection
  -- # error of type PROTOCOL_VIOLATION.
  F.HandshakeDone
    | cRole c == Server -> Left (Fail protocolViolation (Just 0x1e) "HANDSHAKE_DONE from a client")
    | otherwise -> Right (c { cGotDone = True }, [])   -- confirmed after the packet
  F.NewToken t
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.7
    -- # A server MUST treat receipt
    -- # of a NEW_TOKEN frame as a connection error of type
    -- # PROTOCOL_VIOLATION.
    | cRole c == Server -> Left (Fail protocolViolation (Just 0x07) "NEW_TOKEN from a client")
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.7
    -- # A client MUST treat receipt
    -- # of a NEW_TOKEN frame with an empty Token field as a connection
    -- # error of type FRAME_ENCODING_ERROR.
    | B.null t -> Left (Fail frameEncodingError (Just 0x07) "an empty NEW_TOKEN")
    | otherwise -> Right (c, [])   -- kept by step 5
  F.ConnectionClose e ft why -> Left (PeerClosed (peerClose e ft why))
  F.Stream sid off d fin -> streamFrame 0x08 sid c >>= \(c', outs) -> freeing sid (streamData sid off d fin c' outs)
  F.ResetStream sid e size -> streamFrame 0x04 sid c >>= \(c', outs) -> freeing sid (streamReset sid e size c' outs)
  F.StreamDataBlocked sid _ -> streamFrame 0x15 sid c   -- validated, otherwise ignored (R5)
  F.MaxStreamData sid n -> streamFrame 0x11 sid c >>= \(c', outs) -> Right (maxStreamData sid n c', outs)
  F.StopSending sid e -> streamFrame 0x05 sid c >>= \(c', outs) ->
    let (c'', outs') = stopSendingReceived sid e c' in Right (c'', outs ++ outs')
  F.MaxData n -> Right (maxData n c, [])
  F.MaxStreams k n -> Right (maxStreams k n c)
  -- copied: the frame's are slices of the packet
  F.NewConnectionId n prior i t ->
    either (faulty 0x18) (\peers -> Right (run (peerIdsNow peers) c))
      (I.peerIssued n prior (ConnectionId (B.copy i)) (ResetToken (B.copy t)) (cPeerIds c))
  -- accepted for a PTO more, which packets sent before the retirement
  -- take to come
  F.RetireConnectionId n ->
    either (faulty 0x19) (\ours -> Right (askingForIds c { cOurIds = ours }))
      (I.peerRetired (addDuration (cNow c) (pto c)) cameTo n (cOurIds c))
  -- DATA_BLOCKED and STREAMS_BLOCKED ask nothing of us (R5);
  -- PATH_CHALLENGE and PATH_RESPONSE are 'packetOn''s, which knows
  -- where the packet came from
  _ -> Right (c, [])
  where faulty ty (I.Fault code why) = Left (Fail code (Just ty) why)

------------------------------------------------------------------------
-- Streams (step 3)

-- | A stream frame's stream, checked against the table of errors (R6)
-- and opened if it is the peer's and new (R14): the peer's streams up to
-- it, lowest first. Frames for our own streams not yet created are
-- STREAM_STATE_ERROR, and on our unidirectional streams, which only we
-- send on, STREAM, RESET_STREAM and STREAM_DATA_BLOCKED are too; on the
-- peer's unidirectional streams, which only it sends on, MAX_STREAM_DATA
-- and STOP_SENDING. Our created streams, held ones among them, are past
-- no limit of ours. The frame type names the frame in the close: 0x08 for every
-- STREAM frame (0x08-0x0f), since the decoder keeps no type octet, as
-- in ngtcp2.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # The receiving part of a stream initiated by a peer (types 1 and 3 for
-- # a client, or 0 and 2 for a server) is created when the first STREAM,
-- # STREAM_DATA_BLOCKED, or RESET_STREAM frame is received for that
-- # stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.11
-- # An endpoint MUST terminate a connection
-- # with an error of type STREAM_LIMIT_ERROR if a peer opens more streams
-- # than was permitted.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.6
-- # Endpoints MUST NOT exceed the limit set by their peer.  An endpoint
-- # that receives a frame with a stream ID exceeding the limit it has
-- # sent MUST treat this as a connection error of type
-- # STREAM_LIMIT_ERROR; see Section 11 for details on error handling.
--
-- Our own streams not yet created, and the send-only ones among them:
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.8
-- # An endpoint MUST terminate the connection with error
-- # STREAM_STATE_ERROR if it receives a STREAM frame for a locally
-- # initiated stream that has not yet been created, or for a send-only
-- # stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.4
-- # An endpoint that receives a RESET_STREAM frame for a send-only stream
-- # MUST terminate the connection with error STREAM_STATE_ERROR.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.13
-- # An endpoint that receives a STREAM_DATA_BLOCKED frame for a send-only
-- # stream MUST terminate the connection with error STREAM_STATE_ERROR.
--
-- Our streams not yet created, and the peer's unidirectional ones,
-- which are receive-only to us:
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.10
-- # Receiving a MAX_STREAM_DATA frame for a locally
-- # initiated stream that has not yet been created MUST be treated as a
-- # connection error of type STREAM_STATE_ERROR.  An endpoint that
-- # receives a MAX_STREAM_DATA frame for a receive-only stream MUST
-- # terminate the connection with error STREAM_STATE_ERROR.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.5
-- # Receiving a STOP_SENDING frame for a
-- # locally initiated stream that has not yet been created MUST be
-- # treated as a connection error of type STREAM_STATE_ERROR.  An
-- # endpoint that receives a STOP_SENDING frame for a receive-only stream
-- # MUST terminate the connection with error STREAM_STATE_ERROR.
--
-- The peer's bidirectional streams, opened by any of the five frames,
-- and those below the one named:
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # For bidirectional streams initiated by a peer, receipt of a
-- # MAX_STREAM_DATA or STOP_SENDING frame for the sending part of the
-- # stream also creates the receiving part.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-2.1
-- # A stream ID that is
-- # used out of order results in all streams of that type with lower-
-- # numbered stream IDs also being opened.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # Before a stream is created, all streams of the same type with lower-
-- # numbered stream IDs MUST be created.
streamFrame :: Word64 -> Word64 -> Conn -> Either Stop (Conn, [Output])
streamFrame ft sid c
  | ours, idx >= byKind (kindOf sid) (cOurNext c) = Left (Fail streamStateError (Just ft) "a frame for a stream of ours not yet opened")
  | ours, uni, ft == 0x08 || ft == 0x04 || ft == 0x15 = Left (Fail streamStateError (Just ft) "a receiving frame for our own unidirectional stream")
  | ours = Right (c, [])
  | uni, ft == 0x11 || ft == 0x05 = Left (Fail streamStateError (Just ft) "a sending frame for the peer's own unidirectional stream")
  | idx >= limit = Left (Fail streamLimitError (Just ft) "a stream past the limit")
  | idx < next = Right (c, [])   -- open, or freed (part 3c)
  | otherwise =
      let newIds = [ (idx' `shiftL` 2) + (sid .&. 3) | idx' <- [next .. idx] ]
          window = if uni then tpInitialMaxStreamDataUni params else tpInitialMaxStreamDataBidiRemote params
          streams = foldr (\s -> M.insert s (St.newRecv window)) (cStreams c) newIds
          -- a bidirectional stream's sending part, within the peer's
          -- limit for the streams it opens
          sendLimit = maybe 0 tpInitialMaxStreamDataBidiLocal (cPeerParams c)
          sends = if uni then cSends c else foldr (\s -> M.insert s (St.newSend sendLimit)) (cSends c) newIds
          peerNext = if uni then (fst (cPeerNext c), idx + 1) else (idx + 1, snd (cPeerNext c))
      in Right (c { cStreams = streams, cSends = sends, cPeerNext = peerNext }, map (StreamOpened . StreamId) newIds)
  where
    ours = ourStream c sid
    uni = St.isUnidirectional sid
    idx = St.streamIndex sid
    params = csParameters (cSettings c)
    -- the limit we have sent, not one owed and not yet sent
    limit = byKind (kindOf sid) (cPeerLimit c)
    next = if uni then snd (cPeerNext c) else fst (cPeerNext c)

-- | A STREAM frame's data, on an open stream of the peer's (a freed
-- one's is ignored).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # A receiver MUST close the connection with an error of type
-- # FLOW_CONTROL_ERROR if the sender violates the advertised connection
-- # or stream data limits; see Section 11 for details on error handling.
streamData :: Word64 -> Word64 -> ByteString -> Bool -> Conn -> [Output] -> Either Stop (Conn, [Output])
streamData sid off d fin c outs = case M.lookup sid (cStreams c) of
  Nothing -> Right (c, outs)
  Just r -> case St.recvData off d fin r of
    -- past a final size and the connection's window: the window's
    -- error, as the stream's is checked first (R6); an empty frame
    -- without a fin moves nothing (R7)
    Left St.FinalSize | not (B.null d && not fin), Left stop <- flowReceived 0x08 (beyond (off + fromIntegral (B.length d)) r) c -> Left stop
    Left e -> Left (recvFail 0x08 e)
    Right (got, r') -> do
      c' <- flowReceived 0x08 (St.gotNew got) c
      pieces <- piecesHeld 0x08 r r' c'
      let delivered = [ StreamData (StreamId sid) (St.gotData got) (St.gotFin got)
                      | not (B.null (St.gotData got)) || St.gotFin got ]
          -- a peer's unidirectional stream at its end: what was not
          -- consumed is credited at once, and the stream is terminal (R9)
          (ended, r'') = if St.isUnidirectional sid && St.gotFin got then St.recvStop r' else (0, r')
      Right (creditBack (St.gotCredit got + ended) (sizeKnown sid r'' pieces), outs ++ delivered)

-- | A stream's receiving part kept; once its final size is known, no
-- MAX_STREAM_DATA for it is owed any more (R8); once all its data has
-- arrived, no STOP_SENDING either.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.3
-- # The receiver only sends MAX_STREAM_DATA frames in the "Recv" state.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # However, once
-- # either all stream data or a RESET_STREAM frame has been received for
-- # the stream -- that is, the stream is in any state other than "Recv"
-- # or "Size Known" -- sending a STOP_SENDING frame is unnecessary.
sizeKnown :: Word64 -> St.Recv -> Conn -> Conn
sizeKnown sid r c = c
  { cStreams = M.insert sid r (cStreams c)
  , cStreamDataDue = if isJust (St.recvFinal r) then Set.delete sid (cStreamDataDue c) else cStreamDataDue c
  , cStopDue = if St.recvComplete r then M.delete sid (cStopDue c) else cStopDue c }

-- | A RESET_STREAM: its final size checked and charged to the
-- connection; the stream's credit back at once (R2); the application
-- told, unless everything was already delivered (R15). A STOP_SENDING
-- owed is owed no more (an ignored reset follows one taken, or the
-- delivery of everything, and neither leaves one owed).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.5
-- # The receiver MUST use the final size of the stream to
-- # account for all bytes sent on the stream in its connection-level flow
-- # controller.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # STOP_SENDING SHOULD only be sent for a stream that has not been reset
-- # by the peer.
streamReset :: Word64 -> Word64 -> Word64 -> Conn -> [Output] -> Either Stop (Conn, [Output])
streamReset sid e size c outs = case M.lookup sid (cStreams c) of
  Nothing -> Right (c, outs)
  Just r -> case St.recvReset size r of
    -- past a final size and the connection's window: the window's
    -- error (R6)
    Left St.FinalSize | Left stop <- flowReceived 0x04 (beyond size r) c -> Left stop
    Left err -> Left (recvFail 0x04 err)
    Right (St.ResetIgnored, r') -> Right (c { cStreams = M.insert sid r' (cStreams c) }, outs)
    Right (St.ResetTaken new credit, r') -> do
      c' <- flowReceived 0x04 new c
      let c'' = sizeKnown sid r' c' { cStreamPieces = cStreamPieces c' - St.recvPieces r
                                    , cStopDue = M.delete sid (cStopDue c') }
      Right (creditBack credit c'', outs ++ [StreamResetByPeer (StreamId sid) e])

-- | The stream ranges the newly acknowledged packets carried: each
-- stream's acknowledged prefix grows ('StreamAcknowledged'), what it
-- passes is freed, a part that is now done is told ('StreamFinished',
-- step 7, part 7b), and the streams waiting for room that now have some
-- are answered ('StreamWritable', R12). A RESET_STREAM acknowledged
-- takes its part to "Reset Recvd"; the other control frames need
-- nothing until step 4. Each stream reached is freed if it has ended
-- (3c); the records of a freed one are ignored.
streamsAcked :: Level -> [S.SentPacket] -> [S.SentPacket] -> Conn -> (Conn, [Output])
streamsAcked lvl newly acked c0 =
  let ranges = [ r | p <- acked, r <- S.sentCarried p ]
      (c1, freed) = foldl' one (c0, M.empty) ranges
      one (c, fr) carried = case carried of
        S.CarriedStream sid off len fin | Just s <- M.lookup sid (cSends c) ->
          let (n, s') = St.sendAcked off len fin s
          in if n == 0 then (c { cSends = M.insert sid s' (cSends c) }, fr)
             else (c { cSends = M.insert sid s' (cSends c), cHeld = cHeld c - n }, M.insertWith (+) sid n fr)
        S.CarriedReset sid | Just s <- M.lookup sid (cSends c) ->
          (c { cSends = M.insert sid (St.sendResetAcked s) (cSends c), cResetDue = Set.delete sid (cResetDue c) }, fr)
        -- one owed again since its packet was declared lost, and now
        -- acknowledged after all, is owed no more (step 4, part 4b)
        S.CarriedStopSending sid code | M.lookup sid (cStopDue c) == Just code -> (c { cStopDue = M.delete sid (cStopDue c) }, fr)
        S.CarriedMaxStreams sk n | n == byKind sk (cPeerLimit c) -> (c { cStreamsAgain = setKind sk False (cStreamsAgain c) }, fr)
        S.CarriedCrypto off len -> (c { cCrypto = M.adjust (snd . St.sendAcked off len False) lvl (cCrypto c) }, fr)
        S.CarriedHandshakeDone -> (c { cDoneAcked = True, cSendDone = False }, fr)
        S.CarriedNewId n -> (c { cOurIds = I.issueAcked n (cOurIds c) }, fr)
        S.CarriedRetireId n -> (c { cPeerIds = I.retireAcked n (cPeerIds c) }, fr)
        _ -> (c, fr)
      touched = Set.fromList ([ sid | S.CarriedStream sid _ _ _ <- ranges ] ++ [ sid | S.CarriedReset sid <- ranges ])
      -- before they are freed; an acknowledgement changes nothing of a part
      -- that was reset, so none of those becomes done here
      done c sid = maybe False St.sendDone (M.lookup sid (cSends c))
      finished = [ sid | sid <- Set.toAscList touched, done c1 sid, not (done c0 sid) ]
      (c2, writable) = answerWaiting (foldr freeIfEnded c1 (Set.toAscList touched))
      -- each outstanding number once, at the first newly acknowledged
      -- packet carrying it (R G7); not a late ACK of a packet declared
      -- lost, sent before a reuse of the number (Fable's review of
      -- 4b-ii, C1): its PING was owed again, and that one answers
      pinged = nub [ n | p <- newly, S.CarriedPing n <- S.sentCarried p, Set.member n (cPingsOut c0) ]
      c3 = c2 { cPingsOut = foldr Set.delete (cPingsOut c2) pinged, cPing = filter (`notElem` pinged) (cPing c2) }
  in (c3, [ StreamAcknowledged (StreamId sid) n | (sid, n) <- M.toAscList freed ]
         ++ map (StreamFinished . StreamId) finished ++ writable ++ map ProbeAcked pinged)

-- | A server's early resend on a duplicate Initial, once a connection
-- (RFC 9002 Section 6.2.3): the oldest packet in flight at the Initial
-- level and at the Handshake level taken, its CRYPTO owed again: the
-- first datagram rebuilt, the Handshake octets in the Initial's padding,
-- as ngtcp2 and haproxy (decided by the user after the survey, 2026-12-18:
-- the whole flight, neqo's and aioquic's, could use the allowance the
-- duplicate earned and the next probe needs; the rest follows the
-- client's ACK).
earlyResend :: Conn -> Conn
earlyResend c0 = foldl' resend c0 [InitialSpace, HandshakeSpace]
  where
    -- the once spent only on a resend (Fable's review of 4b-ii, C2)
    resend c lvl = case S.takeOldest maxBound (spaceOf lvl c) of
      Nothing -> c
      Just (p, sp) -> recordsAgain lvl [p] (setSpace lvl sp c { cEarlyResent = True })

-- | What packets declared lost carried, owed again from the state now,
-- not their octets (R13, as quiche and neqo): a stream's range or the
-- fin while the part is not reset, and not what has been acknowledged
-- since; CRYPTO likewise; RESET_STREAM until acknowledged; STOP_SENDING
-- while the receiving part has not had everything or the peer's reset
-- (RFC 9000 Section 3.5; never for a freed stream); MAX_DATA at the
-- newest limit if the lost one was the latest sent; MAX_STREAM_DATA
-- likewise, while the final size is unknown; the
-- newest MAX_STREAMS of a kind; a BLOCKED frame while still blocked at
-- the limit it carried, the latest sent; HANDSHAKE_DONE until acknowledged (step 4, part 4b).
-- A stream with a range owed again goes back into the schedule.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # Instead, the information that might be carried in frames is
-- # sent again in new frames as needed.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # The HANDSHAKE_DONE frame MUST be retransmitted until it is
-- # acknowledged.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # Cancellation of stream transmission, as carried in a RESET_STREAM
-- # frame, is sent until acknowledged or until all stream data is
-- # acknowledged by the peer
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # Like MAX_DATA, an updated value is sent when a packet
-- # containing the most recent MAX_STREAMS for a stream type frame is
-- # declared lost or when the limit is updated, with care taken to
-- # prevent the frame from being sent too often.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # An updated value is sent in a MAX_DATA frame if the packet
-- # containing the most recently sent MAX_DATA frame is declared lost
-- # or when the endpoint decides to update the limit.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # The current maximum stream data offset is sent in MAX_STREAM_DATA
-- # frames.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # Like MAX_DATA, an updated
-- # value is sent when the packet containing the most recent MAX_STREAM_DATA
-- # frame for a stream is lost or when the limit is updated, with care
-- # taken to prevent the frame from being sent too often.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # An endpoint SHOULD stop sending MAX_STREAM_DATA frames when the
-- # receiving part of the stream enters a "Size Known" or "Reset Recvd"
-- # state.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # Blocked signals are carried in DATA_BLOCKED, STREAM_DATA_BLOCKED, and
-- # STREAMS_BLOCKED frames.
lostRecords :: Level -> [S.SentPacket] -> Conn -> Conn
lostRecords lvl lost = recordsAgain lvl [ p | p <- lost, not (S.sentTaken p) ] . mtuLost lost

-- | The path MTU probes among packets acknowledged, late or not: a
-- larger size is the congestion controller's too, after what the ACK
-- did to the window at the old one. And the packets above 1200, which
-- say that the path has not shrunk: before the losses the same ACK
-- declares ('mtuLost').
mtuAcked :: [S.SentPacket] -> Conn -> Conn
mtuAcked every c
  | pmSize pm == pmSize (pMtu (cPath c)) = withMtu pm c
  | otherwise = (withMtu pm c) { cRecovery = R.onMtu (pmSize pm) (cRecovery c) }
  where acked = sinceInUse c every
        pm = foldl' (\m (pn, size) -> PM.probeAcked pn size m) large
               [ (S.sentNumber p, size) | p <- acked, S.CarriedMtuProbe size <- S.sentCarried p ]
        large = foldl' (flip PM.largeAcked) (pMtu (cPath c)) [ S.sentNumber p | p <- acked, S.sentSize p > PM.minDatagram ]

-- | The path MTU probe among packets that one event declared lost; and
-- the others in flight, whose sizes may say that the path has shrunk.
mtuLost :: [S.SentPacket] -> Conn -> Conn
mtuLost every c
  | PM.pmBursts pm >= PM.maxBursts = fallBack (withMtu pm c)
  | otherwise = withMtu pm c
  where lost = sinceInUse c every
        pm = PM.lossEvent [ (S.sentNumber p, S.sentSize p) | p <- lost, S.sentInFlight p, not (S.isMtuProbe p) ]
               (foldl' (flip PM.probeLost) (pMtu (cPath c)) [ S.sentNumber p | p <- lost, S.isMtuProbe p ])

-- | The packets sent since the path in use became it: those before went
-- another way, and say nothing of its size (part 5d-iii). Before a
-- first move, all of them.
sinceInUse :: Conn -> [S.SentPacket] -> [S.SentPacket]
sinceInUse c
  | pActiveFrom (cPath c) == 0 = id
  | otherwise = filter ((>= pActiveFrom (cPath c)) . S.sentNumber)

-- | The path has shrunk: datagrams of 1200 again, if they were larger,
-- and a new search later (docs/quic-design.md, "Plan: part 4e", P2). The
-- window stays: what was lost has had its response.
fallBack :: Conn -> Conn
fallBack c
  | pmSize (pMtu (cPath c)) <= PM.minDatagram = c
  | otherwise = (withMtu (PM.fall (cNow c) (mtuSizes c) (S.nextPacketNumber (spaceOf ApplicationSpace c)) (pMtu (cPath c))) c)
                  { cRecovery = R.onMtu PM.minDatagram (cRecovery c) }

withMtu :: PathMtu -> Conn -> Conn
withMtu pm = onPath (\p -> p { pMtu = pm })

-- | The sizes a search of the connection's path tries.
mtuSizes :: Conn -> [Int]
mtuSizes c = mtuSizesOf c (cPath c)

mtuSizesOf :: Conn -> Path -> [Int]
mtuSizesOf c p = PM.probeSizes (addrIP (pathRemote (pInfo p)))
               (maybe 0 tpMaxUdpPayloadSize (cPeerParams c)) (csMaxDatagram (cSettings c))

-- | The socket refused a datagram for its size. Its packets were never
-- sent: they leave the records and flight, and what they carried is owed
-- again; a packet with no record any more is passed over. The pacer's
-- tokens, the burst's room, the amplification count and the idle timer
-- keep what was spent. Then the size: one above the path's own, a
-- probe's, is given up; one within it is a path that has shrunk; and one
-- of 1200 or less is a path that cannot carry QUIC: it has failed, as
-- one that does not answer a validation has, and with no other to go
-- back to the connection closes. Of a path forgotten meanwhile, only the
-- packets matter.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.2
-- # If a QUIC endpoint determines that the PMTU between any pair of local
-- # and remote IP addresses cannot support the smallest allowed maximum
-- # datagram size of 1200 bytes, it MUST immediately cease sending QUIC
-- # packets, except for those in PMTU probes or those containing
-- # CONNECTION_CLOSE frames, on the affected path.  An endpoint MAY
-- # terminate the connection if an alternative path cannot be found.
sendFailed :: Time -> PathInfo -> [(Level, Word64)] -> Int -> S ()
sendFailed now info pkts size = do
  modify (\c -> foldl' unsent c pkts)
  c <- get
  let active = info == pInfo (cPath c)
  if | size > PM.minDatagram -> modify (overPath info cut . if active then shrunk else overPath info (fallen c))
     | active, not (any pHome (cOthers c)) -> closeUs noViablePath Nothing "a datagram of 1200 octets or less refused"
     | otherwise -> pathFailed info
  where
    unsent c (lvl, pn)
      | Just (p, sp) <- S.unrecord now pn (spaceOf lvl c) =
        let c' = setSpace lvl sp c
        in recordsAgain lvl [ p | not (S.sentTaken p) ] c' { cRecovery = R.onPacketUnsent (recoveryContext c') now (cSpaces c') (cRecovery c') }
      | otherwise = c
    shrunk c = if size <= pmSize (pMtu (cPath c)) then fallBack c else c
    fallen c p
      | size > pmSize (pMtu p) = p
      | otherwise = p { pMtu = PM.fall now (mtuSizesOf c p) (S.nextPacketNumber (spaceOf ApplicationSpace c)) (pMtu p) }
    cut p = p { pMtu = PM.refused size (pMtu p) }

-- | The handshake is confirmed, and the search for the path's datagram
-- size starts (Q12).
confirm :: Conn -> Conn
confirm c = (withMtu (PM.search (mtuSizes c) (S.nextPacketNumber (spaceOf ApplicationSpace c)) (pMtu (cPath c))) c)
  { cState = Confirmed, cConfirmedAt = Just (cNow c) }

-- | What packets carried, owed again from the state now, as
-- 'lostRecords' has it: for a lost packet, a probe's content and the
-- early resend (4b-ii). A 'Probe''s PING is owed again while its number
-- is outstanding.
recordsAgain :: Level -> [S.SentPacket] -> Conn -> Conn
recordsAgain lvl ps c0 = foldl' (flip again) c0 [ k | p <- ps, k <- S.sentCarried p ]
  where
    again k c = case k of
      S.CarriedCrypto off len -> c { cCrypto = M.adjust (St.sendLost off len False) lvl (cCrypto c) }
      S.CarriedStream sid off len fin | Just s <- M.lookup sid (cSends c) ->
        let s' = St.sendLost off len fin s
        in c { cSends = M.insert sid s' (cSends c)
             , cSchedule = if St.sendResending s' && not (heldBack c sid) then Sch.insert sid (St.sendPriority s') (cSchedule c) else cSchedule c }
      S.CarriedReset sid | Just s <- M.lookup sid (cSends c), not (St.sendResetRecvd s) -> c { cResetDue = Set.insert sid (cResetDue c) }
      S.CarriedStopSending sid code | Just r <- M.lookup sid (cStreams c), not (St.recvResetByPeer r), not (St.recvComplete r) ->
        c { cStopDue = M.insert sid code (cStopDue c) }
      S.CarriedMaxData v | v == cFlowAdvertised c -> c { cMaxDataDue = True }
      S.CarriedMaxStreamData sid v | Just r <- M.lookup sid (cStreams c), isNothing (St.recvFinal r), v == St.recvAdvertised r ->
        c { cStreamDataDue = Set.insert sid (cStreamDataDue c) }
      S.CarriedMaxStreams sk n | n == byKind sk (cPeerLimit c) -> c { cStreamsAgain = setKind sk True (cStreamsAgain c) }
      S.CarriedDataBlocked v | v == cSendLimit c, cDataBlockedAt c == Just v -> c { cDataBlockedAt = Nothing }
      S.CarriedStreamDataBlocked sid v | Just s <- M.lookup sid (cSends c), St.sendStillBlocked s, St.sendPeerLimit s == v ->
        c { cStreamBlockedDue = Set.insert sid (cStreamBlockedDue c) }
      S.CarriedStreamsBlocked sk v | v == byKind sk (cOurLimit c), byKind sk (cStreamsBlockedAt c) == Just v, byKind sk (cOurNext c) > v ->
        c { cStreamsBlockedAt = setKind sk Nothing (cStreamsBlockedAt c) }
      S.CarriedHandshakeDone | not (cDoneAcked c) -> c { cSendDone = True }
      S.CarriedNewId n -> c { cOurIds = I.issueLost n (cOurIds c) }
      S.CarriedRetireId n -> c { cPeerIds = I.retireLost n (cPeerIds c) }
      S.CarriedPing n | Set.member n (cPingsOut c), n `notElem` cPing c -> c { cPing = cPing c ++ [n] }
      _ -> c

-- | The 'Probe' PINGs in a space's packets owed again, as their packets
-- are forgotten: a level discarded, a client's Initial after a Retry.
pingsAgain :: S.Space -> Conn -> Conn
pingsAgain sp c = foldl' again c [ n | p <- S.sentPackets sp, S.CarriedPing n <- S.sentCarried p ]
  where
    again c' n | Set.member n (cPingsOut c'), n `notElem` cPing c' = c' { cPing = cPing c' ++ [n] }
               | otherwise = c'

-- | The streams waiting for room that now have some, answered
-- ('StreamWritable', R12) and no longer waiting: after acknowledgements,
-- and when a reset stream's held data leaves the room. Never after a
-- raise of the peer's limits: the room is ours, not the peer's (F15).
answerWaiting :: Conn -> (Conn, [Output])
answerWaiting c =
  let ready = [ sid | sid <- Set.toAscList (cWaiting c), roomOf sid c > 0 ]
      c' = c { cWaiting = foldr Set.delete (cWaiting c) ready }
  in (c', [ StreamWritable (StreamId sid) (roomOf sid c') | sid <- ready ])

-- | The peer's MAX_STREAM_DATA for our sending part (a freed one's
-- ignored): a larger limit (one not larger ignored, 'St.sendRaiseLimit').
-- A stream its own limit had stopped goes back into the schedule at its
-- own priority, unless held (7a, F1). The raise always reaches past
-- 'sendNext', which the limit never trails, so the stream is no longer
-- blocked: an owed STREAM_DATA_BLOCKED for the old limit is dropped. On
-- a reset or done part it changes nothing that is sent.
maxStreamData :: Word64 -> Word64 -> Conn -> Conn
maxStreamData sid n c = case M.lookup sid (cSends c) of
  Just s | St.sendPeerLimit s' > St.sendPeerLimit s ->
    c { cSends = M.insert sid s' (cSends c)
      , cSchedule = if St.sendWants s' && not (St.sendWants s) && not (heldBack c sid)
                      then Sch.insert sid (St.sendPriority s) (cSchedule c) else cSchedule c
      , cStreamBlockedDue = Set.delete sid (cStreamBlockedDue c) }
    where s' = St.sendRaiseLimit n s
  _ -> c

-- | The peer's MAX_DATA: a larger limit. Streams the connection's
-- credit stopped kept their place in the schedule, so nothing more.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # A sender MUST ignore any MAX_STREAM_DATA or MAX_DATA frames that do
-- # not increase flow control limits.
maxData :: Word64 -> Conn -> Conn
maxData n c = c { cSendLimit = max n (cSendLimit c) }

-- | The peer's MAX_STREAMS: a larger limit for the kind, told to the
-- application ('PeerStreamLimit', R3); the streams of ours it admits go
-- into the schedule if they have something to send, and their owed
-- frames become sendable (F1). One not larger: ignored, and not told.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.11
-- # MAX_STREAMS frames that do not increase the stream limit MUST be
-- # ignored.
maxStreams :: StreamKind -> Word64 -> Conn -> (Conn, [Output])
maxStreams k n c
  | n <= old = (c, [])
  | otherwise =
      let admitted = [ ourId c k i | i <- takeWhile (< min n (byKind k (cOurNext c))) [old ..] ]
          admit sc sid = case M.lookup sid (cSends c) of
            Just s | St.sendWants s -> Sch.insert sid (St.sendPriority s) sc
            _ -> sc
      in ( c { cOurLimit = setKind k n (cOurLimit c), cSchedule = foldl' admit (cSchedule c) admitted }
         , [PeerStreamLimit k n] )
  where old = byKind k (cOurLimit c)

-- | The peer's STOP_SENDING for our sending part (R4): while it is
-- Ready, Send or Data Sent (not reset, not done), reset at once with the
-- frame's code ('resetPart'), the application told once
-- ('StreamStopSending', which also answers a send waiting for room).
-- In Data Sent the MAY to defer is not taken (open question 1). A reset
-- or done part, or a freed one: ignored.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # An endpoint that receives a STOP_SENDING frame
-- # MUST send a RESET_STREAM frame if the stream is in the "Ready" or
-- # "Send" state.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # An endpoint SHOULD copy the error code from the STOP_SENDING frame to
-- # the RESET_STREAM frame it sends, but it can use any application error
-- # code.
stopSendingReceived :: Word64 -> Word64 -> Conn -> (Conn, [Output])
stopSendingReceived sid e c = case M.lookup sid (cSends c) of
  Just s | isNothing (St.sendResetCode s), not (St.sendDone s) ->
    let (c', outs) = resetPart (St.sendStop e) sid s c
    in (c', StreamStopSending (StreamId sid) e : outs)
  _ -> (c, [])

recvFail :: Word64 -> St.RecvError -> Stop
recvFail ft e = case e of
  St.FlowControl -> Fail flowControlError (Just ft) "past the stream's data limit"
  St.FinalSize -> Fail finalSizeError (Just ft) "the final size changed, or data at or past it"

-- | Data counted toward the connection's limit: the sum of the largest
-- received offsets.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.9
-- # An endpoint MUST terminate a connection with an error of type
-- # FLOW_CONTROL_ERROR if it receives more data than the maximum data
-- # value that it has sent.
--
-- Against the MAX_DATA sent, not one raised since and still to go: the
-- peer's RESET_STREAM, or a unidirectional stream's end, gives credit
-- back in the middle of a packet, and the frames after it in the packet
-- were sent under the old limit (part 3d-ii, against ngtcp2).
--
-- | How far an end moves the stream's largest offset received.
beyond :: Word64 -> St.Recv -> Word64
beyond end r = end - min end (St.recvHighest r)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # A receiver MUST close the connection with an error of type
-- # FLOW_CONTROL_ERROR if the sender violates the advertised connection
-- # or stream data limits; see Section 11 for details on error handling.
flowReceived :: Word64 -> Word64 -> Conn -> Either Stop Conn
flowReceived ft new c
  | total > cFlowAdvertised c = Left (Fail flowControlError (Just ft) "past the connection's data limit")
  | otherwise = Right c { cFlowReceived = total }
  where total = cFlowReceived c + new

-- | Q9's caps on pieces held out of order: 1024 a stream, 4096 a
-- connection (R17), else INTERNAL_ERROR: fragmenting within the window
-- breaks no rule, so the close says we could not go on.
piecesHeld :: Word64 -> St.Recv -> St.Recv -> Conn -> Either Stop Conn
piecesHeld ft before after c
  | St.recvPieces after > maxStreamPieces = Left (Fail internalError (Just ft) "too many pieces held on a stream")
  | total > maxConnPieces = Left (Fail internalError (Just ft) "too many pieces held on the connection")
  | otherwise = Right c { cStreamPieces = total }
  where total = cStreamPieces c - St.recvPieces before + St.recvPieces after

maxStreamPieces, maxConnPieces :: Int
maxStreamPieces = 1024
maxConnPieces = 4096

-- | Connection credit given back: a raised MAX_DATA once the credit not
-- yet given back reaches half the window (Q13, D6).
creditBack :: Word64 -> Conn -> Conn
creditBack n c
  | n == 0 = c
  | credited + window - cFlowLimit c >= window `div` 2 =
      c { cFlowCredited = credited, cFlowLimit = credited + window, cMaxDataDue = True }
  | otherwise = c { cFlowCredited = credited }
  where
    credited = cFlowCredited c + n
    window = tpInitialMaxData (csParameters (cSettings c))

-- | A client confirms on HANDSHAKE_DONE (RFC 9001 Section 4.1.2), and
-- discards its Handshake keys then.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.2
-- # An endpoint MUST discard its Handshake keys when the TLS handshake is
-- # confirmed (Section 4.1.2).
confirmIfDone :: S ()
confirmIfDone = do
  c <- get
  when (cRole c == Client && cGotDone c && cState c == Complete) $ do
    modify confirm
    discardLevel HandshakeSpace   -- the client's, at confirmation

------------------------------------------------------------------------
-- TLS

tlsEvent :: TlsEvent -> S ()
tlsEvent ev = do
  c <- get
  if cState c >= Closing then case ev of
    -- keys that came with what closed the connection, or after it, are
    -- not wanted, and no one else would give them back (found by the
    -- hostile client)
    TlsKeys _ _ k -> emit (KeysDiscard k)
    _ -> pure ()
   else case ev of
    TlsSend lvl d -> modify $ \c' -> c' { cCrypto = M.adjust (St.sendAppend [d] False) lvl (cCrypto c') }
    TlsKeys lvl dir k -> do
      let (keys', actions) = (if dir == Read then K.installRead else K.installWrite) lvl k (cKeys c)
      modify (\c' -> c' { cKeys = keys' })
      mapM_ keyAction actions
      -- a level's CRYPTO closes when TLS reads from the next level, not
      -- when it writes there (review E2)
      when (dir == Read) $ forM_ (below lvl) $ \lower ->
        unless (lower `elem` cDiscarded c) $
          case S.cryptoClose (spaceOf lower c) of
            Left _ -> closeUs protocolViolation (Just 0x06) "CRYPTO left unread when TLS moved on"
            Right sp -> modify (setSpace lower sp)
    -- TLS completes once: a second would set a confirmed client back to
    -- Complete (step 2 part 3.3 review G2)
    TlsDone alpn raw -> unless (cTlsDone c) (handshakeDone alpn raw)
    -- what TLS refuses came in CRYPTO frames (part 4 review E2)
    TlsAlert a -> closeUs (cryptoError a) (Just 0x06) "TLS alert"
    TlsFailed -> closeUs (cryptoError 0x28) (Just 0x06) "TLS failed"
  where
    below lvl = case lvl of
      HandshakeSpace -> [InitialSpace]
      ApplicationSpace -> [HandshakeSpace]
      InitialSpace -> []

-- | TLS has completed: the ALPN and the peer's parameters checked; a
-- server confirms (RFC 9001 Section 4.1.2), a client waits for
-- HANDSHAKE_DONE.
handshakeDone :: ByteString -> ByteString -> S ()
handshakeDone alpn raw = do
  c <- get
  let peerRole = if cRole c == Server then Client else Server
      ConnectionId peer = pPeerId (cPath c)
      ConnectionId original = cOriginalDcid c
      ids = ConnectionIds
        { cidPeerInitialSource = peer
        , cidOriginalDestination = if cRole c == Client then Just original else Nothing
        , cidRetrySource = if cRole c == Client then fmap (\(ConnectionId r) -> r) (cRetryScid c) else Nothing }
  if
    -- = https://www.rfc-editor.org/rfc/rfc9001#section-8.1
    -- # When using ALPN, endpoints MUST immediately close a connection (see
    -- # Section 10.2 of [QUIC-TRANSPORT]) with a no_application_protocol TLS
    -- # alert (QUIC error code 0x0178; see Section 4.8) if an application
    -- # protocol is not negotiated.
    | alpn `notElem` csAlpn (cSettings c) -> closeUs (cryptoError 120) (Just 0x06) "no application protocol"
    | otherwise -> case decodeTransportParameters peerRole raw >>= \tp -> tp <$ checkConnectionIds peerRole ids tp of
        Left (TransportParameterError why) -> closeUs transportParameterError (Just 0x06) why
        Right tp -> do
          modify (\c' -> c' { cPeerParams = Just tp, cTlsDone = True, cState = Complete
                            , cSendLimit = tpInitialMaxData tp
                            , cOurLimit = (tpInitialMaxStreamsBidi tp, tpInitialMaxStreamsUni tp) })
          -- how many streams the application may open (R3)
          emit (PeerStreamLimit Bidirectional (tpInitialMaxStreamsBidi tp))
          emit (PeerStreamLimit Unidirectional (tpInitialMaxStreamsUni tp))
          -- the IDs each side has, and those we give the peer (part 5a)
          let peers = I.newPeers (tpActiveConnectionIdLimit (csParameters (cSettings c))) (pPeerId (cPath c))
                        (ResetToken <$> tpStatelessResetToken tp) (I.preferredId <$> tpPreferredAddress tp)
          modify (\c' -> c' { cPeerIds = peers, cOurIds = I.wantUpTo (tpActiveConnectionIdLimit tp) (cOurIds c') })
          forM_ (snd =<< I.peerId 0 peers) $ \t -> emit (ToEndpoint (PeerToken (pInfo (cPath c)) t True))
          askForIds
          when (cRole c == Server) $ do
            modify (\c' -> (confirm c') { cTlsFreed = True, cSendDone = True })
            -- the Handshake ACK of the client's Finished goes with the
            -- keys: HANDSHAKE_DONE says the same (the survey, decided
            -- 2026-12-03)
            discardLevel HandshakeSpace
            emit HandshakeConfirmed
            emit (ToEndpoint HandshakeCompleted)

-- | The endpoint asked for the IDs the peer is short of ('I.ask').
askForIds :: S ()
askForIds = S $ \c -> let (c', outs) = askingForIds c in ((), c', (outs ++))

askingForIds :: Conn -> (Conn, [Output])
askingForIds c = case I.ask (cOurIds c) of
  (0, _) -> (c, [])
  (n, ours) -> (c { cOurIds = ours }, [ToEndpoint (WantIds n)])

-- | The peer's IDs after a frame. A path whose ID was retired has none,
-- and the endpoint is told to look for that one's token no more; which
-- path takes another is decided after the packet's last frame, when it is
-- known where the peer is ('packetOn').
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # An endpoint MUST NOT check for any stateless reset tokens associated
-- # with connection IDs it has not used or for connection IDs that have
-- # been retired.
peerIdsNow :: Peers -> S ()
peerIdsNow peers = do
  c <- get
  let gone p = maybe False (\n -> isNothing (I.peerId n peers)) (pNumber p)
      bare p = if gone p then p { pNumber = Nothing } else p
  modify (\c' -> c' { cPeerIds = peers, cPath = bare (cPath c'), cOthers = map bare (cOthers c') })
  forM_ (paths c) $ \p -> when (gone p) $ untold (cPeerIds c) p
  when (gone (cPath c)) rearmed

-- | Buffered 1-RTT packets go back through the shell once they can be
-- opened.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-5.7
-- # Even if it has 1-RTT secrets, a client MUST NOT
-- # process incoming 1-RTT protected packets before the TLS handshake is
-- # complete.
replayIfReady :: S ()
replayIfReady = do
  c <- get
  when (cState c `elem` [Complete, Confirmed] && not (null (cBuffered c))
        && K.maskKey ApplicationSpace (cKeys c) /= Nothing) $ do
    modify (\c' -> c' { cBuffered = [] })
    emit (Replay (reverse (cBuffered c)))

------------------------------------------------------------------------
-- Retry, at a client

retry :: ConnectionId -> ByteString -> S ()
retry scid token = do
  c <- get
  if
    | cRole c == Server -> emit (Dropped RetryDiscarded)
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.2
    -- # A client MUST accept and process at most one Retry packet for each
    -- # connection attempt.  After the client has received and processed an
    -- # Initial or Retry packet from the server, it MUST discard any
    -- # subsequent Retry packets that it receives.
    | cRetrySeen c || cPeerKnown c -> emit (Dropped RetryDiscarded)
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.2
    -- # A client
    -- # MUST discard a Retry packet with a zero-length Retry Token field.
    | B.null token -> emit (Dropped RetryDiscarded)
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.1
    -- # A client MUST
    -- # discard a Retry packet that contains a Source Connection ID field
    -- # that is identical to the Destination Connection ID field of its
    -- # Initial packet.
    | scid == pPeerId (cPath c) -> emit (Dropped RetryDiscarded)
    | otherwise -> do
        -- the old Initial keys freed, new ones from the Retry's ID; the
        -- same ClientHello again from offset 0, the packet numbers kept
        --
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.3
        -- # A client MUST NOT reset the packet number for any packet number space
        -- # after processing a Retry packet.
        --
        -- Loss recovery starts again (step 4, part 4a-ii): the Initial
        -- packets' records forgotten, the timer and PTO count reset, and
        -- the round trip from the first Initial to the Retry in place of
        -- the initial RTT: A.4 again with it, not a sample, so min_rtt
        -- and the first sample stay unset (decided by the user, R E1).
        --
        -- = https://www.rfc-editor.org/rfc/rfc9002#section-6.3
        -- # Clients that receive a Retry packet reset congestion control and loss
        -- # recovery state, including resetting any pending timers.
        --
        -- = https://www.rfc-editor.org/rfc/rfc9002#section-6.3
        -- # The client MAY compute an RTT estimate to the server as the time
        -- # period from when the first Initial packet was sent to when a Retry or
        -- # a Version Negotiation packet is received.  The client MAY use this
        -- # value in place of its default for the initial RTT estimate.
        let (keys', actions) = K.discardLevel InitialSpace (cKeys c)
            initial = spaceOf InitialSpace c
            -- nothing of the Initial space is acknowledged or lost before
            -- a Retry (one after a server's packet is dropped)
            sentTimes = map S.sentAt (S.sentUpTo maxBound initial)
            rtt = case sentTimes of
              [] -> csInitialRtt (cSettings c)
              ts -> max R.retryRttFloor (since (cNow c) (minimum ts))
        modify $ \c' -> (onPath (\p -> p { pPeerId = scid }) c')
          { cKeys = keys', cRetryScid = Just scid, cToken = token, cRetrySeen = True
          , cSpaces = S.withSpace InitialSpace (S.forgetSent (spaceOf InitialSpace c')) (cSpaces c')
          , cCrypto = M.adjust St.sendRestart InitialSpace (cCrypto c')
          , cRecovery = R.newRecovery rtt (congestionFor (cSettings c')), cProbes = 0, cProbeSpaces = [] }
        modify (pingsAgain initial)
        mapM_ keyAction actions
        emit (InitialKeys scid)

------------------------------------------------------------------------
-- Paths: validation and migration (step 5, part 5d-iii)

-- | The paths a connection has at most, as quic-go and quiche have a
-- few: the one in use, the one to go back to, and two.
maxPaths :: Int
maxPaths = 4

-- | Every path, the one in use first, then the one a failed move goes
-- back to, then the one the peer has moved to: the order in which they
-- take the peer's IDs.
paths :: Conn -> [Path]
paths c = case cOthers c of
  [] -> [cPath c]
  others -> cPath c : sortOn rank others
  where rank p | pHome p = 0 :: Int
               | Just (pInfo p) == cMoving c = 1
               | otherwise = 2

pathAt :: PathInfo -> Conn -> Maybe Path
pathAt info c
  | info == pInfo (cPath c) = Just (cPath c)
  | otherwise = find ((== info) . pInfo) (cOthers c)

-- | One path changed, if there is one there.
overPath :: PathInfo -> (Path -> Path) -> Conn -> Conn
overPath info f c = let (active, others) = pathsOver info f c in c { cPath = active, cOthers = others }

pathsOver :: PathInfo -> (Path -> Path) -> Conn -> (Path, [Path])
pathsOver info f c
  | info == pInfo (cPath c) = (f (cPath c), cOthers c)
  | otherwise = (cPath c, foldr (\p ps -> let p' = if pInfo p == info then f p else p in p' `seq` (p' : ps)) [] (cOthers c))

-- | Nothing of the paths but the one in use, as the connection closes:
-- the close goes there alone. The endpoint is not told of the others'
-- tokens: it drops them all at the connection's end, three PTOs later,
-- and until then a reset for one finds no path.
onePath :: Conn -> Conn
onePath c = (onPath (\p -> p { pValidation = Nothing, pOwes = Nothing }) c) { cOthers = [], cAside = Nothing, cMoving = Nothing }

-- | The reset token of the peer's ID a path uses.
tokenOf :: Peers -> Path -> Maybe ResetToken
tokenOf peers p = pNumber p >>= \n -> I.peerId n peers >>= snd

-- | The endpoint told to look for a path's token no more.
untold :: Peers -> Path -> S ()
untold peers p = forM_ (tokenOf peers p) $ \t -> emit (ToEndpoint (PeerToken (pInfo p) t False))

-- | The timer of a validation: the larger of the PTO and that of a path
-- of which nothing is known, both with the peer's max_ack_delay.
validationWait :: Conn -> Duration
validationWait c =
  let Duration initial = csInitialRtt (cSettings c)
      Duration delay = peerMaxAckDelay c
  in max (R.ptoPeriod (peerMaxAckDelay c) (cRecovery c)) (Duration (3 * initial + delay))

-- | What a 1-RTT packet, processed and no duplicate, means to the path it
-- came by. A client has one path, and owes a response there; a server
-- makes a path of a new address, probed or moved to, and follows a peer
-- that has moved.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.1
-- # PATH_CHALLENGE, PATH_RESPONSE, NEW_CONNECTION_ID, and PADDING frames
-- # are "probing frames", and all other frames are "non-probing frames".
-- # A packet containing only probing frames is a "probing packet", and a
-- # packet containing any other frame is a "non-probing packet".
packetOn :: PathInfo -> Opening -> [Frame] -> S ()
packetOn info op frames = do
  c0 <- get
  when (cRole c0 == Server && isNothing (pathAt info c0)) $ makePath info op
  unlessClosing $ do -- as 'makePath' may have
    -- all in one change: nearly every 1-RTT packet comes this way
    --
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3
    -- # An endpoint only changes the address to which it sends packets in
    -- # response to the highest-numbered non-probing packet.
    modify $ \c ->
      let (active, others) = pathsOver info (\p -> p { pOurSeq = opOurSequence op, pUsedAt = cNow c, pOwes = owes p }) c
          newest = cRole c == Server && maybe True (< opNumber op) (cNonProbing c) && not (all probing frames)
      in c { cPath = active, cOthers = others
           , cNonProbing = if newest then Just (opNumber op) else cNonProbing c
           , cMoving = if | not newest -> cMoving c
                          | info == pInfo active -> Nothing
                          | otherwise -> Just info }
    forM_ [ d | F.PathResponse d <- frames ] answered
    -- an address that had stopped answering is heard from: its challenges
    -- come out of its budget again
    heard <- get
    forM_ (pValidation =<< pathAt info heard) $ \v -> when (PV.isLost v) $ do
      modify (overPath info (\p -> p { pValidation = Just $! PV.again (cNow heard) (validationWait heard) v }))
      when (info == pInfo (cPath heard)) rearmed
    claims
    c2 <- get
    forM_ (cMoving c2) $ \to -> when (isJust (pNumber =<< pathAt to c2)) $ switchTo to >> claims
  where
    -- the newest challenge alone: a peer that sends more has given up the
    -- others, or will ask again. Copied now: it may wait long, and is a
    -- slice of the packet.
    owes p = case [ d | F.PathChallenge d <- frames ] of
      [] -> pOwes p
      asked -> Just $! B.copy (last asked)
    probing f = case f of
      F.PathChallenge _ -> True
      F.PathResponse _ -> True
      F.NewConnectionId {} -> True
      F.Padding _ -> True
      _ -> False

-- | A path made of an address, the octets of the datagram that came from
-- it counted. With no room, the one longest unused goes, but not the one
-- to go back to nor the one the peer has moved to; and one being
-- validated, or owed a response, only if every other is too. One always
-- goes: a peer that has moved is followed, whoever holds the places.
makePath :: PathInfo -> Opening -> S ()
makePath info op = do
  c <- get
  when (length (cOthers c) >= maxPaths - 1) $
    case [ p | p <- cOthers c, not (pHome p), Just (pInfo p) /= cMoving c ] of
      [] -> pure ()
      ps -> dropPath (pInfo (minimumBy (comparing (\p -> (isJust (pValidation p) || isJust (pOwes p), pUsedAt p))) ps))
  unlessClosing $ do -- giving a path up may close the connection ('dropPath')
    modify $ \c' -> c'
      { cOthers = (newPath info (pPeerId (cPath c')) (opOurSequence op) (cNow c'))
                    { pReceived = maybe 0 (\(from, n) -> if from == info then n else 0) (cAside c') } : cOthers c'
      , cAside = Nothing }
    emit (PathNew info)

-- | The paths with something to send and none of the peer's IDs each take
-- one, while there are any. A path at which our same ID is used as at
-- another shares the other's: the peer did not move, its NAT did; but not
-- one taken over from a failed path ('pathFailed'), unless the peer moves
-- there. Any
-- other needs an ID not used yet, and without one waits for the peer to
-- issue it. The address the peer has moved to comes first: a packet that
-- moves may also retire the ID in use and bring one new, and given to the
-- address left, nothing would tell the peer that another is needed. For
-- the same reason a validation takes one when a challenge is to be sent,
-- not while it waits for an answer or for octets from the address: an ID
-- that nothing was sent to is there for the address the peer moves to
-- next. The address in use needs
-- none as such once the peer has moved and can be followed; the challenge
-- it is then owed ('switchTo') may take one.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.5
-- # Due to network changes outside
-- # the control of its peer, an endpoint might receive packets from a new
-- # source address with the same Destination Connection ID field value,
-- # in which case it MAY continue to use the current connection ID with
-- # the new remote address while still sending from the same local
-- # address.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3
-- # If the recipient has no unused
-- # connection IDs from the peer, it will not be able to send anything on
-- # the new path until the peer provides one; see Section 9.5.
claims :: S ()
claims = do
  c0 <- get
  when (isNothing (pNumber (cPath c0)) || any (isNothing . pNumber) (cOthers c0)) $ forM_ (sortOn (\p -> Just (pInfo p) /= cMoving c0) (paths c0)) $ \p -> do
    c <- get
    let followed = isJust (pNumber =<< (`pathAt` c) =<< cMoving c)
        inUse = pInfo p == pInfo (cPath c) && not followed
    when (isNothing (pNumber p) && (inUse || isJust (pOwes p) || maybe False (asks c p) (pValidation p) || cMoving c == Just (pInfo p))) $ do
      let shared = listToMaybe [ n | q <- paths c, pOurSeq q == pOurSeq p, not (pTaken q) || cMoving c == Just (pInfo p), pathLocal (pInfo q) == pathLocal (pInfo p), Just n <- [pNumber q] ]
          number = shared <|> I.spare (mapMaybe pNumber (paths c)) (cPeerIds c)
      forM_ number (takes (pInfo p))
  where
    asks c p v = PV.due v > 0 && budget c p >= aloneSize c p (encodeFrame (F.PathChallenge (B.replicate 8 0)))

-- | A path sends to the peer's ID of a number from now on.
takes :: PathInfo -> Word64 -> S ()
takes info n = do
  c <- get
  forM_ (I.peerId n (cPeerIds c)) $ \(i, token) -> do
    -- a spin bit of the ID's own (Section 17.4: "chosen independently
    -- for each connection ID"); the old one's without entropy
    let (spin, rest) = maybe (pSpin (cPath c), cEntropy c) (\(w, bs) -> (odd w, bs)) (B.uncons (cEntropy c))
    modify (\c' -> (overPath info (\q -> q { pNumber = Just n, pTaken = False, pPeerId = i, pSpin = spin }) c') { cEntropy = rest })
    forM_ token $ \t -> emit (ToEndpoint (PeerToken info t True))
    when (info == pInfo (cPath c)) rearmed

-- | Loss recovery's timer set again: what the path in use may send has
-- changed, and a PTO may have waited for that, or must now.
rearmed :: S ()
rearmed = modify (\c -> c { cRecovery = R.onPacketUnsent (recoveryContext c) (cNow c) (cSpaces c) (cRecovery c) })

-- | Everything goes to another path from now on. It and the one left are
-- both challenged, whether validated before or not; to one that is,
-- data goes at once.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3
-- # If the recipient permits the migration, it MUST send subsequent
-- # packets to the new peer address and MUST initiate path validation
-- # (Section 8.2) to verify the peer's ownership of the address if
-- # validation is not already underway.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3.3
-- # In response to an apparent migration, endpoints MUST validate the
-- # previously active path using a PATH_CHALLENGE frame.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3
-- # In particular, if an endpoint
-- # returns to a previously validated path after detecting some form of
-- # spurious migration, skipping address validation and restoring loss
-- # detection and congestion state can reduce the performance impact of
-- # the attack.
switchTo :: PathInfo -> S ()
switchTo info = do
  c <- get
  forM_ (find ((== info) . pInfo) (cOthers c)) $ \to -> do
    let now = cNow c
        from = cPath c
        challenge p = case pValidation p of
          Just v | PV.isLost v -> p { pValidation = Just $! PV.again now (validationWait c) v }
                 | otherwise -> p
          Nothing -> p { pValidation = Just $! PV.start now (validationWait c) }
        moved = c { cPath = challenge to { pActiveFrom = S.nextPacketNumber (spaceOf ApplicationSpace c) }
                  -- its probe out will be judged by nobody
                  , cOthers = challenge from { pMtu = (pMtu from) { pmOut = Nothing } } : filter ((/= info) . pInfo) (cOthers c)
                  , cMoving = Nothing
                  -- the PTO's count starts again there, and its timer
                  , cProbes = 0, cProbeSpaces = [] }
        recovery = moving (recoveryContext moved) from to (cSettings c) now (cSpaces c) (cRecovery c)
    modify (const (keepContexts (onPath (\p -> p { pContext = R.contextInUse recovery }) moved { cRecovery = recovery })))
    emit (PathActive info)

-- | Loss recovery as the path in use changes: the window and the RTT go
-- with a peer whose port alone changed; those of a path used before are
-- restored; any other address starts anew.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.4
-- # On confirming a peer's ownership of its new address, an endpoint MUST
-- # immediately reset the congestion controller and round-trip time
-- # estimator for the new path to initial values (see Appendices A.3 and
-- # B.3 of [QUIC-RECOVERY]) unless the only change in the peer's address
-- # is its port number.
--
-- Reset on moving, before the address is confirmed: what an unconfirmed
-- one is sent must not count for the old path either.
moving :: R.Context -> Path -> Path -> ConnSettings -> Time -> Spaces -> R.Recovery -> R.Recovery
moving ctx from to settings now sps r =
  R.onMtu (pmSize (pMtu to)) (fromMaybe anew (if sameHosts then back (R.contextInUse r) else back (pContext to)))
  where
    sameHosts = hosts from == hosts to
    hosts p = (addrIP (pathLocal (pInfo p)), addrIP (pathRemote (pInfo p)))
    back context = R.onReturn ctx now context sps r
    anew = R.onNewAddress ctx now (csInitialRtt settings) (congestionFor settings) sps r

-- | The recovery contexts of no path forgotten.
keepContexts :: Conn -> Conn
keepContexts c = c { cRecovery = R.forgetContexts (map pContext (paths c)) (cSpaces c) (cRecovery c) }

-- | A PATH_RESPONSE: the path whose challenge it answers, whichever it
-- came by, is the peer's. If the challenge had not the 1200 octets, it is
-- asked again with them, which the budget now allows.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.3
-- # A PATH_RESPONSE frame received on any network path validates the path
-- # on which the PATH_CHALLENGE was sent.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.3
-- # However, the endpoint MUST initiate
-- # another path validation with an expanded datagram to verify that the
-- # path supports the required MTU.
answered :: ByteString -> S ()
answered bytes = do
  c <- get
  let asked = listToMaybe [ (pInfo p, full) | p <- paths c, Just full <- [PV.answer bytes =<< pValidation p] ]
  forM_ asked $ \(info, full) -> do
    let more = if full then Nothing else Just $! PV.start (cNow c) (validationWait c)
    modify (overPath info (\p -> p { pValidated = True, pValidation = more }))
    when full $ emit (PathValidated info)
    when full $ modify (settled info)
    when (info == pInfo (cPath c)) rearmed

-- | A path is validated: a failed move goes back to it from now on, and
-- the search for its datagram size starts, if it has had none. The answer
-- may come when the peer has moved on, and the path is still the one to go
-- back to, unless the present one was in use after it; it is itself, if
-- the peer moves there with the answer.
settled :: PathInfo -> Conn -> Conn
settled info c
  | later : _ <- [ p | p <- sortOn (\p -> Just (pInfo p) /= cMoving c) (cPath c : cOthers c), pHome p || pInfo p == info ], pHome later = c
  | otherwise = overPath info (\p -> p { pHome = True, pMtu = searched (pMtu p) })
      c { cPath = (cPath c) { pHome = False }, cOthers = [ p { pHome = False } | p <- cOthers c ] }
  where searched pm | pmSize pm > minDatagram || not (null (pmList pm)) = pm
                    | otherwise = PM.search (mtuSizes c) (S.nextPacketNumber (spaceOf ApplicationSpace c)) pm

-- | A path failed its validation, or cannot carry 1200 octets. The one in
-- use: back to the last that was validated, or with none, this one is
-- asked for as long as the connection lasts, and sent nothing else
-- (docs/quic-design.md, "Step 5: the endpoint", question 5). Another is
-- forgotten, but for the one to go back to. If that one has failed too, an
-- address that answered, if only in few octets, comes before it.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3.2
-- # To protect the connection from failing due to such a spurious
-- # migration, an endpoint MUST revert to using the last validated peer
-- # address when validation of a new peer address fails.
--
-- If the address gone back to has none of the peer's IDs, and no other is
-- left, it takes over the failed path's: retired, that would leave none to
-- send anything to, not even the RETIRE_CONNECTION_ID that gets us
-- another. Section 9.5's one ID for one address gives way, as the failed
-- one is sent nothing more; a third that shared the ID, its NAT having
-- moved, waits for one of its own, and so does one that would share it
-- with the address gone back to, unless the peer moves there.
pathFailed :: PathInfo -> S ()
pathFailed info = do
  c <- get
  let lost = Just $! PV.startLost (cNow c) (validationWait c)
      unproven v p = p { pValidated = False, pReceived = 0, pSent = 0, pValidation = v }
  forM_ (pathAt info c) $ \p ->
    if | info /= pInfo (cPath c) -> if pHome p then modify (overPath info (unproven Nothing)) else dropPath info
       | Just home <- find (\q -> pHome q && pValidated q) (cOthers c) <|> find pValidated (cOthers c) <|> find pHome (cOthers c) -> do
           switchTo (pInfo home)
           -- a move still waiting for an ID waits on
           modify (\c' -> c' { cMoving = if cMoving c == Just (pInfo home) then Nothing else cMoving c })
           unless (pValidated home) $ do
             modify (onPath (\h -> h { pValidation = lost }))
             rearmed
           claims
           back <- get
           when (isNothing (pNumber (cPath back))) $ forM_ (pNumber p) $ \n -> do
             forM_ [ q | q <- cOthers back, pInfo q /= info, pNumber q == Just n ] $ \q -> do
               untold (cPeerIds back) q
               modify (overPath (pInfo q) (\q' -> q' { pNumber = Nothing }))
             takes (pInfo home) n
             modify (onPath (\h -> h { pTaken = True }))
           dropPath info
       | otherwise -> do
           modify (onPath (unproven lost))
           rearmed

-- | A path that is not in use forgotten, and the peer's ID it used retired
-- if no other path shares it. The endpoint knows a token by the peer's
-- address alone, so it is told nothing if the one sharing it differs only
-- in ours.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.2
-- # Endpoints SHOULD retire connection IDs when they are no longer
-- # actively using either the local or destination address for which the
-- # connection ID was used.
dropPath :: PathInfo -> S ()
dropPath info = do
  c <- get
  forM_ (find ((== info) . pInfo) (cOthers c)) $ \p -> do
    modify (\c' -> keepContexts c' { cOthers = filter ((/= info) . pInfo) (cOthers c')
                                   , cMoving = if cMoving c' == Just info then Nothing else cMoving c' })
    left <- get
    unless (any (\q -> pNumber q == pNumber p && pathRemote (pInfo q) == pathRemote info) (paths left)) $ untold (cPeerIds c) p
    emit (PathAbandoned info)
    forM_ (pNumber p) $ \n -> unless (Just n `elem` map pNumber (paths left)) $
      case I.retireOurselves n (cPeerIds left) of
        Left (I.Fault code why) -> closeUs code Nothing why
        Right peers -> modify (\c' -> c' { cPeerIds = peers })

-- | When a path not in use is forgotten: three PTOs after its last packet,
-- unless it is being validated, waits to be moved to, or is the one to go
-- back to.
unusedAt :: Conn -> Path -> Maybe Time
unusedAt c p
  | pInfo p == pInfo (cPath c) || pHome p || isJust (pValidation p) || cMoving c == Just (pInfo p) = Nothing
  | otherwise = Just (addDuration (pUsedAt p) (threePto c))

-- | The paths' timers that have passed.
pathTimers :: S ()
pathTimers = do
  c <- get
  let now = cNow c
  forM_ [ (pInfo p, PV.fire now v) | p <- paths c, Just v <- [pValidation p], now >= PV.wakeAt v ] $ \(info, next) ->
    unlessClosing $ case next of
      Just v -> modify (overPath info (\p -> p { pValidation = Just v }))
      Nothing -> pathFailed info
  c1 <- get
  forM_ [ pInfo p | p <- cOthers c1, Just t <- [unusedAt c1 p], now >= t ] $ unlessClosing . dropPath
  unlessClosing claims

-- | What the paths themselves owe: a response, then challenges, each in a
-- datagram of its own, on its path. 1200 octets if the path's budget has
-- them, else as few as it takes. The response comes first, as it may not
-- wait for anything but the budget: a challenge that finds none left goes
-- when the peer has sent more.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.1
-- # An endpoint MUST expand datagrams that contain a PATH_CHALLENGE frame
-- # to at least the smallest allowed maximum datagram size of 1200 bytes,
-- # unless the anti-amplification limit for the path does not permit
-- # sending a datagram of this size.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.2
-- # However, an endpoint MUST NOT expand the
-- # datagram containing the PATH_RESPONSE if the resulting data exceeds
-- # the anti-amplification limit.
pathPackets :: Time -> S ()
pathPackets now = do
  -- a forgotten path's context goes with the last of its packets
  modify (\c -> if R.anyAway (cRecovery c) then keepContexts c else c)
  c0 <- get
  forM_ (map pInfo (paths c0)) $ \info -> respond info >> challenges info
  where
    -- a challenge is held by neither the window nor the pacer: there are
    -- three at most in a validation. One without entropy waits for a step
    -- that has some. An address that has stopped answering is asked
    -- though its budget is spent, in a small one that is not counted.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.1
    -- # The endpoint MUST use unpredictable data in every PATH_CHALLENGE
    -- # frame so that it can associate the peer's response with the
    -- # corresponding PATH_CHALLENGE.
    challenges info = do
      c <- get
      case pathAt info c of
        Just p | Just v <- pValidation p, PV.due v > 0, isJust (pNumber p), B.length (cEntropy c) >= 8 -> do
          let (bytes, rest) = B.splitAt 8 (cEntropy c)
              frames = encodeFrame (F.PathChallenge bytes)
              lost = PV.isLost v
              room = pathAllowance c p
              full = room >= minDatagram
              size = if full then minDatagram else aloneSize c p frames
              context = if info == pInfo (cPath c) then Just (R.contextInUse (cRecovery c)) else Nothing
          when (lost || size <= room) $ do
            modify (\c' -> c' { cEntropy = rest })
            went <- transmitted info $ alone now p context False [S.CarriedChallenge] size frames $ \_ q ->
              q { pValidation = PV.sent now (validationWait c) bytes full <$!> pValidation q, pSent = if size <= room then pSent q + size else pSent q }
            when went (challenges info)
        _ -> pure ()
    -- on the path in use, with a PING, so that the packet is not a
    -- probing one; it and one on a path validated before are held by
    -- their windows
    --
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3.3
    -- # An endpoint that receives a PATH_CHALLENGE on an active path SHOULD
    -- # send a non-probing packet in response.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.2
    -- # An endpoint MUST NOT delay transmission of a
    -- # packet containing a PATH_RESPONSE frame unless constrained by
    -- # congestion control.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.2
    -- # A PATH_RESPONSE frame MUST be sent on the network path where the
    -- # PATH_CHALLENGE frame was received.
    respond info = do
      c <- get
      case pathAt info c of
        Just p | Just bytes <- pOwes p, isJust (pNumber p) -> do
          let active = info == pInfo (cPath c)
              frames = encodeFrame (F.PathResponse bytes) <> (if active then encodeFrame F.Ping else B.empty)
              room = pathAllowance c p
              size = if room >= minDatagram then minDatagram else aloneSize c p frames
              -- one validated has a context, having been in use; were
              -- it gone, the window in use would hold the response
              context | not active, not (pValidated p) = Nothing
                      | not active, isJust (R.inContext (pContext p) (cRecovery c)) = Just (pContext p)
                      | otherwise = Just (R.contextInUse (cRecovery c))
              admitted k = recordRoom c && maybe False (\r -> R.inFlight k (cSpaces c) + size <= CC.ccWindow (R.congestion r)) (R.inContext k (cRecovery c))
          when (size <= room && maybe True admitted context) $
            () <$ transmitted info (alone now p context active [] size frames (\_ q -> q { pOwes = Nothing, pSent = pSent q + size }))
        _ -> pure ()
    -- the key actions of building come after the Transmit, as in 'send'
    transmitted info build = do
      (dg, actions) <- held build
      forM_ dg $ \d -> emit (Transmit info [d])
      mapM_ emit actions
      pure (isJust dg)

------------------------------------------------------------------------
-- Sending (part 3.2)

-- | The largest datagram we send on the path, its probes aside: 1200
-- until a probe of a larger size is acknowledged (part 4e).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.2
-- # All QUIC
-- # packets that are not sent in a PMTU probe SHOULD be sized to fit
-- # within the maximum datagram size to avoid the datagram being
-- # fragmented or dropped [RFC8085].
maxDatagram :: Conn -> Int
maxDatagram c = pmSize (pMtu (cPath c))

-- | AEAD expansion: the 16-octet tag of every QUIC suite.
tagLength :: Int
tagLength = 16

-- | Everything owed, in as many datagrams as it takes and the
-- amplification limit allows.
send :: Time -> S ()
send now = do
  -- the key actions of building (a client's Initial keys discarded with
  -- its first Handshake packet) come after the Transmit, which may
  -- still hold an Initial packet sealed with them (part 3.3c review C1)
  -- the probes take records only from packets sent before this
  -- the pacer's tokens refilled to now, the burst count started again
  -- (part 4c-ii)
  modify (\c' -> c' { cRecovery = R.pacerRefill now (cRecovery c'), cBurstSent = 0 })
  c0 <- get
  let before = M.fromList [ (l, S.nextPacketNumber (spaceOf l c0)) | l <- [InitialSpace, HandshakeSpace, ApplicationSpace] ]
  -- the paths' own packets, each a datagram by itself, out of the same
  -- budgets
  pathPackets now
  (sent, keyActions) <- held (datagrams before False [])
  modify (\c' -> let st = sendStop c' in c' { cSendStop = st, cPaceAt = paceAt now st c' })
  c <- get
  unless (null sent) $ emit (Transmit (pInfo (cPath c)) sent)
  mapM_ emit keyActions
  where
    -- a PTO's probes first, filled with what is owed (RFC 9002 Section
    -- 6.2.4: "new data if available"); a probe carries all that a datagram
    -- would, so one that cannot be built ends the probing and the sending
    -- (a client's first Handshake packet discards the Initial keys, and
    -- the probes owed there with them, as the datagram is built: none are
    -- then left to count; found by 4d-ii's random seeds). After them a
    -- path MTU probe, if one may go, looked for once a send; then what is
    -- owed
    datagrams before looked acc = do
      c <- get
      let probing = cProbes c > 0
      if not probing && not looked then mtuProbe now >>= datagrams before True . maybe acc (: acc) else do
        d <- datagram now before (if probing then cProbeSpaces c else [])
        when probing $ modify (\c' -> c' { cProbes = if isJust d then max 0 (cProbes c' - 1) else 0 })
        case d of
          Nothing -> pure (reverse acc)
          Just dg -> datagrams before looked (dg : acc)

-- | What may still be sent on the path in use, but for its own
-- challenges, whose room is kept: 64 octets each for those due and those
-- the validation's timer will add, or data would take the budget and the
-- address could never be validated (part 5d-iii).
allowance :: Conn -> Int
allowance c
  | pValidated p = room
  | otherwise = room - maybe 0 ((challengeRoom *) . PV.toCome) (pValidation p)
  where p = cPath c
        room = pathAllowance c p

-- | A PATH_CHALLENGE in a packet of its own: a header of at most 25
-- octets, the frame's 9 and the tag's 16, rounded up.
challengeRoom :: Int
challengeRoom = 64

-- | What may still be sent on a path: without one of the peer's IDs to
-- send to, nothing.
pathAllowance :: Conn -> Path -> Int
pathAllowance c p
  | isNothing (pNumber p) = 0
  | otherwise = budget c p

-- | What may be sent to a path's address, a server's to an unvalidated
-- one limited.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8
-- # Therefore, after receiving packets from an address that is
-- # not yet validated, an endpoint MUST limit the amount of data it sends
-- # to the unvalidated address to three times the amount of data received
-- # from that address.
budget :: Conn -> Path -> Int
budget c p
  | cRole c == Client || pValidated p = maxBound
  | otherwise =
      let limit = csAmplification (cSettings c) * pReceived p
      in maybe limit (min limit) (csFlightCap (cSettings c)) - pSent p

-- | Octets sent on the path in use, which 'allowance' counts.
sentOctets :: Int -> Conn -> Conn
sentOctets n = onPath (\p -> p { pSent = pSent p + n })

-- | NewReno at the datagram size, with a test's initial window if it
-- sets one ('csInitialWindow').
congestionFor :: ConnSettings -> CC.Congestion
congestionFor st = maybe id (\w cc -> cc { CC.ccWindow = w }) (csInitialWindow st) (CC.newReno minDatagram)

-- | The bytes in flight in the recovery context in use, across the
-- spaces.
inFlightNow :: Conn -> Int
inFlightNow c = R.inFlight (R.contextInUse (cRecovery c)) (cSpaces c)

-- | Whether the congestion window admits an ack-eliciting datagram of
-- the size given, 'maxDatagram' or a path MTU probe's: a whole datagram
-- fits (quinn's rule, with the RFC's equality admitted; decided by the
-- user, docs/quic-design.md, "Plan: part 4c", C7 and C11). Only
-- ack-eliciting content is held: a client's ACK-only Initial is padded
-- and so in flight, and may take the bytes in flight past the window by
-- its padding.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7
-- # An endpoint MUST NOT send a packet if it would cause bytes_in_flight
-- # (see Appendix B.2) to be larger than the congestion window, unless the
-- # packet is sent on a PTO timer expiration (see Section 6.2) or when
-- # entering recovery (see Section 7.3.2).
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.5
-- # Probe packets MUST NOT be blocked by the congestion controller.
windowRoom :: Int -> Conn -> Bool
windowRoom size c = inFlightNow c + size <= CC.ccWindow (R.congestion (cRecovery c))

-- | Why a send stopped, once it has: something ack-eliciting still owed
-- and held by the amplification allowance (judged first: the budget is
-- cut before the window is looked at) or the window; else drained, which
-- includes flow control and a stream's limit (docs/quic-design.md,
-- "Plan: part 4c", G3).
sendStop :: Conn -> SendStop
sendStop c
  | not owes = Drained
  | allowance c < maxDatagram c = Allowance
  | not (windowRoom (maxDatagram c) c) = Window
  | not (paceRoom (maxDatagram c) c) = if pacing c then Pacer else Burst
  | not (recordRoom c) = Records
  | otherwise = Drained
  where
    owes = or [ owesEliciting l c | l <- [InitialSpace, HandshakeSpace, ApplicationSpace]
                                  , isJust (K.writeKey l (cKeys c)), l `notElem` cDiscarded c ]

-- | The count backstop (F12, R C1, R C2; decided: one tier): below
-- 20,000 packets in flight across the spaces, or a test's lower cap
-- ('csRecordCap'). At it nothing ack-eliciting goes but probes; ACKs
-- still go, without the PINGs a hold suppresses (C6). It bounds the
-- records kept as the window bounds the octets: quic-go's 20,000 (its
-- count is of ack-eliciting packets, ours of packets in flight). Records
-- lost and kept for a late ACK ('spLost', at most 256 a space) are not
-- counted. The count can pass the cap by a datagram's coalesced packets
-- and by each PTO's two probes; an ACK or the probes' own ACKs lift the
-- hold.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.2.1
-- # Every packet SHOULD be acknowledged at least once, and ack-eliciting
-- # packets MUST be acknowledged at least once within the maximum delay
-- # an endpoint communicated using the max_ack_delay transport parameter;
-- # see Section 18.2.
recordRoom :: Conn -> Bool
recordRoom c = sum [ S.packetsInFlight (spaceOf l c) | l <- [InitialSpace, HandshakeSpace, ApplicationSpace] ]
                 < fromMaybe recordCap (csRecordCap (cSettings c))

-- | The count backstop's tier: quic-go's 20,000 tracked packets.
recordCap :: Int
recordCap = 20000

-- | Pacing is on: the setting, and a smoothed RTT of 1 ms or more.
pacing :: Conn -> Bool
pacing c = R.pacingOn (csPacing (cSettings c)) (cRecovery c)

-- | The burst limit with pacing off: the initial window's octets, or a
-- test's larger one ('csInitialWindow').
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.7
-- # Senders MUST either use pacing or limit such bursts.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.7
-- # Senders SHOULD limit bursts to the initial congestion window; see
-- # Section 7.2.
burstLimit :: Conn -> Int
burstLimit c = max (CC.initialWindow (maxDatagram c)) (CC.ccWindow (congestionFor (cSettings c)))

-- | Whether the pacer, or with pacing off the burst limit, lets another
-- ack-eliciting datagram go: a whole datagram's tokens (a smaller
-- datagram waits for them too: a choice, as quinn's whole segment), or
-- room in this send's burst. The size is as 'windowRoom' has it.
paceRoom :: Int -> Conn -> Bool
paceRoom size c
  | pacing c = R.pacerTokens (cRecovery c) >= size
  | otherwise = cBurstSent c + size <= burstLimit c

-- | When a send held by the pacer or the burst limit is to go on: the
-- bucket holding a burst or the window's room if less (at least a
-- datagram), at least 1 ms on; 1 ms on for the burst limit; nothing
-- otherwise (a send held by the window waits for an ACK), so an idle
-- connection does not wake (G4).
paceAt :: Time -> SendStop -> Conn -> Maybe Time
paceAt now st c = case st of
  Pacer -> Just (R.pacerReadyAt now (max (maxDatagram c) (CC.ccWindow (R.congestion (cRecovery c)) - inFlightNow c)) (cRecovery c))
  Burst -> Just (addDuration now R.granularity)
  _ -> Nothing

-- | Whether an ACK is due now at a level.
ackDue :: Time -> Conn -> Level -> Bool
ackDue now c lvl = case S.ackOwed (csAckDelay (cSettings c)) (spaceOf lvl c) of
  S.AckNow -> True
  S.AckAt t -> t <= now
  S.NoAckOwed -> False

-- | One datagram, if anything is owed and the limit allows it; with an
-- ack-eliciting packet at each level given, for a probe: a lower level
-- leaves room for the probes of the higher ones, or what it owes could
-- crowd them out of the datagram (Fable's review of 4a-i, C2).
datagram :: Time -> M.Map Level Word64 -> [Level] -> S (Maybe OutDatagram)
datagram now before probe = do
  c <- get
  let budget = min (maxDatagram c) (allowance c)
      -- an ack-eliciting Initial must be padded to 1200; if the
      -- allowance cannot take that, only an ACK goes in an Initial
      -- (the survey of step 2, Q1; review C5)
      initialCrypto = budget >= minDatagram
      -- the window admits ack-eliciting content or not, once a
      -- datagram, its coalesced packets sharing the admission; a probe
      -- datagram is not held (docs/quic-design.md, "Plan: part 4c")
      elicitOk = not (null probe) || (windowRoom (maxDatagram c) c && paceRoom (maxDatagram c) c && recordRoom c)
  packets <- fill elicitOk budget initialCrypto [InitialSpace, HandshakeSpace, ApplicationSpace]
  if null packets then pure Nothing else do
    let built = pad (cRole c) packets
        dg = OutDatagram (map finish built)
    modify (sentOctets (datagramSize dg))
    -- the padding went into the last packet after its record was
    -- written (step 4, R C5); then loss recovery is told of each packet
    -- (RFC 9002 A.5), with the allowance after the datagram
    let lastB = last built
        padded = builtSize lastB /= builtSize (last packets)
    when padded $ modify (\c' -> setSpace (bLevel lastB) (S.packetPadded (bNumber lastB) (builtSize lastB) (spaceOf (bLevel lastB) c')) c')
    accounted now (null probe) [ (b, bEliciting b || (padded && bNumber b == bNumber lastB && bLevel b == bLevel lastB)) | b <- built ] dg
    -- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.1
    -- # Thus, a client MUST discard Initial keys when it first sends a
    -- # Handshake packet and a server MUST discard Initial keys when it first
    -- # successfully processes a Handshake packet.
    when (cRole c == Client && any (\b -> bLevel b == HandshakeSpace) built) $
      discardLevel InitialSpace
    pure (Just dg)
  where
    fill _ _ _ [] = pure []
    fill ok room initialCrypto (lvl : rest) = do
      when (lvl `elem` probe && (lvl /= InitialSpace || initialCrypto)) (modify (probeContent lvl (M.findWithDefault 0 lvl before)))
      c' <- get
      let reserve = sum [ probeSize c' l | l <- probe, l > lvl, isJust (K.writeKey l (cKeys c')), l `notElem` cDiscarded c' ]
      p <- packet now lvl (room - reserve) (lvl /= InitialSpace || initialCrypto) (lvl `elem` probe) ok
      case p of
        Nothing -> fill ok room initialCrypto rest
        Just b -> (b :) <$> fill ok (room - builtSize b) initialCrypto rest

-- | A datagram built is accounted for: its octets toward the pacer and
-- the burst limit, unless it is a PTO's probe; each of its packets, with
-- whether it is in flight, to loss recovery (RFC 9002 A.5); the idle
-- timer.
accounted :: Time -> Bool -> [(Built, Bool)] -> OutDatagram -> S ()
accounted now paced built dg = do
  -- an ack-eliciting datagram spends the pacer's tokens and counts in
  -- the burst; a PTO's probe's and one of ACKs alone do neither (decided)
  --
  -- = https://www.rfc-editor.org/rfc/rfc9002#section-7.7
  -- # To avoid delaying their delivery to the peer, packets
  -- # containing only ACK frames SHOULD therefore not be paced.
  when (paced && eliciting) $ modify $ \c' ->
    c' { cRecovery = if pacing c' then R.pacerSpend (datagramSize dg) (cRecovery c') else cRecovery c'
       , cBurstSent = cBurstSent c' + datagramSize dg }
  forM_ built $ \(b, inFlight) -> modify $ \c' ->
    c' { cRecovery = R.onPacketSent (recoveryContext c') now (bLevel b) (bEliciting b) inFlight (cSpaces c') (cRecovery c') }
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
  -- # An endpoint also restarts its
  -- # idle timer when sending an ack-eliciting packet if no other ack-
  -- # eliciting packets have been sent since last receiving and processing
  -- # a packet.
  c <- get
  when (eliciting && not (cElicitingSent c)) $
    modify (\c' -> c' { cIdleFrom = now, cElicitingSent = True })
  where eliciting = any (bEliciting . fst) built

-- | A path MTU probe, if one may go (docs/quic-design.md, "Plan: part
-- 4e", P3): the handshake is confirmed (the search's sizes are none
-- before), 'csMtuProbeAfter' application packet numbers are used, no
-- probe is in flight, no PTO has expired since the last ACK, none of the
-- 60 s after a fall is left, and the window, the pacer or the burst limit, and the count backstop admit its
-- own size. One held back is not owed: it waits for a later send, and no
-- timer.
--
-- A datagram of one 1-RTT packet, a PING and then PADDING to the size:
-- no ACK, which would be lost with it.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.4
-- # Endpoints could limit the content of PMTU probes to PING and PADDING
-- # frames, since packets that are larger than the current maximum
-- # datagram size are more likely to be dropped by the network.
mtuProbe :: Time -> S (Maybe OutDatagram)
mtuProbe now = do
  c <- get
  case PM.nextProbe now (pMtu (cPath c)) of
    Just size | S.nextPacketNumber (spaceOf ApplicationSpace c) >= csMtuProbeAfter (cSettings c)
              , R.ptoCount (cRecovery c) == 0
              , windowRoom size c, paceRoom size c, recordRoom c, allowance c >= size ->
      alone now (cPath c) (Just (R.contextInUse (cRecovery c))) True [S.CarriedMtuProbe size] size (encodeFrame F.Ping)
            (\pn p -> p { pMtu = PM.probeSent pn size (pMtu p), pSent = pSent p + size })
    _ -> pure Nothing

-- | A datagram of one 1-RTT packet on a path: the frames given, then
-- PADDING to the size. In flight in the recovery context given, or in
-- none; toward the pacer and the burst limit or not; what it carries for
-- the records; and what its path is once it has gone, given its number.
alone :: Time -> Path -> Maybe S.ContextId -> Bool -> [S.Carried] -> Int -> ByteString -> (Word64 -> Path -> Path) -> S (Maybe OutDatagram)
alone now path flight paced carried size frames gone = do
  -- refused by the confidentiality limit, nothing: what is owed closes
  -- the connection ('packet')
  (allowed, _) <- confidentiality now
  c <- get
  let (skipping, sp) = dueSkipped now ApplicationSpace c
      (pn, pnLen) = numbered sp
  case K.writeKey ApplicationSpace (cKeys c) of
    Just (key, phase) | allowed -> do
      let header = packetHeader c { cPath = path } ApplicationSpace phase pnLen pn
          room = size - B.length (header 0) - tagLength
          b = Built ApplicationSpace key pn pnLen header (frames <> B.replicate (room - B.length frames) 0) True
          dg = OutDatagram [finish b]
          generation = Just (K.writeGeneration (cKeys c))
          sent = case flight of
            Just context -> S.packetSentCarrying context now True generation size carried sp
            Nothing -> S.packetSentOutside now generation size sp
      modify $ \c' -> overPath (pInfo path) (gone pn) (setSpace ApplicationSpace sent c') { cKeys = K.sealed (cKeys c'), cAckOnlyRun = 0 }
      when skipping $ modify drawSkip
      accounted now paced [(b, isJust flight)] dg
      pure (Just dg)
    _ -> pure Nothing

-- | The size of 'alone' with no padding but what a short packet needs.
aloneSize :: Conn -> Path -> ByteString -> Int
aloneSize c path frames =
  let (pn, pnLen) = numbered (snd (dueSkipped (cNow c) ApplicationSpace c))
  in max minShort (B.length (packetHeader c { cPath = path } ApplicationSpace False pnLen pn 0) + B.length frames + tagLength)

-- | A probe's content (RFC 9002 Section 6.2.4): what is owed that is
-- ack-eliciting, new data first; else the records of the oldest packet
-- in flight at the level, taken (owed again, and not again if that
-- packet is declared lost: 'S.takeOldest'); else, as 'packet' has it,
-- a PING. Each probe takes the next packet's records, of those sent
-- before the sending began.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.4
-- # An endpoint SHOULD include new data in packets that are sent on PTO
-- # expiration.  Previously sent data MAY be sent if no new data can be
-- # sent.
probeContent :: Level -> Word64 -> Conn -> Conn
probeContent lvl below c
  | owesEliciting lvl c = c
  | Just (p, sp) <- S.takeOldest below (spaceOf lvl c) = recordsAgain lvl [p] (setSpace lvl sp c)
  | otherwise = c

-- | Whether something ack-eliciting is owed at a level and could be
-- sent: CRYPTO, and at the application level HANDSHAKE_DONE, a
-- 'Probe''s PING, a control frame, or stream data the limits allow.
owesEliciting :: Level -> Conn -> Bool
owesEliciting lvl c =
  maybe False St.sendWants (M.lookup lvl (cCrypto c))
    || (lvl == ApplicationSpace
          && (cSendDone c || not (null (cPing c)) || not (null (controlFrames c))
                || let (_, ranges, _) = streamFrames (maxDatagram c) c in not (null ranges)))

-- | A packet being built: its payload can still grow by padding.
data Built = Built
  { bLevel     :: !Level
  , bKey       :: !KeyId
  , bNumber    :: !Word64
  , bPnLen     :: !Int
  , bHeader    :: !(Int -> ByteString)   -- ^ given the payload's length, tag included
  , bPayload   :: !ByteString
  , bEliciting :: !Bool
  }

builtSize :: Built -> Int
builtSize b = B.length (bHeader b (B.length (bPayload b) + tagLength)) + B.length (bPayload b) + tagLength

finish :: Built -> OutPacket
finish b =
  let header = bHeader b (B.length (bPayload b) + tagLength)
  in OutPacket (bLevel b) (bKey b) (bNumber b) header (B.length header - bPnLen b) (bPayload b)

-- | Padding to 1200 octets for a datagram with an Initial a client
-- sends, or an ack-eliciting one a server sends, added as PADDING to
-- the last packet (its Length takes two octets, so the header does not
-- grow), before its frames: a STREAM frame without a Length runs to the
-- packet's end (part 3b-i).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
-- # A client MUST expand the payload of all UDP datagrams carrying
-- # Initial packets to at least the smallest allowed maximum datagram
-- # size of 1200 bytes by adding PADDING frames to the Initial packet or
-- # by coalescing the Initial packet; see Section 12.2.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
-- # Similarly, a server MUST expand the payload of all UDP
-- # datagrams carrying ack-eliciting Initial packets to at least the
-- # smallest allowed maximum datagram size of 1200 bytes.
pad :: Role -> [Built] -> [Built]
pad role bs
  | needs, short > 0, (_ : _) <- bs =
      let lastB = last bs
      in init bs ++ [lastB { bPayload = B.replicate short 0 <> bPayload lastB }]
  | otherwise = bs
  where
    initials = filter (\b -> bLevel b == InitialSpace) bs
    needs = not (null initials) && (role == Client || any bEliciting initials)
    short = minDatagram - sum (map builtSize bs)

-- | One packet at a level, within the room, if the level has keys and
-- something is owed: an ACK, CRYPTO, a server's HANDSHAKE_DONE; or, for
-- a probe, always, and ack-eliciting.
packet :: Time -> Level -> Int -> Bool -> Bool -> Bool -> S (Maybe Built)
packet now lvl room cryptoAllowed probing elicitOk = do
  (allowed, needPing) <- if lvl == ApplicationSpace then confidentiality now else pure (True, False)
  c <- get
  -- the number due to be skipped is skipped as this packet is numbered,
  -- stamped with its time, and only if the packet is built (Fable's
  -- review of 4a-ii, E1: skipped on a look that builds nothing, a
  -- number was stamped too early and could outlive its lifetime before
  -- the packet after it was sent); the next is drawn then
  let (skipping, sp) = dueSkipped now lvl c
  case K.writeKey lvl (cKeys c) of
    Nothing -> pure Nothing
    Just (key, phase)
      | lvl `elem` cDiscarded c -> pure Nothing
      | otherwise -> do
          let (pn, pnLen) = numbered sp
              header = packetHeader c lvl phase pnLen pn
              -- a probe is ack-eliciting: what is owed that is, else a
              -- PING, whose octet is kept for it (step 4, R G3); an
              -- Initial only if it may be padded, as Initial CRYPTO
              --
              -- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.4
              -- # All probe packets sent on a PTO MUST be ack-eliciting.
              --
              -- After 'maxAckOnly' 1-RTT packets of ACKs alone, the
              -- next is made ack-eliciting the same way (decided
              -- 2026-12-17: a count, not a time, which two idle peers
              -- would answer each other with without end)
              --
              -- = https://www.rfc-editor.org/rfc/rfc9000#section-13.2.4
              -- # In such a case, a receiver could
              -- # send a PING or other small ack-eliciting frame occasionally, such as
              -- # once per round trip, to elicit an ACK from the peer.
              -- held by the window, an ACK alone: neither PING turns it
              -- ack-eliciting (docs/quic-design.md, "Plan: part 4c", C6)
              probe = (probing && cryptoAllowed) || (elicitOk && lvl == ApplicationSpace && cAckOnlyRun c >= maxAckOnly && ackDue now c lvl)
              -- room for frames: the header (its Length takes two
              -- octets) and the tag
              frameRoom = room - B.length (header (pnLen + 2)) - tagLength - (if probe then 1 else 0)
              ack = if ackDue now c lvl
                      then S.ackFrame now (fromIntegral (tpAckDelayExponent (csParameters (cSettings c)))) sp
                      else Nothing
              ackBytes = maybe B.empty encodeFrame ack
              done = elicitOk && lvl == ApplicationSpace && cSendDone c
              doneBytes = if done then encodeFrame F.HandshakeDone else B.empty
              -- a Probe's PING at the highest level with keys; in an
              -- Initial only if it may be padded, as Initial CRYPTO
              -- (part 3.3c review C2)
              -- and from three quarters of the confidentiality limit
              -- until a packet of the generation is acknowledged, a PING
              -- with each ACK: a side that only acknowledges would
              -- otherwise never have one of its packets acknowledged,
              -- and could never update (part 6)
              appPing = elicitOk && not (null (cPing c)) && cryptoAllowed && Just lvl == highestWritable c
              ping = appPing || (elicitOk && needPing && (isJust ack || done))
              pingBytes = if ping then encodeFrame F.Ping else B.empty
              -- the control frames owed (step 3)
              control = takeFitting (frameRoom - B.length ackBytes - B.length pingBytes - B.length doneBytes)
                          (if elicitOk && lvl == ApplicationSpace then controlFrames c else [])
              controlBytes = B.concat (map snd control)
              sentControl = map fst control
              afterFixed = frameRoom - B.length ackBytes - B.length pingBytes - B.length doneBytes - B.length controlBytes
              crypto0 = M.findWithDefault (St.newSend cryptoLimit) lvl (cCrypto c)
              (cryptoBytes, cryptoCarried, crypto') =
                if cryptoAllowed && elicitOk then cryptoFrames afterFixed crypto0 else (B.empty, [], crypto0)
              -- stream data last, in the room left (part 3b-i)
              (streamBytes, ranges, cStream) =
                if elicitOk && lvl == ApplicationSpace then streamFrames (afterFixed - B.length cryptoBytes) c else (B.empty, [], c)
              owedEliciting = done || ping || not (B.null cryptoBytes) || not (B.null controlBytes) || not (null ranges)
              probePing = if probe && not owedEliciting then encodeFrame F.Ping else B.empty
              frames = ackBytes <> pingBytes <> probePing <> doneBytes <> controlBytes <> cryptoBytes <> streamBytes
              carried = [ S.CarriedHandshakeDone | done ] ++ [ S.CarriedPing n | appPing, n <- cPing c ] ++ sentControl ++ cryptoCarried ++ ranges
              eliciting = owedEliciting || not (B.null probePing)
          -- refused by the confidentiality limit: the close, if this
          -- packet had anything to carry (not for the send loop's last
          -- look, which finds nothing owed)
          if not allowed then Nothing <$ unless (B.null frames) (modify (\c' -> c' { cLimitClose = True }))
          else if frameRoom < 4 || (lvl == ApplicationSpace && room < minShortRoom) || B.null frames || afterFixed < 0 then pure Nothing else do
            -- = https://www.rfc-editor.org/rfc/rfc9001#section-5.4.2
            -- # To ensure that sufficient data is available for sampling, packets are
            -- # padded so that the combined lengths of the encoded packet number and
            -- # protected payload is at least 4 bytes longer than the sample required
            -- # for header protection.
            --
            -- The padding goes first: a STREAM frame without a Length
            -- runs to the packet's end.
            --
            -- A 1-RTT packet is made 'minShort' long, by PADDING too, or,
            -- an ACK alone, by its ACK Delay's length: PADDING would put
            -- it in flight, and nothing would acknowledge it. An ACK
            -- has 5 octets itself, enough to be sampled
            let short = if lvl == ApplicationSpace then minShort - B.length (header 0) - tagLength else 0
                payload
                  | eliciting = B.replicate (max (4 - pnLen) short - B.length frames) 0 <> frames
                  | B.length frames < short = maybe B.empty encodeAckLongDelay ack
                  | otherwise = frames
                size = B.length (header (B.length payload + tagLength)) + B.length payload + tagLength
                sp'' = (if isJust ack then S.ackSent else id)
                         (S.packetSentAcking (if isJust ack then S.largestReceived sp else Nothing) (R.contextInUse (cRecovery c)) now eliciting (if lvl == ApplicationSpace then Just (K.writeGeneration (cKeys c)) else Nothing) size carried sp)
            modify $ \c' -> foldr settle (setSpace lvl sp'' c')
              { cKeys = (if lvl == ApplicationSpace && isJust ack then K.ackSentInPhase else id)
                          ((if lvl == ApplicationSpace then K.sealed else id) (cKeys c'))
              , cSendDone = cSendDone c' && not done
              , cCrypto = if cryptoAllowed then M.insert lvl crypto' (cCrypto c') else cCrypto c'
              , cPing = if appPing then [] else cPing c'
              , cAckOnlyRun = if lvl /= ApplicationSpace then cAckOnlyRun c' else if eliciting then 0 else cAckOnlyRun c' + 1
              , cSends = cSends cStream, cSchedule = cSchedule cStream, cSentData = cSentData cStream
              , cStreamBlockedDue = cStreamBlockedDue cStream } sentControl
            when skipping (modify drawSkip)
            pure (Just (Built lvl key pn pnLen header payload eliciting))

-- | The least size of a 1-RTT packet, so that the peer can answer any
-- with a stateless reset that looks like a packet of its own: 22 octets
-- and the 8 of the IDs our endpoint makes. A 1-RTT packet to a peer with
-- an empty ID would be shorter.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3
-- # To achieve that end,
-- # the endpoint SHOULD ensure that all packets it sends are at least 22
-- # bytes longer than the minimum connection ID length that it requests
-- # the peer to include in its packets, adding PADDING frames as
-- # necessary.
minShort :: Int
minShort = 30

-- | The room without which no 1-RTT packet is built: an ACK alone, one
-- octet short of 'minShort', grows by the 7 of a longer ACK Delay.
minShortRoom :: Int
minShortRoom = minShort - 1 + 7

-- | The 1-RTT packets of ACKs alone in a row after which the next is
-- made ack-eliciting: quic-go's 19 (quiche's 24).
maxAckOnly :: Int
maxAckOnly = 19

-- | The control frames owed, each with what the packet records of it
-- (R13's control half): MAX_DATA and each stream's MAX_STREAM_DATA at
-- their newest values; our RESET_STREAMs and STOP_SENDINGs; the BLOCKED
-- frames, each once a limit (R16). None naming a stream of ours held
-- past the peer's MAX_STREAMS (F1). All before the STREAM frames.
--
-- STREAM_DATA_BLOCKED is found where a stream is left with octets its
-- own limit stops (the take that reaches the limit, a send to a stream
-- at it), since such a stream is out of the schedule; DATA_BLOCKED from
-- state, here, so a packet of ACKs alone carries it; STREAMS_BLOCKED
-- while a stream of ours is held (F3, F5). R16 sends each once a limit,
-- not periodically: the duvet exception has the reason.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.12
-- # A sender SHOULD send a DATA_BLOCKED frame (type=0x14) when it wishes
-- # to send data but is unable to do so due to connection-level flow
-- # control; see Section 4.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.13
-- # A sender SHOULD send a STREAM_DATA_BLOCKED frame (type=0x15) when it
-- # wishes to send data but is unable to do so due to stream-level flow
-- # control.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.14
-- # A sender SHOULD send a STREAMS_BLOCKED frame (type=0x16 or 0x17) when
-- # it wishes to open a stream but is unable to do so due to the maximum
-- # stream limit set by its peer; see Section 19.11.
controlFrames :: Conn -> [(S.Carried, ByteString)]
controlFrames c =
  [ (S.CarriedMaxData (cFlowLimit c), encodeFrame (F.MaxData (cFlowLimit c))) | cMaxDataDue c ]
  ++ [ (S.CarriedMaxStreamData s (St.recvLimit r), encodeFrame (F.MaxStreamData s (St.recvLimit r)))
     | s <- Set.toAscList (cStreamDataDue c), not (heldBack c s), Just r <- [M.lookup s (cStreams c)] ]
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-4.6
  -- # An endpoint MUST NOT wait
  -- # to receive this signal before advertising additional credit, since
  -- # doing so will mean that the peer will be blocked for at least an
  -- # entire round trip, and potentially indefinitely if the peer chooses
  -- # not to send STREAMS_BLOCKED frames.
  ++ [ (S.CarriedMaxStreams k n, encodeFrame (F.MaxStreams k n))
     | k <- [Bidirectional, Unidirectional], let n = peerLimitNewest c k, n > byKind k (cPeerLimit c) || byKind k (cStreamsAgain c) ]
  ++ [ (S.CarriedReset s, encodeFrame (F.ResetStream s code (St.sendNext p)))
     | s <- Set.toAscList (cResetDue c), not (heldBack c s), Just p <- [M.lookup s (cSends c)], Just code <- [St.sendResetCode p] ]
  ++ [ (S.CarriedStopSending s e, encodeFrame (F.StopSending s e)) | (s, e) <- M.toAscList (cStopDue c), not (heldBack c s) ]
  ++ [ (S.CarriedDataBlocked (cSendLimit c), encodeFrame (F.DataBlocked (cSendLimit c))) | dataBlocked c ]
  ++ [ (S.CarriedStreamDataBlocked s (St.sendPeerLimit p), encodeFrame (F.StreamDataBlocked s (St.sendPeerLimit p)))
     | s <- Set.toAscList (cStreamBlockedDue c), not (heldBack c s), Just p <- [M.lookup s (cSends c)] ]
  ++ [ (S.CarriedStreamsBlocked k limit, encodeFrame (F.StreamsBlocked k limit))
     | k <- [Bidirectional, Unidirectional], let limit = byKind k (cOurLimit c)
     , byKind k (cOurNext c) > limit, byKind k (cStreamsBlockedAt c) /= Just limit ]
  -- our new IDs, none asking the peer to retire another (Retire Prior To
  -- 0), and the peer's that are retired (step 5, part 5a)
  ++ [ (S.CarriedNewId n, encodeFrame (F.NewConnectionId n 0 i t)) | (n, ConnectionId i, ResetToken t) <- I.issuing (cOurIds c) ]
  ++ [ (S.CarriedRetireId n, encodeFrame (F.RetireConnectionId n)) | n <- I.retiring (cPeerIds c) ]

-- | The connection's credit spent, at a limit not yet reported, with a
-- stream in the schedule that its own limit would let send.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.12
-- # Maximum Data:  A variable-length integer indicating the connection-
-- #    level limit at which blocking occurred.
dataBlocked :: Conn -> Bool
dataBlocked c =
  cSentData c == cSendLimit c && cDataBlockedAt c /= Just (cSendLimit c)
  && any (\sid -> maybe False ((> 0) . St.sendAvailable) (M.lookup sid (cSends c))) (Sch.candidates (cSchedule c))

-- | A control frame sent: no longer owed, or, for a BLOCKED frame, sent
-- at this limit.
settle :: S.Carried -> Conn -> Conn
settle k c = case k of
  S.CarriedMaxData _ -> c { cMaxDataDue = False, cFlowAdvertised = cFlowLimit c }
  S.CarriedMaxStreamData s v -> c { cStreamDataDue = Set.delete s (cStreamDataDue c), cStreams = M.adjust (St.recvAdvertise v) s (cStreams c) }
  S.CarriedReset s -> c { cResetDue = Set.delete s (cResetDue c) }
  S.CarriedStopSending s _ -> c { cStopDue = M.delete s (cStopDue c) }
  S.CarriedDataBlocked v -> c { cDataBlockedAt = Just v }
  S.CarriedStreamDataBlocked s _ -> c { cStreamBlockedDue = Set.delete s (cStreamBlockedDue c) }
  S.CarriedStreamsBlocked sk v -> c { cStreamsBlockedAt = setKind sk (Just v) (cStreamsBlockedAt c) }
  S.CarriedMaxStreams sk n -> c { cPeerLimit = setKind sk n (cPeerLimit c), cStreamsAgain = setKind sk False (cStreamsAgain c) }
  S.CarriedNewId n -> c { cOurIds = I.issueSent n (cOurIds c) }
  S.CarriedRetireId n -> c { cPeerIds = I.retireSent n (cPeerIds c) }
  _ -> c

-- | STREAM frames for the room left in a 1-RTT packet, from the streams
-- in the schedule's order (RFC 9218 by way of 'Sch.candidates'), each
-- within its own limit and all within the connection's: the octets,
-- what they carried, and the connection with the streams advanced. A
-- frame that takes the rest of the packet goes last without its Length
-- (R19). None smaller than 128 octets because the packet is nearly full,
-- unless it is all the stream or the connection could send (R19, as
-- quic-go): the rest goes in the next packet instead.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-2.2
-- # An endpoint MUST NOT send data on any stream without ensuring that it
-- # is within the flow control limits set by its peer.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.9
-- # All data sent in STREAM frames counts toward this limit.  The sum of
-- # the final sizes on all streams -- including streams in terminal
-- # states -- MUST NOT exceed the value advertised by a receiver.
streamFrames :: Int -> Conn -> (ByteString, [S.Carried], Conn)
streamFrames room0 c0 = go room0 c0 [] [] (Sch.candidates (cSchedule c0))
  where
    go _ c out carried [] = (B.concat (reverse out), reverse carried, c)
    go room c out carried (sid : rest) = case M.lookup sid (cSends c) of
      Nothing -> go room c { cSchedule = Sch.delete sid (cSchedule c) } out carried rest
      -- what was lost first, within the room, and then the stream again:
      -- more lost, or its new data (step 4, part 4b); no credit, as the
      -- octets counted when first sent
      --
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
      -- # Endpoints SHOULD prioritize retransmission of data over sending new
      -- # data, unless priorities specified by the application indicate
      -- # otherwise; see Section 2.3.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9218#section-12
      -- # Section 13.3 of [QUIC] states the following: "Endpoints SHOULD
      -- # prioritize retransmission of data over sending new data, unless
      -- # priorities specified by the application indicate otherwise".
      Just s | Just off <- St.sendResendFrom s ->
        let dataRoom = room - streamFrameOverhead sid off room
        -- no room for even a fin alone: the rest in the next packet
        -- (Fable's review of 4b-i, E1)
        in case (if dataRoom < 0 then Nothing else St.sendSlice dataRoom s) of
             Just (off', pieces, fin, s')
               | dataRoom >= minStreamFrame || not (St.sendResending s') ->
                   let len = fromIntegral (sum (map B.length pieces)) :: Word64
                       bytes = encodeStreamPieces sid off' pieces fin
                       c' = c { cSends = M.insert sid s' (cSends c)
                              , cSchedule = if St.sendWants s' then cSchedule c else Sch.done sid (cSchedule c) }
                   in go (room - B.length bytes) c' (bytes : out) (S.CarriedStream sid off' len fin : carried) (sid : rest)
             -- no room for it: the rest in the next packet
             _ -> go 0 c out carried []
      Just s ->
        let off = St.sendNext s
            credit = fromIntegral (min (fromIntegral (maxBound :: Int)) (cSendLimit c - cSentData c)) :: Int
            could = min (St.sendAvailable s) credit
            -- too much for the room with a Length: the frame goes last,
            -- without one
            fills = could > room - streamFrameOverhead sid off room
            dataRoom = room - (if fills then streamLastOverhead sid off else streamFrameOverhead sid off room)
            n = max 0 (min could dataRoom)
            (pieces, fin, s1) = St.sendTake n s
            -- the take reached the stream's limit with octets left (F3)
            blocked = St.sendBlocked s1
            s' = fromMaybe s1 blocked
            len = fromIntegral n :: Word64
            bytes = if fills then encodeStreamLast sid off pieces fin
                    else encodeStreamPieces sid off pieces fin
            c' = c { cSends = M.insert sid s' (cSends c), cSentData = cSentData c + len
                   , cSchedule = if St.sendWants s' then Sch.sent sid (cSchedule c) else Sch.done sid (cSchedule c)
                   , cStreamBlockedDue = if isJust blocked then Set.insert sid (cStreamBlockedDue c) else cStreamBlockedDue c }
            out' = bytes : out
            carried' = S.CarriedStream sid off len fin : carried
        in if could > dataRoom && dataRoom < minStreamFrame then go 0 c out carried []
           -- nothing this stream may send now: the connection's credit
           -- is spent, and it keeps its place
           else if n == 0 && not fin then go room c out carried rest
           else if fills then go 0 c' out' carried' []
           else go (room - B.length bytes) c' out' carried' rest

-- | R19's floor on a STREAM frame cut short by the packet's room.
minStreamFrame :: Int
minStreamFrame = 128

-- | As many of the frames, in order, as fit the room.
takeFitting :: Int -> [(a, ByteString)] -> [(a, ByteString)]
takeFitting room fs = case fs of
  f@(_, b) : rest | B.length b <= room -> f : takeFitting (room - B.length b) rest
  _ -> []

-- | Before a 1-RTT packet: the key update at three quarters of the
-- confidentiality limit, or at seven eighths, if an update cannot start,
-- no packet: 'packet' then asks for the close after this step's sending
-- (part 6). It gives whether the packet may be built, and whether it
-- should elicit an ACK: past three quarters, with nothing of the
-- generation acknowledged. The
-- three-PTO wait is a SHOULD, so at seven eighths it is skipped rather
-- than closing (review 1). A packet of the current generation must
-- have been acknowledged for the first update too, a rule stricter than
-- the MUST (review 6).
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.1
-- # An endpoint MUST NOT initiate a key update prior to having confirmed
-- # the handshake (Section 4.1.2).
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.1
-- # An endpoint MUST NOT initiate a
-- # subsequent key update unless it has received an acknowledgment for a
-- # packet that was sent protected with keys from the current key phase.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.5
-- # Endpoints SHOULD wait three times
-- # the PTO before initiating a key update after receiving an
-- # acknowledgment that confirms that the previous key update was
-- # received.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # Endpoints MUST count the number of encrypted packets for each set of
-- # keys.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # Endpoints MUST initiate a key update
-- # before sending more protected packets than the confidentiality limit
-- # for the selected AEAD permits.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # It is RECOMMENDED that endpoints immediately close the
-- # connection with a connection error of type AEAD_LIMIT_REACHED before
-- # reaching a state where key updates are not possible.
--
-- The close at seven eighths comes before that state; after it, the
-- closing state, as for the integrity limit (in input').
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # If a key update is not possible or
-- # integrity limits are reached, the endpoint MUST stop using the
-- # connection and only send stateless resets in response to receiving
-- # packets.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # If the total number of encrypted packets with the same key
-- # exceeds the confidentiality limit for the selected AEAD, the endpoint
-- # MUST stop using those keys.
confidentiality :: Time -> S (Bool, Bool)
confidentiality now = do
  c <- get
  let sealed = K.sealedInPhase (cKeys c)
      limit = csConfidentialityLimit (cSettings c)
      startAt = limit - limit `div` 4
      closeAt = limit - limit `div` 8
      waited = maybe False (\t -> now >= addDuration t (threePto c)) (cPhaseAcked c)
  case K.startUpdate (cKeys c) of
    Just (keys', actions)
      | sealed >= startAt, cState c == Confirmed, isJust (cPhaseAcked c), waited || sealed >= closeAt -> do
          modify (\c' -> c' { cKeys = keys', cPhaseAcked = Nothing })
          mapM_ keyAction actions
          pure (True, False)
    _ | sealed >= closeAt -> pure (False, False)
      | otherwise -> pure (True, sealed >= startAt && cState c == Confirmed && isNothing (cPhaseAcked c))

-- | A level's space with the number due to be skipped skipped, and
-- whether one was.
dueSkipped :: Time -> Level -> Conn -> (Bool, Space)
dueSkipped now lvl c =
  let sp = spaceOf lvl c
      skipping = lvl == ApplicationSpace && S.skipDue sp
  in (skipping, if skipping then S.skipNumber now sp else sp)

-- | The next packet's number, and its encoded length from the largest
-- acknowledged (RFC 9000 Section 17.1).
numbered :: Space -> (Word64, Int)
numbered sp = let pn = S.nextPacketNumber sp in (pn, packetNumberLengthFor pn (S.largestAcked sp))

-- | A packet's header, given the payload's length, tag included; the
-- Length adds the packet number's octets.
packetHeader :: Conn -> Level -> Bool -> Int -> Word64 -> Int -> ByteString
packetHeader c lvl phase pnLen pn len = case lvl of
  InitialSpace -> longHeader Initial peer ours token pnLen pn len
  HandshakeSpace -> longHeader Handshake peer ours B.empty pnLen pn len
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.4
  -- # It is RECOMMENDED that
  -- # endpoints set the spin bit to a random value either chosen
  -- # independently for each packet or chosen independently for each
  -- # connection ID.
  --
  -- Disabled (docs/quic-design.md, "The spin bit, disabled"): a random
  -- bit for each of the peer's connection IDs ('peerIdsNow').
  ApplicationSpace -> shortHeader peer (pSpin (cPath c)) phase pnLen pn
  where
    ConnectionId peer = pPeerId (cPath c)
    ConnectionId ours = cOurId c
    token = if cRole c == Client then cToken c else B.empty

-- | The highest level we can send at: write keys, not discarded.
highestWritable :: Conn -> Maybe Level
highestWritable c = case [ l | l <- [ApplicationSpace, HandshakeSpace, InitialSpace]
                             , isJust (K.writeKey l (cKeys c)), l `notElem` cDiscarded c ] of
  l : _ -> Just l
  [] -> Nothing

-- | CRYPTO has no flow control: its 'St.Send' is given the largest
-- offset a frame can carry (RFC 9000 Section 19.6, a variable-length
-- integer), which 'St.sendAvailable' can count in an Int.
cryptoLimit :: Word64
cryptoLimit = 2 ^ (62 :: Int) - 1

-- | CRYPTO frames filling the room from a level's octets: what was lost
-- first, then new (step 4, part 4b); each frame's type, offset and
-- length come out of the room (review S1). The octets, what they
-- carried, and the level's octets after.
cryptoFrames :: Int -> St.Send -> (ByteString, [S.Carried], St.Send)
cryptoFrames room0 s0 = go room0 s0 [] []
  where
    -- the frame's own octets: the type, the offset, the length (at most
    -- two octets: every datagram is far below 16384, the largest a path
    -- MTU probe tries being 1472, 'PM.probeSizes')
    overhead = 1 + 8 + 2
    go room s out carried = case next (room - overhead) s of
      Just (off, pieces, s') | not (null pieces) ->
        let d = B.concat pieces
            b = encodeFrame (F.Crypto off d)
        in go (room - B.length b) s' (b : out) (S.CarriedCrypto off (fromIntegral (B.length d)) : carried)
      _ -> (B.concat (reverse out), reverse carried, s)
    next n s = case St.sendSlice n s of
      Just (off, pieces, _, s') -> Just (off, pieces, s')
      Nothing | n > 0 -> let (pieces, _, s') = St.sendTake n s in Just (St.sendNext s, pieces, s')
      Nothing -> Nothing

------------------------------------------------------------------------
-- What the shell and the tests read

connRole :: Conn -> Role
connRole = cRole

connState :: Conn -> State
connState = cState

connOriginalDcid :: Conn -> ConnectionId
connOriginalDcid = cOriginalDcid

connOurId :: Conn -> ConnectionId
connOurId = cOurId

connPeerId :: Conn -> ConnectionId
connPeerId = pPeerId . cPath

connOurIds :: Conn -> Ours
connOurIds = cOurIds

connPeerIds :: Conn -> Peers
connPeerIds = cPeerIds

-- | The tokens a stateless reset may end with, for the shell to compare
-- with a datagram whose first packet did not open: that of the peer's ID
-- in use on the path it came by, none once nothing would come of it.
connResetTokens :: PathInfo -> Conn -> [ResetToken]
connResetTokens info c = [ t | cState c < Draining, Just p <- [pathAt info c], Just t <- [tokenOf (cPeerIds c) p] ]

connPeerParameters :: Conn -> Maybe TransportParameters
connPeerParameters = cPeerParams

-- | Loss recovery's state (step 4, part 4a): for the tests and the
-- harness's model.
connRecovery :: Conn -> R.Recovery
connRecovery = cRecovery

connSpaces :: Conn -> Spaces
connSpaces = cSpaces

-- | A level's CRYPTO from TLS, kept until acknowledged; none once the
-- level is discarded.
connCrypto :: Level -> Conn -> Maybe St.Send
connCrypto lvl = M.lookup lvl . cCrypto

-- | For the shell's oracle (step 4, part 4a-iii): the datagrams a PTO's
-- probes are still owed, during which the timer does not fire again.
connProbesOwed :: Conn -> Int
connProbesOwed = cProbes

-- | When the handshake was confirmed (persistent congestion's gate).
connConfirmedAt :: Conn -> Maybe Time
connConfirmedAt = cConfirmedAt

-- | Why the last send stopped (the application-limited verdict).
connSendStop :: Conn -> SendStop
connSendStop = cSendStop

-- | The datagrams the path carries, and the search for larger (4e).
connPathMtu :: Conn -> PathMtu
connPathMtu = pMtu . cPath

-- | For the same: the octets the amplification limit allows ('maxBound'
-- if none).
connAllowance :: Conn -> Int
connAllowance = allowance

-- | A path, for the tests and the harness's model.
data PathView = PathView
  { viewInfo       :: !PathInfo
  , viewReceived   :: !Int
  , viewSent       :: !Int
  , viewValidated  :: !Bool
  , viewValidation :: !(Maybe PV.Validation)
  , viewNumber     :: !(Maybe Word64)
  , viewMtu        :: !PathMtu
  , viewPeerId     :: !ConnectionId
  , viewContext    :: !S.ContextId
  , viewOwes       :: !Bool
  , viewHome       :: !Bool
  , viewAwaited    :: !Bool                  -- ^ the peer has moved there, and we have no ID to follow with
  } deriving (Eq, Show)

-- | The paths, the one in use first.
connPaths :: Conn -> [PathView]
connPaths c =
  [ PathView { viewInfo = pInfo p, viewReceived = pReceived p, viewSent = pSent p, viewValidated = pValidated p
             , viewValidation = pValidation p, viewNumber = pNumber p, viewMtu = pMtu p, viewPeerId = pPeerId p, viewContext = pContext p
             , viewOwes = isJust (pOwes p), viewHome = pHome p, viewAwaited = cMoving c == Just (pInfo p) }
  | p <- paths c ]

-- | For the same: the room a probe at a level needs.
connProbeSize :: Conn -> Level -> Int
connProbeSize = probeSize

-- | When the idle timeout would end the connection, for the tests: the
-- 'Deadline' is the earliest of every timer.
connIdleAt :: Conn -> Maybe Time
connIdleAt = idleAt

connSpace :: Level -> Conn -> Space
connSpace = spaceOf

connKeys :: Conn -> Keys
connKeys = cKeys

connReceived :: Conn -> Int
connReceived = pReceived . cPath

connValidated :: Conn -> Bool
connValidated = pValidated . cPath

connDiscarded :: Conn -> [Level]
connDiscarded = cDiscarded

connBuffered :: Conn -> Int
connBuffered = length . cBuffered

connSent :: Conn -> Int
connSent = pSent . cPath

-- | Octets held for sending: the connection's count, and the sum over
-- the sending parts, which it must equal.
connHeld :: Conn -> (Int, Int)
connHeld c = (cHeld c, sum (map St.sendHeld (M.elems (cSends c))))

-- | The connection's receive flow control: what the peer has used (the
-- sum of the largest offsets), our limit (the MAX_DATA sent), and the
-- credit given back.
connCredit :: Conn -> (Word64, Word64, Word64)
connCredit c = (cFlowReceived c, cFlowAdvertised c, cFlowCredited c)

-- | For tests: the tables and sets that name a stream (none once it is
-- freed, 'forgetStream').
connMentions :: Word64 -> Conn -> [String]
connMentions sid c =
  [ name | (name, True) <- [ ("cSends", M.member sid (cSends c)), ("cStreams", M.member sid (cStreams c))
                           , ("cSchedule", Sch.member sid (cSchedule c)), ("cWaiting", Set.member sid (cWaiting c))
                           , ("cResetDue", Set.member sid (cResetDue c)), ("cStopDue", M.member sid (cStopDue c))
                           , ("cStreamBlockedDue", Set.member sid (cStreamBlockedDue c))
                           , ("cStreamDataDue", Set.member sid (cStreamDataDue c)) ] ]
