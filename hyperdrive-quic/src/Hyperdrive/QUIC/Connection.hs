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
  , connPeerParameters
  , connSpace
  , connKeys
  , connReceived
  , connValidated
  , connDiscarded
  , connBuffered
  , connSent
  , takeFitting
  ) where

import Control.Monad (forM_, unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Bits (shiftL, (.&.))
import Data.List (sortOn)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import Data.Word (Word64, Word8)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame (Frame, FrameError(..), decodeFrames, encodeFrame, encodeStreamLast, encodeStreamPieces, streamFrameOverhead, streamLastOverhead)
import qualified Hyperdrive.QUIC.Frame as F
import Hyperdrive.QUIC.Keys (KeyAction(..), KeyId, Keys, ReadChoice(..))
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..), decodePacketNumber, keyPhase, longHeader,
                               packetNumberLengthFor, reservedBitsClear, shortHeader)
import Hyperdrive.QUIC.Space (Received(..), Space, SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import qualified Hyperdrive.QUIC.Stream as St
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Hyperdrive.Priority (defaultPriority)
import Hyperdrive.Schedule (Schedule)
import qualified Hyperdrive.Schedule as Sch

data Conn = Conn
  { cRole          :: !Role
  , cSettings      :: !ConnSettings
  , cState         :: !State
  , cPath          :: !PathInfo
  , cInitial       :: !Space
  , cHandshake     :: !Space
  , cApplication   :: !Space
  , cKeys          :: !Keys
  , cDiscarded     :: ![Level]               -- ^ levels whose keys are gone (RFC 9001 Section 4.9)
  , cOurId         :: !ConnectionId          -- ^ our Source Connection ID
  , cPeerId        :: !ConnectionId          -- ^ the Destination Connection ID we send to
  , cOriginalDcid  :: !ConnectionId          -- ^ the client's first Destination Connection ID
  , cRetryScid     :: !(Maybe ConnectionId)
  , cResetToken    :: !(Maybe ResetToken)    -- ^ a server's, for its parameters
  , cPeerKnown     :: !Bool                  -- ^ the peer's Source Connection ID is fixed (RFC 9000 Section 7.2)
  , cRetrySeen     :: !Bool                  -- ^ a client acted on a Retry
  , cToken         :: !ByteString            -- ^ a client's Initial token, from a Retry
  , cClientHello   :: !ByteString            -- ^ a client's Initial CRYPTO, kept for a Retry (review E5)
  , cReceived      :: !Int                   -- ^ octets received, for the amplification limit
  , cSent          :: !Int                   -- ^ octets sent, likewise
  , cValidated     :: !Bool                  -- ^ the peer's address (RFC 9000 Section 8.1)
  , cSpin          :: !Bool                  -- ^ the spin bit we send, random for the connection ID
  , cBuffered      :: ![(PathInfo, Time, ByteString)]   -- ^ early 1-RTT packets, newest first
  , cPeerParams    :: !(Maybe TransportParameters)
  , cTlsDone       :: !Bool
  , cTlsFreed      :: !Bool                  -- ^ a server freed TLS at confirmation
  , cSendDone      :: !Bool                  -- ^ a server's HANDSHAKE_DONE still to send
  , cGotDone       :: !Bool                  -- ^ a client received HANDSHAKE_DONE
  , cPing          :: !Bool                  -- ^ a 'Probe''s PING still to send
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
  , cFlowLimit     :: !Word64                -- ^ the MAX_DATA we have sent: the initial one first
  , cFlowCredited  :: !Word64                -- ^ connection credit given back
  , cMaxDataDue    :: !Bool                  -- ^ a raised MAX_DATA to send
  , cStreamDataDue :: !(Set.Set Word64)      -- ^ streams with a raised MAX_STREAM_DATA to send
  , cStreamPieces  :: !Int                   -- ^ out-of-order pieces held across the streams (Q9, R17)
  , cSends         :: !(M.Map Word64 St.Send) -- ^ the streams' sending parts (part 3b-i)
  , cSchedule      :: !(Schedule Word64)      -- ^ the streams with something their own limits let them send
  , cWaiting       :: !(Set.Set Word64)       -- ^ streams whose last 'StreamSend' is not yet answered (R12)
  , cHeld          :: !Int                    -- ^ octets held across the sending parts (Q9)
  , cSentData      :: !Word64                 -- ^ new octets sent on all streams: the sum of their offsets
  , cSendLimit     :: !Word64                 -- ^ the peer's limit on that sum: its initial_max_data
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

blank :: Role -> ConnSettings -> Time -> PathInfo -> ConnectionId -> ConnectionId -> ConnectionId -> Bool -> Conn
blank role settings now path ours peer original spin = Conn
  { cRole = role, cSettings = settings, cState = Handshaking, cPath = path
  , cInitial = S.newSpace InitialSpace, cHandshake = S.newSpace HandshakeSpace
  , cApplication = S.newSpace ApplicationSpace, cKeys = K.noKeys, cDiscarded = []
  , cOurId = ours, cPeerId = peer, cOriginalDcid = original, cRetryScid = Nothing
  , cResetToken = Nothing, cPeerKnown = False, cRetrySeen = False, cToken = B.empty
  , cClientHello = B.empty, cReceived = 0, cSent = 0, cValidated = False, cSpin = spin, cBuffered = []
  , cPeerParams = Nothing, cTlsDone = False, cTlsFreed = False, cSendDone = False, cGotDone = False, cPing = False
  , cNow = now, cIdleFrom = now, cStarted = now, cElicitingSent = False, cEnd = Nothing, cEndReason = Nothing
  , cCloseSize = 0, cCloseSent = False, cEntryDatagram = False, cAnswerCount = 0
  , cPreviousUntil = Nothing, cPhaseAcked = Nothing, cLimitClose = False
  , cStreams = M.empty, cPeerNext = (0, 0), cFlowReceived = 0
  , cFlowLimit = tpInitialMaxData (csParameters settings), cFlowCredited = 0
  , cMaxDataDue = False, cStreamDataDue = Set.empty, cStreamPieces = 0
  , cSends = M.empty, cSchedule = Sch.empty, cWaiting = Set.empty, cHeld = 0, cSentData = 0, cSendLimit = 0 }

-- | A server connection. Its Initial keys come from the client's
-- original Destination Connection ID, or after a Retry from the Retry's
-- Source Connection ID (RFC 9001 Section 5.2).
newConn :: ConnSettings -> Time -> NewConn -> (Conn, [Output])
newConn settings now nc =
  let (ours, token) = ncOurId nc
      c = (blank Server settings now (ncPath nc) ours (ncClientScid nc) (ncOriginalDcid nc) (ncSpin nc))
            { cRetryScid = ncRetryScid nc, cResetToken = Just token
            , cPeerKnown = True, cValidated = ncValidated nc }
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
      ( blank Client settings now (clPath cs) (clScid cs) (clDcid cs) (clDcid cs) (clSpin cs)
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
-- with which key. The datagram's size, the Destination Connection ID of
-- its first packet, and the packet as parsed (review G5, S3).
admitPacket :: Conn -> Int -> ByteString -> Packet -> Admit
admitPacket c size firstDcid p
  | cState c >= Draining = Refuse AfterClose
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
    ConnectionId our = cOurId c
    ConnectionId original = cOriginalDcid c
    dcid = packetDcid p
    -- a server takes Initials sent to the client's original ID, or to the
    -- Retry's, until it has answered
    ours = dcid == our
      || (cRole c == Server && packetType p == Initial
          && (dcid == original || Just (ConnectionId dcid) == cRetryScid c))
    ConnectionId peer = cPeerId c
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
         ReadWith k gen -> OpenWith k (Opening lvl pn gen first (ConnectionId (packetScid p)))
         NoReadKey -> DropPacket NoKeysYet

------------------------------------------------------------------------
-- The step

step :: Time -> Input -> Conn -> (Conn, [Output])
step now input c
  | cState c == Ended = (c, [ Dropped AfterClose | isPacket input ])
  | otherwise = run steps c { cNow = now }
  where
    steps = do
      expire now
      ended <- (== Ended) . cState <$> get
      if ended then when (isPacket input) (emit (Dropped AfterClose)) else do
        ((), outs) <- held (input' now input)
        mapM_ emit outs
        c1 <- get
        -- closing sends only its close, from the packet path (part 4
        -- review E4); draining sends nothing
        when (cState c1 < Closing && not (any asksTls outs)) (send now)
        -- after the Transmit, whose packets were sealed with the keys
        -- the close discards (part 6, review 5)
        c2 <- get
        when (cLimitClose c2 && cState c2 < Closing) (closeUs aeadLimitReached Nothing "confidentiality limit")
        c3 <- get
        unless (cState c3 == Ended) (deadline now)
    isPacket i = case i of
      PacketOpened {} -> True
      _ -> False
    -- the step that takes TLS's answer sends instead: keys are installed
    -- and discarded there, so no packet is sealed with a key that goes
    -- (review E4); the shell answers every 'TlsProvide' with a 'Tls'
    -- step, events or none
    asksTls o = case o of
      TlsProvide {} -> True
      _ -> False

input' :: Time -> Input -> S ()
input' now input = case input of
  DatagramArrived _ n -> modify (\c -> c { cReceived = cReceived c + n, cEntryDatagram = False })
  PacketOpened path op payload -> do
    st <- cState <$> get
    case st of
      Closing -> closingPacket op payload
      Draining -> emit (Dropped AfterClose)
      _ -> opened now path op payload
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
  Probe -> modify (\c -> c { cPing = True })
  StreamConsumed (StreamId sid) n -> do
    c <- get
    case M.lookup sid (cStreams c) of
      -- a stream unknown, or no longer anyone's to consume, is ignored
      Nothing -> pure ()
      Just r -> do
        let (credit, raised, r') = St.recvConsumed (fromIntegral (max 0 n)) r
        modify (\c' -> creditBack credit c'
                         { cStreams = M.insert sid r' (cStreams c')
                         , cStreamDataDue = maybe id (const (Set.insert sid)) raised (cStreamDataDue c') })
  StreamSend (StreamId sid) ds fin -> streamSend sid ds fin
  Shutdown code phrase -> enterClosing (ApplicationCode code) phrase

-- | The application's octets for a stream (R12, as HTTP/2's C5): taken
-- whatever their size, and answered by one 'StreamWritable', at once
-- while the stream and the connection hold less than Q9's bounds, else
-- when acknowledgements free room. While a send waits for its answer
-- only the fin may come, without octets. Ignored once closing. Nothing
-- may follow the fin:
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.5
-- # An endpoint MUST NOT send data on a stream at or beyond the final
-- # size.
streamSend :: Word64 -> [ByteString] -> Bool -> S ()
streamSend sid ds fin = do
  c <- get
  let octets = any (not . B.null) ds
      waiting = sid `Set.member` cWaiting c
  case M.lookup sid (cSends c) of
    _ | cState c >= Closing -> pure ()
    Just s
      | St.sendFin s -> misuse (SentAfterFin (StreamId sid))
      | waiting && (octets || not fin) -> misuse (SentBeforeWritable (StreamId sid))
      | otherwise -> do
          let s' = St.sendAppend ds fin s
              c1 = c { cSends = M.insert sid s' (cSends c)
                     , cHeld = cHeld c + St.sendHeld s' - St.sendHeld s
                     , cSchedule = if St.sendWants s' then Sch.insert sid defaultPriority (cSchedule c) else cSchedule c
                     , cWaiting = Set.delete sid (cWaiting c) }
              room = roomOf sid c1
          modify (const c1)
          if fin then pure ()
          else if room > 0 then emit (StreamWritable (StreamId sid) room)
          else modify (\c' -> c' { cWaiting = Set.insert sid (cWaiting c') })
    Nothing
      | not (ourStream c sid), St.isUnidirectional sid -> misuse (SentOnReceiveOnly (StreamId sid))
      | otherwise -> misuse (SentOnUnopened (StreamId sid))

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

-- | The probe timeout before step 4's RTT estimate: the initial RTT as
-- the smoothed RTT, half of it as the variance, and the peer's
-- max_ack_delay once confirmed.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.1
-- # PTO = smoothed_rtt + max(4*rttvar, kGranularity) + max_ack_delay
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
pto c =
  let Duration rtt = csInitialRtt (cSettings c)
      Duration granularity = milliseconds 1
      Duration ackDelay
        | cState c == Confirmed = milliseconds (maybe 25 tpMaxAckDelay (cPeerParams c))
        | otherwise = Duration 0
  in Duration (rtt + max (4 * (rtt `div` 2)) granularity + ackDelay)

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
  c <- get
  -- both silent; the earlier one's reason, and on a tie the deadline's
  -- (sortOn is stable)
  let timers = sortOn fst [ (t, r) | (Just t, r) <- [(handshakeAt c, HandshakeTimeout), (idleAt c, IdleTimeout)] ]
  case cState c of
    st | st == Closing || st == Draining, Just e <- cEnd c, now >= e ->
           end (fromMaybe IdleTimeout (cEndReason c))
       | st < Closing, (t, r) : _ <- timers, now >= t -> end r
       | otherwise -> pure ()

-- | The connection's end: every key freed (review G7), then 'Closed'
-- and the endpoint told.
end :: CloseReason -> S ()
end reason = do
  c <- get
  let (keys', actions) = K.discardAll (cKeys c)
  -- the spaces emptied as a discarded level's are: whoever holds the
  -- ended connection does not hold its sent packets and CRYPTO
  -- (space-leak review L-6)
  modify (\c' -> foldr (\lvl -> setSpace lvl (S.newSpace lvl))
                       c' { cState = Ended, cKeys = keys', cBuffered = [], cEnd = Nothing }
                       [InitialSpace, HandshakeSpace, ApplicationSpace])
  mapM_ keyAction actions   -- every key freed
  emit (Closed reason)
  emit (ToEndpoint ConnClosed)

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
          (keys', actions) = K.discardForClosing (cKeys c')
      emit (SealClose dg)
      modify (\c'' -> c'' { cState = Closing, cKeys = keys', cBuffered = [], cEnd = Just until'
                          , cEndReason = Just (ClosedByUs code phrase), cCloseSize = datagramSize dg
                          , cEntryDatagram = True, cAnswerCount = 0 })
      mapM_ keyAction actions   -- the write keys, after the close is sealed
      sendClose
      emit (ClosingUntil until')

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
          payload = frames <> B.replicate (4 - pnLen - B.length frames) 0
          sp' = S.packetSent (cNow c) False (if lvl == ApplicationSpace then Just (K.writeGeneration (cKeys c)) else Nothing) sp
      modify $ \c' -> (setSpace lvl sp' c')
        { cKeys = (if lvl == ApplicationSpace then K.sealed else id) (cKeys c') }
      pure (Just (Built lvl key pn pnLen (packetHeader c lvl phase pnLen pn) payload False))

-- | The kept close, if it has been built and the amplification limit
-- lets it go.
sendClose :: S ()
sendClose = do
  c <- get
  when (cCloseSize c > 0 && cCloseSize c <= allowance c) $ do
    modify (\c' -> c' { cSent = cSent c' + cCloseSize c', cCloseSent = True })
    emit (SendClose (cPath c))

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
        (keys', actions) = K.discardAll (cKeys c)
    modify (\c' -> c' { cState = Draining, cKeys = keys', cBuffered = [], cEnd = Just until'
                      , cEndReason = if fromClosing then cEndReason c' else Just reason })
    mapM_ keyAction actions   -- every key, at once
    emit (DrainingUntil until')

-- | The earliest timer: closing's or draining's end; otherwise the ACK
-- timer, the idle timeout and the handshake's deadline.
deadline :: Time -> S ()
deadline now = do
  c <- get
  let ackAt = case S.ackOwed (csAckDelay (cSettings c)) (cApplication c) of
        S.AckAt t | t > now, ApplicationSpace `notElem` cDiscarded c -> Just t
        _ -> Nothing
      timers
        | cState c >= Closing = [cEnd c]
        | otherwise = [ackAt, idleAt c, handshakeAt c, cPreviousUntil c]
  case [ t | Just t <- timers ] of
    [] -> pure ()
    ts -> emit (Deadline (minimum ts))

keyAction :: KeyAction -> S ()
keyAction a = emit $ case a of
  DeriveNext k -> DeriveNextKeys k
  Discard k -> KeysDiscard k

spaceOf :: Level -> Conn -> Space
spaceOf l c = case l of
  InitialSpace -> cInitial c
  HandshakeSpace -> cHandshake c
  ApplicationSpace -> cApplication c

setSpace :: Level -> Space -> Conn -> Conn
setSpace l sp c = case l of
  InitialSpace -> c { cInitial = sp }
  HandshakeSpace -> c { cHandshake = sp }
  ApplicationSpace -> c { cApplication = sp }

-- | A level's keys and space gone (RFC 9001 Section 4.9): its owed ACK,
-- its sent packets and its CRYPTO with it.
discardLevel :: Level -> S ()
discardLevel lvl = do
  c <- get
  unless (lvl `elem` cDiscarded c) $ do
    let (keys', actions) = K.discardLevel lvl (cKeys c)
    modify (\c' -> setSpace lvl (S.newSpace lvl) c' { cKeys = keys', cDiscarded = lvl : cDiscarded c' })
    mapM_ keyAction actions

------------------------------------------------------------------------
-- A packet opened

-- | Why the processing of a packet stopped.
data Stop
  = Fail !TransportError !(Maybe Word64) !String
  | PeerClosed !CloseReason

opened :: Time -> PathInfo -> Opening -> ByteString -> S ()
opened now _ op payload = do
  c <- get
  let lvl = opLevel op
  if lvl `elem` cDiscarded c then emit (Dropped KeysDiscarded) else
    case received now op payload c of
      Left (PeerClosed reason) -> enterDraining reason
      Left (Fail code ft why)
        -- an Initial is not authenticated: dropped, so a forged one cannot
        -- end the connection (step 2's precedence; review C3)
        | lvl == InitialSpace -> emit (Dropped ForgeableInitial)
        | otherwise -> closeUs code ft why
      Right Nothing -> emit (Dropped DuplicatePacket)
      Right (Just (c', outs)) -> do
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
          modify (\c'' -> c'' { cValidated = True })
          discardLevel InitialSpace
        confirmIfDone

-- | The packet's whole effect, or why it stops; Nothing for a duplicate.
-- Pure, so a dropped Initial leaves nothing behind.
received :: Time -> Opening -> ByteString -> Conn -> Either Stop (Maybe (Conn, [Output]))
received now op payload c = do
  let lvl = opLevel op
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
  -- # An endpoint MUST treat receipt of a packet that has a non-zero value
  -- # for these bits after removing both packet and header protection as
  -- # a connection error of type PROTOCOL_VIOLATION.
  unless (reservedBitsClear (opFirst op)) $ Left (Fail protocolViolation Nothing "reserved bits set")
  frames <- either (\e -> Left (Fail (frameErrorCode e) (Just (frameErrorType e)) (frameErrorReason e))) Right
              (decodeFrames (packetTypeOf lvl) payload)
  case S.receivePacket now (opNumber op) (any S.isAckEliciting frames) (spaceOf lvl c) of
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
      (c4, outs) <- foldFrames lvl carrying frames c3
      Right (Just (c4, outs0 ++ outs))
  where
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
          c' { cPeerId = opScid op, cPeerKnown = True }
      | otherwise = c'

-- | The frames in order; for 1-RTT, with the generation of the keys
-- that sealed their packet.
foldFrames :: Level -> Maybe Word64 -> [Frame] -> Conn -> Either Stop (Conn, [Output])
foldFrames lvl carrying = go []
  where
    go acc [] c = Right (c, reverse acc)
    go acc (f : fs) c = frame lvl carrying f c >>= \(c', outs) -> go (reverse outs ++ acc) fs c'

frame :: Level -> Maybe Word64 -> Frame -> Conn -> Either Stop (Conn, [Output])
frame lvl carrying f c = case f of
  F.Padding _ -> Right (c, [])
  F.Ping -> Right (c, [])
  F.Ack _ _ ranges _ -> case S.ackReceived ranges (spaceOf lvl c) of
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-13.1
    -- # An endpoint SHOULD treat receipt of an acknowledgment for a packet it
    -- # did not send as a connection error of type PROTOCOL_VIOLATION, if it
    -- # is able to detect the condition.
    Left _ -> Left (Fail protocolViolation (Just 0x02) "an ACK of a packet never sent")
    Right (acked, sp)
      -- = https://www.rfc-editor.org/rfc/rfc9001#section-6.2
      -- # An endpoint that receives an acknowledgment that is carried in a
      -- # packet protected with old keys where any acknowledged packet was
      -- # protected with newer keys MAY treat that as a connection error of
      -- # type KEY_UPDATE_ERROR.
      | Just g <- carrying, any (\p -> maybe False (> g) (S.sentKeyGen p)) acked ->
          Left (Fail keyUpdateError (Just 0x02) "an ACK under old keys of a packet under newer ones")
      | otherwise ->
          let gen = K.writeGeneration (cKeys c)
              first = isNothing (cPhaseAcked c) && any (\p -> S.sentKeyGen p == Just gen) acked
          in Right (streamsAcked acked (setSpace lvl sp c) { cPhaseAcked = if first then Just (cNow c) else cPhaseAcked c })
  F.Crypto off d -> case S.cryptoReceived off d (spaceOf lvl c) of
    Left S.CryptoBufferExceeded -> Left (Fail cryptoBufferExceeded (Just 0x06) "CRYPTO past 16 KiB held")
    Left _ -> Left (Fail protocolViolation (Just 0x06) "CRYPTO past the end of a level TLS has left")
    Right (new, sp)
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
  F.Stream sid off d fin -> streamFrame 0x08 sid c >>= \(c', outs) -> streamData sid off d fin c' outs
  F.ResetStream sid e size -> streamFrame 0x04 sid c >>= \(c', outs) -> streamReset sid e size c' outs
  F.StreamDataBlocked sid _ -> streamFrame 0x15 sid c
  F.MaxStreamData sid _ -> streamFrame 0x11 sid c       -- our sending part: part 3b
  F.StopSending sid _ -> streamFrame 0x05 sid c         -- likewise
  -- Our own flow control, connection IDs and paths are later steps'
  -- (docs/quic-design.md, step 2 part 3, D4): checked by the decoder,
  -- acknowledged, otherwise ignored until then.
  _ -> Right (c, [])

------------------------------------------------------------------------
-- Streams (step 3)

-- | A stream frame's stream, checked against the table of errors (R6)
-- and opened if it is the peer's and new (R14): the peer's streams up to
-- it, lowest first. Frames for our own streams, which part 3b-ii
-- creates, are STREAM_STATE_ERROR until then; on the peer's unidirectional
-- streams, which only it sends on, MAX_STREAM_DATA and STOP_SENDING are
-- too. The frame type names the frame in the close: 0x08 for every
-- STREAM frame (0x08-0x0f), since the decoder keeps no type octet, as
-- in ngtcp2.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # The receiving part of a stream initiated by a peer (types 1 and 3 for
-- # a client, or 0 and 2 for a server) is created when the first STREAM,
-- # STREAM_DATA_BLOCKED, or RESET_STREAM frame is received for that
-- # stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.6
-- # Endpoints MUST NOT exceed the limit set by their peer.  An endpoint
-- # that receives a frame with a stream ID exceeding the limit it has
-- # sent MUST treat this as a connection error of type
-- # STREAM_LIMIT_ERROR; see Section 11 for details on error handling.
--
-- Our own streams, none created yet, and the send-only ones among
-- them:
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
  | ours = Left (Fail streamStateError (Just ft) "a frame for a stream of ours not yet opened")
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
    limit = if uni then tpInitialMaxStreamsUni params else tpInitialMaxStreamsBidi params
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
    Left e -> Left (recvFail 0x08 e)
    Right (got, r') -> do
      c' <- flowReceived 0x08 (St.gotNew got) c
      pieces <- piecesHeld 0x08 r r' c'
      let delivered = [ StreamData (StreamId sid) (St.gotData got) (St.gotFin got)
                      | not (B.null (St.gotData got)) || St.gotFin got ]
      Right (creditBack (St.gotCredit got) (sizeKnown sid r' pieces), outs ++ delivered)

-- | A stream's receiving part kept; once its final size is known, no
-- MAX_STREAM_DATA for it is owed any more (R8).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.3
-- # The receiver only sends MAX_STREAM_DATA frames in the "Recv" state.
sizeKnown :: Word64 -> St.Recv -> Conn -> Conn
sizeKnown sid r c = c
  { cStreams = M.insert sid r (cStreams c)
  , cStreamDataDue = if isJust (St.recvFinal r) then Set.delete sid (cStreamDataDue c) else cStreamDataDue c }

-- | A RESET_STREAM: its final size checked and charged to the
-- connection; the stream's credit back at once (R2); the application
-- told, unless everything was already delivered (R15).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.5
-- # The receiver MUST use the final size of the stream to
-- # account for all bytes sent on the stream in its connection-level flow
-- # controller.
streamReset :: Word64 -> Word64 -> Word64 -> Conn -> [Output] -> Either Stop (Conn, [Output])
streamReset sid e size c outs = case M.lookup sid (cStreams c) of
  Nothing -> Right (c, outs)
  Just r -> case St.recvReset size r of
    Left err -> Left (recvFail 0x04 err)
    Right (St.ResetIgnored, r') -> Right (c { cStreams = M.insert sid r' (cStreams c) }, outs)
    Right (St.ResetTaken new credit, r') -> do
      c' <- flowReceived 0x04 new c
      let c'' = sizeKnown sid r' c' { cStreamPieces = cStreamPieces c' - St.recvPieces r }
      Right (creditBack credit c'', outs ++ [StreamResetByPeer (StreamId sid) e])

-- | The stream ranges the newly acknowledged packets carried: each
-- stream's acknowledged prefix grows ('StreamAcknowledged'), what it
-- passes is freed, and the streams waiting for room that now have some
-- are answered ('StreamWritable', R12).
streamsAcked :: [S.SentPacket] -> Conn -> (Conn, [Output])
streamsAcked acked c0 =
  let ranges = [ r | p <- acked, r <- S.sentCarried p ]
      (c1, freed) = foldl' one (c0, M.empty) ranges
      one (c, fr) (S.CarriedStream sid off len fin) = case M.lookup sid (cSends c) of
        Nothing -> (c, fr)
        Just s ->
          let (n, s') = St.sendAcked off len fin s
          in if n == 0 then (c { cSends = M.insert sid s' (cSends c) }, fr)
             else (c { cSends = M.insert sid s' (cSends c), cHeld = cHeld c - n }, M.insertWith (+) sid n fr)
      (c2, writable) = answerWaiting c1
  in (c2, [ StreamAcknowledged (StreamId sid) n | (sid, n) <- M.toAscList freed ] ++ writable)

-- | The streams waiting for room that now have some, answered
-- ('StreamWritable', R12) and no longer waiting: after acknowledgements,
-- and (3b-ii) when a reset stream's held data leaves the room.
answerWaiting :: Conn -> (Conn, [Output])
answerWaiting c =
  let ready = [ sid | sid <- Set.toAscList (cWaiting c), roomOf sid c > 0 ]
      c' = c { cWaiting = foldr Set.delete (cWaiting c) ready }
  in (c', [ StreamWritable (StreamId sid) (roomOf sid c') | sid <- ready ])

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
flowReceived :: Word64 -> Word64 -> Conn -> Either Stop Conn
flowReceived ft new c
  | total > cFlowLimit c = Left (Fail flowControlError (Just ft) "past the connection's data limit")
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
    modify (\c' -> c' { cState = Confirmed })
    discardLevel HandshakeSpace   -- the client's, at confirmation

------------------------------------------------------------------------
-- TLS

tlsEvent :: TlsEvent -> S ()
tlsEvent ev = do
  c <- get
  when (cState c < Closing) $ case ev of
    TlsSend lvl d -> modify $ \c' ->
      let c'' = setSpace lvl (S.cryptoQueue d (spaceOf lvl c')) c'
      in if cRole c' == Client && lvl == InitialSpace then c'' { cClientHello = cClientHello c'' <> d } else c''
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
      ConnectionId peer = cPeerId c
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
                            , cSendLimit = tpInitialMaxData tp })
          when (cRole c == Server) $ do
            modify (\c' -> c' { cState = Confirmed, cTlsFreed = True, cSendDone = True })
            -- the Handshake ACK of the client's Finished goes with the
            -- keys: HANDSHAKE_DONE says the same (the survey, decided
            -- 2026-12-03)
            discardLevel HandshakeSpace
            emit HandshakeConfirmed
            emit (ToEndpoint HandshakeCompleted)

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
    | scid == cPeerId c -> emit (Dropped RetryDiscarded)
    | otherwise -> do
        -- the old Initial keys freed, new ones from the Retry's ID; the
        -- same ClientHello again from offset 0, the packet numbers kept
        --
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.3
        -- # A client MUST NOT reset the packet number for any packet number space
        -- # after processing a Retry packet.
        let (keys', actions) = K.discardLevel InitialSpace (cKeys c)
        modify $ \c' -> c'
          { cKeys = keys', cPeerId = scid, cRetryScid = Just scid, cToken = token, cRetrySeen = True
          , cInitial = S.cryptoResend (cClientHello c') (cInitial c') }
        mapM_ keyAction actions
        emit (InitialKeys scid)

------------------------------------------------------------------------
-- Sending (part 3.2)

-- | The largest datagram until path MTU discovery (step 4).
maxDatagram :: Int
maxDatagram = 1200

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
  (sent, keyActions) <- held (datagrams [])
  c <- get
  unless (null sent) $ emit (Transmit (cPath c) sent)
  mapM_ emit keyActions
  where
    datagrams acc = do
      d <- datagram now
      case d of
        Nothing -> pure (reverse acc)
        Just dg -> datagrams (dg : acc)

-- | What a server may still send to an unvalidated address.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8
-- # Therefore, after receiving packets from an address that is
-- # not yet validated, an endpoint MUST limit the amount of data it sends
-- # to the unvalidated address to three times the amount of data received
-- # from that address.
allowance :: Conn -> Int
allowance c
  | cRole c == Client || cValidated c = maxBound
  | otherwise =
      let limit = csAmplification (cSettings c) * cReceived c
      in maybe limit (min limit) (csFlightCap (cSettings c)) - cSent c

-- | Whether an ACK is due now at a level.
ackDue :: Time -> Conn -> Level -> Bool
ackDue now c lvl = case S.ackOwed (csAckDelay (cSettings c)) (spaceOf lvl c) of
  S.AckNow -> True
  S.AckAt t -> t <= now
  S.NoAckOwed -> False

-- | One datagram, if anything is owed and the limit allows it.
datagram :: Time -> S (Maybe OutDatagram)
datagram now = do
  c <- get
  let budget = min maxDatagram (allowance c)
      -- an ack-eliciting Initial must be padded to 1200; if the
      -- allowance cannot take that, only an ACK goes in an Initial
      -- (the survey of step 2, Q1; review C5)
      initialCrypto = budget >= maxDatagram
  packets <- fill budget initialCrypto [InitialSpace, HandshakeSpace, ApplicationSpace]
  if null packets then pure Nothing else do
    let built = pad (cRole c) packets
        dg = OutDatagram (map finish built)
    modify (\c' -> c' { cSent = cSent c' + datagramSize dg })
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
    -- # An endpoint also restarts its
    -- # idle timer when sending an ack-eliciting packet if no other ack-
    -- # eliciting packets have been sent since last receiving and processing
    -- # a packet.
    when (any bEliciting built && not (cElicitingSent c)) $
      modify (\c' -> c' { cIdleFrom = now, cElicitingSent = True })
    -- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.1
    -- # Thus, a client MUST discard Initial keys when it first sends a
    -- # Handshake packet and a server MUST discard Initial keys when it first
    -- # successfully processes a Handshake packet.
    when (cRole c == Client && any (\b -> bLevel b == HandshakeSpace) built) $
      discardLevel InitialSpace
    pure (Just dg)
  where
    fill _ _ [] = pure []
    fill room initialCrypto (lvl : rest) = do
      p <- packet now lvl room (lvl /= InitialSpace || initialCrypto)
      case p of
        Nothing -> fill room initialCrypto rest
        Just b -> (b :) <$> fill (room - builtSize b) initialCrypto rest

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
  in OutPacket (bKey b) (bNumber b) header (B.length header - bPnLen b) (bPayload b)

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
    short = maxDatagram - sum (map builtSize bs)

-- | One packet at a level, within the room, if the level has keys and
-- something is owed: an ACK, CRYPTO, a server's HANDSHAKE_DONE.
packet :: Time -> Level -> Int -> Bool -> S (Maybe Built)
packet now lvl room cryptoAllowed = do
  (allowed, needPing) <- if lvl == ApplicationSpace then confidentiality now else pure (True, False)
  c <- get
  let sp = spaceOf lvl c
  case K.writeKey lvl (cKeys c) of
    Nothing -> pure Nothing
    Just (key, phase)
      | lvl `elem` cDiscarded c -> pure Nothing
      | otherwise -> do
          let (pn, pnLen) = numbered sp
              header = packetHeader c lvl phase pnLen pn
              -- room for frames: the header (its Length takes two
              -- octets) and the tag
              frameRoom = room - B.length (header (pnLen + 2)) - tagLength
              ack = if ackDue now c lvl
                      then S.ackFrame now (fromIntegral (tpAckDelayExponent (csParameters (cSettings c)))) sp
                      else Nothing
              ackBytes = maybe B.empty encodeFrame ack
              done = lvl == ApplicationSpace && cSendDone c
              doneBytes = if done then encodeFrame F.HandshakeDone else B.empty
              -- a Probe's PING at the highest level with keys; in an
              -- Initial only if it may be padded, as Initial CRYPTO
              -- (part 3.3c review C2)
              -- and from three quarters of the confidentiality limit
              -- until a packet of the generation is acknowledged, a PING
              -- with each ACK: a side that only acknowledges would
              -- otherwise never have one of its packets acknowledged,
              -- and could never update (part 6)
              ping = (cPing c && cryptoAllowed && Just lvl == highestWritable c)
                     || (needPing && (isJust ack || done))
              pingBytes = if ping then encodeFrame F.Ping else B.empty
              -- the raised limits, newest values (step 3)
              control = takeFitting (frameRoom - B.length ackBytes - B.length pingBytes - B.length doneBytes)
                          (if lvl == ApplicationSpace then flowFrames c else [])
              controlBytes = B.concat (map snd control)
              sentControl = map fst control
              afterFixed = frameRoom - B.length ackBytes - B.length pingBytes - B.length doneBytes - B.length controlBytes
              (cryptoBytes, sp') =
                if cryptoAllowed then cryptoFrames afterFixed sp else (B.empty, sp)
              -- stream data last, in the room left (part 3b-i)
              (streamBytes, carried, cStream) =
                if lvl == ApplicationSpace then streamFrames (afterFixed - B.length cryptoBytes) c else (B.empty, [], c)
              frames = ackBytes <> pingBytes <> doneBytes <> controlBytes <> cryptoBytes <> streamBytes
              eliciting = done || ping || not (B.null cryptoBytes) || not (B.null controlBytes) || not (null carried)
          -- refused by the confidentiality limit: the close, if this
          -- packet had anything to carry (not for the send loop's last
          -- look, which finds nothing owed)
          if not allowed then Nothing <$ unless (B.null frames) (modify (\c' -> c' { cLimitClose = True }))
          else if frameRoom < 4 || B.null frames || afterFixed < 0 then pure Nothing else do
            -- = https://www.rfc-editor.org/rfc/rfc9001#section-5.4.2
            -- # To ensure that sufficient data is available for sampling, packets are
            -- # padded so that the combined lengths of the encoded packet number and
            -- # protected payload is at least 4 bytes longer than the sample required
            -- # for header protection.
            --
            -- The padding goes first: a STREAM frame without a Length
            -- runs to the packet's end.
            let payload = B.replicate (4 - pnLen - B.length frames) 0 <> frames
                sp'' = (if isJust ack then S.ackSent else id)
                         (S.packetSentCarrying now eliciting (if lvl == ApplicationSpace then Just (K.writeGeneration (cKeys c)) else Nothing) carried sp')
            modify $ \c' -> (setSpace lvl sp'' c')
              { cKeys = (if lvl == ApplicationSpace && isJust ack then K.ackSentInPhase else id)
                          ((if lvl == ApplicationSpace then K.sealed else id) (cKeys c'))
              , cSendDone = cSendDone c' && not done
              , cPing = cPing c' && not ping
              , cMaxDataDue = cMaxDataDue c' && Nothing `notElem` sentControl
              , cStreamDataDue = foldr (maybe id Set.delete) (cStreamDataDue c') sentControl
              , cSends = cSends cStream, cSchedule = cSchedule cStream, cSentData = cSentData cStream }
            pure (Just (Built lvl key pn pnLen header payload eliciting))

-- | The flow-control frames owed, each with what it settles: MAX_DATA
-- (Nothing) and each stream's MAX_STREAM_DATA (Just its ID), at their
-- newest values.
flowFrames :: Conn -> [(Maybe Word64, ByteString)]
flowFrames c =
  [ (Nothing, encodeFrame (F.MaxData (cFlowLimit c))) | cMaxDataDue c ]
  ++ [ (Just s, encodeFrame (F.MaxStreamData s (St.recvLimit r)))
     | s <- Set.toAscList (cStreamDataDue c), Just r <- [M.lookup s (cStreams c)] ]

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
      Just s ->
        let off = St.sendNext s
            credit = fromIntegral (min (fromIntegral (maxBound :: Int)) (cSendLimit c - cSentData c)) :: Int
            could = min (St.sendAvailable s) credit
            -- too much for the room with a Length: the frame goes last,
            -- without one
            fills = could > room - streamFrameOverhead sid off room
            dataRoom = room - (if fills then streamLastOverhead sid off else streamFrameOverhead sid off room)
            n = max 0 (min could dataRoom)
            (pieces, fin, s') = St.sendTake n s
            len = fromIntegral n :: Word64
            bytes = if fills then encodeStreamLast sid off pieces fin
                    else encodeStreamPieces sid off pieces fin
            c' = c { cSends = M.insert sid s' (cSends c), cSentData = cSentData c + len
                   , cSchedule = if St.sendWants s' then Sch.sent sid (cSchedule c) else Sch.done sid (cSchedule c) }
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
  -- Disabled (docs/quic-design.md, "The spin bit, disabled"): the connection's
  -- random bit, while it has one connection ID for its peer.
  ApplicationSpace -> shortHeader peer (cSpin c) phase pnLen pn
  where
    ConnectionId peer = cPeerId c
    ConnectionId ours = cOurId c
    token = if cRole c == Client then cToken c else B.empty

-- | The highest level we can send at: write keys, not discarded.
highestWritable :: Conn -> Maybe Level
highestWritable c = case [ l | l <- [ApplicationSpace, HandshakeSpace, InitialSpace]
                             , isJust (K.writeKey l (cKeys c)), l `notElem` cDiscarded c ] of
  l : _ -> Just l
  [] -> Nothing

-- | CRYPTO frames filling the room: each frame's type, offset and length
-- come out of it (review S1).
cryptoFrames :: Int -> Space -> (ByteString, Space)
cryptoFrames room sp
  | S.cryptoUnsent sp == 0 = (B.empty, sp)
  | otherwise =
      -- the frame's own octets: the type, the offset, the length (at
      -- most two octets, since a datagram is at most 1200)
      let overhead = 1 + 8 + 2
      in case S.cryptoNextFrame (room - overhead) sp of
           Just (f, sp') -> let b = encodeFrame f in (b, sp')
           Nothing -> (B.empty, sp)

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
connPeerId = cPeerId

connPeerParameters :: Conn -> Maybe TransportParameters
connPeerParameters = cPeerParams

connSpace :: Level -> Conn -> Space
connSpace = spaceOf

connKeys :: Conn -> Keys
connKeys = cKeys

connReceived :: Conn -> Int
connReceived = cReceived

connValidated :: Conn -> Bool
connValidated = cValidated

connDiscarded :: Conn -> [Level]
connDiscarded = cDiscarded

connBuffered :: Conn -> Int
connBuffered = length . cBuffered

connSent :: Conn -> Int
connSent = cSent
