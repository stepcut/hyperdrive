{-# LANGUAGE MultiWayIf #-}
-- | The connection core: pure, a step from the time and an input to the
-- new state and outputs (docs/quic-design.md, Q2; step 2, part 3).
-- This module has the state and receiving (part 3.1); sending is part
-- 3.2's.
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
  ) where

import Control.Monad (forM_, unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Word (Word64, Word8)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame (Frame, FrameError(..), decodeFrames)
import qualified Hyperdrive.QUIC.Frame as F
import Hyperdrive.QUIC.Keys (KeyAction(..), Keys, ReadChoice(..))
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..), decodePacketNumber, keyPhase, reservedBitsClear)
import Hyperdrive.QUIC.Space (Received(..), Space, SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters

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
  , cValidated     :: !Bool                  -- ^ the peer's address (RFC 9000 Section 8.1)
  , cBuffered      :: ![(PathInfo, Time, ByteString)]   -- ^ early 1-RTT packets, newest first
  , cPeerParams    :: !(Maybe TransportParameters)
  , cTlsDone       :: !Bool
  , cTlsFreed      :: !Bool                  -- ^ a server freed TLS at confirmation
  , cHandshakeDone :: !Bool                  -- ^ a server's HANDSHAKE_DONE still to send (part 3.2)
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

------------------------------------------------------------------------
-- Starting

blank :: Role -> ConnSettings -> PathInfo -> ConnectionId -> ConnectionId -> ConnectionId -> Conn
blank role settings path ours peer original = Conn
  { cRole = role, cSettings = settings, cState = Handshaking, cPath = path
  , cInitial = S.newSpace InitialSpace, cHandshake = S.newSpace HandshakeSpace
  , cApplication = S.newSpace ApplicationSpace, cKeys = K.noKeys, cDiscarded = []
  , cOurId = ours, cPeerId = peer, cOriginalDcid = original, cRetryScid = Nothing
  , cResetToken = Nothing, cPeerKnown = False, cRetrySeen = False, cToken = B.empty
  , cClientHello = B.empty, cReceived = 0, cValidated = False, cBuffered = []
  , cPeerParams = Nothing, cTlsDone = False, cTlsFreed = False, cHandshakeDone = False }

-- | A server connection. Its Initial keys come from the client's
-- original Destination Connection ID, or after a Retry from the Retry's
-- Source Connection ID (RFC 9001 Section 5.2).
newConn :: ConnSettings -> Time -> NewConn -> (Conn, [Output])
newConn settings _ nc =
  let (ours, token) = ncOurId nc
      c = (blank Server settings (ncPath nc) ours (ncClientScid nc) (ncOriginalDcid nc))
            { cRetryScid = ncRetryScid nc, cResetToken = Just token
            , cPeerKnown = True, cValidated = ncValidated nc }
  in (c, [InitialKeys (maybe (ncOriginalDcid nc) id (ncRetryScid nc))])

-- | A client connection, for tests. TLS starts with an empty provide,
-- which makes AWS-LC write the ClientHello (review G2).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.2
-- # This Destination Connection ID MUST be at least 8 bytes in length.
newClient :: ConnSettings -> Time -> ClientStart -> Either String (Conn, [Output])
newClient settings _ cs
  | let ConnectionId d = clDcid cs, B.length d < 8 = Left "a Destination Connection ID under 8 octets"
  | otherwise = Right
      ( blank Client settings (clPath cs) (clScid cs) (clDcid cs) (clDcid cs)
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
  | cState c == Ended = Refuse AfterClose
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
        | lvl == ApplicationSpace, cState c < Complete || K.maskKey ApplicationSpace (cKeys c) == Nothing ->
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
  | otherwise = run (input' now input) c
  where
    isPacket i = case i of
      PacketOpened {} -> True
      _ -> False

input' :: Time -> Input -> S ()
input' now input = case input of
  DatagramArrived _ n -> modify (\c -> c { cReceived = cReceived c + n })
  PacketOpened path op payload -> opened now path op payload
  PacketUndecryptable _ _ -> do
    modify (\c -> c { cKeys = K.failedDecryption (cKeys c) })
    emit (Dropped Undecryptable)
  PacketDropped r -> emit (Dropped r)
  PacketBuffered path t bs -> do
    c <- get
    if length (cBuffered c) >= csBufferedMax (cSettings c)
      then emit (Dropped BufferedKeysFull)
      else modify (\c' -> c' { cBuffered = (path, t, bs) : cBuffered c' })
  RetryReceived scid token -> retry scid token
  Tls events -> do
    mapM_ tlsEvent events
    replayIfReady
  KeysDerived old new -> modify (\c -> c { cKeys = K.keysDerived old new (cKeys c) })
  Timeout -> pure ()
  Shutdown code -> close (CloseReason Us code Nothing B.empty)

-- | Ends the connection: every key freed (review G7), the endpoint
-- told. Part 4 adds the CONNECTION_CLOSE and the closing states.
close :: CloseReason -> S ()
close reason = do
  c <- get
  unless (cState c == Ended) $ do
    let (keys', actions) = K.discardAll (cKeys c)
    modify (\c' -> c' { cState = Ended, cKeys = keys', cBuffered = [] })
    mapM_ keyAction actions   -- every key freed
    emit (Closed reason)
    emit (ToEndpoint ConnClosed)

closeUs :: TransportError -> Maybe Word64 -> String -> S ()
closeUs code ft why = close (CloseReason Us code ft (bytes why))
  where bytes = B.pack . map (fromIntegral . fromEnum)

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
      Left (PeerClosed reason) -> close reason
      Left (Fail code ft why)
        -- an Initial is not authenticated: dropped, so a forged one cannot
        -- end the connection (step 2's precedence; review C3)
        | lvl == InitialSpace -> emit (Dropped ForgeableInitial)
        | otherwise -> closeUs code ft why
      Right Nothing -> emit (Dropped DuplicatePacket)
      Right (Just (c', outs)) -> do
        modify (const c')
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
      c1 <- if lvl == ApplicationSpace
              then case K.opened (opGeneration op) (opNumber op) (cKeys c) of
                     Left _ -> Left (Fail keyUpdateError Nothing "key update")
                     Right (keys', actions) -> Right (c { cKeys = keys' }, map toOutput actions)
              else Right (c, [])
      let (c2, outs0) = c1
          c3 = setSpace lvl sp (firstServerInitial lvl c2)
      (c4, outs) <- foldFrames lvl frames c3
      Right (Just (c4, outs0 ++ outs))
  where
    toOutput a = case a of
      DeriveNext k -> DeriveNextKeys k
      Discard k -> KeysDiscard k
    -- a client takes the server's Source Connection ID from its first
    -- Initial (RFC 9000 Section 7.2)
    firstServerInitial lvl c'
      | cRole c' == Client, lvl == InitialSpace, not (cPeerKnown c') =
          c' { cPeerId = opScid op, cPeerKnown = True }
      | otherwise = c'

foldFrames :: Level -> [Frame] -> Conn -> Either Stop (Conn, [Output])
foldFrames lvl = go []
  where
    go acc [] c = Right (c, reverse acc)
    go acc (f : fs) c = frame lvl f c >>= \(c', outs) -> go (reverse outs ++ acc) fs c'

frame :: Level -> Frame -> Conn -> Either Stop (Conn, [Output])
frame lvl f c = case f of
  F.Padding _ -> Right (c, [])
  F.Ping -> Right (c, [])
  F.Ack _ _ ranges _ -> case S.ackReceived ranges (spaceOf lvl c) of
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-13.1
    -- # An endpoint SHOULD treat receipt of an acknowledgment for a packet it
    -- # did not send as a connection error of type PROTOCOL_VIOLATION, if it
    -- # is able to detect the condition.
    Left _ -> Left (Fail protocolViolation (Just 0x02) "an ACK of a packet never sent")
    Right (_, sp) -> Right (setSpace lvl sp c, [])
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
    | otherwise -> Right (c { cHandshakeDone = True }, [])   -- confirmed after the packet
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
  F.ConnectionClose e ft why -> Left (PeerClosed (CloseReason Peer (TransportError e) ft why))
  -- Streams, flow control, connection IDs and paths are later steps'
  -- (docs/quic-design.md, step 2 part 3, D4): checked by the decoder,
  -- acknowledged, otherwise ignored until then.
  _ -> Right (c, [])

-- | A client confirms on HANDSHAKE_DONE (RFC 9001 Section 4.1.2), and
-- discards its Handshake keys then.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.2
-- # An endpoint MUST discard its Handshake keys when the TLS handshake is
-- # confirmed (Section 4.1.2).
confirmIfDone :: S ()
confirmIfDone = do
  c <- get
  when (cRole c == Client && cHandshakeDone c && cState c == Complete) $ do
    modify (\c' -> c' { cState = Confirmed, cHandshakeDone = False })
    discardLevel HandshakeSpace   -- the client's, at confirmation

------------------------------------------------------------------------
-- TLS

tlsEvent :: TlsEvent -> S ()
tlsEvent ev = do
  c <- get
  unless (cState c == Ended) $ case ev of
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
    TlsDone alpn raw -> handshakeDone alpn raw
    TlsAlert a -> closeUs (cryptoError a) Nothing "TLS alert"
    TlsFailed -> closeUs (cryptoError 0x28) Nothing "TLS failed"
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
    | alpn `notElem` csAlpn (cSettings c) -> closeUs (cryptoError 120) Nothing "no application protocol"
    | otherwise -> case decodeTransportParameters peerRole raw >>= \tp -> tp <$ checkConnectionIds peerRole ids tp of
        Left (TransportParameterError why) -> closeUs transportParameterError Nothing why
        Right tp -> do
          modify (\c' -> c' { cPeerParams = Just tp, cTlsDone = True, cState = Complete })
          when (cRole c == Server) $ do
            modify (\c' -> c' { cState = Confirmed, cTlsFreed = True, cHandshakeDone = True })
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
  when (cState c >= Complete && cState c /= Ended && not (null (cBuffered c))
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
