{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}
-- | The endpoint's shell (docs/quic-design.md, "Step 5: the endpoint",
-- part 5c): the pure endpoint of @hyperdrive-quic@ with its keys, its
-- random octets and the packets it answers with. It answers the
-- endpoint's questions at once, and gives the caller what is for the
-- connections and what is to be sent.
--
-- Concrete in IO over AWS-LC, as the connection's shell is, and owned by
-- the thread that owns the endpoint.
--
-- Three keys, drawn when it is made and kept here only: for the reset
-- tokens of our connection IDs, for the hashes of the clients' reset
-- tokens, and for the tokens of our Retries. So a restarted process, or
-- another one, cannot reset our connections or accept our Retries (Q6).
module Hyperdrive.QUIC.Shell.Endpoint
  ( EndpointShell
  , newEndpointShell
  , newEndpointShellFrom
  , closeEndpointShell
  , shellCounts
  , shellStandIns
  , EndpointFailed(..)
    -- * Entry points
  , Answer(..)
  , datagram
  , truncatedDatagram
  , refuseNew
  , ownersAlive
  , connectionEvent
  , closeUnsent
  ) where

import Control.Exception (Exception(..), SomeAsyncException, SomeException, bracket, catch, throwIO)
import Control.Monad (replicateM)
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Unsafe as BU
import Data.IORef
import Data.List (partition)
import Data.Maybe (isJust, isNothing)
import Data.Word (Word32, Word64, Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Endpoint
import Hyperdrive.QUIC.Error (TransportError(..))
import Hyperdrive.QUIC.Frame (Frame(ConnectionClose), encodeFrame)
import Hyperdrive.QUIC.Keys (KeyId(..))
import Hyperdrive.QUIC.Packet
import Hyperdrive.QUIC.Shell (ShellBug(..), sealPacket, unmaskInPlace)
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.TLS.QUIC (PacketKeys)
import qualified Hyperdrive.TLS.QUIC as Q

-- | The three keys are never one: the first 16 octets of an HMAC under the
-- reset key go to whoever asks, for any 8 octets of their choice, in a
-- stateless reset. So nothing secret may be derived from that key.
data EndpointShell = EndpointShell
  { esEndpoint  :: !(IORef Endpoint)
  , esDraw      :: !(Int -> IO ByteString)     -- ^ random octets
  , esResetKey  :: !ByteString                 -- ^ from a connection ID of ours to its reset token
  , esHashKey   :: !ByteString                 -- ^ from a client's reset token to its 'TokenHash'
  , esTokenKey  :: !ByteString                 -- ^ from a period's number to its Retry token key
  , esTokenKeys :: !(IORef [(Word64, PacketKeys)])
                                               -- ^ those keys by period: this one's and the last one's, once used
  }

-- | The endpoint cannot go on, and why. It is thrown when the source of
-- random octets fails, or gives the same ones time after time, wherever
-- that is met; and when a connection's event could not be applied, as what
-- a connection says it says once: it would wait for its new IDs for ever,
-- or its routes would never go.
--
-- Anything else that 'datagram' throws costs that datagram, no more.
newtype EndpointFailed = EndpointFailed SomeException
  deriving Show

instance Exception EndpointFailed where
  displayException (EndpointFailed e) = "the QUIC endpoint has failed: " ++ displayException e

-- | What it throws itself ends the endpoint; not what is thrown to its
-- thread.
fatal :: IO a -> IO a
fatal act = act `catch` \e ->
  if isNothing (fromException e :: Maybe SomeAsyncException) && isNothing (fromException e :: Maybe EndpointFailed)
    then throwIO (EndpointFailed e) else throwIO (e :: SomeException)

-- | A new endpoint with keys of its own.
newEndpointShell :: EndpointSettings -> Time -> IO EndpointShell
newEndpointShell = newEndpointShellFrom Q.randomBytes

-- | With another source of random octets, the keys among them: for
-- tests, which give a seeded sequence.
newEndpointShellFrom :: (Int -> IO ByteString) -> EndpointSettings -> Time -> IO EndpointShell
newEndpointShellFrom source settings now =
  EndpointShell <$> newIORef (newEndpoint settings now) <*> pure draw <*> draw 32 <*> draw 32 <*> draw 32 <*> newIORef []
  where draw = fatal . source

-- | Frees the keys held in C. It must not be used after.
closeEndpointShell :: EndpointShell -> IO ()
closeEndpointShell es = do
  held <- readIORef (esTokenKeys es)
  writeIORef (esTokenKeys es) []
  mapM_ (Q.freePacketKeys . snd) held

shellCounts :: EndpointShell -> IO EndpointCounts
shellCounts es = endpointCounts <$> readIORef (esEndpoint es)

shellStandIns :: EndpointShell -> IO StandInTotals
shellStandIns es = standInTotals <$> readIORef (esEndpoint es)

------------------------------------------------------------------------
-- Entry points

-- | What an entry point gives back. Nothing in it is a slice of the
-- datagram it was given, whose buffer may be used again at once.
data Answer
  = Deliver !ConnHandle !PathInfo !ByteString  -- ^ a datagram for this connection
  | Begin !ConnHandle !NewConn !ByteString     -- ^ start this connection, then give it this datagram
  | Tell !ConnHandle !Input                    -- ^ 'LocalIds' or 'PeerReset' for this connection
  | Reply !PathInfo !ByteString                -- ^ send this datagram
  | AnswerClose !ConnHandle !PathInfo !ByteString
                                               -- ^ send this one, a closed connection's: 'closeUnsent' if the
                                               --   socket would not take it
  | Ignored !DropCause
  | Unauthentic                                -- ^ to be refused, but its Initial does not open: not answered
  deriving (Eq, Show)

-- | A datagram as the socket gave it: exactly one answer.
datagram :: EndpointShell -> Time -> PathInfo -> ByteString -> IO [Answer]
datagram es now path bs = run es now (EDatagram path bs)

-- | One longer than the buffer it was read into.
truncatedDatagram :: EndpointShell -> Time -> PathInfo -> IO [Answer]
truncatedDatagram es now path = run es now (ETruncated path)

-- | No new connections from now on.
refuseNew :: EndpointShell -> Time -> IO [Answer]
refuseNew es now = fatal (run es now EShutdown)

-- | How many connections have a thread, those that have closed among them:
-- see 'EOwners'.
ownersAlive :: EndpointShell -> Time -> Int -> IO [Answer]
ownersAlive es now n = fatal (run es now (EOwners n))

-- | What a connection has for the endpoint: its core's 'ToEndpoint'. One
-- from a connection already closed changes nothing. Whatever goes wrong
-- here is an 'EndpointFailed'.
connectionEvent :: EndpointShell -> Time -> ConnHandle -> EndpointEvent -> IO [Answer]
connectionEvent es now h ev = fatal $ case ev of
  HandshakeCompleted -> run es now (EHandshakeCompleted h)
  ConnClosed -> run es now (EConnClosed h)
  WantIds n -> run es now (EWantIds h n)
  RetireId cid -> run es now (ERetireId h cid)
  PeerToken path (ResetToken t) inUse -> do
    hashed <- hashToken es t
    run es now (EPeerToken h (pathRemote path) hashed inUse)
  -- a stand-in answers from now on: the connection's shell can go
  ConnClosing until' path left bytes -> run es now (EConnClosing h (HandOver until' path left bytes))
  ConnDraining until' -> run es now (EConnDraining h until')

-- | The last 'AnswerClose' for this connection was not sent: it goes
-- with the next datagram that allows it. An owner whose own close the
-- socket would not take says so by this too, but after its 'ConnClosing':
-- before that there is no stand-in, and this does nothing.
closeUnsent :: EndpointShell -> Time -> ConnHandle -> IO [Answer]
closeUnsent es now h = fatal (run es now (ECloseUnsent h))

-- The endpoint's step, and those of the answers to its questions. If one
-- throws, the endpoint is left as it was.
run :: EndpointShell -> Time -> EInput -> IO [Answer]
run es now input = do
  (e, answers) <- readIORef (esEndpoint es) >>= step 0 input
  writeIORef (esEndpoint es) $! e
  pure answers
  where
    -- the first argument counts the times IDs were made
    step :: Int -> EInput -> Endpoint -> IO (Endpoint, [Answer])
    step made i e = let (e', outs) = endpointStep now i e in each made outs e'

    each _ [] e = pure (e, [])
    each made (o : os) e = do
      (e1, as) <- perform made o e
      (e2, as') <- each made os e1
      pure (e2, as ++ as')

    perform made o e = case o of
      ERoute h path bs -> give (Deliver h path (B.copy bs))
      EAccepted h nc bs -> give (Begin h nc (B.copy bs))
      EGiveIds h ids -> give (Tell h (LocalIds ids))
      EResetDetected h -> give (Tell h PeerReset)
      ESend path r -> buildReply es now path r >>= give . maybe Unauthentic (Reply path)
      EAnswerClose h path bs -> give (AnswerClose h path bs)
      EDropped cause -> give (Ignored cause)
      EHashToken path bs -> hashToken es (B.takeEnd 16 bs) >>= \h -> step made (ETokenHashed path bs h) e
      EOpenToken inc -> openToken es now inc >>= \check -> step made (ETokenOpened inc check) e
      EPrepare admitted -> do
        again made
        cid <- newId es
        spin <- odd . B.head <$> esDraw es 1
        -- the connection's shell gives it entropy before its first step
        step (made + 1) (EPrepared admitted (Fresh cid spin B.empty)) e
      EMakeIds wanted -> do
        again made
        ids <- replicateM (idsMissing wanted) (newId es)
        step (made + 1) (EIdsMade wanted ids) e
      where give a = a `seq` pure (e, [a])

    -- Asked for again when one is in use already, which seven random
    -- octets do not do time after time.
    again made
      | made < 4 = pure ()
      | otherwise = fatal (throwIO (ShellBug "new connection IDs that are in use, time after time"))

------------------------------------------------------------------------
-- Connection IDs and reset tokens

-- | A connection ID of ours and its reset token. 8 octets, the first
-- fixed, the others random (Q5).
newId :: EndpointShell -> IO (ConnectionId, ResetToken)
newId es = do
  cid <- ConnectionId . B.cons 0xe7 <$> esDraw es 7
  token <- resetTokenFor es cid
  pure (cid, token)

-- |
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.2
-- # A single static key can be used across all connections to the same
-- # endpoint by generating the proof using a pseudorandom function that
-- # takes a static key and the connection ID chosen by the endpoint (see
-- # Section 5.1) as input.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.2
-- # The
-- # output of this function is truncated to 16 bytes to produce the
-- # stateless reset token for that connection.
resetTokenFor :: EndpointShell -> ConnectionId -> IO ResetToken
resetTokenFor es (ConnectionId cid) = do
  mac <- Q.hmacSha256 (esResetKey es) cid
  pure $! ResetToken $! B.copy (B.take 16 mac)

hashToken :: EndpointShell -> ByteString -> IO TokenHash
hashToken es t = TokenHash <$> Q.hmacSha256 (esHashKey es) t

------------------------------------------------------------------------
-- Retry tokens (Q7)

-- A token is, in the clear, 'tokenMark', the low octet of its period's
-- number and 8 random octets; then, sealed, the time it was made and the
-- client's original Destination Connection ID. The random octets go
-- where a packet has its number. What a token is bound to is not in it:
-- see 'boundTo'.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.4
-- # For this design to work,
-- # the token MUST be covered by integrity protection against
-- # modification or falsification by clients.

-- | Tells our Retries' tokens from any others.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.1
-- # A token sent in a NEW_TOKEN frame or a Retry packet MUST be
-- # constructed in a way that allows the server to identify how it was
-- # provided to a client.
tokenMark :: ByteString
tokenMark = BC.pack "hdR1"

-- | The octets before the sealed part.
tokenClear :: Int
tokenClear = B.length tokenMark + 1 + 8

-- | How long a token is good for.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.4
-- # Servers SHOULD ensure that
-- # tokens sent in Retry packets are only accepted for a short time, as
-- # they are returned immediately by clients.
tokenLife :: Duration
tokenLife = milliseconds 10000

-- | Two minutes to a period, each with a key of its own: that bounds how
-- many tokens one key seals, and so the chance that random octets repeat
-- under it.
periodOf :: Time -> Word64
periodOf (Time t) = t `quot` 120000000000

-- | A period's key, kept from its first use. Any older than the last
-- period's are freed when another is made.
tokenKeysFor :: EndpointShell -> Time -> Word64 -> IO PacketKeys
tokenKeysFor es now n = do
  held <- readIORef (esTokenKeys es)
  case lookup n held of
    Just k -> pure k
    Nothing -> do
      k <- initialKeys =<< Q.hmacSha256 (esTokenKey es) (octets64 n)
      let (kept, old) = partition (\(m, _) -> m + 1 >= periodOf now) held
      writeIORef (esTokenKeys es) $! (n, k) : kept
      mapM_ (Q.freePacketKeys . snd) old
      pure k

-- | What a token is bound to, as its associated data: our address, the
-- client's, its source ID, the Retry's source ID, which the client sends
-- its next Initial to, and the version. Each part tells its own length,
-- so no two bindings have the same octets.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.4
-- # Tokens
-- # sent in Retry packets SHOULD include information that allows the
-- # server to verify that the source IP address and port in client
-- # packets remain constant.
boundTo :: PathInfo -> ConnectionId -> ConnectionId -> ByteString
boundTo path (ConnectionId clientScid) (ConnectionId retryScid) = B.concat
  [ address (pathLocal path), address (pathRemote path), sized clientScid, sized retryScid, octets32 version1 ]
  where
    sized bs = B.cons (fromIntegral (B.length bs)) bs
    address (Address ip port) = B.concat
      [ case ip of
          IPv4 a -> B.cons 4 (octets32 a)
          IPv6 a b -> B.concat [B.singleton 6, octets64 a, octets64 b]
      , B.pack [fromIntegral (port `shiftR` 8), fromIntegral port] ]

-- | The token for a Retry sent now.
sealToken :: EndpointShell -> Time -> PathInfo -> ConnectionId -> ConnectionId -> ConnectionId -> IO ByteString
sealToken es now@(Time t) path clientScid retryScid (ConnectionId original) = do
  random <- esDraw es 8
  keys <- tokenKeysFor es now (periodOf now)
  let bound = boundTo path clientScid retryScid
      clear = B.concat [tokenMark, B.singleton (fromIntegral (periodOf now)), random]
      hl = B.length bound + tokenClear
      body = octets64 t <> original
  sealed <- withCopy 16 (B.concat [bound, clear, body]) $ \p cap ->
    Q.sealInPlace keys (number64 random) p hl (B.length body) cap >>= traverse (slice p hl)
  maybe (throwIO (ShellBug "a Retry token that did not seal")) (pure . (clear <>)) sealed

-- | A client's token. One without our mark was not a Retry's of ours; one
-- with it that is not good, whatever the reason, is invalid.
openToken :: EndpointShell -> Time -> Incoming -> IO TokenCheck
openToken es now inc
  | not (tokenMark `B.isPrefixOf` token) = pure NoToken
  | B.length token < tokenClear = pure RetryTokenInvalid
  | otherwise = case [ n | n <- [this, this - 1], n <= this, fromIntegral n == B.index token (B.length tokenMark) ] of
      -- too old whatever it holds, so not opened
      [] -> pure RetryTokenInvalid
      n : _ -> do
        keys <- tokenKeysFor es now n
        let bound = boundTo (inPath inc) (inScid inc) (inDcid inc)
            hl = B.length bound + tokenClear
            random = B.take 8 (B.drop (tokenClear - 8) token)
        opened <- withCopy 0 (bound <> token) $ \p len ->
          Q.openInPlace keys (number64 random) p hl len >>= traverse (slice p hl)
        pure $! case opened of
          Just body | made <- Time (number64 (B.take 8 body)), made <= now, since now made <= tokenLife
                    -> RetryTokenValid (ConnectionId (B.copy (B.drop 8 body)))
          _ -> RetryTokenInvalid
  where
    token = inToken inc
    this = periodOf now

------------------------------------------------------------------------
-- Replies

-- | The datagram to send, or Nothing for a refusal of an Initial that is
-- not authentic.
buildReply :: EndpointShell -> Time -> PathInfo -> StatelessReply -> IO (Maybe ByteString)
buildReply es now path r = case r of
  ReplyVersions asked dcid scid -> do
    random <- esDraw es 5
    pure (Just (versionNegotiation (B.head random) dcid scid [reservedVersion asked (B.drop 1 random), version1]))
  ReplyRetry original clientScid -> Just <$> buildRetry es now path original clientScid
  ReplyReset cid size -> Just <$> buildReset es cid size
  ReplyRefuse bs err -> refusal bs err

-- | A version of the form kept for this, so that clients keep ignoring
-- those they do not know; never the one asked for, or the client would
-- have to discard the packet (Section 6.2).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-6.3
-- # For instance, an endpoint could include a
-- # reserved version in a Version Negotiation packet; see Section 17.2.1.
reservedVersion :: Word32 -> ByteString -> Word32
reservedVersion asked random
  | v == asked = v `xor` 0x10000000
  | otherwise = v
  where v = B.foldl' (\n b -> n `shiftL` 8 .|. fromIntegral b) 0 random .&. 0xf0f0f0f0 .|. 0x0a0a0a0a

-- |
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.1
-- # This value MUST NOT be equal to the Destination
-- # Connection ID field of the packet sent by the client.
buildRetry :: EndpointShell -> Time -> PathInfo -> ConnectionId -> ConnectionId -> IO ByteString
buildRetry es now path original@(ConnectionId odcid) clientScid@(ConnectionId scid) = other (4 :: Int)
  where
    other 0 = fatal (throwIO (ShellBug "a Retry's connection ID that is the client's, time after time"))
    other n = do
      retryScid@(ConnectionId ours) <- fst <$> newId es
      if retryScid == original then other (n - 1) else do
        token <- sealToken es now path clientScid retryScid original
        let retry = retryPacket scid ours token
        tag <- Q.retryIntegrityTag (retryPseudoPacket odcid retry)
        pure (retry <> tag)

-- | A stateless reset of the given size, 21 octets or more.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3
-- # Endpoints MUST send Stateless Resets formatted as a packet with a
-- # short header.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3
-- # The remainder of the first byte
-- # and an arbitrary number of bytes following it are set to values that
-- # SHOULD be indistinguishable from random.
buildReset :: EndpointShell -> ConnectionId -> Int -> IO ByteString
buildReset es cid size = do
  random <- esDraw es (size - 16)
  ResetToken token <- resetTokenFor es cid
  pure (B.concat [B.singleton (0x40 .|. B.head random .&. 0x3f), B.drop 1 random, token])

-- | An Initial with a CONNECTION_CLOSE, in answer to the Initial that
-- starts the datagram, if that one opens: a flood of random octets then
-- draws nothing. Its source ID is the one the client sent to, as no
-- connection is made. It is not padded, as the frame is not
-- ack-eliciting (Section 14.1).
refusal :: ByteString -> TransportError -> IO (Maybe ByteString)
refusal bs (TransportError code) = case parsePacket 0 bs 0 of
  Parsed p | packetType p == Initial -> do
    (client, server) <- Q.initialSecrets (packetDcid p)
    authentic <- withKeys client $ \keys -> withCopy 0 (B.take (packetEnd p) bs) $ \buf len ->
      unmaskInPlace keys buf len (packetNumberOffset p) >>= \case
        Nothing -> pure False
        Just (_, truncated, pnLen) -> isJust <$>
          Q.openInPlace keys (decodePacketNumber Nothing truncated (8 * pnLen)) buf (packetNumberOffset p + pnLen) len
    if not authentic then pure Nothing else withKeys server $ \keys -> do
      let payload = encodeFrame (ConnectionClose code (Just 0) B.empty)
          header = longHeader Initial (packetScid p) (packetDcid p) B.empty 1 0 (B.length payload + 16)
          cap = B.length header + B.length payload + 16
      sealed <- allocaBytes cap $ \buf ->
        sealPacket keys buf cap OutPacket
          { outLevel = InitialSpace, outKey = KeyId 0    -- names no key: these are not a connection's
          , outNumber = 0, outHeader = header, outPnOffset = B.length header - 1, outPayload = payload }
          >>= traverse (slice buf 0)
      maybe (throwIO (ShellBug "a refusal that did not seal")) (pure . Just) sealed
  _ -> pure Nothing
  where withKeys secret = bracket (initialKeys secret) Q.freePacketKeys

------------------------------------------------------------------------
-- Octets

-- | AES-128-GCM keys from a secret of 32 octets.
initialKeys :: ByteString -> IO PacketKeys
initialKeys secret = Q.newPacketKeys Q.AES128GCM secret >>= maybe (throwIO (ShellBug "no keys from a secret")) pure

-- | A copy to write in, with room after it, and its size with the room.
withCopy :: Int -> ByteString -> (Ptr Word8 -> Int -> IO a) -> IO a
withCopy room bs f = allocaBytes size $ \p -> do
  BU.unsafeUseAsCStringLen bs $ \(s, n) -> copyBytes p (castPtr s) n
  f p size
  where size = B.length bs + room

-- | That many octets from an offset in a buffer, copied out.
slice :: Ptr Word8 -> Int -> Int -> IO ByteString
slice p at n = B.packCStringLen (castPtr (p `plusPtr` at), n)

octets32 :: Word32 -> ByteString
octets32 v = B.pack [fromIntegral (v `shiftR` s) | s <- [24, 16, 8, 0]]

octets64 :: Word64 -> ByteString
octets64 v = B.pack [fromIntegral (v `shiftR` s) | s <- [56, 48 .. 0]]

number64 :: ByteString -> Word64
number64 = B.foldl' (\n b -> n `shiftL` 8 .|. fromIntegral b) 0
