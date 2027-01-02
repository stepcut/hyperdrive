{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}
-- | The connection's shell (docs/quic-design.md, step 2 part 3.3): the
-- pure connection core of @hyperdrive-quic@ driven with real
-- cryptography from @hyperdrive-tls@ (AWS-LC). It removes and applies
-- packet protection, runs TLS, keeps the table from the core's 'KeyId's
-- to the keys held in C, and gives the caller the datagrams to send and
-- the outputs that are not crypto's.
--
-- Concrete in IO over AWS-LC (decided 2026-12-04): the core's own tests
-- run without crypto; this one's run with it.
--
-- Ordering rules, all here:
--
-- * Each packet's outputs, TLS included, are performed before the next
--   packet of its datagram is admitted (part 3 review E1).
-- * Every 'Transmit' of a step is sealed before that step's 'Replay' is
--   performed (part 3.3 review C1); replays wait until the datagram
--   being read is done, since they reuse its buffer.
-- * TLS's answer is the keys it made, then what it wrote, then whether
--   it completed (the order AWS-LC gives them; part 3.3 review S5).
--
-- One receive buffer per connection, reused for every datagram (part
-- 3.3 review C2, as ngtcp2's @decrypt_buf@): whatever the core keeps is
-- copied out of it first, so a reference kept by mistake is overwritten
-- by the next datagram and the handshake tests see it.
module Hyperdrive.QUIC.Shell
  ( -- * Configuration
    ShellConfig
  , newShellConfig
  , withEntropySource
  , withStepObserver
  , addStepObserver
  , withKeyLog
  , Observer
    -- * Connections
  , Shell
  , Sent
  , Outgoing(..)
  , newServer
  , newClient
  , receive
  , input
  , closeShell
    -- * For tests
  , shellConn
  , liveKeys
  , tlsHeld
  , openSessionsOf
  , keyFor
  , wipedAtFree
  , sealedClose
  , unmaskInPlace
  , sealPacket
  , ShellBug(..)
  ) where

import Control.Exception (Exception, onException, throwIO)
import Control.Monad (forM_, unless)
import Data.Bits (testBit, xor, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word64, Word8)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import Hyperdrive.QUIC.Connection (Conn)
import qualified Hyperdrive.QUIC.Connection as C
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.ConnectionIds (resetMatches)
import Hyperdrive.QUIC.Keys (KeyId(..))
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..), Parsed(..), parseDatagram, parsePacket, retryPseudoPacket)
import qualified Hyperdrive.QUIC.Packet as P
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time (Time)
import Hyperdrive.QUIC.TransportParameters (Role(..))
import Hyperdrive.TLS (Config, ConfigSettings(..), Session, Step(..), TLSError, Version(..))
import qualified Hyperdrive.TLS as T
import Hyperdrive.TLS.QUIC (PacketKeys)
import qualified Hyperdrive.TLS.QUIC as Q

------------------------------------------------------------------------
-- Configuration

-- | The TLS configuration and the core's settings, made once and shared
-- by connections. TLS's ALPN list is the core's, so the two cannot
-- disagree (part 3.3 review S3).
data ShellConfig = ShellConfig
  { scTls      :: !Config
  , scSettings :: !ConnSettings
  , scEntropy  :: !(Int -> IO ByteString)   -- ^ random octets for the core ('entropyWanted'): AWS-LC's
                                            --   generator; the tests give a seeded sequence (4a-ii)
  , scObserver :: !(Maybe Observer)         -- ^ told of every step of the core: for the log in qlog (6f) and for tests (4a-iii)
  , scKeyLog   :: !(Maybe (ByteString -> IO ()))   -- ^ given the lines of the key log ('withKeyLog')
  }

-- | Told of each step of the core as it is taken: its time, its input,
-- the connection after it, and its outputs. For the log in qlog (step
-- 6, part 6f), and for the tests' oracle of loss recovery, which follows
-- the connection step by step (step 4, part 4a-iii); it reads, and
-- changes nothing.
--
-- It is told too of a packet that the shell only counts as dropped
-- ('walk'), as of a step that changed nothing: 'PacketDropped' and its
-- 'Dropped'. So it hears of everything in the order in which it was.
--
-- The octets in an input can be the receive buffer's: they are to be read
-- before it returns. What it throws ends the connection.
type Observer = Time -> Input -> Conn -> [Output] -> IO ()

-- | QUIC over TLS 1.3 only, with the core's ALPN list.
newShellConfig :: ConfigSettings -> ConnSettings -> IO (Either TLSError ShellConfig)
newShellConfig tcs cs = fmap (\c -> ShellConfig c cs Q.randomBytes Nothing Nothing) <$>
  T.newConfig tcs { csQuic = True, csVersions = (TLS13, TLS13), csALPN = csAlpn cs }

-- | The configuration with another source of random octets: for tests,
-- which give a seeded sequence.
withEntropySource :: (Int -> IO ByteString) -> ShellConfig -> ShellConfig
withEntropySource f sc = sc { scEntropy = f }

-- | The configuration with every connection's core steps observed, by
-- this observer alone: for tests.
withStepObserver :: Observer -> ShellConfig -> ShellConfig
withStepObserver f sc = sc { scObserver = Just f }

-- | The configuration with one more observer, told after those there are.
addStepObserver :: Observer -> ShellConfig -> ShellConfig
addStepObserver f sc = sc { scObserver = Just (maybe f (\g now i c outs -> g now i c outs >> f now i c outs) (scObserver sc)) }

-- | The configuration with its connections' secrets given to this, as
-- lines of the NSS key log format, each with its newline: a connection's
-- in two or so calls during its handshake, one that fails too. Who has
-- them reads all that the connections carry: for finding faults only.
-- The lines are not wiped from Haskell's heap. What it throws ends the
-- connection. TLS's configuration, which other copies of this one share,
-- is changed: their connections keep their lines in C until their session
-- is freed.
withKeyLog :: (ByteString -> IO ()) -> ShellConfig -> IO ShellConfig
withKeyLog f sc = do
  T.keepKeyLog (scTls sc)
  pure sc { scKeyLog = Just f }

------------------------------------------------------------------------
-- State

-- | A connection: the core and everything the shell holds for it.
newtype Shell = Shell (IORef St)

data St = St
  { stConn      :: !Conn
  , stTls       :: !(Maybe Session)            -- ^ freed at a server's confirmation
  , stTlsDone   :: !Bool                       -- ^ TLS has completed: 1-RTT CRYPTO goes to post-handshake
  , stKeys      :: !(IM.IntMap PacketKeys)     -- ^ by 'KeyId'
  , stNextKey   :: !Word64
  , stRecv      :: !(ForeignPtr Word8)         -- ^ the receive buffer, reused
  , stRecvCap   :: !Int
  , stSend      :: !(ForeignPtr Word8)         -- ^ sealing's scratch buffer, reused
  , stSendCap   :: !Int
  , stReplays   :: ![(PathInfo, Time, ByteString)]   -- ^ waiting for the datagram being read to be done
  , stOut       :: ![Outgoing]                  -- ^ datagrams to send, newest first
  , stOutputs   :: ![Output]                   -- ^ for the caller, newest first
  , stWiped     :: !(Maybe Bool)               -- ^ whether TLS's secrets were all wiped when it was freed
  , stClose     :: !(Maybe ByteString)         -- ^ our CONNECTION_CLOSE, sealed once, sent on each 'SendClose'
  , stEntropy   :: !(Int -> IO ByteString)     -- ^ the configuration's 'scEntropy'
  , stObserver  :: !(Maybe Observer)           -- ^ the configuration's 'scObserver'
  , stKeyLog    :: !(Maybe (ByteString -> IO ()))   -- ^ the configuration's 'scKeyLog'
  }

-- | A datagram to send, and the packets in it by their levels and
-- numbers: what the core is given back if the socket refuses it for its
-- size ('SendFailed'). None for a CONNECTION_CLOSE, which is not sent
-- again in smaller datagrams.
data Outgoing = Outgoing
  { outPath    :: !PathInfo
  , outOctets  :: !ByteString
  , outPackets :: ![(Level, Word64)]
  } deriving (Eq, Show)

-- | What an entry point gives back: the datagrams to send, in order,
-- and the outputs the shell does not consume ('Deadline', 'ToEndpoint',
-- 'Dropped', 'ClosingUntil', 'DrainingUntil', 'Closed'), with
-- 'SealClose' and 'SendClose', which it performs, for the caller to see
-- what the close holds and when it went.
type Sent = ([Outgoing], [Output])

-- | A mistake in the core or the shell, never the peer's: a 'KeyId' not
-- in the table (review E4 of part 3), TLS asked for after it was freed,
-- a packet the core built that cannot be sealed.
newtype ShellBug = ShellBug String
  deriving (Show)

instance Exception ShellBug

bug :: String -> IO a
bug = throwIO . ShellBug

recvStart, sendStart :: Int
recvStart = 1500
sendStart = 1500

newSt :: ShellConfig -> Conn -> Session -> IO St
newSt sc c s = do
  r <- mallocForeignPtrBytes recvStart
  w <- mallocForeignPtrBytes sendStart
  pure St { stConn = c, stTls = Just s, stTlsDone = False, stKeys = IM.empty, stNextKey = 1
          , stRecv = r, stRecvCap = recvStart, stSend = w, stSendCap = sendStart
          , stReplays = [], stOut = [], stOutputs = [], stWiped = Nothing, stClose = Nothing, stEntropy = scEntropy sc
          , stObserver = scObserver sc, stKeyLog = scKeyLog sc }

------------------------------------------------------------------------
-- Entry points

-- | A server connection, from the endpoint's acceptance.
newServer :: ShellConfig -> Time -> NewConn -> IO (Shell, Sent)
newServer sc now nc = do
  let (c, outs) = C.newConn (scSettings sc) now nc
  sess <- T.newSession (scTls sc) Nothing 65536
  start sc sess c now outs

-- | A client connection (for tests), with the server's name for SNI.
newClient :: ShellConfig -> Time -> ClientStart -> IO (Either String (Shell, Sent))
newClient sc now cs = case C.newClient (scSettings sc) now cs of
  Left e -> pure (Left e)
  Right (c, outs) -> do
    sess <- T.newSession (scTls sc) (Just (clServerName cs)) 65536
    Right <$> start sc sess c now outs

-- our transport parameters go to TLS before its first step (part 3
-- review G2)
start :: ShellConfig -> Session -> Conn -> Time -> [Output] -> IO (Shell, Sent)
start sc sess c now outs = do
  T.quicSetTransportParams sess (C.ourTransportParameters c) >>= either (bug . ("transport parameters: " ++) . show) pure
  sh <- Shell <$> (newSt sc c sess >>= newIORef)
  sent <- entry sh now (handle now outs)
  pure (sh, sent)

-- | A datagram received on the connection's path.
receive :: Shell -> Time -> PathInfo -> ByteString -> IO Sent
receive sh now path dgram = entry sh now $ \st -> do
  st1 <- stepCore now (DatagramArrived path (B.length dgram)) st
  st2 <- intoBuffer dgram st1
  withForeignPtr (stRecv st2) $ \buf -> do
    bs <- BU.unsafePackCStringLen (castPtr buf, B.length dgram)
    let shortLen = let ConnectionId ours = C.connOurId (stConn st2) in B.length ours
        -- the whole walk parsed before anything is unmasked, so no
        -- header is read after its bytes change
        packets = parseDatagram shortLen bs
        firstDcid = case packets of
          (_, Parsed p) : _ -> packetDcid p
          _ -> B.empty
    _ <- pure $! length packets
    walk now path buf bs dgram firstDcid packets st2

-- | Any other input: 'Timeout', 'Shutdown'.
input :: Shell -> Time -> Input -> IO Sent
input sh now i = entry sh now (stepCore now i)

-- | Frees TLS and every key still held. The shell must not be used after.
closeShell :: Shell -> IO ()
closeShell (Shell ref) = readIORef ref >>= freeAll >>= writeIORef ref

-- the state threaded through one call; replays drained at the end;
-- on an exception, TLS and every key freed before it goes on (part 3.3
-- review S4)
--
-- The core's entropy is topped up first, so no step waits for it (step
-- 4, part 4a-ii).
entry :: Shell -> Time -> (St -> IO St) -> IO Sent
entry (Shell ref) now act = do
  st0 <- readIORef ref
  st1 <- (topUp now st0 { stOut = [], stOutputs = [] } >>= act >>= drainReplays now) `onException` (freeAll st0 >>= writeIORef ref)
  writeIORef ref $! st1
  pure (reverse (stOut st1), reverse (stOutputs st1))

-- | The random octets the core asks for, given before the step (not as
-- a step: see 'C.addEntropy').
topUp :: Time -> St -> IO St
topUp _ st = case C.entropyWanted (stConn st) of
  n | n > 0 -> stEntropy st n >>= \bs -> pure $! st { stConn = C.addEntropy bs (stConn st) }
  _ -> pure st

freeAll :: St -> IO St
freeAll st = do
  mapM_ T.freeSession (stTls st)
  mapM_ Q.freePacketKeys (IM.elems (stKeys st))
  pure st { stTls = Nothing, stKeys = IM.empty }

------------------------------------------------------------------------
-- The core's steps and outputs

stepCore :: Time -> Input -> St -> IO St
stepCore now i st = do
  let (c', outs) = C.step now i (stConn st)
  observed now i c' outs st
  handle now outs st { stConn = c' }

observed :: Time -> Input -> Conn -> [Output] -> St -> IO ()
observed now i c outs st = case stObserver st of
  Nothing -> pure ()
  Just f -> f now i c outs

-- | Performs the outputs that need crypto, in order; 'Replay' waits.
handle :: Time -> [Output] -> St -> IO St
handle now outs st0 = go outs st0
  where
    go [] st = pure st
    go (o : rest) st = perform o st >>= go rest
    perform o st = case o of
      InitialKeys (ConnectionId d) -> do
        (client, server) <- Q.initialSecrets d
        let (r, w) = if C.connRole (stConn st) == Server then (client, server) else (server, client)
        (kr, st1) <- adopt "Initial read" st (Q.newPacketKeys Q.AES128GCM r)
        (kw, st2) <- adopt "Initial write" st1 (Q.newPacketKeys Q.AES128GCM w)
        stepCore now (Tls [TlsKeys InitialSpace Read kr, TlsKeys InitialSpace Write kw]) st2
      TlsProvide lvl d -> tlsProvide lvl d st >>= \(evs, st') -> stepCore now (Tls evs) st'
      DeriveNextKeys k -> do
        old <- keyOf k st
        (new, st') <- adopt "the next 1-RTT generation" st (Q.nextPacketKeys old)
        stepCore now (KeysDerived k new) st'
      KeysDiscard (KeyId k) -> do
        mapM_ Q.freePacketKeys (IM.lookup (fromIntegral k) (stKeys st))
        pure st { stKeys = IM.delete (fromIntegral k) (stKeys st) }
      HandshakeConfirmed
        | C.connRole (stConn st) == Server -> case stTls st of
            Just s -> do
              wiped <- T.quicTakenWiped s
              T.freeSession s
              pure st { stTls = Nothing, stWiped = Just wiped }
            Nothing -> pure st
        | otherwise -> pure st
      Transmit path ds -> foldIO (\s d -> sealDatagram path d s) st ds
      -- the close is sealed while its keys are still here, and kept: an
      -- answer in the closing state is the same octets (RFC 9000 Section
      -- 10.2.1; part 4 review S1)
      SealClose d -> do
        (bytes, st') <- seal d st
        pure $! out o st' { stClose = Just bytes }
      SendClose path -> case stClose st of
        Just bytes -> pure $! out o st { stOut = Outgoing path bytes [] : stOut st }
        Nothing -> bug "a close sent before it was sealed"
      Replay ps -> pure st { stReplays = stReplays st ++ ps }
      Deadline _ -> pure $! out o st
      ToEndpoint (ConnClosing until' path left _) -> case stClose st of
        Just bytes -> pure $! out (ToEndpoint (ConnClosing until' path left bytes)) st
        Nothing -> bug "a close handed over before it was sealed"
      ToEndpoint _ -> pure $! out o st
      Dropped _ -> pure $! out o st
      ClosingUntil _ _ -> pure $! out o st
      -- and what this entry sealed before it, an ACK whose delay had
      -- passed, is not sent: the caller would send it from draining
      --
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.2
      -- # While otherwise identical to the closing state, an
      -- # endpoint in the draining state MUST NOT send any packets.
      DrainingUntil _ _ -> pure $! out o st { stOut = [] }
      -- the application's (step 3), passed on
      StreamOpened _ -> pure $! out o st
      StreamData {} -> pure $! out o st
      StreamResetByPeer _ _ -> pure $! out o st
      StreamWritable _ _ -> pure $! out o st
      StreamAcknowledged _ _ -> pure $! out o st
      StreamFinished _ -> pure $! out o st
      StreamStopSending _ _ -> pure $! out o st
      PeerStreamLimit _ _ -> pure $! out o st
      ProbeAcked _ -> pure $! out o st
      -- for the logs; the endpoint knows a path by its reset token
      PathNew _ -> pure $! out o st
      PathValidated _ -> pure $! out o st
      PathActive _ -> pure $! out o st
      PathAbandoned _ -> pure $! out o st
      ProtocolMisuse _ -> pure $! out o st
      -- the end: TLS freed now, not when the endpoint lets the shell go
      -- (space-leak review L-6); the core has discarded every key
      Closed _ -> out o <$> freeAll st
    out o st = st { stOutputs = o : stOutputs st }

foldIO :: (s -> a -> IO s) -> s -> [a] -> IO s
foldIO f = go
  where
    go s [] = pure s
    go s (a : as) = f s a >>= \s' -> go s' as

-- | Keys into the table under a new 'KeyId'.
adopt :: String -> St -> IO (Maybe PacketKeys) -> IO (KeyId, St)
adopt what st make = make >>= \case
  Nothing -> bug ("keys not made: " ++ what)
  Just k -> pure (register k st)

register :: PacketKeys -> St -> (KeyId, St)
register k st =
  let n = stNextKey st
  in (KeyId n, st { stKeys = IM.insert (fromIntegral n) k (stKeys st), stNextKey = n + 1 })

keyOf :: KeyId -> St -> IO PacketKeys
keyOf (KeyId k) st = maybe (bug ("no key " ++ show k)) pure (IM.lookup (fromIntegral k) (stKeys st))

------------------------------------------------------------------------
-- TLS

levelNumber :: Level -> Int
levelNumber l = case l of
  InitialSpace -> 0
  HandshakeSpace -> 1
  ApplicationSpace -> 2

levelOfNumber :: Int -> IO Level
levelOfNumber n = case n of
  0 -> pure InitialSpace
  1 -> pure HandshakeSpace
  2 -> pure ApplicationSpace
  _ -> bug ("TLS gave QUIC level " ++ show n)

-- | CRYPTO octets into TLS, and TLS's answer: always some 'Tls' step,
-- events or none, since that step is the one that sends (part 3 review
-- E4). An empty provide only steps the handshake: a client's first
-- (part 3 review G2). Once TLS has completed, its octets are read by
-- the post-handshake call (part 3.3 review G1).
tlsProvide :: Level -> ByteString -> St -> IO ([TlsEvent], St)
tlsProvide lvl d st = case stTls st of
  Nothing -> bug "TLS asked for after it was freed"
  Just s -> do
    provided <- if B.null d then pure (Right ()) else T.quicProvide s (levelNumber lvl) d
    stepped <- case provided of
      -- a refusal can be the peer's doing (a flight over AWS-LC's
      -- limit), so it closes as TLS's failure, not as a bug
      Left e -> pure (Left e)
      Right ()
        | stTlsDone st -> T.quicPostHandshake s >>= pure . fmap (const Nothing)
        | otherwise -> T.handshake s >>= pure . fmap Just
    taken <- T.quicTakeKeys s
    -- before TLS's verdict is looked at: the client may have the keys of
    -- a handshake that fails here, and what it sealed is worth reading
    forM_ (stKeyLog st) $ \f -> do
      ls <- T.keyLogTake s
      unless (B.null ls) (f ls)
    case (stepped, taken) of
      (Right r, Right ks) -> do
        (keyEvents, st1) <- foldIO installed ([], st) ks
        sends <- T.quicTake s
        sendEvents <- mapM (\(l, b) -> (\l' -> TlsSend l' b) <$> levelOfNumber l) sends
        doneEvents <- case r of
          Just Done | not (stTlsDone st1) -> do
            a <- T.agreed s
            params <- T.quicPeerTransportParams s
            pure [TlsDone (maybe B.empty id (T.agreedALPN a)) params]
          _ -> pure []
        let st2 = if null doneEvents then st1 else st1 { stTlsDone = True }
        pure (reverse keyEvents ++ sendEvents ++ doneEvents, st2)
      _ -> do
        -- keys TLS made before failing are freed, never reported: the
        -- core is closing and would not discard them
        either (const (pure ())) (mapM_ (\(_, _, k) -> Q.freePacketKeys k)) taken
        alert <- T.quicAlert s
        pure ([maybe TlsFailed TlsAlert alert], st)
  where
    installed (evs, st') (l, w, k) = do
      lvl' <- levelOfNumber l
      let (kid, st'') = register k st'
      pure (TlsKeys lvl' (if w then Write else Read) kid : evs, st'')

------------------------------------------------------------------------
-- Receiving

-- | The datagram into the receive buffer, grown if it does not fit.
intoBuffer :: ByteString -> St -> IO St
intoBuffer bs st = do
  st' <- if B.length bs <= stRecvCap st then pure st else do
    r <- mallocForeignPtrBytes (B.length bs)
    pure st { stRecv = r, stRecvCap = B.length bs }
  withForeignPtr (stRecv st') $ \p -> BU.unsafeUseAsCStringLen bs $ \(s, n) -> copyBytes p (castPtr s) n
  pure st'

-- | Each packet of the datagram, in order; its outputs performed before
-- the next is admitted.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.2
-- # For example, if decryption fails (because the keys are
-- # not available or for any other reason), the receiver MAY either
-- # discard or buffer the packet for later processing and MUST attempt to
-- # process the remaining packets.
--
-- If the first is not opened, the datagram may be a stateless reset: its
-- end is compared as it came, not as the buffer has it, unmasked. One
-- that is ends the walk.
--
-- A packet dropped before it is opened is a step of the core only as the
-- first of its datagram, which may set free what waited for one. After
-- another it has nothing to do there, and is only counted: 31 of them fit
-- a datagram, and a step looks for what to send (Fable's review of step
-- 5, L2).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # However, the comparison MUST be performed
-- # when the first packet in an incoming datagram either cannot be
-- # associated with a connection or cannot be decrypted.
walk :: Time -> PathInfo -> Ptr Word8 -> ByteString -> ByteString -> ByteString -> [(Int, Parsed)] -> St -> IO St
walk now path buf bs dgram firstDcid packets st0 = case packets of
  [] -> pure st0
  first : rest -> do
    (fate, st) <- packet (stepCore now . PacketDropped) first st0
    if fate == Unopened && isReset st then stepCore now PeerReset st else foldIO (\s p -> snd <$> packet counted p s) st rest
  where
    isReset st = B.length dgram >= leastReset && resetMatches (B.takeEnd 16 dgram) (C.connResetTokens path (stConn st))
    counted r st = do
      observed now (PacketDropped r) (stConn st) [Dropped r] st
      pure st { stOutputs = Dropped r : stOutputs st }
    packet dropped (i, parsed) st = case parsed of
      Discarded P.TooShortToSample -> notOpened (dropped TooShortToSample st)
      Discarded d -> notOpened (dropped (Unparseable d) st)
      OtherVersion {} -> notOpened (dropped UnknownVersion st)
      VersionNegotiationReceived -> notOpened (dropped UnknownVersion st)
      Parsed p
        | packetType p == Retry -> notOpened (retryPacket now buf bs i p st)
        | otherwise -> admitted dropped now Nothing path buf (B.length bs) i firstDcid p st

-- | The least a stateless reset has: five octets that look like a short
-- header's packet, and the token.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3
-- # To give an example, with the set of AEAD functions defined
-- # in [QUIC-TLS], short header packets that are smaller than 21 bytes
-- # are never valid.
leastReset :: Int
leastReset = 21

-- | What became of a packet: opened, or kept to be; or neither, so that
-- its datagram may be a stateless reset.
data Fate = OpenedOrKept | Unopened
  deriving (Eq)

notOpened, openedOrKept :: IO St -> IO (Fate, St)
notOpened = fmap ((,) Unopened)
openedOrKept = fmap ((,) OpenedOrKept)

-- | One packet, admitted by the core or not, then opened; a buffered
-- one replayed with its arrival time (step 4, part 4a-ii). What is done
-- with one dropped before it is opened is given.
admitted :: (DropReason -> St -> IO St) -> Time -> Maybe Time -> PathInfo -> Ptr Word8 -> Int -> Int -> ByteString -> Packet -> St -> IO (Fate, St)
admitted dropped now arrival path buf size i firstDcid p st =
  case C.admitPacket (stConn st) path size firstDcid p of
    Refuse r -> notOpened (dropped r st)
    -- a copy, still protected, taken before anything is unmasked
    Buffer -> do
      copy <- B.packCStringLen (castPtr (buf `plusPtr` i), packetEnd p - i)
      openedOrKept (stepCore now (PacketBuffered path (fromMaybe now arrival) copy) st)
    Unmask k -> do
      maskKeys <- keyOf k st
      let len = packetEnd p - i
          pnAt = packetNumberOffset p - i
      unmasked <- unmaskInPlace maskKeys (buf `plusPtr` i) len pnAt
      case unmasked of
        -- the parser already refused packets too short to sample
        Nothing -> notOpened (dropped TooShortToSample st)
        Just (first, truncated, pnLen) -> case C.planOpen (stConn st) p first truncated pnLen of
          DropPacket r -> notOpened (dropped r st)
          OpenWith k' op -> do
            keys <- keyOf k' st
            let hdrLen = pnAt + pnLen
            opened <- Q.openInPlace keys (opNumber op) (buf `plusPtr` i) hdrLen len
            case opened of
              Nothing -> notOpened (stepCore now (PacketUndecryptable path op) st)
              Just n -> do
                -- copies of what the core keeps (review C2)
                plain <- B.packCStringLen (castPtr (buf `plusPtr` (i + hdrLen)), n)
                let ConnectionId scid = opScid op
                    op' = op { opScid = ConnectionId (B.copy scid) }
                openedOrKept (stepCore now (maybe (PacketOpened path op' plain) (\t -> PacketOpenedAt t path op' plain) arrival) st)

-- | A Retry: for us (part 3.3 review G3), its integrity tag right (RFC
-- 9001 Section 5.8), then to the core, which decides whether to act on
-- it.
retryPacket :: Time -> Ptr Word8 -> ByteString -> Int -> Packet -> St -> IO St
retryPacket now _ bs i p st = do
  let ConnectionId ours = C.connOurId (stConn st)
      ConnectionId odcid = C.connOriginalDcid (stConn st)
      tagAt = packetNumberOffset p
      body = B.take (tagAt - i) (B.drop i bs)
      tag = B.take 16 (B.drop tagAt bs)
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.1
  -- # Valid packets sent to clients always include a Destination Connection
  -- # ID that matches a value the client selects.
  if packetDcid p /= ours then stepCore now (PacketDropped WrongConnectionId) st else do
    expected <- Q.retryIntegrityTag (retryPseudoPacket odcid body)
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.2
    -- # Clients MUST discard Retry packets that have a Retry Integrity Tag
    -- # that cannot be validated; see Section 5.8 of [QUIC-TLS].
    if expected /= tag then stepCore now (PacketDropped RetryDiscarded) st
    else stepCore now (RetryReceived (ConnectionId (B.copy (packetScid p))) (B.copy (packetToken p))) st

-- | Buffered 1-RTT packets, once the datagram that freed them is done:
-- each copied into the receive buffer, as a datagram of its own but
-- not counted again (part 3 review C1), stepped now with the time it
-- arrived (step 4, part 4a-ii).
drainReplays :: Time -> St -> IO St
drainReplays now st = case stReplays st of
  [] -> pure st
  ((path, t, bs) : rest) -> do
    st1 <- intoBuffer bs st { stReplays = rest }
    st2 <- withForeignPtr (stRecv st1) $ \buf -> do
      view <- BU.unsafePackCStringLen (castPtr buf, B.length bs)
      let shortLen = let ConnectionId ours = C.connOurId (stConn st1) in B.length ours
      case parsePacket shortLen view 0 of
        Parsed p -> snd <$> admitted (stepCore now . PacketDropped) now (Just t) path buf (B.length bs) 0 (packetDcid p) p st1
        _ -> bug "a buffered packet no longer parses"
    drainReplays now st2

------------------------------------------------------------------------
-- Header protection and sealing, alone (tested against RFC 9001
-- Appendix A; part 3.3 review C3)

-- | Removes header protection in place from a packet of the given
-- length whose packet number starts at the offset: the first octet,
-- the truncated packet number and its length; Nothing, and nothing
-- changed, if there is no whole sample (RFC 9001 Section 5.4.2).
unmaskInPlace :: PacketKeys -> Ptr Word8 -> Int -> Int -> IO (Maybe (Word8, Word64, Int))
unmaskInPlace keys p len pnAt = allocaBytes 5 $ \mask -> do
  sampled <- Q.headerMask keys p len (pnAt + 4) mask
  if not sampled then pure Nothing else do
    b0 <- peekByteOff p 0 :: IO Word8
    m0 <- peekByteOff mask 0 :: IO Word8
    -- = https://www.rfc-editor.org/rfc/rfc9001#section-5.4.1
    -- # The least significant bits of the first byte of the
    -- # packet are masked by the least significant bits of the first mask
    -- # byte, and the packet number is masked with the remaining bytes.
    let first = b0 `xor` (m0 .&. (if testBit b0 7 then 0x0f else 0x1f))
        pnLen = fromIntegral (first .&. 3) + 1
    pokeByteOff p 0 first
    pn <- foldIO (\acc k -> do
                    b <- peekByteOff p (pnAt + k) :: IO Word8
                    m <- peekByteOff mask (1 + k) :: IO Word8
                    let v = b `xor` m
                    pokeByteOff p (pnAt + k) v
                    pure (acc * 256 + fromIntegral v)) 0 [0 .. pnLen - 1]
    pure (Just (first, pn, pnLen))

-- | Seals one packet the core built into the buffer at the pointer,
-- with room for the given octets: the AEAD, then header protection.
-- The protected packet's length, or Nothing if it did not fit or is
-- too short to sample.
sealPacket :: PacketKeys -> Ptr Word8 -> Int -> OutPacket -> IO (Maybe Int)
sealPacket keys p cap op = do
  let hdr = outHeader op
      payload = outPayload op
      hl = B.length hdr
      pl = B.length payload
  if hl + pl + 16 > cap then pure Nothing else do
    BU.unsafeUseAsCStringLen hdr $ \(s, n) -> copyBytes p (castPtr s) n
    BU.unsafeUseAsCStringLen payload $ \(s, n) -> copyBytes (p `plusPtr` hl) (castPtr s) n
    sealed <- Q.sealInPlace keys (outNumber op) p hl pl cap
    case sealed of
      Nothing -> pure Nothing
      Just n -> do
        protected <- Q.protectHeader keys p (hl + n) (outPnOffset op)
        pure (if protected then Just (hl + n) else Nothing)

-- | A datagram the core built, sealed and queued to send. Its packets'
-- names are evaluated: as thunks they held the packets, unsealed, for as
-- long as the caller holds the datagram.
sealDatagram :: PathInfo -> OutDatagram -> St -> IO St
sealDatagram path d@(OutDatagram ps) st = do
  (bytes, st1) <- seal d st
  let named = [ (outLevel p, outNumber p) | p <- ps ]
      !packets = foldr (\(l, n) r -> l `seq` n `seq` r) named named
      !sent = Outgoing path bytes packets
  pure st1 { stOut = sent : stOut st1 }

-- | A datagram the core built, sealed packet by packet into the scratch
-- buffer and copied out whole.
seal :: OutDatagram -> St -> IO (ByteString, St)
seal d@(OutDatagram ps) st = do
  st1 <- if datagramSize d <= stSendCap st then pure st else do
    w <- mallocForeignPtrBytes (datagramSize d)
    pure st { stSend = w, stSendCap = datagramSize d }
  bytes <- withForeignPtr (stSend st1) $ \buf -> do
    end <- foldIO (\at op -> do
                     keys <- keyOf (outKey op) st1
                     r <- sealPacket keys (buf `plusPtr` at) (stSendCap st1 - at) op
                     maybe (bug ("a packet that cannot be sealed: " ++ show (outNumber op))) (pure . (at +)) r)
                  0 ps
    BI.create end $ \dst -> copyBytes dst buf end
  pure (bytes, st1)

------------------------------------------------------------------------
-- For tests

shellConn :: Shell -> IO Conn
shellConn (Shell ref) = stConn <$> readIORef ref

-- | Keys in the table: none once the connection has closed (part 3
-- review G7).
liveKeys :: Shell -> IO Int
liveKeys (Shell ref) = IM.size . stKeys <$> readIORef ref

-- | A configuration's TLS sessions not yet freed by the shell
-- (coverage audit SH-3).
openSessionsOf :: ShellConfig -> IO Int
openSessionsOf = T.openSessions . scTls

-- | Whether TLS is still held: not once the connection has ended
-- (space-leak review L-6), nor at a server once confirmed.
tlsHeld :: Shell -> IO Bool
tlsHeld (Shell ref) = isJust . stTls <$> readIORef ref

-- | The keys behind a 'KeyId', for a test that seals as the peer would.
keyFor :: Shell -> KeyId -> IO (Maybe PacketKeys)
keyFor (Shell ref) (KeyId k) = IM.lookup (fromIntegral k) . stKeys <$> readIORef ref

-- | Our CONNECTION_CLOSE as sealed, once the connection is closing.
sealedClose :: Shell -> IO (Maybe ByteString)
sealedClose (Shell ref) = stClose <$> readIORef ref

-- | At a server, once TLS was freed: whether every secret it gave had
-- been wiped.
wipedAtFree :: Shell -> IO (Maybe Bool)
wipedAtFree (Shell ref) = stWiped <$> readIORef ref
