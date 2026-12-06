{-# LANGUAGE OverloadedStrings #-}
-- | Two shells over an in-memory, lossless link with a fake clock
-- (docs/quic-design.md, part 3.3c). Every datagram either side sends is
-- recorded, read back with the sender's keys, and queued for the other;
-- a test delivers what is queued in order ('flush'), or takes it and
-- delivers it in its own order, again, altered, or not at all.
--
-- The invariants every test checks ('linkProblems'), on the wire:
-- packet numbers increase in sending order per side and level (part
-- 3.3 review C1); every packet read back (part 3.3c review C7); a
-- client's datagrams with an Initial, and a server's with an
-- ack-eliciting Initial, at least 1200 octets; before validation the
-- server's octets at most three times what it received; and nothing
-- sent at a level after the entry point that discarded its keys.
module Harness
  ( -- * Fixtures
    t0
  , later
  , path
  , clientPath
  , load
  , Setup(..)
  , defaultSetup
  , serverConfigFor
  , clientConfigFor
  , clientStartFor
  , serverFor
  , dropsOf
  , closedWith
    -- * The link
  , End(..)
  , Link
  , lServer
  , lClient
  , Pkt(..)
  , Rec(..)
  , newLink
  , start
  , shellOf
  , deliver
  , deliverAll
  , held
  , queued
  , inputAt
  , flush
  , flushDuplicating
  , records
  , recordOf
  , outputsOf
  , connOf
  , linkProblems
  , shutdown
  , linkOk
    -- * Reading and sealing as a peer
  , cryptoStream
  , handshakeTypes
  , sealOneRtt
  , sealWith
  , openCopy
  ) where

import Control.Monad (forM, forM_, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing)
import Data.Word (Word64)
import qualified Data.ByteString.Unsafe as BU
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr, plusPtr)
import Hyperdrive.QUIC.Connection (Conn, connDiscarded, connKeys, connPeerId, connReceived, connValidated)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error (noError)
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames)
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..), Parsed(..), decodePacketNumber, parseDatagram, shortHeader)
import Hyperdrive.QUIC.Space (SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Shell
import Hyperdrive.QUIC.Time
import Hyperdrive.TLS (ConfigSettings(..), defaultConfigSettings)
import qualified Hyperdrive.TLS as T
import Hyperdrive.TLS.QUIC (PacketKeys, Suite(..), initialSecrets, newPacketKeys, openInPlace)
import Test.QuickCheck

------------------------------------------------------------------------
-- Fixtures

t0 :: Time
t0 = Time 1000000000

later :: Time -> Word64 -> Time
later (Time t) ms = Time (t + ms * 1000000)

path, clientPath :: PathInfo
path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)
clientPath = PathInfo (pathRemote path) (pathLocal path)

load :: FilePath -> IO ByteString
load f = B.readFile ("test/data/" ++ f)

-- | What a handshake is made of.
data Setup = Setup
  { suCert         :: String               -- ^ test/data/NAME.pem and NAME.key
  , suServerGroups :: ByteString
  , suClientGroups :: ByteString
  , suSuites       :: Maybe ByteString     -- ^ the server's TLS 1.3 suites
  , suCap          :: Maybe Int            -- ^ the server's 'csFlightCap'
  , suClientAlpn   :: Maybe [ByteString]
  , suServerId     :: ByteString
  , suClientScid   :: ByteString
  , suClientDcid   :: ByteString
  } deriving (Show)

defaultSetup :: Setup
defaultSetup = Setup
  { suCert = "ec", suServerGroups = "X25519", suClientGroups = "X25519", suSuites = Nothing
  , suCap = Nothing, suClientAlpn = Nothing
  , suServerId = B.replicate 8 0x11, suClientScid = B.replicate 8 0x33, suClientDcid = B.replicate 8 0x22 }

serverConfigFor :: Setup -> IO ShellConfig
serverConfigFor su = do
  cert <- load (suCert su ++ ".pem")
  key <- load (suCert su ++ ".key")
  either (fail . show) pure =<< newShellConfig
    (defaultConfigSettings T.Server)
      { csCertificate = Just (cert, key), csGroups = Just (suServerGroups su), csCiphersuites = suSuites su }
    defaultConnSettings { csFlightCap = suCap su }

clientConfigFor :: Setup -> IO ShellConfig
clientConfigFor su = either (fail . show) pure =<< newShellConfig
  (defaultConfigSettings T.Client) { csGroups = Just (suClientGroups su) }
  defaultConnSettings { csAlpn = fromMaybe (csAlpn defaultConnSettings) (suClientAlpn su) }

clientStartFor :: Setup -> ClientStart
clientStartFor su = ClientStart clientPath (ConnectionId (suClientDcid su)) (ConnectionId (suClientScid su)) "localhost"

-- | A server for a client's Initial, as the endpoint would make it (step
-- 3's): the original Destination Connection ID, and after a Retry the
-- Retry's Source Connection ID (the address then validated by its
-- token).
serverFor :: ShellConfig -> Setup -> Time -> ByteString -> ByteString -> Maybe ByteString -> IO Shell
serverFor sc su now dgram odcid retryScid = case parseDatagram 8 dgram of
  (_, Parsed p) : _ -> fst <$> newServer sc now NewConn
    { ncPath = path, ncOurId = (ConnectionId (suServerId su), ResetToken (B.replicate 16 0x55))
    , ncOriginalDcid = ConnectionId odcid, ncRetryScid = ConnectionId <$> retryScid
    , ncClientScid = ConnectionId (packetScid p), ncValidated = retryScid /= Nothing }
  bad -> fail ("the client's datagram: " ++ show (take 1 bad))

dropsOf :: [Output] -> [DropReason]
dropsOf outs = [ r | Dropped r <- outs ]

closedWith :: [Output] -> [CloseReason]
closedWith outs = [ r | Closed r <- outs ]

------------------------------------------------------------------------
-- The link

-- | One end of the link: who sent a datagram, or who it is for.
data End = TheServer | TheClient
  deriving (Eq, Ord, Show)

other :: End -> End
other e = if e == TheServer then TheClient else TheServer

-- | A packet read back: its level, and (if the sender's key was still
-- in its table) its number and frames.
data Pkt = Pkt
  { pkLevel  :: !Level
  , pkNumber :: !(Maybe Word64)
  , pkFrames :: !(Maybe [Frame])
  } deriving (Eq, Show)

-- | A datagram sent: by whom, when, from which entry point.
data Rec = Rec
  { rFrom  :: !End
  , rTime  :: !Time
  , rEntry :: !Int
  , rBytes :: !ByteString
  , rPkts  :: ![Pkt]
  } deriving (Show)

data Link = Link
  { lServer    :: Shell
  , lClient    :: Shell
  , lNow       :: IORef Time
  , lQueue     :: IORef [(End, ByteString)]          -- ^ in flight, oldest first, by destination
  , lDeadlines :: IORef (M.Map End Time)
  , lRecs      :: IORef [Rec]                         -- ^ newest first
  , lOuts      :: IORef (M.Map End [Output])
  , lEntry     :: IORef Int
  , lLargest   :: IORef (M.Map (End, Level) Word64)   -- ^ the largest packet number each side sent
  , lDiscards  :: IORef [(Int, End, [Level])]          -- ^ after each entry point
  , lProblems  :: IORef [String]
  , lInitial   :: (PacketKeys, PacketKeys)            -- ^ the client's and the server's Initial keys
  }

shellOf :: Link -> End -> Shell
shellOf l e = if e == TheServer then lServer l else lClient l

connOf :: Link -> End -> IO Conn
connOf l = shellConn . shellOf l

-- | A link between a server and a client, with what the client sent
-- first; the Initial keys from the given ID (the client's first
-- Destination Connection ID, or a Retry's Source Connection ID).
newLink :: Time -> ByteString -> Shell -> Shell -> Sent -> IO Link
newLink now initialId server client firstSent = do
  (cs, ss) <- initialSecrets initialId
  ck <- maybe (fail "Initial keys") pure =<< newPacketKeys AES128GCM cs
  sk <- maybe (fail "Initial keys") pure =<< newPacketKeys AES128GCM ss
  l <- Link server client <$> newIORef now <*> newIORef [] <*> newIORef M.empty <*> newIORef []
         <*> newIORef M.empty <*> newIORef 0 <*> newIORef M.empty <*> newIORef [] <*> newIORef []
         <*> pure (ck, sk)
  record l TheClient firstSent
  pure l

-- | A client and a server for the setup, linked, the client's first
-- datagrams queued for the server.
start :: Setup -> IO Link
start su = do
  sc <- serverConfigFor su
  cc <- clientConfigFor su
  r <- newClient cc t0 (clientStartFor su)
  case r of
    Right (client, sent@((_, d) : _, _)) -> do
      server <- serverFor sc su t0 d (suClientDcid su) Nothing
      newLink t0 (suClientDcid su) server client sent
    Right _ -> fail "the client sent nothing"
    Left e -> fail e

problem :: Link -> String -> IO ()
problem l s = modifyIORef (lProblems l) (s :)

-- | What one entry point at a side gave back: its outputs kept, its
-- timer, its datagrams read back and queued, and the invariants.
record :: Link -> End -> Sent -> IO ()
record l e (dgrams, outs) = do
  n <- atomicModifyIORef' (lEntry l) (\k -> (k + 1, k))
  now <- readIORef (lNow l)
  c <- connOf l e
  modifyIORef (lOuts l) (M.insertWith (flip (++)) e outs)
  case [ t | Deadline t <- outs ] of
    [] -> pure ()
    ts -> modifyIORef (lDeadlines l) (M.insert e (last ts))
  forM_ dgrams $ \(_, d) -> do
    pkts <- readBack l e c d
    modifyIORef (lRecs l) (Rec e now n d pkts :)
    modifyIORef (lQueue l) (++ [(other e, d)])
  modifyIORef (lDiscards l) ((n, e, connDiscarded c) :)
  when (e == TheServer && not (connValidated c)) $ do
    sent <- sum . map (B.length . rBytes) . filter ((== TheServer) . rFrom) <$> readIORef (lRecs l)
    when (sent > 3 * connReceived c) $
      problem l ("before validation, " ++ show sent ++ " sent for " ++ show (connReceived c) ++ " received")

-- | A datagram's packets read with the sender's write keys: Initial's
-- from the ID, the others from its table.
readBack :: Link -> End -> Conn -> ByteString -> IO [Pkt]
readBack l e c d = do
  let ConnectionId peer = connPeerId c
  forM (parseDatagram (B.length peer) d) $ \(i, parsed) -> case parsed of
    Parsed p | Just lvl <- levelOf (packetType p) -> do
      keys <- case lvl of
        InitialSpace -> pure (Just (if e == TheClient then fst (lInitial l) else snd (lInitial l)))
        _ -> case K.writeKey lvl (connKeys c) of
          Just (k, _) -> keyFor (shellOf l e) k
          Nothing -> pure Nothing
      case keys of
        Nothing -> pure (Pkt lvl Nothing Nothing)
        Just ks -> do
          largest <- M.lookup (e, lvl) <$> readIORef (lLargest l)
          r <- openCopy ks largest d i p
          case r of
            Nothing -> problem l ("unreadable " ++ show lvl ++ " from " ++ show e) >> pure (Pkt lvl Nothing Nothing)
            Just (pn, fs) -> do
              -- = https://www.rfc-editor.org/rfc/rfc9000#section-12.3
              -- # A QUIC endpoint MUST NOT reuse a packet number within the same
              -- # packet number space in one connection.
              forM_ largest $ \prev -> when (pn <= prev) $
                problem l (show e ++ " sent " ++ show lvl ++ " packet " ++ show pn ++ " after " ++ show prev)
              modifyIORef (lLargest l) (M.insertWith max (e, lvl) pn)
              pure (Pkt lvl (Just pn) (Just fs))
    other' -> do
      problem l (show e ++ " sent a packet that does not parse: " ++ show other')
      pure (Pkt InitialSpace Nothing Nothing)
  where
    levelOf t = case t of
      Initial -> Just InitialSpace
      Handshake -> Just HandshakeSpace
      OneRtt -> Just ApplicationSpace
      _ -> Nothing

-- | A packet unmasked and opened in a copy: its number and frames.
openCopy :: PacketKeys -> Maybe Word64 -> ByteString -> Int -> Packet -> IO (Maybe (Word64, [Frame]))
openCopy keys largest d i p = do
  let len = packetEnd p - i
      pnAt = packetNumberOffset p - i
  fp <- mallocForeignPtrBytes (max 1 len)
  withForeignPtr fp $ \buf -> do
    BU.unsafeUseAsCStringLen (B.take len (B.drop i d)) $ \(s, n) -> copyBytes buf (castPtr s) n
    u <- unmaskInPlace keys buf len pnAt
    case u of
      Nothing -> pure Nothing
      Just (_, truncated, pnLen) -> do
        let pn = decodePacketNumber largest truncated (8 * pnLen)
            hdrLen = pnAt + pnLen
        opened <- openInPlace keys pn buf hdrLen len
        case opened of
          Nothing -> pure Nothing
          Just n -> do
            plain <- B.packCStringLen (castPtr (buf `plusPtr` hdrLen), n)
            pure (either (const Nothing) (\fs -> Just (pn, fs)) (decodeFrames (packetType p) plain))

-- | Everything queued for a side, taken out of the link.
held :: Link -> End -> IO [ByteString]
held l e = atomicModifyIORef' (lQueue l) $ \q -> ([ x | x@(to, _) <- q, to /= e ], [ d | (to, d) <- q, to == e ])

-- | Everything queued for a side, left in the link.
queued :: Link -> End -> IO [ByteString]
queued l e = (\q -> [ d | (to, d) <- q, to == e ]) <$> readIORef (lQueue l)

-- | A datagram delivered to a side now.
deliver :: Link -> End -> ByteString -> IO ()
deliver l e d = do
  now <- readIORef (lNow l)
  sent <- receive (shellOf l e) now (if e == TheServer then path else clientPath) d
  record l e sent

-- | What was queued for a side, delivered in order (what that sends is
-- queued, not delivered).
deliverAll :: Link -> End -> IO ()
deliverAll l e = held l e >>= mapM_ (deliver l e)

inputAt :: Link -> End -> Input -> IO ()
inputAt l e i = do
  now <- readIORef (lNow l)
  sent <- input (shellOf l e) now i
  record l e sent

-- | Delivers everything in order; when nothing is in flight, moves the
-- clock to the earlier timer and fires it (part 3.3 review G6); until
-- neither side has anything to send or a timer set.
flush :: Link -> IO ()
flush = flushDuplicating (const False)

-- | As 'flush', delivering the nth datagram twice when asked.
flushDuplicating :: (Int -> Bool) -> Link -> IO ()
flushDuplicating dup l = go 0
  where
    go :: Int -> IO ()
    go n | n > 300 = problem l "the link never went quiet"
    go n = do
      q <- readIORef (lQueue l)
      case q of
        (e, d) : rest -> do
          writeIORef (lQueue l) rest
          deliver l e d
          when (dup n) (deliver l e d)
          go (n + 1)
        [] -> do
          ds <- readIORef (lDeadlines l)
          case sortOn snd (M.toList ds) of
            [] -> pure ()
            (e, t) : _ -> do
              modifyIORef (lNow l) (max t)
              modifyIORef (lDeadlines l) (M.delete e)
              inputAt l e Timeout
              go (n + 1)

records :: Link -> IO [Rec]
records l = reverse <$> readIORef (lRecs l)

-- | The record of a datagram sent, by its octets.
recordOf :: Link -> ByteString -> IO (Maybe Rec)
recordOf l d = (\rs -> case [ r | r <- rs, rBytes r == d ] of
                         r : _ -> Just r
                         [] -> Nothing) <$> readIORef (lRecs l)

-- | Everything a side gave the caller, in order.
outputsOf :: Link -> End -> IO [Output]
outputsOf l e = M.findWithDefault [] e <$> readIORef (lOuts l)

-- | The invariants, on everything sent so far.
linkProblems :: Link -> IO [String]
linkProblems l = do
  recs <- records l
  found <- reverse <$> readIORef (lProblems l)
  discards <- readIORef (lDiscards l)
  let firstDiscard e lvl = case [ n | (n, e', ls) <- discards, e' == e, lvl `elem` ls ] of
        [] -> Nothing
        ns -> Just (minimum ns)
      skipped = [ "a packet not read back: " ++ show (rFrom r, pkLevel p) | r <- recs, p <- rPkts r, isNothing (pkFrames p) ]
      short = [ show (rFrom r) ++ " sent an Initial in " ++ show (B.length (rBytes r)) ++ " octets"
              | r <- recs, B.length (rBytes r) < 1200
              , let initials = [ p | p <- rPkts r, pkLevel p == InitialSpace ]
              , not (null initials)
              , rFrom r == TheClient || any eliciting initials ]
      afterDiscard = [ show (rFrom r) ++ " sent at " ++ show (pkLevel p) ++ " after discarding its keys"
                     | r <- recs, p <- rPkts r, Just n <- [firstDiscard (rFrom r) (pkLevel p)], rEntry r > n ]
  pure (found ++ skipped ++ short ++ afterDiscard)
  where
    eliciting p = any S.isAckEliciting (fromMaybe [] (pkFrames p))

-- | Both sides shut down: whether the server's TLS was wiped when freed
-- (Nothing if it never was), and the keys left in each table.
shutdown :: Link -> IO (Maybe Bool, (Int, Int))
shutdown l = do
  wiped <- wipedAtFree (lServer l)
  now <- readIORef (lNow l)
  _ <- input (lServer l) (later now 1) (Shutdown noError)
  _ <- input (lClient l) (later now 1) (Shutdown noError)
  live <- (,) <$> liveKeys (lServer l) <*> liveKeys (lClient l)
  closeShell (lServer l)
  closeShell (lClient l)
  pure (wiped, live)

-- | The invariants, then both sides shut down with no key left.
linkOk :: Link -> IO Property
linkOk l = do
  ps <- linkProblems l
  (_, live) <- shutdown l
  pure (counterexample (unlines ps) (null ps) .&&. counterexample "no key left after Shutdown" (live === (0, 0)))

------------------------------------------------------------------------
-- Reading and sealing as a peer

-- | The CRYPTO octets a side sent at a level, in order of offset.
cryptoStream :: End -> Level -> [Rec] -> ByteString
cryptoStream e lvl recs =
  let pieces = M.fromList [ (o, b) | r <- recs, rFrom r == e, p <- rPkts r, pkLevel p == lvl
                                   , Crypto o b <- fromMaybe [] (pkFrames p) ]
  in B.concat (M.elems pieces)

-- | The types of the TLS handshake messages in a stream.
handshakeTypes :: ByteString -> [Int]
handshakeTypes bs
  | B.length bs < 4 = []
  | otherwise =
      let len = foldl (\a b -> a * 256 + fromIntegral b) 0 (B.unpack (B.take 3 (B.drop 1 bs)))
      in fromIntegral (B.head bs) : handshakeTypes (B.drop (4 + len) bs)

-- | A 1-RTT packet to the given ID, sealed with keys as the peer would:
-- its frames padded so it can be sampled.
sealOneRtt :: PacketKeys -> Bool -> ByteString -> Word64 -> ByteString -> IO ByteString
sealOneRtt keys phase dcid pn frames =
  let header = shortHeader dcid False phase 2 pn
  in sealWith keys (OutPacket (K.KeyId 0) pn header (B.length header - 2) (frames <> B.replicate 20 0))

-- | One packet sealed by the shell's own sealing.
sealWith :: PacketKeys -> OutPacket -> IO ByteString
sealWith keys op = do
  fp <- mallocForeignPtrBytes 2048
  withForeignPtr fp $ \buf -> do
    r <- sealPacket keys buf 2048 op
    maybe (fail "not sealed") (\n -> B.packCStringLen (castPtr buf, n)) r
