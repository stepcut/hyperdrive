{-# LANGUAGE OverloadedStrings #-}
-- | Two shells over an in-memory link with a fake clock, lossless unless
-- given faults ('suFaults', "LinkFaults")
-- (docs/quic-design.md, part 3.3c). Every datagram either side sends is
-- recorded, read back with the sender's keys, and queued for the other;
-- a test delivers what is queued in order ('flush'), or takes it and
-- delivers it in its own order, again, altered, or not at all.
--
-- The invariants every test checks ('linkProblems'), on the wire:
-- packet numbers increase in sending order per side and level (part
-- 3.3 review C1); every packet read back (part 3.3c review C7); a
-- client's datagrams with an Initial, and a server's with an
-- ack-eliciting Initial, at least 1200 octets; none below 30; before
-- validation the
-- server's octets at most three times what it received; nothing sent
-- at a level after the entry point that discarded its keys; and once a
-- side has sealed its CONNECTION_CLOSE, nothing but that close, whose
-- repeats are the one exception to new packet numbers (RFC 9000
-- Section 10.2.1; part 4 review C8); and no STREAM or RESET_STREAM
-- frame past the receiver's limits as last sent ('streamLimitProblems',
-- part 3d); and each side's loss recovery as RFC 9002 Appendix A has
-- it, step by step ('watch', step 4, part 4a-iii).
--
-- The client is behind a NAT (step 5, part 5d-iii): the server sees the
-- address the NAT gives it, which a test changes at any moment
-- ('rebind'), and can have a copy of a datagram come from any other
-- ('spoof'). So the server's three times what it received is judged for
-- each address, and an address is taken as the client's only once the
-- answer to a challenge sent there has arrived; and whatever is not for
-- a path's validation goes to the address in use.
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
  , Server
  , serverFor
  , serverByHand
  , endpointFor
  , begun
  , routable
  , seeded
  , observed
  , observedFrom
  , dropsOf
  , closedWith
  , endedBy
  , closesSent
  , levelOfHeader
    -- * The link
  , End(..)
  , otherEnd
  , Link
  , lServer
  , lEndpoint
  , lClient
  , lRecs
  , linkNow
  , advance
  , Pkt(..)
  , Rec(..)
  , newLink
  , newLinkOver
  , clearFaults
  , linkCarries
  , tallies
  , socketTakes
  , watch
  , feedsOf
  , start
  , rebind
  , alsoReaches
  , answersIn
  , spoof
  , outside
  , throughNat
  , shellOf
  , deliver
  , deliverAll
  , deliverOuts
  , held
  , queued
  , reorderQueue
  , inputAt
  , timerAt
  , fireTimer
  , flush
  , flushDuplicating
  , Flush(..)
  , defaultFlush
  , flushWith
  , quiescent
  , bothConfirmed
  , deliverNext
  , feedInputs
  , records
  , delivered
  , deliveredAt
  , recordOf
  , outputsOf
  , connOf
  , linkProblems
  , streamLimitProblems
  , shutdown
  , linkOk
    -- * Reading and sealing as a peer
  , cryptoStream
  , handshakeTypes
  , sealOneRtt
  , sealWith
  , openCopy
  ) where

import Control.Monad (foldM, forM, forM_, unless, when)
import Data.Bits (shiftR, testBit, xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import Data.List (partition, sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import System.Environment (lookupEnv)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Word (Word64, Word8)
import qualified Data.ByteString.Unsafe as BU
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr, plusPtr)
import Hyperdrive.QUIC.Congestion (SendStop(..))
import Hyperdrive.QUIC.Connection (Conn, connDiscarded, connHeld, connKeys, connPeerId, connPeerParameters, connPaths, connSendStop, connSpace, connState, PathView(..))
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error (TransportError)
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames)
import qualified Hyperdrive.QUIC.Keys as K
import qualified Hyperdrive.QUIC.PathValidation as PV
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..), Parsed(..), decodePacketNumber, parseDatagram, shortHeader)
import Hyperdrive.QUIC.Space (SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Endpoint (AdmissionSettings(..), ConnHandle, EndpointCounts(..), EndpointSettings(..), defaultEndpointSettings)
import Hyperdrive.QUIC.Shell
import Hyperdrive.QUIC.Shell.Endpoint
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters (TransportParameters(..))
import Hyperdrive.TLS (ConfigSettings(..), defaultConfigSettings)
import qualified Hyperdrive.TLS as T
import Hyperdrive.TLS.QUIC (PacketKeys, Suite(..), initialSecrets, newPacketKeys, openInPlace)
import LinkFaults
import RecoveryFeed (Feed, feedObserver, feedProblems, newFeed, sealedThenDiscarded)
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
  , suServerId     :: ByteString           -- ^ its first; through the endpoint only if 'routable'
  , suClientScid   :: ByteString
  , suClientDcid   :: ByteString
  , suIdle         :: (Word64, Word64)     -- ^ the server's and the client's max_idle_timeout, ms; 0 is none
  , suHandshake    :: Maybe Duration       -- ^ the server's handshake deadline; none by default
  , suLimit        :: Maybe Word64         -- ^ both sides' confidentiality limit; the default's 2^23 if none
  , suSeed         :: Word64               -- ^ the seed of the server's entropy; the client's is the next
  , suParams       :: (Maybe TransportParameters, Maybe TransportParameters)
                                           -- ^ the server's and the client's, in place of the default (the
                                           --   max_idle_timeout still 'suIdle''s)
  , suInitialRtt   :: Duration             -- ^ both sides' initial RTT, and their models' (part 4d-ii)
  , suMaxDatagram  :: Int                  -- ^ both sides' 'csMaxDatagram' (part 4e-iii)
  , suFaults       :: Maybe (Word64, Faults, Faults)
                                           -- ^ a seed, and what the link does to what the server and the client send;
                                           --   without, nothing is lost or late
  } deriving (Show)

defaultSetup :: Setup
defaultSetup = Setup
  { suCert = "ec", suServerGroups = "X25519", suClientGroups = "X25519", suSuites = Nothing
  , suCap = Nothing, suClientAlpn = Nothing
  , suServerId = B.cons 0xe7 (B.replicate 7 0x11), suClientScid = B.replicate 8 0x33, suClientDcid = B.replicate 8 0x22
  , suIdle = (0, 0), suHandshake = Nothing, suLimit = Nothing, suSeed = 1, suParams = (Nothing, Nothing)
  , suInitialRtt = csInitialRtt testSettings, suMaxDatagram = csMaxDatagram testSettings, suFaults = Nothing }

serverConfigFor :: Setup -> IO ShellConfig
serverConfigFor su = do
  cert <- load (suCert su ++ ".pem")
  key <- load (suCert su ++ ".key")
  entropy <- seeded (suSeed su)
  fmap (withEntropySource entropy) . either (fail . show) pure =<< newShellConfig
    (defaultConfigSettings T.Server)
      { csCertificate = Just (cert, key), csGroups = Just (suServerGroups su), csCiphersuites = suSuites su }
    (limited su (idleOf (fst (suParams su)) (fst (suIdle su)))) { csFlightCap = suCap su, csHandshakeTimeout = suHandshake su }

clientConfigFor :: Setup -> IO ShellConfig
clientConfigFor su = do
 entropy <- seeded (suSeed su + 1)
 fmap (withEntropySource entropy) . either (fail . show) pure =<< newShellConfig
  (defaultConfigSettings T.Client) { csGroups = Just (suClientGroups su) }
  (limited su (idleOf (snd (suParams su)) (snd (suIdle su)))) { csAlpn = fromMaybe (csAlpn defaultConnSettings) (suClientAlpn su) }

-- | A fixed sequence of random octets from a seed (SplitMix64), so a run
-- skips the same packet numbers each time (step 4, part 4a-ii; decided
-- 2026-12-17).
seeded :: Word64 -> IO (Int -> IO ByteString)
seeded seed = do
  ref <- newIORef seed
  pure $ \n -> do
    ws <- mapM (const (atomicModifyIORef' ref (\x -> let x' = x + 0x9e3779b97f4a7c15 in (x', mix x')))) [1 .. (n + 7) `div` 8]
    pure (B.take n (B.pack [ fromIntegral (w `shiftR` (8 * k)) | w <- ws, k <- [0 .. 7] ]))
  where
    mix z0 = let z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
                 z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
             in z2 `xor` (z2 `shiftR` 31)

-- | The configuration with RFC 9002 Appendix A beside each connection
-- made from it (step 4, part 4a-iii): its feed, for 'watch'. One feed
-- follows one connection.
observed :: ShellConfig -> IO (ShellConfig, Feed)
observed = observedFrom (csInitialRtt testSettings)

-- | 'observed', with the initial RTT the configuration has.
observedFrom :: Duration -> ShellConfig -> IO (ShellConfig, Feed)
observedFrom rtt sc = do
  feed <- newFeed rtt
  pure (withStepObserver (feedObserver feed) sc, feed)

limited :: Setup -> ConnSettings -> ConnSettings
limited su st = (maybe st (\n -> st { csConfidentialityLimit = n }) (suLimit su)) { csInitialRtt = suInitialRtt su, csMaxDatagram = suMaxDatagram su }

-- | A 10 ms initial RTT, so that closing and draining last at most 165
-- ms of the fake clock rather than 3 s (part 4 review G8); 78 ms once
-- confirmed after the RTT samples, all 0 ns (step 4). No handshake
-- deadline, as no idle timeout: 'flush' never meets one unless a test
-- asks for it (part 5 review C4). Path MTU probes up to Ethernet's 1472
-- (part 4e): the link fragments nothing, so it needs no don't-fragment
-- bit.
testSettings :: ConnSettings
testSettings = defaultConnSettings { csInitialRtt = milliseconds 10, csHandshakeTimeout = Nothing, csMaxDatagram = 1472 }

-- | The test settings with the parameters given, if any, and a
-- max_idle_timeout. With none (the default), 'flush' never meets an
-- idle timer.
idleOf :: Maybe TransportParameters -> Word64 -> ConnSettings
idleOf params ms = testSettings { csParameters = (fromMaybe (csParameters testSettings) params) { tpMaxIdleTimeout = ms } }

clientStartFor :: Setup -> ClientStart
clientStartFor su = ClientStart clientPath (ConnectionId (suClientDcid su)) (ConnectionId (suClientScid su)) "localhost" False B.empty

-- | The server's side of a link: its shell, and the endpoint before it
-- with the connection's handle there, unless it was made by hand.
data Server = Server !Shell !(Maybe (EndpointShell, ConnHandle))

-- | Whether the endpoint could have made this ID: its IDs are 8 octets,
-- the first fixed, and it routes no others.
routable :: ByteString -> Bool
routable cid = B.length cid == 8 && B.head cid == 0xe7

-- | A server for a client's Initial: one the endpoint made (step 5, part
-- 5c), or by hand for an ID the endpoint does not make.
serverFor :: ShellConfig -> Setup -> Time -> ByteString -> IO Server
serverFor sc su now dgram
  | routable (suServerId su) = endpointFor su now [] >>= \es -> begun sc es now id dgram
  | otherwise = serverByHand sc su now dgram (suClientDcid su) Nothing

-- | The endpoint's shell for a setup. Its octets are from the setup's
-- seed, but for its connection IDs: first the Retry's, if one is given,
-- and then every Initial without a token draws a Retry; then
-- 'suServerId'. No connection spins.
endpointFor :: Setup -> Time -> [ByteString] -> IO EndpointShell
endpointFor su now retryScid = do
  octets <- seeded (suSeed su + 1000)
  ids <- newIORef (map (B.drop 1) (retryScid ++ [suServerId su]))
  let draw n = case n of
        1 -> pure (B.singleton 0)
        7 -> atomicModifyIORef' ids (\is -> (drop 1 is, take 1 is)) >>= \is -> case is of
          i : _ -> pure i
          [] -> octets n
        _ -> octets n
      st = defaultEndpointSettings
  newEndpointShellFrom draw st { esAdmission = (esAdmission st) { alwaysRetry = not (null retryScid) } } now

-- | The connection the endpoint begins for a client's datagram, changed
-- as a test asks.
begun :: ShellConfig -> EndpointShell -> Time -> (NewConn -> NewConn) -> ByteString -> IO Server
begun sc es now change dgram = datagram es now path dgram >>= \as -> case as of
  [Begin h nc _] -> (\(sh, _) -> Server sh (Just (es, h))) <$> newServer sc now (change nc)
  _ -> fail ("the client's datagram, at the endpoint: " ++ show as)

-- | A server for a client's Initial without an endpoint: the original
-- Destination Connection ID, and after a Retry the Retry's Source
-- Connection ID (the address then validated by its token).
serverByHand :: ShellConfig -> Setup -> Time -> ByteString -> ByteString -> Maybe ByteString -> IO Server
serverByHand sc su now dgram odcid retryScid = case parseDatagram 8 dgram of
  (_, Parsed p) : _ -> (\(sh, _) -> Server sh Nothing) <$> newServer sc now NewConn
    { ncPath = path, ncOurId = (ConnectionId (suServerId su), ResetToken (B.replicate 16 0x55))
    , ncOriginalDcid = ConnectionId odcid, ncRetryScid = ConnectionId <$> retryScid
    , ncClientScid = ConnectionId (packetScid p), ncValidated = retryScid /= Nothing, ncSpin = False, ncEntropy = B.empty }
  bad -> fail ("the client's datagram: " ++ show (take 1 bad))

dropsOf :: [Output] -> [DropReason]
dropsOf outs = [ r | Dropped r <- outs ]

closedWith :: [Output] -> [CloseReason]
closedWith outs = [ r | Closed r <- outs ]

-- | The transport errors our side closed with, once it has ended.
endedBy :: [Output] -> [TransportError]
endedBy outs = [ e | Closed (ClosedByUs (TransportCode e _) _) <- outs ]

-- | The CONNECTION_CLOSE frames in the close a side sealed, by level.
closesSent :: [Output] -> [(Level, Frame)]
closesSent outs = [ (lvl, f) | SealClose (OutDatagram ps) <- outs, p <- ps
                             , let (lvl, ty) = levelOfHeader (B.head (outHeader p))
                             , Right fs <- [decodeFrames ty (outPayload p)], f@ConnectionClose {} <- fs ]

-- | A packet's level and type from its first octet, header protection
-- removed.
levelOfHeader :: Word8 -> (Level, PacketType)
levelOfHeader b
  | not (b `testBit` 7) = (ApplicationSpace, OneRtt)
  | (b `shiftR` 4) `mod` 4 == 0 = (InitialSpace, Initial)
  | otherwise = (HandshakeSpace, Handshake)

------------------------------------------------------------------------
-- The link

-- | One end of the link: who sent a datagram, or who it is for.
data End = TheServer | TheClient
  deriving (Eq, Ord, Show)

other :: End -> End
other e = if e == TheServer then TheClient else TheServer

-- | The other end, for the tests.
otherEnd :: End -> End
otherEnd = other

-- | A packet read back: its level, and (if the sender's key was still
-- in its table) its number and frames.
data Pkt = Pkt
  { pkLevel  :: !Level
  , pkNumber :: !(Maybe Word64)
  , pkFrames :: !(Maybe [Frame])
  } deriving (Eq, Show)

-- | A datagram sent: by whom, when, from which entry point, and by which
-- path as the sender knows it.
data Rec = Rec
  { rFrom  :: !End
  , rTime  :: !Time
  , rEntry :: !Int
  , rBytes :: !ByteString
  , rPkts  :: ![Pkt]
  , rPath  :: !PathInfo
  } deriving (Show)

data Link = Link
  { lServer    :: Shell
  , lEndpoint  :: Maybe (EndpointShell, ConnHandle)   -- ^ what is before the server (step 5, part 5c)
  , lClient    :: Shell
  , lNow       :: IORef Time
  , lQueue     :: IORef (M.Map (Time, Word64) (End, Flying))
                                                    -- ^ in flight, by destination, at the time each is delivered;
                                                    --   the sequence number keeps the order queued among equal
                                                    --   times (step 4, part 4d-i)
  , lDeadlines :: IORef (M.Map End Time)
  , lRecs      :: IORef [Rec]                         -- ^ newest first
  , lOuts      :: IORef [(End, [Output])]               -- ^ newest first
  , lEntry     :: IORef Int
  , lLargest   :: IORef (M.Map (End, Level) Word64)   -- ^ the largest packet number each side sent
  , lDiscards  :: IORef [(Int, End, [Level])]          -- ^ newest first: a side's discarded levels, at each entry that changed them
  , lProblems  :: IORef [String]
  , lInitial   :: (PacketKeys, PacketKeys)            -- ^ the client's and the server's Initial keys
  , lCloses    :: IORef (M.Map End (OutDatagram, Bool)) -- ^ each side's close as built, and whether it has gone
  , lWriteGen  :: IORef (M.Map End Word64)              -- ^ each side's 1-RTT write generation after its last entry (part 6)
  , lDelivered :: IORef [(Time, End, ByteString)]       -- ^ newest first: each datagram delivered, when and to whom
  , lFeeds     :: IORef [(End, Feed)]                   -- ^ the models beside the sides ('watch')
  , lKeyGone   :: IORef (Set.Set (ByteString, Int))     -- ^ packets, by datagram and place, sealed with a key the same
                                                        --   entry discarded: not read back (step 4, part 4b-ii)
  , lSeq       :: IORef Word64                          -- ^ the next datagram's sequence number in the queue (4d-i)
  , lFaults    :: IORef (M.Map End (Faults, LinkWay)) -- ^ what the link does to what each side sends; none, nothing (4d-ii)
  , lSocket    :: IORef (M.Map End Int)               -- ^ the largest datagram each side's socket takes; none, any (4e-ii)
  , lRefused   :: IORef [(End, PathInfo, [(Level, Word64)], Int)] -- ^ those it refused, not yet told: newest first ('tellRefused')
  , lIds       :: IORef Word64                          -- ^ the connection IDs given to either side (step 5, part 5a)
  , lNat       :: IORef Nat                             -- ^ what is between the client and the server (5d-iii)
  }

-- | A datagram in flight, with the client's address as the server sees
-- it: where it came from, or where it is going.
type Flying = (Address, ByteString)

-- | The client's NAT, and what the harness knows of each address.
data Nat = Nat
  { natNow    :: !Address                       -- ^ where the client's datagrams come from
  , natAlso   :: ![Address]                     -- ^ others from which the client is still reached
  , natBudget :: !(M.Map Address (Int, Int))    -- ^ octets delivered from each to the server, and sent to it
  , natFree   :: !(Set.Set Address)             -- ^ those the server had validated after its last entry
  , natLost   :: !(Set.Set Address)             -- ^ those it asked without end
  , natActive :: !(Maybe Address)               -- ^ the one in use after its last entry
  , natAsked  :: !(M.Map ByteString Address)    -- ^ the server's challenges, by their data
  , natAnswer :: !(M.Map ByteString [ByteString]) -- ^ the answers in a datagram of the client's
  , natProven :: !(Set.Set Address)             -- ^ those a challenge to which was answered; the first, by the handshake
  , natMissed :: !Int                           -- ^ datagrams for an address the client is not at
  }

-- | The client's address changed: what it sent before still arrives from
-- the old one, and what is on its way there is lost.
rebind :: Link -> Address -> IO ()
rebind l a = modifyIORef' (lNat l) (\n -> n { natNow = a })

-- | An address at which the client is reached as well: one it had, or an
-- attacker's who passes everything on.
alsoReaches :: Link -> Address -> IO ()
alsoReaches l a = modifyIORef' (lNat l) (\n -> n { natAlso = a : natAlso n })

-- | The answers to the server's challenges in a datagram a test sealed by
-- hand; those in the client's own are noted as it sends them.
answersIn :: Link -> ByteString -> [ByteString] -> IO ()
answersIn l d bs = modifyIORef' (lNat l) (\n -> n { natAnswer = M.insert d bs (natAnswer n) })

-- | A datagram given to the server now, as if from this address, its
-- application answering.
spoof :: Flush -> Link -> Address -> ByteString -> IO ()
spoof f l a d = deliverOuts l TheServer (a, d) >>= fApp f TheServer >>= feedInputs f l TheServer

-- | The client's address as the server sees it.
outside :: Link -> IO Address
outside l = natNow <$> readIORef (lNat l)

-- | How many datagrams went to an address the client was not at.
throughNat :: Link -> IO Int
throughNat l = natMissed <$> readIORef (lNat l)

-- | The server's path to an address.
pathTo :: Address -> PathInfo
pathTo a = path { pathRemote = a }

shellOf :: Link -> End -> Shell
shellOf l e = if e == TheServer then lServer l else lClient l

-- | The link's clock.
linkNow :: Link -> IO Time
linkNow = readIORef . lNow

-- | The link's clock moved on, by milliseconds.
advance :: Link -> Word64 -> IO ()
advance l ms = modifyIORef (lNow l) (`later` ms)

connOf :: Link -> End -> IO Conn
connOf l = shellConn . shellOf l

-- | A link between a server and a client, with what the client sent
-- first; the Initial keys from the given ID (the client's first
-- Destination Connection ID, or a Retry's Source Connection ID).
newLink :: Time -> ByteString -> Server -> Shell -> Sent -> IO Link
newLink = newLinkOver Nothing

-- | 'newLink', with 'suFaults': they meet the client's first datagrams
-- too.
newLinkOver :: Maybe (Word64, Faults, Faults) -> Time -> ByteString -> Server -> Shell -> Sent -> IO Link
newLinkOver faults now initialId (Server server endpoint) client firstSent = do
  (cs, ss) <- initialSecrets initialId
  ck <- maybe (fail "Initial keys") pure =<< newPacketKeys AES128GCM cs
  sk <- maybe (fail "Initial keys") pure =<< newPacketKeys AES128GCM ss
  l <- Link server endpoint client <$> newIORef now <*> newIORef M.empty <*> newIORef M.empty <*> newIORef []
         <*> newIORef [] <*> newIORef 0 <*> newIORef M.empty <*> newIORef [] <*> newIORef []
         <*> pure (ck, sk) <*> newIORef M.empty <*> newIORef M.empty <*> newIORef [] <*> newIORef [] <*> newIORef Set.empty
         <*> newIORef 0
         <*> newIORef (M.fromList [ x | Just (seed, s, c) <- [faults], x <- [ (TheServer, (s, newLinkWay s (2 * seed)))
                                                                         , (TheClient, (c, newLinkWay c (2 * seed + 1))) ] ])
         <*> newIORef M.empty <*> newIORef [] <*> newIORef 0
         <*> newIORef (Nat home [] M.empty Set.empty Set.empty Nothing M.empty M.empty (Set.singleton home) 0)
  record l TheClient firstSent
  pure l
  where home = pathRemote path

-- | A side's model, whose differences 'linkProblems' reports.
-- What the feed saw of sealing and discarding before it watched (the
-- entries 'newLink' recorded) is forgotten (Fable's review of the 4b-ii
-- fixes, S2).
watch :: Link -> End -> Feed -> IO ()
watch l e feed = sealedThenDiscarded feed >> modifyIORef (lFeeds l) ((e, feed) :)

-- | The models watching the sides.
feedsOf :: Link -> IO [(End, Feed)]
feedsOf l = reverse <$> readIORef (lFeeds l)

-- | A client and a server for the setup, linked, the client's first
-- datagrams queued for the server, each watched by the model.
start :: Setup -> IO Link
start su = do
  (sc, sf) <- observedFrom (suInitialRtt su) =<< serverConfigFor su
  (cc, cf) <- observedFrom (suInitialRtt su) =<< clientConfigFor su
  r <- newClient cc t0 (clientStartFor su)
  case r of
    Right (client, sent@(Outgoing _ d _ : _, _)) -> do
      server <- serverFor sc su t0 d
      l <- newLinkOver (suFaults su) t0 (suClientDcid su) server client sent
      watch l TheServer sf
      watch l TheClient cf
      pure l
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
  modifyIORef' (lOuts l) ((e, outs) :)
  -- an entry's last Deadline is the side's timer; none, no timer
  modifyIORef (lDeadlines l) $ case [ t | Deadline t <- outs ] of
    [] -> M.delete e
    ts -> M.insert e (last ts)
  closedBefore <- M.member e <$> readIORef (lCloses l)
  forM_ [ d | SealClose d <- outs ] $ \d -> modifyIORef (lCloses l) (M.insert e (d, False))
  sealedBytes <- sealedClose (shellOf l e)
  -- whether this entry updated the side's write keys, and whether a
  -- packet of it has been read with the new key yet (part 6)
  before <- M.findWithDefault 0 e <$> readIORef (lWriteGen l)
  let gen = K.writeGeneration (connKeys c)
  modifyIORef (lWriteGen l) (M.insert e gen)
  seenCurrent <- newIORef False
  -- a key discarded after something was sent, in the order of the
  -- entry's steps, from the model watching the side (Fable's review of
  -- 4b-ii, C4); with none watching, no packet is excused
  feeds <- readIORef (lFeeds l)
  discardAfterSend <- or <$> mapM sealedThenDiscarded [ fd | (e', fd) <- feeds, e' == e ]
  when (e == TheServer) $ validations l c
  forM_ dgrams $ \(Outgoing to d given) -> do
    let isClose = Just d == sealedBytes
    pkts <- if isClose then closeBack l e
            else do
              when closedBefore $ problem l (show e ++ " sent something other than its close after closing")
              readBack l e c d (gen /= before) seenCurrent discardAfterSend
    -- the shell's word for its packets, a close's kept back (step 6,
    -- part 6a); one not read back has no number to compare
    let found = [ (pkLevel p, pkNumber p) | p <- pkts ]
    when (if isClose then not (null given) else map fst found /= map fst given || or [ pn /= n' | ((_, Just pn), (_, n')) <- zip found given ]) $
      problem l (show e ++ " sent " ++ show found ++ ", and said " ++ show given)
    -- none larger than the peer takes (part 4e); the path's size is
    -- judged at each step, by the model watching the side
    when (maybe False ((< fromIntegral (B.length d)) . tpMaxUdpPayloadSize) (connPeerParameters c)) $
      problem l (show e ++ " sent " ++ show (B.length d) ++ " octets, past its peer's max_udp_payload_size")
    -- a shorter one could get no Stateless Reset for its answer, one
    -- octet shorter still (RFC 9000 Section 10.3.3)
    when (B.length d < 30) $ problem l (show e ++ " sent " ++ show (B.length d) ++ " octets")
    modifyIORef (lRecs l) (Rec e now n d pkts to :)
    if e == TheServer then serverSent l c to d pkts
      else forM_ [ rs | rs@(_ : _) <- [[ b | p <- pkts, PathResponse b <- fromMaybe [] (pkFrames p) ]] ] $ \rs ->
             answersIn l d rs
    refusing <- maybe False (B.length d >) . M.lookup e <$> readIORef (lSocket l)
    if refusing
      then modifyIORef (lRefused l) ((e, to, given, B.length d) :)
      else transmit l now e to d
  -- only a change is kept, forced, so no entry holds its 'Conn' (Fable's
  -- review of the 3d-i fixes, M3 and L1)
  let ds = connDiscarded c
  modifyIORef' (lDiscards l) $ \xs -> case [ ls | (_, e', ls) <- xs, e' == e ] of
    prev : _ | prev == ds -> xs
    _ -> foldr seq () ds `seq` ((n, e, ds) : xs)
  when (e == TheServer) $ do
    nat <- readIORef (lNat l)
    forM_ [ (a, r, s) | (a, (r, s)) <- M.toList (natBudget nat), not (Set.member a (natFree nat)), s > 3 * r ] $ \(a, r, s) ->
      problem l ("before validation, " ++ show s ++ " sent for " ++ show r ++ " received, " ++ show a)
    writeIORef (lNat l) $! nat { natLost = lostNow c, natActive = Just (activeNow c) }

-- | The addresses the server holds for validated, after an entry: each
-- must have been proven to the harness; and what was sent to one that is
-- held no longer counts from now.
validations :: Link -> Conn -> IO ()
validations l c = do
  nat <- readIORef (lNat l)
  let views = M.fromList [ (pathRemote (viewInfo v), v) | v <- connPaths c ]
      free = M.keysSet (M.filter viewValidated views)
      over = [ (a, (maybe 0 viewReceived (M.lookup a views), 0)) | a <- Set.toList (natFree nat), not (Set.member a free) ]
  forM_ (Set.toList (free `Set.difference` natProven nat)) $ \a ->
    problem l ("the server took " ++ show a ++ " for validated, and no challenge sent there was answered")
  writeIORef (lNat l) $! nat { natFree = free, natBudget = M.fromList over `M.union` natBudget nat }

lostNow :: Conn -> Set.Set Address
lostNow c = Set.fromList [ pathRemote (viewInfo v) | v <- connPaths c, maybe False PV.isLost (viewValidation v) ]

activeNow :: Conn -> Address
activeNow c = case connPaths c of
  v : _ -> pathRemote (viewInfo v)
  [] -> error "a connection with no path"

-- | A datagram the server sent, counted for its address, but for the
-- small challenges to one that no longer answers (question 5 of step 5);
-- and to one not in use, before or after the entry, only what validates
-- it.
serverSent :: Link -> Conn -> PathInfo -> ByteString -> [Pkt] -> IO ()
serverSent l c to d pkts = do
  nat <- readIORef (lNat l)
  let a = pathRemote to
      frames = concatMap (fromMaybe [] . pkFrames) pkts
      asks = [ b | PathChallenge b <- frames ]
      alone = not (null asks) && all (\f -> case f of { PathChallenge _ -> True; Padding _ -> True; _ -> False }) frames
      unasked = alone && B.length d <= 64 && (Set.member a (natLost nat) || Set.member a (lostNow c))
  unless (a == activeNow c || Just a == natActive nat || all validating frames) $
    problem l ("the server sent " ++ show (filter (not . validating) frames) ++ " to " ++ show a ++ ", not in use")
  writeIORef (lNat l) $! nat
    { natBudget = if unasked then natBudget nat else M.insertWith (\_ (r, s) -> (r, s + B.length d)) a (0, B.length d) (natBudget nat)
    , natAsked = foldr (`M.insert` a) (natAsked nat) asks }
  where
    validating f = case f of
      PathChallenge _ -> True
      PathResponse _ -> True
      Padding _ -> True
      _ -> False

-- | A datagram's packets read with the sender's write keys: Initial's
-- from the ID, the others from its table. In an entry that updated the
-- sender's write keys, a 1-RTT packet sealed before the update, so
-- before any read with the new key, is read with the generation before:
-- the receiver's current read key, if that is the generation (Fable's
-- review of the build, finding 3).
readBack :: Link -> End -> Conn -> ByteString -> Bool -> IORef Bool -> Bool -> IO [Pkt]
readBack l e c d updated seenCurrent discardAfterSend = do
  let ConnectionId peer = connPeerId c
  forM (zip [0 :: Int ..] (parseDatagram (B.length peer) d)) $ \(place, (i, parsed)) -> case parsed of
    Parsed p | Just lvl <- levelOf (packetType p) -> do
      keys <- case lvl of
        InitialSpace -> pure (Just (if e == TheClient then fst (lInitial l) else snd (lInitial l)))
        _ -> case K.writeKey lvl (connKeys c) of
          Just (k, _) -> keyFor (shellOf l e) k
          Nothing -> pure Nothing
      seen <- readIORef seenCurrent
      older <- if lvl /= ApplicationSpace || not updated || seen then pure Nothing else do
        peerConn <- connOf l (other e)
        let pk = connKeys peerConn
        if K.readGeneration pk + 1 /= K.writeGeneration (connKeys c) then pure Nothing
        else maybe (pure Nothing) (keyFor (shellOf l (other e))) (K.currentRead pk)
      -- the level's keys discarded by this entry, after it sealed the
      -- packet: one shell call takes a step per packet received, and
      -- one that sends can come before the one that discards (a server
      -- answering a client's Initial before the Finished coalesced
      -- after it): the level discarded in this entry, after a Transmit.
      -- The shell freed the key, so the packet is not read back here;
      -- the step observer reads its frames before they are sealed
      -- (RecoveryFeed)
      discards <- readIORef (lDiscards l)
      let before = case [ ls | (_, e', ls) <- discards, e' == e ] of
            ls : _ -> ls
            [] -> []
      case keys of
        Nothing | discardAfterSend, lvl `elem` connDiscarded c, lvl `notElem` before -> do
          modifyIORef (lKeyGone l) (Set.insert (d, place))
          pure (Pkt lvl Nothing Nothing)
        Nothing -> pure (Pkt lvl Nothing Nothing)
        Just ks -> do
          largest <- M.lookup (e, lvl) <$> readIORef (lLargest l)
          r <- openCopy ks largest d i p >>= \r0 -> case (r0, older) of
            (Nothing, Just ks') -> openCopy ks' largest d i p
            (Just _, _) | lvl == ApplicationSpace -> writeIORef seenCurrent True >> pure r0
            _ -> pure r0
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

-- | Our close, read from what the core built: its write keys went in the
-- entry that sealed it. Its packet numbers are new the first time, and
-- the same octets after.
closeBack :: Link -> End -> IO [Pkt]
closeBack l e = do
  closes <- readIORef (lCloses l)
  case M.lookup e closes of
    Nothing -> problem l (show e ++ " sent a close it never built") >> pure []
    Just (OutDatagram ps, gone) -> do
      modifyIORef (lCloses l) (M.insert e (OutDatagram ps, True))
      forM ps $ \p -> do
        let (lvl, ty) = levelOfHeader (B.head (outHeader p))
            pn = outNumber p
        unless gone $ do
          largest <- M.lookup (e, lvl) <$> readIORef (lLargest l)
          forM_ largest $ \prev -> when (pn <= prev) $
            problem l (show e ++ " closed at " ++ show lvl ++ " with packet " ++ show pn ++ " after " ++ show prev)
          modifyIORef (lLargest l) (M.insertWith max (e, lvl) pn)
        pure (Pkt lvl (Just pn) (either (const Nothing) Just (decodeFrames ty (outPayload p))))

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

-- | A datagram sent by a side, over the link's faults if it has any
-- (step 4, part 4d-ii).
transmit :: Link -> Time -> End -> PathInfo -> ByteString -> IO ()
transmit l now e to bytes = do
  from <- outside l
  -- the client's address, as the server sees it, on either way
  let d = (if e == TheServer then pathRemote to else from, bytes)
  faults <- readIORef (lFaults l)
  case M.lookup e faults of
    Nothing -> enqueue l now (other e) d
    Just (f, dir) -> do
      let (fate, dir') = cross f now (B.length bytes) dir
      writeIORef (lFaults l) $! M.insert e (f, dir') faults
      case fate of
        Arrives ts -> forM_ ts $ \t -> enqueue l t (other e) d
        _ -> pure ()

-- | The link's faults gone: what is sent from now on arrives at once.
-- What is in flight still arrives when it would have.
clearFaults :: Link -> IO ()
clearFaults l = writeIORef (lFaults l) M.empty

-- | The largest datagram the link carries from a side, from now on; none,
-- any. Its other faults stay as they are (step 4, part 4e-iii).
linkCarries :: Link -> End -> Maybe Int -> IO ()
linkCarries l e n = modifyIORef' (lFaults l) (M.alter (Just . change . fromMaybe (noFaults, newLinkWay noFaults 0)) e)
  where change (f, way) = (f { faMtu = n }, way)

-- | A side's socket refuses a datagram larger than this from now on, as
-- one that may not be fragmented (EMSGSIZE); none, takes any. The side
-- is told of each refusal after the entry that sent it ('feedInputs';
-- step 4, part 4e-ii).
socketTakes :: Link -> End -> Maybe Int -> IO ()
socketTakes l e n = modifyIORef (lSocket l) (M.alter (const n) e)

-- | What the faults did to what the server and the client sent.
tallies :: Link -> IO [(End, Tally)]
tallies l = M.toList . M.map (tally . snd) <$> readIORef (lFaults l)

-- | A datagram queued for a side, to be delivered at the time given;
-- among equal times, in the order queued (step 4, part 4d-i).
enqueue :: Link -> Time -> End -> Flying -> IO ()
enqueue l at e d = do
  n <- atomicModifyIORef' (lSeq l) (\k -> (k + 1, k))
  modifyIORef' (lQueue l) (M.insert (at, n) (e, d))

-- | Everything queued for a side, taken out of the link.
held :: Link -> End -> IO [ByteString]
held l e = atomicModifyIORef' (lQueue l) $ \q -> (M.filter ((/= e) . fst) q, [ d | (to, (_, d)) <- M.elems q, to == e ])

-- | Everything queued for a side, left in the link.
queued :: Link -> End -> IO [ByteString]
queued l e = (\q -> [ d | (to, (_, d)) <- M.elems q, to == e ]) <$> readIORef (lQueue l)

-- | What is in flight, for both sides, put in another order: the times
-- of delivery stay, and who and what arrives at each changes. Only for
-- an order that keeps every datagram.
reorderQueue :: Link -> ([(End, Flying)] -> [(End, Flying)]) -> IO ()
reorderQueue l f = modifyIORef' (lQueue l) (\q -> M.fromDistinctAscList (zip (M.keys q) (f (M.elems q))))

-- | A datagram delivered to a side now, the client where it is.
deliver :: Link -> End -> ByteString -> IO ()
deliver l e d = outside l >>= \a -> () <$ deliverOuts l e (a, d)

-- | 'deliver', with the side's outputs: to the server through its
-- endpoint, if it has one. One for an address the client is not at is
-- lost.
deliverOuts :: Link -> End -> Flying -> IO [Output]
deliverOuts l e (a, d) = do
  now <- readIORef (lNow l)
  nat <- readIORef (lNat l)
  let there = a : [ x | bs <- maybe [] pure (M.lookup d (natAnswer nat)), b <- bs, x <- maybe [] pure (M.lookup b (natAsked nat)) ]
  if e == TheClient && a `notElem` (natNow nat : natAlso nat)
    then [] <$ (writeIORef (lNat l) $! nat { natMissed = natMissed nat + 1 })
    else do
      modifyIORef (lDelivered l) ((now, e, d) :)
      when (e == TheServer) $ writeIORef (lNat l) $! nat
        { natBudget = M.insertWith (\_ (r, s) -> (r + B.length d, s)) a (B.length d, 0) (natBudget nat)
        , natProven = foldr Set.insert (natProven nat) (drop 1 there) }
      case lEndpoint l of
        Just (es, _) | e == TheServer -> datagram es now (pathTo a) d >>= answered l
        _ -> receiveOuts l e (if e == TheServer then pathTo a else clientPath) d

-- | What the server's endpoint answered, done, and the server's outputs.
-- A second connection is a problem, as the link has one; and so is a
-- datagram dropped before the connection's end, which the server's shell
-- does not see.
answered :: Link -> [Answer] -> IO [Output]
answered l as = concat <$> mapM one as
  where
    ours h = Just h == (snd <$> lEndpoint l)
    one a = case a of
      Deliver h p d | ours h -> receiveOuts l TheServer p d
      Tell h i | ours h -> inputOuts l TheServer i
      Reply p d -> do
        now <- readIORef (lNow l)
        [] <$ transmit l now TheServer p d
      AnswerClose h p d | ours h -> do
        now <- readIORef (lNow l)
        mine <- sealedClose (lServer l)
        when (mine /= Just d) $ problem l "the server's stand-in answers with something other than its close"
        [] <$ transmit l now TheServer p d
      Ignored _ -> do
        state <- connState <$> connOf l TheServer
        [] <$ when (state < Closing) (problem l ("the server's endpoint: " ++ show a))
      _ -> [] <$ problem l ("the server's endpoint: " ++ take 200 (show a))

-- | A datagram given to a side's shell, and its outputs.
receiveOuts :: Link -> End -> PathInfo -> ByteString -> IO [Output]
receiveOuts l e p d = do
  now <- readIORef (lNow l)
  sent <- receive (shellOf l e) now p d
  record l e sent
  (snd sent ++) <$> toEndpoint l e (snd sent)

-- | What was queued for a side, delivered in order (what that sends is
-- queued, not delivered).
deliverAll :: Link -> End -> IO ()
deliverAll l e = held l e >>= mapM_ (deliver l e)

inputAt :: Link -> End -> Input -> IO ()
inputAt l e i = () <$ inputOuts l e i

-- | A side's timer, if it has one set.
timerAt :: Link -> End -> IO (Maybe Time)
timerAt l e = M.lookup e <$> readIORef (lDeadlines l)

-- | The clock moved to a side's timer, and the timer fired; its time.
fireTimer :: Link -> End -> IO Time
fireTimer l e = timerAt l e >>= \t -> case t of
  Nothing -> fail ("no timer at " ++ show e)
  Just at -> do
    modifyIORef (lNow l) (max at)
    modifyIORef (lDeadlines l) (M.delete e)
    at <$ inputAt l e Timeout

-- | 'inputAt', with the side's outputs.
inputOuts :: Link -> End -> Input -> IO [Output]
inputOuts l e i = do
  now <- readIORef (lNow l)
  sent <- input (shellOf l e) now i
  record l e sent
  (snd sent ++) <$> toEndpoint l e (snd sent)

-- | What a side had for its endpoint, given to it, and what that gave
-- back. The client has none: only its requests for IDs are answered.
toEndpoint :: Link -> End -> [Output] -> IO [Output]
toEndpoint l e outs = case lEndpoint l of
  Just (es, h) | e == TheServer -> do
    now <- readIORef (lNow l)
    concat <$> sequence [ connectionEvent es now h ev >>= answered l | ToEndpoint ev <- outs ]
  _ -> giveIds l e outs

-- | The IDs a side asked for, given at once, as its endpoint would, and
-- what that gave back (step 5, part 5a): 8 octets, each of its own.
giveIds :: Link -> End -> [Output] -> IO [Output]
giveIds l e outs = case sum [ n | ToEndpoint (WantIds n) <- outs ] of
  0 -> pure []
  n -> do
    first <- atomicModifyIORef' (lIds l) (\k -> (k + fromIntegral n, k))
    inputOuts l e (LocalIds [ (ConnectionId (idOf 0xe7 k), ResetToken (idOf 0xa7 k <> idOf 0xa8 k)) | k <- take n [first ..] ])
  where idOf b k = B.pack (b : [ fromIntegral (k `shiftR` s) | s <- [48, 40 .. 0] ])

-- | Delivers everything in order; when nothing is in flight, moves the
-- clock to the earlier timer and fires it (part 3.3 review G6); until
-- neither side has anything to send or a timer set.
flush :: Link -> IO ()
flush = flushWith defaultFlush

-- | As 'flush', delivering the nth datagram twice when asked.
flushDuplicating :: (Int -> Bool) -> Link -> IO ()
flushDuplicating dup = flushWith defaultFlush { fDup = dup }

-- | How 'flushWith' runs the link (part 3d).
data Flush = Flush
  { fApp   :: End -> [Output] -> IO [Input]   -- ^ each side's application: an entry's outputs, answered
  , fBound :: Int                             -- ^ the most deliveries and timers before "never quiet"
  , fOrder :: [(End, Flying)] -> [(End, Flying)]  -- ^ what is in flight, in the order delivered
  , fDup   :: Int -> Bool                     -- ^ the nth delivery made twice
  , fLate  :: Int                             -- ^ how many deliveries later the copy comes
  , fDrop  :: Int -> Bool                     -- ^ the nth delivery lost: never delivered (step 4, part 4b)
  , fStop  :: Maybe (Link -> IO Bool)         -- ^ when the run is over; going quiet before it, or meeting 'fUntil',
                                              --   is a problem (part 4d-ii)
  , fUntil :: Maybe Time                      -- ^ no event past this time
  , fMeanwhile :: Int -> Link -> IO ()        -- ^ done before each batch and each timer, given how many deliveries
                                              --   and timers there have been (step 5, part 5d-iii)
  }

-- | No application, 300 deliveries, in order, none twice, none lost.
defaultFlush :: Flush
defaultFlush = Flush (\_ _ -> pure []) 300 id (const False) 0 (const False) Nothing Nothing (\_ _ -> pure ())

-- | Delivers what is in flight, in the order asked, each side's
-- application answering every entry's outputs; when nothing is due,
-- fires the earlier timer; until neither side has anything to send or a
-- timer set. A copy made late waits for that many more deliveries, or
-- until nothing else is due. The order and the deliveries counted are of
-- both directions together.
--
-- On the event queue (step 4, part 4d-i): every event at or before the
-- clock is due; the deliveries due go first, as one batch in 'fOrder''s
-- order, then late copies, then the earliest deadline due; when nothing
-- is due the clock moves to the earlier of the next delivery and the
-- earliest deadline, a delivery first at a tie, and never backwards. One
-- counter numbers deliveries, late copies and timers, as before. With
-- every datagram queued at the time it was sent, this is the order the
-- link had before it had a queue.
--
-- On a link with faults (part 4d-ii) 'fOrder', 'fDup', 'fLate' and
-- 'fDrop' stay as 'defaultFlush' has them: the faults do their work.
-- 'fStop' is asked after each batch and each timer.
flushWith :: Flush -> Link -> IO ()
flushWith f l = go 0 []
  where
    go :: Int -> [(Int, End, Flying)] -> IO ()
    go n _ | n > fBound f = problem l "the link never went quiet"
    go n late = do
      fMeanwhile f n l
      over <- maybe (pure False) ($ l) (fStop f)
      unless over (turn n late)
    turn n late = do
      now <- readIORef (lNow l)
      q <- atomicModifyIORef' (lQueue l) (\x -> let (due, rest) = M.spanAntitone ((<= now) . fst) x in (rest, M.elems due))
      case q of
        _ : _ -> foldM one (n, late) (fOrder f q) >>= uncurry go
        [] | not (null late) -> do
          mapM_ (\(_, e, d) -> deliverOuts l e d >>= answer e) late
          go (n + length late) []
        [] -> do
          ds <- readIORef (lDeadlines l)
          next <- fmap (fst . fst) . M.lookupMin <$> readIORef (lQueue l)
          let past t = maybe False (t >) (fUntil f)
          case (sortOn snd (M.toList ds), next) of
            (timers, _) | t : _ <- sortOn id (map snd timers ++ maybe [] pure next), past t ->
              problem l ("not over by " ++ show (fUntil f) ++ ", the next event at " ++ show t)
            ((e, t) : _, _) | maybe True (t <) next -> do
              modifyIORef (lNow l) (max t)
              modifyIORef (lDeadlines l) (M.delete e)
              inputOuts l e Timeout >>= answer e
              go (n + 1) []
            (_, Just t) -> modifyIORef (lNow l) (max t) >> go n []
            (_, Nothing) -> when (isJust (fStop f)) $ problem l "the link went quiet before the run was over"
    one (k, late) (e, d) = do
      if fDrop f k then pure () else deliverOuts l e d >>= answer e
      let (due, waiting) = partition (\(t, _, _) -> t <= k) (late ++ [ (k + fLate f, e, d) | fDup f k ])
      mapM_ (\(_, e', d') -> deliverOuts l e' d' >>= answer e') due
      pure (k + 1, waiting)
    answer e outs = fApp f e outs >>= feedInputs f l e

-- | Both sides have confirmed the handshake.
bothConfirmed :: Link -> IO Bool
bothConfirmed l = all ((== Confirmed) . connState) <$> mapM (connOf l) [TheServer, TheClient]

-- | Neither side has anything left to do: both confirmed, nothing held
-- to send, nothing owed, nothing in flight (step 4, part 4d-ii). It
-- cannot hold early: nothing in flight takes the peer's ACK, a loss
-- leaves its sender owing, and HANDSHAKE_DONE is in flight from the step
-- that confirms. A copy may still be on the link.
quiescent :: Link -> IO Bool
quiescent l = all idle <$> mapM (connOf l) [TheServer, TheClient]
  where
    idle c = connState c == Confirmed && connHeld c == (0, 0) && connSendStop c == Drained
             && all (\lvl -> S.bytesInFlight (connSpace lvl c) == 0) [InitialSpace, HandshakeSpace, ApplicationSpace]

-- | The oldest datagram in flight delivered, its side's application
-- answering; False if nothing was in flight.
deliverNext :: Flush -> Link -> IO Bool
deliverNext f l = do
  q <- atomicModifyIORef' (lQueue l) (\x -> maybe (x, Nothing) (\(kv, rest) -> (rest, Just kv)) (M.minViewWithKey x))
  case q of
    Just ((at, _), (e, d)) -> True <$ (modifyIORef (lNow l) (max at) >> deliverOuts l e d >>= fApp f e >>= feedInputs f l e)
    Nothing -> pure False

-- | Inputs at a side, and its application's answers to what they give,
-- until it has none; and the datagrams the socket refused, told in the
-- order sent.
feedInputs :: Flush -> Link -> End -> [Input] -> IO ()
feedInputs f l e is = do
  mapM_ (\i -> inputOuts l e i >>= fApp f e >>= feedInputs f l e) is
  refused <- atomicModifyIORef' (lRefused l) (\rs -> ([], reverse rs))
  mapM_ (\(e', to, pkts, size) -> inputOuts l e' (SendFailed to pkts size) >>= fApp f e' >>= feedInputs f l e') refused

records :: Link -> IO [Rec]
records l = reverse <$> readIORef (lRecs l)

-- | Every datagram delivered, in order, and to whom.
delivered :: Link -> IO [(End, ByteString)]
delivered l = map (\(_, e, d) -> (e, d)) <$> deliveredAt l

-- | 'delivered', and when.
deliveredAt :: Link -> IO [(Time, End, ByteString)]
deliveredAt l = reverse <$> readIORef (lDelivered l)

-- | The record of a datagram sent, by its octets.
recordOf :: Link -> ByteString -> IO (Maybe Rec)
recordOf l d = (\rs -> case [ r | r <- rs, rBytes r == d ] of
                         r : _ -> Just r
                         [] -> Nothing) <$> readIORef (lRecs l)

-- | Everything a side gave the caller, in order.
outputsOf :: Link -> End -> IO [Output]
outputsOf l e = (\os -> concat (reverse [ o | (e', o) <- os, e' == e ])) <$> readIORef (lOuts l)

-- | The invariants, on everything sent so far.
linkProblems :: Link -> IO [String]
linkProblems l = do
  traceDump l
  recs <- records l
  found <- reverse <$> readIORef (lProblems l)
  discards <- readIORef (lDiscards l)
  gone <- readIORef (lKeyGone l)
  let firsts = M.fromListWith min [ ((e, lvl), n) | (n, e, ls) <- discards, lvl <- ls ]
      firstDiscard e lvl = M.lookup (e, lvl) firsts
      skipped = [ "a packet not read back: " ++ show (rFrom r, pkLevel p) | r <- recs, (i, p) <- zip [0 ..] (rPkts r), isNothing (pkFrames p)
                , not (Set.member (rBytes r, i) gone) ]
      short = [ show (rFrom r) ++ " sent an Initial in " ++ show (B.length (rBytes r)) ++ " octets"
              | r <- recs, B.length (rBytes r) < 1200
              , let initials = [ p | p <- rPkts r, pkLevel p == InitialSpace ]
              , not (null initials)
              , rFrom r == TheClient || any eliciting initials ]
      afterDiscard = [ show (rFrom r) ++ " sent at " ++ show (pkLevel p) ++ " after discarding its keys"
                     | r <- recs, p <- rPkts r, Just n <- [firstDiscard (rFrom r) (pkLevel p)], rEntry r > n ]
  -- each side's own parameters, as its peer received them
  sp <- connPeerParameters <$> connOf l TheClient
  cp <- connPeerParameters <$> connOf l TheServer
  let limits = case (sp, cp) of
        (Just s, Just c) -> streamLimitProblems s c [ (rFrom r, rPkts r) | r <- recs ]
        _ -> []
  feeds <- readIORef (lFeeds l)
  models <- concat <$> mapM (\(e, feed) -> map ((show e ++ ": ") ++) <$> feedProblems feed) (reverse feeds)
  pure (found ++ skipped ++ short ++ afterDiscard ++ limits ++ models)
  where
    eliciting p = any S.isAckEliciting (fromMaybe [] (pkFrames p))

-- | Flow control and stream limits seen from the wire (part 3d), each
-- against what the receiver had sent before the frame:
--
-- * no STREAM frame past the receiver's limit for its stream, nor the sum of the streams' largest offsets
--   past its connection limit. A stream's limit is the receiver's
--   initial_max_stream_data_bidi_remote on a stream the sender opened,
--   _bidi_local on one the receiver opened, _uni on a unidirectional
--   one; then each MAX_STREAM_DATA the receiver sent;
-- * no STREAM, RESET_STREAM or STREAM_DATA_BLOCKED on a stream of the
--   sender's at or past the receiver's initial_max_streams for its
--   kind, raised by each MAX_STREAMS;
-- * no STREAM or STREAM_DATA_BLOCKED after the sender's RESET_STREAM on
--   the stream, and a RESET_STREAM's final size the largest offset the
--   sender's STREAM frames reached (so within the limits as well): 4.5's
--   definition, stricter than a receiver's FINAL_SIZE_ERROR, which
--   rejects only a final size below what it received;
-- * no STREAM on a unidirectional stream from the side that did not
--   open it;
-- * each BLOCKED frame's value a limit the receiver sent.
--
-- A raise counts from the record it was sent in, not from its
-- delivery, so a sender using credit still in flight to it is not
-- flagged; the receiver judges by what it has sent as well (R20), so
-- the check is lenient only where the receiver is (Fable's review of
-- 3d-i, L11). Given the server's parameters and the client's, and each
-- datagram's sender and packets, oldest first.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # Senders MUST NOT send data in excess of either limit.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.5
-- # An endpoint MUST NOT send data on a stream at or beyond the final
-- # size.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.5
-- # Assuming that every contiguous byte on the stream was
-- # sent once, the final size is the number of bytes sent.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.6
-- # Endpoints MUST NOT exceed the limit set by their peer.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.3
-- # A sender MUST NOT send a STREAM or
-- # STREAM_DATA_BLOCKED frame for a stream in the "Reset Sent" state or
-- # any terminal state -- that is, after sending a RESET_STREAM frame.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.12
-- # Maximum Data:  A variable-length integer indicating the connection-
-- # level limit at which blocking occurred.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.13
-- # Maximum Stream Data:  A variable-length integer indicating the offset
-- # of the stream at which the blocking occurred.
streamLimitProblems :: TransportParameters -> TransportParameters -> [(End, [Pkt])] -> [String]
streamLimitProblems serverParams clientParams datagrams =
  reverse (wProblems (foldl' frame start' [ (e, f) | (e, ps) <- datagrams, p <- ps, f <- fromMaybe [] (pkFrames p) ]))
  where
    start' = W M.empty Set.empty M.empty Set.empty M.empty Set.empty M.empty M.empty Set.empty []
    params e = if e == TheServer then serverParams else clientParams
    opener sid = if even sid then TheClient else TheServer
    kindOf sid = if sid `mod` 4 >= 2 then Unidirectional else Bidirectional
    initialLimit receiver sender sid
      | sid `mod` 4 >= 2 = tpInitialMaxStreamDataUni (params receiver)
      | opener sid == sender = tpInitialMaxStreamDataBidiRemote (params receiver)
      | otherwise = tpInitialMaxStreamDataBidiLocal (params receiver)
    initialCount receiver k = (if k == Bidirectional then tpInitialMaxStreamsBidi else tpInitialMaxStreamsUni) (params receiver)
    frame w (e, f) = case f of
      Stream sid off d _ ->
        let w' = note w [ show e ++ "'s STREAM on " ++ show (other e) ++ "'s unidirectional stream " ++ show sid
                        | kindOf sid == Unidirectional, opener sid /= e ]
        in reach (counted (afterReset w' e sid "STREAM") e sid "STREAM") e sid (off + fromIntegral (B.length d)) "STREAM"
      ResetStream sid _ final ->
        let w' = counted w e sid "RESET_STREAM"
            sent = M.findWithDefault 0 (e, sid) (wHighest w)
        in w' { wReset = Set.insert (e, sid) (wReset w')
              , wProblems = [ show e ++ "'s RESET_STREAM on stream " ++ show sid ++ " has final size " ++ show final
                                ++ ", its STREAM frames reached " ++ show sent | final /= sent ] ++ wProblems w' }
      StreamDataBlocked sid v ->
        let w' = counted (afterReset w e sid "STREAM_DATA_BLOCKED") e sid "STREAM_DATA_BLOCKED"
            r = other e
        in note w' [ show e ++ "'s STREAM_DATA_BLOCKED on stream " ++ show sid ++ " at " ++ show v ++ ", not a limit " ++ show r ++ " sent"
                   | v /= initialLimit r e sid, not (Set.member (r, sid, v) (wLimits w')) ]
      DataBlocked v ->
        let r = other e
        in note w [ show e ++ "'s DATA_BLOCKED at " ++ show v ++ ", not a limit " ++ show r ++ " sent"
                  | v /= tpInitialMaxData (params r), not (Set.member (r, v) (wConns w)) ]
      StreamsBlocked k v ->
        let r = other e
        in note w [ show e ++ "'s STREAMS_BLOCKED " ++ show k ++ " at " ++ show v ++ ", not a limit " ++ show r ++ " sent"
                  | v /= initialCount r k, not (Set.member (r, k, v) (wCounts w)) ]
      MaxStreamData sid v -> lowered (M.lookup (e, sid) (wLimit w)) v ("MAX_STREAM_DATA on stream " ++ show sid)
        w { wLimit = M.insertWith max (e, sid) v (wLimit w), wLimits = Set.insert (e, sid, v) (wLimits w) }
      MaxData v -> lowered (M.lookup e (wConn w)) v "MAX_DATA"
        w { wConn = M.insertWith max e v (wConn w), wConns = Set.insert (e, v) (wConns w) }
      MaxStreams k v -> lowered (M.lookup (e, k) (wStreams w)) v ("MAX_STREAMS " ++ show k)
        w { wStreams = M.insertWith max (e, k) v (wStreams w), wCounts = Set.insert (e, k, v) (wCounts w) }
      _ -> w
    note w ps = w { wProblems = reverse ps ++ wProblems w }
    -- a raise below the sender's last for the same limit: a receiver
    -- ignores it (4.1), but a sender of ours should never send one, and
    -- one computed from stale state would look like this (Fable's audit
    -- of part 3d, L4)
    lowered before v what w = note w [ what ++ " at " ++ show v ++ ", below the " ++ show b ++ " sent before" | Just b <- [before], v < b ]
    -- the sender e names a stream of its own: within the receiver's count
    counted w e sid what =
      let r = other e
          k = kindOf sid
          limit = M.findWithDefault (initialCount r k) (r, k) (wStreams w)
      in note w [ show e ++ "'s " ++ what ++ " on stream " ++ show sid ++ ", past " ++ show r ++ "'s " ++ show limit
                    ++ " " ++ show k ++ " streams" | opener sid == e, sid `div` 4 >= limit ]
    afterReset w e sid what =
      note w [ show e ++ "'s " ++ what ++ " on stream " ++ show sid ++ " after its RESET_STREAM" | Set.member (e, sid) (wReset w) ]
    -- the sender e reaches this far on a stream; the receiver's limits
    reach w e sid end what =
      let r = other e
          limit = M.findWithDefault (initialLimit r e sid) (r, sid) (wLimit w)
          before = M.findWithDefault 0 (e, sid) (wHighest w)
          highest = max before end
          used = M.findWithDefault 0 e (wUsed w) + (highest - before)
          connLimit = M.findWithDefault (tpInitialMaxData (params r)) r (wConn w)
          ps = [ show e ++ "'s " ++ what ++ " on stream " ++ show sid ++ " to " ++ show end
                   ++ ", past " ++ show r ++ "'s limit " ++ show limit | end > limit ]
            ++ [ show e ++ "'s " ++ what ++ " on stream " ++ show sid ++ " brings the connection to " ++ show used
                   ++ ", past " ++ show r ++ "'s limit " ++ show connLimit | used > connLimit ]
      in note (w { wHighest = M.insert (e, sid) highest (wHighest w), wUsed = M.insert e used (wUsed w) }) ps

-- | 'streamLimitProblems'' state: the receivers' limits, by side and
-- stream, by side, and by side and kind, each the largest sent and
-- every one sent; the senders' largest offsets, by side and stream,
-- and their sum, by side; the streams each side has reset.
data W = W
  { wLimit    :: !(M.Map (End, Word64) Word64)
  , wLimits   :: !(Set.Set (End, Word64, Word64))
  , wConn     :: !(M.Map End Word64)
  , wConns    :: !(Set.Set (End, Word64))
  , wStreams  :: !(M.Map (End, StreamKind) Word64)
  , wCounts   :: !(Set.Set (End, StreamKind, Word64))
  , wHighest  :: !(M.Map (End, Word64) Word64)
  , wUsed     :: !(M.Map End Word64)
  , wReset    :: !(Set.Set (End, Word64))
  , wProblems :: ![String]
  }

-- | Both sides shut down, and the link run until both have ended
-- (part 4 review C6): whether the server's TLS was wiped when freed
-- (Nothing if it never was), and the keys left in each table; TLS
-- still held at the end is a problem (space-leak review L-6).
shutdown :: Link -> IO (Maybe Bool, (Int, Int))
shutdown l = do
  traceDump l
  clearFaults l
  wiped <- wipedAtFree (lServer l)
  modifyIORef (lNow l) (`later` 1)
  inputAt l TheServer (Shutdown 0 B.empty)
  inputAt l TheClient (Shutdown 0 B.empty)
  flush l
  live <- (,) <$> liveKeys (lServer l) <*> liveKeys (lClient l)
  tlsLeft <- (,) <$> tlsHeld (lServer l) <*> tlsHeld (lClient l)
  when (tlsLeft /= (False, False)) $ problem l ("TLS held after the end (server, client): " ++ show tlsLeft)
  forM_ (lEndpoint l) $ \(es, _) -> do
    -- its connection gone, and its stand-in, the endpoint keeps nothing of it
    now <- readIORef (lNow l)
    _ <- truncatedDatagram es (now `later` 3600000) path
    counts <- shellCounts es
    ended <- connState <$> connOf l TheServer
    when (ended == Ended && counts /= EndpointCounts 0 0 0 0 0 0 0 0) $ problem l ("the endpoint, after the end: " ++ show counts)
    closeEndpointShell es
  closeShell (lServer l)
  closeShell (lClient l)
  pure (wiped, live)

-- | Both sides shut down, then the invariants on everything sent, the
-- closes included, with no key left.
linkOk :: Link -> IO Property
linkOk l = do
  (_, live) <- shutdown l
  ps <- linkProblems l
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
  in sealWith keys (OutPacket ApplicationSpace (K.KeyId 0) pn header (B.length header - 2) (frames <> B.replicate 20 0))

-- | One packet sealed by the shell's own sealing.
sealWith :: PacketKeys -> OutPacket -> IO ByteString
sealWith keys op = do
  fp <- mallocForeignPtrBytes 2048
  withForeignPtr fp $ \buf -> do
    r <- sealPacket keys buf 2048 op
    maybe (fail "not sealed") (\n -> B.packCStringLen (castPtr buf, n)) r

-- | With HYPERDRIVE_TRACE set to a file, the link's deliveries (to whom,
-- how long) and each record's sender, entry and packets (level, number)
-- are appended to it, at 'linkProblems' and 'shutdown': for
-- scripts/harness-trace, which compares a change to the harness against
-- the order it had (step 4, part 4d-i). Unset, nothing.
traceDump :: Link -> IO ()
traceDump l = lookupEnv "HYPERDRIVE_TRACE" >>= \out -> case out of
  Nothing -> pure ()
  Just f -> do
    ds <- delivered l
    rs <- records l
    appendFile f (unlines (["== delivered"] ++ [ show (e, B.length d) | (e, d) <- ds ]
                           ++ ["== records"] ++ [ show (rFrom r, rEntry r, [ (pkLevel p, pkNumber p) | p <- rPkts r ]) | r <- rs ]))
