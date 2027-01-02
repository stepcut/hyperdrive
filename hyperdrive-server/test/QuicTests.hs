{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | The dispatcher, its failure, and the shutdown (docs/quic-design.md,
-- step 6, part 6d-iii): a whole server with clients of ours, each a loop
-- in its thread. Most run over a socket that the test makes up; some over
-- loopback.
module QuicTests
  ( quicTests
  , quicMemoryTests
    -- * For the attacks and the responder (HostileTests, HTTP09Tests)
  , Net(..), newNet, netSocket, arrive, at, Client(..), clientOver, clientAt, Clients(..), says, Place(..), withPlace, serving, placed, untilIO
  , withClients, realClient, clientTo, asks, hears, served, quiet
  ) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.IORef
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word16)
import Foreign.C.Error
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (listThreads)
import GHC.IO.Exception (IOException(..))
import GHC.Stats (gc, gcdetails_live_bytes, getRTSStats)
import Hyperdrive.QUIC.Connection.Types hiding (Ended, SendFailed)
import Hyperdrive.QUIC.Endpoint hiding (countConnections, countStandIns)
import Hyperdrive.QUIC.Error (TransportError, connectionRefused, internalError)
import Hyperdrive.QUIC.Shell hiding (input, receive)
import Hyperdrive.QUIC.Shell.Endpoint (EndpointFailed(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.Server.QUIC
import Hyperdrive.Server.QUIC.Clock
import Hyperdrive.Server.QUIC.Counters
import Hyperdrive.Server.QUIC.Dispatcher (onceNone)
import Hyperdrive.Server.QUIC.Inbox
import Hyperdrive.Server.QUIC.Protocol (Action(..), Connection(..), Event(..), Protocol(..), Said(..))
import Hyperdrive.Server.QUIC.Turn
import Hyperdrive.Server.Settings
import Hyperdrive.Server.TLS (CertificateSource(..), TLSSettings(..), defaultTLSSettings)
import Hyperdrive.Server.Timer
import Hyperdrive.Server.UDP
import Hyperdrive.TLS (defaultConfigSettings)
import qualified Hyperdrive.TLS as T
import Network.Socket (PortNumber, SockAddr(..), tupleToHostAddress)
import OwnerTests hiding (settings)
import qualified OwnerTests
import System.Directory (listDirectory)
import System.Mem (getAllocationCounter, performMajorGC)
import System.Timeout (timeout)
import Test.QuickCheck hiding (within)
import Test.Tasty (DependencyType(..), TestTree, dependentTestGroup, testGroup)
import Test.Tasty.QuickCheck (testProperty)

quicTests :: TestTree
quicTests = testGroup "quic"
  [ testGroup "over loopback"
      [ testProperty "40 connections at once, each with 4 streams" (once manyClients)
      , testProperty "a server that cannot start leaves nothing open" (once cannotStart)
      ]
  , testGroup "the dispatcher"
      [ testProperty "an owner's bug ends its connection, and no other" (once ownersBug)
      , testProperty "a throw at a datagram drops that one, and is reported, at most once a second" (once throwsAtDatagram)
      , testProperty "it does not wait for a report" (once reportHangs)
      , testProperty "a reply the socket will not take is counted" (once replyBlocked)
      , testProperty "a close it will not take is made again for the next datagram" (once closeBlocked)
      , testProperty "so is a connection's own, whatever its length" (once ownCloseBlocked)
      , testProperty "a connection counts for as long as its owner lives" (once ownersCounted)
      , testProperty "datagrams without end do not keep it from the shutdown" (once flooded)
      ]
  , testGroup "errors of receiving"
      [ testProperty "EBADF, ENOTSOCK, EINVAL and EFAULT end the server at once" (once fatalErrnos)
      , testProperty "others after 10 s of nothing else, with a wait that doubles to 100 ms" (once backsOff)
      , testProperty "anything else received ends the streak" (once streakEnds)
      , testProperty "EINTR is none" (once interruptedCalls)
      , testProperty "it waits its time, also if it is woken before" (once wokenEarly)
      , testProperty "without end they do not keep it from the shutdown" (once stopsWaiting)
      ]
  , testGroup "its failure"
      [ testProperty "reaches the connections, the report and the action" (once failureReaches)
      , testProperty "the endpoint's own" (once endpointFails)
      , testProperty "does not wait for the report" (once failureReportHangs)
      , testProperty "is thrown though the action returns" (once failureSwallowed)
      , testProperty "does not reach a thread that has left withQuic" (once failureTooLate)
      , testProperty "as the server shuts down" (once failureInShutdown)
      , testProperty "an owner that is stuck is killed" (once failureStuck)
      ]
  , testGroup "shutdown"
      [ testProperty "connections may end by themselves, and new ones are refused" (once graceful)
      , testProperty "after the grace they are closed" (once graceOver)
      , testProperty "it is over when they are" (once graceNoLonger)
      , testProperty "the socket is closed once no owner is left, and not before" (once closedAfterLast)
      , testProperty "an owner that is stuck is killed" (once stuckOwner)
      , testProperty "a handshake in progress does not hold it up" (once inHandshake)
      , testProperty "asked for by three" (once askedByThree)
      , testProperty "interrupted, it goes on at once to the end" (once interrupted)
      , testProperty "with connections beginning" (once asTheyBegin)
      , testProperty "an exception of the action's comes out" (once actionThrows)
      ]
  ]

-- | What is measured of the whole process, one at a time.
quicMemoryTests :: TestTree
quicMemoryTests = dependentTestGroup "quic, by itself" AllFinish
  [ testProperty "servers that have ended leave no thread and no descriptor" (once nothingOpen)
  , testProperty "connections that have ended leave nothing" (once residency)
  , testProperty "what a datagram allocates in the dispatcher" (once allocates)
  ]

------------------------------------------------------------------------------
-- A socket that the test makes up
------------------------------------------------------------------------------

data Net = Net
  { nIn      :: TVar [Received]                          -- ^ what the server is to receive
  , nOut     :: TVar (Map.Map Address (ByteString -> IO ()))
                                                         -- ^ by the client's address
  , nBlocked :: TVar Bool                                -- ^ it takes nothing
  , nClosed  :: TVar Int                                 -- ^ how many times it was closed
  , nLate    :: TVar Int                                 -- ^ calls after that
  }

newNet :: IO Net
newNet = Net <$> newTVarIO [] <*> newTVarIO Map.empty <*> newTVarIO False <*> newTVarIO 0 <*> newTVarIO 0

netSocket :: Net -> UdpSocket
netSocket n = UdpSocket
  { recvOne = used (RecvFailed eBADF) $ atomically $ readTVar (nIn n) >>= \case
      [] -> pure NothingNow
      r : rs -> r <$ writeTVar (nIn n) rs
  , sendOne = \p bs -> used (SendFailed eBADF) $ readTVarIO (nBlocked n) >>= \b -> if b then pure WouldBlock else do
      to <- Map.lookup (pathRemote p) <$> readTVarIO (nOut n)
      Gone <$ mapM_ ($ bs) to
  , onReadable = \act -> do
      t <- mask_ $ forkIOWithUnmask $ \u -> u (atomically (readTVar (nIn n) >>= check . not . null)) >> act
      pure (killThread t)
  , onWritable = \act -> do
      t <- mask_ $ forkIOWithUnmask $ \u -> u (atomically (readTVar (nBlocked n) >>= check . not)) >> act
      pure (killThread t)
  , kernelDrops = pure 0
  , closeUdp = atomically (modifyTVar' (nClosed n) (+ 1))
  , udpFacts = UdpFacts (pathLocal home) True 0 0
  }
  where
    used failed act = readTVarIO (nClosed n) >>= \c ->
      if c == 0 then act else failed <$ atomically (modifyTVar' (nLate n) (+ 1))

arrive :: Net -> Received -> IO ()
arrive n r = atomically (modifyTVar' (nIn n) (++ [r]))

-- | A client at this port, as the server sees it.
at :: Word16 -> PathInfo
at port = home { pathRemote = (pathRemote home) { addrPort = port } }

------------------------------------------------------------------------------
-- Clients
------------------------------------------------------------------------------

data Client = Client
  { cBox   :: Inbox
  , cHeard :: TVar [Output]          -- ^ newest first
  , cLast  :: IORef ByteString       -- ^ the last datagram it sent
  , cEnd   :: IO ()
  }

-- | Where the clients are kept until they are ended.
data Clients = Clients { csConfig :: ShellConfig, csClock :: Clock, csAll :: IORef [Client] }

withClients :: Timers -> (Clients -> IO a) -> IO a
withClients timers = bracket start (\c -> readIORef (csAll c) >>= mapM_ cEnd)
  where
    start = do
      cc <- either (fail . show) pure =<< newShellConfig (defaultConfigSettings T.Client) OwnerTests.settings { csAlpn = ["h3"] }
      Clients cc (systemClock (timersQueue timers)) <$> newIORef []

-- | One whose path, as it sees it, is this, and which sends so.
clientOver :: Clients -> PathInfo -> UdpSocket -> Inbox -> IO Client
clientOver cs path socket box = mask_ $ do
  heard <- newTVarIO []
  sent <- newIORef B.empty
  held <- newBudget 10000000
  mail <- newMail
  counters <- newCounters
  now <- readClock (csClock cs)
  let port = fromIntegral (addrPort (pathLocal path))
      name = BC.pack (reverse (take 8 (reverse ("00000000" ++ show (port :: Int)))))
      noting = socket { sendOne = \p bs -> writeIORef sent (B.copy bs) >> sendOne socket p bs }
  (client, first) <- either fail pure =<<
    newClient (csConfig cs) now (ClientStart path (ConnectionId name) (ConnectionId (B.reverse name)) "localhost" False B.empty)
  loop <- newLoop (Driver noting (csClock cs) held mail counters) (ConnHandle 0) box path (shellCore client)
            (Above (const (\o -> Nothing <$ atomically (modifyTVar' heard (o :)))) (\_ -> pure (Reaction [] Nothing)))
  gone <- newEmptyMVar
  t <- forkIOWithUnmask $ \u ->
    (void (try (u (begin loop now first >> runLoop loop)) :: IO (Either SomeException ()))) `finally` putMVar gone ()
  let c = Client box heard sent (killThread t >> readMVar gone >> closeShell client)
  c <$ atomicModifyIORef' (csAll cs) (\all' -> (c : all', ()))

-- | One of the socket that is made up.
clientAt :: Clients -> Net -> Word16 -> IO Client
clientAt cs n port = do
  box <- newInbox =<< newBudget 100000000
  let path = flipped (at port)
  atomically (modifyTVar' (nOut n) (Map.insert (pathLocal path) (void . putDatagram box path)))
  clientOver cs path (netSocket n) { sendOne = \_ bs -> Gone <$ arrive n (Got (at port) (B.copy bs)) } box

says :: Client -> Input -> IO ()
says c = void . tell (cBox c)

-- | Once the handshake lets it.
asks :: Client -> StreamId -> ByteString -> IO ()
asks c s bs = do
  _ <- soon (any may <$> readTVar (cHeard c))
  says c (StreamSend s [bs] True)
  where
    may = \case
      PeerStreamLimit Bidirectional _ -> True
      Closed _ -> True
      _ -> False

hears :: Client -> Output -> IO Property
hears c o = do
  ok <- soon ((o `elem`) <$> readTVar (cHeard c))
  heard <- readTVarIO (cHeard c)
  pure (counterexample ("the client did not hear " ++ show o ++ " but " ++ show (reverse heard)) ok)

-- | How it saw the connection end.
endSeen :: Client -> IO (Maybe CloseReason)
endSeen c = do
  _ <- soon (not . null . ends <$> readTVar (cHeard c))
  (\case { r : _ -> Just r; [] -> Nothing }) . ends <$> readTVarIO (cHeard c)
  where ends os = [ r | o <- os, r <- case o of { ClosingUntil _ r' -> [r']; DrainingUntil _ r' -> [r']; Closed r' -> [r']; _ -> [] } ]

endedBy :: TransportError -> Maybe CloseReason -> Property
endedBy e seen = counterexample (show seen) $ case seen of
  Just (ClosedByPeer (TransportCode e' _) _) -> e' === e
  _ -> property False

-- | What the client got for its question on the first stream.
answered :: Client -> ByteString -> IO Property
answered c bs = asks c request bs >> hears c (StreamData request bs True)

------------------------------------------------------------------------------
-- A server
------------------------------------------------------------------------------

data Place = Place
  { pNet     :: Net
  , pTimers  :: Timers
  , pClock   :: Clock                       -- ^ the server's
  , pClients :: Clients
  , pReports :: TVar [SomeException]
  , pServer  :: TVar (Maybe QuicServer)
  , pSettings :: Settings
  , pQuic    :: QuicSettings
  }

-- | With clients that are ended after. The server must have ended when the
-- action has: then its socket was closed, once and last, and nothing is
-- left of what it counts.
withPlace :: (Place -> IO Property) -> Property
withPlace = ioProperty . placed

placed :: (Place -> IO Property) -> IO Property
placed act = withTimers 10000 $ \timers -> withClients timers $ \clients -> do
  net <- newNet
  reports <- newTVarIO []
  server <- newTVarIO Nothing
  r <- act Place
    { pNet = net, pTimers = timers, pClock = systemClock (timersQueue timers), pClients = clients, pReports = reports
    , pServer = server, pSettings = served { settingsOnException = \e -> atomically (modifyTVar' reports (e :)) }
    , pQuic = defaultQuicSettings }
  closed <- readTVarIO (nClosed net)
  late <- readTVarIO (nLate net)
  counts <- readTVarIO server >>= mapM quicCounts
  failed <- readTVarIO server >>= maybe (pure False) (atomically . quicFailed)
  pure $ conjoin
    [ r, counterexample "closed once, and not used after" ((closed, late) === (1, 0))
    , counterexample "nothing is left" (fmap (\c -> (countOwners c, countInboxes c, countHeld c)) counts === Just (0, 0, 0))
    , counterexample "every connection has closed, unless the server failed" (failed || fmap countConnections counts == Just 0)
    , counterexample "no deadline in the past" (fmap countStale counts === Just 0) ]

served :: Settings
served = defaultSettings
  { settingsPort = 0, settingsShutdownGrace = 20000000, settingsHandlerGrace = 20000000
  , settingsTLS = Just (defaultTLSSettings (FromFile "test/data/ec.pem") (FromFile "test/data/ec.key")) }

quiet :: QuicSettings
quiet = defaultQuicSettings { quicSay = const (pure ()) }

serving :: Place -> Protocol -> (QuicServer -> IO a) -> IO a
serving p protocol act = withQuicOver (pSettings p) (pQuic p) protocol (pTimers p) (pClock p) (pure (netSocket (pNet p))) $ \s ->
  atomically (writeTVar (pServer p) (Just s)) >> act s

graced :: Int -> Place -> Place
graced micros p = p { pSettings = (pSettings p) { settingsShutdownGrace = micros } }

-- | Each stream gets back what it says; but some words have a meaning.
echo :: Script
echo = script { onEvent = \_ -> \case
  Arrived _ "throw" _ -> throwIO (userError "the protocol's bug")
  Arrived _ "close" _ -> pure (Said [Close 5 "asked"] Nothing)
  Arrived _ "close, at length" _ -> pure (Said [Close 5 (B.replicate 200 97)] Nothing)
  Arrived _ "hang" _ -> silent <$ atomically (newTVar () >> retry :: STM ())
  Arrived s bs fin -> pure (Said [Send s [bs] fin] Nothing)
  _ -> pure silent }

-- | An action's time in milliseconds, and what it threw.
timed :: IO a -> IO (Int, Either SomeException a)
timed act = do
  t0 <- getMonotonicTimeNSec
  r <- try act
  t1 <- getMonotonicTimeNSec
  pure (fromIntegral ((t1 - t0) `div` 1000000), r)

quickly :: Int -> Property
quickly ms = counterexample ("it took " ++ show ms ++ " ms") (ms < 10000)

errnoOf :: Either SomeException a -> Maybe Int
errnoOf = either (\e -> fromException e >>= fmap fromIntegral . ioe_errno) (const Nothing)

number :: Errno -> Int
number (Errno e) = fromIntegral e

reported :: Place -> IO [String]
reported p = map show . reverse <$> readTVarIO (pReports p)

------------------------------------------------------------------------------
-- Over loopback
------------------------------------------------------------------------------

-- | A client with a socket of its own.
realClient :: Clients -> QuicServer -> IO Client
realClient cs = clientTo cs . quicPort

clientTo :: Clients -> PortNumber -> IO Client
clientTo cs port = do
  socket <- openUdp defaultUdpSettings { udpBufferSize = 200000 } (const (pure ())) (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  box <- newInbox =<< newBudget 100000000
  wakeup <- newEmptyMVar
  gone <- newEmptyMVar
  let path = PathInfo (udpLocal (udpFacts socket)) (Address (IPv4 0x7f000001) (fromIntegral port))
      receives = recvOne socket >>= \case
        Got p bs -> putDatagram box p (B.copy bs) >> receives  -- the socket's buffer is used again
        NothingNow -> bracket (onReadable socket (void (tryPutMVar wakeup ()))) id (const (takeMVar wakeup)) >> receives
        _ -> receives
  t <- mask_ $ forkIOWithUnmask $ \u -> (void (try (u receives) :: IO (Either SomeException ()))) `finally` putMVar gone ()
  c <- clientOver cs path socket box
  let c' = c { cEnd = cEnd c >> killThread t >> readMVar gone >> closeUdp socket }
  c' <$ atomicModifyIORef' (csAll cs) (\cs' -> (c' : drop 1 cs', ()))

-- | A first flight is two datagrams. By default, with about as many
-- handshakes from one address as go without a Retry, the first can draw
-- one and the second not: a connection begins that no client wants, and
-- lasts until its handshake's time is over. Here each draws one.
manyClients :: Property
manyClients = ioProperty $ do
  (protocol, _) <- scripted echo
  reports <- newTVarIO []
  withTimers 10000 $ \timers -> withClients timers $ \cs -> do
    (rs, counts) <- withQuic served { settingsOnException = \e -> atomically (modifyTVar' reports (e :)) } retrying protocol $ \server -> do
      clients <- replicateM 40 (realClient cs server)
      forM_ clients $ \c -> forM_ [0 .. 3] $ \i -> asks c (StreamId (4 * i)) (BC.pack ("question " ++ show i))
      rs <- forM clients $ \c -> forM [0 .. 3] $ \i -> hears c (StreamData (StreamId (4 * i)) (BC.pack ("question " ++ show i)) True)
      mapM_ (`says` Shutdown 7 "") clients
      -- the dispatcher reads of an end after the owner has gone
      ended <- timeout 20000000 (untilIO ((\c -> countOwners c == 0 && countConnections c == 0 && standInsMade (countStandIns c) >= 40) <$> quicCounts server))
      counts <- quicCounts server
      pure (counterexample "all have ended" (ended === Just ()) : concat rs, counts)
    said <- readTVarIO reports
    pure $ conjoin
      [ conjoin rs, map show said === []
      , (countInboxes counts, countHeld counts, countBugs counts, countStale counts, countRecvErrnos counts, countSendErrnos counts)
          === (0, 0, 0, 0, [], [])
      , standInsMade (countStandIns counts) === 40
      , property (countReceived counts >= 40 * 3 && countSent counts >= 40 * 3)
      -- those a Retry was for have come twice
      , property (sum (map snd (countPut counts)) <= countReceived counts) ]
  where
    retrying = quiet { quicEndpoint = defaultEndpointSettings { esAdmission = defaultAdmissionSettings { alwaysRetry = True } } }

untilIO :: IO Bool -> IO ()
untilIO ok = ok >>= \yes -> unless yes (threadDelay 2000 >> untilIO ok)

cannotStart :: Property
cannotStart = conjoin
  [ fails "needs a certificate" 0 (\s -> s { settingsTLS = Nothing }) id
  , fails "nowhere.pem" 0 (\s -> s { settingsTLS = Just (defaultTLSSettings (FromFile "nowhere.pem") (FromFile "test/data/ec.key")) }) id
  , fails "1200" 0 id (\q -> q { quicUDP = (quicUDP q) { udpReceiveSize = 1199 } })
  , fails "TLS configuration" 1 (\s -> s { settingsTLS = (\t -> t { tlsKey = FromFile "test/data/other.key" }) <$> settingsTLS s }) id
  ]
  where
    fails why closes f g = counterexample why $ ioProperty $ withTimers 10000 $ \timers -> do
      net <- newNet
      opened <- newIORef (0 :: Int)
      (protocol, _) <- scripted echo
      r <- try (withQuicOver (f served) (g defaultQuicSettings) protocol timers (systemClock (timersQueue timers))
                  (netSocket net <$ modifyIORef' opened (+ 1)) (const (pure ())))
      n <- readIORef opened
      closed <- readTVarIO (nClosed net)
      pure $ conjoin
        [ (n, closed) === (closes, closes)
        , counterexample (show r) (either (\e -> why `isInfixOf` show (e :: IOException)) (const False) r) ]

------------------------------------------------------------------------------
-- The dispatcher
------------------------------------------------------------------------------

ownersBug :: Property
ownersBug = withPlace $ \p -> do
  (protocol, _) <- scripted echo
  r <- serving p protocol $ \_ -> do
    a <- clientAt (pClients p) (pNet p) 50001
    b <- clientAt (pClients p) (pNet p) 50002
    first <- answered b "before"
    asks a request "throw"
    seen <- endSeen a
    asks b (StreamId 4) "after"
    second <- hears b (StreamData (StreamId 4) "after" True)
    says b (Shutdown 7 "")
    pure (conjoin [first, second, seen === Just (byClient bugCode "")])
  said <- reported p
  counts <- readTVarIO (pServer p) >>= mapM quicCounts
  pure $ conjoin
    [ r, length said === 1, property (all ("the protocol's bug" `isInfixOf`) said)
    , counterexample "what became of each datagram" $ fmap (\c -> countReceived c - sum (map snd (countDropped c)) - countCloses c) counts
        === fmap (sum . map snd . countPut) counts ]

-- | Datagrams from port 666 make the endpoint throw this.
trap :: Exception e => e -> Place -> Place
trap e p = p { pQuic = (pQuic p) { quicEndpoint = defaultEndpointSettings
  { esPortRule = \port -> if port == 666 then throw e else defaultPortRule port } } }

throwsAtDatagram :: Property
throwsAtDatagram = withPlace $ \p0 -> do
  let p = trap (userError "the endpoint's bug") p0
  (protocol, _) <- scripted echo
  (r, bugs) <- serving p protocol $ \server -> do
    began <- getMonotonicTimeNSec
    replicateM_ 5 $ do
      arrive (pNet p) (Got (at 666) "x")
      _ <- soon ((>= 1) . length <$> readTVar (pReports p))
      -- so that it is not one at a time that keeps them off
      threadDelay 5000
    c <- clientAt (pClients p) (pNet p) 50001
    r <- answered c "still here"
    one <- length <$> readTVarIO (pReports p)
    now <- getMonotonicTimeNSec
    threadDelay 1100000
    arrive (pNet p) (Got (at 666) "x")
    two <- soon ((> one) . length <$> readTVar (pReports p))
    says c (Shutdown 7 "")
    bugs <- countBugs <$> quicCounts server
    pure (conjoin [r, if now - began < 1000000000 then one === 1 else property True, counterexample "a second report" two], bugs)
  pure (conjoin [r, bugs === 6])

reportHangs :: Property
reportHangs = withPlace $ \p0 -> do
  held <- newTVarIO True
  let p1 = trap (userError "the endpoint's bug") p0
      p = p1 { pSettings = (pSettings p1) { settingsOnException = \e -> do
        settingsOnException (pSettings p1) e
        atomically (readTVar held >>= check . not) } }
  (protocol, _) <- scripted echo
  r <- serving p protocol $ \_ -> do
    arrive (pNet p) (Got (at 666) "x")
    _ <- soon ((== 1) . length <$> readTVar (pReports p))
    threadDelay 1100000
    arrive (pNet p) (Got (at 666) "x")
    c <- clientAt (pClients p) (pNet p) 50001
    r <- answered c "still here"
    says c (Shutdown 7 "")
    said <- reported p
    pure (conjoin [r, counterexample "one at a time" (length said === 1)])
  atomically (writeTVar held False)
  pure r

-- | A long header of a version nobody knows, which draws a Version
-- Negotiation.
unknownVersion :: ByteString
unknownVersion = B.concat ["\xc0\x1a\x2a\x3a\x4a\x08", "12345678", "\x08", "abcdefgh", B.replicate 1200 0]

replyBlocked :: Property
replyBlocked = withPlace $ \p -> do
  (protocol, _) <- scripted echo
  serving p protocol $ \server -> do
    got <- newTVarIO (0 :: Int)
    atomically (modifyTVar' (nOut (pNet p)) (Map.insert (pathRemote (at 50001)) (const (atomically (modifyTVar' got (+ 1))))))
    atomically (writeTVar (nBlocked (pNet p)) True)
    arrive (pNet p) (Got (at 50001) unknownVersion)
    lost <- timeout 20000000 (untilIO ((== 1) . countRepliesLost <$> quicCounts server))
    atomically (writeTVar (nBlocked (pNet p)) False)
    arrive (pNet p) (Got (at 50001) unknownVersion)
    second <- soon ((== 1) <$> readTVar got)
    _ <- timeout 20000000 (untilIO ((== 1) . countReplies <$> quicCounts server))
    counts <- quicCounts server
    pure ((lost, second, countReplies counts, countRepliesLost counts, countReceived counts) === (Just (), True, 1, 1, 2))

-- | The server's clock, and what stops it: a closed connection answers for
-- 3 PTO only.
stopping :: Place -> IO (Place, IO ())
stopping p = do
  stopped <- newIORef Nothing
  pure ( p { pClock = (pClock p) { readClock = readIORef stopped >>= maybe (readClock (pClock p)) pure } }
       , readClock (pClock p) >>= writeIORef stopped . Just )

-- | A datagram for a closed connection, and until something has become of
-- it.
another :: Place -> QuicServer -> ByteString -> IO ()
another p server bs = do
  before <- met <$> quicCounts server
  arrive (pNet p) (Got (at 50001) bs)
  void (timeout 20000000 (untilIO ((> before) . met <$> quicCounts server)))
  where met c = countCloses c + countRepliesLost c + sum (map snd (countDropped c))

-- | A closed connection answers the first, second, fourth, eighth datagram
-- and so on. One of those meets the full socket, from the eighth on, and
-- the one after it is none of them.
closeBlocked :: Property
closeBlocked = withPlace $ \p0 -> do
  (protocol, _) <- scripted echo
  (p, stop) <- stopping p0
  serving p protocol $ \server -> do
    c <- clientAt (pClients p) (pNet p) 50001
    r <- answered c "first"
    stop
    lastOne <- readIORef (cLast c)
    asks c (StreamId 4) "close"
    seen <- endSeen c
    gone <- timeout 20000000 (untilIO ((== 0) . countOwners <$> quicCounts server))
    let untilLost = another p server lastOne >> countRepliesLost <$> quicCounts server >>= \n -> when (n == 0) untilLost
    replicateM_ 4 (another p server lastOne)
    atomically (writeTVar (nBlocked (pNet p)) True)
    lost <- timeout 20000000 untilLost
    atomically (writeTVar (nBlocked (pNet p)) False)
    before <- countCloses <$> quicCounts server
    another p server lastOne
    after' <- countCloses <$> quicCounts server
    pure (conjoin [r, seen === Just (byClient 5 "asked"), (gone, lost) === (Just (), Just ()), after' === before + 1])

-- | It is longer than three times the datagram that asks for it, so that
-- would not draw it if it were taken for sent.
ownCloseBlocked :: Property
ownCloseBlocked = withPlace $ \p0 -> do
  (protocol, _) <- scripted echo
  (p, stop) <- stopping p0
  serving p protocol $ \server -> do
    c <- clientAt (pClients p) (pNet p) 50001
    r <- answered c "first"
    stop
    lastOne <- readIORef (cLast c)
    atomically (writeTVar (nBlocked (pNet p)) True)
    asks c (StreamId 4) "close, at length"
    gone <- timeout 20000000 (untilIO ((\n -> countOwners n == 0 && countConnections n == 0) <$> quicCounts server))
    atomically (writeTVar (nBlocked (pNet p)) False)
    another p server lastOne
    counts <- quicCounts server
    seen <- endSeen c
    pure $ conjoin
      [ r, gone === Just (), property (B.length lastOne * 3 < 200), property (countCloses counts >= 1)
      , seen === Just (byClient 5 (B.replicate 200 97)) ]

ownersCounted :: Property
ownersCounted = withPlace $ \p0 -> do
  let p = p0 { pSettings = (pSettings p0) { settingsMaxConnections = Just 1 } }
  held <- newTVarIO True
  (protocol, calls) <- scripted echo { onStart = \c -> silent <$ fork c (atomically (readTVar held >>= check . not)) }
  serving p protocol $ \server -> do
    a <- clientAt (pClients p) (pNet p) 50001
    r1 <- answered a "a"
    says a (Shutdown 7 "")
    -- closed, but its handler is still there
    _ <- soon (any isTheEnd <$> readTVar calls)
    b <- clientAt (pClients p) (pNet p) 50002
    refused <- endSeen b
    -- its first flight is two datagrams: if the second came once there is
    -- room, it would begin a connection
    arrive (pNet p) (Refused Empty)
    _ <- timeout 20000000 (untilIO ((== [(Empty, 1)]) . countRefused <$> quicCounts server))
    atomically (writeTVar held False)
    gone <- timeout 20000000 (untilIO ((== 0) . countOwners <$> quicCounts server))
    c <- clientAt (pClients p) (pNet p) 50003
    r3 <- answered c "c"
    says c (Shutdown 7 "")
    pure (conjoin [r1, endedBy connectionRefused refused, gone === Just (), r3])

flooded :: Property
flooded = withPlace $ \p -> do
  (protocol, _) <- scripted echo
  let endless = repeat (Got (at 50001) "nothing of QUIC")
  (ms, r) <- timed $ serving p protocol $ \server -> do
    atomically (writeTVar (nIn (pNet p)) endless)
    timeout 20000000 (untilIO ((> 1000) . countReceived <$> quicCounts server))
  pure (conjoin [quickly ms, counterexample (show r) (either (const False) (== Just ()) r)])

------------------------------------------------------------------------------
-- Errors of receiving
------------------------------------------------------------------------------

-- | A clock that stands still, but for alarms: one that is set makes it
-- that time, and rings. With the times.
alarming :: Place -> IO (Place, IO [Int])
alarming p = do
  start <- readClock (pClock p)
  now <- newIORef start
  times <- newIORef []
  let clock = Clock
        { readClock = readIORef now
        , newAlarm = \ring -> pure Alarm
            { setAlarm = \t -> do
                before <- readIORef now
                modifyIORef' times (fromIntegral (toMillis (since t before)) :)
                writeIORef now t >> ring
            , stopAlarm = pure () } }
  pure (p { pClock = clock }, reverse <$> readIORef times)
  where toMillis d = length (takeWhile (\n -> milliseconds n <= d) [1 ..])

-- | Until the server fails.
untilFailed :: QuicServer -> IO ()
untilFailed _ = void (timeout 20000000 (atomically retry) :: IO (Maybe ()))

fatalErrnos :: Property
fatalErrnos = conjoin [ counterexample (show (number e)) (one e) | e <- [eBADF, eNOTSOCK, eINVAL, eFAULT] ]
  where
    one e = withPlace $ \p0 -> do
      (p, waits) <- alarming p0
      (protocol, _) <- scripted echo
      (_, r) <- timed $ serving p protocol $ \server -> do
        atomically (writeTVar (nIn (pNet p)) [RecvFailed e, Refused Empty])
        untilFailed server
      waited <- waits
      left <- length <$> readTVarIO (nIn (pNet p))
      pure ((errnoOf r, waited, left) === (Just (number e), [], 1))

backsOff :: Property
backsOff = withPlace $ \p0 -> do
  (p, waits) <- alarming p0
  (protocol, _) <- scripted echo
  (_, r) <- timed $ serving p protocol $ \server -> do
    atomically (writeTVar (nIn (pNet p)) (repeat (RecvFailed eNOMEM)))
    untilFailed server
  waited <- waits
  counts <- readTVarIO (pServer p) >>= mapM quicCounts
  -- made by a thread of its own
  _ <- timeout 20000000 (untilIO ((>= 2) . length <$> reported p))
  said <- length <$> reported p
  pure $ conjoin
    [ errnoOf r === Just (number eNOMEM)
    , waited === [1, 2, 4, 8, 16, 32, 64] ++ replicate 99 100
    , fmap countRecvErrnos counts === Just [(number eNOMEM, 107)]
    -- one a second, and the failure's
    , counterexample (show said ++ " reports") (said >= 2 && said <= 12) ]

streakEnds :: Property
streakEnds = withPlace $ \p0 -> do
  (p, waits) <- alarming p0
  (protocol, _) <- scripted echo
  let bad = RecvFailed eNOMEM
  atomically (writeTVar (nIn (pNet p)) [bad, bad, bad, Refused Empty, bad, bad, Got (at 50001) "x", bad])
  r <- serving p protocol $ \server ->
    timeout 20000000 (untilIO ((== [(number eNOMEM, 6)]) . countRecvErrnos <$> quicCounts server))
  waited <- waits
  counts <- readTVarIO (pServer p) >>= mapM quicCounts
  pure (conjoin [r === Just (), waited === [1, 2, 4, 1, 2, 1], fmap countRefused counts === Just [(Empty, 1)]])

interruptedCalls :: Property
interruptedCalls = withPlace $ \p0 -> do
  (p, waits) <- alarming p0
  (protocol, _) <- scripted echo
  atomically (writeTVar (nIn (pNet p)) (replicate 100 (RecvFailed eINTR) ++ [Got (at 50001) "x"]))
  counts <- serving p protocol $ \server -> do
    _ <- timeout 20000000 (untilIO ((== 1) . countReceived <$> quicCounts server))
    quicCounts server
  waited <- waits
  said <- reported p
  pure ((countReceived counts, countRecvErrnos counts, waited, said) === (1, [], [], []))

-- | Its alarm goes off at once the first time, and then at its time.
wokenEarly :: Property
wokenEarly = withPlace $ \p0 -> do
  start <- readClock (pClock p0)
  now <- newIORef start
  times <- newTVarIO []
  let p = p0 { pClock = Clock
        { readClock = readIORef now
        , newAlarm = \ring -> pure Alarm
            { setAlarm = \t -> do
                n <- length <$> readTVarIO times
                when (n > 0) (writeIORef now t)
                atomically (modifyTVar' times (t :))
                ring
            , stopAlarm = pure () } } }
      then' = addDuration start (milliseconds 1)
  (protocol, _) <- scripted echo
  serving p protocol $ \server -> do
    atomically (writeTVar (nIn (pNet p)) [RecvFailed eNOMEM, Refused Empty])
    _ <- timeout 20000000 (untilIO ((/= []) . countRefused <$> quicCounts server))
    set <- readTVarIO times
    pure (set === [then', then'])

stopsWaiting :: Property
stopsWaiting = withPlace $ \p -> do
  (protocol, _) <- scripted echo
  (ms, r) <- timed $ serving p protocol $ \server -> do
    atomically (writeTVar (nIn (pNet p)) (repeat (RecvFailed eNOMEM)))
    timeout 20000000 (untilIO ((/= []) . countRecvErrnos <$> quicCounts server))
  pure (conjoin [quickly ms, counterexample (show r) (either (const False) (== Just ()) r)])

------------------------------------------------------------------------------
-- Its failure
------------------------------------------------------------------------------

failureReaches :: Property
failureReaches = withPlace $ \p -> do
  (protocol, calls) <- scripted echo
  met <- newIORef Nothing
  clients <- newIORef []
  (ms, r) <- timed $ serving p protocol $ \_ -> do
    c <- clientAt (pClients p) (pNet p) 50001
    d <- clientAt (pClients p) (pNet p) 50002
    writeIORef clients [c, d]
    _ <- answered c "x"
    _ <- answered d "y"
    arrive (pNet p) (RecvFailed eBADF)
    (atomically retry :: IO ()) `catch` \e -> do
      closed <- readTVarIO (nClosed (pNet p))
      writeIORef met (Just (fromException e, isAsync e, closed))
      throwIO (e :: SomeException)
  seen <- readIORef clients >>= mapM endSeen
  told <- length . filter isTheEnd <$> readTVarIO calls
  got <- readIORef met
  _ <- soon (not . null <$> readTVar (pReports p))
  said <- length <$> reported p
  pure $ conjoin
    [ quickly ms, errnoOf r === Just (number eBADF), conjoin (map (endedBy internalError) seen), told === 2, said === 1
    , case got of
        Just (Just (QuicFailed e), async, closed) -> (errnoOf (Left e :: Either SomeException ()), async, closed) === (Just (number eBADF), True, 1)
        _ -> counterexample "the action was not interrupted" False ]
  where isAsync e = maybe False (\(SomeAsyncException _) -> True) (fromException e)

endpointFails :: Property
endpointFails = withPlace $ \p0 -> do
  let p = trap (EndpointFailed (toException (userError "no random octets"))) p0
  (protocol, _) <- scripted echo
  (ms, r) <- timed $ serving p protocol $ \server -> arrive (pNet p) (Got (at 666) "x") >> untilFailed server
  bugs <- readTVarIO (pServer p) >>= mapM (fmap countBugs . quicCounts)
  pure (conjoin [quickly ms, bugs === Just 0, counterexample (show r) (either (("no random octets" `isInfixOf`) . show) (const False) r)])

failureReportHangs :: Property
failureReportHangs = withPlace $ \p0 -> do
  let p = p0 { pSettings = (pSettings p0) { settingsOnException = \_ -> threadDelay 12000000 } }
  (protocol, _) <- scripted echo
  (ms, r) <- timed $ serving p protocol $ \server -> arrive (pNet p) (RecvFailed eBADF) >> untilFailed server
  pure (conjoin [quickly ms, errnoOf r === Just (number eBADF)])

-- | It fails as the action returns, or stops first.
failureTooLate :: Property
failureTooLate = conjoin (replicate 50 one)
  where
    one = withPlace $ \p -> do
      (protocol, _) <- scripted echo
      r <- try $ timed (serving p protocol (\_ -> arrive (pNet p) (RecvFailed eBADF))) <* threadDelay 1000
      pure $ counterexample (show (fmap snd r)) $ case r of
        Right (_, Right ()) -> True
        Right (_, failed) -> errnoOf failed == Just (number eBADF)
        Left e -> let _ = e :: SomeException in False

failureSwallowed :: Property
failureSwallowed = withPlace $ \p -> do
  (protocol, _) <- scripted echo
  (_, r) <- timed $ serving p protocol $ \server -> do
    arrive (pNet p) (RecvFailed eBADF)
    untilFailed server `catch` \e -> let _ = e :: SomeException in pure ()
  pure (errnoOf r === Just (number eBADF))

-- | With a connection that would have 20 s.
failureInShutdown :: Property
failureInShutdown = withPlace $ \p -> do
  (protocol, calls) <- scripted echo
  _ <- forkIO $ soon (elem Stopping <$> readTVar calls) >> arrive (pNet p) (RecvFailed eBADF)
  ended <- newEmptyMVar
  (ms, r) <- timed $ serving p protocol $ \_ -> do
    c <- clientAt (pClients p) (pNet p) 50001
    _ <- answered c "x"
    putMVar ended c
  seen <- takeMVar ended >>= endSeen
  pure (conjoin [quickly ms, errnoOf r === Just (number eBADF), endedBy internalError seen])

failureStuck :: Property
failureStuck = withPlace $ \p -> do
  (protocol, calls) <- scripted echo
  (ms, r) <- timed $ serving p protocol $ \server -> do
    c <- clientAt (pClients p) (pNet p) 50001
    asks c request "hang"
    _ <- soon (elem (Told (Arrived request "hang" True)) <$> readTVar calls)
    arrive (pNet p) (RecvFailed eBADF)
    untilFailed server
  pure (conjoin [quickly ms, counterexample "it has a second" (ms >= 1000), errnoOf r === Just (number eBADF)])

------------------------------------------------------------------------------
-- Shutdown
------------------------------------------------------------------------------

graceful :: Property
graceful = withPlace $ \p -> do
  (protocol, _) <- scripted echo { onStop = pure (Said [Send answer ["goaway"] False] Nothing) }
  box <- newEmptyMVar
  found <- newEmptyMVar
  _ <- forkIO $ do
    c <- takeMVar box
    r1 <- hears c (StreamData answer "goaway" False)
    late <- clientAt (pClients p) (pNet p) 50002
    refused <- endSeen late
    -- and the old one is still served
    asks c (StreamId 4) "more"
    r2 <- hears c (StreamData (StreamId 4) "more" True)
    says c (Shutdown 7 "")
    putMVar found (conjoin [r1, endedBy connectionRefused refused, r2])
  (ms, r) <- timed $ serving p protocol $ \_ -> do
    c <- clientAt (pClients p) (pNet p) 50001
    answered c "x" <* putMVar box c
  rest <- takeMVar found
  counts <- readTVarIO (pServer p) >>= mapM quicCounts
  pure $ conjoin
    [ quickly ms, either (\e -> counterexample (show e) False) id r, rest
    , counterexample "by the endpoint, without a thread" (fmap ((>= 1) . countReplies) counts === Just True) ]

graceOver :: Property
graceOver = withPlace $ \p -> do
  (protocol, calls) <- scripted echo
  c <- newEmptyMVar
  (ms, r) <- timed $ serving (graced 300000 p) protocol $ \_ -> do
    k <- clientAt (pClients p) (pNet p) 50001
    answered k "x" <* putMVar c k
  seen <- takeMVar c >>= endSeen
  told <- readTVarIO calls
  pure $ conjoin
    [ quickly ms, counterexample "after the grace" (ms >= 300), either (\e -> counterexample (show e) False) id r
    , seen === Just (byClient stoppedCode ""), length (filter (== Stopping) told) === 1 ]

-- | They have a second to end, but need less. A busy machine may take it,
-- but hardly each time.
graceNoLonger :: Property
graceNoLonger = ioProperty $ do
  took <- newIORef []
  let one = withPlace $ \p -> do
        (protocol, _) <- scripted echo
        (ms, r) <- timed $ serving (graced 100000 p) protocol $ \_ -> do
          k <- clientAt (pClients p) (pNet p) 50001
          answered k "x"
        modifyIORef took (ms :)
        pure (either (\e -> counterexample (show e) False) id r)
  pure (conjoin [one, one, one, ioProperty ((\ts -> counterexample (show ts) (minimum ts < 1000)) <$> readIORef took)])

-- | With the count changed by hand.
closedAfterLast :: Property
closedAfterLast = ioProperty $ do
  live <- newTVarIO 2
  closes <- newTVarIO (0 :: Int)
  onceNone live (atomically (modifyTVar' closes (+ 1)))
  early <- forM [2, 1] $ \n -> atomically (writeTVar live n) >> threadDelay 5000 >> readTVarIO closes
  atomically (writeTVar live 0)
  closed <- soon ((== 1) <$> readTVar closes)
  onceNone live (atomically (modifyTVar' closes (+ 1)))
  -- with none, before it returns
  both <- readTVarIO closes
  pure ((early, closed, both) === ([0, 0], True, 2))

stuckOwner :: Property
stuckOwner = withPlace $ \p -> do
  (protocol, calls) <- scripted echo
  (ms, r) <- timed $ serving (graced 100000 p) protocol $ \_ -> do
    c <- clientAt (pClients p) (pNet p) 50001
    asks c request "hang"
    soon (elem (Told (Arrived request "hang" True)) <$> readTVar calls)
  pure (conjoin [quickly ms, counterexample "a second after the grace" (ms >= 1100), either (const False) id r === True])

inHandshake :: Property
inHandshake = withPlace $ \p -> do
  (protocol, calls) <- scripted echo
  (ms, r) <- timed $ serving p protocol $ \server -> do
    _ <- clientAt (pClients p) (pNet p) 50001
    -- nothing reaches it any more
    atomically (writeTVar (nOut (pNet p)) Map.empty)
    timeout 20000000 (untilIO ((== 1) . countOwners <$> quicCounts server))
  told <- readTVarIO calls
  pure (conjoin [quickly ms, either (const Nothing) id r === Just (), told === []])

askedByThree :: Property
askedByThree = withPlace $ \p -> do
  (protocol, _) <- scripted echo
  dones <- newTVarIO []
  let asked = \server -> do
        quicShutdown server
        closed <- readTVarIO (nClosed (pNet p))
        atomically (modifyTVar' dones (closed :))
  (ms, _) <- timed $ serving (graced 300000 p) protocol $ \server -> do
    c <- clientAt (pClients p) (pNet p) 50001
    _ <- answered c "x"
    replicateM_ 2 (forkIO (asked server))
    asked server
  both <- soon ((== 3) . length <$> readTVar dones)
  closed <- readTVarIO dones
  pure (conjoin [quickly ms, both === True, closed === [1, 1, 1]])

interrupted :: Property
interrupted = conjoin [ counterexample (show byAnother) (one byAnother) | byAnother <- [False, True] ]
  where
    -- by another: that one is in the shutdown, and we wait for it
    one byAnother = withPlace $ \p -> do
      (protocol, calls) <- scripted echo
      result <- newEmptyMVar
      t <- mask_ $ forkIOWithUnmask $ \u -> putMVar result =<< timed (u (serving p protocol $ \server -> do
        c <- clientAt (pClients p) (pNet p) 50001
        _ <- answered c "x"
        when byAnother $ do
          _ <- forkIO (quicShutdown server)
          void (soon (elem Stopping <$> readTVar calls))))
      _ <- soon (elem Stopping <$> readTVar calls)
      threadDelay 50000
      throwTo t (userError "enough")
      (ms, r) <- takeMVar result
      pure (conjoin [quickly ms, counterexample (show r) (either (("enough" `isInfixOf`) . show) (const False) r)])

asTheyBegin :: Property
asTheyBegin = conjoin [ counterexample (show wait) (one wait) | wait <- [0, 1000, 5000, 20000] ]
  where
    one wait = withPlace $ \p -> do
      (protocol, _) <- scripted echo
      (ms, r) <- timed $ serving (graced 200000 p) protocol $ \_ -> do
        ports <- newTVarIO [50001 .. 50020]
        ready <- newTVarIO (0 :: Int)
        replicateM_ 4 $ forkIO $ do
          atomically (modifyTVar' ready (+ 1))
          let more = atomically (readTVar ports >>= \case { [] -> pure Nothing; x : xs -> Just x <$ writeTVar ports xs }) >>=
                mapM_ (\port -> clientAt (pClients p) (pNet p) port >> more)
          more
        _ <- soon ((== 4) <$> readTVar ready)
        threadDelay wait
      -- so that all are there to be ended
      _ <- timeout 20000000 (untilIO ((== 20) . length <$> readIORef (csAll (pClients p))))
      pure (conjoin [quickly ms, counterexample (show r) (either (const False) (const True) r)])

actionThrows :: Property
actionThrows = withPlace $ \p -> do
  (protocol, _) <- scripted echo
  (ms, r) <- timed (serving p protocol (\_ -> throwIO (userError "mine") :: IO ()))
  pure (conjoin [quickly ms, counterexample (show r) (either (("mine" `isInfixOf`) . show) (const False) r)])

------------------------------------------------------------------------------
-- The whole process
------------------------------------------------------------------------------

nothingOpen :: Property
nothingOpen = ioProperty $ do
  (protocol, _) <- scripted echo
  let descriptors = length <$> listDirectory "/proc/self/fd"
      threads = performMajorGC >> length <$> listThreads
      oneServer = withTimers 10000 $ \timers -> withClients timers $ \cs ->
        withQuic served { settingsShutdownGrace = 100000 } quiet protocol $ \server -> do
          c <- realClient cs server
          answered c "x"
  first <- oneServer
  (fds, before) <- (,) <$> descriptors <*> threads
  rest <- replicateM 20 oneServer
  settled <- timeout 20000000 (untilIO ((<= before) <$> threads) >> untilIO ((<= fds) <$> descriptors))
  (fds', after') <- (,) <$> descriptors <*> threads
  pure (conjoin [first, conjoin rest, counterexample (show ((fds, before), (fds', after'))) (settled === Just ())])

-- | After 300 connections, 1200 more add less than 400 octets each: one
-- that is left takes tens of thousands.
residency :: Property
residency = withPlace $ \p0 -> do
  let p = p0 { pQuic = (pQuic p0) { quicEndpoint = defaultEndpointSettings { esStandIns = 10 } } }
  (protocol, calls) <- scripted echo
  serving p protocol $ \server -> do
    let alone port = do
          c <- clientAt (pClients p) (pNet p) port
          asks c request "x"
          ok <- soon ((StreamData request "x" True `elem`) <$> readTVar (cHeard c))
          says c (Shutdown 7 "")
          _ <- soon (any isTheEnd <$> readTVar calls)
          cEnd c
          writeIORef (csAll (pClients p)) []
          atomically (writeTVar calls [] >> modifyTVar' (nOut (pNet p)) (Map.delete (pathRemote (at port))))
          -- the property would hold what the client heard
          pure $! ok
        quietly = timeout 20000000 (untilIO ((== 0) . countOwners <$> quicCounts server))
        live = quietly >> replicateM_ 3 performMajorGC >> gcdetails_live_bytes . gc <$> getRTSStats
    a <- mapM alone [10001 .. 10300]
    before <- live
    b <- mapM alone [10301 .. 11500]
    after' <- live
    let grown = (fromIntegral after' - fromIntegral before) :: Int64
    pure (conjoin [property (and (a ++ b)), counterexample (show grown ++ " octets") (grown < 1200 * 400)])

-- | By its own counter, as it asks for each datagram: one for a
-- connection, which its inbox takes or drops, and one for none.
allocates :: Property
allocates = withPlace $ \p -> do
  (protocol, _) <- scripted echo
  marks <- newTVarIO []
  packet <- newTVarIO B.empty
  let net = pNet p
      n = 2000 :: Int
      noted = netSocket net
      -- 'n' of them, the counter read before the first and after the last
      burst path bs = do
        t <- newIORef (0 :: Int)
        pure $ do
          i <- readIORef t
          writeIORef t (i + 1)
          when (i == 100 || i == 100 + n) $ getAllocationCounter >>= \c -> atomically (modifyTVar' marks (c :))
          pure (if i <= 100 + n then Just (Got path bs) else Nothing)
  source <- newIORef (pure Nothing)
  let socket = noted
        { recvOne = join (readIORef source) >>= maybe (recvOne noted) pure }
  withQuicOver (pSettings p) (pQuic p) protocol (pTimers p) (pClock p) (pure socket) $ \server -> do
    atomically (writeTVar (pServer p) (Just server))
    c <- clientAt (pClients p) net 50001
    r <- answered c "x"
    readIORef (cLast c) >>= atomically . writeTVar packet
    bs <- readTVarIO packet
    let measure path octets = do
          atomically (writeTVar marks [])
          burst path octets >>= writeIORef source
          arrive net (Refused Empty)
          _ <- soon ((== 2) . length <$> readTVar marks)
          readTVarIO marks >>= \case
            [end, start] -> pure (fromIntegral (start - end) `div` n)
            _ -> pure maxBound
    known <- measure (at 50001) bs
    unknown <- measure (at 50002) (B.cons 0x40 (B.replicate 40 7))
    writeIORef source (pure Nothing)
    says c (Shutdown 7 "")
    pure $ conjoin
      [ r, counterexample ("for a connection: " ++ show known ++ " octets") (known < 3000)
      , counterexample ("for none: " ++ show unknown ++ " octets") (unknown < 3000) ]
