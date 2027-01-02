{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | An owner's life (docs/quic-design.md, step 6, part 6d-ii): a server's
-- connection with a protocol the test makes up, and a client's loop, each
-- in its thread, with the real clock. What one sends is put in the
-- other's inbox.
module OwnerTests
  ( ownerTests
    -- * For the dispatcher's
  , Script(..), script, scripted, silent, Call(..), isTheEnd
  , World(..), Setup(..), setup, withScript, started
  , soon, home, flipped, settings, request, answer, byClient, byServer, bugCode, stoppedCode
  ) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.IORef
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import GHC.Clock (getMonotonicTimeNSec)
import Hyperdrive.Priority (defaultPriority)
import Hyperdrive.QUIC.Connection.Types hiding (Ended, SendFailed)
import Hyperdrive.QUIC.Endpoint (ConnHandle(..))
import Hyperdrive.QUIC.Error (connectionRefused, internalError)
import Hyperdrive.QUIC.Shell hiding (input, receive)
import Hyperdrive.QUIC.Time
import Hyperdrive.Server.QUIC.Clock
import Hyperdrive.Server.QUIC.Counters
import Hyperdrive.Server.QUIC.Inbox
import Hyperdrive.Server.QUIC.Log (Log)
import Hyperdrive.Server.QUIC.Owner
import Hyperdrive.Server.QUIC.Protocol
  (Action(..), Connection(..), Ended(..), Event(..), Protocol(..), Running(..), Said(..))
import Hyperdrive.Server.QUIC.Turn
import Hyperdrive.Server.Settings (ConnectionClosed(..))
import Hyperdrive.Server.Timer
import Hyperdrive.Server.UDP
import Hyperdrive.TLS (ConfigSettings(..), defaultConfigSettings)
import qualified Hyperdrive.TLS as T
import Network.Socket (SockAddr)
import System.Timeout (timeout)
import Test.QuickCheck hiding (within)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

ownerTests :: TestTree
ownerTests = testGroup "owner"
  [ testGroup "the protocol"
      [ testProperty "a request and its answer by a handler, and every call in order" (once wholeLife)
      , testProperty "each action is the input of its name" (once actions)
      , testProperty "each output is the event of its name" (once events)
      , testProperty "nothing after a close, in the same breath or later" (once afterClose)
      , testProperty "its deadline" (once itsDeadline)
      , testProperty "its misuse of a stream is reported" (once misused)
      ]
  , testGroup "what throws"
      [ testProperty "a call of the protocol: closed with its code, reported, and told of the end" (once protocolThrows)
      , testProperty "the start: no end is told, and its handlers are killed" (once startThrows)
      , testProperty "the end: once" (once endThrows)
      , testProperty "the end, as we close: the close is sent" (once endThrowsClosing)
      , testProperty "the shell: nothing is sent, and the protocol is told" (once shellThrows)
      , testProperty "the shell's making" (once makingThrows)
      , testProperty "the report" (once reportThrows)
      , testProperty "the fork" (once forkThrows)
      , testProperty "the fork, and the report hangs" (once forkReportHangs)
      , testProperty "killed in the handshake, waiting, in a call, for a permit, and as handlers have their grace" (once killedAnywhere)
      ]
  , testGroup "handlers"
      [ testProperty "all gone: the owner does not wait out the grace" (once handlersReturn)
      , testProperty "one that stays is killed after the grace, not before" (once handlerStays)
      , testProperty "one that never waits is killed too" (once handlerSpins)
      , testProperty "one whose report ends it has gone too" (once handlerReportDies)
      , testProperty "and at once if the shutdown's grace is over, or ends" (once handlerForced)
      , testProperty "what escapes one is reported, but for the order of things" (once handlerThrows)
      , testProperty "10,000 that end at once leave none behind" (once manyHandlers)
      , testProperty "none starts from another thread than the connection's" (once handlerForks)
      ]
  , testGroup "shutdown"
      [ testProperty "a handshake is refused, though it began after" (once refusesHandshake)
      , testProperty "a protocol is told once, and closed when the grace is over" (once stopsProtocol)
      ]
  , testProperty "a handshake's datagrams wait for a permit, and later ones do not" (once permits)
  , testProperty "the client's address: after a move that succeeds, and one that fails" (once addresses)
  ]

------------------------------------------------------------------------------
-- A server's owner and a client
------------------------------------------------------------------------------

data World = World
  { wOwners  :: Owners
  , wTimers  :: Timers
  , wConfig  :: ShellConfig                 -- ^ the server's
  , wServer  :: Inbox
  , wClient  :: Inbox
  , wLoop    :: Loop                        -- ^ the client's
  , wHeard   :: TVar [Output]               -- ^ by the client, newest first
  , wAt      :: TVar PathInfo               -- ^ where the client is, as the server sees it
  , wReaches :: TVar (PathInfo -> Bool)     -- ^ whether what the server sends there arrives
  , wSent    :: TVar Int                    -- ^ datagrams the server sent
  , wBlocked :: TVar Bool                   -- ^ the server's socket takes none
  , wReports :: TVar [String]
  , wStart   :: IO (Maybe ThreadId)
  , wGo      :: IO ()                       -- ^ starts the client
  }

data Setup = Setup
  { sGrace    :: Int
  , sPermits  :: Int
  , sConfig   :: ShellConfig -> ShellConfig
  , sReport   :: SomeException -> IO ()
  , sLog      :: Maybe Log
  , sFork     :: ((forall a. IO a -> IO a) -> IO ()) -> IO ThreadId
  }

setup :: Setup
setup = Setup 20000000 1 id (const (pure ())) Nothing forkIOWithUnmask

home, elsewhere :: PathInfo
home = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)
elsewhere = home { pathRemote = Address (IPv4 0x7f000002) 50001 }

flipped :: PathInfo -> PathInfo
flipped p = PathInfo (pathRemote p) (pathLocal p)

settings :: ConnSettings
settings = defaultConnSettings { csInitialRtt = milliseconds 20 }

-- | With a world whose client has not started, and nor has the owner.
-- Gives what the action does and whether anything was left at the end:
-- the owner must have ended by then.
withWorld :: Setup -> Protocol -> (World -> IO Property) -> Property
withWorld s protocol act = ioProperty $ withTimers 10000 $ \timers -> do
  cert <- B.readFile "test/data/ec.pem"
  key <- B.readFile "test/data/ec.key"
  let config f c = either (fail . show) (pure . f) =<< newShellConfig c settings
      odcid = ConnectionId (B.replicate 8 0x22)
      scid = ConnectionId (B.replicate 8 0x33)
  sc <- config (sConfig s) (defaultConfigSettings T.Server) { csCertificate = Just (cert, key) }
  cc <- config id (defaultConfigSettings T.Client)
  let clock = systemClock (timersQueue timers)
  inboxes <- newBudget 100000000
  heldS <- newBudget 10000000
  budgetC <- newBudget 100000000
  boxS <- newInbox inboxes
  boxC <- newInbox budgetC
  mailS <- newMail
  mailC <- newMail
  counters <- newCounters
  steps <- newQSem (sPermits s)
  live <- newTVarIO 0
  threads <- newTVarIO mempty
  heard <- newTVarIO []
  whereabouts <- newTVarIO home
  reaches <- newTVarIO (const True)
  sent <- newTVarIO 0
  blocked <- newTVarIO False
  reports <- newTVarIO []
  let socket f = UdpSocket
        { recvOne = pure NothingNow, sendOne = f
        , onReadable = const (pure (pure ())), onWritable = const (pure (pure ())), kernelDrops = pure 0, closeUdp = pure ()
        , udpFacts = UdpFacts (pathLocal home) True 0 0 }
      fromServer p bs = readTVarIO blocked >>= \b -> if b then pure WouldBlock else do
        there <- atomically (modifyTVar' sent (+ 1) >> readTVar reaches)
        when (there p) $ void (putDatagram boxC (flipped home) bs)
        pure Gone
      fromClient _ bs = readTVarIO whereabouts >>= \p -> Gone <$ putDatagram boxS p bs
      owners = Owners
        { ownersDriver = Driver (socket fromServer) clock heldS mailS counters
        , ownersInboxes = inboxes, ownersShell = sc, ownersLog = sLog s, ownersSteps = steps, ownersTimers = timers
        , ownersProtocol = protocol, ownersGrace = sGrace s
        , ownersReport = \e -> atomically (modifyTVar' reports (show e :)) >> sReport s e
        , ownersLive = live, ownersThreads = threads }
      note o = Nothing <$ atomically (modifyTVar' heard (o :))
  now <- readClock clock
  (client, first) <- either fail pure =<< newClient cc now (ClientStart (flipped home) odcid scid "localhost" False B.empty)
  loop <- newLoop (Driver (socket fromClient) clock heldS mailC counters) (ConnHandle 2) boxC (flipped home) (shellCore client)
            (Above (const note) (\_ -> pure (Reaction [] Nothing)))
  clients <- newIORef []
  let w = World
        { wOwners = owners, wTimers = timers, wConfig = sc, wServer = boxS, wClient = boxC, wLoop = loop, wHeard = heard
        , wAt = whereabouts, wReaches = reaches, wSent = sent, wBlocked = blocked, wReports = reports
        , wStart = startOwnerWith (sFork s) owners (ConnHandle 1) boxS NewConn
            { ncPath = home, ncOurId = (ConnectionId (B.replicate 8 0x11), ResetToken (B.replicate 16 0x55)), ncOriginalDcid = odcid
            , ncRetryScid = Nothing, ncClientScid = scid, ncValidated = False, ncSpin = False, ncEntropy = B.empty }
        , wGo = do
            t <- forkIO (begin loop now first >> runLoop loop)
            writeIORef clients [t] }
  r <- act w
  ended <- soon ((== 0) <$> readTVar live)
  mapM_ killThread =<< readIORef clients
  closeShell client
  listed <- length <$> readTVarIO threads
  used <- budgetUsed inboxes
  counted <- readGauge (budgetLive inboxes)
  held <- budgetUsed heldS
  sessions <- openSessionsOf sc
  ends <- filter isEnd <$> takeMail mailS
  shut <- tell boxS Timeout
  pure $ conjoin
    [ r, counterexample "the owner has ended" ended
    , counterexample "nothing is left" ((used, counted, held, sessions, shut, listed) === (0, 0, 0, 0, False, 0))
    , counterexample ("told once: " ++ show ends) (length ends === 1) ]
  where
    isEnd = \case
      FromConnection _ ConnClosed -> True
      FromConnection _ (ConnClosing {}) -> True
      FromConnection _ (ConnDraining _) -> True
      _ -> False

-- | Whether it comes to be, in 20 s at most.
soon :: STM Bool -> IO Bool
soon ok = maybe False (const True) <$> timeout 20000000 (atomically (ok >>= check))

-- | Whether the client has heard this, or comes to.
hears :: World -> Output -> IO Property
hears w o = do
  ok <- soon ((o `elem`) <$> readTVar (wHeard w))
  heard <- readTVarIO (wHeard w)
  pure (counterexample ("the client did not hear " ++ show o ++ " but " ++ show (reverse heard)) ok)

-- | How the client saw the connection end.
endSeen :: World -> IO (Maybe CloseReason)
endSeen w = do
  _ <- soon (not . null . ends <$> readTVar (wHeard w))
  (\case { r : _ -> Just r; [] -> Nothing }) . ends <$> readTVarIO (wHeard w)
  where ends os = [ r | o <- os, r <- case o of { ClosingUntil _ r' -> [r']; DrainingUntil _ r' -> [r']; Closed r' -> [r']; _ -> [] } ]

-- | The client's application says this.
says :: World -> Input -> IO ()
says w = void . tell (wClient w)

request, answer :: StreamId
request = StreamId 0
answer = StreamId 3

-- | What a protocol was called with.
data Call = Started | Told Event | Ticked | Stopping | TheEnd Ended
  deriving (Eq, Show)

-- | A protocol that notes its calls, and does as it is told in each.
data Script = Script
  { onStart :: Connection -> IO Said
  , onEvent :: Connection -> Event -> IO Said
  , onTick  :: Connection -> IO Said
  , onStop  :: IO Said
  , onEnd   :: Ended -> IO ()
  }

silent :: Said
silent = Said [] Nothing

script :: Script
script = Script (const (pure silent)) (\_ _ -> pure silent) (const (pure silent)) (pure silent) (const (pure ()))

bugCode, stoppedCode :: Integer
bugCode = 0x102
stoppedCode = 0x100

scripted :: Script -> IO (Protocol, TVar [Call])
scripted s = do
  log' <- newTVarIO []
  let note c = atomically (modifyTVar' log' (c :))
  pure (Protocol "h3" (fromInteger bugCode) (fromInteger stoppedCode) (\c _ -> do
          note Started
          said <- onStart s c
          pure (Running { runEvent = \_ e -> note (Told e) >> onEvent s c e
                        , runTick = \_ -> note Ticked >> onTick s c
                        , runStop = \_ -> note Stopping >> onStop s
                        , runEnd = \e -> note (TheEnd e) >> onEnd s e }, said)), log')

-- | With the calls so far, oldest first.
withScript :: Setup -> Script -> (World -> STM [Call] -> IO Property) -> Property
withScript s sc act = ioProperty $ do
  (protocol, log') <- scripted sc
  pure (withWorld s protocol (\w -> act w (reverse <$> readTVar log')))

-- | Both started, and the protocol too.
started :: World -> STM [Call] -> IO (Maybe ThreadId)
started w calls = do
  wGo w
  t <- wStart w
  _ <- soon ((Started `elem`) <$> calls)
  pure t

byClient, byServer :: Integer -> ByteString -> CloseReason
byClient e = ClosedByPeer (ApplicationCode (fromInteger e))
byServer e = ClosedByUs (ApplicationCode (fromInteger e))

------------------------------------------------------------------------------
-- The protocol
------------------------------------------------------------------------------

wholeLife :: Property
wholeLife = ioProperty $ do
  box <- newTVarIO []
  gone <- newTVarIO False
  addressed <- newTVarIO Nothing
  let handle' c = do
        p <- peer c
        atomically (writeTVar addressed (Just (p, local c)) >> modifyTVar' box (Send request ["the ", "answer"] True :))
        wake c
        -- blocked until the end
        atomically (readTVar gone >>= check)
  pure $ withScript setup script
    { onEvent = \c -> \case
        Arrived _ _ True -> silent <$ fork c (handle' c)
        _ -> pure silent
    , onTick = \_ -> (`Said` Nothing) <$> atomically (swapTVar box [])
    , onEnd = \_ -> atomically (writeTVar gone True) } $ \w calls -> do
    _ <- started w calls
    says w (StreamSend request ["a request"] True)
    got <- hears w (StreamData request "the answer" True)
    says w (Shutdown 7 "bye")
    _ <- soon ((any isTheEnd) <$> calls)
    seen <- atomically calls
    addrs <- readTVarIO addressed
    reports <- readTVarIO (wReports w)
    let sure = filter (\case { Ticked -> False; Told (Acknowledged _ _) -> False; Told (Finished _) -> False; _ -> True }) seen
    pure $ conjoin
      [ got
      , sure === [ Started, Told (PeerAllows Bidirectional 100), Told (PeerAllows Unidirectional 8)
                 , Told (Opened request), Told (Arrived request "a request" True), TheEnd (Ended (byClient 7 "bye")) ]
      , addrs === Just (sockAddrOf (pathRemote home), sockAddrOf (pathLocal home)), reports === [] ]

isTheEnd :: Call -> Bool
isTheEnd = \case
  TheEnd _ -> True
  _ -> False

actions :: Property
actions = conjoin
  [ toInput (Send request ["a", "b"] True) === StreamSend request ["a", "b"] True
  , toInput (Reset request 5) === StreamReset request 5
  , toInput (Stop request 6) === StopSending request 6
  , toInput (Consumed request 7) === StreamConsumed request 7
  , toInput (Release request) === StreamRelease request
  , toInput (Prioritise request defaultPriority) === StreamPriority request defaultPriority
  , toInput (Ping 8) === Probe 8
  , toInput (Close 9 "why") === Shutdown 9 "why" ]

events :: Property
events = withScript setup script
  { onStart = \_ -> pure (Said [Send answer ["12345"] False, Send (StreamId 7) ["all"] True, Ping 77] Nothing) } $ \w calls -> do
  _ <- started w calls
  let come e = counterexample ("no " ++ show e) <$> soon ((Told e `elem`) <$> calls)
  one <- mapM come [Acknowledged answer 5, Finished (StreamId 7), ProbeCame 77]
  room <- soon (any (\case { Told (Writable s n) -> s == answer && n > 0; _ -> False }) <$> calls)
  says w (StreamSend request ["x"] False)
  two <- mapM come [Opened request, Arrived request "x" False]
  says w (StreamReset request 41)
  says w (StopSending answer 42)
  three <- mapM come [WasReset request 41, WasStopped answer 42]
  says w (Shutdown 0 "")
  pure (conjoin (one ++ [counterexample "no Writable" room] ++ two ++ three))

afterClose :: Property
afterClose = withScript setup script
  { onStart = \_ -> pure (Said [Send answer ["x"] False, Close 5 "enough", Ping 1] (Just (Time 0))) } $ \w calls -> do
  _ <- started w calls
  seen <- endSeen w
  _ <- soon (any isTheEnd <$> calls)
  threadDelay 20000
  told <- atomically calls
  pure (seen === Just (byClient 5 "enough") .&&. told === [Started, TheEnd (Ended (byServer 5 "enough"))])

itsDeadline :: Property
itsDeadline = ioProperty $ do
  ticks <- newIORef (0 :: Int)
  times <- newIORef []
  let next = (\t -> Just (addDuration t (milliseconds 30))) <$> monotonic
  pure $ withScript setup script
    { onStart = \_ -> Said [] <$> next
    -- an event says it anew
    , onEvent = \_ _ -> Said [] <$> next
    , onTick = \_ -> do
        n <- atomicModifyIORef' ticks (\n -> (n + 1, n + 1))
        monotonic >>= \t -> modifyIORef times (t :)
        if n < 4 then Said [] <$> next else pure (if n == 4 then Said [Close 4 ""] Nothing else silent) } $ \w calls -> do
    _ <- started w calls
    seen <- endSeen w
    ts <- readIORef times
    let apart = zipWith since ts (drop 1 ts)
    pure (seen === Just (byClient 4 "") .&&. length ts === 4 .&&. counterexample (show apart) (all (>= milliseconds 30) apart))

misused :: Property
misused = withScript setup script
  { onStart = \_ -> pure (Said [Send (StreamId 1) ["x"] False] Nothing) } $ \w calls -> do
  _ <- started w calls
  seen <- endSeen w
  _ <- soon (any isTheEnd <$> calls)
  reports <- readTVarIO (wReports w)
  pure $ conjoin
    [ case seen of
        Just (ClosedByPeer (TransportCode e _) _) -> e === internalError
        _ -> counterexample (show seen) False
    , map ("ServerBidirectional" `isInfixOf`) reports === [True] ]

------------------------------------------------------------------------------
-- What throws
------------------------------------------------------------------------------

-- A ping's answer is an event, and a wake a tick.
protocolThrows :: Property
protocolThrows = conjoin
  [ counterexample "event" $ throws script { onEvent = \_ e -> if isOpened e then boom else pure silent }
  -- the request's octets came in the same datagram
  , counterexample "nothing after it" $ withScript setup script { onEvent = \_ e -> if isOpened e then boom else pure silent } $ \w calls -> do
      _ <- started w calls
      says w (StreamSend request ["x"] False)
      _ <- soon (any isTheEnd <$> calls)
      told <- atomically calls
      pure (drop 1 (dropWhile (/= Told (Opened request)) told) === [TheEnd (Ended (byServer bugCode ""))])
  , counterexample "tick" $ throws script { onEvent = \c e -> silent <$ when (isOpened e) (wake c), onTick = const boom }
  , counterexample "stop" $ throws script { onStop = boom }
  , counterexample "a list with a hole" $ throws script { onEvent = \_ e -> pure (if isOpened e then Said (Ping 1 : error "boom") Nothing else silent) }
  , counterexample "a chunk that is none" $ throws script { onEvent = \_ e -> pure (if isOpened e then Said [Send request ["x", error "boom"] False] Nothing else silent) }
  , counterexample "an action that is none" $ throws script { onEvent = \_ e -> pure (if isOpened e then Said [error "boom"] Nothing else silent) }
  , counterexample "a deadline that is none" $ throws script { onEvent = \_ e -> pure (if isOpened e then Said [] (Just (error "boom")) else silent) }
  ]
  where
    isOpened = \case { Opened _ -> True; _ -> False }
    throws s = withScript setup s $ \w calls -> do
      _ <- started w calls
      says w (StreamSend request ["x"] False)
      _ <- soon ((Told (Opened request) `elem`) <$> calls)
      threadDelay 5000
      beginShutdown (wTimers w)
      seen <- endSeen w
      _ <- soon (any isTheEnd <$> calls)
      told <- atomically calls
      reports <- readTVarIO (wReports w)
      pure $ conjoin
        [ seen === Just (byClient bugCode ""), last told === TheEnd (Ended (byServer bugCode "")), length (filter isTheEnd told) === 1
        , map ("boom" `isInfixOf`) reports === [True] ]

boom :: IO a
boom = throwIO (userError "boom")

startThrows :: Property
startThrows = ioProperty $ do
  killed <- newTVarIO False
  pure $ withScript setup script
    { onStart = \c -> do
        staying c (threadDelay 60000000) (atomically (writeTVar killed True))
        boom } $ \w calls -> do
    _ <- started w calls
    seen <- endSeen w
    -- long before the grace
    gone <- isJust <$> within 5000 (atomically (readTVar killed >>= check))
    told <- atomically calls
    reports <- readTVarIO (wReports w)
    pure $ conjoin [ seen === Just (byClient bugCode ""), counterexample "killed" gone, told === [Started]
                   , map ("boom" `isInfixOf`) reports === [True] ]

endThrows :: Property
endThrows = withScript setup script { onEnd = const boom } $ \w calls -> do
  _ <- started w calls
  says w (Shutdown 7 "")
  _ <- soon ((== 0) <$> readTVar (ownersLive (wOwners w)))
  told <- atomically calls
  reports <- readTVarIO (wReports w)
  pure (filter isTheEnd told === [TheEnd (Ended (byClient 7 ""))] .&&. length reports === 1)

-- | The connection closes as it would have.
endThrowsClosing :: Property
endThrowsClosing = withScript setup script { onStart = \_ -> pure (Said [Close 5 "enough"] Nothing), onEnd = const boom } $ \w calls -> do
  _ <- started w calls
  seen <- endSeen w
  pure (seen === Just (byClient 5 "enough"))

shellThrows :: Property
shellThrows = ioProperty $ do
  sentBy <- newIORef (pure 0)
  before <- newIORef 0
  let observe _ i _ _ = when (i == Probe 13) $ do
        join (readIORef sentBy) >>= writeIORef before
        throwIO (ShellBug "thirteen")
  pure $ withScript setup { sConfig = withStepObserver observe } script
    { onEvent = \_ e -> pure (case e of { Opened _ -> Said [Ping 13] Nothing; _ -> silent }) } $ \w calls -> do
    writeIORef sentBy (readTVarIO (wSent w))
    _ <- started w calls
    says w (StreamSend request ["x"] False)
    ended <- soon ((== 0) <$> readTVar (ownersLive (wOwners w)))
    told <- atomically calls
    reports <- readTVarIO (wReports w)
    n <- readIORef before
    after' <- readTVarIO (wSent w)
    pure $ conjoin [ ended === True, last told === TheEnd Broke, length (filter isTheEnd told) === 1
                   , map ("thirteen" `isInfixOf`) reports === [True], after' === n ]

makingThrows :: Property
makingThrows = withScript setup { sConfig = withStepObserver (\_ _ _ _ -> boom) } script $ \w calls -> do
  _ <- wStart w
  ended <- soon ((== 0) <$> readTVar (ownersLive (wOwners w)))
  told <- atomically calls
  reports <- readTVarIO (wReports w)
  pure (ended === True .&&. told === [] .&&. length reports === 1)

reportThrows :: Property
reportThrows = withScript setup { sReport = const boom } script { onEvent = \_ _ -> boom } $ \w calls -> do
  _ <- started w calls
  seen <- endSeen w
  _ <- soon (any isTheEnd <$> calls)
  told <- atomically calls
  pure (seen === Just (byClient bugCode "") .&&. last told === TheEnd (Ended (byServer bugCode "")))

forkThrows :: Property
forkThrows = withScript setup { sFork = \_ -> boom } script $ \w _ -> do
  _ <- putDatagram (wServer w) home "x"
  t <- wStart w
  _ <- soon (not . null <$> readTVar (wReports w))
  reports <- readTVarIO (wReports w)
  pure (t === Nothing .&&. length reports === 1)

-- | It is the dispatcher that would wait.
forkReportHangs :: Property
forkReportHangs = ioProperty $ do
  free <- newEmptyMVar
  pure $ withScript setup { sFork = \_ -> boom, sReport = \_ -> readMVar free } script $ \w _ -> do
    t <- timeout 10000000 (wStart w)
    putMVar free ()
    pure (t === Just Nothing)

killedAnywhere :: Property
killedAnywhere = conjoin
  [ counterexample "handshake" $ withScript setup script $ \w _ -> do
      t <- wStart w
      threadDelay 20000
      kill t w
  , counterexample "as it starts" $ withScript setup script $ \w _ -> do
      t <- wStart w
      kill t w
  , counterexample "waiting" $ withScript setup script $ \w calls -> do
      t <- started w calls
      threadDelay 20000
      r <- kill t w
      told <- atomically calls
      pure (r .&&. last told === TheEnd Broke)
  , counterexample "in a call" $ withScript setup script { onEvent = \_ -> \case { Opened _ -> threadDelay 60000000 >> pure silent; _ -> pure silent } } $ \w calls -> do
      t <- started w calls
      says w (StreamSend request ["x"] False)
      _ <- soon ((Told (Opened request) `elem`) <$> calls)
      r <- kill t w
      told <- atomically calls
      pure (r .&&. last told === TheEnd Broke)
  , counterexample "as it is told of the end" $ withScript setup script { onEnd = const (threadDelay 60000000) } $ \w calls -> do
      t <- started w calls
      says w (Shutdown 7 "")
      _ <- soon (any isTheEnd <$> calls)
      r <- kill t w
      told <- atomically calls
      pure (r .&&. length (filter isTheEnd told) === 1)
  , counterexample "in a call that never waits" $ ioProperty $ do
      release <- newIORef False
      pure $ withScript setup script { onEvent = \_ -> \case { Opened _ -> silent <$ spin release; _ -> pure silent } } $ \w calls -> do
        t <- started w calls
        says w (StreamSend request ["x"] False)
        _ <- soon ((Told (Opened request) `elem`) <$> calls)
        mapM_ (forkIO . killThread) t
        ended <- within 5000 (noneLeft w)
        writeIORef release True
        pure (ended === Just ())
  , counterexample "twice, the second as it is told of the end" $ withScript setup script { onEnd = const (threadDelay 60000000) } $ \w calls -> do
      t <- started w calls
      threadDelay 20000
      mapM_ (forkIO . killThread) t
      _ <- soon (any isTheEnd <$> calls)
      kill t w
  , counterexample "with datagrams held" $ withScript setup script { onEvent = \_ -> \case { Opened _ -> pure (Said [Ping 1] Nothing); _ -> pure silent } } $ \w calls -> do
      t <- started w calls
      atomically (writeTVar (wBlocked w) True)
      says w (StreamSend request ["x"] False)
      held <- untilIO ((> 0) <$> budgetUsed (driverHeld (ownersDriver (wOwners w))))
      r <- kill t w
      pure (counterexample "held" held .&&. r)
  , counterexample "for a permit" $ withScript setup { sPermits = 0 } script $ \w _ -> do
      wGo w
      t <- wStart w
      threadDelay 20000
      kill t w
  , counterexample "in the grace" $ ioProperty $ do
      killed <- newTVarIO False
      pure $ withScript setup script { onStart = \c -> silent <$ staying c (threadDelay 60000000) (atomically (writeTVar killed True)) } $ \w calls -> do
        t <- started w calls
        says w (Shutdown 7 "")
        _ <- soon (any isTheEnd <$> calls)
        threadDelay 20000
        r <- kill t w
        gone <- soon (readTVar killed)
        pure (r .&&. counterexample "the handler is killed" gone)
  ]
  where
    kill t w = do
      mapM_ killThread t
      ended <- soon ((== 0) <$> readTVar (ownersLive (wOwners w)))
      reports <- readTVarIO (wReports w)
      pure (counterexample "ended" ended .&&. reports === [])

------------------------------------------------------------------------------
-- Handlers
------------------------------------------------------------------------------

-- | Whether it takes less than so many milliseconds.
within :: Int -> IO a -> IO (Maybe a)
within ms = timeout (ms * 1000)

noneLeft :: World -> IO ()
noneLeft w = atomically (readTVar (ownersLive (wOwners w)) >>= check . (== 0))

handlersReturn :: Property
handlersReturn = ioProperty $ do
  over <- newTVarIO False
  back <- newTVarIO (0 :: Int)
  pure $ withScript setup script
    { onStart = \c -> silent <$ replicateM_ 3 (fork c (atomically (readTVar over >>= check) >> threadDelay 20000 >> atomically (modifyTVar' back (+ 1))))
    , onEnd = \_ -> atomically (writeTVar over True) } $ \w calls -> do
    _ <- started w calls
    says w (Shutdown 7 "")
    _ <- soon (any isTheEnd <$> calls)
    ended <- within 5000 (noneLeft w)
    n <- readTVarIO back
    pure ((ended, n) === (Just (), 3))

monotonic :: IO Time
monotonic = Time <$> getMonotonicTimeNSec

-- | A handler that does the first, and the second if it is killed. It has
-- begun on return: one that is killed before cannot say so.
staying :: Connection -> IO () -> IO () -> IO ()
staying c act killed = do
  begun <- newEmptyMVar
  fork c ((putMVar begun () >> act) `onException` killed)
  takeMVar begun

-- | Until told, without a wait in which it could be interrupted.
spin :: IORef Bool -> IO ()
spin release = readIORef release >>= \r -> unless r (yield >> spin release)

handlerSpins :: Property
handlerSpins = ioProperty $ do
  release <- newIORef False
  killed <- newTVarIO False
  pure $ withScript setup { sGrace = 20000 } script
    { onStart = \c -> silent <$ staying c (spin release) (atomically (writeTVar killed True)) } $ \w calls -> do
    _ <- started w calls
    says w (Shutdown 7 "")
    gone <- within 5000 (atomically (readTVar killed >>= check))
    writeIORef release True
    pure (gone === Just ())

-- | It leaves the table all the same, and is not waited for.
handlerReportDies :: Property
handlerReportDies = withScript setup { sReport = const (throwIO ThreadKilled) } script { onStart = \c -> silent <$ fork c boom } $ \w calls -> do
  _ <- started w calls
  _ <- soon (not . null <$> readTVar (wReports w))
  says w (Shutdown 7 "")
  ended <- within 5000 (noneLeft w)
  pure (ended === Just ())

handlerStays :: Property
handlerStays = ioProperty $ do
  told <- newTVarIO Nothing
  killed <- newTVarIO Nothing
  let mark v = monotonic >>= atomically . writeTVar v . Just
  pure $ withScript setup { sGrace = 1000000 } script
    { onStart = \c -> silent <$ staying c (threadDelay 60000000) (mark killed)
    , onEnd = \_ -> mark told } $ \w calls -> do
    _ <- started w calls
    says w (Shutdown 7 "")
    _ <- soon (any isTheEnd <$> calls)
    gone <- soon (isJust <$> readTVar killed)
    ended <- within 5000 (noneLeft w)
    reports <- readTVarIO (wReports w)
    waited <- (\a b -> since <$> b <*> a) <$> readTVarIO told <*> readTVarIO killed
    pure $ conjoin [ (gone, ended, reports) === (True, Just (), []), counterexample (show waited) (waited >= Just (milliseconds 1000)) ]

handlerForced :: Property
handlerForced = conjoin [ counterexample (show before) (forced before) | before <- [True, False] ]
  where
    forced before = ioProperty $ do
      killed <- newTVarIO False
      pure $ withScript setup script
        { onStart = \c -> silent <$ staying c (threadDelay 60000000) (atomically (writeTVar killed True)) } $ \w calls -> do
        _ <- started w calls
        if before then endShutdownGrace (wTimers w) else do
          says w (Shutdown 7 "")
          _ <- soon (any isTheEnd <$> calls)
          threadDelay 20000
          endShutdownGrace (wTimers w)
        ended <- within 5000 (noneLeft w)
        gone <- soon (readTVar killed)
        pure ((ended, gone) === (Just (), True))

handlerThrows :: Property
handlerThrows = withScript setup script
  { onStart = \c -> do
      fork c boom
      fork c (throwIO ConnectionClosed)
      fork c (throwIO ThreadKilled)
      fork c (throwIO StackOverflow)
      pure silent } $ \w calls -> do
  _ <- started w calls
  _ <- soon ((== 2) . length <$> readTVar (wReports w))
  threadDelay 20000
  reports <- readTVarIO (wReports w)
  says w (Shutdown 7 "")
  ended <- within 5000 (noneLeft w)
  pure $ conjoin [ length reports === 2, counterexample (show reports) (any ("boom" `isInfixOf`) reports && any ("overflow" `isInfixOf`) reports)
                 , ended === Just () ]

handlerForks :: Property
handlerForks = ioProperty $ do
  ran <- newTVarIO False
  met <- newTVarIO Nothing
  pure $ withScript setup script
    { onStart = \c -> silent <$ fork c (try (fork c (atomically (writeTVar ran True))) >>= atomically . writeTVar met . Just) } $ \w calls -> do
    _ <- started w calls
    _ <- soon (isJust <$> readTVar met)
    threadDelay 5000
    says w (Shutdown 7 "")
    ended <- within 5000 (noneLeft w)
    r <- readTVarIO met
    ran' <- readTVarIO ran
    pure $ conjoin [ran' === False, ended === Just (), counterexample (show r) (maybe False (either (\e -> let _ = e :: IOException in True) (const False)) r)]

manyHandlers :: Property
manyHandlers = ioProperty $ do
  ran <- newIORef (0 :: Int)
  pure $ withScript setup script
    { onStart = \c -> silent <$ replicateM_ 10000 (fork c (atomicModifyIORef' ran (\n -> (n + 1, ())))) } $ \w calls -> do
    _ <- started w calls
    says w (Shutdown 7 "")
    ended <- within 10000 (noneLeft w)
    n <- readIORef ran
    pure ((ended, n) === (Just (), 10000))

------------------------------------------------------------------------------
-- Shutdown
------------------------------------------------------------------------------

refusesHandshake :: Property
refusesHandshake = conjoin
  [ counterexample "begun before" $ withScript setup script $ \w calls -> do
      beginShutdown (wTimers w)
      wGo w
      -- as the endpoint has it: the owner starts with the first datagram
      _ <- untilIO ((> 0) <$> budgetUsed (ownersInboxes (wOwners w)))
      _ <- wStart w
      refused w calls
  , counterexample "in progress" $ withScript setup script $ \w calls -> do
      -- the client's Finished never comes
      _ <- putDatagram (wServer w) home "x"
      _ <- wStart w
      threadDelay 20000
      beginShutdown (wTimers w)
      ended <- within 5000 (noneLeft w)
      told <- atomically calls
      pure ((ended, told) === (Just (), []))
  ]
  where
    refused w calls = do
      seen <- endSeen w
      ended <- within 5000 (noneLeft w)
      told <- atomically calls
      pure $ conjoin
        [ case seen of
            Just (ClosedByPeer (TransportCode e _) _) -> e === connectionRefused
            _ -> counterexample (show seen) False
        , (ended, told) === (Just (), []) ]

stopsProtocol :: Property
stopsProtocol = withScript setup script { onStop = pure (Said [Send answer ["goaway"] False] Nothing) } $ \w calls -> do
  _ <- started w calls
  beginShutdown (wTimers w)
  got <- hears w (StreamData answer "goaway" False)
  -- it goes on, and is not told again
  says w (StreamSend request ["x"] False)
  still <- soon ((Told (Arrived request "x" False) `elem`) <$> calls)
  beginShutdown (wTimers w)
  threadDelay 20000
  endShutdownGrace (wTimers w)
  seen <- endSeen w
  _ <- soon (any isTheEnd <$> calls)
  told <- atomically calls
  pure $ conjoin
    [ got, still === True, seen === Just (byClient stoppedCode ""), filter (== Stopping) told === [Stopping]
    , last told === TheEnd (Ended (byServer stoppedCode "")) ]

------------------------------------------------------------------------------
-- The rest
------------------------------------------------------------------------------

permits :: Property
permits = withScript setup { sPermits = 0 } script $ \w calls -> do
  wGo w
  _ <- wStart w
  threadDelay 50000
  early <- atomically calls
  quietly <- readTVarIO (wSent w)
  signalQSem (ownersSteps (wOwners w))
  begun <- soon ((Started `elem`) <$> calls)
  -- given back, and now taken for good
  back <- within 5000 (waitQSem (ownersSteps (wOwners w)))
  says w (StreamSend request ["x"] False)
  later <- soon ((Told (Arrived request "x" False) `elem`) <$> calls)
  says w (Shutdown 7 "")
  pure ((early, quietly, begun, back, later) === ([], 0, True, Just (), True))

addresses :: Property
addresses = ioProperty $ do
  asks <- newTVarIO (pure (sockAddrOf (pathRemote home)))
  pure $ withScript setup script { onStart = \c -> silent <$ atomically (writeTVar asks (peer c)) } $ \w calls -> do
    _ <- started w calls
    let now = join (readTVarIO asks)
        hasMoved n = do
          says w (StreamSend request [B.replicate 10 n] False)
          soon ((Told (Arrived request (B.replicate 10 n) False) `elem`) <$> calls)
        becomes a = untilIO ((== a) <$> now)
    -- one that nothing reaches
    atomically (writeTVar (wReaches w) (/= elsewhere) >> writeTVar (wAt w) elsewhere)
    heard1 <- hasMoved 1
    threadDelay 50000
    unproven <- now
    -- it goes back, and then moves for good
    atomically (writeTVar (wAt w) home)
    heard2 <- hasMoved 2
    back <- now
    atomically (writeTVar (wReaches w) (const True) >> writeTVar (wAt w) elsewhere)
    heard3 <- hasMoved 3
    moved' <- becomes (there elsewhere)
    -- the first is forgotten three PTOs after its last packet, so that a
    -- return to it is to be validated again
    threadDelay 1500000
    atomically (writeTVar (wReaches w) (/= home) >> writeTVar (wAt w) home)
    heard4 <- hasMoved 4
    forgotten <- now
    says w (Shutdown 7 "")
    pure $ conjoin
      [ (heard1, heard2, heard3) === (True, True, True), unproven === there home, back === there home
      , counterexample "the new address" moved'
      , heard4 === True, counterexample "forgotten" (forgotten === there elsewhere) ]
  where
    there :: PathInfo -> SockAddr
    there = sockAddrOf . pathRemote

-- | Whether it comes to be true, looked at each millisecond for 10 s.
untilIO :: IO Bool -> IO Bool
untilIO ok = go (10000 :: Int)
  where go 0 = pure False
        go n = ok >>= \b -> if b then pure True else threadDelay 1000 >> go (n - 1)
