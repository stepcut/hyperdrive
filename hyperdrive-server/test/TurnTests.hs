{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | An owner's turn (docs/quic-design.md, step 6, part 6d-i): over a
-- connection, a socket and a clock that the test makes up; then over the
-- real shell, with the clock made up; and at last with the real clock.
module TurnTests (turnTests) where

import Control.Concurrent
import Control.Exception (AsyncException, MaskingState(..), getMaskingState, mask_, try)
import Control.Monad
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.ByteString (ByteString)
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (isJust)
import Data.Word (Word64)
import Foreign.C.Error
import Hyperdrive.QUIC.Connection (connRecovery)
import Hyperdrive.QUIC.Connection.Types hiding (SendFailed)
import qualified Hyperdrive.QUIC.Connection.Types as C
import Hyperdrive.QUIC.Endpoint (ConnHandle(..))
import Hyperdrive.QUIC.Recovery (latestRtt)
import Hyperdrive.QUIC.Shell (Outgoing(..), Sent, Shell, newClient, newServer, newShellConfig, closeShell, input, receive, shellConn)
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.Server.QUIC.Clock
import Hyperdrive.Server.QUIC.Counters
import Hyperdrive.Server.QUIC.Inbox
import Hyperdrive.Server.QUIC.Turn
import Hyperdrive.Server.TimerQueue (withTimerQueue)
import Hyperdrive.Server.UDP
import Hyperdrive.TLS (ConfigSettings(..), defaultConfigSettings)
import qualified Hyperdrive.TLS as T
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

turnTests :: TestTree
turnTests = testGroup "turn"
  [ testGroup "what comes"
      [ testProperty "inputs, 32 datagrams, the deadline: all at one time" (once theOrder)
      , testProperty "a deadline that passes during the 32nd datagram is met in the next turn" (once passesDuring)
      , testProperty "the last deadline counts, and none is none" (once lastDeadline)
      , testProperty "deadlines met late are counted" (once metLate)
      , testProperty "timers that have all passed are met in one turn" (once several)
      , testProperty "a deadline that has passed after five Timeouts waits 1 ms" (once stale)
      , testProperty "and so does the tick's" (once staleTick)
      , testProperty "what comes before the wait is seen" (once beforeWait)
      , testProperty "and what comes as it begins to wait" (once wakeRace)
      ]
  , testGroup "what is above"
      [ testProperty "its inputs are applied, and their outputs come after" (once reactions)
      , testProperty "a wake is one tick, and one during the tick is another" (once wakes)
      , testProperty "it is told nothing after the end" (once nothingAfter)
      ]
  , testGroup "sending"
      [ testProperty "32 in a turn" (once sends32)
      , testProperty "one, and then what came is looked at" (once sendsOne)
      , testProperty "one, even with something there from the start" (once sendsOneAnyway)
      , testProperty "with much unsent, it does not stop for the inbox" (once sendsOn)
      , testProperty "with more than 1024 unsent, no datagrams are taken in" (once takesNone)
      , testProperty "every error but two loses that datagram alone" everyErrno
      , testProperty "too large: the connection is told" (once tooLarge)
      , testProperty "blocked: held in order, one registration, no more calls" (once blocks)
      , testProperty "blocked again half way: paid for once, and held since the first time" (once blocksAgain)
      , testProperty "held for 100 ms on an idle connection, then let go" (once held100)
      , testProperty "256 are held, and the newest let go" (once held256)
      , testProperty "and within the budget for all" (once heldBudget)
      , testProperty "held for an address the peer has left: let go" (once movedAway)
      ]
  , testGroup "the end"
      [ testProperty "we close: the close alone, and then the hand-over" (once weClose)
      , testProperty "we close, blocked: it is tried, and the dispatcher told" (once weCloseBlocked)
      , testProperty "the peer closes: nothing is sent" (once peerCloses)
      , testProperty "both in one entry: the last is told" (once bothClose)
      , testProperty "timed out: the endpoint is told" (once timesOut)
      , testProperty "dropped half way: all is given back" (once dropped)
      , testProperty "killed at any point while the socket takes nothing: so it is" (once killedHolding)
      , testProperty "no kill comes between a step and its record" (once maskedSteps)
      ]
  , testGroup "the real connection"
      [ testProperty "a full inbox for ever: the handshake still ends at 10 s" (once fullForEver)
      , testProperty "an ACK after a long wait has its true round-trip time" (once trueRtt)
      , testProperty "refused at shutdown while the socket takes nothing" (once refusedBlocked)
      , testProperty "two owners' loops, with the system's clock" (once realLoops)
      ]
  ]

------------------------------------------------------------------------------
-- A world of the test's own
------------------------------------------------------------------------------

data Entry = Came ByteString | Fed Input
  deriving (Eq, Show)

data World = World
  { wDriver   :: Driver
  , wInbox    :: Inbox
  , wLoop     :: Loop
  , wNow      :: IORef Time
  , wAlarm    :: IORef (Maybe Time)
  , wEntries  :: IORef [(Time, Entry)]                       -- ^ newest first
  , wConn     :: IORef (Entry -> IO Sent)                    -- ^ what the connection answers
  , wAbove    :: IORef (Output -> IO (Maybe Reaction))
  , wTick     :: IORef (IO Reaction)
  , wHeard    :: IORef [(Time, Output)]                      -- ^ what is above was told
  , wCalls    :: IORef [ByteString]                          -- ^ given to the socket
  , wSocket   :: IORef (PathInfo -> ByteString -> IO SendResult)
  , wWritable :: IORef (Maybe (IO ()))                       -- ^ the registration that waits
  , wMask     :: IORef [MaskingState]                        -- ^ as it registered
  , wRegistered :: IORef (Int, Int)                          -- ^ how many were made, and cancelled
  }

aPath, elsewhere :: PathInfo
aPath = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)
elsewhere = aPath { pathRemote = Address (IPv4 0x7f000002) 50000 }

at :: Word64 -> Time
at ms = Time (ms * 1000000)

newWorld :: IO World
newWorld = newWorldWith (16 * 1024 * 1024) Nothing

-- | With a budget for what is held, and a core, if it is not to be made up.
newWorldWith :: Int -> Maybe Core -> IO World
newWorldWith forHeld real = do
  now <- newIORef (at 1000)
  alarm <- newIORef Nothing
  entries <- newIORef []
  conn <- newIORef (const (pure ([], [])))
  above <- newIORef (const (pure Nothing))
  tick <- newIORef (pure (Reaction [] Nothing))
  heard <- newIORef []
  calls <- newIORef []
  socket <- newIORef (\_ _ -> pure Gone)
  writable <- newIORef Nothing
  masks <- newIORef []
  registered <- newIORef (0, 0)
  held <- newBudget forHeld
  mailbox <- newMail
  counters <- newCounters
  let clock = Clock (readIORef now) (const (pure (Alarm (writeIORef alarm . Just) (writeIORef alarm Nothing))))
      udp = UdpSocket
        { recvOne = pure NothingNow
        , sendOne = \p bs -> modifyIORef calls (bs :) >> readIORef socket >>= \f -> f p bs
        , onReadable = const (pure (pure ()))
        , onWritable = \act -> do
            getMaskingState >>= \m -> modifyIORef masks (m :)
            writeIORef writable (Just act)
            modifyIORef registered (\(a, b) -> (a + 1, b))
            pure (writeIORef writable Nothing >> modifyIORef registered (\(a, b) -> (a, b + 1)))
        , kernelDrops = pure 0
        , closeUdp = pure ()
        , udpFacts = UdpFacts (pathLocal aPath) True 0 0 }
      driver = Driver udp clock held mailbox counters
      entry e t = modifyIORef entries ((t, e) :)
      madeUp = Core (\t _ bs -> entry (Came bs) t >> readIORef conn >>= \f -> f (Came bs))
                    (\t i -> entry (Fed i) t >> readIORef conn >>= \f -> f (Fed i))
      noted = case real of
        Nothing -> madeUp
        Just c -> Core (\t p bs -> entry (Came bs) t >> coreReceive c t p bs) (\t i -> entry (Fed i) t >> coreInput c t i)
  budget <- newBudget (64 * 1024 * 1024)
  box <- newInbox budget
  loop <- newLoop driver (ConnHandle 7) box aPath noted Above
    { aboveOutput = \t o -> modifyIORef heard ((t, o) :) >> readIORef above >>= \f -> f o
    , aboveTick = \_ -> join (readIORef tick) }
  pure (World driver box loop now alarm entries conn above tick heard calls socket writable masks registered)

put :: World -> ByteString -> IO ()
put w bs = void (putDatagram (wInbox w) aPath bs)

feedIt :: World -> Input -> IO ()
feedIt w = void . tell (wInbox w)

-- | What it did since the last time.
entriesOf :: World -> IO [(Time, Entry)]
entriesOf w = reverse <$> atomicModifyIORef' (wEntries w) (\es -> ([], es))

callsOf :: World -> IO [ByteString]
callsOf w = reverse <$> atomicModifyIORef' (wCalls w) (\cs -> ([], cs))

answers :: World -> (Entry -> Sent) -> IO ()
answers w f = writeIORef (wConn w) (pure . f)

counted :: World -> (Counters -> Gauge) -> IO Int
counted w f = readGauge (f (driverCounters (wDriver w)))

heldNow :: World -> IO Int
heldNow = budgetUsed . driverHeld . wDriver

told :: World -> IO [FromOwner]
told = takeMail . driverMail . wDriver

-- | Datagrams on the first path.
dgs :: [ByteString] -> [Outgoing]
dgs bss = [ Outgoing aPath bs [(ApplicationSpace, 1)] | bs <- bss ]

numbered :: Int -> [ByteString]
numbered n = map (BC.pack . show) [1 .. n]

blocked, free :: World -> IO ()
blocked w = writeIORef (wSocket w) (\_ _ -> pure WouldBlock)
free w = writeIORef (wSocket w) (\_ _ -> pure Gone)

-- | The socket takes data again, and says so to who waits.
unblock :: World -> IO ()
unblock w = free w >> atomicModifyIORef' (wWritable w) (\r -> (Nothing, r)) >>= mapM_ id

------------------------------------------------------------------------------
-- What comes
------------------------------------------------------------------------------

-- each entry takes a millisecond, by a clock that is read once a turn
theOrder :: Property
theOrder = ioProperty $ do
  w <- newWorld
  writeIORef (wConn w) $ \e -> modifyIORef (wNow w) (`addDuration` milliseconds 1) >> pure ([], [Deadline (at (if e == Fed Timeout then 5000 else 1000))])
  mapM_ (put w) (numbered 33)
  mapM_ (feedIt w) [Probe 1, Probe 2]
  one <- turn (wLoop w)
  first <- entriesOf w
  answers w (const ([], []))
  writeIORef (wNow w) (at 2000)
  two <- turn (wLoop w)
  second <- entriesOf w
  pure $ conjoin
    [ one === Again
    , first === [ (at 1000, e) | e <- map (Fed . Probe) [1, 2] ++ map Came (numbered 32) ++ [Fed Timeout] ]
    , two === Idle, second === [(at 2000, Came "33")] ]

passesDuring :: Property
passesDuring = ioProperty $ do
  w <- newWorld
  writeIORef (wConn w) $ \case
    Came "32" -> writeIORef (wNow w) (at 1050) >> pure ([], [Deadline (at 1010)])
    Fed Timeout -> pure ([], [Deadline (at 5000)])
    _ -> pure ([], [Deadline (at 1010)])
  mapM_ (put w) (numbered 32)
  one <- turn (wLoop w)
  first <- entriesOf w
  waits <- arm (wLoop w)
  alarm <- readIORef (wAlarm w)
  _ <- turn (wLoop w)
  second <- entriesOf w
  late <- counted w cTimeoutsLate
  pure $ conjoin
    [ one === Idle, map snd first === map Came (numbered 32), waits === True, alarm === Just (at 1010)
    , second === [(at 1050, Fed Timeout)], late === 1 ]

lastDeadline :: Property
lastDeadline = ioProperty $ do
  w <- newWorld
  answers w $ \case
    Fed (Probe 1) -> ([], [Deadline (at 1500), Deadline (at 1200)])
    Fed (Probe 2) -> ([], [Deadline (at 1300)])
    _ -> ([], [])
  let after' i = do
        writeIORef (wAlarm w) Nothing
        feedIt w i
        _ <- turn (wLoop w)
        waits <- arm (wLoop w)
        (,) waits <$> readIORef (wAlarm w)
  got <- mapM (after' . Probe) [1, 2, 3]
  writeIORef (wNow w) (at 9000)
  _ <- entriesOf w
  _ <- turn (wLoop w)
  quiet <- entriesOf w
  pure (got === [(True, Just (at 1200)), (True, Just (at 1300)), (True, Nothing)] .&&. quiet === [])

metLate :: Property
metLate = ioProperty $ do
  w <- newWorld
  answers w (const ([], [Deadline (at 9000)]))
  begin (wLoop w) (at 1000) ([], [Deadline (at 1100)])
  writeIORef (wNow w) (at 1102)
  _ <- turn (wLoop w)
  inTime <- counted w cTimeoutsLate
  writeIORef (wNow w) (addDuration (at 9002) (Duration 1))
  _ <- turn (wLoop w)
  late <- counted w cTimeoutsLate
  met <- counted w cTimeouts
  pure ((inTime, late, met) === (0, 1, 2))

-- | As when a loss is found late, and the PTO has passed too.
several :: Property
several = ioProperty $ do
  w <- newWorld
  left <- newIORef (4 :: Int)
  writeIORef (wConn w) $ \case
    Fed Timeout -> atomicModifyIORef' left (\n -> (n - 1, ([], [Deadline (at (if n > 0 then 1000 else 1500))])))
    _ -> pure ([], [Deadline (at 999)])
  put w "x"
  _ <- turn (wLoop w)
  _ <- arm (wLoop w)
  alarm <- readIORef (wAlarm w)
  _ <- turn (wLoop w)
  es <- entriesOf w
  n <- counted w cStaleDeadline
  met <- counted w cTimeouts
  pure ((alarm, map snd es, n, met) === (Just (at 1500), Came "x" : replicate 5 (Fed Timeout), 0, 1))

stale :: Property
stale = ioProperty $ do
  w <- newWorld
  answers w $ \case
    Fed Timeout -> ([], [Deadline (at 1000)])
    _ -> ([], [Deadline (at 999)])
  put w "x"
  one <- turn (wLoop w)
  _ <- arm (wLoop w)
  alarm <- readIORef (wAlarm w)
  _ <- turn (wLoop w)
  es <- entriesOf w
  writeIORef (wNow w) (at 1001)
  _ <- turn (wLoop w)
  next <- entriesOf w
  n <- counted w cStaleDeadline
  pure $ conjoin [ one === Idle, alarm === Just (at 1001), map snd es === Came "x" : replicate 5 (Fed Timeout)
                 , next === replicate 5 (at 1001, Fed Timeout), n === 2 ]

staleTick :: Property
staleTick = ioProperty $ do
  w <- newWorld
  ticks <- newIORef (0 :: Int)
  writeIORef (wTick w) (modifyIORef ticks (+ 1) >> pure (Reaction [] (Just (at 1000))))
  wakeAbove (wLoop w)
  one <- turn (wLoop w)
  two <- turn (wLoop w)
  n <- readIORef ticks
  _ <- arm (wLoop w)
  alarm <- readIORef (wAlarm w)
  writeIORef (wNow w) (at 1001)
  _ <- turn (wLoop w)
  n' <- readIORef ticks
  c <- counted w cStaleDeadline
  pure $ conjoin [ (one, two) === (Idle, Idle), (n, n') === (1, 2), alarm === Just (at 1001), c === 2 ]

beforeWait :: Property
beforeWait = ioProperty $ do
  w <- newWorld
  let full = isJust <$> tryReadMVar (inboxWake (wInbox w))
      try' act = do
        _ <- turn (wLoop w)
        () <- act
        waits <- arm (wLoop w)
        (,) waits <$> full
  before <- mapM try' [pure (), put w "x", feedIt w (Probe 1), wakeAbove (wLoop w)]
  _ <- turn (wLoop w)
  -- and after it has looked, the MVar is full, so the wait ends at once
  after' <- forM [put w "x", feedIt w (Probe 1), wakeAbove (wLoop w)] $ \act -> do
    _ <- turn (wLoop w)
    waits <- arm (wLoop w)
    act
    (,) waits <$> full
  pure (before === [(True, False), (False, False), (False, False), (False, False)] .&&. after' === replicate 3 (True, True))

------------------------------------------------------------------------------
-- What is above
------------------------------------------------------------------------------

reactions :: Property
reactions = ioProperty $ do
  w <- newWorld
  let s = StreamId 0
  answers w $ \case
    Came _ -> (dgs ["1"], [StreamOpened s, StreamData s "hello" True, Deadline (at 5000), ToEndpoint HandshakeCompleted])
    Fed (StreamConsumed _ _) -> (dgs ["2"], [StreamAcknowledged s 1, Deadline (at 1400)])
    Fed (Probe _) -> (dgs ["3"], [StreamAcknowledged s 2, Deadline (at 1300)])
    _ -> ([], [])
  writeIORef (wAbove w) $ \case
    StreamOpened _ -> pure (Just (Reaction [StreamConsumed s 5, Probe 1] (Just (at 1200))))
    _ -> pure Nothing
  put w "x"
  _ <- turn (wLoop w)
  es <- entriesOf w
  heard <- reverse <$> readIORef (wHeard w)
  sent <- callsOf w
  mailed <- told w
  _ <- arm (wLoop w)
  alarm <- readIORef (wAlarm w)
  -- a reaction to what comes later can take the deadline away
  writeIORef (wAbove w) (const (pure (Just (Reaction [] Nothing))))
  put w "y"
  _ <- turn (wLoop w)
  _ <- arm (wLoop w)
  alarm' <- readIORef (wAlarm w)
  pure $ conjoin
    [ map snd es === [Came "x", Fed (StreamConsumed s 5), Fed (Probe 1)]
    , heard === [ (at 1000, o) | o <- [StreamOpened s, StreamData s "hello" True, ToEndpoint HandshakeCompleted, StreamAcknowledged s 1, StreamAcknowledged s 2] ]
    , sent === ["1", "2", "3"], mailed === [FromConnection (ConnHandle 7) HandshakeCompleted]
    , alarm === Just (at 1200), alarm' === Just (at 5000) ]

wakes :: Property
wakes = ioProperty $ do
  w <- newWorld
  ticks <- newIORef (0 :: Int)
  writeIORef (wTick w) $ do
    n <- atomicModifyIORef' ticks (\n -> (n + 1, n + 1))
    when (n == 1) (wakeAbove (wLoop w))
    pure (Reaction [Probe (fromIntegral n)] (Just (at 1500)))
  wakeAbove (wLoop w)
  wakeAbove (wLoop w)
  one <- turn (wLoop w)
  n1 <- readIORef ticks
  two <- turn (wLoop w)
  n2 <- readIORef ticks
  three <- turn (wLoop w)
  n3 <- readIORef ticks
  _ <- arm (wLoop w)
  alarm <- readIORef (wAlarm w)
  writeIORef (wNow w) (at 1500)
  _ <- turn (wLoop w)
  n4 <- readIORef ticks
  es <- entriesOf w
  pure $ conjoin [ [one, two, three] === [Again, Idle, Idle], [n1, n2, n3, n4] === [1, 2, 2, 3], alarm === Just (at 1500)
                 , map snd es === map (Fed . Probe) [1, 2, 3] ]

nothingAfter :: Property
nothingAfter = ioProperty $ do
  w <- newWorld
  answers w $ \case
    Came "2" -> ([], [StreamOpened (StreamId 0), Closed IdleTimeout, StreamOpened (StreamId 4), ToEndpoint ConnClosed])
    _ -> ([], [Deadline (at 1000)])
  -- what it wants of a connection that has ended is not done
  writeIORef (wAbove w) (const (pure (Just (Reaction [Probe 9] Nothing))))
  writeIORef (wTick w) (fail "a tick after the end")
  wakeAbove (wLoop w)
  mapM_ (put w) ["2", "3"]
  over <- turn (wLoop w)
  es <- entriesOf w
  heard <- reverse <$> readIORef (wHeard w)
  mailed <- told w
  used <- closeInbox (wInbox w)
  pure $ conjoin [ over === Over, map snd es === [Came "2"], map snd heard === [StreamOpened (StreamId 0), Closed IdleTimeout]
                 , mailed === [FromConnection (ConnHandle 7) ConnClosed], used === 0 ]

------------------------------------------------------------------------------
-- Sending
------------------------------------------------------------------------------

sends32 :: Property
sends32 = ioProperty $ do
  w <- newWorld
  begin (wLoop w) (at 1000) (dgs (numbered 70), [])
  turns <- replicateM 4 ((,) <$> turn (wLoop w) <*> callsOf w)
  n <- counted w cSent
  pure $ conjoin [ map fst turns === [Again, Again, Idle, Idle], map (length . snd) turns === [32, 32, 6, 0]
                 , concatMap snd turns === numbered 70, n === 70 ]

sendsOne :: Property
sendsOne = ioProperty $ do
  w <- newWorld
  writeIORef (wSocket w) (\_ bs -> when (bs == "1") (put w "ack") >> pure Gone)
  begin (wLoop w) (at 1000) (dgs (numbered 5), [])
  one <- turn (wLoop w)
  first <- callsOf w
  two <- turn (wLoop w)
  second <- callsOf w
  pure ((one, first) === (Again, ["1"]) .&&. (two, second) === (Idle, ["2", "3", "4", "5"]))

sendsOneAnyway :: Property
sendsOneAnyway = ioProperty $ do
  w <- newWorld
  answers w (\e -> (dgs [ "answer" | e == Came "0" ], []))
  put w "0"
  replicateM_ 32 (put w "x")
  next <- turn (wLoop w)
  calls <- callsOf w
  pure ((next, calls) === (Again, ["answer"]))

-- a client that sends without pause, each datagram answered
sendsOn :: Property
sendsOn = ioProperty $ do
  w <- newWorld
  answers w (\_ -> (dgs ["answer"], []))
  forM_ [1 .. 200 :: Int] $ \_ -> replicateM_ 40 (put w "x") >> turn (wLoop w)
  came <- length <$> entriesOf w
  sent <- length <$> callsOf w
  pure (counterexample (show (came, sent)) (came >= 32 * 200 .&&. came - sent <= 64))

takesNone :: Property
takesNone = ioProperty $ do
  w <- newWorld
  begin (wLoop w) (at 1000) (dgs (numbered (1024 + 32)), [])
  put w "x"
  feedIt w (Probe 1)
  one <- turn (wLoop w)
  first <- entriesOf w
  two <- turn (wLoop w)
  second <- entriesOf w
  pure $ conjoin [ (one, two) === (Again, Again), map snd first === [Fed (Probe 1)], map snd second === [Came "x"] ]

everyErrno :: Property
everyErrno = forAll (choose (1, 133)) $ \n -> ioProperty $ do
  w <- newWorld
  writeIORef (wSocket w) (\_ bs -> pure (if bs == "2" then SendFailed (Errno (fromIntegral n)) else Gone))
  begin (wLoop w) (at 1000) (dgs (numbered 3), [])
  one <- turn (wLoop w)
  calls <- callsOf w
  es <- entriesOf w
  sent <- counted w cSent
  errnos <- readIORef (cSendErrnos (driverCounters (wDriver w)))
  pure $ conjoin [ one === Idle, calls === numbered 3, es === [], sent === 2, errnos === IntMap.singleton n 1 ]

tooLarge :: Property
tooLarge = ioProperty $ do
  w <- newWorld
  writeIORef (wSocket w) (\_ bs -> pure (if B.length bs > 1200 then TooLarge else Gone))
  answers w $ \case
    Fed (C.SendFailed {}) -> (dgs ["again"], [])
    _ -> ([], [])
  let packets = [(HandshakeSpace, 3), (ApplicationSpace, 4)]
  begin (wLoop w) (at 1000) ([Outgoing elsewhere (B.replicate 1400 0) packets, Outgoing aPath "next" []], [])
  one <- turn (wLoop w)
  calls <- callsOf w
  es <- entriesOf w
  n <- counted w cTooLarge
  pure $ conjoin [ one === Idle, map B.length calls === [1400, 4, 5]
                 , es === [(at 1000, Fed (C.SendFailed elsewhere packets 1400))], n === 1 ]

blocks :: Property
blocks = ioProperty $ do
  w <- newWorld
  writeIORef (wSocket w) (\_ bs -> pure (if bs == "2" then WouldBlock else Gone))
  answers w (\_ -> (dgs ["4"], []))
  begin (wLoop w) (at 1000) (dgs (numbered 3), [])
  one <- turn (wLoop w)
  first <- callsOf w
  held <- heldNow w
  put w "x"
  two <- turn (wLoop w)
  second <- callsOf w
  held' <- heldNow w
  waits <- arm (wLoop w)
  registered <- readIORef (wRegistered w)
  unblock w
  up <- isJust <$> tryReadMVar (inboxWake (wInbox w))
  seen <- arm (wLoop w)
  three <- turn (wLoop w)
  third <- callsOf w
  held'' <- heldNow w
  _ <- arm (wLoop w)
  _ <- turn (wLoop w)
  -- it can block again, and is registered again
  blocked w
  put w "y"
  _ <- turn (wLoop w)
  _ <- callsOf w
  put w "z"
  _ <- turn (wLoop w)
  fourth <- callsOf w
  registered' <- readIORef (wRegistered w)
  counts <- mapM (counted w) [cBlocked, cUnblocked, cLetGo, cSent]
  pure $ conjoin
    [ (one, first, held) === (Idle, ["1", "2"], 2 * 257), (two, second, held') === (Idle, [], 3 * 257)
    , waits === True, registered === (1, 0), (up, seen) === (True, False)
    , (three, third, held'') === (Idle, ["2", "3", "4"], 0), registered' === (2, 0), fourth === [], counts === [2, 1, 0, 4] ]

blocksAgain :: Property
blocksAgain = ioProperty $ do
  w <- newWorld
  blocked w
  begin (wLoop w) (at 1000) (dgs (numbered 3), [])
  _ <- turn (wLoop w)
  writeIORef (wNow w) (at 1040)
  unblock w
  writeIORef (wSocket w) (\_ bs -> pure (if bs == "2" then WouldBlock else Gone))
  _ <- turn (wLoop w)
  held <- heldNow w
  _ <- arm (wLoop w)
  alarm <- readIORef (wAlarm w)
  unblock w
  _ <- turn (wLoop w)
  end <- heldNow w
  calls <- callsOf w
  pure ((held, alarm, end) === (2 * 257, Just (at 1100), 0) .&&. calls === ["1", "1", "2", "2", "3"])

held100 :: Property
held100 = ioProperty $ do
  w <- newWorld
  blocked w
  answers w (\_ -> (dgs ["later"], []))
  begin (wLoop w) (at 1000) (dgs ["1", "2"], [])
  _ <- turn (wLoop w)
  writeIORef (wNow w) (at 1040)
  put w "x"
  _ <- turn (wLoop w)
  _ <- arm (wLoop w)
  alarm <- readIORef (wAlarm w)
  _ <- callsOf w
  writeIORef (wNow w) (addDuration (at 1099) (Duration 999999))
  _ <- turn (wLoop w)
  still <- heldNow w
  writeIORef (wNow w) (at 1100)
  one <- turn (wLoop w)
  left <- heldNow w
  gone <- counted w cLetGo
  waits <- arm (wLoop w)
  alarm' <- readIORef (wAlarm w)
  -- the socket is free just as the last has waited too long: it is not sent
  writeIORef (wNow w) (at 1140)
  unblock w
  _ <- turn (wLoop w)
  calls <- callsOf w
  end <- heldNow w
  pure $ conjoin
    [ alarm === Just (at 1100), still === 2 * 257 + 261, (one, left, gone) === (Idle, 261, 2)
    , (waits, alarm') === (True, Just (at 1140)), calls === [], end === 0 ]

held256 :: Property
held256 = ioProperty $ do
  w <- newWorld
  blocked w
  answers w (\_ -> (dgs ["newer"], []))
  begin (wLoop w) (at 1000) (dgs (numbered 255), [])
  _ <- turn (wLoop w)
  replicateM_ 2 (put w "x")
  _ <- turn (wLoop w)
  begin (wLoop w) (at 1000) (dgs ["newest"], [])
  gone <- counted w cLetGo
  _ <- callsOf w
  unblock w
  sent <- concat <$> replicateM 9 (turn (wLoop w) >> callsOf w)
  -- and what blocks with more than that queued keeps as many
  w' <- newWorld
  blocked w'
  begin (wLoop w') (at 1000) (dgs (numbered 300), [])
  _ <- turn (wLoop w')
  gone' <- counted w' cLetGo
  held <- heldNow w'
  pure $ conjoin [ gone === 2, sent === numbered 255 ++ ["newer"], gone' === 44
                 , held === sum (map datagramCost (numbered 256)) ]

heldBudget :: Property
heldBudget = ioProperty $ do
  w <- newWorldWith (3 * 257) Nothing
  blocked w
  begin (wLoop w) (at 1000) (dgs (numbered 5), [])
  _ <- turn (wLoop w)
  held <- heldNow w
  gone <- counted w cLetGo
  _ <- callsOf w
  unblock w
  _ <- turn (wLoop w)
  sent <- callsOf w
  end <- heldNow w
  pure ((held, gone, sent, end) === (3 * 257, 2, ["1", "2", "3"], 0))

movedAway :: Property
movedAway = ioProperty $ do
  w <- newWorld
  blocked w
  let third = aPath { pathRemote = Address (IPv4 0x7f000003) 1 }
  begin (wLoop w) (at 1000) (dgs ["old"] ++ [Outgoing third "third" []], [])
  _ <- turn (wLoop w)
  -- the same entry's own to the old address, a PATH_CHALLENGE, stays
  answers w (\_ -> (dgs ["challenge"] ++ [Outgoing elsewhere "new" []], [PathActive elsewhere]))
  put w "x"
  _ <- turn (wLoop w)
  answers w (\_ -> ([], [PathActive elsewhere]))
  put w "x"
  _ <- turn (wLoop w)
  gone <- counted w cLetGo
  _ <- callsOf w
  unblock w
  _ <- turn (wLoop w)
  sent <- callsOf w
  -- what is not held goes out as it is
  begin (wLoop w) (at 1000) ([Outgoing elsewhere "last" []], [])
  begin (wLoop w) (at 1000) ([], [PathActive aPath])
  _ <- turn (wLoop w)
  sent' <- callsOf w
  used <- heldNow w
  pure ((gone, sent, sent', used) === (1, ["third", "challenge", "new"], ["last"], 0))

------------------------------------------------------------------------------
-- The end
------------------------------------------------------------------------------

why :: CloseReason
why = ClosedByUs (ApplicationCode 0x100) "bye"

handOver :: EndpointEvent
handOver = ConnClosing (at 1300) aPath 1000 "the close"

closing :: Sent
closing = ([Outgoing aPath "the close" []], [ClosingUntil (at 1300) why, ToEndpoint (RetireId (ConnectionId "i")), ToEndpoint handOver])

weClose :: Property
weClose = ioProperty $ do
  w <- newWorld
  blocked w
  begin (wLoop w) (at 1000) (dgs ["1", "2"], [])
  _ <- turn (wLoop w)
  unblock w
  _ <- callsOf w
  -- not told before it has been given to the socket
  early <- newIORef []
  writeIORef (wSocket w) (\_ _ -> told w >>= writeIORef early >> pure Gone)
  answers w (\e -> if e == Fed (Shutdown 1 "") then closing else ([], []))
  feedIt w (Shutdown 1 "")
  mapM_ (put w) ["x", "y"]
  over <- turn (wLoop w)
  calls <- callsOf w
  before <- readIORef early
  mailed <- told w
  es <- entriesOf w
  heard <- readIORef (wHeard w)
  held <- heldNow w
  let handle = FromConnection (ConnHandle 7)
  pure $ conjoin
    [ over === Over, calls === ["the close"], before === [handle (RetireId (ConnectionId "i"))], mailed === [handle handOver]
    , map snd es === [Fed (Shutdown 1 "")], map snd heard === [ClosingUntil (at 1300) why], held === 0 ]

weCloseBlocked :: Property
weCloseBlocked = ioProperty $ do
  w <- newWorld
  blocked w
  begin (wLoop w) (at 1000) (dgs ["1"], [])
  _ <- turn (wLoop w)
  _ <- callsOf w
  answers w (const closing)
  feedIt w (Shutdown 1 "")
  over <- turn (wLoop w)
  calls <- callsOf w
  mailed <- told w
  held <- heldNow w
  dropHeld (wLoop w)
  registered <- readIORef (wRegistered w)
  pure $ conjoin
    [ over === Over, calls === ["the close"], held === 0, registered === (1, 1)
    , drop 1 mailed === [FromConnection (ConnHandle 7) handOver, CloseUnsent (ConnHandle 7)] ]

peerCloses :: Property
peerCloses = ioProperty $ do
  w <- newWorld
  let r = ClosedByPeer (ApplicationCode 0) ""
  begin (wLoop w) (at 1000) (dgs ["1", "2"], [])
  answers w (const ([], [DrainingUntil (at 1300) r, ToEndpoint (ConnDraining (at 1300))]))
  put w "x"
  over <- turn (wLoop w)
  calls <- callsOf w
  mailed <- told w
  pure $ conjoin [ over === Over, calls === [], mailed === [FromConnection (ConnHandle 7) (ConnDraining (at 1300))] ]

bothClose :: Property
bothClose = ioProperty $ do
  w <- newWorld
  answers w (const ([], snd closing ++ [DrainingUntil (at 1300) why, ToEndpoint (ConnDraining (at 1300)), ToEndpoint HandshakeCompleted]))
  put w "x"
  _ <- turn (wLoop w)
  mailed <- told w
  heard <- readIORef (wHeard w)
  pure $ conjoin [ drop 1 mailed === [FromConnection (ConnHandle 7) (ConnDraining (at 1300))]
                 , map snd heard === [ClosingUntil (at 1300) why] ]

timesOut :: Property
timesOut = ioProperty $ do
  w <- newWorld
  begin (wLoop w) (at 1000) ([], [Deadline (at 1000)])
  answers w (const ([], [Closed IdleTimeout, ToEndpoint ConnClosed]))
  done <- timeout 10000000 (runLoop (wLoop w))
  mailed <- told w
  heard <- readIORef (wHeard w)
  pure $ conjoin [ done === Just (), mailed === [FromConnection (ConnHandle 7) ConnClosed], map snd heard === [Closed IdleTimeout] ]

dropped :: Property
dropped = ioProperty $ do
  w <- newWorld
  blocked w
  begin (wLoop w) (at 1000) (dgs (numbered 9), [])
  _ <- turn (wLoop w)
  _ <- arm (wLoop w)
  dropHeld (wLoop w)
  dropHeld (wLoop w)
  held <- heldNow w
  alarm <- readIORef (wAlarm w)
  registered <- readIORef (wRegistered w)
  pure ((held, alarm, registered) === (0, Nothing, (1, 1)))

------------------------------------------------------------------------------
-- The real connection
------------------------------------------------------------------------------

settings :: ConnSettings
settings = defaultConnSettings { csInitialRtt = milliseconds 100 }

-- | A server's connection and its first output, and a client's. The
-- client's first datagram has been given to neither.
pair :: Time -> IO ((Shell, Sent), (Shell, Sent))
pair now = do
  cert <- B.readFile "test/data/ec.pem"
  key <- B.readFile "test/data/ec.key"
  let config c = either (fail . show) pure =<< newShellConfig c settings
      odcid = ConnectionId (B.replicate 8 0x22)
      scid = ConnectionId (B.replicate 8 0x33)
  sc <- config (defaultConfigSettings T.Server) { csCertificate = Just (cert, key) }
  cc <- config (defaultConfigSettings T.Client)
  client <- either fail pure =<< newClient cc now (ClientStart (flipped aPath) odcid scid "localhost" False B.empty)
  server <- newServer sc now NewConn
    { ncPath = aPath, ncOurId = (ConnectionId (B.replicate 8 0x11), ResetToken (B.replicate 16 0x55)), ncOriginalDcid = odcid
    , ncRetryScid = Nothing, ncClientScid = scid, ncValidated = False, ncSpin = False, ncEntropy = B.empty }
  pure (server, client)

flipped :: PathInfo -> PathInfo
flipped p = PathInfo (pathRemote p) (pathLocal p)

-- | A world over the server's real connection, begun, with the client,
-- which has sent its first datagram.
realWorld :: IO (World, Shell, Shell)
realWorld = do
  ((server, first), (client, hello)) <- pair (at 1000)
  w <- newWorldWith (16 * 1024 * 1024) (Just (shellCore server))
  begin (wLoop w) (at 1000) first
  mapM_ (put w . outOctets) (fst hello)
  pure (w, server, client)

-- The loop in a thread of its own, with a clock that stands: only the wake
-- can end its wait.
wakeRace :: Property
wakeRace = ioProperty $ do
  w <- newWorld
  ticked <- newEmptyMVar
  writeIORef (wTick w) (putMVar ticked () >> pure (Reaction [] Nothing))
  answers w (\e -> if e == Fed (Shutdown 1 "") then closing else ([], []))
  ended <- newEmptyMVar
  _ <- forkIO (runLoop (wLoop w) >> putMVar ended ())
  let go :: Int -> IO (Maybe Int)
      go n | n >= 20000 = pure Nothing
           | otherwise = wakeAbove (wLoop w) >> timeout 10000000 (takeMVar ticked) >>= maybe (pure (Just n)) (\_ -> go (n + 1))
  lost <- go 0
  feedIt w (Shutdown 1 "")
  end <- timeout 10000000 (takeMVar ended)
  pure (lost === Nothing .&&. end === Just ())

-- The budget has room for three: so there are kills while room is taken,
-- found wanting and given back too.
killedHolding :: Property
killedHolding = ioProperty $ do
  left <- forM [1 .. 100 :: Int] $ \_ -> do
    w <- newWorldWith (3 * 257) Nothing
    blocked w
    begin (wLoop w) (at 1000) (dgs ["0"], [])
    _ <- turn (wLoop w)
    ended <- newEmptyMVar
    owner <- mask_ $ forkIOWithUnmask $ \unmask ->
      try (unmask (forever (begin (wLoop w) (at 1000) (dgs ["1"], [])))) >>= putMVar ended
    yield
    killThread owner
    _ <- takeMVar ended :: IO (Either AsyncException ())
    dropHeld (wLoop w)
    heldNow w
  pure (filter (/= 0) left === [])

maskedSteps :: Property
maskedSteps = ioProperty $ do
  w <- newWorld
  states <- newIORef []
  blocked w
  begin (wLoop w) (at 1000) (dgs ["1"], [])
  _ <- turn (wLoop w)
  registering <- readIORef (wMask w)
  -- one more while it is blocked, which notes the state as it is looked at
  let peeks = unsafePerformIO $ do
        getMaskingState >>= \m -> modifyIORef states (m :)
        pure (Outgoing aPath "2" [])
  begin (wLoop w) (at 1000) ([peeks], [])
  queueing <- readIORef states
  writeIORef states []
  writeIORef (wSocket w) (\_ _ -> getMaskingState >>= \m -> modifyIORef states (m :) >> pure Gone)
  answers w (const closing)
  feedIt w (Shutdown 1 "")
  before <- handedOver (wLoop w)
  -- the connection has ended, and its close has not gone yet
  writeIORef (wAbove w) (\_ -> handedOver (wLoop w) >>= \b -> modifyIORef' (wNow w) (if b then const (at 1) else id) >> pure Nothing)
  next <- turn (wLoop w)
  during <- readIORef (wNow w)
  after' <- handedOver (wLoop w)
  finishing <- readIORef states
  pure $ conjoin
    [ registering === [MaskedInterruptible], queueing === [MaskedInterruptible], finishing === [MaskedInterruptible]
    , next === Over, (before, during, after') === (False, at 1000, True) ]

fullForEver :: Property
fullForEver = ioProperty $ do
  (w, server, client) <- realWorld
  let go :: Int -> IO (Int, Next)
      go n = do
        replicateM_ 256 (put w (B.cons 0x40 (B.replicate 40 0xee)))
        r <- turn (wLoop w)
        if r == Over || n >= 20000 then pure (n, r) else do
          modifyIORef (wNow w) (`addDuration` milliseconds 1)
          go (n + 1)
  (n, r) <- go 0
  heard <- readIORef (wHeard w)
  sent <- counted w cSent
  mailed <- told w
  closeShell server
  closeShell client
  pure $ conjoin
    [ (n, r) === (10000, Over), [ e | (_, Closed e) <- heard ] === [HandshakeTimeout]
    , counterexample ("sent " ++ show sent) (sent >= 2), last mailed === FromConnection (ConnHandle 7) ConnClosed ]

-- | Datagrams go both ways, a millisecond each, until nothing is said.
exchange :: World -> Shell -> IO ()
exchange w client = go (60 :: Int)
  where
    go 0 = pure ()
    go n = do
      _ <- turn (wLoop w)
      out <- callsOf w
      now <- atomicModifyIORef' (wNow w) (\t -> (addDuration t (milliseconds 1), addDuration t (milliseconds 1)))
      back <- concat <$> forM out (fmap fst . receive client now (flipped aPath))
      late <- if null out then fst <$> input client now Timeout else pure []
      mapM_ (put w . outOctets) (back ++ late)
      go (n - 1)

trueRtt :: Property
trueRtt = ioProperty $ do
  (w, server, client) <- realWorld
  exchange w client
  -- a PING; its ACK comes 300 ms later, having found the owner waiting
  feedIt w (Probe 1)
  _ <- turn (wLoop w)
  out <- callsOf w
  sentAt <- readIORef (wNow w)
  waits <- arm (wLoop w)
  acks <- concat <$> forM out (fmap fst . receive client sentAt (flipped aPath))
  acks' <- if null acks then fst <$> input client (addDuration sentAt (milliseconds 30)) Timeout else pure acks
  writeIORef (wNow w) (addDuration sentAt (milliseconds 300))
  mapM_ (put w . outOctets) acks'
  _ <- turn (wLoop w)
  rtt <- latestRtt . connRecovery <$> shellConn server
  heard <- readIORef (wHeard w)
  closeShell server
  closeShell client
  pure $ conjoin [ waits === True, counterexample "acknowledged" (ProbeAcked 1 `elem` map snd heard)
                 , rtt === milliseconds 300 ]

refusedBlocked :: Property
refusedBlocked = ioProperty $ do
  (w, server, client) <- realWorld
  blocked w
  one <- turn (wLoop w)
  held <- heldNow w
  feedIt w RefuseHandshake
  tries <- callsOf w
  over <- turn (wLoop w)
  calls <- callsOf w
  mailed <- told w
  left <- heldNow w
  dropHeld (wLoop w)
  closeShell server
  closeShell client
  pure $ conjoin
    [ (one, length tries, over, length calls, left) === (Idle, 1, Over, 1, 0), counterexample "held" (held > 0)
    , case reverse mailed of
        CloseUnsent _ : FromConnection _ (ConnClosing _ _ _ octets) : _ -> [octets] === calls
        _ -> counterexample (show mailed) False ]

-- | A client's and a server's loop, each in its thread, each other's
-- socket putting what is sent in the other's inbox.
realLoops :: Property
realLoops = ioProperty $ withTimerQueue $ \queue -> do
  let clock = systemClock queue
  now <- readClock clock
  ((server, firstS), (client, firstC)) <- pair now
  budget <- newBudget 10000000
  held <- newBudget 10000000
  boxS <- newInbox budget
  boxC <- newInbox budget
  mails <- newMail
  mailc <- newMail
  counters <- newCounters
  acked <- newEmptyMVar
  let into box = UdpSocket
        { recvOne = pure NothingNow, sendOne = \p bs -> Gone <$ putDatagram box (flipped p) bs
        , onReadable = const (pure (pure ())), onWritable = const (pure (pure ())), kernelDrops = pure 0, closeUdp = pure ()
        , udpFacts = UdpFacts (pathLocal aPath) True 0 0 }
      driver box m = Driver (into box) clock held m counters
      heard = \case
        ProbeAcked n -> Nothing <$ putMVar acked n
        _ -> pure Nothing
      quiet = Above (\_ _ -> pure Nothing) (\_ -> pure (Reaction [Probe 5] Nothing))
  s <- newLoop (driver boxC mails) (ConnHandle 1) boxS aPath (shellCore server) quiet { aboveOutput = const heard }
  c <- newLoop (driver boxS mailc) (ConnHandle 2) boxC (flipped aPath) (shellCore client) quiet
  begin s now firstS
  begin c now firstC
  doneS <- newEmptyMVar
  doneC <- newEmptyMVar
  _ <- forkIO (runLoop s >> dropHeld s >> putMVar doneS ())
  _ <- forkIO (runLoop c >> dropHeld c >> putMVar doneC ())
  -- the owner waits: woken from another thread, it has its tick
  threadDelay 100000
  wakeAbove s
  n <- timeout 20000000 (takeMVar acked)
  _ <- tell boxS (Shutdown 0x100 "bye")
  ended <- timeout 20000000 (takeMVar doneS >> takeMVar doneC)
  _ <- closeInbox boxS
  _ <- closeInbox boxC
  used <- budgetUsed budget
  mailedS <- takeMail mails
  mailedC <- takeMail mailc
  closeShell server
  closeShell client
  pure $ conjoin
    [ n === Just 5, ended === Just (), used === 0
    , [ () | FromConnection _ (ConnClosing {}) <- mailedS ] === [()], [ () | FromConnection _ (ConnDraining _) <- mailedC ] === [()] ]
