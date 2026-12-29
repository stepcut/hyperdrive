{-# LANGUAGE OverloadedStrings #-}
-- | The QUIC owners' inboxes, their budget, and the clock (docs/quic-design.md,
-- step 6, part 6d-i).
module InboxTests (inboxTests) where

import Control.Concurrent
import Control.Monad
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.IORef
import Data.Maybe (isJust)
import Data.Word (Word64)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Time
import Hyperdrive.Server.QUIC.Clock
import Hyperdrive.Server.QUIC.Counters
import Hyperdrive.Server.QUIC.Inbox
import Hyperdrive.Server.TimerQueue (withTimerQueue)
import System.Timeout (timeout)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

inboxTests :: TestTree
inboxTests = testGroup "inbox"
  [ testProperty "datagrams come out in order, and their cost goes back" (once inOrder)
  , testProperty "the 257th datagram is dropped, and what the endpoint says is not" (once bounded)
  , testProperty "the budget is a hard limit" (once hardLimit)
  , testProperty "but an empty inbox still gets a datagram" (once emptyOnes)
  , testProperty "over half the budget, each has its share, and 16 datagrams at least" (once shares)
  , testProperty "a datagram put between the steps of a closing" (once putWhileClosing)
  , testProperty "a closing between the steps of a put" (once closeWhilePutting)
  , testProperty "one stateless reset is enough" (once oneReset)
  , testProperty "many threads: every datagram is accounted for" (withMaxSuccess 20 manyThreads)
  , testProperty "the dispatcher's mail comes in order and wakes it" (once mail)
  , testGroup "clock"
      [ testProperty "a later deadline costs nothing, an earlier one moves the timer" (once movedEarlier)
      , testProperty "a timer that has fired is made anew" (once madeAnew)
      , testProperty "rounded up to 1 ms, and an hour at most" (once rounded)
      , testProperty "stopped, it does not go off" (once stopped)
      , testProperty "the system's: never early, and moved" (once systems)
      , testProperty "stopped just as it fires, and set again" (once stopsLate)
      ]
  ]

aPath :: PathInfo
aPath = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)

octets :: [Datagram] -> [ByteString]
octets ds = [ bs | Datagram _ bs <- ds ]

woken :: MVar () -> IO Bool
woken = fmap isJust . tryTakeMVar

inOrder :: Property
inOrder = ioProperty $ do
  budget <- newBudget 100000
  box <- newInbox budget
  asleep <- woken (inboxWake box)
  puts <- mapM (putDatagram box aPath) ["a", "bc", "def"]
  up <- woken (inboxWake box)
  used <- budgetUsed budget
  first <- takeDatagrams box 2
  left <- budgetUsed budget
  waiting <- inboxWaiting box
  rest <- takeDatagrams box 2
  end <- budgetUsed budget
  empty <- inboxWaiting box
  pure $ conjoin
    [ (asleep, up) === (False, True), puts === [Taken, Taken, Taken], used === 3 * 256 + 6
    , octets first === ["a", "bc"], left === 256 + 3, waiting === True
    , octets rest === ["def"], end === 0, empty === False ]

bounded :: Property
bounded = ioProperty $ do
  budget <- newBudget (64 * 1024 * 1024)
  box <- newInbox budget
  puts <- replicateM 258 (putDatagram box aPath "x")
  used <- budgetUsed budget
  told <- mapM (tell box . Probe) [1 .. 300]
  inputs <- takeInputs box
  anew <- takeInputs box
  _ <- takeDatagrams box 1
  after' <- putDatagram box aPath "y"
  pure $ conjoin
    [ puts === replicate 256 Taken ++ [InboxFull, InboxFull], used === 256 * 257
    , counterexample "told" (and told), inputs === map Probe [1 .. 300], anew === [], after' === Taken ]

hardLimit :: Property
hardLimit = ioProperty $ do
  budget <- newBudget (10 * 356)
  boxes <- replicateM 12 (newInbox budget)
  puts <- forM boxes $ \b -> putDatagram b aPath (B.replicate 100 1)
  full <- budgetUsed budget
  _ <- takeDatagrams (head' boxes) 1
  anew <- putDatagram (last boxes) aPath (B.replicate 100 1)
  mapM_ closeInbox boxes
  end <- budgetUsed budget
  pure $ conjoin [ puts === replicate 10 Taken ++ [BufferBudget, BufferBudget], full === 3560, anew === Taken, end === 0 ]
  where head' = foldr const (error "none")

-- 32 datagrams' worth, and a sixteenth more that is 2
emptyOnes :: Property
emptyOnes = ioProperty $ do
  budget <- newBudget (32 * datagramCost "x")
  loud <- newInbox budget
  puts <- replicateM 33 (putDatagram loud aPath "x")
  others <- replicateM 3 (newInbox budget)
  first <- mapM (\b -> putDatagram b aPath "x") others
  second <- mapM (\b -> putDatagram b aPath "x") others
  used <- budgetUsed budget
  mapM_ closeInbox (loud : others)
  end <- budgetUsed budget
  pure $ conjoin
    [ puts === replicate 32 Taken ++ [BufferBudget], first === [Taken, Taken, BufferBudget]
    , second === replicate 3 BufferBudget, used === 34 * datagramCost "x", end === 0 ]

-- 1000 datagrams' worth and 10 connections: 100 each once 500 are used;
-- with 1000 connections, 16
shares :: Property
shares = ioProperty $ do
  few <- run 10
  many <- run 1000
  pure ((few, many) === ((500, 100), (500, 16)))
  where
    cost = datagramCost "x"
    run live = do
      budget <- newBudget (1000 * cost)
      _ <- addGauge (budgetLive budget) live
      greedy <- replicateM 2 (newInbox budget)
      taken <- forM greedy $ \b -> length . filter (== Taken) <$> replicateM 250 (putDatagram b aPath "x")
      fresh <- newInbox budget
      n <- length . filter (== Taken) <$> replicateM 200 (putDatagram fresh aPath "x")
      pure (sum taken, n)

-- kazu's quic, issue 170: an inbox that is still written to after its
-- connection has gone
putWhileClosing :: Property
putWhileClosing = ioProperty $ do
  budget <- newBudget 100000
  box <- newInbox budget
  _ <- putDatagram box aPath "before"
  between <- newIORef Nothing
  dropped <- closeInboxWith (putDatagram box aPath "between" >>= writeIORef between . Just) box
  put <- readIORef between
  later' <- putDatagram box aPath "after"
  open <- tell box PeerReset
  anew <- closeInbox box
  got <- takeDatagrams box 9
  inputs <- takeInputs box
  waiting <- inboxWaiting box
  used <- budgetUsed budget
  pure $ conjoin [ dropped === 1, put === Just OwnerGone, later' === OwnerGone, open === False, anew === 0
                 , octets got === [], inputs === [], waiting === False, used === 0 ]

closeWhilePutting :: Property
closeWhilePutting = ioProperty $ do
  budget <- newBudget 100000
  box <- newInbox budget
  put <- putDatagramWith (void (closeInbox box)) box aPath "x"
  used <- budgetUsed budget
  pure (put === OwnerGone .&&. used === 0)

oneReset :: Property
oneReset = ioProperty $ do
  box <- newInbox =<< newBudget 1000
  told <- mapM (tell box) [PeerReset, Probe 1, PeerReset, Probe 1, PeerReset]
  inputs <- takeInputs box
  more <- tell box PeerReset
  next <- takeInputs box
  pure $ conjoin [ counterexample "told" (and told && more), inputs === [PeerReset, Probe 1, Probe 1], next === [PeerReset] ]

manyThreads :: Property
manyThreads = forAll (choose (0, 2000)) $ \pause -> ioProperty $ do
  budget <- newBudget (300 * 257)
  boxes <- replicateM 4 (newInbox budget)
  done <- newEmptyMVar
  forM_ [1 .. 4 :: Int] $ \_ -> forkIO $ do
    puts <- replicateM 500 (forM boxes (\b -> putDatagram b aPath "x"))
    putMVar done (length (filter (== Taken) (concat puts)), 0)
  forM_ boxes $ \b -> forkIO $ do
    ns <- replicateM 200 (length <$> takeDatagrams b 3 <* yield)
    threadDelay pause
    n <- closeInbox b
    putMVar done (0, sum ns + n)
  counts <- replicateM 8 (takeMVar done)
  used <- budgetUsed budget
  pure (used === 0 .&&. sum (map fst counts) === sum (map snd counts))

mail :: Property
mail = ioProperty $ do
  m <- newMail
  none <- takeMail m
  mapM_ (post m) [1 .. 5 :: Int]
  up <- woken (mailWake m)
  waiting <- mailWaiting m
  got <- takeMail m
  after' <- mailWaiting m
  pure $ conjoin [ none === [], up === True, waiting === True, got === [1 .. 5], after' === False ]

------------------------------------------------------------------------------
-- The clock
------------------------------------------------------------------------------

data Did = Made Int | Moved Int | Removed
  deriving (Eq, Show)

-- | A clock over a timer that writes down what is asked of it: what it was
-- asked, how to fire the last one made, how often the alarm went off.
overFake :: Word64 -> IO (Alarm, IO [Did], IO (), IO Int)
overFake start = do
  did <- newIORef []
  fire <- newIORef (pure ())
  rang <- newIORef 0
  let note d = modifyIORef did (d :)
      clock = clockOver (pure (Time start)) $ \micros act -> do
        note (Made micros)
        writeIORef fire act
        pure (Registration (note . Moved) (note Removed))
  alarm <- newAlarm clock (modifyIORef rang (+ 1))
  pure (alarm, reverse <$> readIORef did, join (readIORef fire), readIORef rang)

ms :: Word64 -> Time
ms n = Time (n * 1000000)

movedEarlier :: Property
movedEarlier = ioProperty $ do
  (alarm, did, _, _) <- overFake 0
  mapM_ (setAlarm alarm . ms) [50, 60, 50, 20, 30, 20, 10]
  (=== [Made 50000, Moved 20000, Moved 10000]) <$> did

madeAnew :: Property
madeAnew = ioProperty $ do
  (alarm, did, fire, rang) <- overFake 0
  setAlarm alarm (ms 50)
  fire
  setAlarm alarm (ms 60)
  setAlarm alarm (ms 40)
  ds <- did
  n <- rang
  pure (ds === [Made 50000, Made 60000, Moved 40000] .&&. n === 1)

rounded :: Property
rounded = ioProperty $ do
  ds <- forM [Time 7000001, Time 8000000, Time 6999999, Time 7000000, Time 0, Time maxBound] $ \t -> do
    (alarm, did, _, _) <- overFake 7000000
    setAlarm alarm t
    did
  -- moved to one that is earlier, from the hour's
  (alarm, did, _, _) <- overFake 7000000
  mapM_ (setAlarm alarm) [Time maxBound, addDuration (ms 7) (milliseconds 3600001), addDuration (ms 7) (milliseconds 3599999)]
  hour <- did
  pure (ds === [[Made 1000], [Made 1000], [Made 0], [Made 0], [Made 0], [Made 3600000000]]
        .&&. hour === [Made 3600000000, Moved 3599999000])

stopped :: Property
stopped = ioProperty $ do
  (alarm, did, _, _) <- overFake 0
  stopAlarm alarm
  setAlarm alarm (ms 5)
  stopAlarm alarm
  stopAlarm alarm
  setAlarm alarm (ms 9)
  (=== [Made 5000, Removed, Made 9000]) <$> did

-- the timer queue has taken the first timer out when it is
-- stopped, and runs its action only after the second was made
stopsLate :: Property
stopsLate = ioProperty $ do
  did <- newIORef []
  fires <- newIORef []
  let note d = modifyIORef did (d :)
      clock = clockOver (pure (Time 0)) $ \micros act -> do
        note (Made micros)
        modifyIORef fires (act :)
        pure (Registration (note . Moved) (note Removed))
  alarm <- newAlarm clock (pure ())
  setAlarm alarm (ms 50)
  late <- readIORef fires
  stopAlarm alarm
  setAlarm alarm (ms 60)
  sequence_ late
  setAlarm alarm (ms 40)
  stopAlarm alarm
  (=== [Made 50000, Removed, Made 60000, Moved 40000, Removed]) . reverse <$> readIORef did

systems :: Property
systems = ioProperty $ withTimerQueue $ \queue -> do
  let clock = systemClock queue
  rang <- newEmptyMVar
  alarm <- newAlarm clock (void (tryPutMVar rang ()))
  start <- readClock clock
  let from n = addDuration start (milliseconds n)
      wait = timeout 20000000 (takeMVar rang) >>= \r -> (,) (isJust r) <$> readClock clock
  setAlarm alarm (from 60000)
  setAlarm alarm (from 30)
  (one, t1) <- wait
  setAlarm alarm (from 60)
  (two, t2) <- wait
  setAlarm alarm start
  (three, t3) <- wait
  -- well ahead: with the other tests at work a wake can come 60 ms late
  setAlarm alarm (addDuration t3 (milliseconds 500))
  stopAlarm alarm
  quiet <- timeout 1000000 (takeMVar rang)
  pure $ conjoin [ counterexample "it goes off" (one && two && three), counterexample "not early" (t1 >= from 30 && t2 >= from 60)
                 , quiet === Nothing ]
