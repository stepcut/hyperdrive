{-# LANGUAGE CApiFFI #-}
-- | The timer queue (docs/quic-design.md, "The timers").
module TimerQueueTests (timerQueueTests, heldTests) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.IORef
import Data.List (sort)
import Data.Word (Word64)
import Foreign.C.Types (CInt(..), CUInt(..))
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Event (getSystemTimerManager, registerTimeout)
import Hyperdrive.Server.EditRef
import Hyperdrive.Server.Timer
import Hyperdrive.Server.TimerQueue
import System.Directory (listDirectory)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performGC)
import System.Timeout (timeout)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

timerQueueTests :: TestTree
timerQueueTests = testGroup "timer queue"
  [ testProperty "timers go off in their order, never early" (once inOrder)
  , testProperty "moved earlier, later, and first" (once moved)
  , testProperty "cancelled, or gone off: moving does nothing" (once gone)
  , testProperty "now, before now, and at the end of time" (once extremes)
  , testProperty "how long the thread sleeps: rounded up, a day at most" sleeps
  , testProperty "one made as the thread goes to sleep is seen" (once races)
  , testProperty "many threads: each timer goes off once" (once manyThreads)
  , testProperty "a sleep that is killed leaves nothing" (once killedSleep)
  , testProperty "an expiry" (once expires)
  , testProperty "two at the same nanosecond" (once together)
  , testProperty "an action is not masked" (once unmasked)
  , testProperty "one that throws stops no other" (once throwing)
  , testProperty "at the end all go off, and after it nobody waits" (once ends)
  , testProperty "an edit that is slow to evaluate holds up nobody, and is made again" (once slowEdit)
  , testProperty "edits by many threads are all made" (once manyEdits)
  ]

-- | It holds up the timers of every other test, so it runs by itself.
heldTests :: TestTree
heldTests = inOrderTestGroup "GHC's timers held up"
  [ testProperty "the queue's and the ticker's go on" (once held)
  , testProperty "the queue's go on while every CPU changes it" (once flooded)
  , testProperty "no descriptor is left" (once descriptors) ]

-- | Generous: only a test that fails waits for so long.
soon :: IO a -> IO (Maybe a)
soon = timeout 20000000

inOrder :: Property
inOrder = ioProperty $ withTimerQueue $ \queue -> do
  rang <- newTVarIO []
  start <- getMonotonicTimeNSec
  let delays = [50, 10, 40, 10, 30, 0, 20] :: [Int]
  forM_ (zip [0 ..] delays) $ \(i, d) -> register queue (d * 1000) $ do
    now <- getMonotonicTimeNSec
    atomically (modifyTVar' rang ((d, i :: Int, now) :))
  _ <- soon (atomically (readTVar rang >>= check . (== length delays) . length))
  got <- reverse <$> readTVarIO rang
  pure $ conjoin
    [ [ (d, i) | (d, i, _) <- got, d > 0 ] === filter ((> 0) . fst) (sort (zip delays [0 ..]))
    , counterexample (show got) (and [ now >= start + fromIntegral d * 1000000 | (d, _, now) <- got ]) ]

moved :: Property
moved = ioProperty $ withTimerQueue $ \queue -> do
  rang <- newTVarIO ""
  start <- getMonotonicTimeNSec
  let note c = atomically (modifyTVar' rang (c :))
      after' n = soon (atomically (readTVar rang >>= check . (>= n) . length)) >> getMonotonicTimeNSec
  a <- register queue 3600000000 (note 'a')
  b <- register queue 1000000 (note 'b')
  c <- register queue 3600000000 (note 'c')
  move queue b 3600000000
  -- before all the others: the thread is woken
  move queue c 20000
  t1 <- after' 1
  -- and again, from where it was moved to
  move queue b 7200000000
  move queue b 20000
  _ <- after' 2
  move queue a 1200000
  t3 <- after' 3
  got <- reverse <$> readTVarIO rang
  left <- queued queue
  pure $ conjoin [got === "cba", counterexample "not early" (t1 >= start + 20000000 && t3 >= start + 1200000000), left === 0]

gone :: Property
gone = ioProperty $ withTimerQueue $ \queue -> do
  rang <- newTVarIO (0 :: Int)
  let ring = atomically (modifyTVar' rang (+ 1))
  a <- register queue 50000000 ring
  cancel queue a
  move queue a 0
  none <- queued queue
  b <- register queue 0 ring
  _ <- soon (atomically (readTVar rang >>= check . (== 1)))
  move queue b 0
  cancel queue b
  sleep queue 20000
  n <- readTVarIO rang
  pure ((none, n) === (0, 1))

extremes :: Property
extremes = ioProperty $ withTimerQueue $ \queue -> do
  over <- newTVarIO False
  _ <- register queue maxBound (atomically (writeTVar over True))
  now <- soon (sleep queue 0)
  before <- soon (sleep queue (-5))
  -- in nanoseconds, and modulo 2^64, this is centuries from now
  least <- soon (sleep queue (-1000000000000000000))
  sleep queue 20000
  (,) <$> readTVarIO over <*> queued queue >>= \r -> pure ((now, before, least, r) === (Just (), Just (), Just (), (False, 1)))

sleeps :: Word64 -> Property
sleeps now = forAll (oneof [choose (0, 5000000), choose (0, 2 ^ (62 :: Int))]) $ \d -> forAll (choose (0, now)) $ \ago ->
  now < maxBound - 2 ^ (62 :: Int) ==> conjoin
    [ toInteger (millisUntil now (now + d)) === min 86400000 (ceiling (toRational d / 1000000))
    , millisUntil now (now - ago) === 0 ]

races :: Property
races = ioProperty $ withTimerQueue $ \queue -> do
  rs <- soon (replicateM_ 20000 (sleep queue 1))
  pure (rs === Just ())

manyThreads :: Property
manyThreads = ioProperty $ withTimerQueue $ \queue -> do
  rang <- newIORef (0 :: Int)
  let ring = modifyIORef' rang (+ 1)
  dones <- forM [1 .. 50 :: Int] $ \t -> do
    done <- newEmptyMVar
    _ <- forkIO $ do
      forM_ [1 .. 200 :: Int] $ \i -> do
        k <- register queue (100 + (i * t) `mod` 700) ring
        when (even i) $ move queue k ((i * t) `mod` 300)
        far <- register queue 3600000000 (modifyIORef' rang (+ 1000000))
        cancel queue far
      putMVar done ()
    pure done
  mapM_ takeMVar dones
  _ <- soon (untilM ((== 0) <$> queued queue))
  sleep queue 1000
  n <- readIORef rang
  pure (n === 10000)
  where untilM c = c >>= \ok -> unless ok (threadDelay 1000 >> untilM c)

killedSleep :: Property
killedSleep = ioProperty $ withTimerQueue $ \queue -> do
  done <- newEmptyMVar
  t <- forkIO (sleep queue 3600000000 `finally` putMVar done ())
  _ <- soon (let go = queued queue >>= \n -> when (n == 0) (yield >> go) in go)
  killThread t
  takeMVar done
  (=== 0) <$> queued queue

expires :: Property
expires = ioProperty $ withTimerQueue $ \queue -> do
  long <- expiry queue 3600000000
  start <- getMonotonicTimeNSec
  short <- expiry queue 30000
  first <- readTVarIO short
  r <- soon (atomically (readTVar short >>= check))
  end <- getMonotonicTimeNSec
  l <- readTVarIO long
  pure (r === Just () .&&. l === False .&&. counterexample "not early" (first || end >= start + 30000000))

together :: Property
together = ioProperty $ withTimerQueue $ \queue -> do
  rang <- newTVarIO ""
  t <- (+ 20000000) <$> getMonotonicTimeNSec
  forM_ "abc" $ \c -> registerAt queue t (atomically (modifyTVar' rang (c :)))
  _ <- soon (atomically (readTVar rang >>= check . (== 3) . length))
  (=== "cba") <$> readTVarIO rang

-- | An edit can come too late again and again, the timer thread's too.
flooded :: Property
flooded = ioProperty $ withTimerQueue $ \queue -> do
  let flood = forever (register queue 3600000000 (pure ()) >>= cancel queue)
  n <- getNumCapabilities
  -- unmasked, or nothing could stop them
  bracket (replicateM n (forkIOWithUnmask (\unmask -> unmask flood))) (mapM_ killThread) $ \_ ->
    (=== Just ()) <$> timeout 10000000 (replicateM_ 20 (sleep queue 1000))

unmasked :: Property
unmasked = ioProperty $ withTimerQueue $ \queue -> do
  state <- newEmptyMVar
  _ <- register queue 0 (getMaskingState >>= putMVar state)
  (=== Just Unmasked) <$> soon (takeMVar state)

throwing :: Property
throwing = ioProperty $ withTimerQueue $ \queue -> do
  -- both are due when the thread looks
  held' <- newEmptyMVar
  _ <- register queue 0 (takeMVar held')
  _ <- register queue 1000 (throwIO (userError "thrown"))
  over <- expiry queue 1001
  threadDelay 20000
  putMVar held' ()
  r <- soon (atomically (readTVar over >>= check))
  later <- soon (sleep queue 1000)
  pure ((r, later) === (Just (), Just ()))

ends :: Property
ends = ioProperty $ do
  rang <- newIORef (0 :: Int)
  let ring = modifyIORef' rang (+ 1)
  slept <- newEmptyMVar
  (queue, k, long) <- withTimerQueue $ \queue -> do
    k <- register queue 3600000000 ring
    long <- expiry queue 3600000000
    _ <- forkIO (sleep queue 3600000000 >> putMVar slept ())
    _ <- soon (let go = queued queue >>= \n -> when (n < 3) (yield >> go) in go)
    pure (queue, k, long)
  -- at the end, before withTimerQueue returned
  n <- readIORef rang
  l <- readTVarIO long
  s <- soon (takeMVar slept)
  _ <- register queue 0 ring
  move queue k 0
  cancel queue k
  left <- queued queue
  late <- readTVarIO =<< expiry queue 3600000000
  s' <- soon (sleep queue 3600000000)
  threadDelay 20000
  n' <- readIORef rang
  pure ((n, l, s, left, late, s', n') === (1, True, Just (), 0, True, Just (), 1))

slowEdit :: Property
slowEdit = ioProperty $ do
  ref <- newIORef [1 :: Int]
  begun <- newEmptyMVar
  go <- newEmptyMVar
  runs <- newIORef (0 :: Int)
  done <- newEmptyMVar
  let slow old = unsafePerformIO $ do
        n <- atomicModifyIORef' runs (\r -> (r + 1, r))
        when (n == 0) (putMVar begun () >> takeMVar go)
        pure (2 : old)
      {-# NOINLINE slow #-}
  _ <- forkIO (editRef ref (\old -> (slow old, length old)) >>= putMVar done)
  takeMVar begun
  other <- timeout 5000000 (editRef ref (\old -> (3 : old, length old)))
  between <- timeout 5000000 (readIORef ref >>= evaluate . sum)
  putMVar go ()
  n <- takeMVar done
  end <- readIORef ref
  pure ((other, between, n, end) === (Just 1, Just 4, 2, [2, 3, 1]))

manyEdits :: Property
manyEdits = ioProperty $ do
  ref <- newIORef (0 :: Integer)
  dones <- replicateM 32 $ do
    done <- newEmptyMVar
    _ <- forkIO (replicateM 1000 (editRef ref (\n -> (n + 1, n))) >>= putMVar done)
    pure done
  olds <- mapM takeMVar dones
  n <- readIORef ref
  pure (n === 32000 .&&. counterexample "each its own" (sort (concat olds) == [0 .. 31999]))

-- | An action that keeps GHC's timer thread for a while stands for the
-- chain of threads that does.
held :: Property
held = ioProperty $ do
  manager <- getSystemTimerManager
  withTimers 10000 $ \timers -> do
    begun <- newEmptyMVar
    over <- newIORef False
    ended <- newEmptyMVar
    -- not 0, which GHC runs here
    _ <- registerTimeout manager 1000 $ do
      putMVar begun ()
      _ <- c_usleep 900000
      writeIORef over True
      putMVar ended ()
    takeMVar begun
    sleep (timersQueue timers) 20000
    one <- readIORef over
    rang <- newEmptyMVar
    two <- withTimer timers (void . tryPutMVar rang) (pure ()) $ \t -> do
      _ <- armRead t =<< deadlineIn t 20000
      _ <- takeMVar rang
      readIORef over
    takeMVar ended
    pure ((one, two) === (False, False))

descriptors :: Property
descriptors = ioProperty $ do
  let count = length <$> listDirectory "/proc/self/fd"
  before <- count
  replicateM_ 50 (withTimerQueue (`sleep` 1))
  -- finalizers run some time after the collection
  let settle = performGC >> count >>= \n -> unless (n < before + 25) (threadDelay 1000 >> settle)
  (=== Just ()) <$> soon settle

foreign import capi safe "unistd.h usleep"
  c_usleep :: CUInt -> IO CInt
