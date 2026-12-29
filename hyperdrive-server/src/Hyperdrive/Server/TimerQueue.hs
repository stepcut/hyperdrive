{-# LANGUAGE CApiFFI #-}
-- | Timers that go on whatever becomes of GHC's (docs/quic-design.md, "The
-- timers").
--
-- GHC keeps the timers of a process in one queue, changed in a way that
-- can hold up every one of them for seconds while the CPUs are busy
-- ("Hyperdrive.Server.EditRef"): 'Control.Concurrent.threadDelay',
-- 'System.Timeout.timeout' and 'Control.Concurrent.STM.registerDelay' of
-- the server, and of the application too. This is a queue of the server's
-- own, whose changes hold up nobody. Its thread sleeps in poll(2), not in
-- @threadDelay@, so that what an application does to GHC's queue does not
-- matter here.
--
-- A timer can still be late by the time its threads wait for a CPU.
module Hyperdrive.Server.TimerQueue
  ( TimerQueue
  , withTimerQueue
  , Key
  , register
  , move
  , cancel
  , sleep
  , expiry
    -- * For the tests
  , queued
  , registerAt
  , millisUntil
  ) where

import Control.Concurrent (forkIOWithUnmask, rtsSupportsBoundThreads)
import Control.Concurrent.MVar
import Control.Concurrent.STM (TVar, atomically, newTVarIO, writeTVar)
import Control.Exception (SomeException, bracket, catch, finally, mask_)
import Control.Monad (unless, void, when)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import Foreign.C.Error (throwErrnoIfNull)
import Foreign.C.Types (CInt(..))
import Foreign.ForeignPtr (ForeignPtr, newForeignPtr, withForeignPtr)
import Foreign.Ptr (FunPtr, Ptr)
import GHC.Clock (getMonotonicTimeNSec)
import Hyperdrive.Server.EditRef (editRef)

data TimerQueue = TimerQueue
  { queueRef  :: !(IORef Queue)
  , queueRing :: IO ()  -- ^ wakes its thread, to look at the queue again
  }

data Queue = Queue
  { waiting :: !(Map.Map Due (IO ()))
  , next    :: !Int
  , open    :: !Bool
  }

-- | When, in monotonic nanoseconds, and a number of its own.
data Due = Due !Word64 !Int
  deriving (Eq, Ord)

-- | A timer. Only one thread at a time may move or cancel it.
newtype Key = Key (IORef Due)

-- | A queue and its thread, for the duration of the action. Timers left at
-- the end go off then, too early, so that nobody waits for ever.
withTimerQueue :: (TimerQueue -> IO a) -> IO a
withTimerQueue act = bracket start snd (act . fst)

start :: IO (TimerQueue, IO ())
start = do
  -- poll would hold up the whole process
  unless rtsSupportsBoundThreads $ ioError (userError "the server needs the threaded RTS (-threaded)")
  -- closed when nobody has it any more, not at the end: a thread that has
  -- changed the queue rings after, when the number could be that of a
  -- connection made since
  wake <- newForeignPtr c_free =<< throwErrnoIfNull "withTimerQueue" c_new
  ref <- newIORef (Queue Map.empty 0 True)
  ended <- newEmptyMVar
  let queue = TimerQueue ref (withForeignPtr wake c_ring)
  -- masked, but for the timers' actions: nobody is to stop it
  _ <- mask_ $ forkIOWithUnmask $ \unmask -> run ref wake unmask `finally` putMVar ended ()
  pure (queue, do
    editRef ref (\q -> (q { open = False }, ()))
    queueRing queue >> takeMVar ended)

-- | The queue's thread. Whoever puts in an earlier timer after it has looked
-- at the queue rings after that, so the wait that follows ends at once.
run :: IORef Queue -> ForeignPtr Wake -> (IO () -> IO ()) -> IO ()
run ref wake unmask = do
  q <- readIORef ref
  when (open q) $ do
    now <- getMonotonicTimeNSec
    withForeignPtr wake $ \w ->
      c_wait w (maybe (-1) (\(Due t _, _) -> millisUntil now t) (Map.lookupMin (waiting q)))
  after <- getMonotonicTimeNSec
  (more, due) <- editRef ref $ \q' ->
    let (past, later) = Map.spanAntitone (\(Due t _) -> not (open q') || t <= after) (waiting q')
    in (q' { waiting = later }, (open q', past))
  mapM_ (alone . unmask) due
  when more $ run ref wake unmask

-- | One that throws, though it must not, does not stop those after it.
-- Unmasked, as a masked thread's stack overflows without an end.
alone :: IO () -> IO ()
alone act = act `catch` \(_ :: SomeException) -> pure ()

-- | Rounded up, as to wake too early is to wake twice; a day at most, as
-- poll takes an int.
millisUntil :: Word64 -> Word64 -> CInt
millisUntil now t
  | t <= now = 0
  | otherwise = fromIntegral (min 86400000 ((t - now - 1) `div` 1000000 + 1))

-- | Runs the action once, so many microseconds from now, on the queue's
-- thread: it must be quick, and must not block or throw. Never, once the
-- queue has ended.
register :: TimerQueue -> Int -> IO () -> IO Key
register queue micros act = snd <$> registered queue micros act

-- | And whether the queue took it.
registered :: TimerQueue -> Int -> IO () -> IO (Bool, Key)
registered queue micros act = fromNow micros >>= \t -> registerAt queue t act

registerAt :: TimerQueue -> Word64 -> IO () -> IO (Bool, Key)
registerAt queue t act = mask_ $ do
  (due, taken, first) <- editRef (queueRef queue) $ \q ->
    let due = Due t (next q)
    in if open q
         then (q { waiting = Map.insert due act (waiting q), next = next q + 1 }, (due, True, isFirst due q))
         else (q, (due, False, False))
  when first (queueRing queue)
  key <- newIORef $! due
  pure (taken, Key key)

-- | To so many microseconds from now. Nothing if it has gone off, or was
-- cancelled.
move :: TimerQueue -> Key -> Int -> IO ()
move queue (Key ref) micros = mask_ $ do
  old@(Due _ n) <- readIORef ref
  t <- fromNow micros
  let new = Due t n
  first <- editRef (queueRef queue) $ \q -> case Map.lookup old (waiting q) of
    Nothing  -> (q, False)
    Just act -> (q { waiting = Map.insert new act (Map.delete old (waiting q)) }, isFirst new q)
  writeIORef ref new
  when first (queueRing queue)

cancel :: TimerQueue -> Key -> IO ()
cancel queue (Key ref) = do
  due <- readIORef ref
  editRef (queueRef queue) (\q -> (q { waiting = Map.delete due (waiting q) }, ()))

-- | Whether the thread sleeps for longer than until then.
isFirst :: Due -> Queue -> Bool
isFirst due q = maybe True ((due <) . fst) (Map.lookupMin (waiting q))

-- | Monotonic nanoseconds. At most what is some 285 years from now, so
-- that it does not come round to the past.
fromNow :: Int -> IO Word64
fromNow micros = (+ fromIntegral (max 0 (min 9007199254740992 micros)) * 1000) <$> getMonotonicTimeNSec

-- | As 'Control.Concurrent.threadDelay', but no longer than the queue.
sleep :: TimerQueue -> Int -> IO ()
sleep queue micros = do
  over <- newEmptyMVar
  bracket (registered queue micros (void (tryPutMVar over ())))
          (cancel queue . snd)
          (\(taken, _) -> when taken (takeMVar over))

-- | As 'Control.Concurrent.STM.registerDelay', but no longer than the
-- queue.
expiry :: TimerQueue -> Int -> IO (TVar Bool)
expiry queue micros = do
  over <- newTVarIO False
  (taken, _) <- registered queue micros (atomically (writeTVar over True))
  unless taken $ atomically (writeTVar over True)
  pure over

-- | How many wait.
queued :: TimerQueue -> IO Int
queued queue = Map.size . waiting <$> readIORef (queueRef queue)

-- | The C shim's.
data {-# CTYPE "hd_wake.h" "hd_wake" #-} Wake

foreign import capi unsafe "hd_wake.h hd_wake_new"
  c_new :: IO (Ptr Wake)

foreign import ccall unsafe "hd_wake.h &hd_wake_free"
  c_free :: FunPtr (Ptr Wake -> IO ())

foreign import ccall unsafe "hd_wake.h hd_wake_ring"
  c_ring :: Ptr Wake -> IO ()

foreign import ccall safe "hd_wake.h hd_wake_wait"
  c_wait :: Ptr Wake -> CInt -> IO ()
