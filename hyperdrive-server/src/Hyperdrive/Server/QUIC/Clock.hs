-- | The time, and what wakes an owner at a time (docs/quic-design.md, Q15
-- and step 6, "The owner"): GHC's timer manager, with one registration
-- for each owner.
module Hyperdrive.Server.QUIC.Clock
  ( Clock(..)
  , Alarm(..)
  , systemClock
    -- * For the tests
  , Registration(..)
  , clockOver
  ) where

import Control.Exception (mask_)
import Control.Monad (when)
import Data.IORef
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Event (getSystemTimerManager, registerTimeout, unregisterTimeout, updateTimeout)
import Hyperdrive.QUIC.Time (Duration(..), Time(..), addDuration, milliseconds, since)

data Clock = Clock
  { readClock :: IO Time
  , newAlarm  :: IO () -> IO Alarm
    -- ^ the action runs on the timer manager's thread, so it must be quick
    -- and must not block
  }

-- | It may go off early, or when nothing is due any more: whoever it wakes
-- looks at the time.
data Alarm = Alarm
  { setAlarm  :: Time -> IO ()  -- ^ goes off by this time, or up to 1 ms after; one already past, at once
  , stopAlarm :: IO ()
  }

-- | A timer that waits: how to move it to so many microseconds from now,
-- which does nothing once it has fired, and how to take it away.
data Registration = Registration
  { moveTo :: Int -> IO ()
  , remove :: IO ()
  }

systemClock :: IO Clock
systemClock = do
  manager <- getSystemTimerManager
  pure $ clockOver (Time <$> getMonotonicTimeNSec) $ \micros fire -> do
    key <- registerTimeout manager micros fire
    pure (Registration (updateTimeout manager key) (unregisterTimeout manager key))

-- | Over a clock, and what makes a timer that fires once, so many
-- microseconds from now.
--
-- Most deadlines are only put off, by each datagram that comes: those cost
-- nothing here. The timer is moved when a deadline is earlier than what it
-- waits for, and made anew only when it has fired, which it notes before
-- it wakes the owner. So if it fires just as it is moved, the owner is
-- woken after it began to wait, and looks again. Each timer has a note of
-- its own: one that is stopped just as it fires can still say so after the
-- next was made.
clockOver :: IO Time -> (Int -> IO () -> IO Registration) -> Clock
clockOver now register = Clock now $ \action -> do
  current <- newIORef Nothing
  let set t0 = mask_ $ do
        held <- readIORef current
        gone <- maybe (pure True) (\(_, _, fired) -> readIORef fired) held
        case held of
          Just (at, r, fired) | not gone -> when (t0 < at) $ do
            (t, micros) <- fromNow t0
            writeIORef current (Just (t, r, fired)) >> moveTo r micros
          _ -> do
            (t, micros) <- fromNow t0
            fired <- newIORef False
            r <- register micros (writeIORef fired True >> action)
            writeIORef current (Just (t, r, fired))
      stop = mask_ $ do
        mapM_ (\(_, r, _) -> remove r) =<< readIORef current
        writeIORef current Nothing
  pure (Alarm set stop)
  where
    -- rounded up: before its time a 'Timeout' does nothing
    fromNow t0 = do
      n <- now
      let !t = min t0 (addDuration n longest)
          Duration ns = since t n
      pure (t, fromIntegral ((ns + 999999) `div` 1000000) * 1000)

-- | An hour. A deadline can be the end of time, which the timer manager's
-- arithmetic would take for the past; it is looked at again before then.
longest :: Duration
longest = milliseconds 3600000
