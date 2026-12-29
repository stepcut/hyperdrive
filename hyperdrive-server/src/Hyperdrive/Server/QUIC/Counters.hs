{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | What the QUIC driver counts (docs/quic-design.md, step 6): for tests,
-- and for whoever runs the server.
module Hyperdrive.Server.QUIC.Counters
  ( -- * A number that many threads change
    Gauge
  , newGauge
  , addGauge
  , readGauge
    -- * The counts
  , Counters(..)
  , newCounters
  , count
  , countErrno
  ) where

import Control.Monad (void)
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Word (Word64)
import Foreign.C.Error (Errno(..))
import GHC.Exts
import GHC.IO (IO(..))
import Hyperdrive.Server.EditRef (editRef)

-- | Changed by one atomic addition, so that no thread waits for another
-- and nothing is allocated.
data Gauge = Gauge (MutableByteArray# RealWorld)

newGauge :: IO Gauge
newGauge = IO $ \s0 -> case newByteArray# 8# s0 of
  (# s1, a #) -> case writeIntArray# a 0# 0# s1 of s2 -> (# s2, Gauge a #)

-- | Gives the new value.
addGauge :: Gauge -> Int -> IO Int
addGauge (Gauge a) (I# n) = IO $ \s0 -> case fetchAddIntArray# a 0# n s0 of
  (# s1, old #) -> (# s1, I# (old +# n) #)

readGauge :: Gauge -> IO Int
readGauge (Gauge a) = IO $ \s0 -> case atomicReadIntArray# a 0# s0 of
  (# s1, n #) -> (# s1, I# n #)

data Counters = Counters
  { cSent          :: !Gauge  -- ^ datagrams the kernel took
  , cBlocked       :: !Gauge  -- ^ times an owner found that the socket would take none (EAGAIN)
  , cUnblocked     :: !Gauge  -- ^ times one was woken because it takes them again
  , cLetGo         :: !Gauge  -- ^ datagrams given up while the socket would take none
  , cTooLarge      :: !Gauge  -- ^ datagrams refused for their size (EMSGSIZE)
  , cTimeouts      :: !Gauge  -- ^ the connections' deadlines that passed
  , cTimeoutsLate  :: !Gauge  -- ^ of those, how many were met more than 2 ms late
  , cStaleDeadline :: !Gauge  -- ^ deadlines asked for that had passed already, straight after the
                              --   one before was met: a bug, and it would spin
  , cSendErrnos    :: !(IORef (IntMap.IntMap Word64))
                              -- ^ every other error of sending, by its number
  }

newCounters :: IO Counters
newCounters = Counters <$> newGauge <*> newGauge <*> newGauge <*> newGauge <*> newGauge <*> newGauge <*> newGauge
                       <*> newGauge <*> newIORef IntMap.empty

count :: Gauge -> IO ()
count g = void (addGauge g 1)

countErrno :: IORef (IntMap.IntMap Word64) -> Errno -> IO ()
countErrno ref (Errno e) = editRef ref (\m -> (IntMap.insertWith (+) (fromIntegral e) 1 m, ()))
