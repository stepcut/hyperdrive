{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | A number that many threads change (docs/quic-design.md, step 6).
module Hyperdrive.Server.QUIC.Gauge
  ( Gauge
  , newGauge
  , addGauge
  , readGauge
  , count
  ) where

import Control.Monad (void)
import GHC.Exts
import GHC.IO (IO(..))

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

count :: Gauge -> IO ()
count g = void (addGauge g 1)
