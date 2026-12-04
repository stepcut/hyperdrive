-- | Time in the QUIC core: monotonic nanoseconds, given to every step
-- (docs/quic-design.md, Q2). The core never reads a clock.
module Hyperdrive.QUIC.Time
  ( Time(..)
  , Duration(..)
  , addDuration
  , since
  , milliseconds
  ) where

import Data.Word (Word64)

newtype Time = Time Word64
  deriving (Eq, Ord, Show)

newtype Duration = Duration Word64
  deriving (Eq, Ord, Show)

addDuration :: Time -> Duration -> Time
addDuration (Time t) (Duration d) = Time (t + d)

-- | How long after the second time the first is; 0 if it is earlier.
since :: Time -> Time -> Duration
since (Time a) (Time b) = Duration (if a > b then a - b else 0)

milliseconds :: Word64 -> Duration
milliseconds ms = Duration (ms * 1000000)
