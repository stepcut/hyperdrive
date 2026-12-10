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

-- | Saturating: a time past the last is the last, never one in the
-- past, so that a huge timeout means never (part 5 review, finding 4).
addDuration :: Time -> Duration -> Time
addDuration (Time t) (Duration d) = Time (if d > maxBound - t then maxBound else t + d)

-- | How long after the second time the first is; 0 if it is earlier.
since :: Time -> Time -> Duration
since (Time a) (Time b) = Duration (if a > b then a - b else 0)

-- | Saturating, as 'addDuration': a peer's max_idle_timeout can be up
-- to 2^62 - 1 ms.
milliseconds :: Word64 -> Duration
milliseconds ms = Duration (if ms > maxBound `div` 1000000 then maxBound else ms * 1000000)
