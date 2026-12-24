-- | What a lossy link does to a datagram (docs/quic-design.md, step 4,
-- part 4d-ii): pure, one direction at a time, every draw from a seed.
--
-- The stages, in order: the MTU; loss; the bandwidth queue and
-- serialisation; the delay and its jitter, after the queue, which is
-- what reorders; duplication, a copy at its own jitter.
--
-- Loss comes in bursts (picoquic's, time-limited; decided by the user
-- 2026-12-19): a burst is 1 to 3 datagrams, and ends after its count or
-- after that many full datagrams' serialisation time, so that it cannot
-- span a PTO and take consecutive probes. Its clock is the send time.
module LinkFaults
  ( Faults(..)
  , Loss(..)
  , Queue(..)
  , noFaults
  , queueOctets
  , serialisation
  , fullDatagram
  , LinkWay
  , newLinkWay
  , Tally(..)
  , tally
  , Fate(..)
  , cross
  ) where

import Data.Maybe (fromMaybe)
import qualified Data.Sequence as Seq
import Data.Word (Word64)
import Hyperdrive.QUIC.Time
import Test.QuickCheck (Gen, choose, frequency)
import Test.QuickCheck.Gen (Gen(MkGen), unGen)
import Test.QuickCheck.Random (QCGen, mkQCGen)

-- | One direction's faults.
data Faults = Faults
  { faMtu       :: !(Maybe Int)      -- ^ a larger datagram is dropped
  , faLoss      :: !Loss
  , faRate      :: !(Maybe Word64)   -- ^ octets a second; without one, no queue
  , faQueue     :: !Queue            -- ^ with a rate, the most queued and not yet departed
  , faDelay     :: !Duration
  , faJitter    :: !Duration         -- ^ added to the delay, uniform from 0 to this
  , faDuplicate :: !Double           -- ^ the fraction delivered twice
  } deriving (Eq, Show)

data Loss
  = LossRate !Double                 -- ^ the fraction of datagrams lost, in bursts of 1 to 3
  | LossPattern ![Bool]              -- ^ each datagram's loss in turn (picoquic's mask); none past its end
  deriving (Eq, Show)

data Queue
  = QueueBdp !Word64                 -- ^ times the rate over two delays, at least 16 full datagrams
  | QueueOctets !Word64
  | Unbounded
  deriving (Eq, Show)

noFaults :: Faults
noFaults = Faults Nothing (LossRate 0) Nothing Unbounded (Duration 0) (Duration 0) 0

-- | The datagram size the queue's floor and a burst's time are reckoned
-- in: the largest the direction carries, Ethernet's over IPv4 without an
-- MTU of its own (part 4e-iii).
fullDatagram :: Faults -> Int
fullDatagram = fromMaybe 1472 . faMtu

-- | The most octets queued and not yet departed; none is no limit.
queueOctets :: Faults -> Maybe Word64
queueOctets f = case (faRate f, faQueue f) of
  (Just rate, QueueBdp n) -> let Duration d = faDelay f
                             in Just (max (n * (rate * 2 * d `div` 1000000000)) (16 * fromIntegral (fullDatagram f)))
  (Just _, QueueOctets n) -> Just n
  _ -> Nothing

-- | How long a datagram takes to leave at a rate in octets a second.
serialisation :: Word64 -> Int -> Duration
serialisation rate size = Duration (fromIntegral size * 1000000000 `div` rate)

-- | One direction's state.
data LinkWay = LinkWay
  { diGen     :: !QCGen
  , diBurst   :: !(Int, Time)               -- ^ what is left of a burst, and when it ends
  , diPattern :: ![Bool]
  , diQueued  :: !(Seq.Seq (Time, Word64))  -- ^ each datagram's departure and size, oldest first
  , diTally   :: !Tally
  }

-- | What became of a direction's datagrams, for the tests.
data Tally = Tally
  { taSent       :: !Int
  , taTooLarge   :: !Int
  , taLost       :: !Int
  , taOverflowed :: !Int
  , taDuplicated :: !Int
  } deriving (Eq, Show)

newLinkWay :: Faults -> Word64 -> LinkWay
newLinkWay f seed = LinkWay
  { diGen = mkQCGen (fromIntegral seed), diBurst = (0, Time 0)
  , diPattern = case faLoss f of
      LossPattern bs -> bs
      LossRate _ -> []
  , diQueued = Seq.empty, diTally = Tally 0 0 0 0 0 }

tally :: LinkWay -> Tally
tally = diTally

data Fate
  = TooLarge
  | Lost
  | Overflowed
  | Arrives ![Time]                  -- ^ when it is delivered: once, or twice if duplicated
  deriving (Eq, Show)

-- | A datagram of this size sent now: the times never decrease from one
-- to the next.
cross :: Faults -> Time -> Int -> LinkWay -> (Fate, LinkWay)
cross f now size d0
  | Just m <- faMtu f, size > m = (TooLarge, counted (\t -> t { taTooLarge = taTooLarge t + 1 }) d)
  | lost = (Lost, counted (\t -> t { taLost = taLost t + 1 }) d1)
  | Just departs <- departure =
      let (js, d2) = draw (copies (faDuplicate f) (faJitter f)) d1
          d3 = if length js > 1 then counted (\t -> t { taDuplicated = taDuplicated t + 1 }) d2 else d2
          d4 = maybe d3 (const d3 { diQueued = waiting Seq.|> (departs, fromIntegral size) }) (faRate f)
      in (Arrives [ addDuration (addDuration departs (faDelay f)) j | j <- js ], d4)
  | otherwise = (Overflowed, counted (\t -> t { taOverflowed = taOverflowed t + 1 }) d1)
  where
    d = counted (\t -> t { taSent = taSent t + 1 }) d0
    counted g x = x { diTally = g (diTally x) }
    (lost, d1) = loses f now d
    waiting = Seq.dropWhileL ((<= now) . fst) (diQueued d1)
    departure = case faRate f of
      Nothing -> Just now
      Just rate
        | Just most <- queueOctets f, sum (fmap snd waiting) + fromIntegral size > most -> Nothing
        | otherwise -> Just (addDuration (case Seq.viewr waiting of
                                            _ Seq.:> (t, _) -> t
                                            Seq.EmptyR -> now) (serialisation rate size))

-- | The loss stage. A burst starts with probability @p / (2 - p)@: with
-- a mean length of 2, the fraction lost is then exactly @p@ (Fable's
-- second check of the plan, C2).
loses :: Faults -> Time -> LinkWay -> (Bool, LinkWay)
loses f now d = case faLoss f of
  LossPattern _ -> case diPattern d of
    b : bs -> (b, d { diPattern = bs })
    [] -> (False, d)
  LossRate p
    | p <= 0 -> (False, d)
    | (left, ends) <- diBurst d, left > 0, now < ends -> (True, d { diBurst = (left - 1, ends) })
    | otherwise ->
        let (n, d') = draw (burst p) d
        in if n == 0 then (False, d' { diBurst = (0, now) })
           else (True, d' { diBurst = (n - 1, addDuration now (lasts n)) })
  where
    lasts :: Int -> Duration
    lasts n = maybe (milliseconds 1) (\rate -> serialisation rate (n * fullDatagram f)) (faRate f)

-- | A burst's length, 0 for none.
burst :: Double -> Gen Int
burst p = do
  starts <- chance (p / (2 - p))
  if starts then choose (1, 3) else pure 0

-- | The jitter of a datagram, and of its copy if it is duplicated.
copies :: Double -> Duration -> Gen [Duration]
copies p (Duration most) = do
  twice <- if p <= 0 then pure False else chance p
  mapM (const (Duration <$> choose (0, most))) [ () | _ <- [1 .. if twice then 2 else 1 :: Int] ]

-- | True with a probability, in millionths.
chance :: Double -> Gen Bool
chance p = let n = round (p * 1000000) in frequency [(n, pure True), (1000000 - n, pure False)]

-- | One draw, the generator split so that none is used twice.
draw :: Gen a -> LinkWay -> (a, LinkWay)
draw g d = let (x, gen') = unGen ((,) <$> g <*> MkGen const) (diGen d) 0 in (x, d { diGen = gen' })
