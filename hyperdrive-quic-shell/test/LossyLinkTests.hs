-- | Two shells over a lossy link (docs/quic-design.md, step 4, part
-- 4d-ii): the link's own faults ("LinkFaults") tested first, then each
-- scenario over a grid of links, on fixed seeds. Every run must echo
-- every octet once and in order, pass the harness's checks (the wire,
-- the amplification limit, RFC 9002 Appendix A after every step), and
-- be over within a bound computed from the link before it.
--
-- A failure names its run as @scenario/point/seed@:
--
-- > HYPERDRIVE_LINK_SEED=transfer/worst/2   runs that one alone;
-- > HYPERDRIVE_LINK_RANDOM=20               runs 20 random seeds a point and scenario (CI's weekly job);
-- > HYPERDRIVE_LINK_REPORT=FILE             appends each run's time, bound and faults to a file (with -j1).
module LossyLinkTests
  ( lossyLinkTests
    -- * For StreamShellTests
  , firstFailure
  , fixedSeeds
  , onLossyLink
  ) where

import Control.Monad (forM, forM_, unless)
import qualified Data.ByteString as B
import Data.IORef
import Data.List (group, nub)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word64)
import App
import Harness
import LinkFaults
import StreamCheck
import Hyperdrive.QUIC.Connection (connMentions, connProbesOwed, connSpace)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters (Role(..), TransportParameters(..))
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import Test.QuickCheck
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

lossyLinkTests :: TestTree
lossyLinkTests = testGroup "The lossy link (step 4, part 4d-ii)"
  [ testGroup "the link's own faults"
      [ testProperty "no faults: each datagram once, at the time it was sent" (forAll times noFaultsAtAll)
      , testProperty "the fraction lost is the rate, at 1%, 5% and 10%" (once lostFraction)
      , testProperty "a burst is at most 3 datagrams, and all lengths come" (once burstLengths)
      , testProperty "a burst ends with its time: sent further apart than 3 datagrams take, losses are independent" (once burstTimes)
      , testProperty "a loss pattern is followed, then nothing is lost" lossPattern
      , testProperty "the delay and the jitter: within the range, and both ends of it" (once jitterRange)
      , testProperty "the rate spaces departures; the queue holds its octets and drops the next" (once queueing)
      , testProperty "the queue's size: bandwidth-delay products, at least 16 full datagrams" (once queueSizes)
      , testProperty "duplicates: a second copy, at a jitter of its own" (once duplicates)
      , testProperty "the MTU: a datagram of it passes, one octet more does not, and is no loss draw" (once mtu)
      ]
  , testProperty "faults of nothing leave the link as it was: the same datagrams at the same times" (once transparent)
  , testProperty "one seed twice: the same datagrams at the same times" (once deterministic)
  , testProperty "a run past its limit, and a link quiet before the run is over, are problems" (once overruns)
  , testProperty "a run that is over is over: nothing more to be acknowledged is sent" (once overIsOver)
  , testProperty "a datagram due as a timer is goes first: the client's PTO, due as the server's flight arrives, probes with its Finished" (once deliveryFirst)
  , testProperty "a run's name: read back at every point, and one not of the grid refused" (once seedNames)
  , testGroup "every octet once and in order, over within the bound"
      [ testProperty (poName p) (once (gridPoint p)) | p <- grid ]
  , testProperty "a long transfer: hundreds of datagrams lost, and no ACK names more than a few ranges" (once fewRanges)
  , testProperty "a client's probe that is also its first Handshake packet, lost: its PTO fires again" (once probeDiscardsInitial)
  , testProperty "the idle and handshake timers on, at the worst point: neither fires until the connection is idle" (once timersOn)
  , testProperty "nothing arrives: the server ends at its handshake deadline" (once nothingArrives)
  ]

------------------------------------------------------------------------
-- The link's own faults

ms :: Word64 -> Duration
ms = milliseconds

nanos :: Time -> Word64
nanos (Time t) = t

length' :: Duration -> Word64
length' (Duration d) = d

-- | A direction given datagrams, each a time and a size.
through :: Faults -> Word64 -> [(Time, Int)] -> ([Fate], LinkWay)
through f seed = go (newLinkWay f seed)
  where
    go d [] = ([], d)
    go d ((t, n) : rest) = let (x, d') = cross f t n d; (xs, end) = go d' rest in (x : xs, end)

-- | A full datagram without an MTU.
full :: Int
full = fullDatagram noFaults

-- | Full datagrams back to back at a rate.
dense :: Word64 -> Int -> [(Time, Int)]
dense rate n = [ (addDuration t0 (Duration (i * length' (serialisation rate full))), full) | i <- [0 .. fromIntegral n - 1] ]

tenMbit :: Word64
tenMbit = 1250000

times :: Gen [(Time, Int)]
times = do
  gaps <- listOf (choose (0, 5000000))
  sizes <- vectorOf (length gaps) (choose (1, 1500))
  pure (zip (map Time (scanl1 (+) (map (+ nanos t0) (take 1 gaps) ++ drop 1 gaps))) sizes)

noFaultsAtAll :: [(Time, Int)] -> Property
noFaultsAtAll sent = fst (through noFaults 1 sent) === [ Arrives [t] | (t, _) <- sent ]

lostFraction :: Property
lostFraction = conjoin
  [ counterexample (show (p, seed, lost)) (abs (fromIntegral lost / fromIntegral n - p) <= (0.01 :: Double))
  | p <- [0.01, 0.05, 0.1], seed <- [1 .. 3]
  , let lost = taLost (tally (snd (through noFaults { faLoss = LossRate p, faRate = Just tenMbit } seed (dense tenMbit n)))) ]
  where n = 20000 :: Int

-- | The runs of losses among a link's datagrams.
runsLost :: [Fate] -> [Int]
runsLost fates = [ length g | g@(Lost : _) <- group fates ]

-- | At a low rate two bursts seldom touch: a run past 3 would be two
-- in a row, so the pattern, not the fraction, is what is checked.
burstLengths :: Property
burstLengths =
  let runs = runsLost (fst (through noFaults { faLoss = LossRate 0.001, faRate = Just tenMbit } 1 (dense tenMbit 200000)))
  in counterexample (show (M.fromListWith (+) [ (r, 1 :: Int) | r <- runs ])) (nub (filter (`notElem` runs) [1, 2, 3]) === [] .&&. filter (> 3) runs === [])

-- | Datagrams 4 ms apart at 10 Mbit/s, where three full ones take 3.53
-- ms; 3 ms apart where the MTU is 1200, so that they take 2.88; and,
-- with no rate, 1 ms apart: every loss starts a burst, which is over by
-- the next.
burstTimes :: Property
burstTimes = conjoin
  [ counterexample (show (what, lost)) (abs (fromIntegral lost / fromIntegral n - starts) <= (0.005 :: Double))
  | (what, f, gap) <-
      [ ("4 ms at 10 Mbit/s", noFaults { faRate = Just tenMbit }, 4000000)
      , ("3 ms, an MTU of 1200", noFaults { faRate = Just tenMbit, faMtu = Just 1200 }, 3000000)
      , ("1 ms without a rate", noFaults, 1000000) ]
  , let sent = [ (Time (nanos t0 + i * gap), fullDatagram f) | i <- [1 .. fromIntegral n] ]
        lost = taLost (tally (snd (through f { faLoss = LossRate 0.1 } 1 sent))) ]
  where
    n = 40000 :: Int
    starts = 0.1 / 1.9

lossPattern :: [Bool] -> Property
lossPattern bs =
  let sent = [ (later t0 i, 100) | i <- [1 .. fromIntegral (length bs) + 5] ]
      fates = fst (through noFaults { faLoss = LossPattern bs } 1 sent)
  in map (== Lost) fates === bs ++ replicate 5 False

jitterRange :: Property
jitterRange =
  let f = noFaults { faDelay = ms 50, faJitter = ms 10 }
      sent = [ (later t0 i, 100) | i <- [1 .. 10000] ]
      late = [ nanos a - nanos t | ((t, _), Arrives [a]) <- zip sent (fst (through f 1 sent)) ]
  in length late === 10000 .&&. counterexample (show (minimum late, maximum late))
       (minimum late >= 50000000 && minimum late < 50100000 && maximum late <= 60000000 && maximum late > 59900000)

-- | 20 full datagrams at once into a queue of 12,000 octets: ten are
-- queued, each leaving 960 us after the one before; ten are dropped. Once
-- one has left there is room for one.
queueing :: Property
queueing =
  let f = noFaults { faRate = Just tenMbit, faQueue = QueueOctets 12000, faMtu = Just 1200 }
      most = fullDatagram f
      at us = Time (nanos t0 + us * 1000)
      (fates, d) = through f 1 (replicate 20 (t0, most) ++ [(at 959, most), (at 960, most), (at 960, 1), (at 50000, most)])
  in fates === [ Arrives [at (960 * i)] | i <- [1 .. 10] ] ++ replicate 10 Overflowed
                 ++ [Overflowed, Arrives [at (960 * 11)], Overflowed, Arrives [at 50960]]
     .&&. taOverflowed (tally d) === 12

queueSizes :: Property
queueSizes = conjoin
  [ queueOctets noFaults { faRate = Just tenMbit, faDelay = ms 50, faQueue = QueueBdp 1 } === Just 125000
  , queueOctets noFaults { faRate = Just tenMbit, faDelay = ms 50, faQueue = QueueBdp 4 } === Just 500000
  , queueOctets noFaults { faRate = Just tenMbit, faDelay = ms 1, faQueue = QueueBdp 4 } === Just 23552
  , queueOctets noFaults { faRate = Just tenMbit, faDelay = ms 1, faQueue = QueueBdp 4, faMtu = Just 1200 } === Just 19200
  , queueOctets noFaults { faRate = Just tenMbit } === Nothing
  , queueOctets noFaults { faDelay = ms 50, faQueue = QueueBdp 1 } === Nothing ]

duplicates :: Property
duplicates =
  let f = noFaults { faJitter = ms 10, faDuplicate = 0.05 }
      (fates, d) = through f 1 [ (later t0 i, 100) | i <- [1 .. 10000] ]
      twice = [ (a, b) | Arrives [a, b] <- fates ]
  in taDuplicated (tally d) === length twice
     .&&. counterexample (show (length twice)) (length twice > 400 && length twice < 600)
     .&&. counterexample "copies at the same jitter" (length (filter (uncurry (==)) twice) < 5)

mtu :: Property
mtu =
  let f = noFaults { faMtu = Just 1400, faLoss = LossPattern [False, True] }
      (fates, d) = through f 1 [(t0, 1400), (t0, 1401), (t0, 100), (t0, 100)]
  in fates === [Arrives [t0], TooLarge, Lost, Arrives [t0]] .&&. tally d === Tally 4 1 1 0 0

------------------------------------------------------------------------
-- The grid

-- | A link both ways, and how its bound is reckoned.
data Point = Point
  { poName  :: String
  , poDown  :: Faults         -- ^ what the server sends
  , poUp    :: Faults         -- ^ what the client sends
  , poBound :: Bound
  }

data Bound
  = Within !Int               -- ^ the bound with this many doublings of the PTO
  | CapOnly                   -- ^ the production limits alone

-- | neqo's ranges (0 to 50 ms, 0 to 10 ms of jitter, 1% and 10%, its
-- DSL link), with 5%, duplication and the MTUs ours. Jitter goes with a
-- rate: at an unlimited rate it reorders whole bursts far past the
-- packet threshold, so that corner is checked against the limits alone.
grid :: [Point]
grid =
  [ both "delay" 1 noFaults { faDelay = ms 50 }
  , both "near-1" 1 noFaults { faLoss = LossRate 0.01 }
  , both "near-10" 3 noFaults { faLoss = LossRate 0.1 }
  , both "far-5" 2 noFaults { faDelay = ms 50, faLoss = LossRate 0.05 }
  , both "mid-1" 1 (tenMbits 25 5 1) { faLoss = LossRate 0.01 }
  , both "mid-5" 2 (tenMbits 25 5 1) { faLoss = LossRate 0.05 }
  , both "mid-10" 3 (tenMbits 10 5 1) { faLoss = LossRate 0.1 }
  , both "worst" 3 (tenMbits 50 10 1) { faLoss = LossRate 0.1 }
  , both "jitter" 1 (tenMbits 50 10 4)
  , both "duplicates" 1 (tenMbits 25 10 4) { faDuplicate = 0.05 }
  , Point "dsl" (dsl 1000000 32768) (dsl 200000 8192) (Within 1)
  , Point "dsl-1" (dsl 1000000 32768) { faLoss = LossRate 0.01, faJitter = ms 10 } (dsl 200000 8192) { faLoss = LossRate 0.01, faJitter = ms 10 } (Within 1)
  , both "queue" 1 noFaults { faRate = Just tenMbit, faDelay = ms 10, faQueue = QueueOctets 19200 }
  , both "everything" 2 (tenMbits 25 10 1) { faLoss = LossRate 0.05, faDuplicate = 0.05 }
  , Point "narrow" (tenMbits 25 5 1) { faMtu = Just 1400, faLoss = LossRate 0.01 } (tenMbits 25 5 1) { faMtu = Just 1300, faLoss = LossRate 0.01 } (Within 1)
  , (both "scrambled" 1 noFaults { faDelay = ms 10, faJitter = ms 10, faLoss = LossRate 0.01 }) { poBound = CapOnly }
  ]
  where
    both name n f = Point name f f (Within n)
    tenMbits d j q = noFaults { faRate = Just tenMbit, faDelay = ms d, faJitter = ms j, faQueue = QueueBdp q }
    dsl rate q = noFaults { faRate = Just rate, faDelay = ms 50, faQueue = QueueOctets q }

fixedSeeds :: [Word64]
fixedSeeds = [1, 2, 3]

data Scenario = Transfer | Handshake | BothWays
  deriving (Eq, Show, Enum, Bounded)

scenarioName :: Scenario -> String
scenarioName s = case s of
  Transfer -> "transfer"
  Handshake -> "handshake"
  BothWays -> "both-ways"

-- | The streams of a scenario and their octets, 30 to 60 KiB each, drawn
-- from the seed: the client's four, each echoed; or two of the client's
-- echoed and a unidirectional stream from each side (a server's
-- bidirectional stream the core refuses, RFC 9114 Section 6.1).
streamsOf :: Scenario -> Word64 -> [(End, Word64, Int)]
streamsOf s seed = [ (e, sid, n) | ((e, sid), n) <- zip ids sizes ]
  where
    sizes = unGen (vectorOf 4 (choose (kib 30, kib 60))) (mkQCGen (fromIntegral seed)) 0
    ids = case s of
      Transfer -> [ (TheClient, 4 * i) | i <- [0 .. 3] ]
      Handshake -> []
      BothWays -> [(TheClient, 0), (TheClient, 4), (TheClient, 2), (TheServer, 3)]

-- | The larger direction's octets at the largest sizes.
octetsOf :: Scenario -> Double
octetsOf s = kib 60 * case s of
  Transfer -> 4
  Handshake -> 0
  BothWays -> 3

-- | Who ends up with a stream's octets: the side that sent them, if they
-- are echoed.
receiver :: End -> Word64 -> End
receiver e sid = if sid `mod` 4 < 2 then e else otherEnd e

-- | 'BothWays' has windows a transfer meets, so that MAX_DATA and
-- MAX_STREAM_DATA are among what is lost. An even seed sends nothing past
-- 1200 octets and searches for no MTU; an odd one searches up to 1472
-- (part 4e-iii).
setupFor :: Scenario -> Word64 -> (Faults, Faults) -> Setup
setupFor s seed (down, up) = defaultSetup
  { suCert = "rsa"   -- signatures of one length, so that a seed is one run (the plan's G6)
  , suSeed = 2 * seed + 1000
  , suInitialRtt = initialRtt (down, up)
  , suMaxDatagram = largestFor seed
  , suFaults = Just (seed, down, up)
  , suParams = if s == BothWays then (Just narrow, Just narrow) else (Nothing, Nothing) }
  where
    narrow = (csParameters defaultConnSettings)
      { tpInitialMaxData = kib 64, tpInitialMaxStreamDataBidiLocal = kib 24, tpInitialMaxStreamDataBidiRemote = kib 24, tpInitialMaxStreamDataUni = kib 24 }

largestFor :: Word64 -> Int
largestFor seed = if even seed then 1200 else 1472

-- | A setup on the grid's "everything" (10 Mbit/s, 25 ms and up to 10
-- more, 5% lost, 5% twice), its parameters kept, for the stream tests'
-- lossy variants (part 4d-iii).
onLossyLink :: Word64 -> Setup -> Setup
onLossyLink seed su = (setupFor Transfer seed (poDown p, poUp p)) { suParams = suParams su }
  where p = pointNamed "everything"

-- | Twice the round trip without queueing, at least the harness's 10 ms.
initialRtt :: (Faults, Faults) -> Duration
initialRtt fs = max (ms 10) (Duration (2 * roundTrip fs))

-- | The round trip without queueing, in nanoseconds.
roundTrip :: (Faults, Faults) -> Word64
roundTrip (down, up) = sum [ length' (faDelay f) + length' (faJitter f) | f <- [down, up] ]

------------------------------------------------------------------------
-- A run

data Outcome = Outcome
  { ouLink      :: Link
  , ouConfirmed :: Time
  , ouDone      :: Time
  , ouCheck     :: Property        -- ^ the echoes, the streams freed, no misuse, nothing closed
  , ouFlush     :: Flush           -- ^ the applications, for what a test does next
  }

-- | The handshake, then the scenario's streams, until everything has
-- arrived and nothing is owed; no event past the limit.
runScenario :: Setup -> [(End, Word64, Int)] -> Time -> IO Outcome
runScenario su streams limit = do
  l <- start su
  sa <- newIORef (newApp Server Echo 16384)
  ca <- newIORef (newApp Client Echo 16384)
  let apps = M.fromList [(TheServer, sa), (TheClient, ca)]
      app e outs = atomicModifyIORef' (apps M.! e) (step (Outputs outs))
      f = defaultFlush { fApp = app, fBound = 1000000 }
  flushWith f { fStop = Just bothConfirmed, fUntil = Just (min limit handshakeLimit) } l
  atConfirmed <- linkNow l
  ok <- bothConfirmed l
  -- a handshake that failed has said so
  unless (not ok) $ do
    forM_ streams $ \(e, sid, n) ->
      atomicModifyIORef' (apps M.! e) (step (Command (Put (StreamId sid) (payload sid n) True))) >>= feedInputs f l e
    let arrived = and <$> forM streams (\(e, sid, _) -> maybe False slFin . streamLog (StreamId sid) <$> readIORef (apps M.! receiver e sid))
        freed = null <$> mentioned l
        over = quiescent l >>= \q -> if not q then pure False else (&&) <$> arrived <*> freed
    flushWith f { fStop = Just (const over), fUntil = Just limit } l
  atDone <- linkNow l
  wrong <- forM [TheServer, TheClient] $ \e -> wrongEchoes <$> readIORef (apps M.! e) <*> pure [ (sid, n) | (e', sid, n) <- streams, receiver e' sid == e ]
  misused <- concat <$> mapM (fmap misuses . readIORef) [sa, ca]
  left <- mentioned l
  inFlight <- forM [TheServer, TheClient] $ \e -> (\c -> sum [ S.bytesInFlight (connSpace lvl c) | lvl <- [minBound ..] ]) <$> connOf l e
  closed <- concatMap closedWith <$> mapM (outputsOf l) [TheServer, TheClient]
  pure Outcome
    { ouLink = l, ouConfirmed = atConfirmed, ouDone = atDone, ouFlush = f
    , ouCheck = conjoin [ counterexample "closed" (closed === []), counterexample "echoes wrong" (concat wrong === [])
                        , counterexample "misuses" (misused === []), counterexample "streams still named" (left === [])
                        , counterexample "octets in flight at the end" (inFlight === [0, 0]) ] }
  where
    mentioned l = concat <$> forM [TheServer, TheClient] (\e -> do
      c <- connOf l e
      pure [ (e, sid, xs) | (_, sid, _) <- streams, let xs = connMentions sid c, not (null xs) ])

handshakeLimit, productionLimit :: Time
handshakeLimit = later t0 10000
productionLimit = later t0 30000

-- | Seconds of the link's clock, from the start.
elapsed :: Time -> Double
elapsed t = fromIntegral (length' (since t t0)) / 1e9

secondsIn :: Double -> Time
secondsIn s = addDuration t0 (Duration (ceiling (s * 1e9)))

-- | @m x PTO_max@: two PTOs, each doubled n times, the round trip with
-- both queues full or the initial RTT.
ptoTerm :: (Faults, Faults) -> Int -> Double
ptoTerm fs@(down, up) n = 2 * (3 * max rttMax (seconds (initialRtt fs)) + 0.025) * 2 ^ n
  where
    rttMax = fromIntegral (roundTrip fs) / 1e9 + sum [ fromIntegral q / fromIntegral r | f <- [down, up], Just r <- [faRate f], Just q <- [queueOctets f] ]
    seconds d = fromIntegral (length' d) / 1e9

-- | The bound (decided by the user, 2026-12-19): @2 x max (T_lossless,
-- T_mathis) + 2 x PTO_max@, T_mathis NewReno's time for the octets at
-- this loss rate and round trip, in the smaller of the datagrams that
-- the two directions carry, given the largest a side sends. (What goes
-- before the probe's ACK is smaller; the factor of 2 covers it.)
boundFor :: Point -> Scenario -> Int -> Double -> Double
boundFor p s largest lossless = case poBound p of
  CapOnly -> 30
  Within n -> min 30 (2 * max lossless mathis + ptoTerm fs n)
  where
    fs = (poDown p, poUp p)
    rate f = case faLoss f of
      LossRate x -> x
      LossPattern _ -> 0
    mathis = octetsOf s * (fromIntegral (roundTrip fs) / 1e9) * sqrt (max (rate (poDown p)) (rate (poUp p))) / (1.22 * fromIntegral (minimum (map (carried largest) [poDown p, poUp p])))

-- | The largest datagram a side ends up sending: the largest of the sizes
-- tried that the direction carries, given the largest it sends.
carried :: Int -> Faults -> Int
carried largest f = maximum (1200 : filter (<= min largest (fullDatagram f)) triedSizes)

-- | The sizes tried over IPv4, as the plan of part 4e lists them: not
-- 'probeSizes', so that a wrong list there does not move the bound.
triedSizes :: [Int]
triedSizes = [1472, 1464, 1392, 1352, 1252]

-- | One doubling more at near-10 for a seed not fixed (decided by the
-- user, 2026-12-22): with no delay the PTOs are all of the bound, and
-- four rounds lost in a row, by chance, pass it about once in 10,000
-- runs (both-ways/near-10/966952141).
allowing :: Word64 -> Point -> Point
allowing seed p = case poBound p of
  Within n | poName p == "near-10", seed `notElem` fixedSeeds -> p { poBound = Within (n + 1) }
  _ -> p

-- | The link without loss, duplication, reordering or a queue's end; its
-- MTU stays.
lossless1 :: Faults -> Faults
lossless1 f = noFaults { faMtu = faMtu f, faRate = faRate f, faDelay = Duration (length' (faDelay f) + length' (faJitter f)) }

-- | The lossless twin's own bound: the octets each way, sixteen round
-- trips for the handshake and both slow starts, two PTOs. The search
-- goes on once the octets have arrived: a round trip and a PTO for each
-- probe too large, three of a size.
twinLimit :: (Faults, Faults) -> Scenario -> Int -> Double
twinLimit fs@(down, up) s largest = min 30 (searching + sum [ octetsOf s / fromIntegral r | f <- [down, up], Just r <- [faRate f] ] + 16 * fromIntegral (roundTrip fs) / 1e9 + ptoTerm fs 0)
  where
    searching = fromIntegral (maximum [ 3 * length [ x | x <- triedSizes, x <= largest, x > fullDatagram f ] | f <- [down, up] ]) * (fromIntegral (roundTrip fs) / 1e9 + ptoTerm fs 0 / 2)

gridPoint :: Point -> Property
gridPoint p = ioProperty $ do
  only <- lookupEnv "HYPERDRIVE_LINK_SEED"
  random <- lookupEnv "HYPERDRIVE_LINK_RANDOM"
  case (only, random) of
    (Just wanted, _) -> case seedNamed wanted of
      Just (s, point, seed) -> if point == poName p then judge [(s, seed)] else pure (property True)
      Nothing -> pure (counterexample ("no such run: HYPERDRIVE_LINK_SEED=" ++ wanted) False)
    (_, Just n) -> case readMaybe n of
      Just k | k > 0 -> generate (vectorOf k (choose (1000, 1000000000))) >>= judge . allScenarios
      _ -> pure (counterexample ("not a number of seeds: HYPERDRIVE_LINK_RANDOM=" ++ n) False)
    _ -> do
      met <- newIORef []
      runs <- firstFailure [ oneRun p s seed (\ts -> modifyIORef met (ts ++)) | (s, seed) <- allScenarios fixedSeeds ]
      (runs .&&.) . faultsMet p <$> readIORef met
  where
    allScenarios seeds = [ (s, seed) | s <- [minBound ..], seed <- seeds ]
    judge runs = firstFailure [ oneRun p s seed (const (pure ())) | (s, seed) <- runs ]

-- | A run by its name, @scenario/point/seed@, its point in the grid.
seedNamed :: String -> Maybe (Scenario, String, Word64)
seedNamed wanted = case [ (s, point, seed) | (name, '/' : rest) <- [break (== '/') wanted], (point, '/' : digits) <- [break (== '/') rest]
                                           , Just seed <- [readMaybe digits], point `elem` map poName grid
                                           , s <- [minBound ..], scenarioName s == name ] of
  [run] -> Just run
  _ -> Nothing

-- | On the fixed seeds, each fault a point has did something: a link
-- without faults would pass all else. A queue given in octets is there
-- to overflow.
faultsMet :: Point -> [Tally] -> Property
faultsMet p met = conjoin
  [ counterexample (what ++ ", but none was") (sum (map count met) > 0)
  | (what, True, count) <-
      [ ("datagrams are to be lost", or [ x > 0 | f <- fs, LossRate x <- [faLoss f] ], taLost)
      , ("datagrams are to be duplicated", any ((> 0) . faDuplicate) fs, taDuplicated)
      , ("the queue is to overflow", or [ True | f <- fs, QueueOctets _ <- [faQueue f] ], taOverflowed)
      , ("path MTU probes are to be too large", any (isJust . faMtu) fs, taTooLarge) ] ]
  where
    fs = [poDown p, poUp p]

-- | The first of the runs to fail. Each is judged before the next
-- begins: a property not yet judged holds its run's link and records,
-- some megabytes each.
firstFailure :: [IO Property] -> IO Property
firstFailure [] = pure (property True)
firstFailure (run : more) = do
  p <- run
  r <- quickCheckWithResult stdArgs { chatty = False, maxSuccess = 1 } p
  if isSuccess r then firstFailure more else pure p

-- | One run, its faults' tallies handed on.
oneRun :: Point -> Scenario -> Word64 -> ([Tally] -> IO ()) -> IO Property
oneRun p s seed told = do
  let fs = (poDown p, poUp p)
      twins = (lossless1 (poDown p), lossless1 (poUp p))
      streams = streamsOf s seed
      name = scenarioName s ++ "/" ++ poName p ++ "/" ++ show seed
  twin <- runScenario (setupFor s seed twins) { suInitialRtt = initialRtt fs } streams (secondsIn (twinLimit twins s (largestFor seed)))
  twinOk <- linkOk (ouLink twin)
  let bound = boundFor (allowing seed p) s (largestFor seed) (elapsed (ouDone twin))
  out <- runScenario (setupFor s seed fs) streams (min productionLimit (secondsIn bound))
  met <- tallies (ouLink out)
  told (map snd met)
  recs <- length <$> records (ouLink out)
  report <- lookupEnv "HYPERDRIVE_LINK_REPORT"
  forM_ report $ \file -> appendFile file (unwords
    [name, "confirmed", show (elapsed (ouConfirmed out)), "done", show (elapsed (ouDone out)), "bound", show bound, "twin", show (elapsed (ouDone twin))
    , "twin-limit", show (twinLimit twins s (largestFor seed)), "datagrams", show recs, show (map snd met)] ++ "\n")
  problems <- linkProblems (ouLink out)
  ok <- linkOk (ouLink out)
  pure $ counterexample ("HYPERDRIVE_LINK_SEED=" ++ name ++ "\nconfirmed at " ++ show (elapsed (ouConfirmed out)) ++ " s, over at "
                          ++ show (elapsed (ouDone out)) ++ " s, the bound " ++ show bound ++ " s\n" ++ show met ++ concatMap ('\n' :) problems) $
    counterexample "the lossless twin" (ouCheck twin .&&. twinOk) .&&. ouCheck out .&&. ok
      .&&. counterexample "confirmed before the link's delay allows" (since (ouConfirmed out) t0 >= Duration (2 * sum [ length' (faDelay f) | f <- [poDown p, poUp p] ]))

------------------------------------------------------------------------
-- The harness on the faults

pointNamed :: String -> Point
pointNamed name = case [ p | p <- grid, poName p == name ] of
  p : _ -> p
  [] -> error ("no point " ++ name)

-- | What a run delivered: when each datagram was sent and how long it
-- was, and when and to whom each went, in order.
traceOf :: Setup -> IO ([(End, Time, Int)], [(Time, End, Int)], Property)
traceOf su = do
  out <- runScenario su (streamsOf Transfer 1) productionLimit
  rs <- records (ouLink out)
  ds <- deliveredAt (ouLink out)
  ok <- linkOk (ouLink out)
  pure ([ (rFrom r, rTime r, B.length (rBytes r)) | r <- rs ], [ (t, e, B.length d) | (t, e, d) <- ds ], ouCheck out .&&. ok)

transparent :: Property
transparent = ioProperty $ do
  let su = setupFor Transfer 1 (noFaults, noFaults)
  (s1, d1, ok1) <- traceOf su
  (s2, d2, ok2) <- traceOf su { suFaults = Nothing }
  pure (ok1 .&&. ok2 .&&. length d1 > 100 .&&. s1 === s2 .&&. d1 === d2)

deterministic :: Property
deterministic = ioProperty $ do
  let p = pointNamed "everything"
      su = setupFor Transfer 1 (poDown p, poUp p)
  (s1, d1, ok1) <- traceOf su
  (s2, d2, ok2) <- traceOf su
  pure (ok1 .&&. ok2 .&&. length d1 > 100 .&&. s1 === s2 .&&. d1 === d2)

-- | The checks the bound rests on: a run given less time than its link's
-- delay allows, and one waiting for what never comes.
overruns :: Property
overruns = ioProperty $ do
  let p = pointNamed "delay"
      su = setupFor Transfer 1 (poDown p, poUp p)
  short <- runScenario su (streamsOf Transfer 1) (later t0 500)
  ended <- linkNow (ouLink short)
  late <- linkProblems (ouLink short)
  _ <- shutdown (ouLink short)
  l <- start su
  flushWith defaultFlush { fStop = Just (const (pure False)) } l
  quiet <- linkProblems l
  _ <- shutdown l
  pure $ counterexample (show (late, quiet)) $
    [ takeWhile (/= ',') x | x <- late ] === ["not over by Just (Time 1500000000)"] .&&. ended <= later t0 500
    .&&. quiet === ["the link went quiet before the run was over"]

-- | 3 MiB echoed, one datagram in twenty lost. A number lost is a gap for
-- good, so the ranges of an ACK must be only those the peer has not seen
-- in one before: 4 or 5 here, not the 64 of the cap (the full review of
-- step 4, L3).
fewRanges :: Property
fewRanges = ioProperty $ do
  let way = noFaults { faDelay = ms 5, faLoss = LossRate 0.05 }
      su = (setupFor Transfer 2 (way, way)) { suInitialRtt = ms 20 }
  out <- runScenario su [(TheClient, 0, kib 3072)] (later t0 120000)
  met <- tallies (ouLink out)
  rs <- records (ouLink out)
  ok <- linkOk (ouLink out)
  let named e = [ length ranges | r <- rs, rFrom r == e, k <- rPkts r, Just fs <- [pkFrames k], Ack _ _ ranges _ <- fs ]
      most = [ maximum (0 : named e) | e <- [TheServer, TheClient] ]
  pure $ counterexample (show (map snd met, most)) $ conjoin
    [ ouCheck out, ok
    , counterexample "many lost each way" (all ((> 100) . taLost . snd) met)
    , counterexample "few ranges" (all (<= 10) most) ]

-- | The link left to itself after a run: what is still in flight on it
-- arrives, and no ack-eliciting packet follows.
overIsOver :: Property
overIsOver = ioProperty $ do
  let p = pointNamed "worst"
  out <- runScenario (setupFor Transfer 1 (poDown p, poUp p)) (streamsOf Transfer 1) productionLimit
  before <- length <$> records (ouLink out)
  flushWith (ouFlush out) (ouLink out)
  after' <- drop before <$> records (ouLink out)
  ok <- linkOk (ouLink out)
  let more = [ r | r <- after', any (any S.isAckEliciting . fromMaybe [] . pkFrames) (rPkts r) ]
  pure (ouCheck out .&&. ok .&&. counterexample (show more) (null more))

-- | 15 ms each way and an initial RTT of 10 ms: the server's flight
-- arrives at 30 ms, when the client's first PTO is due. The flight goes
-- first, so what the client sends then has its Finished, and its
-- connection IDs with it; the timer first would send an Initial alone.
deliveryFirst :: Property
deliveryFirst = ioProperty $ do
  let way = noFaults { faDelay = ms 15 }
  out <- runScenario (setupFor Handshake 1 (way, way)) { suInitialRtt = ms 10 } [] productionLimit
  sent <- records (ouLink out)
  ok <- linkOk (ouLink out)
  let first = take 1 [ rPkts r | r <- sent, rFrom r == TheClient, rTime r == later t0 30 ]
      before = [ rTime r | r <- sent, rFrom r == TheClient, rTime r < later t0 30 ]
  pure (ouCheck out .&&. ok .&&. all (== t0) before
        .&&. map (map pkLevel) first === [[S.InitialSpace, S.HandshakeSpace, S.ApplicationSpace]]
        .&&. [ () | [_, _, p] <- first, NewConnectionId {} <- fromMaybe [] (pkFrames p) ] === [(), (), ()])

seedNames :: Property
seedNames = conjoin
  [ conjoin [ seedNamed (scenarioName s ++ "/" ++ poName p ++ "/7") === Just (s, poName p, 7) | s <- [minBound ..], p <- grid ]
  , map seedNamed ["transfer/worse/7", "transfers/worst/7", "transfer/worst/x", "transfer/worst", ""] === replicate 5 Nothing ]

-- | Found by a random seed (transfer/near-10/501616020). The server's
-- first datagram is lost, and its flight sent again arrives as the
-- client's own PTO is due: the client owes probes at Initial, and the
-- datagram that carries one carries its Finished too, which discards the
-- Initial keys and with them the probes owed. Counting that datagram as
-- a probe all the same left -1 owed, and loss recovery's timer, which
-- waits for none owed, never fired again. That datagram is lost.
probeDiscardsInitial :: Property
probeDiscardsInitial = ioProperty $ do
  let su = setupFor Transfer 1 (noFaults { faLoss = LossPattern [True] }, noFaults { faLoss = LossPattern [False, True] })
  out <- runScenario su (streamsOf Transfer 1) productionLimit
  owed <- mapM (fmap connProbesOwed . connOf (ouLink out)) [TheServer, TheClient]
  ok <- linkOk (ouLink out)
  pure (owed === [0, 0] .&&. ouCheck out .&&. ok .&&. counterexample (show (ouDone out)) (elapsed (ouDone out) < 1))

-- | The production idle timeout and handshake deadline: the run ends
-- with neither, and the connection left alone then ends by the idle
-- timeout, at both sides, no sooner than 30 s after its last datagram
-- was delivered to that side.
timersOn :: Property
timersOn = ioProperty $ do
  let p = pointNamed "worst"
      su = (setupFor Transfer 1 (poDown p, poUp p)) { suIdle = (30000, 30000), suHandshake = Just (ms 10000) }
  out <- runScenario su (streamsOf Transfer 1) productionLimit
  let l = ouLink out
  clearFaults l
  flushWith (ouFlush out) l
  ended <- linkNow l
  closes <- mapM (fmap closedWith . outputsOf l) [TheServer, TheClient]
  problems <- linkProblems l
  _ <- shutdown l
  pure $ ouCheck out .&&. closes === [[IdleTimeout], [IdleTimeout]] .&&. problems === []
    .&&. counterexample (show (ouDone out, ended)) (elapsed ended >= elapsed (ouDone out) + 29)

-- | Every datagram lost but the client's first, which makes the server:
-- its deadline is all that ends it.
nothingArrives :: Property
nothingArrives = ioProperty $ do
  let su = (setupFor Handshake 1 (noFaults { faLoss = LossRate 1 }, noFaults { faLoss = LossPattern (False : replicate 1000 True) })) { suIdle = (0, 30000), suHandshake = Just (ms 10000) }
  l <- start su
  flushWith defaultFlush { fBound = 10000, fStop = Just (fmap (not . null . closedWith) . (`outputsOf` TheServer)) } l
  at <- linkNow l
  closes <- closedWith <$> outputsOf l TheServer
  got <- delivered l
  _ <- shutdown l
  pure (closes === [HandshakeTimeout] .&&. at === handshakeLimit .&&. map fst got === [TheServer])

