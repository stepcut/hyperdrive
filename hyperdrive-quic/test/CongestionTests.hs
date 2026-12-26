-- | Congestion control (step 4, part 4c-i): NewReno's window
-- ('Hyperdrive.QUIC.Congestion') on its own, and persistent congestion
-- as 'Hyperdrive.QUIC.Recovery' establishes it, pinned by RFC 9002
-- Section 7.6.3's example (docs/quic-design.md, "Plan: part 4c").
module CongestionTests (congestionTests) where

import Data.List (foldl', sort)
import Data.Maybe (isJust, isNothing)
import Data.Word (Word64)
import Hyperdrive.QUIC.Congestion (Congestion(..), SendStop(..))
import qualified Hyperdrive.QUIC.Congestion as CC
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (SentPacket(..), SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

congestionTests :: TestTree
congestionTests = testGroup "congestion control (step 4, part 4c-i)"
  [ testGroup "NewReno"
    [ testProperty "the initial window: 12,000 at 1200, 14,720 at 1472; the minimum two datagrams (Section 7.2)" (once initialWindows)
    , testProperty "slow start: each acknowledged packet's octets" (once slowStartGrows)
    , testProperty "a congestion event: half, a recovery period; a loss sent within it or an ACK of a packet sent before it changes nothing" (once recoveryPeriod)
    , testProperty "congestion avoidance: about a datagram a window acknowledged, the remainder kept and reset by a reduction" (once avoidance)
    , testProperty "halvings to the minimum, 12,000 to 6,000 to 3,000 to 2,400, and no lower" (once halvings)
    , testProperty "application-limited: no growth" (once limitedNoGrowth)
    , testProperty "persistent congestion: the minimum window, no recovery period, no remainder" (once persistentCollapse)
    , testProperty "a new datagram size: the window at least its minimum, otherwise as it was (part 4e)" (once newDatagramSize)
    , testProperty "the application-limited verdict's branches (Chromium's rule; Section 7.8)" (once verdict)
    ]
  , testGroup "persistent congestion (Section 7.6)"
    [ testProperty "Section 7.6.3's example: established; the RTT estimate restarts" (once example763)
    , testProperty "the span exactly the duration: not established; a nanosecond more: established (\"exceeds\")" (once boundary)
    , testProperty "a packet between acknowledged breaks the run" (once gapBreaks)
    , testProperty "only packets sent after the first RTT sample count" (once afterFirstSample)
    , testProperty "only packets sent after confirmation count; none before it" (once afterConfirmation)
    , testProperty "the application space only" (once appSpaceOnly)
    , testProperty "only ack-eliciting packets are its ends" (once elicitingEnds)
    , testProperty "a path MTU probe is neither of its ends, and does not break the run (part 4e)" (once (probeInRun (S.CarriedMtuProbe mds)))
    , testProperty "nor is a challenge (step 5, part 5e)" (once (probeInRun S.CarriedChallenge))
    , testProperty "after it, the next sample is a first: min_rtt, smoothed_rtt and rttvar from it (s2n-quic's restart)" (once restartSample)
    ]
  , testGroup "the pacer (step 4, part 4c-ii)"
    [ testProperty "the capacity: 2 ms at 1.25 x window / smoothed_rtt, at least the initial window, at most 256 datagrams" (once capacity)
    , testProperty "the refill: full at first, at the rate, capped at the capacity; no overflow" (once refill)
    , testProperty "the wait: until the bucket holds its capacity, never under 1 ms" (once readyAt)
    , testProperty "pacing on from a smoothed RTT of 1 ms, with the setting" (once pacingOn)
    ]
  ]

------------------------------------------------------------------------
-- NewReno

mds :: Int
mds = 1200

-- | A packet in flight, sent at the time given, of a datagram's size.
pkt :: Word64 -> Time -> SentPacket
pkt n t = SentPacket n t True Nothing [] mds True False Nothing S.firstContext

at :: Word64 -> Time
at ms = Time (1000000000 + ms * 1000000)

initialWindows :: Property
initialWindows = conjoin
  [ CC.initialWindow 1200 === 12000, CC.initialWindow 1472 === 14720, CC.initialWindow 10000 === 20000
  , CC.minimumWindow 1200 === 2400, ccWindow (CC.newReno 1200) === 12000 ]

slowStartGrows :: Property
slowStartGrows =
  let c = CC.onAcked False [pkt 0 (at 0), pkt 1 (at 0)] (CC.newReno mds)
      notInFlight = CC.onAcked False [(pkt 2 (at 0)) { sentInFlight = False }] (CC.newReno mds)
  in conjoin [ ccWindow c === 12000 + 2 * mds, ccWindow notInFlight === 12000 ]

recoveryPeriod :: Property
recoveryPeriod =
  let c1 = CC.onCongestionEvent (at 100) (at 50) (CC.newReno mds)
      again = CC.onCongestionEvent (at 120) (at 90) c1
      before = CC.onAcked False [pkt 0 (at 80)] c1
      after = CC.onAcked False [pkt 1 (at 150)] c1
      newer = CC.onCongestionEvent (at 200) (at 150) c1
  in conjoin
       [ counterexample "half, the recovery start, ssthresh" ((ccWindow c1, ccSsthresh c1, ccRecoveryFrom c1) === (6000, Just 6000, Just (at 100)))
       , counterexample "a loss sent within the period: nothing" (again === c1)
       , counterexample "an ACK of a packet sent before the start: nothing" (before === c1)
       , counterexample "an ACK of one sent after: congestion avoidance's growth" (ccWindow after === 6000 + mds * mds `div` 6000)
       , counterexample "a loss sent after the start: a new period" ((ccWindow newer, ccRecoveryFrom newer) === (3000, Just (at 200))) ]

avoidance :: Property
avoidance =
  let c0 = (CC.onCongestionEvent (at 10) (at 0) (CC.newReno mds))
      -- a window's worth of datagrams acknowledged, one by one
      acked c n = CC.onAcked False [pkt n (at 100)] c
      c1 = foldl' acked c0 [0 .. 4]
      reduced = CC.onCongestionEvent (at 200) (at 150) c1
  in conjoin
       [ counterexample "not slow start" (CC.slowStart c0 === False)
       -- at most a datagram (Section 7.3.3), a little less as the window
       -- grows on the way
       , counterexample ("a window acknowledged: about one datagram more: " ++ show c1)
           (ccWindow c1 - ccWindow c0 <= mds .&&. ccWindow c1 - ccWindow c0 >= mds * 9 `div` 10)
       , counterexample "the remainder kept" (ccPending c1 > 0)
       , counterexample "a reduction resets it" (ccPending reduced === 0) ]

halvings :: Property
halvings =
  let event (c, t) = (CC.onCongestionEvent (at t) (at t) c, t + 10)
      ws = map (ccWindow . fst) (take 5 (iterate event (CC.newReno mds, 10)))
  in ws === [12000, 6000, 3000, 2400, 2400]

limitedNoGrowth :: Property
limitedNoGrowth = CC.onAcked True [pkt 0 (at 0)] (CC.newReno mds) === CC.newReno mds

persistentCollapse :: Property
persistentCollapse =
  let c0 = foldl' (\c n -> CC.onAcked False [pkt n (at 100)] c) (CC.onCongestionEvent (at 10) (at 0) (CC.newReno mds)) [0 .. 2]
      c1 = CC.onPersistentCongestion c0
  in conjoin [ counterexample "a remainder before" (ccPending c0 > 0)
             , (ccWindow c1, ccRecoveryFrom c1, ccPending c1) === (2400, Nothing, 0) ]

-- | RFC 9002 Section 7.2's minimum follows the size; the window is not
-- raised to the new initial one, and growth is by the new size.
newDatagramSize :: Property
newDatagramSize =
  let small = (CC.newReno mds) { ccWindow = 2400, ccSsthresh = Just 2400, ccPending = 5 }
      grown = CC.onMtu 1472 small
      c1 = CC.onCongestionEvent (at 10) (at 0) (CC.newReno mds)
  in conjoin
       [ counterexample "raised to the minimum" (grown === small { ccMds = 1472, ccWindow = 2944 })
       , counterexample "the initial window left" (ccWindow (CC.onMtu 1472 (CC.newReno mds)) === 12000)
       , counterexample "a recovery period kept" (CC.onMtu 1472 c1 === c1 { ccMds = 1472 })
       , counterexample "the next minimum" (ccWindow (CC.onPersistentCongestion grown) === 2944) ]

verdict :: Property
verdict =
  let ss = CC.newReno mds                                         -- slow start, window 12,000
      ca = CC.onCongestionEvent (at 10) (at 0) (CC.newReno mds)   -- avoidance, window 6,000
  in conjoin
       [ counterexample "held by the window, the pacer, the burst limit: not limited"
           (map (\st -> CC.applicationLimited st 0 ss) [Window, Pacer, Burst] === [False, False, False])
       , counterexample "slow start: half the window in flight is not limited, less is"
           ((CC.applicationLimited Drained 6000 ss, CC.applicationLimited Drained 5999 ss) === (False, True))
       , counterexample "avoidance: three datagrams of room is not limited, more is"
           ((CC.applicationLimited Drained 2400 ca, CC.applicationLimited Drained 2399 ca) === (False, True))
       , counterexample "the allowance is limited" (CC.applicationLimited Allowance 0 ss === True) ]

------------------------------------------------------------------------
-- Persistent congestion, on 'Recovery'

-- | Section 7.6.3's events in 300 ms units: packet 0 at 0 ms acknowledged
-- at 200 ms (the first sample, so the PTO period is 600 ms, two units:
-- 200 + 4 x 100, no max_ack_delay); then the packets given (send time
-- in ns after 't0', ack-eliciting), a last packet at the time given, and
-- at 60 ms after it an ACK of the last and of the numbers given. The
-- result: the Recovery after, the duration that ACK left (3 PTOs).
data Case = Case
  { cSpace     :: SpaceKind
  , cConfirmed :: Maybe Word64       -- ^ ns after t0
  , cFirstAck  :: Word64             -- ^ ms: packet 0's ACK, the first sample
  , cSends     :: [(Word64, Bool)]   -- ^ ns after t0, ack-eliciting
  , cLast      :: Word64             -- ^ ns after t0
  , cAlso      :: [Word64]           -- ^ acknowledged with the last
  , cProbes    :: [(Word64, S.Carried)] -- ^ the probes among them, by number
  }

t0 :: Word64
t0 = 1000000000

ms :: Word64 -> Word64
ms = (* 1000000)

ctxFor :: Maybe Word64 -> R.Context
ctxFor conf = R.Context
  { R.ctxServer = True, R.ctxConfirmed = Time . (t0 +) <$> conf, R.ctxHandshakeKeys = True
  , R.ctxPeerValidated = True, R.ctxMaxAckDelay = Duration 0, R.ctxCanProbe = const True, R.ctxSendStop = Drained }

run :: Case -> (R.Recovery, Integer)
run c =
  let k = cSpace c
      ctx = ctxFor (cConfirmed c)
      life = Duration 3600000000000
      send (sps, r) (t, el) =
        let sp = S.spaceIn k sps
            carried = [ k | (n, k) <- cProbes c, n == S.nextPacketNumber sp ]
            sp' = S.packetSentCarrying S.firstContext (Time (t0 + t)) el Nothing mds carried sp
            sps' = S.withSpace k sp' sps
        in (sps', R.onPacketSent ctx (Time (t0 + t)) k el el sps' r)
      start = send (S.newSpaces, R.newRecovery (milliseconds 333) (CC.newReno mds)) (0, True)
      ack (sps, r) t pns = case R.onAckReceived ctx (Time (t0 + t)) k (maximum pns) (Duration 0) (ranges pns) life sps r of
        Right (_, sps', r') -> (sps', r')
        Left e -> error (show e)
      s1 = ack start (ms (cFirstAck c)) [0]
      s2 = foldl' send s1 (cSends c ++ [(cLast c, True)])
      lastN = fromIntegral (length (cSends c)) + 1
      (_, r3) = ack s2 (cLast c + ms 60) (lastN : cAlso c)
      Duration p = R.ptoPeriod (Duration 0) r3
  in (r3, 3 * toInteger p)

ranges :: [Word64] -> [(Word64, Word64)]
ranges = foldl' add [] . sort
  where
    add ((lo, hi) : rest) pn | pn == hi + 1 = (lo, pn) : rest
    add rs pn = (pn, pn) : rs

-- | Established: the RTT estimate restarted, the window at the minimum,
-- or a datagram above it: B.8 clears the recovery start before B.5
-- takes the same ACK, so its packet grows the window in slow start
-- unless the sender was application-limited.
established :: R.Recovery -> Bool
established r = isNothing (R.firstRttSample r) && ccWindow (R.congestion r) <= CC.minimumWindow mds + mds

-- | Section 7.6.3's: packets 1 to 6 at units 1 to 6, 7 at unit 8, the
-- last at unit 12, all ack-eliciting, confirmed before.
table :: Case
table = Case ApplicationSpace (Just 0) 200 [ (ms (300 * u), True) | u <- [1 .. 6] ++ [8] ] (ms 3600) [] []

example763 :: Property
example763 =
  let (r, d) = run table
  in counterexample (show (r, d)) $ conjoin
       [ counterexample "the span 2100 ms exceeds the duration" (2100000000 > d)
       , counterexample "established" (established r) ]

-- | The duration does not depend on the packets lost, only on the two
-- samples; so it is read from a first run, and the span set to it.
boundary :: Property
boundary =
  let (_, d) = run table
      withSpan s = table { cSends = [ (ms 300, True), (ms 600, True), (ms 300 + fromInteger s, True) ] }
      (rEq, d') = run (withSpan d)
      (rMore, _) = run (withSpan (d + 1))
  in conjoin [ d' === d, counterexample "exactly the duration" (not (established rEq)), counterexample "a nanosecond more" (established rMore) ]

gapBreaks :: Property
gapBreaks = let (r, _) = run table { cAlso = [4] } in counterexample (show r) (not (established r) .&&. isJust (R.firstRttSample r))

afterFirstSample :: Property
afterFirstSample =
  -- packet 1 sent before the first sample (at 200 ms): without it the
  -- span is 600 to 2400 ms, under the duration
  let early = table { cSends = (ms 100, True) : drop 1 (cSends table) }
      (r, d) = run early
  in counterexample (show d) (1800000000 < d .&&. not (established r))

afterConfirmation :: Property
afterConfirmation =
  let (rLate, _) = run table { cConfirmed = Just (ms 1000) }
      (rNone, _) = run table { cConfirmed = Nothing }
  in conjoin [ counterexample "confirmed at 1 s: 1200 to 2400 ms" (property (not (established rLate)))
             , counterexample "not confirmed" (property (not (established rNone))) ]

appSpaceOnly :: Property
appSpaceOnly = let (r, _) = run table { cSpace = HandshakeSpace } in property (not (established r))

elicitingEnds :: Property
elicitingEnds =
  let sends = [ (ms (300 * u), True) | u <- [1 .. 6] ] ++ [(ms 2400, False)]
      (r, _) = run table { cSends = sends }
  in counterexample "the last lost not ack-eliciting: 300 to 1800 ms" (not (established r))

-- | Packets 1 to 7 are lost at 300 to 1800 and 2400 ms, over the
-- duration from the first to the last only.
probeInRun :: S.Carried -> Property
probeInRun kind =
  let with ns = established (fst (run table { cProbes = [ (n, kind) | n <- ns ] }))
  in conjoin
       [ counterexample "one between: established" (with [4])
       , counterexample "the first: not" (not (with [1]))
       , counterexample "the last: not" (not (with [7])) ]

restartSample :: Property
restartSample =
  let (r, _) = run table
      ctx = ctxFor (Just 0)
      k = ApplicationSpace
      -- a fresh space with one packet sent at 4000 ms and acknowledged at
      -- 4050 ms: a 50 ms sample on the restarted estimate
      sp = S.packetSentCarrying S.firstContext (Time (t0 + ms 4000)) True Nothing mds [] (S.newSpace k)
      sps = S.withSpace k sp S.newSpaces
  in case R.onAckReceived ctx (Time (t0 + ms 4050)) k 0 (Duration 0) [(0, 0)] (Duration 3600000000000) sps r of
       Left e -> counterexample (show e) False
       Right (_, _, r') ->
         conjoin [ property (established r)
                 , (R.minRtt r', R.smoothedRtt r', R.rttVar r') === (milliseconds 50, milliseconds 50, milliseconds 25)
                 , R.firstRttSample r' === Just (Time (t0 + ms 4050)) ]

------------------------------------------------------------------------
-- The pacer

-- | A Recovery whose smoothed RTT is the one given (its initial RTT,
-- before a sample) and whose window is the octets given.
paced :: Duration -> Int -> R.Recovery
paced srtt w = R.newRecovery srtt (CC.newReno mds) { ccWindow = w }

capacity :: Property
capacity = conjoin
  [ counterexample "the initial window, the floor" (R.pacerCapacity (paced (Duration 6250000) 12000) === 12000)
  , counterexample "2 ms at the rate" (R.pacerCapacity (paced (milliseconds 50) 1000000) === 50000)
  , counterexample "256 datagrams, the ceiling" (R.pacerCapacity (paced (milliseconds 1) 100000000) === 256 * mds) ]

refill :: Property
refill =
  let r0 = R.pacerRefill (at 0) (paced (milliseconds 50) 1000000)
      spent = R.pacerSpend 50000 r0
      -- the rate: 1.25 x 1,000,000 / 50 ms, 25 octets a microsecond
      r1 = R.pacerRefill (at 1) spent
      r2 = R.pacerRefill (at 1000000000) spent
      -- partly spent, then a long gap: capped at the capacity, not the
      -- tokens left plus a full refill
      r3 = R.pacerRefill (at 1000000000) (R.pacerSpend 10000 r0)
      -- the clock going backwards refills nothing (G6)
      back = R.pacerRefill (at 0) (R.pacerSpend 10000 (R.pacerRefill (at 5) r0))
  in conjoin
       [ counterexample "full at first" (R.pacerTokens r0 === 50000)
       , counterexample "spent" (R.pacerTokens spent === 0)
       , counterexample "a millisecond's tokens" (R.pacerTokens r1 === 25000)
       , counterexample "capped, and no overflow over a long gap" (R.pacerTokens r2 === 50000)
       , counterexample "capped when partly spent" (R.pacerTokens r3 === 50000)
       , counterexample "time going backwards: nothing" (R.pacerTokens back === 40000) ]

readyAt :: Property
readyAt =
  let r0 = R.pacerRefill (at 0) (paced (milliseconds 50) 1000000)
      empty = R.pacerSpend 50000 r0
      nearly = R.pacerSpend 10 r0
  in conjoin
       [ counterexample "the capacity's time: 2 ms" (R.pacerReadyAt (at 0) 1000000 empty === at 2)
       , counterexample "a few octets short: 1 ms, the floor" (R.pacerReadyAt (at 0) 1000000 nearly === at 1)
       -- 1.25 x 1,000,000 / 50 ms is 25 octets a microsecond: 30,000
       -- octets of window's room take 1.2 ms
       , counterexample "the window's room, less than the capacity"
           (R.pacerReadyAt (at 0) 30000 empty === addDuration (at 0) (Duration 1200000))
       -- at 3,000,000 a window, 75 octets a microsecond: 100,000 octets take
       -- 1,333,333.3 ns, rounded up (Fable's review of 4c-ii, G2)
       , counterexample "rounded up"
           (R.pacerReadyAt (at 0) 100000 (R.pacerSpend 150000 (R.pacerRefill (at 0) (paced (milliseconds 50) 3000000)))
              === addDuration (at 0) (Duration 1333334)) ]

pacingOn :: Property
pacingOn = conjoin
  [ R.pacingOn True (paced (milliseconds 1) 12000) === True
  , R.pacingOn True (paced (Duration 999999) 12000) === False
  , R.pacingOn False (paced (milliseconds 50) 12000) === False ]
