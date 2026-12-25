-- | Paths (docs/quic-design.md, step 5, part 5d): the recovery contexts
-- they send in, one by one; 'RecoveryTests' has them under random events
-- against the model.
module PathTests (pathTests) where

import Data.List (sort)
import Data.Maybe (fromMaybe, isNothing)
import Data.Word (Word64)
import Hyperdrive.QUIC.Congestion (Congestion(..), SendStop(..))
import qualified Hyperdrive.QUIC.Congestion as CC
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (Carried(..), ContextId(..), SentPacket(..), SpaceKind(..), Spaces)
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)
import Thunks (thunkPaths)

pathTests :: TestTree
pathTests = testGroup "paths (step 5, part 5d)"
  [ testGroup "recovery contexts (part 5d-ii)"
    [ testProperty "a new address: the initial RTT and window, the PTO's count from 0, the room its own (Section 9.4)" (once newAddress)
    , testProperty "another before anything is acknowledged: the same context; after an ACK, even a late one: a new one" (once whileFresh)
    , testProperty "an ACK or a loss of a packet of the path before: out of its own flight, no RTT sample, no window changed" (once oldPackets)
    , testProperty "each packet lost by its own context's RTT" (once ownDelay)
    , testProperty "back to a path: its RTT, window and flight as they were" (once goingBack)
    , testProperty "persistent congestion: a packet of another context between breaks the run" (once persistentAcross)
    , testProperty "a context goes when no path names it and nothing of it is in flight; its number is not used again" (once forgotten)
    , testProperty "a space's count of a context goes with its last packet in flight, however that leaves" (once countGoes)
    , testProperty "no thunk in what is kept, after moves, ACKs and losses" (once noThunks)
    ]
  ]

mds :: Int
mds = 1200

at :: Word64 -> Time
at ms = Time (1000000000 + ms * 1000000)

ctx :: R.Context
ctx = R.Context
  { R.ctxServer = True, R.ctxConfirmed = Just (at 0), R.ctxHandshakeKeys = True
  , R.ctxPeerValidated = True, R.ctxMaxAckDelay = Duration 0, R.ctxCanProbe = const True, R.ctxSendStop = Window }

type St = (Spaces, R.Recovery)

app :: SpaceKind
app = ApplicationSpace

start :: St
start = (S.newSpaces, R.newRecovery (milliseconds 333) (CC.newReno mds))

-- | A datagram's packet sent in the context in use.
send :: Word64 -> St -> St
send ms (sps, r) =
  let sps' = S.withSpace app (S.packetSentCarrying (R.contextInUse r) (at ms) True Nothing mds [CarriedMaxData 0] (S.spaceIn app sps)) sps
  in (sps', R.onPacketSent ctx (at ms) app True True sps' r)

-- | One packet acknowledged: what the ACK did, and after.
ackFull :: Word64 -> Word64 -> St -> (R.AckOutcome, St)
ackFull ms pn (sps, r) = case R.onAckReceived ctx (at ms) app pn (Duration 0) [(pn, pn)] (Duration 3600000000000) sps r of
  Right (o, sps', r') -> (o, (sps', r'))
  Left e -> error (show e)

ack :: Word64 -> Word64 -> St -> St
ack ms pn = snd . ackFull ms pn

move, moveQuick :: Word64 -> St -> St
move ms (sps, r) = (sps, R.onNewAddress ctx (at ms) (milliseconds 333) (CC.newReno mds) sps r)
moveQuick ms (sps, r) = (sps, R.onNewAddress ctx (at ms) (milliseconds 10) (CC.newReno mds) sps r)

back :: Word64 -> Int -> St -> St
back ms c (sps, r) = (sps, fromMaybe (error "not kept") (R.onReturn ctx (at ms) (ContextId c) sps r))

keep :: [Int] -> St -> St
keep cs (sps, r) = (sps, R.forgetContexts (map ContextId cs) sps r)

timeout :: Word64 -> St -> (R.Fired, St)
timeout ms (sps, r) = let (f, sps', r') = R.onTimeout ctx (at ms) sps r in (f, (sps', r'))

flying :: Int -> St -> Int
flying c (sps, _) = R.inFlight (ContextId c) sps

window :: St -> Int
window = ccWindow . R.congestion . snd

inUse :: St -> Int
inUse (_, r) = let ContextId c = R.contextInUse r in c

-- | What a path learnt: its RTTs, first sample and congestion state.
learnt :: St -> ((Duration, Duration, Duration, Duration), Maybe Time, Congestion)
learnt (_, r) = ((R.latestRtt r, R.smoothedRtt r, R.rttVar r, R.minRtt r), R.firstRttSample r, R.congestion r)

-- | Packets 0 and 1 sent, 0 acknowledged after 50 ms.
warm :: St
warm = ack 50 0 (send 0 (send 0 start))

newAddress :: Property
newAddress =
  let probed = snd (timeout 5000 warm)
      s1 = move 5000 probed
      s2 = send 5001 s1
  in conjoin
       [ counterexample "warm" ((R.smoothedRtt (snd warm), window warm, flying 0 warm) === (milliseconds 50, 13200, 1200))
       , counterexample "a PTO before" (R.ptoCount (snd probed) === 1)
       , counterexample "as at first" (learnt s1 === learnt start)
       , R.ptoCount (snd s1) === 0, inUse s1 === 1, flying 1 s1 === 0
       , (flying 0 s2, flying 1 s2, S.bytesInFlight (S.spaceIn app (fst s2))) === (flying 0 probed, 1200, flying 0 probed + 1200) ]

whileFresh :: Property
whileFresh =
  let s1 = send 101 (move 100 warm)          -- packet 2, in context 1
      s2 = send 111 (move 110 s1)            -- packet 3
      answered' = move 170 (ack 160 3 s2)
      -- packets 2 and 3 lost, in context 1, and 2 acknowledged late
      lost = let (sps, r) = s2 in (S.withSpace app (S.declareLost (at 170) [2, 3] (S.spaceIn app sps)) sps, r)
      (late, s4) = ackFull 180 2 lost
  in conjoin
       [ counterexample "fresh" (inUse s2 === 1 .&&. flying 1 s2 === 2400)
       , counterexample "an ACK of the path before is not one of this" (inUse (move 170 (ack 160 1 s2)) === 1)
       , counterexample "answered" (inUse answered' === 2)
       , counterexample "late" (map sentNumber (R.aoLate late) === [2] .&&. null (R.aoAcked late) .&&. inUse (move 190 s4) === 2)
       , counterexample "and lost, not acknowledged" (inUse (move 190 lost) === 1) ]

oldPackets :: Property
oldPackets =
  let s1 = send 101 (move 100 warm)          -- 1 in context 0; 2 in context 1
      acked = ack 160 1 s1
      (lostOf, lost) = ackFull 200 5 (send 109 (send 108 (send 107 s1)))   -- 3, 4 and 5 in context 1; 1 and 2 lost
  in conjoin
       [ counterexample "acknowledged" (learnt acked === learnt s1 .&&. (flying 0 acked, flying 1 acked) === (0, 1200))
       , counterexample "its own as it was" (learnt (back 170 0 acked) === learnt warm)
       , counterexample "lost" (map sentNumber (R.aoLost lostOf) === [2, 1])
       , counterexample "one lost, of each: this one's window halved" (window lost < window start)
       , counterexample "that one's not" (learnt (back 210 0 lost) === learnt warm .&&. flying 0 lost === 0)
       -- packet 1 alone, by the packet threshold
       , let (o, only) = ackFull 200 4 (send 108 (send 107 s1))
         in counterexample "that one lost alone" (map sentNumber (R.aoLost o) === [1] .&&. property (window only > window start)) ]

ownDelay :: Property
ownDelay =
  let -- 0 and 1 in context 0, whose RTT is 50 ms, 1 lost 56.25 ms after it
      -- was sent; 2 and 3 in context 1, whose RTT is 10 ms, 2 lost 11.25 ms
      -- after
      s1 = ack 111 3 (send 101 (send 101 (moveQuick 100 (send 100 (ack 50 0 (send 0 start))))))
      s2 = back 112 0 s1
      lostAt ms = lostBy . fst . timeout ms
  in conjoin
       [ counterexample "the timer: the earliest" (R.lossTime app (snd s1) === Just (Time (1000000000 + 112250000)))
       , counterexample "context 1 in use" ((lostAt 113 s1, lostAt 157 s1) === ([2], [1, 2]))
       , counterexample "context 0 in use" ((lostAt 113 s2, lostAt 157 s2) === ([2], [1, 2])) ]
  where
    lostBy f = case f of
      R.LossFired _ ps -> sort (map sentNumber ps)
      _ -> []

goingBack :: Property
goingBack =
  let s1 = ack 400 2 (send 300 (move 100 warm))
      s2 = back 500 0 s1
      s3 = back 600 1 s2
  in conjoin
       [ counterexample "learnt elsewhere meanwhile" (learnt s1 =/= learnt warm)
       , counterexample "as it was" (learnt s2 === learnt warm .&&. inUse s2 === 0)
       , counterexample "and the other" (learnt s3 === learnt s1 .&&. inUse s3 === 1)
       , counterexample "one not kept" (isNothing (R.onReturn ctx (at 700) (ContextId 7) (fst s3) (snd s3)))
       -- the one in use is not among those put away, named or not
       , counterexample "once" (keep [0] s2 === keep [] s2) ]

-- | Packets of context 1 sent 60 seconds apart, all lost at once: the
-- period, if every number between is of context 1 too.
persistentAcross :: Property
persistentAcross =
  let base = ack 200 2 (send 101 (move 100 (ack 60 1 warm)))
      ends between = ack 61300 6 (send 61200 (send 60900 (between (send 300 base))))
      same = ends (send 400)
      other = ends (back 500 1 . send 400 . back 350 0)
  in conjoin
       [ counterexample "established" (R.firstRttSample (snd same) === Nothing)
       , counterexample "broken" (R.firstRttSample (snd other) =/= Nothing) ]

forgotten :: Property
forgotten =
  let s1 = send 101 (move 100 warm)
      kept (_, r) = [ c | ContextId c <- R.contexts r ]
      gone = keep [] (ack 160 1 s1)
      next = move 200 (ack 170 2 gone)
      third = move 300 (ack 260 3 (send 210 (keep [] next)))
  in conjoin
       [ counterexample "in flight" (kept (keep [] s1) === [0, 1])
       , counterexample "named" (kept (keep [0] (ack 160 1 s1)) === [0, 1])
       , counterexample "neither" (kept gone === [1])
       , counterexample "a new number" (kept next === [1, 2] .&&. inUse next === 2)
       , counterexample "and another" (kept third === [2, 3] .&&. inUse third === 3) ]

countGoes :: Property
countGoes = conjoin [ counterexample what (leaves f 0 === leaves f 1) | (what, f) <- ways ]
  where
    -- the same packet in either context: once it has left, the spaces
    -- differ by nothing
    leaves f c = f (S.packetSentCarrying (ContextId c) (at 0) True Nothing mds [] (S.newSpace app))
    ways =
      [ ("acknowledged", either (error . show) snd . S.acknowledge 0 [(0, 0)])
      , ("lost", S.declareLost (at 1) [0])
      , ("never sent", maybe (error "no record") snd . S.unrecord (at 1) 0)
      , ("forgotten", S.forgetSent) ]

noThunks :: Property
noThunks = ioProperty $ do
  let s1 = send 101 (move 100 warm)
      s2 = back 300 0 (ack 200 5 (send 109 (send 108 (send 107 s1))))
      (sps, r) = send 310 (move 305 (ack 304 6 (send 301 s2)))
      r' = R.forgetContexts [ContextId 1] sps r
  paths <- r' `seq` thunkPaths r'
  counts <- S.spaceIn app sps `seq` thunkPaths (S.spaceIn app sps)
  pure (counterexample (show (R.contexts r')) (paths === [] .&&. counts === []))
