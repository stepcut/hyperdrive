{-# LANGUAGE OverloadedStrings #-}
-- | Loss recovery (docs/quic-design.md, step 4, part 4a): the core's
-- 'Hyperdrive.QUIC.Recovery' against RFC 9002 Appendix A
-- ('RecoveryModel') under random events, and the connection's use of
-- it.
module RecoveryTests (recoveryTests) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64, Word8)
import Data.Maybe (isJust, isNothing)
import Hyperdrive.QUIC.Congestion (SendStop(..))
import qualified Hyperdrive.QUIC.Congestion as CC
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (PacketType(..))
import Hyperdrive.QUIC.TransportParameters
import Hyperdrive.QUIC.Recovery (Fired(..), TimerMode(..))
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (Carried(..), SentPacket(..), SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import qualified RecoveryModel as M
import RecoveryView (View(..), dur, kinds, toKind, toSpace)
import qualified RecoveryView as V
import Thunks (thunkPaths)
import Control.Exception (evaluate)
import Test.QuickCheck hiding (Discard)
import Test.Tasty hiding (Timeout)
import Test.Tasty.QuickCheck (testProperty)

recoveryTests :: TestTree
recoveryTests = testGroup "loss recovery (step 4, part 4a)"
  [ testGroup "against RFC 9002 Appendix A"
    [ testProperty "random sends, ACKs, timeouts, datagrams, discards: the same state after every event" (prop_model False)
    , testProperty "and with the packets' path changing among recovery contexts (step 5, part 5d-ii)" (prop_model True)
    ]
  , testGroup "part 4a-ii"
    [ testProperty "a skip drawn from the first entropy, in [0, 64), the next in [64, 128); the entropy asked for again" (once skipDrawn)
    , testProperty "no entropy, no skip; entropy late: the skip drawn from the next number on; skipping off: none" (once skipEntropy)
    , testProperty "an ACK of a skipped number is a PROTOCOL_VIOLATION (RFC 9000 Section 21.4)" (once ackOfSkipped)
    , testProperty "a skipped number an ACK passes is forgotten; one ACKed later then acknowledges nothing" (once skipPassed)
    , testProperty "skips count in the packet threshold (A.10)" (once skipThreshold)
    , testProperty "after 19 ACK-only 1-RTT packets, the next carries a PING; the count starts again" (once pingAfterAcks)
    , testProperty "Retry: loss recovery reset, the Initial records forgotten, the Retry's round trip the initial RTT (RFC 9002 Section 6.3)" (once retryReset)
    , testProperty "a replayed packet: its ACK's sample from its arrival; our ACK's delay counts the wait for keys (RFC 9000 Section 13.2.5)" (once replayedArrival)
    , testProperty "a skip is taken with the packet that follows it, stamped then: still refused after an idle gap (Fable's review, E1)" (once skipWhenSent)
    , testProperty "a replayed ACK of a packet sent after its arrival gives no sample (Fable's review, C2)" (once noSampleFromFuture)
    , testProperty "a skip drawn after its whole range was passed is drawn from the next number on (Fable's review, G1)" (once skipAfterRange)
    , testProperty "Retry: the round trip from the first Initial, not the latest; probes owed dropped (Fable's review, G3)" (once retryFirstInitial)
    , testProperty "probes go only in a Timeout step: a Finished in the datagram confirms first, and no Handshake probe goes" (once noProbeBeforeConfirmation)
    , testProperty "a client's probes owed at Initial, their datagram carrying its first Handshake packet: none owed after, and the next PTO fires (4d-ii)" (once probesDiscardInitial)
    , testProperty "probes owed make the Deadline now, though the re-armed timer is later" (once probesDeadlineNow)
    ]
  , testGroup "the connection"
    [ testProperty "a server at the amplification limit arms no PTO; a datagram unblocks it, and a passed timer fires in that step (A.6)" (once ampBlocked)
    , testProperty "a probe past the congestion window is held by the amplification allowance all the same (4c-i's G4, part 4d-iii)" (once probeHeldByAllowance)
    , testProperty "a PTO is armed under the limit only when its probe can be built: each armed one fires with a Handshake probe (Fable's review of 4a-iii, G3)" (once probeRoom)
    , testProperty "a client with nothing ack-eliciting in flight, unvalidated: the anti-deadlock probe, Handshake with its keys, else a padded Initial" (once antiDeadlock)
    , testProperty "a PTO probes every space with ack-eliciting packets in flight, in two datagrams, each packet ack-eliciting" (once probesEverySpace)
    , testProperty "no PTO for Application Data before confirmation; armed, with max_ack_delay, once confirmed" (once appAfterConfirmed)
    , testProperty "each PTO doubles the next; an acknowledgement resets the count" (once backoff)
    , testProperty "closing: the loss timer is off, a passed one sends nothing" (once offWhenClosing)
    , testProperty "a client's padded Initial of ACKs alone is in flight, not ack-eliciting" (once paddedInFlight)
    , testProperty "the ACK Delay field: microseconds scaled by the exponent, saturating" (once ackDelayDecoded)
    , testProperty "a lost packet's record: a late ACK acts on it for three PTOs, with max_ack_delay, then nothing" (once lostLifetime)
    , testProperty "and with no ACK at all: the records are forgotten as the timer fires (the full review of step 4, L1)" (once lostForgotten)
    , testProperty "a probe crowded out of a datagram by a lower level still goes, twice (Fable's review, C2)" (once probesCrowded)
    , testProperty "the ACK Delay at the peer's ack_delay_exponent, subtracted from a later sample (RFC 9002 Section 5.3)" (once ackDelayWired)
    , testProperty "the timer set as the peer's close drains: no thunk holding the connection (Fable's review, C1)" (once noTimerThunk)
    ]
  ]

------------------------------------------------------------------------
-- The model's comparison

-- | Something that happens to a connection's loss recovery.
data Event
  = Send SpaceKind Bool Bool Int Bool   -- ^ ack-eliciting, padded, size, carrying something
  | AckOf SpaceKind [Word64] Word64     -- ^ the packet numbers acknowledged, the ACK delay in ns
  | Wait Word64                         -- ^ nanoseconds pass
  | Fire                                -- ^ a timeout now: fires only if the timer has passed
  | ToTimer                             -- ^ the clock moves to the timer, which fires
  | DropSpace SpaceKind
  | Confirm
  | HandshakeKeys
  | Arrive Int                          -- ^ a datagram of this size: three times as much allowance
  | Skip                                -- ^ the next 1-RTT packet number skipped (4a-ii)
  | RetryIn                             -- ^ a client's Retry: A.4 again, with its round trip (4a-ii)
  | SendProbe Int                       -- ^ a path MTU probe of this size (4e); of 1200, a challenge alone (step 5, part 5e)
  | MtuTo Int                           -- ^ the path's datagram size changes (4e)
  | Unsent SpaceKind Word64             -- ^ a packet recorded as sent never left (4e-ii)
  | NewAddress Word64                   -- ^ packets go to another IP address, whose initial RTT is this (5d-ii)
  | ReturnTo Int                        -- ^ they go to a path of this context
  | ForgetBut [Int]                     -- ^ the contexts the paths kept name
  | StopAt SendStop                     -- ^ why the connection's last send stopped: the application-limited verdict (4c)
  deriving (Show)

data World = World
  { wNow        :: Word64
  , wServer     :: Bool
  , wValidated  :: Bool        -- ^ a server's peer address: no amplification limit
  , wAllowance  :: Int
  , wConfirmed  :: Maybe Word64  -- ^ when
  , wStop       :: SendStop
  , wHsKeys     :: Bool
  , wHsAcked    :: Bool
  , wDiscarded  :: [SpaceKind]
  , wRetried    :: Bool
  , wMoving     :: Bool        -- ^ the packets' path changes (part 5d-ii)
  , wPlain      :: Set.Set (SpaceKind, Word64)  -- ^ sent carrying nothing: once lost, not remembered, so never late
  , wSpaces     :: S.Spaces
  , wRec        :: R.Recovery
  , wModel      :: M.Model
  }

maxAckDelay :: Word64
maxAckDelay = 25000000

-- | A probe's room, as the connection judges it: an Initial padded to
-- 1200, else a small packet.
probeFits :: World -> SpaceKind -> Bool
probeFits w k = not (wServer w) || wValidated w || wAllowance w >= (if k == InitialSpace then 1200 else 60)

ctx :: World -> R.Context
ctx w = R.Context
  { R.ctxServer = wServer w, R.ctxConfirmed = Time <$> wConfirmed w, R.ctxHandshakeKeys = wHsKeys w
  , R.ctxPeerValidated = wServer w || wHsAcked w || isJust (wConfirmed w)
  , R.ctxMaxAckDelay = Duration maxAckDelay, R.ctxCanProbe = probeFits w, R.ctxSendStop = wStop w }

env :: World -> M.Env
env w = M.Env
  { M.isServer = wServer w, M.handshakeConfirmed = toInteger <$> wConfirmed w, M.hasHandshakeKeys = wHsKeys w
  , M.max_ack_delay = toInteger maxAckDelay, M.probeFits = probeFits w . toKind }

now' :: World -> Time
now' = Time . wNow

ourView :: World -> View
ourView w = V.ourView (wDiscarded w) (wSpaces w) (wRec w)

model :: World -> View
model w = V.modelView (wDiscarded w) (wModel w)

-- | Highest first, merged.
rangesOf :: [Word64] -> [(Word64, Word64)]
rangesOf pns = foldl' add [] (sort (nub pns))
  where
    add ((lo, hi) : rest) pn | pn == hi + 1 = (lo, pn) : rest
    add rs pn = (pn, pn) : rs

-- | One event applied to both: what each reported, compared.
apply :: World -> Event -> Either String World
apply w ev = case ev of
  Send k el padded size carries ->
    let sp0 = S.spaceIn k (wSpaces w)
        pn = S.nextPacketNumber sp0
        sp1 = S.packetSentCarrying (R.contextInUse (wRec w)) (now' w) el Nothing size [ CarriedMaxData 0 | carries ] sp0
        sp2 = if padded then S.packetPadded pn size sp1 else sp1
        inFlight = el || padded
        w1 = w { wSpaces = S.withSpace k sp2 (wSpaces w), wPlain = if carries then wPlain w else Set.insert (k, pn) (wPlain w)
               , wAllowance = if wServer w && not (wValidated w) then wAllowance w - size else wAllowance w }
    in Right w1 { wRec = R.onPacketSent (ctx w1) (now' w1) k el inFlight (wSpaces w1) (wRec w1)
                , wModel = M.onPacketSent False (env w1) (toInteger (wNow w1)) (toInteger pn) (toSpace k) el inFlight (toInteger size) (wModel w1) }
  SendProbe size ->
    let sp = S.spaceIn ApplicationSpace (wSpaces w)
        w1 = w { wSpaces = S.withSpace ApplicationSpace (S.packetSentCarrying (R.contextInUse (wRec w)) (now' w) True Nothing size [if size == 1200 then CarriedChallenge else CarriedMtuProbe size] sp) (wSpaces w) }
    in Right w1 { wRec = R.onPacketSent (ctx w1) (now' w1) ApplicationSpace True True (wSpaces w1) (wRec w1)
                , wModel = M.onPacketSent True (env w1) (toInteger (wNow w1)) (toInteger (S.nextPacketNumber sp)) M.ApplicationData True True (toInteger size) (wModel w1) }
  Unsent k pn -> case S.unrecord (now' w) pn (S.spaceIn k (wSpaces w)) of
    Nothing -> Right w { wModel = M.onPacketUnsent (env w) (toInteger (wNow w)) (toInteger pn) (toSpace k) (wModel w) }
    Just (_, sp) ->
      let w1 = w { wSpaces = S.withSpace k sp (wSpaces w) }
      in Right w1 { wRec = R.onPacketUnsent (ctx w1) (now' w1) (wSpaces w1) (wRec w1)
                  , wModel = M.onPacketUnsent (env w1) (toInteger (wNow w1)) (toInteger pn) (toSpace k) (wModel w1) }
  MtuTo size -> Right w { wRec = R.onMtu size (wRec w), wModel = M.onMtuChanged (toInteger size) (wModel w) }
  AckOf k pns delay ->
    let w1 = w { wHsAcked = wHsAcked w || k == HandshakeSpace }
        ranges = rangesOf pns
        largest = maximum pns
        life = Duration 3600000000000
    in case R.onAckReceived (ctx w1) (now' w1) k largest (Duration delay) ranges life (wSpaces w1) (wRec w1) of
         Left e -> Left ("our ACK failed: " ++ show e)
         Right (ao, sps, r) ->
           let (lost, m) = M.onAckReceived (env w1) (toInteger (wNow w1)) (toSpace k) (toInteger largest)
                             [ (toInteger lo, toInteger hi) | (lo, hi) <- ranges ] (toInteger delay) (limitedFor (M.max_datagram_size (wModel w1)) (wStop w1))
                             (M.onLateAcked (toSpace k) [ toInteger pn | pn <- pns, (k, pn) `Set.notMember` wPlain w1 ] (wModel w1))
               ourLost = sort (map (toInteger . sentNumber) (R.aoLost ao))
           in if ourLost /= sort lost then Left ("lost on the ACK: ours " ++ show ourLost ++ ", the model's " ++ show lost)
              else Right w1 { wSpaces = sps, wRec = r, wModel = m }
  Wait d -> Right w { wNow = wNow w + d }
  Fire -> fire w
  -- the clock kept below 2^62 ns, where no sum of a time and RTTs
  -- saturates: only a PTO backed off far enough does, which the
  -- comparison reads as saturated ('V.saturated')
  ToTimer -> case M.loss_detection_timer (wModel w) of
    Just (t, _) | t < 2 ^ (62 :: Int) -> fire w { wNow = max (wNow w) (fromInteger t) }
    _ -> Right w
  DropSpace k ->
    let w1 = w { wSpaces = S.withSpace k (S.newSpace k) (wSpaces w), wDiscarded = k : wDiscarded w }
    in Right w1 { wRec = R.onSpaceDiscarded (ctx w1) (now' w1) k (wSpaces w1) (wRec w1)
                , wModel = M.onPacketNumberSpaceDiscarded (env w1) (toInteger (wNow w1)) (toSpace k) (wModel w1) }
  NewAddress rtt -> Right w
    { wRec = R.onNewAddress (ctx w) (now' w) (Duration rtt) (CC.newReno mds) (wSpaces w) (wRec w)
    , wModel = M.onNewContext (env w) (toInteger (wNow w)) (toInteger rtt) (toInteger mds) (wModel w) }
  ReturnTo c -> maybe (Left ("our context " ++ show c ++ " is not kept")) Right (R.onReturn (ctx w) (now' w) (S.ContextId c) (wSpaces w) (wRec w)) >>= \r -> Right w
    { wRec = r
    , wModel = M.onContextReturned (env w) (toInteger (wNow w)) c (wModel w) }
  ForgetBut cs -> Right w
    { wRec = R.forgetContexts (map S.ContextId cs) (wSpaces w) (wRec w)
    , wModel = M.onContextsForgotten cs (wModel w) }
  Confirm -> Right w { wConfirmed = Just (wNow w) }
  StopAt st -> Right w { wStop = st }
  HandshakeKeys -> Right w { wHsKeys = True }
  Skip -> Right w { wSpaces = S.withSpace ApplicationSpace (S.skipNumber (now' w) (S.spaceIn ApplicationSpace (wSpaces w))) (wSpaces w) }
  -- the round trip from the first Initial, as the model has it, or the
  -- initial RTT
  RetryIn ->
    let m = wModel w
        firstSent = [ M.time_sent p | p <- Map.elems (Map.findWithDefault Map.empty M.Initial (M.sent_packets m)) ]
        rtt = case firstSent of
          [] -> M.smoothed_rtt m
          ts -> max (dur R.retryRttFloor) (toInteger (wNow w) - minimum ts)
        initial = S.spaceIn InitialSpace (wSpaces w)
    in Right w { wRetried = True
               , wSpaces = S.withSpace InitialSpace (S.forgetSent initial) (wSpaces w)
               , wRec = R.newRecovery (Duration (fromInteger rtt)) (CC.newReno mds)
               , wModel = M.initialize rtt (toInteger mds) }
  Arrive n ->
    let w1 = w { wAllowance = wAllowance w + 3 * n }
        (fired, sps, r) = R.onDatagramReceived (ctx w1) (now' w1) (wSpaces w1) (wRec w1)
        (mFired, m) = M.onDatagramReceived (env w1) (toInteger (wNow w1)) (wModel w1)
    in compareFired w1 fired mFired >> Right w1 { wSpaces = sps, wRec = r, wModel = m }
  where
    fire w1 =
      let (fired, sps, r) = R.onTimeout (ctx w1) (now' w1) (wSpaces w1) (wRec w1)
          (mFired, m) = case M.loss_detection_timer (wModel w1) of
            Just (t, _) | t <= toInteger (wNow w1) -> M.onLossDetectionTimeout (env w1) (toInteger (wNow w1)) (wModel w1)
            _ -> (M.NoFire, wModel w1)
      in compareFired w1 fired mFired >> Right w1 { wSpaces = sps, wRec = r, wModel = m }

-- | What an event did, for the coverage: the firing ('apply' compared
-- it), losses on an ACK, a later RTT sample, the limit.
eventLabels :: World -> World -> Event -> [String]
eventLabels w w' ev =
  [ "lost on an ACK" | AckOf {} <- [ev], M.bytes_in_flight (wModel w') < M.bytes_in_flight (wModel w) - acked ]
  ++ [ l | isFire, Just l <- [fired] ]
  ++ [ "a server held by the limit" | M.atAmplificationLimit (wModel w') ]
  ++ [ "a Retry" | RetryIn <- [ev] ]
  ++ [ "a loss across a skip" | AckOf ApplicationSpace pns _ <- [ev], s' <- S.skippedNumbers (S.spaceIn ApplicationSpace (wSpaces w))
                              , s' < maximum pns, M.bytes_in_flight (wModel w') < M.bytes_in_flight (wModel w) - acked ]
  ++ [ "a second RTT sample" | Just _ <- [M.first_rtt_sample (wModel w)], M.smoothed_rtt (wModel w') /= M.smoothed_rtt (wModel w) ]
  ++ [ "the window grew in slow start" | grew, maybe True (M.congestion_window (wModel w) <) (M.ssthresh (wModel w)) ]
  ++ [ "the window grew in congestion avoidance" | grew, maybe False (M.congestion_window (wModel w) >=) (M.ssthresh (wModel w)) ]
  ++ [ "a congestion event" | M.congestion_recovery_start_time (wModel w') /= M.congestion_recovery_start_time (wModel w)
                            , isJust (M.congestion_recovery_start_time (wModel w')) ]
  ++ [ "persistent congestion" | M.persistents (wModel w') > M.persistents (wModel w) ]
  ++ [ "a lost path MTU probe or challenge" | not (null lostProbes) ]
  ++ [ "a path MTU probe or challenge lost alone" | not (null lostProbes), length lostNow == length lostProbes ]
  ++ [ "a new datagram size raised the window" | MtuTo _ <- [ev], grew ]
  ++ [ "a packet in flight that never left" | Unsent {} <- [ev], M.bytes_in_flight (wModel w') < M.bytes_in_flight (wModel w) ]
  ++ [ "the timer changed by a packet that never left" | Unsent {} <- [ev], M.loss_detection_timer (wModel w') /= M.loss_detection_timer (wModel w) ]
  ++ [ "an application-limited ACK" | AckOf {} <- [ev], wStop w `elem` [Drained, Allowance] ]
  -- the contexts (5d-ii)
  ++ [ "a new context" | NewAddress _ <- [ev], M.current (wModel w') /= M.current (wModel w) ]
  ++ [ "a new address, the context still fresh" | NewAddress _ <- [ev], M.current (wModel w') == M.current (wModel w) ]
  ++ [ "a context returned to" | ReturnTo _ <- [ev], M.current (wModel w') /= M.current (wModel w) ]
  ++ [ "a context forgotten" | ForgetBut _ <- [ev], Map.size (M.others (wModel w')) < Map.size (M.others (wModel w)) ]
  ++ [ "a context kept for its packets in flight" | ForgetBut cs <- [ev], any (`notElem` cs) (Map.keys (M.others (wModel w'))) ]
  ++ [ "an ACK of a packet of a context put away" | AckOf {} <- [ev], any away ackedNow' ]
  ++ [ "an ACK across contexts" | AckOf {} <- [ev], any away ackedNow', not (all away ackedNow') ]
  ++ [ "a packet of a context put away lost" | any away lostNow ]
  ++ [ "packets of two contexts lost at once" | any away lostNow, not (all away lostNow) ]
  where
    away p = M.sent_context p /= M.current (wModel w)
    ackedNow' = [ p | (s, ps) <- Map.toList (M.sent_packets (wModel w)), p <- Map.elems ps, ackedNow s (M.packet_number p), M.in_flight p ]
    -- the octets the ACK newly acknowledged, so what else left flight was lost
    acked = case ev of
      AckOf k pns _ -> sum [ toInteger (sentSize p) | p <- S.sentUpTo (maximum pns) (S.spaceIn k (wSpaces w))
                                                     , sentNumber p `elem` pns, sentInFlight p
                                                     , sentContext p == R.contextInUse (wRec w) ]
      _ -> 0
    -- what left the model's records and was not acknowledged
    lostNow = [ p | (s, ps) <- Map.toList (M.sent_packets (wModel w)), dropped s, p <- Map.elems ps, M.in_flight p
                  , Map.notMember (M.packet_number p) (Map.findWithDefault Map.empty s (M.sent_packets (wModel w')))
                  , not (ackedNow s (M.packet_number p)) ]
    dropped s = case ev of
      DropSpace k -> s /= toSpace k
      RetryIn -> False
      Unsent {} -> False
      _ -> True
    ackedNow s pn = case ev of
      AckOf k pns _ -> s == toSpace k && pn `elem` map toInteger pns
      _ -> False
    lostProbes = filter M.is_probe lostNow
    grew = M.congestion_window (wModel w') > M.congestion_window (wModel w)
    isFire = case ev of
      Fire -> True
      ToTimer -> True
      Arrive _ -> True
      _ -> False
    fired
      | M.pto_count (wModel w') > M.pto_count (wModel w) =
          Just (if all (\k -> S.elicitingInFlight (S.spaceIn k (wSpaces w)) == 0) kinds then "an anti-deadlock probe" else "a PTO probe")
      | Just (t, M.LossMode _) <- M.loss_detection_timer (wModel w), toInteger (wNow w') >= t = Just "lost on the timer"
      | otherwise = Nothing

-- | The timer's firing: losses in the same space, the same packets; a
-- probe whose spaces include A.9's one, and are exactly those with
-- ack-eliciting packets in flight (Application Data once confirmed);
-- the same anti-deadlock probe.
compareFired :: World -> Fired -> M.Fire -> Either String ()
compareFired w fired mFired = case (fired, mFired) of
  (NotDue, M.NoFire) -> Right ()
  (LossFired k ps, M.LostOnTimer s pns)
    | k == toKind s && sort (map (toInteger . sentNumber) ps) == sort pns -> Right ()
  (ProbeFired ks, M.Probed s)
    | toKind s `elem` ks
    , ks == [ k | k <- kinds, S.elicitingInFlight (S.spaceIn k (wSpaces w)) > 0, k /= ApplicationSpace || isJust (wConfirmed w) ] -> Right ()
  (AntiDeadlockFired k, M.AntiDeadlock s) | k == toKind s -> Right ()
  _ -> Left ("fired: ours " ++ show fired ++ ", the model's " ++ show mFired)

-- | An event that makes sense in the world.
genEvent :: World -> Gen Event
genEvent w = frequency $
  [ (6, frequency ((9, genSend) : [ (1, genUnsent) | not (null sentIn) ])) | not (null open) ]
  ++ [ (5, genAck) | not (null sentIn) ]
  ++ [ (3, Wait <$> elements [0, 100000, 1000000, 5000000, 20000000, 100000000]) ]
  -- long silences, so persistent congestion is reached (4c)
  ++ [ (1, Wait <$> elements [500000000, 2000000000]) ]
  ++ [ (1, StopAt <$> elements [Drained, Window, Pacer, Allowance]) ]
  ++ [ (2, pure Fire), (3, pure ToTimer) ]
  ++ [ (1, DropSpace <$> elements ds) | let ds = [ k | k <- [InitialSpace, HandshakeSpace], k `elem` open ], not (null ds) ]
  ++ [ (1, pure Confirm) | isNothing (wConfirmed w) ]
  ++ [ (1, pure HandshakeKeys) | not (wHsKeys w) ]
  ++ [ (2, Arrive <$> elements [50, 400, 1200]) ]
  ++ [ (1, pure Skip) | ApplicationSpace `elem` open ]
  ++ [ (1, SendProbe <$> elements [1200, 1252, 1472]) | ApplicationSpace `elem` open ]
  ++ [ (1, MtuTo <$> elements [1200, 1252, 1472]) ]
  ++ [ (1, NewAddress <$> elements [1000000, 10000000, 333000000]) | wMoving w ]
  ++ [ (1, ReturnTo <$> elements others) | not (null others) ]
  ++ [ (1, ForgetBut <$> sublistOf others) | not (null others) ]
  -- as a client takes one: before anything of the server's, once
  ++ [ (4, pure RetryIn) | not (wServer w), not (wRetried w), not (wHsKeys w), null (wDiscarded w)
                       , all (\k -> S.largestAcked (S.spaceIn k (wSpaces w)) == Nothing) kinds
                       , all (\k -> S.nextPacketNumber (S.spaceIn k (wSpaces w)) == 0) [HandshakeSpace, ApplicationSpace] ]
  where
    open = [ k | k <- kinds, k `notElem` wDiscarded w ]
    others = Map.keys (M.others (wModel w))
    sentIn = [ k | k <- open, S.nextPacketNumber (S.spaceIn k (wSpaces w)) > 0 ]
    genSend = do
      k <- elements open
      el <- frequency [(3, pure True), (1, pure False)]
      padded <- if el then pure False else arbitrary
      size <- elements [40, 300, 1200]
      Send k el padded size <$> arbitrary
    -- the socket refuses one just sent: the newest of a space
    genUnsent = (\k -> Unsent k (S.nextPacketNumber (S.spaceIn k (wSpaces w)) - 1)) <$> elements sentIn
    genAck = do
      k <- elements sentIn
      let next = S.nextPacketNumber (S.spaceIn k (wSpaces w))
      n <- choose (1, 6)
      -- a peer acknowledges no number we skipped (that is 'ackOfSkipped')
      let skipped = S.skippedNumbers (S.spaceIn k (wSpaces w))
          candidates = [ pn | pn <- [if next > 12 then next - 12 else 0 .. next - 1], pn `notElem` skipped ]
      -- at times the newest alone, so persistent congestion is reached
      pns <- if null candidates then pure [] else frequency [(5, vectorOf n (elements candidates)), (1, pure [last candidates])]
      if null pns then pure (Wait 0) else AckOf k pns <$> elements [0, 1000000, 10000000, 30000000]

-- | A world: a server or a client, the initial RTT, a server's address
-- validated or not.
genWorld :: Gen World
genWorld = do
  server <- arbitrary
  validated <- arbitrary
  initial <- elements [1000000, 10000000, 333000000]
  let start = 1000000000
  pure World { wNow = start, wServer = server, wValidated = validated, wAllowance = 3600, wConfirmed = Nothing, wStop = Drained
             , wHsKeys = False, wHsAcked = False, wDiscarded = [], wRetried = False, wMoving = False, wPlain = Set.empty, wSpaces = S.newSpaces
             , wRec = R.newRecovery (Duration initial) (CC.newReno mds), wModel = M.initialize (toInteger initial) (toInteger mds) }

-- | The core's application-limited predicate for the model, on the stop
-- reason and the model's own bytes in flight, window, ssthresh and
-- datagram size.
limitedFor :: Integer -> SendStop -> Integer -> Integer -> Maybe Integer -> Bool
limitedFor size st b w ss = R.applicationLimited st (fromInteger b)
  (CC.NewReno { CC.ccWindow = fromInteger w, CC.ccSsthresh = fromInteger <$> ss, CC.ccRecoveryFrom = Nothing, CC.ccMds = fromInteger size, CC.ccPending = 0 })

-- | The datagram size the window is reckoned in at first.
mds :: Int
mds = 1200

-- | Each scenario must reach what it is for: every kind of firing, and
-- losses on an ACK, a second RTT sample, a server held by the limit.
prop_model :: Bool -> Property
prop_model moving = checkCoverage $ forAllBlind ((\w -> w { wMoving = moving }) <$> genWorld) $ \w0 -> forAll (choose (1, 120 :: Int)) $ \n ->
  counterexample ("server " ++ show (wServer w0) ++ ", validated " ++ show (wValidated w0)
                  ++ ", initial RTT " ++ show (R.smoothedRtt (wRec w0))) (go n w0 [] [])
  where
    go :: Int -> World -> [Event] -> [String] -> Gen Property
    go 0 _ _ seen = pure (covering seen (property True))
    go n w past seen = do
      ev <- genEvent w
      let past' = past ++ [ev]
      case apply w ev of
        Left why -> pure (counterexample (unlines (map show past') ++ why) False)
        Right w'
          | ourView w' /= model w' -> pure (counterexample (unlines (map show past') ++ "ours:  " ++ show (ourView w') ++ "\nmodel: " ++ show (model w')) False)
          | otherwise -> go (n - 1) w' past' (seen ++ eventLabels w w' ev)
    covering seen p = foldr (\(pct, l) -> cover pct (l `elem` seen) l) p (if moving then moves else still)
    still =
      [ (20, "lost on an ACK"), (10, "lost on the timer"), (20, "a PTO probe"), (5, "an anti-deadlock probe")
      , (5, "a server held by the limit"), (20, "a second RTT sample"), (5, "a Retry"), (5, "a loss across a skip")
      , (20, "the window grew in slow start"), (2, "the window grew in congestion avoidance"), (10, "a congestion event")
      , (1, "persistent congestion"), (5, "a lost path MTU probe or challenge"), (2, "a path MTU probe or challenge lost alone")
      , (1, "a new datagram size raised the window")
      , (10, "a packet in flight that never left"), (5, "the timer changed by a packet that never left"), (10, "an application-limited ACK") ]
    moves =
      [ (10, "a new context"), (10, "a new address, the context still fresh"), (10, "a context returned to")
      , (5, "a context forgotten"), (5, "a context kept for its packets in flight")
      , (5, "an ACK of a packet of a context put away"), (2, "an ACK across contexts")
      , (5, "a packet of a context put away lost"), (1, "packets of two contexts lost at once") ]

------------------------------------------------------------------------
-- The connection

t0 :: Time
t0 = Time 1000000000

at :: Word64 -> Time
at ms = addDuration t0 (milliseconds ms)

cid :: Word8 -> ConnectionId
cid n = ConnectionId (B.replicate 8 n)

bytesOf :: ConnectionId -> ByteString
bytesOf (ConnectionId b) = b

path :: PathInfo
path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)

ours, original, clientScid :: ConnectionId
ours = cid 0x11
original = cid 0x22
clientScid = cid 0x33

feedAt :: Time -> [Input] -> Conn -> (Conn, [Output])
feedAt t ins c0 = foldl' (\(c, outs) i -> let (c', o) = step t i c in (c', outs ++ o)) (c0, []) ins

settings :: ConnSettings
settings = defaultConnSettings { csHandshakeTimeout = Nothing }

-- | A server, its client's address validated or not, Initial keys 1 and
-- 2, Handshake 3 and 4, a ClientHello in a 1200-octet datagram taken.
serverAt :: Bool -> Conn
serverAt = serverAtWith settings B.empty

-- | 'serverAt' with settings and first entropy given.
serverAtWith :: ConnSettings -> ByteString -> Bool -> Conn
serverAtWith st entropy valid = fst (feedAt t0
  [ Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
        , TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3) ]
  , DatagramArrived path 1200
  , fromClient InitialSpace 0 [Crypto 0 "hello"] ]
  (fst (newConn st t0 (NewConn path (ours, ResetToken (B.replicate 16 0x55)) original Nothing clientScid valid False entropy))))

fromClient :: Level -> Word64 -> [Frame] -> Input
fromClient lvl pn fs = PacketOpened path (Opening lvl pn Current firstOctet clientScid 0) (encodeFrames fs)
  where firstOctet = case lvl of
          InitialSpace -> 0xc0
          HandshakeSpace -> 0xe0
          ApplicationSpace -> 0x40

fromServer :: Level -> Word64 -> [Frame] -> Input
fromServer lvl pn fs = PacketOpened path (Opening lvl pn Current (if lvl == InitialSpace then 0xc0 else 0xe0) ours 0) (encodeFrames fs)

-- | A client that sent its ClientHello; Initial keys 1 and 2.
clientSent :: Conn
clientSent = fst (feedAt t0 [ Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
                                  , TlsSend InitialSpace (B.replicate 300 1) ] ]
                    (either error fst (newClient settings t0 (ClientStart path original clientScid "localhost" False B.empty))))

-- | Every packet sent: its level (by its write key: 2, 4, 6), its
-- frames without padding, and its datagram's size.
sentOf :: [Output] -> [(Level, [Frame], Int)]
sentOf outs =
  [ (lvl, filter (not . isPadding) fs, datagramSize d)
  | Transmit _ ds <- outs, d@(OutDatagram ps) <- ds, p <- ps
  , let lvl = case outKey p of
          KeyId 2 -> InitialSpace
          KeyId 4 -> HandshakeSpace
          _ -> ApplicationSpace
  , Right fs <- [decodeFrames (typeOf lvl) (outPayload p)] ]
  where
    typeOf lvl = case lvl of
      InitialSpace -> Initial
      HandshakeSpace -> Handshake
      ApplicationSpace -> OneRtt
    isPadding f = case f of
      Padding _ -> True
      _ -> False

datagramsOf :: [Output] -> [OutDatagram]
datagramsOf outs = [ d | Transmit _ ds <- outs, d <- ds ]

elicits :: [Frame] -> Bool
elicits = any S.isAckEliciting

timer :: Conn -> Maybe (Time, TimerMode)
timer = R.lossTimer . connRecovery

-- | The server's 3000 octets of Initial CRYPTO fill the 3600 the
-- client's 1200 allow: no room for a probe, so no timer. A datagram 2 s
-- later unblocks it; the PTO it would have had (999 ms) has passed, so
-- it fires in that step: two Initials, each padded to 1200 and
-- ack-eliciting.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.2.1
-- # If no additional data can be sent, the server's PTO timer MUST NOT be
-- # armed until datagrams have been received from the client because
-- # packets sent on PTO count against the anti-amplification limit.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.2.1
-- # When the server receives a datagram from the client, the
-- # amplification limit is increased and the server resets the PTO timer.
-- # If the PTO timer is then set to a time in the past, it is executed
-- # immediately.
ampBlocked :: Property
ampBlocked =
  let (c1, o1) = feedAt t0 [Tls [TlsSend InitialSpace (B.replicate 3000 1)]] (serverAt False)
      -- the datagram, and its one packet, dropped: the timer fires in the
      -- DatagramArrived step, the probes are owed, the Deadline is now,
      -- and they go in the Timeout that follows
      (c1', arrived) = feedAt (at 2000) [DatagramArrived path 1200, PacketDropped NoKeysYet] c1
      (c2, o2) = feedAt (at 2000) [Timeout] c1'
      probes = sentOf o2
      -- 1500 octets of allowance: one probe of 1200, not a second
      (_, oneProbe) = feedAt (at 2000) [DatagramArrived path 500, PacketDropped NoKeysYet, Timeout] c1
      -- an Initial and Handshake CRYPTO: under 1200 octets left, too
      -- few for the probe of the PTO's space, the Initial (R G9)
      (part, _) = feedAt t0 [Tls [TlsSend InitialSpace "sh", TlsSend HandshakeSpace (B.replicate 2500 2)]] (serverAt False)
  in conjoin
       [ counterexample "the limit reached" (connSent c1 === 3600)
       , counterexample "each padded datagram's octets in flight once" (S.bytesInFlight (S.spaceIn InitialSpace (connSpaces c1)) === 3600)
       , counterexample "no timer" (timer c1 === Nothing .&&. R.amplificationBlocked (connRecovery c1) === True)
       , counterexample "no Deadline but the idle timeout's" ([ Just t | Deadline t <- o1 ] === [connIdleAt c1])
       , counterexample "fired in the datagram's step: two ack-eliciting Initials of 1200"
           (map (\(l, fs, n) -> (l, elicits fs, n)) probes === replicate 2 (InitialSpace, True, 1200))
       , R.ptoCount (connRecovery c2) === 1
       , counterexample "not before the Timeout; the Deadline now or passed"
           (sentOf arrived === [] .&&. fmap (<= at 2000) (take 1 (reverse [ t | Deadline t <- arrived ])) === [True])
       , counterexample "1500 octets: one probe" (map (\(l, fs, n) -> (l, elicits fs, n)) (sentOf oneProbe) === [(InitialSpace, True, 1200)])
       , counterexample ("under 1200 left: " ++ show (connSent part))
           (connSent part > 2400 .&&. connSent part <= 3000 .&&. timer part === Nothing .&&. R.amplificationBlocked (connRecovery part) === True) ]

-- | A window of 2,400 and an allowance of 3,600: the PTO's first probe
-- goes past the window, and the second, past the allowance, does not;
-- nor is there a timer until a datagram comes, whose 3,600 let both of
-- the next PTO's probes go, the window still full.
probeHeldByAllowance :: Property
probeHeldByAllowance =
  let (c1, _) = feedAt t0 [Tls [TlsSend InitialSpace (B.replicate 9000 1)]] (serverAtWith settings { csInitialWindow = Just 2400 } B.empty False)
      (c2, o2) = feedAt (at 1000) [Timeout] c1
      (c3, o3) = feedAt (at 9000) [DatagramArrived path 1200, PacketDropped NoKeysYet, Timeout] c2
      probes outs = [ (l, elicits fs, n) | (l, fs, n) <- sentOf outs ]
      initials n = replicate n (InitialSpace, True, 1200)
  in conjoin
       [ counterexample "held at the window, the allowance not used up" ((connSent c1, connSendStop c1) === (2400, CC.Window))
       , counterexample "one probe: past the window, up to the allowance" (probes o2 === initials 1 .&&. connSent c2 === 3600)
       , counterexample "at the limit, no timer" (timer c2 === Nothing .&&. connSendStop c2 === CC.Allowance)
       , counterexample "a datagram's allowance: two more, and no data past the window with them" (probes o3 === initials 2 .&&. connSent c3 === 6000) ]

-- | A server held by the limit with Handshake data in flight (its
-- Initial carries ACKs alone, not in flight, so the PTO's space is the
-- Handshake), given 3 octets of allowance at a time by datagrams whose
-- packets are dropped: held while too few for a probe, and whenever the
-- PTO is armed, it fires with an ack-eliciting Handshake packet. A
-- probe's room short of what 'packet' needs would arm a PTO with no
-- probe to send; the limit is judged per probe (step 4, R G9).
probeRoom :: Property
probeRoom =
  let (c0, _) = feedAt t0 [Tls [TlsSend HandshakeSpace (B.replicate 5000 2)]] (serverAt False)
      tries = [ (n, c, timer c) | n <- [1 .. 30], let (c, _) = feedAt (at 1) [DatagramArrived path n, PacketDropped NoKeysYet] c0 ]
      fired = [ (n, [ l | (l, fs, _) <- sentOf o, elicits fs ]) | (n, c, Just (t, _)) <- tries, let (_, o) = feedAt t [Timeout] c ]
  in conjoin
       [ counterexample ("the limit nearly reached: " ++ show (connSent c0)) (connSent c0 > 3550 .&&. timer c0 === Nothing)
       , counterexample "held with a little allowance, armed with more" (any (\(_, _, t) -> t == Nothing) tries .&&. not (null fired))
       , conjoin [ counterexample ("armed with " ++ show (3 * n) ++ " octets more: " ++ show ls) (HandshakeSpace `elem` ls) | (n, ls) <- fired ] ]

-- | The client's ClientHello acknowledged at 10 ms, with the server's
-- first Initial: what it has in flight is its padded Initial of ACKs,
-- not ack-eliciting, and no Handshake packet of it is acknowledged, so
-- the anti-deadlock timer, 30 ms from that ACK's packet (10 + 4 x 5 ms
-- after the 10 ms sample), sent at 15 ms when the shell answers. With
-- Handshake keys its probe is a Handshake packet; without, an Initial
-- padded to 1200. The server's ACK of the Handshake probe: the client
-- knows its address is validated, and with nothing ack-eliciting in
-- flight it has no timer.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.2.1
-- # That is, the
-- # client MUST set the PTO timer if the client has not received an
-- # acknowledgment for any of its Handshake packets and the handshake is
-- # not confirmed (see Section 4.1.2 of [QUIC-TLS]), even if there are no
-- # packets in flight.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.2.1
-- # When the PTO fires, the client MUST send a Handshake packet if it
-- # has Handshake keys, otherwise it MUST send an Initial packet in a UDP
-- # datagram with a payload of at least 1200 bytes.
antiDeadlock :: Property
antiDeadlock =
  -- the step that asks TLS sends nothing; the shell's answer does
  let (c0, _) = feedAt (at 10) [DatagramArrived path 1200, fromServer InitialSpace 0 [Ack 0 0 [(0, 0)] Nothing, Crypto 0 "sh"]] clientSent
      (c1, _) = feedAt (at 15) [Tls []] c0
      (keyed, _) = feedAt (at 15) [Tls [TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)]] c0
      (_, early) = feedAt (at 44) [Timeout] keyed
      (k2, withKeys) = feedAt (at 45) [Timeout] keyed
      (i2, without) = feedAt (at 45) [Timeout] c1
      probePn = maximum [ outNumber p | OutDatagram ps <- datagramsOf withKeys, p <- ps, outKey p == KeyId 4 ]
      (k3, _) = feedAt (at 50) [fromServer HandshakeSpace 0 [Ack probePn 0 [(probePn, probePn)] Nothing]] k2
  in conjoin
       [ counterexample "nothing ack-eliciting in flight, the padded ACK in flight"
           (S.elicitingInFlight (S.spaceIn InitialSpace (connSpaces c1)) === 0 .&&. S.bytesInFlight (S.spaceIn InitialSpace (connSpaces c1)) === 1200)
       , counterexample "armed 30 ms after its padded packet" (fmap fst (timer c1) === Just (at 45))
       , sentOf early === []
       , counterexample "a Handshake packet, ack-eliciting" (map (\(l, fs, _) -> (l, elicits fs)) (sentOf withKeys) === [(HandshakeSpace, True)])
         -- its first Handshake packet: the Initial keys go with it, and
         -- the PTO count with them (A.11)
       , counterexample "the Initial space discarded, the count reset"
           (InitialSpace `elem` connDiscarded k2 .&&. R.ptoCount (connRecovery k2) === 0)
       , counterexample "an Initial padded to 1200, ack-eliciting"
           (map (\(l, fs, n) -> (l, elicits fs, n)) (sentOf without) === [(InitialSpace, True, 1200)])
       , R.ptoCount (connRecovery i2) === 1
       , counterexample "a Handshake ACK: validated, nothing in flight, no timer" (timer k3 === Nothing) ]

-- | A validated server with Initial and Handshake CRYPTO in flight: its
-- PTO (999 ms, no sample) sends two datagrams, each with an Initial and
-- a Handshake packet, all ack-eliciting (PINGs: nothing is owed in 4a).
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.4
-- # All probe packets sent on a PTO MUST be ack-eliciting.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.4
-- # When a PTO timer expires, a sender MUST send at least one ack-
-- # eliciting packet in the packet number space as a probe.
probesEverySpace :: Property
probesEverySpace =
  let (c1, o1) = feedAt t0 [Tls [TlsSend InitialSpace "sh", TlsSend HandshakeSpace (B.replicate 500 2)]] (serverAt True)
      (_, early) = feedAt (at 998) [Timeout] c1
      (c2, o2) = feedAt (at 999) [Timeout] c1
  in conjoin
       [ fmap snd (timer c1) === Just (PtoMode InitialSpace)
       , counterexample "the Deadline" (take 1 (reverse [ t | Deadline t <- o1 ]) === [at 999])
       , sentOf early === []
       , counterexample "two datagrams, each an Initial and a Handshake packet, ack-eliciting"
           (map (\(l, fs, _) -> (l, elicits fs)) (sentOf o2) === concat (replicate 2 [(InitialSpace, True), (HandshakeSpace, True)]))
       , length (datagramsOf o2) === 2
       , R.ptoCount (connRecovery c2) === 1 ]

-- | A complete client, not confirmed, with only a 1-RTT PING
-- ack-eliciting in flight: no timer (and no anti-deadlock timer, which
-- is for nothing ack-eliciting in flight anywhere, A.8). HANDSHAKE_DONE
-- confirms it (and discards the Handshake keys): the PTO is armed for
-- Application Data, with the server's 25 ms max_ack_delay. Once the PING
-- is acknowledged nothing is in flight, and a confirmed client knows the
-- server validated it (A.8), though no Handshake packet of it was ever
-- acknowledged: no timer, no anti-deadlock probe.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.1
-- # An endpoint MUST NOT set its PTO timer for the Application Data
-- # packet number space until the handshake is confirmed.
appAfterConfirmed :: Property
appAfterConfirmed =
  let complete = fst (feedAt t0
        [ fromServer InitialSpace 0 [Ack 0 0 [(0, 0)] Nothing, Crypto 0 "sh"]
        , Tls [TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)]
        , Tls [ TlsKeys ApplicationSpace Read (KeyId 5), TlsKeys ApplicationSpace Write (KeyId 6)
              , TlsDone "hq-interop" serverParams ] ] clientSent)
      (c1, o1) = feedAt t0 [(Probe 0)] complete
      (c2, _) = feedAt (at 20) [PacketOpened path (Opening ApplicationSpace 0 Current 0x40 ours 0) (encodeFrames [HandshakeDone])] c1
      pingPn = maximum [ outNumber p | OutDatagram ps <- datagramsOf o1, p <- ps, outKey p == KeyId 6 ]
      (c3, _) = feedAt (at 25) [PacketOpened path (Opening ApplicationSpace 1 Current 0x40 ours 0) (encodeFrames [Ack pingPn 0 [(pingPn, pingPn)] Nothing])] c2
      rec = connRecovery c2
      Duration p = R.ptoPeriod (milliseconds 25) rec
  in conjoin
       [ counterexample "the PING sent" (any (\(l, fs, _) -> l == ApplicationSpace && Ping `elem` fs) (sentOf o1))
       , connState c1 === Complete
       , counterexample "no timer" (timer c1 === Nothing)
       , connState c2 === Confirmed
       , timer c2 === Just (addDuration t0 (Duration p), PtoMode ApplicationSpace)
       , counterexample "acknowledged: no timer" (timer c3 === Nothing) ]
  where
    serverParams = encodeTransportParameters defaultTransportParameters
      { tpInitialSourceConnectionId = Just (bytesOf ours)
      , tpOriginalDestinationConnectionId = Just (bytesOf original) } []

-- | The validated server's PTO at 999 ms; its probes then, the next
-- timer two PTOs after them, then four; an ACK of a probe resets the
-- count.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.1
-- # When a PTO timer expires, the PTO backoff MUST be increased,
-- # resulting in the PTO period being set to twice its current value.
backoff :: Property
backoff =
  let (c1, _) = feedAt t0 [Tls [TlsSend InitialSpace "sh"]] (serverAt True)
      (c2, o2) = feedAt (at 999) [Timeout] c1
      (c3, _) = feedAt (at (999 + 2 * 999)) [Timeout] c2
      probe = maximum [ outNumber p | OutDatagram ps <- datagramsOf o2, p <- ps, outKey p == KeyId 2 ]
      (c4, _) = feedAt (at 3000) [fromClient InitialSpace 1 [Ack probe 0 [(probe, probe)] Nothing]] c3
  in conjoin
       [ fmap fst (timer c1) === Just (at 999)
       , fmap fst (timer c2) === Just (at (999 + 2 * 999))
       , fmap fst (timer c3) === Just (at (999 + 2 * 999 + 4 * 999))
       , R.ptoCount (connRecovery c3) === 2
       , R.ptoCount (connRecovery c4) === 0 ]

-- | A confirmed server's HANDSHAKE_DONE in flight, then our close: no
-- loss timer among the deadlines, and a Timeout past where the PTO was
-- sends nothing.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # *  Connection close signals, including packets that contain
-- #    CONNECTION_CLOSE frames, are not sent again when packet loss is
-- #    detected.
offWhenClosing :: Property
offWhenClosing =
  let confirmed = serverConfirmed clientParams
      armed = timer confirmed
      (c1, o1) = feedAt (at 1) [Shutdown 0 ""] confirmed
      (_, o2) = feedAt (at 1500) [Timeout] c1
  in conjoin
       [ counterexample "armed before" (fmap snd armed === Just (PtoMode ApplicationSpace))
       , connState c1 === Closing
       , counterexample "only closing's end" ([ t | Deadline t <- o1 ] === [ t | ClosingUntil t <- o1 ])
       , counterexample "nothing sent" (datagramsOf o2 === [] .&&. [ () | SendClose _ <- o2 ] === []) ]
  where
    clientParams = encodeTransportParameters defaultTransportParameters { tpInitialSourceConnectionId = Just (bytesOf clientScid) } []

-- | A confirmed server, with the client's parameters given; 1-RTT keys
-- 5 and 6, its HANDSHAKE_DONE sent.
serverConfirmed :: ByteString -> Conn
serverConfirmed = serverConfirmedWith settings B.empty

-- | 'serverConfirmed' with settings and first entropy given.
serverConfirmedWith :: ConnSettings -> ByteString -> ByteString -> Conn
serverConfirmedWith st entropy params = fst (feedAt t0
  [ fromClient HandshakeSpace 0 [Ping]
  , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
        , TlsDone "hq-interop" params ] ] (serverAtWith st entropy True))

-- | Five or more packets of stream data; the fifth acknowledged at 10
-- ms, so the first is declared lost (packet threshold) and the RTT is
-- 10 ms: three PTOs with the client's 25 ms max_ack_delay are 3 x (10 +
-- 20 + 25) = 165 ms. A late ACK of the first 164 ms after the loss
-- acknowledges its octets; 165 ms after, its record is gone.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # A sender SHOULD avoid retransmitting information from packets once
-- # they are acknowledged.  This includes packets that are acknowledged
-- # after being declared lost, which can happen in the presence of
-- # network reordering.
lostLifetime :: Property
lostLifetime =
  let params = encodeTransportParameters defaultTransportParameters
        { tpInitialSourceConnectionId = Just (bytesOf clientScid), tpInitialMaxData = 100000
        , tpInitialMaxStreamDataUni = 100000, tpInitialMaxStreamsUni = 1 } []
      (c1, o1) = feedAt t0 [StreamSend (StreamId 3) [B.replicate 5000 7] True] (serverConfirmed params)
      pns = [ outNumber p | OutDatagram ps <- datagramsOf o1, p <- ps, outKey p == KeyId 6 ]
      firstPn = minimum pns
      fifth = sort pns !! 4
      (c2, _) = feedAt (at 10) [fromClient ApplicationSpace 1 [Ack fifth 0 [(fifth, fifth)] Nothing]] c1
      lateAt ms = snd (feedAt (at (10 + ms)) [fromClient ApplicationSpace 2 [Ack firstPn 0 [(firstPn, firstPn)] Nothing]] c2)
      acked outs = [ n | StreamAcknowledged _ n <- outs ]
  in conjoin
       [ counterexample (show pns) (length pns >= 5)
       , counterexample "declared lost, kept" (firstPn `elem` map sentNumber (S.lostPackets (S.spaceIn ApplicationSpace (connSpaces c2))))
       , counterexample "164 ms after: acknowledged" (acked (lateAt 164) /= [])
       , counterexample "165 ms after: gone" (acked (lateAt 165) === []) ]

-- | Two packets declared lost, then no ACK again: what is sent again
-- stays in flight, so the PTO goes on firing, and the first past the
-- records' lifetime forgets them.
lostForgotten :: Property
lostForgotten =
  let params = encodeTransportParameters defaultTransportParameters
        { tpInitialSourceConnectionId = Just (bytesOf clientScid), tpInitialMaxData = 100000
        , tpInitialMaxStreamDataUni = 100000, tpInitialMaxStreamsUni = 1 } []
      (c1, o1) = feedAt t0 [StreamSend (StreamId 3) [B.replicate 5000 7] True] (serverConfirmed params)
      pns = [ outNumber p | OutDatagram ps <- datagramsOf o1, p <- ps, outKey p == KeyId 6 ]
      firstPn = minimum pns
      fifth = sort pns !! 4
      (c2, _) = feedAt (at 10) [fromClient ApplicationSpace 1 [Ack fifth 0 [(fifth, fifth)] Nothing]] c1
      fires = iterate (\c -> maybe c (\(t, _) -> fst (feedAt t [Timeout] c)) (timer c)) c2
      kept c = firstPn `elem` map sentNumber (S.lostPackets (S.spaceIn ApplicationSpace (connSpaces c)))
  in conjoin
       [ counterexample "declared lost, kept" (kept c2)
       , counterexample "forgotten by the sixth firing" (not (kept (fires !! 6)))
       , counterexample "still connected" (connState (fires !! 6) === Confirmed) ]

-- | RFC 9002 Section 2: "Packets are considered in flight when they are
-- ack-eliciting or contain a PADDING frame". The client acknowledges the
-- server's Initial in a datagram padded to 1200: in flight, 1200 octets,
-- not ack-eliciting; it sent nothing else since its ClientHello was
-- acknowledged.
paddedInFlight :: Property
paddedInFlight =
  let (c1, o1) = feedAt (at 10) [DatagramArrived path 1200, fromServer InitialSpace 0 [Ack 0 0 [(0, 0)] Nothing, Crypto 0 "sh"], Tls []] clientSent
      sp = S.spaceIn InitialSpace (connSpaces c1)
  in conjoin
       [ map (\(l, fs, n) -> (l, elicits fs, n)) (sentOf o1) === [(InitialSpace, False, 1200)]
       , S.bytesInFlight sp === 1200
       , S.elicitingInFlight sp === 0 ]

-- | RFC 9000 Section 19.3: the ACK Delay is in microseconds, multiplied
-- by 2 to the ack_delay_exponent; 3 by default.
ackDelayDecoded :: Property
ackDelayDecoded = conjoin
  [ R.decodeAckDelay 3 10 === Duration 80000
  , R.decodeAckDelay 0 10 === Duration 10000
  , R.decodeAckDelay 20 (2 ^ (62 :: Int)) === Duration maxBound ]

-- | The PTO fires at the start of the step whose packet is the peer's
-- CONNECTION_CLOSE: the timer it sets is never read while draining, so
-- an unforced time would hold the connection before the close (C1).
noTimerThunk :: Property
noTimerThunk = ioProperty $ do
  let confirmed = serverConfirmed (encodeTransportParameters defaultTransportParameters { tpInitialSourceConnectionId = Just (bytesOf clientScid) } [])
      (c, _) = feedAt (at 1100) [fromClient ApplicationSpace 0 [ConnectionClose 0 Nothing ""]] confirmed
  r <- evaluate (connRecovery c)
  paths <- thunkPaths r
  pure (connState c === Draining .&&. R.ptoCount (connRecovery c) === 1 .&&. paths === [])

-- | An unvalidated server's Initial and Handshake CRYPTO in flight, and
-- 3000 more octets of Initial CRYPTO held by the amplification limit;
-- a datagram unblocks it 2 s later, past its PTO, and the probes go in
-- the Timeout that follows with the held octets owed. They would fill
-- the first datagram, crowding out the Handshake probe: a lower level
-- leaves room for the higher levels' probes, so both probe datagrams
-- carry a Handshake probe (Fable's review of 4a-i, C2).
probesCrowded :: Property
probesCrowded =
  let (c0, _) = feedAt t0 [Tls [TlsSend InitialSpace "sh", TlsSend HandshakeSpace (B.replicate 500 2)]] (serverAt False)
      (c1, _) = feedAt t0 [Tls [TlsSend InitialSpace (B.replicate 5000 1)]] c0
      (_, o2) = feedAt (at 2000) [DatagramArrived path 1200, PacketDropped NoKeysYet, Timeout] c1
      perDatagram = [ [ (lvl, any S.isAckEliciting fs) | p <- ps, let lvl = levelOf (outKey p), Right fs <- [decodeFrames (typeOf lvl) (outPayload p)] ]
                    | OutDatagram ps <- datagramsOf o2 ]
      levelOf k = case k of
        KeyId 2 -> InitialSpace
        KeyId 4 -> HandshakeSpace
        _ -> ApplicationSpace
      typeOf lvl = case lvl of
        InitialSpace -> Initial
        HandshakeSpace -> Handshake
        ApplicationSpace -> OneRtt
  -- the two probes, and after them, from 4b-ii, the rest of the
  -- Handshake octets they took (each probe's Handshake packet only the
  -- room left for it)
  in counterexample (show perDatagram) $
       length perDatagram >= 2 .&&. all (\d -> (HandshakeSpace, True) `elem` d) (take 2 perDatagram)

-- | A confirmed server whose client sends ack_delay_exponent 0: a PING at
-- 0 ms acknowledged at 10 ms (the first sample, 10 ms), another at 100 ms
-- acknowledged at 140 ms with an ACK Delay of 20000, 20 ms at exponent 0
-- (160 ms at the default 3, capped at max_ack_delay's 25). The sample of
-- 40 ms less 20 is 20 ms, so smoothed_rtt is (7 x 10 + 20) / 8 = 11.25 ms.
ackDelayWired :: Property
ackDelayWired =
  let params = encodeTransportParameters defaultTransportParameters
        { tpInitialSourceConnectionId = Just (bytesOf clientScid), tpAckDelayExponent = 0 } []
      s0 = serverConfirmed params
      pingOf outs = maximum [ outNumber p | OutDatagram ps <- datagramsOf outs, p <- ps, outKey p == KeyId 6 ]
      (s1, o1) = feedAt t0 [(Probe 0)] s0
      p1 = pingOf o1
      (s2, _) = feedAt (at 10) [fromClient ApplicationSpace 1 [Ack p1 0 [(p1, p1)] Nothing]] s1
      (s3, o3) = feedAt (at 100) [(Probe 0)] s2
      p2 = pingOf o3
      (s4, _) = feedAt (at 140) [fromClient ApplicationSpace 2 [Ack p2 20000 [(p2, p2)] Nothing]] s3
  in conjoin
       [ R.smoothedRtt (connRecovery s2) === milliseconds 10
       , R.latestRtt (connRecovery s4) === milliseconds 40
       , R.smoothedRtt (connRecovery s4) === Duration 11250000 ]

------------------------------------------------------------------------
-- Part 4a-ii

-- | The client's parameters, nothing more.
plainParams :: ByteString
plainParams = encodeTransportParameters defaultTransportParameters { tpInitialSourceConnectionId = Just (bytesOf clientScid) } []

-- | 64 random bits, as the core reads them: big-endian.
bits64 :: Word64 -> ByteString
bits64 w = B.pack [ fromIntegral (w `div` (256 ^ k)) | k <- [7, 6 .. 0 :: Int] ]

-- | The 1-RTT packet numbers sent.
oneRttNumbers :: [Output] -> [Word64]
oneRttNumbers outs = [ outNumber p | OutDatagram ps <- datagramsOf outs, p <- ps, outKey p == KeyId 6 ]

appSpace :: Conn -> S.Space
appSpace = S.spaceIn ApplicationSpace . connSpaces

-- | A confirmed server whose first entropy draws 202 and 453: in [0,
-- 64) that is 10, in [64, 128) 64 + 5, so it skips 10, then 69.
skipping :: Conn
skipping = serverConfirmedWith settings (bits64 202 <> bits64 453) plainParams

-- | Fifteen PINGs from 'skipping': packet numbers 1 to 16 but 10.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-21.4
-- # An endpoint MAY skip packet numbers when sending
-- # packets to detect this behavior.
skipDrawn :: Property
skipDrawn =
  let (c, outs) = feedAt (at 1) (replicate 15 (Probe 0)) skipping
  in conjoin
       [ counterexample "the first skip drawn at once" (S.nextSkip (appSpace skipping) === Just 10)
       , counterexample "8 octets left of 40: 32 asked for" (entropyWanted skipping === 32)
       , oneRttNumbers outs === [1 .. 9] ++ [11 .. 16]
       , S.skippedNumbers (appSpace c) === [10]
       , counterexample "the next in [64, 128)" (S.nextSkip (appSpace c) === Just 69)
       , counterexample "both draws used: 40 octets asked for" (entropyWanted c === 40) ]

-- | Without entropy nothing is skipped in 70 packets; 8 octets given at
-- packet 20 draw from 20 on (the range [0, 64) from there); with
-- skipping off none is used here (a confirmed server keeps 40 octets for
-- its challenges; 'MigrationTests' has the client's amounts).
skipEntropy :: Property
skipEntropy =
  let bare = serverConfirmed plainParams
      (c1, o1) = feedAt (at 1) (replicate 19 (Probe 0)) bare
      (c2, o2) = feedAt (at 2) (replicate 50 (Probe 0)) (addEntropy (bits64 91) c1)
      off = serverConfirmedWith settings { csSkipPacketNumbers = False } (bits64 10) plainParams
      offBare = serverConfirmedWith settings { csSkipPacketNumbers = False } B.empty plainParams
      (c3, o3) = feedAt (at 1) (replicate 15 (Probe 0)) off
  in conjoin
       [ counterexample "none drawn" (S.nextSkip (appSpace bare) === Nothing .&&. entropyWanted bare === 40)
       , oneRttNumbers o1 === [1 .. 19]
       , counterexample "drawn from 20 on: 20 + 91 mod 44" (S.skippedNumbers (appSpace c2) === [23])
       , oneRttNumbers o2 === [20 .. 22] ++ [24 .. 70]
       , counterexample "skipping off: the challenges' octets alone, none used here" (entropyWanted offBare === 40 .&&. oneRttNumbers o3 === [1 .. 15] .&&. S.skippedNumbers (appSpace c3) === [] .&&. entropyWanted c3 === 32)
       , counterexample "c1 untouched" (S.skippedNumbers (appSpace c1) === []) ]

-- | Every CONNECTION_CLOSE frame we sealed: its code and frame type.
closesOf :: [Output] -> [(Word64, Maybe Word64)]
closesOf outs = [ (e, ft) | SealClose (OutDatagram ps) <- outs, p <- ps, Right fs <- [decodeFrames OneRtt (outPayload p)], ConnectionClose e ft _ <- fs ]

-- | An ACK range over the skipped 10 closes the connection.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.1
-- # An endpoint SHOULD treat receipt of an acknowledgment for a packet it
-- # did not send as a connection error of type PROTOCOL_VIOLATION, if it
-- # is able to detect the condition.
ackOfSkipped :: Property
ackOfSkipped =
  let (c, _) = feedAt (at 1) (replicate 15 (Probe 0)) skipping
      (c1, o1) = feedAt (at 2) [fromClient ApplicationSpace 1 [Ack 11 0 [(9, 11)] Nothing]] c
      (_, ok) = feedAt (at 2) [fromClient ApplicationSpace 1 [Ack 11 0 [(11, 11), (1, 9)] Nothing]] c
  in conjoin
       [ closesOf o1 === [(0x0a, Just 0x02)], connState c1 === Closing
       , counterexample "around it: fine" (closesOf ok === []) ]

-- | An ACK of 11 and 12 passes 10: it is forgotten, and a later ACK of
-- 10 acknowledges nothing and closes nothing (safe while nothing undoes
-- a congestion response, step 4 R C7).
skipPassed :: Property
skipPassed =
  let (c, _) = feedAt (at 1) (replicate 15 (Probe 0)) skipping
      (c1, _) = feedAt (at 2) [fromClient ApplicationSpace 1 [Ack 12 0 [(11, 12)] Nothing]] c
      (c2, o2) = feedAt (at 3) [fromClient ApplicationSpace 2 [Ack 10 0 [(10, 10)] Nothing]] c1
      -- unacknowledged, a skipped number is kept for its lifetime only
      sp = appSpace c
      -- an ACK below it does not pass it (Fable's review, G2)
      (below, _) = feedAt (at 2) [fromClient ApplicationSpace 1 [Ack 9 0 [(1, 9)] Nothing]] c
  in conjoin
       [ counterexample "below it: kept" (S.skippedNumbers (appSpace below) === [10])
       , S.skippedNumbers (appSpace c1) === []
       , closesOf o2 === [], connState c2 === Confirmed
       , counterexample "its lifetime: 1 ms skipped, gone at 1 + 100"
           (S.skippedNumbers (S.pruneLost (at 100) (milliseconds 100) sp) === [10]
            .&&. S.skippedNumbers (S.pruneLost (at 101) (milliseconds 100) sp) === []) ]

-- | Packet numbers, not packets sent, count: 9, 11, 12 sent around the
-- skipped 10, an ACK of 12 declares 9 lost (12 >= 9 + 3), not 11.
skipThreshold :: Property
skipThreshold =
  let (c, _) = feedAt (at 1) (replicate 15 (Probe 0)) skipping
      (c1, _) = feedAt (at 2) [fromClient ApplicationSpace 1 [Ack 12 0 [(12, 12)] Nothing]] c
      left = map S.sentNumber (S.sentUpTo 12 (appSpace c1))
  in counterexample (show left) (9 `notElem` left .&&. 11 `elem` left .&&. 8 `notElem` left)

-- | The client's PINGs two at a time, so each pair is acknowledged at
-- once, alone: the 20th ACK carries a PING, the 21st does not.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.2.4
-- # In such a case, a receiver could
-- # send a PING or other small ack-eliciting frame occasionally, such as
-- # once per round trip, to elicit an ACK from the peer.
pingAfterAcks :: Property
pingAfterAcks =
  let s0 = serverConfirmed plainParams
      pair k = [fromClient ApplicationSpace (2 * k) [Ping], fromClient ApplicationSpace (2 * k + 1) [Ping]]
      sentFor k c = let (c', outs) = feedAt (at 1) (pair k) c in (c', [ fs | (ApplicationSpace, fs, _) <- sentOf outs ])
      go _ [] = []
      go c (k : ks) = let (c', fss) = sentFor k c in fss : go c' ks
      perPair = go s0 [1 .. 21]
      shape fss = [ (any isAck fs, Ping `elem` fs) | fs <- fss ]
      isAck f = case f of
        Ack {} -> True
        _ -> False
  in counterexample (show (map shape perPair)) $ conjoin
       [ take 19 (map shape perPair) === replicate 19 [(True, False)]
       , perPair !! 19 `seq` shape (perPair !! 19) === [(True, True)]
       , shape (perPair !! 20) === [(True, False)] ]

-- | A client's ClientHello at 0 ms, a Retry at 50 ms: the records
-- forgotten, the PTO count and timer reset, and 50 ms the initial RTT
-- (not a sample: no first sample, min_rtt unset); the ClientHello again
-- with the new keys, its timer from the new estimate: 50 + 4 x 25 ms.
retryReset :: Property
retryReset =
  let (fast, _) = feedAt (at 2) [RetryReceived (cid 0x44) "token"] clientSent
      (fastKeyed, _) = feedAt (at 2) [Tls [TlsKeys InitialSpace Read (KeyId 7), TlsKeys InitialSpace Write (KeyId 8)]] fast
      (c1, _) = feedAt (at 50) [RetryReceived (cid 0x44) "token"] clientSent
      (c2, _) = feedAt (at 50) [Tls [TlsKeys InitialSpace Read (KeyId 7), TlsKeys InitialSpace Write (KeyId 8)]] c1
      r = connRecovery c2
      initialIn c = S.spaceIn InitialSpace (connSpaces c)
  in conjoin
       [ counterexample "the old Initial forgotten" (S.bytesInFlight (initialIn c1) === 0 .&&. timer c1 === Nothing)
       , R.smoothedRtt r === milliseconds 50, R.rttVar r === milliseconds 25
       , R.firstRttSample r === Nothing, R.ptoCount r === 0
       , counterexample "the ClientHello again" (S.bytesInFlight (initialIn c2) === 1200)
       , fmap fst (timer c2) === Just (at (50 + 150))
         -- a Retry 2 ms after the ClientHello: the floor's 10 ms
       , counterexample "floored at 10 ms" (R.smoothedRtt (connRecovery fast) === milliseconds 10 .&&. R.rttVar (connRecovery fast) === milliseconds 5
                                            .&&. fmap fst (timer fastKeyed) === Just (at (2 + 30))) ]

-- | Our PING at 0 ms; the client's packet with its ACK and a PING arrived
-- at 10 ms but is replayed at 50 ms: the sample is 10 ms; our ACK of
-- its PING, sent at once (its 20 ms timer passed), reports the 40 ms
-- waited (40000 us at exponent 3: 5000).
replayedArrival :: Property
replayedArrival =
  let (s1, o1) = feedAt t0 [(Probe 0)] (serverConfirmed plainParams)
      p1 = maximum (oneRttNumbers o1)
      replay = PacketOpenedAt (at 10) path (Opening ApplicationSpace 1 Current 0x40 clientScid 0)
                 (encodeFrames [Ack p1 0 [(p1, p1)] Nothing, Ping])
      (s2, o2) = feedAt (at 50) [replay] s1
  in conjoin
       [ R.latestRtt (connRecovery s2) === milliseconds 10
       , [ d | (ApplicationSpace, fs, _) <- sentOf o2, Ack _ d _ _ <- fs ] === [5000] ]

-- | Nine PINGs take numbers 1 to 9; 10 is due but no packet has been
-- built, so nothing is skipped yet. Ten seconds later (past three PTOs,
-- 3 x 1024 ms) the next packet skips it, stamped then, and an ACK over
-- it a millisecond later is still refused. Taken on a look that built
-- nothing, it would have been stamped at 1 ms and forgotten by then.
skipWhenSent :: Property
skipWhenSent =
  let (c1, _) = feedAt (at 1) (replicate 9 (Probe 0)) skipping
      (c2, o2) = feedAt (at 10000) [(Probe 0)] c1
      (_, o3) = feedAt (at 10001) [fromClient ApplicationSpace 1 [Ack 11 0 [(9, 11)] Nothing]] c2
  in conjoin
       [ counterexample "not skipped before a packet follows" (S.skippedNumbers (appSpace c1) === [])
       , counterexample "skipped with the packet" (10 `notElem` oneRttNumbers o2 .&&. S.skippedNumbers (appSpace c2) === [10])
       , closesOf o3 === [(0x0a, Just 0x02)] ]

-- | Our PING at 20 ms; a replayed packet that arrived at 10 ms
-- acknowledges it: a peer acknowledging what it cannot have received.
-- No sample (a 0 one would pin min_rtt at 0).
noSampleFromFuture :: Property
noSampleFromFuture =
  let (s1, o1) = feedAt (at 20) [(Probe 0)] (serverConfirmed plainParams)
      p1 = maximum (oneRttNumbers o1)
      replay = PacketOpenedAt (at 10) path (Opening ApplicationSpace 1 Current 0x40 clientScid 0)
                 (encodeFrames [Ack p1 0 [(p1, p1)] Nothing])
      (s2, _) = feedAt (at 30) [replay] s1
  in R.firstRttSample (connRecovery s2) === Nothing

-- | A space that has sent 300 packets, its first skip range [0, 64)
-- never drawn: the skip is drawn in [256, 512), from 300 on.
skipAfterRange :: Property
skipAfterRange =
  let sp = iterate (S.packetSent S.firstContext t0 True Nothing 50) (S.newSpace ApplicationSpace) !! 300
  in conjoin
       [ S.nextSkip (S.scheduleSkip 0 sp) === Just 300
       , S.nextSkip (S.scheduleSkip 1000 sp) === Just (300 + 1000 `mod` 212) ]

-- | A client with a 10 ms initial RTT: its ClientHello at 0 ms, its two
-- PTO probes at 30 ms; a Retry at 50 ms: 50 ms, from the first. Another
-- whose Retry comes at 100 ms, the step its second PTO (90 ms) fires
-- in: the probes owed go with the Retry, and the new keys send only the
-- ClientHello.
retryFirstInitial :: Property
retryFirstInitial =
  let st = settings { csInitialRtt = milliseconds 10 }
      sent = fst (feedAt t0 [ Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
                                  , TlsSend InitialSpace (B.replicate 300 1) ] ]
                    (either error fst (newClient st t0 (ClientStart path original clientScid "localhost" False B.empty))))
      (probed, op) = feedAt (at 30) [Timeout] sent
      (r1, _) = feedAt (at 50) [RetryReceived (cid 0x44) "token"] probed
      (r2, _) = feedAt (at 100) [RetryReceived (cid 0x44) "token"] probed
      (_, o3) = feedAt (at 100) [Tls [TlsKeys InitialSpace Read (KeyId 7), TlsKeys InitialSpace Write (KeyId 8)]] r2
  in conjoin
       [ counterexample "two probes at 30 ms" (length (datagramsOf op) === 2)
       , R.smoothedRtt (connRecovery r1) === milliseconds 50
       , counterexample "only the ClientHello" (length (datagramsOf o3) === 1) ]

-- | A validated server with Handshake data in flight, its PTO passed;
-- the client's Finished arrives in a datagram: the PTO fires in the
-- DatagramArrived step, but the confirmation the Finished brings
-- discards the Handshake keys before any probe is sent, so none is
-- (found by the interop runs: a Handshake probe sealed with keys
-- discarded in the same entry).
noProbeBeforeConfirmation :: Property
noProbeBeforeConfirmation =
  let (c1, _) = feedAt t0 [Tls [TlsSend HandshakeSpace (B.replicate 500 2)]] (serverAt True)
      (c2, o2) = feedAt (at 2000)
        [ DatagramArrived path 1200
        , fromClient HandshakeSpace 0 [Crypto 0 "finished"]
        , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
              , TlsDone "hq-interop" plainParams ]
        , Timeout ] c1
  in conjoin
       [ connState c2 === Confirmed
       , counterexample "no Handshake packet sent" ([ () | (HandshakeSpace, _, _) <- sentOf o2 ] === []) ]

-- | The client's PTO due as the server's flight arrives: the probes are
-- owed at Initial, and their datagram carries the client's Finished too,
-- its first Handshake packet, which discards the Initial keys and the
-- probes owed there as it is built. None are then owed (it was -1, which
-- stopped the timer for good: found by 4d-ii's random seeds), and the
-- Finished, lost, is sent again at the next PTO.
probesDiscardInitial :: Property
probesDiscardInitial =
  let due = maybe (error "no timer") fst (timer clientSent)
      (c0, _) = feedAt due [DatagramArrived path 1200] clientSent
      (c1, o1) = feedAt due
        [ fromServer InitialSpace 0 [Ack 0 0 [(0, 0)] Nothing, Crypto 0 "sh"]
        , Tls [ TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)
              , TlsSend HandshakeSpace "finished" ]
        , Timeout ] c0
      next = maybe (error "no timer after the probe") fst (timer c1)
      (c2, o2) = feedAt next [Timeout] c1
      finished os = length [ () | (HandshakeSpace, fs, _) <- sentOf os, Crypto 0 "finished" <- fs ]
  in conjoin
       [ counterexample "a PTO's two probes" (connProbesOwed c0 === 2)
       , counterexample "both levels in one datagram" (map (\(l, _, _) -> l) (sentOf o1) === [InitialSpace, HandshakeSpace] .&&. length (datagramsOf o1) === 1)
       , counterexample "the Initial space discarded" (InitialSpace `elem` connDiscarded c1)
       , counterexample "probes owed" ((connProbesOwed c1, connProbesOwed c2) === (0, 0))
       , finished o1 === 1
       , counterexample "sent again at the next PTO" (next > due .&&. finished o2 >= 1) ]

-- | A validated server's Initial and Handshake CRYPTO sent at 0 ms; a
-- datagram at 1000 ms, just past the 999 ms PTO: it fires there, and
-- the timer is re-armed at 2 x 999 ms from the sends, in the future.
-- The probes owed make the Deadline now, and go in the Timeout then.
probesDeadlineNow :: Property
probesDeadlineNow =
  let (c1, _) = feedAt t0 [Tls [TlsSend InitialSpace "sh", TlsSend HandshakeSpace (B.replicate 500 2)]] (serverAt True)
      (c2, o2) = feedAt (at 1000) [DatagramArrived path 1200, PacketDropped NoKeysYet] c1
      (_, o3) = feedAt (at 1000) [Timeout] c2
  in conjoin
       [ fmap fst (timer c2) === Just (at 1998)
       , take 1 (reverse [ t | Deadline t <- o2 ]) === [at 1000]
       , counterexample "the probes in the Timeout" (length (datagramsOf o3) === 2) ]
