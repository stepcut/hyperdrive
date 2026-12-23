-- | RFC 9002 Appendix A.4 to A.11 and B.2 to B.8, transliterated with
-- its own names, as
-- the oracle 'Hyperdrive.QUIC.Recovery' is compared with
-- (docs/quic-design.md, step 4, part 4a; F26, F27). It shares no code
-- with the core. Times are Integer nanoseconds.
--
-- Where it departs from the pseudocode, each for a reason the plan
-- records:
--
-- * Unset times and the infinite largest acknowledged are 'Nothing', not
--   zero (R C8): GetLossTimeAndSpace's zero would otherwise win over a
--   loss time that is set.
-- * 3/4, 7/8 and 9/8 of a time are rounded down once: (3 * a + b) / 4,
--   (7 * a + b) / 8, 9 * a / 8.
-- * "server is at anti-amplification limit" is judged per probe: the
--   timer is not set when the probe of the PTO's space would not fit
--   (R G9). The environment says whether it fits.
-- * Probes are not sent here: OnLossDetectionTimeout records which space
--   it would probe, and the packets come as their own sent events.
-- * Appendix B from part 4c: B.5's IsAppOrFlowControlLimited is the
--   core's verdict, given with each ACK (the branch is compared, the
--   predicate is the core's); congestion avoidance keeps its remainder
--   ('pending'), B.5's own alternative for an integer window (RFC 3465
--   Section 2.1), reset when the window is reduced; B.7 (ECN) never runs.
-- * Persistent congestion (B.8's InPersistentCongestion, which the
--   pseudocode leaves open) is Section 7.6.2 with the decided scope and
--   gates (docs/quic-design.md, "Plan: part 4c"): the application space
--   only; two ack-eliciting packets lost in the same event, sent after
--   both the first RTT sample and confirmation, more than the duration
--   apart, every number between them lost in that event. Then the RTT
--   estimate restarts as s2n-quic's: first_rtt_sample cleared, so the
--   next sample is a first one.
-- * The core forgets ACK-only records past 1000, which this model does
--   not; the generators keep ACK-only runs below that (re-review C3).
-- * No RTT sample from a packet sent after the ACK's time: an ACK in a
--   replayed packet is taken at its arrival (RFC 9000 Section 13.2.5),
--   and only a peer acknowledging what it cannot have received makes
--   that time earlier than the packet's (Fable's review of 4a-ii, C2;
--   met only beside the shells, part 4a-iii).
-- * A path MTU probe (part 4e) is in flight, but its loss is no
--   congestion event (RFC 9000 Section 14.4) and neither end of a
--   persistent congestion period; lost, it does not break the period's
--   run of numbers. 'onMtuChanged' is ours: Appendix B leaves open how
--   max_datagram_size changes. So is 'onPacketUnsent', a packet the
--   socket refused after OnPacketSent: the pseudocode has no such event.
module RecoveryModel
  ( Model(..)
  , SentP(..)
  , Mode(..)
  , Env(..)
  , Space(..)
  , Fire(..)
  , initialize
  , onPacketSent
  , onPacketUnsent
  , onDatagramReceived
  , onAckReceived
  , onLossDetectionTimeout
  , onPacketNumberSpaceDiscarded
  , onMtuChanged
  , kGranularity
  , confirmed
  ) where

import qualified Data.Map.Strict as M

data Space = Initial | Handshake | ApplicationData
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A.1.1.
data SentP = SentP
  { packet_number :: Integer
  , ack_eliciting :: Bool
  , in_flight     :: Bool
  , sent_bytes    :: Integer
  , time_sent     :: Integer
  , is_mtu_probe  :: Bool
  } deriving (Eq, Show)

data Mode = LossMode Space | PtoMode Space
  deriving (Eq, Show)

-- | What the endpoint knows that the pseudocode asks about.
data Env = Env
  { isServer           :: Bool
  , handshakeConfirmed :: Maybe Integer   -- ^ when
  , hasHandshakeKeys   :: Bool
  , max_ack_delay      :: Integer
  , probeFits          :: Space -> Bool
  }

-- | A.3.
data Model = Model
  { latest_rtt                        :: Integer
  , smoothed_rtt                      :: Integer
  , rttvar                            :: Integer
  , min_rtt                           :: Integer
  , first_rtt_sample                  :: Maybe Integer
  , loss_detection_timer              :: Maybe (Integer, Mode)
  , pto_count                         :: Int
  , time_of_last_ack_eliciting_packet :: M.Map Space (Maybe Integer)
  , largest_acked_packet              :: M.Map Space (Maybe Integer)
  , loss_time                         :: M.Map Space (Maybe Integer)
  , sent_packets                      :: M.Map Space (M.Map Integer SentP)
  , bytes_in_flight                   :: Integer
  , atAmplificationLimit              :: Bool      -- ^ the last SetLossDetectionTimer found the server there
  , receivedHandshakeAck              :: Bool
  , samples                           :: Int       -- ^ RTT samples taken, for the tests' coverage
    -- B.3
  , max_datagram_size                 :: Integer
  , congestion_window                 :: Integer
  , ssthresh                          :: Maybe Integer   -- ^ Nothing: infinite
  , congestion_recovery_start_time    :: Maybe Integer
  , pending                           :: Integer   -- ^ congestion avoidance's remainder (RFC 3465 Section 2.1)
  , persistents                       :: Int       -- ^ persistent congestion established, for the tests' coverage
  } deriving (Eq, Show)

confirmed :: Env -> Bool
confirmed = maybe False (const True) . handshakeConfirmed

-- | A.2.
kPacketThreshold :: Integer
kPacketThreshold = 3

kGranularity :: Integer
kGranularity = 1000000

spaces :: [Space]
spaces = [minBound .. maxBound]

perSpace :: a -> M.Map Space a
perSpace v = M.fromList [ (s, v) | s <- spaces ]

-- | A.4 and B.4, with kInitialRtt and the datagram size given.
initialize :: Integer -> Integer -> Model
initialize kInitialRtt mds = Model
  { latest_rtt = 0, smoothed_rtt = kInitialRtt, rttvar = kInitialRtt `div` 2, min_rtt = 0
  , first_rtt_sample = Nothing, loss_detection_timer = Nothing, pto_count = 0
  , time_of_last_ack_eliciting_packet = perSpace Nothing, largest_acked_packet = perSpace Nothing
  , loss_time = perSpace Nothing, sent_packets = perSpace M.empty, bytes_in_flight = 0
  , atAmplificationLimit = False, receivedHandshakeAck = False, samples = 0
  , max_datagram_size = mds, congestion_window = kInitialWindow mds, ssthresh = Nothing
  , congestion_recovery_start_time = Nothing, pending = 0, persistents = 0 }

-- | B.2.
kInitialWindow :: Integer -> Integer
kInitialWindow mds = min (10 * mds) (max 14720 (2 * mds))

kMinimumWindow :: Integer -> Integer
kMinimumWindow mds = 2 * mds

kPersistentCongestionThreshold :: Integer
kPersistentCongestionThreshold = 3

-- | A.5; first, whether the packet is a path MTU probe.
onPacketSent :: Bool -> Env -> Integer -> Integer -> Space -> Bool -> Bool -> Integer -> Model -> Model
onPacketSent is_mtu_probe' env now packet_number' pn_space ack_eliciting' in_flight' sent_bytes' m0 =
  let p = SentP packet_number' ack_eliciting' in_flight' sent_bytes' now is_mtu_probe'
      m = m0 { sent_packets = M.adjust (M.insert packet_number' p) pn_space (sent_packets m0) }
  in if in_flight'
       then setLossDetectionTimer env now
              (if ack_eliciting' then m { time_of_last_ack_eliciting_packet = M.insert pn_space (Just now) (time_of_last_ack_eliciting_packet m) } else m)
                { bytes_in_flight = bytes_in_flight m + sent_bytes' }
       else m

-- | What a timeout did.
data Fire = NoFire | LostOnTimer Space [Integer] | Probed Space | AntiDeadlock Space
  deriving (Eq, Show)

-- | A.6.
onDatagramReceived :: Env -> Integer -> Model -> (Fire, Model)
onDatagramReceived env now m
  | atAmplificationLimit m =
      let m' = setLossDetectionTimer env now m
      in case loss_detection_timer m' of
           Just (t, _) | t < now -> onLossDetectionTimeout env now m'
           _ -> (NoFire, m')
  | otherwise = (NoFire, m)

-- | A.7: the newly lost packets' numbers, and the model; with the
-- core's application-limited predicate for B.5, asked on the bytes in
-- flight before the ACK and the window and ssthresh after its losses
-- (B.5's IsAppOrFlowControlLimited runs in OnPacketAcked).
onAckReceived :: Env -> Integer -> Space -> Integer -> [(Integer, Integer)] -> Integer
              -> (Integer -> Integer -> Maybe Integer -> Bool) -> Model -> ([Integer], Model)
onAckReceived env now pn_space largest_acked ranges ack_delay isLimited m0 =
  let m1 = m0 { largest_acked_packet = M.insert pn_space (Just (maybe largest_acked (max largest_acked) (M.findWithDefault Nothing pn_space (largest_acked_packet m0)))) (largest_acked_packet m0)
              , receivedHandshakeAck = receivedHandshakeAck m0 || pn_space == Handshake }
      (newly_acked_packets, m2) = detectAndRemoveAckedPackets ranges pn_space m1
  in if null newly_acked_packets then ([], m2) else
       let largest = last newly_acked_packets
           m3 = if packet_number largest == largest_acked && includesAckEliciting newly_acked_packets
                     && time_sent largest <= now
                  then updateRtt env now ack_delay m2 { latest_rtt = now - time_sent largest }
                  else m2
           (lost_packets, m4) = detectAndRemoveLostPackets now pn_space m3
           m4' = onPacketsLost env now pn_space lost_packets m4
           appLimited = isLimited (bytes_in_flight m0) (congestion_window m4') (ssthresh m4')
           m5 = onPacketsAcked appLimited newly_acked_packets m4'
           m6 = if peerCompletedAddressValidation env m5 then m5 { pto_count = 0 } else m5
       in (map packet_number lost_packets, setLossDetectionTimer env now m6)

includesAckEliciting :: [SentP] -> Bool
includesAckEliciting = any ack_eliciting

-- | Lowest first.
detectAndRemoveAckedPackets :: [(Integer, Integer)] -> Space -> Model -> ([SentP], Model)
detectAndRemoveAckedPackets ranges pn_space m =
  let sent = M.findWithDefault M.empty pn_space (sent_packets m)
      acked = M.filterWithKey (\pn _ -> any (\(lo, hi) -> lo <= pn && pn <= hi) ranges) sent
  in (M.elems acked, m { sent_packets = M.insert pn_space (sent `M.difference` acked) (sent_packets m) })

updateRtt :: Env -> Integer -> Integer -> Model -> Model
updateRtt env now ack_delay0 m0 = let m = m0 { samples = samples m0 + 1 } in case first_rtt_sample m of
  Nothing -> m { min_rtt = latest_rtt m, smoothed_rtt = latest_rtt m, rttvar = latest_rtt m `div` 2, first_rtt_sample = Just now }
  Just _ ->
    let min_rtt' = min (min_rtt m) (latest_rtt m)
        ack_delay = if confirmed env then min ack_delay0 (max_ack_delay env) else ack_delay0
        adjusted_rtt = if latest_rtt m >= min_rtt' + ack_delay then latest_rtt m - ack_delay else latest_rtt m
    in m { min_rtt = min_rtt'
         , rttvar = (3 * rttvar m + abs (smoothed_rtt m - adjusted_rtt)) `div` 4
         , smoothed_rtt = (7 * smoothed_rtt m + adjusted_rtt) `div` 8 }

-- | B.8.
onPacketsLost :: Env -> Integer -> Space -> [SentP] -> Model -> Model
onPacketsLost env now pn_space lost_packets m0 =
  let inFlight = [ p | p <- lost_packets, in_flight p ]
      m1 = m0 { bytes_in_flight = bytes_in_flight m0 - sum (map sent_bytes inFlight) }
      m2 = case filter (not . is_mtu_probe) inFlight of
        [] -> m1
        congested -> onCongestionEvent now (maximum (map time_sent congested)) m1
  in case (first_rtt_sample m2, handshakeConfirmed env) of
       (Just first, Just conf) | pn_space == ApplicationData, inPersistentCongestion env first conf lost_packets m2 ->
         m2 { congestion_window = kMinimumWindow (max_datagram_size m2), congestion_recovery_start_time = Nothing
            , pending = 0, first_rtt_sample = Nothing, persistents = persistents m2 + 1 }
       _ -> m2

-- | Section 7.6.2, as decided: two ack-eliciting packets of this
-- event's, sent after the first sample and confirmation, more than the
-- duration apart, with every number between them lost in this event.
inPersistentCongestion :: Env -> Integer -> Integer -> [SentP] -> Model -> Bool
inPersistentCongestion env first conf lost_packets m =
  or [ time_sent b - time_sent a > duration && all (`elem` numbers) [packet_number a .. packet_number b]
     | a <- candidates, b <- candidates, packet_number a < packet_number b ]
  where
    numbers = map packet_number lost_packets
    candidates = [ p | p <- lost_packets, ack_eliciting p, not (is_mtu_probe p), time_sent p > first, time_sent p > conf ]
    duration = (smoothed_rtt m + max (4 * rttvar m) kGranularity + max_ack_delay env) * kPersistentCongestionThreshold

-- | A packet recorded as sent that never left: out of sent_packets and
-- of bytes_in_flight, no loss and no acknowledgement, and the timer set
-- again; time_of_last_ack_eliciting_packet stays. One no longer in
-- sent_packets changes nothing.
onPacketUnsent :: Env -> Integer -> Integer -> Space -> Model -> Model
onPacketUnsent env now pn pn_space m = case M.lookup pn =<< M.lookup pn_space (sent_packets m) of
  Nothing -> m
  Just p -> setLossDetectionTimer env now m
    { bytes_in_flight = if in_flight p then bytes_in_flight m - sent_bytes p else bytes_in_flight m
    , sent_packets = M.adjust (M.delete pn) pn_space (sent_packets m) }

-- | The path's datagram size changed: the window at least the new
-- minimum.
onMtuChanged :: Integer -> Model -> Model
onMtuChanged mds m = m { max_datagram_size = mds, congestion_window = max (congestion_window m) (kMinimumWindow mds) }

-- | B.6; MaybeSendOnePacket is not taken.
onCongestionEvent :: Integer -> Integer -> Model -> Model
onCongestionEvent now sent_time m
  | inCongestionRecovery sent_time m = m
  | otherwise =
      let ssthresh' = congestion_window m `div` 2
      in m { congestion_recovery_start_time = Just now, ssthresh = Just ssthresh'
           , congestion_window = max ssthresh' (kMinimumWindow (max_datagram_size m)), pending = 0 }

inCongestionRecovery :: Integer -> Model -> Bool
inCongestionRecovery sent_time m = maybe False (sent_time <=) (congestion_recovery_start_time m)

-- | B.5.
onPacketsAcked :: Bool -> [SentP] -> Model -> Model
onPacketsAcked appLimited ps m0 = foldl onPacketAcked m0 ps
  where
    onPacketAcked m p
      | not (in_flight p) = m
      | otherwise =
          let m' = m { bytes_in_flight = bytes_in_flight m - sent_bytes p }
          in if appLimited || inCongestionRecovery (time_sent p) m' then m'
             else if maybe True (congestion_window m' <) (ssthresh m')
               then m' { congestion_window = congestion_window m' + sent_bytes p }
               else let n = max_datagram_size m' * sent_bytes p + pending m'
                    in m' { congestion_window = congestion_window m' + n `div` congestion_window m'
                          , pending = n `mod` congestion_window m' }

-- | A.8.
getLossTimeAndSpace :: Model -> Maybe (Integer, Space)
getLossTimeAndSpace m = go spaces Nothing
  where
    go [] best = best
    go (s : rest) best = case M.findWithDefault Nothing s (loss_time m) of
      Just t | maybe True (\(b, _) -> t < b) best -> go rest (Just (t, s))
      _ -> go rest best

noAckElicitingInFlight :: Model -> Space -> Bool
noAckElicitingInFlight m s = not (any (\p -> ack_eliciting p && in_flight p) (M.findWithDefault M.empty s (sent_packets m)))

getPtoTimeAndSpace :: Env -> Integer -> Model -> Maybe (Integer, Space)
getPtoTimeAndSpace env now m
  | all (noAckElicitingInFlight m) spaces =
      Just (now + duration0, if hasHandshakeKeys env then Handshake else Initial)
  | otherwise = go spaces duration0 Nothing
  where
    duration0 = (smoothed_rtt m + max (4 * rttvar m) kGranularity) * 2 ^ pto_count m
    go [] _ best = best
    go (s : rest) duration best
      | noAckElicitingInFlight m s = go rest duration best
      | s == ApplicationData, not (confirmed env) = best
      | otherwise =
          let duration' = if s == ApplicationData then duration + max_ack_delay env * 2 ^ pto_count m else duration
              t = maybe 0 id (M.findWithDefault Nothing s (time_of_last_ack_eliciting_packet m)) + duration'
          in go rest duration' (if maybe True (\(b, _) -> t < b) best then Just (t, s) else best)

peerCompletedAddressValidation :: Env -> Model -> Bool
peerCompletedAddressValidation env m = isServer env || receivedHandshakeAck m || confirmed env

setLossDetectionTimer :: Env -> Integer -> Model -> Model
setLossDetectionTimer env now m = case getLossTimeAndSpace m of
  Just (earliest_loss_time, s) -> m { loss_detection_timer = Just (earliest_loss_time, LossMode s), atAmplificationLimit = False }
  Nothing
    | all (noAckElicitingInFlight m) spaces && peerCompletedAddressValidation env m ->
        m { loss_detection_timer = Nothing, atAmplificationLimit = False }
    | otherwise -> case getPtoTimeAndSpace env now m of
        Nothing -> m { loss_detection_timer = Nothing, atAmplificationLimit = False }
        Just (timeout, s)
          | not (probeFits env s) -> m { loss_detection_timer = Nothing, atAmplificationLimit = True }
          | otherwise -> m { loss_detection_timer = Just (timeout, PtoMode s), atAmplificationLimit = False }

-- | A.9, when the timer has passed.
onLossDetectionTimeout :: Env -> Integer -> Model -> (Fire, Model)
onLossDetectionTimeout env now m = case getLossTimeAndSpace m of
  Just (_, pn_space) ->
    let (lost_packets, m1) = detectAndRemoveLostPackets now pn_space m
    in (LostOnTimer pn_space (map packet_number lost_packets), setLossDetectionTimer env now (onPacketsLost env now pn_space lost_packets m1))
  Nothing ->
    let fired
          | all (noAckElicitingInFlight m) spaces = AntiDeadlock (if hasHandshakeKeys env then Handshake else Initial)
          | otherwise = maybe NoFire (Probed . snd) (getPtoTimeAndSpace env now m)
    in (fired, setLossDetectionTimer env now m { pto_count = pto_count m + 1 })

-- | A.10, lowest first.
detectAndRemoveLostPackets :: Integer -> Space -> Model -> ([SentP], Model)
detectAndRemoveLostPackets now pn_space m = case M.findWithDefault Nothing pn_space (largest_acked_packet m) of
  Nothing -> ([], m { loss_time = M.insert pn_space Nothing (loss_time m) })
  Just largest ->
    let loss_delay = max (9 * max (latest_rtt m) (smoothed_rtt m) `div` 8) kGranularity
        lost_send_time = now - loss_delay
        sent = M.findWithDefault M.empty pn_space (sent_packets m)
        step (lost, lt) unacked
          | packet_number unacked > largest = (lost, lt)
          | time_sent unacked <= lost_send_time || largest >= packet_number unacked + kPacketThreshold = (lost ++ [unacked], lt)
          | otherwise = (lost, Just (maybe (time_sent unacked + loss_delay) (min (time_sent unacked + loss_delay)) lt))
        (lost_packets, loss_time') = foldl step ([], Nothing) (M.elems sent)
    in ( lost_packets
       , m { loss_time = M.insert pn_space loss_time' (loss_time m)
           , sent_packets = M.insert pn_space (foldr (M.delete . packet_number) sent lost_packets) (sent_packets m) } )

-- | A.11.
onPacketNumberSpaceDiscarded :: Env -> Integer -> Space -> Model -> Model
onPacketNumberSpaceDiscarded env now pn_space m =
  let sent = M.findWithDefault M.empty pn_space (sent_packets m)
  in setLossDetectionTimer env now m
       { bytes_in_flight = bytes_in_flight m - sum [ sent_bytes p | p <- M.elems sent, in_flight p ]
       , sent_packets = M.insert pn_space M.empty (sent_packets m)
       , time_of_last_ack_eliciting_packet = M.insert pn_space Nothing (time_of_last_ack_eliciting_packet m)
       , loss_time = M.insert pn_space Nothing (loss_time m)
       , pto_count = 0 }
