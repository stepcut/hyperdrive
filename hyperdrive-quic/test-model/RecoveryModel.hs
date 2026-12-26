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
--   A challenge alone in its packet (step 5, part 5e) is the same: in
--   flight, and its loss no congestion event (RFC 9000 Section 9.4).
--
-- * Contexts are ours (step 5, part 5d-ii; RFC 9002 has one path): each
--   packet names the one it was sent in, A.3's and B.3's variables are
--   those of the one in use, and the others' are put away ('others').
--   Packets of one put away are lost by its own loss_delay, but touch
--   nothing of the one in use: no RTT sample, no window, no
--   bytes_in_flight, no congestion event, and in persistent congestion
--   they are numbers not lost.
--
-- 'initializeWith' gives the model departures: the places where ngtcp2
-- 1.23.0 does otherwise, for the differential against it (part 4f). With
-- none, as 'initialize' has it, the model is the RFC's.
module RecoveryModel
  ( Model(..)
  , SentP(..)
  , Mode(..)
  , Env(..)
  , Space(..)
  , Fire(..)
  , Departure(..)
  , initialize
  , initializeWith
  , onPacketSent
  , onPacketSentIn
  , outside
  , onPacketUnsent
  , onDatagramReceived
  , onAckReceived
  , onLossDetectionTimeout
  , onPacketNumberSpaceDiscarded
  , onMtuChanged
  , onNewContext
  , onContextReturned
  , onContextsForgotten
  , onLimitChanged
  , onLateAcked
  , flightOf
    -- * What only the departures read
  , onPacketsReclaimed
  , onWriteEnded
  , onEventBegun
  , kGranularity
  , confirmed
  ) where

import qualified Data.Map.Strict as M
import qualified Data.Set as S

data Space = Initial | Handshake | ApplicationData
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A.1.1.
data SentP = SentP
  { packet_number :: Integer
  , ack_eliciting :: Bool
  , in_flight     :: Bool
  , sent_bytes    :: Integer
  , time_sent     :: Integer
  , is_probe      :: Bool
  , sent_context  :: Int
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

-- | Where ngtcp2 1.23.0, with NewReno, departs from the pseudocode or
-- settles what RFC 9002 leaves open (docs/quic-design.md, "Plan: part
-- 4f", has the table). Each is the smallest change to this model that
-- makes it do what ngtcp2 does, in the application space of a confirmed
-- server whose packets are all ack-eliciting.
data Departure
  = D1   -- ^ Section 6.1.1: the packet threshold grows with what is in flight
  | D2   -- ^ A.7: an ACK's packets raise the window before its losses halve it
  | D3   -- ^ B.6: ssthresh is the new window, so at least the minimum one
  | D4   -- ^ Section 7.8: application-limited is marked at the write, judged per packet
  | D5   -- ^ Section 7.6.2: persistent congestion at the duration exactly, from packets sent at the first sample
  | D6   -- ^ Section 7.6.2: its run is the newest lost packet's, on through losses of earlier events
  | D7   -- ^ Sections 5.2, 7.6.2: after it the RTT is the initial one at once, the remainder kept
  | D8   -- ^ A.1: a packet lost is remembered, and its late ACK is an acknowledgement
  | D9   -- ^ Section 5.1: a sample only from the largest number ever acknowledged
  | D10  -- ^ Section 6.2.1: the PTO is armed only for packets no PTO has reclaimed
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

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
    -- the contexts
  , current                           :: !Int
  , next_context                      :: !Int
  , others                            :: !(M.Map Int Model)   -- ^ as they were when put away; only their A.3 and B.3 variables are read
  , answered                          :: !(S.Set Int)         -- ^ those a packet of which was acknowledged
  , lost_contexts                     :: !(M.Map (Space, Integer) Int)   -- ^ of the packets declared lost
    -- what the departures read
  , departures                        :: !(S.Set Departure)
  , initial_rtt                       :: !Integer
  , lost_records                      :: !(M.Map Integer (SentP, Integer))   -- ^ D6, D8: the packets remembered as lost, and when; of the application space, their numbers the keys
  , delivered                         :: !Integer   -- ^ D4: octets acknowledged
  , limited_until                     :: !Integer   -- ^ D4: the mark, 0 for none
  , sent_limited                      :: !(S.Set Integer)   -- ^ D4: the packets sent while it stood
  , reclaimed                         :: !(S.Set Integer)   -- ^ D10: the packets a PTO reclaimed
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
initialize = initializeWith S.empty

initializeWith :: S.Set Departure -> Integer -> Integer -> Model
initializeWith ds kInitialRtt mds = Model
  { latest_rtt = 0, smoothed_rtt = kInitialRtt, rttvar = kInitialRtt `div` 2, min_rtt = 0
  , first_rtt_sample = Nothing, loss_detection_timer = Nothing, pto_count = 0
  , time_of_last_ack_eliciting_packet = perSpace Nothing, largest_acked_packet = perSpace Nothing
  , loss_time = perSpace Nothing, sent_packets = perSpace M.empty, bytes_in_flight = 0
  , atAmplificationLimit = False, receivedHandshakeAck = False, samples = 0
  , max_datagram_size = mds, congestion_window = kInitialWindow mds, ssthresh = Nothing
  , congestion_recovery_start_time = Nothing, pending = 0, persistents = 0
  , current = 0, next_context = 1, others = M.empty, answered = S.empty, lost_contexts = M.empty
  , departures = ds, initial_rtt = kInitialRtt, lost_records = M.empty, delivered = 0, limited_until = 0
  , sent_limited = S.empty, reclaimed = S.empty }

departs :: Model -> Departure -> Bool
departs m d = d `S.member` departures m

-- | B.2.
kInitialWindow :: Integer -> Integer
kInitialWindow mds = min (10 * mds) (max 14720 (2 * mds))

kMinimumWindow :: Integer -> Integer
kMinimumWindow mds = 2 * mds

kPersistentCongestionThreshold :: Integer
kPersistentCongestionThreshold = 3

-- | A.5; first, whether the packet is a path MTU probe or a challenge alone.
onPacketSent :: Bool -> Env -> Integer -> Integer -> Space -> Bool -> Bool -> Integer -> Model -> Model
onPacketSent is_probe' env now packet_number' pn_space ack_eliciting' in_flight' sent_bytes' m0 =
  onPacketSentIn (current m0) is_probe' env now packet_number' pn_space ack_eliciting' in_flight' sent_bytes' m0

-- | A.5 for a packet of another path (step 5, part 5d-iii): in flight in
-- its own context, or in none ('outside').
onPacketSentIn :: Int -> Bool -> Env -> Integer -> Integer -> Space -> Bool -> Bool -> Integer -> Model -> Model
onPacketSentIn context is_probe' env now packet_number' pn_space ack_eliciting' in_flight' sent_bytes' m0 =
  let p = SentP packet_number' ack_eliciting' in_flight' sent_bytes' now is_probe' context
      m = m0 { sent_packets = M.adjust (M.insert packet_number' p) pn_space (sent_packets m0)
             , sent_limited = if limited_until m0 > 0 then S.insert packet_number' (sent_limited m0) else sent_limited m0 }
  in if in_flight'
       then setLossDetectionTimer env now
              (if ack_eliciting' then m { time_of_last_ack_eliciting_packet = M.insert pn_space (Just now) (time_of_last_ack_eliciting_packet m) } else m)
                { bytes_in_flight = if context == current m then bytes_in_flight m + sent_bytes' else bytes_in_flight m }
       else m

-- | No context: a challenge on a path that is not in use, or an answer on
-- one not validated. Not in flight.
outside :: Int
outside = -1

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
      (newly_acked_packets, m2') = detectAndRemoveAckedPackets ranges pn_space m1
      (late, m2) = if departs m0 D8 then takeLate ranges m2' else ([], m2')
      acked = M.elems (M.fromList ([ (packet_number p, (False, p)) | p <- newly_acked_packets ] ++ [ (packet_number p, (True, p)) | p <- late ]))
      largestEver = M.findWithDefault Nothing pn_space (largest_acked_packet m2) == Just largest_acked
  in if null acked then ([], m2) else
       let m2a = m2 { answered = foldr (S.insert . sent_context . snd) (answered m2) acked }
           m3 = case reverse newly_acked_packets of
             largest : _ | packet_number largest == largest_acked && includesAckEliciting (map snd acked)
                             && time_sent largest <= now && (largestEver || not (departs m0 D9))
                             && sent_context largest == current m0 ->
               updateRtt env now ack_delay m2a { latest_rtt = now - time_sent largest }
             _ -> m2a
           lose = detectLost env now pn_space
           gain m = clearMark (onPacketsAcked (isLimited (bytes_in_flight m0) (congestion_window m) (ssthresh m)) acked m)
           (lost, m5)
             | departs m0 D2 = lose (gain m3)
             | otherwise = gain <$> lose m3
           m6 = if peerCompletedAddressValidation env m5 then m5 { pto_count = 0 } else m5
       in (lost, setLossDetectionTimer env now m6)

-- | A.10, then B.8 on what it found; D6's and D8's records are then kept
-- to the packet threshold in number, the lowest forgotten.
detectLost :: Env -> Integer -> Space -> Model -> ([Integer], Model)
detectLost env now pn_space m =
  let (lost_packets, m1) = detectAndRemoveLostPackets now pn_space m
      m2 = onPacketsLost env now pn_space lost_packets m1
      excess = M.size (lost_records m2) - fromInteger (packetThreshold pn_space m)
  in (map packet_number lost_packets, m2 { lost_records = M.drop excess (lost_records m2) })

-- | kPacketThreshold, or D1's.
packetThreshold :: Space -> Model -> Integer
packetThreshold pn_space m
  | departs m D1 = min 256 (max kPacketThreshold (inFlight `div` max_datagram_size m `div` 2))
  | otherwise = kPacketThreshold
  where
    inFlight = sum [ sent_bytes p | p <- M.elems (M.findWithDefault M.empty pn_space (sent_packets m)), in_flight p ]

-- | D4: an ACK that takes the octets delivered past the mark clears it.
clearMark :: Model -> Model
clearMark m = if delivered m > limited_until m then m { limited_until = 0 } else m

-- | D8: the acknowledged packets still remembered as lost, lowest first.
takeLate :: [(Integer, Integer)] -> Model -> ([SentP], Model)
takeLate ranges m =
  let late = M.filterWithKey (\pn _ -> any (\(lo, hi) -> lo <= pn && pn <= hi) ranges) (lost_records m)
  in (map fst (M.elems late), m { lost_records = lost_records m `M.difference` late })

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
onPacketsLost env now pn_space every_lost m0 =
  let lost_packets = filter ((== current m0) . sent_context) every_lost
      inFlight = [ p | p <- lost_packets, in_flight p ]
      m1 = m0 { bytes_in_flight = bytes_in_flight m0 - sum (map sent_bytes inFlight) }
      m2 = case filter (not . is_probe) inFlight of
        [] -> m1
        congested -> onCongestionEvent now (maximum (map time_sent congested)) m1
  in case (first_rtt_sample m2, handshakeConfirmed env) of
       (Just first, Just conf) | pn_space == ApplicationData, inPersistentCongestion env first conf lost_packets m2 ->
         m2 { congestion_window = kMinimumWindow (max_datagram_size m2), congestion_recovery_start_time = Nothing
            , pending = if departs m2 D7 then pending m2 else 0
            , smoothed_rtt = if departs m2 D7 then initial_rtt m2 else smoothed_rtt m2
            , rttvar = if departs m2 D7 then initial_rtt m2 `div` 2 else rttvar m2
            , first_rtt_sample = Nothing, persistents = persistents m2 + 1 }
       _ -> m2

-- | Section 7.6.2, as decided: two ack-eliciting packets of this
-- event's, sent after the first sample and confirmation, more than the
-- duration apart, with every number between them lost in this event; D6
-- has one of them the newest lost, and between them packets remembered.
inPersistentCongestion :: Env -> Integer -> Integer -> [SentP] -> Model -> Bool
inPersistentCongestion env first conf lost_packets m = not (null lost_packets) &&
  or [ longEnough (time_sent b - time_sent a) && all (`elem` numbers) [packet_number a .. packet_number b]
     | a <- candidates, b <- candidates, packet_number a < packet_number b, not (departs m D6) || packet_number b == newest ]
  where
    -- 'lost_records' has this event's losses already
    run = if departs m D6 then map fst (M.elems (lost_records m)) else lost_packets
    numbers = map packet_number run
    newest = maximum (map packet_number lost_packets)
    candidates = [ p | p <- run, ack_eliciting p, not (is_probe p), time_sent p `after` first, time_sent p `after` conf ]
    longEnough span' = if departs m D5 then span' >= duration else span' > duration
    after = if departs m D5 then (>=) else (>)
    duration = (smoothed_rtt m + max (4 * rttvar m) kGranularity + max_ack_delay env) * kPersistentCongestionThreshold

-- | A packet recorded as sent that never left: out of sent_packets and
-- of bytes_in_flight, no loss and no acknowledgement, and the timer set
-- again; time_of_last_ack_eliciting_packet stays. One no longer in
-- sent_packets changes nothing.
onPacketUnsent :: Env -> Integer -> Integer -> Space -> Model -> Model
onPacketUnsent env now pn pn_space m = case M.lookup pn =<< M.lookup pn_space (sent_packets m) of
  Nothing -> m
  Just p -> setLossDetectionTimer env now m
    { bytes_in_flight = if in_flight p && sent_context p == current m then bytes_in_flight m - sent_bytes p else bytes_in_flight m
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
          window = max ssthresh' (kMinimumWindow (max_datagram_size m))
      in m { congestion_recovery_start_time = Just now, ssthresh = Just (if departs m D3 then window else ssthresh')
           , congestion_window = window, pending = 0 }

inCongestionRecovery :: Integer -> Model -> Bool
inCongestionRecovery sent_time m = maybe False (sent_time <=) (congestion_recovery_start_time m)

-- | B.5; with each packet, whether it was remembered as lost (D8), so no
-- longer in flight.
onPacketsAcked :: Bool -> [(Bool, SentP)] -> Model -> Model
onPacketsAcked appLimited ps m0 = foldl onPacketAcked m0 ps
  where
    onPacketAcked m (late, p)
      | not (in_flight p) || sent_context p /= current m = m
      | otherwise =
          let m' = m { bytes_in_flight = if late then bytes_in_flight m else bytes_in_flight m - sent_bytes p
                     , delivered = delivered m + sent_bytes p, sent_limited = S.delete (packet_number p) (sent_limited m) }
              limited = if departs m D4 then packet_number p `S.member` sent_limited m else appLimited
          in if limited || inCongestionRecovery (time_sent p) m' then m'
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
noAckElicitingInFlight m s = not (any (\p -> ack_eliciting p && in_flight p && not (departs m D10 && packet_number p `S.member` reclaimed m)) (M.findWithDefault M.empty s (sent_packets m)))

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
        m { loss_detection_timer = Nothing, atAmplificationLimit = False
          -- D10: cancelled, not left unset
          , pto_count = if departs m D10 && loss_detection_timer m /= Nothing then 0 else pto_count m }
    | otherwise -> case getPtoTimeAndSpace env now m of
        Nothing -> m { loss_detection_timer = Nothing, atAmplificationLimit = False }
        Just (timeout, s)
          | not (probeFits env s) -> m { loss_detection_timer = Nothing, atAmplificationLimit = True }
          | otherwise -> m { loss_detection_timer = Just (timeout, PtoMode s), atAmplificationLimit = False }

-- | A.9, when the timer has passed.
onLossDetectionTimeout :: Env -> Integer -> Model -> (Fire, Model)
onLossDetectionTimeout env now m = case getLossTimeAndSpace m of
  Just (_, pn_space) ->
    let (lost, m1) = detectLost env now pn_space m
    in (LostOnTimer pn_space lost, setLossDetectionTimer env now m1)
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
    let loss_delay p =
          let its = if sent_context p == current m then m else M.findWithDefault m (sent_context p) (others m)
          in max (9 * max (latest_rtt its) (smoothed_rtt its) `div` 8) kGranularity
        sent = M.findWithDefault M.empty pn_space (sent_packets m)
        step (lost, lt) unacked
          | packet_number unacked > largest = (lost, lt)
          | time_sent unacked <= now - loss_delay unacked || largest >= packet_number unacked + threshold = (lost ++ [unacked], lt)
          | otherwise = (lost, Just (maybe (time_sent unacked + loss_delay unacked) (min (time_sent unacked + loss_delay unacked)) lt))
        (lost_packets, loss_time') = foldl step ([], Nothing) (M.elems sent)
        threshold = packetThreshold pn_space m
        remembered
          | departs m D6 || departs m D8 = foldr (\p -> M.insert (packet_number p) (p, now)) (lost_records m) lost_packets
          | otherwise = M.empty
    in ( lost_packets
       , m { loss_time = M.insert pn_space loss_time' (loss_time m)
           , lost_records = remembered
           , lost_contexts = foldr (\p -> M.insert (pn_space, packet_number p) (sent_context p)) (lost_contexts m) lost_packets
           , sent_packets = M.insert pn_space (foldr (M.delete . packet_number) sent lost_packets) (sent_packets m) } )

-- | A.11.
onPacketNumberSpaceDiscarded :: Env -> Integer -> Space -> Model -> Model
onPacketNumberSpaceDiscarded env now pn_space m =
  let sent = M.findWithDefault M.empty pn_space (sent_packets m)
  in setLossDetectionTimer env now m
       { bytes_in_flight = bytes_in_flight m - sum [ sent_bytes p | p <- M.elems sent, in_flight p, sent_context p == current m ]
       , sent_packets = M.insert pn_space M.empty (sent_packets m)
       , time_of_last_ack_eliciting_packet = M.insert pn_space Nothing (time_of_last_ack_eliciting_packet m)
       , loss_time = M.insert pn_space Nothing (loss_time m)
       , pto_count = 0 }

------------------------------------------------------------------------
-- The contexts (part 5d-ii)

-- | The bytes in flight in a context, counted from the packets.
flightOf :: Int -> Model -> Integer
flightOf c m = sum [ sent_bytes p | ps <- M.elems (sent_packets m), p <- M.elems ps, in_flight p, sent_context p == c ]

-- | To another address: a new context, with this initial RTT, unless no
-- packet of the one in use was acknowledged.
onNewContext :: Env -> Integer -> Integer -> Integer -> Model -> Model
onNewContext env now kInitialRtt mds m
  | current m `S.notMember` answered m = switched env now m
  | otherwise = switched env now (variablesOf (initialize kInitialRtt mds) (putAway m)
      { current = next_context m, next_context = next_context m + 1 })

-- | To a path of a context kept, the one in use among them (a peer whose
-- port alone changed).
onContextReturned :: Env -> Integer -> Int -> Model -> Model
onContextReturned env now c m
  | c == current m = switched env now m
  | otherwise = case M.lookup c (others m) of
      Nothing -> switched env now m
      Just its -> switched env now (variablesOf its (putAway m) { current = c, others = M.delete c (others (putAway m)) })

switched :: Env -> Integer -> Model -> Model
switched env now m = setLossDetectionTimer env now m { pto_count = 0, bytes_in_flight = flightOf (current m) m }

-- | SetLossDetectionTimer at a change of what may be sent on the path in
-- use, as A.6 is at a server's limit: ours, for a path validated, given
-- up or without a connection ID (step 5, part 5d-iii).
onLimitChanged :: Env -> Integer -> Model -> Model
onLimitChanged = setLossDetectionTimer

putAway :: Model -> Model
putAway m = m { others = M.insert (current m) m { others = M.empty } (others m) }

-- | A.3's and B.3's variables that are a path's, the first model's.
variablesOf :: Model -> Model -> Model
variablesOf from m = m
  { latest_rtt = latest_rtt from, smoothed_rtt = smoothed_rtt from, rttvar = rttvar from, min_rtt = min_rtt from
  , first_rtt_sample = first_rtt_sample from, max_datagram_size = max_datagram_size from
  , congestion_window = congestion_window from, ssthresh = ssthresh from
  , congestion_recovery_start_time = congestion_recovery_start_time from, pending = pending from }

-- | The contexts put away that no path names and no packet in flight.
onContextsForgotten :: [Int] -> Model -> Model
onContextsForgotten named m = m { others = M.filterWithKey (\c _ -> c `elem` named || flightOf c m > 0) (others m) }

-- | Packets declared lost before, acknowledged now.
onLateAcked :: Space -> [Integer] -> Model -> Model
onLateAcked pn_space pns m =
  m { answered = foldr S.insert (answered m) [ c | pn <- pns, Just c <- [M.lookup (pn_space, pn) (lost_contexts m)] ] }

------------------------------------------------------------------------
-- What only the departures read. Without them, none of these events
-- changes anything the pseudocode has.

-- | D10: the packets the next probe reclaimed, before it is sent.
onPacketsReclaimed :: [Integer] -> Model -> Model
onPacketsReclaimed pns m = m { reclaimed = foldr S.insert (reclaimed m) pns }

-- | A write that ended because nothing more was sent: D4's mark, and
-- D10's timer, off if every packet in flight has been reclaimed.
onWriteEnded :: Env -> Integer -> Model -> Model
onWriteEnded env now m0 = timer (mark m0)
  where
    mark m
      | departs m D4, bytes_in_flight m < congestion_window m
      , maybe False (congestion_window m >=) (ssthresh m) || bytes_in_flight m * 2 < congestion_window m =
          m { limited_until = max 1 (delivered m + bytes_in_flight m) }
      | otherwise = m
    timer m
      | departs m D10, all (noAckElicitingInFlight m) spaces = setLossDetectionTimer env now m
      | otherwise = m

-- | Before each event: D6's and D8's records go three PTOs after their
-- loss, lowest number first, up to the first that is not due.
onEventBegun :: Env -> Integer -> Model -> Model
onEventBegun env now m = m { lost_records = M.fromDistinctAscList (dropWhile due (M.toAscList (lost_records m))) }
  where
    due (_, (_, lost_at)) = now - lost_at >= 3 * (smoothed_rtt m + max (4 * rttvar m) kGranularity + max_ack_delay env)
