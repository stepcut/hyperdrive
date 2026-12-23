-- | What is compared between the core's loss recovery and RFC 9002
-- Appendix A ('RecoveryModel'): in the core's tests under random events
-- (part 4a-i) and beside each shell (part 4a-iii). Shared by both.
module RecoveryView
  ( View(..)
  , ourView
  , modelView
  , kinds
  , toKind
  , toSpace
  , time
  , dur
  ) where

import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import qualified Hyperdrive.QUIC.Congestion as CC
import Hyperdrive.QUIC.Recovery (TimerMode(..))
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import qualified RecoveryModel as M

-- | What is compared after every event.
data View = View
  { vRtt      :: (Integer, Integer, Integer, Integer)   -- ^ latest, smoothed, variation, min
  , vFirst    :: Maybe Integer
  , vPto      :: Int
  , vLoss     :: [Maybe Integer]
  , vLast     :: [Maybe Integer]
  , vLargest  :: [Maybe Integer]                        -- ^ of the spaces not discarded
  , vTimer    :: Maybe (Integer, String)
  , vBlocked  :: Bool
  , vInFlight :: Integer
  , vOutstanding :: [[Integer]]                         -- ^ the numbers in flight, neither acknowledged nor lost,
                                                        --   of the spaces not discarded: which were declared lost
  , vWindow   :: Integer                                -- ^ B.3: congestion_window (part 4c)
  , vSsthresh :: Maybe Integer
  , vRecovery :: Maybe Integer                          -- ^ congestion_recovery_start_time
  , vPending  :: Integer                                -- ^ congestion avoidance's remainder
  , vDatagram :: Integer                                -- ^ max_datagram_size (part 4e)
  } deriving (Eq, Show)

kinds :: [SpaceKind]
kinds = [InitialSpace, HandshakeSpace, ApplicationSpace]

toKind :: M.Space -> SpaceKind
toKind = toEnum . fromEnum

toSpace :: SpaceKind -> M.Space
toSpace = toEnum . fromEnum

dur :: Duration -> Integer
dur (Duration d) = toInteger d

time :: Time -> Integer
time (Time t) = toInteger t

-- | The core's, given the spaces discarded.
ourView :: [SpaceKind] -> S.Spaces -> R.Recovery -> View
ourView discarded sps r = View
  { vRtt = (dur (R.latestRtt r), dur (R.smoothedRtt r), dur (R.rttVar r), dur (R.minRtt r))
  , vFirst = time <$> R.firstRttSample r
  , vPto = R.ptoCount r
  , vLoss = [ time <$> R.lossTime k r | k <- kinds ]
  , vLast = [ time <$> R.lastElicitingAt k r | k <- kinds ]
  , vLargest = [ toInteger <$> S.largestAcked (S.spaceIn k sps) | k <- kinds, k `notElem` discarded ]
  , vTimer = (\(t, m) -> saturated (time t) (modeName m)) <$> R.lossTimer r
  , vBlocked = R.amplificationBlocked r
  , vInFlight = toInteger (sum [ S.bytesInFlight (S.spaceIn k sps) | k <- kinds ])
  , vOutstanding = [ [ toInteger (S.sentNumber p) | p <- S.sentUpTo maxBound (S.spaceIn k sps), S.sentInFlight p ]
                   | k <- kinds, k `notElem` discarded ]
  , vWindow = toInteger (CC.ccWindow cc), vSsthresh = toInteger <$> CC.ccSsthresh cc
  , vRecovery = time <$> CC.ccRecoveryFrom cc, vPending = toInteger (CC.ccPending cc)
  , vDatagram = toInteger (CC.ccMds cc) }
  where
    cc = R.congestion r
    modeName m = case m of
      LossMode k -> "loss " ++ show k
      PtoMode k -> "pto " ++ show k

-- | A timer at or past the largest 'Time': the core's times saturate
-- there (its timer after many backoffs, on a clock already far on),
-- the model's, Integer, do not, and its space is then the core's tie
-- broken; such a timer never fires, so only that it is there is
-- compared.
saturated :: Integer -> String -> (Integer, String)
saturated t md
  -- at or past: the core's is exactly the ceiling ('clamp'), the
  -- model's any Integer from there up
  | t >= ceiling' = (ceiling', "saturated")
  | otherwise = (t, md)
  where
    ceiling' = toInteger (maxBound :: Word64)

-- | The model's, given the spaces discarded.
modelView :: [SpaceKind] -> M.Model -> View
modelView discarded m = View
  { vRtt = (M.latest_rtt m, M.smoothed_rtt m, M.rttvar m, M.min_rtt m)
  , vFirst = M.first_rtt_sample m
  , vPto = M.pto_count m
  , vLoss = [ at' (M.loss_time m) k | k <- kinds ]
  , vLast = [ at' (M.time_of_last_ack_eliciting_packet m) k | k <- kinds ]
  , vLargest = [ at' (M.largest_acked_packet m) k | k <- kinds, k `notElem` discarded ]
  , vTimer = (\(t, md) -> saturated t (modeName md)) <$> M.loss_detection_timer m
  , vBlocked = M.atAmplificationLimit m
  , vInFlight = M.bytes_in_flight m
  , vOutstanding = [ [ M.packet_number p | p <- Map.elems (Map.findWithDefault Map.empty (toSpace k) (M.sent_packets m)), M.in_flight p ]
                   | k <- kinds, k `notElem` discarded ]
  , vWindow = M.congestion_window m, vSsthresh = M.ssthresh m
  , vRecovery = M.congestion_recovery_start_time m, vPending = M.pending m
  , vDatagram = M.max_datagram_size m }
  where
    at' mp k = Map.findWithDefault Nothing (toSpace k) mp
    modeName md = case md of
      M.LossMode s -> "loss " ++ show (toKind s)
      M.PtoMode s -> "pto " ++ show (toKind s)
