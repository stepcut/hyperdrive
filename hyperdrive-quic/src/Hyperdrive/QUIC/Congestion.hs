-- | Congestion control (RFC 9002 Section 7, its Appendix B): NewReno, a
-- window in octets, as plain data (docs/quic-design.md, "Plan: part
-- 4c", C1: a record of functions would end 'Recovery''s instances and
-- build a thunk an event). A second algorithm (CUBIC) comes as a second
-- constructor. Bytes in flight are not kept here: the spaces hold them
-- and the caller gives their sum when it is needed. Pure.
module Hyperdrive.QUIC.Congestion
  ( Congestion(..)
  , newReno
  , initialWindow
  , minimumWindow
  , slowStart
  , inRecovery
  , onAcked
  , onCongestionEvent
  , onPersistentCongestion
  , onMtu
    -- * Why a send stopped, and the application-limited verdict
  , SendStop(..)
  , applicationLimited
  ) where

import Data.List (foldl')
import Hyperdrive.QUIC.Space (SentPacket(..))
import Hyperdrive.QUIC.Time

-- | NewReno's state (B.3).
data Congestion = NewReno
  { ccWindow       :: !Int            -- ^ congestion_window, octets
  , ccSsthresh     :: !(Maybe Int)    -- ^ Nothing: infinite
  , ccRecoveryFrom :: !(Maybe Time)   -- ^ congestion_recovery_start_time
  , ccMds          :: !Int            -- ^ max_datagram_size
  , ccPending      :: !Int            -- ^ congestion avoidance's remainder (RFC 3465 Section 2.1)
  } deriving (Eq, Show)

-- | The initial window for a datagram size (B.2's kInitialWindow).
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.2
-- # Endpoints SHOULD use an initial congestion
-- # window of ten times the maximum datagram size (max_datagram_size),
-- # while limiting the window to the larger of 14,720 bytes or twice the
-- # maximum datagram size.
initialWindow :: Int -> Int
initialWindow mds = min (10 * mds) (max 14720 (2 * mds))

-- | kMinimumWindow.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.2
-- # The RECOMMENDED value is 2 * max_datagram_size.
minimumWindow :: Int -> Int
minimumWindow mds = 2 * mds

-- | B.4.
newReno :: Int -> Congestion
newReno mds = NewReno { ccWindow = initialWindow mds, ccSsthresh = Nothing, ccRecoveryFrom = Nothing, ccMds = mds, ccPending = 0 }

-- | Below the slow start threshold.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.3.1
-- # A NewReno sender is in slow start any time the congestion window is
-- # below the slow start threshold.
slowStart :: Congestion -> Bool
slowStart c = maybe True (ccWindow c <) (ccSsthresh c)

-- | B.5's InCongestionRecovery: a packet sent at or before the recovery
-- period began.
inRecovery :: Time -> Congestion -> Bool
inRecovery sent c = maybe False (sent <=) (ccRecoveryFrom c)

-- | B.5's OnPacketsAcked, the bytes in flight left to the spaces: each
-- newly acknowledged packet in flight, unless the sender was
-- application-limited or the packet was sent before the recovery
-- period began. Congestion avoidance accumulates its remainder, B.5's
-- own alternative for an integer window.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.3.1
-- # While a sender is in slow start, the congestion window increases by
-- # the number of bytes acknowledged when each acknowledgment is
-- # processed.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.3.3
-- # A sender in congestion avoidance uses an Additive Increase
-- # Multiplicative Decrease (AIMD) approach that MUST limit the increase
-- # to the congestion window to at most one maximum datagram size for
-- # each congestion window that is acknowledged.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.8
-- # When bytes in flight is smaller than the congestion window and
-- # sending is not pacing limited, the congestion window is
-- # underutilized.  This can happen due to insufficient application data
-- # or flow control limits.  When this occurs, the congestion window
-- # SHOULD NOT be increased in either slow start or congestion avoidance.
onAcked :: Bool -> [SentPacket] -> Congestion -> Congestion
onAcked limited ps c0
  | limited = c0
  | otherwise = foldl' one c0 ps
  where
    one c p
      | not (sentInFlight p) || inRecovery (sentAt p) c = c
      | slowStart c = c { ccWindow = ccWindow c + sentSize p }
      | otherwise =
          let m = ccMds c * sentSize p + ccPending c
          in c { ccWindow = ccWindow c + m `div` ccWindow c, ccPending = m `mod` ccWindow c }

-- | B.6's OnCongestionEvent, for a loss whose newest in-flight packet
-- was sent at the time given: a new recovery period unless that packet
-- was sent within the current one. B.6's MaybeSendOnePacket is not
-- taken (step 4, R G5).
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.3.2
-- # On entering a recovery period, a sender MUST set the slow start
-- # threshold to half the value of the congestion window when loss is
-- # detected.  The congestion window MUST be set to the reduced value of
-- # the slow start threshold before exiting the recovery period.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.3.2
-- # The recovery period aims to limit congestion window reduction to once
-- # per round trip.  Therefore, during a recovery period, the congestion
-- # window does not change in response to new losses or increases in the
-- # ECN-CE count.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.3.2
-- # A recovery period ends and the sender enters congestion avoidance
-- # when a packet sent during the recovery period is acknowledged.
onCongestionEvent :: Time -> Time -> Congestion -> Congestion
onCongestionEvent now sent c
  | inRecovery sent c = c
  | otherwise =
      let half = ccWindow c `div` 2
      in c { ccRecoveryFrom = Just now, ccSsthresh = Just half, ccWindow = max half (minimumWindow (ccMds c)), ccPending = 0 }

-- | B.8's collapse on persistent congestion.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.6.2
-- # When persistent congestion is declared, the sender's congestion
-- # window MUST be reduced to the minimum congestion window
-- # (kMinimumWindow), similar to a TCP sender's response on an RTO
-- # [RFC5681].
onPersistentCongestion :: Congestion -> Congestion
onPersistentCongestion c = c { ccWindow = minimumWindow (ccMds c), ccRecoveryFrom = Nothing, ccPending = 0 }

-- | The maximum datagram size changed: the window is at least the new
-- minimum. It is not raised to the new initial window, which after the
-- packets sent before a size is found it has nearly always left
-- (docs/quic-design.md, "Plan: part 4e"); the initial window is read
-- again, at the new size, for the burst limit and the pacer's floor.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.2
-- # If the maximum datagram size changes during the connection, the
-- # initial congestion window SHOULD be recalculated with the new size.
onMtu :: Int -> Congestion -> Congestion
onMtu mds c = c { ccMds = mds, ccWindow = max (ccWindow c) (minimumWindow mds) }

-- | Why the last send stopped: nothing ack-eliciting owed that the
-- limits allowed (flow control and a stream's limit included), the
-- congestion window, the pacer, the burst limit, the amplification
-- allowance, the count backstop. The last four come with part 4c-ii and
-- 4c-iii.
data SendStop = Drained | Window | Pacer | Burst | Allowance | Records
  deriving (Eq, Show)

-- | B.5's IsAppOrFlowControlLimited, on why the last send stopped and
-- the bytes in flight before an ACK's removals: not limited when the
-- send stopped at the window, the pacer or the burst limit; or in slow
-- start with at least half the window in flight; or in congestion
-- avoidance with at most three datagrams of room (Chromium's rule, as
-- quic-go and s2n-quic carry it; docs/quic-design.md, "Plan: part 4c",
-- E2, re-review C1 and C2).
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.8
-- # A sender SHOULD NOT consider itself application limited if it would
-- # have fully utilized the congestion window without pacing delay.
applicationLimited :: SendStop -> Int -> Congestion -> Bool
applicationLimited stop inFlight c = not (held || full)
  where
    held = stop `elem` [Window, Pacer, Burst]
    full
      | slowStart c = 2 * inFlight >= ccWindow c
      | otherwise = ccWindow c - inFlight <= 3 * ccMds c
