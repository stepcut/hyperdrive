-- | Loss detection and the probe timeout (RFC 9002 Sections 5 and 6),
-- event for event as its Appendix A: the RTT estimate, the loss time
-- and the time of the last ack-eliciting packet of each space, the PTO
-- count, and the one timer (docs/quic-design.md, "Step 4", part 4a).
-- The sent packets' records stay in their 'Space'. Pure.
--
-- Where this differs from Appendix A's pseudocode: its zeros, meaning
-- unset, are 'Nothing' (so 'GetLossTimeAndSpace' takes the earliest
-- loss time that is set, step 4's R C8); a packet declared lost is
-- kept for a late ACK, which acts on what it carried but is no RTT
-- sample and no newly acknowledged packet ('Space.acknowledge'); a
-- server's timer is off when the amplification limit leaves no room for
-- a probe of the timer's space, judged per probe (R G9); and a PTO
-- probes every space with ack-eliciting packets in flight (R G11).
-- Durations are whole nanoseconds, each formula rounded down once.
--
-- From part 4c it holds the congestion controller ('Congestion', B.3 to
-- B.8), fed by the same events: an ACK's losses and the loss timer's are
-- a congestion event, and in the application space may establish
-- persistent congestion; newly acknowledged packets grow the window.
--
-- From step 5's part 5d-ii what belongs to a path, the RTT, the window
-- and the pacer, is a context ('PathRecovery'), and each sent packet
-- names the one it was sent in. One is in use; the others are put away as
-- they were. A packet of one put away is found lost by that context's
-- RTT, and its ACK or its loss takes its octets out of that context's
-- flight, but neither samples an RTT nor changes a window, in any context:
-- the ACK came by another path. The PTO's count, the timer and the time
-- of the last ack-eliciting packet are the connection's.
module Hyperdrive.QUIC.Recovery
  ( Recovery
  , newRecovery
  , Context(..)
  , TimerMode(..)
    -- * Events
  , onPacketSent
  , onPacketUnsent
  , onAckReceived
  , AckOutcome(..)
  , detectLost
  , onTimeout
  , Fired(..)
  , onDatagramReceived
  , onSpaceDiscarded
  , onMtu
    -- * The paths' contexts (step 5, part 5d-ii)
  , onNewAddress
  , onReturn
  , forgetContexts
  , anyAway
  , contextInUse
  , contexts
  , inContext
  , inFlight
  , unanswered
    -- * What the connection and the tests read
  , latestRtt
  , smoothedRtt
  , rttVar
  , minRtt
  , firstRttSample
  , ptoCount
  , lossTime
  , lastElicitingAt
  , lossTimer
  , amplificationBlocked
  , ptoPeriod
  , decodeAckDelay
  , congestion
  , applicationLimited
    -- * The pacer (part 4c-ii)
  , pacingOn
  , pacerCapacity
  , pacerRefill
  , pacerSpend
  , pacerTokens
  , pacerReadyAt
    -- * Constants
  , packetThreshold
  , granularity
  , retryRttFloor
  ) where

import Data.List (sortOn)
import qualified Data.IntMap.Strict as IM
import Data.Maybe (isJust)
import Data.Word (Word64)
import Hyperdrive.QUIC.Congestion (Congestion, SendStop)
import qualified Hyperdrive.QUIC.Congestion as CC
import Hyperdrive.QUIC.Frame (AckRange)
import Hyperdrive.QUIC.Space (AckError, Acked(..), ContextId(..), SentPacket(..), Space, SpaceKind(..), Spaces, firstContext)
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time

-- | One value for each space.
data PerSpace a = PerSpace !a !a !a
  deriving (Eq, Show)

inSpace :: SpaceKind -> PerSpace a -> a
inSpace k (PerSpace i h a) = case k of
  InitialSpace -> i
  HandshakeSpace -> h
  ApplicationSpace -> a

setIn :: SpaceKind -> a -> PerSpace a -> PerSpace a
setIn k v (PerSpace i h a) = case k of
  InitialSpace -> PerSpace v h a
  HandshakeSpace -> PerSpace i v a
  ApplicationSpace -> PerSpace i h v

data Recovery = Recovery
  { rInUse         :: !ContextId                   -- ^ the context packets are sent in
  , rPath          :: !PathRecovery                -- ^ its state
  , rAway          :: !(IM.IntMap PathRecovery)    -- ^ the others', as they were when put away
  , rNext          :: !Int                         -- ^ the next context's number
  , rPtoCount      :: !Int
  , rLossTime      :: !(PerSpace (Maybe Time))
  , rLastEliciting :: !(PerSpace (Maybe Time))     -- ^ time_of_last_ack_eliciting_packet
  , rTimer         :: !(Maybe (Time, TimerMode))   -- ^ the loss detection timer
  , rBlocked       :: !Bool                        -- ^ the last setting found a server at the amplification limit (A.6)
  } deriving (Eq, Show)

-- | A context: what is kept for a path, or for the paths that share it.
data PathRecovery = PathRecovery
  { rLatest        :: !Duration
  , rSmoothed      :: !Duration
  , rVar           :: !Duration
  , rMin           :: !Duration                    -- ^ meaningful once there is a first sample
  , rFirst         :: !(Maybe Time)                -- ^ when the first RTT sample was taken
  , rCongestion    :: !Congestion                  -- ^ the window (part 4c)
  , rTokens        :: !Int                         -- ^ the pacer's tokens, octets (part 4c-ii)
  , rRefilled      :: !(Maybe Time)                -- ^ when they were last refilled; Nothing: full at the next refill
  , rUnanswered    :: !Bool                        -- ^ no packet sent in it has been acknowledged (part 5d-ii)
  } deriving (Eq, Show)

-- | What the timer does when it fires: declare losses in a space, or
-- probe (RFC 9002 A.8's two modes), with the space it was set for.
data TimerMode = LossMode !SpaceKind | PtoMode !SpaceKind
  deriving (Eq, Show)

-- | RFC 9002 A.4, from the initial RTT ('csInitialRtt').
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.2
-- # When no previous RTT is available, the initial RTT
-- # SHOULD be set to 333 milliseconds.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-5.3
-- # Before any RTT samples are available for a new path or when the
-- # estimator is reset, the estimator is initialized using the initial RTT;
-- # see Section 6.2.2.
newRecovery :: Duration -> Congestion -> Recovery
newRecovery initial cc = Recovery
  { rInUse = firstContext, rPath = newPathRecovery initial cc, rAway = IM.empty, rNext = 1
  , rPtoCount = 0, rLossTime = PerSpace Nothing Nothing Nothing
  , rLastEliciting = PerSpace Nothing Nothing Nothing, rTimer = Nothing, rBlocked = False }

newPathRecovery :: Duration -> Congestion -> PathRecovery
newPathRecovery (Duration initial) cc = PathRecovery
  { rLatest = Duration 0, rSmoothed = Duration initial, rVar = Duration (initial `div` 2), rMin = Duration 0
  , rFirst = Nothing, rCongestion = cc, rTokens = 0, rRefilled = Nothing, rUnanswered = True }

-- | The context in use changed.
overPath :: (PathRecovery -> PathRecovery) -> Recovery -> Recovery
overPath f r = r { rPath = f (rPath r) }

-- | Whether a packet was sent in the context in use.
sentHere :: Recovery -> SentPacket -> Bool
sentHere r p = sentContext p == rInUse r

-- | What the connection knows that the timer depends on.
data Context = Context
  { ctxServer        :: !Bool
  , ctxConfirmed     :: !(Maybe Time)        -- ^ when the handshake was confirmed (RFC 9001 Section 4.1.2)
  , ctxHandshakeKeys :: !Bool                -- ^ Handshake keys to send with: a client's anti-deadlock probe is a Handshake packet
  , ctxPeerValidated :: !Bool                -- ^ A.8's PeerCompletedAddressValidation: a server, or a client with a
                                             --   Handshake ACK received or the handshake confirmed
  , ctxMaxAckDelay   :: !Duration            -- ^ the peer's max_ack_delay
  , ctxCanProbe      :: SpaceKind -> Bool    -- ^ the amplification limit leaves room for a probe at this level
  , ctxSendStop      :: !SendStop            -- ^ why the last send stopped: the application-limited verdict (part 4c)
  }

confirmed :: Context -> Bool
confirmed = isJust . ctxConfirmed

------------------------------------------------------------------------
-- Constants (RFC 9002 A.2)

-- | kPacketThreshold.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.1.1
-- # The RECOMMENDED initial value for the packet reordering threshold
-- # (kPacketThreshold) is 3, based on best practices for TCP loss
-- # detection [RFC5681] [RFC6675].
packetThreshold :: Word64
packetThreshold = 3

-- | kGranularity.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.1.2
-- # The RECOMMENDED value of the timer granularity
-- # (kGranularity) is 1 millisecond.
granularity :: Duration
granularity = milliseconds 1

-- | The least initial RTT a Retry's round trip gives (decided by the
-- user on Fable's review of 4a-ii, C1): a LAN Retry of 0.3 ms would give
-- a PTO under a loaded server's signing, and Initial probes on nearly
-- every such handshake; 10 ms gives a PTO of 30 ms or more.
retryRttFloor :: Duration
retryRttFloor = milliseconds 10

-- | kTimeThreshold, 9/8, applied to a duration.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.1.2
-- # The RECOMMENDED time threshold (kTimeThreshold), expressed as an
-- # RTT multiplier, is 9/8.
timeThreshold :: Duration -> Duration
timeThreshold (Duration d) = Duration (clamp (toInteger d * 9 `div` 8))

------------------------------------------------------------------------
-- Events

-- | A packet was sent, its record already in its space (A.5).
onPacketSent :: Context -> Time -> SpaceKind -> Bool -> Bool -> Spaces -> Recovery -> Recovery
onPacketSent ctx now k elicits inFlight sps r
  | not inFlight = r
  | otherwise = setTimer ctx now sps (if elicits then r { rLastEliciting = setIn k (Just now) (rLastEliciting r) } else r)

-- | A packet recorded as sent never left, its record already out of its
-- space ('S.unrecord'): the timer again. The time of the last
-- ack-eliciting packet stays, so a PTO can only be late, by the time from
-- the last such packet that did leave.
onPacketUnsent :: Context -> Time -> Spaces -> Recovery -> Recovery
onPacketUnsent = setTimer

-- | What an ACK did: the packets newly acknowledged ('ackedSent'), those
-- acknowledged after being declared lost ('ackedLost'), and those it
-- led to be declared lost. Each list's packets are highest first.
data AckOutcome = AckOutcome
  { aoAcked :: ![SentPacket]
  , aoLate  :: ![SentPacket]
  , aoLost  :: ![SentPacket]
  } deriving (Eq, Show)

-- | An ACK frame in a space (A.7): its Largest Acknowledged, its delay
-- decoded, its ranges; and how long lost packets' records are kept.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-5.1
-- # An endpoint generates an RTT sample on receiving an ACK frame that
-- # meets the following two conditions:
-- #
-- # *  the largest acknowledged packet number is newly acknowledged, and
-- #
-- # *  at least one of the newly acknowledged packets was ack-eliciting.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.1
-- # The PTO backoff factor is reset when an acknowledgment is received,
-- # except in the following case.  A server might take longer to respond
-- # to packets during the handshake than otherwise.  To protect such a
-- # server from repeated client probes, the PTO backoff is not reset at a
-- # client that is not yet certain that the server has finished
-- # validating the client's address.
onAckReceived :: Context -> Time -> SpaceKind -> Word64 -> Duration -> [AckRange] -> Duration -> Spaces -> Recovery
              -> Either AckError (AckOutcome, Spaces, Recovery)
onAckReceived ctx now k largest delay ranges life sps r = do
  (acked, sp1) <- S.acknowledge largest ranges (S.pruneLost now life (S.spaceIn k sps))
  let newly = ackedSent acked
      before = inFlight (rInUse r) sps
      r0 = answered (ackedLost acked) (answered newly r)
  if null newly then Right (AckOutcome [] (ackedLost acked) [], S.withSpace k sp1 sps, r0) else do
    -- no sample from an ACK of a packet sent after the ACK arrived: only a
    -- replayed packet's arrival can be earlier than a send, and only a
    -- peer acknowledging what it cannot have received makes one; 'since'
    -- would give 0 and pin min_rtt there (Fable's review of 4a-ii, C2)
    let r1 = case newly of
          p : _ | sentNumber p == largest, any sentAckEliciting newly, sentAt p <= now, sentHere r p
                -> overPath (updateRtt ctx now (since now (sentAt p)) delay) r0
          _ -> r0
        (lost, sp2, r2) = detectLost now k sp1 r1
        -- A.7: the losses (B.8), then the acknowledged (B.5)
        r2' = onLost ctx now k lost r2
        -- B.5's verdict, inside OnPacketAcked after OnPacketsLost: on the
        -- window those losses left and the bytes in flight before this
        -- ACK's removals (Fable's review of 4c-i, C2)
        limited = applicationLimited (ctxSendStop ctx) before (congestion r2')
        -- lowest first: congestion avoidance's remainder depends on the
        -- order, which B.5 leaves open
        r2'' = overCongestion (CC.onAcked limited (sortOn sentNumber (filter (sentHere r) newly))) r2'
        r3 = if ctxPeerValidated ctx then r2'' { rPtoCount = 0 } else r2''
        sps' = S.withSpace k sp2 sps
    Right (AckOutcome newly (ackedLost acked) lost, sps', setTimer ctx now sps' r3)

-- | A.7's UpdateRtt.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-5.2
-- # min_rtt MUST be set to the latest_rtt on the first RTT sample.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-5.2
-- # min_rtt MUST be set to the lesser of min_rtt and latest_rtt
-- # (Section 5.1) on all other samples.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-5.3
-- # *  MUST use the lesser of the acknowledgment delay and the peer's
-- #    max_ack_delay after the handshake is confirmed; and
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-5.3
-- # *  MUST NOT subtract the acknowledgment delay from the RTT sample if
-- #    the resulting value is smaller than the min_rtt.
--
-- Two MAYs of Section 5.3 are not taken, so A.7 is the model unchanged
-- (step 4, R G5): ignoring the acknowledgment delay for Initial packets,
-- and ignoring an RTT sample that the delay would take below min_rtt
-- before confirmation.
updateRtt :: Context -> Time -> Duration -> Duration -> PathRecovery -> PathRecovery
updateRtt ctx now latest@(Duration l) delay r = case rFirst r of
  Nothing -> r { rLatest = latest, rMin = latest, rSmoothed = latest, rVar = Duration (l `div` 2), rFirst = Just now }
  Just _ ->
    let Duration mn = min (rMin r) latest
        Duration d = if confirmed ctx then min delay (ctxMaxAckDelay ctx) else delay
        adjusted = if toInteger l >= toInteger mn + toInteger d then l - d else l
        Duration sm = rSmoothed r
        Duration var = rVar r
        var' = clamp ((3 * toInteger var + abs (toInteger sm - toInteger adjusted)) `div` 4)
        sm' = clamp ((7 * toInteger sm + toInteger adjusted) `div` 8)
    in r { rLatest = latest, rMin = Duration mn, rVar = Duration var', rSmoothed = Duration sm' }

-- | A.10: the space's packets declared lost, and its loss time.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.1
-- # A packet is declared lost if it meets all of the following
-- # conditions:
-- #
-- # *  The packet is unacknowledged, in flight, and was sent prior to an
-- #    acknowledged packet.
-- #
-- # *  The packet was sent kPacketThreshold packets before an
-- #    acknowledged packet (Section 6.1.1), or it was sent long enough in
-- #    the past (Section 6.1.2).
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.1.2
-- # To avoid declaring
-- # packets as lost too early, this time threshold MUST be set to at
-- # least the local timer granularity, as indicated by the kGranularity
-- # constant.
--
-- The RTT is that of the context each packet was sent in.
detectLost :: Time -> SpaceKind -> Space -> Recovery -> ([SentPacket], Space, Recovery)
detectLost now k sp r = case S.largestAcked sp of
  Nothing -> ([], sp, r { rLossTime = setIn k Nothing (rLossTime r) })
  Just largest ->
    let here = lossDelay (rPath r)
        -- a context is forgotten with nothing in flight, so one that is
        -- gone is a packet's of ACKs alone, or there never was one
        -- ('S.noContext'): any delay does for it
        delay p | sentHere r p = here
                | ContextId c <- sentContext p = maybe here lossDelay (IM.lookup c (rAway r))
        lostBy p = addDuration (sentAt p) (delay p) <= now || largest >= sentNumber p + packetThreshold
        (lost, waiting) = foldr (\p (l, w) -> if lostBy p then (p : l, w) else (l, p : w)) ([], []) (S.sentUpTo largest sp)
        lossAt = case waiting of
          [] -> Nothing
          _ -> Just $! minimum [ addDuration (sentAt p) (delay p) | p <- waiting ]
    in ( reverse lost
       , if null lost then sp else S.declareLost now (map sentNumber lost) sp
       , r { rLossTime = setIn k lossAt (rLossTime r) } )

-- | A.10's loss_delay.
lossDelay :: PathRecovery -> Duration
lossDelay r = max granularity (timeThreshold (max (rLatest r) (rSmoothed r)))

-- | What the timer did when it fired (A.9): losses declared in a space;
-- a probe of each space with ack-eliciting packets in flight; or a
-- client's anti-deadlock probe, at one level.
data Fired
  = NotDue
  | LossFired !SpaceKind ![SentPacket]
  | ProbeFired ![SpaceKind]
  | AntiDeadlockFired !SpaceKind
  deriving (Eq, Show)

-- | The timer, if it is due (A.9).
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.1
-- # When a PTO timer expires, the PTO backoff MUST be increased,
-- # resulting in the PTO period being set to twice its current value.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.4
-- # When a PTO timer expires, a sender MUST send at least one ack-
-- # eliciting packet in the packet number space as a probe.
onTimeout :: Context -> Time -> Spaces -> Recovery -> (Fired, Spaces, Recovery)
onTimeout ctx now sps r = case rTimer r of
  Just (t, _) | t <= now -> case earliestLoss r of
    Just (_, k) ->
      let (lost, sp', r') = detectLost now k (S.spaceIn k sps) r
          sps' = S.withSpace k sp' sps
      in (LossFired k lost, sps', setTimer ctx now sps' (onLost ctx now k lost r'))
    Nothing ->
      let r' = r { rPtoCount = rPtoCount r + 1 }
          fired
            | not (anyEliciting sps) = AntiDeadlockFired (if ctxHandshakeKeys ctx then HandshakeSpace else InitialSpace)
            | otherwise = ProbeFired [ k | k <- [InitialSpace, HandshakeSpace, ApplicationSpace], eliciting sps k
                                         , k /= ApplicationSpace || confirmed ctx ]
      in (fired, sps, setTimer ctx now sps r')
  _ -> (NotDue, sps, r)

-- | A datagram arrived (A.6): a server the amplification limit held
-- sets its timer again, and one already past fires now.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.2.1
-- # When the server receives a datagram from the client, the
-- # amplification limit is increased and the server resets the PTO timer.
-- # If the PTO timer is then set to a time in the past, it is executed
-- # immediately.
onDatagramReceived :: Context -> Time -> Spaces -> Recovery -> (Fired, Spaces, Recovery)
onDatagramReceived ctx now sps r
  | not (rBlocked r) = (NotDue, sps, r)
  | otherwise =
      let r' = setTimer ctx now sps r
      in case rTimer r' of
           Just (t, _) | t < now -> onTimeout ctx now sps r'
           _ -> (NotDue, sps, r')

-- | A space's keys and packets were discarded (A.11); its space in the
-- spaces given is already empty.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.2
-- # When
-- # Initial or Handshake keys are discarded, the PTO and loss detection
-- # timers MUST be reset, because discarding keys indicates forward
-- # progress and the loss detection timer might have been set for a now-
-- # discarded packet number space.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.4
-- # The sender MUST discard all recovery state
-- # associated with those packets and MUST remove them from the count of
-- # bytes in flight.
onSpaceDiscarded :: Context -> Time -> SpaceKind -> Spaces -> Recovery -> Recovery
onSpaceDiscarded ctx now k sps r =
  setTimer ctx now sps r { rLossTime = setIn k Nothing (rLossTime r), rLastEliciting = setIn k Nothing (rLastEliciting r), rPtoCount = 0 }

------------------------------------------------------------------------
-- Congestion (B.5 to B.8, part 4c)

-- | The maximum datagram size changed ('CC.onMtu').
onMtu :: Int -> Recovery -> Recovery
onMtu mds = overCongestion (CC.onMtu mds)

overCongestion :: (Congestion -> Congestion) -> Recovery -> Recovery
overCongestion f = overPath (\r -> r { rCongestion = f (rCongestion r) })

-- | The bytes in flight in a context, across the spaces.
inFlight :: ContextId -> Spaces -> Int
inFlight on sps = sum [ S.bytesInFlightIn on (S.spaceIn k sps) | k <- [InitialSpace, HandshakeSpace, ApplicationSpace] ]

-- | B.8's OnPacketsLost, the bytes in flight left to the spaces: a
-- congestion event at the newest lost packet in flight; then, in the
-- application space, persistent congestion, which collapses the window
-- and restarts the RTT estimate. A path MTU probe's loss is no
-- congestion event (part 4e), nor is that of a challenge alone (step 5,
-- part 5e): a move sends two at once by two ways, and the later one's
-- acknowledgement can come first. Nor is that of a packet sent in a
-- context not in use.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.4
-- # Loss of
-- # a QUIC packet that is carried in a PMTU probe is therefore not a
-- # reliable indication of congestion and SHOULD NOT trigger a congestion
-- # control reaction; see Item 7 in Section 3 of [DPLPMTUD].
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.4
-- # A sender can make exceptions for probe packets so that their loss
-- # detection is independent and does not unduly cause the congestion
-- # controller to reduce its sending rate.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.3.2
-- # A sender that is already in a recovery period stays in it and does
-- # not reenter it.
onLost :: Context -> Time -> SpaceKind -> [SentPacket] -> Recovery -> Recovery
onLost ctx now k everyLost r0 = overPath lose r0
 where
  lost = filter (sentHere r0) everyLost
  lose r =
   let cc1 = case [ sentAt p | p <- lost, sentInFlight p, not (S.isProbe p) ] of
        [] -> rCongestion r
        ts -> CC.onCongestionEvent now (maximum ts) (rCongestion r)
   in if k == ApplicationSpace && persistent ctx lost r
       then r { rCongestion = CC.onPersistentCongestion cc1, rFirst = Nothing }
       else r { rCongestion = cc1 }

-- | Section 7.6.2, decided (docs/quic-design.md, "Plan: part 4c"): among
-- this event's lost packets, by number, a run of consecutive numbers
-- (any gap breaks it: quinn's rule, conservative); in a run, the
-- ack-eliciting packets sent after both the first RTT sample and
-- confirmation; the first and last of them sent more than the
-- persistent congestion duration apart. A path MTU probe is neither the
-- first nor the last, but does not break the run: it was not
-- acknowledged either (part 4e, quinn's rule); and so a challenge alone.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.6.2
-- # A sender establishes persistent congestion after the receipt of an
-- # acknowledgment if two packets that are ack-eliciting are declared
-- # lost, and:
-- #
-- # *  across all packet number spaces, none of the packets sent between
-- #    the send times of these two packets are acknowledged;
-- #
-- # *  the duration between the send times of these two packets exceeds
-- #    the persistent congestion duration (Section 7.6.1); and
-- #
-- # *  a prior RTT sample existed when these two packets were sent.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.6.2
-- # The persistent congestion period SHOULD NOT start until there is at
-- # least one RTT sample.  Before the first RTT sample, a sender arms its
-- # PTO timer based on the initial RTT (Section 6.2.2), which could be
-- # substantially larger than the actual RTT.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.6.2
-- # A sender that does not have state for all packet
-- # number spaces or an implementation that cannot compare send times
-- # across packet number spaces MAY use state for just the packet number
-- # space that was acknowledged.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.6.1
-- # (smoothed_rtt + max(4*rttvar, kGranularity) + max_ack_delay) *
-- # kPersistentCongestionThreshold
persistent :: Context -> [SentPacket] -> PathRecovery -> Bool
persistent ctx lost r = case (rFirst r, ctxConfirmed ctx) of
  (Just first, Just conf) -> any (spans first conf) (runs (sortOn sentNumber lost))
  _ -> False
  where
    Duration period = times persistentThreshold (pathPeriod (ctxMaxAckDelay ctx) r)
    spans first conf run = case [ sentAt p | p <- run, sentAckEliciting p, not (S.isProbe p), sentAt p > first, sentAt p > conf ] of
      ts@(_ : _ : _) -> let Time a = minimum ts; Time b = maximum ts in toInteger b - toInteger a > toInteger period
      _ -> False
    runs [] = []
    runs (p : ps) = let (run, rest) = consecutive p ps in (p : run) : runs rest
    consecutive p (q : qs) | sentNumber q == sentNumber p + 1 = let (run, rest) = consecutive q qs in (q : run, rest)
    consecutive _ qs = ([], qs)

-- | kPersistentCongestionThreshold.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.6.1
-- # The RECOMMENDED value for kPersistentCongestionThreshold is 3, which
-- # results in behavior that is approximately equivalent to a TCP sender
-- # declaring an RTO after two TLPs.
persistentThreshold :: Integer
persistentThreshold = 3

------------------------------------------------------------------------
-- The paths' contexts (step 5, part 5d-ii)

-- | The connection's packets go to another IP address from now on: in a
-- new context, given the initial RTT and window, the one in use put away;
-- or still in the one in use, if nothing sent in it was ever acknowledged
-- (ngtcp2's rule), or a client moving from address to address would get a
-- new window at each. That one departs from Section 9.4's MUST NOT, as an
-- ACK for the address before counts for the new one. It takes over no RTT
-- and no growth of the window, which only ACKs give, but a window a loss
-- has halved stays so. The PTO's count starts again: a packet came from
-- the new address just now.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.4
-- # Packets sent on the old path MUST NOT contribute to
-- # congestion control or RTT estimation for the new path.
onNewAddress :: Context -> Time -> Duration -> Congestion -> Spaces -> Recovery -> Recovery
onNewAddress ctx now initial cc sps r
  | unanswered r = moved ctx now sps r
  | otherwise = moved ctx now sps r
      { rInUse = ContextId (rNext r), rPath = newPathRecovery initial cc, rAway = away r, rNext = rNext r + 1 }

-- | The connection's packets go to a path of this context again, which
-- is as it was put away; the PTO's count starts again. Nothing if the
-- context is not kept: 'forgetContexts' was not told of the path.
onReturn :: Context -> Time -> ContextId -> Spaces -> Recovery -> Maybe Recovery
onReturn ctx now on sps r = moved ctx now sps <$> inContext on r

moved :: Context -> Time -> Spaces -> Recovery -> Recovery
moved ctx now sps r = setTimer ctx now sps r { rPtoCount = 0 }

-- | The contexts put away with the one in use among them.
away :: Recovery -> IM.IntMap PathRecovery
away r = let ContextId c = rInUse r in IM.insert c (rPath r) (rAway r)

-- | Recovery with this context the one in use, if it is kept.
inContext :: ContextId -> Recovery -> Maybe Recovery
inContext on@(ContextId c) r
  | on == rInUse r = Just r
  | otherwise = (\p -> r { rInUse = on, rPath = p, rAway = IM.delete c (away r) }) <$> IM.lookup c (rAway r)

contextInUse :: Recovery -> ContextId
contextInUse = rInUse

-- | Every context kept, by number.
contexts :: Recovery -> [ContextId]
contexts = map ContextId . IM.keys . away

-- | Whether no packet sent in the context in use was acknowledged.
unanswered :: Recovery -> Bool
unanswered = rUnanswered . rPath

-- | Packets were acknowledged, late or not: their contexts are answered.
answered :: [SentPacket] -> Recovery -> Recovery
answered ps r
  | not (unanswered r) && IM.null (rAway r) = r
  | otherwise = (if any (sentHere r) ps then overPath heard r else r)
      { rAway = foldl' (\m p -> let ContextId c = sentContext p in IM.adjust heard c m) (rAway r) ps }
  where heard p = p { rUnanswered = False }

-- | The contexts put away that no path given names and that have nothing
-- in flight, gone.
forgetContexts :: [ContextId] -> Spaces -> Recovery -> Recovery
forgetContexts named sps r = r { rAway = IM.filterWithKey (\c _ -> kept (ContextId c)) (rAway r) }
  where kept c = c `elem` named || inFlight c sps > 0

-- | Whether there is any context but the one in use.
anyAway :: Recovery -> Bool
anyAway = not . IM.null . rAway

------------------------------------------------------------------------
-- The pacer (part 4c-ii)

-- | Pacing is on, with the setting, from a smoothed RTT of 1 ms (decided:
-- msquic's, s2n-quic's and picoquic's rule; the initial RTT before a
-- sample). Off, bursts are limited instead (the connection's).
pacingOn :: Bool -> Recovery -> Bool
pacingOn setting r = setting && smoothedRtt r >= milliseconds 1

-- | The bucket's capacity: 2 ms at the rate 1.25 x window / smoothed_rtt,
-- at least the initial window's octets, at most 256 datagrams (F7, R S2).
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.7
-- # A sender with knowledge that the network path to the
-- # receiver can absorb larger bursts MAY use a higher limit.
pacerCapacity :: Recovery -> Int
pacerCapacity = capacity . rPath

capacity :: PathRecovery -> Int
capacity r =
  let cc = rCongestion r
      mds = CC.ccMds cc
      Duration srtt = rSmoothed r
      twoMs = if srtt == 0 then toInteger (256 * mds)
              else 5 * toInteger (CC.ccWindow cc) * 2000000 `div` (4 * toInteger srtt)
  in fromInteger (max (toInteger (CC.initialWindow mds)) (min (toInteger (256 * mds)) twoMs))

-- | The tokens refilled to now: the time since the last refill at the
-- rate, the elapsed time capped at a full refill's before multiplying,
-- the tokens capped at the capacity (which falls with the window); full
-- at the first refill (quinn's token bucket, in Integer, so nothing
-- overflows: G9).
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.7
-- # A sender SHOULD pace sending of all in-flight packets based on input
-- # from the congestion controller.
pacerRefill :: Time -> Recovery -> Recovery
pacerRefill now = overPath $ \r ->
  let cap = capacity r
      Duration srtt = rSmoothed r
      w = toInteger (CC.ccWindow (rCongestion r))
      tokens = case rRefilled r of
        Nothing -> cap
        Just (Time t0) | Time t1 <- now, srtt > 0, w > 0 ->
          let full = toInteger cap * 4 * toInteger srtt `div` (5 * w) + 1
              elapsed = min full (max 0 (toInteger t1 - toInteger t0))
          in fromInteger (min (toInteger cap) (toInteger (rTokens r) + elapsed * 5 * w `div` (4 * toInteger srtt)))
        Just _ -> min cap (rTokens r)
  in tokens `seq` r { rTokens = tokens, rRefilled = Just now }

-- | An ack-eliciting datagram of this size sent: its tokens spent.
pacerSpend :: Int -> Recovery -> Recovery
pacerSpend n = overPath (\r -> r { rTokens = max 0 (rTokens r - n) })

pacerTokens :: Recovery -> Int
pacerTokens = rTokens . rPath

-- | When the bucket next holds the octets given, or its capacity if
-- less, never earlier than 1 ms from now (quinn waits for the capacity,
-- its 2 ms because "framework timers might have 1ms precision"; quic-go's
-- floor is 1 ms). The caller gives the window's room: a burst need not
-- wait for tokens the window would not let it spend (Fable's review of
-- 4c-ii, C1).
pacerReadyAt :: Time -> Int -> Recovery -> Time
pacerReadyAt now want rec =
  let r = rPath rec
      cap = min want (capacity r)
      Duration srtt = rSmoothed r
      w = toInteger (CC.ccWindow (rCongestion r))
      need = max 0 (toInteger cap - toInteger (rTokens r))
      wait = if w <= 0 then 0 else (need * 4 * toInteger srtt + 5 * w - 1) `div` (5 * w)
  in addDuration now (max granularity (Duration (clamp wait)))

------------------------------------------------------------------------
-- The timer (A.8)

eliciting :: Spaces -> SpaceKind -> Bool
eliciting sps k = S.elicitingInFlight (S.spaceIn k sps) > 0

anyEliciting :: Spaces -> Bool
anyEliciting sps = any (eliciting sps) [InitialSpace, HandshakeSpace, ApplicationSpace]

-- | GetLossTimeAndSpace: the earliest loss time set, the first space on
-- a tie.
earliestLoss :: Recovery -> Maybe (Time, SpaceKind)
earliestLoss r = case [ (t, k) | k <- [InitialSpace, HandshakeSpace, ApplicationSpace], Just t <- [inSpace k (rLossTime r)] ] of
  [] -> Nothing
  ts -> Just (foldr1 (\a b -> if fst b < fst a then b else a) ts)

-- | GetPtoTimeAndSpace; Nothing for A.8's infinite.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.1
-- # An endpoint MUST NOT set its PTO timer for the Application Data
-- # packet number space until the handshake is confirmed.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.2.1
-- # That is, the
-- # client MUST set the PTO timer if the client has not received an
-- # acknowledgment for any of its Handshake packets and the handshake is
-- # not confirmed (see Section 4.1.2 of [QUIC-TLS]), even if there are no
-- # packets in flight.
ptoTimeAndSpace :: Context -> Time -> Spaces -> Recovery -> Maybe (Time, SpaceKind)
ptoTimeAndSpace ctx now sps r
  | not (anyEliciting sps) = Just (addDuration now base, if ctxHandshakeKeys ctx then HandshakeSpace else InitialSpace)
  | otherwise = go [InitialSpace, HandshakeSpace, ApplicationSpace] Nothing
  where
    base = backedOff (pathPeriod (Duration 0) (rPath r))
    backedOff d = timesPow2 d (rPtoCount r)
    go [] best = best
    go (k : ks) best
      | not (eliciting sps k) = go ks best
      | k == ApplicationSpace, not (confirmed ctx) = best
      | otherwise =
          let duration = if k == ApplicationSpace then plusDuration base (backedOff (ctxMaxAckDelay ctx)) else base
              t = addDuration (maybe (Time 0) id (inSpace k (rLastEliciting r))) duration
          in go ks (case best of
                      Just (b, _) | b <= t -> best
                      _ -> Just (t, k))

-- | SetLossDetectionTimer.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.2.1
-- # If no additional data can be sent, the server's PTO timer MUST NOT be
-- # armed until datagrams have been received from the client because
-- # packets sent on PTO count against the anti-amplification limit.
-- The time and mode are forced: unforced, they are thunks over the context, whose
-- 'ctxCanProbe' holds the whole connection, kept while draining ignores
-- the timer (Fable's review of 4a-i, C1).
setTimer :: Context -> Time -> Spaces -> Recovery -> Recovery
setTimer ctx now sps r = case earliestLoss r of
  Just (t, k) -> armed t (LossMode k)
  Nothing
    | not (anyEliciting sps) && ctxPeerValidated ctx -> r { rTimer = Nothing, rBlocked = False }
    | otherwise -> case ptoTimeAndSpace ctx now sps r of
        Nothing -> r { rTimer = Nothing, rBlocked = False }
        Just (t, k)
          | not (ctxCanProbe ctx k) -> r { rTimer = Nothing, rBlocked = True }
          | otherwise -> armed t (PtoMode k)
  where
    armed t m = t `seq` m `seq` r { rTimer = Just (t, m), rBlocked = False }

------------------------------------------------------------------------
-- Reading

latestRtt, smoothedRtt, rttVar, minRtt :: Recovery -> Duration
latestRtt = rLatest . rPath
smoothedRtt = rSmoothed . rPath
rttVar = rVar . rPath
minRtt = rMin . rPath

firstRttSample :: Recovery -> Maybe Time
firstRttSample = rFirst . rPath

ptoCount :: Recovery -> Int
ptoCount = rPtoCount

lossTime :: SpaceKind -> Recovery -> Maybe Time
lossTime k = inSpace k . rLossTime

lastElicitingAt :: SpaceKind -> Recovery -> Maybe Time
lastElicitingAt k = inSpace k . rLastEliciting

lossTimer :: Recovery -> Maybe (Time, TimerMode)
lossTimer = rTimer

amplificationBlocked :: Recovery -> Bool
amplificationBlocked = rBlocked

-- | The congestion controller's state.
congestion :: Recovery -> Congestion
congestion = rCongestion . rPath

-- | B.5's IsAppOrFlowControlLimited, as the core decides it: on why the
-- last send stopped and the bytes in flight before an ACK's removals
-- ('CC.applicationLimited'); exported for the oracle's feeders.
applicationLimited :: SendStop -> Int -> Congestion -> Bool
applicationLimited = CC.applicationLimited

-- | The PTO period without backoff, with the max_ack_delay given (0
-- where the peer does not delay its ACKs): for the timers that RFC 9000
-- sets in PTOs (closing, draining, the idle floor, old keys) and the
-- lifetime of lost packets' records.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.1
-- # PTO = smoothed_rtt + max(4*rttvar, kGranularity) + max_ack_delay
ptoPeriod :: Duration -> Recovery -> Duration
ptoPeriod ackDelay = pathPeriod ackDelay . rPath

pathPeriod :: Duration -> PathRecovery -> Duration
pathPeriod ackDelay r = plusDuration (plusDuration (rSmoothed r) (max (times 4 (rVar r)) granularity)) ackDelay

-- | An ACK frame's ACK Delay field in time: microseconds scaled by 2 to
-- the peer's ack_delay_exponent (RFC 9000 Section 19.3); saturating.
decodeAckDelay :: Word64 -> Word64 -> Duration
decodeAckDelay scale field = Duration (clamp (toInteger field * 2 ^ min 64 scale * 1000))

------------------------------------------------------------------------
-- Saturating arithmetic

clamp :: Integer -> Word64
clamp n
  | n > toInteger (maxBound :: Word64) = maxBound
  | n < 0 = 0
  | otherwise = fromInteger n

plusDuration :: Duration -> Duration -> Duration
plusDuration (Duration a) (Duration b) = Duration (clamp (toInteger a + toInteger b))

times :: Integer -> Duration -> Duration
times k (Duration a) = Duration (clamp (k * toInteger a))

timesPow2 :: Duration -> Int -> Duration
timesPow2 d n = times (2 ^ min 64 n) d
