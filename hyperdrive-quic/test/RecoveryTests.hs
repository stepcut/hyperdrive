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
import Data.Word (Word64, Word8)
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
import Thunks (thunkPaths)
import Control.Exception (evaluate)
import Test.QuickCheck hiding (Discard)
import Test.Tasty hiding (Timeout)
import Test.Tasty.QuickCheck (testProperty)

recoveryTests :: TestTree
recoveryTests = testGroup "loss recovery (step 4, part 4a)"
  [ testGroup "against RFC 9002 Appendix A"
    [ testProperty "random sends, ACKs, timeouts, datagrams, discards: the same state after every event" prop_model
    ]
  , testGroup "the connection"
    [ testProperty "a server at the amplification limit arms no PTO; a datagram unblocks it, and a passed timer fires in that step (A.6)" (once ampBlocked)
    , testProperty "a client with nothing ack-eliciting in flight, unvalidated: the anti-deadlock probe, Handshake with its keys, else a padded Initial" (once antiDeadlock)
    , testProperty "a PTO probes every space with ack-eliciting packets in flight, in two datagrams, each packet ack-eliciting" (once probesEverySpace)
    , testProperty "no PTO for Application Data before confirmation; armed, with max_ack_delay, once confirmed" (once appAfterConfirmed)
    , testProperty "each PTO doubles the next; an acknowledgement resets the count" (once backoff)
    , testProperty "closing: the loss timer is off, a passed one sends nothing" (once offWhenClosing)
    , testProperty "a client's padded Initial of ACKs alone is in flight, not ack-eliciting" (once paddedInFlight)
    , testProperty "the ACK Delay field: microseconds scaled by the exponent, saturating" (once ackDelayDecoded)
    , testProperty "a lost packet's record: a late ACK acts on it for three PTOs, with max_ack_delay, then nothing" (once lostLifetime)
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
  deriving (Show)

data World = World
  { wNow        :: Word64
  , wServer     :: Bool
  , wValidated  :: Bool        -- ^ a server's peer address: no amplification limit
  , wAllowance  :: Int
  , wConfirmed  :: Bool
  , wHsKeys     :: Bool
  , wHsAcked    :: Bool
  , wDiscarded  :: [SpaceKind]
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
  { R.ctxServer = wServer w, R.ctxConfirmed = wConfirmed w, R.ctxHandshakeKeys = wHsKeys w
  , R.ctxPeerValidated = wServer w || wHsAcked w || wConfirmed w
  , R.ctxMaxAckDelay = Duration maxAckDelay, R.ctxCanProbe = probeFits w }

env :: World -> M.Env
env w = M.Env
  { M.isServer = wServer w, M.handshakeConfirmed = wConfirmed w, M.hasHandshakeKeys = wHsKeys w
  , M.max_ack_delay = toInteger maxAckDelay, M.probeFits = probeFits w . toKind }

toKind :: M.Space -> SpaceKind
toKind = toEnum . fromEnum

toSpace :: SpaceKind -> M.Space
toSpace = toEnum . fromEnum

now' :: World -> Time
now' = Time . wNow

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
  } deriving (Eq, Show)

kinds :: [SpaceKind]
kinds = [InitialSpace, HandshakeSpace, ApplicationSpace]

dur :: Duration -> Integer
dur (Duration d) = toInteger d

time :: Time -> Integer
time (Time t) = toInteger t

ourView :: World -> View
ourView w = let r = wRec w in View
  { vRtt = (dur (R.latestRtt r), dur (R.smoothedRtt r), dur (R.rttVar r), dur (R.minRtt r))
  , vFirst = time <$> R.firstRttSample r
  , vPto = R.ptoCount r
  , vLoss = [ time <$> R.lossTime k r | k <- kinds ]
  , vLast = [ time <$> R.lastElicitingAt k r | k <- kinds ]
  , vLargest = [ toInteger <$> S.largestAcked (S.spaceIn k (wSpaces w)) | k <- kinds, k `notElem` wDiscarded w ]
  , vTimer = (\(t, m) -> (time t, modeName m)) <$> R.lossTimer r
  , vBlocked = R.amplificationBlocked r
  , vInFlight = toInteger (sum [ S.bytesInFlight (S.spaceIn k (wSpaces w)) | k <- kinds ]) }
  where
    modeName m = case m of
      LossMode k -> "loss " ++ show k
      PtoMode k -> "pto " ++ show k

model :: World -> View
model w = let m = wModel w in View
  { vRtt = (M.latest_rtt m, M.smoothed_rtt m, M.rttvar m, M.min_rtt m)
  , vFirst = M.first_rtt_sample m
  , vPto = M.pto_count m
  , vLoss = [ at' (M.loss_time m) k | k <- kinds ]
  , vLast = [ at' (M.time_of_last_ack_eliciting_packet m) k | k <- kinds ]
  , vLargest = [ at' (M.largest_acked_packet m) k | k <- kinds, k `notElem` wDiscarded w ]
  , vTimer = (\(t, md) -> (t, modeName md)) <$> M.loss_detection_timer m
  , vBlocked = M.atAmplificationLimit m
  , vInFlight = M.bytes_in_flight m }
  where
    at' mp k = Map.findWithDefault Nothing (toSpace k) mp
    modeName md = case md of
      M.LossMode s -> "loss " ++ show (toKind s)
      M.PtoMode s -> "pto " ++ show (toKind s)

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
        sp1 = S.packetSentCarrying (now' w) el Nothing size [ CarriedMaxData | carries ] sp0
        sp2 = if padded then S.packetPadded pn size sp1 else sp1
        inFlight = el || padded
        w1 = w { wSpaces = S.withSpace k sp2 (wSpaces w)
               , wAllowance = if wServer w && not (wValidated w) then wAllowance w - size else wAllowance w }
    in Right w1 { wRec = R.onPacketSent (ctx w1) (now' w1) k el inFlight (wSpaces w1) (wRec w1)
                , wModel = M.onPacketSent (env w1) (toInteger (wNow w1)) (toInteger pn) (toSpace k) el inFlight (toInteger size) (wModel w1) }
  AckOf k pns delay ->
    let w1 = w { wHsAcked = wHsAcked w || k == HandshakeSpace }
        ranges = rangesOf pns
        largest = maximum pns
        life = Duration 3600000000000
    in case R.onAckReceived (ctx w1) (now' w1) k largest (Duration delay) ranges life (wSpaces w1) (wRec w1) of
         Left e -> Left ("our ACK failed: " ++ show e)
         Right (ao, sps, r) ->
           let (lost, m) = M.onAckReceived (env w1) (toInteger (wNow w1)) (toSpace k) (toInteger largest)
                             [ (toInteger lo, toInteger hi) | (lo, hi) <- ranges ] (toInteger delay) (wModel w1)
               ourLost = sort (map (toInteger . sentNumber) (R.aoLost ao))
           in if ourLost /= sort lost then Left ("lost on the ACK: ours " ++ show ourLost ++ ", the model's " ++ show lost)
              else Right w1 { wSpaces = sps, wRec = r, wModel = m }
  Wait d -> Right w { wNow = wNow w + d }
  Fire -> fire w
  ToTimer -> case M.loss_detection_timer (wModel w) of
    Just (t, _) -> fire w { wNow = max (wNow w) (fromInteger t) }
    Nothing -> Right w
  DropSpace k ->
    let w1 = w { wSpaces = S.withSpace k (S.newSpace k) (wSpaces w), wDiscarded = k : wDiscarded w }
    in Right w1 { wRec = R.onSpaceDiscarded (ctx w1) (now' w1) k (wSpaces w1) (wRec w1)
                , wModel = M.onPacketNumberSpaceDiscarded (env w1) (toInteger (wNow w1)) (toSpace k) (wModel w1) }
  Confirm -> Right w { wConfirmed = True }
  HandshakeKeys -> Right w { wHsKeys = True }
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
  ++ [ "a second RTT sample" | Just _ <- [M.first_rtt_sample (wModel w)], M.smoothed_rtt (wModel w') /= M.smoothed_rtt (wModel w) ]
  where
    -- the octets the ACK newly acknowledged, so what else left flight was lost
    acked = case ev of
      AckOf k pns _ -> sum [ toInteger (sentSize p) | p <- S.sentUpTo (maximum pns) (S.spaceIn k (wSpaces w))
                                                     , sentNumber p `elem` pns, sentInFlight p ]
      _ -> 0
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
    , ks == [ k | k <- kinds, S.elicitingInFlight (S.spaceIn k (wSpaces w)) > 0, k /= ApplicationSpace || wConfirmed w ] -> Right ()
  (AntiDeadlockFired k, M.AntiDeadlock s) | k == toKind s -> Right ()
  _ -> Left ("fired: ours " ++ show fired ++ ", the model's " ++ show mFired)

-- | An event that makes sense in the world.
genEvent :: World -> Gen Event
genEvent w = frequency $
  [ (6, genSend) | not (null open) ]
  ++ [ (5, genAck) | not (null sentIn) ]
  ++ [ (3, Wait <$> elements [0, 100000, 1000000, 5000000, 20000000, 100000000]) ]
  ++ [ (2, pure Fire), (3, pure ToTimer) ]
  ++ [ (1, DropSpace <$> elements ds) | let ds = [ k | k <- [InitialSpace, HandshakeSpace], k `elem` open ], not (null ds) ]
  ++ [ (1, pure Confirm) | not (wConfirmed w) ]
  ++ [ (1, pure HandshakeKeys) | not (wHsKeys w) ]
  ++ [ (2, Arrive <$> elements [50, 400, 1200]) ]
  where
    open = [ k | k <- kinds, k `notElem` wDiscarded w ]
    sentIn = [ k | k <- open, S.nextPacketNumber (S.spaceIn k (wSpaces w)) > 0 ]
    genSend = do
      k <- elements open
      el <- frequency [(3, pure True), (1, pure False)]
      padded <- if el then pure False else arbitrary
      size <- elements [40, 300, 1200]
      Send k el padded size <$> arbitrary
    genAck = do
      k <- elements sentIn
      let next = S.nextPacketNumber (S.spaceIn k (wSpaces w))
      n <- choose (1, 6)
      pns <- vectorOf n (choose (if next > 12 then next - 12 else 0, next - 1))
      AckOf k pns <$> elements [0, 1000000, 10000000, 30000000]

-- | A world: a server or a client, the initial RTT, a server's address
-- validated or not.
genWorld :: Gen World
genWorld = do
  server <- arbitrary
  validated <- arbitrary
  initial <- elements [1000000, 10000000, 333000000]
  let start = 1000000000
  pure World { wNow = start, wServer = server, wValidated = validated, wAllowance = 3600, wConfirmed = False
             , wHsKeys = False, wHsAcked = False, wDiscarded = [], wSpaces = S.newSpaces
             , wRec = R.newRecovery (Duration initial), wModel = M.initialize (toInteger initial) }

-- | Each scenario must reach what it is for: every kind of firing, and
-- losses on an ACK, a second RTT sample, a server held by the limit.
prop_model :: Property
prop_model = checkCoverage $ forAllBlind genWorld $ \w0 -> forAll (choose (1, 120 :: Int)) $ \n ->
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
    covering seen p = foldr (\(pct, l) -> cover pct (l `elem` seen) l) p
      [ (20, "lost on an ACK"), (10, "lost on the timer"), (20, "a PTO probe"), (5, "an anti-deadlock probe")
      , (5, "a server held by the limit"), (20, "a second RTT sample") ]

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
serverAt valid = fst (feedAt t0
  [ Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
        , TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3) ]
  , DatagramArrived path 1200
  , fromClient InitialSpace 0 [Crypto 0 "hello"] ]
  (fst (newConn settings t0 (NewConn path (ours, ResetToken (B.replicate 16 0x55)) original Nothing clientScid valid False))))

fromClient :: Level -> Word64 -> [Frame] -> Input
fromClient lvl pn fs = PacketOpened path (Opening lvl pn Current firstOctet clientScid) (encodeFrames fs)
  where firstOctet = case lvl of
          InitialSpace -> 0xc0
          HandshakeSpace -> 0xe0
          ApplicationSpace -> 0x40

fromServer :: Level -> Word64 -> [Frame] -> Input
fromServer lvl pn fs = PacketOpened path (Opening lvl pn Current (if lvl == InitialSpace then 0xc0 else 0xe0) ours) (encodeFrames fs)

-- | A client that sent its ClientHello; Initial keys 1 and 2.
clientSent :: Conn
clientSent = fst (feedAt t0 [ Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
                                  , TlsSend InitialSpace (B.replicate 300 1) ] ]
                    (either error fst (newClient settings t0 (ClientStart path original clientScid "localhost" False))))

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
      (c2, o2) = feedAt (at 2000) [DatagramArrived path 1200] c1
      probes = sentOf o2
      -- 1500 octets of allowance: one probe of 1200, not a second
      (_, oneProbe) = feedAt (at 2000) [DatagramArrived path 500] c1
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
       , counterexample "1500 octets: one probe" (map (\(l, fs, n) -> (l, elicits fs, n)) (sentOf oneProbe) === [(InitialSpace, True, 1200)])
       , counterexample ("under 1200 left: " ++ show (connSent part))
           (connSent part > 2400 .&&. connSent part <= 3000 .&&. timer part === Nothing .&&. R.amplificationBlocked (connRecovery part) === True) ]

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
      (c1, o1) = feedAt t0 [Probe] complete
      (c2, _) = feedAt (at 20) [PacketOpened path (Opening ApplicationSpace 0 Current 0x40 ours) (encodeFrames [HandshakeDone])] c1
      pingPn = maximum [ outNumber p | OutDatagram ps <- datagramsOf o1, p <- ps, outKey p == KeyId 6 ]
      (c3, _) = feedAt (at 25) [PacketOpened path (Opening ApplicationSpace 1 Current 0x40 ours) (encodeFrames [Ack pingPn 0 [(pingPn, pingPn)] Nothing])] c2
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
serverConfirmed params = fst (feedAt t0
  [ fromClient HandshakeSpace 0 [Ping]
  , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
        , TlsDone "hq-interop" params ] ] (serverAt True))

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

-- | The validated server's PTO fires in the step that brings 2000 more
-- octets of Initial CRYPTO: they fill the first datagram, so the
-- Handshake probe would be crowded out of the first datagram. A lower
-- level leaves room for the higher levels' probes, so both probe
-- datagrams carry a Handshake probe.
probesCrowded :: Property
probesCrowded =
  let (c1, _) = feedAt t0 [Tls [TlsSend InitialSpace "sh", TlsSend HandshakeSpace (B.replicate 500 2)]] (serverAt True)
      (_, o2) = feedAt (at 999) [Tls [TlsSend InitialSpace (B.replicate 2000 1)]] c1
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
  in counterexample (show perDatagram) $
       length [ () | d <- perDatagram, (HandshakeSpace, True) `elem` d ] === 2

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
      (s1, o1) = feedAt t0 [Probe] s0
      p1 = pingOf o1
      (s2, _) = feedAt (at 10) [fromClient ApplicationSpace 1 [Ack p1 0 [(p1, p1)] Nothing]] s1
      (s3, o3) = feedAt (at 100) [Probe] s2
      p2 = pingOf o3
      (s4, _) = feedAt (at 140) [fromClient ApplicationSpace 2 [Ack p2 20000 [(p2, p2)] Nothing]] s3
  in conjoin
       [ R.smoothedRtt (connRecovery s2) === milliseconds 10
       , R.latestRtt (connRecovery s4) === milliseconds 40
       , R.smoothedRtt (connRecovery s4) === Duration 11250000 ]
