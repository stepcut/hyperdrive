-- | Loss recovery and congestion control against ngtcp2
-- (docs/quic-design.md, "Plan: part 4f"). ngtcp2's server sends; our
-- 'Recovery' shadows it, given each packet's number, size and time. Both
-- then take the same ACKs and the same timer, on one clock, and so do
-- two copies of RFC 9002's appendices ('RecoveryModel'): one as the RFC
-- has it, one with ngtcp2's departures from it. After every event
-- ngtcp2's state must be the second's, and ours the first's.
module RecoveryDiff
  ( Act(..)
  , Step(..)
  , Scenario(..)
  , Figures
  , Failure(..)
  , Departure(..)
  , allDepartures
  , run
  , scenarios
  , alike
  , traceScenario
    -- * Random schedules
  , Event(..)
  , Pick(..)
  , Outcome(..)
  , schedule
  , shrinkSchedule
  , runSchedule
  , traceSchedule
  ) where

import Control.Exception (Exception, bracket, throwIO, try)
import Control.Monad (foldM, foldM_, unless, when)
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import qualified Data.ByteString.Unsafe as BU
import Data.Bits (shiftR)
import Data.Int (Int64)
import qualified Data.Set as Set
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import Foreign.C.Types (CInt(..), CSize(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import qualified Hyperdrive.QUIC.Congestion as CC
import Hyperdrive.QUIC.Congestion (SendStop(..))
import Hyperdrive.QUIC.Frame (Frame(..), encodeFrames)
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Peer (Hdqc, c_free, c_read, t0ns)
import RecoveryModel (Departure(..))
import qualified RecoveryModel as M
import RecoveryView (View(..))
import qualified RecoveryView as V
import Test.QuickCheck (Gen, choose, elements, frequency, listOf1, oneof, resize, shrinkList, vectorOf)

foreign import ccall unsafe "hdqc_new_sender" c_new_sender :: Word64 -> IO (Ptr Hdqc)
foreign import ccall unsafe "hdqc_expire" c_expire :: Ptr Hdqc -> Word64 -> IO CInt
foreign import ccall unsafe "hdqc_send" c_send :: Ptr Hdqc -> Word64 -> CInt -> CSize -> Ptr Int64 -> CInt -> IO CInt
foreign import ccall unsafe "hdqc_recovery" c_recovery :: Ptr Hdqc -> Ptr Word64 -> CInt -> IO CInt

------------------------------------------------------------------------
-- Scenarios

data Act
  = Send Int Int                     -- ^ new data for so many full packets, then so many octets; all ngtcp2 will send
  | Acked [(Word64, Word64)] Word64  -- ^ these ranges, highest first, and the ACK delay in microseconds (a multiple of 8)
  | Tick                             -- ^ only the timer, if it is due
  deriving (Eq, Show, Read)

-- | An act at a time (nanoseconds), and what is expected after it, of
-- ngtcp2 and of ours: figures worked by hand from RFC 9002 and from
-- ngtcp2's rules, the third opinion beside the two models.
data Step = Step
  { stAt     :: Word64
  , stAct    :: Act
  , stTheirs :: Figures
  , stOurs   :: Figures
  } deriving (Show)

-- | Its name, the departures it cannot do without, and its steps.
data Scenario = Scenario String [Departure] [Step]

-- | Named as the RFC names them, times in nanoseconds; Nothing for one unset or infinite.
type Figures = [(String, Maybe Integer)]

-- | Milliseconds, in nanoseconds.
ms :: Word64 -> Word64
ms = (* 1000000)

allDepartures :: Set.Set Departure
allDepartures = Set.fromList [minBound .. maxBound]

------------------------------------------------------------------------
-- The state compared

-- | The figures, and the numbers in flight, highest first.
data State = State Figures [Integer]
  deriving (Eq, Show)

names :: [String]
names = [ "latest_rtt", "smoothed_rtt", "rttvar", "min_rtt", "first_rtt_sample", "pto_count", "loss_time", "last_sent"
        , "largest_acked", "timer", "bytes_in_flight", "cwnd", "ssthresh", "recovery_start", "remainder", "max_datagram_size" ]

-- | ngtcp2's: UINT64_MAX is none.
theirState :: Ptr Hdqc -> IO State
theirState h = allocaArray 5000 $ \p -> do
  n <- c_recovery h p 5000
  when (n < 16) (fail ("hdqc_recovery: " ++ show n))
  xs <- peekArray (fromIntegral n) p
  let (figures, flying) = splitAt 16 xs
  pure (State (zip names (map (\x -> if x == maxBound then Nothing else Just (toInteger x)) figures)) (map toInteger flying))

-- | A view's: the application space's, the other two discarded. The
-- least RTT only once there is a sample.
stateOf :: View -> State
stateOf v = State (zip names
  [ Just latest, Just smoothed, Just var, least <$ vFirst v, vFirst v, Just (toInteger (vPto v)), last (vLoss v), last (vLast v)
  , last (vLargest v), fst <$> vTimer v, Just (vInFlight v), Just (vWindow v), vSsthresh v, vRecovery v, Just (vPending v)
  , Just (vDatagram v) ]) (reverse (last (vOutstanding v)))
  where (latest, smoothed, var, least) = vRtt v

different :: State -> State -> [String]
different (State a pa) (State b pb) =
  [ n ++ ": " ++ showFigure x ++ " and " ++ showFigure y | ((n, x), (_, y)) <- zip a b, x /= y ]
  ++ [ "in flight: " ++ show pa ++ " and " ++ show pb | pa /= pb ]

showFigure :: Maybe Integer -> String
showFigure = maybe "none" show

-- | The expected figures not met.
unmet :: Figures -> State -> [String]
unmet expected (State figures _) =
  [ n ++ ": " ++ showFigure got ++ ", by hand " ++ showFigure x | (n, x) <- expected, let got = maybe (error ("no figure " ++ n)) id (lookup n figures), got /= x ]

------------------------------------------------------------------------
-- One sender and its shadow

data World = World
  { wStop      :: SendStop     -- ^ why our last send stopped
  , wPeerNext  :: Word64       -- ^ the peer's next packet number
  , wSpaces    :: S.Spaces
  , wRec       :: R.Recovery
  , wPlain     :: M.Model      -- ^ the RFC's
  , wDeparting :: M.Model      -- ^ ngtcp2's
  , wWithout   :: [(Departure, M.Model)]   -- ^ ngtcp2's but for one departure, to see which a schedule meets
  }

-- | An event of the models that follow ngtcp2.
departing :: (M.Model -> M.Model) -> World -> World
departing f w = w { wDeparting = f (wDeparting w), wWithout = [ (d, f m) | (d, m) <- wWithout w ] }

-- | At the start, with these departures.
world0 :: Set.Set Departure -> World
world0 departures = World
  { wStop = Drained, wPeerNext = 0, wSpaces = S.newSpaces, wRec = R.newRecovery (Duration initialRtt) (CC.newReno mds)
  , wPlain = with Set.empty, wDeparting = with departures, wWithout = [ (d, with (Set.delete d departures)) | d <- Set.toList departures ] }
  where with ds = M.initializeWith ds (toInteger initialRtt) (toInteger mds)

-- | A comparison failed: which, at which step, what differs.
data Failure
  = TheirsApart Int [String]   -- ^ ngtcp2 and the model with departures
  | OursApart Int [String]     -- ^ our core and the RFC's model
  | ByHand Int [String]        -- ^ either and the figures worked by hand
  | Broken Int String          -- ^ the scenario could not be run
  deriving (Eq, Show)

instance Exception Failure

maxAckDelay :: Word64
maxAckDelay = ms 25

initialRtt :: Word64
initialRtt = ms 333

mds :: Int
mds = 1200

env :: M.Env
env = M.Env { M.isServer = True, M.handshakeConfirmed = Just (toInteger t0ns), M.hasHandshakeKeys = True
            , M.max_ack_delay = toInteger maxAckDelay, M.probeFits = const True }

context :: World -> R.Context
context w = R.Context
  { R.ctxServer = True, R.ctxConfirmed = Just (Time t0ns), R.ctxHandshakeKeys = True, R.ctxPeerValidated = True
  , R.ctxMaxAckDelay = Duration maxAckDelay, R.ctxCanProbe = const True, R.ctxSendStop = wStop w }

ourState, plainState, departingState :: World -> State
ourState w = stateOf (V.ourView [InitialSpace, HandshakeSpace] (wSpaces w) (wRec w))
plainState = modelState . wPlain
departingState = modelState . wDeparting

modelState :: M.Model -> State
modelState = stateOf . V.modelView [InitialSpace, HandshakeSpace]

-- | Run a scenario against ngtcp2 with these departures in the model of
-- it; the first failure, if any. Each step's states go to @say@.
run :: (String -> IO ()) -> Set.Set Departure -> [Step] -> IO (Maybe Failure)
run say departures steps = withSender $ \h ->
  either Just (const Nothing) <$> try (foldM_ (step h) (world0 departures) (zip [1 ..] steps))
  where
    step h w (i, Step at' what theirs ours) = do
      (_, w', st) <- event say h i at' (const what) w
      let wrong = map ("ngtcp2's " ++) (unmet theirs st) ++ map ("our " ++) (unmet ours (ourState w'))
      unless (null wrong) (throwIO (ByHand i wrong))
      pure w'

withSender :: (Ptr Hdqc -> IO a) -> IO a
withSender f = bracket (c_new_sender t0ns) c_free $ \h -> do
  when (h == nullPtr) (fail "hdqc_new_sender failed")
  f h

-- | The timers due at a time, then the act chosen, with the states
-- compared after each: the world between them, the one after, and
-- ngtcp2's state.
event :: (String -> IO ()) -> Ptr Hdqc -> Int -> Word64 -> (World -> Act) -> World -> IO (World, World, State)
event say h i now choice w = do
  w1 <- due i h now w
  let what = choice w1
  say (show i ++ ". at " ++ show (fromIntegral now / 1e6 :: Double) ++ " ms: " ++ show what)
  _ <- compared w1
  w2 <- act say i h now what w1
  st <- compared w2
  pure (w1, w2, st)
  where
    compared w' = do
      st <- theirState h
      say ("     ngtcp2: " ++ summary st)
      say ("     ours:   " ++ summary (ourState w'))
      let apart f ds = unless (null ds) (throwIO (f i ds))
      apart OursApart (different (ourState w') (plainState w'))
      apart TheirsApart (different st (departingState w'))
      pure st

summary :: State -> String
summary (State figures flying) =
  unwords [ n ++ "=" ++ showFigure x | (n, x) <- figures, n `notElem` ["max_datagram_size", "last_sent", "largest_acked"] ] ++ " " ++ show flying

-- | The timers due by now, of ngtcp2, of ours and of the two models, each
-- once; ngtcp2's lost records that have expired go first.
due :: Int -> Ptr Hdqc -> Word64 -> World -> IO World
due i h now w = do
  rv <- c_expire h now
  when (rv < 0) (throwIO (Broken i ("ngtcp2_conn_handle_expiry: " ++ show rv)))
  let (_, sps, r) = R.onTimeout (context w) (Time now) (wSpaces w) (wRec w)
      fire m = case M.loss_detection_timer m of
        Just (deadline, _) | deadline <= toInteger now -> snd (M.onLossDetectionTimeout env (toInteger now) m)
        _ -> m
  pure (departing (fire . M.onEventBegun env (toInteger now)) w { wSpaces = sps, wRec = r, wPlain = fire (wPlain w) })

act :: (String -> IO ()) -> Int -> Ptr Hdqc -> Word64 -> Act -> World -> IO World
act say i h now what w = case what of
  Tick -> pure w
  Send full short -> do
    calls <- sendTheirs i h now full short
    say ("     sent " ++ unwords [ show pn ++ ":" ++ show size ++ (if null rs then "" else " reclaiming " ++ show rs) | (pn, size, rs) <- calls ])
    w' <- foldM sent w calls
    let flying = S.bytesInFlight (S.spaceIn ApplicationSpace (wSpaces w'))
    pure w' { wStop = if flying >= CC.ccWindow (R.congestion (wRec w')) then Window else Drained }
  Acked ranges delay -> do
    let largest = maximum (map snd ranges)
        bytes = ackPacket (wPeerNext w) ranges (delay `div` 8)
    rv <- BU.unsafeUseAsCStringLen bytes $ \(p, n) -> alloca $ \tp -> alloca $ \op -> c_read h (castPtr p) (fromIntegral n) now tp op
    when (rv /= 0) (throwIO (Broken i ("ngtcp2 refused the ACK: " ++ show rv)))
    let Duration pto = R.ptoPeriod (Duration maxAckDelay) (wRec w)
        delayNs = delay `div` 8 * 8000
    case R.onAckReceived (context w) (Time now) ApplicationSpace largest (Duration delayNs) ranges (Duration (3 * pto)) (wSpaces w) (wRec w) of
      Left e -> throwIO (Broken i ("our ACK: " ++ show e))
      Right (_, sps, r) -> pure (departing (modelAck largest delayNs) w
        { wPeerNext = wPeerNext w + 1, wSpaces = sps, wRec = r, wPlain = modelAck largest delayNs (wPlain w) })
    where
      modelAck largest delayNs = snd . M.onAckReceived env (toInteger now) M.ApplicationData (toInteger largest)
        [ (toInteger lo, toInteger hi) | (lo, hi) <- ranges ] (toInteger delayNs) limited
  where
    -- the core's verdict (Section 7.8), as the core's own tests give it
    limited flying window threshold = R.applicationLimited (wStop w) (fromInteger flying)
      (CC.NewReno { CC.ccWindow = fromInteger window, CC.ccSsthresh = fromInteger <$> threshold, CC.ccRecoveryFrom = Nothing
                  , CC.ccMds = mds, CC.ccPending = 0 })
    sent w1 (pn, size, reclaimed)
      | size == 0 = pure (departing (M.onWriteEnded env (toInteger now) . reclaim) w1)
      | S.nextPacketNumber sp /= fromIntegral pn = throwIO (Broken i ("ngtcp2 sent " ++ show pn ++ ", not the next number"))
      | otherwise =
          let w2 = w1 { wSpaces = S.withSpace ApplicationSpace (S.packetSent S.firstContext (Time now) True Nothing size sp) (wSpaces w1) }
          in pure (departing (modelSent . reclaim) w2
               { wRec = R.onPacketSent (context w2) (Time now) ApplicationSpace True True (wSpaces w2) (wRec w2), wPlain = modelSent (wPlain w2) })
      where
        sp = S.spaceIn ApplicationSpace (wSpaces w1)
        reclaim = M.onPacketsReclaimed (map toInteger reclaimed)
        modelSent = M.onPacketSent False env (toInteger now) (toInteger pn) M.ApplicationData True True (toInteger size)

-- | What each call of a write did: the packet's number and size, none
-- for the last, and the packets it reclaimed on a PTO.
sendTheirs :: Int -> Ptr Hdqc -> Word64 -> Int -> Int -> IO [(Int64, Int, [Int64])]
sendTheirs i h now full short = allocaArray 20000 $ \p -> do
  n <- c_send h now (fromIntegral full) (fromIntegral short) p 20000
  when (n < 0) (throwIO (Broken i ("hdqc_send: " ++ show n)))
  calls <$> peekArray (fromIntegral n) p
  where
    calls (pn : size : k : rest) = let (rs, more) = splitAt (fromIntegral k) rest in (pn, fromIntegral size, rs) : calls more
    calls _ = []

-- | A peer's 1-RTT packet with an ACK alone, as 'Peer.packetBytes' lays
-- one out: 'Peer.payload' adds a PING, which ngtcp2 would acknowledge.
ackPacket :: Word64 -> [(Word64, Word64)] -> Word64 -> ByteString
ackPacket pn ranges delay = B.concat
  [ B.singleton 0x43, B.replicate 8 0x11, B.pack [ fromIntegral (pn `shiftR` s) | s <- [24, 16, 8, 0] ]
  , encodeFrames [Ack (maximum (map snd ranges)) delay ranges Nothing, Padding 3], B.replicate 16 0 ]

------------------------------------------------------------------------
-- The scenarios

-- | One or more for each departure. A packet is 1200 octets, the first
-- window 12,000; "cwnd" and the rest are worked from the rules, in the
-- comments where it takes more than a step.
scenarios :: [Scenario]
scenarios =
  [ Scenario "an ACK that also shows losses, one overtaken, one late" [D2, D4, D8, D9]
      -- 0 and 1 are three below 4. ngtcp2: 12000 + 1200, then halved;
      -- ours: halved, and 4 is in recovery. 2 and 3 have until 9/8 of 50 ms
      [ at 1000 (Send 5 0) ["bytes_in_flight" =: 6000, "timer" =: t 2024] ["timer" =: t 2024]
      , at 1050 (Acked [(4, 4)] 0)
          [ "latest_rtt" =: t 50, "smoothed_rtt" =: t 50, "rttvar" =: t 25, "min_rtt" =: t 50, "cwnd" =: 6600, "ssthresh" =: 6600
          , "bytes_in_flight" =: 2400, "loss_time" =: t 1056.25, "timer" =: t 1056.25, "recovery_start" =: t 1050 ]
          [ "smoothed_rtt" =: t 50, "rttvar" =: t 25, "cwnd" =: 6000, "ssthresh" =: 6000, "bytes_in_flight" =: 2400
          , "loss_time" =: t 1056.25, "recovery_start" =: t 1050 ]
      -- largest 3, under 4: a sample of 52 ms for ours (Section 5.1), none for ngtcp2
      , at 1052 (Acked [(2, 3)] 0)
          ["latest_rtt" =: t 50, "smoothed_rtt" =: t 50, "rttvar" =: t 25, "cwnd" =: 6600, "bytes_in_flight" =: 0, none "loss_time", none "timer"]
          ["latest_rtt" =: t 52, "smoothed_rtt" =: t 50.25, "rttvar" =: t 19.25, "cwnd" =: 6000, "bytes_in_flight" =: 0, none "timer"]
      -- 5 and 6 carry what 0 and 1 did
      , at 1060 (Send 0 0) ["timer" =: t 1235] ["timer" =: t 1212.25]
      , at 1240 Tick ["pto_count" =: 1, "timer" =: t 1410] ["pto_count" =: 1, "timer" =: t 1364.5]
      , at 1240 (Send 0 0) ["bytes_in_flight" =: 4800, "timer" =: t 1590] ["bytes_in_flight" =: 4800, "timer" =: t 1544.5]
      -- the late ACK
      , at 1300 (Acked [(0, 1)] 0)
          ["pto_count" =: 0, "timer" =: t 1415, "cwnd" =: 6600, "latest_rtt" =: t 50, "bytes_in_flight" =: 4800]
          ["pto_count" =: 1, "timer" =: t 1544.5, "cwnd" =: 6000, "bytes_in_flight" =: 4800]
      -- ngtcp2: 5 and 6 raise the window (218 of 1,440,000 / 6600, and 1200
      -- left; 211 of 1,441,200 / 6818, and 2602 left), 7 and 8, sent under
      -- the mark, do not; ours: all four
      , at 1310 (Acked [(5, 8)] 0)
          [ "pto_count" =: 0, "latest_rtt" =: t 70, "smoothed_rtt" =: t 52.5, "rttvar" =: t 23.75, "cwnd" =: 7029, "remainder" =: 2602
          , "bytes_in_flight" =: 0, none "timer" ]
          [ "smoothed_rtt" =: t 52.71875, "rttvar" =: t 19.375, "cwnd" =: 6908, "remainder" =: 2995, none "timer" ] ]
  , Scenario "nothing more to send, and two probes with the same data" [D4, D10]
      -- the mark, at 1200, is not passed by 0's 1200 octets, so 1 is sent under it
      [ at 1000 (Send 1 0) [] []
      , at 1050 (Acked [(0, 0)] 0) ["cwnd" =: 13200] ["cwnd" =: 12000]
      , at 1050 (Send 1 0) [] []
      , at 1100 (Acked [(1, 1)] 0) ["cwnd" =: 13200, "rttvar" =: t 18.75] ["cwnd" =: 12000, "rttvar" =: t 18.75]
      , at 1100 (Send 1 0) ["timer" =: t 1250] ["timer" =: t 1250]
      , at 1260 Tick ["pto_count" =: 1, "timer" =: t 1400] ["pto_count" =: 1, "timer" =: t 1400]
      , at 1260 (Send 0 0) ["bytes_in_flight" =: 3600, "timer" =: t 1560] ["bytes_in_flight" =: 3600, "timer" =: t 1560]
      -- 3 acknowledged, 2 lost by time; 4 has the data 3 had
      , at 1300 (Acked [(3, 3)] 0)
          ["latest_rtt" =: t 40, "smoothed_rtt" =: t 48.75, "rttvar" =: t 16.5625, "bytes_in_flight" =: 1200, "cwnd" =: 6600, "timer" =: t 1400]
          ["smoothed_rtt" =: t 48.75, "bytes_in_flight" =: 1200, "cwnd" =: 6000, "timer" =: t 1400]
      , at 1400 Tick ["pto_count" =: 1, "timer" =: t 1540] ["pto_count" =: 1, "timer" =: t 1540]
      , at 1400 (Send 0 0) ["pto_count" =: 0, none "timer", "bytes_in_flight" =: 1200] ["pto_count" =: 1, "timer" =: t 1540, "bytes_in_flight" =: 1200] ]
  , Scenario "ten packets in flight, two acknowledged: a threshold of four" [D1, D2]
      -- eight in flight after the ACK: 0 and 1 are four below 5; ours, 2 too
      [ at 1000 (Send 10 0) ["bytes_in_flight" =: 12000] ["bytes_in_flight" =: 12000]
      , at 1050 (Acked [(4, 5)] 0)
          ["bytes_in_flight" =: 7200, "cwnd" =: 7200, "ssthresh" =: 7200, "loss_time" =: t 1056.25]
          ["bytes_in_flight" =: 6000, "cwnd" =: 6000, "ssthresh" =: 6000, "loss_time" =: t 1056.25] ]
  , Scenario "640 packets in flight: a threshold of 256, no more" [D1, D2]
      -- slow start doubles the window six times; then 639 in flight, so 319
      -- but for the ceiling, and only 630 is 256 below 886. Ours: 630 to 883
      ([ st | (sent, k, i) <- zip3 (map (\n -> 10 * 2 ^ n - 10) [0 :: Int ..]) (map (\n -> 10 * 2 ^ n) [0 :: Int .. 5]) [0 :: Int ..]
            , let now = 1000 + 50 * fromIntegral i
                  window = 2400 * toInteger k
            , st <- [ at now (Send k 0) [] []
                    , at (now + 50) (Acked [(fromIntegral (sent :: Int), fromIntegral (sent + k - 1))] 0) ["cwnd" =: window] ["cwnd" =: window] ] ]
       ++ [ at 1300 (Send 640 0) ["bytes_in_flight" =: 768000] ["bytes_in_flight" =: 768000]
          , at 1350 (Acked [(886, 886)] 0) ["bytes_in_flight" =: 638 * 1200, "cwnd" =: 384600] ["bytes_in_flight" =: 385 * 1200, "cwnd" =: 384000] ])
  , Scenario "persistent congestion, and the loss time set before it" [D3, D4, D7]
      ([ at 1000 (Send 5 0) [] [], at 1050 (Acked [(0, 4)] 0) ["cwnd" =: 18000] ["cwnd" =: 18000] ]
       ++ [ at now (Send 1 0) [] [] | now <- [1100, 1260, 1420, 1580, 1740] ]
       -- 5 to 9 lost, over 640 ms; the period is 3 (50 + 4 x 18.75 + 25) = 450.
       -- Ours counts 12 after the window's collapse
       ++ [ at 1800 (Send 3 0) ["bytes_in_flight" =: 9600] ["bytes_in_flight" =: 9600]
          , at 1850 (Acked [(12, 12)] 0)
              [ "smoothed_rtt" =: t 333, "rttvar" =: t 166.5, "latest_rtt" =: t 50, none "min_rtt", none "first_rtt_sample", "cwnd" =: 2400
              , "ssthresh" =: 9000, none "recovery_start", "loss_time" =: t 1856.25, "timer" =: t 1856.25, "bytes_in_flight" =: 2400 ]
              [ "smoothed_rtt" =: t 50, "rttvar" =: t 18.75, none "first_rtt_sample", "cwnd" =: 3600, "ssthresh" =: 9000, none "recovery_start"
              , "loss_time" =: t 1856.25, "bytes_in_flight" =: 2400 ]
          -- 9/8 of 333 ms is 374.625, so ngtcp2 loses nothing yet
          , at 1857 Tick ["bytes_in_flight" =: 2400, "loss_time" =: t 2174.625, "timer" =: t 2174.625]
                         ["bytes_in_flight" =: 0, "cwnd" =: 2400, "ssthresh" =: 1800, none "timer", "recovery_start" =: t 1857]
          , at 2180 Tick ["bytes_in_flight" =: 0, "cwnd" =: 2400, "ssthresh" =: 2400, "recovery_start" =: t 2180, none "timer"] [] ])
  , Scenario "losses over the period exactly, from the first sample's time" [D5, D7]
      -- 5 to 8, sent 1050 to 1500; the period is 450 ms, as above
      ([ at 1000 (Send 5 0) [] [], at 1050 (Acked [(0, 4)] 0) ["first_rtt_sample" =: t 1050] ["first_rtt_sample" =: t 1050] ]
       ++ [ at now (Send 1 0) [] [] | now <- [1050, 1200, 1350, 1500] ]
       ++ [ at 1550 (Send 3 0) [] []
          , at 1600 (Acked [(11, 11)] 0)
              ["cwnd" =: 2400, "ssthresh" =: 9000, none "recovery_start", none "first_rtt_sample", "smoothed_rtt" =: t 333, "loss_time" =: t 1606.25]
              ["cwnd" =: 9000, "ssthresh" =: 9000, "recovery_start" =: t 1600, "first_rtt_sample" =: t 1050, "smoothed_rtt" =: t 50, "loss_time" =: t 1606.25] ])
  , Scenario "losses over the period exactly, sent after the first sample" [D5, D7]
      -- 5 to 8, sent 1060 to 1510: enough for ngtcp2, and not by the RFC
      ([ at 1000 (Send 5 0) [] [], at 1050 (Acked [(0, 4)] 0) ["first_rtt_sample" =: t 1050] ["first_rtt_sample" =: t 1050] ]
       ++ [ at now (Send 1 0) [] [] | now <- [1060, 1200, 1350, 1510] ]
       ++ [ at 1550 (Send 3 0) [] []
          , at 1600 (Acked [(11, 11)] 0)
              ["cwnd" =: 2400, "ssthresh" =: 9000, none "recovery_start", none "first_rtt_sample", "smoothed_rtt" =: t 333, "loss_time" =: t 1606.25]
              ["cwnd" =: 9000, "ssthresh" =: 9000, "recovery_start" =: t 1600, "first_rtt_sample" =: t 1050, "smoothed_rtt" =: t 50, "loss_time" =: t 1606.25] ])
  , Scenario "a run of losses, a packet acknowledged, then the newest lost" [D6]
      -- 5 and 6 are 490 ms apart, over the period, but 8 is the newest lost
      -- and 7 is not: a run for the RFC, none for ngtcp2. Ours goes to
      -- 2400 and, its recovery cleared, starts slowly on 7 and 11
      ([ at 1000 (Send 5 0) [] [], at 1050 (Acked [(0, 4)] 0) ["cwnd" =: 18000] ["cwnd" =: 18000] ]
       ++ [ at now (Send 1 0) [] [] | now <- [1060, 1550, 1560, 1570] ]
       ++ [ at 1580 (Send 3 0) [] []
          , at 1630 (Acked [(11, 11), (7, 7)] 0)
              ["cwnd" =: 9000, "recovery_start" =: t 1630, "bytes_in_flight" =: 2400]
              ["cwnd" =: 4800, none "recovery_start", "bytes_in_flight" =: 2400] ])
  , Scenario "a run of losses over two events" [D6, D7]
      -- 5, 6 and 7 at the ACK, over 300 ms; 8 and 9 at the timer: 460 in all
      (single ++
       [ at 1560 (Send 3 0) [] []
       , at 1610 (Acked [(10, 10)] 0) ["cwnd" =: 9000, "bytes_in_flight" =: 2400, "timer" =: t 1616.25] ["cwnd" =: 9000, "bytes_in_flight" =: 2400, "timer" =: t 1616.25]
       , at 1617 Tick ["cwnd" =: 2400, none "recovery_start", "smoothed_rtt" =: t 333, "bytes_in_flight" =: 0]
                      ["cwnd" =: 9000, "recovery_start" =: t 1610, "smoothed_rtt" =: t 50, "bytes_in_flight" =: 0] ])
  , Scenario "the same with four lost at first, of which ngtcp2 keeps three; then an ACK with no loss" [D4]
      -- 5 is forgotten, so the run is from 6: 310 ms
      (single ++
       [ at 1510 (Send 1 0) [] [], at 1560 (Send 3 0) [] []
       , at 1610 (Acked [(11, 11)] 0) ["cwnd" =: 9000, "bytes_in_flight" =: 2400] ["cwnd" =: 9000, "bytes_in_flight" =: 2400]
       , at 1617 Tick ["cwnd" =: 9000, "recovery_start" =: t 1610, "smoothed_rtt" =: t 50, "bytes_in_flight" =: 0]
                      ["cwnd" =: 9000, "recovery_start" =: t 1610, "smoothed_rtt" =: t 50, "bytes_in_flight" =: 0]
       -- the six lost and two more. 12 and 13 were sent under the mark set
       -- at 1560; ours stopped at the window: 160, 157 and 1880 left
       , at 1620 (Send 2 0) ["bytes_in_flight" =: 9600] ["bytes_in_flight" =: 9600]
       , at 1670 (Acked [(12, 13)] 0)
           ["cwnd" =: 9000, "remainder" =: 0, "recovery_start" =: t 1610, "rttvar" =: t 14.0625, "bytes_in_flight" =: 7200, "timer" =: t 1751.25]
           ["cwnd" =: 9317, "remainder" =: 1880, "recovery_start" =: t 1610, "rttvar" =: t 14.0625, "bytes_in_flight" =: 7200, "timer" =: t 1751.25] ])
  , Scenario "nothing more to send in congestion avoidance, over half the window in flight" [D4]
      -- to 1107 as the first of 'alike'. 4 x 1200 is over half of 7200, so
      -- only avoidance sets the mark, and 13 is sent under it: 200, 194,
      -- 190, 185 and 1500 left. Ours has room for three at most: 180 more
      [ at 1000 (Send 5 0) [] []
      , at 1050 (Acked [(1, 2)] 0) [] []
      , at 1057 Tick ["cwnd" =: 7200] ["cwnd" =: 7200]
      , at 1057 (Send 3 0) [] []
      , at 1107 (Acked [(3, 8)] 0) ["cwnd" =: 7200, "bytes_in_flight" =: 0] ["cwnd" =: 7200, "bytes_in_flight" =: 0]
      , at 1107 (Send 4 0) ["bytes_in_flight" =: 4800] ["bytes_in_flight" =: 4800]
      , at 1110 (Send 1 0) ["bytes_in_flight" =: 6000] ["bytes_in_flight" =: 6000]
      , at 1160 (Acked [(9, 13)] 0) ["cwnd" =: 7969, "remainder" =: 1500] ["cwnd" =: 8149, "remainder" =: 7080] ]
  , Scenario "a short packet: nine full ones in flight without it, a threshold of four" [D1, D2]
      -- 300 octets of data make a packet of 332; ngtcp2 halves 12,332
      [ at 1000 (Send 9 300) ["bytes_in_flight" =: 11132] ["bytes_in_flight" =: 11132]
      , at 1050 (Acked [(9, 9)] 0)
          ["bytes_in_flight" =: 3600, "cwnd" =: 6166, "ssthresh" =: 6166, "loss_time" =: t 1056.25]
          ["bytes_in_flight" =: 2400, "cwnd" =: 6000, "ssthresh" =: 6000, "loss_time" =: t 1056.25] ]
  , Scenario "persistent congestion within a recovery period, and a late ACK after it" [D2, D6, D7, D8]
      -- No write leaves the window over half empty, so ngtcp2 sets no mark.
      [ at 1000 (Send 5 0) [] [], at 1050 (Acked [(0, 4)] 0) ["cwnd" =: 18000] ["cwnd" =: 18000]
      , at 1100 (Send 8 0) [] [], at 1270 (Send 1 0) [] [], at 1440 (Send 1 0) [] [], at 1614 (Send 3 0) ["bytes_in_flight" =: 15600] ["bytes_in_flight" =: 15600]
      -- 5 to 14 lost, over 340 ms; of them ngtcp2 keeps its threshold's six, 9 to 14
      , at 1664 (Acked [(17, 17)] 0)
          ["cwnd" =: 9600, "ssthresh" =: 9600, "recovery_start" =: t 1664, "bytes_in_flight" =: 2400, "loss_time" =: t 1670.25]
          ["cwnd" =: 9000, "ssthresh" =: 9000, "recovery_start" =: t 1664, "bytes_in_flight" =: 2400, "loss_time" =: t 1670.25]
      , at 1665 (Send 0 0) ["bytes_in_flight" =: 9600] ["bytes_in_flight" =: 9600]
      -- 5 ms: smoothed 44.375, variation 25.3125, so a period of 511.875; the
      -- run is 9 to 16, 514 ms. 18 and 19 first: 150 of 1,440,000 / 9600, then
      -- 147 of 1,440,000 / 9750 and 6750 left. 16 was sent before the recovery
      -- began, so there is no congestion event to clear that. Ours: 160 of
      -- 1,440,000 / 9000, 157 of 1,440,000 / 9160 and 1880 left
      , at 1670 (Acked [(18, 19)] 0)
          ["cwnd" =: 2400, "remainder" =: 6750, "ssthresh" =: 9600, none "recovery_start", "smoothed_rtt" =: t 333, "bytes_in_flight" =: 4800, "timer" =: t 2689]
          [ "cwnd" =: 9317, "remainder" =: 1880, "ssthresh" =: 9000, "recovery_start" =: t 1664, "smoothed_rtt" =: t 44.375, "rttvar" =: t 25.3125
          , "bytes_in_flight" =: 4800, "timer" =: t 1835.625 ]
      -- 14, remembered as lost: no recovery period now, so slow start
      , at 1671 (Acked [(14, 14)] 0)
          ["cwnd" =: 3600, none "first_rtt_sample", "bytes_in_flight" =: 4800, "timer" =: t 2689]
          ["cwnd" =: 9317, "bytes_in_flight" =: 4800, "timer" =: t 1835.625] ]
  , Scenario "a late ACK a nanosecond before three PTOs from the loss" [D2, D8]
      (twoPtos ++ [ (at 1575 (Acked [(0, 0)] 0) ["pto_count" =: 0, "timer" =: t 1235] ["pto_count" =: 2, "timer" =: t 1760]) { stAt = ms 1575 - 1 } ])
  , Scenario "a late ACK three PTOs after the loss: forgotten" [D2]
      (twoPtos ++ [ at 1575 (Acked [(0, 0)] 0) ["pto_count" =: 2, "timer" =: t 1760] ["pto_count" =: 2, "timer" =: t 1760] ])
  ]
  where
    single = [ at 1000 (Send 5 0) [] [], at 1050 (Acked [(0, 4)] 0) ["cwnd" =: 18000] ["cwnd" =: 18000] ]
             ++ [ at now (Send 1 0) [] [] | now <- [1100, 1250, 1400] ]
    -- 0 and 1 lost at 1050 (ngtcp2: 12000 + 3600, halved); three PTOs are
    -- 3 (50 + 100 + 25) = 525 ms
    twoPtos =
      [ at 1000 (Send 5 0) [] []
      , at 1050 (Acked [(2, 4)] 0) ["cwnd" =: 7800, "bytes_in_flight" =: 0] ["cwnd" =: 6000, "bytes_in_flight" =: 0]
      , at 1060 (Send 0 0) ["timer" =: t 1235] ["timer" =: t 1235]
      , at 1235 Tick ["pto_count" =: 1, "timer" =: t 1410] ["pto_count" =: 1, "timer" =: t 1410]
      , at 1410 Tick ["pto_count" =: 2, "timer" =: t 1760] ["pto_count" =: 2, "timer" =: t 1760] ]

-- | Where the two read the RFC alike: boundaries, met by no departure, so
-- the figures are of both.
alike :: [Scenario]
alike =
  [ Scenario "a loss by time, packets sent as recovery begins, then congestion avoidance" []
      [ both 1000 (Send 5 0) []
      -- half the window was in flight: not application-limited
      , both 1050 (Acked [(1, 2)] 0) ["cwnd" =: 14400, "loss_time" =: t 1056.25, "timer" =: t 1056.25, "bytes_in_flight" =: 3600]
      , both 1057 Tick ["cwnd" =: 7200, "ssthresh" =: 7200, "recovery_start" =: t 1057, "bytes_in_flight" =: 2400, "remainder" =: 0]
      , both 1057 (Send 3 0) ["bytes_in_flight" =: 7200]
      , both 1107 (Acked [(3, 8)] 0) ["cwnd" =: 7200, "remainder" =: 0, "bytes_in_flight" =: 0, "rttvar" =: t 18.75]
      , both 1107 (Send 6 0) ["bytes_in_flight" =: 7200]
      -- 1,440,000 and what was left, over the window: 200, 194, 190, 185, 180, 177
      , both 1157 (Acked [(9, 14)] 0) ["cwnd" =: 8326, "remainder" =: 4707] ]
  , Scenario "a write that leaves half the window in flight sets no mark" []
      [ both 1000 (Send 5 0) [], both 1010 (Send 1 0) []
      , both 1060 (Acked [(0, 5)] 0) ["cwnd" =: 19200, "latest_rtt" =: t 50] ]
  , Scenario "an RTT of half a millisecond: the loss delay and the variation's share of the PTO at 1 ms" []
      [ both 1000 (Send 5 0) []
      , both 1000.5 (Acked [(1, 2)] 0) ["smoothed_rtt" =: t 0.5, "rttvar" =: t 0.25, "loss_time" =: t 1001]
      , both 1001 Tick ["bytes_in_flight" =: 2400, "timer" =: t 1026.5, "cwnd" =: 7200]
      , both 1001 (Send 0 0) ["timer" =: t 1027.5]
      , both 1001.5 (Acked [(3, 5)] 0) ["rttvar" =: t 0.1875, "cwnd" =: 7200, none "timer"]
      , both 1002 (Send 1 0) ["timer" =: t 1028.5] ]
  , Scenario "an ACK delay over max_ack_delay, and one the least RTT leaves no room for" []
      [ both 1000 (Send 5 0) [], both 1050 (Acked [(0, 4)] 0) ["cwnd" =: 18000], both 1050 (Send 8 0) []
      -- 100 ms less 25, not 40
      , both 1150 (Acked [(5, 12)] 40000) ["latest_rtt" =: t 100, "smoothed_rtt" =: t 53.125, "rttvar" =: t 25, "min_rtt" =: t 50, "cwnd" =: 27600]
      , both 1150 (Send 12 0) []
      -- 60 ms, under 50 + 16: all of it
      , both 1210 (Acked [(13, 24)] 16000) ["latest_rtt" =: t 60, "smoothed_rtt" =: t 53.984375, "rttvar" =: t 20.46875, "cwnd" =: 42000] ]
  , Scenario "losses over more than the period, one between them acknowledged: not persistent congestion" []
      ([ both 1000 (Send 5 0) [], both 1010 (Acked [(0, 4)] 0) ["cwnd" =: 18000] ]
       ++ [ both now (Send 1 0) [] | now <- [1020, 1060, 1110, 1160, 1210, 1260] ]
      -- 5, 6, 8 and 9 lost, 190 ms from first to last, all sent after the
      -- sample at 1010; three PTOs are 3 (10 + 15 + 25) = 150
       ++ [ both 1270 (Acked [(10, 10), (7, 7)] 0) ["cwnd" =: 9000, "ssthresh" =: 9000, "recovery_start" =: t 1270, "bytes_in_flight" =: 0
                                                  , "smoothed_rtt" =: t 10, "rttvar" =: t 3.75, "first_rtt_sample" =: t 1010] ])
  , Scenario "no sample: the PTO from the initial RTT, doubled" []
      [ both 1000 (Send 5 0) ["timer" =: t 2024], both 2024 Tick ["pto_count" =: 1, "timer" =: t 3048]
      , both 3048 Tick ["pto_count" =: 2, "timer" =: t 5096] ]
  ]
  where both now a expected = at now a expected expected

-- | A step at a time in milliseconds, what is expected of ngtcp2, and of ours.
at :: Rational -> Act -> Figures -> Figures -> Step
at now = Step (truncate (now * 1000000))

(=:) :: String -> Integer -> (String, Maybe Integer)
n =: v = (n, Just v)
infix 1 =:

none :: String -> (String, Maybe Integer)
none n = (n, Nothing)

-- | Milliseconds, in nanoseconds.
t :: Rational -> Integer
t v = truncate (v * 1000000)

-- | A scenario's steps, printed.
traceScenario :: Set.Set Departure -> Scenario -> IO ()
traceScenario ds (Scenario name _ steps) = do
  putStrLn name
  run putStrLn ds steps >>= putStrLn . maybe "agreed" show

------------------------------------------------------------------------
-- Random schedules

-- | What a schedule does next, resolved against the state it finds.
data Event
  = Queue Int Int           -- ^ as 'Send'
  | Wait Word64             -- ^ so many nanoseconds
  | Acks Pick Word64        -- ^ a microsecond after the event before it, an ACK of these, with this delay in microseconds
  | ToTimer Bool Int        -- ^ on to ngtcp2's timer, or to ours (as their models have them), and so many nanoseconds past it (or short of it)
  deriving (Eq, Show, Read)

-- | Packets of those in flight in ngtcp2, or not.
data Pick
  = Oldest Int Int          -- ^ passing over so many of the oldest, the next so many
  | Upto Int                -- ^ every number up to the so-manyth oldest, whatever became of them
  | Newest [Int]            -- ^ these, counted from the newest
  | Lost [Int] [Int]        -- ^ these of the lost, never acknowledged, counted from the newest; with these in flight
  deriving (Eq, Show, Read)

data Outcome = Outcome
  { oFailure :: Maybe Failure
  , oMet     :: Set.Set Departure   -- ^ the model without it differs at some event from the model with all
  , oPlain   :: Bool                -- ^ no departure met: the two models are one throughout
  , oClasses :: Set.Set String
  }

-- | Half are bulk data with ACKs in order, where the departures are rare.
schedule :: Gen [Event]
schedule = oneof [ calm, wild ]
  where
    -- the first loss halves the window to 6 datagrams, and each later one
    -- comes after so few rounds that it is under 8 again
    calm = do
      rtt <- (* 1000000) <$> elements [2, 20, 50, 130]
      blocks <- vectorOf 6 (choose (3, 4) >>= \n -> (++) <$> calmLoss rtt <*> (concat <$> vectorOf n (calmRound rtt)))
      pure (Queue 7 0 : concat blocks)
    calmRound rtt = frequency
      [ (12, (\w d -> [w, Acks everything d, bulk]) <$> aRound rtt <*> delays)
      , (1, (\w d -> [ToTimer True 0, bulk, w, Acks everything d, bulk]) <$> aRound rtt <*> delays) ]
    -- a packet or two passed over by so few that the timer finds them lost
    calmLoss rtt = do
      (k, n) <- elements [(1, 1), (1, 2), (2, 1)]
      (\w d -> [w, Acks (Oldest k n) d, ToTimer True 0, bulk]) <$> aRound rtt <*> delays
    aRound rtt = Wait . (rtt +) <$> choose (0, rtt `div` 10)
    everything = Oldest 0 1000
    bulk = Queue 60 0
    wild = do
      start <- frequency [ (5, pure []), (1, fromSample) ]
      take 60 . (start ++) . concat <$> vectorOf 40 piece
    piece = frequency
      [ (8, one (Queue <$> elements [0, 0, 1, 2, 3, 5, 8, 20, 60] <*> elements [0, 0, 1, 300, 1000]))
      , (6, one (Wait <$> waits))
      , (8, one (Acks <$> pick <*> delays))
      , (4, one toTimer)
      , (1, probesAlone)
      , (1, silence) ]
    one = fmap (: [])
    waits = oneof [ elements [0, 1, 1000000, 25000000, 50000000], choose (0, 5000000), choose (0, 200000000), choose (0, 2000000000) ]
    delays = frequency [ (3, pure 0), (1, (8 *) <$> choose (0, 6000)) ]
    toTimer = ToTimer <$> elements [True, True, False] <*> frequency [ (4, pure 0), (1, elements [-1, 1]), (1, choose (0, 50000000)) ]
    pick = frequency
      [ (3, Oldest <$> elements [0, 0, 1, 2, 3, 6] <*> elements [1, 1, 2, 3, 10, 100])
      , (2, Upto <$> elements [0, 1, 3, 1000])
      , (3, Newest <$> few)
      , (2, Lost <$> few <*> oneof [ pure [], few ]) ]
    few = resize 4 (listOf1 (frequency [ (3, choose (0, 3)), (1, choose (0, 30)) ]))
    -- two probes with the same data, one of them acknowledged alone
    probesAlone = pure
      [Acks (Upto 1000) 0, Queue 1 0, ToTimer True 0, Queue 0 0, Wait 20000000, Acks (Newest [1]) 0, ToTimer True 0, Queue 0 0]
    -- packets sent at the first sample's time and one and three PTOs on,
    -- lost: persistent congestion's period, or a little over
    fromSample = do
      rtt <- elements [2000000, 50000000, 130000000]
      full <- choose (1, 6)
      pure ([Queue 1 0, Wait rtt, Acks (Upto 1000) 0, Queue full 0] ++ concat (replicate 3 [ToTimer True 0, Queue 0 0]) ++ [Wait rtt, Acks (Newest [0]) 0])
    -- PTO after PTO, then an ACK of the last probe
    silence = do
      n <- choose (2, 4)
      full <- choose (1, 12)
      pure ([Queue full 0] ++ concat (replicate n [ToTimer True 0, Queue 0 0]) ++ [Wait 30000000, Acks (Newest [0]) 0])

shrinkSchedule :: [Event] -> [[Event]]
shrinkSchedule = shrinkList simpler
  where
    simpler e = case e of
      Queue full short -> [ Queue 0 short | full > 0 ] ++ [ Queue 1 short | full > 1 ] ++ [ Queue (full `div` 2) short | full > 3 ] ++ [ Queue full 0 | short > 0 ]
      Wait n -> [ Wait (n `div` 1000000 * 1000000) | n `mod` 1000000 /= 0, n > 1000000 ]
      Acks p d -> [ Acks p 0 | d > 0 ] ++ [ Acks p' d | p' <- picks p ]
      ToTimer theirs past -> [ ToTimer theirs 0 | past /= 0 ] ++ [ ToTimer True past | not theirs ]
    picks p = case p of
      Oldest k n -> [ Oldest 0 n | k > 0 ] ++ [ Oldest k 1 | n > 1 ]
      Upto _ -> []
      Newest is -> [ Newest js | js <- shrinkList (const []) is, not (null js) ]
      Lost is js -> [ Lost is js' | js' <- shrinkList (const []) js ] ++ [ Lost is' js | is' <- shrinkList (const []) is, not (null is') ]

-- | Run a schedule with these departures in the model of ngtcp2.
runSchedule :: (String -> IO ()) -> Set.Set Departure -> [Event] -> IO Outcome
runSchedule say departures events = withSender $ \h -> go h (zip [1 ..] events) (t0ns + ms 1) (world0 departures) Set.empty
  (Outcome Nothing Set.empty True Set.empty)
  where
    go _ [] _ _ _ o = pure o
    go h ((i, e) : es) now w acked o = do
      let now' = timeOf now w e
          chosen w1 = case e of
            Queue full short -> Send full short
            Acks p delay | pns@(_ : _) <- picked acked w1 p -> Acked (ranges pns) delay
            _ -> Tick
      r <- try (event say h i now' chosen w)
      case r of
        Left failure -> pure o { oFailure = Just failure }
        Right (w1, w2, _) -> do
          let full = departingState w2
              between = departingState w1
              met = Set.fromList [ d | ((d, m1), (_, m2)) <- zip (wWithout w1) (wWithout w2), modelState m1 /= between || modelState m2 /= full ]
              here = classes (toInteger now') (wDeparting w) (wDeparting w1) (wDeparting w2) (chosen w1)
              o' = o { oMet = Set.union met (oMet o), oPlain = oPlain o && plainState w1 == between && plainState w2 == full
                     , oClasses = Set.union here (oClasses o) }
              acked' = case chosen w1 of
                Acked rs _ -> foldl' (flip Set.insert) acked (concat [ [lo .. hi] | (lo, hi) <- rs ])
                _ -> acked
          Set.size (oMet o') `seq` oPlain o' `seq` Set.size (oClasses o') `seq` go h es now' w2 acked' o'
    -- never back, nor on to a PTO doubled more than ten times
    timeOf now w e = case e of
      Wait n -> now + n
      -- so never at the instant of a sending: ngtcp2's least sample is 1 ns
      Acks _ _ -> now + 1000
      ToTimer theirs past -> case M.loss_detection_timer (if theirs then wDeparting w else wPlain w) of
        Just (deadline, _) | M.pto_count (wDeparting w) < 10, M.pto_count (wPlain w) < 10 -> max now (fromInteger (deadline + toInteger past))
        _ -> now
      _ -> now
    flying w = map fromInteger (Map.keys (Map.findWithDefault Map.empty M.ApplicationData (M.sent_packets (wDeparting w)))) :: [Word64]
    picked acked w p = Set.toAscList $ Set.fromList $ case p of
      Oldest k n -> take n (drop k (flying w))
      Upto n | next == 0 -> []
             | otherwise -> [0 .. foldr const (next - 1) (drop n (flying w))]
      Newest is -> from (reverse (flying w)) is
      Lost is js -> from (reverse (filter (`Set.notMember` Set.union acked (Set.fromList (flying w))) (takeWhile (< next) [0 ..]))) is
                    ++ from (reverse (flying w)) js
      where next = S.nextPacketNumber (S.spaceIn ApplicationSpace (wSpaces w))
    from xs is = [ x | (k, x) <- zip [0 ..] xs, k `elem` is ]
    -- highest first, and no more than ngtcp2 reads (it takes 33)
    ranges = take 30 . foldl' extend []
    extend ((lo, hi) : rest) pn | pn == hi + 1 = (lo, pn) : rest
    extend rs pn = (pn, pn) : rs

-- | What an event exercised: ngtcp2's model before the timers, after
-- them, and after the act.
classes :: Integer -> M.Model -> M.Model -> M.Model -> Act -> Set.Set String
classes now m0 m1 m2 what = Set.fromList $ concat
  [ case M.loss_detection_timer m0 of
      Just (deadline, mode) | deadline <= now -> case mode of
        M.LossMode _ | count m1 < count m0 -> ["lost on the timer"]
                     | otherwise -> ["a loss timer that lost nothing"]
        M.PtoMode _ -> if M.pto_count m1 >= 2 then ["a second PTO, or later"] else ["a first PTO"]
      _ -> []
  , [ "recovery entered" | started m2 /= started m0, started m2 /= Nothing ]
  , [ "persistent congestion" | M.persistents m2 > M.persistents m0 ]
  , case what of
      Acked rs _ ->
        let gone = Map.elems (packets m1 `Map.difference` packets m2)
            lost = [ p | p <- gone, not (any (\(lo, hi) -> toInteger lo <= M.packet_number p && M.packet_number p <= toInteger hi) rs) ]
            -- persistent congestion has replaced the RTT they were judged by
            byTime p = now - M.time_sent p >= max 1000000 (9 * max (M.latest_rtt m2) (M.smoothed_rtt m2) `div` 8)
            judged = if M.persistents m2 > M.persistents m1 then [] else lost
        in [ "lost by the threshold" | any (not . byTime) judged ]
           ++ [ "lost by time on an ACK" | any byTime judged ]
           ++ (if M.congestion_window m2 <= M.congestion_window m1 then [] else
                 [ if maybe True (M.congestion_window m1 <) (M.ssthresh m1) then "slow start" else "congestion avoidance" ]
                 ++ [ "growth after a recovery" | started m1 /= Nothing ])
      Send _ _ -> [ "a write after a PTO that cancelled the timer" | M.loss_detection_timer m1 /= Nothing, M.loss_detection_timer m2 == Nothing, M.pto_count m1 > 0 ]
      Tick -> []
  ]
  where
    packets = Map.findWithDefault Map.empty M.ApplicationData . M.sent_packets
    count = Map.size . packets
    started = M.congestion_recovery_start_time

-- | A schedule's events, printed.
traceSchedule :: Set.Set Departure -> [Event] -> IO ()
traceSchedule ds events = do
  o <- runSchedule putStrLn ds events
  putStrLn (maybe "agreed" show (oFailure o))
  putStrLn ("departures met: " ++ unwords (map show (Set.toList (oMet o))))
