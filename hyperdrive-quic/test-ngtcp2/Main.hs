-- | Differential tests of hyperdrive-quic's codecs against ngtcp2's
-- (docs/quic-design.md, "The codecs against ngtcp2"): frame payloads,
-- transport parameters and packet headers, well-formed, damaged and
-- random, each decoded by both. Where they disagree, the disagreement
-- must be one of the known differences, each explained in 'Known'.
--
--   scripts/differential-ngtcp2                         the tests
--   NGTCP2_STREAM_SCENARIO='Scenario {...}' scripts/differential-ngtcp2
--       one stream scenario (a survey's example), its steps and verdict
--   NGTCP2_RECOVERY=late scripts/differential-ngtcp2    the loss
--       recovery scenarios with that in their names ('RecoveryDiff'), the
--       state of both after each step
--   NGTCP2_RECOVERY='[Queue 1 0,...]' scripts/differential-ngtcp2
--       the same of a random schedule (a survey's example)
--   NGTCP2_PATHS='[Hear 1 1 1200 [Say],...]' scripts/differential-ngtcp2
--       a schedule of paths (a survey's example, or one of 'PathTests'),
--       what each server does at each step
--   NGTCP2_WITHOUT='D4 D6 P1'    these departures (D) and known
--       differences of paths (P) turned off in the three above and in
--       the survey
--   NGTCP2_SURVEY=100000 scripts/differential-ngtcp2    every kind of
--       disagreement in that many inputs of each codec, with how often
--       and an example, known or not; and in a tenth as many key update
--       scenarios at the connection ('ConnDiff'), stream scenarios
--       ('StreamDiff'), loss recovery schedules ('RecoveryDiff') and
--       three kinds of schedules of paths ('PathDiff')
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM, forM_, replicateM)
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.List (isInfixOf, isPrefixOf, sortOn, tails)
import qualified Data.Map.Strict as M
import Data.Ord (Down(..))
import ConnDiff
import qualified Data.Set as Set
import StreamDiff hiding (Event(..), scenario)
import qualified StreamDiff
import qualified PathDiff
import qualified RecoveryDiff
import Gen
import Hyperdrive.QUIC.Connection.Types (OutDatagram(..), OutPacket(..))
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames)
import Hyperdrive.QUIC.Packet (PacketType(OneRtt))
import Known
import PathTests (pathTests, surveyPaths)
import SendScenario (serverDatagrams)
import Numeric (showHex)
import System.Environment (lookupEnv)
import System.Exit (exitSuccess)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

main :: IO ()
main = do
  survey <- lookupEnv "NGTCP2_SURVEY"
  one <- lookupEnv "NGTCP2_STREAM_SCENARIO"
  case one of
    Just sc -> showStreams (read sc) >> exitSuccess
    Nothing -> pure ()
  without <- maybe [] words <$> lookupEnv "NGTCP2_WITHOUT"
  let departures = RecoveryDiff.allDepartures `Set.difference` Set.fromList [ read w | w@('D' : _) <- without ]
      rows = PathDiff.allRows `Set.difference` Set.fromList [ read w | w@('P' : _) <- without ]
  paths <- lookupEnv "NGTCP2_PATHS"
  case paths of
    Just events -> PathDiff.trace rows (read events) >> exitSuccess
    Nothing -> pure ()
  recovery <- lookupEnv "NGTCP2_RECOVERY"
  case recovery of
    Just events@('[' : _) -> RecoveryDiff.traceSchedule departures (read events) >> exitSuccess
    Just part -> do
      sequence_ [ RecoveryDiff.traceScenario departures sc
                | sc@(RecoveryDiff.Scenario name _ _) <- RecoveryDiff.scenarios ++ RecoveryDiff.alike, part `isInfixOf` name ]
      exitSuccess
    Nothing -> pure ()
  case survey of
    Just n -> do
      surveyOf "frames" (read n) payload compareFrames
      surveyOf "transport parameters" (read n) transportParameters compareTransportParameters
      surveyOf "headers" (read n) header compareHeaders
      surveyConn (read n `div` 10)
      surveyStreams (read n `div` 10)
      surveyRecovery departures (read n `div` 10)
      surveyPaths rows (read n `div` 10)
    Nothing -> defaultMain $ testGroup "hyperdrive-quic against ngtcp2"
      [ testProperty "frame payloads: agreed, or a known difference" (withMaxSuccess 20000 (agrees payload compareFrames))
      , testProperty "transport parameters: agreed, or a known difference"
          (withMaxSuccess 20000 (agrees transportParameters compareTransportParameters))
      , testProperty "disable_active_migration, its zero length in two octets: a known difference"
          (once (case compareTransportParameters (B.pack [0x00, 0x00, 0x0f, 0x00, 0x0c, 0x40, 0x00]) of
            Known _ -> property True
            v -> counterexample (show v) False))
      , testProperty "packet headers: agreed, or a known difference" (withMaxSuccess 20000 (agrees header compareHeaders))
      , testProperty "what our connection core sends: ngtcp2 reads every header and frame as we meant"
          (withMaxSuccess 500 (checkCoverage (forAll serverDatagrams sentAgrees)))
      , testProperty "the comparison sees a difference: a frame ngtcp2 knows and we refuse (DATAGRAM)"
          (once (compareFrames (B.pack [0x30, 0x01]) =/= Agree))
      , testProperty "key update at the connection (part 6): the peer's update taken by both under generation 1"
          (once (ioProperty (plainUpdate <$> runScenario [Send True, Wait 30, Update, Send True, Wait 30, Send True])))
      , testProperty "key update at the connection (part 6): a packet older than the keys ngtcp2 kept: neither takes it"
          (once (ioProperty (olderThanPrevious <$> runScenario
            [ Send False, Send True, Hold, Hold, Wait 30, Send False, Send False, Wait 1, Wait 1, Send True, Wait 1, Update, Send False
            , Send True, Wait 3500, Update, Wait 30, Send True, Wait 1, Wait 400, Update, Wait 30, Send False, Wait 1100, Release ])))
      , testProperty "key update at the connection (part 6): no packet opened in 30 s: both end, silently"
          (once (ioProperty (idleEnds <$> runScenario [Update, Update, Send False, Wait 29999, Send False, Wait 1, Send False])))
      , testGroup "a packet held until after later ones: both take it (docs/quic-design.md, step 5, question 2)"
          [ testProperty name
              (once (ioProperty ((\steps -> counterexample (show steps) (map (\s -> (stPn s, stOurs s, stTheirs s)) steps === [ (n, (Just 0, Taken), (Just 0, Taken)) | n <- [1, 2, 3, 0] ]))
                <$> runScenario [Hold, Send False, Send False, Wait 30, Send withAck, Release])))
          | (name, withAck) <- [("the peer has acknowledged our ACK of them", True), ("it has not", False)] ]
      , testProperty "key update at the connection (part 6): agreed, or a known difference"
          (withMaxSuccess 2000 (forAll ConnDiff.scenario (\es -> ioProperty (connAgrees es <$> runScenario es))))
      , testGroup "streams at the connection (part 3d-ii)" streamTests
      , testGroup "loss recovery and congestion control (step 4, part 4f)" recoveryTests
      , testGroup "paths and resets (step 5, part 5e-ii)" pathTests
      ]

-- | Each scenario with ngtcp2's departures from RFC 9002, and with each
-- departure it is for turned off, when it must fail; those where nothing
-- departs also with none at all.
recoveryTests :: [TestTree]
recoveryTests =
  [ testGroup "where ngtcp2 departs from RFC 9002"
      [ testGroup name
          (testProperty "ngtcp2 as the model with its departures, ours as the RFC's, both as by hand" (once (agreed everything steps))
           : [ testProperty ("not without " ++ show d) (once (ioProperty (apart <$> RecoveryDiff.run quiet (Set.delete d everything) steps))) | d <- ds ])
      | RecoveryDiff.Scenario name ds steps <- RecoveryDiff.scenarios ]
  , testGroup "where they read it alike"
      [ testProperty name (once (agreed everything steps .&&. agreed Set.empty steps)) | RecoveryDiff.Scenario name _ steps <- RecoveryDiff.alike ]
  , testProperty "random schedules: ngtcp2 as the model with its departures, ours as the RFC's"
      (withMaxSuccess 1000 (checkCoverage (forAllShrink RecoveryDiff.schedule RecoveryDiff.shrinkSchedule scheduleAgrees)))
  , testProperty "every departure has a scenario that needs it"
      (once (Set.fromList [ d | RecoveryDiff.Scenario _ ds _ <- RecoveryDiff.scenarios, d <- ds ] === everything))
  ]
  where
    everything = RecoveryDiff.allDepartures
    quiet = const (pure ())
    agreed ds steps = ioProperty ((=== Nothing) <$> RecoveryDiff.run quiet ds steps)
    apart failure = counterexample (show failure) $ case failure of
      Just (RecoveryDiff.TheirsApart _ _) -> True
      _ -> False

-- | The stream differential: scenarios whose verdict is known, then
-- random ones, which must agree or differ in a known way.
streamTests :: [TestTree]
streamTests =
  [ testProperty "a stream ended with a fin, our fin acknowledged: both free it and send MAX_STREAMS 5" (once (freed False))
  , testProperty "the same ended with a reset: both free it and send MAX_STREAMS 5" (once (freed True))
  , testProperty "the fifth bidirectional stream against 4: both close with STREAM_LIMIT_ERROR"
      (once (lastOutcomes (plain [StreamDiff.Send False [Data (PastCount Bidi) Contig 10 NoFin]]) (Closes 0x04 Nothing, Closes 0x04 Nothing)))
  , testProperty "a STREAM frame one octet past the window: both close with FLOW_CONTROL_ERROR"
      (once (lastOutcomes (plain [StreamDiff.Send False [Data (Next Bidi) PastBoth 1 NoFin]]) (Closes 0x03 Nothing, Closes 0x03 Nothing)))
  , testProperty "RESET_STREAM on the server's unidirectional stream: known difference 1"
      (once (verdictIs (plain [StreamDiff.Send False [Reset ServerUni FinalEqual 1]]) (\v -> case v of { StreamKnown ('1' : _) -> True; _ -> False })))
  , testProperty "credit given back: 4 KiB consumed, then 4 to 6 KiB taken by both" (once (agreesTaken creditStream))
  , testProperty "the connection's credit: 16 KiB consumed over four streams, then past 16 KiB taken by both" (once (agreesTaken creditConn))
  , testProperty "the connection's window filled exactly (four streams of 4 KiB): both take the last frame"
      (once (lastOutcomes (plain (fill [0, 1, 2, 3])) (Taken, Taken)))
  , testProperty "credit given back by resets mid-packet is not yet sent: one octet past the old limit, both FLOW_CONTROL_ERROR"
      (once (lastOutcomes resetsThenPast (Closes 0x03 Nothing, Closes 0x03 Nothing)))
  , testProperty "a reset, then data past the window on the same stream in the packet: both FLOW_CONTROL_ERROR (the window first, R6; once known difference 5)"
      (once (lastOutcomes (plain [StreamDiff.Send False [Reset (Next Bidi) FinalEqual 1, Data (Freed 0) PastBoth 1 NoFin]])
                          (Closes 0x03 Nothing, Closes 0x03 Nothing)))
  , testProperty "data past a fin and the connection's window, within the stream's: both FLOW_CONTROL_ERROR (the windows first, R6)"
      (once (lastOutcomes pastFinalAndConn (Closes 0x03 Nothing, Closes 0x03 Nothing)))
  , testProperty "a fin, then a RESET_STREAM at another size past the window: known difference 8"
      (once (verdictIs (plain [StreamDiff.Send False [Data (Next Bidi) Contig 1 FinEnd, Reset (Freed 7) FinalPastWindow 1]])
                       (\v -> case v of { StreamKnown ('8' : _) -> True; _ -> False })))
  , testProperty "STOP_SENDING, then a fin and data past it in one packet: known difference 9"
      (once (verdictIs ((plain [StreamDiff.Send False [Stop (Next Bidi) 9], StreamDiff.Send True [Data (Open 6) Contig 1 FinEnd, Data (EndedStream 1) Contig 1 NoFin]])
                          { scReset = True, scParams = Params 16384 4096 4 2 })
                       (\v -> case v of { StreamKnown ('9' : _) -> True; _ -> False })))
  , testProperty "STOP_SENDING, then the peer's reset, data past it and a stream past the count: known difference 9, ngtcp2 closing at the last"
      (once (verdictIs ((plain [StreamDiff.Send False [Stop (Next Bidi) 1], StreamDiff.Send True [Reset (Open 2) FinalEqual 2, Data (EndedStream 1) Contig 1 NoFin, Data (PastCount Bidi) Contig 1 NoFin]])
                          { scClass = Consumption, scParams = Params 16384 4096 4 2 })
                       (\v -> case v of { StreamKnown ('9' : _) -> True; _ -> False })))
  , testProperty "the same, ngtcp2 closing at a STOP_SENDING on the server's unopened stream: known difference 9"
      (once (verdictIs ((plain [StreamDiff.Send False [Stop (Next Bidi) 1], StreamDiff.Send True [Reset (Open 2) FinalEqual 2, Data (EndedStream 1) Contig 1 NoFin, Stop ServerBidi 6]])
                          { scClass = Consumption, scParams = Params 16384 4096 4 2 })
                       (\v -> case v of { StreamKnown ('9' : _) -> True; _ -> False })))
  , testProperty "a survey's scenario: ngtcp2's known 9 closing at a later frame of its own (2026-12-16)"
      (once (verdictIs (read survey9) (\v -> case v of { StreamKnown ('9' : _) -> True; _ -> False })))
  , testProperty "a survey's scenario: a fin past a final size between the two connection windows, ours FINAL_SIZE_ERROR within its own: known difference 6 (2026-12-16)"
      (once (verdictIs (read survey6) (\v -> case v of { StreamKnown ('6' : _) -> True; _ -> False })))
  , testProperty "a survey's scenario: data past a final size and, by ngtcp2's charge, the connection's window: known difference 4 (2026-12-27)"
      (once (verdictIs (read survey4Odds) (\v -> case v of { StreamKnown ('4' : _) -> True; _ -> False })))
  , testProperty "a survey's scenario: a fin below ngtcp2's charge, then data past the window on the stream ours freed at it: known difference 4 (2026-12-27)"
      (once (verdictIs (read survey4Freed) (\v -> case v of { StreamKnown ('4' : _) -> True; _ -> False })))
  , testProperty "a survey's scenario: data after a reset, on a stream both freed at it, is not of the connection's sum: known difference 4 (2026-12-28)"
      (once (verdictIs (read survey4Ended) (\v -> case v of { StreamKnown ('4' : _) -> True; _ -> False })))
  , testProperty "a survey's scenario: data past a fin on a stream ngtcp2 freed, then MAX_STREAM_DATA on one past its count: known difference 9 (2026-12-27)"
      (once (verdictIs (read survey9Named) (\v -> case v of { StreamKnown ('9' : _) -> True; _ -> False })))
  , testProperty "the same with a STOP_SENDING there"
      (once (verdictIs (read (instead "Stop (Next Bidi) 0" survey9Named)) (\v -> case v of { StreamKnown ('9' : _) -> True; _ -> False })))
  , testProperty "or one for a unidirectional stream of the client's"
      (once (verdictIs (read (instead "Stop (Next Uni) 0" survey9Named)) (\v -> case v of { StreamKnown ('9' : _) -> True; _ -> False })))
  , testProperty "or MAX_STREAM_DATA for one"
      (once (verdictIs (read (instead "RaiseStreamData (Next Uni) True" survey9Named)) (\v -> case v of { StreamKnown ('9' : _) -> True; _ -> False })))
  , testProperty "or data past a reset there, after data past the window on a stream that both freed in the packet (2026-12-28)"
      (once (verdictIs (read survey9Window) (\v -> case v of { StreamKnown ('9' : _) -> True; _ -> False })))
  , testProperty "STREAMS_BLOCKED above, after data past the window on a stream that both freed in the packet: known difference 3"
      (once (verdictIs (plain [StreamDiff.Send True [Data (Next Uni) Contig 400 FinEnd, Data (Freed 1) Between 1000 NoFin, StreamsBlockedEv Bidi Above]])
                       (\v -> case v of { StreamKnown ('3' : _) -> True; _ -> False })))
  , testProperty "a STREAM_DATA_BLOCKED, then a reset below it and data on a unidirectional stream ours freed at the reset: known difference 4"
      (once (verdictIs (plain [StreamDiff.Send True [StreamDataBlockedEv (Next Uni) AtOurs], StreamDiff.Send True [Reset (Open 0) FinalEqual 1, Data (EndedStream 0) Contig 1 NoFin]])
                       (\v -> case v of { StreamKnown ('4' : _) -> True; _ -> False })))
  , testProperty "a STREAM frame past 2^62 - 1 alone in its packet: known difference 2"
      (once (verdictIs (plain [StreamDiff.Send False [RefusedEv StreamPastMax]]) (\v -> case v of { StreamKnown ('2' : _) -> True; _ -> False })))
  , testProperty "a MAX_STREAMS past 2^60 alone in its packet: both FRAME_ENCODING_ERROR"
      (once (lastOutcomes (plain [StreamDiff.Send False [RefusedEv MaxStreamsPastMax]]) (Closes 0x07 Nothing, Closes 0x07 Nothing)))
  , testProperty "DATA_BLOCKED above, after data on a freed stream both ignored: known difference 7"
      (once (verdictIs ignoredThenBlocked (\v -> case v of { StreamKnown ('7' : _) -> True; _ -> False })))
  , testProperty "two resets give ngtcp2 a quarter's credit, not ours a half's: a frame between the windows, known difference 6"
      (once (verdictIs quarterNotHalf (\v -> case v of { StreamKnown ('6' : _) -> True; _ -> False })))
  -- a packet lost by the packet threshold alone (part 4d-v): no 'Wait',
  -- so neither a time threshold nor a PTO
  , testProperty "HANDSHAKE_DONE lost: both send it again"
      (once (lost LosingDone True [] (fillers ++ [StreamDiff.AckAllBut LosingDone []])))
  , testProperty "a reply and its fin lost: both send the octets and the fin again, and free the stream once they are acknowledged"
      (once (lost (LosingStream 0) True [0] (replying 1 ++ fillers ++ [StreamDiff.AckAllBut (LosingStream 0) []])))
  , testProperty "the last packet of a reply of three lost: each sends its own octets again, no others"
      (once (lostWith (\sc -> sc { scReply = 3000 }) (LosingStream 0) False [0] (replying 3 ++ fillers ++ [StreamDiff.AckAllBut (LosingStream 0) []])))
  , testProperty "RESET_STREAM lost: both send it again, and free the stream once it is acknowledged"
      (once (lost (LosingReset 0) True [0]
        ([StreamDiff.Send False [Stop (Next Bidi) 7]] ++ fillers ++ [StreamDiff.AckAllBut (LosingReset 0) [], StreamDiff.Send True [Data (Open 0) Contig 1 FinEnd]])))
  , testProperty "MAX_STREAM_DATA lost: both send it again"
      (once (lost (LosingLimit 0) True [] (consuming 2 ++ fillers ++ [StreamDiff.AckAllBut (LosingLimit 0) []])))
  , testProperty "a MAX_STREAM_DATA lost after a newer one: neither sends it again"
      (once (lostWith id (LosingOldLimit 0) False [] (consuming 4 ++ fillers ++ [StreamDiff.AckAllBut (LosingOldLimit 0) []])))
  , testProperty "MAX_DATA lost: both send it again"
      (once (lostWith (\sc -> sc { scParams = Params 8192 8192 8 2 }) LosingMaxData True [] (consuming 5 ++ fillers ++ [StreamDiff.AckAllBut LosingMaxData []])))
  , testProperty "a MAX_DATA lost after a newer one: neither sends it again"
      (once (lostWith (\sc -> sc { scParams = Params 8192 8192 8 2 }) LosingOldMaxData False [] (consuming 8 ++ fillers ++ [StreamDiff.AckAllBut LosingOldMaxData []])))
  , testProperty "a fin alone lost: both send it again, and free the stream once it is acknowledged"
      (once (lostWith (\sc -> sc { scReply = 0 }) (LosingStream 0) True [0]
        ([StreamDiff.Send False [Data (Next Bidi) Contig 10 FinEnd]] ++ fillers ++ [StreamDiff.AckAllBut (LosingStream 0) []])))
  , testProperty "MAX_STREAM_DATA lost, and a higher one due in the same packet: both send the lost one, then the higher"
      (once lostThenHigher)
  , testProperty "two later packets acknowledged, not three: neither sends again; three: both do"
      (once twoThenThree)
  , testProperty "MAX_STREAMS lost: both send it again"
      (once (lostWith (\sc -> sc { scReply = 0 }) LosingMaxStreams True []
        ([StreamDiff.Send False [Data (Next Bidi) Contig 100 FinEnd], StreamDiff.Send True []] ++ fillers ++ [StreamDiff.AckAllBut LosingMaxStreams []])))
  , testProperty "random scenarios: agreed, or a known difference"
      (withMaxSuccess 2000 (checkCoverage (forAllShrink StreamDiff.scenario shrinkScenario streamAgrees)))
  ]
  where
    plain es = Scenario NoConsumption False 0 defaultParams es
    lost = lostWith id
    -- each server lost a packet of its own with the frame wanted; what
    -- it sends in the same step is what that packet carried and nothing
    -- else (for a superseded limit, less the limits, all
    -- superseded there), and it sends none of that kind
    -- after all is acknowledged, when the streams named are freed. Where
    -- the two lay out their packets and raise their limits alike (ngtcp2
    -- raises one after a quarter of its window, ours after half), the
    -- same frames of that kind from both.
    lostWith f l alike gone es = ioProperty $ do
      let sc = f (Scenario Consumption False 600 (Params 16384 4096 8 2) (es ++ [StreamDiff.Send True [], StreamDiff.Send True []]))
          kind = filter (carriedBy l)
      steps <- runStreams sc
      let (_, after) = break (isLoss . ssEvent) steps
          isLoss e = case e of { StreamDiff.AckAllBut _ _ -> True; _ -> False }
          superseded = case l of { LosingOldLimit _ -> True; LosingOldMaxData -> True; _ -> False }
          side name sent lostOne = conjoin
            [ counterexample (name ++ ": lost, then sent again") $ case after of
                s : _ | Just (_, fs) <- lostOne s ->
                  sortOn show (concatMap (filter owed . snd) (sent s))
                    === sortOn show (filter (\f' -> owed f' && not (superseded && isLimit f')) fs)
                _ -> counterexample "no packet lost" False
            , counterexample (name ++ ": sent once more after the ACK") $
                concatMap (kind . snd) (concatMap sent (drop 1 after)) === [] ]
      pure $ counterexample (unlines (map show steps)) $ conjoin
        [ compareStreams sc steps === StreamAgree
        , side "ours" (fst . ssSent) (fst . ssLost)
        , side "ngtcp2" (snd . ssSent) (snd . ssLost)
        , counterexample "the two lost different frames" $
            not alike .||. map (fmap (kind . snd) . fst . ssLost) (take 1 after) === map (fmap (kind . snd) . snd . ssLost) (take 1 after)
        , counterexample "a stream not freed" $
            conjoin [ property (Set.disjoint (Set.fromList (map (4 *) gone)) held)
                    | s <- lastOf steps, held <- [fst (ssHeld s), snd (ssHeld s)] ] ]
    isLimit f = case f of { MaxData _ -> True; MaxStreamData {} -> True; _ -> False }
    owed f = case f of { Ack {} -> False; Padding _ -> False; _ -> True }
    -- (Fable's review of the build, M1) stream 0's limit lost in the
    -- packet whose data makes the next one due: ours has sent the lost
    -- one again before the application consumes the data
    lostThenHigher = ioProperty $ do
      let sc = Scenario Consumption False 0 (Params 16384 4096 8 2)
                 (consuming 3 ++ fillers ++ [StreamDiff.AckAllBut (LosingLimit 0) [Data (Open 0) Contig 1100 NoFin]])
          limits = concatMap (filter (carriedBy (LosingLimit 0)) . snd)
      steps <- runStreams sc
      pure $ counterexample (unlines (map show steps)) $
        compareStreams sc steps === StreamAgree
        .&&. map (\s -> (limits (fst (ssSent s)), limits (snd (ssSent s)))) (lastOf steps)
          === [([MaxStreamData 0 6296, MaxStreamData 0 8496], [MaxStreamData 0 7396, MaxStreamData 0 8496])]
    -- (M4) HANDSHAKE_DONE in packet 0, then two packets, then a third
    twoThenThree = ioProperty $ do
      let sc = Scenario Consumption False 0 (Params 16384 4096 8 2)
                 (take 2 fillers ++ [StreamDiff.AckAllBut LosingDone []] ++ take 1 fillers ++ [StreamDiff.Send True []])
          dones = length . concatMap (filter (carriedBy LosingDone) . snd)
      steps <- runStreams sc
      pure $ counterexample (unlines (map show steps)) $
        compareStreams sc steps === StreamAgree
        .&&. map (\s -> (dones (fst (ssSent s)), dones (snd (ssSent s)))) steps === [(0, 0), (0, 0), (0, 0), (0, 0), (1, 1)]
    -- each answered with one RESET_STREAM by both, and none freed (the
    -- peer's side is open), so MAX_STREAMS stays
    fillers = replicate 4 (StreamDiff.Send False [Stop (Next Bidi) 7])
    -- stream 0 taken whole and answered, with credit for n KiB
    replying n =
      [ StreamDiff.Send False (Data (Next Bidi) Contig 10 NoFin : replicate n (RaiseData True)) ]
      ++ [ StreamDiff.Send False (replicate n (RaiseStreamData (Open 0) True) ++ [Data (Open 0) Contig 1 FinEnd]) ]
    -- n packets of 1100 octets on stream 0, consumed
    consuming n = StreamDiff.Send False [Data (Next Bidi) Contig 1100 NoFin]
      : replicate (n - 1) (StreamDiff.Send False [Data (Open 0) Contig 1100 NoFin])
    freed rst = ioProperty $ do
      let sc = (plain [StreamDiff.Send False [Data (Next Bidi) Contig 100 FinEnd], StreamDiff.Send True []]) { scReset = rst }
      steps <- runStreams sc
      pure $ counterexample (unlines (map show steps)) $
        compareStreams sc steps === StreamAgree
        .&&. map ssHeld (drop 1 steps) === [(Set.empty, Set.empty)]
        .&&. map ssCounts (drop 1 steps) === [((5, 2), (5, 2))]
    lastOutcomes sc expected = ioProperty $ do
      steps <- runStreams sc
      pure $ counterexample (unlines (map show steps)) $
        map (\s -> (codeOf (ssOurs s), codeOf (ssTheirs s))) (lastOf steps) === [expected]
    verdictIs sc ok = ioProperty $ do
      steps <- runStreams sc
      let v = compareStreams sc steps
      pure (counterexample (show v ++ "\n" ++ unlines (map show steps)) (ok v))
    agreesTaken sc = ioProperty $ do
      steps <- runStreams sc
      pure $ counterexample (unlines (map show steps)) $
        compareStreams sc steps === StreamAgree .&&. map (\s -> (ssOurs s, ssTheirs s)) (lastOf steps) === [(Taken, Taken)]
    lastOf xs = drop (length xs - 1) xs
    -- streams 0, 4, 8, ... each filled to 4096 in packets of 1024: the
    -- kth open stream is the kth stream, as none has ended
    fill ks = concat [ StreamDiff.Send True [Data (Next Bidi) Contig 1024 NoFin]
                       : replicate 3 (StreamDiff.Send True [Data (Open k) Contig 1024 NoFin]) | k <- ks ]
    -- streams 0, 4 and 8 full and stream 12 at 3096 (15,384 of the
    -- connection's 16,384); then in one packet, the resets of 0 and 4
    -- give 8 KiB back (our MAX_DATA raised, not yet sent), stream 12
    -- goes to 4096 (16,384), and one octet on a unidirectional stream
    -- goes past the limit sent, and no stream's (the finding of part
    -- 3d-ii). Each frame names a stream held before the packet, as
    -- 'Open' resolves.
    -- (Fable's review of the fixes, H1: replay E) stream 0 ended and
    -- freed, 1000 octets on it that both ignore, streams 4, 8, 12 full
    -- and 16 at 3000 (15,388 of 16,384); then a frame within the limit
    -- and a DATA_BLOCKED one above ngtcp2's: known 7, not a model that
    -- counted the ignored octets
    ignoredThenBlocked = plain
      ([ StreamDiff.Send True [Data (Next Bidi) Contig 100 FinEnd], StreamDiff.Send True []
       , StreamDiff.Send True [Data (Freed 0) Contig 1000 NoFin] ]
       ++ fill [0, 1, 2]
       ++ [ StreamDiff.Send True [Data (Next Bidi) Contig 1000 NoFin] ]
       ++ replicate 2 (StreamDiff.Send True [Data (Open 3) Contig 1000 NoFin])
       ++ [ StreamDiff.Send True [Data (Open 3) Contig 1 NoFin, DataBlockedEv Above] ])
    -- streams 0, 4 and 8 full, unidirectional stream 2 at 1000, stream
    -- 12 ended by a fin at 1000 (14,288 of the connection's 16,384);
    -- then 2097 octets on 12 past its fin: within its window (3097),
    -- one octet past the connection's (Fable's review of the audit's
    -- fixes: the random scenarios seldom reach both at once)
    pastFinalAndConn = plain
      (fill [0, 1, 2]
       ++ [ StreamDiff.Send True [Data (Next Uni) Contig 1000 NoFin], StreamDiff.Send True [Data (Next Bidi) Contig 1000 FinEnd]
          , StreamDiff.Send False [Data (EndedStream 0) Contig 2097 NoFin] ])
    -- six scenarios surveys found unexplained, kept whole (each was a
    -- matcher's gap, not a difference of ours)
    survey9 = "Scenario {scClass = NoConsumption, scReset = False, scReply = 0, scParams = Params {pMaxData = 30381, pWindow = 5866, pStreamsBidi = 6, pStreamsUni = 2}, scEvents = [Send True [Stop (Open 0) 7],Send True [Data (Open 1) Contig 1000 NoFin],Send False [Reset (Skip Bidi) FinalEqual 7],Send True [],Wait 1,Send False [Data (Next Uni) Contig 1000 FinEnd],Wait 400,Send True [Data (Next Bidi) Contig 100 NoFin,Data (Open 4) Contig 1 NoFin],Send True [RaiseStreams Bidi False],Send False [Reset (Open 0) FinalEqual 2,StreamsBlockedEv Bidi AtOurs,Data (EndedStream 3) Contig 1000 NoFin,Stop ServerBidi 6,Data (Open 0) Contig 400 FinEnd,Data (Next Uni) ConnBetween 2 NoFin,Data (Next Bidi) Contig 1 FinEnd],Send False [],Send True [Data (Next Bidi) Between 1000 FinEnd],Send False [Data ServerUni Contig 10 NoFin,Data (Next Bidi) Contig 2 NoFin,Data (Open 7) Contig 10 NoFin,Data ServerUni Contig 100 FinEnd,Data (Freed 3) AtLower 10 FinEnd,DataBlockedEv Above],Send True [Reset (Next Uni) FinalAbove 5],Send False [Data (Open 4) Contig 10 NoFin],Wait 1100,Send True [],Send True [Data (Open 0) (Inside (-3)) 400 NoFin,Data (Open 1) Contig 100 NoFin],Send False [Data (Open 4) Contig 1000 FinEnd,Data (Next Uni) Contig 1 NoFin,Stop ServerUni 5],Send False [DataBlockedEv AtOurs],Send True [],Send True [DataBlockedEv Above],Send True [RefusedEv MaxStreamsPastMax],Wait 400,Send True [RaiseData False],Send True [DataBlockedEv Below],Send True [Data ServerUni Contig 1000 NoFin],Send True [RefusedEv MaxStreamsPastMax],Send True [Reset (Open 2) FinalEqual 2,Data (Open 4) Contig 1 FinEnd,Data (PastCount Bidi) PastBoth 100 NoFin],Send True [Data ServerUni Contig 10 NoFin],Send True [],Send True [RaiseData True],Send True [DataBlockedEv Below],Send True [DataBlockedEv AtOurs]]}"
    survey6 = "Scenario {scClass = NoConsumption, scReset = False, scReply = 0, scParams = Params {pMaxData = 10902, pWindow = 3998, pStreamsBidi = 4, pStreamsUni = 3}, scEvents = [Wait 1,Send False [Data (Living False 3) Within 1000 NoFin],Send True [Data (Living False 0) Within 1000 FinEnd],Send False [Data (NextWithin Bidi) Within 1000 NoFin],Send False [Data (Living False 1) Within 1000 NoFin],Send True [Data (Living False 5) Within 400 NoFin],Send True [Data (NextWithin Bidi) Within 1000 NoFin],Send True [Data (NextWithin Bidi) Within 1000 NoFin],Send True [Data (Living False 3) Within 100 NoFin],Send True [Data (NextWithin Bidi) Within 100 NoFin,Data (NextWithin Bidi) Within 100 NoFin,Data (Living False 1) Within 100 NoFin,Data (Living False 7) Within 400 NoFin,Data (Living False 3) Within 1000 NoFin],Send True [Reset (Living False 6) FinalEqual 0],Send True [Data (Living False 7) Within 1000 NoFin,Data (Living False 1) Within 1000 NoFin,Data (Living False 4) Within 1000 NoFin,RaiseData False,Data (Living False 7) Within 1000 NoFin,Data (Living False 4) Within 1000 NoFin,Reset (Living False 7) FinalEqual 3,Stop (Living True 4) 5],Send True [],Send True [Data (Living False 7) Within 1000 NoFin],Send True [Data (Living False 1) Within 100 NoFin,Data (Living False 0) Within 100 NoFin,RaiseData False,Data (Living False 4) Within 1000 FinEnd,Data (Living False 3) Within 100 NoFin,Data (Living False 1) Within 400 NoFin,Data (NextWithin Uni) Within 1000 NoFin,Data (NextWithin Bidi) Within 100 NoFin],Send True [Data (Living False 3) Within 100 NoFin,Data (NextWithin Uni) Within 100 NoFin,Data (Living False 3) Within 400 NoFin,Reset (Living False 1) FinalEqual 5,Data (Living False 3) Within 1000 NoFin,Data (NextWithin Uni) Within 1000 NoFin,Data (Living False 6) Within 100 NoFin,Data (Living False 3) Within 1000 NoFin],Send True [Data (Living False 6) Within 1000 NoFin],Send True [Data (Living False 0) Within 100 NoFin],Send True [Data (NextWithin Bidi) Within 1000 NoFin,Data (NextWithin Uni) Within 1000 NoFin,Data (NextWithin Bidi) Within 100 FinEnd,Data (Living False 1) Within 1000 NoFin,Stop (Living True 6) 3,Data (Living False 0) Within 100 NoFin],Wait 1100,Send False [Data (EndedStream 2) (Inside (-17)) 1 FinChange]]}"
    survey4Odds = "Scenario {scClass = NoConsumption, scReset = True, scReply = 0, scParams = Params {pMaxData = 6699, pWindow = 6251, pStreamsBidi = 3, pStreamsUni = 2}, scEvents = [Send True [],Send True [Data (Next Bidi) Contig 100 FinEnd,StreamDataBlockedEv (Next Bidi) Below,Stop (Open 0) 4,Data (Freed 3) Contig 1000 NoFin],Send False [Data ServerUni Contig 1 NoFin],Send False [DataBlockedEv Above],Send True [Data (Skip Bidi) Contig 1000 NoFin,Data (Next Uni) Between 100 NoFin,Data (Next Uni) AtLower 1 FinEnd,Data (Open 1) Contig 400 FinEnd,Data (Next Bidi) Contig 2 FinEnd,Reset (Next Bidi) FinalPastWindow 6,Data (Open 4) AtLower 400 FinEnd,Data (Open 6) Contig 10 FinChange],Send True [Data (PastCount Uni) PastBoth 1 FinEnd]]}"
    survey4Freed = "Scenario {scClass = Consumption, scReset = False, scReply = 0, scParams = Params {pMaxData = 9734, pWindow = 2455, pStreamsBidi = 4, pStreamsUni = 2}, scEvents = [Send True [Data (Freed 6) Contig 400 NoFin],Send True [Data (Open 7) Contig 400 NoFin],Send True [],Send True [StreamsBlockedEv Bidi AtTheirs],Send True [Stop (Next Bidi) 2],Send True [StreamDataBlockedEv (Next Uni) AtTheirs],Send True [Data (Open 1) ConnBetween 1 FinChange,Stop (Open 2) 4,Data (EndedStream 5) PastBoth 1000 FinEnd,Data (Freed 3) Contig 2 NoFin,RaiseStreamData (Next Bidi) False,Data (Freed 1) Contig 2 FinEnd],Send True [Stop (Next Bidi) 2],Send True [DataBlockedEv Below]]}"
    survey4Ended = "Scenario {scClass = Consumption, scReset = False, scReply = 0, scParams = Params {pMaxData = 5212, pWindow = 5545, pStreamsBidi = 5, pStreamsUni = 2}, scEvents = [Send True [Stop (Skip Bidi) 0],Wait 1,Send True [Stop (Next Bidi) 0],Send True [],Send True [Data (Open 3) Contig 1000 NoFin],Send True [DataBlockedEv Below],Send True [RaiseStreams Bidi False,Reset (Next Uni) FinalEqual 4,Data (Next Bidi) Contig 1 FinEnd,Stop (Open 5) 9,Data (Freed 4) AtLower 100 NoFin],Send True [StreamDataBlockedEv (Open 5) AtTheirs],Send True [Data ServerUni AtLower 1 FinEnd],Send True [DataBlockedEv Below,Data (Skip Bidi) AtLower 1000 NoFin,Reset ServerBidi FinalEqual 9,Data ServerBidi Contig 1000 FinChange,Reset (Open 1) FinalEqual 0,DataBlockedEv AtTheirs],Send True [Data (Next Bidi) Contig 1000 NoFin],Send True [RefusedEv StreamPastMax],Send True [RefusedEv MaxStreamsPastMax],Send True [Data (Next Bidi) Contig 1000 FinEnd],Send True [Stop (Skip Uni) 1,Data (EndedStream 3) Contig 400 FinEnd,StreamDataBlockedEv (Open 3) AtOurs,Reset (Next Bidi) FinalPastWindow 0,Reset (Open 3) FinalAbove 6,Data (Open 3) Contig 100 FinEnd,Stop (PastCount Uni) 5],Send False [Data (Open 1) Contig 1000 NoFin],Send True [Data (EndedStream 1) (Inside 10) 1 FinEnd],Send True [Data (EndedStream 6) ConnBetween 2 NoFin],Send True [Reset (EndedStream 7) FinalBelow 9],Send True [Reset ServerBidi FinalEqual 0],Send True [RefusedEv StreamPastMax],Send False [Data (PastCount Bidi) Contig 100 NoFin,Data (Open 3) (Inside 19) 2 NoFin,Data (Freed 4) (Inside (-14)) 1 FinChange,Reset (PastCount Bidi) FinalEqual 6],Send True [Data (Freed 2) Contig 10 NoFin],Send True [Reset (Next Uni) FinalBelow 5],Send False [Data (Next Uni) Contig 10 FinEnd],Send True [Stop (Next Uni) 5],Send True [Reset (Open 0) FinalEqual 9],Wait 400,Send True [RaiseStreams Bidi False],Wait 30,Send True [RefusedEv MaxStreamsPastMax],Send False [StreamsBlockedEv Bidi AtOurs],Send True [Data (Open 1) Contig 2 FinEnd],Wait 1100,Send True [StreamDataBlockedEv (Open 4) Above],Wait 1100,Send True [Data (Open 3) PastBoth 100 NoFin],Send True [Data (Open 3) Contig 10 NoFin]]}"
    instead event s = case breakOn "RaiseStreamData (Next Bidi) True" s of
      (a, b) -> a ++ event ++ drop (length ("RaiseStreamData (Next Bidi) True" :: String)) b
    breakOn w s = case [ n | (n, t) <- zip [0 ..] (tails s), w `isPrefixOf` t ] of { n : _ -> splitAt n s; [] -> (s, "") }
    survey9Window = "Scenario {scClass = NoConsumption, scReset = True, scReply = 0, scParams = Params {pMaxData = 16384, pWindow = 4096, pStreamsBidi = 4, pStreamsUni = 2}, scEvents = [Send True [DataBlockedEv AtTheirs],Send True [Stop (Skip Bidi) 8],Send False [Data (Next Bidi) Contig 1000 NoFin],Send True [Reset (Next Uni) FinalEqual 5,Data (Freed 6) Between 1 NoFin,Reset (Open 6) FinalEqual 3,Data (EndedStream 2) (Inside 24) 1 NoFin,Data (Next Bidi) (Inside 19) 100 FinEnd,DataBlockedEv AtOurs,Data (Open 3) Between 400 NoFin,Data (Open 1) Contig 100 FinEnd],Send True [RefusedEv StreamPastMax],Send True [Reset (Open 7) FinalEqual 9],Send True [Data (Open 4) ConnBetween 10 NoFin],Send True [RefusedEv MaxStreamsPastMax],Send True [Data (Open 0) PastBoth 10 FinEnd,Data (PastCount Bidi) Contig 400 NoFin,DataBlockedEv Above,StreamsBlockedEv Bidi AtTheirs]]}"
    survey9Named = "Scenario {scClass = NoConsumption, scReset = False, scReply = 0, scParams = Params {pMaxData = 21088, pWindow = 1497, pStreamsBidi = 5, pStreamsUni = 2}, scEvents = [Send True [Data (Next Bidi) Contig 10 NoFin],Send True [RaiseData True],Wait 1,Send False [Stop (Open 0) 5],Send True [Data (Freed 5) Contig 1000 NoFin],Send True [],Send False [Data (Open 6) Contig 400 FinEnd,Data (Skip Bidi) Contig 1 NoFin,Data (EndedStream 3) Contig 400 NoFin,Data (Open 2) ConnBetween 400 NoFin,RaiseStreamData (Next Bidi) True],Send True [Stop (EndedStream 1) 0],Send False [Stop (Skip Bidi) 5,Data (Open 3) ConnBetween 100 FinChange,StreamDataBlockedEv (Next Bidi) Above,Data (Freed 3) (Inside (-17)) 2 NoFin,RaiseData False],Send True [DataBlockedEv Above,StreamDataBlockedEv (Skip Bidi) AtTheirs,Data (Open 5) PastBoth 1000 FinEnd,Data ServerUni PastBoth 1 FinEnd,Data (Next Bidi) Between 100 NoFin,Stop (Open 2) 5,Data (Next Bidi) Contig 100 NoFin,Data (PastCount Bidi) AtLower 2 NoFin],Send True [Data (Open 2) Contig 100 FinEnd],Send True [Stop (Next Bidi) 8],Send True [Data (Next Uni) PastBoth 1 NoFin],Send False [Data (Open 5) Contig 1000 NoFin],Send True [Data (Open 0) AtLower 2 NoFin],Send True [Stop (Open 6) 5],Send True [Data (EndedStream 2) Contig 400 NoFin,StreamDataBlockedEv ServerBidi AtTheirs],Send True [Data (EndedStream 0) Contig 10 NoFin],Send False [Data (PastCount Bidi) Contig 100 FinEnd],Send True [RaiseStreams Bidi True],Send True [Data (Next Bidi) Contig 1 NoFin],Send True [Data (PastCount Bidi) AtLower 1 NoFin],Send False [Data (Open 0) (Inside (-4)) 2 NoFin],Send True [StreamDataBlockedEv (Next Uni) Above],Send True [RaiseStreamData (Open 2) False],Send True [Data ServerBidi Contig 1000 FinEnd],Send True [Data (EndedStream 4) AtLower 400 FinEnd],Send True [RefusedEv MaxStreamsPastMax],Send True [Reset (PastCount Bidi) FinalEqual 5],Send True [RaiseStreamData (PastCount Bidi) False],Send False [Data (Next Bidi) ConnBetween 2 FinEnd,Data (Open 4) AtLower 10 NoFin,Data (Open 6) Between 1000 NoFin,Data (Skip Uni) Contig 1 NoFin,Reset (Open 3) FinalPastWindow 0,Data (Next Bidi) AtLower 100 NoFin,Data (Next Uni) AtLower 400 NoFin],Send True [RefusedEv StreamPastMax],Send True [Data (Next Bidi) AtLower 1 NoFin]]}"
    -- (L2: replay B) stream 0 filled and reset at 4096, stream 4 reset
    -- at 1000: 5,096 given back, past a quarter of 16,384 (ngtcp2 sends
    -- MAX_DATA 21,480) and under half (ours stays at 16,384); streams 8,
    -- 12, 16 fill the connection to 16,384 and one octet more
    quarterNotHalf = plain
      (fill [0]
       ++ [ StreamDiff.Send True [Reset (Open 0) FinalEqual 1], StreamDiff.Send True [Data (Next Bidi) Contig 1000 NoFin]
          , StreamDiff.Send True [Reset (Open 0) FinalEqual 2] ]
       ++ fill [0, 1]
       ++ [ StreamDiff.Send True [Data (Next Bidi) Contig 1024 NoFin] ]
       ++ replicate 2 (StreamDiff.Send True [Data (Open 2) Contig 1024 NoFin])
       ++ [ StreamDiff.Send True [Data (Open 2) Contig 24 NoFin], StreamDiff.Send True [Data (Open 2) Contig 1 NoFin] ])
    resetsThenPast = plain (fill [0, 1, 2]
      ++ [ StreamDiff.Send True [Data (Next Bidi) Contig 1024 NoFin] ]
      ++ replicate 2 (StreamDiff.Send True [Data (Open 3) Contig 1024 NoFin])
      ++ [ StreamDiff.Send True [Data (Open 3) Contig 24 NoFin]
         , StreamDiff.Send True [ Reset (Open 0) FinalEqual 1, Reset (Open 0) FinalEqual 2, Data (Open 3) Contig 1000 NoFin
                                , Data (Next Uni) Contig 1 NoFin ] ])
    -- 4096 octets on stream 0 consumed, then 2048 more: past the initial
    -- window, within both raised limits
    creditStream = Scenario Consumption False 0 defaultParams
      ([StreamDiff.Send True [Data (Next Bidi) Contig 1024 NoFin]] ++ replicate 3 (StreamDiff.Send True [Data (Open 0) Contig 1024 NoFin])
       ++ [StreamDiff.Send True [Data (Open 0) Contig 1000 NoFin], StreamDiff.Send True [Data (Open 0) Contig 1000 NoFin]])
    -- each of the four streams filled to its window (16 KiB, the
    -- connection's), all consumed, then 1000 more on the first
    creditConn = Scenario Consumption False 0 defaultParams
      ([ StreamDiff.Send True [Data (Next Bidi) Contig 1024 NoFin] | _ <- [1 :: Int, 2, 3, 4] ]
       ++ concat [ replicate 3 (StreamDiff.Send True [Data (Open i) Contig 1024 NoFin]) | i <- [0, 1, 2, 3] ]
       ++ [StreamDiff.Send True [Data (Open 0) Contig 1000 NoFin]])

-- | Agreed, or a known difference; and over the scenarios, each side's
-- credit and the streams' lives exercised, at about half the rates the
-- suite shows (after Fable's review of the build, M2) (Fable's review of the plan, M3: a core that
-- never raises credit would pass the comparison, not these).
streamAgrees :: Scenario -> Property
streamAgrees sc = ioProperty $ do
  steps <- runStreams sc
  let v = compareStreams sc steps
      ex = StreamDiff.exercised sc steps
      saw c = c `elem` ex
  pure $ tabulate "exercised" ex
    $ cover 35 (saw "a stream freed by both") "a stream freed by both"
    $ cover 35 (saw "MAX_STREAMS raised") "MAX_STREAMS raised"
    $ cover 15 (saw "MAX_STREAM_DATA sent by ours") "MAX_STREAM_DATA sent by ours"
    $ cover 17 (saw "MAX_STREAM_DATA sent by ngtcp2") "MAX_STREAM_DATA sent by ngtcp2"
    $ cover 23 (saw "MAX_DATA sent by ours") "MAX_DATA sent by ours"
    $ cover 30 (saw "MAX_DATA sent by ngtcp2") "MAX_DATA sent by ngtcp2"
    $ cover 12 (saw "a frame past an initial window taken by both") "a frame past an initial window taken by both"
    $ cover 30 (saw "a RESET_STREAM from the peer") "a RESET_STREAM from the peer"
    $ cover 30 (saw "a STOP_SENDING from the peer") "a STOP_SENDING from the peer"
    -- the final-size rules, compared (Fable's audit of part 3d, M2)
    $ cover 2 (saw "closed 6") "closed FINAL_SIZE_ERROR"
    -- and with ngtcp2 closing alike (Fable's review of the audit's fixes, L1)
    $ cover 2 (saw "both closed FINAL_SIZE_ERROR") "both closed FINAL_SIZE_ERROR"
    $ case v of
        -- the scenario itself, to replay with NGTCP2_STREAM_SCENARIO
        StreamUnexplained k -> counterexample (k ++ "\n" ++ show sc ++ "\n" ++ unlines (map show steps)) False
        _ -> property True

scheduleAgrees :: [RecoveryDiff.Event] -> Property
scheduleAgrees events = ioProperty $ do
  o <- RecoveryDiff.runSchedule (const (pure ())) RecoveryDiff.allDepartures events
  let covered name = cover 1 (name `Set.member` RecoveryDiff.oClasses o) name
  pure $ cover 10 (RecoveryDiff.oPlain o) "no departure met"
    $ (\p -> foldr (\d -> cover 1 (d `Set.member` RecoveryDiff.oMet o) ("met " ++ show d)) p (Set.toList RecoveryDiff.allDepartures))
    $ (\p -> foldr covered p
         [ "slow start", "congestion avoidance", "recovery entered", "growth after a recovery", "lost by the threshold", "lost by time on an ACK"
         , "lost on the timer", "a loss timer that lost nothing", "a first PTO", "a second PTO, or later", "a write after a PTO that cancelled the timer"
         , "persistent congestion" ])
    $ RecoveryDiff.oFailure o === Nothing

surveyRecovery :: Set.Set RecoveryDiff.Departure -> Int -> IO ()
surveyRecovery departures n = do
  results <- forM [1 .. n] $ \_ -> do
    events <- generate RecoveryDiff.schedule
    o <- RecoveryDiff.runSchedule (const (pure ())) departures events
    let ex = [ "no departure met" | RecoveryDiff.oPlain o ] ++ map (("met " ++) . show) (Set.toList (RecoveryDiff.oMet o)) ++ Set.toList (RecoveryDiff.oClasses o)
        named which fs = which ++ ": " ++ unwords (map (takeWhile (/= ':')) fs)
        key = (\failure -> case failure of
          RecoveryDiff.TheirsApart _ fs -> named "ngtcp2 and its model" fs
          RecoveryDiff.OursApart _ fs -> named "OURS and the RFC's model" fs
          other -> show other) <$> RecoveryDiff.oFailure o
    _ <- evaluate (length (show key) + length (concat ex))
    pure (events, key, ex)
  -- the shortest example of each kind
  let shorter (a, e) (b, f) = (a + b, if length e < length f then e else f)
      tally = M.fromListWith shorter [ (k, (1 :: Int, events)) | (events, Just k, _) <- results ]
      tallied = M.fromListWith (+) [ (c, 1 :: Int) | (_, _, cs) <- results, c <- cs ]
  putStrLn ("loss recovery: " ++ show n ++ " schedules, " ++ show (sum (map fst (M.elems tally))) ++ " disagreements")
  forM_ (sortOn (Down . fst . snd) (M.toList tally)) $ \(k, (count, example)) ->
    putStrLn ("  " ++ show count ++ "  " ++ k ++ "\n      e.g. " ++ show example)
  putStrLn "  exercised (schedules):"
  forM_ (M.toList tallied) $ \(c, count) -> putStrLn ("    " ++ show count ++ "  " ++ c)

-- | One stream scenario's steps and verdict, for a survey's example.
showStreams :: Scenario -> IO ()
showStreams sc = do
  steps <- runStreams sc
  mapM_ print steps
  print (compareStreams sc steps)

surveyStreams :: Int -> IO ()
surveyStreams n = do
  scs <- generate (replicateM n StreamDiff.scenario)
  -- each scenario's verdict and classes forced as it runs, so its steps
  -- are not kept (Fable's review of the build, L3)
  results <- forM scs $ \sc -> do
    st <- runStreams sc
    let v = compareStreams sc st
        ex = StreamDiff.exercised sc st
    _ <- evaluate (length (show v) + length (concat ex))
    pure (sc, v, ex)
  let tally = M.fromListWith (\(a, _) (b, e) -> (a + b, e))
        [ (k, (1 :: Int, sc)) | (sc, v, _) <- results, Just k <- [key v] ]
      key v = case v of
        StreamAgree -> Nothing
        StreamKnown k -> Just ("known: " ++ k)
        StreamUnexplained k -> Just ("UNEXPLAINED: " ++ map (\c -> if c `elem` ['0' .. '9'] then '#' else c) (take 160 k))
      tallied = M.fromListWith (+) [ (c, 1 :: Int) | (_, _, cs) <- results, c <- cs ]
  putStrLn ("streams at the connection: " ++ show n ++ " scenarios, " ++ show (sum (map fst (M.elems tally))) ++ " disagreements")
  forM_ (sortOn (Down . fst . snd) (M.toList tally)) $ \(k, (count, example)) ->
    putStrLn ("  " ++ show count ++ "  " ++ k ++ "\n      e.g. " ++ show example)
  putStrLn "  exercised (scenarios):"
  forM_ (M.toList tallied) $ \(c, count) -> putStrLn ("    " ++ show count ++ "  " ++ c)

-- | Both take every packet, the last two under generation 1.
plainUpdate :: [Step] -> Property
plainUpdate steps = counterexample (show steps) $
  map (\s -> (stOurs s, stTheirs s)) steps
    === [ ((Just 0, Taken), (Just 0, Taken)), ((Just 1, Taken), (Just 1, Taken)), ((Just 1, Taken), (Just 1, Taken)) ]

-- | Packet 2, of generation 0, comes after the third update, which the
-- peer's packets have not confirmed to ngtcp2: it tries generation 2's
-- keys, and ours are gone (a survey found it, unexplained by a gap in
-- the matcher).
olderThanPrevious :: [Step] -> Property
olderThanPrevious steps = counterexample (show steps) $ conjoin
  [ [ (stPn s, stGen s, stCurrent s, stOurs s, stTheirs s) | s <- take 1 (reverse steps) ]
      === [(2, 0, 3, (Nothing, NotTaken), (Just 2, NotTaken))]
  , case compareScenario steps of
      ConnKnown _ -> property True
      v -> counterexample (show v) False ]

-- | Two updates at once leave ngtcp2 and us no key to open a packet with.
idleEnds :: [Step] -> Property
idleEnds steps = counterexample (show steps) $
  ([ (stOurs s, stTheirs s) | s <- steps ], compareScenario steps) === (replicate 2 ((Just 0, NotTaken), (Just 0, NotTaken)), ConnAgree)

connAgrees :: [Event] -> [Step] -> Property
connAgrees es steps = counterexample (show es) $ case compareScenario steps of
  ConnUnexplained k -> counterexample k False
  _ -> property True

surveyConn :: Int -> IO ()
surveyConn n = do
  scenarios <- generate (replicateM n scenario)
  results <- mapM (\es -> (\st -> (es, compareScenario st)) <$> runScenario es) scenarios
  let tally = M.fromListWith (\(a, _) (b, e) -> (a + b, e))
        [ (k, (1 :: Int, es)) | (es, v) <- results, Just k <- [key v] ]
      key v = case v of
        ConnAgree -> Nothing
        ConnKnown k -> Just ("known: " ++ k)
        ConnUnexplained k -> Just ("UNEXPLAINED: " ++ map (\c -> if c `elem` ['0' .. '9'] then '#' else c) k)
  putStrLn ("key update at the connection: " ++ show n ++ " scenarios, " ++ show (sum (map fst (M.elems tally))) ++ " disagreements")
  forM_ (sortOn (Down . fst . snd) (M.toList tally)) $ \(k, (count, example)) ->
    putStrLn ("  " ++ show count ++ "  " ++ k ++ "\n      e.g. " ++ show example)

-- | Every packet of the datagrams, as sealing would lay it out (a
-- stand-in tag after the payload): its header and its frames must read
-- the same in ngtcp2 as in our decoders, with no known difference.
-- Every stream and flow-control frame we build among them (part 3d-ii).
sentAgrees :: [OutDatagram] -> Property
sentAgrees ds =
  let kinds = streamKinds ds
      covered = foldr (.) id [ cover 1 (k `elem` kinds) k | k <- allKinds ]
      allKinds = [ "STREAM", "STREAM, a fin alone", "RESET_STREAM", "STOP_SENDING", "MAX_STREAM_DATA", "MAX_DATA"
                 , "MAX_STREAMS", "DATA_BLOCKED", "STREAM_DATA_BLOCKED", "STREAMS_BLOCKED" ]
  in tabulate "stream frames sent" kinds $ covered $ conjoin
  [ counterexample (hex bytes) (compareHeaders bytes === Agree .&&. compareFrames (outPayload p) === Agree)
  | OutDatagram ps <- ds, p <- ps
  , let bytes = outHeader p <> outPayload p <> B.replicate 16 0 ]

-- | The stream and flow-control frames among what our core sent.
streamKinds :: [OutDatagram] -> [String]
streamKinds ds = Set.toList $ Set.fromList
  [ k | OutDatagram ps <- ds, p <- ps, Right fs <- [decodeFrames OneRtt (outPayload p)], f <- fs, Just k <- [kindOf f] ]
  where
    kindOf f = case f of
      Stream _ _ d fin -> Just (if B.null d && fin then "STREAM, a fin alone" else "STREAM")
      ResetStream {} -> Just "RESET_STREAM"
      StopSending {} -> Just "STOP_SENDING"
      MaxStreamData {} -> Just "MAX_STREAM_DATA"
      MaxData _ -> Just "MAX_DATA"
      MaxStreams {} -> Just "MAX_STREAMS"
      DataBlocked _ -> Just "DATA_BLOCKED"
      StreamDataBlocked {} -> Just "STREAM_DATA_BLOCKED"
      StreamsBlocked {} -> Just "STREAMS_BLOCKED"
      _ -> Nothing

agrees :: Gen ByteString -> (ByteString -> Verdict) -> Property
agrees gen cmp = forAllShow gen hex $ \bs -> case cmp bs of
  Agree -> property True
  Known _ -> property True
  Unexplained k -> counterexample k False

surveyOf :: String -> Int -> Gen ByteString -> (ByteString -> Verdict) -> IO ()
surveyOf name n gen cmp = do
  inputs <- generate (replicateM n (resize 30 gen))
  let tally = M.fromListWith (\(a, _) (b, e) -> (a + b, e))
        [ (k, (1 :: Int, bs)) | bs <- inputs, Just k <- [key (cmp bs)] ]
      key v = case v of
        Agree -> Nothing
        Known k -> Just ("known: " ++ k)
        Unexplained k -> Just ("UNEXPLAINED: " ++ k)
  putStrLn (name ++ ": " ++ show n ++ " inputs, " ++ show (sum (map fst (M.elems tally))) ++ " disagreements")
  forM_ (sortOn (Down . fst . snd) (M.toList tally)) $ \(k, (count, example)) ->
    putStrLn ("  " ++ show count ++ "  " ++ k ++ "\n      e.g. " ++ hex example)

hex :: ByteString -> String
hex = concatMap (\w -> (if w < 16 then "0" else "") ++ showHex w "") . B.unpack
