{-# LANGUAGE OverloadedStrings, PatternSynonyms #-}
module ConnectionTests (connectionTests) where

import Control.Exception (evaluate)
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Hyperdrive.HTTP2.Connection
import Hyperdrive.HTTP2.Frame
import Hyperdrive.Semantics.Target (TargetContext(..))
import Hyperdrive.Semantics.URI (pattern HTTP)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)
import Thunks (thunkPathsForcing)

connectionTests :: TestTree
connectionTests = testGroup "The connection core: prefaces, SETTINGS, PING (C1, C10, C11)"
  [ testProperty "the server's preface: SETTINGS, then the connection window raised" prop_serverPreface
  , testProperty "the client's preface and SETTINGS, in any pieces, are acknowledged" prop_clientPreface
  , testProperty "the outputs do not depend on how the input is split" prop_split
  , testProperty "connection errors, by example" prop_errors
  , testProperty "the nuisance budget, at its boundary and refilled" prop_budget
  , testProperty "the defaults are the design's (coverage audit)" (once prop_defaults)
  , testProperty "timers" prop_timers
  , testProperty "output not yet written is capped (C5)" prop_unsent
  , testProperty "control frames handed to the driver are not held by their ends (space-leak review L-10)" (once prop_controlEndsForced)
  , testProperty "input an octet at a time gives the same outputs" prop_drip
  ]

-- run the inputs at the given times, from a new connection at time 0
run :: [(Time, Input)] -> (Conn, [Output])
run = runWith defaultConfig

runWith :: Config -> [(Time, Input)] -> (Conn, [Output])
runWith config = foldl go (newConn config 0)
  where go (c, outs) (t, i) = let (c', outs') = step t i c in (c', outs ++ outs')

-- every frame the server sent, and whether it closed
frames :: [Output] -> ([Frame], Bool)
frames outs = (parseAll (B.concat (concat [bs | Send bs <- outs])), any isClose outs)
  where
    isClose Close = True
    isClose _ = False
    parseAll b
      | B.null b = []
      | otherwise = case parseFrame 0xFFFFFF b of
          Parsed f n -> f : parseAll (B.drop n b)
          other -> error ("the server sent a bad frame: " ++ show other)

clientStart :: ByteString
clientStart = connectionPreface <> renderSettings []

-- the server's frames after its preface
replies :: [(Time, Input)] -> ([Frame], Bool)
replies inputs = let (fs, closed) = frames (snd (run inputs)) in (drop 2 fs, closed)

prop_serverPreface :: Property
prop_serverPreface = once $
  -- = https://www.rfc-editor.org/rfc/rfc9113#section-3.4
  -- # The server connection preface consists of a potentially empty
  -- # SETTINGS frame (Section 6.5) that MUST be the first frame the server
  -- # sends in the HTTP/2 connection.
  fst (frames (snd (newConn defaultConfig 0)))
    === [ SettingsFrame 4 [MaxConcurrentStreams 100, InitialWindowSize 1048576, MaxHeaderListSize 32768, NoRFC7540Priorities True]
        , WindowUpdateFrame (StreamId 0) (1048576 - 65535) ]

prop_clientPreface :: Property
prop_clientPreface = forAll (pieces clientStart) $ \ps ->
  let (c, outs) = run [(0, Received p) | p <- ps]
  in drop 2 (fst (frames outs)) === [SettingsAckFrame]
     .&&. not (snd (frames outs))
     .&&. peerSettings c === peerSettings (fst (run [(0, Received clientStart)]))

-- a string cut at random points
pieces :: ByteString -> Gen [ByteString]
pieces b
  | B.null b = pure []
  | otherwise = do
      n <- choose (1, B.length b)
      (B.take n b :) <$> pieces (B.drop n b)

-- a client's frames that need no streams, valid ones mostly
genClientFrames :: Gen ByteString
genClientFrames = B.concat <$> listOf (oneof
  [ renderPing False <$> (B.pack <$> vectorOf 8 arbitrary)
  , pure (renderPing True (B.replicate 8 0))
  , renderSettings <$> elements [[], [InitialWindowSize 1000], [MaxFrameSize 20000, HeaderTableSize 0]]
  , pure renderSettingsAck ])

prop_split :: Property
prop_split = forAll genClientFrames $ \fs ->
  let input = clientStart <> fs
  in forAll (pieces input) $ \ps ->
       sendBytes (run [(0, Received p) | p <- ps]) === sendBytes (run [(0, Received input)])
  where sendBytes (_, outs) = (B.concat (concat [bs | Send bs <- outs]), length [() | Close <- outs])

goAwayCode :: ([Frame], Bool) -> Maybe ErrorCode
goAwayCode (fs, closed) = case [c | GoAwayFrame _ c _ <- fs] of
  [c] | closed -> Just c
  _ -> Nothing

prop_errors :: Property
prop_errors = once $ conjoin
  [ counterexample "an HTTP/1.1 request instead of the preface: closed, no GOAWAY" $
      replies [(0, Received "GET / HTTP/1.1\r\n\r\n")] === ([], True)
  , counterexample "a full-length preface that is wrong: closed, no GOAWAY" $
      replies [(0, Received ("PRI * HTTP/2.0\r\n\r\nXX\r\n\r\n" <> renderSettings []))] === ([], True)
  , counterexample "the start of the preface: nothing yet" $
      replies [(0, Received (B.take 10 connectionPreface))] === ([], False)
  , counterexample "a first frame other than SETTINGS" $
      goAwayCode (replies [(0, Received (connectionPreface <> renderPing False (B.replicate 8 0)))]) === Just ProtocolError
  , counterexample "a second acknowledgement" $
      goAwayCode (replies [(0, Received (clientStart <> renderSettingsAck <> renderSettingsAck))]) === Just ProtocolError
  -- = https://www.rfc-editor.org/rfc/rfc9113#section-6.5
  -- # Settings are processed in the order in which they
  -- # appear, and a receiver of a SETTINGS frame does not need to maintain
  -- # any state other than the current value of each setting.  Therefore,
  -- # the value of a SETTINGS parameter is the last value that is seen by a
  -- # receiver.
  , counterexample "a repeated setting: taken in order, the last value stands (h2spec 6.5.3/1)" $
      let (c, outs) = run [(0, Received (clientStart <> renderSettings [InitialWindowSize 1, InitialWindowSize 2]))]
      in goAwayCode (frames' outs) === Nothing .&&. peerInitialWindowSize (peerSettings c) === 2
  , counterexample "101 settings" $
      goAwayCode (replies [(0, Received (clientStart <> settingsOf 101))]) === Just ProtocolError
  , counterexample "100 settings are accepted" $
      goAwayCode (replies [(0, Received (clientStart <> settingsOf 100))]) === Nothing
  , counterexample "a frame error: a PING of 7 octets" $
      goAwayCode (replies [(0, Received (clientStart <> B.pack [0, 0, 7, 6, 0, 0, 0, 0, 0] <> B.replicate 7 0))])
        === Just FrameSizeError
  , counterexample "replies closing, every input is ignored" $
      let (c, _) = run [(0, Received "garbage, not HTTP/2...")]
      in length (snd (step 1 (Received clientStart) c)) === 0
  , counterexample "a PING is answered with the same payload, an acknowledgement is not" $
      fst (replies [(0, Received (clientStart <> renderPing False "12345678" <> renderPing True "abcdefgh"))])
        === [SettingsAckFrame, PingFrame True "12345678"]
  , counterexample "Sent for more than was emitted is a misuse" $
      let (c, outs) = newConn defaultConfig 0
          emitted = B.length (B.concat (concat [bs | Send bs <- outs]))
      in isMisuse (snd (step 0 (Sent (emitted + 1)) c)) .&&. not (isMisuse (snd (step 0 (Sent emitted) c)))
  ]
  where
    frames' outs = let (fs, closed) = frames outs in (drop 2 fs, closed)
    -- settings that are not repeated: unknown ones would be dropped, so
    -- the same known one is not used twice; n of them need distinct ids,
    -- so all but the six known ones are written by hand
    settingsOf n = renderSettingsRaw [(fromIntegral i, 0) | i <- [7 .. 6 + n :: Int]]
    isMisuse outs = not (null [() | ProtocolMisuse _ <- outs])

-- a SETTINGS frame with any identifiers (renderSettings writes only known ones)
renderSettingsRaw :: [(Int, Int)] -> ByteString
renderSettingsRaw ss =
  let payload = B.concat [B.pack [fromIntegral (i `div` 256), fromIntegral i, 0, 0, 0, fromIntegral v] | (i, v) <- ss]
      len = B.length payload
  in B.pack [fromIntegral (len `div` 65536), fromIntegral (len `div` 256), fromIntegral len, 4, 0, 0, 0, 0, 0] <> payload

-- | Every default, written out from the design (D6, D9, C4-C10) rather
-- than read from the code, so that a change to one fails here: the tests
-- that exercise them mostly set their own.
prop_defaults :: Property
prop_defaults = defaultConfig === Config
  { configMaxConcurrentStreams = 100, configHeaderTableSize = 4096, configMaxFrameSize = 16384
  , configMaxHeaderListSize = 32768, configStreamWindow = 1048576, configConnectionWindow = 1048576
  , configHeadTimeout = 30000, configSettingsTimeout = 10000, configBudgetBurst = 1000
  , configBudgetRate = 100, configMaxSettings = 100, configMaxUnsent = 1048576
  , configMaxHeldStreams = 100, configMaxFields = 100, configBlockTimeout = 30000
  , configStreamBuffer = 16384, configConnectionBuffer = 262144, configPacing = 65536
  , configIdleTimeout = 60000, configPingTimeout = 1000, configStreamIdleTimeout = 300000
  , configMinRate = 240, configMinRateGrace = 5000, configMaxControlFrames = 10000
  , configMaxRequests = 0, configResetsKept = 1000, configHoldDelay = 200
  , configTarget = TargetContext HTTP Nothing False HostNamesOnly
  , configUnderscoreFields = DropUnderscores }

prop_budget :: Property
prop_budget = once $ conjoin
  [ counterexample "1,000 unknown frames at once (with the client's SETTINGS, which costs one)" $
      goAwayCode (replies [(0, Received (clientStart <> unknowns 999))]) === Nothing
  , counterexample "the 1,001st is too many" $
      goAwayCode (replies [(0, Received (clientStart <> unknowns 1000))]) === Just EnhanceYourCalm
  , counterexample "a second later, 100 more are allowed" $
      goAwayCode (replies [(0, Received (clientStart <> unknowns 999)), (1000, Received (unknowns 100))]) === Nothing
  , counterexample "but not 101" $
      goAwayCode (replies [(0, Received (clientStart <> unknowns 999)), (1000, Received (unknowns 101))]) === Just EnhanceYourCalm
  , counterexample "a SETTINGS of 100 settings costs 95 (one, and one for each after six)" $
      goAwayCode (replies [(0, Received (clientStart <> settings100 <> unknowns 904))]) === Nothing
      .&&. goAwayCode (replies [(0, Received (clientStart <> settings100 <> unknowns 905))]) === Just EnhanceYourCalm
  , counterexample "a long quiet time refills the budget only to its burst" $
      goAwayCode (replies [(0, Received clientStart), (100000, Received (unknowns 1000))]) === Nothing
      .&&. goAwayCode (replies [(0, Received clientStart), (100000, Received (unknowns 1001))]) === Just EnhanceYourCalm
  , counterexample "PINGs cost nothing: 5,000 at once are answered" $
      goAwayCode (replies [(0, Received (clientStart <> pings 5000))]) === Nothing
  , counterexample "PRIORITY costs one: 999 pass (coverage audit H2-7), 1,000 do not" $
      goAwayCode (replies [(0, Received (clientStart <> B.concat (replicate 999 priority)))]) === Nothing
      .&&. goAwayCode (replies [(0, Received (clientStart <> B.concat (replicate 1000 priority)))]) === Just EnhanceYourCalm
  ]
  where
    pings n = B.concat (replicate n (renderPing False (B.replicate 8 0)))
    unknowns n = B.concat (replicate n (frameOfType 0xFA))
    frameOfType t = B.pack [0, 0, 0, t, 0, 0, 0, 0, 0]
    priority = B.pack [0, 0, 5, 2, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0]
    settings100 = renderSettingsRaw [(i, 0) | i <- [7 .. 106]]

-- = https://www.rfc-editor.org/rfc/rfc9113#section-10.5
-- # An endpoint that constructs and remembers frames for sending without
-- # considering TCP limits might be subject to resource exhaustion.
-- | Space-leak review L-10: the ends of control frames not yet written
-- were thunks over the frames' lengths, so frames already handed to the
-- driver stayed alive until 'Sent' covered them. No thunk is left in the
-- connection after a hundred PINGs answered and not written. The middle
-- of a 'Data.Sequence', lazy by design, is evaluated and walked into: most
-- of the ends are there.
prop_controlEndsForced :: Property
prop_controlEndsForced = ioProperty $ do
  c <- evaluate (fst (run [(0, Received (clientStart <> pings 100))]))
  paths <- thunkPathsForcing sequenceMiddle c
  pure (paths === [])
  where
    pings n = B.concat (replicate n (renderPing False (B.replicate 8 0)))
    sequenceMiddle path = drop (length path - 1) path == ["Deep#1"]

prop_unsent :: Property
prop_unsent = once $ conjoin
  [ counterexample "within the cap, every PING is answered" $
      goAwayCode (frames' (runWith small [(0, Received (clientStart <> pings fits))])) === Nothing
  , counterexample "one more, and the connection ends: the client is not reading" $
      goAwayCode (frames' (runWith small [(0, Received (clientStart <> pings (fits + 1)))])) === Just EnhanceYourCalm
  , counterexample "what the driver reports written makes room again" $
      let (c, _) = runWith small [(0, Received (clientStart <> pings fits))]
          (c', _) = step 0 (Sent 17) c
      in goAwayCode (frames' (step 0 (Received (pings 1)) c')) === Nothing
  , counterexample "10,000 control frames not yet written: the acknowledgement of SETTINGS and 9,999 PINGs" $
      goAwayCode (frames' (run [(0, Received (clientStart <> pings 9999))])) === Nothing
  , counterexample "one more, and the connection ends, though far under the octets' cap" $
      goAwayCode (frames' (run [(0, Received (clientStart <> pings 10000))])) === Just EnhanceYourCalm
  , counterexample "control frames written leave the count" $
      let (c, outs) = run [(0, Received (clientStart <> pings 9999))]
          (c', _) = step 0 (Sent (B.length (B.concat (concat [bs | Send bs <- outs])))) c
      in goAwayCode (frames' (step 0 (Received (pings 9999)) c')) === Nothing
  , counterexample "only what was written leaves it: one octet short of the last frame keeps it counted" $
      -- a cap of 3: the acknowledgement of SETTINGS and two PINGs'
      let (c, outs) = runWith defaultConfig { configMaxControlFrames = 3 } [(0, Received (clientStart <> pings 2))]
          (c', _) = step 0 (Sent (B.length (B.concat (concat [bs | Send bs <- outs])) - 1)) c
          -- written to the last octet: none left counted
          (c'', _) = step 0 (Sent 1) c'
      in goAwayCode (frames' (c, outs)) === Nothing
         .&&. goAwayCode (frames' (step 0 (Received (pings 3)) c'')) === Nothing
         .&&. goAwayCode (frames' (step 0 (Received (pings 2)) c')) === Nothing
         .&&. goAwayCode (frames' (step 0 (Received (pings 3)) c')) === Just EnhanceYourCalm
  ]
  where
    pings n = B.concat (replicate n (renderPing False (B.replicate 8 0)))
    -- the server's preface and the SETTINGS acknowledgement, then
    -- room for exactly ten PING acknowledgements (17 octets each)
    preface = B.length (B.concat (concat [bs | Send bs <- snd (newConn defaultConfig 0)]))
    small = defaultConfig { configMaxUnsent = preface + 9 + 10 * 17 }
    fits = 10 :: Int
    frames' (_, outs) = let (fs, closed) = frames outs in (drop 2 fs, closed)

prop_drip :: Property
prop_drip = once $
  let input = clientStart <> renderPing False "12345678" <> renderSettings [MaxFrameSize 20000]
      dripped = run [(0, Received (B.singleton o)) | o <- B.unpack input]
      whole = run [(0, Received input)]
      sent (_, outs) = B.concat (concat [bs | Send bs <- outs])
  in sent dripped === sent whole .&&. peerSettings (fst dripped) === peerSettings (fst whole)

prop_timers :: Property
prop_timers = once $ conjoin
  [ counterexample "a new connection waits 30 s for the client's preface and SETTINGS" $
      nextDeadline (fst (newConn defaultConfig 0)) === Just 30000
  , counterexample "the preface never comes: at 30 s, closed without a GOAWAY" $
      replies [(0, Received (B.take 5 connectionPreface)), (30000, TimedOut)] === ([], True)
  , counterexample "once the client has started, 10 s for it to acknowledge our SETTINGS" $
      nextDeadline (fst (run [(5000, Received clientStart)])) === Just 15000
  , counterexample "our SETTINGS unacknowledged after 10 s: SETTINGS_TIMEOUT" $
      goAwayCode (replies [(0, Received clientStart), (10000, TimedOut)]) === Just SettingsTimeout
  , counterexample "acknowledged in time: only the idle timer left (C8)" $
      nextDeadline (fst (run [(0, Received (clientStart <> renderSettingsAck))])) === Just 60000
  , counterexample "TimedOut before the deadline is a misuse" $
      let (c, _) = newConn defaultConfig 0
      in not (null [() | ProtocolMisuse _ <- snd (step 9999 TimedOut c)])
  ]
