-- | Frames (RFC 9000, Sections 12.4, 12.5, 19): Table 3's packet types
-- and Section 20.1's error codes, read from the RFC's text, and
-- properties.
module FrameTests (frameTests, F(..)) where

import Data.Bits (shiftL, testBit)
import qualified Data.ByteString as B
import Data.Char (isHexDigit, isSpace, isUpper)
import Data.List (isPrefixOf, sort)
import qualified Data.Set as S
import Data.Word (Word64)
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame
import Hyperdrive.QUIC.Packet (PacketType(..))
import Hyperdrive.QUIC.Varint
import Numeric (readHex)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

frameTests :: String -> TestTree
frameTests rfc = testGroup "Frame (RFC 9000 Sections 12.4, 19)"
  [ testProperty "Table 3: each frame type in each packet type, read from the RFC" (once (table3 rfc))
  , testProperty "Section 20.1's transport error codes, read from the RFC" (once (errorCodes rfc))
  , testProperty "frames written are decoded back" prop_roundTrip
  , testProperty "ACK ranges from any set of packet numbers" prop_ackRanges
  , testProperty "an ACK with a long ACK Delay is read back the same, in 8 octets for its delay" prop_longDelay
  , testProperty "every truncation of a frame is FRAME_ENCODING_ERROR" prop_truncated
  , testProperty "a packet with no frames is PROTOCOL_VIOLATION" (once noFrames)
  , testProperty "a bad frame after good ones fails the whole packet" prop_goodThenBad
  , testProperty "unknown frame types are FRAME_ENCODING_ERROR; DATAGRAM PROTOCOL_VIOLATION" prop_unknown
  , testProperty "a frame type not in its shortest encoding is PROTOCOL_VIOLATION" prop_longType
  , testProperty "an ACK range below 0 is FRAME_ENCODING_ERROR" (once negativeAck)
  , testProperty "NEW_CONNECTION_ID's length and Retire Prior To" (once newConnectionIdLimits)
  , testProperty "stream counts above 2^60 are FRAME_ENCODING_ERROR" (once streamCounts)
  , testProperty "STREAM and CRYPTO past 2^62 - 1 are FRAME_ENCODING_ERROR" (once offsets)
  , testProperty "an application's CONNECTION_CLOSE only in 0-RTT and 1-RTT" (once appClose)
  , testProperty "a STREAM frame without its Length runs to the packet's end; from pieces; the overhead counted" prop_streamLast
  ]

------------------------------------------------------------------------
-- Table 3, from the RFC

-- | (first type, last type, Pkts) for each row, e.g. (0x02, 0x03, "IH_1").
table3Rows :: String -> [(Word64, Word64, String)]
table3Rows rfc =
  [ (lo, hi, pkts)
  | l <- takeWhile (not . ("12.5." `isPrefixOf`)) (dropWhile (not . ("12.4." `isPrefixOf`)) (lines rfc))
  , let cells = map trim (splitBars l)
  , length cells == 5
  , range : _ <- [cells]
  , "0x" `isPrefixOf` range
  , let (lo, hi) = case break (== '-') range of
          (a, '-' : b) -> (hexNum a, hexNum b)
          (a, _) -> (hexNum a, hexNum a)
        pkts = cells !! 3 ]
  where
    splitBars s = case break (== '|') (dropWhile (== ' ') s) of
      ("", '|' : rest) -> go rest
      _ -> []
    go s = case break (== '|') s of
      (cell, '|' : rest) -> cell : go rest
      _ -> []
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
    hexNum t = case readHex (takeWhile isHexDigit (drop 2 t)) of
      [(v, "")] -> v
      _ -> error ("Table 3: " ++ t)

-- | A frame of each type, well formed.
sampleFrame :: Word64 -> Frame
sampleFrame ty = case ty of
  0x00 -> Padding 1
  0x01 -> Ping
  0x02 -> Ack 10 0 [(5, 10)] Nothing
  0x03 -> Ack 10 0 [(5, 10)] (Just (1, 2, 3))
  0x04 -> ResetStream 0 1 2
  0x05 -> StopSending 0 1
  0x06 -> Crypto 0 (B.pack [1, 2])
  0x07 -> NewToken (B.pack [1])
  0x10 -> MaxData 1
  0x11 -> MaxStreamData 0 1
  0x12 -> MaxStreams Bidirectional 1
  0x13 -> MaxStreams Unidirectional 1
  0x14 -> DataBlocked 1
  0x15 -> StreamDataBlocked 0 1
  0x16 -> StreamsBlocked Bidirectional 1
  0x17 -> StreamsBlocked Unidirectional 1
  0x18 -> NewConnectionId 1 0 (B.replicate 8 1) (B.replicate 16 2)
  0x19 -> RetireConnectionId 0
  0x1a -> PathChallenge (B.replicate 8 3)
  0x1b -> PathResponse (B.replicate 8 4)
  0x1c -> ConnectionClose 1 (Just 0) B.empty
  0x1d -> ConnectionClose 1 Nothing B.empty
  0x1e -> HandshakeDone
  _ -> Stream 0 (if testBit ty 2 then 5 else 0) (B.pack [9]) (testBit ty 0)

-- | The octets of a frame of exactly this type (the encoder picks one
-- STREAM type; the table has all eight).
sampleOctets :: Word64 -> B.ByteString
sampleOctets ty
  | ty >= 0x08 && ty <= 0x0f = B.concat
      [ encodeVarint ty, encodeVarint 0
      , if testBit ty 2 then encodeVarint 5 else B.empty
      , if testBit ty 1 then encodeVarint 1 else B.empty
      , B.pack [9] ]
  | otherwise = encodeFrame (sampleFrame ty)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
-- # An endpoint MUST treat
-- # receipt of a frame in a packet type that is not permitted as a
-- # connection error of type PROTOCOL_VIOLATION.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.5
-- # CONNECTION_CLOSE
-- # frames signaling application errors (type 0x1d) MUST only appear
-- # in the application data packet number space.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.5
-- # *  All other frame types MUST only be sent in the application data
-- # packet number space.
table3 :: String -> Property
table3 rfc =
  let rows = table3Rows rfc
      types = [ (ty, pkts) | (lo, hi, pkts) <- rows, ty <- [lo .. hi] ]
      -- Pkts: I, H, 0, 1 in that order; "_" not allowed; "ih": only
      -- CONNECTION_CLOSE 0x1c in Initial and Handshake
      allowed ty pkts k = case pkts !! k of
        '_' -> False
        c | not (isUpper c) && k < 2 -> ty == 0x1c
          | otherwise -> True
  in counterexample (show rows) $
       length types === 31 .&&. map fst types === [0x00 .. 0x1e]
       .&&. conjoin
         [ counterexample (show (ty, pt)) $
             case decodeFrames pt (sampleOctets ty) of
               Right [_] -> property (allowed ty pkts k)
               Left (FrameError code t _) -> property (not (allowed ty pkts k)) .&&. code === protocolViolation .&&. t === ty
               other -> counterexample (show other) False
         | (ty, pkts) <- types, (k, pt) <- zip [0 ..] [Initial, Handshake, ZeroRtt, OneRtt] ]

-- | Section 20.1's "NAME (0xNN):" lines against Hyperdrive.QUIC.Error.
errorCodes :: String -> Property
errorCodes rfc =
  let ls = takeWhile (not . ("20.2." `isPrefixOf`)) (dropWhile (not . ("20.1." `isPrefixOf`)) (lines rfc))
      named = [ (name, code)
              | l <- ls, "   " `isPrefixOf` l
              , let (name, rest) = break (== ' ') (drop 3 l)
              , not (null name), all (\c -> isUpper c || c == '_') name
              , " (0x" `isPrefixOf` rest
              , let digits = takeWhile isHexDigit (drop 4 rest)
              , [(code, "")] <- [readHex digits :: [(Word64, String)]] ]
      ours = [ ("NO_ERROR", noError), ("INTERNAL_ERROR", internalError), ("CONNECTION_REFUSED", connectionRefused)
             , ("FLOW_CONTROL_ERROR", flowControlError), ("STREAM_LIMIT_ERROR", streamLimitError)
             , ("STREAM_STATE_ERROR", streamStateError), ("FINAL_SIZE_ERROR", finalSizeError)
             , ("FRAME_ENCODING_ERROR", frameEncodingError), ("TRANSPORT_PARAMETER_ERROR", transportParameterError)
             , ("CONNECTION_ID_LIMIT_ERROR", connectionIdLimitError), ("PROTOCOL_VIOLATION", protocolViolation)
             , ("INVALID_TOKEN", invalidToken), ("APPLICATION_ERROR", applicationError)
             , ("CRYPTO_BUFFER_EXCEEDED", cryptoBufferExceeded), ("KEY_UPDATE_ERROR", keyUpdateError)
             , ("AEAD_LIMIT_REACHED", aeadLimitReached), ("NO_VIABLE_PATH", noViablePath)
             , ("CRYPTO_ERROR", cryptoError 0) ]
  in counterexample (show named) $
       sort [ (n, TransportError c) | (n, c) <- named ] === sort ours

------------------------------------------------------------------------
-- Properties

newtype F = F Frame deriving Show

instance Arbitrary F where
  arbitrary = F <$> oneof
    [ Padding <$> choose (1, 50)
    , pure Ping
    , (\(SetOf s) e -> ackOf (S.toList s) e) <$> arbitrary <*> oneof [pure Nothing, Just <$> ((,,) <$> v <*> v <*> v)]
    , ResetStream <$> v <*> v <*> v
    , StopSending <$> v <*> v
    , do d <- bytes; off <- choose (0, maxOffset - fromIntegral (B.length d)); pure (Crypto off d)
    , NewToken <$> bytes
    , do d <- bytes; off <- choose (0, maxOffset - fromIntegral (B.length d)); Stream <$> v <*> pure off <*> pure d <*> arbitrary
    , MaxData <$> v, MaxStreamData <$> v <*> v
    , MaxStreams <$> dir <*> choose (0, maxStreamCount)
    , DataBlocked <$> v, StreamDataBlocked <$> v <*> v
    , StreamsBlocked <$> dir <*> choose (0, maxStreamCount)
    , do sq <- v; rpt <- choose (0, sq); n <- choose (1, 20)
         NewConnectionId sq rpt <$> (B.pack <$> vector n) <*> (B.pack <$> vector 16)
    , RetireConnectionId <$> v
    , PathChallenge . B.pack <$> vector 8, PathResponse . B.pack <$> vector 8
    , ConnectionClose <$> v <*> oneof [pure Nothing, Just <$> v] <*> bytes
    , pure HandshakeDone ]
    where
      v = oneof [choose (0, 100), choose (0, maxVarint)]
      bytes = B.pack <$> (choose (0, 40) >>= vector)
      dir = elements [Bidirectional, Unidirectional]

newtype SetOf = SetOf (S.Set Word64) deriving Show
instance Arbitrary SetOf where
  arbitrary = do
    base <- oneof [choose (0, 100), choose (0, 1 `shiftL` 40)]
    xs <- listOf1 (choose (0, 300))
    pure (SetOf (S.fromList (map (base +) xs)))

-- | An ACK frame for a set of packet numbers: consecutive numbers
-- grouped into ranges, the highest range first.
ackOf :: [Word64] -> Maybe (Word64, Word64, Word64) -> Frame
ackOf pns ecn = Ack (maximum pns) 7 (foldl add [] (S.toAscList (S.fromList pns))) ecn
  where
    add ((lo, hi) : rest) p | p == hi + 1 = (lo, p) : rest
    add acc p = (p, p) : acc

-- | Adjacent PADDING runs decode as one.
merge :: [Frame] -> [Frame]
merge (Padding a : Padding b : rest) = merge (Padding (a + b) : rest)
merge (f : rest) = f : merge rest
merge [] = []

prop_roundTrip :: [F] -> Property
prop_roundTrip fs0 = not (null fs0) ==>
  let fs = [ f | F f <- fs0 ]
  in decodeFrames OneRtt (encodeFrames fs) === Right (merge fs)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.3
-- # QUIC implementations MUST properly handle both
-- # types, and, if they have enabled ECN for packets they send, they
-- # SHOULD use the information in the ECN section to manage their
-- # congestion state.
prop_ackRanges :: SetOf -> Bool -> Property
prop_ackRanges (SetOf s) ecn =
  let f = ackOf (S.toList s) (if ecn then Just (1, 2, 3) else Nothing)
  in case decodeFrames OneRtt (encodeFrame f) of
       Right [a@(Ack {})] ->
         a === f
         .&&. S.fromList (concat [ [lo .. hi] | (lo, hi) <- ackRanges a ]) === s
       other -> counterexample (show other) False

prop_longDelay :: SetOf -> Bool -> Property
prop_longDelay (SetOf s) ecn = forAll (oneof [choose (0, 63), choose (0, maxVarint)]) $ \delay ->
  let f = case ackOf (S.toList s) (if ecn then Just (1, 2, 3) else Nothing) of
        Ack n _ ranges counts -> Ack n delay ranges counts
        other -> other
      grown = 8 - B.length (encodeVarint delay)
  in decodeFrames OneRtt (encodeAckLongDelay f) === Right [f]
     .&&. B.length (encodeAckLongDelay f) === B.length (encodeFrame f) + grown

prop_truncated :: F -> Property
prop_truncated (F f) =
  let bs = encodeFrame f
      cuts = case f of
        Padding _ -> []
        Ping -> []
        HandshakeDone -> []
        _ -> [1 .. B.length bs - 1]
  in conjoin [ counterexample (show k) $ case decodeFrames OneRtt (B.take k bs) of
                 Left (FrameError code _ _) -> code === frameEncodingError
                 other -> counterexample (show other) False
             | k <- cuts ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
-- # The payload of a packet that contains frames MUST contain at least
-- # one frame, and MAY contain multiple frames and multiple frame types.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
-- # An endpoint MUST treat receipt of a packet containing no frames as a
-- # connection error of type PROTOCOL_VIOLATION.
noFrames :: Property
noFrames = conjoin
  [ case decodeFrames pt B.empty of
      Left (FrameError code _ _) -> code === protocolViolation
      other -> counterexample (show other) False
  | pt <- [Initial, Handshake, ZeroRtt, OneRtt] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
-- # An endpoint MUST treat the receipt of a frame of unknown type as a
-- # connection error of type FRAME_ENCODING_ERROR.
prop_unknown :: Property
prop_unknown = forAll (oneof [choose (0x1f, 0x2f), choose (0x32, maxVarint), elements [0x1f, 0x2f, 0x32, 0x3f, 0x40]]) $ \ty ->
  let expect t code = case decodeFrames OneRtt (encodeVarint t <> B.replicate 30 0) of
        Left (FrameError c t' _) -> c === code .&&. t' === t
        other -> counterexample (show other) False
  in expect ty frameEncodingError .&&. expect 0x30 protocolViolation .&&. expect 0x31 protocolViolation

-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
-- # To ensure simple and efficient
-- # implementations of frame parsing, a frame type MUST use the shortest
-- # possible encoding.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
-- # An endpoint MAY treat the
-- # receipt of a frame type that uses a longer encoding than necessary as
-- # a connection error of type PROTOCOL_VIOLATION.
prop_longType :: Property
prop_longType = forAll (choose (0x00, 0x1e)) $ \ty -> forAll (elements [2, 4, 8]) $ \n ->
  case decodeFrames OneRtt (encodeVarintLength n ty <> B.drop (varintLength ty) (sampleOctets ty)) of
    Left (FrameError code t _) -> code === protocolViolation .&&. t === ty
    other -> counterexample (show other) False

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.3.1
-- # If any computed packet number is negative, an endpoint MUST generate
-- # a connection error of type FRAME_ENCODING_ERROR.
negativeAck :: Property
negativeAck =
  let ack' largest first rest = B.concat ([encodeVarint 0x02, encodeVarint largest, encodeVarint 0, encodeVarint (fromIntegral (length rest)), encodeVarint first] ++ concat [ [encodeVarint g, encodeVarint l] | (g, l) <- rest ])
      encodingError bs = case decodeFrames OneRtt bs of
        Left (FrameError code _ _) -> code === frameEncodingError
        other -> counterexample (show other) False
      fine bs = case decodeFrames OneRtt bs of
        Right [_] -> property True
        other -> counterexample (show other) False
  in encodingError (ack' 5 6 [])
     .&&. fine (ack' 5 5 [])
     -- 10..8 acknowledged; the next range's largest is 8 - gap - 2
     .&&. encodingError (ack' 10 2 [(7, 0)])
     .&&. fine (ack' 10 2 [(6, 0)])
     .&&. encodingError (ack' 10 2 [(0, 7)])
     .&&. fine (ack' 10 2 [(0, 6)])

newConnectionIdLimits :: Property
newConnectionIdLimits =
  let ncid sq rpt n = B.concat [encodeVarint 0x18, encodeVarint sq, encodeVarint rpt, B.singleton n, B.replicate (fromIntegral n) 1, B.replicate 16 2]
      code bs = case decodeFrames OneRtt bs of
        Left (FrameError c _ _) -> Just c
        Right _ -> Nothing
  in conjoin
       -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.15
       -- # Values less than 1 and greater than 20 are invalid
       -- # and MUST be treated as a connection error of type
       -- # FRAME_ENCODING_ERROR.
       [ code (ncid 1 0 0) === Just frameEncodingError
       , code (ncid 1 0 21) === Just frameEncodingError
       , code (ncid 1 0 1) === Nothing
       , code (ncid 1 0 20) === Nothing
       -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.15
       -- # Receiving a value in the Retire Prior To field that is greater than
       -- # that in the Sequence Number field MUST be treated as a connection
       -- # error of type FRAME_ENCODING_ERROR.
       , code (ncid 3 4 8) === Just frameEncodingError
       , code (ncid 3 3 8) === Nothing ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.11
-- # Receipt of a frame that
-- # permits opening of a stream larger than this limit MUST be treated
-- # as a connection error of type FRAME_ENCODING_ERROR.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.14
-- # Receipt of a frame that encodes a larger
-- # stream ID MUST be treated as a connection error of type
-- # STREAM_LIMIT_ERROR or FRAME_ENCODING_ERROR.
streamCounts :: Property
streamCounts = conjoin
  [ result (encodeVarint ty <> encodeVarint (1 `shiftL` 60)) === Nothing
    .&&. result (encodeVarint ty <> encodeVarint (1 `shiftL` 60 + 1)) === Just frameEncodingError
  | ty <- [0x12, 0x13, 0x16, 0x17] ]
  where
    result bs = case decodeFrames OneRtt bs of
      Left (FrameError c _ _) -> Just c
      Right _ -> Nothing

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.6
-- # Receipt of a frame that exceeds
-- # this limit MUST be treated as a connection error of type
-- # FRAME_ENCODING_ERROR or CRYPTO_BUFFER_EXCEEDED.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.8
-- # Receipt of a frame that exceeds this limit
-- # MUST be treated as a connection error of type FRAME_ENCODING_ERROR or
-- # FLOW_CONTROL_ERROR.
offsets :: Property
offsets = conjoin
  [ result (encodeFrame (Crypto (maxOffset - 2) (B.pack [1, 2]))) === Nothing
  , result (encodeFrame (Crypto (maxOffset - 1) (B.pack [1, 2]))) === Just frameEncodingError
  , result (encodeFrame (Stream 0 (maxOffset - 2) (B.pack [1, 2]) False)) === Nothing
  , result (encodeFrame (Stream 0 (maxOffset - 1) (B.pack [1, 2]) False)) === Just frameEncodingError ]
  where
    result bs = case decodeFrames OneRtt bs of
      Left (FrameError c _ _) -> Just c
      Right _ -> Nothing

appClose :: Property
appClose = conjoin
  [ counterexample (show pt) $ case decodeFrames pt (encodeFrame (ConnectionClose 1 Nothing B.empty)) of
      Right _ -> property (pt `elem` [ZeroRtt, OneRtt])
      Left (FrameError c _ _) -> property (pt `elem` [Initial, Handshake]) .&&. c === protocolViolation
  | pt <- [Initial, Handshake, ZeroRtt, OneRtt] ]

-- | The payload is decoded whole before anything acts on it, so frames
-- before a malformed one are not returned (docs/quic-design.md, second
-- review CONCERN 12).
prop_goodThenBad :: [F] -> Property
prop_goodThenBad fs0 = not (null fs0) ==>
  let good = encodeFrames [ f | F f <- fs0 ]
      bad = encodeVarint 0x18 <> encodeVarint 1 <> encodeVarint 0 <> B.singleton 0   -- NEW_CONNECTION_ID, length 0
  in case decodeFrames OneRtt (good <> bad) of
       Left (FrameError code _ _) -> code === frameEncodingError
       other -> counterexample (show other) False

-- | A packet's frames, then a STREAM frame without its Length: decoded
-- back, the data to the end. 'encodeStreamPieces' is 'encodeFrame' of
-- the pieces joined. 'streamFrameOverhead' is the encoding's size less
-- the data, with the Length; 'streamLastOverhead' without it.
prop_streamLast :: Property
prop_streamLast =
  forAll (choose (0, 2 ^ (62 :: Int) - 1)) $ \s ->
  forAll (oneof [pure 0, choose (1, 2 ^ (40 :: Int))]) $ \off ->
  forAll (B.pack <$> listOf arbitrary) $ \d ->
  forAll arbitrary $ \fin ->
  let pieces = [B.take 3 d, B.drop 3 d]
      packet = encodeFrame Ping <> encodeStreamLast s off pieces fin
  in conjoin
       [ decodeFrames OneRtt packet === Right [Ping, Stream s off d fin]
       , encodeStreamPieces s off pieces fin === encodeFrame (Stream s off d fin)
       , streamFrameOverhead s off (B.length d) === B.length (encodeFrame (Stream s off d fin)) - B.length d
       , streamLastOverhead s off === B.length (encodeStreamLast s off pieces fin) - B.length d ]
