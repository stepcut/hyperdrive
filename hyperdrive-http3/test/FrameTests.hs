{-# LANGUAGE OverloadedStrings #-}
module FrameTests (frameTests) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Data.List (isPrefixOf)
import Data.Word (Word64)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Ptr (minusPtr)
import Hyperdrive.HTTP3.Error
import Hyperdrive.HTTP3.Frame
import Hyperdrive.QUIC.Varint
import Prelude hiding (Read)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

frameTests :: TestTree
frameTests = testGroup "HTTP/3's frames (RFC 9114, Section 7)"
  [ testProperty "the same frames, at every cut of their octets" prop_everyCut
  , testProperty "the same frames, cut anywhere, their integers in any length" prop_cuts
  , testProperty "a stream may end between frames and nowhere else" prop_ends
  , testProperty "a header is told before any of its payload" prop_headerFirst
  , testProperty "a payload that comes an octet at a time is held in few pieces, and holds no datagram" prop_pieces
  , testProperty "a payload of no octets that is kept is whole at once" prop_empty
  , testProperty "a payload that comes whole is not copied" prop_slice
  , testProperty "SETTINGS" prop_settings
  , testProperty "GOAWAY, MAX_PUSH_ID, CANCEL_PUSH and PRIORITY_UPDATE" prop_ids
  , testProperty "what is written reads back" prop_written
  , testProperty "the types and the codes are the RFCs'" prop_registry
  ]

-- a frame as the tests see it; what is done with its payload depends on
-- its type: kept, passed on or skipped
data Frame = Frame Word64 ByteString
  deriving (Eq, Show)

data Said = SaidHeader FrameType Word64 | SaidKept ByteString | SaidPassed ByteString
  deriving (Eq, Show)

-- type 1 is kept, 0 passed on, the others skipped
choose' :: FrameType -> Word64 -> Reader
choose' HEADERS n = keep n
choose' DATA n = pass n
choose' _ n = skip n

-- all that is said of the octets of one delivery, and where the reader is
run :: Reader -> ByteString -> ([Said], Reader)
run r bs = case readFrame r bs of
  More r' -> ([], r')
  Header t n rest -> SaidHeader t n `andThen` run (choose' t n) rest
  Kept p rest -> SaidKept p `andThen` run newReader rest
  Passed p r' rest -> SaidPassed p `andThen` run r' rest
  where andThen s (ss, r') = (s : ss, r')

runAll :: [ByteString] -> ([Said], Reader)
runAll = foldl (\(ss, r) b -> let (ss', r') = run r b in (ss ++ ss', r')) ([], newReader)

-- pieces passed on one after another, as one
joined :: [Said] -> [Said]
joined (SaidPassed a : SaidPassed b : rest) = joined (SaidPassed (a <> b) : rest)
joined (s : rest) = s : joined rest
joined [] = []

expected :: [Frame] -> [Said]
expected = concatMap $ \(Frame t p) ->
  SaidHeader (FrameType t) (fromIntegral (B.length p)) : case t of
    1 -> [SaidKept p]
    0 -> [SaidPassed p | not (B.null p)]
    _ -> []

genFrame :: Gen Frame
genFrame = Frame <$> frequency [(3, pure 0), (3, pure 1), (2, elements [2 .. 13]), (1, elements [0x21, 0x40, 0xF0700, maxVarint])]
                 <*> (B.pack <$> oneof [pure [], listOf arbitrary, vector 64, vector 300])

-- the frame, its two integers in lengths at least the shortest
render :: Frame -> Gen ByteString
render (Frame t p) = do
  a <- varint t
  b <- varint (fromIntegral (B.length p))
  pure (a <> b <> p)
  where varint v = (\n -> encodeVarintLength n v) <$> elements [n | n <- [1, 2, 4, 8], n >= varintLength v]

genStream :: Gen ([Frame], ByteString)
genStream = do
  fs <- resize 6 (listOf genFrame)
  bs <- mapM render fs
  pure (fs, B.concat bs)

prop_everyCut :: Property
prop_everyCut = forAll (resize 20 genStream) $ \(fs, bs) -> conjoin
  [ counterexample (show i) (joined (fst (runAll [B.take i bs, B.drop i bs])) === expected fs) | i <- [0 .. B.length bs] ]

prop_cuts :: Property
prop_cuts = forAll genStream $ \(fs, bs) -> forAll (cutUp bs) $ \pieces ->
  let (said, r) = runAll pieces in joined said === expected fs .&&. betweenFrames r
  where
    cutUp b | B.null b = pure []
            | otherwise = do
                n <- frequency [(2, choose (0, 3)), (1, choose (0, B.length b))]
                (B.take n b :) <$> cutUp (B.drop n b)

prop_ends :: Property
prop_ends = forAll (resize 20 genStreamWithEnds) $ \(ends, bs) -> conjoin
  [ counterexample (show i) (betweenFrames (snd (runAll [B.take i bs])) === (i `elem` ends)) | i <- [0 .. B.length bs] ]
  where
    genStreamWithEnds = do
      bs <- listOf (genFrame >>= render)
      pure (scanl (+) 0 (map B.length bs), B.concat bs)

prop_headerFirst :: Property
prop_headerFirst = once $ conjoin
  [ readFrame newReader h === Header t maxVarint "" | (t, h) <- [(HEADERS, "\1" <> huge), (FrameType maxVarint, huge <> huge)] ]
  where huge = encodeVarint maxVarint

inside :: ByteString -> ByteString -> Bool
inside (BI.BS a n) (BI.BS b m) =
  let d = unsafeForeignPtrToPtr a `minusPtr` unsafeForeignPtrToPtr b in n > 0 && d >= 0 && d < m

prop_pieces :: Property
prop_pieces = forAll (elements [1, 2, 3, 7, 100]) $ \size ->
  let n = 32768
      payload = B.pack (take n (cycle [0 .. 250]))
      datagrams = [B.take size (B.drop i payload) | i <- [0, size .. n - 1]]
      steps = scanl (\(_, r) d -> run r d) ([], keep (fromIntegral n)) datagrams
      counts = map (length . held . snd) steps
      copies = and [not (any (`inside` payload) (held r)) | (_, r) <- steps]
  in concatMap fst steps === [SaidKept payload]
     .&&. counterexample (show (maximum counts)) (maximum counts <= 16)
     .&&. counterexample "holds a slice" copies
     .&&. counterexample "a header's octets" (not (any (`inside` payload) (held (snd (run newReader (B.drop 128 (B.take 130 payload)))))))

prop_empty :: Property
prop_empty = once $ conjoin
  [ readFrame newReader "\1\0" === Header HEADERS 0 ""
  , readFrame (keep 0) "" === Kept "" ""
  , betweenFrames (keep 0) === False
  , map betweenFrames [pass 0, skip 0] === [True, True]
  , readFrame (keep maxBound) "abc" =/= Kept "abc" "" ]

prop_slice :: Property
prop_slice = once $
  let b = "\1\3abcrest" in case run newReader (B.copy b) of
    (SaidHeader _ 3 : SaidKept p : _, _) -> p === "abc"
    other -> counterexample (show other) False
  .&&. case readFrame (keep 3) b of
    Kept p rest -> (p === "\1\3a") .&&. property (p `inside` b) .&&. rest === "bcrest"
    other -> counterexample (show other) False

prop_settings :: Property
prop_settings = conjoin
  [ once $ readSettings "" === Right []
  , once $ readSettings (pairs [(6, 32768), (0x21, maxVarint), (1, 0), (7, 0)]) === Right [(6, 32768), (0x21, maxVarint), (1, 0), (7, 0)]
  , once $ readSettings (pairs [(6, 1), (0x21, 1), (6, 1)]) === Left (SettingTwice 6)
  , once $ conjoin [ readSettings (pairs [(6, 1), (k, 0)]) === Left (SettingFromHTTP2 k) | k <- [2 .. 5] ]
  , once $ conjoin [ readSettings (pairs [(k, 9)]) === Right [(k, 9)] | k <- [0, 1, 6, 7, 8] ]
  -- every cut that is not between two settings
  , forAll (listOf ((,) <$> choose (0x100, maxVarint) <*> choose (0, maxVarint))) $ \ss ->
      let ends = scanl (+) 0 [varintLength k + varintLength v | (k, v) <- ss]
      in length (distinct (map fst ss)) == length ss ==>
         conjoin [ (either show (show . length) (readSettings (B.take i (pairs ss))))
                     === maybe (show SettingsCut) show (lookup i (zip ends [0 :: Int ..]))
                 | i <- [0 .. B.length (pairs ss)] ] ]
  where
    pairs ss = B.concat [encodeVarint k <> encodeVarint v | (k, v) <- ss]
    distinct = foldr (\x xs -> if x `elem` xs then xs else x : xs) []

prop_ids :: Property
prop_ids = once $ conjoin
  [ readId "\5" === Just 5
  , readId "\x40\5" === Just 5
  , readId "" === Nothing
  , readId "\x40" === Nothing
  , readId "\5\0" === Nothing
  , readPriorityUpdate "\x40\4u=1, i" === Just (4, "u=1, i")
  , readPriorityUpdate "\4" === Just (4, "")
  , readPriorityUpdate "\xC0\4" === Nothing ]

prop_written :: Property
prop_written = forAll (choose (0, 100000)) $ \n -> forAll (choose (0, maxVarint)) $ \sid -> conjoin
  [ readFrame newReader (frameHeader DATA n <> "x") === Header DATA (fromIntegral n) "x"
  , frameHeaderLength HEADERS n === B.length (frameHeader HEADERS n)
  , kept SETTINGS (settingsFrame [(6, sid), (0x21, 7)]) readSettings === Just (Right [(6, sid), (0x21, 7)])
  , kept GOAWAY (goAwayFrame sid) readId === Just (Just sid) ]
  where
    kept :: FrameType -> ByteString -> (ByteString -> a) -> Maybe a
    kept t b f = case readFrame newReader b of
      Header t' len p | t' == t, len == fromIntegral (B.length p) -> Just (f p)
      _ -> Nothing

prop_registry :: Property
prop_registry = once $ conjoin
  [ [DATA, HEADERS, CANCEL_PUSH, SETTINGS, PUSH_PROMISE, GOAWAY, MAX_PUSH_ID, PRIORITY_UPDATE_REQUEST, PRIORITY_UPDATE_PUSH]
      === map FrameType [0, 1, 3, 4, 5, 7, 0xd, 0xF0700, 0xF0701]
  , [t | t <- [0 .. 100], fromHTTP2 (FrameType t)] === [2, 6, 8, 9]
  , [NoError, GeneralProtocolError, InternalError, StreamCreationError, ClosedCriticalStream, FrameUnexpected, FrameError
    , ExcessiveLoad, IdError, SettingsError, MissingSettings, RequestRejected, RequestCancelled, RequestIncomplete
    , MessageError, ConnectError, VersionFallback] === map ErrorCode [0x100 .. 0x110]
  , [DecompressionFailed, EncoderStreamError, DecoderStreamError] === map ErrorCode [0x200 .. 0x202]
  , length [() | c <- [0 .. 0x300], Just n <- [errorName (ErrorCode c)], any (`isPrefixOf` n) ["H3_", "QPACK_"]] === 20
  , show (ErrorCode 0x21) === "ErrorCode 33" ]
