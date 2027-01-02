{-# LANGUAGE OverloadedStrings #-}
-- | Differential tests against nghttp3's QPACK (github.com/ngtcp2/nghttp3)
-- without a dynamic table: the two decoders on the same sections, and
-- each side's encoder read by the other's decoder. Run with
-- scripts/differential-nghttp3; NGHTTP3_SURVEY=N in front prints every
-- kind of disagreement of the decoders in N sections, with a count and
-- the shortest example.
module Main (main) where

import ClientTests (clientTests)
import Control.Monad (forM_, replicateM)
import Data.Bits (shiftL, shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.List (sortOn)
import Data.Word (Word8)
import Foreign.C.Types (CLong(..), CSize(..))
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Ptr (Ptr, castPtr)
import Hyperdrive.HPACK.Huffman (huffmanLength)
import Hyperdrive.HPACK.Integer (encodeInteger)
import Hyperdrive.QPACK.Decode
import Hyperdrive.QPACK.Encode
import QpackTests (damaged, genFields, genLines, renderLine)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

foreign import ccall unsafe "hd_nghttp3_decode"
  c_decode :: Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> IO CLong

foreign import ccall unsafe "hd_nghttp3_encode"
  c_encode :: Ptr Word8 -> Ptr Word8 -> CSize -> IO CLong

-- | Call the shim with an output buffer, larger until it fits.
withOutput :: Int -> (Ptr Word8 -> CSize -> IO CLong) -> IO ByteString
withOutput cap f = do
  fp <- mallocForeignPtrBytes cap
  r <- withForeignPtr fp $ \p -> f p (fromIntegral cap)
  case r of
    -1 -> withOutput (cap * 4) f
    n | n < 0 -> fail ("nghttp3 shim failed: " ++ show n)
      | otherwise -> pure (B.copy (BI.BS fp (fromIntegral n)))

records :: ByteString -> [(Char, ByteString)]
records b
  | B.length b < 5 = []
  | otherwise =
      let n = sum [fromIntegral (B.index b i) `shiftL` (8 * (i - 1)) | i <- [1 .. 4]]
      in (BI.w2c (B.head b), B.take n (B.drop 5 b)) : records (B.drop (5 + n) b)

theirDecode :: ByteString -> Either String [(ByteString, ByteString)]
theirDecode b = unsafePerformIO $ BU.unsafeUseAsCStringLen (b <> "\0") $ \(p, n) ->
  split [] . records <$> withOutput 65536 (c_decode (castPtr p) (fromIntegral (n - 1)))
  where
    split acc (('N', n) : ('V', v) : rest) = split ((n, v) : acc) rest
    split acc (('E', _) : _) = Right (reverse acc)
    split _ (('X', e) : _) = Left (C.unpack e)
    split _ _ = Left "no end to the records"

theirEncode :: [(ByteString, ByteString)] -> Either String ByteString
theirEncode fs = unsafePerformIO $ BU.unsafeUseAsCString (serialized <> "\0") $ \p -> do
  out <- withOutput 65536 (c_encode (castPtr p))
  pure $ case records out of
    [('B', b)] -> Right b
    (_, e) : _ -> Left (C.unpack e)
    [] -> Left "nothing"
  where
    serialized = word32 (length fs) <> B.concat [word32 (B.length n) <> n <> word32 (B.length v) <> v | (n, v) <- fs]
    word32 x = B.pack [fromIntegral (x `shiftR` (8 * i)) | i <- [0 .. 3]]

ourDecode :: ByteString -> Either String [(ByteString, ByteString)]
ourDecode b = case decodeSection maxBound maxBound b of
  Left e -> Left (show e)
  Right (Fields fs) -> Right fs
  Right SectionTooLarge -> Left "too large"

-- | nghttp3 takes names of 256 octets at most, and judges a Huffman-coded
-- one by the most that it can decode to, 8/5 of its octets: limits of its own.
withinTheirs :: [(ByteString, ByteString)] -> Bool
withinTheirs = all (\(n, _) -> B.length n <= 256 && huffmanLength n <= 160)

-- sections whole, and damaged once or twice
genSection :: Gen ByteString
genSection = do
  ls <- genLines
  base <- oneof [pure 0, choose (0, 1000)]
  let b = "\0" <> encodeInteger 7 0 base <> B.concat (map renderLine ls)
  frequency [(1, pure b), (2, damaged b), (1, damaged b >>= damaged), (1, B.pack <$> resize 12 (listOf arbitrary))]

agree :: ByteString -> Bool
agree b = case (ourDecode b, theirDecode b) of
  (Right a, Right c) -> a == c
  (Left _, Left _) -> True
  (Right a, Left e) -> e == "ERR_QPACK_HEADER_TOO_LARGE" && not (withinTheirs a)
  _ -> False

prop_decoders :: Property
prop_decoders = withMaxSuccess 20000 $ forAll genSection $ \b ->
  let ours = ourDecode b
  in cover 20 (either (const True) (const False) ours) "refused" $ cover 20 (either (const False) (const True) ours) "decoded" $
     counterexample ("ours: " ++ show ours ++ "; nghttp3: " ++ show (theirDecode b)) (agree b)

prop_oursToTheirs :: Property
prop_oursToTheirs = withMaxSuccess 2000 $ forAll (genFields `suchThat` withinTheirs) $ \fs -> theirDecode (encodeSection fs) === Right fs

prop_theirsToOurs :: Property
prop_theirsToOurs = withMaxSuccess 2000 $ forAll genFields $ \fs -> case theirEncode fs of
  Left e -> counterexample ("nghttp3's encoder: " ++ e) False
  Right b -> ourDecode b === Right fs

-- | Ours takes no more octets than nghttp3's, but for an empty
-- Set-Cookie: an entry of the table, which nghttp3 sends as its index and we
-- as a literal never to be indexed.
prop_noLonger :: Property
prop_noLonger = withMaxSuccess 2000 $ forAll (filter (/= ("set-cookie", "")) <$> genFields) $ \fs ->
  either (`counterexample` False) (\b -> counterexample (show b) (B.length (encodeSection fs) <= B.length b)) (theirEncode fs)

survey :: Int -> IO ()
survey n = do
  sections <- generate (replicateM n (resize 100 genSection))
  let bad = [ b | b <- sections, not (agree b) ]
  putStrLn (show (length bad) ++ " disagreements in " ++ show n)
  forM_ (take 20 (sortOn B.length bad)) $ \b -> do
    putStrLn (show (B.unpack b))
    putStrLn ("  ours:    " ++ show (ourDecode b))
    putStrLn ("  nghttp3: " ++ show (theirDecode b))

main :: IO ()
main = lookupEnv "NGHTTP3_SURVEY" >>= \s -> case s of
  Just n -> survey (read n)
  Nothing -> defaultMain $ localOption (mkTimeout (300 * 1000000)) $ testGroup "Against nghttp3"
    [ clientTests
    , testProperty "the decoders agree, on whole sections and damaged ones" prop_decoders
    , testProperty "nghttp3 reads what we encode" prop_oursToTheirs
    , testProperty "we read what nghttp3 encodes" prop_theirsToOurs
    , testProperty "our sections are no longer than nghttp3's" prop_noLonger ]
