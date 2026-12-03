-- | Variable-length integers (RFC 9000, Section 16): the sample
-- encodings of Appendix A.1, read from the RFC's text, and properties
-- over the whole range.
module VarintTests (varintTests, appendixA1) where

import Data.Bits (shiftL, shiftR)
import qualified Data.ByteString as B
import Data.Char (isDigit, isHexDigit)
import Data.List (isPrefixOf)
import Data.Maybe (listToMaybe)
import Data.Word (Word64, Word8)
import Hyperdrive.QUIC.Varint
import Numeric (readHex)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

varintTests :: String -> TestTree
varintTests rfc = testGroup "Varint (RFC 9000 Section 16)"
  [ testProperty "Appendix A.1's sample encodings, read from the RFC" (once (samples rfc))
  , testProperty "the shortest encoding decodes to the value" prop_roundTrip
  , testProperty "the shortest encoding is the shortest of the four lengths" prop_shortest
  , testProperty "any longer length decodes to the same value" prop_longer
  , testProperty "the two high bits give the length" prop_prefix
  , testProperty "a truncated integer is incomplete, at any offset" prop_truncated
  , testProperty "octets after the integer change nothing" prop_trailing
  ]

-- | (encoding, value) pairs from Appendix A.1's paragraph, which reads
-- "the eight-byte sequence 0xc2197c5eff14e88c decodes to the decimal
-- value 151,288,809,941,952,652; ... and the single byte 0x25 decodes
-- to 37 (as does the two-byte sequence 0x4025)".
appendixA1 :: String -> [(B.ByteString, Word64)]
appendixA1 rfc = go Nothing (tokens paragraph)
  where
    paragraph = unwords (takeWhile (not . ("A.2." `isPrefixOf`))
      (dropWhile (not . ("   For example, the eight-byte" `isPrefixOf`)) (lines rfc)))
    tokens = words . map (\c -> if c `elem` ";()." then ' ' else c)
    go prev (t : rest)
      | Just bs <- hexToken t = case decodesTo rest of
          Just (v, more) -> (bs, v) : go (Just v) more
          -- "(as does the two-byte sequence 0x4025)": the value before
          Nothing | Just v <- prev -> (bs, v) : go prev rest
                  | otherwise -> go prev rest
      | otherwise = go prev rest
    go _ [] = []
    decodesTo ("decodes" : "to" : rest) = case dropWhile (not . isNumber) rest of
      (n : more) -> Just (read (filter isDigit n), more)
      [] -> Nothing
    decodesTo _ = Nothing
    isNumber w = any isDigit w && all (\c -> isDigit c || c == ',') w
    hexToken t
      | "0x" `isPrefixOf` t, h <- drop 2 t, not (null h), all isHexDigit h, even (length h) = Just (hex h)
      | otherwise = Nothing
    hex (a : b : r) = case readHex [a, b] of
      [(v, "")] -> B.cons v (hex r)
      _ -> error "hex"
    hex _ = B.empty

samples :: String -> Property
samples rfc =
  let pairs = appendixA1 rfc
  in counterexample (show pairs) $
       length pairs === 5
       .&&. conjoin [ decodeVarint bs 0 === Decoded v (B.length bs) | (bs, v) <- pairs ]
       .&&. conjoin [ encodeVarintLength (B.length bs) v === bs | (bs, v) <- pairs ]

-- | Values weighted toward the four lengths' edges.
newtype V = V Word64 deriving Show

instance Arbitrary V where
  arbitrary = V <$> oneof
    [ choose (0, maxVarint)
    , elements (concat [ [e - 1, e, e + 1] | b <- [6, 14, 30], let e = 1 `shiftL` b ] ++ [0, 1, maxVarint - 1, maxVarint])
    , (\b -> 1 `shiftL` b - 1) <$> choose (1, 62) ]
  shrink (V v) = V <$> shrink v

prop_roundTrip :: V -> Property
prop_roundTrip (V v) = let bs = encodeVarint v in decodeVarint bs 0 === Decoded v (B.length bs)

prop_shortest :: V -> Property
prop_shortest (V v) =
  let fits n = v < 1 `shiftL` (8 * n - 2)
  in Just (B.length (encodeVarint v)) === listToMaybe [ n | n <- [1, 2, 4, 8], fits n ]
     .&&. varintLength v === B.length (encodeVarint v)

prop_longer :: V -> Property
prop_longer (V v) = conjoin
  [ decodeVarint (encodeVarintLength n v) 0 === Decoded v n | n <- [1, 2, 4, 8], n >= varintLength v ]

prop_prefix :: V -> Property
prop_prefix (V v) = conjoin
  [ fromIntegral (B.head (encodeVarintLength n v) `shiftR` 6) === (lg :: Word8)
  | (lg, n) <- zip [0 ..] [1, 2, 4, 8], n >= varintLength v ]

prop_truncated :: V -> Property
prop_truncated (V v) = forAll (choose (0, 4)) $ \off ->
  let bs = encodeVarint v
      pre = B.replicate off 0xff
  in conjoin [ decodeVarint (pre <> B.take k bs) off === Incomplete | k <- [0 .. B.length bs - 1] ]
     .&&. decodeVarint (pre <> bs) off === Decoded v (off + B.length bs)
     .&&. decodeVarint bs (-1) === Incomplete

prop_trailing :: V -> [Word8] -> Property
prop_trailing (V v) rest =
  let bs = encodeVarint v in decodeVarint (bs <> B.pack rest) 0 === Decoded v (B.length bs)
