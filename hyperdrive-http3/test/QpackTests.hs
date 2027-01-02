{-# LANGUAGE OverloadedStrings #-}
module QpackTests (qpackTests, Line(..), Coding(..), genLines, renderLine, genFields, damaged) where

import Control.Exception (evaluate)
import Data.Bits (shiftR, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Word (Word8)
import Hyperdrive.HPACK.Huffman
import Hyperdrive.HPACK.Integer
import Hyperdrive.HPACK.NeverIndexed (neverIndexedNames)
import Hyperdrive.QPACK.Decode
import Hyperdrive.QPACK.Encode
import Hyperdrive.QPACK.Static
import RFC9204
import System.Mem (getAllocationCounter)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

qpackTests :: String -> TestTree
qpackTests text = testGroup "QPACK (RFC 9204)"
  [ testProperty "the static table is Appendix A's" $ once $
      [ (i, C.unpack n, C.unpack v) | (i, (n, v)) <- zip [0 ..] staticTable ] === staticTableRows text
  , testProperty "an index outside it is no entry" $ once $
      map staticEntry [-1, 0, 98, 99] === [Nothing, Just (":authority", ""), Just ("x-frame-options", "sameorigin"), Nothing]
  , testProperty "Appendix B.1's example, decoded" $ once $
      decode (B.pack (exampleB1 text)) === Right (Fields [(":path", "/index.html")])
  , testProperty "every representation decodes to its field, however its strings are coded" prop_decodes
  , testProperty "a section cut short: the lines before, or an error for the connection" prop_cut
  , testProperty "each error, and what it ends" prop_errors
  , testProperty "a size and a number of fields at the limit, and one over" prop_limits
  , testProperty "nothing after the limits is looked at" prop_stops
  , testProperty "what 32 KiB of the shortest lines allocates" prop_manyLines
  , testProperty "a declared length of 2^62 - 1 allocates nothing" prop_declared
  , testProperty "what the encoder writes, the decoder reads" prop_roundTrip
  , testProperty "the encoder's choices: the table, then the shorter string; N for the names never indexed" prop_choices
  , testProperty "the encoder's octets, by example" prop_examples
  ]

decode :: ByteString -> Either DecodeError Section
decode = decodeSection maxBound maxBound

------------------------------------------------------------------------------
-- field sections written out by the tests
------------------------------------------------------------------------------

data Coding = Raw | Huffman
  deriving (Eq, Show)

-- | The representations that refer to no dynamic table, with the N bit.
data Line
  = IndexedStatic Int
  | StaticName Bool Int Coding ByteString
  | Literal Bool Coding ByteString Coding ByteString
  deriving (Eq, Show)

renderLine :: Line -> ByteString
renderLine (IndexedStatic i) = encodeInteger 6 0xC0 i
renderLine (StaticName n i c v) = encodeInteger 4 (0x50 .|. (if n then 0x20 else 0)) i <> renderString 7 0 c v
renderLine (Literal n cn name cv v) = renderString 3 (0x20 .|. (if n then 0x10 else 0)) cn name <> renderString 7 0 cv v

renderString :: Int -> Word8 -> Coding -> ByteString -> ByteString
renderString n high Raw s = encodeInteger n high (B.length s) <> s
renderString n high Huffman s = let h = encodeHuffman s in encodeInteger n (high .|. 2 ^ n) (B.length h) <> h

fieldOf :: Line -> (ByteString, ByteString)
fieldOf (IndexedStatic i) = staticTable !! i
fieldOf (StaticName _ i _ v) = (fst (staticTable !! i), v)
fieldOf (Literal _ _ n _ v) = (n, v)

section :: [Line] -> ByteString
section ls = "\0\0" <> B.concat (map renderLine ls)

genString :: Gen ByteString
genString = oneof
  [ C.pack <$> listOf (elements "abcdefghijklmnopqrstuvwxyz0123456789-/=;. ")
  , B.pack <$> listOf arbitrary
  , (\n -> C.replicate n 'a') <$> elements [6, 7, 8, 126, 127, 128, 300] ]

genLines :: Gen [Line]
genLines = listOf (oneof
  [ IndexedStatic <$> choose (0, 98)
  , StaticName <$> arbitrary <*> choose (0, 98) <*> coding <*> genString
  , Literal <$> arbitrary <*> coding <*> genString <*> coding <*> genString ])
  where coding = elements [Raw, Huffman]

-- | Names and values, many of them the static table's.
genFields :: Gen [(ByteString, ByteString)]
genFields = listOf (oneof
  [ elements staticTable
  , (,) <$> elements (map fst staticTable) <*> genString
  , (,) <$> elements neverIndexedNames <*> genString
  , (,) <$> (C.pack <$> listOf1 (elements "abcdefghijklmnopqrstuvwxyz-")) <*> genString ])

-- | One octet changed, or the end cut off.
damaged :: ByteString -> Gen ByteString
damaged b = oneof
  [ (\i -> B.take i b) <$> choose (0, B.length b)
  , do i <- choose (0, max 0 (B.length b - 1))
       x <- arbitrary
       pure (B.take i b <> B.singleton x <> B.drop (i + 1) b) ]

-- = https://www.rfc-editor.org/rfc/rfc9204#section-2.2
-- # The decoder MUST emit field lines in the order their representations
-- # appear in the encoded field section.
prop_decodes :: Property
prop_decodes = forAll genLines $ \ls -> forAll prefix $ \p ->
  decode (p <> B.drop 2 (section ls)) === Right (Fields (map fieldOf ls))
  where
    -- "can use any value for the Base" (Section 4.5.1.2)
    prefix = (\d -> "\0" <> encodeInteger 7 0 d) <$> oneof [pure 0, choose (0, 1000), pure maxInteger]

prop_cut :: Property
prop_cut = forAll genLines $ \ls ->
  let whole = section ls
      ends = scanl (+) 2 (map (B.length . renderLine) ls)
  in conjoin
       [ counterexample ("cut at " ++ show i) $ case decode (B.take i whole) of
           Right (Fields fs) -> i `elem` ends .&&. fs === map fieldOf (take (length (takeWhile (< i) ends)) ls)
           Right SectionTooLarge -> property False
           Left e -> i `notElem` ends .&&. e === Truncated .&&. errorScope e === ConnectionScope
       | i <- [0 .. B.length whole] ]

prop_errors :: Property
prop_errors = once $ conjoin
  [ counterexample (show bytes) (either (\e -> Just (e, errorScope e)) (const Nothing) (decode (B.pack bytes)) === Just (e', s))
  | (bytes, e', s) <-
      [ ([], Truncated, ConnectionScope)
      , ([0], Truncated, ConnectionScope)
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.5.1.1
      -- # If the decoder encounters a value of EncodedInsertCount that could
      -- # not have been produced by a conformant encoder, it MUST treat this
      -- # as a connection error of type QPACK_DECOMPRESSION_FAILED.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-2.2.1
      -- # If it encounters a Required Insert Count smaller than expected, it
      -- # MUST treat this as a connection error of type
      -- # QPACK_DECOMPRESSION_FAILED; see Section 2.2.3.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-2.1.2
      -- # If a decoder encounters more blocked streams than it promised to
      -- # support, it MUST treat this as a connection error of type
      -- # QPACK_DECOMPRESSION_FAILED.
      , ([1, 0], InsertCountNotZero, ConnectionScope)
      , ([0x80, 0], InsertCountNotZero, ConnectionScope)
      , ([0xFF, 0, 0], InsertCountNotZero, ConnectionScope)
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.5.1.2
      -- # An endpoint MUST treat a field block with a Sign bit of 1 as
      -- # invalid if the value of Required Insert Count is less than or
      -- # equal to the value of Delta Base.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.5.1.2
      -- # The value of Base MUST NOT be negative.
      , ([0, 0x80], BaseNegative, ConnectionScope)
      , ([0, 0x85], BaseNegative, ConnectionScope)
      -- dynamic table: indexed, name reference, and the two post-Base
      , ([0, 0, 0x80], DynamicReference, ConnectionScope)
      , ([0, 0, 0x40, 0], DynamicReference, ConnectionScope)
      , ([0, 0, 0x60, 0], DynamicReference, ConnectionScope)
      , ([0, 0, 0x10], DynamicReference, ConnectionScope)
      , ([0, 0, 0x00, 0], DynamicReference, ConnectionScope)
      -- 99: one past the static table
      --
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-3.1
      -- # When the decoder encounters an invalid static table index in a
      -- # field line representation, it MUST treat this as a connection
      -- # error of type QPACK_DECOMPRESSION_FAILED.
      , ([0, 0, 0xFF, 36], StaticIndexOutOfRange 99, ConnectionScope)
      , ([0, 0, 0x5F, 84, 0], StaticIndexOutOfRange 99, ConnectionScope)
      , ([0, 0, 0x51, 0x81, 0x00], BadHuffman PaddingNotEOS, ConnectionScope)
      -- a whole EOS in a value
      , ([0, 0, 0x51, 0x84, 0xFF, 0xFF, 0xFF, 0xFF], BadHuffman ContainsEOS, ConnectionScope)
      , ([0, 0, 0x29, 0xFF, 0], BadHuffman PaddingTooLong, ConnectionScope)
      , ([0, 0, 0x51, 0x02, 0x61], Truncated, ConnectionScope)
      , ([0, 0, 0xFF] ++ tooLarge, IntegerTooLarge, StreamScope)
      -- to the dynamic table, were it not too large
      , ([0, 0, 0xBF] ++ tooLarge, IntegerTooLarge, StreamScope)
      , ([0, 0, 0x4F] ++ tooLarge, IntegerTooLarge, StreamScope)
      , ([0, 0, 0x51, 0x7F] ++ tooLarge, IntegerTooLarge, StreamScope)
      , ([0xFF] ++ tooLarge, IntegerTooLarge, StreamScope)
      , ([0, 0x7F] ++ tooLarge, IntegerTooLarge, StreamScope) ] ]
  where tooLarge = replicate 9 0xFF ++ [0]

sizeOf :: [(ByteString, ByteString)] -> Int
sizeOf fs = sum [B.length n + B.length v + 32 | (n, v) <- fs]

prop_limits :: Property
prop_limits = forAll (genLines `suchThat` (not . null)) $ \ls ->
  let fs = map fieldOf ls
      b = section ls
  in conjoin
       [ decodeSection (sizeOf fs) (length fs) b === Right (Fields fs)
       , decodeSection (sizeOf fs - 1) (length fs) b === Right SectionTooLarge
       , decodeSection (sizeOf fs) (length fs - 1) b === Right SectionTooLarge ]

prop_stops :: Property
prop_stops = once $ conjoin
  [ decodeSection maxBound 1 ("\0\0" <> B.replicate 2 0xD1 <> "\x80") === Right SectionTooLarge
  , decodeSection 50 9 ("\0\0" <> B.replicate 2 0xD1 <> "\x80") === Right SectionTooLarge
  , decodeSection maxBound 2 ("\0\0" <> B.replicate 2 0xD1 <> "\x80") === Left DynamicReference ]

-- 32,766 one-octet lines, with no limit to stop at: in proportion to them
prop_manyLines :: Property
prop_manyLines = once $ ioProperty $ do
  let input = "\0\0" <> B.replicate 32766 0xD1
  _ <- evaluate (B.length input)
  before <- getAllocationCounter
  n <- evaluate (either (const 0) (\s -> case s of Fields fs -> length fs; SectionTooLarge -> 0) (decode input))
  after' <- getAllocationCounter
  pure (n === 32766 .&&. counterexample (show (before - after')) (before - after' < 32766 * 500))

prop_declared :: Property
prop_declared = once $ ioProperty $ do
  let long high n = encodeInteger n high maxInteger
      inputs = [ "\0\0\x51" <> long 0x80 7, "\0\0\x51" <> long 0 7, "\0\0" <> long 0x28 3
               , long 0 8, "\0" <> long 0 7 ]
  _ <- evaluate (sum (map B.length inputs))
  before <- getAllocationCounter
  outcomes <- mapM (evaluate . decode) inputs
  after' <- getAllocationCounter
  pure (outcomes === replicate 3 (Left Truncated) ++ [Left InsertCountNotZero, Right (Fields [])] .&&. counterexample (show (before - after')) (before - after' < 10000))

prop_roundTrip :: Property
prop_roundTrip = forAll genFields $ \fs -> decode (encodeSection fs) === Right (Fields fs)

-- each field's octets, by the rules written out again
--
-- = https://www.rfc-editor.org/rfc/rfc9204#section-2.1
-- # An encoder MUST emit field representations in the order they appear in
-- # the input field section.
--
-- = https://www.rfc-editor.org/rfc/rfc9204#section-4.5.4
-- # When the 'N' bit is set, the encoded field line MUST always be encoded
-- # with a literal representation.
prop_choices :: Property
prop_choices = forAll genFields $ \fs -> encodeSection fs === section (map choice fs)
  where
    choice (n, v)
      | not never, (i : _) <- [i | (i, f) <- zip [0 ..] staticTable, f == (n, v)] = IndexedStatic i
      | (i : _) <- [i | (i, (n', _)) <- zip [0 ..] staticTable, n' == n] = StaticName never i (shorter v) v
      | otherwise = Literal never (shorter n) n (shorter v) v
      where never = n `elem` (["set-cookie", "www-authenticate", "proxy-authenticate", "authentication-info"] :: [ByteString])
    shorter s = if (sum [codeLengths !! fromIntegral o | o <- B.unpack s] + 7) `shiftR` 3 < B.length s then Huffman else Raw

prop_examples :: Property
prop_examples = once $ conjoin
  [ encodeSection [] === "\0\0"
  , encodeSection [(":status", "200")] === B.pack [0, 0, 0xD9]
  -- index 63 does not fit the 6-bit prefix
  , encodeSection [(":status", "100")] === B.pack [0, 0, 0xFF, 0]
  , encodeSection [("set-cookie", "")] === B.pack [0, 0, 0x7E, 0]
  , encodeSection [("server", "!")] === B.pack [0, 0, 0x5F, 77, 1, 0x21]
  , encodeSection [("x", "!")] === B.pack [0, 0, 0x21, 0x78, 1, 0x21] ]
