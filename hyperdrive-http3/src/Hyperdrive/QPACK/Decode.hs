-- | Decoding QPACK's encoded field sections (RFC 9204, Section 4.5)
-- without a dynamic table: we advertise a capacity of 0, so that a
-- section may refer to the static table only (docs/quic-design.md, "Step
-- 7", "QPACK").
--
-- A section is decoded whole. The decoder checks only QPACK; whether the
-- names and values make a valid request is for the mapping of fields to
-- a request. Strings that are not Huffman-coded are slices of the input.
module Hyperdrive.QPACK.Decode
  ( Section(..)
  , decodeSection
  , DecodeError(..)
  , ErrorScope(..)
  , errorScope
  ) where

import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Hyperdrive.HPACK.Huffman (HuffmanError, decodeHuffman)
import Hyperdrive.HPACK.Integer (DecodedInteger(..), decodeInteger)
import Hyperdrive.QPACK.Static (staticEntry)

data Section
  = Fields [(ByteString, ByteString)]
    -- ^ the field lines, in the order of the section
  | SectionTooLarge
    -- ^ larger than the limits given; what follows was not looked at
  deriving (Eq, Show)

data DecodeError
  = Truncated                 -- ^ the section ends inside its prefix, or a field line
  | IntegerTooLarge           -- ^ an integer of more than 62 bits (Section 4.1.1)
  | InsertCountNotZero        -- ^ a Required Insert Count: we have no dynamic table (Section 4.5.1.1)
  | BaseNegative              -- ^ a Sign bit of 1 with a Required Insert Count of 0 (Section 4.5.1.2)
  | DynamicReference          -- ^ a reference to the dynamic table (Section 2.2.3)
  | StaticIndexOutOfRange !Int -- ^ Section 3.1
  | BadHuffman !HuffmanError  -- ^ RFC 7541, Section 5.2
  deriving (Eq, Show)

-- | What an error ends. Each is a QPACK_DECOMPRESSION_FAILED.
data ErrorScope = ConnectionScope | StreamScope
  deriving (Eq, Show)

-- = https://www.rfc-editor.org/rfc/rfc9204#section-7.4
-- # If an implementation encounters a value larger than it is able to
-- # decode, this MUST be treated as a stream error of type
-- # QPACK_DECOMPRESSION_FAILED if on a request stream or a connection
-- # error of the appropriate type if on the encoder or decoder stream.

-- | A value larger than we can decode ends the stream, and all else the
-- connection. An index that is too large is that before it is a
-- reference to either table.
errorScope :: DecodeError -> ErrorScope
errorScope IntegerTooLarge = StreamScope
errorScope _ = ConnectionScope

-- | Decode one field section, given the largest to return: its size, as
-- RFC 9114 Section 4.2.2 measures it (each field's name and value and
-- 32), and its number of field lines. The decoder stops at the field
-- line that goes past either.
decodeSection :: Int -> Int -> ByteString -> Either DecodeError Section
decodeSection maxSize maxFields bs = do
  -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.5.1.1
  -- # If the decoder encounters a value
  -- # of EncodedInsertCount that could not have been produced by a
  -- # conformant encoder, it MUST treat this as a connection error of type
  -- # QPACK_DECOMPRESSION_FAILED.
  --
  -- With a capacity of 0 (so MaxEntries is 0) that is every value but 0.
  (count, i1) <- integer 8 bs 0
  -- = https://www.rfc-editor.org/rfc/rfc9204#section-2.2.1
  -- # If it encounters a Required Insert Count smaller than expected, it
  -- # MUST treat this as a connection error of type
  -- # QPACK_DECOMPRESSION_FAILED; see Section 2.2.3.
  --
  -- = https://www.rfc-editor.org/rfc/rfc9204#section-2.1.2
  -- # If a decoder encounters more blocked streams than it promised to
  -- # support, it MUST treat this as a connection error of type
  -- # QPACK_DECOMPRESSION_FAILED.
  if count /= 0 then Left InsertCountNotZero else do
    -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.5.1.2
    -- # An endpoint MUST treat a field block
    -- # with a Sign bit of 1 as invalid if the value of Required Insert Count
    -- # is less than or equal to the value of Delta Base.
    --
    -- The Delta Base itself may be anything: nothing refers to it.
    (_, i2) <- integer 7 bs i1
    -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.5.1.2
    -- # The value of Base MUST NOT be negative.
    if BU.unsafeIndex bs i1 .&. 0x80 /= 0 then Left BaseNegative
      else fieldLines maxSize maxFields bs i2 []

-- i: the next octet; size and count: what is left of the limits; acc:
-- the field lines, last first
--
-- = https://www.rfc-editor.org/rfc/rfc9204#section-2.2
-- # The decoder MUST emit field lines in the order their representations
-- # appear in the encoded field section.
fieldLines :: Int -> Int -> ByteString -> Int -> [(ByteString, ByteString)] -> Either DecodeError Section
fieldLines !size !count !bs !i acc
  | i >= B.length bs = Right (Fields (reverse acc))
  | b .&. 0x80 /= 0 = do
      -- an indexed field line (Section 4.5.2): 1, T, a 6-bit prefix
      (ix, i') <- integer 6 bs i
      (n, v) <- entry 0x40 ix
      field i' n v
  | b .&. 0x40 /= 0 = do
      -- a literal with a name reference (Section 4.5.4): 01, N, T, a 4-bit prefix
      (ix, i') <- integer 4 bs i
      (n, _) <- entry 0x10 ix
      (v, i'') <- string 7 bs i'
      field i'' n v
  | b .&. 0x20 /= 0 = do
      -- a literal with a literal name (Section 4.5.6): 001, N, H, a 3-bit prefix
      (n, i') <- string 3 bs i
      (v, i'') <- string 7 bs i'
      field i'' n v
  -- post-Base references (Sections 4.5.3 and 4.5.5): always to the
  -- dynamic table
  | otherwise = Left DynamicReference
  where
    b = BU.unsafeIndex bs i
    -- = https://www.rfc-editor.org/rfc/rfc9204#section-2.2.3
    -- # If the decoder encounters a reference in a field line representation
    -- # to a dynamic table entry that has already been evicted or that has an
    -- # absolute index greater than or equal to the declared Required Insert
    -- # Count (Section 4.5.1), it MUST treat this as a connection error of
    -- # type QPACK_DECOMPRESSION_FAILED.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9204#section-3.1
    -- # When the decoder encounters an invalid static table index in a field
    -- # line representation, it MUST treat this as a connection error of type
    -- # QPACK_DECOMPRESSION_FAILED.
    entry t ix
      | b .&. t == 0 = Left DynamicReference
      | otherwise = maybe (Left (StaticIndexOutOfRange ix)) Right (staticEntry ix)
    field i' n v
      | size' < 0 || count == 0 = Right SectionTooLarge
      | otherwise = fieldLines size' (count - 1) bs i' ((n, v) : acc)
      where size' = size - B.length n - B.length v - 32

-- an integer with an n-bit prefix at the offset, and the offset after it
--
-- = https://www.rfc-editor.org/rfc/rfc9204#section-4.1.1
-- # QPACK implementations MUST be able to decode integers up to and
-- # including 62 bits long.
--
-- = https://www.rfc-editor.org/rfc/rfc9204#section-7.4
-- # These limits SHOULD be large enough to process the largest individual
-- # field the HTTP implementation can be configured to accept.
integer :: Int -> ByteString -> Int -> Either DecodeError (Int, Int)
integer n bs i = case decodeInteger n bs i of
  Decoded v i' -> Right (v, i')
  Incomplete -> Left Truncated
  TooLarge -> Left IntegerTooLarge

-- | A string literal (Section 4.1.2) at the offset, whose length has an
-- n-bit prefix below the Huffman flag: the string, and the offset after it.
-- A length past the section's end is an error before anything is
-- allocated, so that the string takes at most 8/5 of the octets received.
string :: Int -> ByteString -> Int -> Either DecodeError (ByteString, Int)
string n bs i = do
  (len, i') <- integer n bs i
  if len > B.length bs - i' then Left Truncated else do
    let raw = BU.unsafeTake len (BU.unsafeDrop i' bs)
        huffman = BU.unsafeIndex bs i .&. (2 ^ n) /= 0
    s <- if huffman then either (Left . BadHuffman) Right (decodeHuffman raw) else Right raw
    pure (s, i' + len)
