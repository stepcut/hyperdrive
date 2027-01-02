{-# LANGUAGE OverloadedStrings #-}
-- | Encoding QPACK field sections (RFC 9204, Section 4.5) with the
-- static table only (docs/quic-design.md, "Step 7", "QPACK"): a field that is
-- an entry of it is sent as its index, any other as a literal, with the
-- name from the table if it is there. A string is Huffman-coded only
-- when that is strictly shorter, as in HPACK (H3).
--
-- The fields that HPACK's encoder never indexes (H2) are always literals
-- here too, with the N bit, which tells an intermediary not to put them in
-- a table either (Section 7.1.3).
--
-- Names must already be in lower case: that is the response mapping's
-- job.
module Hyperdrive.QPACK.Encode
  ( encodeSection
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.Bits ((.|.))
import Data.Word (Word8)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (poke)
import Hyperdrive.HPACK.Huffman (huffmanLength, pokeHuffman)
import Hyperdrive.HPACK.Integer (integerLength, pokeInteger)
import Hyperdrive.HPACK.NeverIndexed (neverIndexedNames)
import Hyperdrive.QPACK.Static (findField, findName)

-- a field line: an entry; or the pattern of a literal's first octet, and
-- its name's index or its name, and its value
data Line
  = Indexed !Int
  | NameReference !Word8 !Int !Str
  | LiteralName !Word8 !Str !Str

-- a string, whether it is Huffman-coded, and its length when encoded
data Str = Str !Bool !Int !ByteString

str :: ByteString -> Str
str s
  | h < B.length s = Str True h s
  | otherwise = Str False (B.length s) s
  where h = huffmanLength s

-- = https://www.rfc-editor.org/rfc/rfc9204#section-4.5.4
-- # When the 'N' bit is set, the encoded field line MUST always be encoded
-- # with a literal representation.
line :: (ByteString, ByteString) -> Line
line (n, v)
  | not never, Just i <- findField n v = Indexed i
  | Just i <- findName n = NameReference (if never then 0x70 else 0x50) i (str v)
  | otherwise = LiteralName (if never then 0x30 else 0x20) (str n) (str v)
  where never = n `elem` neverIndexedNames

lineLength :: Line -> Int
lineLength (Indexed i) = integerLength 6 i
lineLength (NameReference _ i v) = integerLength 4 i + strLength 7 v
lineLength (LiteralName _ n v) = strLength 3 n + strLength 7 v

strLength :: Int -> Str -> Int
strLength prefix (Str _ len _) = integerLength prefix len + len

-- | Encode a field list as one section, in its order. It refers to no
-- dynamic table, so its prefix is a Required Insert Count and a Base of 0.
--
-- = https://www.rfc-editor.org/rfc/rfc9204#section-2.1
-- # An encoder MUST emit field representations in the order they appear in
-- # the input field section.
--
-- = https://www.rfc-editor.org/rfc/rfc9204#section-3.2.3
-- # When the maximum table capacity is zero, the encoder MUST NOT insert
-- # entries into the dynamic table and MUST NOT send any encoder
-- # instructions on the encoder stream.
encodeSection :: [(ByteString, ByteString)] -> ByteString
encodeSection fields = BI.unsafeCreate (2 + sum (map lineLength ls)) $ \p -> do
  poke p (0 :: Word8)
  poke (p `plusPtr` 1) (0 :: Word8)
  pokeLines ls (p `plusPtr` 2)
  where ls = map line fields

pokeLines :: [Line] -> Ptr Word8 -> IO ()
pokeLines [] _ = pure ()
pokeLines (l : ls) p = pokeLine l p >>= pokeLines ls

pokeLine :: Line -> Ptr Word8 -> IO (Ptr Word8)
pokeLine (Indexed i) p = pokeInteger 6 0xC0 i p
pokeLine (NameReference high i v) p = pokeInteger 4 high i p >>= pokeStr 7 0 v
pokeLine (LiteralName high n v) p = pokeStr 3 high n p >>= pokeStr 7 0 v

-- a string whose length has an n-bit prefix, below the Huffman flag and
-- the bits of high
pokeStr :: Int -> Word8 -> Str -> Ptr Word8 -> IO (Ptr Word8)
pokeStr n high (Str huffman len s) p
  | huffman = pokeInteger n (high .|. 2 ^ n) len p >>= pokeHuffman s
  | otherwise = do
      q <- pokeInteger n high len p
      BU.unsafeUseAsCString s $ \src -> copyBytes q (castPtr src) len
      pure (q `plusPtr` len)
