-- | QUIC's variable-length integers (RFC 9000, Section 16).
--
-- RFC 9000, Section 16 (no requirements, so quoted here rather than
-- cited through duvet):
--
-- > The QUIC variable-length integer encoding reserves the two most
-- > significant bits of the first byte to encode the base-2 logarithm of
-- > the integer encoding length in bytes.  The integer value is encoded
-- > on the remaining bits, in network byte order.
--
-- > This means that integers are encoded on 1, 2, 4, or 8 bytes and can
-- > encode 6-, 14-, 30-, or 62-bit values, respectively.
--
-- > Values do not need to be encoded on the minimum number of bytes
-- > necessary, with the sole exception of the Frame Type field; see
-- > Section 12.4.
--
-- So the decoder accepts any of the four lengths, and the frame decoder
-- checks a frame type's length with 'varintLength'.
module Hyperdrive.QUIC.Varint
  ( maxVarint
  , DecodedVarint(..)
  , decodeVarint
  , varintLength
  , pokeVarint
  , pokeVarintLength
  , encodeVarint
  , encodeVarintLength
  ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.Word (Word64, Word8)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (poke)

-- | 2^62 - 1, the largest value (Table 4).
maxVarint :: Word64
maxVarint = 0x3fffffffffffffff

data DecodedVarint
  = Decoded !Word64 !Int   -- ^ the value, and the offset just after it
  | Incomplete             -- ^ the input ends inside the integer
  deriving (Eq, Show)

-- | The integer at an offset. Every value of the first octet is valid:
-- its two high bits give the length, so the only failure is running
-- out of input (Appendix A.1's ReadVarint).
decodeVarint :: ByteString -> Int -> DecodedVarint
decodeVarint bs i
  | i < 0 || i >= B.length bs = Incomplete
  | i + n > B.length bs = Incomplete
  | otherwise = Decoded (go 1 (fromIntegral (b0 .&. 0x3f))) (i + n)
  where
    b0 = BU.unsafeIndex bs i
    n = 1 `shiftL` fromIntegral (b0 `shiftR` 6)
    go k acc
      | k == n = acc
      | otherwise = go (k + 1) (acc `shiftL` 8 .|. fromIntegral (BU.unsafeIndex bs (i + k)))
{-# INLINE decodeVarint #-}

-- | The shortest encoding's length. The value must be at most
-- 'maxVarint'.
varintLength :: Word64 -> Int
varintLength v
  | v < 0x40 = 1
  | v < 0x4000 = 2
  | v < 0x40000000 = 4
  | otherwise = 8
{-# INLINE varintLength #-}

-- | Writes the shortest encoding; returns the pointer just after it.
pokeVarint :: Word64 -> Ptr Word8 -> IO (Ptr Word8)
pokeVarint v = pokeVarintLength (varintLength v) v
{-# INLINE pokeVarint #-}

-- | Writes an encoding of the given length (1, 2, 4 or 8), which must
-- be at least 'varintLength' of the value: for fields written before
-- their value is known, such as a long header's Length.
pokeVarintLength :: Int -> Word64 -> Ptr Word8 -> IO (Ptr Word8)
pokeVarintLength n v p = do
  let prefix = case n of
        1 -> 0x00
        2 -> 0x40
        4 -> 0x80
        _ -> 0xc0
      byte k = fromIntegral (v `shiftR` (8 * (n - 1 - k))) :: Word8
  poke p (byte 0 .|. prefix)
  let go k
        | k == n = pure ()
        | otherwise = poke (p `plusPtr` k) (byte k) >> go (k + 1)
  go 1
  pure (p `plusPtr` n)
{-# INLINE pokeVarintLength #-}

encodeVarint :: Word64 -> ByteString
encodeVarint v = encodeVarintLength (varintLength v) v

encodeVarintLength :: Int -> Word64 -> ByteString
encodeVarintLength n v = BI.unsafeCreate n $ \p -> () <$ pokeVarintLength n v p
