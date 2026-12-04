-- | ngtcp2's codecs through test-ngtcp2/shim.c, as records to compare
-- with ours.
module Shim
  ( Rec(..)
  , ngtcp2Frames
  , ngtcp2TransportParameters
  , ngtcp2Header
  , readRecs
  ) where

import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.Word (Word64, Word8)
import Foreign.C.Types (CInt(..), CSize(..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import System.IO.Unsafe (unsafePerformIO)

-- | A decoded frame, transport parameters, or header: a type, integer
-- fields and octet strings (the layout is in shim.c).
data Rec = Rec { recType :: !Word64, recFields :: ![Word64], recBlobs :: ![ByteString] }
  deriving (Eq, Ord, Show)

foreign import ccall unsafe "hdq_frames"
  c_frames :: Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> Ptr CSize -> IO CInt
foreign import ccall unsafe "hdq_transport_params"
  c_transport_params :: Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> Ptr CSize -> IO CInt
foreign import ccall unsafe "hdq_header"
  c_header :: Ptr Word8 -> CSize -> CSize -> Ptr Word8 -> CSize -> Ptr CSize -> IO CInt

-- | Calls a shim function with the input and an output buffer; the
-- result code and the records written.
call :: (Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> Ptr CSize -> IO CInt) -> ByteString -> (Int, [Rec])
call f input = unsafePerformIO $
  BU.unsafeUseAsCStringLen (if B.null input then B.singleton 0 else input) $ \(p, _) ->
    allocaBytes cap $ \out -> alloca $ \outLen -> do
      rc <- f (castPtr p) (fromIntegral (B.length input)) out (fromIntegral cap) outLen
      n <- peek outLen
      bs <- B.packCStringLen (castPtr out, fromIntegral n)
      pure (fromIntegral rc, readRecs bs)
  where cap = 32 * B.length input + 4096

-- | The frames of a payload, or ngtcp2's rejection (shim.c's HDQ_ codes).
ngtcp2Frames :: ByteString -> Either Int [Rec]
ngtcp2Frames bs = case call c_frames bs of
  (rc, recs) | rc >= 0 -> Right recs
             | otherwise -> Left rc

ngtcp2TransportParameters :: ByteString -> Either Int Rec
ngtcp2TransportParameters bs = case call c_transport_params bs of
  (0, [r]) -> Right r
  (rc, _) -> Left rc

ngtcp2Header :: Int -> ByteString -> Either Int Rec
ngtcp2Header dcidLen bs = case call (\p n -> c_header p n (fromIntegral dcidLen)) bs of
  (0, [r]) -> Right r
  (rc, _) -> Left rc

readRecs :: ByteString -> [Rec]
readRecs bs
  | B.null bs = []
  | otherwise =
      let ty = u64 bs
          nf = fromIntegral (B.index bs 8)
          fields = [ u64 (B.drop (9 + 8 * i) bs) | i <- [0 .. nf - 1] ]
          rest = B.drop (9 + 8 * nf) bs
          nb = fromIntegral (B.index rest 0)
          (blobs, rest') = blobsOf nb (B.drop 1 rest)
      in Rec ty fields blobs : readRecs rest'
  where
    u64 = B.foldl' (\a b -> a `shiftL` 8 .|. fromIntegral b) 0 . B.take 8
    blobsOf :: Int -> ByteString -> ([ByteString], ByteString)
    blobsOf 0 r = ([], r)
    blobsOf k r =
      let n = fromIntegral (u64 (B.replicate 4 0 <> B.take 4 r))
          (more, r') = blobsOf (k - 1) (B.drop (4 + n) r)
      in (B.take n (B.drop 4 r) : more, r')
