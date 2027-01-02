{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Octets that are kept for long, and the buffers that they are slices of
-- (the space-leak review's L-11).
module Hyperdrive.HTTP3.Slice
  ( owned
  , bufferLength
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import GHC.Exts (Int(..), MutableByteArray#, RealWorld, getSizeofMutableByteArray#)
import GHC.ForeignPtr (ForeignPtr(..), ForeignPtrContents(..))
import GHC.IO (IO(..), unsafeDupablePerformIO)

-- | The same octets, copied if they are less than a quarter of their
-- buffer: so what is kept holds at most four times its length.
owned :: ByteString -> ByteString
owned bs = case bufferLength bs of
  Just n | 4 * B.length bs < n -> B.copy bs
  _ -> bs

-- | The length of the buffer on GHC's heap that a string is a slice of;
-- 'Nothing' for one elsewhere, as a literal is, or memory that C gave.
bufferLength :: ByteString -> Maybe Int
bufferLength bs = case BI.toForeignPtr0 bs of
  (ForeignPtr _ (PlainPtr buffer), _)    -> Just (size buffer)
  (ForeignPtr _ (MallocPtr buffer _), _) -> Just (size buffer)
  _                                      -> Nothing
  where
    -- such a buffer never changes its size
    size :: MutableByteArray# RealWorld -> Int
    size buffer = unsafeDupablePerformIO (IO (\s -> case getSizeofMutableByteArray# buffer s of (# s', n #) -> (# s', I# n #)))
