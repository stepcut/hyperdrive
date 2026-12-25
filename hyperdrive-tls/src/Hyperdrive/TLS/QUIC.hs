-- | QUIC packet protection through AWS-LC (RFC 9001, Section 5;
-- docs/quic-design.md, Q2 and Q4): what the QUIC connection core's
-- crypto shell calls.
--
-- Keys live in C; Haskell holds a handle, freed by a finalizer. The
-- per-packet operations take pointers into the caller's pinned buffer
-- and work in place, so a packet costs two calls to receive (the mask,
-- then the AEAD, with the packet number decided in between by the pure
-- core) and one to send, and allocates nothing (measured in
-- spike/quic-crypto; docs/quic-design.md, step 0).
module Hyperdrive.TLS.QUIC
  ( Suite(..)
  , PacketKeys
  , newPacketKeys
  , nextPacketKeys
  , headerMask
  , openInPlace
  , sealInPlace
  , protectHeader
  , initialSecrets
  , retryIntegrityTag
  , hmacSha256
  , randomBytes
  , adoptPacketKeys
  , freePacketKeys
    -- * For tests
  , unreleasedPacketKeys
  , packetKeysSecret
  , packetKeysExport
  ) where

import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.Word (Word64, Word8)
import Foreign.C.Types (CInt)
import Foreign.ForeignPtr (ForeignPtr, finalizeForeignPtr, mallocForeignPtrBytes, newForeignPtr, withForeignPtr)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import qualified Hyperdrive.TLS.Shim as Shim
import System.IO.Unsafe (unsafePerformIO)

-- | The TLS 1.3 cipher suites QUIC uses (RFC 9001, Section 5.3).
data Suite = AES128GCM | AES256GCM | ChaCha20Poly1305
  deriving (Eq, Show, Enum, Bounded)

suiteCode :: Suite -> CInt
suiteCode s = case s of
  AES128GCM -> 0
  AES256GCM -> 1
  ChaCha20Poly1305 -> 2

-- | One direction's packet-protection key, IV and header-protection
-- key, derived from a traffic secret.
-- Whether 'freePacketKeys' has freed them.
data PacketKeys = PacketKeys !(ForeignPtr Shim.PacketKeys) !(IORef Bool)

-- | Keys made in this process and not yet freed with 'freePacketKeys':
-- those left to the collector stay counted, so a test can see that
-- every key was freed when it should be (coverage audit SH-3).
unreleasedPacketKeys :: IO Int
unreleasedPacketKeys = readIORef unreleased

{-# NOINLINE unreleased #-}
unreleased :: IORef Int
unreleased = unsafePerformIO (newIORef 0)

-- | Keys the shim made (for 'Hyperdrive.TLS.quicTakeKeys'), freed by a
-- finalizer.
adoptPacketKeys :: Ptr Shim.PacketKeys -> IO (Maybe PacketKeys)
adoptPacketKeys = adopt

-- | Frees the keys now (wiped in C), not when the collector finds them
-- (docs/quic-design.md, part 3.3 review C4). They must not be used after.
freePacketKeys :: PacketKeys -> IO ()
freePacketKeys (PacketKeys k freed) = do
  first <- atomicModifyIORef' freed (\f -> (True, not f))
  when first $ atomicModifyIORef' unreleased (\n -> (n - 1, ()))
  finalizeForeignPtr k

adopt :: Ptr Shim.PacketKeys -> IO (Maybe PacketKeys)
adopt p
  | p == nullPtr = pure Nothing
  | otherwise = do
      k <- newForeignPtr Shim.p_quicKeysFree p
      freed <- newIORef False
      atomicModifyIORef' unreleased (\n -> (n + 1, ()))
      pure (Just (PacketKeys k freed))

-- | Keys from a traffic secret (RFC 9001, Section 5.1); Nothing if the
-- secret is not as long as the suite's hash (48 octets for AES-256-GCM,
-- 32 for the others).
newPacketKeys :: Suite -> ByteString -> IO (Maybe PacketKeys)
newPacketKeys suite secret = BU.unsafeUseAsCStringLen secret $ \(p, n) ->
  Shim.quicKeysNew (suiteCode suite) (castPtr p) (fromIntegral n) >>= adopt

-- | The next generation, from "quic ku" (RFC 9001, Section 6.1).
nextPacketKeys :: PacketKeys -> IO (Maybe PacketKeys)
nextPacketKeys (PacketKeys k _) = withForeignPtr k Shim.quicKeysNext >>= adopt

-- | The five-octet header-protection mask from the 16-octet sample at an
-- offset in a buffer of the given length (RFC 9001, Section 5.4),
-- written at the last pointer. False, and nothing read, if the buffer
-- does not hold the whole sample (Section 5.4.2).
headerMask :: PacketKeys -> Ptr Word8 -> Int -> Int -> Ptr Word8 -> IO Bool
headerMask (PacketKeys k _) buf len sampleOffset mask
  | len < 0 || sampleOffset < 0 = pure False
  | otherwise = withForeignPtr k $ \kp ->
      (== 0) <$> Shim.quicHeaderMask kp buf (fromIntegral len) (fromIntegral sampleOffset) mask
{-# INLINE headerMask #-}

-- | Opens a packet in place: the header (associated data) is the first
-- octets, the protected payload the rest. The plaintext's length, or
-- Nothing if it does not authenticate.
openInPlace :: PacketKeys -> Word64 -> Ptr Word8 -> Int -> Int -> IO (Maybe Int)
openInPlace (PacketKeys k _) pn buf hdrLen len
  | hdrLen < 0 || len < 0 = pure Nothing
  | otherwise = withForeignPtr k $ \kp -> do
      n <- Shim.quicOpen kp pn buf (fromIntegral hdrLen) (fromIntegral len)
      pure (if n < 0 then Nothing else Just (fromIntegral n))
{-# INLINE openInPlace #-}

-- | Seals the payload after the header in place; the buffer must have
-- room for the 16-octet tag. The protected payload's length.
sealInPlace :: PacketKeys -> Word64 -> Ptr Word8 -> Int -> Int -> Int -> IO (Maybe Int)
sealInPlace (PacketKeys k _) pn buf hdrLen payloadLen cap
  | hdrLen < 0 || payloadLen < 0 || cap < 0 = pure Nothing
  | otherwise = withForeignPtr k $ \kp -> do
      n <- Shim.quicSeal kp pn buf (fromIntegral hdrLen) (fromIntegral payloadLen) (fromIntegral cap)
      pure (if n < 0 then Nothing else Just (fromIntegral n))
{-# INLINE sealInPlace #-}

-- | Header protection, applied after sealing, given the packet's length
-- and where its packet number starts (RFC 9001, Section 5.4.1). False,
-- and nothing changed, if the packet is too short to sample (Section
-- 5.4.2: 4 octets past the packet number's start, then 16).
protectHeader :: PacketKeys -> Ptr Word8 -> Int -> Int -> IO Bool
protectHeader (PacketKeys k _) buf len pnOffset
  | len < 0 || pnOffset < 0 = pure False
  | otherwise = withForeignPtr k $ \kp ->
      (== 0) <$> Shim.quicProtectHeader kp buf (fromIntegral len) (fromIntegral pnOffset)
{-# INLINE protectHeader #-}

-- | The client's and the server's Initial secrets from the client's
-- first Destination Connection ID (RFC 9001, Section 5.2).
initialSecrets :: ByteString -> IO (ByteString, ByteString)
initialSecrets dcid = withBuf 32 $ \c -> withBuf 32 $ \s ->
  BU.unsafeUseAsCStringLen dcid $ \(d, n) -> do
    _ <- Shim.quicInitialSecrets (castPtr d) (fromIntegral n) c s
    (,) <$> B.packCStringLen (castPtr c, 32) <*> B.packCStringLen (castPtr s, 32)

-- | The Retry integrity tag over a Retry pseudo-packet (RFC 9001,
-- Section 5.8).
retryIntegrityTag :: ByteString -> IO ByteString
retryIntegrityTag pseudo = withBuf 16 $ \t -> BU.unsafeUseAsCStringLen pseudo $ \(p, n) -> do
  _ <- Shim.quicRetryTag (castPtr p) (fromIntegral n) t
  B.packCStringLen (castPtr t, 16)

-- | HMAC-SHA256 of the second argument under the first, all 32 octets:
-- for the endpoint's stateless reset tokens and Retry keys
-- (docs/quic-design.md, step 5).
hmacSha256 :: ByteString -> ByteString -> IO ByteString
hmacSha256 key message = withBuf 32 $ \t ->
  BU.unsafeUseAsCStringLen key $ \(k, kn) -> BU.unsafeUseAsCStringLen message $ \(p, n) -> do
    r <- Shim.quicHmacSha256 (castPtr k) (fromIntegral kn) (castPtr p) (fromIntegral n) t
    when (r /= 0) (ioError (userError "HMAC-SHA256 failed"))
    B.packCStringLen (castPtr t, 32)

-- | Random octets from AWS-LC's generator.
randomBytes :: Int -> IO ByteString
randomBytes n
  | n <= 0 = pure B.empty
  | otherwise = withBuf n $ \p -> do
      r <- Shim.randBytes p (fromIntegral n)
      when (r /= 1) (ioError (userError "RAND_bytes failed"))
      B.packCStringLen (castPtr p, n)

-- | For tests: the secret the keys came from.
packetKeysSecret :: PacketKeys -> IO ByteString
packetKeysSecret (PacketKeys k _) = withForeignPtr k $ \kp -> withBuf 48 $ \out -> do
  n <- Shim.quicKeysSecret kp out
  B.packCStringLen (castPtr out, fromIntegral n)

-- | For tests: the key, IV and header-protection key as derived.
packetKeysExport :: Suite -> PacketKeys -> IO (ByteString, ByteString, ByteString)
packetKeysExport suite (PacketKeys k _) = withForeignPtr k $ \kp ->
  withBuf 32 $ \key -> withBuf 12 $ \iv -> withBuf 32 $ \hp -> do
    Shim.quicKeysExport kp key iv hp
    let keyLen = if suite == AES128GCM then 16 else 32
    (,,) <$> B.packCStringLen (castPtr key, keyLen) <*> B.packCStringLen (castPtr iv, 12)
         <*> B.packCStringLen (castPtr hp, keyLen)

withBuf :: Int -> (Ptr Word8 -> IO a) -> IO a
withBuf n f = do
  fp <- mallocForeignPtrBytes n
  withForeignPtr fp f
