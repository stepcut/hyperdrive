{-# LANGUAGE BangPatterns #-}
{- | Spike: QUIC packet protection through AWS-LC (docs/quic-design.md,
Q4; order of work step 0).

1. Checks hd_quic.c against RFC 9001 Appendix A, read from duvet's copy
   of the RFC: the Initial secrets and keys (A.1), the client and server
   Initial packets sealed and opened (A.2, A.3), the Retry integrity tag
   (A.4), and ChaCha20-Poly1305 with a short header and the next key
   generation (A.5).
2. Measures bytes allocated per packet, for receiving a 1200-octet
   packet two ways (the design's two C calls, with the packet number
   decoded in Haskell, and one C call doing everything) and for sending.
   Allocation needs no quiet machine. Timings run only with `--time`,
   and only with the user's go-ahead.

Build and run from the repository root:

  nix develop -c sh -c 'ghc -O2 -rtsopts -outputdir /tmp/quic-spike -o /tmp/quic-spike-bin \
    spike/quic-crypto/Spike.hs spike/quic-crypto/hd_quic.c \
    $(pkg-config --cflags --libs libcrypto-awslc) && /tmp/quic-spike-bin +RTS -T'
-}
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.Bits (complement, shiftL, testBit, xor, (.&.), (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.Char (isHexDigit, isSpace)
import Data.IORef
import Data.List (isInfixOf, isPrefixOf)
import Data.Word (Word64, Word8)
import Foreign.C.Types (CInt (..), CLong (..), CSize (..))
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff, pokeByteOff)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (allocated_bytes, getRTSStats, getRTSStatsEnabled)
import Numeric (readHex)
import System.Environment (getArgs)
import System.Exit (exitFailure)

------------------------------------------------------------------------
-- The C side

data Keys

foreign import ccall unsafe "hd_quic_keys_new" c_keys_new :: CInt -> Ptr Word8 -> CSize -> IO (Ptr Keys)
foreign import ccall unsafe "hd_quic_keys_next" c_keys_next :: Ptr Keys -> IO (Ptr Keys)
foreign import ccall unsafe "hd_quic_keys_free" c_keys_free :: Ptr Keys -> IO ()
foreign import ccall unsafe "hd_quic_keys_export" c_keys_export :: Ptr Keys -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO ()
foreign import ccall unsafe "hd_quic_keys_secret" c_keys_secret :: Ptr Keys -> Ptr Word8 -> IO CSize
foreign import ccall unsafe "hd_quic_hp_mask" c_hp_mask :: Ptr Keys -> Ptr Word8 -> Ptr Word8 -> IO ()
foreign import ccall unsafe "hd_quic_open" c_open :: Ptr Keys -> Word64 -> Ptr Word8 -> CSize -> CSize -> IO CLong
foreign import ccall unsafe "hd_quic_seal" c_seal :: Ptr Keys -> Word64 -> Ptr Word8 -> CSize -> CSize -> CSize -> IO CLong
foreign import ccall unsafe "hd_quic_protect_header" c_protect_header :: Ptr Keys -> Ptr Word8 -> CSize -> IO ()
foreign import ccall unsafe "hd_quic_open_packet" c_open_packet
  :: Ptr Keys -> Ptr Word8 -> CSize -> CSize -> Word64 -> Ptr Word64 -> Ptr CSize -> IO CLong
foreign import ccall unsafe "hd_quic_initial_secrets" c_initial_secrets :: Ptr Word8 -> CSize -> Ptr Word8 -> Ptr Word8 -> IO CInt
foreign import ccall unsafe "hd_quic_retry_tag" c_retry_tag :: Ptr Word8 -> CSize -> Ptr Word8 -> IO CInt

suiteAES128, suiteChaCha :: CInt
suiteAES128 = 0
suiteChaCha = 2

newKeys :: CInt -> B.ByteString -> IO (Ptr Keys)
newKeys suite secret = BU.unsafeUseAsCStringLen secret $ \(p, n) -> do
  k <- c_keys_new suite (castPtr p) (fromIntegral n)
  when (k == nullPtr) (fail "hd_quic_keys_new failed")
  pure k

exportKeys :: Ptr Keys -> Int -> Int -> IO (B.ByteString, B.ByteString, B.ByteString)
exportKeys k keyLen hpLen = withBuf 32 $ \key -> withBuf 12 $ \iv -> withBuf 32 $ \hp -> do
  c_keys_export k key iv hp
  (,,) <$> bytes key keyLen <*> bytes iv 12 <*> bytes hp hpLen

keysSecret :: Ptr Keys -> IO B.ByteString
keysSecret k = withBuf 48 $ \p -> c_keys_secret k p >>= bytes p . fromIntegral

withBuf :: Int -> (Ptr Word8 -> IO a) -> IO a
withBuf n f = mallocForeignPtrBytes n >>= \fp -> withForeignPtr fp f

bytes :: Ptr Word8 -> Int -> IO B.ByteString
bytes p n = B.packCStringLen (castPtr p, n)

------------------------------------------------------------------------
-- The receive path as designed: two C calls, the rest in Haskell

-- | RFC 9000 Appendix A.3.
decodePacketNumber :: Word64 -> Word64 -> Int -> Word64
decodePacketNumber largest truncated nbits
  | candidate + hwin <= expected && candidate < (1 `shiftL` 62) - win = candidate + win
  | candidate > expected + hwin && candidate >= win = candidate - win
  | otherwise = candidate
  where
    expected = largest + 1
    win = 1 `shiftL` nbits
    hwin = win `div` 2
    candidate = (expected .&. complement (win - 1)) .|. truncated

-- | Removes header protection (one C call for the mask), recovers the
-- packet number (Haskell), opens in place (one C call). Returns the
-- plaintext length, or -1.
receive2 :: Ptr Keys -> Ptr Word8 -> Ptr Word8 -> Int -> Int -> Word64 -> IO Int
receive2 k mask buf len pnOff largest = do
  c_hp_mask k (buf `plusPtr` (pnOff + 4)) mask
  b0 <- peekByteOff buf 0 :: IO Word8
  m0 <- peekByteOff mask 0 :: IO Word8
  let first = b0 `xor` (m0 .&. (if testBit b0 7 then 0x0f else 0x1f))
      pnLen = fromIntegral (first .&. 0x03) + 1
  pokeByteOff buf 0 first
  let unmask !i !acc
        | i == pnLen = pure acc
        | otherwise = do
            b <- peekByteOff buf (pnOff + i) :: IO Word8
            m <- peekByteOff mask (1 + i) :: IO Word8
            let v = b `xor` m
            pokeByteOff buf (pnOff + i) v
            unmask (i + 1) (acc `shiftL` 8 .|. fromIntegral v)
  truncated <- unmask 0 (0 :: Word64)
  let pn = decodePacketNumber largest truncated (pnLen * 8)
  fromIntegral <$> c_open k pn buf (fromIntegral (pnOff + pnLen)) (fromIntegral len)

-- | Everything in one C call, for the comparison.
receive1 :: Ptr Keys -> Ptr Word64 -> Ptr CSize -> Ptr Word8 -> Int -> Int -> Word64 -> IO Int
receive1 k pnOut hdrOut buf len pnOff largest =
  fromIntegral <$> c_open_packet k buf (fromIntegral len) (fromIntegral pnOff) largest pnOut hdrOut

-- | Seals a packet laid out in buf (header, then payload) and protects
-- its header. Returns the packet's length.
send :: Ptr Keys -> Ptr Word8 -> Int -> Int -> Int -> Word64 -> Int -> IO Int
send k buf hdrLen payloadLen pnOff pn cap = do
  n <- c_seal k pn buf (fromIntegral hdrLen) (fromIntegral payloadLen) (fromIntegral cap)
  c_protect_header k buf (fromIntegral pnOff)
  pure (hdrLen + fromIntegral n)

------------------------------------------------------------------------
-- RFC 9001 Appendix A, read from the RFC's text

rfcPath :: FilePath
rfcPath = ".duvet/specifications/www.rfc-editor.org/rfc/rfc9001.txt"

-- | Page headers, footers and form feeds between the lines of a block.
ignorable :: String -> Bool
ignorable l = all isSpace l || "RFC 9001" `isPrefixOf` l || "Thomson & Turner" `isPrefixOf` l || "\f" `isPrefixOf` l

isHexLine :: String -> Bool
isHexLine l = let w = words l in not (null w) && all (all isHexDigit) w

-- | The hex block after the first line containing the marker.
blockAfter :: String -> [String] -> B.ByteString
blockAfter marker ls = case dropWhile (not . (marker `isInfixOf`)) ls of
  [] -> error ("not in RFC 9001: " ++ marker)
  (_ : rest) -> hex (concat (takeHex rest))
  where
    takeHex (l : more)
      | isHexLine l = filter (not . isSpace) l : takeHex more
      | ignorable l = takeHex more
    takeHex _ = []

-- | A value written "name = hex" or "= hex", possibly continued on the
-- next line, in order of appearance within lines.
equalsValues :: [String] -> [B.ByteString]
equalsValues (l : more) = case break (== '=') l of
  (_, '=' : v) | isHexLine v ->
    let cont = takeWhile (\x -> isHexLine x && not ('=' `elem` x)) more
    in hex (concatMap (filter (not . isSpace)) (v : cont)) : equalsValues (drop (length cont) more)
  _ -> equalsValues more
equalsValues [] = []

section :: String -> String -> [String] -> [String]
section from to = takeWhile (not . (to `isPrefixOf`)) . dropWhile (not . (from `isPrefixOf`))

hex :: String -> B.ByteString
hex (a : b : rest) = case readHex [a, b] of
  [(v, "")] -> B.cons v (hex rest)
  _ -> error ("bad hex: " ++ [a, b])
hex [] = B.empty
hex s = error ("odd hex: " ++ s)

------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  text <- lines <$> readFile rfcPath
  failures <- newIORef (0 :: Int)
  let check name ok = do
        putStrLn ((if ok then "ok    " else "FAIL  ") ++ name)
        unless ok (modifyIORef' failures (+ 1))
      a1 = equalsValues (section "A.1." "A.2." text)
      a2 = section "A.2." "A.3." text
      a3 = section "A.3." "A.4." text
      a4 = section "A.4." "A.5." text
      a5 = section "A.5." "Appendix B." text
  -- A.1: secrets and keys
  let [_initial, clientSecret, cKey, cIv, cHp, serverSecret, sKey, sIv, sHp] = take 9 a1
  (cs, ss) <- withBuf 32 $ \c -> withBuf 32 $ \s ->
    BU.unsafeUseAsCStringLen (hex "8394c8f03e515708") $ \(d, n) -> do
      _ <- c_initial_secrets (castPtr d) (fromIntegral n) c s
      (,) <$> bytes c 32 <*> bytes s 32
  check "A.1 client and server Initial secrets" (cs == clientSecret && ss == serverSecret)
  ck <- newKeys suiteAES128 clientSecret
  sk <- newKeys suiteAES128 serverSecret
  cx <- exportKeys ck 16 16
  sx <- exportKeys sk 16 16
  check "A.1 client key, IV, header-protection key" (cx == (cKey, cIv, cHp))
  check "A.1 server key, IV, header-protection key" (sx == (sKey, sIv, sHp))

  -- A.2: the client Initial, sealed and opened
  let payload2 = blockAfter "frames to make a 1162-byte payload:" a2
      header2 = blockAfter "a packet number of 2:" a2
      packet2 = blockAfter "The resulting protected packet is:" a2
      plain2 = payload2 <> B.replicate (1162 - B.length payload2) 0
  sealed2 <- sealPacket ck header2 plain2 (B.length header2 - 4) 2
  check "A.2 client Initial sealed and protected as the RFC shows" (sealed2 == packet2)
  opened2 <- openPacket ck packet2 (B.length header2 - 4) 0
  check "A.2 client Initial opened (two calls)" (opened2 == Just (header2, plain2))

  -- A.3: the server Initial
  let payload3 = blockAfter "and no PADDING frames:" a3
      header3 = blockAfter "a packet number of 1:" a3
      packet3 = blockAfter "The final protected packet is then:" a3
  sealed3 <- sealPacket sk header3 payload3 (B.length header3 - 2) 1
  check "A.3 server Initial sealed and protected as the RFC shows" (sealed3 == packet3)
  opened3 <- openPacket sk packet3 (B.length header3 - 2) 0
  check "A.3 server Initial opened (two calls)" (opened3 == Just (header3, payload3))

  -- A.4: the Retry integrity tag over the pseudo-packet
  let retry = blockAfter "not included in the final Retry packet:" a4
      odcid = hex "8394c8f03e515708"
      pseudo = B.cons (fromIntegral (B.length odcid)) odcid <> B.take (B.length retry - 16) retry
  tag <- withBuf 16 $ \t -> BU.unsafeUseAsCStringLen pseudo $ \(p, n) ->
    c_retry_tag (castPtr p) (fromIntegral n) t >> bytes t 16
  check "A.4 Retry integrity tag" (tag == B.drop (B.length retry - 16) retry)

  -- A.5: ChaCha20-Poly1305, a short header, and the next generation
  -- secret, key, iv, hp, ku, nonce, unprotected header, payload
  -- plaintext, payload ciphertext, sample, mask, header, packet
  let v5 = equalsValues a5
      [secret5, key5, iv5, hp5, ku5] = take 5 v5
      header5 = v5 !! 6
      plain5 = v5 !! 7
      packet5 = v5 !! 12
  check "A.5 read from the RFC as expected" (length v5 == 13 && plain5 == hex "01" && B.length packet5 == 21)
  k5 <- newKeys suiteChaCha secret5
  x5 <- exportKeys k5 32 32
  check "A.5 ChaCha20 key, IV, header-protection key" (x5 == (key5, iv5, hp5))
  next5 <- c_keys_next k5
  nextSecret <- keysSecret next5
  check "A.5 the next generation's secret (\"quic ku\")" (nextSecret == ku5)
  sealed5 <- sealPacket k5 header5 plain5 1 654360564
  check "A.5 short header sealed and protected as the RFC shows" (sealed5 == packet5)
  opened5 <- openPacket k5 packet5 1 654360563
  check "A.5 short header opened (two calls)" (opened5 == Just (header5, plain5))

  -- the one-call path gives the same answer
  one <- openPacket1 ck packet2 (B.length header2 - 4) 0
  check "A.2 opened by the one-call path too" (one == Just (header2, plain2))

  -- allocation per packet
  enabled <- getRTSStatsEnabled
  if not enabled then putStrLn "(run with +RTS -T for allocation)" else do
    let n = 1000000
        pnOff2 = B.length header2 - 4
    buf <- mallocForeignPtrBytes 2048
    mask <- mallocForeignPtrBytes 16
    out <- mallocForeignPtrBytes 16
    withForeignPtr buf $ \b -> withForeignPtr mask $ \m -> withForeignPtr out $ \o ->
      BU.unsafeUseAsCStringLen packet2 $ \(src, len) -> do
        let one2 = copyBytes b (castPtr src) len >> receive2 ck m b len pnOff2 0
            one1 = copyBytes b (castPtr src) len >> receive1 ck (castPtr o) (castPtr o `plusPtr` 8) b len pnOff2 0
            whole = header2 <> plain2
        _ <- measure "baseline: the copy alone, no protection" n (copyBytes b (castPtr src) len >> pure len) args
        r2 <- measure "receive, two C calls (the design)" n one2 args
        r1 <- measure "receive, one C call" n one1 args
        rs <- BU.unsafeUseAsCStringLen whole $ \(s, l) ->
          measure "send: seal and protect" n (copyBytes b (castPtr s) l >> send ck b (B.length header2) 1162 pnOff2 2 2048) args
        check "the measured loops did real work" (r2 == 1162 && r1 == 1162 && rs == 1200)
  forM_ [ck, sk, k5, next5] c_keys_free
  f <- readIORef failures
  putStrLn (show f ++ " failures")
  unless (f == 0) exitFailure

-- | Runs an action n times; prints bytes allocated per run, and with
-- --time, nanoseconds per run.
measure :: String -> Int -> IO Int -> [String] -> IO Int
measure name n act args = do
  s0 <- getRTSStats
  t0 <- getMonotonicTimeNSec
  let loop !i !r | i == 0 = pure r
                 | otherwise = act >>= loop (i - 1)
  r <- loop n 0
  t1 <- getMonotonicTimeNSec
  s1 <- getRTSStats
  let perRun = fromIntegral (allocated_bytes s1 - allocated_bytes s0) / fromIntegral n :: Double
      ns = fromIntegral (t1 - t0) / fromIntegral n :: Double
  putStrLn ("alloc " ++ name ++ ": " ++ show perRun ++ " bytes/packet"
            ++ (if "--time" `elem` args then ", " ++ show ns ++ " ns/packet" else ""))
  pure r

-- | Seals plaintext under a header; returns the protected packet.
sealPacket :: Ptr Keys -> B.ByteString -> B.ByteString -> Int -> Word64 -> IO B.ByteString
sealPacket k header payload pnOff pn = withBuf 2048 $ \b ->
  BU.unsafeUseAsCStringLen (header <> payload) $ \(s, l) -> do
    copyBytes b (castPtr s) l
    n <- send k b (B.length header) (B.length payload) pnOff pn 2048
    bytes b n

-- | Opens a protected packet the two-call way; returns header and payload.
openPacket :: Ptr Keys -> B.ByteString -> Int -> Word64 -> IO (Maybe (B.ByteString, B.ByteString))
openPacket k packet pnOff largest = withBuf 2048 $ \b -> withBuf 16 $ \m ->
  BU.unsafeUseAsCStringLen packet $ \(s, l) -> do
    copyBytes b (castPtr s) l
    n <- receive2 k m b l pnOff largest
    first <- peekByteOff b 0 :: IO Word8
    let hdr = pnOff + fromIntegral (first .&. 3) + 1
    if n < 0 then pure Nothing else Just <$> ((,) <$> bytes b hdr <*> bytes (b `plusPtr` hdr) n)

openPacket1 :: Ptr Keys -> B.ByteString -> Int -> Word64 -> IO (Maybe (B.ByteString, B.ByteString))
openPacket1 k packet pnOff largest = withBuf 2048 $ \b -> alloca $ \pnp -> alloca $ \hdrp ->
  BU.unsafeUseAsCStringLen packet $ \(s, l) -> do
    copyBytes b (castPtr s) l
    n <- receive1 k pnp hdrp b l pnOff largest
    hdr <- fromIntegral <$> peek hdrp
    if n < 0 then pure Nothing else Just <$> ((,) <$> bytes b hdr <*> bytes (b `plusPtr` hdr) n)
