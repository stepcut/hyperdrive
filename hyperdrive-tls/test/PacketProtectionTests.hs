{-# LANGUAGE OverloadedStrings #-}
-- | QUIC packet protection (RFC 9001, Section 5) against Appendix A,
-- read from a copy of the RFC, and properties.
module PacketProtectionTests (packetProtectionTests, seal, open) where

import Data.Bits (shiftL, testBit, xor, (.&.), (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.Char (isHexDigit, isSpace)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (fromJust)
import Data.Word (Word64, Word8)
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import Hyperdrive.TLS.QUIC
import Numeric (readHex)
import Test.QuickCheck hiding ((.&.))
import Test.QuickCheck.Monadic (assert, monadicIO, run)
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

packetProtectionTests :: String -> TestTree
packetProtectionTests rfc = testGroup "QUIC packet protection (RFC 9001 Section 5)"
  [ testProperty "A.1: Initial secrets and keys" (once (a1 rfc))
  , testProperty "A.2: the client Initial sealed, protected and opened" (once (a2 rfc))
  , testProperty "A.3: the server Initial sealed, protected and opened" (once (a3 rfc))
  , testProperty "A.4: the Retry integrity tag" (once (a4 rfc))
  , testProperty "A.5: ChaCha20-Poly1305, a short header, \"quic ku\"" (once (a5 rfc))
  , testProperty "sealed and opened again, for each suite" prop_roundTrip
  , testProperty "short headers sealed and opened again, five bits masked" prop_shortRoundTrip
  , testProperty "any change to a sealed packet fails to open" prop_tampered
  , testProperty "a packet too short to sample is refused, not read past" (once tooShortToSample)
  , testProperty "secrets not as long as the suite's hash are refused" (once secretLengths)
  , testProperty "sealing without room for the tag is refused" (once sealRoom)
  , testProperty "the next generation: new key and IV, the same header key, opening only its own" prop_nextGeneration
  , testProperty "HMAC-SHA256: RFC 4231's cases 1, 2, 3 and 6" (once hmacCases)
  ]

------------------------------------------------------------------------
-- Reading Appendix A

section :: String -> String -> String -> [String]
section from to = takeWhile (not . (to `isPrefixOf`)) . dropWhile (not . (from `isPrefixOf`)) . lines

hex :: String -> B.ByteString
hex (a : b : r) = case readHex [a, b] of
  [(v, "")] -> B.cons v (hex r)
  _ -> error ("hex " ++ [a, b])
hex _ = B.empty

isHexLine :: String -> Bool
isHexLine l = let w = words l in not (null w) && all (all isHexDigit) w

ignorable :: String -> Bool
ignorable l = all isSpace l || "RFC 9001" `isPrefixOf` l || "Thomson" `isPrefixOf` l || "\f" `isPrefixOf` l

blockAfter :: String -> [String] -> B.ByteString
blockAfter marker ls = case dropWhile (not . (marker `isInfixOf`)) ls of
  (_ : rest) -> hex (concat (go rest))
  [] -> error ("not found: " ++ marker)
  where
    go (l : more)
      | isHexLine l = filter (not . isSpace) l : go more
      | ignorable l = go more
    go _ = []

-- | "name = hex" values, continued on following lines, in order.
equalsValues :: [String] -> [B.ByteString]
equalsValues (l : more) = case break (== '=') l of
  (_, '=' : v) | isHexLine v ->
    let cont = takeWhile (\x -> isHexLine x && '=' `notElem` x) more
    in hex (concatMap (filter (not . isSpace)) (v : cont)) : equalsValues (drop (length cont) more)
  _ -> equalsValues more
equalsValues [] = []

------------------------------------------------------------------------
-- The receive path as the core and shell will run it: the mask (C), the
-- first octet and packet number unmasked (Haskell), the AEAD (C)

withPacket :: B.ByteString -> Int -> (Ptr Word8 -> IO a) -> IO a
withPacket bs cap f = do
  fp <- mallocForeignPtrBytes (max cap (B.length bs))
  withForeignPtr fp $ \p -> BU.unsafeUseAsCStringLen bs $ \(s, n) -> copyBytes p (castPtr s) n >> f p

-- | Opens a protected packet whose full packet number the test knows;
-- returns the unprotected header and the payload.
open :: PacketKeys -> B.ByteString -> Int -> Word64 -> IO (Maybe (B.ByteString, B.ByteString))
open keys = openWith keys keys

-- | As 'open', with the header mask from one set of keys and the AEAD
-- from another: a receiver removes header protection before it knows
-- which key phase a packet is in.
openWith :: PacketKeys -> PacketKeys -> B.ByteString -> Int -> Word64 -> IO (Maybe (B.ByteString, B.ByteString))
openWith maskKeys keys packet pnOffset pn = withPacket packet 2048 $ \p -> do
  fp <- mallocForeignPtrBytes 5
  withForeignPtr fp $ \mask -> do
    sampled <- headerMask maskKeys p (B.length packet) (pnOffset + 4) mask
    if not sampled then pure Nothing else unmaskAndOpen p mask
  where
    unmaskAndOpen p mask = do
      b0 <- peekByteOff p 0 :: IO Word8
      m0 <- peekByteOff mask 0 :: IO Word8
      let first = b0 `xor` (m0 .&. (if testBit b0 7 then 0x0f else 0x1f))
          pnLen = fromIntegral (first .&. 3) + 1
      pokeByteOff p 0 first
      mapM_ (\i -> do
                b <- peekByteOff p (pnOffset + i) :: IO Word8
                m <- peekByteOff mask (1 + i) :: IO Word8
                pokeByteOff p (pnOffset + i) (b `xor` m)) [0 .. pnLen - 1]
      let hdr = pnOffset + pnLen
      r <- openInPlace keys pn p hdr (B.length packet)
      case r of
        Nothing -> pure Nothing
        Just n -> Just <$> ((,) <$> B.packCStringLen (castPtr p, hdr) <*> B.packCStringLen (castPtr (p `plusPtr` hdr), n))

seal :: PacketKeys -> B.ByteString -> B.ByteString -> Int -> Word64 -> IO B.ByteString
seal keys header payload pnOffset pn = withPacket (header <> payload) 2048 $ \p -> do
  n <- fromJust <$> sealInPlace keys pn p (B.length header) (B.length payload) 2048
  protected <- protectHeader keys p (B.length header + n) pnOffset
  if protected then B.packCStringLen (castPtr p, B.length header + n) else pure B.empty

------------------------------------------------------------------------

clientServerKeys :: String -> IO (PacketKeys, PacketKeys)
clientServerKeys rfc = do
  (c, s) <- initialSecrets (hex "8394c8f03e515708")
  let _ = rfc
  (,) <$> (fromJust <$> newPacketKeys AES128GCM c) <*> (fromJust <$> newPacketKeys AES128GCM s)

-- = https://www.rfc-editor.org/rfc/rfc9001#section-5.2
-- # The HKDF-Expand-Label function defined in TLS 1.3 MUST be used for
-- # Initial packets even where the TLS versions offered do not include
-- # TLS 1.3.
a1 :: String -> Property
a1 rfc = case take 9 (equalsValues (section "A.1." "A.2." rfc)) of
  [_, clientSecret, cKey, cIv, cHp, serverSecret, sKey, sIv, sHp] -> monadicIO $ do
    (cs, ss) <- run (initialSecrets (hex "8394c8f03e515708"))
    (ck, sk) <- run (clientServerKeys rfc)
    cx <- run (packetKeysExport AES128GCM ck)
    sx <- run (packetKeysExport AES128GCM sk)
    assert (cs == clientSecret && ss == serverSecret)
    assert (cx == (cKey, cIv, cHp) && sx == (sKey, sIv, sHp))
  other -> counterexample ("A.1 as read: " ++ show other) False

a2 :: String -> Property
a2 rfc = monadicIO $ do
  let ls = section "A.2." "A.3." rfc
      payload = blockAfter "frames to make a 1162-byte payload:" ls
      header = blockAfter "a packet number of 2:" ls
      packet = blockAfter "The resulting protected packet is:" ls
      plain = payload <> B.replicate (1162 - B.length payload) 0
  (ck, _) <- run (clientServerKeys rfc)
  sealed <- run (seal ck header plain (B.length header - 4) 2)
  opened <- run (open ck packet (B.length header - 4) 2)
  assert (sealed == packet)
  assert (opened == Just (header, plain))

a3 :: String -> Property
a3 rfc = monadicIO $ do
  let ls = section "A.3." "A.4." rfc
      payload = blockAfter "and no PADDING frames:" ls
      header = blockAfter "a packet number of 1:" ls
      packet = blockAfter "The final protected packet is then:" ls
  (_, sk) <- run (clientServerKeys rfc)
  sealed <- run (seal sk header payload (B.length header - 2) 1)
  opened <- run (open sk packet (B.length header - 2) 1)
  assert (sealed == packet)
  assert (opened == Just (header, payload))

a4 :: String -> Property
a4 rfc = monadicIO $ do
  let retry = blockAfter "not included in the final Retry packet:" (section "A.4." "A.5." rfc)
      odcid = hex "8394c8f03e515708"
      pseudo = B.cons (fromIntegral (B.length odcid)) odcid <> B.take (B.length retry - 16) retry
  tag <- run (retryIntegrityTag pseudo)
  assert (tag == B.drop (B.length retry - 16) retry)

-- | RFC 4231 Sections 4.2 to 4.4 and 4.7 (a key longer than the hash's
-- block).
hmacCases :: Property
hmacCases = conjoin
  [ counterexample (show n) . ioProperty $ (=== hex mac) <$> hmacSha256 key message
  | (n, key, message, mac) <-
      [ (1 :: Int, B.replicate 20 0x0b, "Hi There", "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7")
      , (2, "Jefe", "what do ya want for nothing?", "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843")
      , (3, B.replicate 20 0xaa, B.replicate 50 0xdd, "773ea91e36800e46854db8ebd09181a72959098b3ef8c122d9635514ced565fe")
      , (6, B.replicate 131 0xaa, "Test Using Larger Than Block-Size Key - Hash Key First"
          , "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54") ] ]

a5 :: String -> Property
a5 rfc = monadicIO $ do
  -- secret, key, iv, hp, ku, nonce, unprotected header, payload
  -- plaintext, payload ciphertext, sample, mask, header, packet
  let v = equalsValues (section "A.5." "Appendix B." rfc)
      at i = if i < length v then v !! i else B.empty
      (secret, key, iv, hp, ku) = (at 0, at 1, at 2, at 3, at 4)
      header = at 6
      plain = at 7
      packet = at 12
  assert (length v == 13)
  k <- run (fromJust <$> newPacketKeys ChaCha20Poly1305 secret)
  x <- run (packetKeysExport ChaCha20Poly1305 k)
  next <- run (fromJust <$> nextPacketKeys k)
  nextSecret <- run (packetKeysSecret next)
  sealed <- run (seal k header plain 1 654360564)
  opened <- run (open k packet 1 654360564)
  assert (x == (key, iv, hp))
  assert (nextSecret == ku)
  assert (sealed == packet)
  assert (opened == Just (header, plain))

------------------------------------------------------------------------

suiteSecret :: Gen (Suite, B.ByteString)
suiteSecret = do
  s <- elements [minBound .. maxBound]
  secret <- B.pack <$> vector (if s == AES256GCM then 48 else 32)
  pure (s, secret)

-- | A long header with a 4-octet packet number, and a payload long
-- enough to sample.
packetParts :: Gen (B.ByteString, B.ByteString, Word64)
packetParts = do
  header <- (\rest -> B.pack (0xc3 : rest)) <$> vector 17
  payload <- B.pack <$> (choose (4, 1200) >>= vector)
  pn <- choose (0, 1 `shiftL` 32 - 1)
  pure (header, payload, pn)

prop_roundTrip :: Property
prop_roundTrip = forAll suiteSecret $ \(suite, secret) -> forAll packetParts $ \(header, payload, pn) ->
  monadicIO $ do
    k <- run (fromJust <$> newPacketKeys suite secret)
    let withPn = B.take 14 header <> B.pack [fromIntegral (pn `div` 2 ^ (24 :: Int)), fromIntegral (pn `div` 65536), fromIntegral (pn `div` 256), fromIntegral pn]
    sealed <- run (seal k withPn payload 14 pn)
    opened <- run (open k sealed 14 pn)
    assert (opened == Just (withPn, payload))

-- | A short header (one octet, an 8-octet connection ID, a 4-octet
-- packet number): its first octet's low five bits are masked (RFC 9001
-- Section 5.4.1), as against a long header's four.
prop_shortRoundTrip :: Property
prop_shortRoundTrip = forAll suiteSecret $ \(suite, secret) -> forAll packetParts $ \(_, payload, pn) ->
  forAll (vector 8) $ \dcid -> forAll (elements [False, True]) $ \phase ->
  monadicIO $ do
    k <- run (fromJust <$> newPacketKeys suite secret)
    let first = 0x43 .|. (if phase then 0x04 else 0)
        header = B.pack (first : dcid) <> B.pack [fromIntegral (pn `div` 2 ^ (24 :: Int)), fromIntegral (pn `div` 65536), fromIntegral (pn `div` 256), fromIntegral pn]
    sealed <- run (seal k header payload 9 pn)
    opened <- run (open k sealed 9 pn)
    assert (opened == Just (header, payload))

prop_tampered :: Property
prop_tampered = forAll suiteSecret $ \(suite, secret) -> forAll packetParts $ \(header, payload, pn) ->
  monadicIO $ do
    k <- run (fromJust <$> newPacketKeys suite secret)
    let withPn = B.take 14 header <> B.pack [0, 0, 0, fromIntegral pn .&. 0xff]
        pn' = pn .&. 0xff
    sealed <- run (seal k withPn payload 14 pn')
    -- flip one bit in the payload or tag (not the header, whose
    -- protection would only change the packet number read)
    i <- run (generate (choose (18, B.length sealed - 1)))
    let flipped = B.take i sealed <> B.singleton (B.index sealed i `xor` 1) <> B.drop (i + 1) sealed
    opened <- run (open k flipped 14 pn')
    assert (opened == Nothing)

prop_nextGeneration :: Property
prop_nextGeneration = forAll suiteSecret $ \(suite, secret) -> forAll packetParts $ \(header, payload, pn) ->
  monadicIO $ do
    k <- run (fromJust <$> newPacketKeys suite secret)
    n <- run (fromJust <$> nextPacketKeys k)
    kx <- run (packetKeysExport suite k)
    nx <- run (packetKeysExport suite n)
    let withPn = B.take 14 header <> B.pack [0, 0, 0, fromIntegral pn .&. 0xff]
        pn' = pn .&. 0xff
    sealed <- run (seal n withPn payload 14 pn')
    byOld <- run (open k sealed 14 pn')
    byNew <- run (open n sealed 14 pn')
    -- the header unmasked with the current generation's keys
    unmaskedByOld <- run (openWith k n sealed 14 pn')
    let (key1, iv1, hp1) = kx
        (key2, iv2, hp2) = nx
    -- "The header protection key is not updated." (Section 6.1)
    assert (key1 /= key2 && iv1 /= iv2 && hp1 == hp2)
    assert (byOld == Nothing && byNew == Just (withPn, payload) && unmaskedByOld == byNew)

-- | The sample is 16 octets, 4 past the packet number's start: a buffer
-- one octet short is refused by both the mask and header protection,
-- and one long enough is not.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-5.4.2
-- # An endpoint MUST discard packets that are not long enough to contain
-- # a complete sample.
tooShortToSample :: Property
tooShortToSample = monadicIO $ do
  k <- run (fromJust <$> newPacketKeys AES128GCM (B.replicate 32 7))
  results <- run $ withPacket (B.replicate 64 0xc3) 64 $ \p -> do
    fp <- mallocForeignPtrBytes 5
    withForeignPtr fp $ \mask -> do
      shortMask <- headerMask k p 23 8 mask        -- sample at 8 needs 24
      fullMask <- headerMask k p 24 8 mask
      shortProtect <- protectHeader k p 23 4       -- pn at 4 needs 24
      fullProtect <- protectHeader k p 24 4
      negative <- headerMask k p (-1) 0 mask
      pure (shortMask, fullMask, shortProtect, fullProtect, negative)
  assert (results == (False, True, False, True, False))

secretLengths :: Property
secretLengths = monadicIO $ do
  ok <- run $ mapM (\(suite, n) -> (\r -> maybe False (const True) r) <$> newPacketKeys suite (B.replicate n 1))
    [ (AES128GCM, 32), (AES128GCM, 31), (AES128GCM, 48), (AES256GCM, 48), (AES256GCM, 32)
    , (ChaCha20Poly1305, 32), (ChaCha20Poly1305, 33) ]
  assert (ok == [True, False, False, True, False, True, False])

sealRoom :: Property
sealRoom = monadicIO $ do
  k <- run (fromJust <$> newPacketKeys AES128GCM (B.replicate 32 7))
  results <- run $ withPacket (B.replicate 100 1) 100 $ \p ->
    (,,) <$> sealInPlace k 0 p 20 60 95 <*> sealInPlace k 0 p 20 60 96 <*> sealInPlace k 0 p 20 60 (-1)
  assert (results == (Nothing, Just 76, Nothing))
