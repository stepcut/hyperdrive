-- | Inputs for the differential tests: well-formed ones from our
-- encoders, the same damaged, and random octets.
module Gen
  ( payload
  , transportParameters
  , header
  , mutate
  ) where

import Data.Bits (shiftL, shiftR, xor, (.|.))
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.Word (Word64)
import FrameTests (F(..))
import Hyperdrive.QUIC.Frame (encodeFrames)
import Hyperdrive.QUIC.Varint (encodeVarint, maxVarint)
import Test.QuickCheck

octets :: Int -> Gen ByteString
octets n = B.pack <$> vector n

-- | Damages an input: octets changed, cut, inserted or removed, or a
-- non-shortest encoding of an integer put in front.
mutate :: ByteString -> Gen ByteString
mutate bs = do
  k <- choose (1, 3 :: Int)
  go k bs
  where
    go 0 b = pure b
    go k b = one b >>= go (k - 1)
    one b
      | B.null b = octets 1
      | otherwise = do
          i <- choose (0, B.length b - 1)
          oneof
            [ do x <- arbitrary; pure (B.take i b <> B.singleton x <> B.drop (i + 1) b)
            , do bit <- choose (0, 7 :: Int); pure (B.take i b <> B.singleton (B.index b i `xor` (1 `shiftL` bit)) <> B.drop (i + 1) b)
            , pure (B.take i b)
            , do n <- choose (1, 8); ins <- octets n; pure (B.take i b <> ins <> B.drop i b)
            , do n <- choose (1, 8); pure (B.take i b <> B.drop (i + n) b)
            , do v <- elements [0x01, 0x02, 0x06, 0x08, 0x1e]
                 w <- elements [2, 4, 8]
                 pure (B.take i b <> longVarint w v <> B.drop i b) ]

-- | An integer in a longer encoding than it needs.
longVarint :: Int -> Word64 -> ByteString
longVarint w v =
  let tag = case w of { 2 -> 0x40; 4 -> 0x80; _ -> 0xc0 }
      bytes = [ fromIntegral (v `shiftR` (8 * j)) | j <- [w - 1, w - 2 .. 0] ]
  in B.pack (zipWith (.|.) (tag : repeat 0) bytes)

-- | A frame payload: well-formed, damaged, or random.
payload :: Gen ByteString
payload = frequency
  [ (3, valid)
  , (6, valid >>= mutate)
  , (1, manyRanges)
  , (1, choose (0, 40) >>= octets) ]
  where valid = encodeFrames . map (\(F f) -> f) <$> resize 6 (listOf1 arbitrary)

-- | An ACK frame with 25 to 40 ranges after the first (ngtcp2 keeps 32),
-- written field by field, its gaps and lengths small or not, so the
-- ranges may run below packet number 0.
manyRanges :: Gen ByteString
manyRanges = do
  n <- choose (25, 40)
  largest <- choose (0, 5000)
  first <- choose (0, 20)
  ranges <- vectorOf n ((,) <$> small <*> small)
  pure $ B.concat $ map encodeVarint ([0x02, largest, 0, fromIntegral n, first] ++ concat [ [g, l] | (g, l) <- ranges ])
  where small = frequency [(9, choose (0, 20)), (1, choose (0, 3000))]

-- | Transport parameters as a server sends them: the required ones,
-- some others with valid or edge values, reserved ones, in any order;
-- or those damaged.
transportParameters :: Gen ByteString
transportParameters = frequency [(4, valid), (6, valid >>= mutate), (3, edge)]
  where
    valid = encode <$> params
    edge = do
      ps <- params
      e <- elements edges
      pos <- choose (0, length ps)
      pure (encode (take pos ps ++ [e] ++ drop pos ps))
    params = do
      odcid <- cid
      iscid <- cid
      others <- sublistOf =<< sequence
        [ (,) 0x01 . var <$> num, (,) 0x02 <$> octets 16, (,) 0x03 . var <$> choose (1200, 65527)
        , (,) 0x04 . var <$> num, (,) 0x05 . var <$> num, (,) 0x06 . var <$> num, (,) 0x07 . var <$> num
        , (,) 0x08 . var <$> choose (0, 1 `shiftL` 60), (,) 0x09 . var <$> choose (0, 1 `shiftL` 60)
        , (,) 0x0a . var <$> choose (0, 20), (,) 0x0b . var <$> choose (0, 16383), pure (0x0c, B.empty)
        , (,) 0x0d <$> preferred, (,) 0x0e . var <$> choose (2, 100), (,) 0x10 <$> cid ]
      reserved <- listOf (do n <- choose (0, 1000); v <- choose (0, 10) >>= octets; pure (31 * n + 27, v))
      shuffle ([(0x00, odcid), (0x0f, iscid)] ++ others ++ reserved)
    cid = choose (0, 20) >>= octets
    num = oneof [choose (0, 100), choose (0, maxVarint)]
    var = encodeVarint
    preferred = do
      a <- octets 24
      c <- choose (1, 20) >>= octets
      t <- octets 16
      pure (a <> B.singleton (fromIntegral (B.length c)) <> c <> t)
    edges =
      [ (0x03, var 1199), (0x03, var 1200), (0x0a, var 20), (0x0a, var 21), (0x0b, var 16383), (0x0b, var 16384)
      , (0x0e, var 1), (0x0e, var 2), (0x08, var (1 `shiftL` 60)), (0x08, var (1 `shiftL` 60 + 1))
      , (0x09, var (1 `shiftL` 60 + 1)), (0x02, B.replicate 15 0), (0x02, B.replicate 17 0)
      , (0x0c, B.singleton 0), (0x01, var 5 <> B.singleton 0), (0x01, B.empty)
      , (0x0f, B.replicate 21 1), (0x00, B.replicate 21 1), (0x10, B.replicate 21 1)
      , (0x01, var maxVarint), (0x0b, var 0), (0x0d, B.replicate 24 0)
      , (0x0d, B.replicate 24 0 <> B.singleton 0 <> B.replicate 16 0)
      , (0x0d, B.replicate 24 0 <> B.singleton 21 <> B.replicate 37 0)
      , (0x0d, B.replicate 24 0 <> B.singleton 4 <> B.replicate 21 0)
      , (0x0f, B.empty), (0x04, var 7) ]
    encode = B.concat . map (\(i, v) -> encodeVarint i <> encodeVarint (fromIntegral (B.length v)) <> v)

-- | A packet: a long header (Initial with its token, 0-RTT, Handshake,
-- Retry), or a short one with an 8-octet connection ID; well-formed or
-- damaged.
header :: Gen ByteString
header = frequency [(4, valid), (6, valid >>= mutate)]
  where
    valid = oneof [long, short]
    long = do
      ty <- choose (0, 3 :: Int)
      pnLen <- choose (1, 4 :: Int)
      dcid <- choose (0, 20) >>= octets
      scid <- choose (0, 20) >>= octets
      token <- if ty == 0 then choose (0, 30) >>= octets else pure B.empty
      body <- choose (0, 60) >>= octets
      let first = 0xc0 .|. fromIntegral ty `shiftL` 4 .|. fromIntegral (pnLen - 1)
          start = B.concat [B.singleton first, B.pack [0, 0, 0, 1], cidOf dcid, cidOf scid]
      pure $ case ty of
        3 -> start <> body <> B.replicate 16 0   -- Retry: token, then the tag
        0 -> start <> encodeVarint (fromIntegral (B.length token)) <> token
               <> encodeVarint (fromIntegral (B.length body)) <> body
        _ -> start <> encodeVarint (fromIntegral (B.length body)) <> body
    short = do
      bits <- choose (0, 0x3f)
      dcid <- octets 8
      body <- choose (0, 60) >>= octets
      pure (B.singleton (0x40 .|. bits) <> dcid <> body)
    cidOf c = B.singleton (fromIntegral (B.length c)) <> c
