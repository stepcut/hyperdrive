-- | Packet headers and packet numbers (RFC 8999; RFC 9000 Section 17,
-- Appendix A.2 and A.3): the samples of RFC 9001 Appendix A and of RFC
-- 9000 Appendix A, read from the RFCs' text, and properties.
module PacketTests (packetTests) where

import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import qualified Data.ByteString as B
import Data.Char (isHexDigit, isSpace)
import Data.List (isInfixOf, isPrefixOf)
import Data.Word (Word32, Word64, Word8)
import Hyperdrive.QUIC.Packet
import Numeric (readHex)
import Test.QuickCheck hiding ((.&.))
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

packetTests :: String -> String -> TestTree
packetTests rfc9000 rfc9001 = testGroup "Packet (RFC 9000 Section 17)"
  [ testGroup "RFC 9001 Appendix A's headers, read from the RFC"
    [ testProperty "A.2: the client Initial's header parsed and written" (once (clientInitial rfc9001))
    , testProperty "A.3: the server Initial's header parsed and written" (once (serverInitial rfc9001))
    , testProperty "A.4: the Retry parsed and written" (once (retry rfc9001))
    , testProperty "A.5: the short header parsed and written" (once (shortSample rfc9001))
    ]
  , testGroup "packet numbers"
    [ testProperty "RFC 9000 A.2's and A.3's examples, read from the RFC" (once (pnExamples rfc9000))
    , testProperty "the length chosen is the shortest more than twice the range" prop_pnLength
    , testProperty "a packet number is recovered across the window" prop_pnRecovered
    , testProperty "the decoding window's edges, for every length" (once pnWindowEdges)
    , testProperty "the length's edges with nothing acknowledged, for every length" (once pnLengthEdges)
    ]
  , testGroup "headers"
    [ testProperty "long headers written are parsed back" prop_longRoundTrip
    , testProperty "coalesced packets are split" prop_coalesced
    , testProperty "version 1 connection IDs over 20 octets are dropped" prop_cidTooLong
    , testProperty "other versions' connection IDs are read, up to 255 octets" prop_otherVersion
    , testProperty "a zero Fixed Bit is discarded, in version 1 only" prop_fixedBit
    , testProperty "a Version Negotiation packet is recognised" prop_vnReceived
    , testProperty "every truncation of a long packet is Truncated" prop_truncated
    , testProperty "any octets parse without failing or leaving the datagram" prop_anyOctets
    , testProperty "Version Negotiation written as RFC 8999 says" prop_vnWritten
    , testProperty "the first octet's bits after unprotection" (once firstOctetBits)
    , testProperty "an Initial's token is read, and a token past the end is Truncated" prop_initialToken
    , testProperty "a Retry too short for its tag is Truncated" prop_retryShort
    , testProperty "a short header's spin and key phase bits are written" prop_shortBits
    , testProperty "a packet too short to sample is discarded, at 19 octets and not 20" (once tooShortToSample)
    ]
  ]

------------------------------------------------------------------------
-- Reading the RFCs

hex :: String -> B.ByteString
hex (a : b : r) = case readHex [a, b] of
  [(v, "")] -> B.cons v (hex r)
  _ -> error ("bad hex " ++ [a, b])
hex _ = B.empty

section :: String -> String -> String -> [String]
section from to = takeWhile (not . (to `isPrefixOf`)) . dropWhile (not . (from `isPrefixOf`)) . lines

-- | The single hex line after the line containing the marker.
lineAfter :: String -> [String] -> B.ByteString
lineAfter marker ls = case dropWhile (all isSpace) (drop 1 (dropWhile (not . (marker `isInfixOf`)) ls)) of
  (l : _) | isHexLine l -> hex (filter (not . isSpace) l)
  _ -> error ("not found: " ++ marker)

-- | The hex block after the line containing the marker, across page
-- breaks.
blockAfter :: String -> [String] -> B.ByteString
blockAfter marker ls = case dropWhile (not . (marker `isInfixOf`)) ls of
  (_ : rest) -> hex (concat (go rest))
  [] -> error ("not found: " ++ marker)
  where
    go (l : more)
      | isHexLine l = filter (not . isSpace) l : go more
      | ignorable l = go more
    go _ = []
    ignorable l = all isSpace l || "RFC 9001" `isPrefixOf` l || "Thomson" `isPrefixOf` l || "\f" `isPrefixOf` l

isHexLine :: String -> Bool
isHexLine l = let w = words l in not (null w) && all (all isHexDigit) w

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
-- # The value
-- # included prior to protection MUST be set to 0.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.2
-- # Initial packets sent by the server MUST set the Token Length field
-- # to 0; clients that receive an Initial packet with a non-zero Token
-- # Length field MUST either discard the packet or generate a
-- # connection error of type PROTOCOL_VIOLATION.
------------------------------------------------------------------------
-- RFC 9001 Appendix A
clientInitial :: String -> Property
clientInitial rfc =
  let header = lineAfter "a packet number of 2:" (section "A.2." "A.3." rfc)
      dcid = hex "8394c8f03e515708"
      datagram = header <> B.replicate (1182 - 4) 0
  in parsePacket 8 datagram 0 === Parsed Packet
       { packetType = Initial, packetDcid = dcid, packetScid = B.empty, packetToken = B.empty
       , packetNumberOffset = 18, packetEnd = B.length datagram }
     .&&. longHeader Initial dcid B.empty B.empty 4 2 (1162 + 16) === header

serverInitial :: String -> Property
serverInitial rfc =
  let header = lineAfter "a packet number of 1:" (section "A.3." "A.4." rfc)
      scid = hex "f067a5502a4262b5"
      datagram = header <> B.replicate (0x75 - 2) 0
  in parsePacket 8 datagram 0 === Parsed Packet
       { packetType = Initial, packetDcid = B.empty, packetScid = scid, packetToken = B.empty
       , packetNumberOffset = 18, packetEnd = B.length datagram }
     .&&. longHeader Initial B.empty scid B.empty 2 1 (0x75 - 2) === header

retry :: String -> Property
retry rfc =
  let packet = blockAfter "not included in the final Retry packet:" (section "A.4." "A.5." rfc)
      scid = hex "f067a5502a4262b5"
      token = B.take (B.length packet - 16 - 15) (B.drop 15 packet)
  in parsePacket 8 packet 0 === Parsed Packet
       { packetType = Retry, packetDcid = B.empty, packetScid = scid, packetToken = token
       , packetNumberOffset = B.length packet - 16, packetEnd = B.length packet }
     .&&. token === hex "746f6b656e"   -- "token"
     -- the Retry's four unused bits are ones in the RFC's sample and zeros in ours
     .&&. B.drop 1 (retryPacket B.empty scid token) === B.drop 1 (B.take (B.length packet - 16) packet)

shortSample :: String -> Property
shortSample rfc =
  let ls = section "A.5." "Appendix B." rfc
      header = case [ l | l <- ls, "unprotected header =" `isInfixOf` l ] of
        (l : _) -> hex (filter (not . isSpace) (drop 1 (dropWhile (/= '=') l)))
        [] -> error "A.5's header"
      datagram = header <> B.replicate 17 0
  in parsePacket 0 datagram 0 === Parsed Packet
       { packetType = OneRtt, packetDcid = B.empty, packetScid = B.empty, packetToken = B.empty
       , packetNumberOffset = 1, packetEnd = B.length datagram }
     .&&. shortHeader B.empty False False 3 654360564 === header

------------------------------------------------------------------------
-- Packet numbers

-- | RFC 9000 Appendix A.2: "if an endpoint has received an
-- acknowledgment for packet 0xabe8b3 and is sending a packet with a
-- number of 0xac5c02 ... 16 bits are required ... a packet with a number
-- of 0xace8fe uses the 24-bit encoding"; A.3: "a packet number of
-- 0xa82f30ea, then a packet containing a 16-bit value of 0x9b32 will be
-- decoded as 0xa82f9b32".
pnExamples :: String -> Property
pnExamples rfc =
  let tokens = map (filter (`notElem` "(),.")) . words . unwords
      a2 = tokens (section "A.2." "A.3." rfc)
      a3 = tokens (section "A.3." "A.4." rfc)
      hexes ws = [ v | w <- ws, "0x" `isPrefixOf` w, let d = drop 2 w
                     , length d >= 4, all isHexDigit d, [(v, "")] <- [readHex d :: [(Word64, String)]] ]
  in counterexample (show (hexes a2, hexes a3)) $ case (hexes a2, hexes a3) of
       ([acked, pn1, _range1, _range2, pn2, _range3], [largest, truncated, decoded]) ->
         packetNumberLengthFor pn1 (Just acked) === 2
         .&&. packetNumberLengthFor pn2 (Just acked) === 3
         .&&. decodePacketNumber (Just largest) truncated 16 === decoded
       _ -> property False

newtype PN = PN Word64 deriving Show

instance Arbitrary PN where
  arbitrary = PN <$> oneof [choose (0, 1000), choose (0, 1 `shiftL` 40), choose (0, 1 `shiftL` 62 - 1)]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.1
-- # After an acknowledgment is received for a packet number space, the
-- # sender MUST use a packet number size able to represent more than
-- # twice as large a range as the difference between the largest
-- # acknowledged packet number and the packet number being sent.
prop_pnLength :: PN -> Property
prop_pnLength (PN pn) = forAll (oneof [pure Nothing, Just <$> choose (max 0 (pn - 1 `shiftL` 30), pn)]) $ \acked ->
  pn > 0 || acked == Nothing ==>
  let unacked = maybe (pn + 1) (\a -> pn - a) acked
      n = packetNumberLengthFor pn acked
      fits k = 2 * unacked < 1 `shiftL` (8 * k)
  in counterexample (show (unacked, n)) $
       (n == 4 || fits n) .&&. (n == 1 || not (fits (n - 1)))

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.1
-- # An endpoint SHOULD
-- # use a large enough packet number encoding to allow the packet number
-- # to be recovered even if the packet arrives after packets that are
-- # sent afterwards.
--
-- | Sent in the length 'packetNumberLengthFor' chooses, a packet number
-- is recovered by a receiver whose largest is anywhere from the largest
-- acknowledged up to as far past the packet as the packet is past it.
prop_pnRecovered :: PN -> Property
prop_pnRecovered (PN pn) = forAll (choose (1, min pn (1 `shiftL` 30))) $ \gap ->
  pn > 0 ==>
  let acked = pn - gap
      n = packetNumberLengthFor pn (Just acked)
      truncated = pn .&. (1 `shiftL` (8 * n) - 1)
  in forAll (choose (acked, pn + gap - 1)) $ \largest ->
       pn + gap < 1 `shiftL` 62 ==>
       decodePacketNumber (Just largest) truncated (8 * n) === pn

------------------------------------------------------------------------
-- Headers

data Long = Long PacketType B.ByteString B.ByteString Int Word64 Int
  deriving Show

instance Arbitrary Long where
  arbitrary = do
    ty <- elements [Initial, ZeroRtt, Handshake]
    n <- choose (1, 4)
    -- at least 20 octets from the packet number on (RFC 9001 Section 5.4.2)
    Long ty <$> cid <*> cid <*> pure n <*> (fromIntegral <$> choose (0, 1000 :: Int)) <*> choose (20 - n, 300)
    where cid = B.pack <$> (choose (0, 20) >>= vector)

encodeLong :: Long -> B.ByteString
encodeLong (Long ty d s n pn payload) = longHeader ty d s B.empty n pn payload <> B.replicate payload 0xab

prop_longRoundTrip :: Long -> Property
prop_longRoundTrip l@(Long ty d s n _ payload) =
  let bs = encodeLong l
  in parsePacket 8 bs 0 === Parsed Packet
       { packetType = ty, packetDcid = d, packetScid = s, packetToken = B.empty
       , packetNumberOffset = B.length bs - payload - n, packetEnd = B.length bs }

-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.2
-- # Receivers MUST be able to
-- # process coalesced packets.
prop_coalesced :: [Long] -> Bool -> Property
prop_coalesced ls withShort =
  let longs = map encodeLong (take 3 ls)
      shortPkt = shortHeader (B.replicate 8 7) False True 2 5 <> B.replicate 20 1
      bs = B.concat longs <> (if withShort then shortPkt else B.empty)
      offsets = scanl (+) 0 (map B.length longs)
      got = parseDatagram 8 bs
  in length got === length longs + (if withShort then 1 else 0)
     .&&. map fst got === take (length got) offsets
     .&&. conjoin [ case p of Parsed pk -> packetEnd pk === o + B.length e; other -> counterexample (show other) False
                  | ((o, p), e) <- zip got longs ]
     .&&. (if not withShort then property True else case last got of
             (_, Parsed pk) -> packetType pk === OneRtt .&&. packetEnd pk === B.length bs
             other -> counterexample (show other) False)

-- | A version 1 long header with the given connection ID lengths.
rawLong :: Word32 -> Word8 -> Int -> Int -> B.ByteString
rawLong v first dl sl = B.concat
  [ B.singleton first, B.pack [fromIntegral (v `shiftR` s) | s <- [24, 16, 8, 0]]
  , B.singleton (fromIntegral dl), B.replicate dl 1, B.singleton (fromIntegral sl), B.replicate sl 2
  , B.pack [0, 0x40, 0x14], B.replicate 20 0 ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
-- # Endpoints that receive a version 1 long header with a
-- # value larger than 20 MUST drop the packet.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
-- # Endpoints that receive a version 1 long header
-- # with a value larger than 20 MUST drop the packet.
prop_cidTooLong :: Property
prop_cidTooLong = forAll (frequency [(1, pure 21), (3, choose (21, 255))]) $ \big -> forAll (choose (0, 20)) $ \ok ->
  parsePacket 8 (rawLong 1 0xc0 big ok) 0 === Discarded ConnectionIdTooLong
  .&&. parsePacket 8 (rawLong 1 0xc0 ok big) 0 === Discarded ConnectionIdTooLong
  .&&. (case parsePacket 8 (rawLong 1 0xc0 20 20) 0 of
          Parsed pk -> B.length (packetDcid pk) === 20 .&&. B.length (packetScid pk) === 20
          other -> counterexample (show other) False)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
-- # In order to properly
-- # form a Version Negotiation packet, servers SHOULD be able to read
-- # longer connection IDs from other QUIC versions.
prop_otherVersion :: Property
prop_otherVersion = forAll (choose (2, maxBound :: Word32)) $ \v ->
  forAll (choose (0, 255)) $ \dl -> forAll (choose (0, 255)) $ \sl ->
  parsePacket 8 (rawLong v 0x80 dl sl) 0 === OtherVersion v (B.replicate dl 1) (B.replicate sl 2)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
-- # Packets containing a zero
-- # value for this bit are not valid packets in this version and MUST
-- # be discarded.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.3.1
-- # Packets
-- # containing a zero value for this bit are not valid packets in this
-- # version and MUST be discarded.
prop_fixedBit :: Property
prop_fixedBit = forAll (choose (0, 20)) $ \dl ->
  parsePacket 8 (rawLong 1 0x80 dl 0) 0 === Discarded FixedBitZero
  .&&. parsePacket 8 (B.pack (0x00 : replicate 30 0)) 0 === Discarded FixedBitZero
  .&&. parsePacket 8 (rawLong 7 0x80 dl 0) 0 === OtherVersion 7 (B.replicate dl 1) B.empty

prop_vnReceived :: Property
prop_vnReceived = forAll (choose (0, 20)) $ \dl ->
  parsePacket 8 (rawLong 0 0xc0 dl 3) 0 === VersionNegotiationReceived

prop_truncated :: Long -> Property
prop_truncated l =
  let bs = encodeLong l
  in conjoin [ counterexample (show k) (parsePacket 8 (B.take k bs) 0 === Discarded Truncated)
             | k <- [0 .. B.length bs - 1] ]

prop_anyOctets :: [Word8] -> Property
prop_anyOctets ws = forAll (choose (0, 20)) $ \dl ->
  let bs = B.pack ws
  in conjoin [ case p of
                 Parsed pk -> counterexample (show pk) $
                   o <= packetNumberOffset pk && packetNumberOffset pk <= packetEnd pk && packetEnd pk <= B.length bs
                 _ -> property True
             | (o, p) <- parseDatagram dl bs ]

-- = https://www.rfc-editor.org/rfc/rfc8999#section-6
-- # An endpoint MUST include the value from the Source Connection ID
-- # field of the packet it receives in the Destination Connection ID
-- # field.
--
-- = https://www.rfc-editor.org/rfc/rfc8999#section-6
-- # The value for the Source Connection ID field MUST be copied
-- # from the Destination Connection ID field of the received packet,
-- # which is initially randomly selected by a client.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.1
-- # Where QUIC
-- # might be multiplexed with other protocols (see [RFC7983]), servers
-- # SHOULD set the most significant bit of this field (0x40) to 1 so that
-- # Version Negotiation packets appear to have the Fixed Bit field.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.1
-- # The Version field of a Version Negotiation packet MUST be set to
-- # 0x00000000.
prop_vnWritten :: Word8 -> Property
prop_vnWritten r = forAll (choose (0, 255)) $ \dl -> forAll (choose (0, 255)) $ \sl ->
  forAll (listOf1 arbitrary) $ \versions ->
  let theirDcid = B.replicate dl 3
      theirScid = B.replicate sl 4
      vn = versionNegotiation r theirDcid theirScid versions
      versionsAt = 7 + sl + dl
  in testBit (B.head vn) 7 .&&. testBit (B.head vn) 6
     .&&. B.take 4 (B.drop 1 vn) === B.pack [0, 0, 0, 0]
     .&&. B.index vn 5 === fromIntegral sl .&&. B.take sl (B.drop 6 vn) === theirScid
     .&&. B.index vn (6 + sl) === fromIntegral dl .&&. B.take dl (B.drop (7 + sl) vn) === theirDcid
     .&&. B.drop versionsAt vn === B.concat [ B.pack [fromIntegral (v `shiftR` s) | s <- [24, 16, 8, 0]] | v <- versions ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
-- # An endpoint MUST
-- # treat receipt of a packet that has a non-zero value for these bits
-- # after removing both packet and header protection as a connection
-- # error of type PROTOCOL_VIOLATION.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.3.1
-- # An endpoint MUST treat receipt of a
-- # packet that has a non-zero value for these bits, after removing
-- # both packet and header protection, as a connection error of type
-- # PROTOCOL_VIOLATION.
firstOctetBits :: Property
firstOctetBits = conjoin
  [ packetNumberLength b === fromIntegral (b .&. 3) + 1
    .&&. reservedBitsClear b === (if testBit b 7 then not (testBit b 3 || testBit b 2) else not (testBit b 4 || testBit b 3))
    .&&. keyPhase b === testBit b 2
  | b <- [minBound .. maxBound :: Word8] ]

-- | A client's Initial, with a token (ours never carry one).
rawInitial :: B.ByteString -> Int -> B.ByteString
rawInitial token payload = B.concat
  [ B.pack [0xc0, 0, 0, 0, 1, 8], B.replicate 8 1, B.pack [0]
  , varint (B.length token), token, varint payload, B.replicate payload 0 ]
  where
    varint n
      | n < 64 = B.singleton (fromIntegral n)
      | otherwise = B.pack [0x40 .|. fromIntegral (n `shiftR` 8), fromIntegral n]

prop_initialToken :: Property
prop_initialToken = forAll (choose (0, 200)) $ \n -> forAll (choose (20, 100)) $ \payload ->
  let token = B.replicate n 0x5a
      bs = rawInitial token payload
  in (case parsePacket 8 bs 0 of
        Parsed pk -> packetToken pk === token .&&. packetEnd pk === B.length bs
        other -> counterexample (show other) False)
     .&&. conjoin [ parsePacket 8 (B.take k bs) 0 === Discarded Truncated | k <- [0 .. B.length bs - 1] ]

prop_retryShort :: Property
prop_retryShort = forAll (choose (0, 15)) $ \k ->
  parsePacket 8 (retryPacket B.empty (B.replicate 8 2) B.empty <> B.replicate k 0) 0 === Discarded Truncated

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.3.1
-- # The value included prior to
-- # protection MUST be set to 0.
prop_shortBits :: Bool -> Bool -> Property
prop_shortBits spin phase = forAll (choose (1, 4)) $ \n ->
  let b = B.head (shortHeader (B.replicate 8 1) spin phase n 9)
  in keyPhase b === phase .&&. testBit b 5 === spin .&&. packetNumberLength b === n
     .&&. reservedBitsClear b .&&. testBit b 6 .&&. not (testBit b 7)

-- | Appendix A.3's window is (expected - half, expected + half]: a
-- number a half window below the expected one is taken as the one a
-- half window above it.
pnWindowEdges :: Property
pnWindowEdges = conjoin
  [ counterexample (show (nbits, largest, d)) $
      decodePacketNumber (Just (fromInteger largest)) (fromInteger (target `mod` win)) nbits
        === fromInteger (if d == negate hwin then expected + hwin else target)
  | nbits <- [8, 16, 24, 32]
  , let win = 2 ^ nbits :: Integer
        hwin = win `div` 2
  -- the expected number in the lower half of its window, and in the upper
  , largest <- [3 * win + 5, 8 * win - 1, 5 * win + hwin + 7]
  , let expected = largest + 1
  , d <- [negate hwin, negate hwin + 1, 0, hwin - 1, hwin]
  , let target = expected + d ]

-- | With nothing acknowledged, packet number p has p + 1 unacknowledged
-- (Appendix A.2): each length holds up to just under half its range.
pnLengthEdges :: Property
pnLengthEdges = conjoin
  [ packetNumberLengthFor (half - 2) Nothing === n .&&. packetNumberLengthFor (half - 1) Nothing === min 4 (n + 1)
  | n <- [1, 2, 3]
  , let half = 1 `shiftL` (8 * n - 1) :: Word64 ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-5.4.2
-- # An endpoint MUST discard packets that are not long enough to contain
-- # a complete sample.
tooShortToSample :: Property
tooShortToSample = conjoin
  [ parsePacket 8 (longOf 19) 0 === Discarded TooShortToSample
  , isParsed (parsePacket 8 (longOf 20) 0)
  , parsePacket 8 (shortOf 19) 0 === Discarded TooShortToSample
  , isParsed (parsePacket 8 (shortOf 20) 0) ]
  where
    longOf n = longHeader Handshake (B.replicate 8 1) (B.replicate 8 2) B.empty 1 0 (n - 1) <> B.replicate (n - 1) 0
    shortOf n = B.pack (0x40 : replicate 8 1) <> B.replicate n 0
    isParsed (Parsed _) = property True
    isParsed other = counterexample (show other) False
