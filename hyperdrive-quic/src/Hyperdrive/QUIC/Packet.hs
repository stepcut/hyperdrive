-- | QUIC packet headers (RFC 8999, RFC 9000 Section 17) and packet
-- numbers (Section 17.1, Appendix A.2 and A.3), without protection.
--
-- Parsing reads what header protection leaves visible: the form, the
-- version, the connection IDs, an Initial's token, a long header's
-- Length, and so where the packet number starts and the packet ends.
-- The first octet's low bits and the packet number are read after the
-- mask is removed, with 'packetNumberLength', 'reservedBitsClear' and
-- 'keyPhase'. Connection IDs and tokens are slices of the datagram: the
-- core copies what it keeps (docs/quic-design.md, Q3).
module Hyperdrive.QUIC.Packet
  ( -- * Versions and limits
    version1
  , maxConnectionIdLength
    -- * Parsing
  , PacketType(..)
  , Packet(..)
  , Parsed(..)
  , Discard(..)
  , parsePacket
  , parseDatagram
    -- * After header protection is removed
  , packetNumberLength
  , reservedBitsClear
  , keyPhase
    -- * Packet numbers
  , decodePacketNumber
  , packetNumberLengthFor
    -- * Writing
  , longHeader
  , shortHeader
  , versionNegotiation
  , retryPacket
  , retryPseudoPacket
  ) where

import Data.Bits (complement, shiftL, shiftR, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.Word (Word32, Word64, Word8)
import Hyperdrive.QUIC.Varint

version1 :: Word32
version1 = 0x00000001

-- | Version 1's limit on connection IDs (Section 17.2); other versions'
-- may be up to 255 octets (RFC 8999 Section 5.1).
maxConnectionIdLength :: Int
maxConnectionIdLength = 20

data PacketType = Initial | ZeroRtt | Handshake | Retry | OneRtt
  deriving (Eq, Show, Enum, Bounded)

-- | One version 1 packet within a datagram. Offsets are the datagram's.
data Packet = Packet
  { packetType         :: !PacketType
  , packetDcid         :: !ByteString
  , packetScid         :: !ByteString   -- ^ empty for 1-RTT
  , packetToken        :: !ByteString   -- ^ an Initial's or a Retry's; empty otherwise
  , packetNumberOffset :: !Int          -- ^ for a Retry, where its integrity tag starts
  , packetEnd          :: !Int          -- ^ where the next coalesced packet would start
  } deriving (Eq, Show)

data Parsed
  = Parsed !Packet
  | OtherVersion !Word32 !ByteString !ByteString
    -- ^ a long header of a version we do not speak, with its connection
    -- IDs read by RFC 8999's rules: enough to answer with Version
    -- Negotiation
  | VersionNegotiationReceived
    -- ^ a server never answers one (docs/quic-design.md, Q8)
  | Discarded !Discard
  deriving (Eq, Show)

data Discard
  = Truncated              -- ^ the header or the Length runs past the datagram
  | FixedBitZero
  | ConnectionIdTooLong
  | TooShortToSample       -- ^ fewer than 20 octets from the packet number on (RFC 9001 Section 5.4.2)
  deriving (Eq, Show)

-- | The packet at an offset. A short header's Destination Connection
-- ID has the length of our connection IDs, which the header does not
-- say (Section 17.3.1).
parsePacket :: Int -> ByteString -> Int -> Parsed
parsePacket shortDcidLength bs i
  | i >= B.length bs = Discarded Truncated
  | testBit b0 7 = long
  | otherwise = short
  where
    b0 = BU.unsafeIndex bs i
    len = B.length bs
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
    -- # Packets containing a zero
    -- # value for this bit are not valid packets in this version and MUST
    -- # be discarded.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.3.1
    -- # Packets
    -- # containing a zero value for this bit are not valid packets in this
    -- # version and MUST be discarded.
    fixedBit = testBit b0 6
    short
      | not fixedBit = Discarded FixedBitZero
      | i + 1 + shortDcidLength > len = Discarded Truncated
      | len - (i + 1 + shortDcidLength) < sampleNeeds = Discarded TooShortToSample
      | otherwise = Parsed Packet
          { packetType = OneRtt
          , packetDcid = slice (i + 1) shortDcidLength
          , packetScid = B.empty
          , packetToken = B.empty
          , packetNumberOffset = i + 1 + shortDcidLength
          , packetEnd = len }
    long
      | i + 6 > len = Discarded Truncated
      | otherwise =
          let version = word32At (i + 1)
              dcidLen = fromIntegral (BU.unsafeIndex bs (i + 5))
              dcidAt = i + 6
              scidLenAt = dcidAt + dcidLen
          in if scidLenAt >= len then Discarded Truncated else
          let scidLen = fromIntegral (BU.unsafeIndex bs scidLenAt)
              scidAt = scidLenAt + 1
              rest = scidAt + scidLen
              dcid = slice dcidAt dcidLen
              scid = slice scidAt scidLen
          in if rest > len then Discarded Truncated
             -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
             -- # In order to properly
             -- # form a Version Negotiation packet, servers SHOULD be able to read
             -- # longer connection IDs from other QUIC versions.
             else if version == 0 then VersionNegotiationReceived
             else if version /= version1 then OtherVersion version dcid scid
             else if not fixedBit then Discarded FixedBitZero
             -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
             -- # Endpoints that receive a version 1 long header with a
             -- # value larger than 20 MUST drop the packet.
             --
             -- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
             -- # Endpoints that receive a version 1 long header
             -- # with a value larger than 20 MUST drop the packet.
             else if dcidLen > maxConnectionIdLength || scidLen > maxConnectionIdLength
               then Discarded ConnectionIdTooLong
             else v1 (toEnum (fromIntegral ((b0 `shiftR` 4) .&. 0x03))) dcid scid rest
    v1 ty dcid scid at = case ty of
      Initial -> case decodeVarint bs at of
        Incomplete -> Discarded Truncated
        Decoded tokenLen afterLen
          | tokenLen > fromIntegral (len - afterLen) -> Discarded Truncated
          | otherwise ->
              let tokenAt = afterLen
                  n = fromIntegral tokenLen
              in withLength ty dcid scid (slice tokenAt n) (tokenAt + n)
      Retry
        | len - at < 16 -> Discarded Truncated
        | otherwise -> Parsed Packet
            { packetType = Retry, packetDcid = dcid, packetScid = scid
            , packetToken = slice at (len - 16 - at)
            , packetNumberOffset = len - 16, packetEnd = len }
      _ -> withLength ty dcid scid B.empty at
    withLength ty dcid scid token at = case decodeVarint bs at of
      Incomplete -> Discarded Truncated
      Decoded payloadLen pnAt
        | payloadLen > fromIntegral (len - pnAt) -> Discarded Truncated
        | payloadLen < fromIntegral sampleNeeds -> Discarded TooShortToSample
        | otherwise -> Parsed Packet
            { packetType = ty, packetDcid = dcid, packetScid = scid, packetToken = token
            , packetNumberOffset = pnAt, packetEnd = pnAt + fromIntegral payloadLen }
    -- Header protection samples 16 octets, 4 past the packet number's
    -- start (RFC 9001 Section 5.4.2), so a packet must have 20 octets
    -- from there. Senders pad to make it so.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9001#section-5.4.2
    -- # An endpoint MUST discard packets that are not long enough to contain
    -- # a complete sample.
    sampleNeeds = 20 :: Int
    slice at n = BU.unsafeTake n (BU.unsafeDrop at bs)
    word32At at = foldl (\acc k -> acc `shiftL` 8 .|. fromIntegral (BU.unsafeIndex bs (at + k))) 0 [0 .. 3]

-- | Every packet of a datagram, in order, with its offset.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.2
-- # Receivers MUST be able to
-- # process coalesced packets.
--
-- A packet whose end cannot be found (a short header or a Retry runs to
-- the end of the datagram; a discarded or unknown one has no reliable
-- Length) is the last.
parseDatagram :: Int -> ByteString -> [(Int, Parsed)]
parseDatagram shortDcidLength bs = go 0
  where
    go i
      | i >= B.length bs = []
      | otherwise = case parsePacket shortDcidLength bs i of
          p@(Parsed pk)
            | packetType pk `elem` [OneRtt, Retry] -> [(i, p)]
            | otherwise -> (i, p) : go (packetEnd pk)
          other -> [(i, other)]

-- | The Packet Number Length bits of a first octet whose protection has
-- been removed: 1 to 4 octets.
packetNumberLength :: Word8 -> Int
packetNumberLength b = fromIntegral (b .&. 0x03) + 1
{-# INLINE packetNumberLength #-}

-- | Whether the Reserved Bits of a first octet whose protection has
-- been removed are zero.
--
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
reservedBitsClear :: Word8 -> Bool
reservedBitsClear b
  | testBit b 7 = b .&. 0x0c == 0   -- long header
  | otherwise = b .&. 0x18 == 0     -- short header
{-# INLINE reservedBitsClear #-}

-- | A short header's Key Phase bit, once unprotected.
keyPhase :: Word8 -> Bool
keyPhase b = testBit b 2
{-# INLINE keyPhase #-}

-- | The full packet number from its truncated form, given the largest
-- processed so far in the space, if any (RFC 9000 Appendix A.3).
decodePacketNumber :: Maybe Word64 -> Word64 -> Int -> Word64
decodePacketNumber largest truncated nbits
  | candidate + hwin <= expected && candidate < (1 `shiftL` 62) - win = candidate + win
  | candidate > expected + hwin && candidate >= win = candidate - win
  | otherwise = candidate
  where
    expected = maybe 0 (+ 1) largest
    win = 1 `shiftL` nbits
    hwin = win `div` 2
    candidate = (expected .&. complement (win - 1)) .|. truncated

-- | How many octets to send a packet number in, given the largest the
-- peer has acknowledged in the space, if any (Appendix A.2).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.1
-- # After an acknowledgment is received for a packet number space, the
-- # sender MUST use a packet number size able to represent more than
-- # twice as large a range as the difference between the largest
-- # acknowledged packet number and the packet number being sent.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.1
-- # An endpoint SHOULD
-- # use a large enough packet number encoding to allow the packet number
-- # to be recovered even if the packet arrives after packets that are
-- # sent afterwards.
--
-- This follows Section 17.1's normative text ("more than twice as large
-- a range"), and Appendix A.2's pseudocode only approximately: at an
-- exact power of two, A.2's "log(num_unacked, 2) + 1" bits is one bit
-- short of more than twice the range, and this picks the next length.
-- The longer choice is the safe one.
packetNumberLengthFor :: Word64 -> Maybe Word64 -> Int
packetNumberLengthFor pn largestAcked = go 1
  where
    unacked = maybe (pn + 1) (pn -) largestAcked
    go n
      | n >= 4 = 4
      | 2 * unacked < 1 `shiftL` (8 * n) = n
      | otherwise = go (n + 1)

-- | A long header up to and including the packet number: Initial (with
-- its token, empty from a server) or Handshake. The Length counts the
-- packet number and the payload that follows, authentication tag
-- included, and takes at least two octets, so padding a packet up to
-- 16383 octets does not move its packet number (RFC 9001 Appendix A's
-- packets do the same).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
-- # The value
-- # included prior to protection MUST be set to 0.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.2
-- # Initial packets sent by the server MUST set the Token Length field
-- # to 0; clients that receive an Initial packet with a non-zero Token
-- # Length field MUST either discard the packet or generate a
-- # connection error of type PROTOCOL_VIOLATION.
longHeader :: PacketType -> ByteString -> ByteString -> ByteString -> Int -> Word64 -> Int -> ByteString
longHeader ty dcid scid token pnLen pn payloadLen = B.concat
  [ B.singleton (0xc0 .|. typeBits `shiftL` 4 .|. fromIntegral (pnLen - 1))
  , word32 version1
  , B.singleton (fromIntegral (B.length dcid)), dcid
  , B.singleton (fromIntegral (B.length scid)), scid
  , if ty == Initial then encodeVarint (fromIntegral (B.length token)) <> token else B.empty
  , encodeVarintLength (max 2 (varintLength len)) len
  , truncatedPn pnLen pn ]
  where
    len = fromIntegral (pnLen + payloadLen)
    typeBits = case ty of
      Initial -> 0
      ZeroRtt -> 1
      Handshake -> 2
      _ -> 3

-- | A short header up to and including the packet number.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.3.1
-- # The value included prior to
-- # protection MUST be set to 0.
shortHeader :: ByteString -> Bool -> Bool -> Int -> Word64 -> ByteString
shortHeader dcid spin phase pnLen pn = B.concat
  [ B.singleton (0x40 .|. bit spin 0x20 .|. bit phase 0x04 .|. fromIntegral (pnLen - 1))
  , dcid
  , truncatedPn pnLen pn ]
  where bit b v = if b then v else 0

-- | A Version Negotiation packet answering a long header of a version
-- we do not speak: its connection IDs swapped, our versions (with a
-- reserved one), and random low bits in the first octet.
--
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
versionNegotiation :: Word8 -> ByteString -> ByteString -> [Word32] -> ByteString
versionNegotiation random theirDcid theirScid versions = B.concat $
  [ B.singleton (0xc0 .|. (random .&. 0x3f))
  , word32 0
  , B.singleton (fromIntegral (B.length theirScid)), theirScid
  , B.singleton (fromIntegral (B.length theirDcid)), theirDcid ]
  ++ map word32 versions

-- | A Retry packet without its integrity tag (Section 17.2.5), which is
-- computed over 'retryPseudoPacket' (RFC 9001 Section 5.8).
retryPacket :: ByteString -> ByteString -> ByteString -> ByteString
retryPacket dcid scid token = B.concat
  [ B.singleton 0xf0, word32 version1
  , B.singleton (fromIntegral (B.length dcid)), dcid
  , B.singleton (fromIntegral (B.length scid)), scid
  , token ]

-- | The pseudo-packet the Retry integrity tag covers: the client's
-- original Destination Connection ID, then the Retry packet without its
-- tag (RFC 9001 Section 5.8, Figure 8).
retryPseudoPacket :: ByteString -> ByteString -> ByteString
retryPseudoPacket odcid retryWithoutTag =
  B.concat [B.singleton (fromIntegral (B.length odcid)), odcid, retryWithoutTag]

word32 :: Word32 -> ByteString
word32 v = B.pack [fromIntegral (v `shiftR` s) | s <- [24, 16, 8, 0]]

truncatedPn :: Int -> Word64 -> ByteString
truncatedPn n pn = B.pack [fromIntegral (pn `shiftR` (8 * k)) | k <- [n - 1, n - 2 .. 0]]
