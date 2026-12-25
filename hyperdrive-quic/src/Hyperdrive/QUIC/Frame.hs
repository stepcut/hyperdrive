-- | QUIC frames (RFC 9000, Sections 12.4, 12.5 and 19): decoding a
-- packet's payload and encoding frames.
--
-- A payload is decoded whole before any frame is acted on, so an error
-- in a later frame discards the packet before an earlier one has had an
-- effect (docs/quic-design.md, second review CONCERN 12).
--
-- What needs no connection state is checked here: the syntax, the
-- packet types a frame may appear in, the frame type's encoding, and
-- the limits a field's value has by itself. What needs state (stream
-- states, flow control, connection ID bookkeeping, which frames a server
-- refuses) is the connection core's. Data, tokens and connection IDs are
-- slices of the payload; the core copies what it keeps.
module Hyperdrive.QUIC.Frame
  ( Frame(..)
  , StreamKind(..)
  , AckRange
  , FrameError(..)
  , decodeFrames
  , encodeFrame
  , encodeAckLongDelay
  , encodeFrames
  , encodeStreamPieces
  , encodeStreamLast
  , streamFrameOverhead
  , streamLastOverhead
  , maxOffset
  , maxStreamCount
  ) where

import Data.Bits (testBit, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.Word (Word64)
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Packet (PacketType(..))
import Hyperdrive.QUIC.Varint

-- | A stream's kind, for the frames that count streams and for the
-- application's 'PeerStreamLimit'.
data StreamKind = Bidirectional | Unidirectional
  deriving (Eq, Ord, Show)

-- | Packet numbers from the first to the last, inclusive.
type AckRange = (Word64, Word64)

data Frame
  = Padding !Int                       -- ^ a run of PADDING frames, as many as octets
  | Ping
  | Ack
      { ackLargest :: !Word64
      , ackDelay   :: !Word64          -- ^ as sent, before the exponent
      , ackRanges  :: ![AckRange]      -- ^ highest first; the first ends at ackLargest
      , ackEcn     :: !(Maybe (Word64, Word64, Word64))  -- ^ ECT(0), ECT(1), ECN-CE
      }
  | ResetStream !Word64 !Word64 !Word64 -- ^ stream, application error, final size
  | StopSending !Word64 !Word64         -- ^ stream, application error
  | Crypto !Word64 !ByteString          -- ^ offset, data
  | NewToken !ByteString
  | Stream
      { streamId     :: !Word64
      , streamOffset :: !Word64
      , streamData   :: !ByteString
      , streamFin    :: !Bool
      }
  | MaxData !Word64
  | MaxStreamData !Word64 !Word64       -- ^ stream, maximum
  | MaxStreams !StreamKind !Word64
  | DataBlocked !Word64
  | StreamDataBlocked !Word64 !Word64   -- ^ stream, limit
  | StreamsBlocked !StreamKind !Word64
  | NewConnectionId
      { ncidSequence      :: !Word64
      , ncidRetirePriorTo :: !Word64
      , ncidConnectionId  :: !ByteString
      , ncidResetToken    :: !ByteString   -- ^ 16 octets
      }
  | RetireConnectionId !Word64
  | PathChallenge !ByteString           -- ^ 8 octets
  | PathResponse !ByteString            -- ^ 8 octets
  | ConnectionClose
      { closeError     :: !Word64
      , closeFrameType :: !(Maybe Word64) -- ^ a transport error's (0x1c); Nothing for an application's (0x1d)
      , closeReason    :: !ByteString
      }
  | HandshakeDone
  deriving (Eq, Show)

-- | A connection error found while decoding: its code, the type of the
-- frame it was found in (CONNECTION_CLOSE carries it), and what was
-- wrong.
data FrameError = FrameError
  { frameErrorCode   :: !TransportError
  , frameErrorType   :: !Word64
  , frameErrorReason :: !String
  } deriving (Eq, Show)

-- | The largest offset plus length of a STREAM or CRYPTO frame: 2^62 - 1
-- (Sections 19.6, 19.8).
maxOffset :: Word64
maxOffset = maxVarint

-- | The largest stream count MAX_STREAMS and STREAMS_BLOCKED may carry:
-- 2^60 (Sections 19.11, 19.14).
maxStreamCount :: Word64
maxStreamCount = 0x1000000000000000

-- | The frames of a packet's payload, in order.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
-- # The payload of a packet that contains frames MUST contain at least
-- # one frame, and MAY contain multiple frames and multiple frame types.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
-- # An endpoint MUST treat receipt of a packet containing no frames as a
-- # connection error of type PROTOCOL_VIOLATION.
decodeFrames :: PacketType -> ByteString -> Either FrameError [Frame]
decodeFrames pt bs
  | B.null bs = Left (FrameError protocolViolation 0 "a packet with no frames")
  | otherwise = go 0 []
  where
    len = B.length bs
    go i acc
      | i >= len = Right (reverse acc)
      | otherwise = case decodeVarint bs i of
          Incomplete -> Left (FrameError frameEncodingError 0 "a frame type cut short")
          Decoded ty j
            -- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
            -- # An endpoint MUST treat the receipt of a frame of unknown type as a
            -- # connection error of type FRAME_ENCODING_ERROR.
            | ty == 0x30 || ty == 0x31 ->
                -- DATAGRAM (RFC 9221), which we never negotiate: "MUST
                -- terminate the connection with an error of type
                -- PROTOCOL_VIOLATION" (RFC 9221, Section 3)
                Left (FrameError protocolViolation ty "DATAGRAM, not negotiated")
            | ty > 0x1e -> Left (FrameError frameEncodingError ty "an unknown frame type")
            -- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
            -- # To ensure simple and efficient
            -- # implementations of frame parsing, a frame type MUST use the shortest
            -- # possible encoding.
            --
            -- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
            -- # An endpoint MAY treat the
            -- # receipt of a frame type that uses a longer encoding than necessary as
            -- # a connection error of type PROTOCOL_VIOLATION.
            | j - i /= varintLength ty -> Left (FrameError protocolViolation ty "a frame type not in its shortest encoding")
            -- = https://www.rfc-editor.org/rfc/rfc9000#section-12.4
            -- # An endpoint MUST treat
            -- # receipt of a frame in a packet type that is not permitted as a
            -- # connection error of type PROTOCOL_VIOLATION.
            | not (permitted pt ty) -> Left (FrameError protocolViolation ty "a frame not permitted in this packet type")
            | otherwise -> case frame ty j of
                Left e -> Left e
                Right (f, k) -> go k (f : acc)

    frame :: Word64 -> Int -> Either FrameError (Frame, Int)
    frame ty i = case ty of
      0x00 -> let end = maybe len (+ i) (B.findIndex (/= 0) (BU.unsafeDrop i bs))
              in Right (Padding (end - i + 1), end)
      0x01 -> Right (Ping, i)
      0x02 -> ack False
      0x03 -> ack True
      0x04 -> do
        (s, i1) <- var i
        (e, i2) <- var i1
        (n, i3) <- var i2
        pure (ResetStream s e n, i3)
      0x05 -> do
        (s, i1) <- var i
        (e, i2) <- var i1
        pure (StopSending s e, i2)
      0x06 -> do
        (off, i1) <- var i
        (n, i2) <- var i1
        (d, i3) <- octets n i2
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.6
        -- # Receipt of a frame that exceeds
        -- # this limit MUST be treated as a connection error of type
        -- # FRAME_ENCODING_ERROR or CRYPTO_BUFFER_EXCEEDED.
        if off > maxOffset - n then bad frameEncodingError "CRYPTO past 2^62 - 1" else pure (Crypto off d, i3)
      0x07 -> do
        (n, i1) <- var i
        (t, i2) <- octets n i1
        pure (NewToken t, i2)
      _ | ty >= 0x08 && ty <= 0x0f -> do
        (s, i1) <- var i
        (off, i2) <- if testBit ty 2 then var i1 else pure (0, i1)
        (d, i3) <- if testBit ty 1
          then var i2 >>= \(n, at) -> octets n at
          else pure (BU.unsafeDrop i2 bs, len)
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.8
        -- # Receipt of a frame that exceeds this limit
        -- # MUST be treated as a connection error of type FRAME_ENCODING_ERROR or
        -- # FLOW_CONTROL_ERROR.
        if off > maxOffset - fromIntegral (B.length d)
          then bad frameEncodingError "STREAM past 2^62 - 1"
          else pure (Stream s off d (testBit ty 0), i3)
      0x10 -> do
        (m, i1) <- var i
        pure (MaxData m, i1)
      0x11 -> do
        (s, i1) <- var i
        (m, i2) <- var i1
        pure (MaxStreamData s m, i2)
      0x12 -> streams MaxStreams Bidirectional
      0x13 -> streams MaxStreams Unidirectional
      0x14 -> do
        (m, i1) <- var i
        pure (DataBlocked m, i1)
      0x15 -> do
        (s, i1) <- var i
        (m, i2) <- var i1
        pure (StreamDataBlocked s m, i2)
      0x16 -> streams StreamsBlocked Bidirectional
      0x17 -> streams StreamsBlocked Unidirectional
      0x18 -> do
        (sq, i1) <- var i
        (rpt, i2) <- var i1
        (n, i3) <- octets 1 i2
        let cidLen = fromIntegral (B.head n) :: Word64
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.15
        -- # Values less than 1 and greater than 20 are invalid
        -- # and MUST be treated as a connection error of type
        -- # FRAME_ENCODING_ERROR.
        if cidLen < 1 || cidLen > 20 then bad frameEncodingError "a connection ID length not 1 to 20" else do
          (cid, i4) <- octets cidLen i3
          (token, i5) <- octets 16 i4
          -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.15
          -- # Receiving a value in the Retire Prior To field that is greater than
          -- # that in the Sequence Number field MUST be treated as a connection
          -- # error of type FRAME_ENCODING_ERROR.
          if rpt > sq then bad frameEncodingError "Retire Prior To above the Sequence Number"
            else pure (NewConnectionId sq rpt cid token, i5)
      0x19 -> do
        (sq, i1) <- var i
        pure (RetireConnectionId sq, i1)
      0x1a -> do
        (d, i1) <- octets 8 i
        pure (PathChallenge d, i1)
      0x1b -> do
        (d, i1) <- octets 8 i
        pure (PathResponse d, i1)
      0x1c -> do
        (e, i1) <- var i
        (ft, i2) <- var i1
        (n, i3) <- var i2
        (r, i4) <- octets n i3
        pure (ConnectionClose e (Just ft) r, i4)
      0x1d -> do
        (e, i1) <- var i
        (n, i2) <- var i1
        (r, i3) <- octets n i2
        pure (ConnectionClose e Nothing r, i3)
      _ -> pure (HandshakeDone, i)    -- 0x1e; types above were refused before
      where
        bad :: TransportError -> String -> Either FrameError a
        bad code reason = Left (FrameError code ty reason)
        var :: Int -> Either FrameError (Word64, Int)
        var at = case decodeVarint bs at of
          Incomplete -> bad frameEncodingError "a frame cut short"
          Decoded v k -> Right (v, k)
        octets :: Word64 -> Int -> Either FrameError (ByteString, Int)
        octets n at
          | n > fromIntegral (len - at) = bad frameEncodingError "a frame cut short"
          | otherwise = let k = fromIntegral n in Right (BU.unsafeTake k (BU.unsafeDrop at bs), at + k)
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.11
        -- # Receipt of a frame that
        -- # permits opening of a stream larger than this limit MUST be treated
        -- # as a connection error of type FRAME_ENCODING_ERROR.
        --
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.14
        -- # Receipt of a frame that encodes a larger
        -- # stream ID MUST be treated as a connection error of type
        -- # STREAM_LIMIT_ERROR or FRAME_ENCODING_ERROR.
        streams mk dir = do
          (n, i1) <- var i
          if n > maxStreamCount then bad frameEncodingError "a stream count above 2^60" else pure (mk dir n, i1)
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.3
        -- # QUIC implementations MUST properly handle both
        -- # types, and, if they have enabled ECN for packets they send, they
        -- # SHOULD use the information in the ECN section to manage their
        -- # congestion state.
        ack ecn = do
          (largest, i1) <- var i
          (delay, i2) <- var i1
          (count, i3) <- var i2
          (first, i4) <- var i3
          -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.3.1
          -- # If any computed packet number is negative, an endpoint MUST generate
          -- # a connection error of type FRAME_ENCODING_ERROR.
          if first > largest then bad frameEncodingError "an ACK range below packet number 0" else do
            (ranges, i5) <- gaps count (largest - first) i4 [(largest - first, largest)]
            (counts, i6) <- if ecn
              then do
                (a, j1) <- var i5
                (b, j2) <- var j1
                (c, j3) <- var j2
                pure (Just (a, b, c), j3)
              else pure (Nothing, i5)
            pure (Ack largest delay ranges counts, i6)
        -- each range takes at least two octets, so a count larger than the
        -- payload ends at its end
        gaps :: Word64 -> Word64 -> Int -> [AckRange] -> Either FrameError ([AckRange], Int)
        gaps 0 _ at acc = Right (reverse acc, at)
        gaps n low at acc = do
          (gap, j1) <- var at
          (rangeLen, j2) <- var j1
          -- the next range's largest is two below the previous smallest,
          -- less the gap; its smallest is that, less the range length
          -- (Section 19.3.1); neither may go below 0
          if low < gap + 2 then bad frameEncodingError "an ACK range below packet number 0" else do
            let high = low - gap - 2
            if high < rangeLen then bad frameEncodingError "an ACK range below packet number 0" else do
              let low' = high - rangeLen
              gaps (n - 1) low' j2 ((low', high) : acc)

-- | The packet types a frame type may appear in (Table 3's Pkts column).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.5
-- # CONNECTION_CLOSE
-- # frames signaling application errors (type 0x1d) MUST only appear
-- # in the application data packet number space.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.5
-- # *  All other frame types MUST only be sent in the application data
-- # packet number space.
permitted :: PacketType -> Word64 -> Bool
permitted pt ty
  | ty <= 0x01 = True                                   -- PADDING, PING: IH01
  | ty == 0x02 || ty == 0x03 || ty == 0x06 = pt /= ZeroRtt  -- ACK, CRYPTO: IH_1
  | ty == 0x1c = True                                   -- CONNECTION_CLOSE 0x1c: ih01
  | ty == 0x07 || ty == 0x1b || ty == 0x1e = pt == OneRtt   -- NEW_TOKEN, PATH_RESPONSE, HANDSHAKE_DONE: ___1
  | otherwise = pt == ZeroRtt || pt == OneRtt           -- __01, CONNECTION_CLOSE 0x1d among them

-- | An ACK frame, its ACK Delay's octets given.
ackWith :: ByteString -> Word64 -> [AckRange] -> Maybe (Word64, Word64, Word64) -> ByteString
ackWith delay largest ranges ecn = B.concat $
  [ encodeVarint (if ecn == Nothing then 0x02 else 0x03), encodeVarint largest, delay
  , encodeVarint (fromIntegral (max 0 (length ranges - 1))) ]
  ++ (case ranges of
        [] -> [encodeVarint 0]
        (low, high) : rest -> encodeVarint (high - low) : go low rest)
  ++ maybe [] (\(a, b, c) -> [encodeVarint a, encodeVarint b, encodeVarint c]) ecn
  where
    go _ [] = []
    go prevLow ((low, high) : rest) = encodeVarint (prevLow - high - 2) : encodeVarint (high - low) : go low rest

-- | An ACK frame with its ACK Delay in 8 octets, any other frame as
-- 'encodeFrame' has it. It lengthens a packet of an ACK alone, which
-- PADDING would put in flight (RFC 9002 Section 2) where the ACK is not.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-16
-- # Values do not need to be encoded on the minimum number of bytes
-- # necessary, with the sole exception of the Frame Type field; see
-- # Section 12.4.
encodeAckLongDelay :: Frame -> ByteString
encodeAckLongDelay f = case f of
  Ack largest delay ranges ecn -> ackWith (encodeVarintLength 8 delay) largest ranges ecn
  _ -> encodeFrame f

-- | A frame's encoding. A STREAM frame always carries its Length (and
-- its Offset when not 0), so frames can follow it.
--
-- A reason phrase is written as the octets given. RFC 9000 Section 19.19
-- says it SHOULD be UTF-8; that is cited where the core makes phrases,
-- not here, since this function checks nothing about them.
encodeFrame :: Frame -> ByteString
encodeFrame f = case f of
  Padding n -> B.replicate n 0
  Ping -> v 0x01
  Ack largest delay ranges ecn -> ackWith (v delay) largest ranges ecn
  ResetStream s e n -> B.concat [v 0x04, v s, v e, v n]
  StopSending s e -> B.concat [v 0x05, v s, v e]
  Crypto off d -> B.concat [v 0x06, v off, v (len d), d]
  NewToken t -> B.concat [v 0x07, v (len t), t]
  Stream s off d fin -> B.concat
    [ v (0x08 .|. (if off /= 0 then 0x04 else 0) .|. 0x02 .|. (if fin then 0x01 else 0))
    , v s, if off /= 0 then v off else B.empty, v (len d), d ]
  MaxData m -> B.concat [v 0x10, v m]
  MaxStreamData s m -> B.concat [v 0x11, v s, v m]
  MaxStreams d n -> B.concat [v (if d == Bidirectional then 0x12 else 0x13), v n]
  DataBlocked m -> B.concat [v 0x14, v m]
  StreamDataBlocked s m -> B.concat [v 0x15, v s, v m]
  StreamsBlocked d n -> B.concat [v (if d == Bidirectional then 0x16 else 0x17), v n]
  NewConnectionId sq rpt cid token -> B.concat
    [v 0x18, v sq, v rpt, B.singleton (fromIntegral (B.length cid)), cid, token]
  RetireConnectionId sq -> B.concat [v 0x19, v sq]
  PathChallenge d -> B.concat [v 0x1a, d]
  PathResponse d -> B.concat [v 0x1b, d]
  ConnectionClose e (Just ft) r -> B.concat [v 0x1c, v e, v ft, v (len r), r]
  ConnectionClose e Nothing r -> B.concat [v 0x1d, v e, v (len r), r]
  HandshakeDone -> v 0x1e
  where
    v = encodeVarint
    len = fromIntegral . B.length

encodeFrames :: [Frame] -> ByteString
encodeFrames = B.concat . map encodeFrame

-- | A STREAM frame without its Length, its data reaching the packet's
-- end: only as a packet's last frame (R19).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.8
-- # If this bit is set to 0, the Length
-- #       field is absent and the Stream Data field extends to the end of
-- #       the packet.
encodeStreamLast :: Word64 -> Word64 -> [ByteString] -> Bool -> ByteString
encodeStreamLast s off ds fin = B.concat $
  [ encodeVarint (0x08 .|. (if off /= 0 then 0x04 else 0) .|. (if fin then 0x01 else 0))
  , encodeVarint s, if off /= 0 then encodeVarint off else B.empty ] ++ ds

-- | A STREAM frame with its Length, its data given as pieces: as
-- 'encodeFrame' would encode their concatenation, copied once.
encodeStreamPieces :: Word64 -> Word64 -> [ByteString] -> Bool -> ByteString
encodeStreamPieces s off ds fin = B.concat $
  [ encodeVarint (0x08 .|. (if off /= 0 then 0x04 else 0) .|. 0x02 .|. (if fin then 0x01 else 0))
  , encodeVarint s, if off /= 0 then encodeVarint off else B.empty
  , encodeVarint (fromIntegral (sum (map B.length ds))) ] ++ ds

-- | The octets of a STREAM frame's type, stream ID, offset and Length,
-- for @n@ octets of data.
streamFrameOverhead :: Word64 -> Word64 -> Int -> Int
streamFrameOverhead s off n = streamLastOverhead s off + varintLength (fromIntegral n)

-- | The octets of a STREAM frame's type, stream ID and offset: the
-- overhead of one without its Length.
streamLastOverhead :: Word64 -> Word64 -> Int
streamLastOverhead s off = 1 + varintLength s + (if off /= 0 then varintLength off else 0)
