-- | One packet-number space (RFC 9000, Section 12.3): the packet
-- numbers received and the acknowledgements owed for them, the packets
-- sent and what the peer acknowledges, and the CRYPTO data each way
-- (docs/quic-design.md, "Step 2: the handshake", Modules). Pure.
module Hyperdrive.QUIC.Space
  ( SpaceKind(..)
  , Space
  , newSpace
    -- * Received packets
  , Received(..)
  , receivePacket
  , isAckEliciting
  , largestReceived
  , receivedRanges
  , maxAckRanges
    -- * Acknowledgements owed
  , AckOwed(..)
  , ackOwed
  , ackFrame
  , ackSent
    -- * Sent packets
  , SentPacket(..)
  , Carried(..)
  , nextPacketNumber
  , largestAcked
  , packetSent
  , packetSentCarrying
  , ackReceived
  , AckError(..)
    -- * CRYPTO
  , maxForgettable
  , maxCryptoBuffer
  , maxCryptoPieces
  , CryptoError(..)
  , cryptoReceived
  , cryptoClose
  , cryptoQueue
  , cryptoResend
  , cryptoNextFrame
  , cryptoUnsent
  , cryptoHeld
    -- * Reassembly, shared with streams
  , uncovered
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import Data.Word (Word64)
import Hyperdrive.QUIC.Frame (AckRange, Frame(..), StreamKind)
import Hyperdrive.QUIC.Time

data SpaceKind = InitialSpace | HandshakeSpace | ApplicationSpace
  deriving (Eq, Ord, Show, Enum, Bounded)

data Space = Space
  { spKind            :: !SpaceKind
    -- received
  , spRanges          :: ![AckRange]       -- ^ highest first, at most 'maxAckRanges'
  , spFloor           :: !(Maybe Word64)    -- ^ every packet number up to this is a duplicate
  , spUnacked         :: !Int               -- ^ ack-eliciting packets received since our last ACK
  , spReordered       :: !Bool              -- ^ one arrived out of order since our last ACK
  , spFirstUnackedAt  :: !(Maybe Time)      -- ^ when the oldest of those arrived
  , spLargestAt       :: !(Maybe Time)      -- ^ when the largest arrived, for the ACK delay
    -- sent
  , spNext            :: !Word64
  , spSent            :: !(M.Map Word64 SentPacket)
  , spForgettable     :: !(Set.Set Word64)                 -- ^ packets sent whose ACK nothing acts on, at most 'maxForgettable'; a Set, not a Seq, whose lazy middle held thunks
  , spLargestAcked    :: !(Maybe Word64)                   -- ^ for the packet number's length (RFC 9000 Section 17.1)
    -- CRYPTO
  , spCryptoIn        :: !Word64                     -- ^ delivered to TLS up to here
  , spCryptoPieces    :: !(M.Map Word64 ByteString)  -- ^ out of order, by offset
  , spCryptoOut       :: !ByteString                 -- ^ from TLS, not yet sent
  , spCryptoOutOffset :: !Word64                     -- ^ the offset of its first octet
  , spCryptoClosed    :: !Bool                       -- ^ TLS has moved past this level
  } deriving (Eq, Show)

newSpace :: SpaceKind -> Space
newSpace kind = Space kind [] Nothing 0 False Nothing Nothing 0 M.empty Set.empty Nothing 0 M.empty B.empty 0 False

------------------------------------------------------------------------
-- Received packets

-- | Q9: at most 64 ranges of packet numbers remembered per space.
maxAckRanges :: Int
maxAckRanges = 64

data Received
  = Duplicate             -- ^ seen before, or below what is remembered: discard
  | Fresh !Space
  deriving (Eq, Show)

-- | Frames other than ACK, PADDING and CONNECTION_CLOSE are
-- ack-eliciting (RFC 9002, Section 2).
isAckEliciting :: Frame -> Bool
isAckEliciting f = case f of
  Ack {} -> False
  Padding _ -> False
  ConnectionClose {} -> False
  _ -> True

-- | A packet number that opened, with whether it held an ack-eliciting
-- frame, at a time.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.3
-- # A receiver MUST discard a newly unprotected packet unless it is
-- # certain that it has not processed another packet with the same
-- # packet number from the same packet number space.
receivePacket :: Time -> Word64 -> Bool -> Space -> Received
receivePacket now pn eliciting sp
  | maybe False (pn <=) (spFloor sp) = Duplicate
  | any (\(lo, hi) -> lo <= pn && pn <= hi) (spRanges sp) = Duplicate
  | otherwise = Fresh sp
      { spRanges = ranges'
      , spFloor = floor'
      , spUnacked = spUnacked sp + (if eliciting then 1 else 0)
      , spReordered = spReordered sp || (eliciting && outOfOrder)
      , spFirstUnackedAt = if eliciting then Just $! maybe now id (spFirstUnackedAt sp) else spFirstUnackedAt sp
      , spLargestAt = if isLargest then Just $! now else spLargestAt sp }
  where
    isLargest = maybe True (pn >) (largestReceived sp)
    -- out of order: below the largest, or more than one above it
    outOfOrder = case largestReceived sp of
      Nothing -> False
      Just l -> pn < l || pn > l + 1
    (ranges', floor') = cap (insertRange pn (spRanges sp))
    -- When the oldest range is dropped to keep 64, everything up to its
    -- top is treated as already seen, so the discard above stays certain.
    cap rs
      | length rs <= maxAckRanges = (rs, spFloor sp)
      | otherwise = let (keep, dropped) = splitAt maxAckRanges rs
                    -- the floor forced: unforced, it held the dropped ranges
                    -- until the next packet (space-leak review L-9). The kept
                    -- spine too, a selector over the split until the next
                    -- packet or garbage collection
                    in length keep `seq` (keep, Just $! maximum (maybe 0 id (spFloor sp) : map snd dropped))

-- | Adds a packet number to ranges kept highest first, merging
-- neighbours.
insertRange :: Word64 -> [AckRange] -> [AckRange]
insertRange pn [] = [(pn, pn)]
insertRange pn rs@((lo, hi) : rest)
  | pn == hi + 1 = merge ((lo, pn) : rest)
  | pn > hi + 1 = (pn, pn) : rs
  | pn + 1 == lo = merge ((pn, hi) : rest)
  | pn >= lo = rs
  | otherwise = (lo, hi) : insertRange pn rest
  where
    merge ((l1, h1) : (l2, h2) : more) | l1 == h2 + 1 = (l2, h1) : more
    merge xs = xs

largestReceived :: Space -> Maybe Word64
largestReceived sp = case spRanges sp of
  (_, hi) : _ -> Just hi
  [] -> Nothing

receivedRanges :: Space -> [AckRange]
receivedRanges = spRanges

------------------------------------------------------------------------
-- Acknowledgements owed

data AckOwed = NoAckOwed | AckNow | AckAt !Time
  deriving (Eq, Show)

-- | Whether an ACK is owed in this space, and when.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.2.1
-- # An endpoint MUST acknowledge all ack-eliciting Initial and Handshake
-- # packets immediately and all ack-eliciting 0-RTT and 1-RTT packets
-- # within its advertised max_ack_delay, with the following exception.
--
-- In the application data space, after two ack-eliciting packets, on
-- reordering, or after the delay given, which is under our
-- max_ack_delay (docs/quic-design.md, Q11: a 20 ms timer). A packet holding only ACKs is never acknowledged on its
-- own (RFC 9000 Section 13.2.1), or two endpoints would acknowledge
-- each other without end.
ackOwed :: Duration -> Space -> AckOwed
ackOwed delay sp
  | spUnacked sp == 0 = NoAckOwed
  | spKind sp /= ApplicationSpace = AckNow
  | spUnacked sp >= 2 || spReordered sp = AckNow
  | otherwise = maybe AckNow (\t -> AckAt (addDuration t delay)) (spFirstUnackedAt sp)

-- | The ACK frame for what has been received, with the delay since the
-- largest arrived (in microseconds, before the exponent), if anything
-- has been.
ackFrame :: Time -> Int -> Space -> Maybe Frame
ackFrame now ackExponent sp = case spRanges sp of
  [] -> Nothing
  rs@((_, largest) : _) ->
    let Duration ns = maybe (Duration 0) (since now) (spLargestAt sp)
        delay = (ns `div` 1000) `div` (2 ^ ackExponent)
    in Just (Ack largest (if spKind sp == ApplicationSpace then delay else 0) rs Nothing)

-- | An ACK was sent: nothing is owed until more ack-eliciting packets
-- arrive.
ackSent :: Space -> Space
ackSent sp = sp { spUnacked = 0, spReordered = False, spFirstUnackedAt = Nothing }

------------------------------------------------------------------------
-- Sent packets

data SentPacket = SentPacket
  { sentNumber      :: !Word64
  , sentAt          :: !Time
  , sentAckEliciting :: !Bool
  , sentKeyGen      :: !(Maybe Word64) -- ^ 1-RTT packets' key generation; the Key Phase bit is its parity (part 6)
  , sentCarried     :: ![Carried]      -- ^ what it carried that is acknowledged, or, from step 4, resent
  } deriving (Eq, Show)

-- | What a packet carried, kept for its acknowledgement and, from step
-- 4, its loss (R13): a loss re-emits from the current state, not from
-- the octets sent. Stream ranges (step 3, part 3b-i) and the control
-- frames, by kind (3b-ii); CRYPTO with step 4. Step 4 re-emits each
-- from the state it names: a range while its part is not reset and the
-- range not acknowledged; a RESET_STREAM until acknowledged, from the
-- code and final size its part keeps; a STOP_SENDING while the receiving
-- part is kept (a freed stream owes none: the 3c audit, finding 4) and
-- is not reset by the peer and not complete (recvResetByPeer,
-- recvComplete: the same rule that removes it from the owed set; a
-- stream whose data arrived past a gap after our stop is never seen
-- complete, so at worst one more is sent); MAX_DATA and
-- MAX_STREAM_DATA at the newest limit, the latter while the final size
-- is unknown; a BLOCKED frame while still blocked at the same limit.
data Carried
  = CarriedStream !Word64 !Word64 !Word64 !Bool   -- ^ stream, offset, length, fin
  | CarriedReset !Word64                          -- ^ RESET_STREAM, its stream
  | CarriedStopSending !Word64 !Word64            -- ^ STOP_SENDING, its stream and code
  | CarriedMaxData
  | CarriedMaxStreamData !Word64
  | CarriedDataBlocked
  | CarriedStreamDataBlocked !Word64
  | CarriedStreamsBlocked !StreamKind
  | CarriedMaxStreams !StreamKind !Word64          -- ^ MAX_STREAMS, its kind and the limit it carried (3c)
  | CarriedHandshakeDone
  deriving (Eq, Show)

nextPacketNumber :: Space -> Word64
nextPacketNumber = spNext

-- | The largest packet number the peer has acknowledged.
largestAcked :: Space -> Maybe Word64
largestAcked = spLargestAcked

-- | Q9: the newest 1000 packets sent whose acknowledgement nothing acts
-- on are tracked; older ones are forgotten. Without the limit, a peer
-- that sends PINGs and acknowledges nothing grows the sent packets
-- without end (coverage audit Q-2, space-leak review L-2). Until step
-- 4's loss detection, that is every packet but one carrying stream data
-- or a RESET_STREAM ('actedOnAtAck'): ACK-only packets, which are never
-- resent, and packets of only PING, CRYPTO or control frames, which
-- nothing resends yet. A peer that frees unidirectional streams and
-- acknowledges nothing draws a MAX_STREAMS each round, so the second
-- kind needs the limit too (the 3c audit, finding 1). Step 4 keeps a
-- packet of control frames until it is acknowledged or declared lost,
-- and the congestion window bounds those instead.
maxForgettable :: Int
maxForgettable = 1000

-- | What the peer's acknowledgement of a packet acts on before step 4:
-- the stream data and resets it carried ('streamsAcked').
actedOnAtAck :: Carried -> Bool
actedOnAtAck carried = case carried of
  CarriedStream {} -> True
  CarriedReset {}  -> True
  _                -> False

-- | A packet was sent with the next packet number. One whose ACK nothing
-- acts on, past the newest 'maxForgettable', pushes the oldest out.
packetSent :: Time -> Bool -> Maybe Word64 -> Space -> Space
packetSent now eliciting gen = packetSentCarrying now eliciting gen []

-- | 'packetSent', with what the packet carried.
packetSentCarrying :: Time -> Bool -> Maybe Word64 -> [Carried] -> Space -> Space
packetSentCarrying now eliciting gen carried sp =
  let pn = spNext sp
      sent = M.insert pn (SentPacket pn now eliciting gen carried) (spSent sp)
      queued = if any actedOnAtAck carried then spForgettable sp else Set.insert pn (spForgettable sp)
      (forgettable, sent') = case Set.minView queued of
        Just (oldest, rest) | Set.size queued > maxForgettable -> (rest, M.delete oldest sent)
        _ -> (queued, sent)
  in pn `seq` sp { spNext = pn + 1, spSent = sent', spForgettable = forgettable }

data AckError = AcknowledgedUnsent !Word64
  deriving (Eq, Show)

-- | The peer's ACK ranges: the packets they newly acknowledge, highest
-- first, and the space without them. A range reaching a packet number
-- never sent is a PROTOCOL_VIOLATION (docs/quic-design.md, step 2,
-- review F3; RFC 9000 Section 13.1).
ackReceived :: [AckRange] -> Space -> Either AckError ([SentPacket], Space)
ackReceived ranges sp = case ranges of
  (_, largest) : _ | largest >= spNext sp -> Left (AcknowledgedUnsent largest)
  _ ->
    let inRange (lo, hi) = M.takeWhileAntitone (<= hi) . M.dropWhileAntitone (< lo)
        acked = M.unions [ inRange r (spSent sp) | r <- ranges ]
        -- the number itself, not a thunk holding the packets just
        -- acknowledged until the next ACK (space-leak review L-9)
        largest' = case M.lookupMax acked of
          Just (pn, _) -> Just $! maybe pn (max pn) (spLargestAcked sp)
          Nothing      -> spLargestAcked sp
    in Right ( reverse (M.elems acked)
             , sp { spSent = spSent sp `M.difference` acked
                  , spLargestAcked = largest' } )

------------------------------------------------------------------------
-- CRYPTO

-- | Q9: at most 16 KiB of CRYPTO data held out of order per level. The
-- pieces held never overlap, so this bounds the octets held as well as
-- how far past what was delivered a piece may reach (the coverage audit
-- of 2026-12-07, Q-1).
maxCryptoBuffer :: Word64
maxCryptoBuffer = 16384

-- | Q9: at most 4096 pieces held out of order. Q9 counts them for the
-- whole connection, with streams' (step 3); until streams exist, per
-- level.
maxCryptoPieces :: Int
maxCryptoPieces = 4096

data CryptoError
  = CryptoBufferExceeded   -- ^ CRYPTO_BUFFER_EXCEEDED
  | CryptoPastOldLevel     -- ^ PROTOCOL_VIOLATION
  | CryptoUnconsumed       -- ^ PROTOCOL_VIOLATION
  deriving (Eq, Show)

-- | CRYPTO data at an offset: the octets now contiguous with what was
-- delivered (for TLS, in order, once), and the space. Data below what
-- was delivered is a duplicate and gives nothing; of the rest, only the
-- octets not already held are kept, so that pieces never overlap.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.1.3
-- # *  If the packet is from a previously installed encryption level, it
-- #    MUST NOT contain data that extends past the end of previously
-- #    received data in that flow.  Implementations MUST treat any
-- #    violations of this requirement as a connection error of type
-- #    PROTOCOL_VIOLATION.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.5
-- # Implementations MUST support buffering at least 4096 bytes of data
-- # received in out-of-order CRYPTO frames.
cryptoReceived :: Word64 -> ByteString -> Space -> Either CryptoError (ByteString, Space)
cryptoReceived off d sp
  | end <= delivered = Right (B.empty, sp)
  | spCryptoClosed sp = Left CryptoPastOldLevel
  | end - delivered > maxCryptoBuffer = Left CryptoBufferExceeded
  | M.size rest > maxCryptoPieces = Left CryptoBufferExceeded
  | otherwise = Right (B.concat (reverse out), sp { spCryptoIn = newDelivered, spCryptoPieces = rest })
  where
    delivered = spCryptoIn sp
    end = off + fromIntegral (B.length d)
    -- trim what was already delivered
    d' = if off < delivered then B.drop (fromIntegral (delivered - off)) d else d
    off' = max off delivered
    -- copied, so that a piece held does not keep its packet's whole
    -- plaintext alive (space-leak review L-4)
    pieces = foldr joined (spCryptoPieces sp) [ (o, B.copy b) | (o, b) <- uncovered off' d' (spCryptoPieces sp) ]
    (out, rest, newDelivered) = drain delivered pieces []
    drain at ps acc = case M.lookupMin ps of
      Just (o, piece) | o <= at ->
        let skip = fromIntegral (at - o)
            usable = B.drop skip piece
            ps' = M.delete o ps
        in if B.null usable then drain at ps' acc
           else drain (at + fromIntegral (B.length usable)) ps' (usable : acc)
      _ -> (acc, ps, at)

-- | The parts of data at an offset that no piece held covers, each at
-- its own offset. What is held stays as it is: the first copy of an
-- octet is the one kept.
uncovered :: Word64 -> ByteString -> M.Map Word64 ByteString -> [(Word64, ByteString)]
uncovered off d held = go off d overlapping
  where
    -- the pieces that might cover part of [off, end), in order: the one
    -- starting at or before off, and those starting inside
    before = maybe [] pure (M.lookupLE off held)
    inside = M.toAscList (fst (M.split (off + fromIntegral (B.length d)) (snd (M.split off held))))
    overlapping = [ (o, o + fromIntegral (B.length p)) | (o, p) <- before ++ inside ]
    go at rest spans
      | B.null rest = []
      | otherwise = case spans of
          [] -> [(at, rest)]
          (s, e) : more
            | e <= at -> go at rest more
            | s > at ->
                let gap = fromIntegral (min s (at + fromIntegral (B.length rest)) - at)
                in (at, B.take gap rest) : go (at + fromIntegral gap) (B.drop gap rest) spans
            | otherwise ->
                let skip = fromIntegral (min e (at + fromIntegral (B.length rest)) - at)
                in go (at + fromIntegral skip) (B.drop skip rest) more

-- | A piece held, joined to the pieces it touches, so that the pieces
-- counted are the runs of octets held, separated by gaps.
joined :: (Word64, ByteString) -> M.Map Word64 ByteString -> M.Map Word64 ByteString
joined (o, b) held =
  let end = o + fromIntegral (B.length b)
      (start, front, held') = case M.lookupLT o held of
        Just (po, p) | po + fromIntegral (B.length p) == o -> (po, p, M.delete po held)
        _ -> (o, B.empty, held)
      (back, held'') = case M.lookup end held' of
        Just n -> (n, M.delete end held')
        Nothing -> (B.empty, held')
  in M.insert start (B.concat [front, b, back]) held''

-- | The octets held out of order, for the tests.
cryptoHeld :: Space -> Int
cryptoHeld = sum . map B.length . M.elems . spCryptoPieces

-- | TLS gave keys for a higher level: no more CRYPTO data is taken at
-- this one. Everything received was delivered, so data past it is now
-- past the end of what was received.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.1.3
-- # When TLS
-- #    provides keys for a higher encryption level, if there is data from
-- #    a previous encryption level that TLS has not consumed, this MUST
-- #    be treated as a connection error of type PROTOCOL_VIOLATION.
cryptoClose :: Space -> Either CryptoError Space
cryptoClose sp
  | not (M.null (spCryptoPieces sp)) = Left CryptoUnconsumed
  | otherwise = Right sp { spCryptoClosed = True }

-- | Queues handshake octets from TLS to send.
cryptoQueue :: ByteString -> Space -> Space
cryptoQueue d sp = sp { spCryptoOut = spCryptoOut sp <> d }

-- | A client's ClientHello again from offset 0, after a Retry: "A client
-- MUST use the same cryptographic handshake message it included in this
-- packet" (RFC 9000 Section 17.2.5.3). Packet numbers go on.
cryptoResend :: ByteString -> Space -> Space
cryptoResend d sp = sp { spCryptoOut = d, spCryptoOutOffset = 0 }

-- | The next CRYPTO frame to send, of at most the given payload length,
-- if any data waits.
cryptoNextFrame :: Int -> Space -> Maybe (Frame, Space)
cryptoNextFrame room sp
  | B.null (spCryptoOut sp) || room <= 0 = Nothing
  | otherwise =
      let (now', later) = B.splitAt room (spCryptoOut sp)
      in Just ( Crypto (spCryptoOutOffset sp) now'
              , sp { spCryptoOut = later, spCryptoOutOffset = spCryptoOutOffset sp + fromIntegral (B.length now') } )

cryptoUnsent :: Space -> Int
cryptoUnsent = B.length . spCryptoOut
