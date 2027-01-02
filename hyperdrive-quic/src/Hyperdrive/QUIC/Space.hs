-- | One packet-number space (RFC 9000, Section 12.3): the packet
-- numbers received and the acknowledgements owed for them, the packets
-- sent and what the peer acknowledges, and the CRYPTO data each way
-- (docs/quic-design.md, "Step 2: the handshake", Modules). Pure.
module Hyperdrive.QUIC.Space
  ( SpaceKind(..)
  , Space
  , newSpace
  , Spaces(..)
  , newSpaces
  , spaceIn
  , withSpace
  , overSpaces
    -- * Received packets
  , Received(..)
  , receivePacket
  , isAckEliciting
  , largestReceived
  , receivedRanges
  , insertRange
  , maxAckRanges
    -- * Acknowledgements owed
  , AckOwed(..)
  , ackOwed
  , ackFrame
  , ackSent
    -- * Sent packets
  , ContextId(..)
  , firstContext
  , noContext
  , SentPacket(..)
  , Carried(..)
  , nextPacketNumber
  , largestAcked
  , packetSent
  , packetSentCarrying
  , packetSentAcking
  , packetSentOutside
  , packetPadded
  , ackReceived
  , Acked(..)
  , acknowledge
  , AckError(..)
    -- * In flight and lost
  , bytesInFlight
  , bytesInFlightIn
  , packetsInFlight
  , packetsSent
  , elicitingInFlight
  , sentUpTo
  , declareLost
  , unrecord
  , pruneLost
  , lostPackets
  , maxLost
  , forgetSent
  , receivedOnly
  , sentPackets
  , takeOldest
  , isMtuProbe
  , isProbe
    -- * Skipped packet numbers
  , skipDue
  , skipNumber
  , scheduleSkip
  , skippedNumbers
  , nextSkip
    -- * CRYPTO
  , maxForgettable
  , maxCryptoBuffer
  , maxCryptoPieces
  , CryptoError(..)
  , cryptoReceived
  , cryptoDelivered
  , cryptoClose
  , cryptoHeld
    -- * Reassembly, shared with streams
  , uncovered
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.IntMap.Strict as IM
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
  , spRanges          :: ![AckRange]       -- ^ those to acknowledge, highest first, at most 'maxAckRanges'
  , spSeen            :: ![AckRange]       -- ^ all received above the floor, the same way
  , spFloor           :: !(Maybe Word64)    -- ^ every packet number up to this is a duplicate
  , spUnacked         :: !Int               -- ^ ack-eliciting packets received since our last ACK
  , spReordered       :: !Bool              -- ^ one arrived out of order since our last ACK
  , spFirstUnackedAt  :: !(Maybe Time)      -- ^ when the oldest of those arrived
  , spLargestAt       :: !(Maybe Time)      -- ^ when the largest arrived, for the ACK delay
    -- sent
  , spNext            :: !Word64
  , spSent            :: !(M.Map Word64 SentPacket)
  , spForgettable     :: !(Set.Set Word64)                 -- ^ packets sent not in flight, at most 'maxForgettable'; a Set, not a Seq, whose lazy middle held thunks
  , spLargestAcked    :: !(Maybe Word64)                   -- ^ the largest the peer's ACKs name (RFC 9002 A.7's largest_acked_packet),
                                                           --   also for the packet number's length (RFC 9000 Section 17.1)
  , spLost            :: !(M.Map Word64 (Time, SentPacket)) -- ^ declared lost, with when: kept for a late ACK, at most 'maxLost'
  , spInFlight        :: !(IM.IntMap Int)                  -- ^ the octets of the sent packets in flight, by their
                                                           --   recovery context; none is there with 0
  , spElicitingInFlight :: !Int                            -- ^ how many of those are ack-eliciting
  , spSkipped         :: !(M.Map Word64 Time)              -- ^ numbers skipped, with when: until an ACK passes them
                                                           --   or their lifetime ends
  , spSkipAt          :: !(Maybe Word64)                   -- ^ the next number to skip, once entropy has drawn it
  , spSkipRange       :: !(Word64, Word64)                 -- ^ where the next is drawn: [0, 64), then [64, 128), ...
    -- CRYPTO
  , spCryptoIn        :: !Word64                     -- ^ delivered to TLS up to here
  , spCryptoPieces    :: !(M.Map Word64 ByteString)  -- ^ out of order, by offset
  , spCryptoClosed    :: !Bool                       -- ^ TLS has moved past this level
  } deriving (Eq, Show)

newSpace :: SpaceKind -> Space
newSpace kind = Space kind [] [] Nothing 0 False Nothing Nothing 0 M.empty Set.empty Nothing M.empty IM.empty 0 M.empty Nothing (0, 64)
                      0 M.empty False

-- | The three spaces of a connection.
data Spaces = Spaces
  { spacesInitial     :: !Space
  , spacesHandshake   :: !Space
  , spacesApplication :: !Space
  } deriving (Eq, Show)

newSpaces :: Spaces
newSpaces = Spaces (newSpace InitialSpace) (newSpace HandshakeSpace) (newSpace ApplicationSpace)

spaceIn :: SpaceKind -> Spaces -> Space
spaceIn k sps = case k of
  InitialSpace -> spacesInitial sps
  HandshakeSpace -> spacesHandshake sps
  ApplicationSpace -> spacesApplication sps

withSpace :: SpaceKind -> Space -> Spaces -> Spaces
withSpace k sp sps = case k of
  InitialSpace -> sps { spacesInitial = sp }
  HandshakeSpace -> sps { spacesHandshake = sp }
  ApplicationSpace -> sps { spacesApplication = sp }

-- | Each of the three changed.
overSpaces :: (Space -> Space) -> Spaces -> Spaces
overSpaces f (Spaces i h a) = Spaces (f i) (f h) (f a)

------------------------------------------------------------------------
-- Received packets

-- | Q9: at most 64 ranges of packet numbers remembered per space, and
-- at most 64 acknowledged.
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
--
-- Those seen are kept apart from those still acknowledged, as msquic
-- does, so that a packet far behind the others, from a slower path say,
-- is taken when it comes, though what is around it is no longer
-- acknowledged (docs/quic-design.md, step 5, question 2).
receivePacket :: Time -> Word64 -> Bool -> Space -> Received
receivePacket now pn eliciting sp
  | maybe False (pn <=) (spFloor sp) = Duplicate
  | seenIn (spSeen sp) = Duplicate
  | otherwise = Fresh sp
      { spRanges = fst (cap (insertRange pn (spRanges sp)))
      , spSeen = seen'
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
    -- highest first, so a packet above them all is found new at once
    seenIn rs = case rs of
      (lo, hi) : rest -> pn <= hi && (pn >= lo || seenIn rest)
      [] -> False
    -- When the lowest range seen is dropped to keep 64, everything up to
    -- its top is treated as already seen, so the discard above stays
    -- certain.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9000#section-13.2.3
    -- # A receiver MUST retain an ACK Range unless it can ensure that it will
    -- # not subsequently accept packets with numbers in that range.
    -- # Maintaining a minimum packet number that increases as ranges are
    -- # discarded is one way to achieve this with minimal state.
    (seen', dropped) = cap (insertRange pn (spSeen sp))
    floor' = case dropped of
      (_, top) : _ -> Just top
      [] -> spFloor sp
    -- the kept spine forced: it was a selector over the split until the
    -- next packet or garbage collection (space-leak review L-9)
    cap rs
      | length rs <= maxAckRanges = (rs, [])
      | otherwise = let (keep, rest) = splitAt maxAckRanges rs in length keep `seq` (keep, rest)

-- | The peer has an ACK of ours with this Largest Acknowledged: the
-- packets up to it are no longer acknowledged. They are still among
-- those seen.
-- Without this every lost packet's number, a gap for good, kept its two
-- ranges apart until the cap: 64 ranges in each ACK on any lossy link
-- (the full review of step 4, L3).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.2.4
-- # When a packet
-- # containing an ACK frame is acknowledged, the receiver can stop
-- # acknowledging packets less than or equal to the Largest Acknowledged
-- # field in the sent ACK frame.
--
-- The largest received is always kept: packet numbers are decoded from
-- it, and each ACK should name it (Section 13.2.3).
--
-- A packet that comes after all, below this, is acknowledged until the
-- next ACK the peer is known to have. If that ACK was sent before the
-- packet came, and no other since, the packet is never acknowledged and
-- the peer sends its frames again (Section 13.2.4: "this algorithm allows
-- for a minimum of 1 RTT of reordering").
forgetReceived :: Word64 -> Space -> Space
forgetReceived seen sp = case largestReceived sp of
  Just largest | largest > 0 ->
    let keep = above (min seen (largest - 1)) (spRanges sp)
    in length keep `seq` sp { spRanges = keep }
  _ -> sp
  where
    above f rs = case rs of
      (lo, hi) : rest
        | lo > f -> (lo, hi) : above f rest
        | hi > f -> let lo' = f + 1 in lo' `seq` [(lo', hi)]
      _ -> []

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

-- | A recovery context: the RTT, the window and the pacer that belong to
-- a path ('Hyperdrive.QUIC.Recovery', step 5, part 5d-ii). Numbered from
-- 0 in a connection, and no number is used twice, but that a Retry, which
-- forgets every packet sent, starts again from 0.
newtype ContextId = ContextId Int
  deriving (Eq, Ord, Show)

-- | The context a connection starts with.
firstContext :: ContextId
firstContext = ContextId 0

-- | Of a packet sent on a path not in use, that no context's window or
-- RTT has a part in ('packetSentOutside').
noContext :: ContextId
noContext = ContextId (-1)

data SentPacket = SentPacket
  { sentNumber      :: !Word64
  , sentAt          :: !Time
  , sentAckEliciting :: !Bool
  , sentKeyGen      :: !(Maybe Word64) -- ^ 1-RTT packets' key generation; the Key Phase bit is its parity (part 6)
  , sentCarried     :: ![Carried]      -- ^ what it carried that is acknowledged, or, from step 4, resent
  , sentSize        :: !Int            -- ^ its octets, sealed (RFC 9002 A.1.1's sent_bytes)
  , sentInFlight    :: !Bool           -- ^ ack-eliciting, or padded: it counts toward bytes in flight (RFC 9002 Section 2)
  , sentTaken       :: !Bool           -- ^ its records already owed again, for a probe or the early resend: its loss
                                       --   owes nothing more (step 4, part 4b-ii)
  , sentAckLargest  :: !(Maybe Word64) -- ^ the Largest Acknowledged of its ACK frame, if it carried one
  , sentContext     :: !ContextId      -- ^ the recovery context it was sent in (step 5, part 5d-ii)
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
  | CarriedMaxData !Word64                         -- ^ MAX_DATA, the limit it carried (4b)
  | CarriedMaxStreamData !Word64 !Word64           -- ^ MAX_STREAM_DATA, its stream and the limit it carried (4b)
  | CarriedDataBlocked !Word64                     -- ^ DATA_BLOCKED, the limit it carried (4b)
  | CarriedStreamDataBlocked !Word64 !Word64       -- ^ STREAM_DATA_BLOCKED, its stream and the limit it carried (4b)
  | CarriedStreamsBlocked !StreamKind !Word64      -- ^ STREAMS_BLOCKED, its kind and the limit it carried (4b)
  | CarriedMaxStreams !StreamKind !Word64          -- ^ MAX_STREAMS, its kind and the limit it carried (3c)
  | CarriedHandshakeDone
  | CarriedCrypto !Word64 !Word64                 -- ^ CRYPTO at the space's level, its offset and length (step 4, part 4b)
  | CarriedPing !Word64                           -- ^ the application's PING, its number ('Probe', part 4b-ii)
  | CarriedMtuProbe !Int                          -- ^ a path MTU probe, its datagram's size (4e): owed again never
  | CarriedChallenge                              -- ^ a PATH_CHALLENGE alone, in a context (step 5, part 5e): owed again never
  | CarriedNewId !Word64                          -- ^ NEW_CONNECTION_ID, its sequence number (step 5, part 5a)
  | CarriedRetireId !Word64                       -- ^ RETIRE_CONNECTION_ID, its sequence number (step 5, part 5a)
  deriving (Eq, Show)

nextPacketNumber :: Space -> Word64
nextPacketNumber = spNext

-- | The largest packet number the peer has acknowledged.
largestAcked :: Space -> Maybe Word64
largestAcked = spLargestAcked

-- | Q9: the newest 1000 packets sent that are not in flight are
-- tracked; older ones are forgotten. Without the limit, a peer that
-- sends PINGs and acknowledges nothing grows the sent packets without
-- end (coverage audit Q-2, space-leak review L-2). Those are the
-- packets of ACKs alone, never resent and outside congestion control:
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7
-- # Packets containing only ACK frames do not count toward bytes in
-- # flight and are not congestion controlled.
--
-- A packet in flight is never forgotten: it leaves only when it is
-- acknowledged or declared lost, or its bytes would leave flight by no
-- event (docs/quic-design.md, step 4, R C4). Step 4c's congestion
-- window and count backstop bound those.
maxForgettable :: Int
maxForgettable = 1000

-- | A packet was sent with the next packet number: its recovery context,
-- when, whether it is ack-eliciting, its key generation, and its size. In flight if
-- ack-eliciting; 'packetPadded' adds one padded after it was built.
packetSent :: ContextId -> Time -> Bool -> Maybe Word64 -> Int -> Space -> Space
packetSent on now eliciting gen size = packetSentCarrying on now eliciting gen size []

-- | 'packetSent', with what the packet carried.
packetSentCarrying :: ContextId -> Time -> Bool -> Maybe Word64 -> Int -> [Carried] -> Space -> Space
packetSentCarrying = packetSentAcking Nothing

-- | 'packetSentCarrying', with the Largest Acknowledged of the ACK
-- frame the packet carried, if any. The list is made whole now: a record
-- may stay for as long as the peer acknowledges nothing, and what of it
-- was not yet made would keep the connection it is made from.
packetSentAcking :: Maybe Word64 -> ContextId -> Time -> Bool -> Maybe Word64 -> Int -> [Carried] -> Space -> Space
packetSentAcking acking on now eliciting gen size carried sp =
  let pn = spNext sp
      sent = M.insert pn (SentPacket pn now eliciting gen carried size eliciting False acking on) (spSent sp)
      counted = if eliciting then sp { spInFlight = flown on size (spInFlight sp), spElicitingInFlight = spElicitingInFlight sp + 1 } else sp
  in pn `seq` foldr seq () carried `seq` forgettable (if eliciting then Nothing else Just pn) counted { spNext = pn + 1, spSent = sent }

-- | A packet of a PATH_CHALLENGE or PATH_RESPONSE alone, sent on a path
-- that is not in use (step 5, part 5d-iii): ack-eliciting, and in no
-- context's flight, so its loss is no congestion event anywhere and it
-- arms no PTO. RFC 9002 has every ack-eliciting packet in flight; but in
-- flight here it would take the room of the path in use, and its loss
-- would halve that path's window.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.4
-- # A sender can make exceptions for probe packets so that their loss
-- # detection is independent and does not unduly cause the congestion
-- # controller to reduce its sending rate.
packetSentOutside :: Time -> Maybe Word64 -> Int -> Space -> Space
packetSentOutside now gen size sp =
  let pn = spNext sp
      sent = M.insert pn (SentPacket pn now True gen [] size False False Nothing noContext) (spSent sp)
  in pn `seq` forgettable (Just pn) sp { spNext = pn + 1, spSent = sent }

-- | Octets more, or fewer, in flight in a context; one with none left is
-- taken out, so that what is there is what has packets in flight.
flown :: ContextId -> Int -> IM.IntMap Int -> IM.IntMap Int
flown (ContextId k) n = IM.alter (\was -> case maybe n (+ n) was of { 0 -> Nothing; now -> Just now }) k

-- | Packets in flight, out of it.
landed :: [SentPacket] -> IM.IntMap Int -> IM.IntMap Int
landed ps flight = foldl' (\m p -> flown (sentContext p) (negate (sentSize p)) m) flight ps

-- | A packet not in flight queued to be forgotten, and the oldest
-- forgotten past 'maxForgettable'.
forgettable :: Maybe Word64 -> Space -> Space
forgettable new sp =
  let queued = maybe id Set.insert new (spForgettable sp)
  in case Set.minView queued of
       Just (oldest, rest) | Set.size queued > maxForgettable -> sp { spForgettable = rest, spSent = M.delete oldest (spSent sp) }
       _ -> sp { spForgettable = queued }

-- | The datagram's padding went into a packet after its record was
-- written: its size now, and it is in flight (RFC 9002 Section 2:
-- "Packets are considered in flight when they are ack-eliciting or
-- contain a PADDING frame").
packetPadded :: Word64 -> Int -> Space -> Space
packetPadded pn size sp = case M.lookup pn (spSent sp) of
  Nothing -> sp
  Just p ->
    let before = if sentInFlight p then sentSize p else 0
    in sp { spSent = M.insert pn p { sentSize = size, sentInFlight = True } (spSent sp)
          , spForgettable = Set.delete pn (spForgettable sp)
          , spInFlight = flown (sentContext p) (size - before) (spInFlight sp) }

data AckError
  = AcknowledgedUnsent !Word64
  | AcknowledgedSkipped !Word64   -- ^ a number skipped (step 4, part 4a-ii)
  deriving (Eq, Show)

-- | What an ACK newly acknowledged: packets still tracked as sent
-- (RFC 9002 A.7's newly_acked_packets), and packets declared lost
-- before (RFC 9000 Section 13.3), each highest first.
data Acked = Acked
  { ackedSent :: ![SentPacket]
  , ackedLost :: ![SentPacket]
  } deriving (Eq, Show)

-- | The peer's ACK, its Largest Acknowledged and ranges: what it newly
-- acknowledges, and the space without them. A range reaching a packet
-- number never sent is a PROTOCOL_VIOLATION (docs/quic-design.md, step
-- 2, review F3; RFC 9000 Section 13.1). The largest acknowledged is the
-- frame's, as RFC 9002 A.7 has it, even when that packet's record is
-- gone (step 4, R E2).
acknowledge :: Word64 -> [AckRange] -> Space -> Either AckError (Acked, Space)
acknowledge largest ranges sp = case ranges of
  _ | largest >= spNext sp -> Left (AcknowledgedUnsent largest)
  (_, hi) : _ | hi >= spNext sp -> Left (AcknowledgedUnsent hi)
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-21.4
  -- # An endpoint can then immediately
  -- # close the connection with a connection error of type
  -- # PROTOCOL_VIOLATION; see Section 10.2.
  _ | (pn, _) : _ <- [ k | r <- ranges, k <- M.toList (inRange r (spSkipped sp)) ] -> Left (AcknowledgedSkipped pn)
  _ ->
    let acked = M.unions [ inRange r (spSent sp) | r <- ranges ]
        late = M.unions [ inRange r (spLost sp) | r <- ranges ]
        ackedOut = [ p | p <- M.elems acked, sentInFlight p ]
        -- the number itself, not a thunk holding the packets just
        -- acknowledged until the next ACK (space-leak review L-9)
        largest' = Just $! maybe largest (max largest) (spLargestAcked sp)
        -- the newest of our ACKs the peer now has, lost ones too
        ackSeen = M.foldl' (\m (_, p) -> max m (sentAckLargest p)) (M.foldl' (\m p -> max m (sentAckLargest p)) Nothing acked) late
    in Right ( Acked (reverse (M.elems acked)) (reverse (map snd (M.elems late)))
             , (maybe id forgetReceived ackSeen sp)
                  { spSent = spSent sp `M.difference` acked
                  , spLost = spLost sp `M.difference` late
                  , spForgettable = foldr Set.delete (spForgettable sp) [ sentNumber p | p <- M.elems acked, not (sentInFlight p) ]
                  , spInFlight = landed ackedOut (spInFlight sp)
                  , spElicitingInFlight = spElicitingInFlight sp - length (filter sentAckEliciting ackedOut)
                  , spLargestAcked = largest'
                    -- a skipped number an ACK passes is forgotten: safe while
                    -- nothing undoes a congestion response (step 4, R C7)
                  , spSkipped = M.dropWhileAntitone (< largest) (spSkipped sp) } )

-- | The packets or numbers of a map within an ACK range.
inRange :: (Word64, Word64) -> M.Map Word64 a -> M.Map Word64 a
inRange (lo, hi) = M.takeWhileAntitone (<= hi) . M.dropWhileAntitone (< lo)

-- | 'acknowledge', by the ranges alone, giving the packets still tracked
-- as sent.
ackReceived :: [AckRange] -> Space -> Either AckError ([SentPacket], Space)
ackReceived ranges sp = case ranges of
  [] -> Right ([], sp)
  (_, largest) : _ -> fmap (\(a, sp') -> (ackedSent a, sp')) (acknowledge largest ranges sp)

-- | The octets in flight, whatever their context.
bytesInFlight :: Space -> Int
bytesInFlight = sum . spInFlight

-- | The octets in flight in one context, which its window is held
-- against.
bytesInFlightIn :: ContextId -> Space -> Int
bytesInFlightIn (ContextId k) = IM.findWithDefault 0 k . spInFlight

elicitingInFlight :: Space -> Int
elicitingInFlight = spElicitingInFlight

-- | The packets in flight: every record sent but those not in flight,
-- which are exactly the forgettable ones (padding takes a packet out of
-- them); both sizes are O(1) (step 4, part 4c-iii).
packetsInFlight :: Space -> Int
packetsInFlight sp = M.size (spSent sp) - Set.size (spForgettable sp)

-- | The sent packets that are tracked, in flight or not.
packetsSent :: Space -> Int
packetsSent = M.size . spSent

-- | The sent packets up to a packet number, lowest first: those loss
-- detection looks at (RFC 9002 A.10).
sentUpTo :: Word64 -> Space -> [SentPacket]
sentUpTo pn sp = M.elems (M.takeWhileAntitone (<= pn) (spSent sp))

-- | Q9's bound on lost packets' records kept for a late ACK, as ngtcp2's
-- (docs/quic-design.md, step 4, decided by the user, 1).
maxLost :: Int
maxLost = 256

-- | Packets declared lost at a time: out of the sent packets and out of
-- flight; those that carried something kept for a late ACK, the newest
-- 'maxLost'.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # A sender SHOULD avoid retransmitting information from packets once
-- # they are acknowledged.  This includes packets that are acknowledged
-- # after being declared lost, which can happen in the presence of
-- # network reordering.
declareLost :: Time -> [Word64] -> Space -> Space
declareLost now pns sp =
  let gone = M.restrictKeys (spSent sp) (Set.fromList pns)
      lostOut = [ p | p <- M.elems gone, sentInFlight p ]
      kept = M.union (spLost sp) (M.map (\p -> (now, p)) (M.filter (not . null . sentCarried) gone))
      capped = if M.size kept > maxLost then M.drop (M.size kept - maxLost) kept else kept
  in sp { spSent = spSent sp `M.difference` gone
        , spLost = capped
        , spForgettable = foldr Set.delete (spForgettable sp) [ sentNumber p | p <- M.elems gone, not (sentInFlight p) ]
        , spInFlight = landed lostOut (spInFlight sp)
        , spElicitingInFlight = spElicitingInFlight sp - length (filter sentAckEliciting lostOut) }

-- | A packet recorded as sent that never left (the socket refused its
-- datagram): out of the sent packets and out of flight, neither
-- acknowledged nor lost, and its number with those skipped, so an ACK
-- of it is an error for as long as one of a skipped number is. Its
-- record; none if it is no longer tracked.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.1
-- # An endpoint SHOULD treat receipt of an acknowledgment for a packet it
-- # did not send as a connection error of type PROTOCOL_VIOLATION, if it
-- # is able to detect the condition.
unrecord :: Time -> Word64 -> Space -> Maybe (SentPacket, Space)
unrecord now pn sp = case M.lookup pn (spSent sp) of
  Nothing -> Nothing
  Just p -> Just (p, sp
    { spForgettable = Set.delete pn (spForgettable sp)
    , spSent = M.delete pn (spSent sp)
    , spSkipped = M.insert pn now (spSkipped sp)
    , spInFlight = if sentInFlight p then landed [p] (spInFlight sp) else spInFlight sp
    , spElicitingInFlight = if sentInFlight p && sentAckEliciting p then spElicitingInFlight sp - 1 else spElicitingInFlight sp })

-- | Lost packets' records and skipped numbers past their lifetime
-- forgotten: kept until that long after they were declared lost or
-- skipped.
pruneLost :: Time -> Duration -> Space -> Space
pruneLost now life sp = sp { spLost = M.filter (\(t, _) -> addDuration t life > now) (spLost sp)
                           , spSkipped = M.filter (\t -> addDuration t life > now) (spSkipped sp) }

-- | Every sent packet's record forgotten, the packet numbers going on: a
-- client's Initial space after a Retry (RFC 9002 Section 6.3).
forgetSent :: Space -> Space
forgetSent sp = sp { spSent = M.empty, spLost = M.empty, spForgettable = Set.empty, spInFlight = IM.empty, spElicitingInFlight = 0 }

-- | What a closing connection needs of a space: the numbers received, to
-- decode the next and know a duplicate, and our next number. Nothing it
-- sent, skipped or holds for TLS.
receivedOnly :: Space -> Space
receivedOnly sp = (forgetSent sp) { spSkipped = M.empty, spCryptoPieces = M.empty }

-- | The packets sent and neither acknowledged nor declared lost, oldest
-- first.
sentPackets :: Space -> [SentPacket]
sentPackets = M.elems . spSent

-- | Whether a packet's records may be taken: in flight, ack-eliciting,
-- carrying something, and not taken already; not a probe of the path
-- ('isProbe'), which has nothing to send again.
takeable :: SentPacket -> Bool
takeable p = sentInFlight p && sentAckEliciting p && not (sentTaken p) && not (null (sentCarried p)) && not (isProbe p)

-- | Whether a packet is a path MTU probe.
isMtuProbe :: SentPacket -> Bool
isMtuProbe p = case sentCarried p of
  [CarriedMtuProbe _] -> True
  _ -> False

-- | Whether a packet asks something of the path and carries nothing else:
-- a path MTU probe, or a challenge alone. Its loss is no congestion event
-- ('Hyperdrive.QUIC.Recovery.onLost').
isProbe :: SentPacket -> Bool
isProbe p = isMtuProbe p || sentCarried p == [CarriedChallenge]

-- | The oldest packet in flight below a number whose records may be
-- taken, marked taken: its records are owed again by the caller, for a
-- probe's content (RFC 9002 Section 6.2.4: "Previously sent data MAY be
-- sent if no new data can be sent"), and owed nothing more if it is
-- declared lost; an acknowledgement still acts on them (step 4, part
-- 4b-ii). The number is where the sending began, so that a probe never
-- takes another probe's packet, a third copy of the same records.
takeOldest :: Word64 -> Space -> Maybe (SentPacket, Space)
takeOldest below sp = case filter takeable (M.elems (fst (M.split below (spSent sp)))) of
  p : _ -> Just (p, sp { spSent = M.insert (sentNumber p) p { sentTaken = True } (spSent sp) })
  [] -> Nothing


------------------------------------------------------------------------
-- Skipped packet numbers (step 4, part 4a-ii)

-- | Whether the next packet number is the one to skip.
skipDue :: Space -> Bool
skipDue sp = maybe False (<= spNext sp) (spSkipAt sp)

-- | The next packet number skipped at a time, and remembered; the next
-- skip is drawn from the next range, once there is entropy.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-21.4
-- # An endpoint MAY skip packet numbers when sending
-- # packets to detect this behavior.
skipNumber :: Time -> Space -> Space
skipNumber now sp =
  let pn = spNext sp
      (_, hi) = spSkipRange sp
  in pn `seq` sp { spNext = pn + 1, spSkipped = M.insert pn now (spSkipped sp), spSkipAt = Nothing
                 , spSkipRange = (hi, if hi > maxBound `div` 2 then maxBound else 2 * hi) }

-- | The next number to skip, drawn from 64 random bits, if none is
-- drawn yet: uniformly in its range (quinn's spacing: [0, 64), then
-- [64, 128), [128, 256), ...), or, if the numbers sent have passed it,
-- in the first range not passed, from the next number on.
scheduleSkip :: Word64 -> Space -> Space
scheduleSkip r sp = case spSkipAt sp of
  Just _ -> sp
  Nothing ->
    let ranges = iterate (\(_, h) -> (h, if h > maxBound `div` 2 then maxBound else 2 * h)) (spSkipRange sp)
        -- the ranges end at maxBound, so one is not passed
        (lo, hi) = case dropWhile (\(_, h) -> h <= spNext sp && h < maxBound) ranges of
          first : _ -> first
          [] -> spSkipRange sp
        lo' = max lo (spNext sp)
        at = lo' + r `mod` max 1 (hi - lo')
    in at `seq` sp { spSkipAt = Just at, spSkipRange = (lo, hi) }

-- | The numbers skipped and still remembered, lowest first.
skippedNumbers :: Space -> [Word64]
skippedNumbers = M.keys . spSkipped

-- | The next number to skip, if drawn.
nextSkip :: Space -> Maybe Word64
nextSkip = spSkipAt

-- | The records kept of lost packets, lowest first.
lostPackets :: Space -> [SentPacket]
lostPackets = map snd . M.elems . spLost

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

-- | How far the CRYPTO data received at a level has been delivered.
cryptoDelivered :: Space -> Word64
cryptoDelivered = spCryptoIn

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


