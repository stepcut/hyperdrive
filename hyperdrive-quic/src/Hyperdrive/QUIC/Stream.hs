-- | One stream's receiving part (RFC 9000 Sections 2-4): reassembly,
-- the final size, its flow control, and the credit it gives back
-- (docs/quic-design.md, step 3, part 3a; R2, R7, R8, R15); and its
-- sending part: the data held until acknowledged, what goes next within
-- the peer's limit, and the acknowledged prefix (part 3b-i; R12, R13).
-- The connection keeps the table of streams, the connection's flow
-- control and the counts across streams. Pure.
module Hyperdrive.QUIC.Stream
  ( -- * Stream IDs
    Initiator(..)
  , initiator
  , isUnidirectional
  , streamIndex
    -- * Receiving
  , Recv
  , newRecv
  , RecvError(..)
  , Received(..)
  , recvData
  , ResetOutcome(..)
  , recvReset
  , recvConsumed
  , recvStop
    -- * What the connection and the tests read
  , recvPieces
  , recvHighest
  , recvLimit
  , recvFinal
  , recvCredited
  , recvDelivered
    -- * Sending
  , Send
  , newSend
  , sendAppend
  , sendTake
  , sendAcked
  , sendHeld
  , sendInFlight
  , sendNext
  , sendAvailable
  , sendFinPending
  , sendWants
  , sendFin
  , sendDone
  ) where

import Data.Bits (shiftR, testBit)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import Data.Sequence (Seq, ViewL(..), (|>))
import qualified Data.Sequence as Seq
import Data.Word (Word64)
import Hyperdrive.QUIC.Space (uncovered)

------------------------------------------------------------------------
-- Stream IDs

data Initiator = ByClient | ByServer
  deriving (Eq, Show)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-2.1
-- # The least significant bit (0x01) of the stream ID identifies the
-- # initiator of the stream.
initiator :: Word64 -> Initiator
initiator s = if testBit s 0 then ByServer else ByClient

-- = https://www.rfc-editor.org/rfc/rfc9000#section-2.1
-- # The second least significant bit (0x02) of the stream ID
-- # distinguishes between bidirectional streams (with the bit set to 0)
-- # and unidirectional streams (with the bit set to 1).
isUnidirectional :: Word64 -> Bool
isUnidirectional s = testBit s 1

-- | Which stream of its type and initiator: 0 for the first.
streamIndex :: Word64 -> Word64
streamIndex s = s `shiftR` 2

------------------------------------------------------------------------
-- Receiving

-- | The receiving part of a stream.
data Recv = Recv
  { rDelivered :: !Word64                       -- ^ octets given to the application, in order
  , rPieces    :: !(M.Map Word64 ByteString)    -- ^ held out of order, not overlapping, above 'rDelivered'
  , rHighest   :: !Word64                       -- ^ the largest received offset (Section 4.1)
  , rFinal     :: !(Maybe Word64)               -- ^ when known, equal to 'rHighest': a fin and a reset
                                                --   set both, and nothing moves 'rHighest' past it
  , rLimit     :: !Word64                       -- ^ the MAX_STREAM_DATA we have sent: the initial one first
  , rWindow    :: !Word64
  , rConsumed  :: !Word64                       -- ^ what the application has consumed
  , rCredited  :: !Word64                       -- ^ octets given back to the connection's window
  , rStopped   :: !Bool                         -- ^ the application can no longer consume (R2)
  , rReset     :: !Bool                         -- ^ a RESET_STREAM was received and acted on
  } deriving (Eq, Show)

-- | A receiving part with its window, which is also the first limit.
newRecv :: Word64 -> Recv
newRecv window = Recv 0 M.empty 0 Nothing window window 0 0 False False

data RecvError
  = FlowControl   -- ^ FLOW_CONTROL_ERROR
  | FinalSize     -- ^ FINAL_SIZE_ERROR
  deriving (Eq, Show)

-- | What a STREAM frame did.
data Received = Received
  { gotData     :: !ByteString   -- ^ the octets now in order, a copy; empty if none
  , gotFin      :: !Bool         -- ^ and with them the end of the stream
  , gotNew      :: !Word64       -- ^ how far the largest received offset moved: the connection counts it
  , gotCredit   :: !Word64       -- ^ connection credit given back at once (a stopped stream's, R2)
  , gotNothing  :: !Bool         -- ^ an empty frame without fin: it moved nothing, though the
                                 --   connection may have opened the stream for it, and its offset
                                 --   may be past the largest received. R7 charges only an empty
                                 --   frame on a stream open before it, at or below that offset:
                                 --   part 3c tells those apart
  } deriving (Eq, Show)

-- | A STREAM frame: its offset, data and fin.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.5
-- # Once a final size for a stream is known, it cannot change.  If a
-- # RESET_STREAM or STREAM frame is received indicating a change in the
-- # final size for the stream, an endpoint SHOULD respond with an error
-- # of type FINAL_SIZE_ERROR; see Section 11 for details on error
-- # handling.  A receiver SHOULD treat receipt of data at or beyond the
-- # final size as an error of type FINAL_SIZE_ERROR, even after a stream
-- # is closed.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.10
-- # When counting data toward this limit, an endpoint accounts for the
-- # largest received offset of data that is sent or received on the
-- # stream.
recvData :: Word64 -> ByteString -> Bool -> Recv -> Either RecvError (Received, Recv)
recvData off d fin r
  -- a known final size is also the largest offset received (a fin or a
  -- reset sets both), so a fin at another size is either below what
  -- arrived or past the final size
  | fin, end < rHighest r = Left FinalSize
  | Just f <- rFinal r, end > f = Left FinalSize
  | end > rLimit r = Left FlowControl
  -- an empty frame without fin: it opens the stream, if anything, and
  -- moves nothing (R7); past the limit it is still FLOW_CONTROL_ERROR
  -- above, as in quiche: its offset claims data the limit forbids
  | B.null d, not fin = Right (Received B.empty False 0 0 True, r)
  | rReset r = Right (Received B.empty False new 0 False, r { rHighest = highest })
  | rStopped r =
      -- nothing more is delivered; its credit goes back as it arrives,
      -- up to the final size once that is known
      let upTo = max (rCredited r) highest
      in Right ( Received B.empty False new (upTo - rCredited r) False
               , r { rHighest = highest, rFinal = final, rCredited = upTo } )
  | otherwise =
      -- copied, so that a piece held does not keep its packet's whole
      -- plaintext alive (as CRYPTO's, space-leak review L-4)
      let held = foldr (\(o, b) -> M.insert o (B.copy b)) (rPieces r)
                       [ p | p@(_, b) <- uncovered off' d' (rPieces r), not (B.null b) ]
          (out, rest, delivered) = drain (rDelivered r) held []
          r' = r { rDelivered = delivered, rPieces = rest, rHighest = highest, rFinal = final }
          finNow = final == Just delivered && not (finDelivered r)
      in Right (Received (B.concat (reverse out)) finNow new 0 False, r')
  where
    end = off + fromIntegral (B.length d)
    highest = max (rHighest r) end
    new = highest - rHighest r
    final = if fin then Just end else rFinal r
    d' = if off < rDelivered r then B.drop (fromIntegral (rDelivered r - off)) d else d
    off' = max off (rDelivered r)
    drain at ps acc = case M.lookupMin ps of
      Just (o, piece) | o <= at ->
        let usable = B.drop (fromIntegral (at - o)) piece
            ps' = M.delete o ps
        in if B.null usable then drain at ps' acc
           else drain (at + fromIntegral (B.length usable)) ps' (usable : acc)
      _ -> (acc, ps, at)

-- | Whether the fin was already given: everything up to a known final
-- size delivered before this frame.
finDelivered :: Recv -> Bool
finDelivered r = maybe False (== rDelivered r) (rFinal r)

data ResetOutcome
  = ResetTaken !Word64 !Word64   -- ^ the stream reset: how far the largest offset moved, and the credit back now
  | ResetIgnored                 -- ^ a repeat, or everything already delivered (R15)
  deriving (Eq, Show)

-- | A RESET_STREAM's final size.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # A RESET_STREAM signal might be suppressed or withheld
-- # if stream data is completely received and is buffered to be read by
-- # the application.
recvReset :: Word64 -> Recv -> Either RecvError (ResetOutcome, Recv)
recvReset size r
  | Just f <- rFinal r, f /= size = Left FinalSize
  | size < rHighest r = Left FinalSize
  | size > rLimit r = Left FlowControl
  | rReset r = Right (ResetIgnored, r)
  | finDelivered r = Right (ResetIgnored, r)
  | otherwise =
      let credit = size - rCredited r
      in Right ( ResetTaken (size - rHighest r) credit
               , r { rHighest = size, rFinal = Just size, rPieces = M.empty, rReset = True
                   , rStopped = True, rCredited = size } )

-- | The application consumed octets: the connection credit to give
-- back, and the new MAX_STREAM_DATA when the credit not yet given back
-- on the stream reaches half its window, only while the final size is
-- unknown (Section 3.2's "Recv" state, R8). Ignored once the stream is
-- stopped or reset (R2), and never past what was delivered.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.3
-- # The receiver only sends MAX_STREAM_DATA frames in the "Recv" state.
recvConsumed :: Word64 -> Recv -> (Word64, Maybe Word64, Recv)
recvConsumed n r
  | rStopped r = (0, Nothing, r)
  | otherwise =
      let consumed = min (rDelivered r) (rConsumed r + n)
          credit = consumed - rConsumed r
          limit = consumed + rWindow r
          raise = rFinal r == Nothing && limit - rLimit r >= rWindow r `div` 2
          r' = r { rConsumed = consumed, rCredited = rCredited r + credit
                 , rLimit = if raise then limit else rLimit r }
      in (credit, if raise then Just limit else Nothing, r')

-- | The application can no longer consume (our STOP_SENDING, or its
-- release; R2): held data dropped, and the connection credit for
-- everything received (up to the final size, if known) and not given
-- back returned now; later data's as it arrives.
recvStop :: Recv -> (Word64, Recv)
recvStop r
  | rStopped r = (0, r)
  | otherwise =
      -- the largest offset received, which is the final size once known
      let credit = rHighest r - rCredited r
      in (credit, r { rStopped = True, rPieces = M.empty, rCredited = rHighest r })

recvPieces :: Recv -> Int
recvPieces = M.size . rPieces

recvHighest, recvLimit, recvCredited, recvDelivered :: Recv -> Word64
recvHighest = rHighest
recvLimit = rLimit
recvCredited = rCredited
recvDelivered = rDelivered

recvFinal :: Recv -> Maybe Word64
recvFinal = rFinal

------------------------------------------------------------------------
-- Sending

-- | The sending part of a stream. The application's octets are kept by
-- reference until acknowledged (R12: they are its own, not a receive
-- buffer), and freed from the front as the acknowledged prefix passes
-- them (R13).
data Send = Send
  { sAcked    :: !Word64                  -- ^ every octet below acknowledged, and freed
  , sFlight   :: !(Seq ByteString)        -- ^ sent, from 'sAcked' up to 'sNext', none empty
  , sNext     :: !Word64                  -- ^ the next octet to send for the first time
  , sQueue    :: !(Seq ByteString)        -- ^ not yet sent, from 'sNext', none empty
  , sQueued   :: !Int                     -- ^ octets in 'sQueue'
  , sFin      :: !Bool                    -- ^ the application ended the stream
  , sFinSent  :: !Bool
  , sFinAcked :: !Bool                    -- ^ a frame carrying the fin acknowledged
  , sRanges   :: !(M.Map Word64 Word64)   -- ^ acknowledged above 'sAcked', start to end, apart and not touching
  , sLimit    :: !Word64                  -- ^ the peer's limit on the stream (its MAX_STREAM_DATA)
  } deriving (Eq, Show)

-- | A sending part, given the peer's limit on it.
newSend :: Word64 -> Send
newSend = Send 0 Seq.empty 0 Seq.empty 0 False False False M.empty

-- | The application's octets, and whether they end the stream.
sendAppend :: [ByteString] -> Bool -> Send -> Send
sendAppend ds fin s =
  let ds' = filter (not . B.null) ds
  in s { sQueue = foldl' (|>) (sQueue s) ds', sQueued = sQueued s + sum (map B.length ds')
       , sFin = sFin s || fin }

-- | Octets held: sent and not yet acknowledged as a prefix, and not
-- yet sent (Q9's room counts both).
sendHeld :: Send -> Int
sendHeld s = fromIntegral (sNext s - sAcked s) + sQueued s

-- | Octets kept of those sent and not yet acknowledged as a prefix:
-- step 4 resends from them. Always the offsets' difference.
sendInFlight :: Send -> Int
sendInFlight = sum . fmap B.length . sFlight

-- | The offset the next new octet goes at.
sendNext :: Send -> Word64
sendNext = sNext

-- | How many new octets could go now: those queued, within the peer's
-- limit on the stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # Senders MUST NOT send data in excess of either limit.
sendAvailable :: Send -> Int
sendAvailable s = min (sQueued s) (fromIntegral (sLimit s - min (sLimit s) (sNext s)))

-- | Whether the fin is still to go: ended by the application, not yet
-- sent.
sendFinPending :: Send -> Bool
sendFinPending s = sFin s && not (sFinSent s)

-- | Whether the application ended the stream.
sendFin :: Send -> Bool
sendFin = sFin

-- | Whether the stream has something to send that its own limit
-- allows: new octets, or the fin after the last of them.
sendWants :: Send -> Bool
sendWants s = sendAvailable s > 0 || sQueued s == 0 && sendFinPending s

-- | Up to @n@ new octets, within the peer's limit, as pieces, from
-- 'sendNext' on; with the fin if they are the last and the application
-- ended the stream. With nothing to send, no octets and no fin.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.8
-- # The FIN bit (0x01) indicates that the frame marks the end of the
-- #    stream.  The final size of the stream is the sum of the offset and
-- #    the length of this frame.
sendTake :: Int -> Send -> ([ByteString], Bool, Send)
sendTake n s =
  let k = max 0 (min n (sendAvailable s))
      (pieces, rest) = splitQueue k (sQueue s)
      fin = sFin s && not (sFinSent s) && k == sQueued s
      s' = s { sQueue = rest, sQueued = sQueued s - k, sNext = sNext s + fromIntegral k
             , sFlight = foldl' (|>) (sFlight s) pieces, sFinSent = sFinSent s || fin }
  in (pieces, fin, s')

-- the first k octets of the chunks, as pieces, and the rest
splitQueue :: Int -> Seq ByteString -> ([ByteString], Seq ByteString)
splitQueue = go []
  where
    go acc 0 q = (reverse acc, q)
    go acc k q = case Seq.viewl q of
      EmptyL -> (reverse acc, q)
      b :< rest
        | B.length b <= k -> go (b : acc) (k - B.length b) rest
        | otherwise -> (reverse (B.take k b : acc), B.drop k b Seq.<| rest)

-- | A range the peer acknowledged: its offset, its length, and whether
-- its frame carried the fin. The octets of the acknowledged prefix's
-- growth are freed; it gives how many. A range already acknowledged, or
-- below the prefix, frees nothing.
sendAcked :: Word64 -> Word64 -> Bool -> Send -> (Int, Send)
sendAcked off len fin s0
  | len == 0 || end <= sAcked s = (0, s)
  | otherwise =
      let start = max off (sAcked s)
          ranges = addRange start end (sRanges s)
      in case M.lookupMin ranges of
           Just (a, b) | a <= sAcked s ->
             let freed = fromIntegral (b - sAcked s)
             in (freed, s { sAcked = b, sRanges = M.delete a ranges, sFlight = dropFront freed (sFlight s) })
           _ -> (0, s { sRanges = ranges })
  where
    end = off + len
    s = if fin then s0 { sFinAcked = True } else s0

-- | Every octet and the fin acknowledged: the sending part's "Data
-- Recvd", terminal (3c frees a stream by it).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.1
-- # Once all stream data has been successfully acknowledged, the sending
-- # part of the stream enters the "Data Recvd" state, which is a terminal
-- # state.
sendDone :: Send -> Bool
sendDone s = sFinAcked s && sAcked s == sNext s

-- a range into the set, joined with those it overlaps or touches
addRange :: Word64 -> Word64 -> M.Map Word64 Word64 -> M.Map Word64 Word64
addRange a b m =
  let (lo, hi) = case M.lookupLE a m of
        Just (a', b') | b' >= a -> (a', max b b')
        _ -> (a, b)
      -- the ranges starting within it, joined
      (inside, _) = M.spanAntitone (<= hi) (snd (M.split lo m))
      hi' = maybe hi (max hi . snd) (M.lookupMax inside)
      m' = foldr M.delete m (M.keys inside)
  in M.insert lo hi' m'

-- the first k octets of the chunks dropped
dropFront :: Int -> Seq ByteString -> Seq ByteString
dropFront k q
  | k <= 0 = q
  | otherwise = case Seq.viewl q of
      EmptyL -> q
      b :< rest
        | B.length b <= k -> dropFront (k - B.length b) rest
        | otherwise -> B.drop k b Seq.<| rest
