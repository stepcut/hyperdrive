-- | One stream's receiving part (RFC 9000 Sections 2-4): reassembly,
-- the final size, its flow control, and the credit it gives back
-- (docs/quic-design.md, step 3, part 3a; R2, R7, R8, R15). The
-- connection keeps the table of streams, the connection's flow control
-- and the counts across streams. Pure.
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
  ) where

import Data.Bits (shiftR, testBit)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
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
