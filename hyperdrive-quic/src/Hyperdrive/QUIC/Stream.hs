-- | One stream's receiving part (RFC 9000 Sections 2-4): reassembly,
-- the final size, its flow control, and the credit it gives back
-- (docs/quic-design.md, step 3, part 3a; R2, R7, R8, R15); and its
-- sending part: the data held until acknowledged, what goes next within
-- the peer's limit, and the acknowledged prefix (part 3b-i; R12, R13);
-- the limit raised, our reset, the peer's STOP_SENDING, the blocked
-- state and the priority (part 3b-ii); the release, and when each part
-- is terminal (part 3c).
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
  , recvRelease
    -- * What the connection and the tests read
  , recvPieces
  , recvHighest
  , recvLimit
  , recvAdvertised
  , recvAdvertise
  , recvFinal
  , recvCredited
  , recvDelivered
  , recvStopped
  , recvComplete
  , recvResetByPeer
  , recvReleased
  , recvEnded
    -- * Sending
  , Send
  , newSend
  , sendAppend
  , sendTake
  , sendAcked
  , sendLost
  , sendSlice
  , sendResending
  , sendResendFrom
  , sendRestart
  , sendHeld
  , sendInFlight
  , sendNext
  , sendAvailable
  , sendFinPending
  , sendWants
  , sendFin
  , sendDone
  , sendPeerLimit
  , sendRaiseLimit
  , sendBlocked
  , sendStillBlocked
  , sendReset
  , sendStop
  , sendResetCode
  , sendStopped
  , sendResetAcked
  , sendResetRecvd
  , sendPriority
  , sendSetPriority
  ) where

import Data.Bits (shiftR, testBit)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import Data.Sequence (Seq, ViewL(..), (|>))
import qualified Data.Sequence as Seq
import Data.Maybe (isJust, isNothing)
import Data.Word (Word64)
import Hyperdrive.Priority (Priority, defaultPriority)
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
  , rLimit     :: !Word64                       -- ^ the MAX_STREAM_DATA to send: the initial one first
  , rWindow    :: !Word64
  , rConsumed  :: !Word64                       -- ^ what the application has consumed
  , rCredited  :: !Word64                       -- ^ octets given back to the connection's window
  , rStopped   :: !Bool                         -- ^ the application can no longer consume (R2)
  , rReset     :: !Bool                         -- ^ a RESET_STREAM was received and acted on
  , rArrived   :: !Word64                       -- ^ every octet below received: 'rDelivered' until a stop,
                                                --   then extended by what arrives in order
  , rReleased  :: !Bool                         -- ^ the application released the stream (part 3c): apart
                                                --   from 'rStopped', which our 'StopSending' also sets
  , rAdvertised :: !Word64                      -- ^ the largest MAX_STREAM_DATA sent, the initial one first: the
                                                --   peer's data is judged against it, not 'rLimit', which a
                                                --   held packet may not have carried yet (step 4, part 4c; M4)
  } deriving (Eq, Show)

-- | A receiving part with its window, which is also the first limit.
newRecv :: Word64 -> Recv
newRecv window = Recv 0 M.empty 0 Nothing window window 0 0 False False 0 False window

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
--
-- The window is checked first: a frame past both a final size and the
-- window is FLOW_CONTROL_ERROR, 4.1's MUST before 4.5's SHOULD (R6;
-- Fable's audit of part 3d, L1). ngtcp2 checks in the same order.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # A receiver MUST close the connection with an error of type
-- # FLOW_CONTROL_ERROR if the sender violates the advertised connection
-- # or stream data limits; see Section 11 for details on error handling.
recvData :: Word64 -> ByteString -> Bool -> Recv -> Either RecvError (Received, Recv)
recvData off d fin r
  | end > rAdvertised r = Left FlowControl
  -- a known final size is also the largest offset received (a fin or a
  -- reset sets both), so a fin at another size is either below what
  -- arrived or past the final size
  | fin, end < rHighest r = Left FinalSize
  | Just f <- rFinal r, end > f = Left FinalSize
  -- an empty frame without fin: it opens the stream, if anything, and
  -- moves nothing (R7); past the limit it is still FLOW_CONTROL_ERROR
  -- above, as in quiche: its offset claims data the limit forbids
  | B.null d, not fin = Right (Received B.empty False 0 0, r)
  | rReset r = Right (Received B.empty False new 0, r { rHighest = highest })
  | rStopped r =
      -- nothing more is delivered; its credit goes back as it arrives,
      -- up to the final size once that is known. What arrives in order
      -- still extends what has arrived; a gap is not kept (the pieces
      -- are gone), so data past one never completes the stream
      let upTo = max (rCredited r) highest
          arrived = if off <= rArrived r then max (rArrived r) end else rArrived r
      in Right ( Received B.empty False new (upTo - rCredited r)
               , r { rHighest = highest, rFinal = final, rCredited = upTo, rArrived = arrived } )
  | otherwise =
      -- copied, so that a piece held does not keep its packet's whole
      -- plaintext alive (as CRYPTO's, space-leak review L-4)
      let held = foldr (\(o, b) -> M.insert o (B.copy b)) (rPieces r)
                       [ p | p@(_, b) <- uncovered off' d' (rPieces r), not (B.null b) ]
          (out, rest, delivered) = drain (rDelivered r) held []
          r' = r { rDelivered = delivered, rPieces = rest, rHighest = highest, rFinal = final, rArrived = delivered }
          finNow = final == Just delivered && not (finDelivered r)
      in Right (Received (B.concat (reverse out)) finNow new 0, r')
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

-- | Every octet up to the final size has arrived (Section 3.2's "Data
-- Recvd"): delivered, since what arrives in order is delivered at once,
-- or after a stop, arrived in order. Data that arrives after a stop past
-- a gap is not kept, so such a stream is never seen complete: at worst
-- one STOP_SENDING more than needed.
recvComplete :: Recv -> Bool
recvComplete r = rFinal r == Just (rArrived r)

data ResetOutcome
  = ResetTaken !Word64 !Word64   -- ^ the stream reset: how far the largest offset moved, and the credit back now
  | ResetIgnored                 -- ^ a repeat, or everything already delivered (R15)
  deriving (Eq, Show)

-- | A RESET_STREAM's final size: the window first, as for 'recvData'.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # A RESET_STREAM signal might be suppressed or withheld
-- # if stream data is completely received and is buffered to be read by
-- # the application.
recvReset :: Word64 -> Recv -> Either RecvError (ResetOutcome, Recv)
recvReset size r
  | size > rAdvertised r = Left FlowControl
  | Just f <- rFinal r, f /= size = Left FinalSize
  | size < rHighest r = Left FinalSize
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

-- | The application can no longer consume (our STOP_SENDING, its
-- release, or a peer's unidirectional stream's end; R2, R9): held data
-- dropped, and the connection credit for everything received (up to the
-- final size, if known) and not given back returned now; later data's
-- as it arrives.
recvStop :: Recv -> (Word64, Recv)
recvStop r
  | rStopped r = (0, r)
  | otherwise =
      -- the largest offset received, which is the final size once known
      let credit = rHighest r - rCredited r
      in (credit, r { rStopped = True, rPieces = M.empty, rCredited = rHighest r })

-- | The application released the stream: stopped, as by 'recvStop'
-- (R2), and marked released, which a stop is not.
recvRelease :: Recv -> (Word64, Recv)
recvRelease r = let (credit, r') = recvStop r in (credit, r' { rReleased = True })

recvReleased :: Recv -> Bool
recvReleased = rReleased

-- | Terminal: the final size known and every octet up to it credited
-- back to the connection. Consumed after the fin ("Data Read"), reset
-- by the peer ("Reset Read": at the frame, the application told in the
-- same step), or stopped or released with the final
-- size since learned. A stopped part whose final size is unknown is not
-- terminal: what is still to come must be counted against the
-- connection's limit, and would be ignored once the stream is freed.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # Once stream data has been delivered, the stream
-- # enters the "Data Read" state, which is a terminal state.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # Once the application receives the signal indicating that the stream
-- # was reset, the receiving part of the stream transitions to the "Reset
-- # Read" state, which is a terminal state.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.5
-- # The receiver MUST use the final size of the stream to
-- # account for all bytes sent on the stream in its connection-level flow
-- # controller.
recvEnded :: Recv -> Bool
recvEnded r = rFinal r == Just (rCredited r)

recvPieces :: Recv -> Int
recvPieces = M.size . rPieces

recvHighest, recvLimit, recvAdvertised, recvCredited, recvDelivered :: Recv -> Word64
recvHighest = rHighest
recvLimit = rLimit
recvAdvertised = rAdvertised

-- | A MAX_STREAM_DATA carrying this limit went: the largest sent.
recvAdvertise :: Word64 -> Recv -> Recv
recvAdvertise v r = r { rAdvertised = max v (rAdvertised r) }
recvCredited = rCredited
recvDelivered = rDelivered

recvFinal :: Recv -> Maybe Word64
recvFinal = rFinal

-- | Stopped: by our STOP_SENDING or its release, or by the peer's
-- RESET_STREAM.
recvStopped :: Recv -> Bool
recvStopped = rStopped

-- | Reset by the peer: its RESET_STREAM taken ('recvStopped' is also
-- true after our own stop).
recvResetByPeer :: Recv -> Bool
recvResetByPeer = rReset

------------------------------------------------------------------------
-- Sending

-- | The sending part of a stream. The application's octets are kept by
-- reference until acknowledged (R12: they are its own, not a receive
-- buffer), and freed from the front as the acknowledged prefix passes
-- them (R13).
data Send = Send
  { sAcked    :: !Word64                  -- ^ every octet below acknowledged, and freed
  , sFlight   :: !(M.Map Word64 ByteString) -- ^ sent, from 'sAcked' up to 'sNext', by offset, none empty: a range
                                          --   lost is found among them without a walk (the full review of step 4, M1)
  , sNext     :: !Word64                  -- ^ the next octet to send for the first time
  , sQueue    :: !(Seq ByteString)        -- ^ not yet sent, from 'sNext', none empty
  , sQueued   :: !Int                     -- ^ octets in 'sQueue'
  , sFin      :: !Bool                    -- ^ the application ended the stream
  , sFinSent  :: !Bool
  , sFinAcked :: !Bool                    -- ^ a frame carrying the fin acknowledged
  , sRanges   :: !(M.Map Word64 Word64)   -- ^ acknowledged above 'sAcked', start to end, apart and not touching
  , sLimit    :: !Word64                  -- ^ the peer's limit on the stream (its MAX_STREAM_DATA)
  , sReset    :: !(Maybe Word64)          -- ^ our RESET_STREAM's code: everything dropped, 'sNext' the final size
  , sResetAcked :: !Bool                  -- ^ a packet carrying it acknowledged ("Reset Recvd")
  , sStopped  :: !Bool                    -- ^ reset at the peer's STOP_SENDING
  , sBlockedAt :: !(Maybe Word64)         -- ^ the limit a STREAM_DATA_BLOCKED was last owed at
  , sPriority :: !Priority                -- ^ the application's (RFC 9218), for the schedule
  , sLost     :: !(M.Map Word64 Word64)   -- ^ sent in packets declared lost, not since acknowledged, owed
                                          --   again: start to end, apart and not touching (step 4, part 4b)
  , sFinLost  :: !Bool                    -- ^ the fin went in a packet declared lost, not since acknowledged
  } deriving (Eq, Show)

-- | A sending part, given the peer's limit on it.
newSend :: Word64 -> Send
newSend limit = Send 0 M.empty 0 Seq.empty 0 False False False M.empty limit Nothing False False Nothing defaultPriority M.empty False

-- | The application's octets, and whether they end the stream.
sendAppend :: [ByteString] -> Bool -> Send -> Send
sendAppend ds fin s =
  let ds' = filter (not . B.null) ds
  in s { sQueue = foldl' (|>) (sQueue s) ds', sQueued = sQueued s + sum (map B.length ds')
       , sFin = sFin s || fin }

-- | Octets held: sent and not yet acknowledged as a prefix, and not
-- yet sent (Q9's room counts both). None once reset.
sendHeld :: Send -> Int
sendHeld s
  | isJust (sReset s) = 0
  | otherwise = fromIntegral (sNext s - sAcked s) + sQueued s

-- | Octets kept of those sent and not yet acknowledged as a prefix:
-- step 4 resends from them. The offsets' difference until a reset, none
-- after.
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
-- sent, and not reset.
sendFinPending :: Send -> Bool
sendFinPending s = sFin s && not (sFinSent s) && isNothing (sReset s)

-- | Whether the application ended the stream.
sendFin :: Send -> Bool
sendFin = sFin

-- | Whether the stream has something to send that its own limit
-- allows: new octets, or the fin after the last of them.
sendWants :: Send -> Bool
sendWants s = sendResending s || sendAvailable s > 0 || sQueued s == 0 && sendFinPending s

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
      fin = sendFinPending s && k == sQueued s
      s' = s { sQueue = rest, sQueued = sQueued s - k, sNext = sNext s + fromIntegral k
             , sFlight = keepFlight (sNext s) pieces (sFlight s), sFinSent = sFinSent s || fin }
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
-- below the prefix, frees nothing; nor does any once the part is reset:
-- its octets went with the reset, and it no longer reaches "Data Recvd".
sendAcked :: Word64 -> Word64 -> Bool -> Send -> (Int, Send)
sendAcked off len fin s0
  | isJust (sReset s0) = (0, s0)
  | len == 0 || end <= sAcked s = (0, s)
  | otherwise =
      let start = max off (sAcked s)
          ranges = addRange start end (sRanges s)
      in case M.lookupMin ranges of
           Just (a, b) | a <= sAcked s ->
             let freed = fromIntegral (b - sAcked s)
             in (freed, s { sAcked = b, sRanges = M.delete a ranges, sFlight = dropFlight b (sFlight s) })
           _ -> (0, s { sRanges = ranges })
  where
    end = off + len
    -- a range acknowledged is no longer owed again, though its packet
    -- was declared lost (RFC 9000 Section 13.3)
    s1 = s0 { sLost = removeRange off end (sLost s0) }
    s = if fin then s1 { sFinAcked = True, sFinLost = False } else s1

-- | A range that went in a packet declared lost: owed again, but for
-- what has been acknowledged since (a late ACK of another packet that
-- carried it), and with its fin unless that was acknowledged. Nothing
-- once the part is reset: a reset sends no more data (RFC 9000 Section
-- 3.3), and its RESET_STREAM is owed again instead.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # Data sent in CRYPTO frames is retransmitted according to the rules
-- # in [QUIC-RECOVERY], until all data has been acknowledged.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # Application data sent in STREAM frames is retransmitted in new STREAM
-- # frames unless the endpoint has sent a RESET_STREAM for that stream.
sendLost :: Word64 -> Word64 -> Bool -> Send -> Send
sendLost off len fin s
  | isJust (sReset s) = s
  | otherwise =
      let owed = [ r | r@(a, b) <- gaps (max off (sAcked s)) (off + len) (sRanges s), b > a ]
      in s { sLost = foldl' (\m (a, b) -> addRange a b m) (sLost s) owed
           , sFinLost = sFinLost s || (fin && not (sFinAcked s)) }

-- | Whether something declared lost is owed again.
sendResending :: Send -> Bool
sendResending s = not (M.null (sLost s)) || sFinLost s

-- | Where what is owed again starts, if anything is.
sendResendFrom :: Send -> Maybe Word64
sendResendFrom s = case M.lookupMin (sLost s) of
  Just (a, _) -> Just a
  Nothing -> if sFinLost s then Just (sNext s) else Nothing

-- | Up to @n@ octets owed again, the lowest first, from the octets kept:
-- their offset, the pieces, and the fin if they end the stream and it
-- was lost. Nothing if nothing is owed again, or no octet fits and no
-- fin is owed at its end.
sendSlice :: Int -> Send -> Maybe (Word64, [ByteString], Bool, Send)
sendSlice n s = case M.lookupMin (sLost s) of
  Just (a, b) ->
    let k = fromIntegral (min (fromIntegral (max 0 n)) (b - a)) :: Int
        end = a + fromIntegral k
        fin = sFinLost s && end == sNext s
        pieces = sliceFlight a k (sFlight s)
    in if k == 0 && not fin then Nothing
       else Just (a, pieces, fin, s { sLost = removeRange a end (sLost s), sFinLost = sFinLost s && not fin })
  Nothing
    | sFinLost s -> Just (sNext s, [], True, s { sFinLost = False })
    | otherwise -> Nothing

-- | Everything from offset 0 again, none of it acknowledged: a client's
-- Initial CRYPTO after a Retry, the same ClientHello ("A client MUST use
-- the same cryptographic handshake message it included in this packet",
-- RFC 9000 Section 17.2.5.3).
sendRestart :: Send -> Send
sendRestart s =
  let pending = Seq.fromList (M.elems (sFlight s)) Seq.>< sQueue s
  in s { sAcked = 0, sFlight = M.empty, sNext = 0, sQueue = pending, sQueued = sum (fmap B.length pending)
       , sFinSent = False, sFinAcked = False, sRanges = M.empty, sLost = M.empty, sFinLost = False }

-- | Every octet and the fin acknowledged: the sending part's "Data
-- Recvd", terminal (3c frees a stream by it).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.1
-- # Once all stream data has been successfully acknowledged, the sending
-- # part of the stream enters the "Data Recvd" state, which is a terminal
-- # state.
sendDone :: Send -> Bool
sendDone s = sFinAcked s && sAcked s == sNext s

-- | The peer's limit on the stream.
sendPeerLimit :: Send -> Word64
sendPeerLimit = sLimit

-- | The peer's MAX_STREAM_DATA: a larger limit; a smaller one changes
-- nothing.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # A sender MUST ignore any MAX_STREAM_DATA or MAX_DATA frames that do
-- # not increase flow control limits.
sendRaiseLimit :: Word64 -> Send -> Send
sendRaiseLimit n s = s { sLimit = max n (sLimit s) }

-- | Octets queued that the peer's limit stops, at a limit not yet
-- reported: the part, with the limit noted, when a STREAM_DATA_BLOCKED
-- is owed (R16: once a limit).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # A sender SHOULD send a
-- # STREAM_DATA_BLOCKED or DATA_BLOCKED frame to indicate to the receiver
-- # that it has data to write but is blocked by flow control limits.
sendBlocked :: Send -> Maybe Send
sendBlocked s
  | sQueued s > 0, sendAvailable s == 0, sBlockedAt s /= Just (sLimit s) = Just s { sBlockedAt = Just (sLimit s) }
  | otherwise = Nothing

-- | Still blocked at the limit a STREAM_DATA_BLOCKED was sent at:
-- octets queued, none of them allowed, and no raise since (step 4, part
-- 4b: one lost is sent again only then). A reset part has nothing queued.
sendStillBlocked :: Send -> Bool
sendStillBlocked s = sQueued s > 0 && sendAvailable s == 0 && sBlockedAt s == Just (sLimit s)

-- | Our RESET_STREAM (R10): the octets queued and in flight and the
-- ranges dropped, nothing more to send but the reset; the code kept,
-- and 'sendNext' as the final size.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.3
-- # A sender MUST NOT send a STREAM or
-- # STREAM_DATA_BLOCKED frame for a stream in the "Reset Sent" state or
-- # any terminal state -- that is, after sending a RESET_STREAM frame.
sendReset :: Word64 -> Send -> Send
sendReset code s = s { sFlight = M.empty, sQueue = Seq.empty, sQueued = 0, sRanges = M.empty, sReset = Just code
                     , sLost = M.empty, sFinLost = False }

-- | Reset at the peer's STOP_SENDING, with its code (R4).
sendStop :: Word64 -> Send -> Send
sendStop code s = (sendReset code s) { sStopped = True }

-- | Our reset's code, once reset.
sendResetCode :: Send -> Maybe Word64
sendResetCode = sReset

-- | Reset at the peer's STOP_SENDING.
sendStopped :: Send -> Bool
sendStopped = sStopped

-- | A packet carrying our RESET_STREAM acknowledged.
sendResetAcked :: Send -> Send
sendResetAcked s = s { sResetAcked = isJust (sReset s) }

-- | The reset acknowledged: the sending part's "Reset Recvd", terminal
-- (3c frees a stream by it).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.1
-- # Once a packet containing a RESET_STREAM has been acknowledged, the
-- # sending part of the stream enters the "Reset Recvd" state, which is a
-- # terminal state.
sendResetRecvd :: Send -> Bool
sendResetRecvd = sResetAcked

sendPriority :: Send -> Priority
sendPriority = sPriority

-- | The application's priority for the stream (R18).
sendSetPriority :: Priority -> Send -> Send
sendSetPriority p s = s { sPriority = p }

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

-- a range out of the set: what it covers removed, the ranges it cuts
-- kept on either side (the set's ranges are apart, so only the last
-- starting below it can reach into it)
removeRange :: Word64 -> Word64 -> M.Map Word64 Word64 -> M.Map Word64 Word64
removeRange a b m
  | b <= a = m
  | otherwise =
      let (below, rest) = M.spanAntitone (< a) m
          (inside, after) = M.spanAntitone (< b) rest
          (below', cutBelow) = case M.lookupMax below of
            Just (lo, hi) | hi > a -> (M.delete lo below, (lo, a) : [ (b, hi) | hi > b ])
            _ -> (below, [])
          cutInside = case M.lookupMax inside of
            Just (_, hi) | hi > b -> [(b, hi)]
            _ -> []
      in M.unions [below', after, M.fromList (cutBelow ++ cutInside)]

-- the parts of [a, b) no range of the set covers, in order
gaps :: Word64 -> Word64 -> M.Map Word64 Word64 -> [(Word64, Word64)]
gaps a b m = go a (reaching ++ M.toAscList inside)
  where
    -- the set's ranges are apart, so of those starting at or below a only
    -- the last can reach past it
    reaching = [ r | Just r@(_, hi) <- [M.lookupLE a m], hi > a ]
    (inside, _) = M.spanAntitone (< b) (snd (M.split a m))
    go x [] = [ (x, b) | x < b ]
    go x ((lo, hi) : rest) = [ (x, lo) | lo > x ] ++ go (max x hi) rest

-- the pieces sent from an offset on, kept
keepFlight :: Word64 -> [ByteString] -> M.Map Word64 ByteString -> M.Map Word64 ByteString
keepFlight _ [] m = m
keepFlight o (p : ps) m = keepFlight (o + fromIntegral (B.length p)) ps (M.insert o p m)

-- k octets of those kept, from an offset on
sliceFlight :: Word64 -> Int -> M.Map Word64 ByteString -> [ByteString]
sliceFlight a k m
  | k <= 0 = []
  | otherwise = case M.lookupLE a m of
      Just (o, b) | let piece = B.take k (B.drop (fromIntegral (a - o)) b), not (B.null piece) ->
        piece : sliceFlight (a + fromIntegral (B.length piece)) (k - B.length piece) m
      _ -> []

-- the octets below an offset dropped
dropFlight :: Word64 -> M.Map Word64 ByteString -> M.Map Word64 ByteString
dropFlight a m = case at of
  Just b -> M.insert a b above
  Nothing -> case M.lookupMax below of
    Just (o, b) | o + fromIntegral (B.length b) > a -> M.insert a (B.drop (fromIntegral (a - o)) b) above
    _ -> above
  where (below, at, above) = M.splitLookup a m
