{-# LANGUAGE OverloadedStrings #-}
-- | Streams at the connection, against ngtcp2 (docs/quic-design.md,
-- part 3d-ii). A peer sends 1-RTT packets with stream frames to a
-- confirmed server, ours and ngtcp2's (test-ngtcp2/conn.c), both given
-- the same stream parameters and the same application:
--
-- > event                          conn.c                                   ours (the step it is fed in)
-- > data delivered (consumption)   extend_max_stream_offset, _max_offset    StreamConsumed, the packet's step
-- > a peer stream's fin delivered  extend_max_offset by what is not yet     (our core: at the release, or a
-- >                                given back                                unidirectional stream's fin)
-- > a peer bidi stream's fin       the fin queued, after the reply if the   StreamSend sid [reply] True, then
-- >                                scenario has one, written in hdqc_write
-- >                                (with the reset flag:                    StreamRelease (StreamReset sid 0,
-- >                                shutdown_stream_write(sid, 0))           then StreamRelease)
-- > the peer's reset              extend_max_offset by what was delivered  (our core: at the reset, everything
-- >                                and not yet given back                   not yet credited)
-- > the peer's reset, bidi         shutdown_stream_write(sid, 0) unless     StreamReset sid 0 unless our part
-- >                                the fin was delivered (R15)              ended, then StreamRelease (a reset
-- >                                                                         after the fin is not told, R15)
-- > the peer's STOP_SENDING        nothing (ngtcp2 resets)                  nothing (our core resets, R4)
-- > a peer stream freed            extend_max_streams_* by 1                (our core: the count of freed streams)
--
-- For each packet the two must agree whether it was taken, dropped, or
-- closed the connection and with what code; after each step, on the
-- MAX_STREAMS each has sent, and on which of the streams the peer has
-- named in a frame each still holds; and our side must keep its own
-- credit rule, and give back the credit the application's model says
-- (Fable's review of the build, L6). A disagreement must be one of the known ways
-- ('knownStream'). Each scenario is compared up to its first
-- disagreement.
--
-- The peer's frames are chosen as abstract events ("past both
-- windows", "a freed stream") and resolved as the scenario runs,
-- against the limits each server has sent and what the peer has sent,
-- so a scenario means the same thing however it shrinks.
module StreamDiff
  ( Params(..)
  , defaultParams
  , Class(..)
  , Scenario(..)
  , Event(..)
  , Losing(..)
  , carriedBy
  , FrameEv(..)
  , Kind(..)
  , Target(..)
  , OffsetPick(..)
  , FinPick(..)
  , FinalPick(..)
  , BlockedPick(..)
  , Refused(..)
  , scenario
  , shrinkScenario
  , StepS(..)
  , runStreams
  , StreamVerdict(..)
  , compareStreams
  , exercised
  , codeOf
  ) where

import Control.Monad (forM, when)
import Data.Bits ((.&.))
import qualified Data.ByteString as B
import Data.List (foldl')
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import qualified Data.Set as Set
import Data.Word (Word64)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (Ptr, nullPtr)
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types hiding (StopSending)
import Hyperdrive.QUIC.Frame (Frame(..), StreamKind(..), decodeFrames)
import Hyperdrive.QUIC.Packet (PacketType(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Peer
import Test.QuickCheck hiding ((.&.))

------------------------------------------------------------------------
-- Scenarios

-- | Both servers' stream parameters: the connection's window, every
-- stream's (all three kinds), and the two stream counts.
data Params = Params
  { pMaxData     :: !Word64
  , pWindow      :: !Word64
  , pStreamsBidi :: !Word64
  , pStreamsUni  :: !Word64
  } deriving (Eq, Show, Read)

-- | 4 KiB a stream, 16 KiB the connection, 4 and 2 streams.
defaultParams :: Params
defaultParams = Params 16384 4096 4 2

-- | Whether the application consumes what arrives (the windows move at
-- releases, resets and unidirectional fins in both).
data Class = NoConsumption | Consumption
  deriving (Eq, Show, Read)

data Scenario = Scenario
  { scClass  :: !Class
  , scReset  :: !Bool       -- ^ the application ends its side with a reset, not a fin
  , scReply  :: !Int        -- ^ the octets it sends before its fin
  , scParams :: !Params
  , scEvents :: ![Event]
  } deriving (Eq, Show, Read)

-- | What the peer does next: a packet of frames (with the ACK of all
-- each server sent first, or none), or time passing.
--
-- 'AckAllBut' (part 4d-v): an ACK of all each server sent but one packet
-- of each, which stays unacknowledged for good: a packet declared lost
-- by the packet threshold alone, if three later ones were sent (ngtcp2
-- asks for more with eight datagrams or more in flight); then frames,
-- in the ACK's packet.
data Event = Send !Bool ![FrameEv] | Wait !Word64 | AckAllBut !Losing ![FrameEv]
  deriving (Eq, Show, Read)

-- | The packet lost, by what it carried, found in each server's own
-- sent packets: the servers' numbers and their packets of ACKs alone
-- differ. A stream is the client's bidirectional one of that index.
data Losing
  = LosingDone            -- ^ HANDSHAKE_DONE
  | LosingStream !Word64  -- ^ the stream's last STREAM frame
  | LosingReset !Word64   -- ^ its last RESET_STREAM
  | LosingLimit !Word64   -- ^ its last MAX_STREAM_DATA
  | LosingOldLimit !Word64 -- ^ its first MAX_STREAM_DATA
  | LosingMaxData         -- ^ the last MAX_DATA
  | LosingOldMaxData      -- ^ the first MAX_DATA
  | LosingMaxStreams      -- ^ the last MAX_STREAMS (bidirectional)
  deriving (Eq, Show, Read)

-- | A kind of stream the client opens.
data Kind = Bidi | Uni
  deriving (Eq, Show, Read)

-- | Which stream a frame names, resolved as the scenario runs.
data Target
  = Next !Kind          -- ^ the next of a kind
  | NextWithin !Kind    -- ^ the next of a kind if both servers' counts allow it, else as 'Living'
  | Living !Bool !Int   -- ^ an open stream (bidirectional only, if asked), else the next within both
                        --   counts, else none: the frame becomes a MAX_DATA that raises nothing
  | Skip !Kind          -- ^ two past it, which opens the lower ones (R14)
  | Open !Int           -- ^ one the peer has named and not ended (else the next bidirectional)
  | Freed !Int          -- ^ one named that ours did not hold before the packet (so possibly one first
                        --   named earlier in the packet), else the next bidirectional
  | EndedStream !Int    -- ^ one named with its final size known (a fin or a reset) and still held by
                        --   ours, else as 'Open' (Fable's audit of part 3d, M2)
  | PastCount !Kind     -- ^ the first past both servers' counts
  | ServerBidi          -- ^ the server's, not opened
  | ServerUni           -- ^ the server's unidirectional, not opened
  deriving (Eq, Show, Read)

-- | Where a STREAM frame ends, against each server's limit for the
-- stream as sent.
data OffsetPick
  = Contig              -- ^ from the largest offset the peer sent on it
  | Within              -- ^ as 'Contig', but no further than both servers' limits, the stream's and the
                        --   connection's; with no room, the BLOCKED frame a sender sends instead
  | Inside !Int         -- ^ within both limits
  | AtLower             -- ^ ending at the lower limit
  | Between             -- ^ past the lower, within the higher
  | PastBoth            -- ^ one past the higher
  | ConnBetween         -- ^ data taking the connection one past the lower connection limit, within the
                        --   stream's (Fable's review of the fixes, L2); else as 'Contig'
  deriving (Eq, Show, Read)

data FinPick = NoFin | FinEnd | FinChange
  deriving (Eq, Show, Read)

-- | A RESET_STREAM's final size against what the peer sent on the stream.
data FinalPick = FinalEqual | FinalBelow | FinalAbove | FinalPastWindow
  deriving (Eq, Show, Read)

-- | A BLOCKED frame's value against the limits the servers sent.
data BlockedPick = AtOurs | AtTheirs | Below | Above
  deriving (Eq, Show, Read)

-- | A frame our decoder refuses, alone in its packet (the 3d plan's H2).
data Refused = StreamPastMax | MaxStreamsPastMax
  deriving (Eq, Show, Read)

data FrameEv
  = Data !Target !OffsetPick !Int !FinPick
  | Reset !Target !FinalPick !Word64
  | Stop !Target !Word64
  | RaiseStreamData !Target !Bool       -- ^ MAX_STREAM_DATA for the server's sending, raising or not
  | RaiseData !Bool
  | RaiseStreams !Kind !Bool
  | DataBlockedEv !BlockedPick
  | StreamDataBlockedEv !Target !BlockedPick
  | StreamsBlockedEv !Kind !BlockedPick
  | RefusedEv !Refused
  deriving (Eq, Show, Read)

scenario :: Gen Scenario
scenario = do
  cls <- elements [NoConsumption, Consumption]
  rst <- frequency [(3, pure False), (1, pure True)]
  ps <- frequency
    [ (3, pure defaultParams)
    , (1, Params <$> choose (4096, 32768) <*> choose (1024, 8192) <*> choose (1, 6) <*> choose (1, 6))
    -- the connection binds before the streams (3d-i's asymmetric test)
    , (1, Params <$> choose (8192, 12288) <*> pure 4096 <*> pure 4 <*> pure 2) ]
  n <- choose (5, 40)
  -- most scenarios well-behaved, so streams complete and credit moves;
  -- the rest anything
  -- and some well-behaved until a last packet that breaks a final size
  -- on a stream that has one, so that the final-size rules are compared
  -- (Fable's audit of part 3d, M2)
  -- the last packet mostly without its ACK, which would free a stream
  -- ended in the packet before (Fable's review of the audit's fixes, L3)
  let lastAck = frequency [(3, pure False), (1, pure True)]
  Scenario cls rst 0 ps <$> frequency
    [ (6, vectorOf n (event False benignFrame)), (2, vectorOf n (event True frameEv))
    , (1, (++) <$> vectorOf n (event False benignFrame) <*> ((: []) <$> (Send <$> lastAck <*> ((: []) <$> finalSizeEv)))) ]

-- | A frame at odds with a stream's final size: data past it, a fin at
-- another size, a RESET_STREAM below or above it.
finalSizeEv :: Gen FrameEv
finalSizeEv = do
  i <- choose (0, 7)
  oneof
    [ Data (EndedStream i) Contig <$> elements [1, 10, 100] <*> pure NoFin
    , Data (EndedStream i) Contig <$> elements [1, 10] <*> pure FinChange
    , Data (EndedStream i) <$> (Inside <$> arbitrary) <*> elements [1, 10] <*> pure FinChange
    , Reset (EndedStream i) <$> elements [FinalBelow, FinalAbove] <*> choose (0, 9) ]

-- | A packet or a wait; among a hostile peer's, now and then a frame our
-- decoder refuses, alone in its packet (the 3d plan's H2; Fable's audit
-- of part 3d, M3).
event :: Bool -> Gen FrameEv -> Gen Event
event hostile fe = frequency $
  [ (9, Send <$> ack <*> frames)
  , (1, Wait <$> elements [1, 30, 400, 1100]) ]
  ++ [ (1, Send <$> ack <*> ((: []) . RefusedEv <$> elements [StreamPastMax, MaxStreamsPastMax])) | hostile ]
  where
    ack = frequency [(4, pure True), (1, pure False)]
    frames = frequency
      [ (12, (: []) <$> fe)
      , (4, choose (2, 8) >>= \k -> vectorOf k fe)
      , (1, pure []) ]

-- | A peer that keeps the rules: data in order on streams it may open,
-- fins, resets at the size sent, STOP_SENDING, raises.
benignFrame :: Gen FrameEv
benignFrame = frequency
  [ (16, Data <$> target <*> pure Within <*> elements [100, 400, 1000, 1000, 1000] <*> frequency [(5, pure NoFin), (1, pure FinEnd)])
  , (1, Reset <$> (Living False <$> choose (0, 7)) <*> pure FinalEqual <*> choose (0, 9))
  -- STOP_SENDING only where the client receives: not its own
  -- unidirectional streams
  , (1, Stop <$> (Living True <$> choose (0, 7)) <*> choose (0, 9))
  , (1, RaiseData <$> arbitrary) ]
  where
    -- within the counts, so a scenario is not cut short at the fifth
    -- stream (Fable's review of the build, M2)
    target = frequency [(1, pure (NextWithin Bidi)), (1, pure (NextWithin Uni)), (6, Living False <$> choose (0, 7))]

frameEv :: Gen FrameEv
frameEv = frequency
  [ (14, Data <$> target <*> offsetPick <*> elements [1, 2, 10, 100, 400, 1000, 1000] <*> finPick)
  , (2, Reset <$> target <*> elements [FinalEqual, FinalEqual, FinalBelow, FinalAbove, FinalPastWindow] <*> choose (0, 9))
  , (2, Stop <$> target <*> choose (0, 9))
  , (1, RaiseStreamData <$> target <*> arbitrary)
  , (1, RaiseData <$> arbitrary)
  , (1, RaiseStreams <$> kind <*> arbitrary)
  , (1, DataBlockedEv <$> blocked)
  , (1, StreamDataBlockedEv <$> target <*> blocked)
  , (1, StreamsBlockedEv <$> kind <*> blocked) ]
  where
    kind = frequency [(3, pure Bidi), (1, pure Uni)]
    blocked = elements [AtOurs, AtTheirs, Below, Above]
    offsetPick = frequency [ (8, pure Contig), (1, Inside <$> arbitrary), (1, pure AtLower), (1, pure Between), (1, pure PastBoth)
                           , (1, pure ConnBetween) ]
    finPick = frequency [(4, pure NoFin), (2, pure FinEnd), (1, pure FinChange)]
    target = frequency
      [ (4, Next <$> kind), (1, Skip <$> kind), (6, Open <$> choose (0, 7)), (1, Freed <$> choose (0, 7))
      , (1, EndedStream <$> choose (0, 7)), (1, PastCount <$> kind), (1, pure ServerBidi), (1, pure ServerUni) ]

-- | Fewer events, and each event shrunk within its kind (Fable's review
-- of the plan, L1): never across kinds, so a shrunk scenario tells the
-- same story.
shrinkScenario :: Scenario -> [Scenario]
shrinkScenario s =
  [ s { scEvents = es } | es <- shrinkList shrinkEvent (scEvents s) ]
  ++ [ s { scParams = defaultParams } | scParams s /= defaultParams ]
  where
    shrinkEvent e = case e of
      Send a fs -> [ Send a fs' | fs' <- shrinkList shrinkFrame fs, not (null fs') ] ++ [ Send False fs | a ]
      Wait ms -> [ Wait m | m <- shrink ms, m > 0 ]
      AckAllBut _ _ -> []
    shrinkFrame f = case f of
      Data t o n fin -> [ Data t o n' fin | n' <- shrink n, n' >= 1 ] ++ [ Data t Contig n fin | o /= Contig ]
                        ++ [ Data t o n NoFin | fin /= NoFin ]
      _ -> []

------------------------------------------------------------------------
-- The peer's view, and the servers' limits

-- | What the peer sent on a stream.
data PS = PS
  { psHighest :: !Word64           -- ^ the largest end of its STREAM frames
  , psFinal   :: !(Maybe Word64)   -- ^ the final size, from a fin or a reset
  , psReset   :: !Bool
  } deriving (Show)

-- | The limits a server has sent: its stream limits (by stream), its
-- connection limit, its stream counts.
data Limits = Limits
  { lStream  :: !(M.Map Word64 Word64)
  , lConn    :: !Word64
  , lStreams :: !(Word64, Word64)
  } deriving (Eq, Show, Read)

-- | Our application (the table above): consumed by stream, the streams
-- whose sending part ended, the streams released.
data App = App
  { aConsumed :: !(M.Map Word64 Word64)
  , aEnded    :: !(Set.Set Word64)
  , aReleased :: !(Set.Set Word64)
  , aFinIn    :: !(Set.Set Word64)     -- ^ the peer's streams whose fin was delivered
  , aResetIn  :: !(Set.Set Word64)     -- ^ the peer's streams whose reset was told
  , aDelivered :: !(M.Map Word64 Word64)
  , aEndedAt  :: !(M.Map Word64 Word64) -- ^ each such stream's final size, when it ended
  }

data Run = Run
  { rConn       :: !Conn
  , rNow        :: !Word64
  , rNext       :: !Word64                   -- ^ the peer's next packet number
  , rStreams    :: !(M.Map Word64 PS)        -- ^ the streams the peer has named
  , rPeerRaised :: !(M.Map Word64 Word64, Word64, (Word64, Word64))  -- ^ the peer's MAX_STREAM_DATA, MAX_DATA, MAX_STREAMS
  , rOursSent   :: !Sent
  , rTheirsSent :: !Sent
  , rOurs       :: !Limits                   -- ^ from the frames we sent
  , rApp        :: !App
  }

-- | A server's packets, by number, with their frames, those lost
-- ('AckAllBut'), never acknowledged, and those acknowledged, never lost.
data Sent = Sent { sPackets :: !(M.Map Word64 [Frame]), sLost, sAcked :: !(Set.Set Word64) }

-- | All but the lost, acknowledged.
allAcked :: Sent -> Sent
allAcked s = s { sAcked = M.keysSet (sPackets s) Set.\\ sLost s }

sentMore :: [(Word64, [Frame])] -> Sent -> Sent
sentMore ps s = s { sPackets = foldl' (\m (pn, fs) -> M.insert pn fs m) (sPackets s) ps }

ackSent :: Sent -> [Frame]
ackSent s = ackOf [ (pn, 0) | pn <- Set.toList (sAcked s) ]

-- | The packet 'AckAllBut' loses, if the server sent one: none already
-- acknowledged.
losing :: Losing -> Sent -> Maybe (Word64, [Frame])
losing l s = fst <$> (if first then M.minViewWithKey else M.maxViewWithKey) having
  where
    having = M.filter (any (carriedBy l)) (sPackets s `M.withoutKeys` sAcked s)
    first = case l of { LosingOldLimit _ -> True; LosingOldMaxData -> True; _ -> False }

-- | Whether a frame is of the kind lost.
carriedBy :: Losing -> Frame -> Bool
carriedBy l f = case (l, f) of
  (LosingDone, HandshakeDone) -> True
  (LosingStream i, Stream sid _ _ _) -> sid == clientBidi i
  (LosingReset i, ResetStream sid _ _) -> sid == clientBidi i
  (LosingLimit i, MaxStreamData sid _) -> sid == clientBidi i
  (LosingOldLimit i, MaxStreamData sid _) -> sid == clientBidi i
  (LosingMaxData, MaxData _) -> True
  (LosingOldMaxData, MaxData _) -> True
  (LosingMaxStreams, MaxStreams Bidirectional _) -> True
  _ -> False

-- | One step: the event, the frames the peer sent (resolved), each
-- server's outcome, the limits each had sent before, what the peer had
-- sent before, and after the step each server's stream counts, the
-- named streams each holds, and our credit rule's breaches.
data StepS = StepS
  { ssEvent       :: !Event
  , ssFrames      :: ![Frame]
  , ssOurs        :: !Outcome
  , ssTheirs      :: !Outcome
  , ssOurBefore   :: !Limits
  , ssTheirBefore :: !Limits
  , ssPeerBefore  :: !(M.Map Word64 PS)
  , ssCounts      :: !((Word64, Word64), (Word64, Word64))
  , ssHeld        :: !(Set.Set Word64, Set.Set Word64)
  , ssOurAfter    :: !Limits
  , ssTheirAfter  :: !Limits
  , ssBreaches    :: ![String]
  , ssMisuse      :: ![Output]
  , ssPrefixes    :: [Outcome]        -- ^ ours on the packet cut after each frame (lazy: for the matchers)
  , ssSent        :: !([(Word64, [Frame])], [(Word64, [Frame])])  -- ^ the packets each sent in the step
  , ssLost        :: !(Maybe (Word64, [Frame]), Maybe (Word64, [Frame]))  -- ^ the packet of each an 'AckAllBut' lost
  , ssAckHeld     :: Set.Set Word64   -- ^ the named streams ours held after the packet's ACK, before its
                                      --   other frames (lazy: for the matchers; the ACK can free a stream)
  , ssPrefixHeld  :: [Set.Set Word64] -- ^ the named streams ours held after each frame, as 'ssPrefixes'
                                      --   (lazy: ours frees a peer's unidirectional stream mid-packet, R9)
  } deriving (Show)

clientBidi, clientUni :: Word64 -> Word64
clientBidi i = 4 * i
clientUni i = 4 * i + 2

kindOf :: Kind -> Word64 -> Word64
kindOf k = if k == Bidi then clientBidi else clientUni

peerStream, bidiStream :: Word64 -> Bool
peerStream sid = sid .&. 1 == 0
bidiStream sid = sid .&. 2 == 0

byKind :: Kind -> (a, a) -> a
byKind k (b, u) = if k == Bidi then b else u

------------------------------------------------------------------------
-- Running both

-- | Both servers through the scenario.
runStreams :: Scenario -> IO [StepS]
runStreams sc = do
  let limits = [pMaxData ps, w, w, w, pStreamsBidi ps, pStreamsUni ps]
      consume = scClass sc == Consumption
  h <- withArray limits $ \lp -> c_new_streams t0ns maxBound 30000 lp (if consume then 1 else 0) (if scReset sc then 1 else 0) (fromIntegral (scReply sc))
  let tp p = p { tpInitialMaxData = pMaxData ps, tpInitialMaxStreamDataBidiLocal = w, tpInitialMaxStreamDataBidiRemote = w
               , tpInitialMaxStreamDataUni = w, tpInitialMaxStreamsBidi = pStreamsBidi ps, tpInitialMaxStreamsUni = pStreamsUni ps }
      (c0, sent0) = ourPackets <$> ourServerWith tp
  -- c_new_streams refuses a reply past its buffer
  when (h == nullPtr) (fail "no ngtcp2 server for the scenario")
  theirs0 <- either (\e -> fail ("ngtcp2's first write: " ++ show e)) pure =<< writeTheirs h t0ns
  theirSent0 <- zip (map fst theirs0) <$> theirFrames h (length theirs0)
  let noneSent = Sent M.empty Set.empty Set.empty
      ours0 = Limits M.empty (pMaxData ps) (pStreamsBidi ps, pStreamsUni ps)
      run0 = Run c0 t0ns 0 M.empty (M.empty, 0, (0, 0)) (sentMore sent0 noneSent) (sentMore theirSent0 noneSent)
                 ours0 (App M.empty Set.empty Set.empty Set.empty Set.empty M.empty M.empty)
  r <- go h run0 (scEvents sc) []
  c_free h
  pure r
  where
    ps = scParams sc
    w = pWindow ps
    go _ _ [] acc = pure (reverse acc)
    go h rBefore (e : es) acc = do
      let lost = case e of
            AckAllBut l _ -> (losing l (rOursSent rBefore), losing l (rTheirsSent rBefore))
            _ -> (Nothing, Nothing)
          lose p s = s { sLost = maybe id (Set.insert . fst) p (sLost s) }
          acks = case e of
            Send a _ -> a
            AckAllBut _ _ -> True
            Wait _ -> False
          acked p s = if acks then allAcked (lose p s) else s
          r = rBefore { rOursSent = acked (fst lost) (rOursSent rBefore), rTheirsSent = acked (snd lost) (rTheirsSent rBefore) }
          (ackO, ackT) = if acks then (ackSent (rOursSent r), ackSent (rTheirsSent r)) else ([], [])
      theirBefore <- theirLimits h ps (M.keys (rStreams r))
      let pn = rNext r
          -- ours after the packet's ACK alone, before its other frames:
          -- the ACK can free a stream (Fable's review of the audit's
          -- fixes, L2)
          (_, cAck, _) = if null ackO then (Nothing, rConn r, []) else ourRead (rNow r) (rConn r) pn 0 False ackO
          (frames, afters) = case e of
            Send _ fevs -> resolve ps r cAck theirBefore fevs
            AckAllBut _ fevs -> resolve ps r cAck theirBefore fevs
            Wait _ -> ([], [])
          -- a peer's unidirectional stream that ended in the packet is
          -- freed there by both (R9): it stands as it did then, and later
          -- frames on it move nothing (a survey found it). The prefixes
          -- are read only where two frames name such a stream.
          r1 = foldl' stand (if null afters then r else last afters) twice
          twice = [ sid | sid <- M.keys (M.fromListWith (+) [ (sid, 1 :: Int) | sid <- mapMaybe named' frames ])
                        , length (filter ((== Just sid) . named') frames) > 1 ]
          stand r' sid = case [ a | (k, (a, (_, held))) <- zip [1 ..] (zip afters prefixes)
                                  , any ((== Just sid) . named') (take k frames), not (Set.member sid held) ] of
            a : _ | Just s <- M.lookup sid (rStreams a) -> r' { rStreams = M.insert sid s (rStreams r') }
            _ -> r'
          named' f = case f of
            Stream sid _ _ _ | peerStream sid, not (bidiStream sid) -> Just sid
            ResetStream sid _ _ | peerStream sid, not (bidiStream sid) -> Just sid
            _ -> Nothing
          prefixes = [ let (tried, ck, o) = ourRead (rNow r) (rConn r) pn 0 False (ackO ++ take k frames)
                       in (outcome tried o, Set.fromList [ sid | sid <- M.keys (rStreams (last afters)), not (null (connMentions sid ck)) ])
                     | k <- [1 .. length frames] ]
      let now = case e of
            Wait ms -> rNow r1 + ms * 1000000
            _ -> rNow r1
          t = Time now
      -- ours: the packet (or the timer), then the application's inputs
      let (oursOut, c1, outs) = case e of
            Wait _ -> let (c', o) = feed t Timeout (rConn r1) in (outcome (Just 0) o, c', o)
            _ -> let (tried, c', o) = ourRead now (rConn r1) pn 0 False (ackO ++ frames) in (outcome tried o, c', o)
          (c2, app0, appOuts) = application sc t c1 (rApp r1) outs
          -- a reset told ends the stream at the final size the peer
          -- sent in this packet
          app' = app0 { aEndedAt = foldr (\sid -> M.insertWith (\_ old -> old) sid (finalOf (M.lookup sid (rStreams r1)))) (aEndedAt app0)
                                         (Set.toList (aResetIn app0)) }
          finalOf = maybe 0 (\x -> fromMaybe (psHighest x) (psFinal x))
          misuse = [ o | o <- appOuts, isMisuse o ]
          ourAfter = foldl' noteSent (rOurs r1) (ourFrames (outs ++ appOuts))
      -- ngtcp2's: the packet (or its timers), then what it sends
      theirRead' <- case e of
        Wait _ -> pure (Nothing, Taken)
        _ -> theirRead h now pn 0 False (ackT ++ frames)
      wr <- writeTheirs h now
      let theirOut = case wr of
            Left code | not (isClose (snd theirRead')) -> Closes code Nothing
            _ -> snd theirRead'
          theirPns = either (const []) (map fst) wr
          ourSent = ourPackets (outs ++ appOuts)
      theirSent <- zip theirPns <$> theirFrames h (length theirPns)
      theirAfter <- theirLimits h ps (M.keys (rStreams r1))
      let named = M.keys (rStreams r1)
      theirHeld <- Set.fromList <$> fmap concat (forM named (\sid -> (\x -> [ sid | x /= 0 ]) <$> c_held h (fromIntegral sid)))
      let oursHeld = Set.fromList [ sid | sid <- named, not (null (connMentions sid c2)) ]
          r2 = r1 { rConn = c2, rNow = now, rNext = case e of { Wait _ -> pn; _ -> pn + 1 }
                  , rOursSent = sentMore ourSent (rOursSent r1)
                  , rTheirsSent = sentMore theirSent (rTheirsSent r1)
                  , rOurs = ourAfter, rApp = app' }
          st = StepS e frames oursOut theirOut (rOurs r) theirBefore (rStreams r)
                     (lStreams ourAfter, lStreams theirAfter) (oursHeld, theirHeld) ourAfter theirAfter
                     (breaches sc c2 app' r1 ourAfter) misuse
                     (map fst prefixes) (ourSent, theirSent) lost
                     (Set.fromList [ sid | sid <- M.keys (rStreams r), not (null (connMentions sid cAck)) ])
                     (map snd prefixes)
          stop = codeOf oursOut /= codeOf theirOut || isClose oursOut || isClose theirOut
                 || lStreams ourAfter /= lStreams theirAfter || oursHeld /= theirHeld
                 || not (null (ssBreaches st)) || not (null misuse)
      if stop then pure (reverse (st : acc)) else go h r2 es (st : acc)
    isMisuse o = case o of
      ProtocolMisuse _ -> True
      SealClose _ -> True
      _ -> False

isClose :: Outcome -> Bool
isClose o = case o of
  Closes _ _ -> True
  _ -> False

-- | An outcome as compared: a close by its code alone.
codeOf :: Outcome -> Outcome
codeOf o = case o of
  Closes c _ -> Closes c Nothing
  _ -> o

-- | ngtcp2's sent limits: for each stream given, its limit if it holds
-- the stream (else the initial window).
theirLimits :: Ptr Hdqc -> Params -> [Word64] -> IO Limits
theirLimits h ps sids = do
  ls <- forM sids $ \sid -> (\v -> (sid, if v == maxBound then pWindow ps else v)) <$> c_stream_limit h (fromIntegral sid)
  Limits (M.fromList ls) <$> c_conn_limit h <*> ((,) <$> c_max_streams h 0 <*> c_max_streams h 1)

-- | A stream's limit as a server sent it.
streamLimit :: Params -> Limits -> Word64 -> Word64
streamLimit ps l sid = M.findWithDefault (pWindow ps) sid (lStream l)

-- | Our 1-RTT frames in the outputs.
ourFrames :: [Output] -> [Frame]
ourFrames = concatMap snd . ourPackets

-- | Our 1-RTT packets in the outputs: numbers and frames.
ourPackets :: [Output] -> [(Word64, [Frame])]
ourPackets outs = [ (outNumber p, fs) | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps, B.head (outHeader p) .&. 0x80 == 0
                                      , let fs = either (\e -> error ("our frames: " ++ show e)) id (decodeFrames OneRtt (outPayload p)) ]

-- | The frames of ngtcp2's last packets, of its last 'writeTheirs'.
theirFrames :: Ptr Hdqc -> Int -> IO [[Frame]]
theirFrames h n = mapM (either (\e -> fail ("ngtcp2's frames: " ++ show e)) pure . decodeFrames OneRtt) =<< theirPayloads h n

noteSent :: Limits -> Frame -> Limits
noteSent l f = case f of
  MaxStreamData sid v -> l { lStream = M.insertWith max sid v (lStream l) }
  MaxData v -> l { lConn = max v (lConn l) }
  MaxStreams Bidirectional v -> l { lStreams = (max v (fst (lStreams l)), snd (lStreams l)) }
  MaxStreams Unidirectional v -> l { lStreams = (fst (lStreams l), max v (snd (lStreams l))) }
  _ -> l

------------------------------------------------------------------------
-- Resolving the peer's frames

-- | The frames, and the run after each.
resolve :: Params -> Run -> Conn -> Limits -> [FrameEv] -> ([Frame], [Run])
resolve ps r0 cAck theirs fevs = unzip (go r0 fevs)
  where
    go _ [] = []
    go r (f : fs) = let (fr, r') = one r f in (fr, r') : go r' fs
    ours = rOurs r0
    lower sid = min (streamLimit ps ours sid) (streamLimit ps theirs sid)
    higher sid = max (streamLimit ps ours sid) (streamLimit ps theirs sid)
    named r = rStreams r
    nextIndex r k = case [ sid `div` 4 | sid <- M.keys (named r), peerStream sid, bidiStream sid == (k == Bidi) ] of
      [] -> 0
      is -> maximum is + 1
    -- held by ours after the packet's ACK
    oursHolds sid = not (null (connMentions sid cAck))
    -- named before the packet and freed by ours: both ignore its frames
    ignored sid = M.member sid (rStreams r0) && not (oursHolds sid)
    openStreams r = [ sid | (sid, s) <- M.toList (named r), peerStream sid, psFinal s == Nothing, not (psReset s), oursHolds sid ]
    within r k = nextIndex r k < min (byKind k (lStreams ours)) (byKind k (lStreams theirs))
    living r bidiOnly i = case [ sid | sid <- openStreams r, not bidiOnly || bidiStream sid ] of
      open@(_ : _) -> Just (open !! (i `mod` length open))
      [] | within r Bidi -> Just (clientBidi (nextIndex r Bidi))
         | not bidiOnly, within r Uni -> Just (clientUni (nextIndex r Uni))
         | otherwise -> Nothing
    pick r t = case t of
      Living b i -> fromMaybe (clientBidi (nextIndex r Bidi)) (living r b i)
      Next k -> kindOf k (nextIndex r k)
      NextWithin k
        | nextIndex r k < min (byKind k (lStreams ours)) (byKind k (lStreams theirs)) -> kindOf k (nextIndex r k)
        | otherwise -> fromMaybe (clientBidi (nextIndex r Bidi)) (living r False 0)
      Skip k -> kindOf k (nextIndex r k + 2)
      Open i -> case openStreams r of
        [] -> clientBidi (nextIndex r Bidi)
        open -> open !! (i `mod` length open)
      Freed i -> case [ sid | sid <- M.keys (named r), peerStream sid, not (oursHolds sid) ] of
        [] -> clientBidi (nextIndex r Bidi)
        freed -> freed !! (i `mod` length freed)
      EndedStream i -> case [ sid | (sid, s) <- M.toList (named r), peerStream sid, isJust (psFinal s), oursHolds sid ] of
        [] -> pick r (Open i)
        ended -> ended !! (i `mod` length ended)
      PastCount k -> kindOf k (max (byKind k (lStreams ours)) (byKind k (lStreams theirs)))
      ServerBidi -> 1
      ServerUni -> 3
    ps0 = PS 0 Nothing False
    stream r sid = M.findWithDefault ps0 sid (named r)
    touch r sid g = r { rStreams = M.insert sid (g (stream r sid)) (named r) }
    -- a 'Living' target with no stream to name: a frame that changes nothing
    one r f | Just t <- targetOf f, nothingToName r t =
      let (_, md, _) = rPeerRaised r in (MaxData md, r)
    one r f = case f of
      Data t Within n fin ->
        let sid = pick r t
            s = stream r sid
            used = sum (map psHighest (M.elems (named r)))
            connLow = min (lConn ours) (lConn theirs)
            room = min (lower sid - min (lower sid) (psHighest s)) (connLow - min connLow used)
            len = min (fromIntegral n) room
        in if len == 0
             then if lower sid <= psHighest s then (StreamDataBlocked sid (lower sid), touch r sid id)
                  else (DataBlocked connLow, r)
             else one r (Data t Contig (fromIntegral len) fin)
      Data t o n fin ->
        let sid = pick r t
            s = stream r sid
            len = fromIntegral n :: Word64
            lo = lower sid
            hi = higher sid
            (off, end) = case o of
              Contig -> (psHighest s, psHighest s + len)
              Inside k | lo >= len -> let o' = fromIntegral k `mod` (lo - len + 1) in (o', o' + len)
                       | otherwise -> (psHighest s, psHighest s + len)
              AtLower -> if lo >= len then (lo - len, lo) else (0, max 1 lo)
              Between | lo < hi -> let e' = lo + 1 in (e' - min len e', e')
                      | otherwise -> (hi + 1 - min len (hi + 1), hi + 1)
              PastBoth -> (hi + 1 - min len (hi + 1), hi + 1)
              ConnBetween ->
                let used = sum (map psHighest (M.elems (named r)))
                    target = min (lConn ours) (lConn theirs) + 1
                    extra = target - min target used
                in if extra >= 1 && psHighest s + extra <= lo then (psHighest s, psHighest s + extra)
                   else (psHighest s, psHighest s + len)
            end' = case (fin, psFinal s) of
              (FinChange, Just f') | f' == end -> end + 1
              _ -> end
            withFin = fin /= NoFin
        in ( Stream sid off (B.replicate (fromIntegral (end' - off)) 0x61) withFin
           -- the first final size stands: a later one is an error, or
           -- (on a freed stream) ignored; and on a stream ours had freed
           -- before the packet, both ignore the frame, so it moves
           -- nothing (Fable's review of the fixes, H1)
           , if ignored sid then r
             else touch r sid (\x -> x { psHighest = max (psHighest x) end', psFinal = if withFin then Just (fromMaybe end' (psFinal x)) else psFinal x }) )
      Reset t p code ->
        let sid = pick r t
            s = stream r sid
            sent = fromMaybe (psHighest s) (psFinal s)
            final = case p of
              FinalEqual -> sent
              FinalBelow -> if sent > 0 then sent - 1 else 0
              FinalAbove -> sent + 7
              FinalPastWindow -> higher sid + 1
        -- the final size counts toward the connection (Section 4.5), so
        -- the stream's largest is at least it
        in ( ResetStream sid code final
           , if ignored sid then r
             else touch r sid (\x -> x { psReset = True, psFinal = Just (fromMaybe final (psFinal x)), psHighest = max (psHighest x) final }) )
      Stop t code -> let sid = pick r t in (StopSending sid code, touch r sid id)
      RaiseStreamData t up ->
        let sid = pick r t
            (sd, md, ms) = rPeerRaised r
            v = M.findWithDefault 0 sid sd + (if up then 1024 else 0)
        in (MaxStreamData sid v, (touch r sid id) { rPeerRaised = (M.insert sid v sd, md, ms) })
      RaiseData up ->
        let (sd, md, ms) = rPeerRaised r
            v = md + (if up then 1024 else 0)
        in (MaxData v, r { rPeerRaised = (sd, v, ms) })
      RaiseStreams k up ->
        let (sd, md, ms) = rPeerRaised r
            v = byKind k ms + (if up then 1 else 0)
            ms' = if k == Bidi then (v, snd ms) else (fst ms, v)
        in (MaxStreams (if k == Bidi then Bidirectional else Unidirectional) v, r { rPeerRaised = (sd, md, ms') })
      DataBlockedEv b -> (DataBlocked (blockedAt b (lConn ours) (lConn theirs)), r)
      StreamDataBlockedEv t b ->
        let sid = pick r t
        in (StreamDataBlocked sid (blockedAt b (streamLimit ps ours sid) (streamLimit ps theirs sid)), touch r sid id)
      StreamsBlockedEv k b ->
        ( StreamsBlocked (if k == Bidi then Bidirectional else Unidirectional)
            (blockedAt b (byKind k (lStreams ours)) (byKind k (lStreams theirs))), r )
      RefusedEv StreamPastMax ->
        let sid = clientBidi (nextIndex r Bidi)
        in (Stream sid (2 ^ (62 :: Int) - 1) "a" False, touch r sid id)
      RefusedEv MaxStreamsPastMax -> (MaxStreams Bidirectional (2 ^ (60 :: Int) + 1), r)
    nothingToName r t = case t of
      Living b i -> living r b i == Nothing
      NextWithin k -> not (within r k) && living r False 0 == Nothing
      _ -> False
    targetOf f = case f of
      Data t _ _ _ -> Just t
      Reset t _ _ -> Just t
      Stop t _ -> Just t
      RaiseStreamData t _ -> Just t
      StreamDataBlockedEv t _ -> Just t
      _ -> Nothing
    blockedAt b o t = case b of
      AtOurs -> o
      AtTheirs -> t
      Below -> let m = min o t in if m > 0 then m - 1 else 0
      Above -> max o t + 1

------------------------------------------------------------------------
-- Our application

-- | The application's answers to the outputs, fed at once, and its
-- answers to theirs (the table at the top).
application :: Scenario -> Time -> Conn -> App -> [Output] -> (Conn, App, [Output])
application sc t c0 a0 outs0 = go c0 a0 outs0 []
  where
    consume = scClass sc == Consumption
    go c a [] acc = (c, a, acc)
    go c a (o : os) acc =
      let (a', ins) = answer a o
          (c', new) = foldl' (\(cn, ns) i -> let (cn', n) = feed t i cn in (cn', ns ++ n)) (c, []) ins
          (c'', a'', more) = go c' a' new []
      in go c'' a'' os (acc ++ new ++ more)
    answer a o = case o of
      StreamData (StreamId sid) d fin ->
        let n = fromIntegral (B.length d)
            consumed = [ StreamConsumed (StreamId sid) (B.length d) | consume, n > 0 ]
            delivered = M.findWithDefault 0 sid (aDelivered a) + n
            a' = a { aDelivered = M.insert sid delivered (aDelivered a) }
            a0 = if fin then a' { aFinIn = Set.insert sid (aFinIn a'), aEndedAt = M.insertWith (\_ old -> old) sid delivered (aEndedAt a') } else a'
            a1 = if consume then a0 { aConsumed = M.insertWith (+) sid n (aConsumed a0) } else a0
            (a2, ends) = if fin && peerStream sid && bidiStream sid then endAndRelease a1 sid else (a1, [])
        in (a2, consumed ++ ends)
      StreamResetByPeer (StreamId sid) _
        | peerStream sid && bidiStream sid -> endAndRelease a' sid
        | otherwise -> (a', [])
        where a' = a { aResetIn = Set.insert sid (aResetIn a) }
      StreamStopSending (StreamId sid) _ -> (a { aEnded = Set.insert sid (aEnded a) }, [])
      _ -> (a, [])
    endAndRelease a sid =
      let end = [ if scReset sc then StreamReset (StreamId sid) 0 else StreamSend (StreamId sid) [ B.replicate (scReply sc) 0x62 | scReply sc > 0 ] True
                | not (Set.member sid (aEnded a)) ]
          release = [ StreamRelease (StreamId sid) | not (Set.member sid (aReleased a)) ]
      in (a { aEnded = Set.insert sid (aEnded a), aReleased = Set.insert sid (aReleased a) }, end ++ release)

-- | Our credit rule, from what we sent (Fable's review of the plan,
-- M3): while a stream's final size is unknown and it is not released,
-- the limit we sent is more than half a window past what was consumed;
-- the MAX_DATA we sent, more than half the connection's window past what
-- was credited.
breaches :: Scenario -> Conn -> App -> Run -> Limits -> [String]
breaches sc c a r ours =
  [ "stream " ++ show sid ++ ": consumed " ++ show consumed ++ ", our limit " ++ show limit
  | (sid, s) <- M.toList (rStreams r), peerStream sid, psFinal s == Nothing, not (psReset s)
  , not (Set.member sid (aReleased a)), not (null (connMentions sid c))
  , let consumed = M.findWithDefault 0 sid (aConsumed a)
        limit = streamLimit ps ours sid
  , consumed + w >= limit + w `div` 2 ]
  ++ [ "the connection: credited " ++ show credited ++ ", our MAX_DATA " ++ show (lConn ours)
     | credited + pMaxData ps >= lConn ours + pMaxData ps `div` 2 ]
  -- the credit given back, against the application's model: a stream
  -- reset or ended (its fin delivered) gives back all of it, up to its
  -- final size; any other, what was consumed
  ++ [ "the credit given back: ours " ++ show credited ++ ", the application's model " ++ show expected
     | credited /= expected ]
  where
    expected = sum [ M.findWithDefault (M.findWithDefault 0 sid (aConsumed a)) sid (aEndedAt a)
                   | sid <- Set.toList (Set.union (M.keysSet (aEndedAt a)) (M.keysSet (aConsumed a))) ]
    ps = scParams sc
    w = pWindow ps
    (_, _, credited) = connCredit c

------------------------------------------------------------------------
-- The verdict

data StreamVerdict = StreamAgree | StreamKnown String | StreamUnexplained String
  deriving (Eq, Show, Read)

-- | The first disagreement of a scenario, if any, named.
compareStreams :: Scenario -> [StepS] -> StreamVerdict
compareStreams sc steps = case [ s | s <- steps, differs s ] of
  [] -> StreamAgree
  s : _
    | not (null (ssMisuse s)) -> StreamUnexplained ("our application misused the connection: " ++ show (ssMisuse s))
    | not (null (ssBreaches s)) -> StreamUnexplained ("our credit rule: " ++ unwords (ssBreaches s))
    | codeOf (ssOurs s) /= codeOf (ssTheirs s) ->
        maybe (StreamUnexplained (describe s)) StreamKnown (knownStream sc (takeWhile (not . differs) steps) s)
    | fst (ssCounts s) /= snd (ssCounts s) -> StreamUnexplained ("MAX_STREAMS sent (ours, ngtcp2's): " ++ show (ssCounts s) ++ " after " ++ describe s)
    | otherwise -> StreamUnexplained ("named streams held (ours, ngtcp2's): " ++ show (ssHeld s) ++ " after " ++ describe s)
  where
    -- after a close, what each holds and has sent is not compared
    differs s = codeOf (ssOurs s) /= codeOf (ssTheirs s) || not (null (ssMisuse s))
                || not (closed s) && (fst (ssCounts s) /= snd (ssCounts s) || fst (ssHeld s) /= snd (ssHeld s)
                                      || not (null (ssBreaches s)))
    closed s = isClose (ssOurs s) || isClose (ssTheirs s)

describe :: StepS -> String
describe s = show (ssFrames s) ++ ": ours " ++ show (ssOurs s) ++ ", ngtcp2's " ++ show (ssTheirs s)

-- | The known differences (docs/quic-design.md, part 3d-ii), each from
-- ngtcp2 1.23.0's source (lib/ngtcp2_conn.c), narrowed to what it names.
knownStream :: Scenario -> [StepS] -> StepS -> Maybe String
knownStream sc before s = case (codeOf (ssOurs s), codeOf (ssTheirs s)) of
  (Closes 0x05 _, Closes 0x0a _)
    | any (\f -> case f of { ResetStream sid _ _ -> sid .&. 3 == 3; _ -> False }) frames ->
        Just "1: RESET_STREAM on the server's own unidirectional stream: we STREAM_STATE_ERROR (Section 19.4), ngtcp2 PROTOCOL_VIOLATION"
  -- alone in its packet: past 2^62 - 1, ngtcp2 checks the stream's
  -- kind, count and window first (lib/ngtcp2_conn.c 7407-7431); a
  -- MAX_STREAMS past 2^60 both refuse alike (Fable's audit of part 3d, M3)
  (Closes 0x07 _, Closes t _)
    -- (0x05, a local stream's, is ngtcp2's exit too; the generator
    -- names only the peer's next bidirectional stream)
    | [f] <- frames, refused f, t `elem` [0x03, 0x04] ->
        Just "2: a frame our decoder refuses: we FRAME_ENCODING_ERROR for the packet, ngtcp2 what its per-frame checks find"
  (_, Closes 0x07 _)
    | culprit (\_ f -> case f of { StreamsBlocked k v -> v > countOf k theirs; _ -> False }) ->
        Just "3: STREAMS_BLOCKED above the limit sent: ngtcp2 FRAME_ENCODING_ERROR, we ignore it (R5)"
  (_, Closes 0x03 _)
    | culprit (\_ f -> case f of { DataBlocked v -> v > lConn theirs; _ -> False }) ->
        Just "7: DATA_BLOCKED above ngtcp2's sent limit: ngtcp2 FLOW_CONTROL_ERROR, we ignore it (R5; Section 19.12 asks nothing of the receiver)"
  (_, Closes 0x06 _)
    -- a fin or reset below ngtcp2's charge but not below what arrived,
    -- which ours must reject itself (Fable's review of the fixes, M1)
    | culprit (\i f -> case f of
                         Stream sid off d True -> let e = off + fromIntegral (B.length d)
                                                  in live sid && e < charged i sid && e >= arrived i sid
                         ResetStream sid _ final -> live sid && final < charged i sid && final >= arrived i sid
                         _ -> False)
      || culprit (\i f -> case f of { StreamDataBlocked sid v -> maybe False (v >) (finalAt i sid); _ -> False }) ->
        Just "4: STREAM_DATA_BLOCKED's offset: ngtcp2 holds it to the stream's final size (an earlier one charged, or this one past it); we ignore it (R5)"
  (_, Closes 0x03 _)
    | culprit (\_ f -> case f of { StreamDataBlocked sid v -> v > streamLimit ps theirs sid; _ -> False })
      || culprit overcharged || overchargedAtOdds ->
        Just "4: STREAM_DATA_BLOCKED's offset: ngtcp2 charged it to flow control, past its limit; we ignore it (R5)"
  -- (5, a STREAM frame past a final size and a window, is retired: ours
  -- checks the windows first too, R6; Fable's audit of part 3d, L1)
  (Closes 0x03 _, Closes 0x06 _)
    | or [ live sid && maybe False (/= final) (finalAt i sid) && pastAt ours i
           && prefix i == [Closes 0x03 Nothing] && (i == 0 || prefix (i - 1) == [Taken])
         | (i, ResetStream sid _ final) <- zip [0 :: Int ..] frames ] ->
        Just "8: a RESET_STREAM at another final size and past a window: we FLOW_CONTROL_ERROR (the windows first, R6), ngtcp2 FINAL_SIZE_ERROR (for RESET_STREAM it checks the final size first, lib/ngtcp2_conn.c 7784-7790, though the windows first for STREAM)"
  -- ngtcp2 frees a stream mid-packet once both its parts are done and
  -- ignores later frames on it; ours holds it until the application
  -- releases it, and holds a frame at odds with its final size to 4.5's
  -- "even after a stream is closed" (FLOW_CONTROL_ERROR if it is past a
  -- window as well, R6). ngtcp2 takes the frame, or closes at a later
  -- one it could reject. Ours closes at the frame, having taken every
  -- one before it, none of them past ngtcp2's limits, with the code its
  -- own windows call for (found by the final-size scenarios of Fable's
  -- audit of part 3d, M2; held to the windows and to a later frame by
  -- Fable's review of the audit's fixes, M1)
  (Closes c _, t)
    | or [ live sid && not (Set.member sid (snd (ssHeld s)))
           && c == (if pastAt ours i then 0x03 else 0x06)
           && prefix i == [Closes c Nothing] && (i == 0 || (prefix (i - 1) == [Taken] && not (pastAt theirs (i - 1))))
           && (t == Taken || any theirsCould [i + 1 .. length frames - 1])
         | (i, f) <- zip [0 :: Int ..] frames, Just sid <- [atOdds i f] ] ->
        Just "9: a frame at odds with a final size on a stream ngtcp2 freed earlier in the packet: ngtcp2 ignores it; we still hold the stream and close (Section 4.5, \"even after a stream is closed\")"
  (o, t)
    | between o t -> Just "6: a frame between the two sent windows: the server with the lower one closes FLOW_CONTROL_ERROR"
  _ -> Nothing
  where
    frames = ssFrames s
    ps = scParams sc
    ours = ssOurBefore s
    theirs = ssTheirBefore s
    peerOf sid = M.findWithDefault (PS 0 Nothing False) sid (ssPeerBefore s)
    countOf k l = if k == Bidirectional then fst (lStreams l) else snd (lStreams l)
    upTo k = take (k + 1) frames
    prefix k = map codeOf (take 1 (drop k (ssPrefixes s)))
    -- the first frame ngtcp2 rejects is one of these: ours took the
    -- packet up to it, and nothing before it was past ngtcp2's limits
    -- (ngtcp2 stops at it; ours may close at a later frame of the same
    -- packet). Fable's review of the build, M3.
    culprit p = case [ i | (i, f) <- zip [0 :: Int ..] frames, p i f ] of
      i : _ -> prefix i == [Taken] && (i == 0 || not (pastAt theirs (i - 1)))
               && (codeOf (ssOurs s) /= Taken || not (any mustReject [i + 1 .. length frames - 1]))
      [] -> False
    -- the connection's sum is past ngtcp2's limit by its charges alone
    overcharged i f = isJust (streamOf f) && chargedTotal i > lConn theirs && not (connPastIn theirs (upTo i))
    -- at a frame ours closes at too, for its final size (a survey found it)
    overchargedAtOdds = case [ (i, f) | (i, f) <- zip [0 :: Int ..] frames, overcharged i f ] of
      (i, f) : _ -> isJust (atOdds i f) && prefix i == [Closes 0x06 Nothing]
                    && (i == 0 || prefix (i - 1) == [Taken] && not (pastAt theirs (i - 1)))
      [] -> False
    -- the stream of a frame at odds with the final size known before the
    -- packet's ith frame: data past it, a fin at another size, a
    -- RESET_STREAM at another
    atOdds i f = case f of
      Stream sid off d fin ->
        let e = off + fromIntegral (B.length d)
        in if maybe False (\fv -> e > fv || (fin && e /= fv)) (finalAt i sid) then Just sid else Nothing
      ResetStream sid _ final -> if maybe False (/= final) (finalAt i sid) then Just sid else Nothing
      _ -> Nothing
    -- a frame ours must reject: past our limits, or at odds with a final
    -- size known (Fable's review of the fixes, M2), on a stream ours has
    -- not freed earlier in the packet (a peer's unidirectional stream is
    -- freed as its receiving part ends, R9; Fable's review of the audit's
    -- fixes, M2)
    -- (nor does what ours ignores count toward a window: a survey found it)
    mustReject k = streamPastIn ours (heeded k) || connPastIn ours (heeded k) || case frames !! k of
      Stream sid off d fin | live sid, not (oursFreed k sid), Just fv <- finalAt k sid ->
        let e = off + fromIntegral (B.length d) in e > fv || (fin && e /= fv)
      ResetStream sid _ final | live sid, not (oursFreed k sid), Just fv <- finalAt k sid -> final /= fv
      _ -> False
    heeded k = [ f | (i, f) <- zip [0 ..] (upTo k), maybe True (not . oursFreed i) (streamOf f) ]
    -- ours held the stream after the ACK or opened it earlier in the
    -- packet, and no longer holds it before the packet's kth frame
    oursFreed k sid =
      (Set.member sid (ssAckHeld s) || any ((== Just sid) . streamOf) (take k frames))
      && not (Set.member sid (if k == 0 then ssAckHeld s else ssPrefixHeld s !! (k - 1)))
    -- a frame ngtcp2 could close on: past its limits, at odds with a
    -- final size, naming a peer's stream past the count it sent or a
    -- stream of the server's (none is opened in these scenarios), or the
    -- sending part of one where it has none, or a
    -- BLOCKED frame above what it sent or a final size
    theirsCould k = pastAt theirs k || isJust (atOdds k (frames !! k)) || pastCount (frames !! k) || serverStream (frames !! k) || case frames !! k of
      StreamDataBlocked sid v -> v > streamLimit ps theirs sid || maybe False (v >) (finalAt k sid)
      DataBlocked v -> v > lConn theirs
      StreamsBlocked k' v -> v > countOf k' theirs
      _ -> False
    serverStream f = case f of
      Stream sid _ _ _ -> not (peerStream sid)
      ResetStream sid _ _ -> not (peerStream sid)
      StopSending sid _ -> not (peerStream sid && bidiStream sid)
      MaxStreamData sid _ -> not (peerStream sid && bidiStream sid)
      StreamDataBlocked sid _ -> not (peerStream sid)
      _ -> False
    pastCount f = case named f of
      Just sid -> peerStream sid && sid `div` 4 >= countOf (if bidiStream sid then Bidirectional else Unidirectional) theirs
      Nothing -> False
    refused f = case f of
      Stream _ off d _ -> off + fromIntegral (B.length d) > 2 ^ (62 :: Int) - 1
      MaxStreams _ v -> v > 2 ^ (60 :: Int)
      _ -> False
    named f = case f of
      StopSending sid _ -> Just sid
      MaxStreamData sid _ -> Just sid
      _ -> streamOf f
    streamOf f = case f of
      Stream sid _ _ _ -> Just sid
      ResetStream sid _ _ -> Just sid
      StreamDataBlocked sid _ -> Just sid
      _ -> Nothing
    -- ngtcp2 charges a STREAM_DATA_BLOCKED's offset as the stream's
    -- largest (the 3d plan's M6): what it counts for a stream before the
    -- packet's ith frame, from the ones it accepted (in the steps before,
    -- and earlier in this packet)
    charged i sid = maximum (psHighest (peerOf sid)
                             : [ v | st <- before, StreamDataBlocked sid' v <- ssFrames st, sid' == sid ]
                            ++ [ v | StreamDataBlocked sid' v <- take i frames, sid' == sid ])
    -- the largest offset that arrived on the stream before the ith frame
    arrived i sid = maximum (psHighest (peerOf sid) : [ e | (sid', e) <- endsOf (take i frames), sid' == sid ])
    -- the connection's total at ngtcp2 with the frames up to the ith,
    -- the charges counted, the ith's own among them
    chargedTotal i =
      let es = M.fromListWith max (endsOf (upTo i))
          sids = M.keys (ssPeerBefore s) ++ M.keys es ++ [ sid | StreamDataBlocked sid _ <- upTo i ]
      in sum [ max (charged (i + 1) sid) (M.findWithDefault 0 sid es) | sid <- Set.toList (Set.fromList sids) ]
    -- the final size known for the stream before the packet's ith frame
    finalAt i sid = case psFinal (peerOf sid) of
      Just f -> Just f
      Nothing -> case [ off + fromIntegral (B.length d) | Stream sid' off d True <- take i frames, sid' == sid ]
                      ++ [ final | ResetStream sid' _ final <- take i frames, sid' == sid ] of
        f : _ -> Just f
        [] -> Nothing
    -- the frames' ends; past a server's limits for a stream, or with the
    -- connection's sum
    -- (on a stream both had freed before the packet, a frame is ignored by
    -- both, and counts toward nothing)
    endsOf fs = [ (sid, off + fromIntegral (B.length d)) | Stream sid off d _ <- fs, live sid ]
                ++ [ (sid, final) | ResetStream sid _ final <- fs, live sid ]
    live sid = not (M.member sid (ssPeerBefore s)) || Set.member sid (ssAckHeld s)
    streamPastIn l fs = any (\(sid, e) -> e > streamLimit ps l sid) (endsOf fs)
    connPastIn l fs = let es = endsOf fs
                          total = sum (map psHighest (M.elems (ssPeerBefore s)))
                                  + sum [ e - psHighest (peerOf sid) | (sid, e) <- M.toList (M.fromListWith max es), e > psHighest (peerOf sid) ]
                      in total > lConn l
    -- (but for frames on a peer's unidirectional stream that ended earlier
    -- in the packet: both free it there, and ignore them; two surveys
    -- found it)
    pastAt l k = streamPastIn l fs || connPastIn l fs
      where fs = [ f | (i, f) <- zip [0 ..] (upTo k), maybe True (\sid -> bidiStream sid || not (oursFreed i sid)) (streamOf f) ]
    -- the first frame whose end, or the connection's sum with it, is past
    -- one server's sent limit is within the other's: the one past closes
    -- there with FLOW_CONTROL_ERROR, and the other takes it (and may
    -- close at a later frame of the packet for another reason). Ours is
    -- read frame by frame from 'ssPrefixes'; ngtcp2's close is taken to be
    -- at that frame, as it checks the frames in order. At a stream only
    -- in the consumption class: without it, neither stream window moves.
    between o t =
      let stream = scClass sc == Consumption
          firstPast l = take 1 [ k | k <- [0 .. length frames - 1], pastAt l k ]
          ok l k = not (pastAt (other l) k) && (stream || not (streamPastIn l (upTo k)))
          other l = if l == ours then theirs else ours
          flowClose = Closes 0x03 Nothing
      in case (codeOf o, codeOf t) of
           (Closes 0x03 _, t') | t' /= flowClose ->
             or [ ok ours k && prefix k == [flowClose] && (k == 0 || prefix (k - 1) == [Taken]) | k <- firstPast ours ]
           -- ours takes the frame, or closes FINAL_SIZE_ERROR at it, being
           -- within its own window but at odds with a final size (R6)
           (o', Closes 0x03 _) | o' /= flowClose ->
             or [ ok theirs k && (prefix k == [Taken]
                                  || (o' == Closes 0x06 Nothing && prefix k == [Closes 0x06 Nothing]
                                      && isJust (atOdds k (frames !! k)) && (k == 0 || prefix (k - 1) == [Taken])))
                | k <- firstPast theirs ]
           _ -> False

------------------------------------------------------------------------
-- Coverage

-- | What a scenario exercised, for 'cover' and the survey.
exercised :: Scenario -> [StepS] -> [String]
exercised sc steps = map fst (filter snd
  [ ("taken", any (\s -> ssOurs s == Taken && ssTheirs s == Taken && not (null (ssFrames s))) steps)
  , ("both closed", any (\s -> isClose (ssOurs s) && isClose (ssTheirs s)) steps)
  , ("a stream freed by both", any (\(a, b) -> not (Set.null (fst (ssHeld a) `Set.difference` fst (ssHeld b)))) (zip steps (drop 1 steps)))
  , ("MAX_STREAMS raised", any (\s -> fst (ssCounts s) /= (pStreamsBidi ps, pStreamsUni ps)) steps)
  , ("MAX_STREAM_DATA sent by ours", any (\s -> not (M.null (lStream (ssOurAfter s)))) steps)
  , ("MAX_STREAM_DATA sent by ngtcp2", any (\s -> any (> pWindow ps) (M.elems (lStream (ssTheirAfter s)))) steps)
  , ("MAX_DATA sent by ours", any (\s -> lConn (ssOurAfter s) > pMaxData ps) steps)
  , ("MAX_DATA sent by ngtcp2", any (\s -> lConn (ssTheirAfter s) > pMaxData ps) steps)
  , ("a frame past an initial window taken by both", any pastInitial steps)
  , ("a STOP_SENDING from the peer", any (\s -> any isStop (ssFrames s)) steps)
  , ("a RESET_STREAM from the peer", any (\s -> any isReset (ssFrames s)) steps)
  , ("both closed FINAL_SIZE_ERROR", any (\s -> case (ssOurs s, ssTheirs s) of { (Closes 0x06 _, Closes 0x06 _) -> True; _ -> False }) steps)
  , ("a known difference", case compareStreams sc steps of { StreamKnown _ -> True; _ -> False })
  , ("between the two windows", case compareStreams sc steps of { StreamKnown k -> take 2 k == "6:"; _ -> False }) ])
  ++ [ "closed " ++ show c | Closes c _ <- [ ssOurs s | s <- steps ] ]
  where
    ps = scParams sc
    pastInitial s = ssOurs s == Taken && ssTheirs s == Taken
                    && any (\f -> case f of { Stream _ off d _ -> off + fromIntegral (B.length d) > pWindow ps; _ -> False }) (ssFrames s)
    isStop f = case f of { StopSending {} -> True; _ -> False }
    isReset f = case f of { ResetStream {} -> True; _ -> False }
