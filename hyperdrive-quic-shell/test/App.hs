{-# OPTIONS_GHC -Werror=incomplete-patterns #-}
-- | A test application above a connection (docs/quic-design.md, part
-- 3d): pure, fed a side's outputs, ticks and the test's commands, and
-- answering with the inputs an application would give. The two-shell
-- tests (3d-i) and the aioquic driver (3d-iii) feed it the same way.
--
-- A peer's bidirectional stream is answered by the application's
-- 'Behaviour': an echo (what arrives sent back as room allows, the fin
-- echoed, then released), a sink (consumed, an empty fin, released) or
-- a slow sink (consumed only on 'Consume', then as the sink). A peer's
-- unidirectional stream is consumed as it arrives, slowly for a slow
-- sink. Streams of ours carry what the test 'Put's; what comes back
-- is consumed and kept.
--
-- It never sends past the room the last 'StreamWritable' gave (R12):
-- after a 'StreamSend' that does not end the stream, nothing more is
-- sent on it until the answer.
module App
  ( App
  , Behaviour(..)
  , Event(..)
  , Command(..)
  , StreamLog(..)
  , newApp
  , step
  , streamLog
  , streamLogs
  , misuses
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B

import qualified Data.Map.Strict as M
import Data.Word (Word64)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.TransportParameters (Role(..))

data Behaviour = Echo | Sink | SlowSink
  deriving (Eq, Show)

data Event
  = Outputs ![Output]
  | Tick
  | Command !Command
  deriving (Show)

data Command
  = Put !StreamId !ByteString !Bool     -- ^ octets to send on a stream, and whether they end it
  | Consume !StreamId                   -- ^ a slow sink consumes all it holds of a stream
  | Reset !StreamId !Word64             -- ^ our RESET_STREAM
  | Stop !StreamId !Word64              -- ^ our STOP_SENDING
  deriving (Show)

-- | What happened on a stream, for the tests.
data StreamLog = StreamLog
  { slReceived     :: !ByteString      -- ^ every octet delivered, in order
  , slFin          :: !Bool            -- ^ the fin delivered
  , slResetByPeer  :: !(Maybe Word64)
  , slStopByPeer   :: !(Maybe Word64)
  , slAcknowledged :: !Int
  , slFinished     :: !Int             -- ^ how often told that all was acknowledged
  , slFinSent      :: !Bool
  , slResetSent    :: !Bool
  , slReleased     :: !Bool
  } deriving (Eq, Show)

data Str = Str
  { sLog        :: !StreamLog          -- ^ its 'slReceived' filled in only when read
  , sReceived   :: ![ByteString]       -- ^ every octet delivered, newest first
  , sOut        :: !ByteString         -- ^ to send, not yet given to the connection
  , sOutFin     :: !Bool               -- ^ the fin follows it
  , sWaiting    :: !Bool               -- ^ a 'StreamSend' not yet answered
  , sRoom       :: !Int                -- ^ the last answer's room
  , sHeld       :: !Int                -- ^ delivered, not consumed (a slow sink)
  , sStopSent   :: !Bool
  }

data App = App
  { aRole      :: !Role
  , aBehaviour :: !Behaviour
  , aChunk     :: !Int                 -- ^ the most one 'StreamSend' carries
  , aStreams   :: !(M.Map Word64 Str)
  , aMisuses   :: ![Misuse]
  }

-- | An application for a side's role, answering the peer's streams as
-- told, sending at most this many octets at once.
newApp :: Role -> Behaviour -> Int -> App
newApp role b chunk = App role b chunk M.empty []

emptyLog :: StreamLog
emptyLog = StreamLog B.empty False Nothing Nothing 0 0 False False False

newStr :: Int -> Str
newStr chunk = Str emptyLog [] B.empty False False chunk 0 False

streamLog :: StreamId -> App -> Maybe StreamLog
streamLog (StreamId sid) = fmap logOf . M.lookup sid . aStreams

streamLogs :: App -> M.Map Word64 StreamLog
streamLogs = M.map logOf . aStreams

logOf :: Str -> StreamLog
logOf s = (sLog s) { slReceived = B.concat (reverse (sReceived s)) }

misuses :: App -> [Misuse]
misuses = reverse . aMisuses

ours :: App -> Word64 -> Bool
ours a sid = (sid `mod` 2 == 1) == (aRole a == Server)

unidirectional :: Word64 -> Bool
unidirectional sid = sid `mod` 4 >= 2

-- | An event, and the inputs it is answered with.
step :: Event -> App -> (App, [Input])
step ev a0 =
  let (a1, direct) = case ev of
        Outputs os -> foldl' (\(a, is) o -> let (a', is') = output o a in (a', is ++ is')) (a0, []) os
        Tick -> (a0, [])
        Command c -> command c a0
      (a2, sends) = pump a1
  in (a2, direct ++ sends)

withStr :: Word64 -> (Str -> Str) -> App -> App
withStr sid f a = a { aStreams = M.alter (Just . f . maybe (newStr (aChunk a)) id) sid (aStreams a) }

logged :: (StreamLog -> StreamLog) -> Str -> Str
logged f s = s { sLog = f (sLog s) }

strOf :: Word64 -> App -> Str
strOf sid a = M.findWithDefault (newStr (aChunk a)) sid (aStreams a)

output :: Output -> App -> (App, [Input])
output o a = case o of
  StreamOpened (StreamId sid) -> (withStr sid id a, [])
  StreamData (StreamId sid) d fin ->
    let peerBidi = not (ours a sid) && not (unidirectional sid)
        slow = aBehaviour a == SlowSink && not (ours a sid)
        echo = peerBidi && aBehaviour a == Echo
        a' = withStr sid (\s -> (logged (\l -> l { slFin = slFin l || fin }) s)
                                  { sReceived = if B.null d then sReceived s else d : sReceived s
                                  , sOut = if echo then sOut s <> d else sOut s
                                  , sOutFin = sOutFin s || (echo && fin)
                                  , sHeld = sHeld s + (if slow then B.length d else 0) }) a
        consumed = [ StreamConsumed (StreamId sid) (B.length d) | not slow, not (B.null d) ]
    in (a', consumed)
  StreamResetByPeer (StreamId sid) code ->
    let a' = withStr sid (logged (\x -> x { slResetByPeer = Just code })) a
        s = strOf sid a'
        l = sLog s
        -- a peer's stream answered with our own reset, unless our part
        -- has ended already
        answer = [ StreamReset (StreamId sid) 0 | not (ours a sid), not (unidirectional sid)
                                                , not (slFinSent l), not (slResetSent l), slStopByPeer l == Nothing ]
        a'' = if null answer then a' else withStr sid (\x -> (logged (\y -> y { slResetSent = True }) x) { sOut = B.empty, sOutFin = False }) a'
    in (a'', answer)
  StreamStopSending (StreamId sid) code ->
    -- the connection resets the sending part with the code (R4)
    let a' = withStr sid (\s -> (logged (\l -> l { slStopByPeer = Just code }) s) { sOut = B.empty, sOutFin = False }) a
    in (a', [])
  StreamWritable (StreamId sid) room -> (withStr sid (\s -> s { sWaiting = False, sRoom = room }) a, [])
  StreamAcknowledged (StreamId sid) n -> (withStr sid (logged (\l -> l { slAcknowledged = slAcknowledged l + n })) a, [])
  StreamFinished (StreamId sid) -> (withStr sid (logged (\l -> l { slFinished = slFinished l + 1 })) a, [])
  ProtocolMisuse m -> (a { aMisuses = m : aMisuses a }, [])
  ProbeAcked _ -> (a, [])
  PathNew _ -> (a, [])
  PathValidated _ -> (a, [])
  PathActive _ -> (a, [])
  PathAbandoned _ -> (a, [])
  PeerStreamLimit _ _ -> (a, [])
  -- the connection's and its driver's, each named, so that a new output
  -- is not passed over here
  Transmit _ _ -> (a, [])
  Deadline _ -> (a, [])
  InitialKeys _ -> (a, [])
  TlsProvide _ _ -> (a, [])
  DeriveNextKeys _ -> (a, [])
  KeysDiscard _ -> (a, [])
  HandshakeConfirmed -> (a, [])
  Replay _ -> (a, [])
  ToEndpoint _ -> (a, [])
  Dropped _ -> (a, [])
  SealClose _ -> (a, [])
  SendClose _ -> (a, [])
  ClosingUntil _ _ -> (a, [])
  DrainingUntil _ _ -> (a, [])
  Closed _ -> (a, [])

-- | A peer's bidirectional stream released once our sending part has
-- ended, and the peer's has (or we no longer read it): only from
-- 'pump', which marks it released.
release :: Word64 -> App -> [Input]
release sid a =
  let s = strOf sid a
      l = sLog s
      sendingEnded = slFinSent l || slResetSent l || slStopByPeer l /= Nothing
      receivingDone = slFin l && sHeld s == 0 || slResetByPeer l /= Nothing || sStopSent s
  in [ StreamRelease (StreamId sid) | not (ours a sid), not (unidirectional sid), not (slReleased l), sendingEnded, receivingDone ]

command :: Command -> App -> (App, [Input])
command c a = case c of
  Put (StreamId sid) d fin -> (withStr sid (\s -> s { sOut = sOut s <> d, sOutFin = sOutFin s || fin }) a, [])
  Consume (StreamId sid) ->
    let s = strOf sid a
        a' = withStr sid (\x -> x { sHeld = 0 }) a
    in (a', [ StreamConsumed (StreamId sid) (sHeld s) | sHeld s > 0 ])
  Reset (StreamId sid) code ->
    let a' = withStr sid (\s -> (logged (\l -> l { slResetSent = True }) s) { sOut = B.empty, sOutFin = False }) a
    in (a', [StreamReset (StreamId sid) code])
  Stop (StreamId sid) code ->
    let held = sHeld (strOf sid a)
        a' = withStr sid (\s -> s { sStopSent = True, sHeld = 0 }) a
    in (a', StopSending (StreamId sid) code : [ StreamConsumed (StreamId sid) held | held > 0 ])

-- | Each stream not waiting on an answer sends what it has, at most the
-- room and the chunk; the fin with the last of it, or alone. A sink's
-- empty fin, and releases, once due.
pump :: App -> (App, [Input])
pump a = M.foldlWithKey' one (a, []) (aStreams a)
  where
    one (acc, is) sid s =
      let l = sLog s
          sinkFin = not (ours acc sid) && not (unidirectional sid) && aBehaviour acc /= Echo
                    && slFin l && sHeld s == 0 && not (slFinSent l) && not (slResetSent l) && slStopByPeer l == Nothing
          ended = slFinSent l || slResetSent l || slStopByPeer l /= Nothing
          n = minimum [B.length (sOut s), sRoom s, aChunk acc]
          lastPiece = n == B.length (sOut s) && sOutFin s
          (s', send)
            | ended = (s, [])
            | sinkFin = (finSent s, [StreamSend (StreamId sid) [] True])
            | B.null (sOut s) && sOutFin s = (finSent s, [StreamSend (StreamId sid) [] True])
            | sWaiting s || n <= 0 = (s, [])
            | otherwise =
                let piece = B.take n (sOut s)
                    s1 = s { sOut = B.drop n (sOut s) }
                in if lastPiece then (finSent s1, [StreamSend (StreamId sid) [piece] True])
                   else (s1 { sWaiting = True }, [StreamSend (StreamId sid) [piece] False])
          acc' = acc { aStreams = M.insert sid s' (aStreams acc) }
          rel = release sid acc'
          acc'' = if null rel then acc' else acc' { aStreams = M.adjust (logged (\x -> x { slReleased = True })) sid (aStreams acc') }
      in (acc'', is ++ send ++ rel)
    finSent s = (logged (\l -> l { slFinSent = True }) s) { sOutFin = False }
