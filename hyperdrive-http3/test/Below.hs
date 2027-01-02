{-# LANGUAGE OverloadedStrings #-}
-- | HTTP/3's core on the real QUIC core, with a client that is this
-- module's own: what it sends is frames in packets that are open already,
-- and there is no TLS, so a whole connection is a fold. What the HTTP/3 core
-- says that QUIC calls a misuse shows in 'misuses'.
--
-- It does as the server's owner does (Hyperdrive.Server.QUIC.Owner and
-- Turn): one thing that QUIC says at a time, what HTTP/3 answers given to QUIC
-- at once, and what that leads to after what still waits. What it leaves
-- out: after the end of a connection the owner says nothing more to either;
-- QUIC's timers, so nothing is lost or sent again, and no connection is idle;
-- and the owner's other calls, for the protocol's own deadline, a handler's
-- wake, and the shutdown. 7d needs them.
module Below
  ( World(..)
  , start
  , startWith
  , Sent(..)
  , send
  , frames
  , silently
  , says
  , drive
  , later
  , ping
  , allow
  , overLink
  , Link(..)
  , Outcome(..)
  , outcome
  , misuses
  , octetsSent
  , ended
  , packetsOf
  , resets
  , stops
  , heard
  , actions
  , toEvent
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Word (Word64)
import Hyperdrive.HTTP3.Connection (newConn, step)
import qualified Hyperdrive.HTTP3.Connection as H
import Hyperdrive.HTTP3.Error
import Hyperdrive.QUIC.Application
import qualified Hyperdrive.QUIC.Connection as Q
import Hyperdrive.QUIC.Connection.Types hiding (StopSending)
import qualified Hyperdrive.QUIC.Connection.Types as Q
import Hyperdrive.QUIC.Error (TransportError)
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames)
import qualified Hyperdrive.QUIC.Frame as F
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (PacketType(..))
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters

data World = World
  { wQuic    :: !Q.Conn
  , wHttp    :: !H.Conn
  , wNow     :: !Time
  , wPacket  :: !Word64                    -- ^ the client's next packet number
  , wOffsets :: !(M.Map Word64 Word64)     -- ^ what the client has sent on each stream
  , wSaid    :: ![H.Output]                -- ^ all that HTTP/3 has said, latest first
  , wAcks    :: !Bool                      -- ^ the client acknowledges what it is sent
  , wOutputs :: ![Q.Output]                -- ^ all that QUIC has said, latest first
  }

-- | A server whose handshake is complete, with a client that allows it this
-- many unidirectional streams, and any length of response.
start :: Word64 -> World
start = startWith H.defaultConfig { H.configReservedCodes = 0 }

startWith :: H.Config -> Word64 -> World
startWith config unis = ping w1 -- a packet, so that what waited for one is sent
  where
    w1 = settle o2 (World q2 (newConn config 1) t0 1 M.empty [] True [])
    t0 = Time 1000000000
    path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)
    ident n = ConnectionId (B.replicate 8 n)
    (q0, _) = Q.newConn defaultConnSettings { csSkipPacketNumbers = False } t0
                (NewConn path (ident 0x11, ResetToken (B.replicate 16 0x55)) (ident 0x22) Nothing (ident 0x33) False False B.empty)
    (q1, _) = feed t0 [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
                      , Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)]
                      , PacketOpened path (Opening HandshakeSpace 0 Current 0xe0 (ident 0x33) 0) (encodeFrames [F.Ping]) ] q0
    (q2, o2) = feed t0 [ Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                             , TlsDone "hq-interop" (encodeTransportParameters client []) ] ] q1
    client = defaultTransportParameters
      { tpInitialSourceConnectionId = Just (B.replicate 8 0x33)
      , tpInitialMaxData = 1000000000, tpInitialMaxStreamDataBidiLocal = 1000000000
      , tpInitialMaxStreamDataUni = 4096, tpInitialMaxStreamsUni = unis }

ping :: World -> World
ping = frames [F.Ping]

feed :: Time -> [Q.Input] -> Q.Conn -> (Q.Conn, [Q.Output])
feed now inputs q = foldl' (\(c, outs) i -> let (c', o) = Q.step now i c in (c', outs ++ o)) (q, []) inputs

-- | What QUIC said, given to HTTP/3 one by one; and what that says to
-- it, as the server's owner does it, given back to QUIC.
settle :: [Q.Output] -> World -> World
settle [] w = w
settle (o : rest) w0 = case toEvent o of
  Nothing -> settle rest w
  Just e ->
    let (h, said) = step (wNow w) [H.FromQuic e] (wHttp w)
        (w', outs) = given h said w
    in settle (rest ++ outs) w'
  where w = w0 { wOutputs = o : wOutputs w0 }

-- what HTTP/3 says to QUIC, given to it
given :: H.Conn -> [H.Output] -> World -> (World, [Q.Output])
given h said w = (w { wQuic = q, wHttp = h, wSaid = reverse said ++ wSaid w }, outs)
  where (q, outs) = feed (wNow w) [ toInput a | H.ToQuic a <- said ] (wQuic w)

-- | What handlers say, in one call.
says :: [H.Input] -> World -> World
says inputs w0 = settle outs w
  where
    (h, said) = step (wNow w0) inputs (wHttp w0)
    (w, outs) = given h said w0

toEvent :: Q.Output -> Maybe Event
toEvent o = case o of
  StreamOpened sid         -> Just (Opened sid)
  StreamData sid bs fin    -> Just (Arrived sid bs fin)
  StreamResetByPeer sid e  -> Just (WasReset sid e)
  StreamStopSending sid e  -> Just (WasStopped sid e)
  StreamWritable sid n     -> Just (Writable sid n)
  StreamAcknowledged sid n -> Just (Acknowledged sid n)
  StreamFinished sid       -> Just (Finished sid)
  PeerStreamLimit kind n   -> Just (PeerAllows kind n)
  ProbeAcked n             -> Just (ProbeCame n)
  _ -> Nothing

toInput :: Action -> Q.Input
toInput a = case a of
  Send sid bss fin -> StreamSend sid bss fin
  Reset sid e      -> StreamReset sid e
  Stop sid e       -> Q.StopSending sid e
  Consumed sid n   -> StreamConsumed sid n
  Release sid      -> StreamRelease sid
  Prioritise sid p -> StreamPriority sid p
  Hyperdrive.QUIC.Application.Ping n -> Probe n
  Close e why      -> Shutdown e why

-- | The owner looks at HTTP/3's deadline when a datagram is dealt with.
ticked :: World -> World
ticked w = if maybe False (<= wNow w) (H.nextDeadline (wHttp w)) then says [H.TimedOut] w else w

-- | A packet of the client's with these frames, a millisecond after the one
-- before. It acknowledges all that it was sent, if it does at all.
frames :: [Frame] -> World -> World
frames fs w = ticked $ settle outs w { wQuic = q, wNow = now, wPacket = wPacket w + 1 }
  where
    now = addDuration (wNow w) (milliseconds 1)
    path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)
    (q, outs) = feed now [ DatagramArrived path 1200
                         , PacketOpened path (Opening ApplicationSpace (wPacket w) Current 0x40 (ConnectionId B.empty) 0)
                             (encodeFrames (ack ++ fs)) ] (wQuic w)
    ack = [ Ack n 0 [(0, n)] Nothing | wAcks w, n : _ <- [[ outNumber p | p <- packetsSent (wOutputs w) ]] ]

-- | While the client does this, it acknowledges nothing.
silently :: (World -> World) -> World -> World
silently f w = (f w { wAcks = False }) { wAcks = wAcks w }

-- | This many milliseconds go by, in which the client sends a PING every 10
-- seconds, and each deadline of QUIC's and of HTTP/3's is met.
later :: Word64 -> World -> World
later ms w0 = go (1000 :: Int) (wNow w0 `addDuration` milliseconds 10000) w0
  where
    end = wNow w0 `addDuration` milliseconds ms
    -- deadlines one after another at the same time
    go 0 _ w = error ("a deadline that does not move on: " ++ show (wNow w))
    go n next w = case minimum (next : [ t | Just t <- [quic, http] ]) of
      t | t > end || outcome w /= Going -> w { wNow = max end (wNow w) }
        | http == Just t -> go (if t > wNow w then 1000 else n - 1) next (says [H.TimedOut] (at t))
        | quic == Just t -> let (q, outs) = feed (wNow (at t)) [Timeout] (wQuic w) in go (if t > wNow w then 1000 else n - 1) next (settle outs (at t) { wQuic = q, wOutputs = [ o | o <- wOutputs w, not (deadline o) ] })
        | otherwise -> go n (t `addDuration` milliseconds 10000) (ping (at t))
      where
        at t = w { wNow = max t (wNow w) }
        -- what QUIC says at its deadline has the next, or there is none
        deadline o = case o of { Deadline _ -> True; _ -> False }
        http = H.nextDeadline (wHttp w)
        quic = case [ t | Deadline t <- wOutputs w ] of { t : _ -> Just t; [] -> Nothing }

-- | The client acknowledges until nothing more is sent on any stream.
drive :: World -> World
drive w = if any ofStream (sentIn new) then drive w' else w'
  where
    w' = ping (ping w)
    new = take (length (wOutputs w') - length (wOutputs w)) (wOutputs w')
    ofStream f = case f of { Stream {} -> True; ResetStream {} -> True; F.StopSending {} -> True; _ -> False }

-- latest first
packetsSent :: [Q.Output] -> [OutPacket]
packetsSent outs = [ p | Transmit _ ds <- outs, OutDatagram ps <- reverse ds, p <- reverse ps, outKey p == KeyId 6 ]

-- | The client lets us open this many unidirectional streams.
allow :: Word64 -> World -> World
allow n = frames [MaxStreams Unidirectional n]

-- | A slow link to a client that acknowledges what comes.
data Link s = Link
  { lWorld  :: !World
  , lState  :: !s                     -- ^ the handlers'
  , lOnWay  :: ![(Word64, Int)]       -- ^ packets, and their lengths, the oldest first
  , lBudget :: !Int                   -- ^ octets that the link may pass on
  , lGot    :: ![(Word64, Word64)]    -- ^ the packets that came, in ranges, the latest first
  , lLost   :: !Int                   -- ^ how many did not
  , lResets :: ![(Word64, Word64)]    -- ^ what we reset, and when in milliseconds, the latest first
  , lDone   :: ![Word64]              -- ^ the streams whose end the client acknowledged
  }

-- | So many octets a second, with a queue of 32 packets, which drops what
-- does not fit, and every 80 ms what came is acknowledged, for this many
-- milliseconds. What handlers do when they hear a thing; and what the client
-- does at a time.
overLink :: Int -> Word64 -> (s -> H.Output -> (s, [H.Input])) -> (Word64 -> World -> World) -> s -> World -> Link s
overLink rate end handlers client s0 w0 = go 0 (taken 0 (Link w0 { wAcks = False } s0 [] 0 [] 0 [] []))
  where
    go t l | t >= end || outcome (lWorld l) /= Going = l
           | otherwise = go (t + 80) (taken t (arrive (taken t l { lWorld = client t (alive t (later 79 (lWorld l))), lBudget = min 4000 (lBudget l) + rate * 80 `div` 1000 })))
    -- so that QUIC does not take it for idle
    alive t = if t `mod` 8000 == 0 then ping else id
    arrive l = case came (lBudget l) (lOnWay l) of
      ([], _, _) -> l
      (ps, rest, budget) ->
        let got = foldl' (flip add) (lGot l) ps
        in l { lWorld = case take 32 got of
                 rs@((_, top) : _) -> frames [Ack top 0 rs Nothing] (lWorld l)
                 [] -> lWorld l
             , lOnWay = rest, lBudget = budget, lGot = got }
    came b ((n, size) : rest) | size <= b = let (ns, more, b') = came (b - size) rest in (n : ns, more, b')
    came b rest = ([], rest, b)
    add n ((lo, hi) : rest) | n == hi + 1 = (lo, n) : rest
    add n rs = (n, n) : rs
    -- what was said since is dealt with, and forgotten
    taken t l
      | null (wSaid w) && length (wOutputs w) == length kept = l
      | otherwise = taken t l
          { lWorld = if null inputs then w' else says inputs w', lState = s
          , lOnWay = lOnWay l ++ fits, lLost = lLost l + length lost
          , lResets = [ (t, sid) | H.ToQuic (Reset (StreamId sid) _) <- wSaid w ] ++ lResets l
          , lDone = [ sid | StreamFinished (StreamId sid) <- wOutputs w ] ++ lDone l }
      where
        w = lWorld l
        new = [ (outNumber p, B.length (outPayload p) + 30) | p <- packetsSent (wOutputs w) ]
        (fits, lost) = splitAt (32 - length (lOnWay l)) (reverse new)
        (s, inputs) = foldl' (\(s', is) o -> let (s'', more) = handlers s' o in (s'', is ++ more)) (lState l, []) (reverse (wSaid w))
        w' = w { wSaid = [], wOutputs = kept }
        kept = take 1 [ o | o@(Deadline _) <- wOutputs w ] ++ [ o | o@(ClosingUntil _ _) <- wOutputs w ]

data Sent
  = Octets ByteString        -- ^ some of a stream's
  | End                      -- ^ its end, in a frame of its own
  | Last ByteString          -- ^ octets, and the end with them
  | Cut                      -- ^ RESET_STREAM
  | Halt                     -- ^ STOP_SENDING
  deriving (Eq, Show)

-- | In a packet of its own.
send :: Word64 -> Sent -> World -> World
send sid what w0 = case what of
  Octets bs -> octets bs False
  Last bs -> octets bs True
  End -> octets B.empty True
  Cut -> frames [ResetStream sid 0x10c off] w
  Halt -> frames [F.StopSending sid 0x10c] w
  where
    w = w0 { wOffsets = M.insertWith (\_ sent -> sent) sid 0 (wOffsets w0) }
    off = M.findWithDefault 0 sid (wOffsets w)
    octets bs fin = (frames [Stream sid off bs fin] w { wOffsets = M.insert sid (off + fromIntegral (B.length bs)) (wOffsets w) })

-- | How the connection is.
data Outcome
  = Going
  | ClosedWith ErrorCode     -- ^ by HTTP/3
  | Failed TransportError    -- ^ by QUIC
  deriving (Eq, Show)

outcome :: World -> Outcome
outcome w = case [ c | ClosingUntil _ (ClosedByUs c _) <- wOutputs w ] of
  [] -> Going
  ApplicationCode e : _ -> ClosedWith (ErrorCode e)
  TransportCode e _ : _ -> Failed e

misuses :: World -> [Misuse]
misuses w = [ m | ProtocolMisuse m <- wOutputs w ]

-- | What HTTP/3 told handlers, in order; and what it told QUIC.
heard :: World -> [H.Output]
heard w = [ o | o <- reverse (wSaid w), notAction o ]
  where notAction o = case o of { H.ToQuic _ -> False; _ -> True }

actions :: World -> [Action]
actions w = [ a | H.ToQuic a <- reverse (wSaid w) ]

framesSent :: World -> [Frame]
framesSent = sentIn . wOutputs

sentIn :: [Q.Output] -> [Frame]
sentIn outs = concat [ fs | p <- reverse (packetsSent outs), Right fs <- [decodeFrames OneRtt (outPayload p)] ]

-- | The packets that we sent, and what is in each.
packetsOf :: World -> [(Word64, [Frame])]
packetsOf w = [ (outNumber p, fs) | p <- reverse (packetsSent (wOutputs w)), Right fs <- [decodeFrames OneRtt (outPayload p)] ]

-- | Whether we sent a stream's end, and with which codes we reset streams
-- and asked the client to stop them.
ended :: Word64 -> World -> Bool
ended sid w = or [ fin | Stream s _ _ fin <- framesSent w, s == sid ]

resets, stops :: World -> [(Word64, Word64)]
resets w = [ (s, e) | ResetStream s e _ <- framesSent w ]
stops w = [ (s, e) | F.StopSending s e <- framesSent w ]

-- | What we sent on a stream, put together.
octetsSent :: Word64 -> World -> ByteString
octetsSent sid w = B.concat (joined 0 (sortOn fst pieces))
  where
    pieces = [ (off, d) | p <- packetsSent (wOutputs w), Right fs <- [decodeFrames OneRtt (outPayload p)], Stream s off d _ <- fs, s == sid ]
    -- what is sent again may be cut otherwise
    joined at ((off, d) : rest) | off <= at = let new = B.drop (fromIntegral (at - off)) d in new : joined (at + fromIntegral (B.length new)) rest
    joined _ _ = []
