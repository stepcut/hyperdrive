{-# LANGUAGE OverloadedStrings #-}
-- | Random scenarios for a server connection's sending: TLS output of
-- random sizes at each level, client datagrams of random sizes carrying
-- ACKs of what was sent or PINGs, the client's Handshake packet (which
-- validates its address), timeouts. Each step's input and outputs are
-- recorded, for invariants (SendTests) and for ngtcp2 to decode what
-- was sent (the differential suite).
module SendScenario
  ( Event(..)
  , Recorded(..)
  , scenario
  , runScenario
  , serverDatagrams
  ) where

import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.List (foldl')
import qualified Data.Map.Strict as M
import Data.Word (Word64, Word8)
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..), encodeFrames)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..), Parsed(..), parsePacket)
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Test.QuickCheck

data Event
  = TlsOut !Level !Int          -- ^ TLS gives this many octets at a level (keys for it installed first)
  | TlsFlight !Int !Int         -- ^ TLS gives Initial and Handshake octets in one answer, as to a ClientHello
  | ClientDatagram !Int !Level  -- ^ a client datagram of this size, with a packet at a level: an ACK of all we sent there, and a PING
  | ClientPing !Level           -- ^ a client packet holding only a PING, in a datagram of 50
  | Wait !Int                   -- ^ milliseconds pass, then a Timeout
  | Finish                      -- ^ the client's Finished, and TLS completes
  | OurProbe                    -- ^ the application's 'Probe'
  deriving (Eq, Show)

-- | One step: its input, the connection before and after, the outputs.
data Recorded = Recorded
  { rInput  :: Input
  , rBefore :: Conn
  , rAfter  :: Conn
  , rOuts   :: [Output]
  }

scenario :: Gen [Event]
scenario = do
  n <- choose (1, 40)
  vectorOf n $ frequency
    [ (3, TlsFlight <$> choose (1, 200) <*> oneof [choose (1, 300), choose (300, 5000)])
    , (4, TlsOut <$> elements [InitialSpace, HandshakeSpace, HandshakeSpace] <*> oneof [choose (1, 300), choose (300, 5000)])
    , (3, ClientDatagram <$> elements [1200, 1200, 1250, 100, 40] <*> elements [InitialSpace, InitialSpace, HandshakeSpace])
    , (2, ClientPing <$> elements [InitialSpace, HandshakeSpace, ApplicationSpace])
    , (2, Wait <$> elements [1, 10, 25])
    , (1, pure Finish)
    , (1, pure OurProbe) ]

cid :: Word8 -> ConnectionId
cid n = ConnectionId (B.replicate 8 n)

path :: PathInfo
path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)

ours, original, clientScid :: ConnectionId
ours = cid 0x11
original = cid 0x22
clientScid = cid 0x33

t0 :: Time
t0 = Time 1000000000

-- | The state a scenario runs in: the connection, the time, the next
-- client packet number per level, the largest we sent per level, the
-- octets TLS gave per level.
data Run = Run
  { runConn   :: !Conn
  , runTime   :: !Time
  , runPn     :: !(M.Map Level Word64)
  , runSent   :: !(M.Map Level Word64)
  , runKeys   :: ![Level]
  , runTls    :: !(M.Map Level ByteString)
  , runRecord :: ![Recorded]
  }

-- | Runs a scenario from a server that has the client's first Initial:
-- every step recorded, and the octets TLS gave per level.
runScenario :: [Event] -> ([Recorded], M.Map Level ByteString)
runScenario events =
  let (c0, _) = newConn defaultConnSettings t0 (NewConn path (ours, ResetToken (B.replicate 16 5)) original Nothing clientScid False False)
      r0 = Run c0 t0 M.empty M.empty [] M.empty []
      r1 = foldl' feed r0
             [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
             , DatagramArrived path 1200
             , packetAt InitialSpace 0 [Crypto 0 "hello"] ]
      r1' = r1 { runPn = M.insert InitialSpace 1 (runPn r1) }
      r2 = foldl' event r1' events
  in (reverse (runRecord r2), runTls r2)

packetAt :: Level -> Word64 -> [Frame] -> Input
packetAt lvl pn fs = PacketOpened path (Opening lvl pn Current (firstOf lvl) (if lvl == ApplicationSpace then ConnectionId B.empty else clientScid)) (encodeFrames fs)
  where
    firstOf l = case l of
      InitialSpace -> 0xc0
      HandshakeSpace -> 0xe0
      ApplicationSpace -> 0x40

feed :: Run -> Input -> Run
feed r i =
  let (c', outs) = step (runTime r) i (runConn r)
  in r { runConn = c', runRecord = Recorded i (runConn r) c' outs : runRecord r
       , runSent = foldl' noteSent (runSent r) [ s | Transmit _ ds <- outs, d <- ds, s <- packetsOf d ] }
  where
    noteSent m (lvl, pn) = M.insertWith max lvl pn m

-- | Each packet's level and number, read from its header.
packetsOf :: OutDatagram -> [(Level, Word64)]
packetsOf (OutDatagram ps) =
  [ (lvl, outNumber p) | p <- ps
  , Parsed pk <- [parsePacket 8 (outHeader p <> outPayload p <> B.replicate 16 0) 0]
  , Just lvl <- [levelOf (packetType pk)] ]
  where
    levelOf t = case t of
      Initial -> Just InitialSpace
      Handshake -> Just HandshakeSpace
      OneRtt -> Just ApplicationSpace
      _ -> Nothing

event :: Run -> Event -> Run
event r ev = case ev of
  TlsOut lvl n ->
    let r' = withKeys lvl r
        d = B.pack (take n (cycle [fromIntegral (M.size (runTls r')) .. 250]))
    in (feed r' (Tls [TlsSend lvl d])) { runTls = M.insertWith (flip (<>)) lvl d (runTls r') }
  TlsFlight a b ->
    let r' = withKeys HandshakeSpace r
        dA = B.replicate a 0x5a
        dB = B.pack (take b (cycle [7 .. 250]))
    in (feed r' (Tls [TlsSend InitialSpace dA, TlsSend HandshakeSpace dB]))
         { runTls = M.insertWith (flip (<>)) HandshakeSpace dB (M.insertWith (flip (<>)) InitialSpace dA (runTls r')) }
  ClientDatagram size lvl
    | lvl `elem` runKeys r || lvl == InitialSpace ->
        let acks = maybe [] (\top -> [Ack top 0 [(0, top)] Nothing]) (M.lookup lvl (runSent r))
            r' = feed r (DatagramArrived path size)
        in clientPacket lvl (acks ++ [Ping]) r'
    | otherwise -> r
  ClientPing lvl
    -- 1-RTT only once the handshake completes: the scenario skips
    -- admitPacket, which would hold earlier ones back
    | lvl == ApplicationSpace, connState (runConn r) < Complete -> r
    | lvl == InitialSpace || lvl `elem` runKeys r -> clientPacket lvl [Ping] (feed r (DatagramArrived path 50))
    | otherwise -> r
  Wait ms ->
    let r' = r { runTime = addDuration (runTime r) (milliseconds (fromIntegral ms)) }
    in feed r' Timeout
  Finish
    | HandshakeSpace `elem` runKeys r, connState (runConn r) == Handshaking ->
        let r1 = clientPacket HandshakeSpace [Crypto 0 "finished"] (feed r (DatagramArrived path 100))
            params = encodeTransportParameters defaultTransportParameters { tpInitialSourceConnectionId = Just "33333333" } []
        in feed (withKeys ApplicationSpace r1) (Tls [TlsKeys ApplicationSpace Read (KeyId 5), TlsDone "hq-interop" params])
    | otherwise -> r
  OurProbe -> feed r Probe

-- | A client packet at the next number for its level.
clientPacket :: Level -> [Frame] -> Run -> Run
clientPacket lvl fs r =
  let pn = M.findWithDefault 0 lvl (runPn r)
      r' = feed r (packetAt lvl pn fs)
  in r' { runPn = M.insert lvl (pn + 1) (runPn r') }

-- | Keys for a level, once (the Initial's are there from the start).
withKeys :: Level -> Run -> Run
withKeys lvl r
  | lvl == InitialSpace || lvl `elem` runKeys r = r
  | otherwise =
      let evs = case lvl of
            HandshakeSpace -> [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)]
            _ -> [TlsKeys ApplicationSpace Write (KeyId 6)]
      in (feed r (Tls evs)) { runKeys = lvl : runKeys r }

-- | Every datagram a random scenario sends.
serverDatagrams :: Gen [OutDatagram]
serverDatagrams = do
  evs <- scenario
  let (recs, _) = runScenario evs
  pure [ d | rec <- recs, Transmit _ ds <- rOuts rec, d <- ds ]
