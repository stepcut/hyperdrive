{-# LANGUAGE OverloadedStrings #-}
-- | Connection IDs (docs/quic-design.md, "Step 5: the endpoint", part
-- 5a): ours issued, retired and routed a PTO more; the peer's taken,
-- limited and retired; stateless resets; and the least size of a 1-RTT
-- packet.
module ConnectionIdsTests (connectionIdsTests) where

import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.List (sort)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Word (Word64, Word8)
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import qualified Hyperdrive.QUIC.ConnectionIds as I
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..))
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

connectionIdsTests :: TestTree
connectionIdsTests = testGroup "Connection IDs (step 5, part 5a)"
  [ testGroup "ours"
    [ testProperty "asked for as the handshake completes: the peer's limit, at most 4, less the handshake's" (once asked)
    , testProperty "issued in NEW_CONNECTION_ID, numbered from 1, no more than asked for" (once issued)
    , testProperty "a packet may come to any of them; a long header's only to the handshake's" (once admitted)
    , testProperty "one retired is replaced, still accepted for a PTO, then the endpoint is told" (once retiredByPeer)
    , testProperty "a retirement of one never sent, of the packet's own, or of an empty ID closes" (once badRetirements)
    , testProperty "one given but not yet sent cannot be retired" (once unsentRetired)
    , testProperty "none asked for while 8 wait out their PTO, then again" (once waitingBound)
    , testProperty "a lost NEW_CONNECTION_ID is sent again as it was, unless acknowledged or retired since" (once newIdLost)
    ]
  , testGroup "the peer's"
    [ testProperty "taken up to our limit of 4; a fifth closes" (once limit)
    , testProperty "repeated with other contents, or from a peer with an empty ID: closes" (once contradictions)
    , testProperty "a Retire Prior To above the sequence number, or an ID of 0 or 21 octets: FRAME_ENCODING_ERROR" (once malformed)
    , testProperty "Retire Prior To retires before the new ID is counted; the one in use moves" (once retirePriorTo)
    , testProperty "the handshake's packets are taken by its own ID, whichever is in use" (once handshakeSource)
    , testProperty "one that comes below an earlier Retire Prior To is retired, once" (once lateIssue)
    , testProperty "a smaller Retire Prior To changes nothing" (once smallerPrior)
    , testProperty "a lost RETIRE_CONNECTION_ID is sent again, unless acknowledged since" (once retireLost)
    , testProperty "a ninth retirement not acknowledged closes" (once retireBound)
    , testProperty "17 ranges of retired numbers close" (once rangeBound)
    , testProperty "a server's preferred_address gives sequence number 1" (once preferred)
    , testProperty "an honest peer's IDs, reordered and repeated: no error, each retired once" honest
    , testProperty "any peer's: the tables stay bounded, and the ID in use is a live one" bounded
    , testProperty "the spin bit is drawn again with a new ID" (once spinBit)
    ]
  , testGroup "stateless resets"
    [ testProperty "the token looked for is that of the ID in use, and the endpoint is told" (once tokens)
    , testProperty "a reset drains: nothing more sent, the reason ResetByPeer" (once resetDrains)
    , testProperty "a match is all 16 octets of any token" matching
    , testProperty "every 1-RTT packet to a peer with an empty ID has 30 octets, an ACK alone no PADDING" (once thirtyOctets)
    , testProperty "and none is built without room for them" (once noRoom)
    ]
  ]

------------------------------------------------------------------------
-- Building

t0 :: Time
t0 = Time 1000000000

cid :: Word8 -> ConnectionId
cid n = ConnectionId (B.replicate 8 n)

bytesOf :: ConnectionId -> ByteString
bytesOf (ConnectionId b) = b

tok :: Word8 -> ResetToken
tok n = ResetToken (B.replicate 16 n)

path :: PathInfo
path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)

ours, original, clientScid :: ConnectionId
ours = cid 0x11
original = cid 0x22
clientScid = cid 0x33

hq :: ByteString
hq = "hq-interop"

feedAt :: Time -> [Input] -> Conn -> (Conn, [Output])
feedAt t ins c0 = foldl' (\(c, outs) i -> let (c', o) = step t i c in (c', outs ++ o)) (c0, []) ins

feed :: [Input] -> Conn -> (Conn, [Output])
feed = feedAt t0

after :: Word64 -> Time
after ms = addDuration t0 (milliseconds ms)

-- | A server past the handshake, its address validated, with the
-- client's connection ID and parameters: what completing it emitted too.
serverWith :: ConnectionId -> (TransportParameters -> TransportParameters) -> (Conn, [Output])
serverWith peerId f = feed
  [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
  , Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)]
  , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
        , TlsDone hq (encodeTransportParameters (f defaultTransportParameters { tpInitialSourceConnectionId = Just (bytesOf peerId) }) []) ] ]
  (fst (newConn defaultConnSettings t0 (NewConn path (ours, tok 0x55) original Nothing peerId False False B.empty) { ncValidated = True }))

-- | A server past the handshake whose client takes 8 IDs, and the 3 it
-- was given ('issuedIds'), sent in its packet 1 (HANDSHAKE_DONE is in 0).
server :: Conn
server = fst (feed [LocalIds issuedIds] (fst (serverWith clientScid (\tp -> tp { tpActiveConnectionIdLimit = 8 }))))

issuedIds :: [(ConnectionId, ResetToken)]
issuedIds = [ (cid (0x80 + n), tok (0x80 + n)) | n <- [1 .. 3] ]

-- | A client past the handshake, with its own ID and the server's
-- parameters. The server's ID is @ours@, its token 0x55.
clientWith :: ConnectionId -> ByteString -> (TransportParameters -> TransportParameters) -> (Conn, [Output])
clientWith own entropy f = feed
  [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
  , PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Ping])
  , Tls [TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)]
  , Tls [ TlsKeys ApplicationSpace Read (KeyId 5), TlsKeys ApplicationSpace Write (KeyId 6)
        , TlsDone hq (encodeTransportParameters (f defaultTransportParameters
            { tpInitialSourceConnectionId = Just (bytesOf ours), tpOriginalDestinationConnectionId = Just (bytesOf original)
            , tpStatelessResetToken = Just (B.replicate 16 0x55) }) []) ] ]
  (either error fst (newClient defaultConnSettings { csSkipPacketNumbers = False } t0 (ClientStart path original own "localhost" False entropy)))

client :: Conn
client = fst (clientWith clientScid B.empty id)

-- | A 1-RTT packet, numbered, to our ID of a sequence number.
to :: Word64 -> Word64 -> [Frame] -> Input
to sq n fs = PacketOpened path (Opening ApplicationSpace n Current 0x40 (ConnectionId B.empty) sq) (encodeFrames fs)

-- | Frames in 1-RTT packets of one each, to our first ID.
packets :: [Frame] -> [Input]
packets fs = [ to 0 n [f] | (n, f) <- zip [0 ..] fs ]

-- | The peer's ID of a sequence number, with a Retire Prior To.
new :: Word64 -> Word64 -> Frame
new n prior = NewConnectionId n prior (bytesOf (peerId' n)) (let ResetToken t = peerToken n in t)

peerId' :: Word64 -> ConnectionId
peerId' n = cid (0x60 + fromIntegral n)

peerToken :: Word64 -> ResetToken
peerToken n = tok (0xa0 + fromIntegral n)

-- | The 1-RTT packets we sent: number and frames.
sentPackets :: [Output] -> [(Word64, [Frame])]
sentPackets outs = [ (outNumber p, either (const []) id (decodeFrames OneRtt (outPayload p)))
                   | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps, outKey p == KeyId 6 ]

sentFrames :: [Output] -> [Frame]
sentFrames = concatMap snd . sentPackets

newIds :: [Output] -> [Frame]
newIds outs = [ f | f@NewConnectionId {} <- sentFrames outs ]

retires :: [Output] -> [Word64]
retires outs = [ n | RetireConnectionId n <- sentFrames outs ]

toEndpoint :: [Output] -> [EndpointEvent]
toEndpoint outs = [ e | ToEndpoint e <- outs, e /= HandshakeCompleted ]

wants :: [Output] -> [Int]
wants outs = [ n | WantIds n <- toEndpoint outs ]

-- | The code and frame type of the close we sealed.
closeOf :: [Output] -> Maybe (TransportError, Word64)
closeOf outs = case [ (TransportError e, ty) | SealClose (OutDatagram ps) <- outs, p <- ps
                                             , Right fs <- [decodeFrames OneRtt (outPayload p)]
                                             , ConnectionClose e (Just ty) _ <- fs ] of
  x : _ -> Just x
  [] -> Nothing

-- | An ACK of one of our packets.
ackOf :: Word64 -> Frame
ackOf n = Ack n 0 [(n, n)] Nothing

-- | A short header's packet, or a long one's, to an ID.
arriving :: PacketType -> ConnectionId -> Packet
arriving ty d = Packet ty (bytesOf d) (if ty == OneRtt then B.empty else bytesOf clientScid) B.empty 0 0

admits :: Conn -> PacketType -> ConnectionId -> Bool
admits c ty d = admitPacket c path 1200 (bytesOf d) (arriving ty d) /= Refuse WrongConnectionId

------------------------------------------------------------------------
-- Ours

-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
-- # An endpoint MUST NOT
-- # provide more connection IDs than the peer's limit.
asked :: Property
asked = conjoin
  [ wants (snd (serverWith clientScid id)) === [1]   -- the RFC's default, 2
  , wants (snd (serverWith clientScid (limitOf 3))) === [2]
  , wants (snd (serverWith clientScid (limitOf 4))) === [3]
  , wants (snd (serverWith clientScid (limitOf 1000000))) === [3]
  , wants (snd (clientWith clientScid B.empty (limitOf 8))) === [3]
  , wants (snd (clientWith (ConnectionId B.empty) B.empty (limitOf 8))) === []
  ]
  where limitOf n tp = tp { tpActiveConnectionIdLimit = n }

issued :: Property
issued =
  let (c0, _) = serverWith clientScid (\tp -> tp { tpActiveConnectionIdLimit = 8 })
      (c1, outs) = feed [LocalIds (issuedIds ++ [(cid 0x99, tok 0x99)])] c0
      (_, more) = feed [LocalIds [(cid 0x9a, tok 0x9a)]] c1
  in conjoin
       [ newIds outs === [ NewConnectionId n 0 (B.replicate 8 (0x80 + w)) (B.replicate 16 (0x80 + w)) | (n, w) <- zip [1 ..] [1 .. 3] ]
       , newIds more === []
       , I.ourCounts (connOurIds c1) === (4, 0, 0) ]

admitted :: Property
admitted = conjoin
  [ [ admits server OneRtt d | d <- ours : map fst issuedIds ] === [True, True, True, True]
  , admits server OneRtt (cid 0x99) === False
  , admits server OneRtt original === False
  , admits server Handshake ours === True
  , admits server Handshake (cid 0x81) === False
  , [ sequenceOpened d | d <- ours : map fst issuedIds ] === map Just [0 .. 3] ]
  where
    sequenceOpened d = case planOpen server (arriving OneRtt d) 0x40 0 1 of
      OpenWith _ op -> Just (opOurSequence op)
      DropPacket _ -> Nothing

-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
-- # An endpoint SHOULD supply a new connection ID when the peer retires a
-- # connection ID.
retiredByPeer :: Property
retiredByPeer =
  let (c1, o1) = feed [to 1 0 [RetireConnectionId 0]] server
      (c1', o1') = feed [to 1 1 [RetireConnectionId 0]] c1   -- again: nothing
      (c2, o2) = feed [LocalIds [(cid 0x84, tok 0x84)]] c1'
      end = fromMaybe t0 (I.nextExpiry (connOurIds c2))
      Time e = end
      (c3, o3) = feedAt (Time (e - 1)) [Timeout] c2
      (c4, o4) = feedAt end [Timeout] c3
      -- everything acknowledged: no other timer but the idle one's
      (_, quiet) = feedAt (after 10) [to 0 2 [ ackOf n | n <- [0 .. maximum (map fst (sentPackets o2))] ]] c2
  in conjoin
       [ wants o1 === [1], toEndpoint o1' === [], I.nextExpiry (connOurIds c1') === Just end
       , newIds o2 === [NewConnectionId 4 0 (B.replicate 8 0x84) (B.replicate 16 0x84)]
         -- a PTO before any sample is 3 times the initial RTT, and the
         -- peer's max_ack_delay: 333 + 4 * 166.5 + 25 ms
       , end === after 1024
       , counterexample "the timer is set" (drop (length quiet - 1) quiet === [Deadline end])
       , counterexample "accepted until then" (admits c3 OneRtt ours === True)
       , toEndpoint o3 === []
       , counterexample "then no more" (admits c4 OneRtt ours === False)
       , toEndpoint o4 === [RetireId ours]
       , I.ourCounts (connOurIds c4) === (4, 0, 0) ]

badRetirements :: Property
badRetirements = conjoin
  [ closing [to 0 0 [RetireConnectionId 4]] server === Just (protocolViolation, 0x19)
  , closing [to 0 0 [RetireConnectionId 3]] server === Nothing
  , closing [to 2 0 [RetireConnectionId 2]] server === Just (protocolViolation, 0x19)
  , closing [to 0 0 [RetireConnectionId 0]] (fst (clientWith (ConnectionId B.empty) B.empty id)) === Just (protocolViolation, 0x19)
  , faultOf (I.peerRetired t0 1 0 (I.newOurs (ConnectionId B.empty))) === Just protocolViolation ]
  where closing ins c = closeOf (snd (feed ins c))

faultOf :: Either I.Fault a -> Maybe TransportError
faultOf = either (\(I.Fault e _) -> Just e) (const Nothing)

unsentRetired :: Property
unsentRetired =
  let o1 = I.issue issuedIds (snd (I.ask (I.wantUpTo 8 (I.newOurs ours))))
      o2 = I.issueSent 1 o1
  in conjoin
       [ faultOf (I.peerRetired t0 0 1 o1) === Just protocolViolation
       , faultOf (I.peerRetired t0 0 1 o2) === Nothing
       , faultOf (I.peerRetired t0 0 2 o2) === Just protocolViolation
         -- 1 lost, 3 sent: the count does not fall
       , faultOf (I.peerRetired t0 0 3 (I.issueSent 1 (I.issueLost 1 (I.issueSent 3 o2)))) === Nothing ]

-- | A peer that retires each ID as it comes, from a packet to the next.
waitingBound :: Property
waitingBound =
  let start = snd (I.ask (I.wantUpTo 8 (I.newOurs ours)))
      give k o = foldr I.issueSent (I.issue [ (cid (fromIntegral (0x80 + n)), tok 1) | n <- [k .. k + 2 :: Word64] ] o) [k .. k + 2]
      retireOne (o, asks) n = case I.peerRetired (after n) 100 n o of
        Left _ -> (o, asks)
        Right o' -> let (k, o'') = I.ask o'
                    in (if k > 0 then I.issueSent (n + 4) (I.issue [(cid (fromIntegral (0x84 + n)), tok 2)] o'') else o'', asks ++ [k])
      (o8, asks8) = foldl retireOne (give 1 start, []) [0 .. 9]
      (gone, o9) = I.expired (after 2) o8
  in conjoin
       [ asks8 === [1, 1, 1, 1, 1, 1, 1, 0, 0, 0]
       , I.ourCounts o8 === (1, 10, 0)
       , length gone === 3
       , I.nextExpiry o9 === Just (after 3)
       , fst (I.ask o9) === 3
         -- through the connection: the end of a wait asks for those held back
       , connectionAsks === [3] ]
  where
    connectionAsks =
      let step1 (c, k) n =
            let (c1, outs) = feedAt (after n) [to 100 n [RetireConnectionId n]] c
            in if null (wants outs) then (c1, k) else (fst (feedAt (after n) [LocalIds [(cid (fromIntegral (0x90 + k)), tok 3)]] c1), k + 1)
          (c8, _) = foldl step1 (server, 0 :: Word64) [0 .. 9]
          Time t = fromMaybe t0 (I.nextExpiry (connOurIds c8))
      in wants (snd (feedAt (Time (t + 2000000)) [Timeout] c8))

-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # New connection IDs are sent in NEW_CONNECTION_ID frames and
-- #    retransmitted if the packet containing them is lost.
newIdLost :: Property
newIdLost =
  let (c0, _) = serverWith clientScid (\tp -> tp { tpActiveConnectionIdLimit = 8 })
      (c1, o1) = feed [LocalIds issuedIds] c0
      carrier = maximum (0 : map fst (sentPackets o1))
      (c2, o2) = feed [ Probe k | k <- [1 .. 4] ] c1
      lastSent = maximum (0 : map fst (sentPackets o2))
      -- the carrier acknowledged after it was declared lost
      late = I.issueAcked 1 (I.issueLost 1 (I.issueSent 1 (I.issue issuedIds (snd (I.ask (I.wantUpTo 8 (I.newOurs ours)))))))
  in conjoin
       [ counterexample "one packet carries the three" (length (newIds o1) === 3 .&&. lastSent === carrier + 4)
       , newIds (snd (feedAt (after 10) [to 0 0 [ackOf lastSent]] c2)) === newIds o1
       , [ n | NewConnectionId n _ _ _ <- newIds (snd (feedAt (after 10) [to 0 0 [RetireConnectionId 2, ackOf lastSent]] c2)) ] === [1, 3]
       , newIds (snd (feedAt (after 10) [to 0 0 [ackOf carrier], to 0 1 [ackOf lastSent]] c2)) === []
       , I.issuing (I.issueLost 1 (connOurIds (fst (feedAt (after 10) [to 0 0 [ackOf carrier]] c2)))) === []
       , [ n | (n, _, _) <- I.issuing late ] === [2, 3]
       , [ n | (n, _, _) <- I.issuing (I.issueLost 1 late) ] === [2, 3] ]

------------------------------------------------------------------------
-- The peer's

issues :: [Frame] -> Maybe (TransportError, Word64)
issues fs = closeOf (snd (feed (packets fs) client))

-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
-- # After processing a NEW_CONNECTION_ID frame and
-- # adding and retiring active connection IDs, if the number of active
-- # connection IDs exceeds the value advertised in its
-- # active_connection_id_limit transport parameter, an endpoint MUST
-- # close the connection with an error of type CONNECTION_ID_LIMIT_ERROR.
limit :: Property
limit = conjoin
  [ issues [new 1 0, new 2 0, new 3 0] === Nothing
  , issues [new 1 0, new 2 0, new 3 0, new 3 0, new 1 0] === Nothing
  , issues [new 1 0, new 2 0, new 3 0, new 4 0] === Just (connectionIdLimitError, 0x18)
  , I.peerCounts (connPeerIds (fst (feed (packets [new 1 0, new 2 0, new 3 0]) client))) === (4, 0, 0) ]

contradictions :: Property
contradictions = conjoin
  [ counterexample "another ID" (issues [new 1 0, with 1 (cid 0x77) (peerToken 1)] === bad)
  , counterexample "another token" (issues [new 1 0, with 1 (peerId' 1) (tok 0x77)] === bad)
  , counterexample "another number" (issues [new 1 0, with 2 (peerId' 1) (tok 0x77)] === bad)
  , counterexample "the token of another" (issues [new 1 0, with 2 (cid 0x77) (peerToken 1)] === bad)
  , counterexample "the handshake's ID" (issues [with 1 ours (peerToken 1)] === bad)
  , counterexample "a server's peer, whose first ID has no token" (closeOf (snd (feed [to 0 0 [new 1 0]] server)) === Nothing)
  , counterexample "an empty ID" (closeOf (snd (feed [to 0 0 [new 1 0]] (fst (serverWith (ConnectionId B.empty) id)))) === bad)
  ]
  where
    bad = Just (protocolViolation, 0x18)
    with n (ConnectionId i) (ResetToken t) = NewConnectionId n 0 i t

malformed :: Property
malformed = conjoin
  [ issues [new 1 2] === bad
  , issues [NewConnectionId 1 0 B.empty (B.replicate 16 1)] === bad
  , issues [NewConnectionId 1 0 (B.replicate 21 1) (B.replicate 16 1)] === bad
  , issues [NewConnectionId 1 0 (B.replicate 20 1) (B.replicate 16 1)] === Nothing
  , issues [NewConnectionId 1 1 (B.replicate 1 1) (B.replicate 16 1)] === Nothing ]
  where bad = Just (frameEncodingError, 0x18)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.2
-- # Upon receipt of an increased Retire Prior To field, the peer MUST
-- # stop using the corresponding connection IDs and retire them with
-- # RETIRE_CONNECTION_ID frames before adding the newly provided
-- # connection ID to the set of active connection IDs.
retirePriorTo :: Property
retirePriorTo =
  let (c1, _) = feed (packets [new 1 0, new 2 0, new 3 0]) client
      (c2, o2) = feed [to 0 3 [new 4 2]] c1
  in conjoin
       [ closeOf o2 === Nothing
       , retires o2 === [0, 1]
       , connPeerId c1 === ours
       , connPeerId c2 === peerId' 2
         -- the frame itself goes to the new one
       , [ B.take 8 (B.drop 1 (outHeader p)) | Transmit _ ds <- o2, OutDatagram ps <- ds, p <- ps ] === [bytesOf (peerId' 2)]
       , I.peerCounts (connPeerIds c2) === (3, 2, 1)
         -- one retired that comes again is not taken again
       , retires (snd (feed [to 0 4 [new 1 0]] c2)) === []
       , I.peerCounts (connPeerIds (fst (feed [to 0 4 [new 1 0]] c2))) === (3, 2, 1) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.2
-- # Once a
-- # client has received a valid Initial packet from the server, it MUST
-- # discard any subsequent packet it receives on that connection with a
-- # different Source Connection ID.
handshakeSource :: Property
handshakeSource =
  let (c1, _) = feed [to 0 0 [new 1 1]] client
      from c i = admitPacket c path 1200 (bytesOf clientScid) (Packet Handshake (bytesOf clientScid) (bytesOf i) B.empty 0 0)
  in conjoin
       [ connPeerId c1 === peerId' 1
       , from client ours === Unmask (KeyId 3), from c1 ours === Unmask (KeyId 3)
       , from client (peerId' 1) === Refuse WrongConnectionId, from c1 (peerId' 1) === Refuse WrongConnectionId ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.15
-- # An endpoint that receives a NEW_CONNECTION_ID frame with a sequence
-- # number smaller than the Retire Prior To field of a previously
-- # received NEW_CONNECTION_ID frame MUST send a corresponding
-- # RETIRE_CONNECTION_ID frame that retires the newly received connection
-- # ID, unless it has already done so for that sequence number.
lateIssue :: Property
lateIssue =
  let (c1, o1) = feed [to 0 0 [new 3 3]] client
      (c2, o2) = feed [to 0 1 [new 1 0]] c1
      (_, o3) = feed [to 0 2 [new 1 0]] c2
  in conjoin [ retires o1 === [0], retires o2 === [1], retires o3 === [], connPeerId c2 === peerId' 3
             , I.peerCounts (connPeerIds c2) === (1, 2, 1) ]

smallerPrior :: Property
smallerPrior =
  let (c1, _) = feed [to 0 0 [new 2 2]] client
      (c2, o2) = feed [to 0 1 [new 3 1], to 0 2 [new 1 1]] c1
  in conjoin [ closeOf o2 === Nothing, retires o2 === [1], connPeerId c2 === peerId' 2, I.peerCounts (connPeerIds c2) === (2, 2, 1) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # Likewise, retired connection IDs are sent in
-- #    RETIRE_CONNECTION_ID frames and retransmitted if the packet
-- #    containing them is lost.
retireLost :: Property
retireLost =
  let (c1, o1) = feed [to 0 0 [new 1 1]] client
      carrier = maximum (0 : map fst (sentPackets o1))
      (c2, o2) = feed [ Probe k | k <- [1 .. 4] ] c1
      lastSent = maximum (0 : map fst (sentPackets o2))
      (c3, o3) = feedAt (after 10) [to 0 1 [ackOf lastSent]] c2
      (c4, o4) = feedAt (after 10) [to 0 1 [ackOf carrier], to 0 2 [ackOf lastSent]] c2
      third = maximum (0 : map fst (sentPackets o3))
      (c5, _) = feedAt (after 20) [to 0 2 [ackOf third]] c3
  in conjoin
       [ retires o1 === [0], retires o3 === [0], I.peerCounts (connPeerIds c3) === (1, 1, 1)
       , retires o4 === [], I.peerCounts (connPeerIds c4) === (1, 0, 1), I.peerCounts (connPeerIds c5) === (1, 0, 1)
         -- lost after it was acknowledged: owed no more
       , I.retiring (I.retireLost 0 (connPeerIds c4)) === [] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.2
-- # An endpoint SHOULD limit the number of connection IDs it has retired
-- # locally for which RETIRE_CONNECTION_ID frames have not yet been
-- # acknowledged.
retireBound :: Property
retireBound = conjoin
  [ issues [ new n n | n <- [1 .. 8] ] === Nothing
  , issues [ new n n | n <- [1 .. 9] ] === Just (connectionIdLimitError, 0x18) ]

-- | Numbers with gaps, each retired by the next and its retirement
-- acknowledged.
rangeBound :: Property
rangeBound = conjoin [ go 16 === Right (1, 0, 16), either (Left . (\(I.Fault e _) -> e)) (Right . I.peerCounts) (retiredTo 17) === Left connectionIdLimitError ]
  where
    go n = either (\(I.Fault e _) -> Left e) (Right . I.peerCounts) (retiredTo n)
    retiredTo n = foldl one (Right (I.newPeers 4 ours Nothing Nothing)) [1 .. n]
    one acc k = do
      p <- acc >>= I.peerIssued (2 * k) (2 * k) (cid (fromIntegral (0x40 + k))) (tok (fromIntegral (0x40 + k)))
      pure (foldr I.retireAcked p (I.retiring p))

-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
-- # If the preferred_address transport
-- # parameter is sent, the sequence number of the supplied connection ID
-- # is 1.
preferred :: Property
preferred =
  let address = B.concat [ B.replicate 24 0, B.singleton 8, bytesOf (peerId' 1), B.replicate 16 0xa1 ]
      (c, _) = clientWith clientScid B.empty (\tp -> tp { tpPreferredAddress = Just address })
  in conjoin
       [ I.peerCounts (connPeerIds c) === (2, 0, 0)
       , connPeerId c === ours
       , closeOf (snd (feed [to 0 0 [new 1 0]] c)) === Nothing
       , closeOf (snd (feed [to 0 0 [NewConnectionId 1 0 (B.replicate 8 0x77) (B.replicate 16 0x77)]] c)) === Just (protocolViolation, 0x18)
       , closeOf (snd (feed [to 0 0 [new 2 0], to 0 1 [new 3 0], to 0 2 [new 4 0]] c)) === Just (connectionIdLimitError, 0x18) ]

-- | A peer that keeps to our limit: no number is 4 or more above its
-- frame's Retire Prior To, which never falls. Its frames come in any
-- order near their own, some twice; ours are acknowledged at once.
honest :: Property
honest = forAll plan $ \frames ->
  let go (p, retired) (n, prior) = case I.peerIssued n prior (idOf n) (tokenOf n) p of
        Left f -> Left (show (n, prior, f))
        Right p' -> let r = I.retiring p' in Right (foldr I.retireAcked p' r, retired ++ r)
      final = maximum (0 : map snd frames)
      seen = 0 : map fst frames
  in case foldl (\acc f -> acc >>= (`go` f)) (Right (I.newPeers 4 ours Nothing Nothing, [])) frames of
       Left why -> counterexample why False
       Right (p, retired) -> conjoin
         [ sort retired === [ n | n <- dedup (sort seen), n < final ]
         , counterexample (show (I.spare [] p)) (I.spare [] p === listToMaybe (sort (filter (>= final) seen))) ]
  where
    dedup (a : b : r) | a == b = dedup (b : r)
    dedup (a : r) = a : dedup r
    dedup [] = []
    plan = do
      steps <- resize 40 (listOf (frequency [(2, pure 0), (2, pure 1), (1, choose (2, 4))]))
      let numbered = go 0 (zip [1 ..] steps)
          go _ [] = []
          go prior ((n, up) : rest) = let prior' = min n (max (prior + up) (n - min n 3)) in (n, prior') : go prior' rest
      keyed <- mapM (\(k, f) -> do
                        twice <- frequency [(3, pure 1), (1, pure 2)]
                        ds <- vectorOf twice (choose (0, 4))
                        pure [ (k + d, f) | d <- ds ]) (zip [0 :: Int ..] numbered)
      pure (map snd (sortOnFst (concat keyed)))
    sortOnFst xs = [ x | k <- dedup (sort (map fst xs)), x@(k', _) <- xs, k' == k ]

idOf :: Word64 -> ConnectionId
idOf n = ConnectionId (B.pack [0x60, fromIntegral n])

tokenOf :: Word64 -> ResetToken
tokenOf n = ResetToken (B.replicate 15 0xa0 <> B.singleton (fromIntegral n))

bounded :: Property
bounded = forAll (resize 60 (listOf ((,,) <$> choose (0, 40) <*> choose (0, 40) <*> arbitrary))) $ \ops ->
  let states p [] = [p]
      states p ((a, b, ack) : rest) = p : case I.peerIssued (max a b) (min a b) (idOf (max a b)) (tokenOf (max a b)) p of
        Left _ -> []   -- closed
        Right p' -> states (foldr (if ack then I.retireAcked else I.retireSent) p' (I.retiring p')) rest
  in conjoin
       [ counterexample (show p) (live <= 4 && owed <= 8 && ranges <= I.maxRetiredRanges && isJust (I.spare [] p))
       | p <- states (I.newPeers 4 ours Nothing Nothing) ops, let (live, owed, ranges) = I.peerCounts p ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.4
-- # It is RECOMMENDED that
-- # endpoints set the spin bit to a random value either chosen
-- # independently for each packet or chosen independently for each
-- # connection ID.
spinBit :: Property
spinBit = conjoin [ spins (B.pack [1, 0, 1]) === [False, True, False, True]
                  , counterexample "kept without entropy" (spins (B.pack [1]) === [False, True, True, True]) ]
  where
    spins entropy =
      let c0 = fst (clientWith clientScid entropy id)
          outs = snd (feed ([Probe 1] ++ packets [new 1 1, new 2 2, new 3 3]) c0)
      in [ B.head (outHeader p) `div` 32 `mod` 2 == 1
         | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps, outKey p == KeyId 6 ]

------------------------------------------------------------------------
-- Stateless resets

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # An endpoint MUST NOT check for any stateless reset tokens associated
-- # with connection IDs it has not used or for connection IDs that have
-- # been retired.
tokens :: Property
tokens =
  let (c0, o0) = clientWith clientScid B.empty id
      (c1, o1) = feed [to 0 0 [new 1 0]] c0
      (c2, o2) = feed [to 0 1 [new 2 1]] c1
      (s0, os0) = serverWith clientScid id
      (s1, os1) = feed [to 0 0 [new 1 1]] s0
  in conjoin
       [ connResetTokens path c0 === [tok 0x55], [ e | e@PeerToken {} <- toEndpoint o0 ] === [PeerToken path (tok 0x55) True]
       , connResetTokens path c1 === [tok 0x55], toEndpoint o1 === []
       , connResetTokens path c2 === [peerToken 1]
       , toEndpoint o2 === [PeerToken path (tok 0x55) False, PeerToken path (peerToken 1) True]
         -- a client's first ID has none
       , connResetTokens path s0 === [], [ e | e@PeerToken {} <- toEndpoint os0 ] === []
       , connResetTokens path s1 === [peerToken 1], toEndpoint os1 === [PeerToken path (peerToken 1) True]
         -- before the handshake is complete
       , connResetTokens path (either error fst (newClient defaultConnSettings t0 (ClientStart path original clientScid "localhost" False B.empty))) === [] ]

resetDrains :: Property
resetDrains =
  let (c1, o1) = feed [Probe 1, PeerReset] client
      (c2, o2) = feed [Probe 2, to 0 0 [Ping], PeerReset] c1
      end = [ t | DrainingUntil t <- o1 ]
      (c3, o3) = feedAt (after 100000) [Timeout] c2
      -- from closing, the reason stays our close's
      (k1, _) = feed [Shutdown 7 "bye"] client
      (k2, ok2) = feed [PeerReset] k1
      (_, ok3) = feedAt (after 100000) [Timeout] k2
  in conjoin
       [ connState c1 === Draining, length end === 1, connResetTokens path c1 === []
       , [ () | Transmit {} <- o2 ] ++ [ () | SealClose _ <- o1 ++ o2 ] ++ [ () | SendClose _ <- o1 ++ o2 ] === []
       , connState c3 === Ended, [ r | Closed r <- o3 ] === [ResetByPeer]
       , connState k2 === Draining, [ () | SendClose _ <- ok2 ] === []
       , [ r | Closed r <- ok3 ] === [ClosedByUs (ApplicationCode 7) "bye"] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # If the last 16 bytes of the datagram are identical in value to a
-- # stateless reset token, the endpoint MUST enter the draining period
-- # and not send any further packets on this connection.
matching :: Property
matching = forAll (vectorOf 16 arbitrary) $ \ws -> forAll (choose (0, 15 :: Int)) $ \i -> forAll (choose (0, 7 :: Int)) $ \bit ->
  let t = B.pack ws
      other = B.pack [ if j == i then w + 2 ^ bit else w | (j, w) <- zip [0 ..] ws ]
  in conjoin
       [ I.resetMatches t [ResetToken t] === True
       , I.resetMatches t [ResetToken other, ResetToken t] === True
       , I.resetMatches t [ResetToken t, ResetToken other] === True
       , I.resetMatches t [ResetToken other] === False
       , I.resetMatches t [] === False
       , I.resetMatches (B.take 15 t) [ResetToken t] === False ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3
-- # To achieve that end,
-- # the endpoint SHOULD ensure that all packets it sends are at least 22
-- # bytes longer than the minimum connection ID length that it requests
-- # the peer to include in its packets, adding PADDING frames as
-- # necessary.
thirtyOctets :: Property
thirtyOctets =
  let (s0, o0) = serverWith (ConnectionId B.empty) id
      (s1, o1) = feed [Probe 1] s0
      -- an ACK alone, after its delay
      (s2, _) = feed [to 0 0 [Ping]] s1
      (s3, o3) = feedAt (after 20) [Timeout] s2
      -- a longer one keeps its short delay
      (_, o4) = feedAt (after 21) ([ to 0 n [Padding 1] | n <- [100, 200, 300] ] ++ [to 0 400 [Ping]]) s3
      (_, o5) = feed [Shutdown 7 B.empty] s0
      sizes outs = [ datagramSize d | Transmit _ ds <- outs, d <- ds ]
      closes = [ d | SealClose d <- o5 ]
  in conjoin
       [ sizes o0 === [30], sentFrames o0 === [Padding 11, HandshakeDone]
       , sizes o1 === [30], sentFrames o1 === [Padding 11, Ping]
       , sizes o3 === [30]
       , counterexample (show (sentFrames o3)) ([ (l, d, rs) | Ack l d rs _ <- sentFrames o3 ] === [(0, 2500, [(0, 0)])])
       , length (sentFrames o3) === 1
       , counterexample (show (sentFrames o4)) (sizes o4 === [36] .&&. [ (l, length rs) | Ack l _ rs _ <- sentFrames o4 ] === [(400, 5)] .&&. length (sentFrames o4) === 1)
       , map datagramSize closes === [30]
       , isNothing (closeOf (o0 ++ o1 ++ o3 ++ o4)) === True ]

-- | A server whose client's ID is empty and whose address is not
-- validated, allowed as many octets as came: an ACK alone, of 23 octets
-- before it is lengthened, waits for room for the 30.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1
-- # Prior to validating the client address, servers MUST NOT send more
-- # than three times as many bytes as the number of bytes they have
-- # received.
noRoom :: Property
noRoom = conjoin
  [ counterexample (show left) $ conjoin
      [ sentFrames o0 === [], sizes o1 === [30], connAllowance c2 === left
      , counterexample "the ACK" (sizes o3 === [ 30 | left >= 36 ])
      , counterexample "and once there is room" (sizes (o3 ++ o4) === [30]) ]
  | left <- [20 .. 40]
  , let (s0, o0) = feed [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
                        , Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)]
                        , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                              , TlsDone hq (encodeTransportParameters defaultTransportParameters { tpInitialSourceConnectionId = Just B.empty } []) ] ]
                    (fst (newConn defaultConnSettings { csAmplification = 1 } t0
                            (NewConn path (ours, tok 0x55) original Nothing (ConnectionId B.empty) False False B.empty)))
        -- HANDSHAKE_DONE goes, and leaves 6
        (s1, o1) = feed [DatagramArrived path 36] s0
        (c2, _) = feed [DatagramArrived path (left - 6), to 0 0 [Ping]] s1
        (c3, o3) = feedAt (after 26) [Timeout] c2
        (_, o4) = feedAt (after 27) [DatagramArrived path 40, Timeout] c3 ]
  where sizes outs = [ datagramSize d | Transmit _ ds <- outs, d <- ds ]
