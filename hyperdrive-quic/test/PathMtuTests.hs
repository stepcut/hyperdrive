{-# LANGUAGE OverloadedStrings #-}
-- | Path MTU probing (step 4, part 4e, docs/quic-design.md): the search
-- of 'Hyperdrive.QUIC.PathMtu' on its own, and the probes a connection
-- sends for it.
module PathMtuTests (pathMtuTests) where

import Control.Exception (evaluate)
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.List (sort, unfoldr)
import Data.Word (Word64, Word8)
import qualified Hyperdrive.QUIC.Congestion as CC
import Hyperdrive.QUIC.Congestion (SendStop(..))
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types hiding (StopSending)
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (PacketType(..))
import Hyperdrive.QUIC.PathMtu
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)
import Thunks (thunkPaths)

pathMtuTests :: TestTree
pathMtuTests = testGroup "path MTU probing (step 4, part 4e)"
  [ testGroup "the search"
    [ testProperty "the sizes tried: each family's, the peer's limit and ours, largest first" (once sizesTried)
    , testProperty "one probe at a time; the third loss of a size gives it up" (once searchLosses)
    , testProperty "an acknowledged size ends the search; a larger one's late ACK, a smaller in flight" (once searchAcked)
    , testProperty "a new search: a probe sent before it says nothing" (once searchAgain)
    , testProperty "a fall: 1200, the sizes again, and none of them for 60 s" (once searchFall)
    , testProperty "what a loss event says of the path; a large packet's ACK takes it back" (once searchEvents)
    , testProperty "a refused size: it and all above it given up" (once searchRefused)
    , testProperty "every transition leaves no thunk" (once searchNoThunks)
    ]
  , testGroup "the connection"
    [ testProperty "a probe: one 1-RTT packet, a PING and PADDING, of the size exactly, without the ACK due" (once probeContent)
    , testProperty "none before 30 packet numbers are used, nor a second while one is in flight" (once probeWhen)
    , testProperty "none before the handshake is confirmed: a client's, at HANDSHAKE_DONE" (once probeConfirmed)
    , testProperty "none while a PTO has expired; the ACK that ends it lets one go" (once probePto)
    , testProperty "the peer's max_udp_payload_size and our own limit; 1200 sends none" (once probeLimits)
    , testProperty "the window admits the probe's own size, and one held is not owed" (once probeWindow)
    , testProperty "the pacer's tokens admit the probe's own size; it spends them" (once probeTokens)
    , testProperty "it counts in the burst" (once probeBurst)
    , testProperty "the count backstop holds it" (once probeRecords)
    , testProperty "acknowledged: every full datagram at the new size, and not before" (once probeAcknowledged)
    , testProperty "every probe lost, three of a size: the window and ssthresh as they were, nothing sent again" (once probesLost)
    , testProperty "a lost probe's late ACK gives its size" (once probeLate)
    , testProperty "a PTO with the probe alone in flight: a small packet" (once probeAloneInFlight)
    , testProperty "it arms the PTO from its own sending" (once probeArmsPto)
    , testProperty "a PTO's first packet passes over it, and sends the data after it again" (once probeNotTaken)
    , testProperty "its ACK is an RTT sample, and grows the window if the send stopped at it" (once probeSampled)
    , testProperty "it ends a run of packets of ACKs alone, as a PING would" (once probeEndsRun)
    , testProperty "a skipped packet number is taken by the probe that follows it" (once probeSkips)
    ]
  , testGroup "a path that shrinks (part 4e-ii)"
    [ testProperty "the third PTO in a row: its probes at 1200, the window left to the next ACK" (once fallAtPto)
    , testProperty "what the large packets carried is sent again, once, at 1200" (once fallResends)
    , testProperty "four loss events in a row of large packets alone" (once fallAtBursts)
    , testProperty "no fall: one large packet arriving in each event" (once congestedNoFall)
    , testProperty "an ACK-only packet lost in the events is passed over; a small one in flight ends the row" (once fallSmall)
    , testProperty "a late ACK of a large packet ends the row" (once fallLate)
    , testProperty "no probe for 60 s, then one" (once fallRests)
    , testProperty "a refused probe: its size given up at once, the next tried, no loss" (once refusedProbe)
    , testProperty "a refused datagram: out of flight, no loss, its data again at 1200" (once refusedLarge)
    , testProperty "a refused datagram of 1200 or less: NO_VIABLE_PATH" (once refusedSmall)
    , testProperty "a refusal once closing changes nothing" (once refusedClosing)
    , testProperty "an ACK of a refused packet is an error; a second refusal is passed over" (once refusedAcked)
    , testProperty "the timer is set again without a refused packet" (once refusedTimer)
    , testProperty "a size refused above the path's is no fall" (once refusedAbove)
    , testProperty "a refused packet whose data a PTO's probe sent again: not owed twice" (once refusedTaken)
    , testProperty "three PTOs during a search at 1200: no fall, no rest" (once fallAtFloor)
    , testProperty "a lost probe's ACK after a fall: the size stays" (once fallLateProbe)
    ]
  ]

------------------------------------------------------------------------
-- The search

v4, v6, mapped :: IP
v4 = IPv4 0x7f000001
v6 = IPv6 0x20010db800000000 1
mapped = IPv6 0 0xffff7f000001

sizesTried :: Property
sizesTried = conjoin
  [ counterexample "IPv4" (probeSizes v4 65527 1472 === [1472, 1464, 1392, 1352, 1252])
  , counterexample "IPv6: 1280 less its headers is 1232" (probeSizes v6 65527 1472 === [1452, 1444, 1372, 1332, 1232])
  , counterexample "IPv4-mapped, as IPv4" (probeSizes mapped 65527 1472 === probeSizes v4 65527 1472)
  , counterexample "an IPv6 address like a mapped one, but for its high half" (probeSizes (IPv6 1 0xffff7f000001) 65527 1472 === probeSizes v6 65527 1472)
  , counterexample "a peer at 1350" (probeSizes v4 1350 1472 === [1350, 1252])
  , counterexample "ours at 1350" (probeSizes v4 65527 1350 === [1350, 1252])
  , counterexample "a peer at 1200, or ours: nothing to gain" (probeSizes v4 1200 1472 ++ probeSizes v4 65527 1200 === [])
  , counterexample "one octet more is" (probeSizes v4 1201 1472 === [1201])
  , counterexample "the largest limit a peer can state" (probeSizes v4 maxBound 1472 === probeSizes v4 65527 1472) ]

-- | Two sizes to try, from packet number 30.
searching :: PathMtu
searching = search [1472, 1252] 30 newPathMtu

searchLosses :: Property
searchLosses =
  let sendLose pn pm = maybe pm (\size -> probeLost pn (probeSent pn size pm)) (nextProbe t0 pm)
      tried = unfoldr (\(pn, pm) -> (\size -> (size, (pn + 1, sendLose pn pm))) <$> nextProbe t0 pm) (30, searching)
      out = probeSent 30 1472 searching
  in conjoin
       [ counterexample "before a search" (nextProbe t0 newPathMtu === Nothing)
       , counterexample "one in flight" (nextProbe t0 out === Nothing)
       , counterexample "another packet's loss" (probeLost 29 out === out)
       , counterexample "three of each, then none" (tried === [1472, 1472, 1472, 1252, 1252, 1252])
       , counterexample "the size as it was" (pmSize (foldl' (flip sendLose) searching [30 .. 35]) === 1200) ]

searchAcked :: Property
searchAcked =
  let found = probeAcked 30 1472 (probeSent 30 1472 searching)
      -- the third loss of 1472 was of packet 32; 33 is at 1252
      smaller = probeSent 33 1252 (foldl' (\pm pn -> probeLost pn (probeSent pn 1472 pm)) searching [30 .. 32])
      late = probeAcked 32 1472 smaller
  in conjoin
       [ counterexample "found" ((pmSize found, pmOut found, nextProbe t0 found) === (1472, Nothing, Nothing))
       , counterexample "1252 in flight" (pmOut smaller === Just (33, 1252))
       , counterexample "1472's late ACK: its size, 1252 still in flight" ((pmSize late, pmOut late) === (1472, Just (33, 1252)))
       , counterexample "1252 then acknowledged: no fall" (let pm = probeAcked 33 1252 late in (pmSize pm, pmOut pm, nextProbe t0 pm) === (1472, Nothing, Nothing))
       , counterexample "1252 then lost: no more tried" (let pm = probeLost 33 late in (pmSize pm, pmOut pm, nextProbe t0 pm) === (1472, Nothing, Nothing)) ]

searchAgain :: Property
searchAgain =
  let out = probeSent 30 1472 searching
      second = search [1452] 40 out
  in conjoin
       [ counterexample "starts over" ((pmOut second, nextProbe t0 second, pmLosses second) === (Nothing, Just 1452, 0))
       , counterexample "an earlier probe's ACK" (probeAcked 39 1472 second === second)
       , counterexample "one from its first number on" (pmSize (probeAcked 40 1452 second) === 1452) ]

searchFall :: Property
searchFall =
  let found = probeAcked 30 1472 (probeSent 30 1472 searching)
      fell = fall t0 [1472, 1252] 50 found { pmBursts = 3 }
  in conjoin
       [ counterexample "1200, the sizes, no event counted" ((pmSize fell, pmList fell, pmBursts fell) === (1200, [1472, 1252], 0))
       , counterexample "a nanosecond early" (nextProbe (atMs 60000 `minus` 1) fell === Nothing)
       , counterexample "at 60 s" (nextProbe (atMs 60000) fell === Just 1472)
       , counterexample "a probe's ACK from before it" (probeAcked 49 1472 fell === fell)
       , counterexample "a probe in flight is forgotten" (pmOut (fall t0 [1472] 50 (probeSent 30 1472 searching)) === Nothing) ]
  where minus (Time t) n = Time (t - n)

searchEvents :: Property
searchEvents =
  let found = largeAcked 40 (probeAcked 30 1472 (probeSent 30 1472 searching)) { pmBursts = 2 }
      after lost = pmBursts (lossEvent lost found)
      twice = found { pmBursts = 2 }
      says lost = pmBursts (lossEvent lost twice)
  in conjoin
       [ counterexample "an ACK of a newer one ends the row" (pmBursts found === 0)
       , counterexample "of an older, or the same, does not" (map (\pn -> pmBursts (largeAcked pn twice)) [39, 40, 41] === [2, 2, 0])
       , counterexample "the newest stays" (map (\pn -> pmLargeAcked (largeAcked pn twice)) [39, 41] === [Just 40, Just 41])
       , counterexample "large, one of them newer" (after [(39, 1472), (41, 1201)] === 1 .&&. says [(41, 1472)] === 3)
       , counterexample "none newer" (says [(39, 1472), (40, 1472)] === 0)
       , counterexample "one of 1200" (says [(41, 1472), (42, 1200)] === 0)
       , counterexample "nothing in flight lost" (says [] === 2)
       , counterexample "no large packet acknowledged yet" (pmBursts (lossEvent [(1, 1472)] twice { pmLargeAcked = Nothing }) === 3)
       , counterexample "at 1200" (let pm = searching in lossEvent [(41, 1472)] pm === pm) ]

searchRefused :: Property
searchRefused =
  let out = (probeSent 30 1472 (search [1472, 1464, 1252] 30 newPathMtu)) { pmLosses = 1 }
      look pm = (pmList pm, pmOut pm, pmLosses pm)
  in conjoin
       [ counterexample "the probe's own" (look (refused 1472 out) === ([1464, 1252], Nothing, 0))
       , counterexample "a smaller than the probe in flight" (look (refused 1300 out) === ([1252], Nothing, 0))
       , counterexample "a larger than the probe in flight" (pmOut (refused 1473 out) === Just (30, 1472))
       , counterexample "none left" (nextProbe t0 (refused 1252 out) === Nothing) ]

searchNoThunks :: Property
searchNoThunks = ioProperty $ do
  start <- evaluate (search (probeSizes v4 65527 1472) 30 newPathMtu)
  out <- evaluate (probeSent 30 1472 start)
  lost <- evaluate (probeLost 30 out)
  gone <- evaluate (foldl' (\pm pn -> probeLost pn (probeSent pn 1472 pm)) start [30 .. 32])
  found <- evaluate (probeAcked 30 1472 out)
  fell <- evaluate (fall t0 (probeSizes v4 65527 1472) 40 found)
  large <- evaluate (largeAcked 41 found)
  counted <- evaluate (lossEvent [(42, 1472)] large)
  cut <- evaluate (refused 1400 fell)
  paths <- mapM thunkPaths [start, out, lost, gone, found, fell, large, counted, cut]
  held <- evaluate (connPathMtu (fst (feed [ping] (ready probing)))) >>= thunkPaths
  pure (paths ++ [held] === replicate 10 [])

------------------------------------------------------------------------
-- The connection

t0 :: Time
t0 = Time 1000000000

atMs :: Word64 -> Time
atMs ms = addDuration t0 (milliseconds ms)

cid :: Word8 -> ConnectionId
cid n = ConnectionId (B.replicate 8 n)

ours, original, peerId :: ConnectionId
ours = cid 0x11
original = cid 0x22
peerId = cid 0x33

path :: PathInfo
path = PathInfo (Address v4 4433) (Address v4 50000)

feedAt :: Time -> [Input] -> Conn -> (Conn, [Output])
feedAt t ins c0 = foldl' (\(c, outs) i -> let (c', o) = step t i c in (c', outs ++ o)) (c0, []) ins

feed :: [Input] -> Conn -> (Conn, [Output])
feed = feedAt t0

-- | A 1-RTT packet from the peer, numbered.
oneRtt :: Word64 -> [Frame] -> Input
oneRtt n fs = PacketOpened path (Opening ApplicationSpace n Current 0x40 (ConnectionId B.empty) 0) (encodeFrames fs)

-- | The peer's packet of this number, acknowledging all of ours up to
-- the last given but those of the list.
ackBut :: Word64 -> Word64 -> [Word64] -> Input
ackBut n top missing = oneRtt n [Ack (maximum (map snd ranges)) 0 ranges Nothing]
  where
    ranges = foldl' add [] (filter (`notElem` missing) [0 .. top])
    add ((lo, hi) : rest) pn | pn == hi + 1 = (lo, pn) : rest
    add rs pn = (pn, pn) : rs

ping :: Input
ping = Probe 0

-- | Settings that probe, up to Ethernet's 1472.
probing :: ConnSettings
probing = defaultConnSettings { csMaxDatagram = 1472, csHandshakeTimeout = Nothing }

-- | A confirmed server: its HANDSHAKE_DONE is 1-RTT packet 0. Its
-- client's stream 0 is open for writing.
serverWith :: ConnSettings -> ByteString -> (TransportParameters -> TransportParameters) -> Conn
serverWith st entropy f = fst (feed
  [ Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
        , TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3) ]
  , PacketOpened path (Opening HandshakeSpace 0 Current 0xe0 peerId 0) (encodeFrames [Ping])
  , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
        , TlsDone "hq-interop" (encodeTransportParameters (f params) []) ]
  , oneRtt 0 [Stream 0 0 "GET" True] ]
  (fst (newConn st t0 (NewConn path (ours, ResetToken (B.replicate 16 0x55)) original Nothing peerId True False entropy))))
  where
    params = defaultTransportParameters { tpInitialSourceConnectionId = Just (let ConnectionId b = peerId in b)
                                        , tpInitialMaxData = 10485760, tpInitialMaxStreamDataBidiLocal = 10485760 }

nextNumber :: Conn -> Word64
nextNumber = S.nextPacketNumber . connSpace ApplicationSpace

-- | PINGs, one a step, until the packet number given is the next.
upTo :: Word64 -> Conn -> Conn
upTo n = until ((>= n) . nextNumber) (fst . feed [ping])

-- | A server whose next step may send its first probe, as packet 30.
ready :: ConnSettings -> Conn
ready st = upTo 30 (serverWith st B.empty id)

datagramsOf :: [Output] -> [OutDatagram]
datagramsOf outs = [ d | Transmit _ ds <- outs, d <- ds ]

sizes :: [Output] -> [Int]
sizes = map datagramSize . datagramsOf

-- | The probes sent: their packet number and size, from the octets.
probesIn :: [Output] -> [(Word64, Int)]
probesIn outs = [ (outNumber p, datagramSize d) | d@(OutDatagram [p]) <- datagramsOf outs, datagramSize d > 1200, B.all (== 0) (B.drop 1 (outPayload p)) ]

window :: Conn -> Int
window = CC.ccWindow . R.congestion . connRecovery

octets :: Int -> ByteString
octets n = B.replicate n 7

-- | The client's packets 0 and 1 are acknowledged by packet 29, an ACK
-- alone; packet 3, past a gap, makes an ACK due in the probe's step: it
-- goes after the probe, not in it.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.4
-- # Endpoints could limit the content of PMTU probes to PING and PADDING
-- # frames, since packets that are larger than the current maximum
-- # datagram size are more likely to be dropped by the network.
probeContent :: Property
probeContent =
  let (c0, _) = feed [oneRtt 1 [Ping]] (upTo 29 (serverWith probing B.empty id))
      (c, o) = feed [oneRtt 3 [Ping]] c0
      isAck f = case f of
        Ack {} -> True
        _ -> False
  in counterexample (show (sizes o)) $ conjoin
       [ counterexample "packet 30 next" (nextNumber c0 === 30)
       , case datagramsOf o of
           [d@(OutDatagram [p]), OutDatagram [q]] -> conjoin
             [ counterexample "1472 octets" (datagramSize d === 1472)
             , counterexample "1-RTT, packet 30" ((outKey p, outNumber p) === (KeyId 6, 30))
             , counterexample "a PING, then PADDING" (B.take 1 (outPayload p) === B.pack [1] .&&. B.all (== 0) (B.drop 1 (outPayload p)))
             , counterexample "the ACK after it" (fmap (any isAck) (either (const Nothing) Just (decodeFrames OneRtt (outPayload q))) === Just True) ]
           ds -> counterexample ("not two datagrams of a packet: " ++ show (length ds)) False
       , counterexample "the probe in flight" (pmOut (connPathMtu c) === Just (30, 1472)) ]

probeWhen :: Property
probeWhen =
  let (c1, o1) = feed [ping] (upTo 29 (serverWith probing B.empty id))
      (c2, o2) = feed [ping] c1
      (_, o3) = feed (replicate 20 ping) c2
  in conjoin
       [ counterexample "number 29 is a PING's" (probesIn o1 === [] .&&. nextNumber c1 === 30)
       , counterexample "30 is a probe's, before the PING" (probesIn o2 === [(30, 1472)] .&&. nextNumber c2 === 32)
       , counterexample "one in flight" (probesIn o3 === []) ]

probeConfirmed :: Property
probeConfirmed =
  let st = probing { csMtuProbeAfter = 0 }
      start = either error fst (newClient st t0 (ClientStart path original peerId "localhost" False B.empty))
      ConnectionId oursId = ours
      ConnectionId originalId = original
      params = defaultTransportParameters { tpInitialSourceConnectionId = Just oursId, tpOriginalDestinationConnectionId = Just originalId }
      (c1, o1) = feed
        [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
        , PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Ping])
        , Tls [TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)]
        , Tls [ TlsKeys ApplicationSpace Read (KeyId 5), TlsKeys ApplicationSpace Write (KeyId 6)
              , TlsDone "hq-interop" (encodeTransportParameters params []) ]
        , ping, ping ] start
      (c2, o2) = feed [oneRtt 0 [HandshakeDone]] c1
  in conjoin
       [ counterexample "complete" (connState c1 === Complete .&&. probesIn o1 === [])
       , counterexample "confirmed" (connState c2 === Confirmed .&&. map snd (probesIn o2) === [1472]) ]

probePto :: Property
probePto =
  let (c1, o1) = feedAt (atMs 1500) [Timeout, ping, ping] (ready probing)
      (_, o2) = feedAt (atMs 1510) [ackBut 1 (nextNumber c1 - 1) []] c1
  in conjoin
       [ counterexample "a PTO" (R.ptoCount (connRecovery c1) === 1)
       , counterexample "none" (probesIn o1 === [] .&&. property (not (null (datagramsOf o1))))
       , counterexample "after the ACK" (map snd (probesIn o2) === [1472]) ]

probeLimits :: Property
probeLimits =
  let firstOf st f = map snd (probesIn (snd (feed [ping] (upTo 30 (serverWith st B.empty f)))))
      peerAt n = firstOf probing (\tp -> tp { tpMaxUdpPayloadSize = n })
  in conjoin
       [ peerAt 1300 === [1300], peerAt 1200 === [], peerAt 1500 === [1472]
       , firstOf probing { csMaxDatagram = 1400 } id === [1400]
       , counterexample "the default" (firstOf defaultConnSettings id === []) ]

-- | A window with room for a datagram of 1200 octets but not for the
-- probe; an octet more admits it. Held, it is no reason a send stopped,
-- and sets no timer.
probeWindow :: Property
probeWindow =
  let flying = S.bytesInFlight (connSpace ApplicationSpace (ready probing))
      with w = ready probing { csInitialWindow = Just w }
      look w = feed [Timeout] (with w)
      (short, o1) = look (flying + 1471)
      (_, o0) = feed [Timeout] (ready probing { csInitialWindow = Just (flying + 1471), csMaxDatagram = 1200 })
      (_, o2) = look (flying + 1472)
      (_, o3) = feed [StreamSend (StreamId 0) [octets 6000] False] (with (flying + 1471))
  in conjoin
       [ counterexample "an octet short" (probesIn o1 === [])
       , counterexample "a datagram of 1200 has room" (sizes o3 === [1200])
       , counterexample "not owed" (connSendStop short === Drained .&&. [ t | Deadline t <- o1 ] === [ t | Deadline t <- o0 ])
       , counterexample "admitted" (probesIn o2 === [(30, 1472)]) ]

-- | Stream data of a size that leaves the tokens wanted once packet 30
-- is next, all at one time, so that none are added.
probeTokens :: Property
probeTokens =
  let tokens = R.pacerTokens . connRecovery
      st = probing { csInitialWindow = Just 1000000 }
      spent n = upTo 30 (fst (feed [StreamSend (StreamId 0) [octets n] False] (serverWith st B.empty id)))
      leaving t = [ c | n <- [8800 .. 9800], let c = spent n, tokens c == t ]
  in case (leaving 1471, leaving 1472) of
       (short : _, enough : _) ->
         let (c1, o1) = feed [Timeout] short
             (c2, o2) = feed [Timeout] enough
         in conjoin
              [ counterexample "an octet short" (probesIn o1 === [] .&&. connSendStop c1 === Drained)
              , counterexample "admitted, the tokens spent" (map snd (probesIn o2) === [1472] .&&. tokens c2 === 0) ]
       (a, b) -> counterexample ("no fixture: " ++ show (length (take 1 a), length (take 1 b))) False

-- | With pacing off a send is at most 12,000 octets: once an ACK has
-- opened the window past that, the probe and eight datagrams of 1200.
probeBurst :: Property
probeBurst =
  let (c1, o1) = feed [StreamSend (StreamId 0) [octets 60000] False] (serverWith probing { csPacing = False, csMtuProbeAfter = 10 } B.empty id)
      (c2, o2) = feed [ackBut 1 (nextNumber c1 - 1) []] c1
  in conjoin
       [ counterexample "nine, the window full" (sizes o1 === replicate 9 1200 .&&. connSendStop c1 === Window)
       , counterexample "the probe and eight" (sizes o2 === 1472 : replicate 8 1200 .&&. connSendStop c2 === Burst) ]

probeRecords :: Property
probeRecords =
  let look n = probesIn (snd (feed [Timeout] (ready probing { csRecordCap = Just n })))
  in conjoin [ counterexample "at the cap" (look 30 === []), counterexample "one under" (look 31 === [(30, 1472)]) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.2
-- # All QUIC
-- # packets that are not sent in a PMTU probe SHOULD be sized to fit
-- # within the maximum datagram size to avoid the datagram being
-- # fragmented or dropped [RFC8085].
probeAcknowledged :: Property
probeAcknowledged =
  let (c1, o1) = feed [put 6000] (ready probing)
      (c2, _) = feed [ackBut 1 (nextNumber c1 - 1) []] c1
      (c3, o3) = feed [put 6000] c2
      full outs = map datagramSize (filter ((> 1100) . datagramSize) (datagramsOf outs))
  in conjoin
       [ counterexample "the probe, then datagrams of 1200" (full o1 === 1472 : replicate 5 1200)
       , counterexample "the size, for the window too" ((pmSize (connPathMtu c2), CC.ccMds (R.congestion (connRecovery c2))) === (1472, 1472))
       , counterexample "datagrams of 1472" (full o3 === replicate 4 1472)
       , counterexample "no probe more" (probesIn o3 === [] .&&. pmList (connPathMtu c3) === []) ]

-- | Each probe lost alone: four PINGs after it, all acknowledged but the
-- probes, three packets past it (RFC 9002 Section 6.1.1).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.4
-- # Loss of
-- # a QUIC packet that is carried in a PMTU probe is therefore not a
-- # reliable indication of congestion and SHOULD NOT trigger a congestion
-- # control reaction; see Item 7 in Section 3 of [DPLPMTUD].
probesLost :: Property
probesLost =
  let (c0, o0) = feed [ping] (ready probing)
      go n c outs seen lost
        | n > 40 = (c, outs, seen)
        | otherwise =
            let lost' = maybe lost ((: lost) . fst) (pmOut (connPathMtu c))
                (c1, o1) = feed (replicate 4 ping) c
                (c2, o2) = feed [ackBut n (nextNumber c1 - 1) lost'] c1
            in go (n + 1) c2 (outs ++ o1 ++ o2) (seen ++ [(window c2, CC.ccSsthresh (R.congestion (connRecovery c2)))]) lost'
      (end, sent, windows) = go 1 c0 o0 [] []
  in conjoin
       [ counterexample "three of each size" (map snd (probesIn sent) === concatMap (replicate 3) [1472, 1464, 1392, 1352, 1252])
       , counterexample "the window and ssthresh" (windows === map (const (window c0, Nothing)) windows)
       , counterexample "still at 1200" (pmSize (connPathMtu end) === 1200)
       , counterexample "only the probes are large" (length (filter (> 100) (sizes sent)) === 15)
       , counterexample "none in flight at the end" (S.bytesInFlight (connSpace ApplicationSpace end) === 0) ]

probeLate :: Property
probeLate =
  let (c1, _) = feed (replicate 5 ping) (ready probing)
      (c2, o2) = feed [ackBut 1 (nextNumber c1 - 1) [30]] c1
      (c3, _) = feed [ackBut 2 (nextNumber c1 - 1) []] c2
  in conjoin
       [ counterexample "lost, and another sent" (pmLosses (connPathMtu c2) === 1 .&&. map snd (probesIn o2) === [1472])
       , counterexample "the size, by the first's ACK" (pmSize (connPathMtu c3) === 1472 .&&. CC.ccMds (R.congestion (connRecovery c3)) === 1472)
       , counterexample "the second still in flight" (fmap Just (probesIn o2) === fmap Just (maybe [] pure (pmOut (connPathMtu c3)))) ]

-- | Nothing is taken from the probe for the PTO's packets, which are
-- small and so can arrive; their ACK shows the probe lost.
probeAloneInFlight :: Property
probeAloneInFlight =
  let (c1, _) = feed [Timeout] (ready probing)
      (c2, _) = feedAt (atMs 10) [ackBut 1 29 []] c1
      (c3, o3) = feedAt (atMs 2000) [Timeout] c2
      (c4, _) = feedAt (atMs 2010) [ackBut 2 (nextNumber c3 - 1) [30]] c3
  in conjoin
       [ counterexample "alone" (S.bytesInFlight (connSpace ApplicationSpace c2) === 1472)
       , counterexample "small packets" (not (null (sizes o3)) .&&. all (< 100) (sizes o3))
       , counterexample "shown lost" (pmLosses (connPathMtu c4) === 1) ]

-- | Sent at 80 ms, 30 ms after the packets before it: 28, the ACK of
-- the client's request, and 29, a PING.
probeArmsPto :: Property
probeArmsPto =
  let (c1, _) = feedAt (atMs 50) [ackBut 1 27 [], ping] (upTo 28 (serverWith probing B.empty id))
      (c2, o2) = feedAt (atMs 80) [Timeout] c1
      (c3, o3) = feedAt (atMs 90) [ackBut 2 29 []] c2
  in conjoin
       [ counterexample "the probe, alone" (probesIn o2 === [(30, 1472)] .&&. S.bytesInFlight (connSpace ApplicationSpace c3) === 1472)
       , counterexample "the Deadline" (take 1 (reverse [ t | Deadline t <- o3 ]) === [addDuration (atMs 80) (R.ptoPeriod (milliseconds 25) (connRecovery c3))]) ]

probeNotTaken :: Property
probeNotTaken =
  let (c1, o1) = feed [StreamSend (StreamId 0) [octets 100] False] (ready probing)
      (c2, _) = feedAt (atMs 10) [ackBut 1 29 []] c1
      (_, o3) = feedAt (atMs 2000) [Timeout] c2
      streamIn p = or [ True | Right fs <- [decodeFrames OneRtt (outPayload p)], Stream {} <- fs ]
  in conjoin
       [ counterexample "the probe, then the data" (probesIn o1 === [(30, 1472)] .&&. nextNumber c1 === 32)
       , counterexample "the first of the PTO's" (take 1 [ any streamIn ps | OutDatagram ps <- datagramsOf o3 ] === [True]) ]

-- | The window full, by data sent with the probe, or not.
probeSampled :: Property
probeSampled = conjoin [ counterexample "nothing more to send" (with [] 0), counterexample "stopped by the window" (with [StreamSend (StreamId 0) [octets 60000] False] 1472) ]
  where
    with more grown =
      let (c1, _) = feedAt (atMs 5) [ackBut 1 28 []] (upTo 29 (serverWith probing { csPacing = False } B.empty id))
          (c2, o2) = feedAt (atMs 10) (if null more then [ping, ping] else ping : more) c1
          (c3, _) = feedAt (atMs 30) [oneRtt 2 [Ack 30 0 [(30, 30)] Nothing]] c2
      in conjoin
           [ counterexample "the probe" (probesIn o2 === [(30, 1472)])
           , counterexample "20 ms" (R.latestRtt (connRecovery c3) === milliseconds 20)
           , counterexample "the window" (window c3 - window c2 === grown) ]

-- | The peer's PINGs two at a time, so each pair is acknowledged at
-- once, alone: the 20th ACK carries a PING ('RecoveryTests'). A probe
-- sent just before that one puts it off: the count starts again.
probeEndsRun :: Property
probeEndsRun = case pinged probing { csMaxDatagram = 1200 } of
  first : _ -> take 1 (pinged probing { csMtuProbeAfter = first }) === [first + 20]
  [] -> counterexample "the fixture: no ACK with a PING" False
  where
    pinged st =
      let (_, outs) = feed [ oneRtt n [Ping] | n <- [1 .. 90] ] (serverWith st B.empty id)
      in [ outNumber p | OutDatagram ps <- datagramsOf outs, p <- ps, Right fs <- [decodeFrames OneRtt (outPayload p)]
                       , Ping `elem` fs, or [ True | Ack {} <- fs ] ]

-- | Entropy that skips 10, then 69 (as 'RecoveryTests').
probeSkips :: Property
probeSkips =
  let entropy = B.pack (replicate 7 0 ++ [202] ++ replicate 6 0 ++ [1, 197])
      before = upTo 10 (serverWith probing { csMtuProbeAfter = 10 } entropy id)
      (c, o) = feed [Timeout] before
      sp = connSpace ApplicationSpace c
  in conjoin
       [ counterexample "the fixture: 10 is to be skipped" (S.nextSkip (connSpace ApplicationSpace before) === Just 10)
       , counterexample "the probe is 11" (probesIn o === [(11, 1472)])
       , counterexample "10 skipped, the next drawn" ((S.skippedNumbers sp, S.nextSkip sp) === ([10], Just 69)) ]

------------------------------------------------------------------------
-- A path that shrinks

-- | A server that found 1472, with a window of 100,000 octets and no
-- pacing: all acknowledged, nothing in flight.
found1472 :: Conn
found1472 = foundWith probing { csInitialWindow = Just 100000, csPacing = False }

foundWith :: ConnSettings -> Conn
foundWith st =
  let (c1, _) = feed [ping] (ready st)
  in fst (feed [ackBut 1 (nextNumber c1 - 1) []] c1)

put :: Int -> Input
put n = StreamSend (StreamId 0) [octets n] False

mtuOf :: Conn -> Int
mtuOf = pmSize . connPathMtu

flight :: Conn -> Int
flight = S.bytesInFlight . connSpace ApplicationSpace

-- | The stream octets sent, by offset and length.
streamed :: [Output] -> [(Word64, Int)]
streamed outs = [ (off, B.length bs) | OutDatagram ps <- datagramsOf outs, p <- ps, Right fs <- [decodeFrames OneRtt (outPayload p)], Stream _ off bs _ <- fs ]

-- | Each octet of a range sent exactly once.
exactly :: Word64 -> Word64 -> [(Word64, Int)] -> Property
exactly from to pieces = go from (sort pieces)
  where
    go at [] = at === to
    go at ((off, len) : rest) = counterexample "a gap or an octet twice" (off === at) .&&. go (off + fromIntegral len) rest

-- | The connection's Deadlines fired, each in turn, until so many PTOs
-- have expired: the step of each PTO.
ptos :: Int -> Conn -> [Output] -> [(Time, Conn, [Output])]
ptos 0 _ _ = []
ptos n c outs = case reverse [ t | Deadline t <- outs ] of
  t : _ -> let (c', o) = feedAt t [Timeout] c
               expired = R.ptoCount (connRecovery c') > R.ptoCount (connRecovery c)
           in [ (t, c', o) | expired ] ++ ptos (if expired then n - 1 else n) c' o
  [] -> []

-- | The ACK finds persistent congestion: the first data went 15 ms
-- before the last, whose PTOs these are, and nothing but the third PTO's
-- packets arrived. (Data sent all at once would be lost over three PTOs
-- exactly, and Section 7.6.1 asks for more.)
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-7.6.2
-- # When persistent congestion is declared, the sender's congestion
-- # window MUST be reduced to the minimum congestion window
-- # (kMinimumWindow), similar to a TCP sender's response on an RTO
-- # [RFC5681].
fallAtPto :: Property
fallAtPto =
  let (c0, o0) = feedAt (atMs 25) [put 19000] (fst (feedAt (atMs 10) [put 1000] found1472))
  in case ptos 3 c0 o0 of
       [(_, c1, o1), (_, c2, o2), (t3, c3, o3)] ->
         let (c4, _) = feedAt (addDuration t3 (milliseconds 1)) [oneRtt 2 [Ack (nextNumber c3 - 1) 0 [(nextNumber c2, nextNumber c3 - 1)] Nothing]] c3
         in conjoin
              [ counterexample "the first two at 1472" (map mtuOf [c1, c2] === [1472, 1472] .&&. all (> 1200) (map (maximum . sizes) [o1, o2]))
              , counterexample "the third's packets, of data but no larger than 1200" (not (null (streamed o3)) .&&. filter (> 1200) (sizes o3) === [])
              , counterexample "fallen, the window's datagram too" ((mtuOf c3, CC.ccMds (R.congestion (connRecovery c3))) === (1200, 1200))
              , counterexample "from the number before them" (pmFrom (connPathMtu c3) === nextNumber c2)
              , counterexample "the window as it was" (window c3 === window c0)
              , counterexample "then the minimum, of 1200, and what the ACK adds in slow start" (window c4 === 2400 + sum (sizes o3)) ]
       fs -> counterexample ("PTOs expired: " ++ show (length fs)) False

fallResends :: Property
fallResends =
  let (c0, o0) = feedAt (atMs 10) [put 20000] found1472
  in case ptos 3 c0 o0 of
       [_, (_, c2, _), (t3, c3, o3)] ->
         let after = addDuration t3 . milliseconds
             go :: Int -> Word64 -> Word64 -> Conn -> [Output]
             go n from arrived c
               | n > 40 || nextNumber c == from = []
               | otherwise = let top = nextNumber c - 1
                                 (c', o) = feedAt (after (fromIntegral n)) [oneRtt arrived [Ack top 0 [(nextNumber c2, top)] Nothing]] c
                             in o ++ go (n + 1) (top + 1) (arrived + 1) c'
             sent = o3 ++ go 1 0 2 c3
         in conjoin
              [ counterexample "none above 1200" (maximum (sizes sent) === 1200)
              , exactly 0 20000 (streamed sent) ]
       fs -> counterexample ("PTOs expired: " ++ show (length fs)) False

-- | The peer's next packet number, the connection, our packets that never
-- arrived, and the large ones in flight.
type Row = (Word64, Conn, [Word64], [Word64])

rowOf :: Conn -> Row
rowOf c = (2, c, [], [])

-- | A loss event: datagrams full of new data, the packets some inputs
-- make, four PINGs, and an ACK of the PINGs, but not of the inputs'
-- packets, nor of the large ones except those at the places given. What
-- was lost goes again in the ACK's step, large, for the next event. The
-- inputs are given two of the peer's packet numbers.
event :: Int -> [Int] -> (Word64 -> [Input]) -> Row -> Row
event new arriving lost = fst . eventOut new arriving lost

-- | And what the ACK's step sent.
eventOut :: Int -> [Int] -> (Word64 -> [Input]) -> Row -> (Row, [Output])
eventOut new arriving lost (n, c0, missing, flying) =
  let (c1, o1) = if new == 0 then (c0, []) else feed [put (new * 1440)] c0
      (c2, _) = feed (lost n) c1
      (c3, _) = feed (replicate 4 ping) c2
      large = flying ++ largeIn o1
      missing' = missing ++ [ pn | (i, pn) <- zip [0 ..] large, i `notElem` arriving ] ++ [nextNumber c1 .. nextNumber c2 - 1]
      (c4, o4) = feed [ackBut (n + 2) (nextNumber c3 - 1) missing'] c3
  in ((n + 3, c4, missing', largeIn o4), o4)
  where largeIn outs = [ outNumber p | d@(OutDatagram [p]) <- datagramsOf outs, datagramSize d > 1200 ]

-- | Large packets alone, lost: three new ones, then the same data again.
largeLost :: Int -> Row -> Row
largeLost new = event new [] (const [])

rowConn :: Row -> Conn
rowConn (_, c, _, _) = c

bursts :: Row -> Int
bursts = pmBursts . connPathMtu . rowConn

threeLost :: Row
threeLost = largeLost 0 (largeLost 0 (largeLost 3 (rowOf found1472)))

fallAtBursts :: Property
fallAtBursts =
  let rows = take 5 (iterate (largeLost 0) (largeLost 3 (rowOf found1472)))
      cs = map rowConn rows
      (_, o) = eventOut 0 [] (const []) threeLost
  in conjoin
       [ counterexample "the fourth's data again, once, at 1200" (exactly 0 4320 (streamed o) .&&. maximum (sizes o) === 1200)
       , counterexample "the events counted" (map bursts rows === [1, 2, 3, 0, 0])
       , counterexample "the fourth" (map mtuOf cs === [1472, 1472, 1472, 1200, 1200])
       , counterexample "the window's datagram" (map (CC.ccMds . R.congestion . connRecovery) cs === [1472, 1472, 1472, 1200, 1200])
       , counterexample "one congestion event, the losses': the fall makes none" (map window cs === replicate 5 50000) ]

congestedNoFall :: Property
congestedNoFall =
  let rows = take 8 (iterate (event 1 [0] (const [])) (event 4 [3] (const []) (rowOf found1472)))
  in counterexample "the events counted: the first of each arrives, and ends the row" (map bursts rows === 0 : replicate 7 1) .&&. map (mtuOf . rowConn) rows === replicate 8 1472

fallSmall :: Property
fallSmall =
  let acks n = [oneRtt n [Ping], oneRtt (n + 1) [Ping]]
      withAcks = event 0 [] acks threeLost
      (_, c, _, _) = threeLost
      (_, o) = feed (acks 30) c
      withPing = event 0 [] (const [ping]) threeLost
  in conjoin
       [ counterexample "three events" (bursts threeLost === 3)
       , counterexample "the fixture: a packet of an ACK alone" ([ null [ () | f <- fs, not (isAck f) ] | OutDatagram ps <- datagramsOf o, p <- ps, Right fs <- [decodeFrames OneRtt (outPayload p)] ] === [True])
       , counterexample "an ACK alone lost with them: the fourth" (mtuOf (rowConn withAcks) === 1200)
       , counterexample "a PING lost with them" ((mtuOf (rowConn withPing), bursts withPing) === (1472, 0)) ]
  where
    isAck f = case f of
      Ack {} -> True
      Padding {} -> True
      _ -> False

-- | The first large packet lost arrives after all, its ACK after three
-- events.
fallLate :: Property
fallLate =
  let (n, c, missing, flying) = threeLost
      (late, others) = splitAt 1 missing
      (c', _) = feed [ackBut n (maximum missing) others] c
      next = largeLost 0 (n + 1, c', others, flying)
  in conjoin
       [ counterexample "the row ended" (pmBursts (connPathMtu c') === 0 .&&. fmap Just late === [pmLargeAcked (connPathMtu c')])
       , counterexample "the next event is a first" ((mtuOf (rowConn next), bursts next) === (1472, 1)) ]

-- | Three PTOs in the middle of a search, at 1200: no fall, the probe
-- still in flight and no rest.
fallAtFloor :: Property
fallAtFloor =
  let (c0, o0) = feed [ping] (ready probing)
      state c = (mtuOf c, pmOut (connPathMtu c), pmSearchAt (connPathMtu c))
  in map (\(_, c, _) -> state c) (ptos 3 c0 o0) === replicate 3 (1200, Just (30, 1472), Nothing)

-- | A lost probe's ACK, late, after a fall: the size stays, though the
-- probe was of the size fallen from.
fallLateProbe :: Property
fallLateProbe =
  let (c1, _) = feed [ping] (ready probing)
      (c2, _) = feed (replicate 4 ping) c1
      (c3, o3) = feed [ackBut 1 (nextNumber c2 - 1) [30]] c2
      second = nextNumber c3 - 1
      (c4, _) = feed [ackBut 2 second [30]] c3
      (c5, _) = feed [refuse 1000 1472] c4
      (c6, _) = feed [ackBut 3 second []] c5
  in conjoin
       [ counterexample "the fixture: the probe lost, and another" (probesIn o3 === [(second, 1472)])
       , counterexample "found, then fallen" (map mtuOf [c4, c5] === [1472, 1200])
       , counterexample "after the late ACK" ((connState c6, connPathMtu c6) === (Confirmed, connPathMtu c5)) ]

-- | A refused datagram, by its first packet's number.
refuse :: Word64 -> Int -> Input
refuse pn = SendFailed path [(ApplicationSpace, pn)]

fallRests :: Property
fallRests =
  let st = probing { csPacing = False, csParameters = (csParameters probing) { tpMaxIdleTimeout = 0 } }
      (c1, _) = feed [put 1000, refuse 1000 1472] (foundWith st)
      (c2, _) = feedAt (atMs 1) [ackBut 2 (nextNumber c1 - 1) []] c1
      (c3, o3) = feedAt (atMs 59999) [ping] c2
      (c4, _) = feedAt (atMs 59999) [ackBut 3 (nextNumber c3 - 1) []] c3
      (_, o5) = feedAt (atMs 60000) [ping] c4
  in conjoin
       [ counterexample "fallen" (mtuOf c1 === 1200)
       , counterexample "a millisecond early" (probesIn o3 === [] .&&. length (sizes o3) === 1)
       , counterexample "at 60 s, below the size refused" (map snd (probesIn o5) === [1464]) ]

refusedProbe :: Property
refusedProbe =
  let (c1, o1) = feed [ping] (ready probing)
      (c2, o2) = feed [refuse 30 1472] c1
  in conjoin
       [ counterexample "the probe" (probesIn o1 === [(30, 1472)])
       , counterexample "the next size" (probesIn o2 === [(32, 1464)] .&&. pmOut (connPathMtu c2) === Just (32, 1464))
       , counterexample "nothing else" (length (sizes o2) === 1)
       , counterexample "no loss, no rest" ((pmLosses (connPathMtu c2), pmSearchAt (connPathMtu c2), mtuOf c2) === (0, Nothing, 1200))
       , counterexample "in flight" (flight c2 === flight c1 - 1472 + 1464)
       , counterexample "the window" (window c2 === window c1) ]

refusedLarge :: Property
refusedLarge =
  let (c1, o1) = feed [put 20000] found1472
      ofFirst = take 1 (datagramsOf o1)
      pn = maximum (0 : [ outNumber p | OutDatagram ps <- ofFirst, p <- ps ])
      (c2, o2) = feed [refuse pn 1472] c1
  in conjoin
       [ counterexample "the fixture: a full datagram" (map datagramSize ofFirst === [1472])
       , counterexample "fallen, with a rest" ((mtuOf c2, pmSearchAt (connPathMtu c2)) === (1200, Just (atMs 60000)))
       , counterexample "the sizes below it" (pmList (connPathMtu c2) === [1464, 1392, 1352, 1252])
       , counterexample "its data again, and no other" (case streamed [Transmit path ofFirst] of
           [(off, len)] -> exactly off (off + fromIntegral len) (streamed o2)
           ps -> ps === [])
       , counterexample "at 1200" (maximum (sizes o2) === 1200)
       , counterexample "out of flight" (flight c2 === flight c1 - 1472 + sum (sizes o2))
       , counterexample "no congestion event" ((window c2, CC.ccSsthresh (R.congestion (connRecovery c2))) === (window c1, Nothing))
       , counterexample "its number with those skipped" (pn `elem` S.skippedNumbers (connSpace ApplicationSpace c2)) ]

-- | A size above the path's refused is no fall.
refusedAbove :: Property
refusedAbove =
  let c0 = foundWith probing { csMaxDatagram = 1252 }
      (c1, _) = feed [refuse 1000 1472] c0
  in (mtuOf c0, mtuOf c1, pmSearchAt (connPathMtu c1)) === (1252, 1252, Nothing)

-- | A refused packet whose data a PTO's probe already sent again: owed
-- no more.
refusedTaken :: Property
refusedTaken =
  let (c0, o0) = feed [put 20000] found1472
      ofFirst = take 1 (datagramsOf o0)
      pn = maximum (0 : [ outNumber p | OutDatagram ps <- ofFirst, p <- ps ])
  in case (streamed [Transmit path ofFirst], ptos 1 c0 o0) of
       ([(off, len)], [(t, c1, o1)]) ->
         let (c2, o2) = feedAt t [refuse pn 1472] c1
             sentAgain o = [ r | r@(from, n) <- streamed o, from < off + fromIntegral len, off < from + fromIntegral n ]
         in conjoin
              [ counterexample "the fixture: the probe's data" (not (null (sentAgain o1)))
              , counterexample "out of flight" (flight c2 === flight c1 - 1472 + sum (sizes o2))
              , counterexample "not a third time" (sentAgain o2 === []) ]
       r -> counterexample (show (fst r, length (snd r))) False

closeCodes :: [Output] -> [Word64]
closeCodes outs = [ e | SealClose (OutDatagram ps) <- outs, p <- ps, Right fs <- [decodeFrames OneRtt (outPayload p)], ConnectionClose e _ _ <- fs ]

refusedSmall :: Property
refusedSmall =
  let (c1, _) = feed [put 5000] (ready defaultConnSettings)
      look size = let (c, o) = feed [refuse 31 size] c1 in (connState c, closeCodes o)
  in conjoin
       [ counterexample "1200" (look 1200 === (Closing, [0x10]))
       , counterexample "1201" (look 1201 === (Confirmed, [])) ]

refusedClosing :: Property
refusedClosing =
  let (c1, _) = feed [put 5000, Shutdown 7 "bye"] found1472
      pn = nextNumber c1 - 2
      look size = let (c, o) = feed [refuse pn size] c1 in counterexample (show size) ((mtuOf c, closeCodes o, sizes o) === (1472, [], []))
  in connState c1 === Closing .&&. look 1472 .&&. look 1200

refusedAcked :: Property
refusedAcked =
  let (c1, _) = feed [put 1000] found1472
      pn = nextNumber c1 - 1
      (c2, o2) = feed [refuse pn 1300] c1
      (c3, o3) = feed [refuse pn 1300] c2
      acked missing = closeCodes (snd (feed [ackBut 2 (nextNumber c2 - 1) missing] c2))
  in conjoin
       [ counterexample "sent again" (streamed o2 === [(0, 1000)])
       , counterexample "an ACK of it: PROTOCOL_VIOLATION" (acked [] === [0x0a])
       , counterexample "of the others" (acked [pn] === [])
       , counterexample "refused twice" (sizes o3 === [] .&&. flight c3 === flight c2) ]

-- | The probe alone in flight, and it is the only size to try: refused, it
-- leaves nothing for a PTO.
refusedTimer :: Property
refusedTimer =
  let (c1, _) = feed [Timeout] (ready probing { csMaxDatagram = 1250 })
      (c2, o2) = feedAt (atMs 10) [ackBut 1 29 []] c1
      (c3, o3) = feedAt (atMs 20) [refuse 30 1250] c2
      deadline o = take 1 (reverse [ t | Deadline t <- o ])
  in conjoin
       [ counterexample "alone" (flight c2 === 1250 .&&. flight c3 === 0)
       , counterexample "a PTO, then none: the idle timeout" (map (< atMs 5000) (deadline o2 ++ deadline o3) === [True, False]) ]
