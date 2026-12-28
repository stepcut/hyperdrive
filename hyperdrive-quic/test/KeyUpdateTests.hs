{-# LANGUAGE OverloadedStrings #-}
-- | Key update through the connection (step 2, part 6): the updates we
-- start, the peer's, the previous keys' timer, the confidentiality and
-- integrity limits, and an ACK under old keys. 'Keys' alone is tested
-- in "KeysTests".
module KeyUpdateTests (keyUpdateTests) where

import Data.Bits (testBit)
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.List (nub)
import Data.Word (Word64, Word8)
import Answered
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames)
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..))
import Hyperdrive.QUIC.Space (SpaceKind(..), isAckEliciting)
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

keyUpdateTests :: TestTree
keyUpdateTests = testGroup "key update (part 6)"
  [ testGroup "ours"
    [ testProperty "at three quarters of the limit, once the wait is over: the seventh of 8 under new keys" (once startsAtThreeQuarters)
    , testProperty "the step that starts it sends, then asks for keys, and sets no timer: the answer's does (step 5, the hostile client)" (once startingWaits)
    , testProperty "started by a packet to one address, the others' go before keys are asked for (step 5, the hostile client)" (once askedLast)
    , testProperty "a path MTU probe counts toward the limit, and starts the update when it is the seventh (step 4, part 4e)" (once probeInUpdate)
    , testProperty "at seven eighths a path MTU probe that may go does not: the close is the key's eighth packet (step 4, part 4e)" (once probeAtLimit)
    , testProperty "inside the three PTOs: one more under the old keys, then at seven eighths the update, not a close (review 1)" (once waitSkipped)
    , testProperty "no acknowledgement in the phase: no update, closed with AEAD_LIMIT_REACHED at seven eighths" (once noAckCloses)
    , testProperty "not before confirmation: a complete client closes at seven eighths" (once notBeforeConfirmed)
    , testProperty "the peer's first packet in the new phase: the previous keys freed three PTOs later" (once oursCompleted)
    , testProperty "the previous keys' end is the Deadline when it is the earliest timer" (once previousKeysDeadline)
    , testProperty "the wait counts from the generation's first acknowledgement, not its latest (review of the build, 1)" (once waitFromFirst)
    , testProperty "the previous keys' timer is armed by the update, not by later packets (review of the build, 5)" (once timerByUpdate)
    , testProperty "a side that only acknowledges: past three quarters its ACKs carry a PING, and it updates" (once onlyAcks)
    , testProperty "an acknowledgement of an older generation does not allow the next update" (once olderAckNotCounted)
    , testProperty "after the peer's update, its generation needs its own acknowledgement" (once peerUpdateNeedsAck)
    ]
  , testGroup "the peer's, both roles"
    [ testProperty "both phases advance, keys asked for and freed, the ACK under the new key" (once peerUpdates)
    , testProperty "the step that asks for keys sends nothing and sets no timer: the answer's does (step 5, the hostile client)" (once askingWaits)
    , testProperty "from a new address: told of the move, then asked for keys (step 5, the hostile client)" (once movedThenAsked)
    , testProperty "in a packet that closes: no keys are asked for" (once closedAsksNothing)
    , testProperty "a second update before our ACK in the phase: KEY_UPDATE_ERROR" (once peerConsecutive)
    , testProperty "a second update re-arms the previous keys' timer" (once peerTwice)
    , testProperty "a forged phase flip fails with the next keys, which stay for the real update" (once forgedKeepsNext)
    ]
  , testGroup "the integrity limit"
    [ testProperty "the limit's failures keep it open; one more closes, and nothing is processed after" (once integrity)
    , testProperty "packets dropped without a key do not count; failures at the Initial level do" (once integrityCounting)
    ]
  , testGroup "an ACK under old keys (RFC 9001 Section 6.2)"
    [ testProperty "a peer that has not updated acknowledges our new-key packet: KEY_UPDATE_ERROR (review 3)" (once ackNotUpdated)
    , testProperty "the same ACK of an old-key packet is not" (once ackOldPacket)
    , testProperty "under the previous keys, after the peer's update: KEY_UPDATE_ERROR" (once ackPrevious)
    , testProperty "two updates on: generation 2 acknowledged under 1, the same phase bit as 0" (once ackTwoOn)
    ]
  , testProperty "while closing, a peer's update finds no key and the close is still answered" (once whileClosing)
  , testProperty "a model: random updates, ACKs, losses and time; every packet's keys and the limits (review 5)" (withMaxSuccess 300 (checkCoverage model))
  ]

------------------------------------------------------------------------
-- Building

t0 :: Time
t0 = Time 1000000000

at :: Word64 -> Time
at ms = addDuration t0 (milliseconds ms)

-- | Three PTOs once confirmed, after the RTT sample 'acked' gives (step
-- 4): its packets acknowledged 10 ms after they were sent, so 3 × (10 ms
-- + 4 × 5 ms + the peer's 25 ms max_ack_delay).
threePto :: Word64
threePto = 165

-- | Three PTOs once confirmed with no RTT sample: 3 × (333 ms + 4 × 166.5
-- ms + 25 ms).
threePtoUnsampled :: Word64
threePtoUnsampled = 3072

cid :: Word8 -> ConnectionId
cid n = ConnectionId (B.replicate 8 n)

bytesOf :: ConnectionId -> ByteString
bytesOf (ConnectionId b) = b

path :: PathInfo
path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)

ours, original, peerScid :: ConnectionId
ours = cid 0x11
original = cid 0x22
peerScid = cid 0x33

hq :: ByteString
hq = "hq-interop"

-- The next generation's keys, as 'Answered' numbers them: 1-RTT read
-- keys are 5, 105, 205 and write keys 6, 106, 206.

feedAt :: Time -> [Input] -> Conn -> (Conn, [Output])
feedAt = feedAnswered

settings :: Word64 -> Word64 -> ConnSettings
settings conf integ = defaultConnSettings
  { csConfidentialityLimit = conf, csIntegrityLimit = integ, csHandshakeTimeout = Nothing }

-- | A confirmed server: Initial keys 1 and 2, Handshake 3 and 4 (both
-- gone), 1-RTT 5 (read) and 6 (write), their next generations derived.
serverWith :: ConnSettings -> (Conn, [Output])
serverWith st =
  let c0 = fst (newConn st t0 (NewConn path (ours, ResetToken (B.replicate 16 0x55)) original Nothing peerScid True False B.empty))
  in feedAt t0 [ Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
                     , TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3) ]
               , PacketOpened path (Opening HandshakeSpace 0 Current 0xe0 peerScid 0) (encodeFrames [Ping])
               , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                     , TlsDone hq (peerParams Client) ] ] c0

server :: Word64 -> Conn
server conf = fst (serverWith (settings conf 1000))

-- | A client, complete; confirmed when given HANDSHAKE_DONE.
clientComplete :: ConnSettings -> Conn
clientComplete st = fst (feedAt t0
  [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
  , PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Ping])
  , Tls [TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)]
  , Tls [ TlsKeys ApplicationSpace Read (KeyId 5), TlsKeys ApplicationSpace Write (KeyId 6)
        , TlsDone hq (peerParams Server) ] ]
  (either error fst (newClient st t0 (ClientStart path original peerScid "localhost" False B.empty))))

clientConfirmed :: ConnSettings -> Conn
clientConfirmed st = fst (feedAt t0 [peer 0 Current [HandshakeDone]] (clientComplete st))

peerParams :: Role -> ByteString
peerParams role = encodeTransportParameters params []
  where
    params = case role of
      Client -> defaultTransportParameters { tpInitialSourceConnectionId = Just (bytesOf peerScid) }
      Server -> defaultTransportParameters { tpInitialSourceConnectionId = Just (bytesOf ours)
                                           , tpOriginalDestinationConnectionId = Just (bytesOf original) }

-- | A 1-RTT packet from the peer, opened with a generation.
peer :: Word64 -> Generation -> [Frame] -> Input
peer pn gen fs = PacketOpened path (Opening ApplicationSpace pn gen 0x40 peerScid 0) (encodeFrames fs)

-- | A 1-RTT packet from the peer with its Key Phase bit, opened as the
-- shell would: 'planOpen' chooses the key. The key, and the input.
fromPeer :: Conn -> Word64 -> Bool -> [Frame] -> Maybe (KeyId, Input)
fromPeer c pn phase fs =
  let first = if phase then 0x44 else 0x40
  in case planOpen c (Packet OneRtt (bytesOf ours) B.empty B.empty 0 0) first pn 4 of
       OpenWith k op -> Just (k, PacketOpened path op (encodeFrames fs))
       DropPacket _ -> Nothing

-- | The same, for a packet the test expects a key for.
keyed :: Conn -> Word64 -> Bool -> [Frame] -> (KeyId, Input)
keyed c pn phase fs = maybe (error ("no key for packet " ++ show pn)) id (fromPeer c pn phase fs)

-- | An ACK of the packet numbers lo to hi.
ackOf :: Word64 -> Word64 -> Frame
ackOf lo hi = Ack hi 0 [(lo, hi)] Nothing

------------------------------------------------------------------------
-- Reading the outputs

-- | The 1-RTT packets we sent: their number, key and Key Phase bit.
sent1Rtt :: [Output] -> [(Word64, KeyId, Bool)]
sent1Rtt outs = [ (outNumber p, outKey p, testBit (B.head (outHeader p)) 2)
                | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps
                , not (testBit (B.head (outHeader p)) 7) ]

keysOf :: [Output] -> [KeyId]
keysOf outs = [ k | (_, k, _) <- sent1Rtt outs ]

lastDeadline :: [Output] -> Maybe Time
lastDeadline outs = case [ t | Deadline t <- outs ] of
  [] -> Nothing
  ts -> Just (last ts)

discarded :: [Output] -> [KeyId]
discarded outs = [ k | KeysDiscard k <- outs ]

derived :: [Output] -> [KeyId]
derived outs = [ k | DeriveNextKeys k <- outs ]

-- | The CONNECTION_CLOSE we sealed: its code and frame type.
closeOf :: [Output] -> Maybe (Word64, Maybe Word64)
closeOf outs = case [ (e, ft) | SealClose (OutDatagram ps) <- outs, p <- ps
                              , Right fs <- [decodeFrames OneRtt (outPayload p)], ConnectionClose e ft _ <- fs ] of
  x : _ -> Just x
  [] -> Nothing

aeadLimit, keyUpdate :: Word64
aeadLimit = let TransportError e = aeadLimitReached in e
keyUpdate = let TransportError e = keyUpdateError in e

-- | Probes, each one packet with a PING.
probes :: Int -> [Input]
probes n = replicate n (Probe 0)

-- | A server whose packets so far are acknowledged at 10 ms, so the
-- current phase has an acknowledgement then.
acked :: Word64 -> Conn
acked conf =
  let s = server conf
      top = maximum (0 : [ pn | (pn, _, _) <- sent1Rtt (snd (serverWith (settings conf 1000))) ])
  in fst (feedAt (at 10) [peer 0 Current [ackOf 0 top]] s)

------------------------------------------------------------------------
-- Ours

-- | Limit 8: packets 1 to 6 under key 6, the seventh under 106; the old
-- write key freed, the one after it asked for, the Key Phase bit set.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # Endpoints MUST count the number of encrypted packets for each set of
-- # keys.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # Endpoints MUST initiate a key update
-- # before sending more protected packets than the confidentiality limit
-- # for the selected AEAD permits.
startsAtThreeQuarters :: Property
startsAtThreeQuarters =
  let s = acked 8
      before = length (filter (== KeyId 6) (keysOf (snd (serverWith (settings 8 1000))) ++ keysOf (snd (feedAt (at 10) [peer 0 Current [ackOf 0 0]] (server 8)))))
      (_, outs) = feedAt (at (10 + threePto)) (probes 8) s
      ks = keysOf outs
      phases = [ b | (_, _, b) <- sent1Rtt outs ]
  in counterexample (show (before, ks)) $ conjoin
       [ length (filter (== KeyId 6) ks) + before === 6
       , dropWhile (== KeyId 6) ks === replicate (length ks - (6 - before)) (KeyId 106)
       , phases === map (== KeyId 106) ks
       , discarded outs === [KeyId 6]
       , derived outs === [KeyId 106]
       , closeOf outs === Nothing ]

-- | The step of 'startsAtThreeQuarters' that starts the update: what it
-- sends is before what it asks for, and its timer would be older than
-- the answer's, which the shell performs first.
startingWaits :: Property
startingWaits = case dropWhile (null . derived . snd) (scanl next (acked 8, []) (probes 8)) of
  (c, outs) : _ -> conjoin
    [ counterexample "sent, then asked" (null (sent1Rtt (dropWhile (null . derived . (: [])) outs)) && not (null (sent1Rtt outs)))
    , lastDeadline outs === Nothing
    , counterexample "the answer's timer" (lastDeadline (snd (step now (KeysDerived (KeyId 106) (KeyId 206)) c)) =/= Nothing) ]
  [] -> counterexample "no update" False
  where
    now = at (10 + threePto)
    next (c, _) i = step now i c

-- | 'startsAtThreeQuarters' with a path MTU probe as the last packet
-- under key 6, and as the first under 106.
probeInUpdate :: Property
probeInUpdate = conjoin [ counterexample ("the probe is packet " ++ show n) (with n key) | (n, key) <- [(5, 6), (6, 106)] ]
  where
    with n key =
      let st = (settings 8 1000) { csMaxDatagram = 1472, csMtuProbeAfter = n }
          (c0, o0) = serverWith st
          top = maximum (0 : [ pn | (pn, _, _) <- sent1Rtt o0 ])
          (c1, o1) = feedAt (at 10) [peer 0 Current [ackOf 0 top]] c0
          (_, o2) = feedAt (at (10 + threePto)) (probes 8) c1
          outs = o0 ++ o1 ++ o2
          mtuProbes = [ (outNumber p, outKey p) | Transmit _ ds <- outs, d@(OutDatagram [p]) <- ds, datagramSize d == 1472 ]
          ks = keysOf outs
      in counterexample (show (sent1Rtt outs)) $ conjoin
           [ mtuProbes === [(n, KeyId key)]
           , ks === replicate 6 (KeyId 6) ++ replicate (length ks - 6) (KeyId 106)
           , [ b | (_, _, b) <- sent1Rtt outs ] === map (== KeyId 106) ks
           , derived o2 === [KeyId 106]
           , closeOf outs === Nothing ]

-- | 'noAckCloses' with a path MTU probe due once seven packets are sent.
probeAtLimit :: Property
probeAtLimit =
  let with n = let (s, setup) = serverWith (settings 8 1000) { csMaxDatagram = 1472, csMtuProbeAfter = n }
                   (_, outs) = feedAt (at 10) (probes 8) s
               in setup ++ outs
      -- a bounded search: a server that closes too soon never sends its seventh
      held = [ c | c <- take 8 (iterate (fst . feedAt (at 10) [Probe 0])
                                        (fst (serverWith (settings 8 1000) { csMaxDatagram = 1472, csMtuProbeAfter = 7 })))
                 , S.nextPacketNumber (connSpace ApplicationSpace c) == 7 ]
      mtuProbes outs = [ outNumber p | Transmit _ ds <- outs, d@(OutDatagram [p]) <- ds, datagramSize d == 1472 ]
  in conjoin
       [ counterexample "the fixture: as the seventh it goes" (mtuProbes (with 6) === [6])
       , counterexample "nothing else owed: no close" (case held of
           c : _ | (_, o) <- feedAt (at 10) [Timeout] c -> mtuProbes o === [] .&&. closeOf o === Nothing
           [] -> counterexample "never seven packets sent" False)
       , counterexample "as the eighth it does not" (mtuProbes (with 7) === [])
       , counterexample "seven packets, then the close" (length (keysOf (with 7)) === 7 .&&. closeOf (with 7) === Just (aeadLimit, Just 0)) ]

-- | One millisecond inside the wait: at three quarters no update, one
-- more packet under the old key, then at seven eighths the update.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.5
-- # Endpoints SHOULD wait three times
-- # the PTO before initiating a key update after receiving an
-- # acknowledgment that confirms that the previous key update was
-- # received.
waitSkipped :: Property
waitSkipped =
  let base = keysOf (snd (serverWith (settings 8 1000))) ++ keysOf (snd (feedAt (at 10) [peer 0 Current [ackOf 0 0]] (server 8)))
      before = length (filter (== KeyId 6) base)
      (_, outs) = feedAt (at (10 + threePto - 1)) (probes 8) (acked 8)
      ks = keysOf outs
  in counterexample (show (before, ks)) $ conjoin
       [ length (filter (== KeyId 6) ks) + before === 7
       , closeOf outs === Nothing
       , discarded outs === [KeyId 6] ]

-- | Nothing acknowledged: no update; at seven eighths no packet, and
-- the close, sealed with key 6 as its eighth use.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # It is RECOMMENDED that endpoints immediately close the
-- # connection with a connection error of type AEAD_LIMIT_REACHED before
-- # reaching a state where key updates are not possible.
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # If the total number of encrypted packets with the same key
-- # exceeds the confidentiality limit for the selected AEAD, the endpoint
-- # MUST stop using those keys.
noAckCloses :: Property
noAckCloses =
  let (s, setup) = serverWith (settings 8 1000)
      (c, outs) = feedAt (at 5000) (probes 8) s
      sealedWith6 = length (filter (== KeyId 6) (keysOf (setup ++ outs)))
  in counterexample (show (keysOf (setup ++ outs))) $ conjoin
       [ sealedWith6 === 7
       , property (KeyId 106 `notElem` keysOf outs)
       , [ outKey p | SealClose (OutDatagram ps) <- outs, p <- ps ] === [KeyId 6]
       , closeOf outs === Just (aeadLimit, Just 0)
       , connState c === Closing ]

-- | A client complete but not confirmed, its packets acknowledged: a
-- MUST blocks the update, so it closes at seven eighths.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.1
-- # An endpoint MUST NOT initiate a key update prior to having confirmed
-- # the handshake (Section 4.1.2).
notBeforeConfirmed :: Property
notBeforeConfirmed =
  let c = clientComplete (settings 8 1000)
      (c0, outs0) = feedAt (at 10) [peer 0 Current [Ping]] c
      (c1, outs1) = feedAt (at 40) [Timeout] c0   -- its ACK, a 1-RTT packet
      top = maximum [ pn | (pn, _, _) <- sent1Rtt (outs0 ++ outs1) ]
      (c2, _) = feedAt (at 50) [peer 1 Current [ackOf 0 top]] c1
      (c3, outs) = feedAt (at (20 + 4 * threePto)) (probes 8) c2
  in counterexample (show (keysOf (outs1 ++ outs))) $ conjoin
       [ connState c2 === Complete
       , property (KeyId 106 `notElem` keysOf outs)
       , closeOf outs === Just (aeadLimit, Just 0)
       , connState c3 === Closing ]

-- | After our update, the peer's first packet in the new phase opens
-- with the next read keys (105); key 5 is freed three PTOs later, and
-- the Deadline carries it.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.1
-- # An endpoint MUST retain old keys until it has successfully
-- # unprotected a packet sent using the new keys.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.5
-- # After this period, old read keys and their corresponding secrets
-- # SHOULD be discarded.
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.1
-- # An endpoint SHOULD
-- # retain old keys for some time after unprotecting a packet sent using
-- # the new keys.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.5
-- # An endpoint SHOULD retain old read keys for no more than three times
-- # the PTO after having received a packet protected using the new keys.
oursCompleted :: Property
oursCompleted =
  let (s, _) = feedAt (at (10 + threePto)) (probes 8) (acked 8)
      t1 = 10 + threePto + 50
      (k, i) = keyed s 5 True [Ping]
      (s1, o1) = feedAt (at t1) [i] s
      Time due' = at (t1 + threePto)
      (_, early) = stepAnswered (Time (due' - 1)) Timeout s1
      (_, due) = stepAnswered (at (t1 + threePto)) Timeout s1
  in conjoin
       [ k === KeyId 105
       , K.readPhase (connKeys s1) === True
       , discarded o1 === []
         -- the earliest timer: the probes' PTO comes first (step 4)
       , counterexample "no timer past the old keys' end" (fmap (<= at (t1 + threePto)) (lastDeadline o1) === Just True)
       , discarded early === []
       , discarded due === [KeyId 5] ]

-- | Everything we sent acknowledged at 10 ms, so no PTO; the peer's
-- first packet in the new phase at 20 ms holds only an ACK, so no ACK is
-- owed: the previous keys' end, three PTOs on, is the Deadline (pinned
-- exactly again after step 4 put the probes' PTO ahead of it in
-- 'oursCompleted').
previousKeysDeadline :: Property
previousKeysDeadline =
  let s = acked 8
      top = maximum (0 : [ pn | (pn, _, _) <- sent1Rtt (snd (serverWith (settings 8 1000))) ])
      (_, i) = keyed s 1 True [ackOf 0 top]
      (_, outs) = feedAt (at 20) [i] s
  in lastDeadline outs === Just (at (20 + threePto))

-- | Acknowledged at 10 ms, and again at 60 ms (a packet sent at 50 ms):
-- the update comes three PTOs after the first. One probe short of three
-- quarters plus one, at three PTOs after the first the next packet is
-- under the new key; a millisecond before, it is not. The second ACK is
-- an RTT sample of 10 ms (step 4): the variation goes from 5 ms to 3.75,
-- so three PTOs are 3 × (10 + 15 + 25) = 150 ms, ending at 160 ms, not
-- at the 210 ms three PTOs after the second.
waitFromFirst :: Property
waitFromFirst =
  let s = acked 8
      (s1, o1) = feedAt (at 50) [(Probe 0)] s
      pn = maximum [ x | (x, _, _) <- sent1Rtt o1 ]
      (s2, _) = feedAt (at 60) [peer 1 Current [ackOf pn pn]] s1
      n = K.sealedInPhase (connKeys s2)
      wait = 150
      -- the key of the last probe's packet
      lastKey t = last (keysOf (snd (feedAt (at t) (probes (fromIntegral (6 - n) + 1)) s2)))
  in counterexample (show n) $ conjoin
       [ lastKey (10 + wait) === KeyId 106
       , lastKey (9 + wait) === KeyId 6 ]

-- | The peer's update at 100 ms, then a packet of the new phase one PTO
-- later: the previous keys go three PTOs after the update's packet.
timerByUpdate :: Property
timerByUpdate =
  let s = server 1000
      (_, i1) = keyed s 10 True [Ping]
      (s1, _) = feedAt (at 100) [i1] s
      (_, i2) = keyed s1 11 True [Ping]
      (s2, _) = feedAt (at 1124) [i2] s1
      Time due = at (100 + threePtoUnsampled)
      (_, early) = stepAnswered (Time (due - 1)) Timeout s2
      (_, onTime) = stepAnswered (Time due) Timeout s2
  in conjoin [ discarded early === [], discarded onTime === [KeyId 5] ]

-- | The peer sends a PING every 150 ms and acknowledges what of ours
-- elicits an ACK; we send only ACKs until three quarters, then a PING
-- with each until one is acknowledged, and update.
onlyAcks :: Property
onlyAcks =
  let step' (c, outs, phase, pn, owed, fails) k =
        let t = 150 * k
            frames = Ping : [ ackOf (minimum owed) (maximum owed) | not (null owed) ]
        in case fromPeer c pn phase frames of
             Nothing -> (c, outs, phase, pn + 1, owed, fails ++ [(pn, phase, K.readPhase (connKeys c), K.writePhase (connKeys c))])
             Just (_, i) ->
               let (c1, o1) = feedAt (at t) [i] c
                   (c2, o2) = feedAt (at (t + 25)) [Timeout] c1
                   new = sent1Rtt (o1 ++ o2)
                   pings = pingsIn (o1 ++ o2)
                   -- a conforming peer: our newest generation's phase
                   phase' = case reverse new of
                     (_, key, _) : _ -> odd (writeGen key)
                     [] -> phase
               in (c2, outs ++ o1 ++ o2, phase', pn + 1, pings, fails)
      (c, outs, _, _, _, failed) = foldl' step' (server 8, [], False, 0, [], []) [1 .. 60 :: Word64]
  in counterexample (show (connState c, [ r | Closed r <- outs ], take 3 failed)) $ conjoin
       [ failed === []
       , property (KeyId 106 `elem` keysOf outs)
       , closeOf outs === Nothing
       , connState c === Confirmed ]
  where
    pingsIn outs = [ outNumber p | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps
                                 , Right fs <- [decodeFrames OneRtt (outPayload p)], any isAckEliciting fs ]

-- | After our update, the peer answers, acknowledging only a packet
-- under the old key: nothing of generation 1 is acknowledged, so no
-- second update, and the close at seven eighths of generation 1.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.1
-- # An endpoint MUST NOT initiate a
-- # subsequent key update unless it has received an acknowledgment for a
-- # packet that was sent protected with keys from the current key phase.
olderAckNotCounted :: Property
olderAckNotCounted =
  let (s, old, _) = updated
      (_, i) = keyed s 5 True [ackOf (maximum old) (maximum old)]
      (s1, _) = feedAt (at 5000) [i] s
      (_, outs) = feedAt (at (5000 + 2 * threePto)) (probes 8) s1
  in counterexample (show (sent1Rtt outs)) $ conjoin
       [ property (KeyId 206 `notElem` keysOf outs)
       , closeOf outs === Just (aeadLimit, Just 0) ]

-- | Our first phase acknowledged at 10 ms; the peer updates at 100 ms,
-- so we write generation 1, of which nothing is acknowledged.
peerUpdateNeedsAck :: Property
peerUpdateNeedsAck =
  let s = acked 8
      (_, i) = keyed s 10 True [Ping]
      (s1, _) = feedAt (at 100) [i] s
      (_, outs) = feedAt (at (100 + 2 * threePto)) (probes 8) s1
  in counterexample (show (sent1Rtt outs)) $ conjoin
       [ property (KeyId 206 `notElem` keysOf outs)
       , closeOf outs === Just (aeadLimit, Just 0) ]

------------------------------------------------------------------------
-- The peer's

-- | Both roles: the peer's packet in the other phase opens with 105;
-- both phases advance, 205 and 106's successor asked for, write key 6
-- freed, and the ACK goes under 106.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.2
-- # The endpoint MUST update its
-- # send keys to the corresponding key phase in response, as described in
-- # Section 6.1.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.2
-- # Sending keys MUST be updated before sending an
-- # acknowledgment for the packet that was received with updated keys.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.3
-- # For this reason, endpoints MUST be able to retain two sets of packet
-- # protection keys for receiving packets: the current and the next.
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.3
-- # Endpoints responding to an apparent key update MUST NOT generate a
-- # timing side-channel signal that might indicate that the Key Phase bit
-- # was invalid (see Section 9.5).
peerUpdates :: Property
peerUpdates = conjoin [ counterexample (show role) (check role c) | (role, c) <- [(Server, server 1000), (Client, clientConfirmed (settings 1000 1000))] ]
  where
    check _ c =
      let (k, i) = keyed c 10 True [Ping]
          (c1, outs) = feedAt (at 100) [i] c
          (_, acks) = feedAt (at 200) [Timeout] c1
      in conjoin
           [ k === KeyId 105
           , K.readPhase (connKeys c1) === True, K.writePhase (connKeys c1) === True
           , derived outs === [KeyId 105, KeyId 106]
           , discarded outs === [KeyId 6]
           -- the ACK, now or at the ACK timer, under the new key
           , property (not (null (keysOf (outs ++ acks))))
           , nub (keysOf (outs ++ acks)) === [KeyId 106] ]

-- | The parts of an update apart: see 'asks' in the core.
askingWaits :: Property
askingWaits =
  let (c0, _) = feedAt t0 [peer 9 Current [Ping]] (server 1000)   -- so that the next is acknowledged at once
      (_, i) = keyed c0 10 True [Ping]
      (c, asked) = step t0 i c0
      (c', first) = step t0 (KeysDerived (KeyId 105) (KeyId 205)) c
      (_, answered) = step t0 (KeysDerived (KeyId 106) (KeyId 206)) c'
  in conjoin
       [ derived asked === [KeyId 105, KeyId 106]
       , sent1Rtt asked === []
       , lastDeadline asked === Nothing
       , counterexample "one of the two answered" (first === [])
       , counterexample "the ACK" (keysOf answered === [KeyId 106])
       , counterexample "the answer's timer" (lastDeadline answered =/= Nothing) ]

-- | The shell answers what asks for keys before it performs what is after
-- it, so nothing may be.
nothingAfterAsking :: [Output] -> Property
nothingAfterAsking outs = counterexample (show outs) (null (dropWhile (null . derived . (: [])) outs `without` derived))
  where without os f = filter (null . f . (: [])) os

elsewhere :: PathInfo
elsewhere = path { pathRemote = Address (IPv4 0x7f000001) 50001 }

-- | A packet from 'elsewhere', with an ID for the way there.
fromElsewhere :: Word64 -> [Frame] -> Conn -> (Conn, [Output])
fromElsewhere ms fs c0 =
  let (c1, _) = feedAt (at ms) [peer 20 Current [NewConnectionId 1 0 (bytesOf (cid 0x44)) (B.replicate 16 0x66)], DatagramArrived elsewhere 1200]
                  (addEntropy (B.pack [0 .. 63]) c0)
      (_, i) = keyed c1 21 True fs
  in step (at ms) (away i) c1

away :: Input -> Input
away i = case i of
  PacketOpened _ op bs -> PacketOpened elsewhere op bs
  _ -> i

movedThenAsked :: Property
movedThenAsked =
  let (_, outs) = fromElsewhere 100 [Ping] (server 1000)
  in conjoin
       [ derived outs === [KeyId 105, KeyId 106]
       , [ p | PathActive p <- outs ] === [elsewhere]
       , nothingAfterAsking outs ]

closedAsksNothing :: Property
closedAsksNothing =
  let c0 = server 1000
      (_, i) = keyed c0 10 True [HandshakeDone]
      (_, outs) = step t0 i c0
  in conjoin [ counterexample "closed" (closeOf outs =/= Nothing), derived outs === [], counterexample "closing's timer" (lastDeadline outs =/= Nothing) ]

-- | However many packets were sealed before the client came from
-- elsewhere, and so whichever of those that go at once starts the update.
askedLast :: Property
askedLast = conjoin (counterexample "some sent more after it" (any (> 0) (map afterUpdate runs)) : map nothingAfterAsking runs)
  where
    runs = [ outs | n <- [0 .. 6]
                  , let (c, _) = feedAt (at (10 + threePto)) (probes n) (acked 8)
                        (c1, _) = feedAt (at (10 + threePto)) [peer 20 Current [NewConnectionId 1 0 (bytesOf (cid 0x44)) (B.replicate 16 0x66)], DatagramArrived elsewhere 1200]
                                    (addEntropy (B.pack [0 .. 63]) c)
                        phase = K.readPhase (connKeys c1)
                        (_, i) = keyed c1 21 phase [Ping, PathChallenge "12345678"]
                        (_, outs) = step (at (10 + threePto)) (away i) c1
                  , not (null (derived outs)) ]
    -- Transmits after the one with the new key's first packet
    afterUpdate outs = length [ () | Transmit _ _ <- drop 1 (dropWhile (\o -> KeyId 106 `notElem` keysOf [o]) outs) ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.3
-- # Once generated, the next set of packet protection keys SHOULD be
-- # retained, even if the packet that was received was subsequently
-- # discarded.
forgedKeepsNext :: Property
forgedKeepsNext =
  let s = server 1000
      (k, i) = keyed s 10 True [Ping]
      forged = case i of
        PacketOpened p op _ -> PacketUndecryptable p op
        other -> other
      (s1, o1) = feedAt (at 100) [forged] s
      (k2, i2) = keyed s1 11 True [Ping]
      (s2, _) = feedAt (at 200) [i2] s1
  in conjoin
       [ k === KeyId 105, discarded o1 === [], derived o1 === []
       , K.failedDecryptions (connKeys s1) === 1, K.readPhase (connKeys s1) === False
       , k2 === KeyId 105, K.readPhase (connKeys s2) === True ]

-- | A second update before we sent an ACK in the first's phase.
peerConsecutive :: Property
peerConsecutive =
  let s = server 1000
      (_, i1) = keyed s 10 True [Ping]
      (s1, _) = feedAt (at 100) [i1] s
      (k2, i2) = keyed s1 11 False [Ping]
      (_, outs) = feedAt (at 101) [i2] s1
  in conjoin [ k2 === KeyId 205, closeOf outs === Just (keyUpdate, Just 0) ]

-- | Update 1 at 100 ms, our ACK, update 2 at 1 s: 5 freed by the second
-- update at once, and 105 three PTOs after the second, not the first.
peerTwice :: Property
peerTwice =
  let s = server 1000
      (_, i1) = keyed s 10 True [Ping]
      (s1, _) = feedAt (at 100) [i1] s
      (s2, _) = feedAt (at 200) [Timeout] s1     -- our ACK under 106
      (k2, i2) = keyed s2 11 False [Ping]
      (s3, o3) = feedAt (at 1000) [i2] s2
      (_, early) = stepAnswered (at (100 + threePtoUnsampled)) Timeout s3
      (_, due) = stepAnswered (at (1000 + threePtoUnsampled)) Timeout s3
  in conjoin
       [ k2 === KeyId 205
       , discarded o3 === [KeyId 5, KeyId 106]
       , discarded early === []
       , discarded due === [KeyId 105] ]

------------------------------------------------------------------------
-- The integrity limit

undecryptable :: Input
undecryptable = PacketUndecryptable path (Opening ApplicationSpace 99 Current 0x40 peerScid 0)

-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # If the total number of received packets that fail
-- # authentication within the connection, across all keys, exceeds the
-- # integrity limit for the selected AEAD, the endpoint MUST immediately
-- # close the connection with a connection error of type
-- # AEAD_LIMIT_REACHED and not process any more packets.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # If a key update is not possible or
-- # integrity limits are reached, the endpoint MUST stop using the
-- # connection and only send stateless resets in response to receiving
-- # packets.
integrity :: Property
integrity =
  let s = fst (serverWith (settings 1000 3))
      (s3, o3) = feedAt (at 10) (replicate 3 undecryptable) s
      (s4, o4) = feedAt (at 20) [undecryptable] s3
      (s5, o5) = feedAt (at 30) [DatagramArrived path 1200, peer 0 Current [HandshakeDone]] s4
  in conjoin
       [ connState s3 === Confirmed, closeOf o3 === Nothing
       , closeOf o4 === Just (aeadLimit, Just 0), connState s4 === Closing
       -- HANDSHAKE_DONE from a client would close with
       -- PROTOCOL_VIOLATION if it were processed
       , connState s5 === Closing, [ () | SealClose _ <- o5 ] === [], length [ () | SendClose _ <- o5 ] === 1 ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.6
-- # In addition to counting packets sent, endpoints MUST count the number
-- # of received packets that fail authentication during the lifetime of a
-- # connection.
integrityCounting :: Property
integrityCounting =
  let s = fst (serverWith (settings 1000 3))
      (s1, _) = feedAt (at 10) (replicate 3 undecryptable ++ replicate 5 (PacketDropped NoKeysYet)) s
      -- handshaking, limit 1: two Initials that fail
      h = fst (feedAt t0 [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
                 (fst (newConn (settings 1000 1) t0 (NewConn path (ours, ResetToken (B.replicate 16 0x55)) original Nothing peerScid True False B.empty))))
      bad = PacketUndecryptable path (Opening InitialSpace 1 Current 0xc0 peerScid 0)
      (h1, _) = feedAt (at 10) [bad] h
      (h2, ho) = feedAt (at 20) [bad] h1
  in conjoin
       [ connState s1 === Confirmed, K.failedDecryptions (connKeys s1) === 3
       , connState h1 === Handshaking
       , connState h2 === Closing, closeOf ho === Just (aeadLimit, Just 0) ]

------------------------------------------------------------------------
-- An ACK under old keys

-- | Our update at limit 8; the numbers of our packets under each key.
updated :: (Conn, [Word64], [Word64])
updated =
  let (s, outs) = feedAt (at (10 + threePto)) (probes 8) (acked 8)
  in (s, [ pn | (pn, KeyId 6, _) <- sent1Rtt outs ], [ pn | (pn, KeyId 106, _) <- sent1Rtt outs ])

-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.2
-- # An endpoint that receives an acknowledgment that is carried in a
-- # packet protected with old keys where any acknowledged packet was
-- # protected with newer keys MAY treat that as a connection error of
-- # type KEY_UPDATE_ERROR.
ackNotUpdated :: Property
ackNotUpdated =
  let (s, _, new) = updated
      (_, outs) = feedAt (at 5000) [peer 1 Current [ackOf (minimum new) (minimum new)]] s
  in counterexample (show new) (closeOf outs === Just (keyUpdate, Just 2))

ackOldPacket :: Property
ackOldPacket =
  let (s, old, _) = updated
      (c, outs) = feedAt (at 5000) [peer 1 Current [ackOf (maximum old) (maximum old)]] s
  in conjoin [ closeOf outs === Nothing, connState c === Confirmed ]

-- | The peer updates (packet 5 under 105); then packet 3, below it,
-- under the previous keys acknowledges a new-key packet.
ackPrevious :: Property
ackPrevious =
  let (s, _, new) = updated
      (_, i) = keyed s 5 True [Ping]
      (s1, _) = feedAt (at 5000) [i] s
      (k, i3) = keyed s1 3 False [ackOf (minimum new) (minimum new)]
      (_, outs) = feedAt (at 5001) [i3] s1
  in conjoin [ k === KeyId 5, closeOf outs === Just (keyUpdate, Just 2) ]

-- | Two updates of ours: generation 2's packets have generation 0's
-- phase bit. The peer answers the first, acknowledges it under 105,
-- and after the second acknowledges a generation-2 packet still under
-- 105: caught, which comparing phase bits would miss.
ackTwoOn :: Property
ackTwoOn =
  let (s, _, new) = updated
      (_, i) = keyed s 5 True [ackOf (minimum new) (maximum new)]
      (s1, _) = feedAt (at 5000) [i] s
      (s2, outs2) = feedAt (at (5000 + threePto)) (probes 8) s1
      gen2 = [ pn | (pn, KeyId 206, _) <- sent1Rtt outs2 ]
      (k, i2) = keyed s2 6 True [ackOf (minimum gen2) (minimum gen2)]
      (_, outs) = feedAt (at 9000) [i2] s2
  in counterexample (show (sent1Rtt outs2)) $ conjoin
       [ property (not (null gen2))
       , [ b | (_, KeyId 206, b) <- sent1Rtt outs2 ] === map (const False) gen2
       , k === KeyId 105
       , closeOf outs === Just (keyUpdate, Just 2) ]

------------------------------------------------------------------------
-- While closing

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # An endpoint is not expected to handle key updates when it is closing
whileClosing :: Property
whileClosing =
  let s = server 1000
      (c, _) = feedAt (at 10) [Shutdown 0 B.empty] s
  in conjoin
       [ fmap fst (fromPeer c 10 True [Ping]) === Nothing
       , fmap fst (fromPeer c 10 False [Ping]) === Just (KeyId 5) ]

------------------------------------------------------------------------
-- The model

-- | What happens next: time passes, we send, the peer sends (maybe
-- acknowledging what reached it, maybe starting an update it may
-- start), or a packet of ours is lost.
-- | What happens next: time passes, we send, the peer sends (maybe
-- acknowledging, maybe starting an update it may start, maybe held
-- back to arrive after its later packets), the held packets arrive, or
-- a packet of ours is lost.
data Event = Wait Word64 | Send Int | PeerSends Bool Bool Bool | Release | Lose
  deriving Show

instance Arbitrary Event where
  arbitrary = frequency
    [ (2, Wait <$> elements [1, 50, 1000, 4000])
    , (4, Send <$> choose (1, 4))
    , (4, PeerSends <$> arbitrary <*> frequency [(1, pure True), (4, pure False)] <*> frequency [(1, pure True), (2, pure False)])
    , (2, pure Release)
    , (1, pure Lose) ]

-- | A conforming peer: it sends under its write generation, moves to
-- ours when a packet of ours under a newer one reaches it (RFC 9001
-- Section 6.2), and starts one of its own only once one of ours has
-- acknowledged a packet it sent in its current generation (Section 6.1).
data Peer = Peer
  { pGen      :: !Word64               -- ^ its write generation
  , pNext     :: !Word64               -- ^ its next packet number
  , pFirst    :: !Word64               -- ^ its first packet number in the generation
  , pReceived :: ![Word64]             -- ^ our packets that reached it, unacknowledged
  , pAnswered :: !Bool                 -- ^ we acknowledged a packet of its current generation
  , pHeld     :: ![(Word64, Word64, [Frame])]   -- ^ its packets held back: number, generation, frames
  }

-- | Our key under a generation: write 6, 106, 206; read 5, 105, 205.
writeGen, readGen :: KeyId -> Word64
writeGen (KeyId k) = (k - 6) `div` 100
readGen (KeyId k) = (k - 5) `div` 100

-- | Our 1-RTT packets: number, generation, and the largest they
-- acknowledge.
arrivals :: [Output] -> [(Word64, Word64, Maybe Word64)]
arrivals outs = [ (outNumber p, writeGen (outKey p), largest)
                | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps
                , not (testBit (B.head (outHeader p)) 7)
                , let largest = case decodeFrames OneRtt (outPayload p) of
                        Right fs -> case [ l | Ack l _ _ _ <- fs ] of
                          l : _ -> Just l
                          [] -> Nothing
                        Left _ -> Nothing ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.4
-- # Packets with higher packet numbers MUST be protected with either the
-- # same or newer packet protection keys than packets with lower packet
-- # numbers.
model :: [Event] -> Property
model events =
  let limit = 8
      (s0, setup) = serverWith (settings limit 1000)
      start = foldl' arrive (Peer 0 0 0 [] False []) (arrivals setup)
      run' (cn, p, now, acc, seen, lost) ev = case ev of
        Wait ms -> let now' = now + ms; (c', o) = stepAnswered (at now') Timeout cn in (c', p, now', acc ++ o, seen, lost)
        Send n -> let (c', o) = feedAt (at now) (probes n) cn
                      p' = if lost then p else foldl' arrive p (arrivals o)
                  in (c', p', now, acc ++ o, seen, False)
        Lose -> (cn, p, now, acc, seen, True)
        PeerSends ack update hold ->
          let p1 = if update && pAnswered p then p { pGen = pGen p + 1, pFirst = pNext p, pAnswered = False } else p
              rec = pReceived p1
              acking = ack && not (null rec)
              frames = if acking then [ackOf (minimum rec) (maximum rec), Ping] else [Ping]
              p2 = p1 { pNext = pNext p1 + 1, pReceived = if acking then [] else rec }
              packet = (pNext p1, pGen p1, frames)
          in if hold then (cn, p2 { pHeld = pHeld p2 ++ [packet] }, now, acc, seen, lost)
             else let (c', o, seen') = deliver now cn packet in (c', p2, now, acc ++ o, seen ++ seen', lost)
        Release ->
          let (c', o, seen') = foldl' (\(cx, ox, sx) pk -> let (cy, oy, sy) = deliver now cx pk in (cy, ox ++ oy, sx ++ sy))
                                      (cn, [], []) (pHeld p)
          in (c', p { pHeld = [] }, now, acc ++ o, seen ++ seen', lost)
      -- a packet of the peer's at our server: its generation, ours
      -- current before it, and the generation of the key tried. It
      -- opens only with its own generation's key, as an AEAD would: a
      -- late packet two generations old has the current phase bit
      deliver now cn (pn, g, frames)
        | connState cn >= Closing = (cn, [], [])
        | otherwise =
            let current = K.readGeneration (connKeys cn)
            in case fromPeer cn pn (odd g) frames of
                 Nothing -> (cn, [], [(g, current, Nothing)])
                 Just (k, i) ->
                   let i' = case i of
                         PacketOpened pth op _ | readGen k /= g -> PacketUndecryptable pth op
                         _ -> i
                       (c', o) = stepAnswered (at now) i' cn
                   in (c', o, [(g, current, Just (readGen k))])
      arrive p (pn, g, largest) =
        let p' = if g > pGen p then p { pGen = g, pFirst = pNext p, pAnswered = False } else p
            answered = g == pGen p' && maybe False (>= pFirst p') largest
        in p' { pReceived = pReceived p' ++ [pn], pAnswered = pAnswered p' || answered }
      (c, _, _, outs, opens, _) = foldl' run' (s0, start, 10, setup, [], False) events
      all1Rtt = sent1Rtt outs
      gens = [ writeGen k | (_, k, _) <- all1Rtt ]
      perGen = [ length (filter (== g) gens) | g <- nub gens ]
      -- a key used after its discard
      usedAfterDiscard = go' [] outs
      go' gone (o : rest) = case o of
        KeysDiscard k -> go' (k : gone) rest
        Transmit _ ds -> any (`elem` gone) [ outKey p' | OutDatagram ps <- ds, p' <- ps ] || go' gone rest
        SealClose (OutDatagram ps) -> any (`elem` gone) (map outKey ps) || go' gone rest
        _ -> go' gone rest
      go' _ [] = False
  in cover 30 (length (nub gens) >= 2) "two or more of our generations"
   . cover 20 (length (nub [ r | (_, _, Just r) <- opens ]) >= 2) "two or more of the peer's"
   . cover 2 (any (\(g, cur, _) -> g < cur) opens) "a late packet of an older generation"
   . tabulate "our write generations" [show (length (nub gens))]
   . tabulate "the peer's generations opened" [show (length (nub [ r | (_, _, Just r) <- opens ]))]
   . tabulate "the end" [maybe "open" (const "AEAD limit") (closeOf outs)]
   . counterexample (show (all1Rtt, opens, closeOf outs, connState c)) $ conjoin
       [ counterexample "generations in order" (gens === scanl1 max gens)
       , counterexample "no key seals past the limit" (all (<= fromIntegral limit) perGen)
       , counterexample "the Key Phase bit is the generation's parity" (and [ b == odd (writeGen k) | (_, k, b) <- all1Rtt ])
       , counterexample "a key used after its discard" (not usedAfterDiscard)
       , counterexample "a peer packet tried with another generation's key, though not two generations old"
           (and [ g == r || g + 1 < cur | (g, cur, Just r) <- opens ])
       , counterexample "a peer packet of the current generation or newer dropped" (and [ g < cur | (g, cur, Nothing) <- opens ])
       , counterexample "closed other than at the limit" (closeOf outs `elem` [Nothing, Just (aeadLimit, Just 0)]) ]
