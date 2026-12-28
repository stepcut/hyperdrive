{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- | Closing, draining and the idle timeout (step 2, part 4): the close
-- we send and the levels it goes in, the closing state's answers,
-- draining, each end, and 'Deadline'.
module ClosingTests (closingTests) where

import Data.Bits (testBit)
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List (nub)
import Data.Proxy (Proxy(..))
import Data.Word (Word64, Word8)
import GHC.Generics (C1, D1, Generic, Rep, (:+:))
import Answered
import Hyperdrive.QUIC.Connection
import Hyperdrive.Priority (defaultPriority)
import Hyperdrive.QUIC.Connection.Types
import qualified Hyperdrive.QUIC.Connection.Types as T
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..))
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Thunks (octetsKept, thunkPaths)
import Hyperdrive.QUIC.TransportParameters
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

closingTests :: TestTree
closingTests = testGroup "Connection: closing, draining, idle (step 2, part 4)"
  [ testGroup "our close"
    [ testProperty "after confirmation, 1-RTT only, 0x1d with its phrase" (once confirmedClose)
    , testProperty "a server before confirmation: Initial, Handshake and 1-RTT, converted below 1-RTT" (once serverEarlyClose)
    , testProperty "a client with Handshake keys: Handshake and 1-RTT, no Initial" (once clientCompleteClose)
    , testProperty "a client with Initial keys only: an Initial padded to 1200" (once clientInitialClose)
    , testProperty "a transport close keeps its code, frame type and phrase at every level" (once transportClose)
    , testProperty "every write key goes after the close is sealed; the read keys stay" (once closeKeys)
    , testProperty "the amplification limit: held whole, sent with the first credit" (once amplification)
    , testProperty "closing lasts three PTOs, each at least 1 ms" (once granularity)
    , testProperty "closing once: a second close changes nothing" (once closeOnce)
    , testProperty "a phrase of 5,000 octets cut to 200, the close within 1200; with no write key, Closed at once (coverage audit Q-6)" (once longPhrase)
    ]
  , testGroup "closing"
    [ testProperty "answers after the 1st, 2nd, 4th and 8th packet" (once answers)
    , testProperty "the rest of the entry datagram is not counted" (once entryDatagram)
    , testProperty "an undecryptable packet gets no answer" (once undecryptable)
    , testProperty "nothing but the close is sent, under Timeout or packets" (once onlyClose)
    , testProperty "TLS, key derivations and 1-RTT before completion are not acted on" (once ignored)
    , testProperty "the peer's close moves to draining, keeping closing's end" (once closingToDraining)
    ]
  , testGroup "draining"
    [ testProperty "the peer's close: every key goes, nothing is sent, packets refused" (once draining)
    , testProperty "from the handshake, on an Initial" (once drainingEarly)
    , testProperty "a server too, on a client's Initial, CRYPTO before the close not given to TLS (part 5, question 4)" (once serverDrainsEarly)
    , testProperty "frames before the close in its packet are not acted on (G7)" (once closeFirst)
    ]
  , testGroup "the end"
    [ testProperty "at three PTOs: Closed and ConnClosed once, every key gone" (once ends)
    ]
  , testGroup "idle (RFC 9000 Section 10.1)"
    [ testProperty "the effective timeout: the smaller, the sole non-zero, none, at least three PTOs" (once effective)
    , testProperty "restarted by a packet processed, and by the first ack-eliciting packet after it" (once restarts)
    , testProperty "not restarted by a packet not processed: undecryptable, dropped, at a discarded level, a forged Initial (coverage audit Q-7)" (once notProcessed)
    , testProperty "during the handshake, our value alone" (once idleHandshake)
    , testProperty "expiry closes silently" (once idleExpiry)
    , testProperty "not checked while closing or draining: only their end counts (part 5 review, finding 1)" (once idleClosing)
    , testProperty "a max_idle_timeout of 2^62 - 1 ms is never: time saturates (part 5 review, finding 4)" (once idleHuge)
    ]
  , testGroup "the handshake's deadline (part 5)"
    [ testProperty "a silent server: open at 9.999 s, ended silently at 10 s, every key freed" (once handshakeSilent)
    , testProperty "Initial PINGs each second, each acknowledged: still ended at 10 s" (once handshakePings)
    , testProperty "completed at 9 s: no deadline after it" (once handshakeCompleted)
    , testProperty "a client complete without HANDSHAKE_DONE: not ended" (once handshakeClient)
    , testProperty "a client still handshaking: ended silently at 10 s" (once handshakeClientEnded)
    , testProperty "counted from the creation, not the first step" (once handshakeCreation)
    , testProperty "closing at 9 s: closing's end, not the deadline" (once handshakeClosing)
    , testProperty "a packet in the step at the deadline is not processed" (once handshakeFirst)
    , testProperty "both timers past by one Timeout: the earlier one's reason" (once handshakeEarlier)
    , testProperty "Nothing is none; 0 ends at once; one past the clock's last time is never" (once handshakeSettings)
    ]
  , testGroup "what is kept, and the endpoint told (step 6, part 6a)"
    [ testProperty "with 1 MiB owed on a stream: a few KiB once closing, draining or ended, and no thunk" (once freesStreams)
    , testProperty "during the handshake: its CRYPTO and its packets go too" (once freesHandshake)
    , testProperty "every input given then: nothing sent but the close, nothing for the application, nothing kept" (once givenLate)
    , testProperty "a closing connection still knows the packets it had, and the numbers to expect" (once closingNumbers)
    , testProperty "ConnClosing: the end, the address, and what may still go there" (once toldClosing)
    , testProperty "ConnDraining: the end, closing's own if it was closing" (once toldDraining)
    ]
  , testGroup "closed by the server around it (step 6, part 6a)"
    [ testProperty "RefuseHandshake: CONNECTION_REFUSED while the handshake is not complete, nothing after" (once refusedHandshake)
    , testProperty "ServerFailed: INTERNAL_ERROR, but once closing nothing" (once serverFailed)
    ]
  , testProperty "Deadline is the earliest timer" (once deadlines)
  , testProperty "the spin bit, disabled: the connection's random bit on every 1-RTT packet, the peer's ignored (RFC 9000 Section 17.4)" (once spinBit)
  ]

------------------------------------------------------------------------
-- The spin bit

-- | Each side, with each bit: the 1-RTT packets it sends after packets
-- from the peer whose spin bits are both values all carry its own.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.4
-- # When the spin bit is disabled, endpoints MAY set the spin bit to any
-- # value and MUST ignore any incoming value.
spinBit :: Property
spinBit = conjoin [ counterexample (show (side, spin)) (check side spin) | side <- ["server", "client"], spin <- [False, True] ]
  where
    -- two packets from the peer, one with each spin bit, then a third:
    -- ACKs owed, and sent
    peer pn bit = PacketOpened path (Opening ApplicationSpace pn Current (if bit then 0x60 else 0x40) clientScid 0) (encodeFrames [Ping])
    check side spin =
      let (c, before) = if side == "server" then confirmedSpinning 0 0 spin else (clientCompleteSpinning spin, [])
          (_, after) = feed [peer 0 True, peer 1 False, peer 2 True, (Probe 0)] c
          bits = [ testBit (B.head (outHeader p)) 5
                 | Transmit _ ds <- before ++ after, OutDatagram ps <- ds, p <- ps
                 , not (testBit (B.head (outHeader p)) 7) ]
      in counterexample (show bits) (not (null bits) .&&. all (== spin) bits)

------------------------------------------------------------------------
-- Building

t0 :: Time
t0 = Time 1000000000

at :: Word64 -> Time
at ms = addDuration t0 (milliseconds ms)

cid :: Word8 -> ConnectionId
cid n = ConnectionId (B.replicate 8 n)

bytesOf :: ConnectionId -> ByteString
bytesOf (ConnectionId b) = b

path :: PathInfo
path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)

ours, original, clientScid :: ConnectionId
ours = cid 0x11
original = cid 0x22
clientScid = cid 0x33

hq :: ByteString
hq = "hq-interop"

feed :: [Input] -> Conn -> (Conn, [Output])
feed = feedAt t0

feedAt :: Time -> [Input] -> Conn -> (Conn, [Output])
feedAt = feedAnswered

-- | A server with its idle timeout, and whether the client's address is
-- validated; Initial keys 1 (read) and 2 (write), Handshake 3 and 4.
serverWith :: Word64 -> Bool -> Conn
serverWith idle valid = serverSpinning idle valid False

-- | The same, with the spin bit given.
serverSpinning :: Word64 -> Bool -> Bool -> Conn
serverSpinning idle valid spin = serverMade (settings idle) valid spin

-- | The same, with the settings given, the client's address validated.
serverFrom :: ConnSettings -> Conn
serverFrom cs = serverMade cs True False

serverMade :: ConnSettings -> Bool -> Bool -> Conn
serverMade cs valid spin =
  fst (feed [Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
                 , TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3) ]]
            (fst (newConn cs t0 (NewConn path (ours, ResetToken (B.replicate 16 0x55)) original Nothing clientScid valid spin B.empty))))

settings :: Word64 -> ConnSettings
settings idle = defaultConnSettings { csParameters = defaultTransportParameters { tpMaxIdleTimeout = idle } }

serverHs :: Conn
serverHs = serverWith 0 True

-- | Confirmed, with 1-RTT keys 5 (read) and 6 (write); the client's
-- idle timeout given. The client's Handshake packet (its Finished) came
-- first, so the Initial keys are gone, as in a real handshake.
serverDoneWith :: Word64 -> Word64 -> Conn
serverDoneWith idle peerIdle = fst (confirmedSpinning idle peerIdle False)

-- | The same, with the spin bit given, and what the confirmation sent.
confirmedSpinning :: Word64 -> Word64 -> Bool -> (Conn, [Output])
confirmedSpinning idle peerIdle spin =
  feed [ opened HandshakeSpace 0 [Ping]
       , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
             , TlsDone hq (clientParams peerIdle) ] ] (serverSpinning idle True spin)

serverDone :: Conn
serverDone = serverDoneWith 0 0

clientParams :: Word64 -> ByteString
clientParams idle = encodeTransportParameters defaultTransportParameters
  { tpInitialSourceConnectionId = Just (bytesOf clientScid), tpMaxIdleTimeout = idle } []

client :: Conn
client = clientSpinning False

clientSpinning :: Bool -> Conn
clientSpinning spin = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
                   (either error fst (newClient defaultConnSettings t0 (ClientStart path original clientScid "localhost" spin B.empty))))

-- | A client with TLS complete, not yet confirmed.
clientComplete :: Conn
clientComplete = clientCompleteSpinning False

clientCompleteSpinning :: Bool -> Conn
clientCompleteSpinning spin = fst (feed
  [ PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Ping])
  , Tls [TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)]
  , Tls [ TlsKeys ApplicationSpace Read (KeyId 5), TlsKeys ApplicationSpace Write (KeyId 6)
        , TlsDone hq serverParams ] ] (clientSpinning spin))
  where
    serverParams = encodeTransportParameters defaultTransportParameters
      { tpInitialSourceConnectionId = Just (bytesOf ours)
      , tpOriginalDestinationConnectionId = Just (bytesOf original) } []

opened :: Level -> Word64 -> [Frame] -> Input
opened lvl pn fs = PacketOpened path (Opening lvl pn Current firstOctet clientScid 0) (encodeFrames fs)
  where firstOctet = case lvl of
          InitialSpace -> 0xc0
          HandshakeSpace -> 0xe0
          ApplicationSpace -> 0x40

-- | A datagram's arrival, then one packet in it.
datagram :: Level -> Word64 -> [Frame] -> [Input]
datagram lvl pn fs = [DatagramArrived path 1200, opened lvl pn fs]

------------------------------------------------------------------------
-- Reading the outputs

-- | Each packet of the close we sealed: its key, and its frames.
sealed :: [Output] -> [(KeyId, [Frame])]
sealed outs = [ (outKey p, filter (not . isPadding) fs)
              | SealClose (OutDatagram ps) <- outs, p <- ps, Right fs <- [decodeFrames OneRtt (outPayload p)] ]
  where isPadding f = case f of
          Padding _ -> True
          _ -> False

sealedSize :: [Output] -> [Int]
sealedSize outs = [ datagramSize d | SealClose d <- outs ]

sends :: [Output] -> Int
sends outs = length [ () | SendClose _ <- outs ]

transmits :: [Output] -> Int
transmits outs = length [ () | Transmit _ _ <- outs ]

discarded :: [Output] -> [KeyId]
discarded outs = [ k | KeysDiscard k <- outs ]

closed :: [Output] -> [CloseReason]
closed outs = [ r | Closed r <- outs ]

deadlinesOf :: [Output] -> [Time]
deadlinesOf outs = [ t | Deadline t <- outs ]

lastDeadline :: [Output] -> Maybe Time
lastDeadline outs = case deadlinesOf outs of
  [] -> Nothing
  ts -> Just (last ts)

-- | Three PTOs before an RTT sample: 3 × 999 ms; once confirmed, the
-- peer's max_ack_delay (25 ms) is added to each.
threePto, threePtoConfirmed :: Word64
threePto = 2997
threePtoConfirmed = 3072

------------------------------------------------------------------------
-- Our close

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # After the handshake is confirmed (see
-- # Section 4.1.2 of [QUIC-TLS]), an endpoint MUST send any
-- # CONNECTION_CLOSE frames in a 1-RTT packet.
confirmedClose :: Property
confirmedClose =
  let (c, outs) = feed [Shutdown 0x100 "bye"] serverDone
  in conjoin
       [ sealed outs === [(KeyId 6, [ConnectionClose 0x100 Nothing "bye"])]
       , sends outs === 1
       , connState c === Closing
       , [ (t, why) | ClosingUntil t why <- outs ] === [(at threePtoConfirmed, ClosedByUs (ApplicationCode 0x100) "bye")] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # A CONNECTION_CLOSE of type 0x1d MUST be replaced by a
-- # CONNECTION_CLOSE of type 0x1c when sending the frame in Initial or
-- # Handshake packets.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # Endpoints MUST clear the value of the
-- # Reason Phrase field and SHOULD use the APPLICATION_ERROR code when
-- # converting to a CONNECTION_CLOSE of type 0x1c.
serverEarlyClose :: Property
serverEarlyClose =
  let s = fst (feed [Tls [TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)]] serverHs)
      (_, outs) = feed [Shutdown 0x100 "bye"] s
      converted = ConnectionClose 0x0c (Just 0) B.empty
  in conjoin
       [ sealed outs === [ (KeyId 2, [converted]), (KeyId 4, [converted])
                         , (KeyId 6, [ConnectionClose 0x100 Nothing "bye"]) ]
         -- a server pads only ack-eliciting Initials
       , counterexample "not padded" (all (< 1200) (sealedSize outs))
       , [ t | ClosingUntil t _ <- outs ] === [at threePto] ]

-- | A reason phrase is cut to 200 octets, so that the close fits in one
-- datagram ("As built: part 4a"), whether 1-RTT alone carries it or
-- Initial and Handshake come before it. With no write key at all there
-- is no closing state: Closed, with the phrase as cut.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # An endpoint
-- # that has no state for the connection does not enter a closing or
-- # draining period on sending a CONNECTION_CLOSE frame.
longPhrase :: Property
longPhrase =
  let long = B.replicate 5000 0x78
      cut = B.replicate 200 0x78
      (_, confirmed) = feed [Shutdown 0x100 long] serverDone
      early = fst (feed [Tls [TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)]] serverHs)
      (_, unconfirmed) = feed [Shutdown 0x100 long] early
      converted = ConnectionClose 0x0c (Just 0) B.empty
      fresh = fst (newConn (settings 0) t0 (NewConn path (ours, ResetToken (B.replicate 16 0x55)) original Nothing clientScid True False B.empty))
      (_, noKeys) = feed [Shutdown 0x100 long] fresh
  in conjoin
       [ sealed confirmed === [(KeyId 6, [ConnectionClose 0x100 Nothing cut])]
       , counterexample "confirmed: over 1200" (all (<= 1200) (sealedSize confirmed))
       , sealed unconfirmed === [ (KeyId 2, [converted]), (KeyId 4, [converted])
                                , (KeyId 6, [ConnectionClose 0x100 Nothing cut]) ]
       , counterexample "unconfirmed: over 1200" (all (<= 1200) (sealedSize unconfirmed))
       , closed noKeys === [ClosedByUs (ApplicationCode 0x100) cut]
       , sends noKeys === 0 ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.1
-- # Endpoints MUST
-- # NOT send Initial packets after this point.
clientCompleteClose :: Property
clientCompleteClose =
  let (_, outs) = feed [Shutdown 0x100 "bye"] clientComplete
  in sealed outs === [ (KeyId 4, [ConnectionClose 0x0c (Just 0) B.empty])
                     , (KeyId 6, [ConnectionClose 0x100 Nothing "bye"]) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
-- # A client MUST expand the payload of all UDP datagrams carrying
-- # Initial packets to at least the smallest allowed maximum datagram
-- # size of 1200 bytes by adding PADDING frames to the Initial packet or
-- # by coalescing the Initial packet; see Section 12.2.
clientInitialClose :: Property
clientInitialClose =
  let (_, outs) = feed [Shutdown 0x100 "bye"] client
  in conjoin
       [ sealed outs === [(KeyId 2, [ConnectionClose 0x0c (Just 0) B.empty])]
       , sealedSize outs === [1200]
       , sends outs === 1 ]

-- a TLS alert in CRYPTO: 0x0100 + alert, frame type 6 (part 4 review E2)
transportClose :: Property
transportClose =
  let (_, outs) = feed [Tls [TlsAlert 120]] serverHs
      frame = ConnectionClose 0x178 (Just 0x06) "TLS alert"
  in sealed outs === [(KeyId 2, [frame]), (KeyId 4, [frame])]

closeKeys :: Property
closeKeys =
  let (c, outs) = feed [Shutdown 0 B.empty] serverHs
      sealAt = length (takeWhile (not . isSeal) outs)
      firstDiscard = length (takeWhile (not . isDiscard) outs)
      isSeal o = case o of
        SealClose _ -> True
        _ -> False
      isDiscard o = case o of
        KeysDiscard _ -> True
        _ -> False
  in conjoin
       [ discarded outs === [KeyId 2, KeyId 4]
       , counterexample "sealed before its keys go" (sealAt < firstDiscard)
         -- the read keys still open the peer's packets
       , admitPacket c path 1200 (bytesOf ours) (Packet Handshake (bytesOf ours) (bytesOf clientScid) B.empty 0 0) === Unmask (KeyId 3) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-8
-- # Therefore, after receiving packets from an address that is
-- # not yet validated, an endpoint MUST limit the amount of data it sends
-- # to the unvalidated address to three times the amount of data received
-- # from that address.
amplification :: Property
amplification =
  let s = serverWith 0 False   -- nothing received yet: no credit
      (c, outs) = feed [Shutdown 0 B.empty] s
      (c', outs') = feed (datagram HandshakeSpace 0 [Ping]) c
  in conjoin
       [ length (sealedSize outs) === 1
       , sends outs === 0
       , sends outs' === 1
       , connSent c' === sum (sealedSize outs) ]

-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.1
-- # The PTO period MUST be at least kGranularity to avoid the timer
-- # expiring immediately.
granularity :: Property
granularity =
  let s = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
                    (fst (newConn defaultConnSettings { csInitialRtt = Duration 0 } t0
                                  (NewConn path (ours, ResetToken (B.replicate 16 0x55)) original Nothing clientScid True False B.empty))))
  in [ t | ClosingUntil t _ <- snd (feed [Shutdown 0 B.empty] s) ] === [at 3]

closeOnce :: Property
closeOnce =
  let (c, _) = feed [Shutdown 0 B.empty] serverDone
      (_, outs) = feed [Shutdown 1 "again", Tls [TlsAlert 40]] c
  in conjoin [ sealed outs === [], sends outs === 0 ]

------------------------------------------------------------------------
-- Closing

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # An endpoint in the closing
-- # state sends a packet containing a CONNECTION_CLOSE frame in response
-- # to any incoming packet that it attributes to the connection.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # An endpoint SHOULD limit the rate at which it generates packets in
-- # the closing state.
answers :: Property
answers =
  let (c, _) = feed [Shutdown 0 B.empty] serverDone
      perPacket = scanl (\(cc, _) pn -> feed (datagram ApplicationSpace pn [Ping]) cc) (c, []) [1 .. 9]
  in map (sends . snd) (drop 1 perPacket) === [1, 1, 0, 1, 0, 0, 0, 1, 0]

entryDatagram :: Property
entryDatagram =
  let -- a HANDSHAKE_DONE from a client closes; the next packet of that
      -- datagram is not counted, the next datagram's is
      (_, outs) = feed ([DatagramArrived path 1200, opened ApplicationSpace 0 [HandshakeDone], opened ApplicationSpace 1 [Ping]]
                        ++ datagram ApplicationSpace 2 [Ping]) serverDone
  in conjoin [ length (sealedSize outs) === 1, sends outs === 2 ]

undecryptable :: Property
undecryptable =
  let (c, _) = feed [Shutdown 0 B.empty] serverDone
      (_, outs) = feed [DatagramArrived path 1200, PacketUndecryptable path (Opening ApplicationSpace 1 Current 0x40 clientScid 0)] c
  in conjoin [ sends outs === 0, [ r | Dropped r <- outs ] === [Undecryptable] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # In the closing state, an endpoint retains only enough information to
-- # generate a packet containing a CONNECTION_CLOSE frame and to identify
-- # packets as belonging to the connection.
onlyClose :: Property
onlyClose =
  let -- a 1-RTT ACK is owed, due at +20 ms, and a PING asked for
      (s, _) = feed [opened ApplicationSpace 0 [Ping], (Probe 0)] serverDone
      (c, outs) = feed [Shutdown 0 B.empty] s
      (c', outs') = feedAt (at 20) [Timeout] c
      (_, outs'') = feedAt (at 21) (datagram ApplicationSpace 1 [Ping] ++ [(Probe 0)]) c'
  in conjoin
       [ transmits (outs ++ outs' ++ outs'') === 0
       , lastDeadline outs === Just (at threePtoConfirmed) ]

ignored :: Property
ignored =
  let (c, _) = feed [PacketBuffered path t0 "early", Shutdown 0 B.empty] serverHs
      (c', outs) = feed [ Tls [TlsSend HandshakeSpace "x", TlsKeys ApplicationSpace Read (KeyId 5), TlsDone hq (clientParams 0)]
                        , KeysDerived (KeyId 5) (KeyId 7) ] c
  in conjoin
       [ connState c' === Closing
       , counterexample "buffered packets dropped on closing" (connBuffered c === 0)
         -- keys TLS gives then are given back (step 5, the hostile client)
       , discarded outs === [KeyId 5, KeyId 7]
       , transmits outs === 0
         -- no 1-RTT read key: refused, not buffered
       , admitPacket c' path 1200 (bytesOf ours) (Packet OneRtt (bytesOf ours) B.empty B.empty 0 0) === Refuse NoKeysYet ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.2
-- # In this case, the draining state ends
-- # when the closing state would have ended.
closingToDraining :: Property
closingToDraining =
  let (c, _) = feed [Shutdown 0 B.empty] serverDone
      (c', outs) = feedAt (at 100) (datagram ApplicationSpace 1 [ConnectionClose 0 Nothing B.empty]) c
      (_, end') = feedAt (at threePtoConfirmed) [Timeout] c'
  in conjoin
       [ counterexample "the 1-RTT read key kept while closing, to read it"
           (admitPacket c path 1200 (bytesOf ours) (Packet OneRtt (bytesOf ours) B.empty B.empty 0 0) === Unmask (KeyId 5))
       , connState c' === Draining
       , [ (t, why) | DrainingUntil t why <- outs ] === [(at threePtoConfirmed, ClosedByUs (ApplicationCode 0) B.empty)]
       , sends outs === 0
       , discarded outs === [KeyId 5]
         -- our close is what ended it
       , closed end' === [ClosedByUs (ApplicationCode 0) B.empty] ]

------------------------------------------------------------------------
-- Draining

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.2
-- # While otherwise identical to the closing state, an
-- # endpoint in the draining state MUST NOT send any packets.
draining :: Property
draining =
  let (c, outs) = feed (datagram ApplicationSpace 0 [ConnectionClose 0x100 Nothing "bye"]) serverDone
      (c', outs') = feed (datagram ApplicationSpace 1 [Ping] ++ [(Probe 0), Shutdown 0 B.empty, Timeout]) c
      (_, end') = feedAt (at threePtoConfirmed) [Timeout] c'
  in conjoin
       [ connState c === Draining
       , discarded outs === [KeyId 5, KeyId 105, KeyId 6, KeyId 106]
       , [ (t, why) | DrainingUntil t why <- outs ] === [(at threePtoConfirmed, ClosedByPeer (ApplicationCode 0x100) "bye")]
       , transmits (outs ++ outs') === 0
       , sends (outs ++ outs') === 0
       , sealed outs' === []
       , [ r | Dropped r <- outs' ] === [AfterClose]
       , closed end' === [ClosedByPeer (ApplicationCode 0x100) "bye"]
       , admitPacket c path 1200 (bytesOf ours) (Packet OneRtt (bytesOf ours) B.empty B.empty 0 0) === Refuse AfterClose ]

-- | CRYPTO, then the peer's CONNECTION_CLOSE, in one Handshake packet:
-- draining, and nothing given to TLS (part 4, G7).
closeFirst :: Property
closeFirst =
  let (c, outs) = feed [opened HandshakeSpace 0 [Crypto 0 "x", Ping, ConnectionClose 0x0a (Just 0) "no"]] serverHs
  in conjoin
       [ connState c === Draining
       , counterexample "CRYPTO given to TLS" (null [ () | TlsProvide {} <- outs ])
       , counterexample "something sent" (transmits outs === 0) ]

-- | A server drains on its client's Initial CONNECTION_CLOSE, which
-- anyone who saw the client's first Initial could forge (RFC 9000
-- Section 21.1.1.3 accepts that; all eleven surveyed servers act on
-- it: part 5, question 4).
serverDrainsEarly :: Property
serverDrainsEarly =
  let -- Initial keys only, so CRYPTO at the Initial level is TLS's to read
      initialOnly = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
                              (fst (newConn (settings 30000) t0 (NewConn path (ours, ResetToken (B.replicate 16 0x55)) original Nothing clientScid False False B.empty))))
      (c, outs) = feed [opened InitialSpace 0 [Crypto 0 "x", ConnectionClose 0x0a (Just 0) "no"]] initialOnly
      -- and the same CRYPTO alone is given to TLS: the close is what
      -- stops it above
      (_, alone) = feed [opened InitialSpace 0 [Crypto 0 "x"]] initialOnly
  in conjoin
       [ connState c === Draining
       , [ t | DrainingUntil t _ <- outs ] === [at threePto]
       , counterexample "CRYPTO given to TLS" (null [ () | TlsProvide {} <- outs ])
       , [ l | TlsProvide l _ <- alone ] === [InitialSpace]
       , transmits outs === 0 ]

drainingEarly :: Property
drainingEarly =
  let (c, outs) = feed [opened InitialSpace 0 [ConnectionClose 0x128 (Just 6) "no"]] client
  in conjoin
       [ connState c === Draining
       , [ t | DrainingUntil t _ <- outs ] === [at threePto]
       , transmits outs === 0
       , discarded outs === [KeyId 1, KeyId 2] ]

------------------------------------------------------------------------
-- What is kept, and the endpoint told (step 6, part 6a)

-- | A server with a request open whose response the peer lets it send
-- 64 KiB of: 1 MiB written, some of it in flight; a second stream with a
-- piece out of order; CRYPTO out of order; and, held back by the
-- congestion window, a reset, a stop, a stream's credit and 100 'Probe's.
busy :: Conn
busy = fst (feed (
  [ opened ApplicationSpace 0 [Stream 0 0 "GET" True, Stream 4 5000 (B.replicate 1000 0x61) False, Stream 8 0 "POST" True
                               , Stream 12 0 (B.replicate 40000 0x64) False, Crypto 5000 (B.replicate 1000 0x62)]
  , StreamSend (StreamId 0) [B.replicate 1048576 0x63] False
  , StreamConsumed (StreamId 12) 40000, T.StopSending (StreamId 4) 1, StreamReset (StreamId 8) 2 ] ++ map Probe [1 .. 100])
  (fst (feed [ opened HandshakeSpace 0 [Ping]
             , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                   , TlsDone hq (encodeTransportParameters limits []) ] ] (serverFrom generous))))
  where
    limits = defaultTransportParameters
      { tpInitialSourceConnectionId = Just (bytesOf clientScid), tpInitialMaxData = 65536
      , tpInitialMaxStreamDataBidiLocal = 65536 }
    generous = defaultConnSettings { csParameters = defaultTransportParameters
      { tpInitialMaxData = 65536, tpInitialMaxStreamDataBidiRemote = 65536, tpInitialMaxStreamsBidi = 10 } }

-- | A closing, a draining and an ended connection, from one open.
finished :: Conn -> [(String, Conn)]
finished c = [ ("closing", closing), ("draining", draining'), ("draining from closing", fst (feed [PeerReset] closing))
             , ("ended", fst (feedAt (at 100000) [Timeout] closing)) ]
  where
    closing = fst (feed [Shutdown 0 "bye"] c)
    draining' = fst (feed (datagram HandshakeSpace 90 [ConnectionClose 0 (Just 0) "bye"] ++ datagram ApplicationSpace 90 [ConnectionClose 0 Nothing "bye"]) c)

-- | What each holds: no more than given, all of it evaluated.
holdsLittle :: Int -> Conn -> Property
holdsLittle most c0 = conjoin
  [ counterexample name $ ioProperty $ do
      kept <- c `seq` octetsKept c
      thunks <- thunkPaths c
      pure (counterexample (show kept) (kept <= most) .&&. take 5 thunks === [])
  | (name, c) <- finished c0 ]

freesStreams :: Property
freesStreams = ioProperty $ do
  before <- busy `seq` octetsKept busy
  pure $ conjoin
    [ counterexample ("before: " ++ show before) (before > 1048576)
    , connState busy === Confirmed
    , nub (concatMap (`connMentions` busy) [0, 4, 8, 12]) === ["cSends", "cStreams", "cSchedule", "cWaiting", "cStopDue", "cResetDue", "cStreamDataDue"]
    , holdsLittle 8000 busy ]

freesHandshake :: Property
freesHandshake = ioProperty $ do
  let c = fst (feed [ Tls [TlsSend HandshakeSpace (B.replicate 20000 1)], opened HandshakeSpace 1 [Crypto 5000 (B.replicate 1000 2)]
                    , PacketBuffered path t0 (B.replicate 1200 3) ] serverHs)
  before <- c `seq` octetsKept c
  pure $ conjoin
    [ counterexample ("before: " ++ show before) (before > 22200)
    , holdsLittle 7500 c ]

-- | How many constructors 'Input' has, from the type itself, so that one
-- added is not missed.
deriving instance Generic Input

class Counted (f :: Type -> Type) where
  counted :: Proxy f -> Int

instance Counted f => Counted (D1 m f) where
  counted _ = counted (Proxy :: Proxy f)

instance (Counted f, Counted g) => Counted (f :+: g) where
  counted _ = counted (Proxy :: Proxy f) + counted (Proxy :: Proxy g)

instance Counted (C1 m f) where
  counted _ = 1

-- | One of each, but the datagram's that may be answered.
everyInput :: [Input]
everyInput =
  [ DatagramArrived path 1200
  , opened ApplicationSpace 200 [Stream 0 3 "more" False, MaxData 9999999, ResetStream 4 1 6000, Crypto 0 "x"]
  , PacketOpenedAt t0 path (Opening ApplicationSpace 201 Current 0x40 clientScid 0) (encodeFrames [Stream 8 0 "new" False])
  , PacketUndecryptable path (Opening ApplicationSpace 202 Current 0x40 clientScid 0)
  , PacketDropped Undecryptable
  , PacketBuffered path t0 "early"
  , RetryReceived (cid 0x44) "token"
  , Tls [TlsSend ApplicationSpace (B.replicate 1000 1), TlsAlert 40]
  , KeysDerived (KeyId 5) (KeyId 205)
  , Timeout
  , SendFailed path [(ApplicationSpace, 0)] 1200
  , Shutdown 9 "again"
  , RefuseHandshake
  , ServerFailed
  , StreamSend (StreamId 0) [B.replicate 1000 1] False
  , StreamConsumed (StreamId 0) 3
  , Probe 8
  , StreamReset (StreamId 0) 1
  , T.StopSending (StreamId 4) 1
  , StreamPriority (StreamId 0) defaultPriority
  , StreamRelease (StreamId 0)
  , LocalIds [(cid 0x77, ResetToken (B.replicate 16 7))]
  , PeerReset ]

givenLate :: Property
givenLate = conjoin $ (length everyInput === counted (Proxy :: Proxy (Rep Input))) :
  [ counterexample (name ++ ", " ++ takeWhile (/= ' ') (show i)) $ conjoin
      [ counterexample (show outs) (all quiet outs)
      , counterexample "sent though not closing" (connState c == Closing || sends outs == 0)
      , counterexample "back" (connState c' >= connState c)
      , connHeld c' === (0, 0)
      , concatMap (`connMentions` c') [0, 4, 8, 12] === []
      , ioProperty ((\kept -> counterexample (show kept) (kept <= 8300)) <$> (c' `seq` octetsKept c')) ]
  | (name, c) <- finished busy, i <- everyInput, let (c', outs) = feedAt (addDuration (connNow c) (milliseconds 1)) [i] c ]
  where
    connNow c = if connState c == Ended then at 100000 else t0
    quiet o = case o of
      Deadline _ -> True
      Dropped _ -> True
      KeysDiscard _ -> True
      SendClose _ -> True
      DrainingUntil _ _ -> True
      ToEndpoint (ConnDraining _) -> True
      _ -> False

-- | The numbers received outlive the close: a duplicate is still one,
-- and the next is decoded against the largest.
closingNumbers :: Property
closingNumbers =
  let c = fst (feed [opened ApplicationSpace 70000 [Ping]] serverDone)
      closing = fst (feed [Shutdown 0 B.empty] c)
      plan cc truncated = planOpen cc (Packet OneRtt (bytesOf ours) B.empty B.empty 0 0) 0x41 truncated 2
  in conjoin
       [ connState closing === Closing
       , plan closing (70001 `mod` 65536) === plan c (70001 `mod` 65536)
       , plan closing (70000 `mod` 65536) === plan c (70000 `mod` 65536)
       , counterexample "decoded" ([ opNumber o | OpenWith _ o <- [plan closing (70001 `mod` 65536)] ] === [70001]) ]

toldClosing :: Property
toldClosing =
  let told outs = [ (t, p, n) | ToEndpoint (ConnClosing t p n _) <- outs ]
      confirmed = snd (feed [Shutdown 0 B.empty] serverDone)
      silent = snd (feed [Shutdown 0 B.empty] (serverWith 0 False))
      heard = fst (feed (datagram InitialSpace 0 [Ping]) (serverWith 0 False))
      (c, some) = feed [Shutdown 0 B.empty] heard
  in conjoin
       [ counterexample "validated" (told confirmed === [(at threePtoConfirmed, path, maxBound)])
       , counterexample "nothing received" (told silent === [(at threePto, path, 0)])
       , counterexample "one datagram received" (told some === [(at threePto, path, 3600 - fromIntegral (connSent c))])
       , counterexample "the close is counted" (connSent c > connSent heard)
       , counterexample "none where there is no closing state" (told (snd (feed [PeerReset] serverDone)) === []) ]

toldDraining :: Property
toldDraining =
  let told outs = [ t | ToEndpoint (ConnDraining t) <- outs ]
      byPeer = snd (feed (datagram ApplicationSpace 0 [ConnectionClose 0 Nothing B.empty]) serverDone)
      closing = fst (feed [Shutdown 0 B.empty] serverDone)
      after = snd (feedAt (at 100) (datagram ApplicationSpace 1 [ConnectionClose 0 Nothing B.empty]) closing)
  in told byPeer === [at threePtoConfirmed] .&&. told after === [at threePtoConfirmed]

------------------------------------------------------------------------
-- Closed by the server around it (step 6, part 6a)

refusedHandshake :: Property
refusedHandshake =
  let frame = ConnectionClose 0x02 (Just 0) "the server is shutting down"
      (c, outs) = feed [RefuseHandshake] serverHs
      nothing cc = let (cc', o) = feed [RefuseHandshake] cc in connState cc' === connState cc .&&. sealed o === [] .&&. transmits o === 0
  in conjoin
       [ sealed outs === [(KeyId 2, [frame]), (KeyId 4, [frame])]
       , connState c === Closing
       , nothing serverDone
       , counterexample "complete, not confirmed" (nothing clientComplete)
       , nothing c ]

serverFailed :: Property
serverFailed =
  let frame = ConnectionClose 0x01 (Just 0) "the server failed"
      (c, outs) = feed [ServerFailed] serverDone
      (_, early) = feed [ServerFailed] serverHs
      (_, more) = feed [ServerFailed] c
  in conjoin
       [ sealed outs === [(KeyId 6, [frame])]
       , sealed early === [(KeyId 2, [frame]), (KeyId 4, [frame])]
       , sealed more === [], sends more === 0 ]

------------------------------------------------------------------------
-- The end

ends :: Property
ends =
  let (c, _) = feed [Shutdown 7 "x"] serverDone
      (c1, before) = feedAt (at (threePtoConfirmed - 1)) [Timeout] c
      (c2, outs) = feedAt (at threePtoConfirmed) [Timeout] c1
      (_, after) = feedAt (at (threePtoConfirmed + 1)) [Timeout, opened ApplicationSpace 9 [Ping]] c2
  in conjoin
       [ closed before === []
       , connState c1 === Closing
       , closed outs === [ClosedByUs (ApplicationCode 7) "x"]
       , [ () | ToEndpoint ConnClosed <- outs ] === [()]
       , discarded outs === [KeyId 5]
       , deadlinesOf outs === []
       , connState c2 === Ended
       , after === [Dropped AfterClose] ]

------------------------------------------------------------------------
-- Idle

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
-- # Each endpoint advertises a max_idle_timeout, but the effective value
-- # at an endpoint is computed as the minimum of the two advertised
-- # values (or the sole advertised value, if only one endpoint advertises
-- # a non-zero value).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
-- # To avoid excessively small idle timeout periods, endpoints MUST
-- # increase the idle timeout period to be at least three times the
-- # current Probe Timeout (PTO).
effective :: Property
effective =
  let idleOf ourIdle theirIdle = connIdleAt (fst (feed [Timeout] (serverDoneWith ourIdle theirIdle)))
  in conjoin
       [ idleOf 0 0 === Nothing
       , idleOf 5000 0 === Just (at 5000)
       , idleOf 0 4000 === Just (at 4000)
       , idleOf 5000 4000 === Just (at 4000)
       , idleOf 4000 5000 === Just (at 4000)
         -- under three PTOs: raised to them
       , idleOf 1000 0 === Just (at threePtoConfirmed) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
-- # An endpoint restarts its idle timer when a packet from its peer is
-- # received and processed successfully.  An endpoint also restarts its
-- # idle timer when sending an ack-eliciting packet if no other ack-
-- # eliciting packets have been sent since last receiving and processing
-- # a packet.
restarts :: Property
restarts =
  let s = serverDoneWith 5000 0
      (s1, _) = feedAt (at 100) [opened ApplicationSpace 0 [Ack 0 0 [(0, 0)] Nothing]] s
      (s2, _) = feedAt (at 200) [(Probe 0)] s1
      (s3, o3) = feedAt (at 300) [(Probe 0)] s2
      (dup, _) = feedAt (at 400) [opened ApplicationSpace 0 [Ping]] s1
  in conjoin
       [ counterexample "a packet processed" (connIdleAt s1 === Just (at 5100))
       , counterexample "the first ack-eliciting packet after it" (connIdleAt s2 === Just (at 5200))
       , transmits o3 === 1
       , counterexample "not a second" (connIdleAt s3 === Just (at 5200))
       , counterexample "not a duplicate" (connIdleAt dup === Just (at 5100)) ]

-- | Each packet below arrives at 400 ms, after one processed at 100 ms;
-- none is processed, so the idle timeout still ends the connection at
-- 5,100 ms.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
-- # An endpoint restarts its idle timer when a packet from its peer is
-- # received and processed successfully.
notProcessed :: Property
notProcessed =
  let s1 = fst (feedAt (at 100) [opened ApplicationSpace 0 [Ack 0 0 [(0, 0)] Nothing]] (serverDoneWith 5000 0))
      -- the handshake: an Initial processed, then one with its reserved
      -- bits set, which only a forger sends
      h1 = fst (feedAt (at 100) (datagram InitialSpace 0 [Ping]) (serverWith 5000 True))
      forged = PacketOpened path (Opening InitialSpace 1 Current 0xcc clientScid 0) (encodeFrames [Ping])
      after c i = let (c', outs) = feedAt (at 400) [i] c
                  in (outs, closed (snd (feedAt (at 5100) [Timeout] c')))
      check name c i why =
        let (outs, end') = after c i
        in counterexample name ([ r | Dropped r <- outs ] === [why] .&&. end' === [IdleTimeout])
  in conjoin
       [ check "undecryptable" s1 (PacketUndecryptable path (Opening ApplicationSpace 1 Current 0x40 clientScid 0)) Undecryptable
       , check "dropped by the shell" s1 (PacketDropped WrongConnectionId) WrongConnectionId
       , check "at a discarded level" s1 (opened InitialSpace 5 [Ping]) KeysDiscarded
       , check "a forged Initial" h1 forged ForgeableInitial ]

idleHandshake :: Property
idleHandshake =
  let c0 = either error fst (newClient defaultConnSettings { csParameters = defaultTransportParameters { tpMaxIdleTimeout = 4000 } }
                                       t0 (ClientStart path original clientScid "localhost" False B.empty))
      (c, outs) = feedAt (at 10) [Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
                                     , TlsSend InitialSpace (B.replicate 300 1) ]] c0
      (c', outs') = feedAt (at 4010) [Timeout] c
  in conjoin
       [ transmits outs === 1
         -- the ClientHello is the first ack-eliciting packet
       , connIdleAt c === Just (at 4010)
       , closed outs' === [IdleTimeout]
       , connState c' === Ended ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
-- # If a max_idle_timeout is specified by either endpoint in its
-- # transport parameters (Section 18.2), the connection is silently
-- # closed and its state is discarded when it remains idle for longer
-- # than the minimum of the max_idle_timeout value advertised by both
-- # endpoints.
idleExpiry :: Property
idleExpiry =
  let s = serverDoneWith 5000 0
      (_, early) = feedAt (at 4999) [Timeout] s
      (c, outs) = feedAt (at 5000) [Timeout] s
  in conjoin
       [ closed early === []
       , closed outs === [IdleTimeout]
       , [ () | ToEndpoint ConnClosed <- outs ] === [()]
       , sealed outs === [], transmits outs === 0, sends outs === 0
       , discarded outs === [KeyId 5, KeyId 105, KeyId 6, KeyId 106]
       , connState c === Ended ]

-- | Closing or draining at 4 s ends three PTOs later; the idle timer,
-- due at 5 s and still armed, is not checked.
idleClosing :: Property
idleClosing =
  let s = serverDoneWith 5000 0
      (cl, _) = feedAt (at 4000) [Shutdown 0 B.empty] s
      (dr, _) = feedAt (at 4000) (datagram ApplicationSpace 0 [ConnectionClose 0x100 Nothing "bye"]) s
      (cl', clOuts) = feedAt (at 5000) [Timeout] cl
      (dr', drOuts) = feedAt (at 5000) [Timeout] dr
      ending = at (4000 + threePtoConfirmed)
  in conjoin
       [ connState cl' === Closing, closed clOuts === []
       , connState dr' === Draining, closed drOuts === []
       , closed (snd (feedAt ending [Timeout] cl')) === [ClosedByUs (ApplicationCode 0) B.empty]
       , closed (snd (feedAt ending [Timeout] dr')) === [ClosedByPeer (ApplicationCode 0x100) "bye"] ]

idleHuge :: Property
idleHuge =
  let huge = 2 ^ (62 :: Int) - 1
      (c, outs) = feedAt (Time (maxBound - 1)) [Timeout] (serverDoneWith huge huge)
  in conjoin
       [ addDuration t0 (Duration maxBound) === Time maxBound
       , addDuration t0 (Duration 1) === Time 1000000001
       , milliseconds (maxBound `div` 1000000) === Duration (maxBound `div` 1000000 * 1000000)
       , milliseconds (maxBound `div` 1000000 + 1) === Duration maxBound
       , closed outs === [], connState c === Confirmed ]

------------------------------------------------------------------------
-- The handshake's deadline (part 5)

-- | A server with the default idle timeout (30 s) and the default
-- deadline (10 s), its client's address validated.
handshaking :: Conn
handshaking = serverWith 30000 True

handshakeSilent :: Property
handshakeSilent =
  let (still, _) = feedAt (at 9999) [Timeout] handshaking
      (c, outs) = feedAt (at 10000) [Timeout] handshaking
  in conjoin
       [ connState still === Handshaking
       , closed outs === [HandshakeTimeout]
       , [ () | ToEndpoint ConnClosed <- outs ] === [()]
       , sealed outs === [], transmits outs === 0, sends outs === 0
       , discarded outs === [KeyId 1, KeyId 2, KeyId 3, KeyId 4]
       , connState c === Ended ]

-- | Each Initial processed restarts the idle timer and is acknowledged,
-- but the deadline counts from the connection's creation.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-21.6
-- # QUIC deployments SHOULD provide mitigations for the Slowloris
-- # attacks, such as increasing the maximum number of clients the server
-- # will allow, limiting the number of connections a single IP address is
-- # allowed to make, imposing restrictions on the minimum transfer speed
-- # a connection is allowed to have, and restricting the length of time
-- # an endpoint is allowed to stay connected.
handshakePings :: Property
handshakePings =
  let s0 = serverWith 30000 False
      (s9, outs) = foldl (\(c, o) k -> let (c', o') = feedAt (at (k * 1000)) (datagram InitialSpace k [Ping]) c in (c', o ++ o'))
                         (s0, []) [1 .. 9]
      (still, _) = feedAt (at 9999) [Timeout] s9
      (c, end') = feedAt (at 10000) [Timeout] s9
      acks = [ () | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps
                  , Right fs <- [decodeFrames OneRtt (outPayload p)], any isAck fs ]
      isAck f = case f of
        Ack {} -> True
        _ -> False
  in conjoin
       [ transmits outs === 9, length acks === 9
       , connState still === Handshaking
       , closed end' === [HandshakeTimeout], transmits end' === 0
       , connState c === Ended ]

handshakeCompleted :: Property
handshakeCompleted =
  let (s, _) = feedAt (at 9000) [ opened HandshakeSpace 0 [Ping]
                                , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                                      , TlsDone hq (clientParams 0) ] ] handshaking
      (c, outs) = feedAt (at 11000) [Timeout] s
  in conjoin [ connState s === Confirmed, closed outs === [], connState c === Confirmed ]

-- | A client is held to completion, not to HANDSHAKE_DONE, which
-- nothing resends before loss recovery.
handshakeClient :: Property
handshakeClient =
  let (c, outs) = feedAt (at 10000) [Timeout] clientComplete
  in conjoin [ connState clientComplete === Complete, closed outs === [], connState c === Complete ]

handshakeClientEnded :: Property
handshakeClientEnded =
  let (still, _) = feedAt (at 9999) [Timeout] client
      (c, outs) = feedAt (at 10000) [Timeout] client
  in conjoin
       [ connState still === Handshaking
       , closed outs === [HandshakeTimeout], transmits outs === 0
       , connState c === Ended ]

-- | Created at t0, its first step at 0.5 s: still ended at 10 s.
handshakeCreation :: Property
handshakeCreation =
  let c0 = fst (newConn (settings 30000) t0 (NewConn path (ours, ResetToken (B.replicate 16 0x55)) original Nothing clientScid True False B.empty))
      (s, _) = feedAt (at 500) [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]] c0
      (still, _) = feedAt (at 9999) [Timeout] s
      (c, outs) = feedAt (at 10000) [Timeout] s
  in conjoin [ connState still === Handshaking, closed outs === [HandshakeTimeout], connState c === Ended ]

-- | Closing at 9 s ends three PTOs later (the default initial RTT, so
-- after 10 s): the deadline is not checked while closing.
handshakeClosing :: Property
handshakeClosing =
  let (s, _) = feedAt (at 9000) [Shutdown 0 B.empty] handshaking
      (c, outs) = feedAt (at 10000) [Timeout] s
  in conjoin [ connState s === Closing, closed outs === [], connState c === Closing ]

-- | The timers are checked before the input: a packet in the step at
-- the deadline is not processed.
handshakeFirst :: Property
handshakeFirst =
  let (c, outs) = feedAt (at 10000) [opened HandshakeSpace 0 [Ping]] handshaking
  in conjoin [ closed outs === [HandshakeTimeout], dropped outs === [AfterClose], connState c === Ended ]
  where dropped outs = [ r | Dropped r <- outs ]

-- | A late Timeout that finds both passed gives the earlier one's
-- reason.
handshakeEarlier :: Property
handshakeEarlier = conjoin
  [ closed (snd (feedAt (at 20000) [Timeout] (serverWith 5000 True))) === [IdleTimeout]
  , closed (snd (feedAt (at 20000) [Timeout] (serverWith 15000 True))) === [HandshakeTimeout] ]

handshakeSettings :: Property
handshakeSettings =
  let none = (settings 30000) { csHandshakeTimeout = Nothing }
      start st = fst (newConn st t0 (NewConn path (ours, ResetToken (B.replicate 16 0x55)) original Nothing clientScid True False B.empty))
      (c, _) = feedAt (at 10000) [Timeout] (start none)
      (_, idle) = feedAt (at 30000) [Timeout] (start none)
      (_, now) = feedAt t0 [Timeout] (start (settings 30000) { csHandshakeTimeout = Just (milliseconds 0) })
      (h, _) = feedAt (at 10000) [Timeout] (start (settings 30000) { csHandshakeTimeout = Just (Duration maxBound) })
  in conjoin
       [ connState c === Handshaking, connState h === Handshaking
       , closed idle === [IdleTimeout]
       , closed now === [HandshakeTimeout] ]

------------------------------------------------------------------------
-- Deadline

deadlines :: Property
deadlines =
  let s = serverDoneWith 5000 0
      -- handshaking: the deadline, before the idle timeout
      (_, o0) = feedAt (at 100) [opened HandshakeSpace 0 [Ping]] handshaking
      -- a 1-RTT ACK owed at +20 ms, before the idle timeout
      (s1, o1) = feed [opened ApplicationSpace 0 [Ping]] s
      (_, o2) = feed [Shutdown 0 B.empty] s1
      -- idle due at three PTOs from t0; closing at +1 s ends later, and
      -- its end is the only timer
      (_, o3) = feedAt (at 1000) [Shutdown 0 B.empty] (serverDoneWith 1000 0)
  in conjoin
       [ lastDeadline o0 === Just (at 10000)
       , lastDeadline o1 === Just (at 20)
       , lastDeadline o2 === Just (at threePtoConfirmed)
       , lastDeadline o3 === Just (at (1000 + threePtoConfirmed))
       , counterexample "one Deadline a step" (length (deadlinesOf o1) === 1) ]
