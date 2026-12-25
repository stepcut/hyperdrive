{-# LANGUAGE OverloadedStrings #-}
-- | The connection core's sending side (step 2, part 3.2): datagrams
-- built from what is owed, read back with our own parser and frame
-- decoder before sealing.
module SendTests (sendTests) where

import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.Word (Word64, Word8)
import Data.List (foldl', sortOn)
import Data.Maybe (isJust)
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..), Parsed(..), parseDatagram)
import Hyperdrive.QUIC.Space (SentPacket(..), SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import qualified Hyperdrive.QUIC.Stream as St
import qualified Data.Map.Strict as M
import SendScenario
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

sendTests :: TestTree
sendTests = testGroup "Connection: sending (step 2, part 3.2)"
  [ testProperty "a server's first flight: coalesced, padded, at most 1200, CRYPTO in order" (once firstFlight)
  , testProperty "nothing is sent in a step that asks TLS (review E4)" (once noSendWhileAskingTls)
  , testProperty "before validation, never past three times what was received" (once amplification)
  , testProperty "below 1200 of allowance, an Initial carries only an ACK, unpadded" (once smallAllowance)
  , testProperty "a lone HANDSHAKE_DONE is padded to be sampled, and sent once (review E3)" (once handshakeDone)
  , testProperty "1-RTT ACKs wait for the delay, or two packets" (once ackTimer)
  , testProperty "a client pads every Initial; its token after a Retry" (once clientInitials)
  , testProperty "a client discards Initial keys once it sends a Handshake packet, after its ACK" (once clientDiscards)
  , testProperty "after a Retry, the whole ClientHello again from offset 0" (once retryResend)
  , testProperty "Probe: a PING at the highest level with keys, ack-eliciting, once" (once probe)
  , testProperty "Probe in an Initial only when it can be padded within the limit" (once probeAllowance)
  , testProperty "nothing is sent at a level whose keys are gone" (once nothingDiscarded)
  , testProperty "packet numbers count up from 0 in each space" (once packetNumbers)
  , testProperty "the packet number's length follows what the peer acknowledged" (once packetNumberLength)
  , testProperty "HANDSHAKE_DONE is recorded as ack-eliciting" (once doneEliciting)
  , testProperty "random scenarios: every invariant of sending, at every step" (withMaxSuccess 2000 (checkCoverage prop_invariants))
  ]

------------------------------------------------------------------------
-- Reading what was sent

data Sent = Sent
  { sType    :: PacketType
  , sNumber  :: Word64
  , sPacket  :: Packet
  , sFrames  :: [Frame]
  , sPayload :: ByteString
  , sPnLen   :: Int
  } deriving Show

-- | The datagrams of every Transmit.
transmitted :: [Output] -> [OutDatagram]
transmitted outs = concat [ ds | Transmit _ ds <- outs ]

-- | A datagram as a receiver reads it: laid out as sealing would (a
-- stand-in tag after each payload) and split by 'parseDatagram', each
-- packet starting and ending exactly where it was put, so every Length
-- is right (a Length short by the packet number's octets went unseen
-- when packets were read one by one; part 3.3b).
readDatagram :: OutDatagram -> [Sent]
readDatagram (OutDatagram ps)
  | map fst parsed /= starts = error ("packets at " ++ show (map fst parsed) ++ ", laid out at " ++ show starts)
  | otherwise = zipWith3 one ps parsed ends
  where
    laid = [ outHeader op <> outPayload op <> B.replicate 16 0 | op <- ps ]
    whole = B.concat laid
    starts = init (scanl (+) 0 (map B.length laid))
    ends = drop 1 (scanl (+) 0 (map B.length laid))
    parsed = parseDatagram 8 whole
    one op (_, pr) end =
      let p = case pr of
                Parsed x | packetEnd x == end -> x
                other -> error ("not parsed, or not ending at " ++ show end ++ ": " ++ show other)
          fs = either (error . show) id (decodeFrames (packetType p) (outPayload op))
          pnLen = B.length (outHeader op) - outPnOffset op
          -- the offset the shell protects from agrees with the first octet
          firstLen = fromIntegral (B.head (outHeader op) `mod` 4) + 1
      in if pnLen /= firstLen then error ("packet number offset " ++ show (pnLen, firstLen)) else Sent (packetType p) (outNumber op) p fs (outPayload op) (B.length (outHeader op) - outPnOffset op)

cryptoAt :: PacketType -> [Sent] -> [(Word64, ByteString)]
cryptoAt ty ss = [ (o, d) | s <- ss, sType s == ty, Crypto o d <- sFrames s ]

-- | The CRYPTO stream a level carried, if its pieces follow each other.
stream :: [(Word64, ByteString)] -> Maybe ByteString
stream = go 0
  where
    go _ [] = Just B.empty
    go at ((o, d) : rest)
      | o == at = (d <>) <$> go (at + fromIntegral (B.length d)) rest
      | otherwise = Nothing

------------------------------------------------------------------------
-- Building

t0 :: Time
t0 = Time 1000000000

cid :: Word8 -> ConnectionId
cid n = ConnectionId (B.replicate 8 n)

bytesOf :: ConnectionId -> ByteString
bytesOf (ConnectionId b) = b

path :: PathInfo
path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)

ours, original, clientScid, retryId :: ConnectionId
ours = cid 0x11
original = cid 0x22
clientScid = cid 0x33
retryId = cid 0x44

feedAt :: Time -> [Input] -> Conn -> (Conn, [Output])
feedAt t ins c0 = foldl (\(c, outs) i -> let (c', o) = step t i c in (c', outs ++ o)) (c0, []) ins

feed :: [Input] -> Conn -> (Conn, [Output])
feed = feedAt t0

serverWith :: ConnSettings -> Conn
serverWith settings = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
  (fst (newConn settings t0 (NewConn path (ours, ResetToken (B.replicate 16 5)) original Nothing clientScid False False B.empty))))

-- | A server that has the client's first Initial (1200 octets, a
-- ClientHello) and has given it to TLS.
afterHello :: ConnSettings -> Conn
afterHello settings = fst (feed [ DatagramArrived path 1200
                                , PacketOpened path (Opening InitialSpace 0 Current 0xc0 clientScid 0) (encodeFrames [Crypto 0 "hello"]) ]
                                (serverWith settings))

serverHello, serverFlight :: ByteString
serverHello = B.replicate 90 0x01
serverFlight = B.pack (take 2500 (cycle [0 .. 250]))

-- | TLS's answer to the ClientHello.
answer :: Input
answer = Tls [ TlsSend InitialSpace serverHello
             , TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)
             , TlsSend HandshakeSpace serverFlight
             , TlsKeys ApplicationSpace Write (KeyId 6) ]

client :: Conn
client = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
  (either error fst (newClient defaultConnSettings t0 (ClientStart path original clientScid "localhost" False B.empty))))

-- | The shell's answer to 'InitialKeys' after a Retry.
newInitialKeys :: Input
newInitialKeys = Tls [TlsKeys InitialSpace Read (KeyId 7), TlsKeys InitialSpace Write (KeyId 8)]

hq :: ByteString
hq = "hq-interop"

------------------------------------------------------------------------

-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
-- # Similarly, a server MUST expand the payload of all UDP
-- # datagrams carrying ack-eliciting Initial packets to at least the
-- # smallest allowed maximum datagram size of 1200 bytes.
firstFlight :: Property
firstFlight =
  let (_, outs) = feed [answer] (afterHello defaultConnSettings)
      ds = transmitted outs
      ss = concatMap readDatagram ds
  in conjoin
       [ counterexample "at most 1200 each" (all ((<= 1200) . datagramSize) ds)
       , counterexample "the Initial's datagram padded to 1200" (map datagramSize (take 1 ds) === [1200])
       , [ sType s | d <- take 1 ds, s <- readDatagram d ] === [Initial, Handshake]
       , stream (cryptoAt Initial ss) === Just serverHello
       , stream (cryptoAt Handshake ss) === Just serverFlight
       , counterexample "the client's Initial acknowledged, with no delay"
           ([ f | s <- ss, sType s == Initial, f@Ack {} <- sFrames s ] === [Ack 0 0 [(0, 0)] Nothing])
       , [ (packetDcid (sPacket s), packetScid (sPacket s), packetToken (sPacket s)) | s <- take 1 ss ]
           === [(bytesOf clientScid, bytesOf ours, B.empty)] ]

noSendWhileAskingTls :: Property
noSendWhileAskingTls =
  let (_, outs) = feed [ DatagramArrived path 1200
                       , PacketOpened path (Opening InitialSpace 0 Current 0xc0 clientScid 0) (encodeFrames [Crypto 0 "hello"]) ]
                       (serverWith defaultConnSettings)
  in conjoin [ transmitted outs === [], [ b | TlsProvide _ b <- outs ] === ["hello"] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-8
-- # Therefore, after receiving packets from an address that is
-- # not yet validated, an endpoint MUST limit the amount of data it sends
-- # to the unvalidated address to three times the amount of data received
-- # from that address.
amplification :: Property
amplification =
  let big = B.replicate 6000 7
      (c1, outs1) = feed [Tls [ TlsSend InitialSpace serverHello, TlsKeys HandshakeSpace Write (KeyId 4)
                              , TlsKeys HandshakeSpace Read (KeyId 3), TlsSend HandshakeSpace big ]] (afterHello defaultConnSettings)
      first = sum (map datagramSize (transmitted outs1))
      -- the client's next datagram: an Initial ACK, padded
      (c2, outs2) = feed [ DatagramArrived path 1200
                         , PacketOpened path (Opening InitialSpace 1 Current 0xc0 clientScid 0) (encodeFrames [Ack 0 0 [(0, 0)] Nothing]) ] c1
      second = sum (map datagramSize (transmitted outs2))
      (_, outs3) = feed [ DatagramArrived path 50
                        , PacketOpened path (Opening HandshakeSpace 0 Current 0xe0 clientScid 0) (encodeFrames [Ping]) ] c2
      ss = concatMap readDatagram (transmitted (outs1 ++ outs2 ++ outs3))
  in conjoin
       [ counterexample (show (first, second)) (first <= 3600 .&&. first > 3600 - 1200)
       , connSent c1 === first
       , counterexample "more allowance, more sent" (first + second <= 7200 .&&. second > 0)
       , counterexample "after a Handshake packet, the rest" (stream (cryptoAt Handshake ss) === Just big) ]

smallAllowance :: Property
smallAllowance =
  let (c, outs) = feed [answer] (afterHello defaultConnSettings { csFlightCap = Just 1000 })
      ds = transmitted outs
      ss = concatMap readDatagram ds
  in conjoin
       [ counterexample (show (map datagramSize ds)) (sum (map datagramSize ds) <= 1000)
       , [ sFrames s | s <- ss, sType s == Initial ] === [[Ack 0 0 [(0, 0)] Nothing]]
       , counterexample "an ACK-only Initial is not padded" (all ((< 1200) . datagramSize) ds)
       , counterexample "no Initial CRYPTO yet" (cryptoAt Initial ss === [])
       , connSent c === sum (map datagramSize ds) ]

-- | The server, confirmed.
confirmed :: (Conn, [Output])
confirmed = feed [ answer
                 , DatagramArrived path 1200
                 , PacketOpened path (Opening HandshakeSpace 0 Current 0xe0 clientScid 0) (encodeFrames [Crypto 0 "finished"])
                 , Tls [ TlsKeys ApplicationSpace Read (KeyId 5), TlsDone hq clientParams ] ]
                 (afterHello defaultConnSettings)
  where clientParams = encodeTransportParameters defaultTransportParameters { tpInitialSourceConnectionId = Just (bytesOf clientScid) } []

-- = https://www.rfc-editor.org/rfc/rfc9001#section-5.4.2
-- # To ensure that sufficient data is available for sampling, packets are
-- # padded so that the combined lengths of the encoded packet number and
-- # protected payload is at least 4 bytes longer than the sample required
-- # for header protection.
handshakeDone :: Property
handshakeDone =
  let (c, outs) = confirmed
      oneRtt = [ s | d <- transmitted outs, s <- readDatagram d, sType s == OneRtt ]
      (_, later) = feed [Timeout] c
  in conjoin
       [ [ sFrames s | s <- oneRtt ] === [[Padding 3, HandshakeDone]]   -- and to 30 octets (step 5, part 5a)
       , counterexample "four octets from the packet number" (all (\s -> sPnLen s + B.length (sPayload s) >= 4) oneRtt)
       , transmitted later === [] ]

ackTimer :: Property
ackTimer =
  let (c, _) = confirmed
      one = PacketOpened path (Opening ApplicationSpace 0 Current 0x40 (ConnectionId B.empty) 0) (encodeFrames [Ping])
      two = PacketOpened path (Opening ApplicationSpace 1 Current 0x40 (ConnectionId B.empty) 0) (encodeFrames [Ping])
      (c1, outs1) = feed [one] c
      acks os = [ f | d <- transmitted os, s <- readDatagram d, f@Ack {} <- sFrames s ]
      (_, early) = feedAt (addDuration t0 (milliseconds 19)) [Timeout] c1
      (_, due) = feedAt (addDuration t0 (milliseconds 20)) [Timeout] c1
      (_, both) = feed [one, two] c
  in conjoin
       [ acks outs1 === []
       , [ t | Deadline t <- outs1 ] === [addDuration t0 (milliseconds 20)]
       , acks early === []
       , acks due === [Ack 0 2500 [(0, 0)] Nothing]   -- 20 ms, in 8-µs units (exponent 3)
       , acks both === [Ack 1 0 [(0, 1)] Nothing] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
-- # A client MUST expand the payload of all UDP datagrams carrying
-- # Initial packets to at least the smallest allowed maximum datagram
-- # size of 1200 bytes by adding PADDING frames to the Initial packet or
-- # by coalescing the Initial packet; see Section 12.2.
clientInitials :: Property
clientInitials =
  let (c, outs) = feed [Tls [TlsSend InitialSpace (B.replicate 300 3)]] client
      ds = transmitted outs
      (_, afterRetry) = feed [RetryReceived retryId "token!", newInitialKeys] c
      retried = concatMap readDatagram (transmitted afterRetry)
      -- a tiny Initial: padding must not lengthen its Length field past 1200
      tiny = transmitted (snd (feed [Tls [TlsSend InitialSpace "hi"]] client))
  in conjoin
       [ map datagramSize ds === [1200]
       , map datagramSize tiny === [1200]
       , [ (packetDcid (sPacket s), packetToken (sPacket s)) | s <- concatMap readDatagram ds ] === [(bytesOf original, B.empty)]
       , [ (packetDcid (sPacket s), packetToken (sPacket s)) | s <- retried ] === [(bytesOf retryId, "token!")]
       , map datagramSize (transmitted afterRetry) === [1200] ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.1
-- # Thus, a client MUST discard Initial keys when it first sends a
-- # Handshake packet and a server MUST discard Initial keys when it first
-- # successfully processes a Handshake packet.
clientDiscards :: Property
clientDiscards =
  let (c, _) = feed [Tls [TlsSend InitialSpace "hello"]] client
      -- the server's Initial, then the client's Handshake keys and Finished
      (c1, _) = feed [ PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Crypto 0 "sh"]) ] c
      (c2, outs) = feed [ Tls [ TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)
                              , TlsSend HandshakeSpace "finished" ] ] c1
      ss = concatMap readDatagram (transmitted outs)
  in conjoin
       [ map sType ss === [Initial, Handshake]
       , counterexample "padded, though its Initial holds only an ACK" (map datagramSize (transmitted outs) === [1200])
       , [ f | s <- ss, sType s == Initial, f@Ack {} <- sFrames s ] === [Ack 0 0 [(0, 0)] Nothing]
       , [ k | KeysDiscard k <- outs ] === [KeyId 1, KeyId 2]
       , counterexample "the Initial sealed before its keys go (part 3.3c review C1)"
           ([ () | KeysDiscard _ <- takeWhile (not . isTransmit) outs ] === [])
       , property (InitialSpace `elem` connDiscarded c2) ]

isTransmit :: Output -> Bool
isTransmit o = case o of
  Transmit {} -> True
  _ -> False

-- | A client whose TLS has completed: its Finished sent, its Initial
-- keys gone.
clientComplete :: Conn
clientComplete = fst (feed
  [ Tls [TlsSend InitialSpace "hello"]
  , PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Crypto 0 "sh"])
  , Tls [ TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)
        , TlsSend HandshakeSpace "finished"
        , TlsKeys ApplicationSpace Read (KeyId 5), TlsKeys ApplicationSpace Write (KeyId 6)
        , TlsDone hq serverParams ] ] client)
  where
    serverParams = encodeTransportParameters defaultTransportParameters
      { tpInitialSourceConnectionId = Just (bytesOf ours), tpOriginalDestinationConnectionId = Just (bytesOf original) } []

-- | What a packet carries apart from padding.
framesOf :: Sent -> [Frame]
framesOf s = [ f | f <- sFrames s, not (isPadding f) ]
  where
    isPadding f = case f of
      Padding _ -> True
      _ -> False

probe :: Property
probe =
  let (c1, outs1) = feed [(Probe 0)] clientComplete
      (c2, outs2) = feed [(Probe 0)] c1
      (_, outs3) = feed [Timeout] c2
      sent1 = concatMap readDatagram (transmitted outs1)
      sent2 = concatMap readDatagram (transmitted outs2)
  in conjoin
       [ connState clientComplete === Complete
       , [ (sType s, framesOf s) | s <- sent1 ] === [(OneRtt, [Ping])]
       , counterexample "recorded as ack-eliciting"
           (fmap (map sentAckEliciting . fst) (S.ackReceived [(0, 0)] (connSpace ApplicationSpace c1)) === Right [True])
       , counterexample "a second Probe, a second PING"
           ([ (sType s, sNumber s, framesOf s) | s <- sent2 ] === [(OneRtt, 1, [Ping])])
       , counterexample "sent once" (transmitted outs3 === []) ]

-- a server with Initial keys only: under 1200 of allowance the PING
-- waits (an ack-eliciting Initial is padded, which would pass the
-- limit), and goes padded once the allowance takes it
probeAllowance :: Property
probeAllowance =
  let (c1, outs1) = feed [DatagramArrived path 300, (Probe 0)] (serverWith defaultConnSettings)
      (c2, outs2) = feed [DatagramArrived path 200] c1
      sent2 = concatMap readDatagram (transmitted outs2)
  in conjoin
       [ counterexample "nothing within 900" (transmitted outs1 === [])
       , connSent c1 === 0
       , [ (sType s, framesOf s) | s <- sent2 ] === [(Initial, [Ping])]
       , map datagramSize (transmitted outs2) === [1200]
       , counterexample "within three times 500" (connSent c2 <= 1500) ]

retryResend :: Property
retryResend =
  let hello = B.pack (take 2000 (cycle [0 .. 200]))
      (c, outs) = feed [Tls [TlsSend InitialSpace hello]] client
      sentFirst = cryptoAt Initial (concatMap readDatagram (transmitted outs))
      (_, afterRetry) = feed [RetryReceived retryId "t", newInitialKeys] c
      resent = cryptoAt Initial (concatMap readDatagram (transmitted afterRetry))
  in conjoin
       [ stream sentFirst === Just hello
       , stream resent === Just hello
       , counterexample "packet numbers go on" (property (minimum [ sNumber s | s <- concatMap readDatagram (transmitted afterRetry) ] > 0)) ]

nothingDiscarded :: Property
nothingDiscarded =
  let (c, _) = confirmed
      -- a Handshake ACK would be owed, but the keys are gone
      (_, outs) = feed [Timeout] c
  in conjoin
       [ [ sType s | d <- transmitted outs, s <- readDatagram d ] === []
       , property (HandshakeSpace `elem` connDiscarded c) ]

packetNumbers :: Property
packetNumbers =
  let (_, outs) = feed [answer] (afterHello defaultConnSettings)
      ss = concatMap readDatagram (transmitted outs)
  in conjoin
       [ [ sNumber s | s <- ss, sType s == Initial ] === [0]
       , [ sNumber s | s <- ss, sType s == Handshake ] === [0, 1, 2] ]

packetNumberLength :: Property
packetNumberLength =
  let (c, _) = confirmed
      ping pn = PacketOpened path (Opening ApplicationSpace pn Current 0x40 (ConnectionId B.empty) 0) (encodeFrames [Ping])
      -- 600 packets from the client, so the server sends 300 ACKs
      (c1, outs1) = feed (map ping [0 .. 599]) c
      sent1 = [ s | d <- transmitted outs1, s <- readDatagram d ]
      lastSent = maximum (map sNumber sent1)
      -- the client acknowledges them all, and the next ACK is short again
      acked = PacketOpened path (Opening ApplicationSpace 600 Current 0x40 (ConnectionId B.empty) 0)
                (encodeFrames [Ack lastSent 0 [(0, lastSent)] Nothing, Ping])
      (_, outs2) = feed [acked, ping 601] c1
      sent2 = [ s | d <- transmitted outs2, s <- readDatagram d ]
  in conjoin
       [ counterexample "with nothing acknowledged, two octets past 127" (property (any ((== 2) . sPnLen) sent1))
       , map sPnLen sent2 === [1] ]

doneEliciting :: Property
doneEliciting =
  let (c, _) = confirmed
  in fmap (map sentAckEliciting . fst) (S.ackReceived [(0, 0)] (connSpace ApplicationSpace c)) === Right [True]

-- | The invariants of sending, after every step of a random scenario.
prop_invariants :: Property
prop_invariants = forAllShrink scenario shrinkList' $ \evs ->
  let (recs, tls) = runScenario evs
      perStep = [ counterexample (show (rInput rec)) (stepOk closeSize rec) | rec <- recs ]
      -- our close, sealed once and sent by 'SendClose' (now that the
      -- application's streams can close the connection, part 3d-ii)
      closeSize = sum [ datagramSize d | rec <- take 1 [ r | r <- recs, any isSeal (rOuts r) ], SealClose d <- rOuts rec ]
      isSeal o = case o of
        SealClose _ -> True
        _ -> False
      sentAll = [ s | rec <- recs, d <- transmitted (rOuts rec), s <- readDatagram d ]
      levelOf s = case sType s of
        Initial -> InitialSpace
        Handshake -> HandshakeSpace
        _ -> ApplicationSpace
      byLevel lvl = [ s | s <- sentAll, levelOf s == lvl ]
      cryptoOk lvl =
        let pieces = [ (o, d) | s <- byLevel lvl, Crypto o d <- sFrames s ]
            expected = M.findWithDefault B.empty lvl tls
            -- from 4b-ii a probe can send octets again: each piece is
            -- TLS's octets at its offset, and together they cover a
            -- prefix, with no gap
            reach at (o, d) = if o <= at then Just (max at (o + fromIntegral (B.length d))) else Nothing
            covered = foldl' (\acc p -> acc >>= (`reach` p)) (Just 0) (sortOn fst pieces)
        in counterexample ("CRYPTO at " ++ show lvl) $ counterexample (show (map fst pieces)) $
             all (\(o, d) -> B.take (B.length d) (B.drop (fromIntegral o) expected) == d) pieces
               .&&. isJust covered
      numbersOk lvl = let ns = map sNumber (byLevel lvl) in counterexample ("packet numbers at " ++ show lvl) (and (zipWith (<) ns (drop 1 ns)))
      final = rAfter (last recs)
      -- the amplification limit held something back: a step ended with
      -- CRYPTO still queued and less than a datagram of allowance left
      blocked = or [ not (connValidated (rAfter rec)) && 3 * connReceived (rAfter rec) - connSent (rAfter rec) < 1200
                     && any (\l -> maybe False St.sendWants (connCrypto l (rAfter rec))) [InitialSpace, HandshakeSpace]
                   | rec <- recs ]
      coalesced = any (\d -> length (readDatagramTypes d) > 1) [ d | rec <- recs, d <- transmitted (rOuts rec) ]
      readDatagramTypes (OutDatagram ps) = ps
  in cover 10 blocked "the limit held CRYPTO back"
   $ cover 20 (connValidated final) "validated"
   $ cover 5 (connState final == Confirmed) "confirmed"
   $ cover 20 coalesced "packets coalesced"
   $ cover 5 (any (\s -> sType s == OneRtt) sentAll) "1-RTT sent"
   $ conjoin (perStep ++ map cryptoOk [InitialSpace, HandshakeSpace] ++ map numbersOk [InitialSpace, HandshakeSpace, ApplicationSpace])
  where
    shrinkList' = shrinkList (const [])
    stepOk closeSize rec =
      let ds = transmitted (rOuts rec)
          after = rAfter rec
          eliciting s = any (\f -> case f of { Ack {} -> False; Padding _ -> False; _ -> True }) (sFrames s)
      in conjoin
           [ counterexample "a datagram past 1200" (all ((<= 1200) . datagramSize) ds)
           , counterexample "an ack-eliciting Initial not padded to 1200"
               (and [ datagramSize d == 1200 | d <- ds, any (\s -> sType s == Initial && eliciting s) (readDatagram d) ])
           , counterexample ("past three times: sent " ++ show (connSent after) ++ ", received " ++ show (connReceived after))
               (connValidated after || connSent after <= 3 * connReceived after)
           , counterexample "a Transmit in a step that asked TLS"
               (null ds || null [ () | TlsProvide {} <- rOuts rec ])
           , counterexample "sent at a level whose keys were gone"
               (and [ lvl `notElem` connDiscarded (rBefore rec) | d <- ds, s <- readDatagram d
                    , let lvl = case sType s of { Initial -> InitialSpace; Handshake -> HandshakeSpace; _ -> ApplicationSpace } ])
           , counterexample "under four octets from the packet number"
               (and [ sPnLen s + B.length (sPayload s) >= 4 | d <- ds, s <- readDatagram d ])
           , counterexample "octets sent counted"
               (connSent after - connSent (rBefore rec) === sum (map datagramSize ds) + closeSize * length [ () | SendClose _ <- rOuts rec ])
           , counterexample "the scenario's application misused the connection" ([ m | ProtocolMisuse m <- rOuts rec ] === []) ]
