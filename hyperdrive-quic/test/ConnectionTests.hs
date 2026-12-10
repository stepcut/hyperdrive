{-# LANGUAGE OverloadedStrings #-}
-- | The connection core's receiving side (step 2, part 3.1), driven
-- with packets and TLS events built in the test: what is admitted, how
-- each frame is handled, the order errors take, keys discarded, the
-- handshake confirmed, early 1-RTT packets buffered, a client's Retry.
module ConnectionTests (connectionTests) where

import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.Word (Word64, Word8)
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

connectionTests :: TestTree
connectionTests = testGroup "Connection: receiving (step 2, part 3.1)"
  [ testGroup "starting"
    [ testProperty "a server asks for Initial keys from the client's ID, or the Retry's" (once serverStart)
    , testProperty "a client asks for Initial keys and starts TLS; refuses a short ID" (once clientStart)
    , testProperty "our transport parameters, by role" (once ourParameters)
    , testProperty "every default, written out (Q9, Q11, Q13; coverage audit)" (once settingsDefaults)
    ]
  , testGroup "admitted, before header protection"
    [ testProperty "a packet not for the datagram's first ID, or not ours, is refused" (once wrongIds)
    , testProperty "a server's Initial in a datagram under 1200 octets is refused" (once shortInitial)
    , testProperty "a server's Initial with a token is refused at a client" (once serverToken)
    , testProperty "a peer's Source Connection ID is held to its first" (once sourceHeld)
    , testProperty "no keys, keys discarded, 0-RTT" (once noKeys)
    , testProperty "1-RTT before the handshake completes is buffered, up to the limit" (once buffered)
    ]
  , testGroup "opened"
    [ testProperty "the packet number recovered from the largest received" (once packetNumber)
    , testProperty "reserved bits: an Initial dropped, a Handshake packet closes" (once reservedBits)
    , testProperty "a duplicate is dropped before its frames' meaning, not their decoding" (once duplicate)
    , testProperty "CRYPTO goes to TLS in order, once" (once crypto)
    , testProperty "an ACK of a packet never sent: an Initial dropped whole, a Handshake packet closes" (once ackUnsent)
    , testProperty "frames a server refuses, and NEW_TOKEN at a client" (once refused)
    , testProperty "the peer's CONNECTION_CLOSE ends the connection, every key freed" (once peerClose)
    , testProperty "a key update error in 1-RTT closes" (once keyUpdate)
    , testProperty "after the end, packets are dropped" (once afterEnd)
    , testProperty "by default, a silent peer's connection ends after Q13's 30 s (L-7)" (once silentPeer)
    ]
  , testGroup "the precedence of errors (part 5)"
    [ testProperty "the frames' meaning in order: the first refused frame's type" (once meaningInOrder)
    , testProperty "the whole packet decoded before any frame's meaning" (once decodingFirst)
    , testProperty "a frame refused after CRYPTO: closed, TLS given nothing" (once refusedAfterCrypto)
    , testProperty "the same in an Initial: dropped, TLS given nothing, no timer moved" (once initialAfterCrypto)
    , testProperty "a failed Initial, then a valid Handshake packet in the datagram" (once failedThenValid)
    , testProperty "a close, then more in the same datagram: neither counted nor answered" (once closeThenMore)
    ]
  , testGroup "keys and the handshake"
    [ testProperty "a server's first Handshake packet validates and discards Initial keys" (once firstHandshake)
    , testProperty "a level's CRYPTO closes on the next read key, not the write key" (once cryptoCloses)
    , testProperty "TLS done: the ALPN and the peer's parameters checked" (once tlsChecks)
    , testProperty "a server confirms when TLS completes; Handshake keys go" (once serverConfirms)
    , testProperty "a client completes, then confirms on HANDSHAKE_DONE" (once clientConfirms)
    , testProperty "TLS alerts and failures close with 0x0100 + alert" (once alerts)
    , testProperty "CRYPTO in 1-RTT: 0x010a at a server, to TLS at a client" (once oneRttCrypto)
    , testProperty "buffered 1-RTT packets replayed in order once the handshake completes" (once replayed)
    , testProperty "datagram octets counted" (once counted)
    ]
  , testGroup "Retry, at a client (RFC 9000 Section 17.2.5)"
    [ testProperty "acted on: new Initial keys, the same ClientHello, the Retry's ID" (once retryActed)
    , testProperty "discarded: a second, after a server Initial, an empty token, its ID ours, at a server" (once retryDiscarded)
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

path :: PathInfo
path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)

ours, original, clientScid, retryId :: ConnectionId
ours = cid 0x11
original = cid 0x22
clientScid = cid 0x33
retryId = cid 0x44

token :: ResetToken
token = ResetToken (B.replicate 16 0x55)

newConnInfo :: NewConn
newConnInfo = NewConn path (ours, token) original Nothing clientScid False False

feed :: [Input] -> Conn -> (Conn, [Output])
feed ins c0 = foldl' (\(c, outs) i -> let (c', o) = step t0 i c in (c', outs ++ o)) (c0, []) ins

-- | A server with Initial keys 1 (read) and 2 (write).
server :: Conn
server = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
                   (fst (newConn defaultConnSettings t0 newConnInfo)))

-- | The server with Handshake keys 3 and 4 too.
serverHs :: Conn
serverHs = fst (feed [Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)]] server)

client :: Conn
client = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
                   (either error fst (newClient defaultConnSettings t0 (ClientStart path original clientScid "localhost" False))))

packet :: PacketType -> ConnectionId -> ConnectionId -> ByteString -> Packet
packet ty dcid scid tok = Packet ty (bytesOf dcid) (if ty == OneRtt then B.empty else bytesOf scid) tok 0 0

-- | A packet the server receives from the client.
fromClient :: PacketType -> Packet
fromClient ty = packet ty ours clientScid B.empty

first :: PacketType -> Word8
first ty = case ty of
  Initial -> 0xc0
  Handshake -> 0xe0
  _ -> 0x40

opening :: Level -> Word64 -> Opening
opening lvl pn = Opening lvl pn Current (first (case lvl of InitialSpace -> Initial; HandshakeSpace -> Handshake; _ -> OneRtt)) clientScid

opened :: Level -> Word64 -> [Frame] -> Input
opened lvl pn fs = PacketOpened path (opening lvl pn) (encodeFrames fs)

-- | The transport error of the close we sealed, read from its packets.
closedWith :: [Output] -> Maybe TransportError
closedWith outs = case [ TransportError e | SealClose (OutDatagram ps) <- outs, p <- ps
                                          , Right fs <- [decodeFrames OneRtt (outPayload p)]
                                          , ConnectionClose e (Just _) _ <- fs ] of
  x : _ -> Just x
  [] -> Nothing

dropped :: [Output] -> [DropReason]
dropped outs = [ r | Dropped r <- outs ]

provided :: [Output] -> [(Level, ByteString)]
provided outs = [ (l, b) | TlsProvide l b <- outs ]

discarded :: [Output] -> [KeyId]
discarded outs = [ k | KeysDiscard k <- outs ]

paramsOf :: Role -> ByteString
paramsOf role = encodeTransportParameters tp []
  where
    tp = case role of
      Client -> defaultTransportParameters { tpInitialSourceConnectionId = Just (bytesOf clientScid) }
      Server -> defaultTransportParameters
        { tpInitialSourceConnectionId = Just (bytesOf ours)
        , tpOriginalDestinationConnectionId = Just (bytesOf original) }

hq :: ByteString
hq = B.pack (map (fromIntegral . fromEnum) "hq-interop")

------------------------------------------------------------------------
-- Starting

serverStart :: Property
serverStart = conjoin
  [ snd (newConn defaultConnSettings t0 newConnInfo) === [InitialKeys original]
  , snd (newConn defaultConnSettings t0 newConnInfo { ncRetryScid = Just retryId }) === [InitialKeys retryId]
  , connValidated (fst (newConn defaultConnSettings t0 newConnInfo { ncValidated = True })) === True
  , connValidated server === False ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.2
-- # This Destination Connection ID MUST be at least 8 bytes in length.
clientStart :: Property
clientStart = conjoin
  [ fmap snd (newClient defaultConnSettings t0 (ClientStart path original clientScid "x" False))
      === Right [InitialKeys original, TlsProvide InitialSpace B.empty]
  , either (const True) (const False) (newClient defaultConnSettings t0 (ClientStart path (ConnectionId (B.replicate 7 1)) clientScid "x" False))
      === True
  , either (const False) (const True) (newClient defaultConnSettings t0 (ClientStart path (ConnectionId (B.replicate 8 1)) clientScid "x" False))
      === True ]

-- | The core's defaults, each written out: a change to one is a change
-- to a decision, made here too.
settingsDefaults :: Property
settingsDefaults = defaultConnSettings === ConnSettings
  { csAlpn = ["hq-interop"]
  , csParameters = defaultTransportParameters                                -- Q13
      { tpMaxIdleTimeout = 30000, tpInitialMaxData = 1048576
      , tpInitialMaxStreamDataBidiRemote = 1048576, tpInitialMaxStreamDataUni = 4096
      , tpInitialMaxStreamsBidi = 100, tpInitialMaxStreamsUni = 8 }
  , csBufferedMax = 10                                                       -- Q9
  , csAckDelay = milliseconds 20                                             -- Q11
  , csAmplification = 3                                                      -- RFC 9000 Section 8.1
  , csFlightCap = Nothing
  , csInitialRtt = milliseconds 333                                          -- RFC 9002 Section 6.2.2
  , csHandshakeTimeout = Just (milliseconds 10000)                           -- T4, part 5
  , csConfidentialityLimit = 8388608                                         -- 2^23: RFC 9001 Section 6.6, AES-GCM
  , csIntegrityLimit = 68719476736 }                                         -- 2^36: ChaCha20-Poly1305

ourParameters :: Property
ourParameters =
  let s = decodeTransportParameters Server (ourTransportParameters (fst (newConn defaultConnSettings t0 newConnInfo { ncRetryScid = Just retryId })))
      c = decodeTransportParameters Client (ourTransportParameters client)
      -- under the defaults, all of them: the idle timeout, windows and
      -- stream counts Q13's, the rest absent or the RFC's defaults (no
      -- disable_active_migration, no preferred_address)
      ours' = TransportParameters
        { tpOriginalDestinationConnectionId = Nothing, tpMaxIdleTimeout = 30000
        , tpStatelessResetToken = Nothing, tpMaxUdpPayloadSize = 65527, tpInitialMaxData = 1048576
        , tpInitialMaxStreamDataBidiLocal = 0, tpInitialMaxStreamDataBidiRemote = 1048576
        , tpInitialMaxStreamDataUni = 4096, tpInitialMaxStreamsBidi = 100, tpInitialMaxStreamsUni = 8
        , tpAckDelayExponent = 3, tpMaxAckDelay = 25, tpDisableActiveMigration = False
        , tpPreferredAddress = Nothing, tpActiveConnectionIdLimit = 2
        , tpInitialSourceConnectionId = Nothing, tpRetrySourceConnectionId = Nothing }
  in conjoin
       [ s === Right ours' { tpOriginalDestinationConnectionId = Just (bytesOf original)
                           , tpInitialSourceConnectionId = Just (bytesOf ours)
                           , tpStatelessResetToken = Just (B.replicate 16 0x55)
                           , tpRetrySourceConnectionId = Just (bytesOf retryId) }
       , c === Right ours' { tpInitialSourceConnectionId = Just (bytesOf clientScid) } ]

------------------------------------------------------------------------
-- Admitted

-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.2
-- # Receivers
-- # SHOULD ignore any subsequent packets with a different Destination
-- # Connection ID than the first packet in the datagram.
wrongIds :: Property
wrongIds = conjoin
  [ admitPacket server 1200 (bytesOf ours) (fromClient Initial) === Unmask (KeyId 1)
  , admitPacket server 1200 (bytesOf original) (fromClient Initial) === Refuse WrongConnectionId
  , admitPacket server 1200 (bytesOf (cid 9)) (packet Initial (cid 9) clientScid B.empty) === Refuse WrongConnectionId
  , admitPacket server 1200 (bytesOf original) (packet Initial original clientScid B.empty) === Unmask (KeyId 1)
  , admitPacket retried 1200 (bytesOf retryId) (packet Initial retryId clientScid B.empty) === Unmask (KeyId 1)
  , admitPacket serverHs 1200 (bytesOf original) (packet Handshake original clientScid B.empty) === Refuse WrongConnectionId
  , admitPacket client 50 (bytesOf clientScid) (packet Initial clientScid ours B.empty) === Unmask (KeyId 1)
  , admitPacket client 50 (bytesOf original) (packet Initial original ours B.empty) === Refuse WrongConnectionId ]
  where retried = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1)]] (fst (newConn defaultConnSettings t0 newConnInfo { ncRetryScid = Just retryId })))

-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
-- # A server MUST discard an Initial packet that is carried in a UDP
-- # datagram with a payload that is smaller than the smallest allowed
-- # maximum datagram size of 1200 bytes.
shortInitial :: Property
shortInitial = conjoin
  [ admitPacket server 1199 (bytesOf ours) (fromClient Initial) === Refuse ShortInitialDatagram
  , admitPacket server 1200 (bytesOf ours) (fromClient Initial) === Unmask (KeyId 1)
  , admitPacket serverHs 100 (bytesOf ours) (fromClient Handshake) === Unmask (KeyId 3)
    -- a client takes a server's short Initial datagram (review G6)
  , admitPacket client 100 (bytesOf clientScid) (packet Initial clientScid ours B.empty) === Unmask (KeyId 1) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.2
-- # Initial packets sent by the server MUST set the Token Length field
-- # to 0; clients that receive an Initial packet with a non-zero Token
-- # Length field MUST either discard the packet or generate a
-- # connection error of type PROTOCOL_VIOLATION.
serverToken :: Property
serverToken = conjoin
  [ admitPacket client 1200 (bytesOf clientScid) (packet Initial clientScid ours (B.pack [1])) === Refuse TokenFromServer
  , admitPacket server 1200 (bytesOf ours) (packet Initial ours clientScid (B.pack [1])) === Unmask (KeyId 1) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.2
-- # Once a
-- # client has received a valid Initial packet from the server, it MUST
-- # discard any subsequent packet it receives on that connection with a
-- # different Source Connection ID.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.2
-- # if
-- # subsequent Initial packets include a different Source Connection ID,
-- # they MUST be discarded.
sourceHeld :: Property
sourceHeld =
  let -- the client has opened the server's first Initial, from ours
      c = fst (feed [PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours) (encodeFrames [Ping])] client)
      cHs = fst (feed [Tls [TlsKeys HandshakeSpace Read (KeyId 3)]] c)
  in conjoin
       [ connPeerId c === ours
       , admitPacket c 1200 (bytesOf clientScid) (packet Initial clientScid ours B.empty) === Unmask (KeyId 1)
       , admitPacket c 1200 (bytesOf clientScid) (packet Initial clientScid (cid 9) B.empty) === Refuse WrongConnectionId
       , admitPacket cHs 1200 (bytesOf clientScid) (packet Handshake clientScid (cid 9) B.empty) === Refuse WrongConnectionId
       , admitPacket client 1200 (bytesOf clientScid) (packet Initial clientScid (cid 9) B.empty) === Unmask (KeyId 1)
       , admitPacket server 1200 (bytesOf ours) (packet Initial ours (cid 9) B.empty) === Refuse WrongConnectionId
         -- the server's rule is for Initials
       , admitPacket serverHs 1200 (bytesOf ours) (packet Handshake ours (cid 9) B.empty) === Unmask (KeyId 3) ]

noKeys :: Property
noKeys = conjoin
  [ admitPacket server 1200 (bytesOf ours) (fromClient Handshake) === Refuse NoKeysYet
  , admitPacket server 1200 (bytesOf ours) (fromClient ZeroRtt) === Refuse NoKeysYet
  , admitPacket afterHs 1200 (bytesOf ours) (fromClient Initial) === Refuse KeysDiscarded ]
  where afterHs = fst (feed [opened HandshakeSpace 0 [Ping]] serverHs)

-- = https://www.rfc-editor.org/rfc/rfc9001#section-5.7
-- # Even if it has 1-RTT secrets, a client MUST NOT
-- # process incoming 1-RTT protected packets before the TLS handshake is
-- # complete.
buffered :: Property
buffered =
  let full = fst (feed (replicate 10 (PacketBuffered path t0 (B.pack [1]))) serverHs)
      (over, outs) = feed [PacketBuffered path t0 (B.pack [2])] full
  in conjoin
       [ admitPacket serverHs 1200 (bytesOf ours) (fromClient OneRtt) === Buffer
         -- the 1-RTT read key alone is not enough (RFC 9001 Section 5.7)
       , admitPacket (fst (feed [Tls [TlsKeys ApplicationSpace Read (KeyId 5)]] serverHs)) 1200 (bytesOf ours) (fromClient OneRtt) === Buffer
       , admitPacket serverDone 1200 (bytesOf ours) (fromClient OneRtt) === Unmask (KeyId 5)
       , connBuffered full === 10
       , admitPacket full 1200 (bytesOf ours) (fromClient OneRtt) === Refuse BufferedKeysFull
       , dropped outs === [BufferedKeysFull]
       , connBuffered over === 10 ]

------------------------------------------------------------------------
-- Opened

packetNumber :: Property
packetNumber =
  let later = fst (feed [opened InitialSpace 300 [Ping]] server)
  in conjoin
       [ planOpen server (fromClient Initial) 0xc0 5 1 === OpenWith (KeyId 1) (Opening InitialSpace 5 Current 0xc0 clientScid)
         -- 0x2d near 300 with one octet: 301 (RFC 9000 Appendix A.3)
       , planOpen later (fromClient Initial) 0xc0 0x2d 1 === OpenWith (KeyId 1) (Opening InitialSpace 301 Current 0xc0 clientScid)
       , planOpen server (fromClient Handshake) 0xe0 0 1 === DropPacket NoKeysYet ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2
-- # An endpoint MUST treat receipt of a packet that has a non-zero value
-- # for these bits after removing both packet and header protection as
-- # a connection error of type PROTOCOL_VIOLATION.
reservedBits :: Property
reservedBits =
  let (sI, outI) = feed [PacketOpened path (opening InitialSpace 0) { opFirst = 0xc4 } (encodeFrames [Crypto 0 (B.pack [1])])] server
      (_, outH) = feed [PacketOpened path (opening HandshakeSpace 0) { opFirst = 0xe8 } (encodeFrames [Ping])] serverHs
  in conjoin
       [ dropped outI === [ForgeableInitial]
       , provided outI === []
       , S.largestReceived (connSpace InitialSpace sI) === Nothing
       , closedWith outH === Just (protocolViolation) ]

duplicate :: Property
duplicate =
  let (_, outs) = feed [ opened InitialSpace 0 [Crypto 0 (B.pack [1])], opened InitialSpace 0 [Crypto 1 (B.pack [2])] ] server
      -- decoding comes before the duplicate check: an authenticated
      -- duplicate that does not decode is the peer's own doing (part 5,
      -- review C9)
      (_, outsH) = feed [ opened HandshakeSpace 0 [Ping], opened HandshakeSpace 0 [Ping, Stream 0 0 (B.pack [1]) False] ] serverHs
  in conjoin [ provided outs === [(InitialSpace, B.pack [1])], dropped outs === [DuplicatePacket]
             , closedWith outsH === Just protocolViolation ]

crypto :: Property
crypto =
  let (_, outs) = feed [ opened InitialSpace 0 [Crypto 3 (B.pack [4, 5])]
                       , opened InitialSpace 1 [Crypto 0 (B.pack [1, 2, 3])]
                       , opened InitialSpace 2 [Crypto 0 (B.pack [1, 2, 3, 4])] ] server
  in provided outs === [(InitialSpace, B.pack [1, 2, 3, 4, 5])]
       .&&. closedWith (snd (feed [opened HandshakeSpace 0 [Crypto 20000 (B.pack [1])]] serverHs)) === Just (cryptoBufferExceeded)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.1
-- # An endpoint SHOULD treat receipt of an acknowledgment for a packet it
-- # did not send as a connection error of type PROTOCOL_VIOLATION, if it
-- # is able to detect the condition.
ackUnsent :: Property
ackUnsent =
  let (sI, outI) = feed [opened InitialSpace 0 [Crypto 0 (B.pack [1]), Ack 0 0 [(0, 0)] Nothing]] server
      (_, outH) = feed [opened HandshakeSpace 0 [Ack 0 0 [(0, 0)] Nothing]] serverHs
  in conjoin
       [ dropped outI === [ForgeableInitial], provided outI === []
       , closedWith outI === Nothing, connState sI === Handshaking
       , closedWith outH === Just (protocolViolation) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.20
-- # A
-- # server MUST treat receipt of a HANDSHAKE_DONE frame as a connection
-- # error of type PROTOCOL_VIOLATION.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.7
-- # A server MUST treat receipt
-- # of a NEW_TOKEN frame as a connection error of type
-- # PROTOCOL_VIOLATION.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.7
-- # A client MUST treat receipt
-- # of a NEW_TOKEN frame with an empty Token field as a connection
-- # error of type FRAME_ENCODING_ERROR.
refused :: Property
refused = conjoin
  [ -- not permitted in a Handshake packet: the decoder refuses it
    closedWith (snd (feed [opened HandshakeSpace 0 [HandshakeDone]] serverHs)) === Just (protocolViolation)
  , closedWith (snd (feed [onConfirmed [HandshakeDone]] serverDone)) === Just (protocolViolation)
  , closedWith (snd (feed [onConfirmed [NewToken (B.pack [1])]] serverDone)) === Just (protocolViolation)
  , closedWith (snd (feed [onConfirmedC [NewToken B.empty]] clientDone)) === Just (frameEncodingError)
  , closedWith (snd (feed [onConfirmedC [NewToken (B.pack [1])]] clientDone)) === Nothing ]

-- the peer's close drains (part 4): every key freed at once, the end
-- three PTOs later (999 ms each before an RTT sample)
peerClose :: Property
peerClose =
  let (c, outs) = feed [opened HandshakeSpace 0 [ConnectionClose 0x0a (Just 0) (B.pack [7])]] serverHs
      (c', outs') = step (addDuration t0 (milliseconds 2997)) Timeout c
  in conjoin
       [ connState c === Draining
       , discarded outs === [KeyId 1, KeyId 2, KeyId 3, KeyId 4]
       , [ t | DrainingUntil t <- outs ] === [addDuration t0 (milliseconds 2997)]
       , [ () | Closed _ <- outs ] === []
       , [ r | Closed r <- outs' ] === [ClosedByPeer (TransportCode protocolViolation 0) (B.pack [7])]
       , connState c' === Ended
       , [ () | ToEndpoint ConnClosed <- outs' ] === [()] ]

keyUpdate :: Property
keyUpdate =
  -- the next keys open 10, below the highest of the current phase (RFC 9001 Section 6.4)
  let s = fst (feed [onConfirmed [Ping] ] serverDone)
      s2 = fst (feed [PacketOpened path (Opening ApplicationSpace 20 Current 0x40 (ConnectionId B.empty)) (encodeFrames [Ping])] s)
      (_, outs) = feed [PacketOpened path (Opening ApplicationSpace 10 Next 0x44 (ConnectionId B.empty)) (encodeFrames [Ping])] s2
  in closedWith outs === Just (keyUpdateError)

afterEnd :: Property
afterEnd =
  let closing = fst (feed [Shutdown 0 B.empty] serverHs)
      (ended, outs) = step (addDuration t0 (milliseconds 2997)) Timeout closing
  in conjoin
       [ dropped (snd (feed [opened HandshakeSpace 0 [Ping]] ended)) === [AfterClose]
       , admitPacket ended 1200 (bytesOf ours) (fromClient Handshake) === Refuse AfterClose
       , [ r | Closed r <- outs ] === [ClosedByUs (ApplicationCode 0) B.empty]
         -- the read keys the closing state kept go at the end
       , discarded outs === [KeyId 1, KeyId 3]
         -- and the spaces kept with them (space-leak review L-6)
       , counterexample "nothing held while closing" (spaces closing =/= map S.newSpace [minBound .. maxBound])
       , spaces ended === map S.newSpace [minBound .. maxBound]
         -- and, closing once confirmed, the 1-RTT space
       , counterexample "nothing held in 1-RTT while closing" (connSpace ApplicationSpace confirmedClosing =/= S.newSpace ApplicationSpace)
       , connState confirmedEnded === Ended
       , spaces confirmedEnded === map S.newSpace [minBound .. maxBound] ]
  where
    spaces c = [ connSpace k c | k <- [minBound .. maxBound] ]
    confirmedClosing = fst (feed [onConfirmed [Ping], Shutdown 0 B.empty] serverDone)
    confirmedEnded = fst (step (addDuration t0 (milliseconds 20000)) Timeout confirmedClosing)

-- confirmed at t0, nothing heard after: the default idle timeout ends
-- it, silently (before confirmation the handshake's deadline comes
-- first: part 5)
silentPeer :: Property
silentPeer =
  let (still, _) = step (addDuration t0 (milliseconds 29999)) Timeout serverDone
      (ended, outs) = step (addDuration t0 (milliseconds 30000)) Timeout serverDone
  in conjoin
       [ connState still =/= Ended
       , connState ended === Ended
       , [ r | Closed r <- outs ] === [IdleTimeout]
       , [ () | Transmit _ _ <- outs ] === [] ]

------------------------------------------------------------------------
-- The precedence of errors (part 5; docs/quic-design.md, "The
-- precedence of errors, as the code has it")

-- | The close we sealed: its code and frame type.
closeOf :: [Output] -> Maybe (TransportError, Word64)
closeOf outs = case [ (TransportError e, ft) | SealClose (OutDatagram ps) <- outs, p <- ps
                                             , Right fs <- [decodeFrames OneRtt (outPayload p)]
                                             , ConnectionClose e (Just ft) _ <- fs ] of
  x : _ -> Just x
  [] -> Nothing

-- | Frames that decode are refused for their meaning in order: the
-- first refused frame's type is the close's (in a Handshake packet the
-- decoder would refuse both, which tests the decoder, not the order).
meaningInOrder :: Property
meaningInOrder = conjoin
  [ closeOf (snd (feed [onConfirmed [HandshakeDone, NewToken (B.pack [1])]] serverDone)) === Just (protocolViolation, 0x1e)
  , closeOf (snd (feed [onConfirmed [NewToken (B.pack [1]), HandshakeDone]] serverDone)) === Just (protocolViolation, 0x07) ]

-- | A frame the decoder refuses anywhere in the packet wins over an
-- earlier frame refused for its meaning.
decodingFirst :: Property
decodingFirst =
  let payload = encodeFrames [NewToken (B.pack [1])] <> B.pack [0x1f]
      (_, outs) = feed [PacketOpened path (Opening ApplicationSpace 0 Current 0x40 (ConnectionId B.empty)) payload] serverDone
  in closeOf outs === Just (frameEncodingError, 0x1f)

-- | CRYPTO, then a frame refused: by the decoder (a STREAM frame, not
-- permitted in a Handshake packet), or for its meaning (an ACK of a
-- packet never sent). Either closes, and TLS is given nothing.
refusedAfterCrypto :: Property
refusedAfterCrypto =
  let (_, outsD) = feed [opened HandshakeSpace 0 [Crypto 0 (B.pack [1]), Stream 0 0 (B.pack [2]) False]] serverHs
      (_, outsM) = feed [opened HandshakeSpace 0 [Crypto 0 (B.pack [1]), Ack 0 0 [(0, 0)] Nothing]] serverHs
  in conjoin
       [ closeOf outsD === Just (protocolViolation, 0x0a), provided outsD === []
       , closeOf outsM === Just (protocolViolation, 0x02), provided outsM === [] ]

-- | In an Initial, which anyone can forge: dropped whole, TLS given
-- nothing, and no timer moved (the handshake's deadline is still the
-- earliest, from the connection's creation).
initialAfterCrypto :: Property
initialAfterCrypto =
  let (c, outs) = feed [opened InitialSpace 0 [Crypto 0 (B.pack [1]), Stream 0 0 (B.pack [2]) False]] server
  in conjoin
       [ dropped outs === [ForgeableInitial], provided outs === [], closeOf outs === Nothing
       , connState c === Handshaking
       , [ t | Deadline t <- outs ] === [addDuration t0 (milliseconds 10000)] ]

-- | The datagram's Initial is dropped, its Handshake packet processed:
-- the first Handshake packet validates and discards the Initial keys.
failedThenValid :: Property
failedThenValid =
  let (c, outs) = feed [ DatagramArrived path 1200
                       , opened InitialSpace 0 [Ack 0 0 [(0, 0)] Nothing]
                       , opened HandshakeSpace 0 [Ping] ] serverHs
  in conjoin
       [ dropped outs === [ForgeableInitial], closeOf outs === Nothing
       , connState c === Handshaking
       , discarded outs === [KeyId 1, KeyId 2] ]

-- | The first packet's error closes. The rest of that datagram is
-- neither counted nor answered (part 4, S6): a packet that does not
-- decode is dropped, one that does is silent, and the close's code is
-- unchanged. The next datagram's packets are answered, the first and the
-- second (part 4's answers at 1, 2, 4, 8).
closeThenMore :: Property
closeThenMore =
  let (c, outs) = feed [ DatagramArrived path 1200
                       , opened HandshakeSpace 0 [HandshakeDone]
                       , opened HandshakeSpace 1 [NewToken (B.pack [1])]
                       , opened HandshakeSpace 2 [Ping] ] serverHs
      (_, outs') = feed [ DatagramArrived path 1200, opened HandshakeSpace 3 [Ping], opened HandshakeSpace 4 [Ping] ] c
      sends o = length [ () | SendClose _ <- o ]
  in conjoin
       [ closeOf outs === Just (protocolViolation, 0x1e)
       , length [ () | SealClose _ <- outs ] === 1
       , sends outs === 1
       , dropped outs === [AfterClose]
       , connState c === Closing
       , sends outs' === 2 ]

------------------------------------------------------------------------
-- Keys and the handshake

-- | The server after TLS completes: 1-RTT read 5, write 6.
serverDone :: Conn
serverDone = fst (feed [Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                            , TlsDone hq (paramsOf Client) ]] serverHs)

onConfirmed :: [Frame] -> Input
onConfirmed fs = PacketOpened path (Opening ApplicationSpace 0 Current 0x40 (ConnectionId B.empty)) (encodeFrames fs)

-- | A client that has the server's first Initial (from ours), its
-- Handshake keys, and TLS complete.
clientDone :: Conn
clientDone = fst (feed
  [ PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours) (encodeFrames [Ping])
  , Tls [TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)]
  , Tls [ TlsKeys ApplicationSpace Read (KeyId 5), TlsKeys ApplicationSpace Write (KeyId 6)
        , TlsDone hq (paramsOf Server) ] ] client)

onConfirmedC :: [Frame] -> Input
onConfirmedC = onConfirmed

-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.1
-- # Thus, a client MUST discard Initial keys when it first sends a
-- # Handshake packet and a server MUST discard Initial keys when it first
-- # successfully processes a Handshake packet.
firstHandshake :: Property
firstHandshake =
  let (s, outs) = feed [opened HandshakeSpace 0 [Ping]] serverHs
      (_, failed) = feed [opened HandshakeSpace 0 [Ack 5 0 [(5, 5)] Nothing]] serverHs
  in conjoin
       [ connValidated s === True
       , discarded outs === [KeyId 1, KeyId 2]
       , connDiscarded s === [InitialSpace]
       , dropped (snd (feed [opened InitialSpace 0 [Ping]] s)) === [KeysDiscarded]
         -- not if the Handshake packet fails
         -- the close's write keys, not the Initial discard's; the read
         -- keys stay while closing
       , discarded failed === [KeyId 2, KeyId 4]
       , counterexample "a client does not discard on receiving one"
           (InitialSpace `notElem` connDiscarded (fst (feed [opened HandshakeSpace 0 [Ping]] (fst (feed [Tls [TlsKeys HandshakeSpace Read (KeyId 3)]] client))))) ]

cryptoCloses :: Property
cryptoCloses =
  let held = fst (feed [opened InitialSpace 0 [Crypto 5 (B.pack [1])]] server)
  in conjoin
       [ closedWith (snd (feed [Tls [TlsKeys HandshakeSpace Read (KeyId 3)]] held)) === Just (protocolViolation)
       , closedWith (snd (feed [Tls [TlsKeys HandshakeSpace Write (KeyId 4)]] held)) === Nothing
         -- the 1-RTT write key comes before the client's Finished: the
         -- Finished still goes to TLS (review E2)
       , provided (snd (feed [ Tls [TlsKeys ApplicationSpace Write (KeyId 6)]
                             , opened HandshakeSpace 0 [Crypto 0 (B.pack [9])] ] serverHs))
           === [(HandshakeSpace, B.pack [9])]
       , closedWith (snd (feed [ Tls [TlsKeys ApplicationSpace Read (KeyId 5)]
                               , opened HandshakeSpace 0 [Crypto 0 (B.pack [9])] ] serverHs))
           === Just (protocolViolation) ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-8.1
-- # When using ALPN, endpoints MUST immediately close a connection (see
-- # Section 10.2 of [QUIC-TRANSPORT]) with a no_application_protocol TLS
-- # alert (QUIC error code 0x0178; see Section 4.8) if an application
-- # protocol is not negotiated.
tlsChecks :: Property
tlsChecks =
  let done alpn raw = snd (feed [Tls [TlsDone alpn raw]] serverHs)
      badIds = encodeTransportParameters defaultTransportParameters { tpInitialSourceConnectionId = Just (B.pack [1]) } []
      clientBadIds = snd (feed [Tls [TlsDone hq (encodeTransportParameters defaultTransportParameters
                         { tpInitialSourceConnectionId = Just (bytesOf ours), tpOriginalDestinationConnectionId = Just (bytesOf (cid 9)) } [])]]
                         (fst (feed [PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours) (encodeFrames [Ping])] client)))
  in conjoin
       [ closedWith (done (B.pack [1, 2]) (paramsOf Client)) === Just (cryptoError 120)
       , closedWith (done hq (B.pack [0x01])) === Just (transportParameterError)
       , closedWith (done hq badIds) === Just (transportParameterError)
       , closedWith (done hq (paramsOf Server)) === Just (transportParameterError)   -- server-only parameters from a client
       , closedWith clientBadIds === Just (transportParameterError)
       , closedWith (done hq (paramsOf Client)) === Nothing
       , fmap tpInitialSourceConnectionId (connPeerParameters serverDone) === Just (Just (bytesOf clientScid)) ]

serverConfirms :: Property
serverConfirms =
  let (s, outs) = feed [Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                            , TlsDone hq (paramsOf Client) ]] serverHs
  in conjoin
       [ connState s === Confirmed
       , [ () | HandshakeConfirmed <- outs ] === [()]
       , [ () | ToEndpoint HandshakeCompleted <- outs ] === [()]
       , discarded outs === [KeyId 3, KeyId 4]
       , (HandshakeSpace `elem` connDiscarded s) === True ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.2
-- # An endpoint MUST discard its Handshake keys when the TLS handshake is
-- # confirmed (Section 4.1.2).
clientConfirms :: Property
clientConfirms =
  let (c, outs) = feed [onConfirmedC [HandshakeDone]] clientDone
  in conjoin
       [ connState clientDone === Complete
       , connState c === Confirmed
       , discarded outs === [KeyId 3, KeyId 4]
       , connState (fst (feed [onConfirmedC [Ping]] clientDone)) === Complete
         -- a second TlsDone changes nothing (review G2 of part 3.3)
       , connState (fst (feed [Tls [TlsDone hq (paramsOf Server)]] c)) === Confirmed ]

alerts :: Property
alerts = conjoin
  [ closedWith (snd (feed [Tls [TlsAlert 40]] serverHs)) === Just (TransportError 0x0128)
  , closedWith (snd (feed [Tls [TlsAlert 47]] serverHs)) === Just (TransportError 0x012f)
  , closedWith (snd (feed [Tls [TlsFailed]] serverHs)) === Just (TransportError 0x0128) ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-6
-- # Endpoints MUST treat the
-- # receipt of a TLS KeyUpdate message as a connection error of type
-- # 0x010a, equivalent to a fatal TLS alert of unexpected_message; see
-- # Section 4.8.
oneRttCrypto :: Property
oneRttCrypto = conjoin
  [ closedWith (snd (feed [onConfirmed [Crypto 0 (B.pack [1])]] serverDone)) === Just (cryptoError 0x0a)
  , provided (snd (feed [onConfirmedC [Crypto 0 (B.pack [1])]] clientDone)) === [(ApplicationSpace, B.pack [1])] ]

replayed :: Property
replayed =
  let pending = fst (feed [ PacketBuffered path (Time 1) (B.pack [1]), PacketBuffered path (Time 2) (B.pack [2]) ] serverHs)
      (s, outs) = feed [Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                            , TlsDone hq (paramsOf Client) ]] pending
      (_, notYet) = feed [Tls [TlsKeys ApplicationSpace Read (KeyId 5)]] pending
  in conjoin
       [ [ r | Replay r <- outs ] === [[(path, Time 1, B.pack [1]), (path, Time 2, B.pack [2])]]
       , connBuffered s === 0
       , [ r | Replay r <- notYet ] === [] ]

counted :: Property
counted = connReceived (fst (feed [DatagramArrived path 1200, DatagramArrived path 37] server)) === 1237

------------------------------------------------------------------------
-- Retry

-- | The client after TLS has written its ClientHello.
hello :: ByteString
hello = B.pack [1 .. 200]

clientHello :: Conn
clientHello = fst (feed [Tls [TlsSend InitialSpace hello]] client)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.3
-- # A client MUST NOT reset the packet number for any packet number space
-- # after processing a Retry packet.
retryActed :: Property
retryActed =
  -- that the whole ClientHello goes again after part was sent is
  -- part 3.2's test, which sends
  let (c, outs) = feed [RetryReceived retryId (B.pack [9, 9])] clientHello
  in conjoin
       [ discarded outs === [KeyId 1, KeyId 2]
       , [ i | InitialKeys i <- outs ] === [retryId]
       , connPeerId c === retryId
       , connOriginalDcid c === original
       , connOurId c === clientScid
       , fmap fst (S.cryptoNextFrame 1000 (connSpace InitialSpace c)) === Just (Crypto 0 hello)
       , property (InitialSpace `notElem` connDiscarded c) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.2
-- # A client MUST accept and process at most one Retry packet for each
-- # connection attempt.  After the client has received and processed an
-- # Initial or Retry packet from the server, it MUST discard any
-- # subsequent Retry packets that it receives.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.2
-- # A client
-- # MUST discard a Retry packet with a zero-length Retry Token field.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.1
-- # A client MUST
-- # discard a Retry packet that contains a Source Connection ID field
-- # that is identical to the Destination Connection ID field of its
-- # Initial packet.
retryDiscarded :: Property
retryDiscarded =
  let once1 = fst (feed [RetryReceived retryId (B.pack [9])] clientHello)
      afterInitial = fst (feed [PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours) (encodeFrames [Ping])] clientHello)
      d c tok scid = dropped (snd (feed [RetryReceived scid tok] c))
  in conjoin
       [ d once1 (B.pack [9]) (cid 0x45) === [RetryDiscarded]
       , d afterInitial (B.pack [9]) retryId === [RetryDiscarded]
       , d clientHello B.empty retryId === [RetryDiscarded]
       , d clientHello (B.pack [9]) original === [RetryDiscarded]
       , d server (B.pack [9]) retryId === [RetryDiscarded]
       , d clientHello (B.pack [9]) retryId === [] ]
