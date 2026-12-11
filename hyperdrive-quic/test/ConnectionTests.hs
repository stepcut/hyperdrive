{-# LANGUAGE OverloadedStrings #-}
-- | The connection core's receiving side (step 2, part 3.1), driven
-- with packets and TLS events built in the test: what is admitted, how
-- each frame is handled, the order errors take, keys discarded, the
-- handshake confirmed, early 1-RTT packets buffered, a client's Retry.
module ConnectionTests (connectionTests) where

import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.Maybe (isJust)
import Data.Word (Word64, Word8)
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames, encodeStreamLast)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..), writeKey)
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
  , testGroup "streams: receiving (step 3, part 3a)"
    [ testProperty "the peer's streams open implicitly, lowest first, by STREAM, RESET_STREAM and STREAM_DATA_BLOCKED (R14)" (once streamsOpen)
    , testProperty "past the limit sent: STREAM_LIMIT_ERROR, bidirectional and unidirectional" (once streamLimits)
    , testProperty "frames for our streams not yet opened, and sending frames on the peer's unidirectional ones: STREAM_STATE_ERROR (R6)" (once streamStates)
    , testProperty "data in order to the application, the fin with the last; a copy" (once streamDelivery)
    , testProperty "the connection's limit: the sum of the largest offsets (FLOW_CONTROL_ERROR)" (once connFlow)
    , testProperty "consumed: MAX_STREAM_DATA and MAX_DATA at half the window, in the next packet" (once creditFrames)
    , testProperty "a reset: the application told, the credit back at once, MAX_DATA when due" (once resetCredit)
    , testProperty "pieces out of order: 1024 a stream, 4096 a connection, then INTERNAL_ERROR" (once piecesCaps)
    , testProperty "at a client: the server's streams open, ours are STREAM_STATE_ERROR, the limit (R11)" (once clientStreams)
    , testProperty "a MAX_STREAM_DATA owed is dropped once the final size is known (R8)" (once dueAfterEnd)
    , testProperty "MAX_DATA and MAX_STREAM_DATA only in 1-RTT packets, though Initial keys are live" (once flowOneRttOnly)
    , testProperty "the frames that fit, in order: the room shrinks with each" (once fitting)
    ]
  , testGroup "streams: sending (step 3, part 3b-i)"
    [ testProperty "octets sent in order, the fin with the last; no answer to a send that ends the stream" (once sendBasic)
    , testProperty "each send answered by StreamWritable with the room left, at once while there is room (R12)" (once sendAnswered)
    , testProperty "past the room: no answer until acknowledgements free some; a send meanwhile is misuse, the fin alone is not" (once sendWaiting)
    , testProperty "acknowledgements in any order: StreamAcknowledged for the prefix's growth, then StreamWritable" (once sendAcknowledged)
    , testProperty "the peer's limits: each stream's and the connection's; the fin withheld, or alone" (once sendLimits)
    , testProperty "the schedule: non-incremental streams one after another, in ascending order (RFC 9218)" (once sendOrder)
    , testProperty "room of exactly nothing is no answer: a stream at 1 MiB, the connection at 2 MiB" (once sendRoomZero)
    , testProperty "a stream waiting on the connection's room answered by another stream's acknowledgement" (once sendOthersAck)
    , testProperty "two streams in one packet share the connection's credit" (once sendCreditShared)
    , testProperty "a frame that takes the rest of the packet has no Length (R19)" (once sendNoLength)
    , testProperty "no frame under 128 octets cut short by the packet: the next packet instead (R19)" (once sendFloor)
    , testProperty "misuse: after the fin, on the peer's unidirectional stream, on a stream not opened" (once sendMisuse)
    , testProperty "a send once closing is ignored" (once sendClosing)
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

------------------------------------------------------------------------
-- Streams: receiving (step 3, part 3a)

-- | A 1-RTT packet from the client, numbered.
oneRtt :: Word64 -> [Frame] -> Input
oneRtt n fs = PacketOpened path (Opening ApplicationSpace n Current 0x40 (ConnectionId B.empty)) (encodeFrames fs)

-- | Frames in packets numbered from 1, one each, each in a datagram of
-- 1200 octets: the fixture's address is not validated, and each
-- datagram lets the server send three times as much.
packets :: [[Frame]] -> [Input]
packets fss = concat [ [DatagramArrived path 1200, oneRtt n fs] | (n, fs) <- zip [1 ..] fss ]

opens :: [Output] -> [Word64]
opens outs = [ s | StreamOpened (StreamId s) <- outs ]

streamOutputs :: [Output] -> [(Word64, ByteString, Bool)]
streamOutputs outs = [ (s, d, f) | StreamData (StreamId s) d f <- outs ]

-- | The frames of the 1-RTT packets we sent.
sentFrames :: [Output] -> [Frame]
sentFrames outs = [ f | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps
                      , Right fs <- [decodeFrames OneRtt (outPayload p)], f <- fs ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # The receiving part of a stream initiated by a peer (types 1 and 3 for
-- # a client, or 0 and 2 for a server) is created when the first STREAM,
-- # STREAM_DATA_BLOCKED, or RESET_STREAM frame is received for that
-- # stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # Before a stream is created, all streams of the same type with lower-
-- # numbered stream IDs MUST be created.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-2.1
-- # A stream ID that is
-- # used out of order results in all streams of that type with lower-
-- # numbered stream IDs also being opened.
streamsOpen :: Property
streamsOpen =
  let (_, o1) = feed (packets [[Stream 8 0 "x" False]]) serverDone
      (_, o2) = feed (packets [[StreamDataBlocked 6 0]]) serverDone
      (_, o3) = feed (packets [[ResetStream 4 9 0]]) serverDone
      (c4, o4) = feed (packets [[Stream 8 0 "x" False], [Stream 4 0 "y" False]]) serverDone
  in conjoin
       [ opens o1 === [0, 4, 8]
       , opens o2 === [2, 6]
       , opens o3 === [0, 4], [ s | StreamResetByPeer (StreamId s) _ <- o3 ] === [4]
       , counterexample "a lower stream already opened is not opened again" (opens o4 === [0, 4, 8])
       , connState c4 === Confirmed ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.6
-- # Endpoints MUST NOT exceed the limit set by their peer.  An endpoint
-- # that receives a frame with a stream ID exceeding the limit it has
-- # sent MUST treat this as a connection error of type
-- # STREAM_LIMIT_ERROR; see Section 11 for details on error handling.
streamLimits :: Property
streamLimits = conjoin
  [ closeOf (snd (feed (packets [[Stream (4 * 99) 0 "x" False]]) serverDone)) === Nothing
  , closeOf (snd (feed (packets [[Stream (4 * 100) 0 "x" False]]) serverDone)) === Just (streamLimitError, 0x08)
  , closeOf (snd (feed (packets [[Stream (4 * 7 + 2) 0 "x" False]]) serverDone)) === Nothing
  , closeOf (snd (feed (packets [[ResetStream (4 * 8 + 2) 0 0]]) serverDone)) === Just (streamLimitError, 0x04) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.8
-- # An endpoint MUST terminate the connection with error
-- # STREAM_STATE_ERROR if it receives a STREAM frame for a locally
-- # initiated stream that has not yet been created, or for a send-only
-- # stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.10
-- # Receiving a MAX_STREAM_DATA frame for a locally
-- # initiated stream that has not yet been created MUST be treated as a
-- # connection error of type STREAM_STATE_ERROR.  An endpoint that
-- # receives a MAX_STREAM_DATA frame for a receive-only stream MUST
-- # terminate the connection with error STREAM_STATE_ERROR.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.5
-- # Receiving a STOP_SENDING frame for a
-- # locally initiated stream that has not yet been created MUST be
-- # treated as a connection error of type STREAM_STATE_ERROR.  An
-- # endpoint that receives a STOP_SENDING frame for a receive-only stream
-- # MUST terminate the connection with error STREAM_STATE_ERROR.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.4
-- # An endpoint that receives a RESET_STREAM frame for a send-only stream
-- # MUST terminate the connection with error STREAM_STATE_ERROR.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.13
-- # An endpoint that receives a STREAM_DATA_BLOCKED frame for a send-only
-- # stream MUST terminate the connection with error STREAM_STATE_ERROR.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # For bidirectional streams initiated by a peer, receipt of a
-- # MAX_STREAM_DATA or STOP_SENDING frame for the sending part of the
-- # stream also creates the receiving part.
streamStates :: Property
streamStates = conjoin
  [ counterexample (show f) (closeOf (snd (feed (packets [[f]]) serverDone)) === Just (streamStateError, ft))
  | (f, ft) <- [ (Stream 1 0 "x" False, 0x08), (Stream 3 0 "x" False, 0x08), (ResetStream 3 0 0, 0x04)
               , (StreamDataBlocked 1 0, 0x15), (StreamDataBlocked 3 0, 0x15), (MaxStreamData 1 5, 0x11), (StopSending 3 0, 0x05)
               , (MaxStreamData 2 5, 0x11), (StopSending 2 0, 0x05) ] ]
  .&&. counterexample "the sending frames on the peer's bidirectional stream open it"
         (opens (snd (feed (packets [[MaxStreamData 0 5], [StopSending 4 0]]) serverDone)) === [0, 4])

streamDelivery :: Property
streamDelivery =
  let (_, outs) = feed (packets [[Stream 0 3 "def" True], [Stream 0 0 "abc" False]]) serverDone
      (_, empty) = feed (packets [[Stream 0 0 "" False]]) serverDone
      (_, finAlone) = feed (packets [[Stream 0 0 "abc" False], [Stream 0 3 "" True]]) serverDone
  in conjoin
       [ streamOutputs outs === [(0, "abcdef", True)]
       , counterexample "the fin alone, after the data" (streamOutputs finAlone === [(0, "abc", False), (0, "", True)])
       , counterexample "an empty frame opens, delivers nothing" (streamOutputs empty === [] .&&. opens empty === [0]) ]

-- | Two streams whose final sizes, set by empty frames with the fin, add
-- up past the connection's 1 MiB.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # A receiver MUST close the connection with an error of type
-- # FLOW_CONTROL_ERROR if the sender violates the advertised connection
-- # or stream data limits; see Section 11 for details on error handling.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.5
-- # The receiver MUST use the final size of the stream to
-- # account for all bytes sent on the stream in its connection-level flow
-- # controller.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.9
-- # An endpoint MUST terminate a connection with an error of type
-- # FLOW_CONTROL_ERROR if it receives more data than the maximum data
-- # value that it has sent.
connFlow :: Property
connFlow = conjoin
  [ closeOf (snd (feed (packets [[Stream 0 600000 "" True], [Stream 4 448576 "" True]]) serverDone)) === Nothing
  , closeOf (snd (feed (packets [[Stream 0 600000 "" True], [Stream 4 448577 "" True]]) serverDone)) === Just (flowControlError, 0x08)
  , closeOf (snd (feed (packets [[Stream 0 1048577 "" True]]) serverDone)) === Just (flowControlError, 0x08)
  , counterexample "a reset's final size counts"
      (closeOf (snd (feed (packets [[Stream 0 600000 "" True], [ResetStream 4 0 448577]]) serverDone)) === Just (flowControlError, 0x04))
  , counterexample "a reset's final size within"
      (closeOf (snd (feed (packets [[Stream 0 600000 "" True], [ResetStream 4 0 448576]]) serverDone)) === Nothing)
  , counterexample "a repeated frame counts once (R20)"
      (closeOf (snd (feed (packets [[Stream 0 600000 "" True], [Stream 0 600000 "" True], [Stream 4 448576 "" True]]) serverDone)) === Nothing) ]

-- | 524,288 octets on stream 0, half of each window: consuming 524,287
-- sends nothing; one more, both limits raised, in the next packet.
creditFrames :: Property
creditFrames =
  let half = 524288
      (c, _) = feed (packets [[Stream 0 0 (B.replicate half 1) False]]) serverDone
      (c1, o1) = feed [StreamConsumed (StreamId 0) (half - 1)] c
      (c2, o2) = feed [StreamConsumed (StreamId 0) 1] c1
      (c3, o3) = feed [Probe] c2
      -- the packet carrying them alone is ack-eliciting
      eliciting = [ fmap (map S.sentAckEliciting . fst) (S.ackReceived [(n, n)] (connSpace ApplicationSpace c3))
                  | Transmit _ ds <- o2, OutDatagram ps <- ds, p <- ps
                  , Right fs <- [decodeFrames OneRtt (outPayload p)], all isLimit fs, let n = outNumber p ]
      limits = [ f | f <- sentFrames o2, isLimit f ]
      isLimit f = case f of
        MaxData _ -> True
        MaxStreamData _ _ -> True
        _ -> False
  in conjoin
       [ [ f | f <- sentFrames o1, isLimit f ] === []
       , limits === [MaxData (fromIntegral half + 1048576), MaxStreamData 0 (fromIntegral half + 1048576)]
       , counterexample "sent once, not in every later packet" ([ f | f <- sentFrames o3, isLimit f ] === [])
       , counterexample "ack-eliciting" (eliciting === [Right [True]]) ]

-- | A reset at 600,000 of a stream with 10 octets delivered: the credit
-- for all of it back at once, so MAX_DATA (past half the window).
resetCredit :: Property
resetCredit =
  let (_, outs) = feed (packets [[Stream 0 0 "0123456789" False], [ResetStream 0 7 600000]]) serverDone
  in conjoin
       [ [ (s, e) | StreamResetByPeer (StreamId s) e <- outs ] === [(0, 7)]
       , [ m | MaxData m <- sentFrames outs ] === [600000 + 1048576] ]

-- | 1024 one-octet pieces out of order on a stream are held; one more
-- closes. Five streams of 819 each are 4095; one more on a sixth fits,
-- two more close.
piecesCaps :: Property
piecesCaps =
  let pieces s k = [ Stream s (2 * i + 1) "x" False | i <- [0 .. k - 1] ]
      oneStream k = closeOf (snd (feed (packets (map pure (pieces 0 k))) serverDone))
      across extra = closeOf (snd (feed (packets (map pure (concat [ pieces (4 * s) 819 | s <- [0 .. 4] ] ++ pieces 20 extra))) serverDone))
      -- four streams' 1024 each, the first reset, then 1024 on a fifth
      afterReset = closeOf (snd (feed (packets (map pure (concat [ pieces (4 * s) 1024 | s <- [0 .. 3] ]
                                                         ++ [ResetStream 0 0 4000] ++ pieces 16 1024))) serverDone))
  in conjoin
       [ oneStream 1024 === Nothing
       , oneStream 1025 === Just (internalError, 0x08)
       , across 1 === Nothing
       , across 2 === Just (internalError, 0x08)
       , counterexample "a reset's pieces no longer count" (afterReset === Nothing) ]

-- | At a client the server's streams are the peer's: 1 and 5 open, 0
-- and 2 are ours, 3 is the server's unidirectional.
clientStreams :: Property
clientStreams = conjoin
  [ opens (snd (feed [oneRtt 1 [Stream 1 0 "x" False]] clientDone)) === [1]
  , opens (snd (feed [oneRtt 1 [Stream 5 0 "x" False]] clientDone)) === [1, 5]
  , conjoin [ counterexample (show f) (closeOf (snd (feed [oneRtt 1 [f]] clientDone)) === Just (streamStateError, ft))
            | (f, ft) <- [ (Stream 0 0 "x" False, 0x08), (ResetStream 2 0 0, 0x04)
                         , (MaxStreamData 3 5, 0x11), (StopSending 3 0, 0x05) ] ]
  , closeOf (snd (feed [oneRtt 1 [Stream (4 * 100 + 1) 0 "x" False]] clientDone)) === Just (streamLimitError, 0x08) ]

-- | A raise owed but not sent (no datagram counted, so no
-- amplification allowance), then, still with none, the stream's size
-- becomes known: when a datagram gives room, the raise is not sent, the
-- MAX_DATA is.
dueAfterEnd :: Property
dueAfterEnd =
  let half = 524288
      (c, _) = feed [oneRtt 1 [Stream 0 0 (B.replicate half 1) False]] serverDone
      (c1, o1) = feed [StreamConsumed (StreamId 0) half] c
      ended f = sentFrames (snd (feed [oneRtt 2 [f], DatagramArrived path 1200] c1))
      streamLimit fs = [ () | MaxStreamData _ _ <- fs ]
  in conjoin
       [ counterexample "owed, not sent" (streamLimit (sentFrames o1) === [])
       , counterexample "after a reset" (streamLimit (ended (ResetStream 0 0 600000)) === [])
       , counterexample "after a fin" (streamLimit (ended (Stream 0 (fromIntegral half) "" True)) === [])
       , counterexample "MAX_DATA still sent" (length [ () | MaxData _ <- ended (ResetStream 0 0 600000) ] === 1)
       , counterexample "and the raise when the stream goes on"
           (streamLimit (ended (Stream 0 (fromIntegral half) "y" False)) === [()]) ]

-- | The server fixture still has its Initial keys (it has processed no
-- Handshake packet; its Handshake keys went at confirmation): data on
-- stream 0 consumed to half the window, and the limits go in a 1-RTT
-- packet, not the Initial packet built first.
flowOneRttOnly :: Property
flowOneRttOnly =
  let half = 524288
      (c, _) = feed (packets [[Stream 0 0 (B.replicate half 1) False]]) serverDone
      (_, outs) = feed [StreamConsumed (StreamId 0) half] c
      limitsBy = [ outKey p | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps
                            , Right fs <- [decodeFrames OneRtt (outPayload p)], any isLimit fs ]
      isLimit f = case f of
        MaxData _ -> True
        MaxStreamData _ _ -> True
        _ -> False
  in conjoin
       [ counterexample "Initial keys still there" (isJust (writeKey InitialSpace (connKeys c)))
       , limitsBy === [KeyId 6] ]

fitting :: Property
fitting = conjoin
  [ map fst (takeFitting 4 [(1 :: Int, "aaa"), (2, "bbb")]) === [1]
  , map fst (takeFitting 6 [(1 :: Int, "aaa"), (2, "bbb")]) === [1, 2]
  , counterexample "in order: one too large stops the rest" (map fst (takeFitting 4 [(1 :: Int, "aaaaa"), (2, "b")]) === []) ]

------------------------------------------------------------------------
-- Streams: sending (step 3, part 3b-i)

-- | The client's limits on what we send: 10 MiB on the connection and
-- on each stream it opens, unless changed.
clientLimits :: (TransportParameters -> TransportParameters) -> ByteString
clientLimits f = encodeTransportParameters (f tp) []
  where tp = defaultTransportParameters { tpInitialSourceConnectionId = Just (bytesOf clientScid)
                                        , tpInitialMaxData = 10485760, tpInitialMaxStreamDataBidiLocal = 10485760 }

-- | A server after TLS completes with the client's limits, its address
-- validated by a Handshake packet, with the client's streams 0 and 4
-- open.
serving :: (TransportParameters -> TransportParameters) -> Conn
serving f = fst (feed [ opened HandshakeSpace 0 [Ping]
                      , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                            , TlsDone hq (clientLimits f) ]
                      , oneRtt 1 [Stream 0 0 "GET" True, Stream 4 0 "GET" True] ] serverHs)

-- | The same, its address not validated: it sends only as datagrams
-- arrive.
servingUnvalidated :: (TransportParameters -> TransportParameters) -> Conn
servingUnvalidated f = fst (feed [ Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                                       , TlsDone hq (clientLimits f) ]
                                 , oneRtt 1 [Stream 0 0 "GET" True, Stream 4 0 "GET" True] ] serverHs)

-- | The STREAM frames sent.
streamsSent :: [Output] -> [(Word64, Word64, ByteString, Bool)]
streamsSent outs = [ (s, o, d, f) | Stream s o d f <- sentFrames outs ]

-- | A stream's octets sent, in order.
octetsSent :: Word64 -> [Output] -> ByteString
octetsSent sid outs = B.concat [ d | (s, _, d, _) <- streamsSent outs, s == sid ]

-- | The 1-RTT packets sent: number, payload, frames.
oneRttSent :: [Output] -> [(Word64, ByteString, [Frame])]
oneRttSent outs = [ (outNumber p, outPayload p, fs) | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps
                  , outKey p == KeyId 6, Right fs <- [decodeFrames OneRtt (outPayload p)] ]

-- | The numbers of the 1-RTT packets that carried stream data.
dataPacketsOf :: [Output] -> [Word64]
dataPacketsOf outs = [ n | (n, _, fs) <- oneRttSent outs, any isStream fs ]
  where isStream f = case f of
          Stream {} -> True
          _ -> False

-- | The numbers of the 1-RTT packets that carried a stream's data.
packetsOf :: Word64 -> [Output] -> [Word64]
packetsOf sid outs = [ n | (n, _, fs) <- oneRttSent outs, or [ s == sid | Stream s _ _ _ <- fs ] ]

-- | The sizes of the datagrams sent.
datagramSizes :: [Output] -> [Int]
datagramSizes outs = [ datagramSize d | Transmit _ ds <- outs, d <- ds ]

-- | An ACK of these packet numbers, as the client's packet n.
ackOf :: Word64 -> [Word64] -> Input
ackOf n pns = oneRtt n [Ack (maximum pns) 0 (ranges (reverse (sortedUnique pns))) Nothing]
  where
    sortedUnique = foldr insert []
    insert x [] = [x]
    insert x (y : ys) | x < y = x : y : ys | x == y = y : ys | otherwise = y : insert x ys
    -- highest first
    ranges [] = []
    ranges (h : rest) = let run = takeRun h rest in (h - fromIntegral (length run), h) : ranges (drop (length run) rest)
    takeRun h rest = [ x | (x, i) <- zip rest [1 ..], x == h - i ]

misuses :: [Output] -> [Misuse]
misuses outs = [ m | ProtocolMisuse m <- outs ]

writables :: [Output] -> [(Word64, Int)]
writables outs = [ (s, n) | StreamWritable (StreamId s) n <- outs ]

acknowledged :: [Output] -> [(Word64, Int)]
acknowledged outs = [ (s, n) | StreamAcknowledged (StreamId s) n <- outs ]

sendBasic :: Property
sendBasic =
  let (_, outs) = feed [StreamSend (StreamId 0) ["hel", "lo"] True] (serving id)
  in conjoin [ streamsSent outs === [(0, 0, "hello", True)], writables outs === [] ]

sendAnswered :: Property
sendAnswered =
  let (c, o1) = feed [StreamSend (StreamId 0) ["abc"] False] (serving id)
      (_, o2) = feed [StreamSend (StreamId 0) ["de"] True] c
  in conjoin
       [ writables o1 === [(0, 1048576 - 3)], streamsSent o1 === [(0, 0, "abc", False)]
       , streamsSent o2 === [(0, 3, "de", True)], writables o2 === [] ]

-- | 1.5 MiB on stream 0: more than its 1 MiB of room, so no answer.
big :: Int
big = 1572864

sendWaiting :: Property
sendWaiting =
  let (c, o1) = feed [StreamSend (StreamId 0) [B.replicate big 1] False] (serving id)
      (_, o2) = feed [StreamSend (StreamId 0) ["x"] False] c
      (_, o3) = feed [StreamSend (StreamId 0) [] False] c
      (_, o4) = feed [StreamSend (StreamId 0) [] True] c
      (_, o5) = feed [StreamSend (StreamId 4) ["y"] False] c
      (c4, _) = feed [StreamSend (StreamId 0) [] True] c
      (_, o6) = feed [ackOf 2 (dataPacketsOf o1)] c4
  in conjoin
       [ counterexample "all sent, no answer" (B.length (octetsSent 0 o1) === big .&&. writables o1 === [])
       , counterexample "octets before the answer" (misuses o2 === [SentBeforeWritable (StreamId 0)] .&&. closeOf o2 === Just (internalError, 0))
       , counterexample "nothing before the answer" (misuses o3 === [SentBeforeWritable (StreamId 0)])
       , counterexample "the fin alone" (misuses o4 === [] .&&. streamsSent o4 === [(0, fromIntegral big, "", True)])
       , counterexample "another stream: the connection's 2 MiB less 1.5"
           (writables o5 === [(4, 2097152 - big - 1)])
       , counterexample "after the fin, room freed answers nothing" (acknowledged o6 === [(0, big)] .&&. writables o6 === []) ]

sendAcknowledged :: Property
sendAcknowledged =
  let (c, o1) = feed [StreamSend (StreamId 0) [B.replicate big 1] False] (serving id)
      pns = dataPacketsOf o1
      (lastOne, rest) = (last pns, init pns)
      (c2, o2) = feed [ackOf 2 [lastOne]] c
      (c3, o3) = feed [ackOf 3 (take 10 rest)] c2
      (c4, o4) = feed [ackOf 4 (drop 10 rest)] c3
      (_, o5) = feed [ackOf 5 pns] c4
      firstTen = sum [ B.length d | (n, _, fs) <- oneRttSent o1, n `elem` take 10 rest, Stream 0 _ d _ <- fs ]
  in conjoin
       [ counterexample "the last packet: not the prefix" (acknowledged o2 === [] .&&. writables o2 === [])
       , counterexample "the first ten: freed, still past the room" (acknowledged o3 === [(0, firstTen)] .&&. writables o3 === [])
       , counterexample "the rest: all freed, and the answer" (acknowledged o4 === [(0, big - firstTen)] .&&. writables o4 === [(0, 1048576)])
       , counterexample "answered once: a repeated ACK answers nothing" (acknowledged o5 === [] .&&. writables o5 === [])
       , counterexample "no datagram over 1200 octets" (all (<= 1200) (datagramSizes o1))
       , counterexample "packets of stream data alone are ack-eliciting"
           (fmap (all S.sentAckEliciting . fst) (S.ackReceived [(head pns, lastOne)] (connSpace ApplicationSpace c)) === Right True) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-2.2
-- # An endpoint MUST NOT send data on any stream without ensuring that it
-- # is within the flow control limits set by its peer.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # Senders MUST NOT send data in excess of either limit.
sendLimits :: Property
sendLimits =
  let limited = serving (\tp -> tp { tpInitialMaxData = 5000, tpInitialMaxStreamDataBidiLocal = 3000 })
      (_, o1) = feed [StreamSend (StreamId 0) [bytes 10000] False, StreamSend (StreamId 4) [bytes 10000] False] limited
      (_, o2) = feed [StreamSend (StreamId 0) [bytes 3000] True] limited
      (_, o3) = feed [StreamSend (StreamId 0) [bytes 3001] True] limited
      (_, o4) = feed [StreamSend (StreamId 0) [bytes 5000] False, StreamSend (StreamId 4) [] True] (serving (\tp -> tp { tpInitialMaxData = 3000 }))
      bytes n = B.replicate n 7
      fins o = [ s | (s, _, _, True) <- streamsSent o ]
  in conjoin
       [ counterexample "the stream's 3000, the connection's 5000" ((B.length (octetsSent 0 o1), B.length (octetsSent 4 o1)) === (3000, 2000))
       , counterexample "the fin with the last octet at the limit" (B.length (octetsSent 0 o2) === 3000 .&&. fins o2 === [0])
       , counterexample "withheld with an octet left" (B.length (octetsSent 0 o3) === 3000 .&&. fins o3 === [])
       , counterexample "alone with the connection's credit spent" (B.length (octetsSent 0 o4) === 3000 .&&. [ f | f@(4, _, _, _) <- streamsSent o4 ] === [(4, 0, "", True)]) ]

sendOrder :: Property
sendOrder =
  let (c, o1) = feed [StreamSend (StreamId 4) [B.replicate 3000 4] True, StreamSend (StreamId 0) [B.replicate 3000 0] True] (servingUnvalidated id)
      (_, o2) = feed [DatagramArrived path 100000] c
      order = [ s | (s, _, _, _) <- streamsSent (o1 ++ o2) ]
      runs = foldr (\x acc -> case acc of { y : _ | y == x -> acc; _ -> x : acc }) [] order
  in conjoin
       [ counterexample "blocked first" (length (streamsSent o1) < 3)
       , counterexample (show order) (runs === [0, 4] .||. (take 1 order === [4] .&&. drop 1 runs === [0, 4]))
       , B.length (octetsSent 0 (o1 ++ o2)) === 3000, B.length (octetsSent 4 (o1 ++ o2)) === 3000 ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.8
-- # If this bit is set to 0, the Length
-- #       field is absent and the Stream Data field extends to the end of
-- #       the packet.
sendNoLength :: Property
sendNoLength =
  let (_, outs) = feed [StreamSend (StreamId 0) [B.replicate 5000 1] False] (serving id)
      full = [ (payload, f) | (_, payload, fs) <- oneRttSent outs, f@(Stream _ _ d _) <- [last fs], B.length d > 500 ]
      fullDatagrams = [ datagramSize d | Transmit _ ds <- outs, d@(OutDatagram ps) <- ds
                      , or [ B.length sd > 500 | p <- ps, outKey p == KeyId 6, Right fs@(_ : _) <- [decodeFrames OneRtt (outPayload p)]
                                               , Stream _ _ sd _ <- [last fs] ] ]
  in counterexample (show (length full)) $
       length full >= 3
       .&&. conjoin [ counterexample (show (s, o, B.length d)) (encodeStreamLast s o [d] fin `B.isSuffixOf` payload)
                    | (payload, Stream s o d fin) <- full ]
       .&&. counterexample "each full datagram exactly 1200 octets: the room used to the last" (fullDatagrams === map (const 1200) full)

-- | Stream 0 with k octets and stream 4 with more than a packet, sent
-- together: the first packet's room left after stream 0's frame
-- decides whether stream 4 has a frame in it.
sendFloor :: Property
sendFloor =
  let firstPacket k = case oneRttSent (snd (feed [DatagramArrived path 100000] queued)) of
        (_, _, fs) : _ -> [ (s, B.length d) | Stream s _ d _ <- fs ]
        [] -> []
        where queued = fst (feed [ StreamSend (StreamId 0) [B.replicate k 0] True
                                 , StreamSend (StreamId 4) [B.replicate 5000 4] True ] (servingUnvalidated id))
      -- alone, stream 4 fills a packet with its data and 2 octets more
      -- (type and ID; no Length)
      alone = case oneRttSent (snd (feed [DatagramArrived path 100000]
                (fst (feed [StreamSend (StreamId 4) [B.replicate 5000 4] True] (servingUnvalidated id))))) of
        (_, _, fs) : _ -> sum [ B.length d | Stream _ _ d _ <- fs ]
        [] -> 0
      -- stream 0's frame takes k + 4 (type, ID, a 2-octet Length);
      -- stream 4's room is then alone + 2 - k - 4, less its 2 octets
      withRoom r = firstPacket (alone - 4 - r)
  in counterexample (show (alone, withRoom 127, withRoom 128)) $ conjoin
       [ map fst (withRoom 127) === [0]
       , withRoom 128 === [(0, alone - 4 - 128), (4, 128)]
       , counterexample "all a stream has, however small" (map fst (firstPacket 10) === [0, 4]) ]

-- | Stream 0 sends exactly 1 MiB: its room is 0, so it waits. Stream 4
-- sends exactly 1 MiB: the connection holds 2 MiB, so it waits too.
-- Stream 4's packets acknowledged: it is answered, stream 0 (its own
-- room still 0) not.
sendRoomZero :: Property
sendRoomZero =
  let (c1, o1) = feed [StreamSend (StreamId 0) [B.replicate 1048576 0] False] (serving id)
      (c2, o2) = feed [StreamSend (StreamId 4) [B.replicate 1048576 4] False] c1
      (_, o3) = feed [ackOf 2 (packetsOf 4 o2)] c2
  in conjoin
       [ counterexample "stream 0 at 1 MiB" (writables o1 === [])
       , counterexample "the connection at 2 MiB" (writables o2 === [])
       , counterexample "stream 4 freed: answered; stream 0 not"
           (acknowledged o3 === [(4, 1048576)] .&&. writables o3 === [(4, 1048576)]) ]

-- | Stream 0 sends 1.5 MiB and ends; stream 4's 600 KiB then passes the
-- connection's 2 MiB, though not its own 1 MiB. Stream 0's packets
-- acknowledged answer stream 4.
sendOthersAck :: Property
sendOthersAck =
  let (c1, o1) = feed [StreamSend (StreamId 0) [B.replicate big 0] True] (serving id)
      (c2, o2) = feed [StreamSend (StreamId 4) [B.replicate 614400 4] False] c1
      (_, o3) = feed [ackOf 2 (packetsOf 0 o1)] c2
  in conjoin
       [ counterexample "stream 4 waits" (writables o2 === [])
       , counterexample "stream 0's acknowledgement answers it"
           (acknowledged o3 === [(0, big)] .&&. writables o3 === [(4, 1048576 - 614400)]) ]

-- | The connection's credit is 1000: stream 0's 600 and stream 4's 400
-- go in the first packet, which has room for more.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.9
-- # All data sent in STREAM frames counts toward this limit.  The sum of
-- # the final sizes on all streams -- including streams in terminal
-- # states -- MUST NOT exceed the value advertised by a receiver.
sendCreditShared :: Property
sendCreditShared =
  let (c, o1) = feed [ StreamSend (StreamId 0) [B.replicate 600 0] True
                     , StreamSend (StreamId 4) [B.replicate 10000 4] False ] (servingUnvalidated (\tp -> tp { tpInitialMaxData = 1000 }))
      (_, o2) = feed [DatagramArrived path 100000] c
      firstPacket = case oneRttSent o2 of
        (_, _, fs) : _ -> [ (s, B.length d) | Stream s _ d _ <- fs ]
        [] -> []
  in conjoin
       [ counterexample "nothing before the datagram" (streamsSent o1 === [])
       , counterexample "both in the first packet" (firstPacket === [(0, 600), (4, 400)])
       , counterexample "no more" (B.length (octetsSent 4 o2) === 400) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.5
-- # An endpoint MUST NOT send data on a stream at or beyond the final
-- # size.
sendMisuse :: Property
sendMisuse =
  let c = serving id
      (_, afterFin) = feed [StreamSend (StreamId 0) [] True, StreamSend (StreamId 0) [] True] c
      (_, uni) = feed [oneRtt 2 [Stream 2 0 "x" False], StreamSend (StreamId 2) ["y"] False] c
      (_, ours) = feed [StreamSend (StreamId 1) ["y"] False] c
      (_, oursUni) = feed [StreamSend (StreamId 3) ["y"] False] c
      (_, unopened) = feed [StreamSend (StreamId 8) ["y"] False] c
  in conjoin
       [ misuses afterFin === [SentAfterFin (StreamId 0)], closeOf afterFin === Just (internalError, 0)
       , misuses uni === [SentOnReceiveOnly (StreamId 2)]
       , misuses ours === [SentOnUnopened (StreamId 1)]
       , misuses oursUni === [SentOnUnopened (StreamId 3)]
       , misuses unopened === [SentOnUnopened (StreamId 8)] ]

sendClosing :: Property
sendClosing =
  let (c, _) = feed [Shutdown 0 ""] (serving id)
      (_, outs) = feed [StreamSend (StreamId 0) ["late"] False] c
      notDeadline o = case o of
        Deadline _ -> False
        _ -> True
  in conjoin [ filter notDeadline outs === [], connState c === Closing ]
