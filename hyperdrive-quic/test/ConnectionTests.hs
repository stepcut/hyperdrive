{-# LANGUAGE OverloadedStrings #-}
-- | The connection core's receiving side (step 2, part 3.1), driven
-- with packets and TLS events built in the test: what is admitted, how
-- each frame is handled, the order errors take, keys discarded, the
-- handshake confirmed, early 1-RTT packets buffered, a client's Retry.
module ConnectionTests (connectionTests) where

import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.List (nub, permutations, sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Word (Word64, Word8)
import Answered
import Hyperdrive.Priority (Priority, mkPriority)
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types hiding (StopSending)
import qualified Hyperdrive.QUIC.Stream as St
import qualified Hyperdrive.QUIC.Connection.Types as T
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames, encodeStreamLast, maxStreamCount)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..), sealedInPhase, writeKey)
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..))
import qualified Hyperdrive.QUIC.Space as S
import qualified Hyperdrive.QUIC.Recovery as R
import qualified Hyperdrive.QUIC.Congestion as CC
import Hyperdrive.QUIC.Congestion (SendStop(..))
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
    , testProperty "a packet's CRYPTO goes to TLS once, last, and the timer waits for the answer (step 5, the hostile client)" (once cryptoOnce)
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
    , testProperty "StreamFinished once, with the last of a stream's octets and its fin acknowledged, in any order (step 7, 7b)" (once sendFinished)
    , testProperty "StreamFinished: not of a part that was reset or stopped, and one or the other when both come together" (once sendFinishedOrNot)
    , testProperty "the peer's limits: each stream's and the connection's; the fin withheld, or alone" (once sendLimits)
    , testProperty "the schedule: non-incremental streams one after another, in ascending order (RFC 9218)" (once sendOrder)
    , testProperty "room of exactly nothing is no answer: a stream at 1 MiB, the connection at 2 MiB" (once sendRoomZero)
    , testProperty "a stream waiting on the connection's room answered by another stream's acknowledgement" (once sendOthersAck)
    , testProperty "two streams in one packet share the connection's credit" (once sendCreditShared)
    , testProperty "a frame that takes the rest of the packet has no Length (R19)" (once sendNoLength)
    , testProperty "no frame under 128 octets cut short by the packet: the next packet instead (R19)" (once sendFloor)
    , testProperty "misuse: after the fin, on the peer's unidirectional stream, a server's bidirectional stream, a stream not opened" (once sendMisuse)
    , testProperty "a send once closing is ignored" (once sendClosing)
    ]
  , testGroup "streams: control (step 3, part 3b-ii)"
    [ testProperty "the peer's limits raised resume what they stopped; smaller ones ignored; no waiting send answered (F15)" (once ctlLimits)
    , testProperty "STREAM_DATA_BLOCKED and DATA_BLOCKED once a limit, before STREAM frames, from state (R16, F3)" (once ctlBlocked)
    , testProperty "a held stream's owed STREAM_DATA_BLOCKED dropped by a reset and by a raise (F5)" (once ctlBlockedDropped)
    , testProperty "STREAMS_BLOCKED at the peer's limit while a stream is held; MAX_STREAMS admits it (F1, F5)" (once ctlStreamsBlocked)
    , testProperty "our streams open in order with their first send or reset, both roles; misuse out of order or before the handshake" (once ctlOpen)
    , testProperty "held past MAX_STREAMS: nothing naming it, not even its RESET_STREAM or STOP_SENDING, until admitted (F1)" (once ctlHeld)
    , testProperty "PeerStreamLimit at TlsDone and on each raise, never on a MAX_STREAMS that does not raise (R3)" (once ctlLimitTold)
    , testProperty "a client's stream: received on within bidi_local, the server's within bidi_remote (F14)" (once ctlClientWindows)
    , testProperty "StreamReset: the room freed once, the others answered, later ACKs free nothing (R10, F2)" (once ctlReset)
    , testProperty "StreamReset: after done ignored; the other direction still delivers and credits (F9)" (once ctlResetOther)
    , testProperty "STOP_SENDING received: reset in Ready, Send and Data Sent; ignored after; as a first frame (R4)" (once ctlStopReceived)
    , testProperty "STOP_SENDING received answers a waiting send; a later send or reset is ignored" (once ctlStopWaiting)
    , testProperty "StopSending: the frame unless all arrived or reset; the credit back; nothing delivered after (R2, F4)" (once ctlStopSending)
    , testProperty "StopSending drops the stream's pieces from the connection's count (R17)" (once ctlStopPieces)
    , testProperty "inputs once closing are ignored; one misuse closes once; codes past 2^62 - 1 are misuse (F12, F13)" (once ctlClosing)
    , testProperty "StreamPriority: reorders the schedule; kept across a send, a raise and an admission (R18)" (once ctlPriority)
    , testProperty "a client's datagram with an Initial ACK and a Length-less STREAM frame: the padding first (3b-i's note)" (once ctlClientPadding)
    , testProperty "the error table (R6), both roles: each stream frame on each kind of stream" (once ctlErrorTable)
    , testProperty "a model: a conforming peer and application, sends, ACKs, resets, stops, raises and releases at random" (withMaxSuccess 200 (checkCoverage ctlModel))
    ]
  , testGroup "streams: lifetime (step 3, part 3c)"
    [ testProperty "a peer's bidirectional stream freed once released and both parts terminal, in any order" (once lifeFreed)
    , testProperty "a stopped or released part is not terminal until its final size is known (4.5)" (once lifeFinalUnknown)
    , testProperty "released with the body unread: the connection credited, no MAX_STREAM_DATA, no data; a later StopSending sends nothing (F4)" (once lifeReleaseUnread)
    , testProperty "a peer's unidirectional stream freed at its end, its credit back; opened by a RESET_STREAM alone (R9)" (once lifeUni)
    , testProperty "our streams freed with no release: at the ACK of the fin or of the reset, both roles" (once lifeOurs)
    , testProperty "StreamRelease's misuse, in its order; ignored once closing (F3)" (once lifeReleaseMisuse)
    , testProperty "StreamReset after a release resets the part; the stream freed at its ACK (F11)" (once lifeResetAfterRelease)
    , testProperty "an input or frame for a freed stream is ignored, both roles; an ACK of its packets too (R1, F5)" (once lifeGone)
    , testProperty "MAX_STREAMS: one a kind a packet at the newest limit; the limit checked as sent; the 2^60 cap; the client role (F1)" (once lifeMaxStreams)
    , testProperty "rapid reset: no slot back without a release and an ACK; unidirectional churn bounded by its limit (F10); its packets, in flight, all tracked (step 4, R C4)" (once lifeRapidReset)
    ]
  , testProperty "once the client has an ACK of ours, the next names only what came after it (RFC 9000 Section 13.2.4); a late packet is still taken" (once acksForgotten)
  , testGroup "retransmission (step 4, part 4b)"
    [ testProperty "a stream's lost ranges sent again, the same octets at the same offsets, before its new data" (once lostStream)
    , testProperty "a range acknowledged late in the same ACK is not sent again; nor once reset" (once lostStreamAcked)
    , testProperty "MAX_DATA and MAX_STREAM_DATA lost: sent again at the newest limit; MAX_STREAM_DATA not once the final size is known" (once lostCredit)
    , testProperty "RESET_STREAM lost: sent again until acknowledged" (once lostReset)
    , testProperty "STOP_SENDING lost: sent again, unless the peer's RESET_STREAM came" (once lostStop)
    , testProperty "HANDSHAKE_DONE lost: sent again until acknowledged" (once lostDone)
    , testProperty "DATA_BLOCKED and STREAM_DATA_BLOCKED lost: sent again while still blocked at the limit" (once lostBlocked)
    , testProperty "STREAMS_BLOCKED lost: sent again while still blocked; MAX_STREAMS lost: the newest sent again" (once lostStreams)
    , testProperty "CRYPTO lost: sent again at its offsets, but for what was acknowledged" (once lostCrypto)
    , testProperty "lost on the loss timer, not an ACK: sent again" (once lostOnTimer)
    , testProperty "a RESET_STREAM acknowledged before the packet that sent it again is lost: not owed again" (once lostResetAfterAck)
    , testProperty "a fin alone lost, after its octets were acknowledged: the fin again, alone (Fable's review of 4b-i, G5)" (once lostFin)
    , testProperty "fins alone lost, owed again behind a stream that leaves the packet 0 octets and up: no datagram past 1200 (4b-i's E1, part 4d-iii)" (once lostFinsNoRoom)
    ]
  , testGroup "probes, the early resend and Probe n (step 4, part 4b-ii)"
    [ testProperty "a probe with nothing new: the oldest packet's octets, each probe the next; not sent again when that packet is lost" (once probeTakes)
    , testProperty "a probe whose taken records are all acknowledged: a PING" (once probePing)
    , testProperty "one packet to take: the second probe a PING, not a third copy" (once probeOnce)
    , testProperty "new data at the PTO: the probe's content; no old packet taken" (once probeNew)
    , testProperty "no early resend: at a client, for an empty CRYPTO frame, for CRYPTO past a gap" (once earlyResendNot)
    , testProperty "a duplicate with nothing in flight: the once kept for the next" (once earlyResendKept)
    , testProperty "a PING lost after its number was answered: not sent again" (once probeAnswered)
    , testProperty "Probe n's PING in an Initial forgotten at a Retry: owed again" (once probeRetry)
    ]
  , testGroup "the congestion window (step 4, part 4c-i)"
    [ testProperty "a whole datagram or none: 2,400 of window, two; 2,399, one; the default, ten; the stop at the window" (once windowWhole)
    , testProperty "under the window's hold: ACKs alone, no PING in them however many (C6); a probe past it" (once windowHold)
    , testProperty "the PING that waited out the hold goes with the first ACK once it lifts (4c-i's G4, part 4d-iii)" (once pingAfterHold)
    , testProperty "a client's padded ACK-only Initial goes past the window (quinn's rule, C7)" (once ackInitialPast)
    , testProperty "rAdvertised: a raise held by the window is not the limit; data past the one sent is FLOW_CONTROL_ERROR (M4)" (once advertisedHeld)
    , testProperty "a loss halves the window; a late ACK of the lost packet grows nothing (no undo)" (once lateNoGrowth)
    , testProperty "under the hold, HANDSHAKE_DONE and a Probe's PING wait; the PING goes when it lifts" (once heldContent)
    , testProperty "under the hold, CRYPTO waits, and the key update's PING is not added to an ACK (Fable's review of 4c-i, C3)" (once heldCryptoPing)
    , testProperty "the window counts every space's bytes in flight: an Initial and Handshake flight held at three datagrams (C3)" (once windowAcrossSpaces)
    , testProperty "a send stopped by the amplification allowance says so (G1)" (once stopAllowance)
    ]
  , testGroup "the pacer and the burst limit (step 4, part 4c-ii)"
    [ testProperty "paced: a burst, then held, the Deadline when the bucket refills, the next burst then" (once pacerHolds)
    , testProperty "pacing off: at most the initial window a step once the window has grown, the rest 1 ms on" (once (burstLimit defaultConnSettings { csPacing = False }))
    , testProperty "a smoothed RTT under 1 ms turns pacing off: the burst limit (Fable's review of 4c-ii, G3)" (once (burstLimit defaultConnSettings))
    , testProperty "held by the pacer: ACKs go, a probe goes; nothing owed, no pacer Deadline" (once pacerNotHeld)
    , testProperty "held by the pacer is not application-limited: the window grows" (once pacerGrows)
    , testProperty "neither ACKs alone nor a probe spend the pacer's tokens" (once pacerNotSpent)
    , testProperty "the pacer's wait bounded by the window's room when it is under the capacity (Fable's review, C1)" (once pacerRoomWait)
    ]
  , testGroup "the count backstop (step 4, part 4c-iii)"
    [ testProperty "at the cap: nothing ack-eliciting, ACKs alone without a PING, a probe past it; acknowledged, sending resumes" (once backstopHolds)
    , testProperty "rAdvertised under a backstop hold (F30's third)" (once advertisedBackstop)
    , testProperty "every space's packets count: an Initial and Handshake flight held at three packets" (once backstopAcrossSpaces)
    , testProperty "held by the window and the count at once: the window's stop (G3)" (once backstopAfterWindow)
    , testProperty "rAdvertised under a pacer hold (F30)" (once advertisedPaced)
    , testProperty "a duplicate client Initial: the server's Initial and Handshake CRYPTO at once, once a connection" (once earlyResend)
    , testProperty "Probe n: ProbeAcked n once; its PING sent again with the number when lost" (once probeNumbered)
    , testProperty "Probe n's PING in a level discarded: owed again at the next level" (once probeDiscarded)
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
newConnInfo = NewConn path (ours, token) original Nothing clientScid False False B.empty

feed :: [Input] -> Conn -> (Conn, [Output])
feed = feedAnswered t0

-- | A server with Initial keys 1 (read) and 2 (write).
server :: Conn
server = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
                   (fst (newConn defaultConnSettings t0 newConnInfo)))

-- | The server with Handshake keys 3 and 4 too.
serverHs :: Conn
serverHs = fst (feed [Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)]] server)

client :: Conn
client = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
                   (either error fst (newClient defaultConnSettings t0 (ClientStart path original clientScid "localhost" False B.empty))))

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
opening lvl pn = Opening lvl pn Current (first (case lvl of InitialSpace -> Initial; HandshakeSpace -> Handshake; _ -> OneRtt)) clientScid 0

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

-- | The shell answers in place, and may have freed TLS by the time it
-- came to a second 'TlsProvide'; and what the asking step says of the
-- timer would come after what the answer's step says.
cryptoOnce :: Property
cryptoOnce =
  let (_, outs) = feed [opened InitialSpace 0 [Crypto 0 "a", Ping, Crypto 1 "bc", Crypto 3 "d"]] server
  in conjoin
       [ provided outs === [(InitialSpace, "abcd")]
       , counterexample (show outs) (case reverse outs of { TlsProvide {} : _ -> True; _ -> False })
       , counterexample "no timer" (null [ () | Deadline _ <- outs ]) ]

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
  [ fmap snd (newClient defaultConnSettings t0 (ClientStart path original clientScid "x" False B.empty))
      === Right [InitialKeys original, TlsProvide InitialSpace B.empty]
  , either (const True) (const False) (newClient defaultConnSettings t0 (ClientStart path (ConnectionId (B.replicate 7 1)) clientScid "x" False B.empty))
      === True
  , either (const False) (const True) (newClient defaultConnSettings t0 (ClientStart path (ConnectionId (B.replicate 8 1)) clientScid "x" False B.empty))
      === True ]

-- | The core's defaults, each written out: a change to one is a change
-- to a decision, made here too.
settingsDefaults :: Property
settingsDefaults = show defaultConnSettings === show ConnSettings   -- its rule for paths is a function
  { csAlpn = ["hq-interop"]
  , csParameters = defaultTransportParameters                                -- Q13
      { tpMaxIdleTimeout = 30000, tpInitialMaxData = 1048576
      , tpInitialMaxStreamDataBidiLocal = 1048576                              -- 3b-ii: our own bidirectional streams'
      , tpInitialMaxStreamDataBidiRemote = 1048576, tpInitialMaxStreamDataUni = 4096
      , tpInitialMaxStreamsBidi = 100, tpInitialMaxStreamsUni = 8, tpActiveConnectionIdLimit = 4 }
  , csBufferedMax = 10                                                       -- Q9
  , csAckDelay = milliseconds 20                                             -- Q11
  , csAmplification = 3                                                      -- RFC 9000 Section 8.1
  , csFlightCap = Nothing
  , csPacing = True
  , csRecordCap = Nothing
  , csInitialWindow = Nothing
  , csInitialRtt = milliseconds 333                                          -- RFC 9002 Section 6.2.2
  , csHandshakeTimeout = Just (milliseconds 10000)                           -- T4, part 5
  , csConfidentialityLimit = 8388608                                         -- 2^23: RFC 9001 Section 6.6, AES-GCM
  , csIntegrityLimit = 68719476736                                           -- 2^36: ChaCha20-Poly1305
  , csSkipPacketNumbers = True                                               -- step 4, part 4a-ii
  , csMaxDatagram = 1200                                                     -- 4e: until step 6 sets the don't-fragment bit
  , csMtuProbeAfter = 30                                                     -- 4e, P3
  , csPathRule = defaultPathRule }                                           -- step 5, part 5d-iii: 'ruledPaths'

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
        , tpInitialMaxStreamDataBidiLocal = 1048576, tpInitialMaxStreamDataBidiRemote = 1048576
        , tpInitialMaxStreamDataUni = 4096, tpInitialMaxStreamsBidi = 100, tpInitialMaxStreamsUni = 8
        , tpAckDelayExponent = 3, tpMaxAckDelay = 25, tpDisableActiveMigration = False
        , tpPreferredAddress = Nothing, tpActiveConnectionIdLimit = 4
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
  [ admitPacket server path 1200 (bytesOf ours) (fromClient Initial) === Unmask (KeyId 1)
  , admitPacket server path 1200 (bytesOf original) (fromClient Initial) === Refuse WrongConnectionId
  , admitPacket server path 1200 (bytesOf (cid 9)) (packet Initial (cid 9) clientScid B.empty) === Refuse WrongConnectionId
  , admitPacket server path 1200 (bytesOf original) (packet Initial original clientScid B.empty) === Unmask (KeyId 1)
  , admitPacket retried path 1200 (bytesOf retryId) (packet Initial retryId clientScid B.empty) === Unmask (KeyId 1)
  , admitPacket serverHs path 1200 (bytesOf original) (packet Handshake original clientScid B.empty) === Refuse WrongConnectionId
  , admitPacket client path 50 (bytesOf clientScid) (packet Initial clientScid ours B.empty) === Unmask (KeyId 1)
  , admitPacket client path 50 (bytesOf original) (packet Initial original ours B.empty) === Refuse WrongConnectionId ]
  where retried = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1)]] (fst (newConn defaultConnSettings t0 newConnInfo { ncRetryScid = Just retryId })))

-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
-- # A server MUST discard an Initial packet that is carried in a UDP
-- # datagram with a payload that is smaller than the smallest allowed
-- # maximum datagram size of 1200 bytes.
shortInitial :: Property
shortInitial = conjoin
  [ admitPacket server path 1199 (bytesOf ours) (fromClient Initial) === Refuse ShortInitialDatagram
  , admitPacket server path 1200 (bytesOf ours) (fromClient Initial) === Unmask (KeyId 1)
  , admitPacket serverHs path 100 (bytesOf ours) (fromClient Handshake) === Unmask (KeyId 3)
    -- a client takes a server's short Initial datagram (review G6)
  , admitPacket client path 100 (bytesOf clientScid) (packet Initial clientScid ours B.empty) === Unmask (KeyId 1) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.2
-- # Initial packets sent by the server MUST set the Token Length field
-- # to 0; clients that receive an Initial packet with a non-zero Token
-- # Length field MUST either discard the packet or generate a
-- # connection error of type PROTOCOL_VIOLATION.
serverToken :: Property
serverToken = conjoin
  [ admitPacket client path 1200 (bytesOf clientScid) (packet Initial clientScid ours (B.pack [1])) === Refuse TokenFromServer
  , admitPacket server path 1200 (bytesOf ours) (packet Initial ours clientScid (B.pack [1])) === Unmask (KeyId 1) ]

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
      c = fst (feed [PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Ping])] client)
      cHs = fst (feed [Tls [TlsKeys HandshakeSpace Read (KeyId 3)]] c)
  in conjoin
       [ connPeerId c === ours
       , admitPacket c path 1200 (bytesOf clientScid) (packet Initial clientScid ours B.empty) === Unmask (KeyId 1)
       , admitPacket c path 1200 (bytesOf clientScid) (packet Initial clientScid (cid 9) B.empty) === Refuse WrongConnectionId
       , admitPacket cHs path 1200 (bytesOf clientScid) (packet Handshake clientScid (cid 9) B.empty) === Refuse WrongConnectionId
       , admitPacket client path 1200 (bytesOf clientScid) (packet Initial clientScid (cid 9) B.empty) === Unmask (KeyId 1)
       , admitPacket server path 1200 (bytesOf ours) (packet Initial ours (cid 9) B.empty) === Refuse WrongConnectionId
         -- the server's rule is for Initials
       , admitPacket serverHs path 1200 (bytesOf ours) (packet Handshake ours (cid 9) B.empty) === Unmask (KeyId 3) ]

noKeys :: Property
noKeys = conjoin
  [ admitPacket server path 1200 (bytesOf ours) (fromClient Handshake) === Refuse NoKeysYet
  , admitPacket server path 1200 (bytesOf ours) (fromClient ZeroRtt) === Refuse NoKeysYet
  , admitPacket afterHs path 1200 (bytesOf ours) (fromClient Initial) === Refuse KeysDiscarded ]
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
       [ admitPacket serverHs path 1200 (bytesOf ours) (fromClient OneRtt) === Buffer
         -- the 1-RTT read key alone is not enough (RFC 9001 Section 5.7)
       , admitPacket (fst (feed [Tls [TlsKeys ApplicationSpace Read (KeyId 5)]] serverHs)) path 1200 (bytesOf ours) (fromClient OneRtt) === Buffer
       , admitPacket serverDone path 1200 (bytesOf ours) (fromClient OneRtt) === Unmask (KeyId 5)
       , connBuffered full === 10
       , admitPacket full path 1200 (bytesOf ours) (fromClient OneRtt) === Refuse BufferedKeysFull
       , dropped outs === [BufferedKeysFull]
       , connBuffered over === 10 ]

------------------------------------------------------------------------
-- Opened

packetNumber :: Property
packetNumber =
  let later = fst (feed [opened InitialSpace 300 [Ping]] server)
  in conjoin
       [ planOpen server (fromClient Initial) 0xc0 5 1 === OpenWith (KeyId 1) (Opening InitialSpace 5 Current 0xc0 clientScid 0)
         -- 0x2d near 300 with one octet: 301 (RFC 9000 Appendix A.3)
       , planOpen later (fromClient Initial) 0xc0 0x2d 1 === OpenWith (KeyId 1) (Opening InitialSpace 301 Current 0xc0 clientScid 0)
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
       , [ t | DrainingUntil t _ <- outs ] === [addDuration t0 (milliseconds 2997)]
       , [ () | Closed _ <- outs ] === []
       , [ r | Closed r <- outs' ] === [ClosedByPeer (TransportCode protocolViolation 0) (B.pack [7])]
       , connState c' === Ended
       , [ () | ToEndpoint ConnClosed <- outs' ] === [()] ]

keyUpdate :: Property
keyUpdate =
  -- the next keys open 10, below the highest of the current phase (RFC 9001 Section 6.4)
  let s = fst (feed [onConfirmed [Ping] ] serverDone)
      s2 = fst (feed [PacketOpened path (Opening ApplicationSpace 20 Current 0x40 (ConnectionId B.empty) 0) (encodeFrames [Ping])] s)
      (_, outs) = feed [PacketOpened path (Opening ApplicationSpace 10 Next 0x44 (ConnectionId B.empty) 0) (encodeFrames [Ping])] s2
  in closedWith outs === Just (keyUpdateError)

afterEnd :: Property
afterEnd =
  let closing = fst (feed [Shutdown 0 B.empty] serverHs)
      (ended, outs) = step (addDuration t0 (milliseconds 2997)) Timeout closing
  in conjoin
       [ dropped (snd (feed [opened HandshakeSpace 0 [Ping]] ended)) === [AfterClose]
       , admitPacket ended path 1200 (bytesOf ours) (fromClient Handshake) === Refuse AfterClose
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
      (_, outs) = feed [PacketOpened path (Opening ApplicationSpace 0 Current 0x40 (ConnectionId B.empty) 0) payload] serverDone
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
onConfirmed fs = PacketOpened path (Opening ApplicationSpace 0 Current 0x40 (ConnectionId B.empty) 0) (encodeFrames fs)

-- | A client that has the server's first Initial (from ours), its
-- Handshake keys, and TLS complete.
clientDone :: Conn
clientDone = fst (feed
  [ PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Ping])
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
                         (fst (feed [PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Ping])] client)))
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
       -- the keys' step sends, and sets the timer (Fable's review of step
       -- 5, L4)
       , counterexample "asked for last, and nothing sent or timed before" $
           ([ i | InitialKeys i <- take 1 (reverse outs) ], [ () | Transmit {} <- outs ], [ () | Deadline {} <- outs ]) === ([retryId], [], [])
       , connPeerId c === retryId
       , connOriginalDcid c === original
       , connOurId c === clientScid
       , counterexample "the whole ClientHello owed again from offset 0"
           (fmap (\s -> let (ps, _, _) = St.sendTake 1000 s in (St.sendNext s, B.concat ps)) (connCrypto InitialSpace c) === Just (0, hello))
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
      afterInitial = fst (feed [PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Ping])] clientHello)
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
oneRtt n fs = PacketOpened path (Opening ApplicationSpace n Current 0x40 (ConnectionId B.empty) 0) (encodeFrames fs)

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
      (closeOf (snd (feed (packets [[Stream 0 600000 "" True], [Stream 0 600000 "" True], [Stream 4 448576 "" True]]) serverDone)) === Nothing)
  -- credit given back in the middle of a packet raises MAX_DATA, but the
  -- frames after it in the packet were sent under the limit advertised
  -- (R20; found against ngtcp2, part 3d-ii)
  , counterexample "a reset's credit is not yet advertised to the rest of its packet"
      (closeOf (snd (feed (packets [[ResetStream 0 0 600000, Stream 4 448577 "" True]]) serverDone)) === Just (flowControlError, 0x08))
  , counterexample "a unidirectional stream's credit at its end, likewise"
      (closeOf (snd (feed (packets [[Stream 2 0 (B.replicate 600000 2) True, Stream 4 448577 "" True]]) serverDone)) === Just (flowControlError, 0x08))
  , counterexample "the next packet is judged against the MAX_DATA sent"
      (closeOf (snd (feed (packets [[ResetStream 0 0 600000], [Stream 4 448577 "" True]]) serverDone)) === Nothing)
  -- past a final size and the connection's window, within the stream's:
  -- the window's error (R6; Fable's audit of part 3d, L1)
  , counterexample "past a final size and the connection's window: FLOW_CONTROL_ERROR"
      (closeOf (snd (feed (packets [[Stream 0 600000 "" True], [Stream 4 448576 "" True], [Stream 0 600000 "x" False]]) serverDone)) === Just (flowControlError, 0x08))
  , counterexample "past a final size alone: FINAL_SIZE_ERROR"
      (closeOf (snd (feed (packets [[Stream 0 600000 "" True], [Stream 0 600000 "x" False]]) serverDone)) === Just (finalSizeError, 0x08))
  , counterexample "a reset past a final size and the connection's window: FLOW_CONTROL_ERROR"
      (closeOf (snd (feed (packets [[Stream 0 600000 "" True], [Stream 4 448576 "" True], [ResetStream 0 0 600001]]) serverDone)) === Just (flowControlError, 0x04))
  , counterexample "an empty frame past a final size moves nothing: FINAL_SIZE_ERROR"
      (closeOf (snd (feed (packets [[Stream 0 600000 "" True], [Stream 4 448576 "" True], [Stream 0 600001 "" False]]) serverDone)) === Just (finalSizeError, 0x08)) ]

-- | 524,288 octets on stream 0, half of each window: consuming 524,287
-- sends nothing; one more, both limits raised, in the next packet.
creditFrames :: Property
creditFrames =
  let half = 524288
      (c, _) = feed (packets [[Stream 0 0 (B.replicate half 1) False]]) serverDone
      (c1, o1) = feed [StreamConsumed (StreamId 0) (half - 1)] c
      (c2, o2) = feed [StreamConsumed (StreamId 0) 1] c1
      (c3, o3) = feed [(Probe 0)] c2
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
serving = fst . servingWith

-- | 'serving', with what its steps sent.
servingWith :: (TransportParameters -> TransportParameters) -> (Conn, [Output])
servingWith f = (feed [ opened HandshakeSpace 0 [Ping]
                      , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                            , TlsDone hq (clientLimits f) ]
                      , oneRtt 1 [Stream 0 0 "GET" True, Stream 4 0 "GET" True] ] serverHs)

-- | 'serving' with the congestion window set aside (a 64 MiB initial
-- window, 'csInitialWindow', and no pacing, so the burst limit is that
-- window too, part 4c-ii): for the tests of streams' room, which send
-- megabytes without an ACK, where any ACK would free the room they
-- examine (step 4, part 4c).
servingUnwindowed :: (TransportParameters -> TransportParameters) -> Conn
servingUnwindowed = fst . servingSettings defaultConnSettings { csInitialWindow = Just (64 * 1048576), csPacing = False }

-- | 'servingWith' with an initial congestion window of the octets given
-- ('csInitialWindow').
servingWindow :: Int -> (TransportParameters -> TransportParameters) -> (Conn, [Output])
servingWindow w = servingSettings defaultConnSettings { csInitialWindow = Just w }

-- | 'servingWith' under the settings given.
servingSettings :: ConnSettings -> (TransportParameters -> TransportParameters) -> (Conn, [Output])
servingSettings st f = feed [ opened HandshakeSpace 0 [Ping]
                         , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                               , TlsDone hq (clientLimits f) ]
                         , oneRtt 1 [Stream 0 0 "GET" True, Stream 4 0 "GET" True] ] hs
  where
    hs = fst (feed [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
                   , Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)] ]
                   (fst (newConn st t0 newConnInfo)))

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

-- | The client's packets 1, 3 and 5, each gap making the ACK immediate;
-- then its ACK of the first of our ACKs, which named up to 3; then its
-- ACK of a packet of ours that carried none.
acksForgotten :: Property
acksForgotten =
  let (c1, o1) = feed [oneRtt 3 [Ping]] (serving id)
      (c2, o2) = feed [oneRtt 5 [Ping]] c1
      (c3, o3) = feed [oneRtt 7 [ackFrameOf (numbers o1), Ping]] c2
      -- 8 is in order: its ACK waits, and the data goes without one
      (c4, o4) = feed [oneRtt 8 [Ping], StreamSend (StreamId 0) ["abc"] False] c3
      (c5, o5) = feed [oneRtt 10 [ackFrameOf (numbers o4), Ping]] c4
      -- 2 is below what the client knows we acknowledged, but was never
      -- received: from a slower path, say
      (c6, o6) = feed [oneRtt 2 [Stream 8 0 "GET" True]] c5
      (c7, o7) = feed [oneRtt 12 [Ping]] c6
      (_, o8) = feed [oneRtt 2 [Stream 8 0 "GET" True]] c7
      numbers outs = [ n | (n, _, _) <- oneRttSent outs ]
      acks outs = [ rs | Ack _ _ rs _ <- sentFrames outs ]
  in conjoin
       [ counterexample "nothing seen yet" (acks o1 === [[(3, 3), (1, 1)]] .&&. acks o2 === [[(5, 5), (3, 3), (1, 1)]])
       , counterexample "up to 3 seen" (acks o3 === [[(7, 7), (5, 5)]])
       , counterexample "a packet without an ACK" (length (numbers o4) === 1 .&&. acks o4 === [])
       , counterexample "nothing more seen" (acks o5 === [[(10, 10), (7, 8), (5, 5)]])
       , counterexample "taken late, and acknowledged at once"
           ([ r | Dropped r <- o6 ] === [] .&&. opens o6 === [8] .&&. acks o6 === [[(10, 10), (7, 8), (5, 5), (2, 2)]])
       , counterexample "and until the client has an ACK of it" (acks o7 === [[(12, 12), (10, 10), (7, 8), (5, 5), (2, 2)]])
       , counterexample "but once only" ([ r | Dropped r <- o8 ] === [DuplicatePacket] .&&. sentFrames o8 === []) ]

-- | An ACK of these packet numbers, as the client's packet n.
ackOf :: Word64 -> [Word64] -> Input
ackOf n pns = oneRtt n [ackFrameOf pns]

-- | An ACK frame of these packet numbers.
ackFrameOf :: [Word64] -> Frame
ackFrameOf pns = Ack (maximum pns) 0 (ranges (reverse (sortedUnique pns))) Nothing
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
  let (c, o1) = feed [StreamSend (StreamId 0) [B.replicate big 1] False] (servingUnwindowed id)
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
  let (c, o1) = feed [StreamSend (StreamId 0) [B.replicate big 1] False] (servingUnwindowed id)
      pns = dataPacketsOf o1
      lastOne = last pns
      -- the 21st first: the 18 below it by three are declared lost
      -- (step 4), and kept for a late ACK, under the 256 kept
      (one, rest) = (pns !! 20, take 20 pns ++ drop 21 pns)
      (c2, o2) = feed [ackOf 2 [one]] c
      (c3, o3) = feed [ackOf 3 (take 10 rest)] c2
      (c4, o4) = feed [ackOf 4 (drop 10 rest)] c3
      (_, o5) = feed [ackOf 5 pns] c4
      firstTen = sum [ B.length d | (n, _, fs) <- oneRttSent o1, n `elem` take 10 rest, Stream 0 _ d _ <- fs ]
      -- the last first: the first ten are among the 1300 declared lost,
      -- past the newest 256 kept, so their late ACK frees nothing; their
      -- octets are owed again (part 4b)
      (evicted, _) = feed [ackOf 2 [lastOne]] c
      (_, late) = feed [ackOf 3 (take 10 pns)] evicted
  in conjoin
       [ counterexample "the 21st packet: not the prefix" (acknowledged o2 === [] .&&. writables o2 === [])
       , counterexample "the first ten: freed, still past the room" (acknowledged o3 === [(0, firstTen)] .&&. writables o3 === [])
       , counterexample "the rest: all freed, and the answer" (acknowledged o4 === [(0, big - firstTen)] .&&. writables o4 === [(0, 1048576)])
       , counterexample "answered once: a repeated ACK answers nothing" (acknowledged o5 === [] .&&. writables o5 === [])
       , counterexample "no datagram over 1200 octets" (all (<= 1200) (datagramSizes o1))
       , counterexample "packets of stream data alone are ack-eliciting"
           (fmap (all S.sentAckEliciting . fst) (S.ackReceived [(head pns, lastOne)] (connSpace ApplicationSpace c)) === Right True)
       , counterexample "lost past the newest 256: a late ACK frees nothing"
           (length pns > 300 .&&. acknowledged late === [] .&&. length (S.lostPackets (connSpace ApplicationSpace evicted)) === S.maxLost) ]

finishes :: [Output] -> [Word64]
finishes outs = [ s | StreamFinished (StreamId s) <- outs ]

sendFinished :: Property
sendFinished =
  let (c, o) = feed [StreamSend (StreamId 0) [B.replicate 3500 1] True] (servingUnwindowed id)
      pns = dataPacketsOf o
      -- one ACK for each packet: what each tells
      acks start order = snd (foldl' (\((c', n), told) pn -> let (c'', out) = feed [ackOf n [pn]] c' in ((c'', n + 1), told ++ [finishes out])) ((start, 2), []) order)
      -- a stream ended by a fin alone
      (d1, p1) = feed [StreamSend (StreamId 0) ["abc"] False] (serving id)
      (d2, e1) = feed [ackOf 2 (dataPacketsOf p1)] d1
      (d3, p2) = feed [StreamSend (StreamId 0) [] True] d2
      (_, e2) = feed [ackOf 3 (packetsOf 0 p2)] d3
      -- the request ended and released: the stream is gone in the same step
      (f1, q1) = feed [oneRtt 2 [Stream 8 0 "q" True], StreamSend (StreamId 8) ["x"] True, StreamRelease (StreamId 8)] (serving id)
      (f2, q2) = feed [ackOf 3 (packetsOf 8 q1)] f1
      (f3, _) = feed [oneRtt 2 [Stream 8 0 "q" True]] (serving id)
      -- a stream that is nothing but its end, and one of ours, which has
      -- no other side to end
      (h1, s1) = feed [StreamSend (StreamId 0) [] True] (serving id)
      (_, s2) = feed [ackOf 2 (packetsOf 0 s1)] h1
      (u1, v1) = feed [StreamSend (StreamId 3) ["ours"] True] (servingUni 1 id)
      (u2, v2) = feed [ackOf 2 (packetsOf 3 v1)] u1
      -- lost, sent again, and both acknowledged: the one sent last first, or
      -- the one declared lost
      (l1, w1) = feed [StreamSend (StreamId 0) ["abc"] True, StreamSend (StreamId 4) [B.replicate 6000 4] True] (servingUnwindowed id)
      firstOne = packetsOf 0 w1
      (l2, w2) = feed [ackOf 2 (filter (> maximum firstOne + 2) (dataPacketsOf w1))] l1
      again = packetsOf 0 w2
      bothOrders = [ map finishes [x, y] | (a, b) <- [(again, firstOne), (firstOne, again)]
                   , let { (m1, x) = feed [ackOf 3 a] l2; (_, y) = feed [ackOf 4 b] m1 } ]
      -- with a stream that waited for room in the same step
      (r3, r4) = feed [StreamSend (StreamId 4) [B.replicate big 4] False, StreamSend (StreamId 0) ["0"] True] (servingUnwindowed id)
      (_, r5) = feed [ackOf 2 (dataPacketsOf r4)] r3
      order5 = [ k | out <- r5, k <- case out of { StreamAcknowledged _ _ -> ['a']; StreamFinished _ -> ['f']; StreamWritable _ _ -> ['w']; _ -> [] } ]
      -- two streams, lowest first, after what was acknowledged of them
      (g1, r1) = feed [StreamSend (StreamId 4) ["4"] True, StreamSend (StreamId 0) ["0"] True] (serving id)
      (_, r2) = feed [ackOf 2 (packetsOf 0 r1 ++ packetsOf 4 r1)] g1
      streamEvents outs = [ out | out <- outs, case out of { StreamAcknowledged _ _ -> True; StreamFinished _ -> True; _ -> False } ]
  in conjoin
       [ counterexample "three packets or more" (length pns >= 3)
       , conjoin [ counterexample (show order) (acks c order === replicate (length pns - 1) [] ++ [[0]]) | order <- permutations pns ]
       , counterexample "all at once, and again" (acksAll c pns === ([0], []))
       , counterexample "no fin yet" (finishes e1 === [])
       , counterexample "the fin alone" (finishes e2 === [0] .&&. acknowledged e2 === [])
       , counterexample "the stream freed" (finishes q2 === [8] .&&. (connMentions 8 f2, null (connMentions 8 f3)) === ([], False))
       , counterexample "nothing but its end" (finishes s2 === [0] .&&. acknowledged s2 === [])
       , counterexample "ours, with no release" (finishes v2 === [3] .&&. connMentions 3 u2 === [])
       , counterexample "sent again" (length again === 1) .&&. bothOrders === [[[0], []], [[0], []]]
       , counterexample "before the answers" (order5 === "aafw")
       , counterexample "in order" (streamEvents r2 === [StreamAcknowledged (StreamId 0) 1, StreamAcknowledged (StreamId 4) 1, StreamFinished (StreamId 0), StreamFinished (StreamId 4)]) ]
  where
    acksAll c pns = let (c', a) = feed [ackOf 2 pns] c in (finishes a, finishes (snd (feed [ackOf 3 pns] c')))

sendFinishedOrNot :: Property
sendFinishedOrNot =
  let (c, o) = feed [StreamSend (StreamId 0) ["abc"] True] (serving id)
      pns = packetsOf 0 o
      acked n c' = snd (feed [ackOf n pns] c')
      together fs = let out = snd (feed [oneRtt 2 fs] c) in (finishes out, stopsTold out)
      (c1, _) = feed [StreamReset (StreamId 0) 1] c
      (c2, _) = feed [oneRtt 2 [StopSending 0 7]] c
      (c3, _) = feed [ackOf 2 pns] c
      late = snd (feed [StreamReset (StreamId 0) 1, oneRtt 3 [StopSending 0 7]] c3)
  in conjoin
       [ counterexample "reset by us first" (finishes (acked 2 c1) === [])
       , counterexample "stopped first" (finishes (acked 3 c2) === [])
       , counterexample "ACK, then STOP_SENDING, in a packet" (together [ackFrameOf pns, StopSending 0 7] === ([0], []))
       , counterexample "STOP_SENDING, then ACK, in a packet" (together [StopSending 0 7, ackFrameOf pns] === ([], [(0, 7)]))
       , counterexample "finished, then reset or stopped: neither counts" (stopsTold late === [] .&&. resetsSent late === [] .&&. finishes late === []) ]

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
  let (c1, o1) = feed [StreamSend (StreamId 0) [B.replicate 1048576 0] False] (servingUnwindowed id)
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
  let (c1, o1) = feed [StreamSend (StreamId 0) [B.replicate big 0] True] (servingUnwindowed id)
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
      (_, serverBidi) = feed [StreamSend (StreamId 1) ["y"] False] c
      (_, oursUni) = feed [StreamSend (StreamId 7) ["y"] False] c
      (_, unopened) = feed [StreamSend (StreamId 8) ["y"] False] c
  in conjoin
       [ misuses afterFin === [SentAfterEnd (StreamId 0)], closeOf afterFin === Just (internalError, 0)
       , misuses uni === [ReceiveOnly (StreamId 2)]
       , misuses serverBidi === [ServerBidirectional (StreamId 1)]
       , counterexample "our unidirectional stream past the next" (misuses oursUni === [NotOpened (StreamId 7)])
       , misuses unopened === [NotOpened (StreamId 8)] ]

sendClosing :: Property
sendClosing =
  let (c, _) = feed [Shutdown 0 ""] (serving id)
      (_, outs) = feed [StreamSend (StreamId 0) ["late"] False] c
      notDeadline o = case o of
        Deadline _ -> False
        _ -> True
  in conjoin [ filter notDeadline outs === [], connState c === Closing ]

------------------------------------------------------------------------
-- Streams: control (step 3, part 3b-ii)

octets :: Int -> ByteString
octets n = B.replicate n 7

-- | Urgency 0, not incremental: before the default's 3.
urgent :: Priority
urgent = case mkPriority 0 False of
  Just p -> p
  Nothing -> error "urgency 0 is in range"

-- | The server serving, the client letting it open n unidirectional
-- streams of 10 MiB each, unless f changes it.
servingUni :: Word64 -> (TransportParameters -> TransportParameters) -> Conn
servingUni n f = serving (\tp -> f tp { tpInitialMaxStreamsUni = n, tpInitialMaxStreamDataUni = 10485760 })

-- | The server's parameters for a client: 10 MiB on the connection and
-- on each stream, unless f changes them.
serverLimits :: (TransportParameters -> TransportParameters) -> ByteString
serverLimits f = encodeTransportParameters (f tp) []
  where tp = defaultTransportParameters
          { tpInitialSourceConnectionId = Just (bytesOf ours), tpOriginalDestinationConnectionId = Just (bytesOf original)
          , tpInitialMaxData = 10485760, tpInitialMaxStreamDataBidiRemote = 10485760, tpInitialMaxStreamDataUni = 10485760 }

-- | A client with these settings after TLS completes with the server's
-- parameters: what it emitted at completion too.
clientOf :: ConnSettings -> (TransportParameters -> TransportParameters) -> (Conn, [Output])
clientOf settings f = feed
  [ PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Ping])
  , Tls [TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)]
  , Tls [ TlsKeys ApplicationSpace Read (KeyId 5), TlsKeys ApplicationSpace Write (KeyId 6)
        , TlsDone hq (serverLimits f) ] ]
  (fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
             (either error fst (newClient settings t0 (ClientStart path original clientScid "localhost" False B.empty)))))

clientWith :: (TransportParameters -> TransportParameters) -> Conn
clientWith = fst . clientOf defaultConnSettings

resetsSent :: [Output] -> [(Word64, Word64, Word64)]
resetsSent outs = [ (s, e, n) | ResetStream s e n <- sentFrames outs ]

stopsSent :: [Output] -> [(Word64, Word64)]
stopsSent outs = [ (s, e) | StopSending s e <- sentFrames outs ]

streamBlockedSent :: [Output] -> [(Word64, Word64)]
streamBlockedSent outs = [ (s, n) | StreamDataBlocked s n <- sentFrames outs ]

dataBlockedSent :: [Output] -> [Word64]
dataBlockedSent outs = [ n | DataBlocked n <- sentFrames outs ]

streamsBlockedSent :: [Output] -> [(StreamKind, Word64)]
streamsBlockedSent outs = [ (k, n) | StreamsBlocked k n <- sentFrames outs ]

maxDataSent :: [Output] -> [Word64]
maxDataSent outs = [ n | MaxData n <- sentFrames outs ]

stopsTold :: [Output] -> [(Word64, Word64)]
stopsTold outs = [ (s, e) | StreamStopSending (StreamId s) e <- outs ]

limitsTold :: [Output] -> [(StreamKind, Word64)]
limitsTold outs = [ (k, n) | PeerStreamLimit k n <- outs ]

-- | The frames sent that name a stream.
naming :: Word64 -> [Output] -> [Frame]
naming sid outs = [ f | f <- sentFrames outs, frameStream f == Just sid ]
  where
    frameStream f = case f of
      Stream s _ _ _ -> Just s
      ResetStream s _ _ -> Just s
      StopSending s _ -> Just s
      MaxStreamData s _ -> Just s
      StreamDataBlocked s _ -> Just s
      _ -> Nothing

-- | The streams of the first STREAM frames sent, in order, each once.
streamOrder :: [Output] -> [Word64]
streamOrder outs = foldr (\s acc -> s : filter (/= s) acc) [] [ s | (s, _, _, _) <- streamsSent outs ]

-- | A stream's octets sent, as offsets and lengths.
spans :: Word64 -> [Output] -> [(Word64, Int)]
spans sid outs = [ (o, B.length d) | (s, o, d, _) <- streamsSent outs, s == sid ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # A sender MUST ignore any MAX_STREAM_DATA or MAX_DATA frames that do
-- # not increase flow control limits.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.9
-- # A MAX_DATA frame (type=0x10) is used in flow control to inform the
-- # peer of the maximum amount of data that can be sent on the connection
-- # as a whole.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.10
-- # A MAX_STREAM_DATA frame (type=0x11) is used in flow control to inform
-- # a peer of the maximum amount of data that can be sent on a stream.
ctlLimits :: Property
ctlLimits =
  let limited = servingUnwindowed (\tp -> tp { tpInitialMaxStreamDataBidiLocal = 3000 })
      (c1, o1) = feed [StreamSend (StreamId 0) [octets 5000] False] limited
      (c2, o2) = feed [oneRtt 2 [MaxStreamData 0 4000]] c1
      (_, o3) = feed [oneRtt 3 [MaxStreamData 0 3500]] c2
      conn = servingUnwindowed (\tp -> tp { tpInitialMaxData = 5000 })
      (d1, p1) = feed [StreamSend (StreamId 0) [octets 10000] False] conn
      (d2, p2) = feed [oneRtt 2 [MaxData 8000]] d1
      (_, p3) = feed [oneRtt 3 [MaxData 7000]] d2
      (w1, q1) = feed [StreamSend (StreamId 0) [B.replicate big 1] False] limited
      (_, q2) = feed [oneRtt 2 [MaxStreamData 0 (fromIntegral big)]] w1
  in conjoin
       [ counterexample "the stream's limit" (B.length (octetsSent 0 o1) === 3000)
       , counterexample "MAX_STREAM_DATA: the rest to the new limit" (spans 0 o2 === [(3000, 1000)])
       , counterexample "a smaller MAX_STREAM_DATA ignored" (streamsSent o3 === [])
       , counterexample "the connection's limit" (B.length (octetsSent 0 p1) === 5000)
       , counterexample "MAX_DATA: the rest to the new limit" (sum (map snd (spans 0 p2)) === 3000)
       , counterexample "a smaller MAX_DATA ignored" (streamsSent p3 === [])
       , counterexample "a raise answers no waiting send"
           (writables q1 === [] .&&. sum (map snd (spans 0 q2)) === big - 3000 .&&. writables q2 === []) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.13
-- # Maximum Stream Data:  A variable-length integer indicating the offset
-- #    of the stream at which the blocking occurred.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.12
-- # Maximum Data:  A variable-length integer indicating the connection-
-- #    level limit at which blocking occurred.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # A sender SHOULD send a
-- # STREAM_DATA_BLOCKED or DATA_BLOCKED frame to indicate to the receiver
-- # that it has data to write but is blocked by flow control limits.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.12
-- # A sender SHOULD send a DATA_BLOCKED frame (type=0x14) when it wishes
-- # to send data but is unable to do so due to connection-level flow
-- # control; see Section 4.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.13
-- # A sender SHOULD send a STREAM_DATA_BLOCKED frame (type=0x15) when it
-- # wishes to send data but is unable to do so due to stream-level flow
-- # control.
ctlBlocked :: Property
ctlBlocked =
  let lim = serving (\tp -> tp { tpInitialMaxStreamDataBidiLocal = 3000 })
      (b1, o1) = feed [StreamSend (StreamId 0) [octets 3000] False] lim
      (b2, o2) = feed [StreamSend (StreamId 0) ["x"] False] b1
      (b3, o3) = feed [StreamSend (StreamId 0) ["y"] False] b2
      (_, o4) = feed [oneRtt 2 [MaxStreamData 0 3001]] b3
      (_, o5) = feed [StreamSend (StreamId 0) [octets 5000] False] lim
      -- stream 3 held at a limit of 0 with an octet queued, stream 0
      -- stopped by the connection's credit: one packet from the client
      -- admits 3 and raises the credit, and the BLOCKED frame goes
      -- before stream 0's data
      unv = servingUni 0 (\tp -> tp { tpInitialMaxStreamDataUni = 0, tpInitialMaxData = 1000 })
      (u1, _) = feed [StreamSend (StreamId 0) [octets 1100] False, StreamSend (StreamId 3) ["x"] False] unv
      (_, uo) = feed [oneRtt 2 [MaxStreams Unidirectional 1, MaxData 1100]] u1
      firstPacket = case oneRttSent uo of
        (_, _, fs) : _ -> [ f | f <- fs, isBlockedOrStream f ]
        [] -> []
      isBlockedOrStream f = case f of
        StreamDataBlocked _ _ -> True
        Stream {} -> True
        _ -> False
      cr = serving (\tp -> tp { tpInitialMaxData = 5000 })
      (d1, p1) = feed [StreamSend (StreamId 0) [octets 6000] False] cr
      (d2, p2) = feed [ackOf 2 (dataPacketsOf p1)] d1
      (_, p3) = feed [oneRtt 3 [MaxData 5500]] d2
      carrying = [ fs | (_, _, fs) <- oneRttSent p1, not (null [ () | DataBlocked _ <- fs ]) ]
      (e1, p5) = feed [StreamSend (StreamId 0) [octets 5000] False] cr
      (_, p4) = feed [StreamSend (StreamId 4) ["z"] False] e1
  in conjoin
       [ counterexample "all sent, nothing queued: not blocked" (streamBlockedSent o1 === [])
       , counterexample "a send to a stream at its limit" (streamBlockedSent o2 === [(0, 3000)])
       , counterexample "once a limit" (streamBlockedSent o3 === [])
       , counterexample "again at the raised limit" (spans 0 o4 === [(3000, 1)] .&&. streamBlockedSent o4 === [(0, 3001)])
       , counterexample "the take that reaches the limit" (streamBlockedSent o5 === [(0, 3000)])
       , counterexample "before the STREAM frames" (firstPacket === [StreamDataBlocked 3 0, Stream 0 1000 (octets 100) False])
       , counterexample "DATA_BLOCKED at the connection's limit, in a packet of its own" (dataBlockedSent p1 === [5000] .&&. all (all (not . isStream)) carrying)
       , counterexample "an ACK arriving: not again" (dataBlockedSent p2 === [])
       , counterexample "a raise that does not unblock: again" (sum (map snd (spans 0 p3)) === 500 .&&. dataBlockedSent p3 === [5500])
       , counterexample "the credit spent exactly, nothing more to send: not blocked" (dataBlockedSent p5 === [])
       , counterexample "then another stream's send: blocked, by the connection only"
           (dataBlockedSent p4 === [5000] .&&. streamBlockedSent p4 === []) ]
  where
    isStream f = case f of
      Stream {} -> True
      _ -> False

-- | Our unidirectional stream 3, held (the client allows none), at a
-- limit of 0 with an octet queued: its STREAM_DATA_BLOCKED is owed.
-- Admitted, it goes; after a reset or a raise, it does not.
ctlBlockedDropped :: Property
ctlBlockedDropped =
  let held = fst (feed [StreamSend (StreamId 3) ["x"] False] (servingUni 0 (\tp -> tp { tpInitialMaxStreamDataUni = 0 })))
      admit c = snd (feed [oneRtt 9 [MaxStreams Unidirectional 1]] c)
      plain = admit held
      reset = admit (fst (feed [StreamReset (StreamId 3) 4] held))
      raised = admit (fst (feed [oneRtt 2 [MaxStreamData 3 10]] held))
      notRaised = admit (fst (feed [oneRtt 2 [MaxStreamData 3 0]] held))
  in conjoin
       [ counterexample "admitted: owed, it goes" (streamBlockedSent plain === [(3, 0)])
       , counterexample "a MAX_STREAM_DATA that does not raise keeps it" (streamBlockedSent notRaised === [(3, 0)])
       , counterexample "after a reset: the reset, not the BLOCKED frame" (resetsSent reset === [(3, 4, 0)] .&&. streamBlockedSent reset === [])
       , counterexample "after a raise: the octet, not the BLOCKED frame" (spans 3 raised === [(0, 1)] .&&. streamBlockedSent raised === []) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.14
-- # Maximum Streams:  A variable-length integer indicating the maximum
-- #    number of streams allowed at the time the frame was sent.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.11
-- # MAX_STREAMS frames that do not increase the stream limit MUST be
-- # ignored.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.14
-- # A sender SHOULD send a STREAMS_BLOCKED frame (type=0x16 or 0x17) when
-- # it wishes to open a stream but is unable to do so due to the maximum
-- # stream limit set by its peer; see Section 19.11.
ctlStreamsBlocked :: Property
ctlStreamsBlocked =
  let (c1, o1) = feed [StreamSend (StreamId 3) ["a"] True] (servingUni 0 id)
      (c2, o2) = feed [StreamSend (StreamId 7) ["b"] True] c1
      (c3, o3) = feed [oneRtt 2 [MaxStreams Unidirectional 1]] c2
      (c4, o4) = feed [oneRtt 3 [MaxStreams Unidirectional 1]] c3
      (_, o5) = feed [oneRtt 4 [MaxStreams Unidirectional 2]] c4
  in conjoin
       [ counterexample "at a limit of 0, stream 3 not sent" (streamsBlockedSent o1 === [(Unidirectional, 0)] .&&. naming 3 o1 === [])
       , counterexample "once a limit" (streamsBlockedSent o2 === [])
       , counterexample "raised to 1: stream 3 goes, stream 7 still held" (spans 3 o3 === [(0, 1)] .&&. naming 7 o3 === [] .&&. streamsBlockedSent o3 === [(Unidirectional, 1)])
       , counterexample "not raised" (streamsBlockedSent o4 === [] .&&. sentFrames o4 === [])
       , counterexample "raised to 2: stream 7 goes, nothing held" (spans 7 o5 === [(0, 1)] .&&. streamsBlockedSent o5 === []) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.1
-- # An endpoint MAY send a RESET_STREAM as the first frame that mentions
-- # a stream; this causes the sending part of that stream to open and
-- # then immediately transition to the "Reset Sent" state.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # This limit applies to newly
-- #       created bidirectional streams opened by the endpoint that receives
-- #       the transport parameter.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # This limit applies to newly created unidirectional
-- #       streams opened by the endpoint that receives the transport
-- #       parameter.
ctlOpen :: Property
ctlOpen =
  let s = servingUni 2 id
      (_, o1) = feed [StreamSend (StreamId 3) ["a"] False, StreamSend (StreamId 7) ["b"] True] s
      cl = clientWith (\tp -> tp { tpInitialMaxStreamsBidi = 2, tpInitialMaxStreamsUni = 1 })
      (_, co) = feed [StreamSend (StreamId 0) ["q"] False, StreamSend (StreamId 4) ["r"] True, StreamSend (StreamId 2) ["u"] True] cl
  in conjoin
       [ counterexample "server: 3, then 7, no StreamOpened" (streamOrder o1 === [3, 7] .&&. opens o1 === [] .&&. misuses o1 === [])
       , counterexample "client: 0, 4, 2" (streamOrder co === [0, 4, 2] .&&. misuses co === [])
       , counterexample "out of order" (misuses (snd (feed [StreamSend (StreamId 7) ["b"] False] s)) === [NotOpened (StreamId 7)])
       , counterexample "a client's out of order" (misuses (snd (feed [StreamSend (StreamId 8) ["b"] False] cl)) === [NotOpened (StreamId 8)])
       , counterexample "the server's stream at a client, not opened" (misuses (snd (feed [StreamSend (StreamId 1) ["b"] False] cl)) === [NotOpened (StreamId 1)])
       , counterexample "before the handshake" (misuses (snd (feed [StreamSend (StreamId 3) ["a"] False] serverHs)) === [BeforeHandshake (StreamId 3)])
       , counterexample "a reset before the handshake" (misuses (snd (feed [StreamReset (StreamId 3) 1] serverHs)) === [BeforeHandshake (StreamId 3)])
       , counterexample "a reset as the first frame" (resetsSent (snd (feed [StreamReset (StreamId 3) 5] s)) === [(3, 5, 0)])
       , counterexample "a reset of the peer's unidirectional stream" (misuses (snd (feed [StreamReset (StreamId 2) 5] s)) === [ReceiveOnly (StreamId 2)]) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.6
-- # Endpoints MUST NOT exceed the limit set by their peer.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.11
-- # An endpoint MUST NOT open more streams than permitted by the current
-- # stream limit set by its peer.
ctlHeld :: Property
ctlHeld =
  let (c1, o1) = feed [StreamSend (StreamId 3) ["a"] False, StreamSend (StreamId 7) ["b"] False] (servingUni 1 id)
      (c2, o2) = feed [StreamReset (StreamId 7) 6] c1
      (_, o3) = feed [oneRtt 2 [MaxStreams Unidirectional 2]] c2
      cl = clientWith (\tp -> tp { tpInitialMaxStreamsBidi = 1 })
      (k1, p1) = feed [StreamSend (StreamId 0) ["q"] True, StreamSend (StreamId 4) ["r"] True, T.StopSending (StreamId 4) 8] cl
      (_, p2) = feed [oneRtt 1 [MaxStreams Bidirectional 2]] k1
      -- the server sends on the client's held stream 4 (a peer out of
      -- turn), half its window is consumed: the raise waits too
      (k3, p3) = feed [ StreamSend (StreamId 0) ["q"] True, StreamSend (StreamId 4) ["r"] False
                      , oneRtt 1 [Stream 4 0 (B.replicate 524288 1) False], StreamConsumed (StreamId 4) 524288 ] cl
      (_, p4) = feed [oneRtt 2 [MaxStreams Bidirectional 2]] k3
  in conjoin
       [ counterexample "held: taken and answered, not sent" (writables o1 === [(3, 1048575), (7, 1048575)] .&&. naming 7 o1 === [])
       , counterexample "its reset held" (naming 7 o2 === [])
       , counterexample "admitted: its reset goes, its data does not" (resetsSent o3 === [(7, 6, 0)] .&&. spans 7 o3 === [])
       , counterexample "a client's held stream: nothing" (naming 4 p1 === [])
       , counterexample "admitted: its data and its STOP_SENDING" (spans 4 p2 === [(0, 1)] .&&. stopsSent p2 === [(4, 8)])
       , counterexample "a held stream's MAX_STREAM_DATA waits"
           ([ s | MaxStreamData s _ <- sentFrames p3 ] === [] .&&. [ s | MaxStreamData s _ <- sentFrames p4 ] === [4]) ]

ctlLimitTold :: Property
ctlLimitTold =
  let (_, atDone) = feed [ opened HandshakeSpace 0 [Ping]
                         , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
                               , TlsDone hq (clientLimits (\tp -> tp { tpInitialMaxStreamsBidi = 5, tpInitialMaxStreamsUni = 3 })) ] ] serverHs
      (_, clientDoneOuts) = clientOf defaultConnSettings (\tp -> tp { tpInitialMaxStreamsBidi = 7, tpInitialMaxStreamsUni = 2 })
      s = servingUni 3 id
      (c1, o1) = feed [oneRtt 2 [MaxStreams Unidirectional 5]] s
      (_, o2) = feed [oneRtt 3 [MaxStreams Unidirectional 4, MaxStreams Unidirectional 5, MaxStreams Bidirectional 0]] c1
  in conjoin
       [ limitsTold atDone === [(Bidirectional, 5), (Unidirectional, 3)]
       , limitsTold clientDoneOuts === [(Bidirectional, 7), (Unidirectional, 2)]
       , limitsTold o1 === [(Unidirectional, 5)]
       , counterexample "none that does not raise" (limitsTold o2 === []) ]

-- | Our receiving window for our own bidirectional streams is
-- initial_max_stream_data_bidi_local, the peer's
-- initial_max_stream_data_bidi_remote.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # This limit applies to
-- #       newly created bidirectional streams opened by the endpoint that
-- #       sends the transport parameter.
ctlClientWindows :: Property
ctlClientWindows =
  let settings = defaultConnSettings { csParameters = (csParameters defaultConnSettings)
                                         { tpInitialMaxStreamDataBidiLocal = 1000, tpInitialMaxStreamDataBidiRemote = 2000 } }
      (cl, _) = clientOf settings (\tp -> tp { tpInitialMaxStreamsBidi = 1 })
      (c1, _) = feed [StreamSend (StreamId 0) ["GET"] True] cl
      on f = snd (feed [oneRtt 1 [f]] c1)
  in conjoin
       [ counterexample "ours: 1000" (streamOutputs (on (Stream 0 0 (octets 1000) True)) === [(0, octets 1000, True)])
       , counterexample "ours: not 1001" (closeOf (on (Stream 0 0 (octets 1001) False)) === Just (flowControlError, 0x08))
       , counterexample "the server's: 2000" (streamOutputs (on (Stream 1 0 (octets 2000) True)) === [(1, octets 2000, True)]) ]

-- | Stream 0 waits on its own room, stream 4 on the connection's; stream
-- 0 is reset.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.4
-- # After sending a RESET_STREAM, an endpoint ceases transmission and
-- # retransmission of STREAM frames on the identified stream.
ctlReset :: Property
ctlReset =
  let (c1, o1) = feed [StreamSend (StreamId 0) [B.replicate big 0] False] (servingUnwindowed id)
      (c2, o2) = feed [StreamSend (StreamId 4) [B.replicate 614400 4] False] c1
      (c3, o3) = feed [StreamReset (StreamId 0) 9] c2
      (c4, o4) = feed [ackOf 2 (packetsOf 0 o1)] c3
  in conjoin
       [ counterexample "both waiting" (writables o1 === [] .&&. writables o2 === [])
       , counterexample "the reset: its final size, what was sent" (resetsSent o3 === [(0, 9, fromIntegral big)])
       , counterexample "stream 4 answered, not stream 0" (writables o3 === [(4, 1048576 - 614400)])
       , counterexample "held: stream 4's alone" (connHeld c3 === (614400, 614400))
       , counterexample "its ACKs free nothing, answer nothing" (acknowledged o4 === [] .&&. writables o4 === [] .&&. connHeld c4 === (614400, 614400))
       , counterexample "a send after it" (misuses (snd (feed [StreamSend (StreamId 0) ["x"] False] c3)) === [SentAfterEnd (StreamId 0)])
       , counterexample "a second reset: ignored" (let o = snd (feed [StreamReset (StreamId 0) 1] c3) in misuses o === [] .&&. resetsSent o === []) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.3
-- # A sender MUST NOT send any of these frames from a terminal state
-- # ("Data Recvd" or "Reset Recvd").
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.4
-- # RESET_STREAM has no effect on data flow in the
-- # opposite direction.
ctlResetOther :: Property
ctlResetOther =
  let s = serving id
      (d1, p1) = feed [StreamSend (StreamId 0) ["x"] True] s
      (d2, _) = feed [ackOf 2 (packetsOf 0 p1)] d1
      (e1, _) = feed [oneRtt 2 [Stream 8 0 "abc" False]] s
      (e2, q2) = feed [StreamReset (StreamId 8) 1] e1
      (e3, q3) = feed [oneRtt 3 [Stream 8 3 (B.replicate 600000 1) False]] e2
      (_, q4) = feed [StreamConsumed (StreamId 8) 600003] e3
  in conjoin
       [ counterexample "after done: ignored" (resetsSent (snd (feed [StreamReset (StreamId 0) 1] d2)) === [])
       , counterexample "reset" (resetsSent q2 === [(8, 1, 0)])
       , counterexample "the peer's data still delivered" (map (\(sid, d, f) -> (sid, B.length d, f)) (streamOutputs q3) === [(8, 600000, False)])
       , counterexample "and credited" ([ n | MaxStreamData 8 n <- sentFrames q4 ] === [600003 + 1048576]) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # An endpoint that receives a STOP_SENDING frame
-- # MUST send a RESET_STREAM frame if the stream is in the "Ready" or
-- # "Send" state.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # If the stream is in the "Data Sent" state, the
-- # endpoint MAY defer sending the RESET_STREAM frame until the packets
-- # containing outstanding data are acknowledged or declared lost.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # An endpoint SHOULD copy the error code from the STOP_SENDING frame to
-- # the RESET_STREAM frame it sends, but it can use any application error
-- # code.
ctlStopReceived :: Property
ctlStopReceived =
  let s = serving id
      stop c = snd (feed [oneRtt 2 [StopSending 0 7]] c)
      ready = stop s
      sending = stop (fst (feed [StreamSend (StreamId 0) ["abc"] False] s))
      dataSent = stop (fst (feed [StreamSend (StreamId 0) ["abc"] True] s))
      afterReset = stop (fst (feed [StreamReset (StreamId 0) 1] s))
      (d1, p1) = feed [StreamSend (StreamId 0) ["x"] True] s
      done = snd (feed [oneRtt 3 [StopSending 0 7]] (fst (feed [ackOf 2 (packetsOf 0 p1)] d1)))
      firstFrame = snd (feed [oneRtt 2 [StopSending 8 7]] s)
      told o = case o of
        StreamOpened _ -> True
        StreamStopSending _ _ -> True
        _ -> False
  in conjoin
       [ counterexample "Ready" (stopsTold ready === [(0, 7)] .&&. resetsSent ready === [(0, 7, 0)])
       , counterexample "Send" (stopsTold sending === [(0, 7)] .&&. resetsSent sending === [(0, 7, 3)])
       , counterexample "Data Sent: reset at once" (stopsTold dataSent === [(0, 7)] .&&. resetsSent dataSent === [(0, 7, 3)])
       , counterexample "after our reset" (stopsTold afterReset === [] .&&. resetsSent afterReset === [])
       , counterexample "after done" (stopsTold done === [] .&&. resetsSent done === [])
       , counterexample "a peer stream's first frame" (filter told firstFrame === [StreamOpened (StreamId 8), StreamStopSending (StreamId 8) 7]
                                                      .&&. resetsSent firstFrame === [(8, 7, 0)]) ]

ctlStopWaiting :: Property
ctlStopWaiting =
  let (w1, o1) = feed [StreamSend (StreamId 0) [B.replicate big 0] False] (serving id)
      (w2, o2) = feed [oneRtt 2 [StopSending 0 7]] w1
      (_, o3) = feed [ackOf 3 (packetsOf 0 o1)] w2
      (_, o4) = feed [StreamSend (StreamId 0) ["x"] False, StreamReset (StreamId 0) 1, StreamSend (StreamId 0) [] True] w2
  in conjoin
       [ counterexample "waiting" (writables o1 === [])
       , counterexample "the answer" (stopsTold o2 === [(0, 7)] .&&. writables o2 === [] .&&. connHeld w2 === (0, 0))
       , counterexample "a later ACK answers nothing" (writables o3 === [] .&&. acknowledged o3 === [])
       , counterexample "a send or reset after it: ignored" (misuses o4 === [] .&&. resetsSent o4 === [] .&&. streamsSent o4 === []) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # If the stream is in the "Recv" or "Size Known" state, the transport
-- # SHOULD signal this by sending a STOP_SENDING frame to prompt closure
-- # of the stream in the opposite direction.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # STREAM frames received after sending a STOP_SENDING frame are still
-- # counted toward connection and stream flow control, even though these
-- # frames can be discarded upon receipt.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # STOP_SENDING SHOULD only be sent for a stream that has not been reset
-- # by the peer.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.5
-- # However, once
-- # either all stream data or a RESET_STREAM frame has been received for
-- # the stream -- that is, the stream is in any state other than "Recv"
-- # or "Size Known" -- sending a STOP_SENDING frame is unnecessary.
ctlStopSending :: Property
ctlStopSending =
  let s = serving id
      stop c = feed [T.StopSending (StreamId 8) 5] c
      -- 600000 octets back: past half the 1 MiB window, so MAX_DATA
      raised = [1048576 + 600000]
      (r1, _) = feed [oneRtt 2 [Stream 8 0 (octets 600000) False]] s
      (r2, o2) = stop r1
      (_, o3) = feed [oneRtt 3 [Stream 8 600000 "x" False]] r2
      (k1, _) = feed [oneRtt 2 [Stream 8 599995 "fghij" True]] s
      (k2, ok2) = stop k1
      (_, ok3) = feed [oneRtt 3 [Stream 8 0 (octets 1000) False]] k2
      (a1, _) = feed [oneRtt 2 [Stream 8 0 (octets 600000) True]] s
      (_, oa) = stop a1
      (p1, _) = feed [oneRtt 2 [Stream 8 0 "abc" False, ResetStream 8 0 10]] s
      (_, twice) = feed [T.StopSending (StreamId 8) 5, T.StopSending (StreamId 8) 6] r1
      (u1, _) = feed [oneRtt 2 [Stream 2 0 "abc" False]] s
      -- as dueAfterEnd: no datagram counted, so the raise waits
      (q1, _) = feed [oneRtt 1 [Stream 0 0 (B.replicate 524288 1) False], StreamConsumed (StreamId 0) 524288] serverDone
      owedThenStopped = sentFrames (snd (feed [T.StopSending (StreamId 0) 5, DatagramArrived path 1200] q1))
      streamLimit fs = [ () | MaxStreamData _ _ <- fs ]
      -- owed, unvalidated: nothing goes until a datagram is counted
      (y1, oy1) = feed [oneRtt 1 [Stream 0 0 "abc" False], T.StopSending (StreamId 0) 5] serverDone
      owedThen fs = stopsSent (snd (feed [DatagramArrived path 1200] (fst (feed [oneRtt 2 fs] y1))))
  in conjoin
       [ counterexample "Recv: the frame, the credit back" (stopsSent o2 === [(8, 5)] .&&. maxDataSent o2 === raised)
       , counterexample "nothing delivered after, nor credited again" (streamOutputs o3 === [] .&&. maxDataSent o3 === [])
       , counterexample "Size Known, data missing: the frame, the credit to the final size" (stopsSent ok2 === [(8, 5)] .&&. maxDataSent ok2 === raised)
       , counterexample "the missing data: not delivered, not credited twice" (streamOutputs ok3 === [] .&&. maxDataSent ok3 === [])
       , counterexample "all arrived: no frame, the credit back" (stopsSent oa === [] .&&. maxDataSent oa === raised)
       , counterexample "after the peer's reset, data missing: ignored" (stopsSent (snd (stop p1)) === [])
       , counterexample "a MAX_STREAM_DATA owed is dropped" (streamLimit owedThenStopped === [])
       , counterexample "once" (stopsSent twice === [(8, 5)])
       , counterexample "owed, and still owed" (stopsSent oy1 === [] .&&. owedThen [Ping] === [(0, 5)])
       , counterexample "owed, then the peer's reset: not sent" (owedThen [ResetStream 0 0 10] === [])
       , counterexample "owed, then the rest in order: not sent" (owedThen [Stream 0 3 "de" True] === [])
       , counterexample "owed, then the fin past a gap: sent" (owedThen [Stream 0 4 "e" True] === [(0, 5)])
       , counterexample "on the peer's unidirectional stream" (stopsSent (snd (feed [T.StopSending (StreamId 2) 5] u1)) === [(2, 5)])
       , counterexample "on our unidirectional stream"
           (misuses (snd (feed [StreamSend (StreamId 3) ["a"] False, T.StopSending (StreamId 3) 5] (servingUni 1 id))) === [SendOnly (StreamId 3)])
       , counterexample "on our next stream, not opened by it"
           (misuses (snd (feed [T.StopSending (StreamId 0) 5] (clientWith (\tp -> tp { tpInitialMaxStreamsBidi = 1 })))) === [NotOpened (StreamId 0)]) ]

-- | Four streams' 1024 pieces each, the first stopped, then 1024 on a
-- fifth: within the connection's 4096 (as piecesCaps's reset).
ctlStopPieces :: Property
ctlStopPieces =
  let pieces s k = [ Stream s (2 * i + 1) "x" False | i <- [0 .. k - 1] ]
      (c1, _) = feed (packets (map pure (concat [ pieces (4 * s) 1024 | s <- [0 .. 3] ]))) serverDone
      (c2, _) = feed [T.StopSending (StreamId 0) 1] c1
      fifth = [ DatagramArrived path 1200 | _ <- [1 :: Int] ] ++ [ oneRtt n [f] | (n, f) <- zip [5000 ..] (pieces 16 1024) ]
  in closeOf (snd (feed fifth c2)) === Nothing

-- | Freed: nothing names the stream any more.
isFreed :: Word64 -> Conn -> Bool
isFreed sid c = null (connMentions sid c)

maxStreamsSent :: [Output] -> [(StreamKind, Word64)]
maxStreamsSent outs = [ (k, n) | MaxStreams k n <- sentFrames outs ]

resetsTold :: [Output] -> [Word64]
resetsTold outs = [ s | StreamResetByPeer (StreamId s) _ <- outs ]

-- | The 1-RTT packets that carried a RESET_STREAM for the stream, or
-- for any stream.
resetPackets :: Word64 -> [Output] -> [Word64]
resetPackets sid outs = [ n | (n, _, fs) <- oneRttSent outs, or [ s == sid | ResetStream s _ _ <- fs ] ]

anyResetPackets :: [Output] -> [Word64]
anyResetPackets outs = [ n | (n, _, fs) <- oneRttSent outs, not (null [ () | ResetStream {} <- fs ]) ]

-- | Connection credit given back so far.
creditedOf :: Conn -> Word64
creditedOf c = let (_, _, n) = connCredit c in n

-- | Our limits on the client's streams, by default.
bidiLimit, uniLimit :: Word64
bidiLimit = tpInitialMaxStreamsBidi (csParameters defaultConnSettings)
uniLimit = tpInitialMaxStreamsUni (csParameters defaultConnSettings)

-- | The server's limit for a client: one bidirectional stream.
oneBidi :: TransportParameters -> TransportParameters
oneBidi tp = tp { tpInitialMaxStreamsBidi = 1 }

-- | A request on one of 'serving''s streams answered: its 3 octets
-- consumed, a response with the fin.
answer :: Word64 -> [Input]
answer sid = [StreamConsumed (StreamId sid) 3, StreamSend (StreamId sid) ["ok"] True]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.4
-- # The simplest
-- # model presents the stream as "open" when either sending or receiving
-- # parts are in a non-terminal state and "closed" when both sending and
-- # receiving streams are in terminal states.
lifeFreed :: Property
lifeFreed =
  let s = serving id
      -- answered and released, then the ACK
      (a1, oa1) = feed (answer 0 ++ [StreamRelease (StreamId 0)]) s
      (a2, oa2) = feed [ackOf 2 (packetsOf 0 oa1)] a1
      -- answered and acknowledged, then released
      (b1, ob1) = feed (answer 0) s
      (b2, _) = feed [ackOf 2 (packetsOf 0 ob1)] b1
      (b3, ob3) = feed [StreamRelease (StreamId 0)] b2
      -- released unconsumed: the credit back at the release
      (d1, od1) = feed [StreamSend (StreamId 0) ["ok"] True, StreamRelease (StreamId 0)] s
      (d2, _) = feed [ackOf 2 (packetsOf 0 od1)] d1
      (d1', _) = feed [StreamConsumed (StreamId 0) 3] d1
      -- the peer's STOP_SENDING first: our part reset, then released
      (e1, oe1) = feed [oneRtt 2 [StopSending 0 7], StreamConsumed (StreamId 0) 3, StreamRelease (StreamId 0)] s
      (e2, _) = feed [ackOf 3 (resetPackets 0 oe1)] e1
      -- R15: the fin delivered, then the peer's reset, not told
      (f1, of1) = feed [oneRtt 2 [ResetStream 0 9 3], StreamSend (StreamId 0) ["ok"] True] s
      (f2, _) = feed [ackOf 3 (packetsOf 0 of1)] f1
      (f3, _) = feed [StreamRelease (StreamId 0)] f2
  in conjoin
       [ counterexample "released, not yet acknowledged: kept" (connMentions 0 a1 =/= [] .&&. maxStreamsSent oa1 === [])
       , counterexample "freed at the ACK, the limit one higher" (isFreed 0 a2 .&&. maxStreamsSent oa2 === [(Bidirectional, bidiLimit + 1)])
       , counterexample "acknowledged, not released: kept" (connMentions 0 b2 =/= [])
       , counterexample "then released: freed at once" (isFreed 0 b3 .&&. maxStreamsSent ob3 === [(Bidirectional, bidiLimit + 1)])
       , counterexample "released unconsumed: freed, its 3 octets credited" (isFreed 0 d2 .&&. creditedOf d2 - creditedOf s === 3)
       , counterexample "consumed after the release, not yet freed: nothing more" (creditedOf d1' === creditedOf d1)
       , counterexample "the peer's STOP_SENDING, then the release: freed at the RESET_STREAM's ACK" (connMentions 0 e1 =/= [] .&&. isFreed 0 e2)
       , counterexample "R15: the reset not told; freed once released" (resetsTold of1 === [] .&&. connMentions 0 f2 =/= [] .&&. isFreed 0 f3)
       , counterexample "the other stream untouched" (connMentions 4 a2 =/= []) ]

-- | Stream 8 stopped (or released) before its final size is known: not
-- terminal, since octets still to come count against the connection's
-- limit; freed when its fin or reset brings the size, all of it
-- credited.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.5
-- # The receiver MUST use the final size of the stream to
-- # account for all bytes sent on the stream in its connection-level flow
-- # controller.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.4
-- # Both endpoints MUST maintain flow control state
-- # for the stream in the unterminated direction until that direction
-- # enters a terminal state.
lifeFinalUnknown :: Property
lifeFinalUnknown =
  let s = serving id
      (c1, o1) = feed [oneRtt 2 [Stream 8 0 "abc" False], StreamSend (StreamId 8) ["ok"] True] s
      (c2, _) = feed [ackOf 3 (packetsOf 8 o1), T.StopSending (StreamId 8) 0, StreamRelease (StreamId 8)] c1
      (c3, _) = feed [oneRtt 4 [Stream 8 3 "de" True]] c2
      (r3, _) = feed [oneRtt 4 [ResetStream 8 0 9]] c2
      (u2, _) = feed [ackOf 3 (packetsOf 8 o1), StreamRelease (StreamId 8)] c1
      (u3, _) = feed [oneRtt 4 [Stream 8 3 "de" True]] u2
  in conjoin
       [ counterexample "stopped and released, size unknown: kept" (connMentions 8 c2 =/= [])
       , counterexample "the fin: freed, 5 credited" (isFreed 8 c3 .&&. creditedOf c3 - creditedOf s === 5)
       , counterexample "a reset: freed, 9 credited" (isFreed 8 r3 .&&. creditedOf r3 - creditedOf s === 9)
       , counterexample "released only, size unknown: kept, then freed by the fin" (connMentions 8 u2 =/= [] .&&. isFreed 8 u3) ]

-- | Released with the body unread and its size unknown: what arrives
-- after is credited to the connection, but the stream's limit never
-- rises and nothing is delivered; a 'StopSending' after the release
-- sends nothing, so HTTP/3 sends it first (step 7).
lifeReleaseUnread :: Property
lifeReleaseUnread =
  let (c1, _) = feed [oneRtt 2 [Stream 8 0 (octets 1000) False], StreamSend (StreamId 8) ["ok"] True, StreamRelease (StreamId 8)] (serving id)
      (c2, o2) = feed [oneRtt 3 [Stream 8 1000 (octets 600000) False]] c1
      (_, o3) = feed [T.StopSending (StreamId 8) 5] c2
  in conjoin
       [ counterexample "nothing delivered" (streamOutputs o2 === [])
       , counterexample "the connection credited: MAX_DATA" (maxDataSent o2 === [1048576 + 601000])
       , counterexample "no MAX_STREAM_DATA" (null [ () | MaxStreamData 8 _ <- sentFrames o2 ])
       , counterexample "a StopSending after it: no frame" (stopsSent o3 === [] .&&. misuses o3 === []) ]

-- | A peer's unidirectional stream: freed at the end of its data, what
-- was not consumed credited at once (R2, R9); kept while data before
-- the fin is missing; opened and ended by a RESET_STREAM alone.
lifeUni :: Property
lifeUni =
  let s = serving id
      (c1, o1) = feed [oneRtt 2 [Stream 2 0 "abc" True]] s
      (c2, o2) = feed [StreamConsumed (StreamId 2) 3] c1
      (g1, _) = feed [oneRtt 2 [Stream 2 3 "de" True]] s
      (g2, _) = feed [oneRtt 3 [Stream 2 0 "abc" False]] g1
      (q1, oq1) = feed [oneRtt 2 [ResetStream 2 4 0]] s
      (_, later) = feed [oneRtt 3 [Stream 2 0 "abc" True, ResetStream 2 4 3]] c1
      (e1, oe1) = feed [oneRtt 2 [Stream 2 0 "" True]] s
      -- unvalidated: its STOP_SENDING owed and unsent when the fin past
      -- a gap ends the stream; freed, it is never sent
      (w1, _) = feed [oneRtt 1 [Stream 2 0 "abc" False], T.StopSending (StreamId 2) 5, oneRtt 2 [Stream 2 4 "e" True]] serverDone
      (_, ow2) = feed [DatagramArrived path 1200] w1
  in conjoin
       [ counterexample "delivered, freed, credited, the limit one higher"
           (streamOutputs o1 === [(2, "abc", True)] .&&. isFreed 2 c1 .&&. creditedOf c1 - creditedOf s === 3
            .&&. maxStreamsSent o1 === [(Unidirectional, uniLimit + 1)])
       , counterexample "a later StreamConsumed ignored" (creditedOf c2 === creditedOf c1 .&&. misuses o2 === [])
       , counterexample "data missing: kept, then freed" (connMentions 2 g1 =/= [] .&&. isFreed 2 g2)
       , counterexample "a RESET_STREAM alone: opened, told, freed"
           (opens oq1 === [2] .&&. resetsTold oq1 === [2] .&&. isFreed 2 q1 .&&. maxStreamsSent oq1 === [(Unidirectional, uniLimit + 1)])
       , counterexample "frames for it once freed: not freed again" (maxStreamsSent later === [] .&&. closeOf later === Nothing)
       , counterexample "opened and ended by an empty fin"
           (streamOutputs oe1 === [(2, "", True)] .&&. isFreed 2 e1 .&&. maxStreamsSent oe1 === [(Unidirectional, uniLimit + 1)])
       , counterexample "freed with its STOP_SENDING owed: never sent" (isFreed 2 w1 .&&. stopsSent ow2 === []) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # Once stream data has been delivered, the stream
-- # enters the "Data Read" state, which is a terminal state.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # Once the application receives the signal indicating that the stream
-- # was reset, the receiving part of the stream transitions to the "Reset
-- # Read" state, which is a terminal state.
--
-- | Our streams need no release: our unidirectional stream at the ACK of
-- its fin or its reset; a client's bidirectional stream once its
-- request is acknowledged and its response consumed, R15's suppressed
-- reset changing nothing. No MAX_STREAMS for ours.
lifeOurs :: Property
lifeOurs =
  let s = servingUni 1 id
      (a1, oa1) = feed [StreamSend (StreamId 3) ["a"] True] s
      (a2, oa2) = feed [ackOf 2 (packetsOf 3 oa1)] a1
      (b1, ob1) = feed [StreamSend (StreamId 3) ["a"] False] s
      (b2, _) = feed [ackOf 2 (packetsOf 3 ob1)] b1
      (b3, ob3) = feed [StreamReset (StreamId 3) 1] b2
      (b4, _) = feed [ackOf 3 (resetPackets 3 ob3)] b3
      (k1, ok1) = feed [StreamSend (StreamId 0) ["GET"] True] (clientWith oneBidi)
      (k2, _) = feed [ackOf 1 (packetsOf 0 ok1), oneRtt 2 [Stream 0 0 "hi" True]] k1
      (k3, ok3) = feed [StreamConsumed (StreamId 0) 2] k2
      (j2, oj2) = feed [ackOf 1 (packetsOf 0 ok1), oneRtt 2 [Stream 0 0 "hi" True, ResetStream 0 9 2]] k1
      (j3, _) = feed [StreamConsumed (StreamId 0) 2] j2
      (t3, _) = feed [T.StopSending (StreamId 0) 1] k2
  in conjoin
       [ counterexample "the fin acknowledged: freed, no MAX_STREAMS" (isFreed 3 a2 .&&. maxStreamsSent oa2 === [])
       , counterexample "data acknowledged, no fin: kept" (connMentions 3 b2 =/= [])
       , counterexample "the reset acknowledged: freed" (connMentions 3 b3 =/= [] .&&. isFreed 3 b4)
       , counterexample "a client's: the response unconsumed, kept; consumed, freed"
           (connMentions 0 k2 =/= [] .&&. isFreed 0 k3 .&&. maxStreamsSent ok3 === [])
       , counterexample "R15: the reset not told, kept until consumed" (resetsTold oj2 === [] .&&. connMentions 0 j2 =/= [] .&&. isFreed 0 j3)
       , counterexample "or stopped" (isFreed 0 t3) ]

lifeReleaseMisuse :: Property
lifeReleaseMisuse =
  let s = serving id
      m ins c = misuses (snd (feed ins c))
      (a1, oa1) = feed (answer 0 ++ [StreamRelease (StreamId 0)]) s
      (a2, _) = feed [ackOf 2 (packetsOf 0 oa1)] a1
      (closing, _) = feed [Shutdown 0 ""] s
  in conjoin
       [ counterexample "ours" (m [StreamSend (StreamId 3) ["a"] True, StreamRelease (StreamId 3)] (servingUni 1 id) === [NotReleasable (StreamId 3)])
       , counterexample "ours, not opened: NotReleasable first" (m [StreamRelease (StreamId 3)] s === [NotReleasable (StreamId 3)])
       , counterexample "a server's bidirectional type" (m [StreamRelease (StreamId 1)] s === [NotReleasable (StreamId 1)])
       , counterexample "the peer's unidirectional stream" (m [oneRtt 2 [Stream 2 0 "x" False], StreamRelease (StreamId 2)] s === [NotReleasable (StreamId 2)])
       , counterexample "the peer's, not opened" (m [StreamRelease (StreamId 8)] s === [NotOpened (StreamId 8)])
       , counterexample "before our part ended" (m [StreamRelease (StreamId 0)] s === [ReleasedOpen (StreamId 0)])
       , counterexample "after our reset: taken" (m [StreamReset (StreamId 0) 1, StreamRelease (StreamId 0)] s === [])
       , counterexample "after our StopSending: taken" (m [StreamSend (StreamId 0) ["ok"] True, T.StopSending (StreamId 0) 1, StreamRelease (StreamId 0)] s === [])
       , counterexample "twice, not yet freed" (m [StreamRelease (StreamId 0)] a1 === [ReleasedTwice (StreamId 0)])
       , counterexample "twice, freed" (m [StreamRelease (StreamId 0)] a2 === [ReleasedTwice (StreamId 0)])
       , counterexample "closing: ignored" (m [StreamRelease (StreamId 0), StreamRelease (StreamId 3), StreamRelease (StreamId 8)] closing === [])
       , counterexample "a client's own stream" (m [StreamSend (StreamId 0) ["GET"] True, StreamRelease (StreamId 0)] (clientWith id) === [NotReleasable (StreamId 0)]) ]

-- | A reset after the release, the fin not yet acknowledged: the part
-- reset, freed at the RESET_STREAM's ACK; a later ACK of the fin's
-- packet, for the freed stream, is ignored.
lifeResetAfterRelease :: Property
lifeResetAfterRelease =
  let (c1, o1) = feed (answer 0 ++ [StreamRelease (StreamId 0), StreamReset (StreamId 0) 5]) (serving id)
      (c2, o2) = feed [ackOf 2 (resetPackets 0 o1)] c1
      (c3, o3) = feed [ackOf 3 (packetsOf 0 o1)] c2
      -- the ACK that frees it, then a reset and a fin at other sizes, in one packet
      (p1, op1) = feed [oneRtt 2 [ackFrameOf (resetPackets 0 o1), ResetStream 0 1 9, Stream 0 0 "GETX" True]] c1
  in conjoin
       [ counterexample "no misuse; the RESET_STREAM at the octets sent" (misuses o1 === [] .&&. resetsSent o1 === [(0, 5, 2)])
       , counterexample "freed at its ACK" (connMentions 0 c1 =/= [] .&&. isFreed 0 c2 .&&. maxStreamsSent o2 === [(Bidirectional, bidiLimit + 1)])
       , counterexample "the fin's ACK after: ignored" (acknowledged o3 === [] .&&. closeOf o3 === Nothing .&&. connState c3 === Confirmed)
       , counterexample "freed by a frame, the packet's later frames find it gone" (isFreed 0 p1 .&&. closeOf op1 === Nothing .&&. resetsTold op1 === []) ]

-- | Inputs and frames for a stream really freed are ignored, both roles
-- (R1): they can cross its end, and no final size is kept.
lifeGone :: Property
lifeGone =
  let (g1, og1) = feed (answer 0 ++ [StreamRelease (StreamId 0)]) (serving id)
      (g, _) = feed [ackOf 2 (packetsOf 0 og1)] g1
      (gc, go) = feed [ StreamSend (StreamId 0) ["x"] False, StreamReset (StreamId 0) 1, T.StopSending (StreamId 0) 1
                      , StreamPriority (StreamId 0) urgent, StreamConsumed (StreamId 0) 1
                      , oneRtt 3 [MaxStreamData 0 99, StopSending 0 1, Stream 0 3 "x" False, ResetStream 0 1 50, StreamDataBlocked 0 9] ] g
      (o1, oo1) = feed [StreamSend (StreamId 3) ["a"] True] (servingUni 1 id)
      (o2, _) = feed [ackOf 2 (packetsOf 3 oo1)] o1
      ourGone = snd (feed [StreamSend (StreamId 3) ["b"] False, StreamReset (StreamId 3) 1, oneRtt 3 [StopSending 3 1, MaxStreamData 3 9]] o2)
      (k1, ok1) = feed [StreamSend (StreamId 0) ["GET"] True] (clientWith oneBidi)
      (k2, _) = feed [ackOf 1 (packetsOf 0 ok1), oneRtt 2 [Stream 0 0 "hi" True], StreamConsumed (StreamId 0) 2] k1
      clientGone = snd (feed [oneRtt 3 [Stream 0 2 "x" True, ResetStream 0 1 9, MaxStreamData 0 9, StopSending 0 1], StreamSend (StreamId 0) ["x"] True] k2)
      quiet o = misuses o === [] .&&. closeOf o === Nothing .&&. stopsTold o === [] .&&. streamOutputs o === [] .&&. resetsTold o === []
  in conjoin
       [ counterexample "the peer's: freed" (isFreed 0 g)
       , counterexample "the peer's: ignored" (quiet go .&&. naming 0 go === [] .&&. connState gc === Confirmed)
       , counterexample "ours: freed, then ignored" (isFreed 3 o2 .&&. quiet ourGone .&&. naming 3 ourGone === [])
       , counterexample "a client's: freed, then ignored" (isFreed 0 k2 .&&. quiet clientGone .&&. naming 0 clientGone === []) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.11
-- # An endpoint MUST terminate a connection
-- # with an error of type STREAM_LIMIT_ERROR if a peer opens more streams
-- # than was permitted.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.6
-- # An endpoint MUST NOT wait
-- # to receive this signal before advertising additional credit, since
-- # doing so will mean that the peer will be blocked for at least an
-- # entire round trip, and potentially indefinitely if the peer chooses
-- # not to send STREAMS_BLOCKED frames.
lifeMaxStreams :: Property
lifeMaxStreams =
  let s = serving id
      (a1, oa1) = feed (answer 0 ++ answer 4 ++ [StreamRelease (StreamId 0), StreamRelease (StreamId 4)]) s
      acks = packetsOf 0 oa1 ++ packetsOf 4 oa1
      (a2, oa2) = feed [ackOf 2 acks] a1
      past = 4 * bidiLimit
      -- the ACK that frees and the stream past the limit sent, in one packet
      (_, ob) = feed [oneRtt 2 [ackFrameOf acks, Stream past 0 "x" True]] a1
      (_, oc) = feed [oneRtt 3 [Stream past 0 "x" True]] a2
      capped = defaultConnSettings { csParameters = (csParameters defaultConnSettings) { tpInitialMaxStreamsUni = maxStreamCount } }
      (_, ocap) = feed [oneRtt 1 [Stream 3 0 "x" True]] (fst (clientOf capped id))
      (_, ocl) = feed [oneRtt 1 [Stream 3 0 "x" True]] (clientWith id)
      (_, both) = feed [oneRtt 2 [ackFrameOf acks, Stream 2 0 "x" True]] a1
  in conjoin
       [ counterexample "none before a stream is freed" (maxStreamsSent oa1 === [])
       , counterexample "two freed in a step: one frame, the newest" (maxStreamsSent oa2 === [(Bidirectional, bidiLimit + 2)])
       , counterexample "past the limit sent, a raise owed" (closeOf ob === Just (streamLimitError, 0x08))
       , counterexample "within it once sent" (closeOf oc === Nothing .&&. past `elem` opens oc)
       , counterexample "at 2^60: none owed, every frame sent decodes"
           (maxStreamsSent ocap === [] .&&. closeOf ocap === Nothing
            .&&. and [ either (const False) (const True) (decodeFrames OneRtt (outPayload p)) | Transmit _ ds <- ocap, OutDatagram ps <- ds, p <- ps, outKey p == KeyId 6 ])
       , counterexample "a client's, for the server's streams" (maxStreamsSent ocl === [(Unidirectional, uniLimit + 1)])
       , counterexample "both kinds in one packet"
           ([ [ (k, n) | MaxStreams k n <- fs ] | (_, _, fs) <- oneRttSent both, not (null [ () | MaxStreams {} <- fs ]) ]
              === [[(Bidirectional, bidiLimit + 2), (Unidirectional, uniLimit + 1)]]) ]

-- | Rapid reset: the client opens every stream it may and resets them.
-- No slot comes back until the handler releases each and our
-- RESET_STREAMs are acknowledged; unidirectional streams, which need no
-- release, are bounded by their own limit a round trip.
lifeRapidReset :: Property
lifeRapidReset =
  let s = serving id
      streams = [ 4 * i | i <- [0 .. bidiLimit - 1] ]
      (r1, or1) = feed [oneRtt 2 [ ResetStream sid 1 0 | sid <- drop 2 streams ]] s
      (_, over) = feed [oneRtt 3 [ResetStream (4 * bidiLimit) 1 0]] r1
      (r2, or2) = feed (concat [ [StreamReset (StreamId sid) 2, StreamRelease (StreamId sid)] | sid <- streams ]) r1
      (r3, or3) = feed [ackOf 3 (anyResetPackets or2)] r2
      unis = [ 4 * i + 2 | i <- [0 .. uniLimit - 1] ]
      (_, ou1) = feed [oneRtt 2 ([ ResetStream sid 1 0 | sid <- unis ] ++ [ResetStream (4 * uniLimit + 2) 1 0])] s
      (u2, ou2) = feed [oneRtt 2 [ ResetStream sid 1 0 | sid <- unis ]] s
      (_, ou3) = feed [oneRtt 3 [ResetStream (4 * uniLimit + 2) 1 0]] u2
      -- 1100 rounds of the client's unidirectional streams reset at
      -- once, each drawing a MAX_STREAMS it never acknowledges (the 3c
      -- audit, finding 1)
      churn n c = fst (feed [oneRtt (2 + n) [ ResetStream (4 * (uniLimit * n + j) + 2) 1 0 | j <- [0 .. uniLimit - 1] ]] c)
      -- the window set aside: with it, the raises are held after ten
      -- packets and this peer, opening as if each had arrived, would go
      -- past the limit it was sent (step 4, part 4c)
      churned = foldl (flip churn) (servingUnwindowed id) [0 .. 1099]
      app = connSpace ApplicationSpace churned
      tracked = fmap (length . fst) (S.ackReceived [(0, S.nextPacketNumber app - 1)] app)
  in conjoin
       [ counterexample "every slot taken, none back" (maxStreamsSent or1 === [] .&&. closeOf over === Just (streamLimitError, 0x04))
       , counterexample "reset and released, not acknowledged: none back"
           (misuses or2 === [] .&&. maxStreamsSent or2 === [] .&&. not (any (`isFreed` r2) streams))
       , counterexample "acknowledged: all back, in one frame" (all (`isFreed` r3) streams .&&. maxStreamsSent or3 === [(Bidirectional, 2 * bidiLimit)])
       , counterexample "unidirectional: past the limit sent in one packet" (closeOf ou1 === Just (streamLimitError, 0x04))
       , counterexample "freed at once, the limit raised once" (all (`isFreed` u2) unis .&&. maxStreamsSent ou2 === [(Unidirectional, 2 * uniLimit)])
       , counterexample "the next round" (closeOf ou3 === Nothing)
       -- packets in flight are kept until acknowledged or declared lost;
       -- part 4c's window and count backstop bound them, not Q9's 1000
       -- for packets not in flight (step 4, R C4, R S7)
       , counterexample "churn without ACKs: open, and every one of its packets tracked"
           (connState churned === Confirmed .&&. S.nextPacketNumber app > 1100 .&&. tracked === Right (fromIntegral (S.nextPacketNumber app))) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-20
-- # QUIC transport error codes and application error codes are 62-bit
-- # unsigned integers.
ctlClosing :: Property
ctlClosing =
  let s = serving id
      (c, _) = feed [Shutdown 0 ""] s
      tooLarge = 4611686018427387904
      (_, late) = feed [ StreamReset (StreamId 0) 1, T.StopSending (StreamId 0) 1, StreamPriority (StreamId 0) urgent
                       , StreamReset (StreamId 0) tooLarge, Shutdown tooLarge "", StreamSend (StreamId 8) [] False ] c
      notDeadline o = case o of
        Deadline _ -> False
        _ -> True
      once' = snd (feed [StreamSend (StreamId 8) ["x"] False, StreamReset (StreamId 12) 1, StreamReset (StreamId 0) tooLarge] s)
      code i = let o = snd (feed [i] s) in (misuses o, closeOf o)
  in conjoin
       [ counterexample "once closing: nothing" (filter notDeadline late === [])
       , counterexample "one misuse, one close" (misuses once' === [NotOpened (StreamId 8)])
       , code (StreamReset (StreamId 0) tooLarge) === ([CodeTooLarge tooLarge], Just (internalError, 0))
       , code (T.StopSending (StreamId 0) tooLarge) === ([CodeTooLarge tooLarge], Just (internalError, 0))
       , code (Shutdown tooLarge "") === ([CodeTooLarge tooLarge], Just (internalError, 0))
       , counterexample "the largest code" (resetsSent (snd (feed [StreamReset (StreamId 0) (tooLarge - 1)] s)) === [(0, tooLarge - 1, 0)]) ]

-- = https://www.rfc-editor.org/rfc/rfc9218#section-10
-- # It is RECOMMENDED that, when possible, servers respect the urgency
-- # parameter (Section 4.1), sending higher-urgency responses before
-- # lower-urgency responses.
ctlPriority :: Property
ctlPriority =
  let prio = StreamPriority (StreamId 4) urgent
      both = [StreamSend (StreamId 4) [octets 3000] True, StreamSend (StreamId 0) [octets 3000] True]
      unv ins = streamOrder (snd (feed [DatagramArrived path 100000] (fst (feed ins (servingUnvalidated id)))))
      lim = serving (\tp -> tp { tpInitialMaxStreamDataBidiLocal = 1000 })
      raise ins = streamOrder (snd (feed [oneRtt 2 [MaxStreamData 0 3000, MaxStreamData 4 3000]] (fst (feed ins lim))))
      held = fst (feed [ StreamSend (StreamId 3) [octets 3000] True, StreamSend (StreamId 7) [octets 3000] True
                       , StreamPriority (StreamId 7) urgent ] (servingUni 0 id))
      admitted = streamOrder (snd (feed [oneRtt 2 [MaxStreams Unidirectional 2]] held))
  in conjoin
       [ counterexample "by default: ascending" (unv both === [0, 4])
       , counterexample "moved in the schedule" (unv (both ++ [prio]) === [4, 0])
       , counterexample "set before the send" (unv (prio : both) === [4, 0])
       , counterexample "a MAX_STREAM_DATA re-insert, by default" (raise both === [0, 4])
       , counterexample "a MAX_STREAM_DATA re-insert, kept" (raise (both ++ [prio]) === [4, 0])
       , counterexample "an admission, kept" (admitted === [7, 3]) ]

-- | Each stream frame on each kind of stream, at a server and at a
-- client (R6): Nothing, or the close's code. A server's fixture has its
-- unidirectional stream 3 admitted and 7 held, the client's 0, 4 and 8
-- open; a client's has 0 and 2 admitted, 4 and 6 held. The frames in the
-- order STREAM, RESET_STREAM, STREAM_DATA_BLOCKED, MAX_STREAM_DATA,
-- STOP_SENDING.
ctlErrorTable :: Property
ctlErrorTable =
  let sv = fst (feed [StreamSend (StreamId 3) ["a"] False, StreamSend (StreamId 7) ["b"] False, oneRtt 2 [Stream 8 0 "y" False]] (servingUni 1 id))
      cl = fst (feed [ StreamSend (StreamId 0) ["a"] False, StreamSend (StreamId 4) ["a"] False
                     , StreamSend (StreamId 2) ["a"] False, StreamSend (StreamId 6) ["a"] False ]
                     (clientWith (\tp -> tp { tpInitialMaxStreamsBidi = 1, tpInitialMaxStreamsUni = 1 })))
      frames sid = [ (Stream sid 0 "x" False, 0x08), (ResetStream sid 0 1, 0x04), (StreamDataBlocked sid 0, 0x15)
                   , (MaxStreamData sid 5, 0x11), (StopSending sid 0, 0x05) ]
      ok = Nothing
      st = Just streamStateError
      lim = Just streamLimitError
      sendOnly = [st, st, st, ok, ok]
      receiveOnly = [ok, ok, ok, st, st]
      serverTable =
        [ (3, "our unidirectional, admitted", sendOnly), (7, "our unidirectional, held", sendOnly)
        , (11, "our unidirectional, not created", replicate 5 st), (1, "our bidirectional type", replicate 5 st)
        , (8, "the peer's bidirectional, open", replicate 5 ok), (12, "the peer's bidirectional, new", replicate 5 ok)
        , (2, "the peer's unidirectional, new", receiveOnly)
        , (400, "the peer's bidirectional, past the limit", replicate 5 lim)
        , (34, "the peer's unidirectional, past the limit", [lim, lim, lim, st, st]) ]
      clientTable =
        [ (0, "our bidirectional, admitted", replicate 5 ok), (4, "our bidirectional, held", replicate 5 ok)
        , (8, "our bidirectional, not created", replicate 5 st)
        , (2, "our unidirectional, admitted", sendOnly), (6, "our unidirectional, held", sendOnly)
        , (10, "our unidirectional, not created", replicate 5 st)
        , (1, "the peer's bidirectional", replicate 5 ok), (3, "the peer's unidirectional", receiveOnly)
        , (401, "the peer's bidirectional, past the limit", replicate 5 lim)
        , (35, "the peer's unidirectional, past the limit", [lim, lim, lim, st, st]) ]
      check role c (sid, what, expected) =
        conjoin [ counterexample (role ++ ", " ++ what ++ ": " ++ show f)
                    (closeOf (snd (feed [oneRtt 9 [f]] c)) === fmap (\e -> (e, ft)) want)
                | ((f, ft), want) <- zip (frames sid) expected ]
  in conjoin (map (check "server" sv) serverTable ++ map (check "client" cl) clientTable)

-- | The model's events. Streams: the client's 0, 4 and 8 (it opened 8
-- with data and no fin), our unidirectional 3 (admitted) and 7 (held
-- until 'EvAdmit').
data Ev
  = EvSend Int Int Bool   -- ^ a send on a stream, if the driver may: its octets, its fin
  | EvAck                 -- ^ the client acknowledges everything sent
  | EvReset Int           -- ^ our reset, if the stream has not ended
  | EvPeerStop Int        -- ^ the client's STOP_SENDING
  | EvStop Int            -- ^ our StopSending on the client's 0, 4 or 8
  | EvPeerData Int        -- ^ the client's octets on stream 8
  | EvRaise               -- ^ MAX_DATA and MAX_STREAM_DATA up by 50000
  | EvAdmit               -- ^ MAX_STREAMS lets stream 7 go
  | EvRelease Int         -- ^ the handler done with the client's 0, 4 or 8, once its response ended (3c)
  | EvPeerEnd Bool        -- ^ the client ends stream 8: a fin, or a reset
  | EvPeerOpen Int        -- ^ the client opens up to this many new streams, within the limit we sent
  deriving Show

data Model = Model
  { mConn      :: Conn
  , mPn        :: Word64                -- ^ the client's next packet number
  , mUnacked   :: [Word64]              -- ^ our 1-RTT packets not yet acknowledged
  , mWaiting   :: [Word64]              -- ^ streams whose send is not answered
  , mEnded     :: [Word64]              -- ^ fin sent, reset, or stopped by the peer
  , mResets    :: [Word64]              -- ^ streams whose RESET_STREAM has gone
  , mEnds      :: M.Map Word64 Word64   -- ^ the end of the octets sent on each stream
  , mLimits    :: M.Map Word64 Word64   -- ^ the client's limit on each stream
  , mConnLimit :: Word64
  , mAdmitted  :: Bool
  , mPeerAt    :: Word64                -- ^ the client's next offset on stream 8
  , mCreated   :: [Word64]              -- ^ the streams that exist: ours once sent on or reset, in order
  , mReleased  :: [Word64]              -- ^ the client's streams released
  , mPeerEnded :: Bool                  -- ^ the client ended stream 8
  , mPeerNext  :: Word64                -- ^ the index of the client's next bidirectional stream
  , mPeerLimit :: Word64                -- ^ the MAX_STREAMS for them we have sent
  , mFinSent   :: [Word64]              -- ^ streams whose fin has gone
  , mAckedEnds :: [Word64]              -- ^ streams whose fin or RESET_STREAM has been acknowledged
  }

ctlModel :: Property
ctlModel =
  forAll (listOf ev) $ \evs ->
  let limits tp = tp { tpInitialMaxData = 100000, tpInitialMaxStreamDataBidiLocal = 60000, tpInitialMaxStreamDataUni = 60000 }
      -- the window set aside: a model of streams, whose invariants hold
      -- of everything owed having gone (step 4, part 4c)
      start = fst (feed [oneRtt 2 [Stream 8 0 "hello" False]] (servingUnwindowed (\tp -> limits tp { tpInitialMaxStreamsUni = 1, tpInitialMaxStreamDataUni = 10485760 })))
      m0 = Model start 3 [] [] [] [] M.empty (M.fromList [ (s, 60000) | s <- sending ]) 100000 False 5 [0, 4, 8] [] False 3 bidiLimit [] []
      (mEnd, props, allOuts, late) = foldl' (\(m, ps, os, l) e -> let (m', p, o, l') = event m e in (m', ps ++ [counterexample (show e) p], os ++ o, l || l'))
                                            (m0, [], [], False) evs
      (cFinal, _) = feed [ T.StopSending (StreamId (4 * i)) 1 | i <- [0 .. mPeerNext mEnd - 1] ] (mConn mEnd)
      (received, _, credited) = connCredit cFinal
  in cover 20 (any (\(_, _, n) -> n > 0) (resetsSent allOuts)) "a reset with octets sent"
     $ cover 10 (not (null (stopsTold allOuts))) "a STOP_SENDING told"
     $ cover 10 (not (null (spans 7 allOuts))) "stream 7 admitted and sent"
     $ cover 10 (not (null (streamBlockedSent allOuts))) "STREAM_DATA_BLOCKED"
     $ cover 10 (not (null (dataBlockedSent allOuts))) "DATA_BLOCKED"
     $ cover 5 late "a waiting send answered in a later step"
     $ cover 10 (not (null (maxStreamsSent allOuts))) "a stream freed and MAX_STREAMS sent"
     $ cover 5 (isFreed 8 (mConn mEnd)) "stream 8 ended by the client and freed"
     $ cover 5 (mPeerNext mEnd >= bidiLimit) "the client at the limit we sent"
     $ conjoin props .&&. counterexample "every stream stopped: all the credit back (R2)" (credited === received)
  where
    sending = [0, 4, 8, 3, 7] :: [Word64]
    ev = frequency
      [ (5, EvSend <$> choose (0, 4) <*> frequency [(6, choose (0, 5000)), (2, pure 1200000)] <*> frequency [(1, pure True), (6, pure False)])
      , (3, pure EvAck), (1, EvReset <$> choose (0, 4)), (1, EvPeerStop <$> choose (0, 4))
      , (1, EvStop <$> choose (0, 2)), (1, EvPeerData <$> choose (1, 3000)), (1, pure EvRaise), (1, pure EvAdmit)
      , (2, EvRelease <$> choose (0, 2)), (1, EvPeerEnd <$> arbitrary), (1, EvPeerOpen <$> choose (10, 60)) ]
    event m e =
      let peerSays fs = (oneRtt (mPn m) fs, m { mPn = mPn m + 1 })
          -- our streams in order: 7 only after 3
          mayOpen s = s `elem` mCreated m || s == 3 || (s == 7 && 3 `elem` mCreated m)
          created s = if s `elem` mCreated m then mCreated m else mCreated m ++ [s]
          (inputs, m1) = case e of
            EvSend i n fin
              | let s = sending !! i, mayOpen s, s `notElem` mEnded m, s `notElem` mWaiting m || (n == 0 && fin) ->
                  ( [StreamSend (StreamId s) [octets n] fin]
                  , m { mEnded = [ s | fin ] ++ mEnded m, mWaiting = [ s | not fin ] ++ filter (/= s) (mWaiting m)
                      , mCreated = created s } )
            EvReset i
              | let s = sending !! i, mayOpen s, s `notElem` mEnded m ->
                  ([StreamReset (StreamId s) 9], m { mEnded = s : mEnded m, mWaiting = filter (/= s) (mWaiting m), mCreated = created s })
            EvPeerStop i | sending !! i `elem` mCreated m -> let (inp, m') = peerSays [StopSending (sending !! i) 3] in ([inp], m')
            EvStop i -> ([T.StopSending (StreamId ([0, 4, 8] !! i)) 2], m)
            EvPeerData n | not (mPeerEnded m) ->
              let (inp, m') = peerSays [Stream 8 (mPeerAt m) (octets n) False]
              in ([inp], m' { mPeerAt = mPeerAt m + fromIntegral n })
            EvRaise ->
              -- the client raises only the streams that exist; a stream
              -- created later starts at the initial limit
              let limits' = M.mapWithKey (\s l -> if s `elem` mCreated m then l + 50000 else l) (mLimits m)
                  (inp, m') = peerSays (MaxData (mConnLimit m + 50000) : [ MaxStreamData s l | (s, l) <- M.toList limits', s `elem` mCreated m ])
              in ([inp], m' { mLimits = limits', mConnLimit = mConnLimit m + 50000 })
            EvAdmit -> let (inp, m') = peerSays [MaxStreams Unidirectional 2] in ([inp], m' { mAdmitted = True })
            EvRelease i
              | let s = [0, 4, 8] !! i, s `elem` mEnded m, s `notElem` mReleased m ->
                  ([StreamRelease (StreamId s)], m { mReleased = s : mReleased m })
            EvPeerEnd fin | not (mPeerEnded m) ->
              let (inp, m') = peerSays [ if fin then Stream 8 (mPeerAt m) "" True else ResetStream 8 4 (mPeerAt m) ]
              in ([inp], m' { mPeerEnded = True })
            EvPeerOpen n | mPeerNext m < mPeerLimit m ->
              let top = min (mPeerLimit m - 1) (mPeerNext m + fromIntegral n - 1)
                  (inp, m') = peerSays [Stream (4 * top) 0 "GET" True]
              in ([inp], m' { mPeerNext = top + 1 })
            EvAck | not (null (mUnacked m)) ->
              ([ackOf (mPn m) (mUnacked m)], m { mPn = mPn m + 1, mUnacked = [], mAckedEnds = nub (mFinSent m ++ mResets m) })
            _ -> ([], m)
          (c', outs) = feed inputs (mConn m1)
          stopped = map fst (stopsTold outs)
          answered = [ s | (s, _) <- writables outs ] ++ stopped
          ends = foldl' (\mp (s, o, d, _) -> M.insertWith max s (o + fromIntegral (B.length d)) mp) (mEnds m1) (streamsSent outs)
          m2 = m1 { mConn = c', mWaiting = filter (`notElem` answered) (mWaiting m1), mEnded = stopped ++ mEnded m1
                  , mResets = [ s | (s, _, _) <- resetsSent outs ] ++ mResets m1, mEnds = ends
                  , mUnacked = mUnacked m1 ++ [ n | (n, _, _) <- oneRttSent outs ]
                  , mFinSent = [ s | (s, _, _, True) <- streamsSent outs ] ++ mFinSent m1
                  , mPeerLimit = maximum (mPeerLimit m1 : [ n | (Bidirectional, n) <- maxStreamsSent outs ]) }
          theirs = [ 4 * i | i <- [0 .. mPeerNext m2 - 1] ]
          freedNow = [ s | s <- theirs, isFreed s c' ]
          (heldNow, parts) = connHeld c'
          p = conjoin
                [ counterexample "no misuse, no close" (misuses outs === [] .&&. closeOf outs === Nothing)
                , counterexample "held: the count is the sum" (heldNow === parts)
                , counterexample "each answer within the room"
                    (conjoin [ counterexample (show (s, n, heldNow)) (n > 0 && n <= 1048576 && n + heldNow <= 2097152) | (s, n) <- writables outs ])
                , counterexample "no octet past a stream's limit"
                    (conjoin [ counterexample (show (s, o)) (o + fromIntegral (B.length d) <= M.findWithDefault 0 s (mLimits m1)) | (s, o, d, _) <- streamsSent outs ])
                , counterexample "nor past the connection's" (sum (M.elems ends) <= mConnLimit m1)
                , counterexample "one answer, to a waiting send"
                    (let ws = map fst (writables outs) in conjoin [ counterexample (show s) (s `elem` mWaiting m1) | s <- ws ] .&&. length ws === length (nub ws))
                , counterexample "nothing on a stream after its RESET_STREAM, in an earlier step or this one"
                    (conjoin [ counterexample (show s) (s `notElem` (mResets m1 ++ [ r | (r, _, _) <- resetsSent outs ])) | (s, _, _, _) <- streamsSent outs ])
                , counterexample "a RESET_STREAM's final size: what was sent" (conjoin [ n === M.findWithDefault 0 s ends | (s, _, n) <- resetsSent outs ])
                , counterexample "stream 7 named only once admitted" (mAdmitted m1 || null (naming 7 outs))
                , counterexample "a stream freed leaves nothing naming it"
                    (conjoin [ counterexample (show (s, ms)) (any (`elem` ["cSends", "cStreams"]) ms || null ms)
                             | s <- sending, let ms = connMentions s c' ])
                , counterexample "the client's streams freed only once released, their end sent"
                    (conjoin [ counterexample (show s) (s `elem` mReleased m1 && s `elem` (mFinSent m2 ++ mResets m2)) | s <- freedNow ])
                , counterexample "no released stream left unfreed once its end is acknowledged and the client's ended"
                    (conjoin [ counterexample (show s) (isFreed s c') | s <- mReleased m2, s `elem` mAckedEnds m2, s /= 8 || mPeerEnded m2 ])
                , counterexample "MAX_STREAMS: bidirectional only, the initial limit and one a stream freed"
                    (conjoin [ counterexample (show (k, n)) (k == Bidirectional && n == bidiLimit + fromIntegral (length freedNow))
                             | (k, n) <- take 1 (reverse (maxStreamsSent outs)) ]) ]
          -- answers to sends made in earlier steps
          late = any (`elem` mWaiting m1) (map fst (writables outs)) && null [ () | StreamSend {} <- inputs ]
      in (m2, p, outs, late)

-- | The client's stream 0 at the server's limit of 100, 4900 octets
-- queued. A 1-RTT packet with CRYPTO (which asks TLS, so its step sends
-- nothing) raises the limit; the server's Initial PING's step then
-- sends the Initial ACK and the stream data in one datagram, padded to
-- 1200 because it carries an Initial. The STREAM frame that ends the
-- 1-RTT packet has no Length, so padding after it would be read as its
-- data. Here the frame fills the room left exactly and no padding is
-- needed; any would go before the frames.
ctlClientPadding :: Property
ctlClientPadding =
  let cl = clientWith (\tp -> tp { tpInitialMaxStreamsBidi = 1, tpInitialMaxStreamDataBidiRemote = 100 })
      (c1, _) = feed [StreamSend (StreamId 0) [octets 5000] False] cl
      (_, outs) = feed [ oneRtt 1 [Crypto 0 "t", MaxStreamData 0 5000]
                       , PacketOpened path (Opening InitialSpace 1 Current 0xc0 ours 0) (encodeFrames [Ping]) ] c1
      mixed = [ (datagramSize d, [ fs | p <- ps, outKey p == KeyId 6, Right fs <- [decodeFrames OneRtt (outPayload p)] ])
              | Transmit _ ds <- outs, d@(OutDatagram ps) <- ds, any (\p -> outKey p == KeyId 2) ps ]
  in case mixed of
       [(size, [fs@(_ : _)])] -> counterexample (show (size, map frameName fs)) $ conjoin
         [ size === 1200
         , counterexample "padding, if any, first" (null [ () | Padding _ <- drop 1 fs ])
         , case last fs of
             Stream 0 100 d False -> counterexample "the stream's octets alone" (B.all (== 7) d .&&. B.length d > 500)
             f -> counterexample (frameName f) False ]
       other -> counterexample (show [ (s, map (map frameName) f) | (s, f) <- other ]) False
  where
    frameName f = takeWhile (/= ' ') (show f)

------------------------------------------------------------------------
-- Retransmission (step 4, part 4b)

-- | A time this long after 't0'.
atMs :: Word64 -> Time
atMs ms = addDuration t0 (milliseconds ms)

feedAt :: Time -> [Input] -> Conn -> (Conn, [Output])
feedAt = feedAnswered

-- | Every 1-RTT packet sent so far declared lost: a PING at 1 s, and at
-- 1.01 s an ACK of it alone, a 10 ms sample, so everything sent at 't0'
-- is past the time threshold (RFC 9002 Section 6.1.2); the ACK's packet
-- carries the frames given after it. The connection after, with what
-- both steps sent (a loss timer set by an earlier ACK fires in the
-- PING's), and what the PING's step sent.
loseAll :: [Frame] -> [Input] -> Conn -> ((Conn, [Output]), [Output])
loseAll = loseAllFrom 0 900

-- | 'loseAll' from a time this long after 't0', the peer's ACK in a packet
-- of this number.
loseAllFrom :: Word64 -> Word64 -> [Frame] -> [Input] -> Conn -> ((Conn, [Output]), [Output])
loseAllFrom base pn more after c =
  let (c1, o1) = feedAt (atMs (base + 1000)) [(Probe 0)] c
      ping = maximum [ n | (n, _, fs) <- oneRttSent o1, Ping `elem` fs ]
      (c2, o2) = feedAt (atMs (base + 1010)) (oneRtt pn (ackFrameOf [ping] : more) : after) c1
  in ((c2, o1 ++ o2), o1)

-- | What a step sent of a stream, by offset.
streamOctets :: Word64 -> [Output] -> M.Map Word64 ByteString
streamOctets sid outs = M.fromList [ (off, d) | Stream s off d _ <- sentFrames outs, s == sid ]

lostStream :: Property
lostStream =
  let (c1, o1) = feed [StreamSend (StreamId 0) [octets 3000] False] (serving id)
      ((_, o2), _) = loseAll [] [StreamSend (StreamId 0) ["new"] False] c1
      -- the ACK's step: what was lost, then the new octets, in order
      offsets = [ off | Stream 0 off _ _ <- sentFrames o2 ]
  in conjoin
       [ counterexample "the same octets again" (B.concat (M.elems (streamOctets 0 o2)) === octets 3000 <> "new")
       , counterexample "contiguous from 0, as first sent" (M.keys (streamOctets 0 o1) /= [] .&&. take 1 offsets === [0])
       , counterexample ("lost first, then new: " ++ show offsets) (offsets === filter (< 3000) offsets ++ [3000]) ]

lostStreamAcked :: Property
lostStreamAcked =
  let (c1, o1) = feed [StreamSend (StreamId 0) [octets 3000] False] (serving id)
      firstPkt = minimum (packetsOf 0 o1)
      firstEnd = maximum [ off + fromIntegral (B.length d) | (n, _, fs) <- oneRttSent o1, n == firstPkt, Stream 0 off d _ <- fs ]
      -- the second ACK frame acknowledges the first packet late
      ((_, o2), _) = loseAll [ackFrameOf [firstPkt]] [] c1
      (r1, _) = feed [StreamReset (StreamId 0) 7] c1
      ((_, o3), _) = loseAll [] [] r1
  in conjoin
       [ counterexample "the late-acknowledged range not sent again"
           (take 1 (M.keys (streamOctets 0 o2)) === [firstEnd] .&&. B.concat (M.elems (streamOctets 0 o2)) === B.drop (fromIntegral firstEnd) (octets 3000))
       , counterexample "reset: no data again, the RESET_STREAM" (M.null (streamOctets 0 o3) .&&. [ () | ResetStream 0 7 _ <- sentFrames o3 ] === [()]) ]

lostCredit :: Property
lostCredit =
  let half = 524288
      (c, _) = feed (packets [[Stream 0 0 (B.replicate half 1) False]]) serverDone
      (c2, o2) = feed [StreamConsumed (StreamId 0) half] c
      limits outs = [ f | f <- sentFrames outs, isLimit f ]
      isLimit f = case f of
        MaxData _ -> True
        MaxStreamData _ _ -> True
        _ -> False
      ((_, resent), _) = loseAll [] [] c2
      -- raised resent, both packets lost: once, at the newest limit
      (c3, o3) = feed [oneRtt 2 [Stream 0 (fromIntegral half) (B.replicate half 1) False], DatagramArrived path 1200, StreamConsumed (StreamId 0) half] c2
      ((_, newer), _) = loseAll [] [] c3
      -- the newer acknowledged, then the older lost: nothing owed (RFC
      -- 9000 Section 13.3: only when the most recently sent is lost)
      (n4, o4) = feed [ackOf 3 [ n | (n, _, fs) <- oneRttSent o3, any isLimit fs ]] c3
      ((_, older), _) = loseAll [] [] n4
      -- the fin arrived: the final size known, MAX_STREAM_DATA not resent
      (c4, _) = feed [oneRtt 2 [Stream 0 (fromIntegral half) "x" True]] c2
      ((_, ended), _) = loseAll [] [] c4
  in conjoin
       [ counterexample "sent at first" (limits o2 === [MaxData (fromIntegral half + 1048576), MaxStreamData 0 (fromIntegral half + 1048576)])
       , counterexample "lost: resent" (limits resent === limits o2)
       , counterexample "raised again" (limits o3 === [MaxData (2 * fromIntegral half + 1048576), MaxStreamData 0 (2 * fromIntegral half + 1048576)])
       , counterexample "both lost: once, at the newest limit" (limits newer === limits o3)
       , counterexample "the older lost after the newer was acknowledged: nothing" (limits o4 === [] .&&. limits older === [])
       , counterexample "the final size known: MAX_DATA only" (limits ended === [MaxData (fromIntegral half + 1048576)]) ]

lostReset :: Property
lostReset =
  let (r1, o1) = feed [StreamSend (StreamId 0) ["abc"] False, StreamReset (StreamId 0) 7] (serving id)
      resets outs = [ () | ResetStream 0 7 3 <- sentFrames outs ]
      ((_, resent), _) = loseAll [] [] r1
      -- the reset acknowledged late in the same ACK
      ((_, acked), _) = loseAll [ackFrameOf (resetPackets 0 o1)] [] r1
  in conjoin [ resets o1 === [()], counterexample "lost: resent" (resets resent === [()])
             , counterexample "acknowledged: not resent" (resets acked === []) ]

lostStop :: Property
lostStop =
  let (r1, _) = feed [oneRtt 2 [Stream 8 0 "abc" False]] (serving id)
      (r2, o2) = feed [T.StopSending (StreamId 8) 5] r1
      stops outs = [ () | StopSending 8 5 <- sentFrames outs ]
      ((_, resent), _) = loseAll [] [] r2
      -- the peer's reset before the loss is known: not resent
      (r3, _) = feed [oneRtt 3 [ResetStream 8 0 10]] r2
      ((_, reset), _) = loseAll [] [] r3
      -- everything arrived: not again (Fable's review of 4b-i, G1)
      (r4, _) = feed [oneRtt 3 [Stream 8 3 "de" True]] r2
      ((_, complete), _) = loseAll [] [] r4
      -- owed again, then acknowledged late in the same ACK (G2)
      stopPkts = [ n | (n, _, fs) <- oneRttSent o2, StopSending 8 5 `elem` fs ]
      ((_, ackedLate), _) = loseAll [ackFrameOf stopPkts] [] r2
  in conjoin [ stops o2 === [()], counterexample "lost: resent" (stops resent === [()])
             , counterexample "the peer reset: not resent" (stops reset === [])
             , counterexample "everything arrived: not resent" (stops complete === [])
             , counterexample "acknowledged late: not resent" (stops ackedLate === []) ]

lostDone :: Property
lostDone =
  let (s0, outs) = servingWith id
      dones o = [ () | HandshakeDone <- sentFrames o ]
      sentIn = [ n | (n, _, fs) <- oneRttSent outs, HandshakeDone `elem` fs ]
      ((_, resent), _) = loseAll [] [] s0
      -- acknowledged late in the same ACK
      ((_, acked), _) = loseAll [ackFrameOf sentIn] [] s0
  in conjoin [ counterexample "sent by the fixture" (length sentIn === 1)
             , counterexample "lost: resent" (dones resent === [()])
             , counterexample "acknowledged: not resent" (dones acked === []) ]

lostBlocked :: Property
lostBlocked =
  let lim = serving (\tp -> tp { tpInitialMaxStreamDataBidiLocal = 3000, tpInitialMaxData = 10000 })
      (b1, o1) = feed [StreamSend (StreamId 0) [octets 3000] False, StreamSend (StreamId 0) ["x"] False] lim
      streamBlocked outs = [ v | StreamDataBlocked 0 v <- sentFrames outs ]
      ((_, resent), _) = loseAll [] [] b1
      (b2, _) = feed [oneRtt 2 [MaxStreamData 0 3001]] b1
      ((_, raised), _) = loseAll [] [] b2
      -- reset: a STREAM_DATA_BLOCKED is never sent for it (RFC 9000
      -- Section 3.3; Fable's review of 4b-i, G4)
      (b3, _) = feed [StreamReset (StreamId 0) 7] b1
      ((_, afterReset), _) = loseAll [] [] b3
      cr = serving (\tp -> tp { tpInitialMaxData = 5000 })
      (d1, d1o) = feed [StreamSend (StreamId 0) [octets 6000] False] cr
      dataBlocked outs = [ v | DataBlocked v <- sentFrames outs ]
      ((_, dAgain), _) = loseAll [] [] d1
      (d2, _) = feed [oneRtt 2 [MaxData 7000]] d1
      ((_, dRaised), _) = loseAll [] [] d2
  in conjoin
       [ streamBlocked o1 === [3000], counterexample "lost: resent" (streamBlocked resent === [3000])
       , counterexample "raised: not resent" (streamBlocked raised === [])
       , counterexample "reset: not resent" (streamBlocked afterReset === [])
       , dataBlocked d1o === [5000], counterexample "DATA_BLOCKED lost: resent" (dataBlocked dAgain === [5000])
       , counterexample "DATA_BLOCKED, raised: not resent" (dataBlocked dRaised === []) ]

lostStreams :: Property
lostStreams =
  let (c1, o1) = feed [StreamSend (StreamId 3) ["a"] True] (servingUni 0 id)
      ((_, resent), _) = loseAll [] [] c1
      (c2, _) = feed [oneRtt 2 [MaxStreams Unidirectional 1]] c1
      ((_, raised), _) = loseAll [] [] c2
      s = serving id
      (a1, oa1) = feed (answer 0 ++ answer 4 ++ [StreamRelease (StreamId 0), StreamRelease (StreamId 4)]) s
      (a2, oa2) = feed [ackOf 2 (packetsOf 0 oa1 ++ packetsOf 4 oa1)] a1
      ((_, msAgain), _) = loseAll [] [] a2
      msPkts = [ n | (n, _, fs) <- oneRttSent oa2, not (null [ () | MaxStreams {} <- fs ]) ]
      ((_, msAckedLate), _) = loseAll [ackFrameOf msPkts] [] a2
  in conjoin
       [ streamsBlockedSent o1 === [(Unidirectional, 0)]
       , counterexample "STREAMS_BLOCKED lost: resent" (streamsBlockedSent resent === [(Unidirectional, 0)])
       , counterexample "raised: not resent" ([ () | (Unidirectional, 0) <- streamsBlockedSent raised ] === [])
       , maxStreamsSent oa2 === [(Bidirectional, bidiLimit + 2)]
       , counterexample "MAX_STREAMS lost: the newest again" (maxStreamsSent msAgain === [(Bidirectional, bidiLimit + 2)])
       , counterexample "MAX_STREAMS acknowledged late: not again (Fable's review of 4b-i, G3)" (maxStreamsSent msAckedLate === []) ]

-- | The server's Handshake CRYPTO in packets of its own; at 1 s a PING
-- at the Handshake level, at 1.01 s the client's ACK of it alone: what
-- was sent at 't0' is lost, its octets sent again (at 1 s the PTO's two
-- probes take the first two packets' octets, 4b-ii, and the loss the
-- rest); a second ACK frame acknowledging the last packet late keeps
-- that one's octets out.
lostCrypto :: Property
lostCrypto =
  let flight = B.pack (take 3000 (cycle [1 .. 251]))
      (c1, o1) = feed [opened HandshakeSpace 0 [Ping], Tls [TlsSend HandshakeSpace flight]] serverHs
      sentHs outs = [ (outNumber p, fs) | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps, outKey p == KeyId 4
                                        , Right fs <- [decodeFrames Handshake (outPayload p)] ]
      cryptoOf outs = M.fromList [ (o, d) | (_, fs) <- sentHs outs, Crypto o d <- fs ]
      pkts = [ n | (n, fs) <- sentHs o1, not (null [ () | Crypto {} <- fs ]) ]
      lastPkt = last pkts
      lastRange = [ (o, o + fromIntegral (B.length d)) | (n, fs) <- sentHs o1, n == lastPkt, Crypto o d <- fs ]
      lose more c =
        let (k1, p1) = feedAt (atMs 1000) [(Probe 0)] c
            ping = maximum [ n | (n, fs) <- sentHs p1, Ping `elem` fs ]
        in p1 ++ snd (feedAt (atMs 1010) [opened HandshakeSpace 1 (ackFrameOf [ping] : more)] k1)
      resentAll = lose [] c1
      -- the ACK's packet with the client's CRYPTO, which asks TLS, so
      -- nothing is sent until TLS's answer with new octets: what was
      -- lost, then the new, in one packet (G8)
      withNew = let (k1, p1) = feedAt (atMs 1000) [(Probe 0)] c1
                    ping = maximum [ n | (n, fs) <- sentHs p1, Ping `elem` fs ]
                in p1 ++ snd (feedAt (atMs 1010) [opened HandshakeSpace 1 [ackFrameOf [ping], Crypto 0 "fin"], Tls [TlsSend HandshakeSpace "more"]] k1)
      ended = fst (feedAt (atMs 100000) [Timeout] (fst (feed [Shutdown 0 B.empty] c1)))
      resentSome = lose [ackFrameOf [lastPkt]] c1
      covers (a, b) m = or [ o < b && o + fromIntegral (B.length d) > a | (o, d) <- M.toList m ]
  in conjoin
       [ counterexample "three packets of CRYPTO" (length pkts >= 3)
       , counterexample "all of it again" (B.concat (M.elems (cryptoOf resentAll)) === flight)
       , counterexample "but the acknowledged last" (not (any (`covers` cryptoOf resentSome) lastRange) .&&. not (M.null (cryptoOf resentSome)))
       , counterexample "lost and new in one packet" (any (\(_, fs) -> length [ () | Crypto {} <- fs ] >= 2) (sentHs withNew)
                                                       .&&. B.concat (M.elems (cryptoOf withNew)) === flight <> "more")
       , counterexample "the discarded Initial level's octets gone (Fable's review of 4b-i, C3)" (isJust (connCrypto InitialSpace c1) === False)
       , counterexample "ended: every level's octets gone (C2)" (connState ended === Ended .&&. map (\l -> isJust (connCrypto l ended)) [InitialSpace, HandshakeSpace, ApplicationSpace] === [False, False, False]) ]

-- | Two packets of stream data at 't0'; at 5 ms an ACK of the second: the
-- first is not lost by the packet threshold, nor yet by time (9/8 of
-- the 5 ms sample), so the loss timer is set; at its time the first is
-- lost (RFC 9002 Section 6.1.2), and its octets go in that step.
lostOnTimer :: Property
lostOnTimer =
  let (c1, o1) = feed [StreamSend (StreamId 0) [octets 2000] False] (serving id)
      pns = packetsOf 0 o1
      (c2, o2) = feedAt (atMs 5) [ackOf 2 [last pns]] c1
      firstOctets = M.toList (M.filter (const True) (streamOctets 0 [ o | o <- o1 ]))
      t = case [ d | Deadline d <- o2 ] of
        [] -> atMs 1000
        ds -> last ds
      (_, o3) = feedAt t [Timeout] c2
  in conjoin
       [ counterexample "two packets" (length pns === 2)
       , counterexample "not lost on the ACK" (M.null (streamOctets 0 o2))
       , counterexample "the timer within 10 ms" (t <= atMs 10)
       , counterexample "lost on the timer: its octets again" (take 1 (M.keys (streamOctets 0 o3)) === take 1 (map fst firstOctets)) ]

-- | A RESET_STREAM's packet lost, the reset sent again; then the first
-- packet acknowledged late (the stream in "Reset Recvd"); then the
-- second lost: nothing owed.
lostResetAfterAck :: Property
lostResetAfterAck =
  let (r1, o1) = feed [StreamSend (StreamId 0) ["abc"] False, StreamReset (StreamId 0) 7] (serving id)
      ((r2, o2), _) = loseAll [] [] r1
      resets outs = [ () | ResetStream 0 7 3 <- sentFrames outs ]
      (r3, _) = feedAt (atMs 1020) [oneRtt 901 [ackFrameOf (resetPackets 0 o1)]] r2
      ((_, o4), _) = loseAllFrom 1020 902 [] [] r3
  in conjoin [ counterexample "sent again" (resets o2 === [()])
             , counterexample "acknowledged, then its copy lost: not again" (resets o4 === []) ]

lostFin :: Property
lostFin =
  let (c1, o1) = feed [StreamSend (StreamId 0) ["abc"] False] (serving id)
      (c2, _) = feed [ackOf 2 (packetsOf 0 o1)] c1
      (c3, o3) = feed [StreamSend (StreamId 0) [] True] c2
      ((_, o4), _) = loseAll [] [] c3
      fins outs = [ (off, d, f) | Stream 0 off d f <- sentFrames outs ]
  in conjoin [ fins o3 === [(3, "", True)], counterexample "the fin again, alone" (fins o4 === [(3, "", True)]) ]

-- | Stream 0's octets, one packet of them, and fins alone on streams 4
-- and 8, all lost: the resend of stream 0 leaves the packet less and
-- less room as it is longer, down to none for a fin's frame, which then
-- waits for the next packet.
lostFinsNoRoom :: Property
lostFinsNoRoom = conjoin (map one sizes ++ [ counterexample "the room ran out for some, not for all" (or together .&&. not (and together)) ])
  where
    sizes = [1100 .. 1180]
    resent n =
      let (c1, _) = feed [oneRtt 2 [Stream 8 0 "GET" True], StreamSend (StreamId 0) [varied n] False] (serving id)
          (c2, _) = feed [StreamSend (StreamId 4) [] True, StreamSend (StreamId 8) [] True] c1
          ((_, o3), _) = loseAll [] [] c2
      in o3
    finsIn fs = [ sid | Stream sid 0 "" True <- fs, sid `elem` [4, 8] ]
    -- whether a packet has both the last of stream 0 and both fins
    together = [ or [ length (finsIn fs) == 2 && or [ off + fromIntegral (B.length d) == fromIntegral n | Stream 0 off d _ <- fs ] | (_, _, fs) <- oneRttSent (resent n) ] | n <- sizes ]
    one n =
      let outs = resent n
      in counterexample ("stream 0 of " ++ show n) $ conjoin
           [ counterexample "no datagram past 1200" (filter (> 1200) (map datagramSize [ d | Transmit _ ds <- outs, d <- ds ]) === [])
           , counterexample "stream 0 whole" (octetsSent 0 outs === varied n)
           , counterexample "both fins, once" (sort (concat [ finsIn fs | (_, _, fs) <- oneRttSent outs ]) === [4, 8]) ]

------------------------------------------------------------------------
-- Step 4, part 4b-ii

-- | Octets that differ along their length.
varied :: Int -> ByteString
varied n = B.pack (take n (cycle [1 .. 251]))

-- | A stream's octets sent, each frame at its offset, in the order sent.
framesOf :: Word64 -> [Output] -> [(Word64, ByteString)]
framesOf sid outs = [ (off, d) | Stream s off d _ <- sentFrames outs, s == sid ]

-- | HANDSHAKE_DONE in 'serving''s packet 0, then three packets of stream
-- 0 at 't0'; at 1.5 s the PTO's probes, with nothing new to send, each
-- take the next oldest packet's records: the first HANDSHAKE_DONE, the
-- second stream 0's first octets (what of them its room left out goes
-- after it), never a PING alone. Then new data on stream 4, and at
-- 1.501 s an ACK of its packet alone: the first packets are lost, the
-- probes not (1 ms old, under 9/8 of the 1 ms sample), and only what no
-- probe carried goes again: every octet of stream 0 sent twice in all,
-- none three times.
probeTakes :: Property
probeTakes =
  let flight = varied 3000
      (c1, o1) = feed [StreamSend (StreamId 0) [flight] False] (serving id)
      (c2, o2) = feedAt (atMs 1500) [Timeout] c1
      probes = oneRttSent o2
      hasStream fs = not (null [ () | Stream {} <- fs ])
      (c3, o3a) = feedAt (atMs 1500) [StreamSend (StreamId 4) ["late"] False] c2
      (_, o3b) = feedAt (atMs 1501) [ackOf 900 (packetsOf 4 o3a)] c3
      o3 = o3a ++ o3b
      inOrder outs = B.concat [ d | (_, d) <- sortOn fst (framesOf 0 outs) ]
  in conjoin
       [ counterexample "three packets of data" (length (packetsOf 0 o1) >= 3)
       , counterexample ("the oldest packets' records: " ++ show probes)
           (case probes of
              (_, _, fs1) : (_, _, fs2) : _ -> HandshakeDone `elem` fs1 .&&. not (hasStream fs1) .&&. hasStream fs2
              _ -> property False)
       , counterexample "from offset 0" (take 1 (map fst (framesOf 0 o2)) === [0])
       , counterexample "what the probes carried, then the rest: each octet once again" (inOrder (o2 ++ o3) === flight) ]

-- | One packet of stream data at 't0'; the PTO's probes at 1.5 s take
-- HANDSHAKE_DONE's packet and its octets; the original and the
-- HANDSHAKE_DONE sent again are then acknowledged, so at the next PTO
-- the probes' records owe nothing: PINGs (RFC 9002 Section 6.2.4: "When
-- there is no data to send, the sender SHOULD send a PING").
probePing :: Property
probePing =
  let (c1, o1) = feed [StreamSend (StreamId 0) ["abc"] False] (serving id)
      (c2, o2) = feedAt (atMs 1500) [Timeout] c1
      done = [ n | (n, _, fs) <- oneRttSent o2, HandshakeDone `elem` fs ]
      (c3, _) = feedAt (atMs 1501) [ackOf 900 (packetsOf 0 o1 ++ done)] c2
      (c4, o4) = feedAt (atMs 9000) [Timeout] c3
      frames = [ fs | (_, _, fs) <- oneRttSent o4 ]
      -- then "xyz", after those PINGs: at the next PTO the probe takes
      -- its packet, not a PING's, which carries no record (G2)
      (c5, _) = feedAt (atMs 9000) [StreamSend (StreamId 0) ["xyz"] False] c4
      (_, o6) = feedAt (atMs 15000) [Timeout] c5
  in conjoin
       [ counterexample "the first probes resend" (not (null (framesOf 0 o2)) .&&. not (null done))
       , counterexample (show frames) (not (null frames) .&&. all (\fs -> Ping `elem` fs && null [ () | Stream {} <- fs ]) frames)
       , counterexample "later data taken before the PINGs' packets" (take 1 (framesOf 0 o6) === [(3, "xyz")]) ]

-- | A server's flight at 't0', not acknowledged; at 50 ms the client's
-- Initial again, its CRYPTO all received before: the server's Initial
-- and Handshake CRYPTO go again at once, long before the PTO; a second
-- duplicate at 60 ms draws no CRYPTO (once a connection, F15); an
-- Initial with no CRYPTO draws none.
earlyResend :: Property
earlyResend =
  let hs = varied 1500
      dup pn = [DatagramArrived path 1200, opened InitialSpace pn [Crypto 0 "hello"]]
      s0 = fst (feed [ DatagramArrived path 1200, opened InitialSpace 0 [Crypto 0 "hello"]
                     , Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)] ] server)
      (s1, o1) = feed [Tls [TlsSend InitialSpace "sh", TlsSend HandshakeSpace hs]] s0
      (s2, o2) = feedAt (atMs 50) (dup 1) s1
      (_, o3) = feedAt (atMs 60) (dup 2) s2
      -- the last resent Handshake packet acknowledged at 51 ms: the
      -- originals, taken by the resend, are lost by time and owe nothing
      -- more, while the first resent packet is still in flight (Fable's
      -- review of 4b-ii, G1)
      resentHs = [ outNumber p | Transmit _ ds <- o2, OutDatagram ps <- ds, p <- ps, outKey p == KeyId 4 ]
      -- the octets of the server's first Handshake packet
      firstHs = case [ B.length d | Transmit _ ds <- o1, OutDatagram ps <- ds, p <- take 1 [ q | q <- ps, outKey q == KeyId 4 ]
                                  , Right fs <- [decodeFrames Handshake (outPayload p)], Crypto _ d <- fs ] of
        n : _ -> n
        [] -> 0
      (_, oAck) = feedAt (atMs 51) [opened HandshakeSpace 0 [ackFrameOf [last resentHs]]] s2
      (_, oPing) = feedAt (atMs 50) [DatagramArrived path 1200, opened InitialSpace 1 [Ping]] s1
      cryptoAt key outs = [ (off, d) | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps, outKey p == key
                                     , Right fs <- [decodeFrames (if key == KeyId 2 then Initial else Handshake) (outPayload p)]
                                     , Crypto off d <- fs ]
      whole key outs = B.concat [ d | (_, d) <- sortOn fst (cryptoAt key outs) ]
  in conjoin
       [ counterexample "the flight sent" (whole (KeyId 2) o1 === "sh" .&&. whole (KeyId 4) o1 === hs)
       , counterexample "at the duplicate, the Initial's CRYPTO again" (whole (KeyId 2) o2 === "sh")
       , counterexample "and the oldest Handshake packet's, only (the survey of 4b-ii's C3)" (whole (KeyId 4) o2 === B.take firstHs hs)
       , counterexample "a second duplicate: nothing early" (cryptoAt (KeyId 2) o3 ++ cryptoAt (KeyId 4) o3 === [])
       , counterexample ("the originals lost after the resend: the taken one not a third time, the other again: " ++ show (map fst (cryptoAt (KeyId 4) oAck)))
           (length resentHs >= 2 .&&. not (null (cryptoAt (KeyId 4) oAck)) .&&. all ((>= fromIntegral firstHs) . fst) (cryptoAt (KeyId 4) oAck))
       , counterexample "no CRYPTO in the Initial: nothing early" (cryptoAt (KeyId 2) oPing ++ cryptoAt (KeyId 4) oPing === []) ]

-- | Probe 7 at 't0', Probe 8 at 5 ms, an ACK of 8's packet alone at
-- 10 ms: ProbeAcked 8; 7's packet is lost by time (RFC 9002 Section
-- 6.1.2), and a PING goes again in that step; its ACK gives ProbeAcked
-- 7, once: after Probe 7 again at 25 ms, a late ACK of the first packet
-- gives nothing (only a newly acknowledged packet answers; Fable's
-- review of 4b-ii, C1).
probeNumbered :: Property
probeNumbered =
  let pings outs = [ n | (n, _, fs) <- oneRttSent outs, Ping `elem` fs ]
      (c1, o1) = feed [Probe 7] (serving id)
      (c2, o2) = feedAt (atMs 5) [Probe 8] c1
      (c3, o3) = feedAt (atMs 10) [ackOf 900 (pings o2)] c2
      (c4, o4) = feedAt (atMs 20) [ackOf 901 (pings o3)] c3
      (c4', o4') = feedAt (atMs 25) [Probe 7] c4
      (c5, o5) = feedAt (atMs 30) [ackOf 902 (pings o1)] c4'
      -- the second request answered by its own PING (Fable's review of
      -- the fixes, G3)
      (c6, o6) = feedAt (atMs 31) [ackOf 903 (pings o4')] c5
      acked outs = [ n | ProbeAcked n <- outs ]
  in conjoin
       [ counterexample "each Probe a PING" (length (pings o1) === 1 .&&. length (pings o2) === 1)
       , counterexample "8 acknowledged" (acked o3 === [8])
       , counterexample "7's PING again, at its loss" (not (null (pings o3)))
       , counterexample "7 acknowledged by the PING sent again" (acked o4 === [7])
       , counterexample "the first acknowledged late: nothing more" (acked o5 === [] .&&. connState c5 === Confirmed)
       , counterexample "the second request answered by its PING" (acked o6 === [7] .&&. connState c6 === Confirmed) ]

-- | A client's Probe before it has Handshake keys: the PING in an
-- Initial packet. Its first Handshake packet discards the Initial keys,
-- and the PING is owed again: it goes at the Handshake level.
probeDiscarded :: Property
probeDiscarded =
  let (c1, o1) = feed [Probe 3] clientHello
      (_, o2) = feed [Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3), TlsSend HandshakeSpace "fin"]] c1
      framesAt key ty outs = [ fs | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps, outKey p == key
                                  , Right fs <- [decodeFrames ty (outPayload p)] ]
  in conjoin
       [ counterexample "the PING in an Initial" (any (Ping `elem`) (framesAt (KeyId 2) Initial o1))
       , counterexample "again in a Handshake packet" (any (Ping `elem`) (framesAt (KeyId 4) Handshake o2)) ]

-- | 'serving''s packets acknowledged, then "abc" in one packet; at the
-- PTO the first probe takes its records and the second, with no packet
-- left that was sent before the probes, is a PING: not a third copy of
-- "abc" taken from the first probe's packet (the interop runs of 4b-ii:
-- our client's two probes each carried the ClientHello).
probeOnce :: Property
probeOnce =
  let (c0, o0) = servingWith id
      (c1, _) = feed [ackOf 2 [ n | (n, _, _) <- oneRttSent o0 ]] c0
      (c2, _) = feed [StreamSend (StreamId 0) ["abc"] False] c1
      (_, o3) = feedAt (atMs 1500) [Timeout] c2
      probes = [ fs | (_, _, fs) <- oneRttSent o3 ]
  in counterexample (show probes) $ conjoin
       [ length probes === 2
       , framesOf 0 o3 === [(0, "abc")]
       , counterexample "the second a PING" (map (Ping `elem`) probes === [False, True]) ]

-- | "abc" in a packet at 't0'; at 1.5 s new octets on stream 4 in the
-- step the PTO fires: the first probe carries them, not "abc" (RFC 9002
-- Section 6.2.4: "An endpoint SHOULD include new data in packets that
-- are sent on PTO expiration"); the second, with nothing new left,
-- takes "abc".
probeNew :: Property
probeNew =
  let (c0, o0) = servingWith id
      (c1, _) = feed [ackOf 2 [ n | (n, _, _) <- oneRttSent o0 ]] c0
      (c2, _) = feed [StreamSend (StreamId 0) ["abc"] False] c1
      (_, o3) = feedAt (atMs 1500) [StreamSend (StreamId 4) ["new"] False] c2
      probes = [ [ (sid, d) | Stream sid _ d _ <- fs ] | (_, _, fs) <- oneRttSent o3 ]
  in counterexample (show probes) $ probes === [[(4, "new")], [(0, "abc")]]

-- | No early resend: a client's duplicate of the server's Initial
-- CRYPTO; a client's duplicate of its Handshake CRYPTO, to a server; a server's Initial with an empty CRYPTO frame; CRYPTO past a
-- gap, out of order, which does not use up the once: a duplicate after
-- it draws the resend.
earlyResendNot :: Property
earlyResendNot =
  let cryptoIn key outs = [ off | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps, outKey p == key
                                , Right fs <- [decodeFrames (if key == KeyId 2 then Initial else Handshake) (outPayload p)]
                                , Crypto off _ <- fs ]
      fromServer pn fs = PacketOpened path (Opening InitialSpace pn Current 0xc0 ours 0) (encodeFrames fs)
      (k1, _) = feed [fromServer 0 [Crypto 0 "sh"]] clientHello
      (_, kDup) = feedAt (atMs 50) [fromServer 1 [Crypto 0 "sh"]] k1
      keys = Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)]
      s0 = fst (feed [DatagramArrived path 1200, opened InitialSpace 0 [Crypto 0 "hello"], keys] server)
      (s1, _) = feed [Tls [TlsSend InitialSpace "sh", TlsSend HandshakeSpace "hs"]] s0
      (_, sEmpty) = feedAt (atMs 50) [DatagramArrived path 1200, opened InitialSpace 1 [Crypto 0 ""]] s1
      -- the ClientHello in two pieces, the second first: past a gap
      g0 = fst (feed [ DatagramArrived path 1200, opened InitialSpace 0 [Crypto 3 "lo"] ] server)
      (g1, gGap) = feed [DatagramArrived path 1200, opened InitialSpace 1 [Crypto 0 "hel"], keys] g0
      (g2, _) = feed [Tls [TlsSend InitialSpace "sh", TlsSend HandshakeSpace "hs"]] g1
      (_, gDup) = feedAt (atMs 50) [DatagramArrived path 1200, opened InitialSpace 2 [Crypto 0 "hello"]] g2
      -- the server's Initial in flight, the level still open (no
      -- Handshake keys yet): CRYPTO past a gap draws nothing early
      -- (Fable's review of the fixes, G1)
      i0 = fst (feed [DatagramArrived path 1200, opened InitialSpace 0 [Crypto 0 "hello"]] server)
      (i1, _) = feed [Tls [TlsSend InitialSpace "sh"]] i0
      (_, iGap) = feedAt (atMs 50) [DatagramArrived path 1200, opened InitialSpace 1 [Crypto 10 "x"]] i1
      (h1, hNew) = feedAt (atMs 40) [DatagramArrived path 1200, opened HandshakeSpace 0 [Crypto 0 "fi"], Tls []] s1
      (_, hDup) = feedAt (atMs 50) [DatagramArrived path 1200, opened HandshakeSpace 1 [Crypto 0 "fi"]] h1
  in conjoin
       [ counterexample "a client: nothing early" (cryptoIn (KeyId 2) kDup === [])
       , counterexample "an empty CRYPTO frame: nothing early" (cryptoIn (KeyId 2) sEmpty ++ cryptoIn (KeyId 4) sEmpty === [])
       , counterexample "the ClientHello whole" ([ d | TlsProvide InitialSpace d <- gGap ] === ["hello"])
       , counterexample "past a gap, no duplicate: the once kept" (cryptoIn (KeyId 2) gDup === [0])
       , counterexample "past a gap with the flight in flight: nothing early" (cryptoIn (KeyId 2) iGap === [])
       , counterexample "a Handshake duplicate: nothing early"
           ([ d | TlsProvide HandshakeSpace d <- hNew ] === ["fi"] .&&. cryptoIn (KeyId 4) hDup === []) ]

-- | Probe 7 at 't0' and at 5 ms: two PINGs carrying 7. The second's ACK
-- at 6 ms answers 7 and declares the first lost (by time, 9/8 of the
-- 1 ms sample): no PING again for an answered number.
probeAnswered :: Property
probeAnswered =
  let pings outs = [ n | (n, _, fs) <- oneRttSent outs, Ping `elem` fs ]
      (c1, o1) = feed [Probe 7] (serving id)
      (c2, o2) = feedAt (atMs 5) [Probe 7] c1
      (c3, o3) = feedAt (atMs 6) [ackOf 900 (pings o2)] c2
      -- the first acknowledged, then the second, newly: answered once
      (d1, _) = feedAt (atMs 6) [ackOf 900 (pings o1)] c2
      (_, o4) = feedAt (atMs 7) [ackOf 901 (pings o2)] d1
  in conjoin
       [ counterexample "answered at the first, not the second" ([ n | ProbeAcked n <- o4 ] === [])
       , counterexample "two PINGs" (length (pings o1 ++ pings o2) === 2)
       , counterexample "the first lost" (all (`elem` map S.sentNumber (S.lostPackets (connSpace ApplicationSpace c3))) (pings o1))
       , counterexample "7 answered" ([ n | ProbeAcked n <- o3 ] === [7])
       , counterexample "no PING again" (pings o3 === []) ]

-- | A client's Probe in an Initial, then a Retry: the Initial space's
-- packets are forgotten (RFC 9002 Section 6.3), and the PING is owed
-- again: it goes with the ClientHello under the new Initial keys.
probeRetry :: Property
probeRetry =
  let pingIn key outs = or [ Ping `elem` fs | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps, outKey p == key
                                          , Right fs <- [decodeFrames Initial (outPayload p)] ]
      (c1, o1) = feed [Probe 3] clientHello
      (_, o2) = feed [RetryReceived retryId (B.pack [9]), Tls [TlsKeys InitialSpace Read (KeyId 7), TlsKeys InitialSpace Write (KeyId 8)]] c1
  in conjoin [ counterexample "the PING in an Initial" (pingIn (KeyId 2) o1)
             , counterexample "again after the Retry" (pingIn (KeyId 8) o2) ]

-- | The server's Initial flight alone, acknowledged: a duplicate then
-- finds nothing in flight, and the once is kept (Fable's review of
-- 4b-ii, C2); Handshake CRYPTO sent after it goes again at the next
-- duplicate.
earlyResendKept :: Property
earlyResendKept =
  let hsIn outs = [ off | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps, outKey p == KeyId 4
                        , Right fs <- [decodeFrames Handshake (outPayload p)], Crypto off _ <- fs ]
      initials outs = [ outNumber p | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps, outKey p == KeyId 2 ]
      s0 = fst (feed [ DatagramArrived path 1200, opened InitialSpace 0 [Crypto 0 "hello"]
                     , Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)] ] server)
      (s1, o1) = feed [Tls [TlsSend InitialSpace "sh"]] s0
      (s2, _) = feedAt (atMs 10) [DatagramArrived path 1200, opened InitialSpace 1 [ackFrameOf (initials o1)]] s1
      (s3, _) = feedAt (atMs 20) [DatagramArrived path 1200, opened InitialSpace 2 [Crypto 0 "hello"]] s2
      (s4, o4) = feedAt (atMs 30) [Tls [TlsSend HandshakeSpace "hs"]] s3
      (_, o5) = feedAt (atMs 40) [DatagramArrived path 1200, opened InitialSpace 3 [Crypto 0 "hello"]] s4
  in conjoin
       [ counterexample "the Initial flight" (not (null (initials o1)))
       , counterexample "the Handshake CRYPTO sent" (hsIn o4 === [0])
       , counterexample "at the second duplicate, again" (hsIn o5 === [0]) ]

------------------------------------------------------------------------
-- Step 4, part 4c-i: the congestion window

-- | A connection with the window given, everything it sent at the
-- handshake acknowledged, then 10,000 octets on stream 0.
filled :: Int -> (Conn, [Output])
filled w =
  let (c0, o0) = servingWindow w id
      (c1, _) = feed [ackOf 2 [ n | (n, _, _) <- oneRttSent o0 ]] c0
  in feed [StreamSend (StreamId 0) [octets 10000] False] c1

windowWhole :: Property
windowWhole =
  let datagrams outs = length (dataPacketsOf outs)
      (c2, o2) = filled 2400
      (_, o1) = filled 2399
      (c0, o0) = servingWith id
      (c1, _) = feed [ackOf 2 [ n | (n, _, _) <- oneRttSent o0 ]] c0
      (_, oDef) = feed [StreamSend (StreamId 0) [octets 20000] False] c1
  in conjoin
       [ counterexample "2,400: two" (datagrams o2 === 2)
       , counterexample "2,399: one (the equality admitted, no more)" (datagrams o1 === 1)
       , counterexample "the default 12,000: ten" (datagrams oDef === 10)
       , counterexample "stopped at the window" (connSendStop c2 === Window)
       , counterexample "drained once nothing is owed" (connSendStop c1 === Drained) ]

windowHold :: Property
windowHold =
  let (c2, _) = filled 2400
      pings = [ oneRtt n [Ping] | n <- [3 .. 42] ]
      (c3, o3) = feed pings c2
      sent3 = oneRttSent o3
      (_, o4) = feedAt (atMs 1500) [Timeout] c3
  in conjoin
       [ counterexample "ACKs went" (not (null [ () | (_, _, fs) <- sent3, Ack {} <- fs ]))
       , counterexample ("nothing ack-eliciting, no PING after 19: " ++ show [ fs | (_, _, fs) <- sent3 ])
           (all (\(_, _, fs) -> not (any S.isAckEliciting fs)) sent3)
       , counterexample "a probe past the window, with the oldest packet's octets" (not (null (framesOf 0 o4))) ]

-- | Two datagrams fill the window, nothing more owed; 40 PINGs are
-- answered by ACKs alone. The two acknowledged, the next ACK, long past
-- the nineteenth alone, takes the PING; the one after it is alone again.
pingAfterHold :: Property
pingAfterHold =
  let (c0, o0) = servingWindow 2400 id
      (c1, _) = feed [ackOf 2 [ n | (n, _, _) <- oneRttSent o0 ]] c0
      (c2, o2) = feed [StreamSend (StreamId 0) [octets 2300] False] c1
      (c3, o3) = feed [ oneRtt n [Ping] | n <- [3 .. 42] ] c2
      (c4, o4) = feed [ackOf 43 (dataPacketsOf o2)] c3
      (c5, o5) = feed [oneRtt 44 [Ping], oneRtt 45 [Ping]] c4
      (_, o6) = feed [oneRtt 46 [Ping], oneRtt 47 [Ping]] c5
      framesIn outs = [ [ f | f <- fs, isPingOrAck f ] | (_, _, fs) <- oneRttSent outs ]
      isPingOrAck f = case f of
        Ping -> True
        Ack {} -> True
        _ -> False
      kinds = map (map (\f -> if f == Ping then "PING" else "ACK" :: String)) . framesIn
  in conjoin
       [ counterexample "two datagrams, and no room in the window for another" (length (dataPacketsOf o2) === 2 .&&. S.bytesInFlight (connSpace ApplicationSpace c2) + 1200 > CC.ccWindow (R.congestion (connRecovery c2)))
       , counterexample "under the hold, 19 ACKs or more, none with a PING" (length (kinds o3) >= 19 .&&. all (== ["ACK"]) (kinds o3))
       , counterexample "the hold's end owes nothing itself" (kinds o4 === [])
       , counterexample "then the PING with the next ACK" (map sort (kinds o5) === [["ACK", "PING"]])
       , counterexample "and the count begins again" (kinds o6 === [["ACK"]]) ]

-- | A client whose window is one datagram: its padded ClientHello fills
-- it, and the ACK of the server's Initial, padded too, goes all the same.
ackInitialPast :: Property
ackInitialPast =
  let st = defaultConnSettings { csInitialWindow = Just 1200 }
      cl = fst (feed [Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]]
                     (either error fst (newClient st t0 (ClientStart path original clientScid "localhost" False B.empty))))
      (c1, _) = feed [Tls [TlsSend InitialSpace hello]] cl
      (c2, o2) = feed [PacketOpened path (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Ping])] c1
      acks = [ fs | Transmit _ ds <- o2, OutDatagram ps <- ds, p <- ps, outKey p == KeyId 2
                  , Right fs <- [decodeFrames Initial (outPayload p)], not (null [ () | Ack {} <- fs ]) ]
  in conjoin
       [ counterexample "the ACK went" (not (null acks))
       , counterexample "padded and in flight: past the window" (S.bytesInFlight (connSpace InitialSpace c2) > 1200) ]

-- | A stream window of 4,000 and a congestion window filled: the peer's
-- 4,000 octets consumed raise the limit to 8,000, but the window holds
-- the MAX_STREAM_DATA; one octet past 4,000 is FLOW_CONTROL_ERROR.
advertisedHeld :: Property
advertisedHeld =
  let st = defaultConnSettings { csInitialWindow = Just 2400
                               , csParameters = (csParameters defaultConnSettings) { tpInitialMaxStreamDataBidiRemote = 4000 } }
      (c0, o0) = servingSettings st id
      (c1, _) = feed [ackOf 2 [ n | (n, _, _) <- oneRttSent o0 ]] c0
      (c2, _) = feed [StreamSend (StreamId 4) [octets 10000] False] c1
      (c3, o3) = feed [oneRtt 3 [Stream 8 0 (octets 4000) False], StreamConsumed (StreamId 8) 4000] c2
      (_, o4) = feed [oneRtt 4 [Stream 8 4000 "x" False]] c3
      (_, o5) = feed [oneRtt 4 [ResetStream 8 0 4001]] c3
  in conjoin
       [ counterexample "the raise held" (null [ () | MaxStreamData 8 _ <- sentFrames o3 ])
       , counterexample "past the limit sent" (fmap fst (closeOf o4) === Just flowControlError)
       , counterexample "a final size past it" (fmap fst (closeOf o5) === Just flowControlError) ]

lateNoGrowth :: Property
lateNoGrowth =
  let (c1, o1) = feed [StreamSend (StreamId 0) [octets 3000] False] (serving id)
      ((c2, _), _) = loseAll [] [] c1
      w0 = CC.ccWindow (R.congestion (connRecovery c1))
      w2 = CC.ccWindow (R.congestion (connRecovery c2))
      (c3, _) = feedAt (atMs 1020) [ackOf 901 (packetsOf 0 o1)] c2
      w3 = CC.ccWindow (R.congestion (connRecovery c3))
  in conjoin [ counterexample "halved" (w2 === w0 `div` 2), counterexample "the late ACK grows nothing" (w3 === w2) ]

-- | A window below a datagram: at the handshake's end HANDSHAKE_DONE is
-- held; a filled window holds a Probe's PING, which goes once an ACK
-- makes room.
heldContent :: Property
heldContent =
  let (_, o0) = servingWindow 1000 id
      dones outs = [ () | HandshakeDone <- sentFrames outs ]
      (c2, o2) = filled 2400
      (c3, o3) = feed [Probe 7] c2
      (_, o4) = feed [ackOf 3 (dataPacketsOf o2)] c3
      pings outs = [ () | Ping <- sentFrames outs ]
  in conjoin
       [ counterexample "HANDSHAKE_DONE held" (null (dones o0))
       , counterexample "the PING held" (null (pings o3))
       , counterexample "the PING once the window has room" (not (null (pings o4))) ]

-- | A window below a datagram holds the server's Handshake CRYPTO, while
-- the ACK of the client's Handshake packet goes; and a connection near
-- its confidentiality limit, its key phase unacknowledged, sends its
-- ACKs under the window's hold without the PING it would add (part 6).
heldCryptoPing :: Property
heldCryptoPing =
  let st0 = defaultConnSettings { csInitialWindow = Just 1000 }
      hs = fst (feed [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
                     , Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)] ]
                     (fst (newConn st0 t0 newConnInfo)))
      (_, oHs) = feed [opened HandshakeSpace 0 [Ping], Tls [TlsSend HandshakeSpace (octets 500)]] hs
      hsFrames = [ f | Transmit _ ds <- oHs, OutDatagram ps <- ds, p <- ps, outKey p == KeyId 4
                     , Right fs <- [decodeFrames Handshake (outPayload p)], f <- fs ]
      -- the limit 16: from 12 sealed, an ACK would carry a PING
      st = defaultConnSettings { csInitialWindow = Just 2400, csConfidentialityLimit = 16 }
      (c0, _) = servingSettings st id
      (c1, _) = feed [StreamSend (StreamId 0) [octets 10000] False] c0
      sealed c = sealedInPhase (connKeys c)
      go c n outs
        | sealed c >= 13 || n > 200 = (c, outs)
        | otherwise = let (c', o) = feed [oneRtt n [Ping]] c in go c' (n + 1) (outs ++ [ (sealed c, o) | sealed c >= 12 ])
      (cEnd, late) = go c1 3 []
  in conjoin
       [ counterexample "the ACK went" (not (null [ () | Ack {} <- hsFrames ]))
       , counterexample "no CRYPTO" (null [ () | Crypto {} <- hsFrames ])
       , counterexample "past three quarters, still open" (sealed cEnd >= 13 .&&. connState cEnd === Confirmed)
       , counterexample "ACKs went past three quarters" (not (null [ () | (_, o) <- late, Ack {} <- sentFrames o ]))
       , counterexample "none with a PING" (null [ () | (_, o) <- late, Ping <- sentFrames o ]) ]

-- | A validated server's Initial and Handshake flight of 6,000 octets
-- with a window of 3,600: three datagrams, the Initial packet's bytes
-- counted with the Handshake packets' (a window over one space alone
-- would let all of them go).
windowAcrossSpaces :: Property
windowAcrossSpaces =
  let st = defaultConnSettings { csInitialWindow = Just 3600 }
      s0 = fst (feed [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
                     , DatagramArrived path 1200, opened InitialSpace 0 [Crypto 0 "hello"] ]
                     (fst (newConn st t0 (NewConn path (ours, token) original Nothing clientScid True False B.empty))))
      (c1, o1) = feed [Tls [ TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)
                           , TlsSend InitialSpace "sh", TlsSend HandshakeSpace (octets 6000) ]] s0
      datagrams = [ d | Transmit _ ds <- o1, d <- ds ]
  in conjoin
       [ counterexample "three datagrams" (length datagrams === 3)
       , counterexample "the Initial counted" (S.bytesInFlight (connSpace InitialSpace c1) > 0)
       , counterexample "held at the window" (connSendStop c1 === Window) ]

-- | A server not yet validated with 10,000 octets owed stops at the
-- allowance.
stopAllowance :: Property
stopAllowance =
  let (c1, _) = feed [StreamSend (StreamId 0) [octets 10000] False] (servingUnvalidated id)
  in connSendStop c1 === Allowance

------------------------------------------------------------------------
-- Step 4, part 4c-ii: the pacer and the burst limit

-- | 'serving' with a window of 1,000,000 and no RTT sample (an ACK at
-- 't0' would give a 0 ns one and turn pacing off): paced from the
-- initial 333 ms, a bucket of 12,000 (the initial window, more than 2 ms
-- at the rate), refilled at 1.25 x 1,000,000 / 333 ms.
pacedServer :: (Conn, [Output])
pacedServer = servingWindow 1000000 id

deadlinesOf :: [Output] -> [Time]
deadlinesOf outs = [ t | Deadline t <- outs ]

pacerHolds :: Property
pacerHolds =
  let (c1, _) = pacedServer
      (c2, o2) = feed [StreamSend (StreamId 0) [octets 100000] False] c1
      readyAt = R.pacerReadyAt t0 (R.pacerCapacity (connRecovery c2)) (connRecovery c2)
      (c3, o3) = feedAt readyAt [Timeout] c2
  in conjoin
       -- the handshake's datagram spent some of the bucket's 12,000
       [ counterexample "a burst: the bucket's 12,000, less the handshake's datagram" (length (dataPacketsOf o2) === 9)
       , counterexample "held by the pacer" (connSendStop c2 === Pacer)
       , counterexample ("the Deadline when the bucket refills: " ++ show (readyAt, deadlinesOf o2))
           (take 1 (reverse (deadlinesOf o2)) === [readyAt] .&&. readyAt > addDuration t0 (milliseconds 1))
       , counterexample "the next burst then" (length (dataPacketsOf o3) >= 9 .&&. connSendStop c3 === Pacer) ]

-- | Under the settings given; with pacing on, the 0 ns sample of the
-- handshake's ACK at 't0' turns it off.
burstLimit :: ConnSettings -> Property
burstLimit st =
  let (c0, o0) = servingSettings st id
      (c1, _) = feed [ackOf 2 [ n | (n, _, _) <- oneRttSent o0 ]] c0
      (c2, o2) = feed [StreamSend (StreamId 0) [octets 60000] False] c1
      -- held by the window at ten; their ACK takes it to 24,000
      (c3, o3) = feed [ackOf 3 (dataPacketsOf o2)] c2
      (c4, o4) = feedAt (addDuration t0 (milliseconds 1)) [Timeout] c3
  in conjoin
       [ counterexample "ten, at the window" (length (dataPacketsOf o2) === 10 .&&. connSendStop c2 === Window)
       , counterexample "the window grown" (CC.ccWindow (R.congestion (connRecovery c3)) === 24000)
       , counterexample "ten again, at the burst limit" (length (dataPacketsOf o3) === 10 .&&. connSendStop c3 === Burst)
       , counterexample "the Deadline 1 ms on" (take 1 (reverse (deadlinesOf o3)) === [addDuration t0 (milliseconds 1)])
       , counterexample "the rest of the window then" (length (dataPacketsOf o4) === 10 .&&. connSendStop c4 === Window) ]

pacerNotHeld :: Property
pacerNotHeld =
  let (c1, _) = pacedServer
      (c2, _) = feed [StreamSend (StreamId 0) [octets 100000] False] c1
      (_, oAck) = feed [oneRtt 3 [Ping], oneRtt 4 [Ping]] c2
      (_, oProbe) = feedAt (atMs 1500) [Timeout] c2
      (_, o0) = pacedServer
      (cx, ox) = feed [StreamSend (StreamId 0) ["x"] False] c1
      (cIdle, oIdle) = feed [ackOf 3 [ n | (n, _, _) <- oneRttSent (o0 ++ ox) ]] cx
  in conjoin
       [ counterexample "an ACK went" (not (null [ () | (_, _, fs) <- oneRttSent oAck, Ack {} <- fs ]))
       , counterexample "a probe went" (any (\(_, _, fs) -> any S.isAckEliciting fs) (oneRttSent oProbe))
       , counterexample ("nothing owed: drained, no pacer's Deadline: " ++ show (connSendStop cIdle, deadlinesOf oIdle))
           (connSendStop cIdle === Drained .&&. all (> addDuration t0 (milliseconds 1)) (deadlinesOf oIdle)) ]

pacerGrows :: Property
pacerGrows =
  let (c1, o0) = pacedServer
      (c2, o2) = feed [StreamSend (StreamId 0) [octets 100000] False] c1
      w2 = CC.ccWindow (R.congestion (connRecovery c2))
      acked = [ n | (n, _, _) <- oneRttSent (o0 ++ o2) ]
      (c3, _) = feed [ackOf 3 acked] c2
      sizes = sum [ S.sentSize p | p <- S.sentUpTo maxBound (connSpace ApplicationSpace c2) ]
  in counterexample "slow start, a bucket acknowledged with a bucket of a million in flight, paced: not limited"
       (CC.ccWindow (R.congestion (connRecovery c3)) === w2 + sizes)

advertisedPaced :: Property
advertisedPaced =
  let st = defaultConnSettings { csInitialWindow = Just 1000000
                               , csParameters = (csParameters defaultConnSettings) { tpInitialMaxStreamDataBidiRemote = 4000 } }
      (c1, _) = servingSettings st id
      (c2, _) = feed [StreamSend (StreamId 4) [octets 100000] False] c1
      (c3, o3) = feed [oneRtt 3 [Stream 8 0 (octets 4000) False], StreamConsumed (StreamId 8) 4000] c2
      (_, o4) = feed [oneRtt 4 [Stream 8 4000 "x" False]] c3
  in conjoin
       [ counterexample "held by the pacer" (connSendStop c2 === Pacer)
       , counterexample "the raise held" (null [ () | MaxStreamData 8 _ <- sentFrames o3 ])
       , counterexample "past the limit sent" (fmap fst (closeOf o4) === Just flowControlError) ]

-- | A paced server: ACK-only datagrams spend no tokens (RFC 9002
-- Section 7.7: "packets containing only ACK frames SHOULD therefore not
-- be paced"); nor does a probe (decided), its bucket full after it.
pacerNotSpent :: Property
pacerNotSpent =
  let (c1, _) = pacedServer
      tokens c = R.pacerTokens (connRecovery c)
      (c2, o2) = feed [ oneRtt n [Ping] | n <- [3 .. 102] ] c1
      ackOnly = [ () | (_, _, fs) <- oneRttSent o2, not (any S.isAckEliciting fs) ]
      elicitingOctets outs = sum [ datagramSize d | Transmit _ ds <- outs, d@(OutDatagram ps) <- ds
                                                  , any (\p -> either (const False) (any S.isAckEliciting) (decodeFrames OneRtt (outPayload p))) ps ]
      (cx, _) = feed [StreamSend (StreamId 0) ["x"] False] c1
      (cp, op) = feedAt (atMs 1500) [Timeout] cx
  in conjoin
       [ counterexample "ACKs alone went" (length ackOnly >= 40)
       -- the PING after every 19 makes one ack-eliciting: only those spend
       , counterexample "their tokens unspent" (tokens c2 === tokens c1 - elicitingOctets o2)
       , counterexample "a probe went" (any (\(_, _, fs) -> any S.isAckEliciting fs) (oneRttSent op))
       , counterexample "the bucket full after it" (tokens cp === R.pacerCapacity (connRecovery cp)) ]

-- | A window of 20,000 and a bucket of 12,000: after the burst about
-- 9,000 of window are left, and the pacer waits for those, not the
-- bucket's whole 12,000.
pacerRoomWait :: Property
pacerRoomWait =
  let (c1, _) = servingWindow 20000 id
      -- at 25 ms, so the owed ACK goes in this step and its timer is not
      -- the earliest
      now = atMs 25
      (c2, o2) = feedAt now [StreamSend (StreamId 0) [octets 100000] False] c1
      r = connRecovery c2
      room = CC.ccWindow (R.congestion r) - sum [ S.bytesInFlight (connSpace l c2) | l <- [InitialSpace, HandshakeSpace, ApplicationSpace] ]
      want = R.pacerReadyAt now room r
      whole = R.pacerReadyAt now (R.pacerCapacity r) r
  in conjoin
       [ counterexample "held by the pacer, the window's room under the bucket" (connSendStop c2 === Pacer .&&. room < R.pacerCapacity r .&&. room >= 1200)
       , counterexample ("the Deadline for the room: " ++ show (want, whole, deadlinesOf o2))
           (take 1 (reverse (deadlinesOf o2)) === [want] .&&. want < whole) ]

------------------------------------------------------------------------
-- Step 4, part 4c-iii: the count backstop

-- | A connection without window or pacer (a 64 MiB window, pacing off)
-- whose count backstop is the cap given.
capped :: Int -> ConnSettings
capped n = defaultConnSettings { csInitialWindow = Just (64 * 1048576), csPacing = False, csRecordCap = Just n }

inFlightPackets :: Conn -> Int
inFlightPackets c = sum [ S.packetsInFlight (connSpace l c) | l <- [InitialSpace, HandshakeSpace, ApplicationSpace] ]

backstopHolds :: Property
backstopHolds =
  let (c0, o0) = servingSettings (capped 5) id
      (c1, o1) = feed [StreamSend (StreamId 0) [octets 100000] False] c0
      (c2, o2) = feed [ oneRtt n [Ping] | n <- [3 .. 52] ] c1
      sent2 = oneRttSent o2
      (_, oProbe) = feedAt (atMs 1500) [Timeout] c1
      (c3, o3) = feed [ackOf 60 [ n | (n, _, _) <- oneRttSent (o0 ++ o1 ++ o2) ]] c2
  in conjoin
       [ counterexample "five in flight, held by the backstop" (inFlightPackets c1 === 5 .&&. connSendStop c1 === Records)
       , counterexample "data packets up to the cap" (length (dataPacketsOf o1) === 5 - length (oneRttSent o0))
       , counterexample "ACKs went" (not (null [ () | (_, _, fs) <- sent2, Ack {} <- fs ]))
       , counterexample "nothing ack-eliciting, no PING after 19" (all (\(_, _, fs) -> not (any S.isAckEliciting fs)) sent2)
       , counterexample "a probe past it" (any (\(_, _, fs) -> any S.isAckEliciting fs) (oneRttSent oProbe))
       , counterexample "acknowledged: up to the cap again" (not (null (dataPacketsOf o3)) .&&. connSendStop c3 === Records)
       -- Fable's review of 4c-iii, G1 and G2
       , counterexample "held by the count, application-limited: the window does not grow"
           (CC.ccWindow (R.congestion (connRecovery c3)) === CC.ccWindow (R.congestion (connRecovery c1)))
       , counterexample "no pacer's Deadline under the hold" (all (> addDuration t0 (milliseconds 1)) (deadlinesOf o1)) ]

advertisedBackstop :: Property
advertisedBackstop =
  let st = (capped 5) { csParameters = (csParameters defaultConnSettings) { tpInitialMaxStreamDataBidiRemote = 4000 } }
      (c1, _) = servingSettings st id
      (c2, _) = feed [StreamSend (StreamId 4) [octets 100000] False] c1
      (c3, o3) = feed [oneRtt 3 [Stream 8 0 (octets 4000) False], StreamConsumed (StreamId 8) 4000] c2
      (_, o4) = feed [oneRtt 4 [Stream 8 4000 "x" False]] c3
  in conjoin
       [ counterexample "held by the backstop" (connSendStop c2 === Records)
       , counterexample "the raise held" (null [ () | MaxStreamData 8 _ <- sentFrames o3 ])
       , counterexample "past the limit sent" (fmap fst (closeOf o4) === Just flowControlError) ]

-- | A validated server under a cap of three, its Initial and Handshake
-- flight of 6,000 octets: the first datagram's two packets and the
-- second's one, then held (a count of the application space alone would
-- let all of it go).
backstopAcrossSpaces :: Property
backstopAcrossSpaces =
  let s0 = fst (feed [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
                     , DatagramArrived path 1200, opened InitialSpace 0 [Crypto 0 "hello"] ]
                     (fst (newConn (capped 3) t0 (NewConn path (ours, token) original Nothing clientScid True False B.empty))))
      (c1, o1) = feed [Tls [ TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)
                           , TlsSend InitialSpace "sh", TlsSend HandshakeSpace (octets 6000) ]] s0
  in conjoin
       [ counterexample "two datagrams" (length [ d | Transmit _ ds <- o1, d <- ds ] === 2)
       , counterexample "three packets in flight, held" (inFlightPackets c1 === 3 .&&. connSendStop c1 === Records) ]

-- | A window of 2,400 and a cap of two: the handshake's packet and one
-- datagram of data fill both; the stop is the window's, judged first.
backstopAfterWindow :: Property
backstopAfterWindow =
  let st = defaultConnSettings { csInitialWindow = Just 2400, csPacing = False, csRecordCap = Just 2 }
      (c0, _) = servingSettings st id
      (c1, _) = feed [StreamSend (StreamId 0) [octets 10000] False] c0
  in inFlightPackets c1 === 2 .&&. connSendStop c1 === Window
