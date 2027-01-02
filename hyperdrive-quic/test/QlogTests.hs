{-# LANGUAGE OverloadedStrings #-}
-- | The log in qlog (step 6, part 6f): what each kind of event says, to
-- the octet, and that nothing a peer can send makes one that the draft
-- does not have. That the events are those of the steps is checked beside
-- the shells, in hyperdrive-quic-shell ("QlogFeed").
module QlogTests (qlogTests) where

import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Unsafe as B
import Foreign.Marshal.Utils (fillBytes)
import Data.Bits (testBit)
import Data.List (isInfixOf, isPrefixOf)
import Data.Word (Word64, Word8)
import Answered
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types hiding (StopSending)
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame (Frame(..), encodeFrames)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..), writeGeneration)
import qualified Hyperdrive.QUIC.Packet as P
import Hyperdrive.QUIC.Qlog
import Hyperdrive.QUIC.Space (SentPacket(..), SpaceKind(..), isMtuProbe, lostPackets, sentUpTo, spaceIn)
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import QlogCheck
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

qlogTests :: TestTree
qlogTests = testGroup "qlog (step 6, part 6f)"
  [ testProperty "the header's record" (once headerRecord)
  , testProperty "the first step: the version, the addresses and our parameters, no reset token" (once firstStep)
  , testProperty "the peer's parameters once, without its reset token and preferred address" (once peersParameters)
  , testProperty "every kind of frame, to the octet" (once everyFrame)
  , testProperty "a packet at each level, received and sent" (once headers)
  , testProperty "any frames a peer can send: events as the draft has them, with a bound on their length" (withMaxSuccess 2000 anyFrames)
  , testProperty "at most 64 frames and 64 ranges, and how many were left out" (once bounds)
  , testProperty "a reason phrase of any octets: as it was, or in hex" (withMaxSuccess 2000 reasons)
  , testProperty "integers past 2^53 - 1 as strings" (once bigIntegers)
  , testProperty "every error code: its name" (once errorCodes)
  , testProperty "every way to close" (once closes)
  , testProperty "a packet forgotten, one of 1000 not in flight, is not one lost" (once forgotten)
  , testProperty "a loss that the timer declares: in a step that closes, or of a datagram refused, too" (once lostByTimer)
  , testProperty "losses by an ACK: neither those it covers nor those that are not lost yet" (once lostByAck)
  , testProperty "a probe of the path MTU, sent and lost, and what a PTO sends" (once probesMarked)
  , testProperty "after the connection's end, what is dropped and nothing else" (once afterTheEnd)
  , testProperty "every reason to drop a packet" (once drops)
  , testProperty "nothing that a frame carries: no token, no reset token, no stream's or CRYPTO's octets" (once nothingSecret)
  , testProperty "addresses: IPv4, IPv4 in IPv6, IPv6" (once addresses)
  , testProperty "a path: named, used and given up" (once paths)
  , testProperty "key updates: whose they were" (once keyUpdates)
  , testProperty "metrics as they change, and all again after a gap" (once metrics)
  , testProperty "after a gap: what was said once, and in it, is said again" (once saidAfterGap)
  , testProperty "after a gap, a close's reason is not read from the receive buffer" (once reasonKept)
  , testProperty "times in milliseconds from the start, never before it" (once times)
  , testProperty "a datagram the socket refused, and a warning" (once warnings)
  ]

------------------------------------------------------------------------
-- A connection to log

t0 :: Time
t0 = Time 1000000000

at' :: Word64 -> Time
at' us = addDuration t0 (Duration (us * 1000))

cid :: Word8 -> ConnectionId
cid n = ConnectionId (B.replicate 8 n)

path, elsewhere :: PathInfo
path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0xc0000207) 50000)
elsewhere = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0xc0000208) 50001)

resetToken, peersToken :: ByteString
resetToken = B.replicate 16 0x55
peersToken = B.replicate 16 0x66

begun :: PathInfo -> Conn
begun = begunWith id

begunWith :: (ConnSettings -> ConnSettings) -> PathInfo -> Conn
begunWith change p = fst (newConn (change defaultConnSettings { csHandshakeTimeout = Nothing }) t0
  (NewConn p (cid 0x11, ResetToken resetToken) (cid 0x22) Nothing (cid 0x33) True False B.empty))

-- | A confirmed server, and its log, begun and with its first step told.
server :: Conn
server = confirmed id

confirmed :: (ConnSettings -> ConnSettings) -> Conn
confirmed change = fst (feedAnswered t0
  [ Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
        , TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3) ]
  , PacketOpened path (Opening HandshakeSpace 0 Current 0xe0 (cid 0x33) 0) (encodeFrames [Ping])
  , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
        , TlsDone "hq-interop" (encodeTransportParameters peers []) ] ] (begunWith change path))

peers :: TransportParameters
peers = defaultTransportParameters { tpInitialSourceConnectionId = Just (B.replicate 8 0x33), tpAckDelayExponent = 4, tpMaxIdleTimeout = 30000 }

logOf :: Conn -> Log
logOf c = fst (stepEvents t0 (Probe 0) c [] (snd (startLog "now" t0 c)))

serverLog :: Log
serverLog = logOf server

-- | The records' text, without what frames them.
textOf :: Events -> [String]
textOf = map (drop 1) . lines . BC.unpack . eventOctets

-- | The data of each event with a name.
told :: String -> Events -> [String]
told name es = [ init (drop (length start) rest) | l <- textOf es, let rest = dropWhile (/= ',') l, let start = ",\"name\":\"" ++ name ++ "\",\"data\":", start `isPrefixOf` rest ]

-- | What is told of a step that changed nothing in the connection.
stepOf :: Input -> [Output] -> Events
stepOf i outs = snd (stepEvents t0 i server outs serverLog)

received :: [Frame] -> Events
received fs = stepOf (PacketOpened path (Opening ApplicationSpace 7 Current 0x40 (cid 0x33) 0) (encodeFrames fs)) []

-- | The frames of the one packet received.
framesIn :: Events -> String
framesIn es = case told "quic:packet_received" es of
  [d] -> let (_, rest) = B.breakSubstring "\"frames\":" (BC.pack d)
         in BC.unpack (B.drop 9 (fst (B.breakSubstring "],\"raw\":{\"payload_length\"" rest))) ++ "]"
  ds -> error (show ds)

valid :: Events -> Property
valid es = case readRecords (eventOctets es) of
  Left e -> counterexample e False
  Right vs -> concatMap checkEvent vs === [] .&&. length vs === eventCount es

------------------------------------------------------------------------

headerRecord :: Property
headerRecord = BC.unpack (fst (startLog "2027-01-01T12:00:00Z" t0 server)) ===
  "\x1e{\"file_schema\":\"urn:ietf:params:qlog:file:sequential\",\"serialization_format\":\"application/qlog+json-seq\",\"trace\":{\"common_fields\":{\"group_id\":\"2222222222222222\",\"time_format\":\"relative_to_epoch\",\"reference_time\":{\"clock_type\":\"monotonic\",\"epoch\":\"unknown\",\"wall_clock_time\":\"2027-01-01T12:00:00Z\"}},\"vantage_point\":{\"type\":\"server\"},\"event_schemas\":[\"urn:ietf:params:qlog:events:quic-16\",\"urn:ietf:params:qlog:events:loglevel\"]}}\n"

firstStep :: Property
firstStep = take 2 (textOf es) ===
    [ "{\"time\":0.000,\"name\":\"quic:version_information\",\"data\":{\"server_versions\":[{\"value\":\"00000001\",\"name\":\"v1\"}],\"chosen_version\":{\"value\":\"00000001\",\"name\":\"v1\"}}}"
    , "{\"time\":0.000,\"name\":\"quic:connection_started\",\"data\":{\"local\":{\"address_v4\":{\"ip\":\"127.0.0.1\",\"port\":4433},\"connection_ids\":[\"1111111111111111\"]},\"remote\":{\"address_v4\":{\"ip\":\"192.0.2.7\",\"port\":50000},\"connection_ids\":[\"3333333333333333\"]}}}" ]
  .&&. told "quic:parameters_set" es ===
    [ "{\"initiator\":\"local\",\"original_destination_connection_id\":\"2222222222222222\",\"initial_source_connection_id\":\"1111111111111111\",\"disable_active_migration\":"
      ++ (if tpDisableActiveMigration mine then "true" else "false") ++ concat [ ",\"" ++ k ++ "\":" ++ show v | (k, v) <- integers mine ] ++ "}" ]
  .&&. valid es
  where
    es = snd (stepEvents t0 (Tls []) c [] (snd (startLog "now" t0 c)))
    c = begun path
    mine = either (error . show) id (decodeTransportParameters Server (ourTransportParameters c))

integers :: TransportParameters -> [(String, Word64)]
integers p =
  [ ("max_idle_timeout", tpMaxIdleTimeout p), ("max_udp_payload_size", tpMaxUdpPayloadSize p), ("ack_delay_exponent", tpAckDelayExponent p)
  , ("max_ack_delay", tpMaxAckDelay p), ("active_connection_id_limit", tpActiveConnectionIdLimit p), ("initial_max_data", tpInitialMaxData p)
  , ("initial_max_stream_data_bidi_local", tpInitialMaxStreamDataBidiLocal p), ("initial_max_stream_data_bidi_remote", tpInitialMaxStreamDataBidiRemote p)
  , ("initial_max_stream_data_uni", tpInitialMaxStreamDataUni p), ("initial_max_streams_bidi", tpInitialMaxStreamsBidi p)
  , ("initial_max_streams_uni", tpInitialMaxStreamsUni p) ]

peersParameters :: Property
peersParameters = [ d | d <- told "quic:parameters_set" first, "{\"initiator\":\"remote\"" `isPrefixOf` d ] ===
    [ "{\"initiator\":\"remote\",\"initial_source_connection_id\":\"3333333333333333\",\"disable_active_migration\":false" ++ concat [ ",\"" ++ k ++ "\":" ++ show v | (k, v) <- integers peers ] ++ "}" ]
  .&&. told "quic:parameters_set" (received [Ping]) === []
  where first = snd (stepEvents t0 (Probe 0) server [] (snd (startLog "now" t0 server)))

everyFrame :: Property
everyFrame = conjoin [ counterexample (show f) (framesIn es === "[" ++ want ++ "]" .&&. valid es) | (f, want) <- cases, let es = received [f] ]
  where
    cases =
      [ (Padding 5, "{\"frame_type\":\"padding\",\"raw\":{\"length\":5}}")
      , (Ping, "{\"frame_type\":\"ping\"}")
        -- the peer's exponent is 4: 100 * 16 microseconds
      , (Ack 9 100 [(7, 9), (4, 4)] Nothing, "{\"frame_type\":\"ack\",\"ack_delay\":1.600,\"acked_ranges\":[[7,9],[4]]}")
      , (Ack 9 0 [(9, 9)] (Just (1, 2, 3)), "{\"frame_type\":\"ack\",\"ack_delay\":0.000,\"acked_ranges\":[[9]],\"ect0\":1,\"ect1\":2,\"ce\":3}")
      , (ResetStream 4 5 6, "{\"frame_type\":\"reset_stream\",\"stream_id\":4,\"error\":\"unknown\",\"error_code\":5,\"final_size\":6}")
      , (StopSending 4 5, "{\"frame_type\":\"stop_sending\",\"stream_id\":4,\"error\":\"unknown\",\"error_code\":5}")
      , (Crypto 3 "abc", "{\"frame_type\":\"crypto\",\"offset\":3,\"raw\":{\"payload_length\":3}}")
      , (NewToken "abcd", "{\"frame_type\":\"new_token\",\"token\":{\"type\":\"new_token\",\"raw\":{\"length\":4}}}")
      , (Stream 4 3 "ab" True, "{\"frame_type\":\"stream\",\"stream_id\":4,\"offset\":3,\"fin\":true,\"raw\":{\"payload_length\":2}}")
      , (Stream 4 0 "ab" False, "{\"frame_type\":\"stream\",\"stream_id\":4,\"offset\":0,\"fin\":false,\"raw\":{\"payload_length\":2}}")
      , (MaxData 9, "{\"frame_type\":\"max_data\",\"maximum\":9}")
      , (MaxStreamData 4 9, "{\"frame_type\":\"max_stream_data\",\"stream_id\":4,\"maximum\":9}")
      , (MaxStreams Bidirectional 9, "{\"frame_type\":\"max_streams\",\"stream_type\":\"bidirectional\",\"maximum\":9}")
      , (MaxStreams Unidirectional 9, "{\"frame_type\":\"max_streams\",\"stream_type\":\"unidirectional\",\"maximum\":9}")
      , (DataBlocked 9, "{\"frame_type\":\"data_blocked\",\"limit\":9}")
      , (StreamDataBlocked 4 9, "{\"frame_type\":\"stream_data_blocked\",\"stream_id\":4,\"limit\":9}")
      , (StreamsBlocked Unidirectional 9, "{\"frame_type\":\"streams_blocked\",\"stream_type\":\"unidirectional\",\"limit\":9}")
      , (NewConnectionId 3 2 "\x01\x02\x03\x04" peersToken, "{\"frame_type\":\"new_connection_id\",\"sequence_number\":3,\"retire_prior_to\":2,\"connection_id_length\":4,\"connection_id\":\"01020304\"}")
      , (RetireConnectionId 3, "{\"frame_type\":\"retire_connection_id\",\"sequence_number\":3}")
      , (PathChallenge "\x01\x02\x03\x04\x05\x06\x07\xff", "{\"frame_type\":\"path_challenge\",\"data\":\"01020304050607ff\"}")
      , (PathResponse "\x01\x02\x03\x04\x05\x06\x07\xff", "{\"frame_type\":\"path_response\",\"data\":\"01020304050607ff\"}")
      , (ConnectionClose 10 (Just 6) "no", "{\"frame_type\":\"connection_close\",\"error_space\":\"transport\",\"error\":\"protocol_violation\",\"error_code\":10,\"reason\":\"no\",\"trigger_frame_type\":\"crypto\"}")
      , (ConnectionClose 0 (Just 0) "", "{\"frame_type\":\"connection_close\",\"error_space\":\"transport\",\"error\":\"no_error\",\"error_code\":0,\"trigger_frame_type\":\"unknown\",\"trigger_frame_type_value\":0}")
      , (ConnectionClose 7 (Just 0x40) "", "{\"frame_type\":\"connection_close\",\"error_space\":\"transport\",\"error\":\"frame_encoding_error\",\"error_code\":7,\"trigger_frame_type\":\"unknown\",\"trigger_frame_type_value\":64}")
      , (ConnectionClose 256 Nothing "", "{\"frame_type\":\"connection_close\",\"error_space\":\"application\",\"error\":\"unknown\",\"error_code\":256}")
      , (HandshakeDone, "{\"frame_type\":\"handshake_done\"}") ]

headers :: Property
headers = conjoin
  [ told "quic:packet_received" (opened InitialSpace 3 0xc1) === ["{\"header\":{\"packet_type\":\"initial\",\"packet_number_length\":2,\"packet_number\":3,\"version\":{\"value\":\"00000001\",\"name\":\"v1\"},\"scid\":\"3333333333333333\"},\"frames\":[{\"frame_type\":\"ping\"}],\"raw\":{\"payload_length\":1}}"]
  , told "quic:packet_received" (opened HandshakeSpace 3 0xe0) === ["{\"header\":{\"packet_type\":\"handshake\",\"packet_number_length\":1,\"packet_number\":3,\"version\":{\"value\":\"00000001\",\"name\":\"v1\"},\"scid\":\"3333333333333333\"},\"frames\":[{\"frame_type\":\"ping\"}],\"raw\":{\"payload_length\":1}}"]
  , told "quic:packet_received" (opened ApplicationSpace 3 0x63) === ["{\"header\":{\"packet_type\":\"1RTT\",\"spin_bit\":true,\"key_phase\":0,\"packet_number_length\":4,\"packet_number\":3},\"frames\":[{\"frame_type\":\"ping\"}],\"raw\":{\"payload_length\":1}}"]
  , told "quic:packet_received" (stepOf (PacketOpenedAt t0 path (Opening ApplicationSpace 3 Current 0x40 (cid 0x33) 0) (encodeFrames [Ping])) []) ===
      ["{\"header\":{\"packet_type\":\"1RTT\",\"spin_bit\":false,\"key_phase\":0,\"packet_number_length\":1,\"packet_number\":3},\"frames\":[{\"frame_type\":\"ping\"}],\"raw\":{\"payload_length\":1},\"trigger\":\"keys_available\"}"]
  , told "quic:packet_buffered" (stepOf (PacketBuffered path t0 "abcdef") []) === ["{\"header\":{\"packet_type\":\"1RTT\"},\"raw\":{\"length\":6},\"trigger\":\"keys_unavailable\"}"]
  , told "quic:packet_received" (stepOf (RetryReceived (cid 0x44) "token") []) === ["{\"header\":{\"packet_type\":\"retry\",\"version\":{\"value\":\"00000001\",\"name\":\"v1\"},\"scid\":\"4444444444444444\"}}"]
  , told "quic:packet_received" (stepOf PeerReset []) === ["{\"header\":{\"packet_type\":\"stateless_reset\"}}"]
    -- dropped by the core: the owner tells of it
  , concat [ told n (stepOf i [Dropped DuplicatePacket]) | n <- ["quic:packet_received", "quic:packet_buffered"]
           , i <- [PacketOpened path (Opening ApplicationSpace 3 Current 0x40 (cid 0x33) 0) (encodeFrames [Ping]), PacketBuffered path t0 "abcdef", RetryReceived (cid 0x44) "token"] ] === []
  , told "quic:packet_sent" (sent [OutPacket HandshakeSpace (KeyId 4) 2 "\xe1\x00\x00\x00\x01\x08\x33\x33\x33\x33\x33\x33\x33\x33\x04\x11\x11\x11\x11\x40\x15\x00\x02" 21 (encodeFrames [Ping, Padding 3])]) ===
      ["{\"header\":{\"packet_type\":\"handshake\",\"packet_number_length\":2,\"packet_number\":2,\"version\":{\"value\":\"00000001\",\"name\":\"v1\"},\"scid\":\"11111111\",\"dcid\":\"3333333333333333\"},\"frames\":[{\"frame_type\":\"ping\"},{\"frame_type\":\"padding\",\"raw\":{\"length\":3}}],\"raw\":{\"length\":43,\"payload_length\":4}}"]
  , told "quic:packet_sent" (sent [OutPacket ApplicationSpace (KeyId 6) 9 "\x60\x33\x33\x33\x33\x33\x33\x33\x33\x09" 9 (encodeFrames [Ping])]) ===
      ["{\"header\":{\"packet_type\":\"1RTT\",\"spin_bit\":true,\"key_phase\":0,\"packet_number_length\":1,\"packet_number\":9,\"dcid\":\"3333333333333333\"},\"frames\":[{\"frame_type\":\"ping\"}],\"raw\":{\"length\":27,\"payload_length\":1}}"]
    -- an ACK of ours is read by our exponent, and not by the default or the peer's
  , counterexample "our exponent" ("\"ack_delay\":3.200," `isInfixOf` concat (told "quic:packet_sent" (let c = confirmed (\st -> st { csParameters = (csParameters st) { tpAckDelayExponent = 5 } }) in
      snd (stepEvents t0 (Probe 0) c [Transmit path [OutDatagram [OutPacket ApplicationSpace (KeyId 6) 9 "\x60\x33\x33\x33\x33\x33\x33\x33\x33\x09" 9 (encodeFrames [Ack 9 100 [(9, 9)] Nothing])]]] (logOf c)))))
  ]
  where
    opened lvl pn first = stepOf (PacketOpened path (Opening lvl pn Current first (cid 0x33) 0) (encodeFrames [Ping])) []
    sent ps = stepOf (Probe 0) [Transmit path [OutDatagram ps]]

anyFrames :: Property
anyFrames = forAllBlind (listOf1 anyFrame) $ \fs ->
  let es = received fs
  in counterexample (take 2000 (show fs)) $ valid es .&&. counterexample "longer" (B.length (eventOctets es) <= 400 * length fs + 1000 + 50 * sum [ min 64 (length (ackRanges' f)) | f <- fs ] + 6 * sum [ B.length r | ConnectionClose _ _ r <- fs ])
  where
    ackRanges' f = case f of
      Ack _ _ rs _ -> rs
      _ -> []

-- | Any frame, its integers up to the largest.
anyFrame :: Gen Frame
anyFrame = oneof
  [ Padding <$> choose (1, 1200), pure Ping
  , (\start gaps delay ecn -> let rs = ranges start gaps in Ack (maximum (map snd rs)) delay rs ecn) <$> n <*> resize 80 (listOf small) <*> n <*> oneof [pure Nothing, Just <$> ((,,) <$> n <*> n <*> n)]
  , ResetStream <$> n <*> n <*> n, StopSending <$> n <*> n, Crypto <$> small <*> octets 0 50, NewToken <$> octets 1 50
  , Stream <$> n <*> small <*> octets 0 50 <*> arbitrary, MaxData <$> n, MaxStreamData <$> n <*> n, MaxStreams <$> kind <*> count
  , DataBlocked <$> n, StreamDataBlocked <$> n <*> n, StreamsBlocked <$> kind <*> count
  , (\s p i -> NewConnectionId (max s p) (min s p) i peersToken) <$> n <*> n <*> octets 1 20
  , RetireConnectionId <$> n, PathChallenge <$> octets 8 8, PathResponse <$> octets 8 8
  , ConnectionClose <$> n <*> oneof [pure Nothing, Just <$> oneof [n, choose (0, 0x20)]] <*> octets 0 50, pure HandshakeDone ]
  where
    n = oneof [choose (0, 100), choose (2 ^ (53 :: Int) - 2, 2 ^ (53 :: Int) + 2), choose (0, 2 ^ (62 :: Int) - 1)]
    count = choose (0, 2 ^ (60 :: Int))
    small = choose (0, 1000)
    kind = elements [Bidirectional, Unidirectional]
    octets lo hi = choose (lo, hi) >>= \k -> B.pack <$> vector k
    -- highest first, with a number between each two at least
    ranges start gaps = snd (foldl (\(lo, rs) g -> (lo + g + g + 2, (lo, lo + g) : rs)) (min start (2 ^ (61 :: Int)), []) (gaps ++ [1]))

bounds :: Property
bounds = conjoin
  [ count "\"ping\"" (framesIn (pings 64)) === 64 .&&. told "loglevel:warning" (pings 64) === []
  , count "\"ping\"" (framesIn (pings 1200)) === 64 .&&. told "loglevel:warning" (pings 1200) === ["{\"message\":\"1RTT packet 7: 1136 frames left out\"}"]
  , count "[" (framesIn (ranges 64)) === 66 .&&. told "loglevel:warning" (ranges 64) === []
  , count "[" (framesIn (ranges 700)) === 66 .&&. told "loglevel:warning" (ranges 700) === ["{\"message\":\"1RTT packet 7: 636 ranges of an ACK left out\"}"]
  , counterexample "one left out" $ (told "loglevel:warning" (pings 65), told "loglevel:warning" (ranges 65)) ===
      (["{\"message\":\"1RTT packet 7: 1 frames left out\"}"], ["{\"message\":\"1RTT packet 7: 1 ranges of an ACK left out\"}"])
  , counterexample "the highest are kept" ("[[1400],[1398]," `isInfixOf` framesIn (ranges 700))
  , conjoin (map valid [pings 1200, ranges 700]) ]
  where
    pings n = received (replicate n Ping)
    ranges :: Word64 -> Events
    ranges n = received [Ack (2 * n) 0 [ (2 * k, 2 * k) | k <- [n, n - 1 .. 1] ] Nothing]
    count s t = length [ () | k <- [0 .. length t - 1], s `isPrefixOf` drop k t ] :: Int

reasons :: Property
reasons = forAll phrase $ \r ->
  let es = received [ConnectionClose 7 Nothing r]
      frames = case readRecords (eventOctets es) of
        Right vs -> [ f | v <- vs, Just (Array fs) <- [at ["data", "frames"] v], f <- fs ]
        Left e -> error e
      -- the reader gives characters, each an octet of the UTF-8
      text f = (at ["reason"] f >>= asText, at ["reason_bytes"] f >>= asText)
      want | B.null r = (Nothing, Nothing)
           | B.isValidUtf8 r = (Just (BC.unpack r), Nothing)
           | otherwise = (Nothing, Just (concatMap hex2 (B.unpack r)))
  in valid es .&&. map text frames === [want]
     .&&. counterexample "a raw control character" (B.all (\w -> w >= 0x20 && w /= 0x7f || w == 0x1e || w == 0x0a) (eventOctets es))
  where
    phrase = B.concat <$> listOf (oneof [B.singleton <$> arbitrary, elements ["\"", "\\", "\n", "\x1e", "\x7f", "\0", "\xc3\xa9", "\xe2\x82\xac", "plain"]])
    hex2 w = [ "0123456789abcdef" !! fromIntegral d | d <- [w `div` 16, w `mod` 16] ]

bigIntegers :: Property
bigIntegers = conjoin [ framesIn (received [MaxData n]) === "[{\"frame_type\":\"max_data\",\"maximum\":" ++ want ++ "}]"
                      | (n, want) <- [(9007199254740991, "9007199254740991"), (9007199254740992, "\"9007199254740992\""), (4611686018427387903, "\"4611686018427387903\"")] ]

errorCodes :: Property
errorCodes = conjoin [ nameOf n === want | (n, want) <- zip [0 ..] names ++ [(0x11, "unknown"), (0xff, "unknown"), (0x100, "crypto_error_0x100"), (0x178, "crypto_error_0x178"), (0x1ff, "crypto_error_0x1ff"), (0x200, "unknown")] ]
  where
    nameOf n = takeWhile (/= '"') (drop (length start) (dropTo start (framesIn (received [ConnectionClose n (Just 0) ""]))))
    start = "\"error\":\"" :: String
    dropTo s t = if null t || s `isPrefixOf` t then t else dropTo s (drop 1 t)
    names = [ "no_error", "internal_error", "connection_refused", "flow_control_error", "stream_limit_error", "stream_state_error", "final_size_error"
            , "frame_encoding_error", "transport_parameter_error", "connection_id_limit_error", "protocol_violation", "invalid_token", "application_error"
            , "crypto_buffer_exceeded", "key_update_error", "aead_limit_reached", "no_viable_path" ]

closes :: Property
closes = conjoin
  [ counterexample (show why) $ conjoin [ told "quic:connection_closed" (stepOf Timeout [out]) === [want] .&&. valid (stepOf Timeout [out]) | out <- [ClosingUntil t0 why, DrainingUntil t0 why, Closed why] ]
  | (why, want) <-
      [ (ClosedByUs (TransportCode (TransportError 10) 6) "bad", "{\"initiator\":\"local\",\"connection_error\":\"protocol_violation\",\"error_code\":10,\"reason\":\"bad\",\"trigger\":\"error\"}")
      , (ClosedByUs (ApplicationCode 256) "", "{\"initiator\":\"local\",\"application_error\":\"unknown\",\"error_code\":256,\"trigger\":\"application\"}")
      , (ClosedByPeer (TransportCode (TransportError 0x12a) 6) "\xff", "{\"initiator\":\"remote\",\"connection_error\":\"crypto_error_0x12a\",\"error_code\":298,\"trigger\":\"error\"}")
      , (ClosedByPeer (ApplicationCode 0) "a\"b", "{\"initiator\":\"remote\",\"application_error\":\"unknown\",\"error_code\":0,\"reason\":\"a\\u0022b\",\"trigger\":\"application\"}")
      , (IdleTimeout, "{\"initiator\":\"local\",\"trigger\":\"idle_timeout\"}")
      , (HandshakeTimeout, "{\"initiator\":\"local\",\"reason\":\"the handshake took too long\",\"trigger\":\"aborted\"}")
      , (ResetByPeer, "{\"initiator\":\"remote\",\"trigger\":\"stateless_reset\"}") ] ]
  .&&. counterexample "once" (told "quic:connection_closed" (snd (stepEvents t0 Timeout server [Closed IdleTimeout] (fst (stepEvents t0 Timeout server [ClosingUntil t0 IdleTimeout] serverLog)))) === [])
  -- the close sealed in one step and sent, again, in others
  .&&. counterexample "sent" (length (told "quic:packet_sent" sentLater) === 1 .&&. length (told "quic:packet_sent" (stepOf Timeout [SealClose close, SendClose path])) === 1
                              .&&. told "quic:packet_sent" (stepOf Timeout [SealClose close]) === [])
  where
    close = OutDatagram [OutPacket ApplicationSpace (KeyId 6) 9 "\x40\x33\x33\x33\x33\x33\x33\x33\x33\x09" 9 (encodeFrames [ConnectionClose 0 Nothing ""])]
    sentLater = snd (stepEvents t0 Timeout server [SendClose path] (fst (stepEvents t0 Timeout server [SealClose close] serverLog)))

-- | Packet 1, an ACK alone, is numbered below the largest acknowledged
-- and not yet late enough to be lost when 1000 more like it are sent.
forgotten :: Property
forgotten = counterexample "not kept at first" (kept c1) .&&. counterexample "not forgotten" (not (kept c2))
  .&&. told "quic:packet_lost" (Events 0 (B.concat (map eventOctets ess))) === []
  where
    kept c = or [ not (sentInFlight p) && sentNumber p == quiet | p <- sentUpTo maxBound (spaceIn ApplicationSpace (connSpaces c)) ]
    now = at' 50000
    ping n = PacketOpened path (Opening ApplicationSpace n Current 0x40 (cid 0x33) 0) (encodeFrames [Ping])
    (c0, lg0, _) = foldl run (server, serverLog, []) [ping 0, ping 1]
    quiet = maximum (0 : [ sentNumber p | p <- sentUpTo maxBound (spaceIn ApplicationSpace (connSpaces c0)), not (sentInFlight p) ])
    (c1, lg1, _) = foldl run (c0, lg0, []) [Probe 1, PacketOpened path (Opening ApplicationSpace 2 Current 0x40 (cid 0x33) 0) (encodeFrames [Ack (quiet + 1) 0 [(quiet + 1, quiet + 1)] Nothing])]
    (c2, _, ess) = foldl run (c1, lg1, []) (map ping [3 .. 2300])
    run (c, lg, acc) i = let (c', outs) = step now i c
                             (lg', es) = stepEvents now i c' outs lg
                         in (c', lg', es : acc)

-- | The peer acknowledges the second of two packets, and the time by which
-- the first is lost (9/8 of 10 ms) passes before the step: its input comes after the
-- loss (Fable's re-review, 2 and 3).
lostByTimer :: Property
lostByTimer = conjoin
  [ counterexample (show final) $ told "quic:packet_lost" es === [ "{\"header\":{\"packet_type\":\"1RTT\",\"packet_number\":" ++ show n ++ "},\"trigger\":\"time_threshold\"}" | n <- lost ]
      .&&. counterexample "lost" (not (null lost)) .&&. valid es
  | t <- [at' 11250, at' 20000], final <- [Timeout, Probe 3, SendFailed path [(ApplicationSpace, 1000)] 1300, SendFailed path [(ApplicationSpace, second)] 1300, Shutdown 0 ""], let es = eventsOf t final ]
  .&&. conjoin [ counterexample (show final) (told "quic:packet_lost" (eventsOf (at' 11249) final) === [])
               | final <- [Timeout, Probe 3, SendFailed path (map ((,) ApplicationSpace) lost) 1300, Shutdown 0 ""] ]
  where
    run (c, lg) (t, i) = let (c', outs) = step t i c in (c', fst (stepEvents t i c' outs lg))
    (c1, lg1) = foldl run (server, serverLog) [(at' 0, Probe 1), (at' 1000, Probe 2)]
    numbers = map sentNumber (sentUpTo maxBound (spaceIn ApplicationSpace (connSpaces c1)))
    second = maximum numbers
    (c2, lg2) = run (c1, lg1) (at' 11000, PacketOpened path (Opening ApplicationSpace 5 Current 0x40 (cid 0x33) 0) (encodeFrames [Ack second 0 [(second, second)] Nothing]))
    lost = map sentNumber (lostPackets (spaceIn ApplicationSpace (connSpaces (fst (step (at' 20000) Timeout c2)))))
    eventsOf t final = let (c3, outs) = step t final c2 in snd (stepEvents t final c3 outs lg2)

-- | Each step with its outputs and events.
walk :: [(Time, Input)] -> (Conn, Log) -> ((Conn, Log), [([Output], Events)])
walk ins start = foldl one (start, []) ins
  where
    one ((c, lg), acc) (t, i) =
      let (c', outs) = step t i c
          (lg', es) = stepEvents t i c' outs lg
      in foldl one ((c', lg'), acc ++ [(outs, es)]) [ (t, KeysDerived (KeyId n) (KeyId (n + 100))) | DeriveNextKeys (KeyId n) <- outs ]

tracked :: Conn -> [SentPacket]
tracked = sentUpTo maxBound . spaceIn ApplicationSpace . connSpaces

-- | An ACK of these, in rising order, in the peer's packet with this number.
acks :: Word64 -> [Word64] -> Input
acks n acked = PacketOpened path (Opening ApplicationSpace n Current 0x40 (cid 0x33) 0) (encodeFrames [Ack (maximum acked) 0 (foldl add [] acked) Nothing])
  where
    add ((lo, hi) : rest) pn | pn == hi + 1 = (lo, pn) : rest
    add rs pn = (pn, pn) : rs

-- | Of six packets in flight, the HANDSHAKE_DONE and five more: the peer
-- acknowledges the last, or the first three.
lostByAck :: Property
lostByAck = six === [0 .. 5]
  .&&. lostBy [5] === [ "{\"header\":{\"packet_type\":\"1RTT\",\"packet_number\":" ++ show n ++ "},\"trigger\":\"reordering_threshold\"}" | n <- [0 .. 2 :: Int] ]
  .&&. lostBy [0, 1, 2] === []
    -- in two ACKs, the higher first and the lower first, and one within another
  .&&. conjoin [ counterexample (show as) (lostIn' as === [0 .. 2])
               | as <- [[(5, 5), (4, 4)], [(4, 4), (5, 5)], [(3, 5), (4, 4)], [(4, 4), (3, 5)]] ]
  .&&. lostIn' [(5, 5), (0, 0), (1, 2)] === []
    -- the same ACK, and a frame that no client may send
  .&&. counterexample "the connection closes" (connState closing === Closing .&&. concatMap (told "quic:packet_lost" . snd) inClosing === [])
  where
    (sentAll, _) = walk [ (t0, Probe n) | n <- [1 .. 5] ] (server, serverLog)
    six = map sentNumber (tracked (fst sentAll))
    ((closing, _), inClosing) = walk [(at' 10000, PacketOpened path (Opening ApplicationSpace 5 Current 0x40 (cid 0x33) 0) (encodeFrames [Ack 5 0 [(5, 5)] Nothing, HandshakeDone]))] sentAll
    lostIn' as = [ n | (_, es) <- snd (walk [(at' 10000, PacketOpened path (Opening ApplicationSpace 5 Current 0x40 (cid 0x33) 0) (encodeFrames [ Ack hi 0 [(lo, hi)] Nothing | (lo, hi) <- as ]))] sentAll)
                     , d <- told "quic:packet_lost" es, n <- [0 .. 5 :: Int], ("\"packet_number\":" ++ show n ++ "}") `isInfixOf` d ]
    lostBy acked = concat [ told "quic:packet_lost" es | (_, es) <- snd (walk [(at' 10000, acks 5 acked)] sentAll) ]

probesMarked :: Property
probesMarked = counterexample "a PTO's" ([ "\"trigger\":\"pto_probe\"" `isInfixOf` d | d <- told "quic:packet_sent" pto ] === [True, True])
  .&&. counterexample "given up, for a path that the peer moved to" (noProbes moved)
  .&&. counterexample "beside challenges, which go before them" (
         [ ("path_challenge" `isInfixOf` d, "pto_probe" `isInfixOf` d) | (_, es) <- again', d <- told "quic:packet_sent" es ]
           === [(True, False), (True, False), (True, False), (True, False), (False, True), (False, True)])
  .&&. counterexample "others" ([ () | (_, es) <- plain, d <- told "quic:packet_sent" es, "pto_probe" `isInfixOf` d ] === [])
  .&&. counterexample "one sent" (length mtuSent === 1 .&&. mtuSent === [ sentNumber p | p <- inFlight, isMtuProbe p ])
  .&&. counterexample "one lost" (lostOne === [True])
  where
    (afterOne, plain) = walk [(t0, Probe 1)] (server, serverLog)
    pto = Events 0 (B.concat [ eventOctets es | (_, es) <- snd (walk [(at' 3000000, Timeout)] afterOne) ])
    -- the PTO fires as the datagram arrives that moves the peer; and again
    -- as both addresses are challenged once more
    (atNew, moved) = walk [ (at' 20000, PacketOpened path (Opening ApplicationSpace 6 Current 0x40 (cid 0x33) 0) (encodeFrames [Ping]))
                          , (at' 3000000, DatagramArrived elsewhere 1200)
                          , (at' 3000000, PacketOpened elsewhere (Opening ApplicationSpace 7 Current 0x40 (cid 0x33) 0) (encodeFrames [Ping])) ] (addEntropy (B.pack [1 .. 64]) (fst afterOne), snd afterOne)
    (_, again') = walk [(at' 11000000, Timeout)] atNew
    noProbes did = counterexample (show [ (map (take 60 . show) outs, told "quic:packet_sent" es) | (outs, es) <- did ]) $
      (case reverse did of
         (outs, es) : _ -> [ () | PathActive _ <- outs ] === [()] .&&. property (not (null (told "quic:packet_sent" es)))
         [] -> property False)
      .&&. [ d | (_, es) <- did, d <- told "quic:packet_sent" es, "pto_probe" `isInfixOf` d ] === []
    -- it probes from packet 1 on; all but the probe are acknowledged
    probing = confirmed (\st -> st { csMaxDatagram = 1472, csMtuProbeAfter = 1 })
    (probed, sentIn) = walk [ (t0, Probe n) | n <- [1 .. 9] ] (probing, logOf probing)
    mtuSent = [ n | (outs, es) <- sentIn, (OutDatagram [o], d) <- zip [ dg | Transmit _ dgs <- outs, dg <- dgs ] (told "quic:packet_sent" es)
              , "\"is_mtu_probe_packet\":true" `isInfixOf` d, let n = outNumber o ]
    inFlight = tracked (fst probed)
    (_, lostIn) = walk [(at' 10000, acks 5 [ sentNumber p | p <- inFlight, not (isMtuProbe p) ])] probed
    lostOne = [ "\"is_mtu_probe_packet\":true" `isInfixOf` d | (_, es) <- lostIn, d <- told "quic:packet_lost" es ]

-- | The idle timeout ends it as a packet arrives; the next is the shell's
-- to drop.
afterTheEnd :: Property
afterTheEnd = connState c1 === Ended .&&. length (told "quic:connection_closed" es1) === 1
  .&&. map (takeWhile (/= ',') . drop 1 . dropWhile (/= ',')) (textOf es2) === ["\"name\":\"quic:packet_dropped\""] .&&. valid es2
  where
    late = at' 60000000
    (c1, outs1) = step late Timeout server
    (lg1, es1) = stepEvents late Timeout c1 outs1 serverLog
    (c2, outs2) = step late (PacketDropped Undecryptable) c1
    es2 = snd (stepEvents late (PacketDropped Undecryptable) c2 outs2 lg1)

drops :: Property
drops = conjoin [ told "quic:packet_dropped" es === ["{\"details\":{\"reason\":\"" ++ why ++ "\"},\"trigger\":\"" ++ trigger ++ "\"}"] .&&. valid es
                | (r, trigger, why) <- cases, let es = stepOf (PacketDropped r) [Dropped r] ]
  -- by the output alone, whatever the step's input
  .&&. told "quic:packet_dropped" (stepOf (PacketUndecryptable path (Opening ApplicationSpace 99 Current 0x40 (cid 0x33) 0)) []) === []
  .&&. counterexample "two in a step" (length (told "quic:packet_dropped" (stepOf Timeout [Dropped DuplicatePacket, Dropped Undecryptable])) === 2)
  .&&. length (told "quic:packet_dropped" (stepOf (PacketOpened path (Opening ApplicationSpace 3 Current 0x40 (cid 0x33) 0) (encodeFrames [Ping])) [Dropped DuplicatePacket])) === 1
  where
    cases =
      [ (NoKeysYet, "keys_unavailable", "no_keys_yet"), (KeysDiscarded, "keys_unavailable", "keys_discarded"), (Undecryptable, "decryption_failure", "undecryptable")
      , (BufferedKeysFull, "rejected", "too_many_buffered"), (DuplicatePacket, "duplicate", "duplicate"), (WrongConnectionId, "connection_unknown", "wrong_connection_id")
      , (ShortInitialDatagram, "invalid", "short_initial_datagram"), (TokenFromServer, "invalid", "token_from_server"), (ForgeableInitial, "invalid", "error_in_initial")
      , (RetryDiscarded, "invalid", "retry_discarded"), (AfterClose, "general", "after_close"), (TooShortToSample, "invalid", "too_short_to_sample")
      , (Unparseable P.Truncated, "invalid", "truncated"), (Unparseable P.FixedBitZero, "invalid", "fixed_bit_zero"), (Unparseable P.ConnectionIdTooLong, "invalid", "connection_id_too_long")
      , (Unparseable P.TooShortToSample, "invalid", "too_short_to_sample"), (EarlyMove, "rejected", "early_move"), (UnknownServer, "rejected", "unknown_server")
      , (RefusedAddress, "rejected", "refused_address"), (UnknownVersion, "unsupported", "unknown_version") ] :: [(DropReason, String, String)]

nothingSecret :: Property
nothingSecret = conjoin [ counterexample (show s) (not (s `isInfixOf` everything)) | s <- ["sekret", "73656b726574", replicate 32 '5', replicate 32 '6'] ]
  where
    everything = concatMap BC.unpack [ fst (startLog "now" t0 server), eventOctets (snd (stepEvents t0 (Probe 0) server [] (snd (startLog "now" t0 server))))
                                     , eventOctets (received frames), eventOctets (stepOf (Probe 0) [Transmit path [OutDatagram [OutPacket ApplicationSpace (KeyId 6) 9 "\x40\x33\x33\x33\x33\x33\x33\x33\x33\x09" 9 (encodeFrames frames)]]])
                                     , eventOctets (stepOf (RetryReceived (cid 0x44) "sekret") []), eventOctets (stepOf (PacketBuffered path t0 "sekret") [])
                                     , eventOctets (stepOf (Tls [TlsSend InitialSpace "sekret"]) []) ]
    frames = [NewToken "sekret", Crypto 0 "sekret", Stream 0 0 "sekret" False, NewConnectionId 3 2 "abcd" peersToken, NewConnectionId 4 2 "abce" resetToken]

addresses :: Property
addresses = conjoin [ counterexample want (any (want `isInfixOf`) (told "quic:connection_started" es) .&&. valid es)
  | (ip, want) <- [ (IPv4 0x01020304, "\"remote\":{\"address_v4\":{\"ip\":\"1.2.3.4\",\"port\":65535}")
                  , (IPv6 0 0xffff01020304, "\"remote\":{\"address_v4\":{\"ip\":\"1.2.3.4\",\"port\":65535}")
                  , (IPv6 0 0x01020304, "\"remote\":{\"address_v6\":{\"ip\":\"0:0:0:0:0:0:102:304\",\"port\":65535}")
                  , (IPv6 0x20010db800000000 0xabcd00000000ffff, "\"remote\":{\"address_v6\":{\"ip\":\"2001:db8:0:0:abcd:0:0:ffff\",\"port\":65535}") ]
  , let c = begun (PathInfo (pathLocal path) (Address ip 65535)), let es = snd (stepEvents t0 (Tls []) c [] (snd (startLog "now" t0 c))) ]

paths :: Property
paths = told "quic:tuple_assigned" es === ["{\"tuple_id\":\"1\",\"tuple_remote\":{\"address_v4\":{\"ip\":\"192.0.2.8\",\"port\":50001}},\"tuple_local\":{\"address_v4\":{\"ip\":\"127.0.0.1\",\"port\":4433}}}", "{\"tuple_id\":\"1\"}"]
  .&&. counterexample "the packet names it" (any (",\"tuple\":\"1\"" `isInfixOf`) (told "quic:packet_received" es))
  .&&. counterexample "a name is not used again" (any ("{\"tuple_id\":\"2\",\"tuple_remote\"" `isPrefixOf`) (told "quic:tuple_assigned" later))
  .&&. counterexample "at the connection's end none is taken back" (told "quic:tuple_assigned" (snd (stepEvents t0 from (fst (step (at' 60000000) Timeout server)) [] serverLog)) === take 1 (told "quic:tuple_assigned" es))
  .&&. counterexample "the handshake's has the empty name" (take 1 (reverse (told "quic:tuple_assigned" (snd (stepEvents t0 from (begun elsewhere) [] serverLog)))) === ["{\"tuple_id\":\"\"}"])
  .&&. counterexample "none for a packet that is dropped" (told "quic:tuple_assigned" (snd (stepEvents t0 from server [Dropped EarlyMove] serverLog)) === [])
  .&&. valid es
  where
    from = PacketOpened elsewhere (Opening ApplicationSpace 7 Current 0x40 (cid 0x33) 0) (encodeFrames [Ping])
    -- the core has no such path, before or after
    (lg, es) = stepEvents t0 from server [] serverLog
    later = snd (stepEvents t0 from server [] lg)

keyUpdates :: Property
keyUpdates = conjoin
  [ counterexample "TLS's" $ told "quic:key_updated" (stepOf (Tls [TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys ApplicationSpace Write (KeyId 6)]) []) ===
      ["{\"key_type\":\"client_handshake_secret\",\"trigger\":\"tls\"}", "{\"key_type\":\"server_1rtt_secret\",\"key_phase\":0,\"trigger\":\"tls\"}"]
    -- the peer's packet in the next phase: the packet is of phase 1, and both keys follow it
  , counterexample "the peer's" $ told "quic:key_updated" theirs === [ "{\"key_type\":\"" ++ s ++ "_1rtt_secret\",\"key_phase\":1,\"trigger\":\"remote_update\"}" | s <- ["client", "server"] ]
  , counterexample "its packet" $ [ () | d <- told "quic:packet_received" theirs, "\"key_phase\":1," `isInfixOf` d ] === [()]
    -- ours begins with the write keys
  , counterexample "ours" $ take 1 (told "quic:key_updated" mine) === ["{\"key_type\":\"server_1rtt_secret\",\"key_phase\":1,\"trigger\":\"local_update\"}"]
  , counterexample "which the peer follows" $ drop 1 (told "quic:key_updated" followed) === ["{\"key_type\":\"client_1rtt_secret\",\"key_phase\":1,\"trigger\":\"local_update\"}"]
  , counterexample "each packet sent in its phase" $ conjoin
      [ [ ("\"key_phase\":1," `isInfixOf` d) | d <- told "quic:packet_sent" es ] === [ B.head (outHeader o) `testBit` 2 | Transmit _ dgs <- outs, OutDatagram os <- dgs, o <- os ]
      | (outs, es) <- phases ] .&&. property (length phases > 16)
  , counterexample "the handshake's discarded" $ told "quic:key_discarded" gone ===
      [ "{\"key_type\":\"" ++ s ++ "_" ++ k ++ "_secret\",\"trigger\":\"tls\"}" | k <- ["handshake", "initial"], s <- ["client", "server"] ]
  , conjoin (map valid [theirs, mine, gone]) ]
  where
    theirs = through [PacketOpened path (Opening ApplicationSpace 7 Next 0x44 (cid 0x33) 0) (encodeFrames [Ping])] server
    mine = through ([ PacketOpened path (Opening ApplicationSpace 0 Current 0x40 (cid 0x33) 0) (encodeFrames [Ack 0 0 [(0, 0)] Nothing]) ]
                    ++ [ Probe n | n <- [1 .. 20] ]) limited
    -- one more PING until our write keys are new, then the peer's packet
    followed = Events 0 (B.concat (map (eventOctets . snd) (toUpdate ++ theirsThen)))
    (updated, toUpdate) = until ((== 1) . writeGeneration . connKeys . fst . fst) (\(s, acc) -> (acc ++) <$> walk [(t0, Probe 1)] s)
      (walk [(t0, acks 0 [0])] (limited, logOf limited))
    (_, theirsThen) = walk [(t0, PacketOpened path (Opening ApplicationSpace 1 Next 0x44 (cid 0x33) 0) (encodeFrames [Ping]))] updated
    phases = snd (walk ((t0, acks 0 [0]) : [ (t0, Probe n) | n <- [1 .. 20] ]) (limited, logOf limited))
    gone = snd (stepEvents t0 (Probe 0) server [] (snd (startLog "now" t0 server)))
    limited = confirmed (\st -> st { csConfidentialityLimit = 16 })

-- | The events of several steps, 10 s apart, each of which the log sees.
through :: [Input] -> Conn -> Events
through ins c0 = Events (sum (map eventCount ess)) (B.concat (map eventOctets ess))
  where
    (_, _, ess) = foldl told' (c0, logOf c0, []) (zip [1 ..] ins)
    told' (c, lg, acc) (k, i) =
      let t = addDuration t0 (milliseconds (10000 * k))
          go (c1, lg1, acc1) i1 = let (c2, outs) = step t i1 c1
                                      (lg2, es) = stepEvents t i1 c2 outs lg1
                                  in foldl go (c2, lg2, acc1 ++ [es]) [ KeysDerived (KeyId n) (KeyId (n + 100)) | DeriveNextKeys (KeyId n) <- outs ]
      in go (c, lg, acc) i

metrics :: Property
metrics = told name (stepOf (Probe 0) []) === []
  .&&. told name (snd (stepEvents t0 (Probe 0) server [] (afterGap serverLog serverLog))) === told name first
  .&&. length (told name first) === 1
  .&&. counterexample (show (told name first)) (all (\k -> any (k `isInfixOf`) (told name first)) ["\"smoothed_rtt\":333.000", "\"rtt_variance\":166.500", "\"pto_count\":0", "\"congestion_window\":", "\"bytes_in_flight\":", "\"packets_in_flight\":"])
  .&&. counterexample "no sample yet" (not (any ("latest_rtt" `isInfixOf`) (told name first)))
  where
    name = "quic:recovery_metrics_updated"
    first = snd (stepEvents t0 (Probe 0) server [] (snd (startLog "now" t0 server)))

-- | The first step's log and then a step whose events are lost, or not;
-- and what the step after it says.
saidAfterGap :: Property
saidAfterGap = conjoin
  [ counterexample "a path's name" $ twice "quic:tuple_assigned" (PacketOpened elsewhere (Opening ApplicationSpace 7 Current 0x40 (cid 0x33) 0) (encodeFrames [Ping])) server serverLog
  , counterexample "the peer's parameters" $ twice "quic:parameters_set" (Probe 0) server beforePeers
  , counterexample "the close" $ twice "quic:connection_closed" (Shutdown 7 "done") server serverLog ]
  where
    beforePeers = fst (stepEvents t0 (Tls []) (begun path) [] (snd (startLog "now" t0 (begun path))))
    twice name i c lg =
      let (c1, outs1) = step t0 i c
          (lg1, es1) = stepEvents t0 i c1 outs1 lg
          (c2, outs2) = step t0 (Probe 9) c1
          next = told name . snd . stepEvents t0 (Probe 9) c2 outs2
          (lg2, _) = stepEvents t0 (Probe 9) c2 outs2 (afterGap lg lg1)
      in conjoin [ counterexample "once" (length (told name es1) === 1), counterexample "no gap" (next lg1 === []), counterexample "a gap" (next (afterGap lg lg1) === told name es1)
                 , counterexample "a longer gap" (next (afterGap (afterGap lg lg1) lg2) === told name es1)
                 , counterexample "a gap after it was said" (next (afterGap lg1 lg1) === []) ]

reasonKept :: Property
reasonKept = ioProperty $ do
  let payload = B.copy (encodeFrames [ConnectionClose 7 Nothing "the reason"])
      i = PacketOpened path (Opening ApplicationSpace 7 Current 0x40 (cid 0x33) 0) payload
      (c, outs) = step t0 i server
      lg = afterGap serverLog (fst (stepEvents t0 i c outs serverLog))
  lg `seq` B.unsafeUseAsCStringLen payload (\(p, n) -> fillBytes p 0x41 n)
  pure (counterexample (show (later c lg)) (map ("\"reason\":\"the reason\"" `isInfixOf`) (later c lg) === [True]))
  where later c lg = told "quic:connection_closed" (snd (stepEvents t0 Timeout c [] lg))

times :: Property
times = [ takeWhile (/= ',') (concat (take 1 (textOf (warningEvent t "" serverLog)))) | t <- [t0, at' 1, at' 1234567, Time 5, addDuration t0 (Duration 999)] ]
  === [ "{\"time\":" ++ s | s <- ["0.000", "0.001", "1234.567", "0.000", "0.000"] ]

warnings :: Property
warnings = told "loglevel:warning" (stepOf (SendFailed path [(InitialSpace, 1), (ApplicationSpace, 2)] 1452) []) === ["{\"message\":\"the socket refused a datagram of 1452 octets for its size: packets initial 1, 1RTT 2\"}"]
  .&&. told "loglevel:warning" (warningEvent t0 "the \"end\"" serverLog) === ["{\"message\":\"the \\u0022end\\u0022\"}"]
