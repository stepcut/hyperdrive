-- | Transport parameters (RFC 9000, Sections 7.3, 7.4, 18): the
-- identifiers of Section 22.3's registry, read from the RFC, and each
-- validation on both sides of its limit.
module TransportParametersTests (transportParametersTests) where

import qualified Data.ByteString as B
import Data.Char (isSpace)
import Data.List (isPrefixOf)
import Data.Word (Word64)
import Hyperdrive.QUIC.TransportParameters
import Hyperdrive.QUIC.Varint
import Numeric (readHex)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

transportParametersTests :: String -> TestTree
transportParametersTests rfc = testGroup "Transport parameters (RFC 9000 Section 18)"
  [ testProperty "the identifiers, read from Section 22.3's registry" (once (registry rfc))
  , testProperty "a server's parameters written are decoded back" prop_serverRoundTrip
  , testProperty "a client's parameters written are decoded back" prop_clientRoundTrip
  , testProperty "absent parameters take their defaults" (once defaults)
  , testProperty "unknown and reserved parameters are ignored" prop_ignored
  , testProperty "a duplicate is TRANSPORT_PARAMETER_ERROR" prop_duplicate
  , testProperty "a parameter cut short is TRANSPORT_PARAMETER_ERROR" prop_cutShort
  , testProperty "server-only parameters from a client" (once serverOnly)
  , testProperty "the required connection IDs" (once required)
  , testProperty "each value's limits, on both sides" (once limits)
  , testProperty "preferred_address: its length and connection ID" (once preferredAddress)
  , testProperty "connection IDs checked as Figures 7 and 8 show" (once figures)
  ]

------------------------------------------------------------------------

-- | Section 22.3's rows "| 0x00 | original_destination_connection_id |
-- Section 18.2 |".
registry :: String -> Property
registry rfc =
  let rows = [ (v, name)
             | l <- dropWhile (not . ("22.3." `isPrefixOf`)) (lines rfc)
             , let cells = map trim (splitOn '|' l)
             , length cells >= 3
             , "0x" `isPrefixOf` (cells !! 1)
             , [(v, "")] <- [readHex (drop 2 (cells !! 1)) :: [(Word64, String)]]
             , let name = cells !! 2
             , name /= "Reserved" ]
      ours = [ (idOriginalDestinationConnectionId, "original_destination_connection_id")
             , (idMaxIdleTimeout, "max_idle_timeout"), (idStatelessResetToken, "stateless_reset_token")
             , (idMaxUdpPayloadSize, "max_udp_payload_size"), (idInitialMaxData, "initial_max_data")
             , (idInitialMaxStreamDataBidiLocal, "initial_max_stream_data_bidi_local")
             , (idInitialMaxStreamDataBidiRemote, "initial_max_stream_data_bidi_remote")
             , (idInitialMaxStreamDataUni, "initial_max_stream_data_uni")
             , (idInitialMaxStreamsBidi, "initial_max_streams_bidi"), (idInitialMaxStreamsUni, "initial_max_streams_uni")
             , (idAckDelayExponent, "ack_delay_exponent"), (idMaxAckDelay, "max_ack_delay")
             , (idDisableActiveMigration, "disable_active_migration"), (idPreferredAddress, "preferred_address")
             , (idActiveConnectionIdLimit, "active_connection_id_limit")
             , (idInitialSourceConnectionId, "initial_source_connection_id")
             , (idRetrySourceConnectionId, "retry_source_connection_id") ]
  in counterexample (show rows) $ take 17 rows === ours
  where
    splitOn c s = case break (== c) s of
      (a, _ : rest) -> a : splitOn c rest
      (a, []) -> [a]
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

------------------------------------------------------------------------

cid :: Gen B.ByteString
cid = B.pack <$> (choose (0, 20) >>= vector)

int :: Gen Word64
int = oneof [choose (0, 100), choose (0, maxVarint)]

params :: Role -> Gen TransportParameters
params role = do
  odcid <- cid
  token <- B.pack <$> vector 16
  scid <- cid
  retry <- oneof [pure Nothing, Just <$> cid]
  let fromServer = role == Server
  TransportParameters
    <$> pure (if fromServer then Just odcid else Nothing)
    <*> int
    <*> elements (if fromServer then [Nothing, Just token] else [Nothing])
    <*> oneof [choose (1200, 65527), choose (1200, maxVarint)]
    <*> int <*> int <*> int <*> int
    <*> choose (0, 2 ^ (60 :: Int)) <*> choose (0, 2 ^ (60 :: Int))
    <*> choose (0, 20) <*> choose (0, 16383)
    <*> arbitrary
    <*> pure Nothing
    <*> choose (2, maxVarint)
    <*> pure (Just scid)
    <*> pure (if fromServer then retry else Nothing)

-- The decoder refuses duplicates, so a round trip shows the encoder
-- writes each parameter once.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.4
-- # An endpoint MUST NOT send a parameter more than once in a given
-- # transport parameters extension.
prop_serverRoundTrip :: Property
prop_serverRoundTrip = forAll (params Server) $ \tp ->
  decodeTransportParameters Server (encodeTransportParameters tp []) === Right tp

prop_clientRoundTrip :: Property
prop_clientRoundTrip = forAll (params Client) $ \tp ->
  decodeTransportParameters Client (encodeTransportParameters tp []) === Right tp

-- | The smallest valid set from each side.
minimal :: Role -> TransportParameters
minimal role = defaultTransportParameters
  { tpInitialSourceConnectionId = Just (B.pack [1, 2, 3])
  , tpOriginalDestinationConnectionId = if role == Server then Just (B.pack [4, 5]) else Nothing }

-- | Each parameter absent takes the RFC's default, written out here
-- rather than taken from 'defaultTransportParameters', which the
-- decoder starts from (coverage audit, the defaults).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # Transport parameters have a
-- # default value of 0 if the transport parameter is absent, unless
-- # otherwise stated.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # The default for this parameter is the maximum permitted UDP
-- # payload of 65527.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # If this value is absent, a
-- # default value of 3 is assumed (indicating a multiplier of 8).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # If this value is absent, a default of 25 milliseconds is
-- # assumed.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # If
-- # this transport parameter is absent, a default of 2 is assumed.
defaults :: Property
defaults = decodeTransportParameters Client (one idInitialSourceConnectionId (B.pack [1, 2, 3]))
             === Right TransportParameters
                   { tpOriginalDestinationConnectionId = Nothing
                   , tpMaxIdleTimeout = 0
                   , tpStatelessResetToken = Nothing
                   , tpMaxUdpPayloadSize = 65527
                   , tpInitialMaxData = 0
                   , tpInitialMaxStreamDataBidiLocal = 0
                   , tpInitialMaxStreamDataBidiRemote = 0
                   , tpInitialMaxStreamDataUni = 0
                   , tpInitialMaxStreamsBidi = 0
                   , tpInitialMaxStreamsUni = 0
                   , tpAckDelayExponent = 3
                   , tpMaxAckDelay = 25
                   , tpDisableActiveMigration = False
                   , tpPreferredAddress = Nothing
                   , tpActiveConnectionIdLimit = 2
                   , tpInitialSourceConnectionId = Just (B.pack [1, 2, 3])
                   , tpRetrySourceConnectionId = Nothing }

one :: Word64 -> B.ByteString -> B.ByteString
one pid value = B.concat [encodeVarint pid, encodeVarint (fromIntegral (B.length value)), value]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.4.2
-- # An endpoint MUST ignore transport parameters that it does
-- # not support.
prop_ignored :: Property
prop_ignored = forAll (params Client) $ \tp ->
  forAll (listOf ((,) <$> oneof [(\n -> 31 * n + 27) <$> choose (0, 1000), choose (0x11, 0x1000)] <*> (B.pack <$> listOf arbitrary))) $ \extra ->
  let distinct = [ e | (k, e) <- zip [0 :: Int ..] extra, fst e `notElem` map fst (take k extra) ]
  in decodeTransportParameters Client (encodeTransportParameters tp distinct) === Right tp

-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.4
-- # An endpoint SHOULD treat receipt of
-- # duplicate transport parameters as a connection error of type
-- # TRANSPORT_PARAMETER_ERROR.
prop_duplicate :: Property
prop_duplicate = forAll (elements [0x01, 0x04, 0x0f, 0x2a]) $ \pid ->
  isError (decodeTransportParameters Client (one idInitialSourceConnectionId B.empty <> one pid (encodeVarint 1) <> one pid (encodeVarint 1)))

prop_cutShort :: Property
prop_cutShort = forAll (params Server) $ \tp ->
  let bs = encodeTransportParameters tp []
      -- cuts strictly inside the last parameter written (its identifier,
      -- length or value), so never between two parameters
      withoutLast = case tpRetrySourceConnectionId tp of
        Just _ -> tp { tpRetrySourceConnectionId = Nothing }
        Nothing -> tp { tpInitialSourceConnectionId = Nothing }
      lastStart = B.length (encodeTransportParameters withoutLast [])
  in conjoin [ counterexample (show k) (isError (decodeTransportParameters Server (B.take k bs)))
             | k <- [lastStart + 1 .. B.length bs - 1] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # A server MUST
-- # treat receipt of any of these transport parameters as a connection
-- # error of type TRANSPORT_PARAMETER_ERROR.
serverOnly :: Property
serverOnly = conjoin
  [ counterexample (show pid) $
      isError (decodeTransportParameters Client (base <> one pid value))
      .&&. not (isError (decodeTransportParameters Server (base <> one idOriginalDestinationConnectionId B.empty <> (if pid == 0x00 then B.empty else one pid value))))
  | (pid, value) <- [(0x00, B.pack [1]), (0x02, B.replicate 16 7), (0x0d, B.replicate 24 0 <> B.singleton 1 <> B.replicate 17 0), (0x10, B.pack [2])] ]
  where base = one idInitialSourceConnectionId (B.pack [1])

-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.3
-- # An endpoint MUST treat the absence of the
-- # initial_source_connection_id transport parameter from either endpoint
-- # or the absence of the original_destination_connection_id transport
-- # parameter from the server as a connection error of type
-- # TRANSPORT_PARAMETER_ERROR.
required :: Property
required = conjoin
  [ isError (decodeTransportParameters Client B.empty)
  , isError (decodeTransportParameters Server (one idOriginalDestinationConnectionId B.empty))
  , isError (decodeTransportParameters Server (one idInitialSourceConnectionId B.empty))
  , not (isError (decodeTransportParameters Server (one idInitialSourceConnectionId B.empty <> one idOriginalDestinationConnectionId B.empty)))
  , not (isError (decodeTransportParameters Client (one idInitialSourceConnectionId B.empty))) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.4
-- # An endpoint MUST treat receipt of a transport parameter with an
-- # invalid value as a connection error of type
-- # TRANSPORT_PARAMETER_ERROR.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # An
-- # endpoint that receives a value less than 2 MUST close the
-- # connection with an error of type TRANSPORT_PARAMETER_ERROR.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.6
-- # If either is received, the connection MUST be closed
-- # immediately with a connection error of type TRANSPORT_PARAMETER_ERROR
-- # if the offending value was received in a transport parameter or of
-- # type FRAME_ENCODING_ERROR if it was received in a frame; see
-- # Section 10.2.
limits :: Property
limits = conjoin
  [ counterexample (show (pid, value, ok)) (isError (decode pid value) === not ok)
  | (pid, value, ok) <-
      [ (idMaxUdpPayloadSize, encodeVarint 1199, False), (idMaxUdpPayloadSize, encodeVarint 1200, True)
      , (idAckDelayExponent, encodeVarint 21, False), (idAckDelayExponent, encodeVarint 20, True)
      , (idMaxAckDelay, encodeVarint 16384, False), (idMaxAckDelay, encodeVarint 16383, True)
      , (idActiveConnectionIdLimit, encodeVarint 1, False), (idActiveConnectionIdLimit, encodeVarint 2, True)
      , (idActiveConnectionIdLimit, encodeVarint 0, False)
      , (idInitialMaxStreamsBidi, encodeVarint (2 ^ (60 :: Int) + 1), False), (idInitialMaxStreamsBidi, encodeVarint (2 ^ (60 :: Int)), True)
      , (idInitialMaxStreamsUni, encodeVarint (2 ^ (60 :: Int) + 1), False), (idInitialMaxStreamsUni, encodeVarint (2 ^ (60 :: Int)), True)
      , (idStatelessResetToken, B.replicate 15 1, False), (idStatelessResetToken, B.replicate 17 1, False), (idStatelessResetToken, B.replicate 16 1, True)
      , (idRetrySourceConnectionId, B.replicate 21 1, False), (idRetrySourceConnectionId, B.replicate 20 1, True)
      , (idDisableActiveMigration, B.pack [0], False), (idDisableActiveMigration, B.empty, True)
        -- an integer must be one variable-length integer filling the value
      , (idMaxIdleTimeout, encodeVarint 5 <> B.pack [0], False), (idMaxIdleTimeout, B.empty, False)
      , (idMaxIdleTimeout, B.pack [0x40], False), (idMaxIdleTimeout, encodeVarintLength 8 5, True) ] ]
  where
    decode pid value = decodeTransportParameters Server
      (one idInitialSourceConnectionId B.empty <> (if pid == idOriginalDestinationConnectionId then B.empty else one idOriginalDestinationConnectionId B.empty) <> one pid value)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
-- # A client MUST
-- # treat a violation of these requirements as a connection error of
-- # type TRANSPORT_PARAMETER_ERROR.
preferredAddress :: Property
preferredAddress = conjoin $
  [ counterexample (show (B.length value, n, scid, ok)) (isError (decode scid value) === not ok)
  | (scid, n, extra, ok) <-
      [ (B.pack [1], 4 :: Int, 0, True), (B.pack [1], 1, 0, True), (B.pack [1], 20, 0, True)
      , (B.pack [1], 0, 0, False), (B.pack [1], 21, 0, False)
      , (B.pack [1], 4, 1, False), (B.pack [1], 4, -1, False)
      , (B.empty, 4, 0, False) ]
  , let value = B.replicate 24 0 <> B.singleton (fromIntegral n) <> B.replicate (n + 16 + extra) 7 ]
  ++ [ counterexample "cut short" (isError (decode (B.pack [1]) (B.replicate 24 0))) ]
  where
    decode scid value = decodeTransportParameters Server
      (one idInitialSourceConnectionId scid <> one idOriginalDestinationConnectionId B.empty <> one idPreferredAddress value)

-- | Figure 7: the client's Initial DCID=S1, SCID=C1; the server's
-- SCID=S3. Figure 8 adds a Retry with SCID=S2.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.3
-- # The values provided by a peer for these transport parameters MUST
-- # match the values that an endpoint used in the Destination and Source
-- # Connection ID fields of Initial packets that it sent (and received,
-- # for servers).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.3
-- # Endpoints MUST validate that received transport
-- # parameters match received connection ID values.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.3
-- # An endpoint MUST treat the following as a connection error of type
-- # TRANSPORT_PARAMETER_ERROR or PROTOCOL_VIOLATION:
figures :: Property
figures =
  let s1 = B.pack [1]; s2 = B.pack [2]; s3 = B.pack [3]; c1 = B.pack [4]; x = B.pack [9]
      client = defaultTransportParameters { tpInitialSourceConnectionId = Just c1 }
      server retry = defaultTransportParameters
        { tpOriginalDestinationConnectionId = Just s1, tpInitialSourceConnectionId = Just s3, tpRetrySourceConnectionId = retry }
      byServer = ConnectionIds { cidPeerInitialSource = c1, cidOriginalDestination = Nothing, cidRetrySource = Nothing }
      byClient retry = ConnectionIds { cidPeerInitialSource = s3, cidOriginalDestination = Just s1, cidRetrySource = retry }
      ok = either (const False) (const True)
  in conjoin
       [ property (ok (checkConnectionIds Client byServer client))
       , property (not (ok (checkConnectionIds Client byServer client { tpInitialSourceConnectionId = Just x })))
       , property (ok (checkConnectionIds Server (byClient Nothing) (server Nothing)))
       , property (ok (checkConnectionIds Server (byClient (Just s2)) (server (Just s2))))
         -- a Retry received, and no retry_source_connection_id; or one without a Retry
       , property (not (ok (checkConnectionIds Server (byClient (Just s2)) (server Nothing))))
       , property (not (ok (checkConnectionIds Server (byClient Nothing) (server (Just s2)))))
       , property (not (ok (checkConnectionIds Server (byClient (Just s2)) (server (Just x)))))
       , property (not (ok (checkConnectionIds Server (byClient Nothing) (server Nothing) { tpOriginalDestinationConnectionId = Just x })))
       , property (not (ok (checkConnectionIds Server (byClient Nothing) (server Nothing) { tpInitialSourceConnectionId = Just x }))) ]

isError :: Either e a -> Bool
isError = either (const True) (const False)
