-- | A reader of qlog for the tests (step 6, part 6f), written from the
-- drafts' definitions and not from the writer: JSON text sequences (RFC
-- 7464), JSON (RFC 8259), and a table of the events of
-- draft-ietf-quic-qlog-quic-events-16 that we write, with each field's
-- type and whether it is required. A field that is not in the table is a
-- problem: the drafts allow others, but we write none.
module QlogCheck
  ( JSON(..)
  , readRecords
  , checkHeader
  , checkEvent
    -- * Reading an event
  , eventName
  , eventTime
  , field
  , at
  , asInt
  , asText
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (chr, isDigit, isHexDigit)
import Data.List (intercalate, nub, (\\))
import Data.Ratio ((%))
import Numeric (readHex)

data JSON = Object [(String, JSON)] | Array [JSON] | String String | Number Rational | Bool Bool | Null
  deriving (Eq, Show)

-- | The records, each a record separator, a JSON text and a newline, and
-- no such octet within.
readRecords :: B.ByteString -> Either String [JSON]
readRecords bs = case B.uncons bs of
  Nothing -> Right []
  Just (0x1e, rest) -> case B.elemIndex 0x0a rest of
    Nothing -> Left "a record with no end"
    Just i | B.elem 0x1e (B.take i rest) -> Left "a record separator in a record"
           | not (B.isValidUtf8 (B.take i rest)) -> Left "not UTF-8"
           | otherwise -> (:) <$> readJSON (BC.unpack (B.take i rest)) <*> readRecords (B.drop (i + 1) rest)
  Just (w, _) -> Left ("a record begins with " ++ show w)

readJSON :: String -> Either String JSON
readJSON s0 = case value s0 of
  Right (v, "") -> Right v
  Right (_, rest) -> Left ("after the JSON text: " ++ take 20 rest)
  Left e -> Left (e ++ " in " ++ take 200 s0)
  where
    value s = case s of
      '{' : '}' : r -> Right (Object [], r)
      '{' : r -> members [] r
      '[' : ']' : r -> Right (Array [], r)
      '[' : r -> elements [] r
      '"' : r -> (\(t, r') -> (String t, r')) <$> string "" r
      't' : 'r' : 'u' : 'e' : r -> Right (Bool True, r)
      'f' : 'a' : 'l' : 's' : 'e' : r -> Right (Bool False, r)
      'n' : 'u' : 'l' : 'l' : r -> Right (Null, r)
      c : _ | isDigit c -> number s
      _ -> Left ("no value at " ++ take 20 s)
    members acc s = case s of
      '"' : r -> do
        (k, r1) <- string "" r
        r2 <- case r1 of { ':' : x -> Right x; _ -> Left "no colon" }
        (v, r3) <- value r2
        case r3 of
          ',' : x -> members ((k, v) : acc) x
          '}' : x | let ks = k : map fst acc, ks == nub ks -> Right (Object (reverse ((k, v) : acc)), x)
                  | otherwise -> Left "a name twice"
          _ -> Left "an object not ended"
      _ -> Left "no name"
    elements acc s = do
      (v, r) <- value s
      case r of
        ',' : x -> elements (v : acc) x
        ']' : x -> Right (Array (reverse (v : acc)), x)
        _ -> Left "an array not ended"
    string acc s = case s of
      '"' : r -> Right (reverse acc, r)
      '\\' : 'u' : a : b : c : d : r | all isHexDigit [a, b, c, d], [(n, "")] <- readHex [a, b, c, d] -> string (chr n : acc) r
      '\\' : c : r | c `elem` "\"\\/" -> string (c : acc) r
      c : r | c >= ' ', c /= '\\' -> string (c : acc) r
      _ -> Left "a string not ended, or a control character in it"
    -- no exponents: we write none
    number s =
      let (whole, r) = span isDigit s
          leading = length whole > 1 && take 1 whole == "0"
      in case r of
        _ | leading -> Left "a number with a leading zero"
        '.' : r' | (part, r'') <- span isDigit r', not (null part) -> Right (Number (fromInteger (read whole) + read part % (10 ^ length part)), r'')
        _ -> Right (Number (fromInteger (read whole)), r)

-- | A definition of the drafts' CDDL.
data Type
  = UInt Integer           -- ^ up to this; past 2^53 - 1, as a string
  | Float
  | Boolean
  | Text
  | Hex
  | OneOf [String]
  | ArrayOf Int Int Type   -- ^ of so many to so many
  | Map [(Need, String, Type)]
  | Either' Type Type

data Need = Must | May
  deriving (Eq)

problems :: String -> Type -> JSON -> [String]
problems path ty v = case (ty, v) of
  (UInt top, Number n) | isWhole n, n <= fromInteger (min top safe) -> []
  (UInt top, String s) | not (null s), all isDigit s, read s > safe, read s <= top -> []
  (Float, Number _) -> []
  (Boolean, Bool _) -> []
  (Text, String _) -> []
  (Hex, String s) | even (length s), all (`elem` "0123456789abcdef") s -> []
  (OneOf ss, String s) | s `elem` ss -> []
  (ArrayOf lo hi t, Array vs) | length vs >= lo, length vs <= hi -> concat (zipWith (\i -> problems (path ++ "[" ++ show i ++ "]") t) [0 :: Int ..] vs)
  (Map fields, Object kvs) ->
    [ path ++ "." ++ k ++ " is missing" | (Must, k, _) <- fields, k `notElem` map fst kvs ]
    ++ [ path ++ "." ++ k ++ " is not in the draft" | k <- map fst kvs \\ [ k | (_, k, _) <- fields ] ]
    ++ concat [ problems (path ++ "." ++ k) t x | (_, k, t) <- fields, Just x <- [lookup k kvs] ]
  (Either' a b, _) | null (problems path a v) || null (problems path b v) -> []
  _ -> [path ++ ": " ++ take 100 (show v)]
  where
    safe = 2 ^ (53 :: Int) - 1
    isWhole n = fromInteger (truncate n) == n

u64, u32, u16, u8 :: Type
u64 = UInt (2 ^ (64 :: Int) - 1)
u32 = UInt (2 ^ (32 :: Int) - 1)
u16 = UInt (2 ^ (16 :: Int) - 1)
u8 = UInt 255

many1, many0 :: Type -> Type
many1 = ArrayOf 1 maxBound
many0 = ArrayOf 0 maxBound

checkHeader :: JSON -> [String]
checkHeader = problems "header" $ Map
  [ (Must, "file_schema", OneOf ["urn:ietf:params:qlog:file:sequential"])
  , (Must, "serialization_format", OneOf ["application/qlog+json-seq"])
  , (Must, "trace", Map
      [ (Must, "common_fields", Map
          [ (Must, "group_id", Hex), (Must, "time_format", OneOf ["relative_to_epoch"])
          , (Must, "reference_time", Map [(Must, "clock_type", OneOf ["monotonic"]), (Must, "epoch", OneOf ["unknown"]), (Must, "wall_clock_time", Text)]) ])
      , (Must, "vantage_point", Map [(Must, "type", OneOf ["server", "client"])])
      , (Must, "event_schemas", ArrayOf 2 2 (OneOf ["urn:ietf:params:qlog:events:quic-16", "urn:ietf:params:qlog:events:loglevel"])) ]) ]

checkEvent :: JSON -> [String]
checkEvent v = case v of
  Object [("time", Number _), ("name", String n), ("data", d)] -> case lookup n events of
    Just t -> problems n t d
    Nothing -> ["no such event: " ++ n]
  _ -> ["not an event: " ++ take 100 (show v)]

events :: [(String, Type)]
events =
  [ ("quic:version_information", Map [(May, "server_versions", many1 version), (May, "client_versions", many1 version), (May, "chosen_version", version)])
  , ("quic:connection_started", Map [(Must, "local", endpoint), (Must, "remote", endpoint)])
  , ("quic:connection_closed", Map
      [ (May, "initiator", initiator), (May, "connection_error", transportError), (May, "application_error", OneOf ["unknown"]), (May, "error_code", u64)
      , (May, "internal_code", u64), (May, "reason", Text)
      , (May, "trigger", OneOf ["idle_timeout", "application", "error", "version_mismatch", "stateless_reset", "aborted", "unspecified"]) ])
  , ("quic:tuple_assigned", Map [(Must, "tuple_id", Text), (May, "tuple_remote", endpoint), (May, "tuple_local", endpoint)])
  , ("quic:parameters_set", Map ((Must, "initiator", initiator)
      : [ (May, k, Hex) | k <- ["original_destination_connection_id", "initial_source_connection_id", "retry_source_connection_id"] ]
      ++ [(May, "disable_active_migration", Boolean)]
      ++ [ (May, k, u64) | k <- [ "max_idle_timeout", "max_udp_payload_size", "ack_delay_exponent", "max_ack_delay", "active_connection_id_limit", "initial_max_data"
                                , "initial_max_stream_data_bidi_local", "initial_max_stream_data_bidi_remote", "initial_max_stream_data_uni"
                                , "initial_max_streams_bidi", "initial_max_streams_uni" ] ]))
  , ("quic:packet_sent", Map
      [ (Must, "header", header), (May, "frames", many0 frame), (May, "raw", raw), (May, "is_mtu_probe_packet", Boolean), (May, "tuple", Text)
      , (May, "trigger", OneOf ["retransmit_reordered", "retransmit_timeout", "pto_probe", "retransmit_crypto", "cc_bandwidth_probe"]) ])
  , ("quic:packet_received", Map [(Must, "header", header), (May, "frames", many0 frame), (May, "raw", raw), (May, "tuple", Text), (May, "trigger", OneOf ["keys_available"])])
  , ("quic:packet_dropped", Map
      [ (May, "header", header), (May, "raw", raw), (May, "details", Map [(May, "reason", Text)]), (May, "tuple", Text)
      , (May, "trigger", OneOf ["internal_error", "rejected", "unsupported", "invalid", "duplicate", "connection_unknown", "decryption_failure", "keys_unavailable", "general"]) ])
  , ("quic:packet_buffered", Map [(May, "header", header), (May, "raw", raw), (May, "tuple", Text), (May, "trigger", OneOf ["backpressure", "keys_unavailable"])])
  , ("quic:key_updated", Map [(Must, "key_type", keyType), (May, "key_phase", u64), (May, "trigger", keyTrigger)])
  , ("quic:key_discarded", Map [(Must, "key_type", keyType), (May, "key_phase", u64), (May, "trigger", keyTrigger)])
  , ("quic:recovery_metrics_updated", Map ([ (May, k, Float) | k <- ["min_rtt", "smoothed_rtt", "latest_rtt", "rtt_variance"] ]
      ++ (May, "pto_count", u16) : [ (May, k, u64) | k <- ["congestion_window", "bytes_in_flight", "ssthresh", "packets_in_flight", "pacing_rate"] ]))
  , ("quic:packet_lost", Map
      [ (May, "header", header), (May, "frames", many0 frame), (May, "is_mtu_probe_packet", Boolean), (May, "tuple", Text)
      , (May, "trigger", OneOf ["reordering_threshold", "time_threshold", "pto_expired"]) ])
  , ("loglevel:warning", Map [(May, "code", u64), (May, "message", Text)]) ]

version, endpoint, initiator, header, raw, keyType, keyTrigger, transportError :: Type
version = Map [(May, "value", Hex), (May, "name", Text)]
endpoint = Map [(May, "address_v4", address), (May, "address_v6", address), (May, "connection_ids", many1 Hex)]
  where address = Map [(Must, "ip", Text), (Must, "port", u16)]
initiator = OneOf ["local", "remote"]
header = Map
  [ (Must, "packet_type", OneOf ["initial", "handshake", "0RTT", "1RTT", "retry", "version_negotiation", "stateless_reset", "unknown"])
  , (May, "spin_bit", Boolean), (May, "key_phase", u64), (May, "key_phase_bit", Boolean), (May, "packet_number_length", u8), (May, "packet_number", u64)
  , (May, "version", version), (May, "scil", u8), (May, "dcil", u8), (May, "scid", Hex), (May, "dcid", Hex) ]
raw = Map [(May, "length", u64), (May, "payload_length", u64)]
keyType = OneOf [ s ++ "_" ++ k ++ "_secret" | s <- ["server", "client"], k <- ["initial", "handshake", "0rtt", "1rtt"] ]
keyTrigger = OneOf ["tls", "remote_update", "local_update"]
transportError = OneOf ([ "no_error", "internal_error", "connection_refused", "flow_control_error", "stream_limit_error", "stream_state_error"
                        , "final_size_error", "frame_encoding_error", "transport_parameter_error", "connection_id_limit_error", "protocol_violation"
                        , "invalid_token", "application_error", "crypto_buffer_exceeded", "key_update_error", "aead_limit_reached", "no_viable_path"
                        , "version_negotiation_error", "unknown" ] ++ [ "crypto_error_0x1" ++ [a, b] | a <- hexes, b <- hexes ])
  where hexes = "0123456789abcdef"

-- | A frame, by its type.
frame :: Type
frame = foldr1 Either'
  [ framed "padding" [], framed "ping" []
  , framed "ack" [(May, "ack_delay", Float), (May, "acked_ranges", many1 (ArrayOf 1 2 u64)), (May, "ect1", u64), (May, "ect0", u64), (May, "ce", u64)]
  , framed "reset_stream" [(Must, "stream_id", u64), (Must, "error", OneOf ["unknown"]), (May, "error_code", u64), (Must, "final_size", u64)]
  , framed "stop_sending" [(Must, "stream_id", u64), (Must, "error", OneOf ["unknown"]), (May, "error_code", u64)]
  , Map [(Must, "frame_type", OneOf ["crypto"]), (Must, "offset", u64), (Must, "raw", Map [(Must, "payload_length", u64)])]
  , framed "new_token" [(Must, "token", Map [(May, "type", OneOf ["retry", "new_token"]), (May, "raw", raw)])]
  , Map [(Must, "frame_type", OneOf ["stream"]), (Must, "stream_id", u64), (May, "offset", u64), (May, "fin", Boolean), (Must, "raw", Map [(Must, "payload_length", u64)])]
  , framed "max_data" [(Must, "maximum", u64)]
  , framed "max_stream_data" [(Must, "stream_id", u64), (Must, "maximum", u64)]
  , framed "max_streams" [(Must, "stream_type", kind), (Must, "maximum", u64)]
  , framed "data_blocked" [(Must, "limit", u64)]
  , framed "stream_data_blocked" [(Must, "stream_id", u64), (Must, "limit", u64)]
  , framed "streams_blocked" [(Must, "stream_type", kind), (Must, "limit", u64)]
  , framed "new_connection_id" [(Must, "sequence_number", u64), (Must, "retire_prior_to", u64), (May, "connection_id_length", u8), (Must, "connection_id", Hex)]
  , framed "retire_connection_id" [(Must, "sequence_number", u64)]
  , framed "path_challenge" [(May, "data", Hex)], framed "path_response" [(May, "data", Hex)]
  , framed "connection_close" [ (May, "error_space", OneOf ["transport", "application"]), (May, "error", transportError), (May, "error_code", u64)
                              , (May, "reason", Text), (May, "reason_bytes", Hex), (May, "trigger_frame_type", Text), (May, "trigger_frame_type_value", u64) ]
  , framed "handshake_done" [] ]
  where
    framed name fields = Map ((Must, "frame_type", OneOf [name]) : fields ++ [(May, "raw", raw)])
    kind = OneOf ["unidirectional", "bidirectional"]

eventName :: JSON -> String
eventName v = maybe "" id (at ["name"] v >>= asText)

eventTime :: JSON -> Rational
eventTime v = case at ["time"] v of
  Just (Number n) -> n
  _ -> error (intercalate " " ["no time:", take 100 (show v)])

field :: String -> JSON -> Maybe JSON
field k v = case v of
  Object kvs -> lookup k kvs
  _ -> Nothing

at :: [String] -> JSON -> Maybe JSON
at ks v = foldl (\m k -> m >>= field k) (Just v) ks

asText :: JSON -> Maybe String
asText v = case v of
  String s -> Just s
  _ -> Nothing

asInt :: JSON -> Maybe Integer
asInt v = case v of
  Number n -> Just (truncate n)
  String s | not (null s), all isDigit s -> Just (read s)
  _ -> Nothing
