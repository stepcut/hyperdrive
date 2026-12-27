-- | Comparing our decoding with ngtcp2's, and the known differences.
module Known
  ( Verdict(..)
  , compareFrames
  , compareTransportParameters
  , compareHeaders
  ) where

import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Word (Word64)
import Hyperdrive.QUIC.Varint (DecodedVarint(..), decodeVarint)
import Data.Char (isDigit)
import Data.List (isPrefixOf, stripPrefix)
import Hyperdrive.QUIC.Frame (FrameError(..))
import Hyperdrive.QUIC.Packet
import Hyperdrive.QUIC.TransportParameters (TransportParameterError(..))
import Numeric (showHex)
import Ours
import Shim

data Verdict
  = Agree
  | Known String          -- ^ a known difference, named
  | Unexplained String    -- ^ what differed
  deriving (Eq, Show)

-- | Reasons with their numbers taken out, so like disagreements group.
general :: String -> String
general = map (\c -> if isDigit c then '#' else c)

------------------------------------------------------------------------
-- Frames

compareFrames :: ByteString -> Verdict
compareFrames bs = case (oursFrames bs, ngtcp2Frames bs) of
  (Left _, Left _) -> Agree
  (Right a, Right b)
    | a == b -> Agree
    | length a == length b, and (zipWith (\x y -> x == y || ackCut x y) a b) -> Known ackCutNote
    | otherwise -> known (differ a b)
  (Left e, Right recs)
    | general (frameErrorReason e) == "an ACK range below packet number #", any cutAck recs ->
        Known (ackCutNote ++ "; so a range past them that runs below 0 is not seen")
    | otherwise -> known ("we reject (" ++ general (frameErrorReason e) ++ "), ngtcp2 accepts")
  (Right recs, Left c) -> known ("we accept" ++ types recs ++ ", ngtcp2 rejects (" ++ show c ++ ")")
  where
    known k = maybe (Unexplained k) Known (knownFrames k)
    types recs = " [" ++ unwords [ "0x" ++ showHex (recType r) "" | r <- recs ] ++ "]"
    differ a b = case [ (x, y) | (x, y) <- zip a b, x /= y ] of
      (x, y) : _ -> "values differ: ours " ++ show x ++ ", ngtcp2's " ++ show y
      [] -> "frame counts differ: ours " ++ show (length a) ++ ", ngtcp2's " ++ show (length b)

-- | Each checked against ngtcp2 1.23.0's source: these are checks its
-- frame decoder leaves to its connection (lib/ngtcp2_conn.c).
-- | ngtcp2_pkt_decode_ack_frame keeps the first range and 32 more
-- (NGTCP2_MAX_ACK_RANGES), skipping the rest unchecked.
ackCutNote :: String
ackCutNote = "an ACK of more than 33 ranges: ngtcp2_pkt_decode_ack_frame keeps 33 (NGTCP2_MAX_ACK_RANGES + 1) and skips the rest unchecked"

-- | ngtcp2's ACK is ours cut to 33 ranges.
ackCut :: Rec -> Rec -> Bool
ackCut ours theirs =
  recType ours == recType theirs && recType ours `elem` [0x02, 0x03]
    && ecn ours == ecn theirs && length (ranges ours) > 66
    && take (2 + 66) (recFields ours) == take (2 + 66) (recFields theirs)
    && length (ranges theirs) == 66
  where
    ecn r = if recType r == 0x03 then drop (length (recFields r) - 3) (recFields r) else []
    ranges r = take (length (recFields r) - 2 - length (ecn r)) (drop 2 (recFields r))

-- | An ACK ngtcp2 read only the first 33 ranges of.
cutAck :: Rec -> Bool
cutAck r = recType r `elem` [0x02, 0x03]
  && length (recFields r) - 2 - (if recType r == 0x03 then 3 else 0) == 66

knownFrames :: String -> Maybe String
knownFrames k = lookup k
  [ ( "we reject (DATAGRAM, not negotiated), ngtcp2 accepts"
    , "DATAGRAM: ngtcp2's connection refuses it unless negotiated (conn_recv_pkt: longer than max_datagram_frame_size, which is 0); we refuse it in the decoder" )
  , ( "we reject (a stream count above #^##), ngtcp2 accepts"
    , "a stream count above 2^60: ngtcp2 checks in conn_recv_max_streams and conn_recv_streams_blocked_bidi/uni (against what it advertised, at most 2^60)" )
  , ( "we reject (Retire Prior To above the Sequence Number), ngtcp2 accepts"
    , "Retire Prior To above the Sequence Number: ngtcp2 checks in conn_recv_new_connection_id" ) ]

------------------------------------------------------------------------
-- Transport parameters

compareTransportParameters :: ByteString -> Verdict
compareTransportParameters bs = case (oursTransportParameters bs, ngtcp2TransportParameters bs) of
  (Left _, Left _) -> Agree
  (Right a, Right b)
    | a == b -> Agree
    | saturated a b -> Known "max_idle_timeout over 2^64 ns: ngtcp2 holds it in nanoseconds and saturates (ngtcp2_transport_params_decode_versioned)"
    | otherwise -> known ("values differ in fields " ++ show [ i | (i, x, y) <- zip3 [0 :: Int ..] (recFields a) (recFields b), x /= y ])
  (Left (TransportParameterError e), Right _) -> known ("we reject (" ++ general e ++ "), ngtcp2 accepts")
  (Right _, Left c) -> known ("we accept, ngtcp2 rejects (" ++ show c ++ ")" ++ alone)
  where
    known k = maybe (Unexplained k) Known (knownTransportParameters k)
    -- the parameters ngtcp2 rejects on their own
    alone = case splitParameters bs of
      Just ps -> " parameters " ++ show [ pid | (pid, raw) <- ps, isLeft (ngtcp2TransportParameters raw) ]
      Nothing -> ""
    isLeft = either (const True) (const False)

-- | The parameters of an encoding, each with its own encoding, if the
-- list is well formed.
splitParameters :: ByteString -> Maybe [(Word64, ByteString)]
splitParameters bs
  | B.null bs = Just []
  | otherwise = do
      (pid, i1) <- var bs 0
      (n, i2) <- var bs i1
      let end = i2 + fromIntegral n
      if end > B.length bs then Nothing else
        ((pid, B.take end bs) :) <$> splitParameters (B.drop end bs)
  where
    var b i = case decodeVarint b i of
      Decoded v j -> Just (v, j)
      Incomplete -> Nothing

-- | ngtcp2's field 5 is max_idle_timeout, held in nanoseconds.
saturated :: Rec -> Rec -> Bool
saturated a b = case (splitAt 5 (recFields a), splitAt 5 (recFields b)) of
  ((pa, ta : ra), (pb, _ : rb)) -> pa == pb && ra == rb && recBlobs a == recBlobs b && ta > maxBound `div` 1000000
  _ -> False

-- | Each checked against ngtcp2 1.23.0's source.
knownTransportParameters :: String -> Maybe String
knownTransportParameters k
  | "we reject (a duplicate parameter" `isPrefixOf` k =
      Just "duplicates: ngtcp2's decoder keeps the last; RFC 9000 Section 7.4 says SHOULD refuse, and we do"
  | k `elem` [ "we reject (no initial_source_connection_id), ngtcp2 accepts"
             , "we reject (no original_destination_connection_id from a server), ngtcp2 accepts"
             , "we reject (max_udp_payload_size below ####), ngtcp2 accepts"
             , "we reject (active_connection_id_limit below #), ngtcp2 accepts"
             , "we reject (a preferred_address from a server with a zero-length connection ID), ngtcp2 accepts" ] =
      Just "a required parameter or a lower limit: ngtcp2 checks in ngtcp2_conn_set_remote_transport_params and conn_client_validate_transport_params, not its decoder"
  | Just ids <- stripPrefix "we accept, ngtcp2 rejects (-216) parameters " k
  , [(ps, "")] <- reads ids :: [([Word64], String)]
  , not (null ps), all (`elem` [0x11, 0x20, 0x2ab2]) ps =
      Just "extensions ngtcp2 implements and validates (version_information, RFC 9368; max_datagram_frame_size, RFC 9221; grease_quic_bit, RFC 9287); we do not, and ignore them (RFC 9000 Section 7.4.2)"
  -- ours accepts it only when empty, so what ngtcp2 refuses is the length
  | k == "we accept, ngtcp2 rejects (-216) parameters [12]" =
      Just "disable_active_migration's zero length in two octets or more: ngtcp2's decode_zero_param takes only one; RFC 9000 Section 16 allows any"
  | otherwise = Nothing

------------------------------------------------------------------------
-- Headers

-- | Our parse of a packet at the start of a datagram, with 8-octet
-- connection IDs in short headers, against ngtcp2's header decoders.
compareHeaders :: ByteString -> Verdict
compareHeaders bs = case (oursHeader 8 bs, fmap normal (ngtcp2Header 8 bs)) of
  (Left _, Left _) -> Agree
  (Right a, Right b)
    | a == b -> Agree
    -- ngtcp2's header decoder stops a Retry after its connection IDs;
    -- the token and tag are ngtcp2_pkt_decode_retry's
    | recType a == 0x13, recType b == 0x13, take 2 (recBlobs a) == take 2 (recBlobs b) -> Agree
    | otherwise -> known ("values differ: ours " ++ show a ++ ", ngtcp2's " ++ show b)
  (Left d, Right r) -> known ("we discard (" ++ ourWhy d ++ "), ngtcp2 reads type 0x" ++ showHex (recType r) "")
  (Right r, Left c) -> known ("we read type 0x" ++ showHex (recType r) "" ++ ", ngtcp2 rejects (" ++ show c ++ ")")
  where
    known k = maybe (Unexplained k) Known (knownHeaders k)
    -- the long-form flag only, of ngtcp2's flags
    normal r = case recFields r of
      [n, v, flags, len] -> r { recFields = [n, v, flags .&. 1, len] }
      _ -> r
    ourWhy d = case parsePacket 8 bs 0 of
      OtherVersion _ _ _ -> "another version"
      VersionNegotiationReceived -> "Version Negotiation"
      _ -> show d

-- | Each checked against ngtcp2 1.23.0: its header decoders read only
-- the fields, and its connection makes the checks (lib/ngtcp2_conn.c).
knownHeaders :: String -> Maybe String
knownHeaders k
  | "we discard (Truncated)" `isPrefixOf` k =
      Just "the Length past the datagram, or a Retry with no room for its tag: ngtcp2_pkt_decode_hd_long does not check (its documentation says so); its connection does (pktlen < nread + hd.len; ngtcp2_pkt_decode_retry)"
  | "we discard (TooShortToSample)" `isPrefixOf` k =
      Just "too short to sample: ngtcp2 checks in decrypt_hp, needing the same 20 octets from the packet number"
  | "we discard (FixedBitZero)" `isPrefixOf` k =
      Just "a zero Fixed Bit: ngtcp2 flags it and refuses it in conn_verify_fixed_bit unless grease_quic_bit (RFC 9287) allows it"
  | "we discard (Version Negotiation)" `isPrefixOf` k =
      Just "Version Negotiation: ngtcp2 decodes it; a server never answers one (docs/quic-design.md, Q8)"
  | otherwise = Nothing
