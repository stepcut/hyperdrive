-- | QUIC transport parameters (RFC 9000, Sections 7.3, 7.4, 18):
-- encoding ours, and decoding and validating the peer's
-- (docs/quic-design.md, Missing decisions 1). msquic's two decoding CVEs
-- and quinn's CVE-2026-31812 were in this code; every invalid value is
-- TRANSPORT_PARAMETER_ERROR here, with a test and a mutant.
module Hyperdrive.QUIC.TransportParameters
  ( TransportParameters(..)
  , defaultTransportParameters
  , Role(..)
  , TransportParameterError(..)
  , decodeTransportParameters
  , encodeTransportParameters
  , ConnectionIds(..)
  , checkConnectionIds
    -- * Identifiers (RFC 9000 Section 22.3)
  , idOriginalDestinationConnectionId, idMaxIdleTimeout, idStatelessResetToken
  , idMaxUdpPayloadSize, idInitialMaxData, idInitialMaxStreamDataBidiLocal
  , idInitialMaxStreamDataBidiRemote, idInitialMaxStreamDataUni
  , idInitialMaxStreamsBidi, idInitialMaxStreamsUni, idAckDelayExponent
  , idMaxAckDelay, idDisableActiveMigration, idPreferredAddress
  , idActiveConnectionIdLimit, idInitialSourceConnectionId
  , idRetrySourceConnectionId
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import qualified Data.Set as S
import Data.Word (Word64)
import Hyperdrive.QUIC.Varint

-- | Each parameter, with RFC 9000 Section 18.2's default when absent.
data TransportParameters = TransportParameters
  { tpOriginalDestinationConnectionId :: !(Maybe ByteString)
  , tpMaxIdleTimeout                  :: !Word64   -- ^ milliseconds; 0 is none
  , tpStatelessResetToken             :: !(Maybe ByteString)
  , tpMaxUdpPayloadSize               :: !Word64
  , tpInitialMaxData                  :: !Word64
  , tpInitialMaxStreamDataBidiLocal   :: !Word64
  , tpInitialMaxStreamDataBidiRemote  :: !Word64
  , tpInitialMaxStreamDataUni         :: !Word64
  , tpInitialMaxStreamsBidi           :: !Word64
  , tpInitialMaxStreamsUni            :: !Word64
  , tpAckDelayExponent                :: !Word64
  , tpMaxAckDelay                     :: !Word64   -- ^ milliseconds
  , tpDisableActiveMigration          :: !Bool
  , tpPreferredAddress                :: !(Maybe ByteString)  -- ^ as sent; we never offer one
  , tpActiveConnectionIdLimit         :: !Word64
  , tpInitialSourceConnectionId       :: !(Maybe ByteString)
  , tpRetrySourceConnectionId         :: !(Maybe ByteString)
  } deriving (Eq, Show)

defaultTransportParameters :: TransportParameters
defaultTransportParameters = TransportParameters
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
  , tpInitialSourceConnectionId = Nothing
  , tpRetrySourceConnectionId = Nothing
  }

-- | Who sent the parameters.
data Role = Client | Server
  deriving (Eq, Show)

-- | A TRANSPORT_PARAMETER_ERROR, and why.
newtype TransportParameterError = TransportParameterError String
  deriving (Eq, Show)

idOriginalDestinationConnectionId, idMaxIdleTimeout, idStatelessResetToken,
  idMaxUdpPayloadSize, idInitialMaxData, idInitialMaxStreamDataBidiLocal,
  idInitialMaxStreamDataBidiRemote, idInitialMaxStreamDataUni,
  idInitialMaxStreamsBidi, idInitialMaxStreamsUni, idAckDelayExponent,
  idMaxAckDelay, idDisableActiveMigration, idPreferredAddress,
  idActiveConnectionIdLimit, idInitialSourceConnectionId,
  idRetrySourceConnectionId :: Word64
idOriginalDestinationConnectionId = 0x00
idMaxIdleTimeout = 0x01
idStatelessResetToken = 0x02
idMaxUdpPayloadSize = 0x03
idInitialMaxData = 0x04
idInitialMaxStreamDataBidiLocal = 0x05
idInitialMaxStreamDataBidiRemote = 0x06
idInitialMaxStreamDataUni = 0x07
idInitialMaxStreamsBidi = 0x08
idInitialMaxStreamsUni = 0x09
idAckDelayExponent = 0x0a
idMaxAckDelay = 0x0b
idDisableActiveMigration = 0x0c
idPreferredAddress = 0x0d
idActiveConnectionIdLimit = 0x0e
idInitialSourceConnectionId = 0x0f
idRetrySourceConnectionId = 0x10

-- | The peer's parameters, validated.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.4
-- # An endpoint MUST treat receipt of a transport parameter with an
-- # invalid value as a connection error of type
-- # TRANSPORT_PARAMETER_ERROR.
decodeTransportParameters :: Role -> ByteString -> Either TransportParameterError TransportParameters
decodeTransportParameters sender bs = go 0 S.empty defaultTransportParameters >>= present
  where
    len = B.length bs
    invalid = Left . TransportParameterError
    go i seen tp
      | i >= len = Right tp
      | otherwise = do
          (pid, i1) <- var i "an identifier cut short"
          (n, i2) <- var i1 "a length cut short"
          if n > fromIntegral (len - i2) then invalid "a value cut short" else do
            let value = BU.unsafeTake (fromIntegral n) (BU.unsafeDrop i2 bs)
                next = i2 + fromIntegral n
            -- = https://www.rfc-editor.org/rfc/rfc9000#section-7.4
            -- # An endpoint SHOULD treat receipt of
            -- # duplicate transport parameters as a connection error of type
            -- # TRANSPORT_PARAMETER_ERROR.
            if pid `S.member` seen then invalid ("a duplicate parameter " ++ show pid) else do
              tp' <- parameter pid value tp
              go next (S.insert pid seen) tp'
    var at reason = case decodeVarint bs at of
      Incomplete -> invalid reason
      Decoded v k -> Right (v, k)

    parameter pid value tp
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
      -- # A server MUST
      -- # treat receipt of any of these transport parameters as a connection
      -- # error of type TRANSPORT_PARAMETER_ERROR.
      | sender == Client && pid `elem` [idOriginalDestinationConnectionId, idPreferredAddress, idRetrySourceConnectionId, idStatelessResetToken]
        = invalid ("a server-only parameter from a client: " ++ show pid)
      | pid == idOriginalDestinationConnectionId = cid >>= \c -> pure tp { tpOriginalDestinationConnectionId = Just c }
      | pid == idMaxIdleTimeout = int >>= \v -> pure tp { tpMaxIdleTimeout = v }
      | pid == idStatelessResetToken =
          if B.length value /= 16 then invalid "a stateless reset token not 16 octets"
          else pure tp { tpStatelessResetToken = Just value }
      | pid == idMaxUdpPayloadSize = int >>= \v ->
          if v < 1200 then invalid "max_udp_payload_size below 1200" else pure tp { tpMaxUdpPayloadSize = v }
      | pid == idInitialMaxData = int >>= \v -> pure tp { tpInitialMaxData = v }
      | pid == idInitialMaxStreamDataBidiLocal = int >>= \v -> pure tp { tpInitialMaxStreamDataBidiLocal = v }
      | pid == idInitialMaxStreamDataBidiRemote = int >>= \v -> pure tp { tpInitialMaxStreamDataBidiRemote = v }
      | pid == idInitialMaxStreamDataUni = int >>= \v -> pure tp { tpInitialMaxStreamDataUni = v }
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-4.6
      -- # If either is received, the connection MUST be closed
      -- # immediately with a connection error of type TRANSPORT_PARAMETER_ERROR
      -- # if the offending value was received in a transport parameter or of
      -- # type FRAME_ENCODING_ERROR if it was received in a frame; see
      -- # Section 10.2.
      | pid == idInitialMaxStreamsBidi = int >>= \v ->
          if v > maxStreams then invalid "initial_max_streams_bidi above 2^60" else pure tp { tpInitialMaxStreamsBidi = v }
      | pid == idInitialMaxStreamsUni = int >>= \v ->
          if v > maxStreams then invalid "initial_max_streams_uni above 2^60" else pure tp { tpInitialMaxStreamsUni = v }
      | pid == idAckDelayExponent = int >>= \v ->
          if v > 20 then invalid "ack_delay_exponent above 20" else pure tp { tpAckDelayExponent = v }
      | pid == idMaxAckDelay = int >>= \v ->
          if v >= 16384 then invalid "max_ack_delay of 2^14 or more" else pure tp { tpMaxAckDelay = v }
      | pid == idDisableActiveMigration =
          if B.null value then pure tp { tpDisableActiveMigration = True }
          else invalid "disable_active_migration with a value"
      | pid == idPreferredAddress = preferredAddress >> pure tp { tpPreferredAddress = Just value }
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
      -- # An
      -- # endpoint that receives a value less than 2 MUST close the
      -- # connection with an error of type TRANSPORT_PARAMETER_ERROR.
      | pid == idActiveConnectionIdLimit = int >>= \v ->
          if v < 2 then invalid "active_connection_id_limit below 2" else pure tp { tpActiveConnectionIdLimit = v }
      | pid == idInitialSourceConnectionId = cid >>= \c -> pure tp { tpInitialSourceConnectionId = Just c }
      | pid == idRetrySourceConnectionId = cid >>= \c -> pure tp { tpRetrySourceConnectionId = Just c }
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-7.4.2
      -- # An endpoint MUST ignore transport parameters that it does
      -- # not support.
      | otherwise = pure tp
      where
        -- an integer value is one variable-length integer, filling the value
        int = case decodeVarint value 0 of
          Decoded v k | k == B.length value -> Right v
          _ -> invalid ("parameter " ++ show pid ++ " is not one integer")
        -- IPv4 address and port (6 octets), IPv6 address and port (18),
        -- the Connection ID Length, the Connection ID, the reset token (16);
        -- found missing by the differential test against ngtcp2
        --
        -- = https://www.rfc-editor.org/rfc/rfc9000#section-18.2
        -- # A client MUST
        -- # treat a violation of these requirements as a connection error of
        -- # type TRANSPORT_PARAMETER_ERROR.
        preferredAddress
          | B.length value < 25 = invalid "a preferred_address cut short"
          | n == 0 = invalid "a preferred_address with a zero-length connection ID"
          | n > 20 = invalid "a preferred_address with a connection ID over 20 octets"
          | B.length value /= 41 + n = invalid "a preferred_address of the wrong length"
          | otherwise = Right ()
          where n = fromIntegral (B.index value 24) :: Int
        cid
          | B.length value > 20 = invalid ("parameter " ++ show pid ++ ": a connection ID over 20 octets")
          | otherwise = Right value

    -- = https://www.rfc-editor.org/rfc/rfc9000#section-7.3
    -- # An endpoint MUST treat the absence of the
    -- # initial_source_connection_id transport parameter from either endpoint
    -- # or the absence of the original_destination_connection_id transport
    -- # parameter from the server as a connection error of type
    -- # TRANSPORT_PARAMETER_ERROR.
    present tp
      | tpInitialSourceConnectionId tp == Nothing = invalid "no initial_source_connection_id"
      | sender == Server && tpOriginalDestinationConnectionId tp == Nothing = invalid "no original_destination_connection_id from a server"
      -- a server with a zero-length connection ID must not send one
      -- (Section 18.2; the client's check is cited at preferredAddress)
      | tpPreferredAddress tp /= Nothing && tpInitialSourceConnectionId tp == Just B.empty =
          invalid "a preferred_address from a server with a zero-length connection ID"
      | otherwise = Right tp

maxStreams :: Word64
maxStreams = 0x1000000000000000

-- | The connection IDs the parameters must match: those of the Initial
-- packets (and the Retry, if one was sent).
data ConnectionIds = ConnectionIds
  { cidPeerInitialSource :: !ByteString           -- ^ the Source Connection ID of the peer's first Initial
  , cidOriginalDestination :: !(Maybe ByteString) -- ^ for a client checking a server: its first Destination Connection ID
  , cidRetrySource :: !(Maybe ByteString)         -- ^ for a client checking a server: the Retry's Source Connection ID, if any
  } deriving (Eq, Show)

-- | Whether the peer's parameters match the connection IDs used.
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
checkConnectionIds :: Role -> ConnectionIds -> TransportParameters -> Either TransportParameterError ()
checkConnectionIds sender ids tp
  | tpInitialSourceConnectionId tp /= Just (cidPeerInitialSource ids) = bad "initial_source_connection_id does not match"
  | sender == Server && tpOriginalDestinationConnectionId tp /= cidOriginalDestination ids = bad "original_destination_connection_id does not match"
  | sender == Server && tpRetrySourceConnectionId tp /= cidRetrySource ids = bad "retry_source_connection_id does not match the Retry, or its presence or absence"
  | otherwise = Right ()
  where bad = Left . TransportParameterError

-- | Our parameters, each once, followed by any extra (reserved)
-- parameters given; integers in their shortest encoding.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.4
-- # An endpoint MUST NOT send a parameter more than once in a given
-- # transport parameters extension.
encodeTransportParameters :: TransportParameters -> [(Word64, ByteString)] -> ByteString
encodeTransportParameters tp extra = B.concat (map one (ours ++ extra))
  where
    one (pid, value) = B.concat [encodeVarint pid, encodeVarint (fromIntegral (B.length value)), value]
    int pid f d = [ (pid, encodeVarint (f tp)) | f tp /= d ]
    bytes pid f = [ (pid, v) | Just v <- [f tp] ]
    ours = concat
      [ bytes idOriginalDestinationConnectionId tpOriginalDestinationConnectionId
      , int idMaxIdleTimeout tpMaxIdleTimeout 0
      , bytes idStatelessResetToken tpStatelessResetToken
      , int idMaxUdpPayloadSize tpMaxUdpPayloadSize 65527
      , int idInitialMaxData tpInitialMaxData 0
      , int idInitialMaxStreamDataBidiLocal tpInitialMaxStreamDataBidiLocal 0
      , int idInitialMaxStreamDataBidiRemote tpInitialMaxStreamDataBidiRemote 0
      , int idInitialMaxStreamDataUni tpInitialMaxStreamDataUni 0
      , int idInitialMaxStreamsBidi tpInitialMaxStreamsBidi 0
      , int idInitialMaxStreamsUni tpInitialMaxStreamsUni 0
      , int idAckDelayExponent tpAckDelayExponent 3
      , int idMaxAckDelay tpMaxAckDelay 25
      , [ (idDisableActiveMigration, B.empty) | tpDisableActiveMigration tp ]
      , bytes idPreferredAddress tpPreferredAddress
      , int idActiveConnectionIdLimit tpActiveConnectionIdLimit 2
      , bytes idInitialSourceConnectionId tpInitialSourceConnectionId
      , bytes idRetrySourceConnectionId tpRetrySourceConnectionId ]
