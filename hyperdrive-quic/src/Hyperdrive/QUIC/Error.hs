-- | QUIC's transport error codes (RFC 9000, Section 20.1), carried in
-- CONNECTION_CLOSE frames of type 0x1c.
module Hyperdrive.QUIC.Error
  ( TransportError(..)
  , noError
  , internalError
  , connectionRefused
  , flowControlError
  , streamLimitError
  , streamStateError
  , finalSizeError
  , frameEncodingError
  , transportParameterError
  , connectionIdLimitError
  , protocolViolation
  , invalidToken
  , applicationError
  , cryptoBufferExceeded
  , keyUpdateError
  , aeadLimitReached
  , noViablePath
  , cryptoError
  ) where

import Data.Word (Word64, Word8)

newtype TransportError = TransportError Word64
  deriving (Eq, Ord, Show)

noError, internalError, connectionRefused, flowControlError, streamLimitError,
  streamStateError, finalSizeError, frameEncodingError, transportParameterError,
  connectionIdLimitError, protocolViolation, invalidToken, applicationError,
  cryptoBufferExceeded, keyUpdateError, aeadLimitReached, noViablePath :: TransportError
noError = TransportError 0x00
internalError = TransportError 0x01
connectionRefused = TransportError 0x02
flowControlError = TransportError 0x03
streamLimitError = TransportError 0x04
streamStateError = TransportError 0x05
finalSizeError = TransportError 0x06
frameEncodingError = TransportError 0x07
transportParameterError = TransportError 0x08
connectionIdLimitError = TransportError 0x09
protocolViolation = TransportError 0x0a
invalidToken = TransportError 0x0b
applicationError = TransportError 0x0c
cryptoBufferExceeded = TransportError 0x0d
keyUpdateError = TransportError 0x0e
aeadLimitReached = TransportError 0x0f
noViablePath = TransportError 0x10

-- | A TLS alert, as CRYPTO_ERROR's range: 0x0100 plus the alert
-- (RFC 9001 Section 4.8).
cryptoError :: Word8 -> TransportError
cryptoError alert = TransportError (0x0100 + fromIntegral alert)
