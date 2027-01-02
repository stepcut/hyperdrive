{-# LANGUAGE PatternSynonyms #-}
-- | HTTP/3's error codes (RFC 9114, Section 8.1) and QPACK's (RFC 9204,
-- Section 6), as QUIC carries them: the application's, in RESET_STREAM,
-- STOP_SENDING and CONNECTION_CLOSE.
module Hyperdrive.HTTP3.Error
  ( ErrorCode(..)
  , pattern NoError
  , pattern GeneralProtocolError
  , pattern InternalError
  , pattern StreamCreationError
  , pattern ClosedCriticalStream
  , pattern FrameUnexpected
  , pattern FrameError
  , pattern ExcessiveLoad
  , pattern IdError
  , pattern SettingsError
  , pattern MissingSettings
  , pattern RequestRejected
  , pattern RequestCancelled
  , pattern RequestIncomplete
  , pattern MessageError
  , pattern ConnectError
  , pattern VersionFallback
  , pattern DecompressionFailed
  , pattern EncoderStreamError
  , pattern DecoderStreamError
  , errorName
  ) where

import Data.Word (Word64)

-- | At most 2^62 - 1. Any value may come from a peer.
newtype ErrorCode = ErrorCode Word64
  deriving (Eq, Ord)

instance Show ErrorCode where
  showsPrec d e@(ErrorCode c) = case errorName e of
    Just n -> showString n
    Nothing -> showParen (d > 10) (showString "ErrorCode " . shows c)

pattern NoError, GeneralProtocolError, InternalError, StreamCreationError, ClosedCriticalStream,
  FrameUnexpected, FrameError, ExcessiveLoad, IdError, SettingsError, MissingSettings,
  RequestRejected, RequestCancelled, RequestIncomplete, MessageError, ConnectError,
  VersionFallback, DecompressionFailed, EncoderStreamError, DecoderStreamError :: ErrorCode
pattern NoError = ErrorCode 0x0100
pattern GeneralProtocolError = ErrorCode 0x0101
pattern InternalError = ErrorCode 0x0102
pattern StreamCreationError = ErrorCode 0x0103
pattern ClosedCriticalStream = ErrorCode 0x0104
pattern FrameUnexpected = ErrorCode 0x0105
pattern FrameError = ErrorCode 0x0106
pattern ExcessiveLoad = ErrorCode 0x0107
pattern IdError = ErrorCode 0x0108
pattern SettingsError = ErrorCode 0x0109
pattern MissingSettings = ErrorCode 0x010a
pattern RequestRejected = ErrorCode 0x010b
pattern RequestCancelled = ErrorCode 0x010c
pattern RequestIncomplete = ErrorCode 0x010d
pattern MessageError = ErrorCode 0x010e
pattern ConnectError = ErrorCode 0x010f
pattern VersionFallback = ErrorCode 0x0110
pattern DecompressionFailed = ErrorCode 0x0200
pattern EncoderStreamError = ErrorCode 0x0201
pattern DecoderStreamError = ErrorCode 0x0202

-- | The name the RFCs give a code.
errorName :: ErrorCode -> Maybe String
errorName e = case e of
  NoError -> Just "H3_NO_ERROR"
  GeneralProtocolError -> Just "H3_GENERAL_PROTOCOL_ERROR"
  InternalError -> Just "H3_INTERNAL_ERROR"
  StreamCreationError -> Just "H3_STREAM_CREATION_ERROR"
  ClosedCriticalStream -> Just "H3_CLOSED_CRITICAL_STREAM"
  FrameUnexpected -> Just "H3_FRAME_UNEXPECTED"
  FrameError -> Just "H3_FRAME_ERROR"
  ExcessiveLoad -> Just "H3_EXCESSIVE_LOAD"
  IdError -> Just "H3_ID_ERROR"
  SettingsError -> Just "H3_SETTINGS_ERROR"
  MissingSettings -> Just "H3_MISSING_SETTINGS"
  RequestRejected -> Just "H3_REQUEST_REJECTED"
  RequestCancelled -> Just "H3_REQUEST_CANCELLED"
  RequestIncomplete -> Just "H3_REQUEST_INCOMPLETE"
  MessageError -> Just "H3_MESSAGE_ERROR"
  ConnectError -> Just "H3_CONNECT_ERROR"
  VersionFallback -> Just "H3_VERSION_FALLBACK"
  DecompressionFailed -> Just "QPACK_DECOMPRESSION_FAILED"
  EncoderStreamError -> Just "QPACK_ENCODER_STREAM_ERROR"
  DecoderStreamError -> Just "QPACK_DECODER_STREAM_ERROR"
  _ -> Nothing
