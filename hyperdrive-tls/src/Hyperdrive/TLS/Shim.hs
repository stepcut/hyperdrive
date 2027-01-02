{-# LANGUAGE CApiFFI #-}
-- | The C shim over AWS-LC (cbits/hd_tls.c), as it is. Every call is
-- @unsafe@ but the handshake's step (docs/tls-design.md, T5): TLS 1.3's
-- step that answers the ClientHello takes 80 to 110 µs with AWS-LC's
-- default hybrid group, over the 100 µs an @unsafe@ call may hold its
-- capability (the spike, docs/tls-spike-design.md). Use "Hyperdrive.TLS".
module Hyperdrive.TLS.Shim
  ( Config
  , Session
    -- * Configuration
  , configNew
  , configSetCert
  , configSetAlpn
  , configSetGroups
  , configSetVersions
  , configSetCiphers
  , configSetCiphersuites
  , configSetKeyLog
  , p_configFree
    -- * Sessions
  , sessionNew
  , keyLogPending
  , keyLogTake
  , keyLogWiped
  , p_sessionFree
  , sessionError
  , handshake
  , feed
  , pendingOut
  , drain
  , readPlain
  , writePlain
  , writePlainMany
  , shutdown
  , keyUpdate
    -- * What was agreed
  , alpn
  , servername
  , version
  , cipher
  , keyGroup
  , peerSignatureAlgorithm
  , peerCertificates
  , resumable
    -- * QUIC
  , quicSetTransportParams
  , quicProvide
  , quicPending
  , quicTake
  , quicTakeKeys
  , quicTakenWiped
  , quicAlert
  , quicPeerTransportParams
  , quicPostHandshake
    -- * QUIC packet protection (cbits/hd_quic.c)
  , PacketKeys
  , quicKeysNew
  , quicKeysNext
  , p_quicKeysFree
  , quicHeaderMask
  , quicOpen
  , quicSeal
  , quicProtectHeader
  , quicInitialSecrets
  , quicRetryTag
  , quicHmacSha256
  , randBytes
  , quicKeysSecret
  , quicKeysExport
  ) where

import Data.Word (Word64, Word8)
import Foreign.C.ConstPtr (ConstPtr(..))
import Foreign.C.String (CString)
import Foreign.C.Types (CChar, CInt(..), CLong(..), CSize(..), CUInt(..))
import Foreign.Ptr (FunPtr, Ptr)

data Config
data Session

foreign import capi unsafe "hd_tls.h hd_tls_config_new"
  configNew :: CInt -> CInt -> CString -> CSize -> IO (Ptr Config)
foreign import capi unsafe "hd_tls.h hd_tls_config_set_cert"
  configSetCert :: Ptr Config -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> CString -> CSize -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_config_set_alpn"
  configSetAlpn :: Ptr Config -> Ptr Word8 -> CSize -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_config_set_groups"
  configSetGroups :: Ptr Config -> CString -> CString -> CSize -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_config_set_versions"
  configSetVersions :: Ptr Config -> CInt -> CInt -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_config_set_ciphers"
  configSetCiphers :: Ptr Config -> CString -> CString -> CSize -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_config_set_ciphersuites"
  configSetCiphersuites :: Ptr Config -> CString -> CString -> CSize -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_config_set_key_log"
  configSetKeyLog :: Ptr Config -> IO ()
foreign import capi unsafe "hd_tls.h hd_tls_key_log_pending"
  keyLogPending :: Ptr Session -> IO CSize
foreign import capi unsafe "hd_tls.h hd_tls_key_log_take"
  keyLogTake :: Ptr Session -> Ptr Word8 -> CSize -> IO CLong
foreign import capi unsafe "hd_tls.h hd_tls_key_log_wiped"
  keyLogWiped :: Ptr Session -> IO CInt
foreign import capi unsafe "hd_tls.h &hd_tls_config_free"
  p_configFree :: FunPtr (Ptr Config -> IO ())

foreign import capi unsafe "hd_tls.h hd_tls_new"
  sessionNew :: Ptr Config -> CString -> CSize -> IO (Ptr Session)
foreign import capi unsafe "hd_tls.h &hd_tls_free"
  p_sessionFree :: FunPtr (Ptr Session -> IO ())
foreign import capi unsafe "hd_tls.h hd_tls_error"
  sessionError :: Ptr Session -> IO (ConstPtr CChar)
foreign import capi safe "hd_tls.h hd_tls_handshake"
  handshake :: Ptr Session -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_feed"
  feed :: Ptr Session -> Ptr Word8 -> CSize -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_pending_out"
  pendingOut :: Ptr Session -> IO CLong
foreign import capi unsafe "hd_tls.h hd_tls_drain"
  drain :: Ptr Session -> Ptr Word8 -> CSize -> IO CLong
foreign import capi unsafe "hd_tls.h hd_tls_read"
  readPlain :: Ptr Session -> Ptr Word8 -> CSize -> IO CLong
foreign import capi unsafe "hd_tls.h hd_tls_write"
  writePlain :: Ptr Session -> Ptr Word8 -> CSize -> IO CLong
foreign import capi unsafe "hd_tls.h hd_tls_writev"
  writePlainMany :: Ptr Session -> Ptr (ConstPtr Word8) -> Ptr CSize -> CInt -> IO CLong
foreign import capi unsafe "hd_tls.h hd_tls_shutdown"
  shutdown :: Ptr Session -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_key_update"
  keyUpdate :: Ptr Session -> IO CInt

foreign import capi unsafe "hd_tls.h hd_tls_alpn"
  alpn :: Ptr Session -> Ptr CUInt -> IO (ConstPtr Word8)
foreign import capi unsafe "hd_tls.h hd_tls_servername"
  servername :: Ptr Session -> IO (ConstPtr CChar)
foreign import capi unsafe "hd_tls.h hd_tls_version"
  version :: Ptr Session -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_cipher"
  cipher :: Ptr Session -> IO (ConstPtr CChar)
foreign import capi unsafe "hd_tls.h hd_tls_group"
  keyGroup :: Ptr Session -> IO (ConstPtr CChar)
foreign import capi unsafe "hd_tls.h hd_tls_peer_signature_algorithm"
  peerSignatureAlgorithm :: Ptr Session -> IO CInt

foreign import capi unsafe "hd_tls.h hd_tls_resumable"
  resumable :: Ptr Session -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_peer_certificates"
  peerCertificates :: Ptr Session -> IO CInt

foreign import capi unsafe "hd_tls.h hd_tls_quic_set_transport_params"
  quicSetTransportParams :: Ptr Session -> Ptr Word8 -> CSize -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_quic_provide"
  quicProvide :: Ptr Session -> CInt -> Ptr Word8 -> CSize -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_quic_pending"
  quicPending :: Ptr Session -> IO CSize
foreign import capi unsafe "hd_tls.h hd_tls_quic_take"
  quicTake :: Ptr Session -> Ptr CInt -> Ptr Word8 -> CSize -> IO CLong
foreign import capi unsafe "hd_tls.h hd_tls_quic_take_keys"
  quicTakeKeys :: Ptr Session -> Ptr CInt -> Ptr CInt -> Ptr (Ptr PacketKeys) -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_quic_taken_wiped"
  quicTakenWiped :: Ptr Session -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_quic_alert"
  quicAlert :: Ptr Session -> IO CInt
foreign import capi unsafe "hd_tls.h hd_tls_quic_peer_transport_params"
  quicPeerTransportParams :: Ptr Session -> Ptr CSize -> IO (ConstPtr Word8)
foreign import capi safe "hd_tls.h hd_tls_quic_post_handshake"
  quicPostHandshake :: Ptr Session -> IO CInt

-- | QUIC packet-protection keys held in C (cbits/hd_quic.c).
data PacketKeys

foreign import capi unsafe "hd_quic.h hd_quic_keys_new"
  quicKeysNew :: CInt -> Ptr Word8 -> CSize -> IO (Ptr PacketKeys)
foreign import capi unsafe "hd_quic.h hd_quic_keys_next"
  quicKeysNext :: Ptr PacketKeys -> IO (Ptr PacketKeys)
foreign import capi unsafe "hd_quic.h &hd_quic_keys_free"
  p_quicKeysFree :: FunPtr (Ptr PacketKeys -> IO ())
foreign import capi unsafe "hd_quic.h hd_quic_hp_mask"
  quicHeaderMask :: Ptr PacketKeys -> Ptr Word8 -> CSize -> CSize -> Ptr Word8 -> IO CInt
foreign import capi unsafe "hd_quic.h hd_quic_open"
  quicOpen :: Ptr PacketKeys -> Word64 -> Ptr Word8 -> CSize -> CSize -> IO CLong
foreign import capi unsafe "hd_quic.h hd_quic_seal"
  quicSeal :: Ptr PacketKeys -> Word64 -> Ptr Word8 -> CSize -> CSize -> CSize -> IO CLong
foreign import capi unsafe "hd_quic.h hd_quic_protect_header"
  quicProtectHeader :: Ptr PacketKeys -> Ptr Word8 -> CSize -> CSize -> IO CInt
foreign import capi unsafe "hd_quic.h hd_quic_initial_secrets"
  quicInitialSecrets :: Ptr Word8 -> CSize -> Ptr Word8 -> Ptr Word8 -> IO CInt
foreign import capi unsafe "hd_quic.h hd_quic_retry_tag"
  quicRetryTag :: Ptr Word8 -> CSize -> Ptr Word8 -> IO CInt
foreign import capi unsafe "hd_quic.h hd_quic_hmac_sha256"
  quicHmacSha256 :: Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> Ptr Word8 -> IO CInt

-- | AWS-LC's generator: random octets, for the QUIC core's entropy (step
-- 4, part 4a-ii). Returns 1; AWS-LC aborts rather than fail.
foreign import capi unsafe "openssl/rand.h RAND_bytes"
  randBytes :: Ptr Word8 -> CSize -> IO CInt
foreign import capi unsafe "hd_quic.h hd_quic_keys_secret"
  quicKeysSecret :: Ptr PacketKeys -> Ptr Word8 -> IO CSize
foreign import capi unsafe "hd_quic.h hd_quic_keys_export"
  quicKeysExport :: Ptr PacketKeys -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO ()
