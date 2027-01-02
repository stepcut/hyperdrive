{-# LANGUAGE OverloadedStrings #-}
-- | TLS for hyperdrive over AWS-LC (docs/tls-design.md): configurations
-- and sessions that are freed when no longer referenced (on every path,
-- exceptions included), errors as values, ciphertext and plaintext
-- through buffers. A session is not safe to use from two threads at
-- once (T1, T5); a configuration is.
module Hyperdrive.TLS
  ( -- * Configuration
    Role(..)
  , Version(..)
  , ConfigSettings(..)
  , defaultConfigSettings
  , Config
  , newConfig
  , openSessions
  , TLSError(..)
    -- * Sessions
  , Session
  , newSession
  , freeSession
  , Step(..)
  , handshake
  , feed
  , takeOutput
  , pendingOutput
  , Received(..)
  , receive
  , send
  , sendMany
  , closeNotify
  , keyUpdate
  , Agreed(..)
  , agreed
  , resumable
    -- * QUIC
  , quicSetTransportParams
  , quicProvide
  , keepKeyLog
  , keyLogTake
  , keyLogWiped
  , quicTake
  , quicTakeKeys
  , quicTakenWiped
  , quicAlert
  , quicPeerTransportParams
  , quicPostHandshake
  ) where

import Data.ByteString (ByteString)
import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.Word (Word16, Word8)
import Foreign.C.ConstPtr (ConstPtr(..))
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt)
import Foreign.ForeignPtr (ForeignPtr, finalizeForeignPtr, newForeignPtr, withForeignPtr)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek, pokeElemOff)
import qualified Hyperdrive.TLS.Shim as C
import Hyperdrive.TLS.QUIC (PacketKeys, adoptPacketKeys)

data Role = Server | Client
  deriving (Eq, Show)

data Version = TLS12 | TLS13
  deriving (Eq, Ord, Show)

versionCode :: Version -> CInt
versionCode TLS12 = 0x0303
versionCode TLS13 = 0x0304

-- | A configuration: one for each listener (or each test client).
data ConfigSettings = ConfigSettings
  { csRole        :: !Role
  , csQuic        :: !Bool                         -- ^ TLS 1.3 only, for QUIC
  , csCertificate :: !(Maybe (ByteString, ByteString))
    -- ^ the certificate chain (leaf first) and the key, as PEM; required
    -- for a server; an encrypted key is refused
  , csALPN        :: ![ByteString]
    -- ^ a server's protocols in its order of preference, or a client's offer
  , csGroups      :: !(Maybe ByteString)
    -- ^ key-exchange groups, colon-separated (@X25519MLKEM768:X25519:P-256@);
    -- 'Nothing': AWS-LC's default
  , csVersions    :: !(Version, Version)           -- ^ the lowest and the highest
  , csCiphers     :: !(Maybe ByteString)
    -- ^ TLS 1.2's ciphers; 'Nothing': ECDHE with AEAD only (T2). Only a
    -- test client should set this.
  , csCiphersuites :: !(Maybe ByteString)
    -- ^ TLS 1.3's suites, colon-separated (@TLS_AES_128_GCM_SHA256@);
    -- 'Nothing': all three, AES first on machines with AES instructions.
    -- For tests, which pin each suite in turn.
  } deriving (Show)

defaultConfigSettings :: Role -> ConfigSettings
defaultConfigSettings role = ConfigSettings
  { csRole = role
  , csQuic = False
  , csCertificate = Nothing
  , csALPN = []
  , csGroups = Just "X25519MLKEM768:X25519:P-256"
  , csVersions = (TLS12, TLS13)
  , csCiphers = Nothing
  , csCiphersuites = Nothing
  }

-- | The C configuration, and how many of its sessions are open: made
-- and not yet freed with 'freeSession'.
data Config = Config !(ForeignPtr C.Config) !(IORef Int)

-- | What the library said went wrong.
newtype TLSError = TLSError String
  deriving (Eq, Show)

errorCap :: Int
errorCap = 256

-- a call that fills an error buffer; its message on failure
withError :: (CString -> IO CInt) -> IO (Either TLSError ())
withError call = allocaBytes errorCap $ \buf -> do
  r <- call buf
  if r == 0 then pure (Right ()) else Left . TLSError <$> peekCString buf

-- | Check and load a configuration.
newConfig :: ConfigSettings -> IO (Either TLSError Config)
newConfig cs = allocaBytes errorCap $ \err -> do
  p <- C.configNew (if csRole cs == Server then 1 else 0) (if csQuic cs then 1 else 0) err (fromIntegral errorCap)
  if p == nullPtr then Left . TLSError <$> peekCString err else do
    fp <- newForeignPtr C.p_configFree p
    -- = https://www.rfc-editor.org/rfc/rfc7301#section-3.1
    -- # The "extension_data" field of the
    -- # ("application_layer_protocol_negotiation(16)") extension SHALL
    -- # contain a "ProtocolNameList" value.
    -- = https://www.rfc-editor.org/rfc/rfc7301#section-3.1
    -- # Empty strings
    -- # MUST NOT be included and byte strings MUST NOT be truncated.
    let alpnWire = B.concat [ B.cons (fromIntegral (B.length a)) a | a <- csALPN cs ]
        bad = any (\a -> B.null a || B.length a > 255) (csALPN cs)
    r <- withForeignPtr fp $ \c -> runAll
      [ case (csRole cs, csCertificate cs) of
          (_, Just (chain, key)) ->
            BU.unsafeUseAsCStringLen chain $ \(cp, cl) -> BU.unsafeUseAsCStringLen key $ \(kp, kl) ->
              withError (\e -> C.configSetCert c (castPtr cp) (fromIntegral cl) (castPtr kp) (fromIntegral kl) e (fromIntegral errorCap))
          (Server, Nothing) -> pure (Left (TLSError "a server needs a certificate and a key"))
          (Client, Nothing) -> pure (Right ())
      , if bad then pure (Left (TLSError "an ALPN protocol is empty or longer than 255 octets"))
        else if B.null alpnWire then pure (Right ())
        else BU.unsafeUseAsCStringLen alpnWire $ \(ap, al) -> do
          ok <- C.configSetAlpn c (castPtr ap) (fromIntegral al)
          pure (if ok == 0 then Right () else Left (TLSError "ALPN list too long"))
      , case csGroups cs of
          Nothing -> pure (Right ())
          Just g -> B.useAsCString g $ \gp -> withError (\e -> C.configSetGroups c gp e (fromIntegral errorCap))
      , let (lo, hi) = csVersions cs
        in if lo > hi || (csQuic cs && lo < TLS13) then pure (Left (TLSError "versions out of order, or below TLS 1.3 for QUIC"))
           else do ok <- C.configSetVersions c (versionCode lo) (versionCode hi)
                   pure (if ok == 0 then Right () else Left (TLSError "versions"))
      , case csCiphers cs of
          Nothing -> pure (Right ())
          Just l -> B.useAsCString l $ \lp -> withError (\e -> C.configSetCiphers c lp e (fromIntegral errorCap))
      , case csCiphersuites cs of
          Nothing -> pure (Right ())
          Just l -> B.useAsCString l $ \lp -> withError (\e -> C.configSetCiphersuites c lp e (fromIntegral errorCap))
      ]
    open <- newIORef 0
    pure (Config fp open <$ r)
  where
    runAll [] = pure (Right ())
    runAll (a : rest) = a >>= either (pure . Left) (const (runAll rest))

-- | A session; its configuration is kept alive with it.
-- | The C session, its configuration, the buffer 'receive' reads into
-- (one record's worth, reused until a record large enough to keep it
-- whole takes it), and whether 'freeSession' has freed it.
data Session = Session !(ForeignPtr C.Session) !Config !(IORef (ForeignPtr Word8)) !(IORef Bool)

-- | A new session: for a client, the server's name (SNI); the bound on
-- ciphertext received and not yet processed (T1).
newSession :: Config -> Maybe ByteString -> Int -> IO Session
newSession cfg@(Config cfp open) name maxBuffered = withForeignPtr cfp $ \c -> do
  p <- maybe ($ nullPtr) B.useAsCString name $ \np -> C.sessionNew c np (fromIntegral maxBuffered)
  if p == nullPtr then ioError (userError "TLS session: out of memory") else do
    fp <- newForeignPtr C.p_sessionFree p
    scratch <- BI.mallocByteString recordSize >>= newIORef
    freed <- newIORef False
    atomicModifyIORef' open (\n -> (n + 1, ()))
    pure (Session fp cfg scratch freed)

-- | Frees the session now (its secrets wiped), not when the collector
-- finds it: a QUIC server's at confirmation, any session at the end of
-- its connection (space-leak review L-5, L-6). Freeing it again does
-- nothing; using it after throws.
freeSession :: Session -> IO ()
freeSession (Session fp (Config _ open) _ freed) = do
  first <- atomicModifyIORef' freed (\f -> (True, not f))
  when first $ do
    finalizeForeignPtr fp
    atomicModifyIORef' open (\n -> (n - 1, ()))

-- | The configuration's sessions made and not yet freed with
-- 'freeSession' (those the collector frees are still counted): for
-- tests that a connection's end frees its session.
openSessions :: Config -> IO Int
openSessions (Config _ open) = readIORef open

withSession :: Session -> (Ptr C.Session -> IO a) -> IO a
withSession (Session fp (Config cfp _) _ freed) act = do
  f <- readIORef freed
  when f $ ioError (userError "TLS session: used after it was freed")
  -- the configuration's ALPN list is read by a callback during the
  -- handshake: alive for every call
  withForeignPtr cfp $ \_ -> withForeignPtr fp act

lastError :: Ptr C.Session -> IO TLSError
lastError s = TLSError <$> (C.sessionError s >>= peekCString . unConstPtr)

data Step = Done | WantInput
  deriving (Eq, Show)

-- | One step of the handshake (a @safe@ call). Anything it leaves to
-- send is in 'takeOutput'.
handshake :: Session -> IO (Either TLSError Step)
handshake sess = withSession sess $ \s -> do
  r <- C.handshake s
  case r of
    0 -> pure (Right Done)
    1 -> pure (Right WantInput)
    _ -> Left <$> lastError s

-- | Ciphertext received; refused beyond the session's bound.
feed :: Session -> ByteString -> IO (Either TLSError ())
feed sess bs = withSession sess $ \s -> BU.unsafeUseAsCStringLen bs $ \(p, n) -> do
  r <- C.feed s (castPtr p) (fromIntegral n)
  if r == 0 then pure (Right ()) else Left <$> lastError s

pendingOutput :: Session -> IO Int
pendingOutput sess = withSession sess $ \s -> fromIntegral <$> C.pendingOut s

-- | All the ciphertext waiting to be sent (handshake messages, records,
-- alerts, a reply to a KeyUpdate).
takeOutput :: Session -> IO ByteString
takeOutput sess = withSession sess $ \s -> do
  n <- fromIntegral <$> C.pendingOut s
  if n == 0 then pure B.empty
    else BI.createAndTrim n $ \p -> fromIntegral <$> C.drain s p (fromIntegral n)

-- | The most plaintext one record holds.
recordSize :: Int
recordSize = 16384

data Received
  = Plain !ByteString      -- ^ plaintext
  | NeedInput              -- ^ none until more ciphertext is fed
  | PeerClosed             -- ^ the peer's close_notify
  | ReceiveFailed !TLSError -- ^ an alert may be waiting in 'takeOutput'
  deriving (Eq, Show)

-- | At most the given number of octets of plaintext (one record at a
-- time, so at most 16 KiB).
--
-- It reads into the session's buffer, so a call that finds nothing
-- allocates nothing (a fresh 16 KiB each call was most of what HTTP/2
-- over TLS allocated a request): a small record is copied out, one of at
-- least half the buffer keeps it, and the session takes a new one.
receive :: Session -> Int -> IO Received
receive sess@(Session _ _ scratchRef _) cap = withSession sess $ \s -> do
  scratch <- readIORef scratchRef
  let size = min cap recordSize
  n <- withForeignPtr scratch $ \p -> C.readPlain s p (fromIntegral size)
  case n of
    _ | n > 0 -> if fromIntegral n * 2 < size
                   then pure (Plain (B.copy (BI.BS scratch (fromIntegral n))))
                   else do
                     BI.mallocByteString recordSize >>= writeIORef scratchRef
                     pure (Plain (BI.BS scratch (fromIntegral n)))
    0 -> pure NeedInput
    -2 -> pure PeerClosed
    _ -> ReceiveFailed <$> lastError s

-- | Encrypt all of it; the ciphertext is in 'takeOutput'.
send :: Session -> ByteString -> IO (Either TLSError ())
send sess bs = withSession sess $ \s -> BU.unsafeUseAsCStringLen bs $ \(p, n) ->
  if n == 0 then pure (Right ()) else do
    r <- C.writePlain s (castPtr p) (fromIntegral n)
    if fromIntegral r == n then pure (Right ()) else Left <$> lastError s

-- | Encrypt all of the pieces, gathered into records of up to 16 KiB (a
-- record each would cost its header, tag and sealing for every small
-- piece); the ciphertext is in 'takeOutput'.
sendMany :: Session -> [ByteString] -> IO (Either TLSError ())
sendMany sess pieces = withSession sess $ \s ->
  allocaArray count $ \ps -> allocaArray count $ \ls -> do
    let go !_ [] = do
          r <- C.writePlainMany s ps ls (fromIntegral count)
          if fromIntegral r == total then pure (Right ()) else Left <$> lastError s
        go i (b : bs) = BU.unsafeUseAsCStringLen b $ \(p, n) -> do
          pokeElemOff ps i (ConstPtr (castPtr p))
          pokeElemOff ls i (fromIntegral n)
          go (i + 1) bs
    go 0 pieces
  where
    count = length pieces
    total = sum (map B.length pieces)

-- | Queue close_notify (T6).
closeNotify :: Session -> IO (Either TLSError ())
closeNotify sess = withSession sess $ \s -> do
  r <- C.shutdown s
  if r == 0 then pure (Right ()) else Left <$> lastError s

-- | Ask the peer for a key update (TLS 1.3; for tests).
keyUpdate :: Session -> IO (Either TLSError ())
keyUpdate sess = withSession sess $ \s -> do
  r <- C.keyUpdate s
  if r == 0 then pure (Right ()) else Left <$> lastError s

data Agreed = Agreed
  { agreedVersion    :: !Version
  , agreedCipher     :: !ByteString
  , agreedGroup      :: !ByteString
  , agreedALPN       :: !(Maybe ByteString)
  , agreedServerName :: !(Maybe ByteString)
  , agreedPeerSignatureAlgorithm :: !Word16   -- ^ for a client: the server's signature
  , agreedPeerCertificates :: !Int             -- ^ for a client: the certificates the server sent
  } deriving (Eq, Show)

-- | What the handshake agreed.
agreed :: Session -> IO Agreed
agreed sess = withSession sess $ \s -> do
  v <- C.version s
  c <- C.cipher s >>= B.packCString . unConstPtr
  g <- C.keyGroup s >>= B.packCString . unConstPtr
  a <- alloca $ \lp -> do
    ConstPtr p <- C.alpn s lp
    n <- peek lp
    if p == nullPtr || n == 0 then pure Nothing else Just <$> B.packCStringLen (castPtr p, fromIntegral n)
  ConstPtr np <- C.servername s
  sn <- if np == nullPtr then pure Nothing else Just <$> B.packCString np
  sig <- C.peerSignatureAlgorithm s
  certs <- C.peerCertificates s
  pure (Agreed (if v == 0x0304 then TLS13 else TLS12) c g a sn (fromIntegral sig) (fromIntegral certs))

-- | For a client: whether the server gave it a way to resume the session
-- (for tests: a server here never does, T7).
resumable :: Session -> IO Bool
resumable sess = withSession sess $ fmap (/= 0) . C.resumable

------------------------------------------------------------------------------
-- QUIC
------------------------------------------------------------------------------

quicSetTransportParams :: Session -> ByteString -> IO (Either TLSError ())
quicSetTransportParams sess bs = withSession sess $ \s -> BU.unsafeUseAsCStringLen bs $ \(p, n) -> do
  r <- C.quicSetTransportParams s (castPtr p) (fromIntegral n)
  if r == 0 then pure (Right ()) else Left <$> lastError s

-- | Handshake octets received at a QUIC encryption level (0 Initial, 1
-- Handshake, 2 1-RTT). Step the handshake after each.
quicProvide :: Session -> Int -> ByteString -> IO (Either TLSError ())
quicProvide sess level bs = withSession sess $ \s -> BU.unsafeUseAsCStringLen bs $ \(p, n) -> do
  r <- C.quicProvide s (fromIntegral level) (castPtr p) (fromIntegral n)
  if r == 0 then pure (Right ()) else Left <$> lastError s

-- | Handshake octets to send, by level, lowest first. Each level's are
-- taken into a string of their own length: a flight can be longer than
-- any buffer fixed beforehand (a long certificate chain; coverage audit
-- TLS-Q1).
quicTake :: Session -> IO [(Int, ByteString)]
quicTake sess = withSession sess $ \s -> alloca $ \lp -> do
  let loop acc = do
        len <- C.quicPending s
        if len == 0 then pure (reverse acc) else do
          b <- BI.create (fromIntegral len) $ \buf -> do
            n <- C.quicTake s lp buf len
            -- defensive: nothing runs between the two calls, so the
            -- length taken is the length waiting
            when (fromIntegral n /= len) $ ioError (userError "quicTake: not the length waiting")
          l <- peek lp
          loop ((fromIntegral l, b) : acc)
  loop []

-- | The packet keys made from the secrets the handshake has given since
-- last asked, oldest first: the QUIC level (0 Initial, 1 Handshake, 2
-- 1-RTT), whether for writing, and the keys. The secrets stay in C and
-- are wiped as they are taken (docs/quic-design.md, step 2, choice C).
quicTakeKeys :: Session -> IO (Either TLSError [(Int, Bool, PacketKeys)])
quicTakeKeys sess = withSession sess $ \s -> alloca $ \lp -> alloca $ \wp -> alloca $ \kp -> do
  let loop acc = do
        r <- C.quicTakeKeys s lp wp kp
        if r == 0 then pure (Right (reverse acc))
        else if r < 0 then Left <$> lastError s
        else do
          l <- peek lp
          w <- peek wp
          mk <- peek kp >>= adoptPacketKeys
          case mk of
            Just k -> loop ((fromIntegral l, w == 1, k) : acc)
            Nothing -> Left <$> lastError s
  loop []

-- | From now on the secrets of every session of this configuration are
-- kept for 'keyLogTake'. Who has them reads all that the connection
-- carries, and can change it: for finding faults only.
keepKeyLog :: Config -> IO ()
keepKeyLog (Config cfp _) = withForeignPtr cfp C.configSetKeyLog

-- | The secrets that the handshake has made since last asked, as lines
-- of the NSS key log format, each with its newline: none without
-- 'keepKeyLog'. They are wiped in C as they are taken, and nothing wipes
-- what is given here.
keyLogTake :: Session -> IO ByteString
keyLogTake sess = withSession sess $ \s -> do
  len <- C.keyLogPending s
  if len == 0 then pure B.empty else
    BI.create (fromIntegral len) $ \buf -> do
      n <- C.keyLogTake s buf len
      -- defensive, as 'quicTake' is
      when (fromIntegral n /= len) $ ioError (userError "keyLogTake: not the length waiting")

-- | For the tests only: whether the key log's buffer in C holds nothing.
keyLogWiped :: Session -> IO Bool
keyLogWiped sess = withSession sess $ fmap (/= 0) . C.keyLogWiped

-- | For the tests only: whether every secret taken has been wiped.
quicTakenWiped :: Session -> IO Bool
quicTakenWiped sess = withSession sess $ fmap (/= 0) . C.quicTakenWiped

-- | The alert TLS asked QUIC to send in its place (RFC 9001 Section
-- 4.8), if any.
quicAlert :: Session -> IO (Maybe Word8)
quicAlert sess = withSession sess $ \s -> do
  a <- C.quicAlert s
  pure (if a < 0 then Nothing else Just (fromIntegral a))

-- | The peer's transport parameters as it sent them; empty until the
-- handshake has them.
quicPeerTransportParams :: Session -> IO ByteString
quicPeerTransportParams sess = withSession sess $ \s -> alloca $ \lp -> do
  ConstPtr p <- C.quicPeerTransportParams s lp
  n <- peek lp
  if p == nullPtr || n == 0 then pure B.empty else B.packCStringLen (castPtr p, fromIntegral n)

-- | Handshake octets provided after the handshake is done (1-RTT
-- CRYPTO: NewSessionTicket, or a KeyUpdate, which QUIC forbids): only
-- this reads them, since 'handshake' then returns at once.
quicPostHandshake :: Session -> IO (Either TLSError ())
quicPostHandshake sess = withSession sess $ \s -> do
  r <- C.quicPostHandshake s
  if r == 0 then pure (Right ()) else Left <$> lastError s

