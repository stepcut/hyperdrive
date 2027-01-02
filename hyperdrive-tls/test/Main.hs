{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
-- | hyperdrive-tls against itself: a client and a server session in one
-- process, ciphertext passed between them (docs/tls-design.md, T10).
module Main (main) where

import Control.Exception (IOException, catch)
import Data.ByteString (ByteString)
import Data.Maybe (isJust)
import Data.Word (Word16, Word8)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.IORef (modifyIORef, newIORef, readIORef)
import GHC.Conc (getAllocationCounter)
import Data.List (sort)
import Hyperdrive.TLS.QUIC (Suite(..), newPacketKeys, packetKeysSecret)
import Hyperdrive.TLS
import PacketProtectionTests (open, packetProtectionTests, seal)
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, run)
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

main :: IO ()
main = do
 rfc9001 <- readFile "test/data/rfc9001.txt"
 defaultMain $ testGroup "hyperdrive-tls"
  [ packetProtectionTests rfc9001
  , testProperty "handshakes: each key, each version" (once prop_handshakes)
  , testProperty "a certificate chain" (once prop_chain)
  , testProperty "a key file with the curve's parameters first" (once prop_ecParameters)
  , testProperty "configurations refused" (once prop_configErrors)
  , testProperty "ALPN" (once prop_alpn)
  , testProperty "groups, in the server's order" (once prop_groups)
  , testProperty "versions and ciphers refused" (once prop_refused)
  , testProperty "no session tickets (T7)" (once prop_noTickets)
  , testProperty "data both ways, ciphertext cut anywhere" prop_data
  , testProperty "pieces gathered into records" prop_gathered
  , testProperty "close_notify is the end, not an error" (once prop_close)
  , testProperty "a session freed: counted, freed once, unusable after (L-5)" (once prop_free)
  , testProperty "garbage after the handshake: an error and an alert" (once prop_garbage)
  , testProperty "input buffered beyond the bound is refused" (once prop_bound)
  , testProperty "receive reuses its buffer: nothing waiting, or a small record, allocates little" (once prop_receiveAllocation)
  , testProperty "a client's KeyUpdate is answered" (once prop_keyUpdate)
  , testProperty "the server's name (SNI)" (once prop_sni)
  , testProperty "nothing in common: a no_application_protocol alert" (once prop_noProtocolAlert)
  , testProperty "TLS 1.1 refused with protocol_version" (once prop_tls11)
  , testProperty "no compression: DEFLATE alone refused, null chosen" (once prop_noCompression)
  , testProperty "TLS 1.2 with ECDHE-RSA-AES128-GCM-SHA256 over P-256 (RFC 9113 9.2.2)" (once prop_h2Mandatory)
  , testProperty "no SHA-1 signatures: a TLS 1.2 client offering only ECDSA+SHA1 or RSA+SHA1, or no signature algorithms, is refused (RFC 9155)" (once prop_noSha1)
  , testProperty "no client certificates: TLS 1.2's flight has no CertificateRequest (T2, T7; T-1)" (once prop_noCertificateRequest)
  , testProperty "no client certificates in QUIC either: no CertificateRequest at the Handshake level (T2, T7)" (once prop_quicNoCertificateRequest)
  , testProperty "a flight over 64 KiB over TCP, TLS 1.2 and 1.3, taken whole (TLS-Q1)" (once prop_longChain)
  , testProperty "QUIC: the handshake by level, keys agreeing, secrets wiped" (once prop_quic)
  , testProperty "QUIC: a flight over 64 KiB, a long certificate chain, taken whole (coverage audit TLS-Q1)" (once prop_quicLongFlight)
  , testProperty "QUIC: each side reads the other's transport parameters" (once prop_quicPeerParams)
  , testProperty "QUIC: the key log: the keys' own secrets, wiped in C once taken; none unless asked for" (once prop_quicKeyLog)
  , testProperty "QUIC: no ALPN in common, alert 120 for QUIC to send" (once prop_quicAlpnAlert)
  , testProperty "QUIC: each TLS 1.3 suite, chosen by the server" (once prop_quicSuites)
  , testProperty "QUIC: a KeyUpdate after the handshake, refused with unexpected_message" (once prop_quicKeyUpdate)
  ]

------------------------------------------------------------------------------
-- helpers
------------------------------------------------------------------------------

load :: FilePath -> IO ByteString
load f = B.readFile ("test/data/" ++ f)

server :: FilePath -> FilePath -> IO ConfigSettings
server cert key = do
  c <- load cert
  k <- load key
  pure (defaultConfigSettings Server) { csCertificate = Just (c, k), csALPN = ["h2", "http/1.1"] }

-- a client offering P-384 as browsers do: in TLS 1.2 an ECDSA
-- certificate's curve must be one the client offers (a P-384 certificate
-- with only P-256 offered fails with BAD_ECC_CERT)
client :: ConfigSettings
client = (defaultConfigSettings Client) { csALPN = ["h2", "http/1.1"], csGroups = Just "X25519MLKEM768:X25519:P-256:P-384" }

config :: ConfigSettings -> IO Config
config cs = newConfig cs >>= either (fail . show) pure

-- | A finished handshake: the server session, the client session, and
-- what the server sent after its last step.
data Pair = Pair { pServer :: Session, pClient :: Session, pAfter :: ByteString }

handshakePair :: ConfigSettings -> ConfigSettings -> Maybe ByteString -> IO (Either TLSError Pair)
handshakePair scs ccs name = fmap fst <$> handshakePairWith 65536 scs ccs name

-- | The same, the client's input bound given; with the lengths of what
-- the server sent at each step, newest first.
handshakePairWith :: Int -> ConfigSettings -> ConfigSettings -> Maybe ByteString -> IO (Either TLSError (Pair, [Int]))
handshakePairWith bound scs ccs name = do
  sc <- config scs
  cc <- config ccs
  s <- newSession sc Nothing 65536
  c <- newSession cc name bound
  outs <- newIORef []
  let go :: Int -> Bool -> Bool -> ByteString -> IO (Either TLSError (Pair, [Int]))
      go n sDone cDone sent
        | sDone && cDone = Right . (,) (Pair s c sent) <$> readIORef outs
        | n > 20 = pure (Left (TLSError "the handshake does not finish"))
        | otherwise = do
            rc <- if cDone then pure (Right Done) else handshake c
            co <- takeOutput c
            fc <- if B.null co then pure (Right ()) else feed s co
            rs <- if sDone then pure (Right Done) else handshake s
            so <- takeOutput s
            modifyIORef outs (B.length so :)
            fs <- if B.null so then pure (Right ()) else feed c so
            case (rc, rs, fc, fs) of
              (Left e, _, _, _) -> pure (Left e)
              (_, Left e, _, _) -> pure (Left e)
              (_, _, Left e, _) -> pure (Left e)
              (_, _, _, Left e) -> pure (Left e)
              (Right a, Right b, _, _) ->
                -- what the server sent in the step that finished its handshake
                let sDone' = b == Done
                in go (n + 1) sDone' (a == Done) (if sDone' && not sDone then so else sent)
  go 0 False False B.empty

pairOrFail :: ConfigSettings -> ConfigSettings -> IO Pair
pairOrFail s c = handshakePair s c (Just "localhost") >>= either (fail . show) pure

-- | Ciphertext from one session into the other, in pieces of these sizes.
pass :: Session -> Session -> [Int] -> IO ()
pass from to cuts = do
  out <- takeOutput from
  let pieces = chop (cycle (filter (> 0) cuts ++ [maxBound])) out
  mapM_ (\p -> feed to p >>= either (fail . show) pure) pieces
  where
    chop _ b | B.null b = []
    chop (k : ks) b = B.take k b : chop ks (B.drop k b)
    chop [] b = [b]

-- | All the plaintext a session has.
receiveAll :: Session -> IO (ByteString, Received)
receiveAll s = go []
  where
    go acc = receive s 16384 >>= \r -> case r of
      Plain b -> go (b : acc)
      other -> pure (B.concat (reverse acc), other)

------------------------------------------------------------------------------
-- the properties
------------------------------------------------------------------------------

-- | A session's 16 KiB receive buffer is reused: a receive that finds
-- nothing allocates almost nothing, and a small record's plaintext is
-- copied out of it (an allocation of its own size), not handed over with
-- a new buffer made (docs/tls-design.md, "a buffer for each session";
-- coverage audit). 1,000 receives with nothing waiting, and 400 small
-- records (all the input bound holds at once), each under 1 MB, against
-- the 16 and 6.5 MB a buffer per call would cost.
prop_receiveAllocation :: Property
prop_receiveAllocation = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  p <- pairOrFail scs client
  _ <- receiveAll (pServer p)
  let measure act = do
        start <- getAllocationCounter
        r <- act
        end <- getAllocationCounter
        pure (start - end, r)
  (idle, _) <- measure (mapM_ (const (receive (pServer p) 16384)) [1 .. 1000 :: Int])
  mapM_ (const (send (pClient p) (B.replicate 100 0x61) >>= either (fail . show) pure)) [1 .. 400 :: Int]
  pass (pClient p) (pServer p) []
  (small, got) <- measure (mapM (const (receive (pServer p) 16384)) [1 .. 400 :: Int])
  pure $ counterexample (show (idle, small)) $
    idle < 1000000 .&&. small < 1000000
      .&&. got === replicate 400 (Plain (B.replicate 100 0x61))

prop_free :: Property
prop_free = ioProperty $ do
  cc <- config client
  a <- newSession cc (Just "localhost") 65536
  b <- newSession cc (Just "localhost") 65536
  two <- openSessions cc
  freeSession a
  freeSession a
  one' <- openSessions cc
  used <- (Right <$> handshake a) `catch` \(e :: IOException) -> pure (Left (show e))
  stillUsable <- handshake b
  freeSession b
  none <- openSessions cc
  pure $ conjoin
    [ counterexample "two open, then one, freed twice" ((two, one') === (2, 1))
    , counterexample "used after it was freed" (either (const True) (const False) used)
    , counterexample "the other unaffected" (stillUsable === Right WantInput)
    , none === 0 ]

prop_handshakes :: Property
prop_handshakes = ioProperty $ do
  results <- mapM one [ (k, v) | k <- ["ec", "p384", "rsa"], v <- [TLS12, TLS13] ]
  -- an Ed25519 key loads; AWS-LC's client, as browsers, does not accept
  -- its signatures unless asked, so no handshake with it here
  ed <- server "ed25519.pem" "ed25519.key" >>= newConfig
  pure (conjoin results .&&. counterexample "an Ed25519 key loads" (either (const False) (const True) ed))
  where
    one (k, v) = do
      scs <- server (k ++ ".pem") (k ++ ".key")
      p <- handshakePair scs client { csVersions = (v, v) } (Just "localhost") >>= either (fail . ((show (k, v) ++ ": ") ++) . show) pure
      a <- agreed (pServer p)
      ca <- agreed (pClient p)
      pure $ counterexample (show (k, v, a, ca)) $
        agreedVersion a === v
        .&&. agreedGroup a === (if v == TLS13 then "X25519MLKEM768" else "X25519")
        .&&. property (agreedCipher a `elem` aead)
        .&&. agreedALPN a === Just "h2"
        -- the signature follows from the key's type (T3)
        .&&. agreedPeerSignatureAlgorithm ca === signature k v
    aead = [ "TLS_AES_128_GCM_SHA256", "TLS_AES_256_GCM_SHA384", "TLS_CHACHA20_POLY1305_SHA256"
           , "ECDHE-ECDSA-AES128-GCM-SHA256", "ECDHE-RSA-AES128-GCM-SHA256" ]
    -- in TLS 1.2 the ECDSA code points do not tie the curve to the hash
    signature k v = case k of
      "ec" -> 0x0403       -- ecdsa_secp256r1_sha256
      "p384" | v == TLS13 -> 0x0503  -- ecdsa_secp384r1_sha384
             | otherwise -> 0x0403
      _ -> 0x0804 :: Word16 -- rsa_pss_rsae_sha256

prop_chain :: Property
prop_chain = ioProperty $ do
  scs <- server "chain.pem" "leaf.key"
  r <- handshakePair scs client (Just "localhost") >>= traverse (agreed . pClient)
  -- the leaf and the CA, both sent
  pure (fmap agreedPeerCertificates r === Right 2)

-- | The curve's parameters in a block of their own before the key, and the
-- key in its older form, as @openssl ecparam -genkey@ writes them and the
-- quic-interop-runner has them: the block is skipped.
prop_ecParameters :: Property
prop_ecParameters = ioProperty $ do
  scs <- server "ec.pem" "ec-parameters.key"
  r <- handshakePair scs client (Just "localhost") >>= traverse (agreed . pClient)
  pure (fmap agreedPeerCertificates r === Right 1)

prop_configErrors :: Property
prop_configErrors = ioProperty $ do
  good <- server "ec.pem" "ec.key"
  mismatch <- server "ec.pem" "other.key"
  encrypted <- server "ec.pem" "encrypted.key"
  garbage <- pure (defaultConfigSettings Server) { csCertificate = Just ("not a certificate", "not a key") }
  results <- mapM (\(name, cs) -> (,) name <$> newConfig cs)
    [ ("a key that is not the certificate's", mismatch)
    , ("an encrypted key", encrypted)
    , ("garbage", garbage)
    , ("no certificate", defaultConfigSettings Server)
    , ("an empty ALPN protocol", client { csALPN = [""] })
    , ("an empty ALPN protocol, for a server", good { csALPN = ["h2", ""] })
    , ("TLS 1.2 for QUIC", client { csQuic = True })
    , ("an unknown group", client { csGroups = Just "nosuchgroup" }) ]
  pure $ conjoin [ counterexample name (either (const True) (const False) r) | (name, r) <- results ]

-- = https://www.rfc-editor.org/rfc/rfc7301#section-3.2
-- # In that case, the server SHOULD select the most
-- # highly preferred protocol that it supports and that is also
-- # advertised by the client.
prop_alpn :: Property
prop_alpn = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  let with ss offer = do
        r <- handshakePair ss client { csALPN = offer } Nothing
        traverse (agreed . pServer) r
  both <- with scs ["h2", "http/1.1"]
  backwards <- with scs ["http/1.1", "h2"]
  h1 <- with scs ["http/1.1"]
  none <- with scs []
  h3 <- with scs ["h3"]
  h1only <- with scs { csALPN = ["http/1.1"] } ["h2", "http/1.1"]
  noServerAlpn <- with scs { csALPN = [] } ["h2", "http/1.1"]
  pure $ conjoin
    [ counterexample "both: h2" (fmap agreedALPN both === Right (Just "h2"))
    , counterexample "the server's order, not the client's" (fmap agreedALPN backwards === Right (Just "h2"))
    , counterexample "http/1.1 alone" (fmap agreedALPN h1 === Right (Just "http/1.1"))
    , counterexample "no ALPN: the handshake completes" (fmap agreedALPN none === Right Nothing)
    , counterexample "nothing in common: no_application_protocol" (either (const True) (const False) h3)
    , counterexample "a server without h2" (fmap agreedALPN h1only === Right (Just "http/1.1"))
    , counterexample "a server without ALPN: none agreed" (fmap agreedALPN noServerAlpn === Right Nothing) ]

prop_groups :: Property
prop_groups = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  x <- handshakePair scs { csGroups = Just "X25519" } client Nothing >>= traverse (agreed . pServer)
  order <- handshakePair scs { csGroups = Just "P-256:X25519" } client { csGroups = Just "X25519:P-256" } Nothing
           >>= traverse (agreed . pServer)
  pure $ fmap agreedGroup x === Right "X25519" .&&. fmap agreedGroup order === Right "P-256"

prop_refused :: Property
prop_refused = ioProperty $ do
  scs <- server "rsa.pem" "rsa.key"
  versions <- handshakePair scs { csVersions = (TLS13, TLS13) } client { csVersions = (TLS12, TLS12) } Nothing
  -- a TLS 1.2 client with no ECDHE and AEAD cipher: refused, even for
  -- HTTP/1.1 (T2)
  weak <- handshakePair scs client { csVersions = (TLS12, TLS12), csCiphers = Just "ECDHE-RSA-AES128-SHA", csALPN = ["http/1.1"] } Nothing
  pure $ counterexample "versions" (either (const True) (const False) versions)
    .&&. counterexample "weak ciphers" (either (const True) (const False) weak)

-- no ticket (TLS 1.3, or 1.2), and no TLS 1.2 session ID kept: the
-- client is given no way to resume (T7)
prop_noTickets :: Property
prop_noTickets = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  rs <- mapM (\v -> do
          p <- pairOrFail scs client { csVersions = (v, v) }
          -- a ticket is read after the handshake, as data is
          _ <- receiveAll (pClient p)
          (,) v <$> resumable (pClient p)) [TLS12, TLS13]
  pure (rs === [(TLS12, False), (TLS13, False)])

prop_data :: Property
prop_data =
  forAll (listOf1 (B.pack <$> listOf (choose (0, 255)))) $ \chunks ->
  forAll (listOf (choose (1, 40000))) $ \cuts ->
  forAll (elements [TLS12, TLS13]) $ \v -> monadicIO $ do
    scs <- run (server "ec.pem" "ec.key")
    p <- run (pairOrFail scs client { csVersions = (v, v) })
    let msg = B.concat chunks
    run (mapM_ (\b -> send (pClient p) b >>= either (fail . show) pure) chunks)
    run (pass (pClient p) (pServer p) cuts)
    (got, end) <- run (receiveAll (pServer p))
    -- and back
    run (send (pServer p) msg >>= either (fail . show) pure)
    run (pass (pServer p) (pClient p) (reverse cuts))
    (back, _) <- run (receiveAll (pClient p))
    assert (got == msg && end == NeedInput && back == msg)

-- pieces gathered into records: the ciphertext as long as one 'send' of
-- them joined (every record full but the last), and the same plaintext
prop_gathered :: Property
prop_gathered =
  forAll (capped 50000 <$> listOf piece) $ \pieces ->
  forAll (elements [TLS12, TLS13]) $ \v -> monadicIO $ do
    scs <- run (server "ec.pem" "ec.key")
    p <- run (pairOrFail scs client { csVersions = (v, v) })
    q <- run (pairOrFail scs client { csVersions = (v, v) })
    run (sendMany (pServer p) pieces >>= either (fail . show) pure)
    run (send (pServer q) (B.concat pieces) >>= either (fail . show) pure)
    gathered <- run (pendingOutput (pServer p))
    joined <- run (pendingOutput (pServer q))
    run (pass (pServer p) (pClient p) [])
    (got, end) <- run (receiveAll (pClient p))
    assert (gathered == joined && got == B.concat pieces && end == NeedInput)
  where
    piece = do
      n <- frequency [(6, choose (0, 20)), (3, choose (21, 3000)), (1, choose (16000, 40000))]
      B.pack <$> vectorOf n (choose (0, 255))
    capped room (b : bs) | B.length b <= room = b : capped (room - B.length b) bs
    capped _ _ = []

prop_close :: Property
prop_close = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  p <- pairOrFail scs client
  _ <- send (pClient p) "last"
  _ <- closeNotify (pClient p)
  pass (pClient p) (pServer p) []
  r <- receiveAll (pServer p)
  pure (r === ("last", PeerClosed))

prop_garbage :: Property
prop_garbage = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  p <- pairOrFail scs client
  -- an application-data record that does not decrypt
  _ <- feed (pServer p) (B.pack ([0x17, 0x03, 0x03, 0x00, 0x20] ++ replicate 32 0x41))
  r <- receive (pServer p) 16384
  alert <- takeOutput (pServer p)
  pure $ counterexample (show r) (case r of { ReceiveFailed _ -> True; _ -> False })
    .&&. counterexample "an alert to send" (not (B.null alert))

prop_bound :: Property
prop_bound = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  sc <- config scs
  s <- newSession sc Nothing 100
  a <- feed s (B.replicate 100 0x16)
  b <- feed s (B.replicate 1 0x16)
  pure (a === Right () .&&. counterexample (show b) (either (const True) (const False) b))

-- A KeyUpdate goes with its sender's next write (AWS-LC: "The next call
-- to |SSL_write| will cause the message to be sent"); the one that
-- answers it too, as RFC 8446 allows ("prior to sending its next
-- Application Data record")
prop_keyUpdate :: Property
prop_keyUpdate = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  p <- pairOrFail scs client { csVersions = (TLS13, TLS13) }
  _ <- keyUpdate (pClient p) >>= either (fail . show) pure
  _ <- send (pClient p) "before"
  pass (pClient p) (pServer p) []
  (r, _) <- receiveAll (pServer p)
  _ <- send (pServer p) "after"
  withReply <- takeOutput (pServer p)
  _ <- send (pServer p) "after"
  plain <- takeOutput (pServer p)
  _ <- feed (pClient p) (withReply <> plain)
  (back, _) <- receiveAll (pClient p)
  -- and the client's new keys are understood
  _ <- send (pClient p) "more"
  pass (pClient p) (pServer p) []
  (more, _) <- receiveAll (pServer p)
  pure $ r === "before"
    .&&. counterexample "the reply goes with the next record" (B.length withReply > B.length plain)
    .&&. back === "afterafter" .&&. more === "more"

-- = https://www.rfc-editor.org/rfc/rfc9113#section-9.2
-- # The TLS implementation MUST support the Server Name Indication (SNI)
-- # [TLS-EXT] extension to TLS.
prop_sni :: Property
prop_sni = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  r <- handshakePair scs client (Just "example.test") >>= traverse (agreed . pServer)
  pure (fmap agreedServerName r === Right (Just "example.test"))

-- | A server session given one ClientHello: the result of its step and
-- what it sends back.
serverAnswer :: ConfigSettings -> ByteString -> IO (Either TLSError (), ByteString)
serverAnswer scs hello = do
  s <- config scs >>= \c -> newSession c Nothing 65536
  r <- feed s hello >>= either (pure . Left) (const (fmap (const ()) <$> handshake s))
  (,) r <$> takeOutput s

-- | The description of the fatal alert that starts this output, if it is one.
fatalAlert :: ByteString -> Maybe Word8
fatalAlert out
  | B.length out >= 7, B.index out 0 == 0x15, B.index out 5 == 2 = Just (B.index out 6)
  | otherwise = Nothing

-- | A ClientHello in a record, built by hand: a version, cipher suites,
-- compression methods, and for TLS 1.2's ECDHE the groups P-256, point
-- formats, and the signatures of the test keys.
rawHello :: Word16 -> [Word16] -> [Word8] -> ByteString
rawHello version suites compressions = rawHelloSigning version suites compressions [0x0403, 0x0804]

-- | The same, offering these signature algorithms.
rawHelloSigning :: Word16 -> [Word16] -> [Word8] -> [Int] -> ByteString
rawHelloSigning version suites compressions sigs = rawHelloWith version suites compressions (Just sigs)

-- | The same, with no signature_algorithms extension for Nothing.
rawHelloWith :: Word16 -> [Word16] -> [Word8] -> Maybe [Int] -> ByteString
rawHelloWith version suites compressions msigs = B.pack (record 0x16 handshakeMsg)
  where
    handshakeMsg = 1 : u24 (length body) ++ body
    body = u16 (fromIntegral version) ++ replicate 32 0x2a ++ [0]
        ++ u16 (2 * length suites) ++ concatMap (u16 . fromIntegral) suites
        ++ fromIntegral (length compressions) : compressions
        ++ u16 (length exts) ++ exts
    exts = ext 0x000a (u16 2 ++ u16 0x0017)                  -- supported_groups: P-256
        ++ ext 0x000b [1, 0]                                  -- ec_point_formats: uncompressed
        ++ maybe [] (\sigs -> ext 0x000d (u16 (2 * length sigs) ++ concatMap u16 sigs)) msigs
    ext t d = u16 t ++ u16 (length d) ++ d
    record t b = [t, 0x03, 0x01] ++ u16 (length b) ++ b
    u16, u24 :: Int -> [Word8]
    u16 n = [fromIntegral (n `div` 256), fromIntegral n]
    u24 n = [fromIntegral (n `div` 65536), fromIntegral (n `div` 256), fromIntegral n]

-- = https://www.rfc-editor.org/rfc/rfc7301#section-3.2
-- # In the event that the server supports no
-- # protocols that the client advertises, then the server SHALL respond
-- # with a fatal "no_application_protocol" alert.
prop_noProtocolAlert :: Property
prop_noProtocolAlert = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  c <- config client { csALPN = ["h3"] } >>= \cc -> newSession cc (Just "localhost") 65536
  _ <- handshake c
  hello <- takeOutput c
  (r, out) <- serverAnswer scs hello
  pure $ counterexample (show (r, B.take 8 out)) $
    either (const True) (const False) r .&&. fatalAlert out === Just 120

-- = https://www.rfc-editor.org/rfc/rfc9113#section-9.2
-- # Implementations of HTTP/2 MUST use TLS version 1.2 [TLS12] or higher
-- # for HTTP/2 over TLS.
prop_tls11 :: Property
prop_tls11 = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  -- TLS 1.1, no supported_versions extension; ECDHE-ECDSA-AES128-SHA,
  -- which TLS 1.1 can use
  (r, out) <- serverAnswer scs (rawHello 0x0302 [0xc009] [0])
  pure $ counterexample (show (r, B.take 8 out)) $
    either (const True) (const False) r .&&. fatalAlert out === Just 70

-- = https://www.rfc-editor.org/rfc/rfc9113#section-9.2.1
-- # A deployment of HTTP/2 over TLS 1.2 MUST disable compression.
prop_noCompression :: Property
prop_noCompression = ioProperty $ do
  scs <- server "ec.pem" "ec.key"
  let suite = 0xc02b  -- ECDHE-ECDSA-AES128-GCM-SHA256
  (deflateOnly, out1) <- serverAnswer scs (rawHello 0x0303 [suite] [1])
  (both, out2) <- serverAnswer scs (rawHello 0x0303 [suite] [1, 0])
  -- the ServerHello: record (5), handshake header (4), version (2),
  -- random (32), the session ID's length and itself, the suite (2), then
  -- the compression method
  let sid = fromIntegral (B.index out2 43)
      method = B.index out2 (44 + sid + 2)
  pure $ counterexample (show (deflateOnly, B.take 8 out1)) (either (const True) (const False) deflateOnly)
    .&&. counterexample (show (both, B.take 8 out2)) (both === Right () .&&. B.index out2 5 === 2 .&&. method === 0)

-- = https://www.rfc-editor.org/rfc/rfc9113#section-9.2.2
-- # To avoid this
-- # problem, which causes TLS handshake failures, deployments of HTTP/2
-- # that use TLS 1.2 MUST support TLS_ECDHE_RSA_WITH_AES_128_GCM_SHA256
-- # [TLS-ECDHE] with the P-256 elliptic curve [RFC8422].
-- RFC 9155 deprecates SHA-1 in TLS 1.2's signatures; with only
-- ecdsa_sha1 (0x0203) offered, nothing can be signed: refused
prop_noSha1 :: Property
prop_noSha1 = ioProperty $ do
  ec <- server "ec.pem" "ec.key"
  rsa <- server "rsa.pem" "rsa.key"
  -- ECDHE-ECDSA-AES128-GCM-SHA256 and ECDHE-RSA-AES128-GCM-SHA256:
  -- ecdsa_sha1 (0x0203) and rsa_pkcs1_sha1 (0x0201) refused, their
  -- SHA-256 forms (0x0403, 0x0401) chosen
  let check scs suite sha1Alg sha256Alg = do
        (sha1, out) <- serverAnswer scs (rawHelloSigning 0x0303 [suite] [0] [sha1Alg])
        (sha256, _) <- serverAnswer scs (rawHelloSigning 0x0303 [suite] [0] [sha256Alg])
        pure $ counterexample (show (sha1Alg, sha1, B.take 8 out, sha256)) $
          either (const True) (const False) sha1 .&&. isJust (fatalAlert out) .&&. sha256 === Right ()
  -- a client with no signature_algorithms extension: RFC 5246 Section
  -- 7.4.1.4.1 has the server take SHA-1 as the client's choice, which
  -- RFC 9155 forbids; AWS-LC takes it and finds nothing in common with
  -- our list: refused (Fable's review of the TLS batch, GAP-2)
  let none scs suite = do
        (r, out) <- serverAnswer scs (rawHelloWith 0x0303 [suite] [0] Nothing)
        pure $ counterexample (show (r, B.take 8 out)) $
          either (const True) (const False) r .&&. isJust (fatalAlert out)
  conjoin <$> sequence [ check ec 0xc02b 0x0203 0x0403, check rsa 0xc02f 0x0201 0x0401
                       , none ec 0xc02b, none rsa 0xc02f ]

-- | The server asks for no client certificate (T2, T7): its TLS 1.2
-- flight, in the clear, is ServerHello, Certificate, ServerKeyExchange
-- and ServerHelloDone, with no CertificateRequest (13). TLS 1.3 encrypts
-- its CertificateRequest, but the setting that would send it is the
-- configuration's, shared by both versions.
prop_noCertificateRequest :: Property
prop_noCertificateRequest = ioProperty $ do
  ec <- server "ec.pem" "ec.key"
  rsa <- server "rsa.pem" "rsa.key"
  (r1, out1) <- serverAnswer ec (rawHelloSigning 0x0303 [0xc02b] [0] [0x0403])
  (r2, out2) <- serverAnswer rsa (rawHelloSigning 0x0303 [0xc02f] [0] [0x0401])
  pure $ r1 === Right () .&&. r2 === Right ()
    .&&. handshakeTypes out1 === [2, 11, 12, 14] .&&. handshakeTypes out2 === [2, 11, 12, 14]
  where
    -- the handshake messages' types in records of type 22, which may
    -- carry several messages or part of one
    handshakeTypes = handshakeMessages . B.concat . records
    records b
      | B.length b < 5 = []
      | otherwise =
          let len = fromIntegral (B.index b 3) * 256 + fromIntegral (B.index b 4)
              body = B.take len (B.drop 5 b)
          in [ body | B.index b 0 == 22 ] ++ records (B.drop (5 + len) b)

-- | The types of the handshake messages in a stream of them.
handshakeMessages :: ByteString -> [Word8]
handshakeMessages b
  | B.length b < 4 = []
  | otherwise =
      let len = fromIntegral (B.index b 1) * 65536 + fromIntegral (B.index b 2) * 256 + fromIntegral (B.index b 3)
      in B.index b 0 : handshakeMessages (B.drop (4 + len) b)

prop_h2Mandatory :: Property
prop_h2Mandatory = ioProperty $ do
  scs <- server "rsa.pem" "rsa.key"
  r <- handshakePair scs client { csVersions = (TLS12, TLS12), csCiphers = Just "ECDHE-RSA-AES128-GCM-SHA256", csGroups = Just "P-256" } Nothing
       >>= traverse (agreed . pServer)
  pure $ fmap (\a -> (agreedCipher a, agreedGroup a, agreedALPN a)) r
    === Right ("ECDHE-RSA-AES128-GCM-SHA256", "P-256", Just "h2")

-- | QUIC sessions over TLS 1.3, each with its transport parameters set.
quicSessions :: ConfigSettings -> ConfigSettings -> ByteString -> ByteString -> IO (Session, Session)
quicSessions scs ccs sp cp = do
  sc <- config scs { csQuic = True, csVersions = (TLS13, TLS13) }
  cc <- config ccs { csQuic = True, csVersions = (TLS13, TLS13) }
  s <- newSession sc Nothing 65536
  c <- newSession cc (Just "localhost") 65536
  quicSetTransportParams s sp >>= either (fail . show) pure
  quicSetTransportParams c cp >>= either (fail . show) pure
  pure (s, c)

-- | The handshake between QUIC sessions: each level's octets handed over,
-- the receiver stepped after each; the levels used, newest first, and
-- each side's last answer.
quicHandshake :: Session -> Session -> IO ([Int], Either TLSError Step, Either TLSError Step)
quicHandshake s c = do
  (taken, rs, rc) <- quicHandshakeTaken s c
  pure (map (\(_, l, _) -> l) taken, rs, rc)

-- | The same, with each take: whether the server's, its level and its
-- octets, newest first.
quicHandshakeTaken :: Session -> Session -> IO ([(Bool, Int, ByteString)], Either TLSError Step, Either TLSError Step)
quicHandshakeTaken s c = do
  levels <- newIORef []
  let passQ fromServer from to = quicTake from >>= mapM_ (\(l, b) -> do
        modifyIORef levels ((fromServer, l, b) :)
        quicProvide to l b >>= either (fail . show) pure
        _ <- handshake to
        pure ())
      go :: Int -> IO (Either TLSError Step, Either TLSError Step)
      go n = do
        _ <- handshake c
        passQ False c s
        _ <- handshake s
        passQ True s c
        rc <- handshake c
        rs <- handshake s
        if (rc, rs) == (Right Done, Right Done) || n > 10 then pure (rs, rc) else go (n + 1)
  (rs, rc) <- go 0
  used <- readIORef levels
  pure (used, rs, rc)

-- | A certificate chain of 77,008 octets: the leaf, then the CA's
-- certificate 200 times (the client does not verify it).
longChain :: ConfigSettings -> IO ConfigSettings
longChain scs = do
  leaf <- load "ec.pem"
  ca <- load "ca.pem"
  let chain = B.concat (leaf : replicate 200 ca)
  pure scs { csCertificate = fmap (\(_, k) -> (chain, k)) (csCertificate scs) }

-- | With the long chain the server's Handshake flight is 78,159 octets,
-- longer than the 64 KiB a fixed buffer held, and must be taken whole
-- for the handshake to finish.
prop_quicLongFlight :: Property
prop_quicLongFlight = ioProperty $ do
  long <- quicServer >>= longChain
  (s, c) <- quicSessions long quicClient "\x01\x02\x40\x64" "\x01\x02\x40\x64"
  (taken, rs, rc) <- quicHandshakeTaken s c
  let sizes = [ (l, B.length b) | (_, l, b) <- taken ]
  pure $ counterexample (show sizes) $
    (rs, rc) === (Right Done, Right Done) .&&. any (\(l, n) -> l == 1 && n > 65536) sizes

-- | The same over TCP, TLS 1.2 and 1.3: the server's flight is taken in
-- one 'takeOutput' (the client's input bound raised to 1 MiB to hold it).
prop_longChain :: Property
prop_longChain = ioProperty $ do
  long <- server "ec.pem" "ec.key" >>= longChain
  rs <- mapM (\v -> do
          r <- handshakePairWith 1048576 long client { csVersions = (v, v) } (Just "localhost")
          pure (v, fmap (any (> 65536) . snd) r)) [TLS12, TLS13]
  pure (rs === [(TLS12, Right True), (TLS13, Right True)])

-- | The server asks for no client certificate in QUIC (TLS 1.3) either:
-- QUIC hands us the handshake messages in the clear, and the server's
-- at the Handshake level are EncryptedExtensions, Certificate,
-- CertificateVerify and Finished, with no CertificateRequest (13). The
-- shim branches on QUIC, so TLS 1.2's flight cannot stand for it (Fable's
-- review of the TLS batch, GAP-1).
prop_quicNoCertificateRequest :: Property
prop_quicNoCertificateRequest = ioProperty $ do
  rs <- mapM (\(cert, key) -> do
          scs <- (\c -> c { csALPN = ["h3"] }) <$> server cert key
          (s, c) <- quicSessions scs quicClient "\x01\x02\x40\x64" "\x01\x02\x40\x64"
          (taken, rs, rc) <- quicHandshakeTaken s c
          let flight = B.concat (reverse [ b | (True, 1, b) <- taken ])
          pure ((rs, rc), handshakeMessages flight)) [("ec.pem", "ec.key"), ("rsa.pem", "rsa.key")]
  pure $ rs === replicate 2 ((Right Done, Right Done), [8, 11, 15, 20])

-- | The key log of a server: the secrets of the keys it took, by the
-- labels of the NSS format, each line with the same client random; taken
-- once, and the buffer wiped then. A client that did not ask has none.
prop_quicKeyLog :: Property
prop_quicKeyLog = ioProperty $ do
  scs <- quicServer
  sc <- config scs { csQuic = True, csVersions = (TLS13, TLS13) }
  keepKeyLog sc
  (_, c) <- quicSessions scs quicClient "\x01\x02\x40\x64" "\x01\x02\x40\x64"
  s <- newSession sc Nothing 65536
  quicSetTransportParams s "\x01\x02\x40\x64" >>= either (fail . show) pure
  before <- keyLogTake s
  _ <- quicHandshake s c
  filled <- keyLogWiped s
  took <- keyLogTake s
  wiped <- keyLogWiped s
  again <- keyLogTake s
  other <- keyLogTake c
  ks <- quicTakeKeys s >>= either (fail . show) pure
  secrets <- sequence [ (,) (label l w) . hex <$> packetKeysSecret k | (l, w, k) <- ks ]
  let ls = map BC.words (BC.lines took)
      logged = [ (l, x) | [l, _, x] <- ls ]
  pure $ counterexample (show ls) $ conjoin
    [ (before, again, other) === (B.empty, B.empty, B.empty)
    , (filled, wiped) === (False, True)
    , property (BC.isSuffixOf "\n" took)
    , length secrets === 4
    , sort (map fst logged) === sort ("EXPORTER_SECRET" : map fst secrets)
    , conjoin [ lookup l logged === Just x | (l, x) <- secrets ]
    , property (case [ r | [_, r, _] <- ls ] of
        rs@(r : _) -> length rs == length ls && B.length r == 64 && all (== r) rs
        [] -> False)
    ]
 where
  label l w = (if w then "SERVER" else "CLIENT") <> (if l == 1 then "_HANDSHAKE_TRAFFIC_SECRET" else "_TRAFFIC_SECRET_0")
  hex = BL.toStrict . BB.toLazyByteString . BB.byteStringHex

quicServer :: IO ConfigSettings
quicServer = (\scs -> scs { csALPN = ["h3"] }) <$> server "ec.pem" "ec.key"

quicClient :: ConfigSettings
quicClient = client { csALPN = ["h3"] }

prop_quic :: Property
prop_quic = ioProperty $ do
  scs <- quicServer
  (s, c) <- quicSessions scs quicClient "\x01\x02\x40\x64" "\x01\x02\x40\x64"
  (used, _, _) <- quicHandshake s c
  -- handshake data beyond what AWS-LC allows at a level is refused
  sc <- config scs { csQuic = True, csVersions = (TLS13, TLS13) }
  big <- newSession sc Nothing 65536
  flood <- quicProvide big 0 (B.replicate 1000000 0x01)
  a <- agreed s
  -- after the handshake, 1-RTT takes data (none here); there is no level 3
  level2 <- quicProvide s 2 B.empty
  noLevel3 <- quicProvide s 3 B.empty
  ss <- quicTakeKeys s >>= either (fail . show) pure
  cs <- quicTakeKeys c >>= either (fail . show) pure
  more <- (,) <$> quicTakeKeys s <*> quicTakeKeys c
  wiped <- (&&) <$> quicTakenWiped s <*> quicTakenWiped c
  -- a packet sealed with one side's write keys opens with the other's
  -- read keys at the same level, and not at the other level
  let header = B.pack (0x40 : replicate 8 0xaa ++ [7])
      payload = B.pack [1 .. 40]
      opens w r = do
        sealed <- seal w header payload 9 7
        fmap snd <$> open r sealed 9 7
      peer side l write = [ k | (l', w', k) <- side, l' == l, w' == write ]
  crossed <- sequence
    [ (\same other -> (l, True, same, other)) <$> opens k r <*> opens k o
    | (side, otherSide) <- [(ss, cs), (cs, ss)]
    , (l, True, k) <- side
    , r <- peer otherSide l False
    , o <- peer otherSide (3 - l) False ]
  -- the suite is the one agreed: keys made in Haskell from the same
  -- secret, with AES-128-GCM, seal the same octets
  sameSuite <- case [ k | (1, True, k) <- ss ] of
    k : _ -> do
      secret <- packetKeysSecret k
      Just k' <- newPacketKeys AES128GCM secret
      (==) <$> seal k header payload 9 7 <*> seal k' header payload 9 7
    [] -> pure False
  let shape side = [ (l, w) | (l, w, _) <- side ]
  pure $ agreedALPN a === Just "h3"
    .&&. counterexample "a flood at one level" (either (const True) (const False) flood)
    .&&. counterexample "level 2 after the handshake" (level2 === Right ())
    .&&. counterexample "no level 3" (either (const True) (const False) noLevel3)
    .&&. agreedVersion a === TLS13
    .&&. agreedCipher a === "TLS_AES_128_GCM_SHA256"
    .&&. counterexample "the levels handed over" (all (`elem` [0, 1]) used .&&. 0 `elem` used .&&. 1 `elem` used)
    -- each level and direction once; the order is AWS-LC's (for the
    -- server: Handshake write, 1-RTT write, Handshake read, 1-RTT read)
    -- which is write: the server needs its Handshake write key first,
    -- for its flight after ServerHello, and AWS-LC installs it first
    .&&. counterexample "the server's first key" (take 1 (shape ss) === [(1, True)])
    .&&. counterexample "the server's keys" (sort (shape ss) === [(1, False), (1, True), (2, False), (2, True)])
    .&&. counterexample "the client's keys" (sort (shape cs) === [(1, False), (1, True), (2, False), (2, True)])
    .&&. counterexample "each write key opens at its level only" (conjoin [ counterexample (show (l, w)) (same === Just payload .&&. other === Nothing) | (l, w, same, other) <- crossed ] .&&. length crossed === 4)
    .&&. counterexample "nothing left to take" (fmap (map (\(l, w, _) -> (l, w))) (fst more) === Right [] .&&. fmap length (snd more) === Right 0)
    .&&. counterexample "the secrets taken are wiped" wiped
    .&&. counterexample "the suite agreed" sameSuite

-- each side's parameters arrive as the other set them; none before the
-- handshake; and no alert after a handshake that worked (S2: none is not
-- 0, which is close_notify)
prop_quicPeerParams :: Property
prop_quicPeerParams = ioProperty $ do
  scs <- quicServer
  let sp = "\x01\x02\x40\x64\x04\x04\x80\x10\x00\x00"
      cp = "\x01\x02\x40\x1e"
  (s, c) <- quicSessions scs quicClient sp cp
  before <- (,) <$> quicPeerTransportParams s <*> quicPeerTransportParams c
  (_, rs, rc) <- quicHandshake s c
  after <- (,) <$> quicPeerTransportParams s <*> quicPeerTransportParams c
  alerts <- (,) <$> quicAlert s <*> quicAlert c
  pure $ (rs, rc) === (Right Done, Right Done)
    .&&. counterexample "before the handshake" (before === ("", ""))
    .&&. counterexample "the server has the client's, the client the server's" (after === (cp, sp))
    .&&. counterexample "no alert" (alerts === (Nothing, Nothing))

-- = https://www.rfc-editor.org/rfc/rfc9001#section-8.1
-- # When using ALPN, endpoints MUST immediately close a connection (see
-- # Section 10.2 of [QUIC-TRANSPORT]) with a no_application_protocol TLS
-- # alert (QUIC error code 0x0178; see Section 4.8) if an application
-- # protocol is not negotiated.
prop_quicAlpnAlert :: Property
prop_quicAlpnAlert = ioProperty $ do
  scs <- quicServer
  (s, c) <- quicSessions scs quicClient { csALPN = ["hq-interop"] } "\x01\x02\x40\x64" "\x01\x02\x40\x64"
  (_, rs, _) <- quicHandshake s c
  a <- quicAlert s
  pure $ counterexample (show rs) (either (const True) (const False) rs) .&&. a === Just 120

-- the server limited to one TLS 1.3 suite agrees on it, and the packet
-- keys the shim makes are that suite's: they seal as keys made in
-- Haskell from the same secret with that suite do
prop_quicSuites :: Property
prop_quicSuites = ioProperty $ do
  scs <- quicServer
  fmap conjoin $ mapM (\(name, suite) -> do
    (s, c) <- quicSessions scs { csCiphersuites = Just name } quicClient "\x01\x02\x40\x64" "\x01\x02\x40\x64"
    _ <- quicHandshake s c
    a <- agreed s
    ss <- quicTakeKeys s >>= either (fail . show) pure
    _ <- quicTakeKeys c
    let header = B.pack (0x40 : replicate 8 0xaa ++ [7])
        payload = B.pack [1 .. 40]
    same <- case [ k | (2, True, k) <- ss ] of
      k : _ -> do
        secret <- packetKeysSecret k
        Just k' <- newPacketKeys suite secret
        (==) <$> seal k header payload 9 7 <*> seal k' header payload 9 7
      [] -> pure False
    pure $ counterexample (show name) (agreedCipher a === name .&&. counterexample "the keys' suite" same))
    [ ("TLS_AES_128_GCM_SHA256", AES128GCM)
    , ("TLS_AES_256_GCM_SHA384", AES256GCM)
    , ("TLS_CHACHA20_POLY1305_SHA256", ChaCha20Poly1305) ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-6
-- # Endpoints MUST treat the receipt of a TLS KeyUpdate message as a
-- # connection error of type 0x010a, equivalent to a fatal TLS alert of
-- # unexpected_message; see Section 4.8.
-- Only quicPostHandshake reads 1-RTT CRYPTO: handshake, done, reads
-- nothing (review G1).
prop_quicKeyUpdate :: Property
prop_quicKeyUpdate = ioProperty $ do
  scs <- quicServer
  (s, c) <- quicSessions scs quicClient "\x01\x02\x40\x64" "\x01\x02\x40\x64"
  _ <- quicHandshake s c
  -- KeyUpdate (24), length 1, update_not_requested
  quicProvide c 2 "\x18\x00\x00\x01\x00" >>= either (fail . show) pure
  viaHandshake <- handshake c
  alertBefore <- quicAlert c
  r <- quicPostHandshake c
  a <- quicAlert c
  pure $ counterexample "handshake reads nothing" (viaHandshake === Right Done .&&. alertBefore === Nothing)
    .&&. counterexample (show r) (either (const True) (const False) r)
    .&&. a === Just 10

