{-# LANGUAGE OverloadedStrings #-}
-- | The shell alone (docs/quic-design.md, step 2 part 3.3b): header
-- protection and sealing against RFC 9001 Appendix A, a client Initial
-- through 'receive', Retries, the drops the parser decides, the key
-- table, and one handshake between two shells.
module ShellTests (shellTests) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.Char (isHexDigit, isSpace)
import Control.Monad (replicateM_)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Maybe (fromJust)
import Data.Word (Word64, Word8)
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Hyperdrive.QUIC.Connection (connKeys, connReceived, connRecovery)
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Connection.Types
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Error (TransportError(..), cryptoError)
import Hyperdrive.QUIC.Frame (Frame(ConnectionClose, Ping), encodeFrames)
import Hyperdrive.QUIC.Packet (Discard(FixedBitZero), Packet(..), PacketType(Initial), Parsed(..), longHeader, parseDatagram, retryPacket, retryPseudoPacket)
import Hyperdrive.QUIC.Shell
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Harness
import Thunks (thunkPaths)
import Hyperdrive.TLS.QUIC (PacketKeys, Suite(..), initialSecrets, newPacketKeys, openInPlace, retryIntegrityTag)
import Numeric (readHex)
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, run)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

shellTests :: String -> TestTree
shellTests rfc = testGroup "Shell (step 2, parts 3.3b and 3.3c)"
  [ testGroup "RFC 9001 Appendix A, through the shell's unmask and seal"
    [ testProperty "skipped packet numbers between two shells, from seeded entropy: gaps each way, none acknowledged (step 4, part 4a-ii)" (once skips)
    , testProperty "A.2: the client Initial" (once (a2 rfc))
    , testProperty "A.3: the server Initial" (once (a3 rfc))
    , testProperty "A.5: ChaCha20-Poly1305, a short header" (once (a5 rfc))
    ]
  , testProperty "a packet that fills its buffer is sealed, in an octet less it is not (step 5, part 5c)" (once fills)
  , testProperty "A.2's client Initial through receive: its ClientHello reaches TLS" (once (a2Received rfc))
  , testProperty "Retry: a bad tag and a wrong ID dropped, a good one acted on" (once retries)
  , testProperty "what is given back to send holds no thunk, which could hold the packets unsealed (step 6, part 6a)" (once outgoingThunks)
  , testProperty "too short to sample: dropped, not a failed decryption" (once tooShort)
  , testProperty "a Fixed Bit of zero: dropped and counted" (once fixedBitZero)
  , testProperty "another version: dropped and counted" (once otherVersion)
  , testProperty "at a server, an Initial in a datagram under 1200: dropped and counted" (once shortInitial)
  ]

------------------------------------------------------------------------
-- RFC text (as hyperdrive-tls's tests read it)

section :: String -> String -> String -> [String]
section from to = takeWhile (not . (to `isPrefixOf`)) . dropWhile (not . (from `isPrefixOf`)) . lines

hex :: String -> ByteString
hex (a : b : r) = case readHex [a, b] of
  [(v, "")] -> B.cons v (hex r)
  _ -> error ("hex " ++ [a, b])
hex _ = B.empty

isHexLine :: String -> Bool
isHexLine l = let w = words l in not (null w) && all (all isHexDigit) w

ignorable :: String -> Bool
ignorable l = all isSpace l || "RFC 9001" `isPrefixOf` l || "Thomson" `isPrefixOf` l || "\f" `isPrefixOf` l

blockAfter :: String -> [String] -> ByteString
blockAfter marker ls = case dropWhile (not . (marker `isInfixOf`)) ls of
  (_ : rest) -> hex (concat (go rest))
  [] -> error ("not found: " ++ marker)
  where
    go (l : more)
      | isHexLine l = filter (not . isSpace) l : go more
      | ignorable l = go more
    go _ = []

equalsValues :: [String] -> [ByteString]
equalsValues (l : more) = case break (== '=') l of
  (_, '=' : v) | isHexLine v ->
    let cont = takeWhile (\x -> isHexLine x && '=' `notElem` x) more
    in hex (concatMap (filter (not . isSpace)) (v : cont)) : equalsValues (drop (length cont) more)
  _ -> equalsValues more
equalsValues [] = []

------------------------------------------------------------------------
-- Appendix A

initialKeys :: IO (PacketKeys, PacketKeys)
initialKeys = do
  (c, s) <- initialSecrets (hex "8394c8f03e515708")
  (,) <$> (fromJust <$> newPacketKeys AES128GCM c) <*> (fromJust <$> newPacketKeys AES128GCM s)

withCopy :: ByteString -> Int -> (Ptr Word8 -> IO a) -> IO a
withCopy bs cap f = do
  fp <- mallocForeignPtrBytes (max cap (B.length bs))
  withForeignPtr fp $ \p -> BU.unsafeUseAsCStringLen bs $ \(s, n) -> copyBytes p (castPtr s) n >> f p

-- | A protected packet unmasked and opened the shell's way: the header
-- and the payload, and the truncated packet number.
openAs :: PacketKeys -> ByteString -> Int -> Word64 -> IO (Maybe (ByteString, ByteString, Word64))
openAs keys packet pnAt pn = withCopy packet 0 $ \p -> do
  u <- unmaskInPlace keys p (B.length packet) pnAt
  case u of
    Nothing -> pure Nothing
    Just (_, truncated, pnLen) -> do
      let hdr = pnAt + pnLen
      r <- openInPlace keys pn p hdr (B.length packet)
      case r of
        Nothing -> pure Nothing
        Just n -> do
          h <- B.packCStringLen (castPtr p, hdr)
          b <- B.packCStringLen (castPtr (p `plusPtr` hdr), n)
          pure (Just (h, b, truncated))

sealAs :: PacketKeys -> ByteString -> ByteString -> Int -> Word64 -> IO (Maybe ByteString)
sealAs keys header payload pnAt pn = withCopy B.empty 2048 $ \p -> do
  r <- sealPacket keys p 2048 (OutPacket InitialSpace (K.KeyId 0) pn header pnAt payload)
  traverse (\n -> B.packCStringLen (castPtr p, n)) r

a2 :: String -> Property
a2 rfc = monadicIO $ do
  let ls = section "A.2." "A.3." rfc
      payload = blockAfter "frames to make a 1162-byte payload:" ls
      header = blockAfter "a packet number of 2:" ls
      packet = blockAfter "The resulting protected packet is:" ls
      plain = payload <> B.replicate (1162 - B.length payload) 0
  (ck, _) <- run initialKeys
  sealed <- run (sealAs ck header plain (B.length header - 4) 2)
  opened <- run (openAs ck packet (B.length header - 4) 2)
  assert (sealed == Just packet)
  assert (opened == Just (header, plain, 2))

a3 :: String -> Property
a3 rfc = monadicIO $ do
  let ls = section "A.3." "A.4." rfc
      payload = blockAfter "and no PADDING frames:" ls
      header = blockAfter "a packet number of 1:" ls
      packet = blockAfter "The final protected packet is then:" ls
  (_, sk) <- run initialKeys
  sealed <- run (sealAs sk header payload (B.length header - 2) 1)
  opened <- run (openAs sk packet (B.length header - 2) 1)
  assert (sealed == Just packet)
  assert (opened == Just (header, payload, 1))

-- | As the last packet of a datagram that fills the buffer.
fills :: Property
fills = ioProperty $ do
  (_, sk) <- initialKeys
  let op = OutPacket InitialSpace (K.KeyId 0) 0 "\x41-header-\x00\x00" 9 (B.replicate 30 1)
      size = B.length (outHeader op) + 30 + 16
  exact <- withCopy B.empty size $ \p -> sealPacket sk p size op
  less <- withCopy B.empty size $ \p -> sealPacket sk p (size - 1) op
  pure ((exact, less) === (Just size, Nothing))

a5 :: String -> Property
a5 rfc = monadicIO $ do
  let v = equalsValues (section "A.5." "Appendix B." rfc)
      at i = if i < length v then v !! i else B.empty
      header = at 6
      plain = at 7
      packet = at 12
  assert (length v == 13)
  k <- run (fromJust <$> newPacketKeys ChaCha20Poly1305 (at 0))
  sealed <- run (sealAs k header plain 1 654360564)
  opened <- run (openAs k packet 1 654360564)
  assert (sealed == Just packet)
  -- the truncated number is the 3 octets the header carries
  assert (opened == Just (header, plain, 654360564 `mod` (256 * 256 * 256)))

------------------------------------------------------------------------
-- Fixtures

serverConfig, clientConfig :: IO ShellConfig
serverConfig = serverConfigFor defaultSetup
clientConfig = clientConfigFor defaultSetup

ourId :: ConnectionId
ourId = ConnectionId (suServerId defaultSetup)

-- | A server for a client's first datagram, as the endpoint would make
-- it (step 3's).
acceptFirst :: ShellConfig -> Time -> ByteString -> IO (Shell, Sent)
acceptFirst sc now dgram = case parseDatagram 8 dgram of
  (_, Parsed p) : _ -> newServer sc now NewConn
    { ncPath = path, ncOurId = (ourId, ResetToken (B.replicate 16 0x55))
    , ncOriginalDcid = ConnectionId (packetDcid p), ncRetryScid = Nothing
    , ncClientScid = ConnectionId (packetScid p), ncValidated = False, ncSpin = False, ncEntropy = B.empty }
  other -> fail ("the client's first datagram: " ++ show (take 1 other))

clientStart :: ClientStart
clientStart = clientStartFor defaultSetup

------------------------------------------------------------------------
-- Through receive

-- RFC 9001 A.2's datagram, delivered to a server made for it: its
-- Initial opens with keys the shell derived from the ID, and the
-- ClientHello reaches TLS, which answers.
a2Received :: String -> Property
a2Received rfc = ioProperty $ do
  let packet = blockAfter "The resulting protected packet is:" (section "A.2." "A.3." rfc)
  sc <- serverConfig
  (sh, _) <- acceptFirst sc t0 packet
  (sent, outs) <- receive sh t0 path packet
  c <- shellConn sh
  pure $ counterexample (show (dropsOf outs, outs)) $
    connReceived c === 1200
    .&&. counterexample "nothing dropped" (dropsOf outs === [])
    -- the RFC's ClientHello offers no ALPN, so TLS ends it with
    -- no_application_protocol (RFC 9001 Section 8.1): it read it
    .&&. counterexample "TLS answered" (not (null sent) || any isAlpnClose (closesSent outs))
  where
    isAlpnClose (_, f) = case f of
      ConnectionClose e _ _ -> TransportError e == cryptoError 120
      _ -> False

-- a client given Retries: one not for it, one with a bad tag, then a
-- good one, after which its next Initial carries the token
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.2
-- # Clients MUST discard Retry packets that have a Retry Integrity Tag
-- # that cannot be validated; see Section 5.8 of [QUIC-TLS].
retries :: Property
retries = ioProperty $ do
  cc <- clientConfig
  Right (sh, (first : _, _)) <- newClient cc t0 clientStart
  let ClientStart _ (ConnectionId odcid) (ConnectionId scid) _ _ _ = clientStart
      newScid = B.replicate 8 0x44
      token = "a token from the server"
      retryFor dcid = do
        let body = retryPacket dcid newScid token
        tag <- retryIntegrityTag (retryPseudoPacket odcid body)
        pure (body <> tag)
  good <- retryFor scid
  wrongId <- retryFor (B.replicate 8 0x99)
  let badTag = B.take (B.length good - 1) good <> B.singleton (B.last good + 1)
  (_, o1) <- receive sh t0 clientPath wrongId
  (_, o2) <- receive sh t0 clientPath badTag
  (sent, o3) <- receive sh t0 clientPath good
  c <- shellConn sh
  let tokenOf d = case parseDatagram 8 d of
        (_, Parsed p) : _ -> Just (packetToken p, packetDcid p)
        _ -> Nothing
  pure $ dropsOf o1 === [WrongConnectionId]
    .&&. dropsOf o2 === [RetryDiscarded]
    .&&. dropsOf o3 === []
    .&&. counterexample "the first Initial had no token" (tokenOf (outOctets first) === Just ("", odcid))
    .&&. counterexample "the next carries the token, to the Retry's ID" (map (tokenOf . outOctets) sent === [Just (token, newScid)])
    -- a Retry at once (0 ns): the floor's 10 ms, so the PTO is as it was
    -- (Fable's review of 4a-ii, C1)
    .&&. counterexample "the initial RTT floored" (R.smoothedRtt (connRecovery c) === R.retryRttFloor)

-- | As the shell gives them back: nobody has looked at them yet.
outgoingThunks :: Property
outgoingThunks = ioProperty $ do
  cc <- clientConfig
  Right (_, (out, _)) <- newClient cc t0 clientStart
  paths <- out `seq` thunkPaths out
  pure $ paths === [] .&&. property (not (null out))

-- = https://www.rfc-editor.org/rfc/rfc9001#section-5.4.2
-- # An endpoint MUST discard packets that are not long enough to contain
-- # a complete sample.
tooShort :: Property
tooShort = ioProperty $ do
  cc <- clientConfig
  Right (sh, _) <- newClient cc t0 clientStart
  -- a short header to our ID, 19 octets from where the packet number
  -- would start
  let ClientStart _ _ (ConnectionId scid) _ _ _ = clientStart
      dgram = B.cons 0x40 scid <> B.replicate 19 0
  (_, outs) <- receive sh t0 clientPath dgram
  c <- shellConn sh
  pure $ dropsOf outs === [TooShortToSample]
    .&&. counterexample "not a failed decryption" (K.failedDecryptions (connKeys c) === 0)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.3.1
-- # Packets
-- # containing a zero value for this bit are not valid packets in this
-- # version and MUST be discarded.
fixedBitZero :: Property
fixedBitZero = ioProperty $ do
  cc <- clientConfig
  Right (sh, _) <- newClient cc t0 clientStart
  let dgram = B.cons 0x00 (B.replicate 40 0)
  (sent, outs) <- receive sh t0 clientPath dgram
  c <- shellConn sh
  pure $ dropsOf outs === [Unparseable FixedBitZero]
    .&&. connReceived c === 41
    .&&. sent === []

-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.2
-- # Servers MUST
-- # drop smaller packets that specify unsupported versions.
--
-- (a client drops them too: version 2 is not ours, RFC 9000 Section
-- 5.2.1)
otherVersion :: Property
otherVersion = ioProperty $ do
  cc <- clientConfig
  Right (sh, _) <- newClient cc t0 clientStart
  let ClientStart _ _ (ConnectionId scid) _ _ _ = clientStart
      dgram = B.pack [0xc0, 0x6b, 0x33, 0x43, 0xcf, 8] <> scid <> B.pack [8] <> B.replicate 8 0x11 <> B.replicate 50 0
  (sent, outs) <- receive sh t0 clientPath dgram
  c <- shellConn sh
  pure $ dropsOf outs === [UnknownVersion]
    .&&. connReceived c === B.length dgram
    .&&. sent === []

-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
-- # A server MUST discard an Initial packet that is carried in a UDP
-- # datagram with a payload that is smaller than the smallest allowed
-- # maximum datagram size of 1200 bytes.
shortInitial :: Property
shortInitial = ioProperty $ do
  sc <- serverConfig
  cc <- clientConfig
  Right (_, (Outgoing _ first _ : _, _)) <- newClient cc t0 clientStart
  (sh, _) <- acceptFirst sc t0 first
  let ClientStart _ (ConnectionId odcid) (ConnectionId scid) _ _ _ = clientStart
      ConnectionId sid = ourId
      payload = encodeFrames [Ping] <> B.replicate 40 0
      header = longHeader Initial odcid scid B.empty 2 1 (B.length payload + 16)
  (clientSecret, _) <- initialSecrets odcid
  Just keys <- newPacketKeys AES128GCM clientSecret
  dgram <- sealWith keys (OutPacket InitialSpace (K.KeyId 0) 1 header (B.length header - 2) payload)
  (sent, outs) <- receive sh t0 path dgram
  c <- shellConn sh
  pure $ counterexample (show (B.length dgram, sid)) $
    dropsOf outs === [ShortInitialDatagram]
    .&&. connReceived c === B.length dgram
    .&&. sent === []

-- | With the harness's seeded entropy, 100 PINGs each way: each side's
-- 1-RTT packet numbers leave gaps (its skips: one in [0, 64), one in
-- [64, 128), ...), and the link stays clean, so the peer acknowledged
-- none of them (an ACK of one would close the connection).
skips :: Property
skips = ioProperty $ do
  l <- start defaultSetup
  flush l
  replicateM_ 100 $ do
    inputAt l TheServer (Probe 0)
    inputAt l TheClient (Probe 0)
    flush l
  rs <- records l
  ok <- linkOk l
  let pns e = sort [ n | r <- rs, rFrom r == e, Pkt ApplicationSpace (Just n) _ <- rPkts r ]
      gaps xs = [ a + 1 | (a, b) <- zip xs (drop 1 xs), b > a + 1 ]
  pure $ conjoin
    [ counterexample ("the server's skips: " ++ show (gaps (pns TheServer))) (length (gaps (pns TheServer)) >= 2)
    , counterexample ("the client's skips: " ++ show (gaps (pns TheClient))) (length (gaps (pns TheClient)) >= 2)
    , ok ]
