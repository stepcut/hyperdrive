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
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (fromJust)
import Data.Word (Word64, Word8)
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Hyperdrive.QUIC.Connection (connKeys, connReceived, connState)
import Hyperdrive.QUIC.Connection.Types
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Error (cryptoError, noError)
import Hyperdrive.QUIC.Packet (Discard(FixedBitZero), Packet(..), Parsed(..), parseDatagram, retryPacket, retryPseudoPacket)
import Hyperdrive.QUIC.Shell
import Hyperdrive.QUIC.Time
import Hyperdrive.TLS (ConfigSettings(..), Role(..), defaultConfigSettings)
import Hyperdrive.TLS.QUIC (PacketKeys, Suite(..), initialSecrets, newPacketKeys, openInPlace, retryIntegrityTag)
import Numeric (readHex)
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, run)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

shellTests :: String -> TestTree
shellTests rfc = testGroup "Shell (step 2, part 3.3b)"
  [ testGroup "RFC 9001 Appendix A, through the shell's unmask and seal"
    [ testProperty "A.2: the client Initial" (once (a2 rfc))
    , testProperty "A.3: the server Initial" (once (a3 rfc))
    , testProperty "A.5: ChaCha20-Poly1305, a short header" (once (a5 rfc))
    ]
  , testProperty "A.2's client Initial through receive: its ClientHello reaches TLS" (once (a2Received rfc))
  , testProperty "Retry: a bad tag and a wrong ID dropped, a good one acted on" (once retries)
  , testProperty "too short to sample: dropped, not a failed decryption" (once tooShort)
  , testProperty "a Fixed Bit of zero: dropped and counted" (once fixedBitZero)
  , testProperty "a handshake between two shells: both confirmed, every key freed" (once handshake)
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
  r <- sealPacket keys p 2048 (OutPacket (K.KeyId 0) pn header pnAt payload)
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

t0 :: Time
t0 = Time 1000000000

later :: Time -> Word64 -> Time
later (Time t) ms = Time (t + ms * 1000000)

path, clientPath :: PathInfo
path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)
clientPath = PathInfo (pathRemote path) (pathLocal path)

load :: FilePath -> IO ByteString
load f = B.readFile ("test/data/" ++ f)

serverConfig :: IO ShellConfig
serverConfig = do
  cert <- load "ec.pem"
  key <- load "ec.key"
  either (fail . show) pure =<< newShellConfig
    (defaultConfigSettings Server) { csCertificate = Just (cert, key), csGroups = Just "X25519" }
    defaultConnSettings

clientConfig :: IO ShellConfig
clientConfig = either (fail . show) pure =<< newShellConfig
  (defaultConfigSettings Client) { csGroups = Just "X25519" } defaultConnSettings

ourId :: ConnectionId
ourId = ConnectionId (B.replicate 8 0x11)

-- | A server for a client's first datagram, as the endpoint would make
-- it (step 3's).
acceptFirst :: ShellConfig -> Time -> ByteString -> IO (Shell, Sent)
acceptFirst sc now dgram = case parseDatagram 8 dgram of
  (_, Parsed p) : _ -> newServer sc now NewConn
    { ncPath = path, ncOurId = (ourId, ResetToken (B.replicate 16 0x55))
    , ncOriginalDcid = ConnectionId (packetDcid p), ncRetryScid = Nothing
    , ncClientScid = ConnectionId (packetScid p), ncValidated = False }
  other -> fail ("the client's first datagram: " ++ show (take 1 other))

clientStart :: ClientStart
clientStart = ClientStart clientPath (ConnectionId (B.replicate 8 0x22)) (ConnectionId (B.replicate 8 0x33)) "localhost"

dropsOf :: [Output] -> [DropReason]
dropsOf outs = [ r | Dropped r <- outs ]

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
    .&&. counterexample "TLS answered" (not (null sent) || any isAlpnClose outs)
  where
    isAlpnClose o = case o of
      Closed r -> closeCode r == cryptoError 120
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
  let ClientStart _ (ConnectionId odcid) (ConnectionId scid) _ = clientStart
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
  let tokenOf d = case parseDatagram 8 d of
        (_, Parsed p) : _ -> Just (packetToken p, packetDcid p)
        _ -> Nothing
  pure $ dropsOf o1 === [WrongConnectionId]
    .&&. dropsOf o2 === [RetryDiscarded]
    .&&. dropsOf o3 === []
    .&&. counterexample "the first Initial had no token" (tokenOf (snd first) === Just ("", odcid))
    .&&. counterexample "the next carries the token, to the Retry's ID" (map (tokenOf . snd) sent === [Just (token, newScid)])

-- = https://www.rfc-editor.org/rfc/rfc9001#section-5.4.2
-- # An endpoint MUST discard packets that are not long enough to contain
-- # a complete sample.
tooShort :: Property
tooShort = ioProperty $ do
  cc <- clientConfig
  Right (sh, _) <- newClient cc t0 clientStart
  -- a short header to our ID, 19 octets from where the packet number
  -- would start
  let ClientStart _ _ (ConnectionId scid) _ = clientStart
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

------------------------------------------------------------------------
-- A handshake

data To = ToServer | ToClient
  deriving (Eq, Show)

-- | Delivers datagrams in the order sent; when none is in flight, moves
-- the clock to the earlier side's timer and fires it; until neither has
-- anything to send or a timer set. Each side's outputs, in order.
pump :: Shell -> Shell -> Time -> [(To, ByteString)] -> IO (Time, [Output], [Output])
pump server client = go ([], []) (Nothing, Nothing) (0 :: Int)
  where
    go (so, co) _ n now _ | n > 100 = pure (now, so, co)
    go (so, co) (ds, dc) n now ((to, d) : rest) = case to of
      ToServer -> do
        (sent, os) <- receive server now path d
        go (so ++ os, co) (deadline os ds, dc) (n + 1) now (rest ++ [ (ToClient, x) | (_, x) <- sent ])
      ToClient -> do
        (sent, oc) <- receive client now clientPath d
        go (so, co ++ oc) (ds, deadline oc dc) (n + 1) now (rest ++ [ (ToServer, x) | (_, x) <- sent ])
    go (so, co) (ds, dc) n now [] = case (ds, dc) of
      (Just t, _) | maybe True (t <=) dc -> do
        (sent, os) <- input server (max now t) Timeout
        go (so ++ os, co) (deadline os Nothing, dc) (n + 1) (max now t) [ (ToClient, x) | (_, x) <- sent ]
      (_, Just t) -> do
        (sent, oc) <- input client (max now t) Timeout
        go (so, co ++ oc) (ds, deadline oc Nothing) (n + 1) (max now t) [ (ToServer, x) | (_, x) <- sent ]
      _ -> pure (now, so, co)
    deadline outs d = case [ t | Deadline t <- outs ] of
      [] -> d
      ts -> Just (last ts)

handshake :: Property
handshake = ioProperty $ do
  sc <- serverConfig
  cc <- clientConfig
  Right (client, (cfirst, _)) <- newClient cc t0 clientStart
  (server, _) <- case cfirst of
    (_, d) : _ -> acceptFirst sc t0 d
    [] -> fail "the client sent nothing"
  (now, so, co) <- pump server client t0 [ (ToServer, d) | (_, d) <- cfirst ]
  states <- (,) <$> (connState <$> shellConn server) <*> (connState <$> shellConn client)
  wiped <- wipedAtFree server
  _ <- input server (later now 1) (Shutdown noError)
  _ <- input client (later now 1) (Shutdown noError)
  live <- (,) <$> liveKeys server <*> liveKeys client
  closeShell server
  closeShell client
  pure $ counterexample (show (dropsOf so, dropsOf co)) $
    states === (Confirmed, Confirmed)
    .&&. counterexample "the server's endpoint told" (HandshakeCompleted `elem` [ e | ToEndpoint e <- so ])
    .&&. counterexample "TLS's secrets wiped when freed" (wiped === Just True)
    .&&. counterexample "no key left" (live === (0, 0))
    .&&. counterexample "nothing dropped" (dropsOf so ++ dropsOf co === [])
