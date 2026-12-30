{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | The endpoint's shell (docs/quic-design.md, "Step 5: the endpoint",
-- part 5c): what it draws, seals, opens and answers, each by itself. What
-- the endpoint decides is tested with the core ("EndpointTests" there),
-- and the endpoint with connections by every test over the link.
module EndpointShellTests (endpointShellTests) where

import Control.Exception (AsyncException(..), Exception, SomeException, fromException, throwIO, try)
import Control.Monad (forM, replicateM)
import Data.Bits (complementBit, shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.IORef
import Data.List (nub)
import Data.Word (Word32, Word64)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (castPtr, plusPtr)
import Harness
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Endpoint
import Hyperdrive.QUIC.Error (TransportError(..), connectionRefused, invalidToken)
import Hyperdrive.QUIC.Frame (Frame(..))
import Hyperdrive.QUIC.Keys (KeyId(..))
import Hyperdrive.QUIC.Packet
import Hyperdrive.QUIC.Shell (ShellBug)
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Shell.Endpoint
import Hyperdrive.QUIC.Time
import Hyperdrive.TLS.QUIC (PacketKeys, Suite(..), hmacSha256, initialSecrets, newPacketKeys, retryIntegrityTag, sealInPlace, unreleasedPacketKeys)
import Test.QuickCheck hiding (again, sized, (.&.))
import Test.Tasty (DependencyType(..), TestTree, after, testGroup)
import Test.Tasty.QuickCheck (testProperty)

endpointShellTests :: TestTree
endpointShellTests = testGroup "The endpoint's shell (step 5, part 5c)"
  [ testProperty "Version Negotiation: the client's IDs, and versions other than the one it asked for" versions
  , testGroup "connection IDs"
    [ testProperty "8 octets, the first 0xe7; the token is the HMAC of the ID, cut to 16" (once idsDrawn)
    , testProperty "one in use already is drawn again" (once idsAgain)
    , testProperty "in use time after time: a bug, and the endpoint as it was" (once idsStuck)
    , testProperty "a connection's events: IDs given, routed, retired; after its end, nothing" (once events)
    ]
  , testGroup "what ends the endpoint (step 6, part 6d-iii)"
    [ testProperty "random octets that fail: at a datagram, at an event, at the start; and it is as it was" (once drawFails)
    , testProperty "an exception thrown to the thread stays what it is" (once drawKilled)
    , testProperty "connections whose threads are still there are told of" (once ownersTold)
    ]
  , testGroup "stateless resets"
    [ testProperty "a lost connection's ID draws one with its token, smaller than the datagram" (once resetsSent)
    , testProperty "a reset's octets, which ngtcp2 reads in hyperdrive-quic's differential" (once resetOctets)
    , testProperty "a client's is found by its token, from its address only" (once resetsFound)
    ]
  , testGroup "Retry"
    [ testProperty "parses, with a tag that is right and an ID other than the client's" (once retryMade)
    , testProperty "its token brings the original ID back" retryTaken
    , testProperty "a token bound to anything else, or altered anywhere, is invalid" tokenBound
    , testProperty "good for 10 s, over the end of its key's period too, and never before it was made" (once tokenTimes)
    , testProperty "two tokens never have the same random octets" (once tokenNonces)
    , testProperty "nor, in two periods, the same key" (once tokenKeys)
    , testProperty "a token octet for octet, sealed by hand under the token key" (once tokenByHand)
    , testProperty "a token without our mark is as none" (once foreignToken)
    , testProperty "another endpoint's token is invalid" (once anothersToken)
    ]
  , testGroup "refusals"
    [ testProperty "a CONNECTION_CLOSE the client can open, from the ID it sent to" refusals
    , testProperty "an Initial that does not open draws nothing, but costs a token" (once unauthentic)
    ]
  -- unreleasedPacketKeys counts for the whole process, so alone
  , after AllFinish "!/SH-3/ && !/EP-KEYS/" $
      testProperty "EP-KEYS: old periods' keys are freed, a refusal's at once, and the rest at the close" (once keysFreed)
  ]

------------------------------------------------------------------------
-- Fixtures

-- | The octets given, in order, then a fixed sequence. Each draw must be
-- as long as what is given for it.
scripted :: [ByteString] -> IO (Int -> IO ByteString)
scripted given = do
  left <- newIORef given
  rest <- seeded 5
  pure $ \n -> readIORef left >>= \case
    [] -> rest n
    bs : more
      | B.length bs == n -> writeIORef left more >> pure bs
      | otherwise -> fail ("a draw of " ++ show n ++ " octets, for " ++ show (B.length bs) ++ " given")

resetKey, hashKey, tokenKey :: ByteString
resetKey = B.replicate 32 0x01
hashKey = B.replicate 32 0x02
tokenKey = B.replicate 32 0x03

-- | An endpoint whose keys are those above, and whose next draws are
-- those given.
endpointWith :: (AdmissionSettings -> AdmissionSettings) -> [ByteString] -> IO EndpointShell
endpointWith f given = do
  draw <- scripted ([resetKey, hashKey, tokenKey] ++ given)
  newEndpointShellFrom draw defaultEndpointSettings { esAdmission = f defaultAdmissionSettings } t0

plain, retrying :: AdmissionSettings -> AdmissionSettings
plain = id
retrying s = s { alwaysRetry = True }

-- | A datagram in a buffer that is written over before the answers are
-- looked at, so that one which kept a slice of it is seen.
arrives :: EndpointShell -> Time -> PathInfo -> ByteString -> IO [Answer]
arrives es now p bs = do
  let buffer = B.copy bs
  answers <- buffer `seq` datagram es now p buffer
  BU.unsafeUseAsCStringLen buffer $ \(b, n) -> fillBytes b 0xff n
  pure answers

clientDcid, clientScid :: ByteString
clientDcid = "original"
clientScid = "client-scid"

keysOf :: ByteString -> IO (PacketKeys, PacketKeys)
keysOf dcid = do
  (c, s) <- initialSecrets dcid
  (,) <$> made c <*> made s
  where made secret = newPacketKeys AES128GCM secret >>= maybe (fail "no Initial keys") pure

-- | A client's Initial, a PING in 1200 octets.
initialFor :: ByteString -> ByteString -> ByteString -> IO ByteString
initialFor dcid scid token = initialOf 1200 dcid scid token

initialOf :: Int -> ByteString -> ByteString -> ByteString -> IO ByteString
initialOf size dcid scid token = do
  (client, _) <- keysOf dcid
  let header n = longHeader Initial dcid scid token 2 7 n
      payload = size - B.length (header 1000) - 16
      h = header (payload + 16)
  sealWith client (OutPacket InitialSpace (KeyId 0) 7 h (B.length h - 2) (B.cons 1 (B.replicate (payload - 1) 0)))

clientsInitial :: IO ByteString
clientsInitial = initialFor clientDcid clientScid ""

-- | A 1-RTT packet, as far as an endpoint can tell.
shortTo :: ByteString -> Int -> ByteString
shortTo dcid size = B.take size ("\x41" <> dcid <> B.replicate size 0x77)

fails :: String -> [Answer] -> IO a
fails what as = fail (what ++ ": " ++ show as)

accepted :: EndpointShell -> Time -> PathInfo -> ByteString -> IO (ConnHandle, NewConn)
accepted es now p d = arrives es now p d >>= \case
  [Begin h nc d'] | d' == d -> pure (h, nc)
  as -> fails "not accepted" as

-- | The Retry an Initial draws: its source ID and its token.
retryOf :: EndpointShell -> Time -> PathInfo -> ByteString -> IO (ByteString, ByteString)
retryOf es now p d = arrives es now p d >>= \case
  [Reply p' r] | p' == p, Parsed q <- parsePacket 0 r 0, packetType q == Retry -> pure (packetScid q, packetToken q)
  as -> fails "no Retry" as

-- | The refusal in an answer, read as its client would.
refusedWith :: ByteString -> [Answer] -> IO (Maybe (ByteString, ByteString, Word64, [Frame]))
refusedWith dcid = \case
  [Reply _ r] | [(0, Parsed q)] <- parseDatagram 0 r, packetType q == Initial, B.null (packetToken q) -> do
    (_, server) <- keysOf dcid
    fmap (\(pn, fs) -> (packetDcid q, packetScid q, pn, fs)) <$> openCopy server Nothing r 0 q
  _ -> pure Nothing

from :: Word32 -> PathInfo
from ip = path { pathRemote = Address (IPv4 ip) 50000 }

after' :: Word64 -> Time
after' ns = let Time t = t0 in Time (t + ns)

------------------------------------------------------------------------
-- Version Negotiation

-- = https://www.rfc-editor.org/rfc/rfc9000#section-6.1
-- # If the version selected by the client is not acceptable to the server,
-- # the server responds with a Version Negotiation packet; see
-- # Section 17.2.1.  This includes a list of versions that the server
-- # will accept.
versions :: Property
versions = forAll ids $ \(dcid, scid) -> forAll octets4 $ \random -> forAll arbitrary $ \same -> ioProperty $ do
  let -- the version that these random octets would make, or another
      asked | same = B.map (\b -> b .&. 0xf0 .|. 0x0a) random
            | otherwise = "\x6b\x33\x43\xcf"
      d = B.concat ["\xc0", asked, sized dcid, sized scid, B.replicate 1200 0x55]
      sized b = B.cons (fromIntegral (B.length b)) b
  es <- endpointWith plain ["\xff" <> random]
  as <- arrives es t0 path d
  pure $ counterexample (show as) $ case as of
    [Reply p r] | p == path, Just (b0, 0, theirs, ours, vs) <- readVersions r ->
      cover 30 same "the version asked for drawn" $
        (b0 .&. 0xc0 === 0xc0) .&&. theirs === scid .&&. ours === dcid .&&. case vs of
          [reserved, 1] -> reserved .&. 0x0f0f0f0f === 0x0a0a0a0a .&&. reserved =/= number asked
          _ -> property False
    _ -> property False
  where
    ids = (,) <$> anId <*> anId
    anId = choose (0, 255) >>= fmap B.pack . vector
    octets4 = B.pack <$> vector 4
    number = B.foldl' (\n b -> n `shiftL` 8 .|. fromIntegral b) (0 :: Word32)
    readVersions r = do
      (b0, r1) <- B.uncons r
      let (v, r2) = B.splitAt 4 r1
      (theirs, r3) <- counted r2
      (ours, r4) <- counted r3
      if B.length r4 `mod` 4 /= 0 then Nothing else Just (b0, number v, theirs, ours, each r4)
    counted r = (\(n, r') -> B.splitAt (fromIntegral n) r') <$> B.uncons r
    each r = if B.null r then [] else let (v, r') = B.splitAt 4 r in number v : each r'

------------------------------------------------------------------------
-- Connection IDs

tokenOf :: ByteString -> IO ByteString
tokenOf cid = B.take 16 <$> hmacSha256 resetKey cid

idsDrawn :: Property
idsDrawn = ioProperty $ do
  es <- endpointWith plain ["seven-1", "\x01", "seven-2", "\x02"]
  (_, a) <- accepted es t0 path =<< clientsInitial
  (_, b) <- accepted es t0 (from 2) =<< clientsInitial
  ta <- tokenOf "\xe7seven-1"
  tb <- tokenOf "\xe7seven-2"
  pure $ (ncOurId a, ncSpin a) === ((ConnectionId "\xe7seven-1", ResetToken ta), True)
    .&&. (ncOurId b, ncSpin b) === ((ConnectionId "\xe7seven-2", ResetToken tb), False)
    .&&. (ncOriginalDcid a, ncClientScid a, ncRetryScid a, ncValidated a)
           === (ConnectionId clientDcid, ConnectionId clientScid, Nothing, False)

idsAgain :: Property
idsAgain = ioProperty $ do
  es <- endpointWith plain ["seven-1", "\x01", "seven-1", "\x01", "seven-2", "\x01", "seven-2", "seven-3", "seven-4"]
  (_, a) <- accepted es t0 path =<< clientsInitial
  (h, b) <- accepted es t0 (from 2) =<< clientsInitial
  given <- connectionEvent es t0 h (WantIds 2)
  pure $ fst (ncOurId a) === ConnectionId "\xe7seven-1" .&&. fst (ncOurId b) === ConnectionId "\xe7seven-2"
    .&&. case given of
      [Tell h' (LocalIds ids)] -> h' === h .&&. map fst ids === [ConnectionId "\xe7seven-3", ConnectionId "\xe7seven-4"]
      _ -> counterexample (show given) False

idsStuck :: Property
idsStuck = ioProperty $ do
  es <- newEndpointShellFrom (\n -> pure (B.replicate n 0x11)) defaultEndpointSettings t0
  (h, _) <- accepted es t0 path =<< clientsInitial
  before <- shellCounts es
  second <- try (arrives es t0 (from 2) =<< clientsInitial)
  wanted <- try (connectionEvent es t0 h (WantIds 1))
  counts <- shellCounts es
  let stuck r = case r of
        Left (EndpointFailed e) -> maybe False (const True) (fromException e :: Maybe ShellBug)
        Right _ -> False
  pure (stuck second .&&. stuck wanted .&&. counts === before)

-- | An endpoint, with a connection, whose random octets then fail so.
drawing :: Exception e => e -> IO (EndpointShell, ConnHandle)
drawing e = do
  works <- newIORef True
  es <- newEndpointShellFrom (\n -> readIORef works >>= \w -> if w then pure (B.replicate n 0x11) else throwIO e) defaultEndpointSettings t0
  (h, _) <- accepted es t0 path =<< clientsInitial
  writeIORef works False
  pure (es, h)

drawFails :: Property
drawFails = ioProperty $ do
  (es, h) <- drawing (userError "no octets")
  before <- shellCounts es
  atDatagram <- try (arrives es t0 (from 2) =<< clientsInitial)
  atEvent <- try (connectionEvent es t0 h (WantIds 1))
  counts <- shellCounts es
  atStart <- try (newEndpointShellFrom (\_ -> throwIO (userError "no octets")) defaultEndpointSettings t0)
  let ended r = case r of
        Left (EndpointFailed e) -> fromException e === Just (userError "no octets")
        Right _ -> counterexample "no exception" False
  pure (ended atDatagram .&&. ended atEvent .&&. ended (() <$ atStart) .&&. counts === before)

drawKilled :: Property
drawKilled = ioProperty $ do
  (es, h) <- drawing ThreadKilled
  atDatagram <- try (arrives es t0 (from 2) =<< clientsInitial)
  atEvent <- try (connectionEvent es t0 h (WantIds 1))
  let left r = either (\e -> fromException (e :: SomeException)) (const Nothing) r
  pure (map left [atDatagram, atEvent] === [Just ThreadKilled, Just ThreadKilled])

ownersTold :: Property
ownersTold = ioProperty $ do
  es <- endpointWith plain []
  told <- ownersAlive es t0 10000
  refused <- arrives es t0 path =<< clientsInitial
  _ <- ownersAlive es t0 9999
  (_, _) <- accepted es t0 path =<< clientsInitial
  pure (told === [] .&&. counterexample (show refused) (isReply refused))

events :: Property
events = ioProperty $ do
  es <- endpointWith plain []
  d <- clientsInitial
  (h, nc) <- accepted es t0 path d
  let to (ConnectionId cid) = shortTo cid 40
      is as p = counterexample (show as) (as === p)
  again <- arrives es t0 path d
  none <- connectionEvent es t0 h HandshakeCompleted
  open <- shellCounts es
  [Tell h' (LocalIds [(one, _), (two, _)])] <- connectionEvent es t0 h (WantIds 2)
  routed <- mapM (\cid -> arrives es t0 path (to cid)) [fst (ncOurId nc), one, two]
  _ <- connectionEvent es t0 h (RetireId one)
  retired <- arrives es t0 path (to one)
  ended <- connectionEvent es t0 h ConnClosed
  gone <- arrives es t0 path (to two)
  late <- mapM (connectionEvent es t0 h)
    [HandshakeCompleted, ConnClosed, WantIds 2, RetireId two, PeerToken path (ResetToken (B.replicate 16 9)) True]
  counts <- shellCounts es
  pure $ conjoin
    [ is again [Deliver h path d], none === [], countHandshakes open === 0, h' === h
    , routed === [[Deliver h path (to cid)] | cid <- [fst (ncOurId nc), one, two]]
    , counterexample (show retired) (isReply retired), ended === [], counterexample (show gone) (isReply gone)
    , late === replicate 5 [], counts === EndpointCounts 0 0 0 0 0 0 0 0 ]

isReply :: [Answer] -> Bool
isReply as = case as of
  [Reply _ _] -> True
  _ -> False

------------------------------------------------------------------------
-- Stateless resets

resetsSent :: Property
resetsSent = ioProperty $ do
  es <- endpointWith plain []
  (h, nc) <- accepted es t0 path =<< clientsInitial
  _ <- connectionEvent es t0 h ConnClosed
  let (ConnectionId cid, ResetToken token) = ncOurId nc
  checks <- forM [(22, 21), (43, 42), (100, 42), (100, 42)] $ \(size, expected) -> do
    as <- arrives es t0 path (shortTo cid size)
    case as of
      [Reply p r] -> pure (B.take (B.length r - 16) r,
        p === path .&&. B.length r === expected .&&. B.takeEnd 16 r === token .&&. B.head r .&. 0xc0 === 0x40)
      _ -> fails "no reset" as
  -- a connection ID never ours has another token
  other <- arrives es t0 path (shortTo "\xe7nobody's" 100)
  expected <- tokenOf "\xe7nobody'"
  pure $ conjoin (map snd checks) .&&. nub (map fst checks) === map fst checks
    .&&. case other of
      [Reply _ r] -> B.takeEnd 16 r === expected .&&. expected =/= token
      _ -> counterexample (show other) False

-- | The two of 'shellsResets' in hyperdrive-quic/test-ngtcp2/PathTests.hs.
resetOctets :: Property
resetOctets = ioProperty $ do
  es <- endpointWith plain [B.pack [0xf1 .. 0xf5], B.pack [0x81 .. 0x9a]]
  small <- arrives es t0 path (shortTo gone 22)
  large <- arrives es t0 path (shortTo gone 1200)
  pure $ small === [Reply path (B.pack [0x71, 0xf2, 0xf3, 0xf4, 0xf5] <> token)]
    .&&. large === [Reply path (B.pack (0x41 : [0x82 .. 0x9a]) <> token)]
  where
    gone = "4\0\0\0\0\0\0\1"
    token = B.pack [0x62, 0xb9, 0xa6, 0xd6, 0x40, 0x6e, 0x53, 0x94, 0x5a, 0x43, 0x68, 0x2f, 0x1c, 0x02, 0xcc, 0xbd]

resetsFound :: Property
resetsFound = ioProperty $ do
  es <- endpointWith plain []
  (h, _) <- accepted es t0 path =<< clientsInitial
  let token = B.pack [1 .. 16]
      reset = "\x55" <> B.replicate 30 0x99 <> token
      altered = B.init reset <> "\x00"
  before <- arrives es t0 path reset
  told <- connectionEvent es t0 h (PeerToken path (ResetToken token) True)
  found <- arrives es t0 path reset
  others <- sequence [arrives es t0 path altered, arrives es t0 (from 2) reset]
  _ <- connectionEvent es t0 h (PeerToken path (ResetToken token) False)
  over <- arrives es t0 path reset
  pure $ told === [] .&&. found === [Tell h PeerReset]
    .&&. counterexample (show (before, others, over)) (all isReply (before : over : others))

------------------------------------------------------------------------
-- Retry

retryMade :: Property
retryMade = ioProperty $ do
  -- a client whose ID is one that we could draw, and draw first
  let theirs = "\xe7" <> "guessed"
  es <- endpointWith retrying ["guessed", "seven-1", "8-octets"]
  d <- initialOf 600 theirs clientScid ""
  as <- arrives es t0 path (d <> d)
  case as of
    [Reply p r] -> do
      tag <- retryIntegrityTag (retryPseudoPacket theirs (B.dropEnd 16 r))
      pure $ p === path .&&. B.takeEnd 16 r === tag .&&. case parsePacket 0 r 0 of
        Parsed q -> (packetType q, packetDcid q, packetScid q) === (Retry, clientScid, "\xe7seven-1")
                      .&&. B.take 4 (packetToken q) === "hdR1" .&&. B.take 8 (B.drop 5 (packetToken q)) === "8-octets"
                      -- the time and the original ID are not in the clear
                      .&&. property (not (theirs `B.isInfixOf` packetToken q))
        other -> counterexample (show other) False
    _ -> pure (counterexample (show as) False)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.2
-- # Upon receiving the client's Initial packet, the server can request
-- # address validation by sending a Retry packet (Section 17.2.5)
-- # containing a token.
retryTaken :: Property
retryTaken = forAll (choose (8, 20) >>= fmap B.pack . vector) $ \original ->
  forAll (choose (0, 20) >>= fmap B.pack . vector) $ \scid -> forAll (arbitrary >>= \v6 -> pure (if v6 then path6 else path)) $ \p ->
    ioProperty $ do
      es <- endpointWith retrying []
      (ours, token) <- retryOf es t0 p =<< initialFor original scid ""
      (_, nc) <- accepted es t0 p =<< initialFor ours scid token
      pure $ (ncOriginalDcid nc, ncRetryScid nc, ncClientScid nc, ncValidated nc, ncPath nc)
        === (ConnectionId original, Just (ConnectionId ours), ConnectionId scid, True, p)

path6 :: PathInfo
path6 = PathInfo (Address (IPv6 0x20010db800000000 1) 4433) (Address (IPv6 0x20010db800000000 2) 50000)

-- | What a client can change between its two Initials.
data Change = OurIp | OurPort | TheirIp | TheirPort | Family | Scid | Dcid | Bit Int | Cut Int | Longer
  deriving (Show)

tokenBound :: Property
tokenBound = forAll genChange $ \change -> ioProperty $ do
  es <- endpointWith retrying []
  (ours, token) <- retryOf es t0 path =<< clientsInitial
  let (l, lp) = ipv4 (pathLocal path)
      (r, rp) = ipv4 (pathRemote path)
      same = (path, ours, clientScid, token)
      (p, dcid, scid, tok) = case change of
        OurIp -> (path { pathLocal = Address (IPv4 (l + 1)) lp }, ours, clientScid, token)
        OurPort -> (path { pathLocal = Address (IPv4 l) (lp + 1) }, ours, clientScid, token)
        TheirIp -> (path { pathRemote = Address (IPv4 (r + 1)) rp }, ours, clientScid, token)
        TheirPort -> (path { pathRemote = Address (IPv4 r) (rp + 1) }, ours, clientScid, token)
        Family -> (path { pathRemote = Address (IPv6 0 (0xffff00000000 .|. fromIntegral r)) rp }, ours, clientScid, token)
        Scid -> (path, ours, "client-scie", token)
        Dcid -> (path, B.init ours <> "?", clientScid, token)
        -- after the mark, without which it is as none
        Bit n -> let at = 32 + n `mod` (8 * B.length token - 32) in (path, ours, clientScid, flipped at token)
        Cut n -> (path, ours, clientScid, B.take (4 + n `mod` (B.length token - 4)) token)
        Longer -> (path, ours, clientScid, token <> "\x00")
      flipped at t = let (a, b) = B.splitAt (at `div` 8) t in a <> B.cons (B.head b `complementBit` (at `mod` 8)) (B.tail b)
  as <- arrives es t0 p =<< initialFor dcid scid tok
  refused <- refusedWith dcid as
  good <- let (p', d, s, t) = same in arrives es t0 p' =<< initialFor d s t
  pure $ counterexample (show as) $ fmap (\(_, _, _, fs) -> fs) refused === Just [closeFor invalidToken]
    .&&. counterexample (show good) (case good of { [Begin _ _ _] -> True; _ -> False })
  where
    ipv4 a = case a of
      Address (IPv4 ip) port -> (ip, port)
      Address (IPv6 _ _) _ -> error "the fixtures' path is IPv4"
    genChange = frequency [ (8, elements [OurIp, OurPort, TheirIp, TheirPort, Family, Scid, Dcid, Longer])
                          , (6, Bit <$> choose (0, 10000)), (2, Cut <$> choose (0, 10000)) ]

closeFor :: TransportError -> Frame
closeFor (TransportError code) = ConnectionClose code (Just 0) ""

-- | Made and used at these times, in nanoseconds from the process's
-- start, by one endpoint: is it good? The periods are of 120 s.
tokenTimes :: Property
tokenTimes = conjoin
  [ goes made used good
  | (made, used, good) <-
      [ (s 1, s 1, True), (s 1, s 11, True), (s 1, s 11 + 1, False)
      , (s 1 + 1, s 1, False)                                -- made later than now
      , (s 115, s 121, True), (s 115, s 125, True), (s 115, s 125 + 1, False)
      , (s 120, s 119, False)                                -- of the next period
      , (s 115, s 245, False), (s 1, s 1 + 256 * s 120, False) -- the period's octet comes around
      , (s (120 * 256 - 1), s (120 * 256 + 1), True) ] ]
  where
    s n = n * 1000000000 :: Word64
    goes made used good = counterexample (show (made, used)) $ ioProperty $ do
      draw <- scripted [resetKey, hashKey, tokenKey]
      es <- newEndpointShellFrom draw defaultEndpointSettings { esAdmission = retrying defaultAdmissionSettings } (Time 0)
      (ours, token) <- retryOf es (Time made) path =<< clientsInitial
      as <- arrives es (Time used) path =<< initialFor ours clientScid token
      pure $ counterexample (show as) $ (case as of { [Begin _ _ _] -> True; _ -> False }) === good

tokenNonces :: Property
tokenNonces = ioProperty $ do
  es <- endpointWith retrying []
  d <- clientsInitial
  tokens <- replicateM 20 (snd <$> retryOf es t0 path d)
  let nonces = map (B.take 8 . B.drop 5) tokens
  pure (length (nub nonces) === 20 .&&. length (nub (map (B.drop 13) tokens)) === 20)

-- | Two tokens with the same random octets and all else the same, a
-- period apart: under one key, their sealed octets would differ just
-- where the times do.
tokenKeys :: Property
tokenKeys = ioProperty $ do
  es <- endpointWith retrying ["seven-1", "8-octets", "seven-1", "8-octets"]
  d <- clientsInitial
  let next = after' 120000000000
      time (Time t) = B.pack [ fromIntegral (t `shiftR` s) | s <- [56, 48 .. 0] ]
      made = B.take 8 . B.drop 13
  (_, a) <- retryOf es t0 path d
  (_, b) <- retryOf es next path d
  pure $ B.take 8 (B.drop 5 a) === B.take 8 (B.drop 5 b)
    .&&. B.packZipWith xor (made a) (made b) =/= B.packZipWith xor (time t0) (time next)

-- | The whole token, so that its key is seen to be from the token key:
-- were it from the reset key, a stateless reset would show half of a
-- period's secret to whoever sends the period's number as an ID.
tokenByHand :: Property
tokenByHand = ioProperty $ do
  es <- endpointWith retrying ["seven-1", "8-octets"]
  (ours, token) <- retryOf es t0 path =<< clientsInitial
  -- t0 is one second, in period 0
  secret <- hmacSha256 tokenKey (B.replicate 8 0)
  keys <- newPacketKeys AES128GCM secret >>= maybe (fail "no keys") pure
  let clear = "hdR1\x00" <> "8-octets"
      bound = B.concat
        [ "\x04\x7f\x00\x00\x01\x11\x51", "\x04\x7f\x00\x00\x01\xc3\x50"   -- 127.0.0.1, ports 4433 and 50000
        , "\x0b", clientScid, "\x08", ours, "\x00\x00\x00\x01" ]
      body = "\x00\x00\x00\x00\x3b\x9a\xca\x00" <> clientDcid
      header = bound <> clear
      number = B.foldl' (\n b -> n `shiftL` 8 .|. fromIntegral b) 0 "8-octets"
      size = B.length header + B.length body + 16
  sealed <- allocaBytes size $ \p -> do
    BU.unsafeUseAsCStringLen (header <> body) $ \(from', n) -> copyBytes (castPtr p) from' n
    sealInPlace keys number p (B.length header) (B.length body) size >>= \case
      Nothing -> fail "not sealed"
      Just n -> B.packCStringLen (castPtr p `plusPtr` B.length header, n)
  pure (token === clear <> sealed)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.1
-- # These tokens are carried
-- # in the same field but require different handling from servers.
foreignToken :: Property
foreignToken = conjoin
  [ counterexample (show token) $ ioProperty $ do
      d <- initialFor clientDcid clientScid token
      es <- endpointWith plain []
      (_, nc) <- accepted es t0 path d
      es' <- endpointWith retrying []
      _ <- retryOf es' t0 path d
      pure (ncValidated nc === False .&&. ncOriginalDcid nc === ConnectionId clientDcid)
  | token <- ["x", "hdR", "hdR2" <> B.replicate 60 7, B.replicate 100 0] ]

anothersToken :: Property
anothersToken = ioProperty $ do
  es <- endpointWith retrying []
  draw <- seeded 99
  es' <- newEndpointShellFrom draw defaultEndpointSettings t0
  (ours, token) <- retryOf es t0 path =<< clientsInitial
  refused <- refusedWith ours =<< arrives es' t0 path =<< initialFor ours clientScid token
  pure (fmap (\(_, _, _, fs) -> fs) refused === Just [closeFor invalidToken])

------------------------------------------------------------------------
-- Refusals

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # Sending a CONNECTION_CLOSE of type 0x1d in an Initial or Handshake
-- # packet could expose application state or be used to alter application
-- # state.
refusals :: Property
refusals = forAll (choose (8, 20) >>= fmap B.pack . vector) $ \dcid ->
  forAll (choose (0, 20) >>= fmap B.pack . vector) $ \scid -> ioProperty $ do
    es <- endpointWith plain []
    none <- refuseNew es t0
    d <- initialFor dcid scid ""
    as <- arrives es t0 path d
    refused <- refusedWith dcid as
    counts <- shellCounts es
    pure $ none === [] .&&. counterexample (show as) (refused === Just (scid, dcid, 0, [closeFor connectionRefused]))
      .&&. countConnections counts === 0

unauthentic :: Property
unauthentic = ioProperty $ do
  draw <- scripted [resetKey, hashKey, tokenKey]
  es <- newEndpointShellFrom draw defaultEndpointSettings { esRefusals = BucketSettings 3 0 } t0
  _ <- refuseNew es t0
  d <- clientsInitial
  bad <- arrives es t0 path (B.init d <> "\xaa")
  -- the first packet is what must open; the rest is not looked at
  short <- initialOf 600 clientDcid clientScid ""
  coalesced <- arrives es t0 path (short <> B.replicate 600 0x99)
  second <- arrives es t0 path (B.replicate 1 0xc3 <> B.drop 1 d)
  empty <- arrives es t0 path d
  long <- truncatedDatagram es t0 path
  pure $ bad === [Unauthentic] .&&. counterexample (show coalesced) (isReply coalesced)
    .&&. counterexample (show second) (second === [Unauthentic]) .&&. empty === [Ignored BucketEmpty]
    .&&. long === [Ignored TruncatedDatagram]

------------------------------------------------------------------------
-- Keys

keysFreed :: Property
keysFreed = ioProperty $ do
  d <- clientsInitial
  let period n = after' (n * 120000000000)
  es <- endpointWith retrying []
  earlier <- unreleasedPacketKeys
  made <- forM [0, 0, 1, 2, 5] $ \n -> retryOf es (period n) path d >> subtract earlier <$> unreleasedPacketKeys
  _ <- refuseNew es (period 5)
  as <- arrives es (period 5) path d
  refused <- subtract earlier <$> unreleasedPacketKeys
  closeEndpointShell es
  closed <- subtract earlier <$> unreleasedPacketKeys
  pure (made === [1, 1, 2, 2, 1] .&&. counterexample (show as) (isReply as) .&&. refused === 1 .&&. closed === 0)
