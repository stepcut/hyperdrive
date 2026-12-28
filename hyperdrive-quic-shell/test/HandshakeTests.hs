{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
-- | Whole handshakes between two shells (docs/quic-design.md, step 2
-- part 3.3c): each test checks the link's invariants ('linkOk') as
-- well as its own claim.
module HandshakeTests
  ( handshakeTests
    -- * For LossCaseTests, InterfaceTests and MigrationShellTests
  , clientOneRtt
  , completes
  , hasCryptoAt
  , levels
  , retriedWith
  , serverCounts
  , untilFinished
  ) where

import Control.Monad (forM, forM_)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Bits (xor)
import Data.IORef
import Data.List (partition)
import Data.Maybe (fromMaybe, isJust)
import Hyperdrive.QUIC.Connection (connBuffered, connCrypto, connDiscarded, connKeys, connOurId, connPeerId, connPeerParameters, connReceived, connSent, connSpace, connState, connValidated, ourTransportParameters)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error (cryptoError, transportParameterError)
import Hyperdrive.QUIC.Frame (Frame(..), encodeFrames)
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..), Parsed(..), longHeader, parseDatagram, retryPacket, retryPseudoPacket)
import Hyperdrive.QUIC.Space (SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import qualified Hyperdrive.QUIC.Stream as St
import Hyperdrive.QUIC.Shell
import Hyperdrive.QUIC.Shell.Endpoint (Answer(..), datagram)
import Hyperdrive.QUIC.Time (milliseconds)
import qualified Hyperdrive.QUIC.TransportParameters as TP
import Hyperdrive.TLS.QUIC (PacketKeys, Suite(..), initialSecrets, newPacketKeys, packetKeysSecret, retryIntegrityTag, unreleasedPacketKeys)
import Harness
import Test.QuickCheck
import Test.Tasty (DependencyType(..), TestTree, after, testGroup)
import Test.Tasty.QuickCheck (testProperty)

handshakeTests :: TestTree
handshakeTests = testGroup "Handshakes between two shells (step 2, part 3.3c)"
  [ testProperty "both confirmed; parameters as sent; HANDSHAKE_DONE acknowledged" (once confirmedBoth)
  , testProperty "the 3x limit: held, a padded Initial ACK's credit, then validation" (once threeTimes)
  , testProperty "a datagram whose packets are all discarded still counts toward the limit" (once discardedCounts)
  , testProperty "the flight cap: the rest after validation" (once flightCap)
  , testProperty "keys discarded when RFC 9001 Section 4.9 says; a late Finished dropped" (once keyDiscard)
  , testProperty "the client's two replies reordered: a late Initial ACK dropped" (once repliesReordered)
  , testProperty "early 1-RTT through Probe: buffered, replayed, acknowledged" (once earlyProbe)
  , testProperty "early 1-RTT at the server alone: ten buffered, the eleventh dropped" (once elevenPings)
  , testProperty "early 1-RTT replayed once the datagram is read: a packet behind the Finished opened too" (once replayedAfter)
  , testProperty "a corrupted Handshake packet: undecryptable, counted, the rest goes on" (once corrupted)
  , testProperty "a bogus packet in front: the packets after it still processed" (once bogusInFront)
  , testProperty "reordered within a level: the out-of-order CRYPTO kept intact" (once reordered)
  , testProperty "what the core was given of a packet stays as it was when the next datagrams come" (once givenStays)
  , testProperty "Retry: a new Initial with the token, the whole ClientHello, the IDs checked" (once retried)
  , testProperty "after a Retry, the server naming the wrong original ID: closed" (once wrongOriginal)
  , testProperty "HelloRetryRequest: two ClientHellos, completed" (once helloRetry)
  , testProperty "a ClientHello across two Initials (X25519MLKEM768)" (once twoInitials)
  , testProperty "each of the three suites" (once suites)
  , testProperty "no ALPN in common: the server closes with 0x0178" (once noAlpn)
  , testProperty "a KeyUpdate in 1-RTT CRYPTO: the client closes with 0x010a" (once keyUpdateRefused)
  , testProperty "CRYPTO TLS refuses to be given: the server closes, no shell bug (coverage audit SH-1)" (once provideRefused)
  , testProperty "CRYPTO behind the client's Finished in its packet: no shell bug (step 5, the hostile client)" (once behindFinished)
  , testProperty "a datagram full of junk packets: each counted, only the first a step of the core (Fable's review of step 5, L2)" (once junkOneStep)
  , testProperty "TLS's verdict on a packet before the next packet's error in the datagram (part 5)" (once verdictFirst)
  , testProperty "a client that stops after its first flight: ended at the handshake's deadline, TLS freed (part 5)" (once stoppedClient)
    -- the keys are counted for the process: alone, after every other test
  , after AllFinish "!/SH-3/" $
      testProperty "the server's session freed at confirmation; every session and key freed by the shell, not the collector (SH-3)" (once freedByShell)
  , testProperty "random handshakes: every invariant on the wire" (withMaxSuccess 100 (checkCoverage prop_handshakes))
  ]

------------------------------------------------------------------------
-- Helpers

stateOf :: Link -> End -> IO State
stateOf l e = connState <$> connOf l e

-- | The handshake run to the end, then the link's invariants.
completes :: Link -> IO Property
completes l = do
  flush l
  states <- (,) <$> stateOf l TheServer <*> stateOf l TheClient
  ok <- linkOk l
  pure (states === (Confirmed, Confirmed) .&&. ok)

hasCryptoAt :: Level -> Rec -> Bool
hasCryptoAt lvl r = not (null [ () | p <- rPkts r, pkLevel p == lvl, Crypto {} <- fromMaybe [] (pkFrames p) ])

levels :: Rec -> [Level]
levels r = map pkLevel (rPkts r)

-- | The handshake up to the client's Finished, which is held back and
-- returned; everything else the client sent delivered.
untilFinished :: Link -> IO ByteString
untilFinished l = do
  deliverAll l TheServer
  deliverAll l TheClient
  replies <- held l TheServer
  recs <- mapM (recordOf l) replies
  let (fin, others) = partition (maybe False (hasCryptoAt HandshakeSpace) . snd) (zip replies recs)
  mapM_ (deliver l TheServer . fst) others
  case fin of
    [(f, _)] -> pure f
    _ -> fail ("the client's Finished: " ++ show (length fin) ++ " datagrams")

-- | The client's 1-RTT write key, as the server's read key.
clientOneRtt :: Link -> IO (PacketKeys, Bool)
clientOneRtt l = do
  c <- connOf l TheClient
  case K.writeKey ApplicationSpace (connKeys c) of
    Just (k, phase) -> (\ks -> (fromMaybe (error "no key") ks, phase)) <$> keyFor (lClient l) k
    Nothing -> fail "the client has no 1-RTT key"

------------------------------------------------------------------------
-- The tests

-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.1.2
-- # the TLS handshake is considered confirmed at the
-- # server when the handshake completes.
confirmedBoth :: Property
confirmedBoth = ioProperty $ do
  l <- start defaultSetup
  flush l
  s <- connOf l TheServer
  c <- connOf l TheClient
  so <- outputsOf l TheServer
  co <- outputsOf l TheClient
  wiped <- wipedAtFree (lServer l)
  ok <- linkOk l
  let params role conn = either (const Nothing) Just (TP.decodeTransportParameters role (ourTransportParameters conn))
  pure $ counterexample (show (dropsOf so, dropsOf co)) $
    (connState s, connState c) === (Confirmed, Confirmed)
    -- TLS agreed on an ALPN of ours (the core closes on any other)
    .&&. counterexample "the server's endpoint told once" ([ () | ToEndpoint HandshakeCompleted <- so ] === [()])
    .&&. counterexample "the client's parameters, as it sent them" (connPeerParameters s === params TP.Client c)
    .&&. counterexample "the server's parameters, as it sent them" (connPeerParameters c === params TP.Server s)
    .&&. counterexample "HANDSHAKE_DONE acknowledged" (S.largestAcked (connSpace ApplicationSpace s) === Just 1)   -- and its connection IDs, in 1
    .&&. counterexample "TLS's secrets wiped when freed" (wiped === Just True)
    .&&. counterexample "nothing dropped" (dropsOf so ++ dropsOf co === [])
    .&&. ok

-- | Sent and received at the server, and whether its Handshake flight
-- is all sent.
serverCounts :: Link -> IO (Int, Int, Bool, Bool)
serverCounts l = do
  s <- connOf l TheServer
  pure (connSent s, connReceived s, connValidated s, maybe True (not . St.sendWants) (connCrypto HandshakeSpace s))

-- room for another Handshake packet with CRYPTO: its header, a frame,
-- an octet, the tag
minPacket :: Int
minPacket = 64

-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1
-- # Prior to validating the client address, servers MUST NOT send more
-- # than three times as many bytes as the number of bytes they have
-- # received.
threeTimes :: Property
threeTimes = ioProperty $ do
  l <- start defaultSetup { suCert = "rsa5-4096" }
  deliverAll l TheServer
  (sent1, recv1, v1, done1) <- serverCounts l
  -- the client answers the ServerHello's datagram with an Initial ACK
  -- alone, padded
  deliverAll l TheClient
  replies <- held l TheServer
  recs <- mapM (recordOf l) replies
  case replies of
    first : rest -> do
      deliver l TheServer first
      (sent2, recv2, v2, done2) <- serverCounts l
      mapM_ (deliver l TheServer) rest
      (_, _, v3, _) <- serverCounts l
      p <- completes l
      pure $ counterexample (show [(sent1, recv1, v1, done1), (sent2, recv2, v2, done2)]) $
        (recv1, v1, done1) === (1200, False, False)
        .&&. counterexample "held at three times" (sent1 <= 3600 .&&. 3600 - sent1 < minPacket)
        .&&. counterexample "the first reply an Initial alone, padded"
               (fmap levels (headMaybe recs >>= id) === Just [InitialSpace] .&&. B.length first === 1200)
        .&&. (recv2, v2, done2) === (2400, False, False)
        .&&. counterexample "its credit used, and held again" (sent2 <= 7200 .&&. sent2 > sent1 + 3600 - minPacket .&&. 7200 - sent2 < minPacket)
        .&&. counterexample "validated by the Handshake packet after" v3
        .&&. p
    [] -> pure (counterexample "the client sent nothing" False)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1
-- # This includes
-- # datagrams that contain packets that are successfully processed and
-- # datagrams that contain packets that are all discarded.
discardedCounts :: Property
discardedCounts = ioProperty $ do
  l <- start defaultSetup { suCert = "rsa5-2048" }
  [hello] <- queued l TheServer
  deliverAll l TheServer
  (sent1, _, _, done1) <- serverCounts l
  -- the ClientHello's datagram again: every packet a duplicate
  deliver l TheServer hello
  (sent2, recv2, v2, done2) <- serverCounts l
  so <- outputsOf l TheServer
  p <- completes l
  pure $ counterexample (show (sent1, sent2)) $
    counterexample "held first" (not done1)
    .&&. dropsOf so === [DuplicatePacket]
    .&&. (recv2, v2) === (2400, False)
    .&&. counterexample "the rest sent on its credit" (done2 .&&. sent2 > sent1 .&&. sent2 <= 7200)
    .&&. p

flightCap :: Property
flightCap = ioProperty $ do
  l <- start defaultSetup { suCert = "rsa5-2048", suCap = Just 1200 }
  deliverAll l TheServer
  (sent1, _, _, done1) <- serverCounts l
  deliverAll l TheClient
  replies <- held l TheServer
  case replies of
    [initialAck, handshakeAck] -> do
      deliver l TheServer initialAck
      (sent2, _, v2, _) <- serverCounts l
      deliver l TheServer handshakeAck
      (sent3, _, v3, done3) <- serverCounts l
      p <- completes l
      pure $ counterexample (show (sent1, sent2, sent3)) $
        counterexample "one datagram under the cap" (sent1 <= 1200 .&&. not done1)
        .&&. counterexample "an Initial ACK releases nothing under the cap" (sent2 === sent1 .&&. not v2)
        .&&. counterexample "validation releases the rest" (v3 .&&. done3)
        .&&. p
    _ -> pure (counterexample ("the client's replies: " ++ show (map B.length replies)) False)

-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.1
-- # Thus, a client MUST discard Initial keys when it first sends a
-- # Handshake packet and a server MUST discard Initial keys when it first
-- # successfully processes a Handshake packet.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.9.2
-- # An endpoint MUST discard its Handshake keys when the TLS handshake is
-- # confirmed (Section 4.1.2).
keyDiscard :: Property
keyDiscard = ioProperty $ do
  l <- start defaultSetup
  fin <- untilFinished l
  c1 <- connOf l TheClient
  s1 <- connOf l TheServer
  deliver l TheServer fin
  s2 <- connOf l TheServer
  flush l
  c3 <- connOf l TheClient
  -- the Finished again, once the server's Handshake keys are gone
  deliver l TheServer fin
  so <- outputsOf l TheServer
  ok <- linkOk l
  pure $
    counterexample "the client, once it sent a Handshake packet" (connDiscarded c1 === [InitialSpace])
    -- the client's Finished shares a datagram with its first Handshake
    -- packet: the server's first to open
    .&&. counterexample "the server, before a Handshake packet" (connDiscarded s1 === [])
    .&&. counterexample "the server, once it opened one, and confirmed"
           (InitialSpace `elem` connDiscarded s2 .&&. HandshakeSpace `elem` connDiscarded s2)
    .&&. counterexample "the client, confirmed" (HandshakeSpace `elem` connDiscarded c3)
    .&&. counterexample "a late Finished" (take 1 (reverse (dropsOf so)) === [KeysDiscarded])
    .&&. ok

repliesReordered :: Property
repliesReordered = ioProperty $ do
  l <- start defaultSetup
  deliverAll l TheServer
  deliverAll l TheClient
  replies <- held l TheServer
  mapM_ (deliver l TheServer) (reverse replies)
  so <- outputsOf l TheServer
  p <- completes l
  pure $ counterexample (show (map B.length replies)) $
    counterexample "more than one reply" (length replies > 1)
    .&&. dropsOf so === [KeysDiscarded]
    .&&. p

-- | Early 1-RTT made by the client's core (part 3.3 review E1a): two
-- PINGs sent once it completes, before the server has its Finished.
earlyProbe :: Property
earlyProbe = ioProperty $ do
  l <- start defaultSetup
  fin <- untilFinished l
  inputAt l TheClient (Probe 0)
  inputAt l TheClient (Probe 0)
  pings <- held l TheServer
  mapM_ (deliver l TheServer) pings
  buffered <- connBuffered <$> connOf l TheServer
  deliver l TheServer fin
  flush l
  recs <- records l
  co <- outputsOf l TheClient
  p <- completes l
  let serverAcks = [ a | r <- recs, rFrom r == TheServer, pk <- rPkts r, pkLevel pk == ApplicationSpace
                       , Ack { ackLargest = a } <- fromMaybe [] (pkFrames pk) ]
  pure $
    counterexample "two PINGs" (length pings === 2)
    .&&. buffered === 3   -- the client's connection IDs before them
    .&&. counterexample "the server acknowledged both" (any (>= 1) serverAcks)
    .&&. counterexample "the client not closed" (closedWith co === [])
    .&&. p

-- | Early 1-RTT sealed by the test (part 3.3 review E1b): the buffer's
-- limit. Nothing the server sends after is delivered, since it
-- acknowledges packets the client never sent. The client's own packet 0,
-- its connection IDs, is the first of the ten.
elevenPings :: Property
elevenPings = ioProperty $ do
  l <- start defaultSetup
  fin <- untilFinished l
  (keys, phase) <- clientOneRtt l
  ConnectionId sid <- connOurId <$> connOf l TheServer
  forM_ [1 .. 10] $ \pn -> sealOneRtt keys phase sid pn (encodeFrames [Ping]) >>= deliver l TheServer
  s1 <- connOf l TheServer
  deliver l TheServer fin
  s2 <- connOf l TheServer
  so <- outputsOf l TheServer
  recs <- records l
  ps <- linkProblems l
  (_, live) <- shutdown l
  let numbers = [ n | r <- recs, rFrom r == TheServer, pk <- rPkts r, pkLevel pk == ApplicationSpace, Just n <- [pkNumber pk] ]
  pure $ counterexample (show numbers) $
    connBuffered s1 === 10
    .&&. dropsOf so === [BufferedKeysFull]
    .&&. connState s2 === Confirmed
    .&&. counterexample "the ten opened" (map (\(a, b) -> (min a b, max a b)) (S.receivedRanges (connSpace ApplicationSpace s2)) === [(0, 9)])
    -- HANDSHAKE_DONE first, then the replays' ACKs (part 3.3 review C1);
    -- the server's connection IDs went before the client's Finished
    .&&. counterexample "the server's 1-RTT numbers in order" (and (zipWith (<) numbers (drop 1 numbers)) .&&. length numbers > 2)
    .&&. counterexample (unlines ps) (null ps)
    .&&. live === (0, 0)

-- | A long 1-RTT packet, buffered, and then the client's Finished with
-- another 1-RTT packet in its datagram. The Finished sets the first free,
-- which goes through the receive buffer again, but only once the second
-- has been read out of it.
replayedAfter :: Property
replayedAfter = ioProperty $ do
  l <- start defaultSetup
  fin <- untilFinished l
  (keys, phase) <- clientOneRtt l
  ConnectionId sid <- connOurId <$> connOf l TheServer
  sealOneRtt keys phase sid 1 (encodeFrames [Ping, Padding 1100]) >>= deliver l TheServer
  s1 <- connOf l TheServer
  behind <- sealOneRtt keys phase sid 2 (encodeFrames [Ping])
  deliver l TheServer (fin <> behind)
  s2 <- connOf l TheServer
  so <- outputsOf l TheServer
  _ <- shutdown l
  pure $ connBuffered s1 === 2   -- the client's connection IDs before it
    .&&. counterexample "long headers alone before it" ([ () | (_, Parsed p) <- parseDatagram 8 fin, packetType p == OneRtt ] === [])
    .&&. dropsOf so === []
    .&&. counterexample "all three opened" (map (\(a, b) -> (min a b, max a b)) (S.receivedRanges (connSpace ApplicationSpace s2)) === [(0, 2)])

-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.2
-- # Every QUIC packet that is coalesced into a single UDP datagram is
-- # separate and complete.
corrupted :: Property
corrupted = ioProperty $ do
  l <- start defaultSetup
  deliverAll l TheServer
  ds <- held l TheClient
  case ds of
    d : rest | [(_, Parsed _), (_, Parsed hs)] <- parseDatagram 8 d -> do
      let at = packetEnd hs - 20
          bad = B.take at d <> B.singleton (B.index d at `xor` 0x01) <> B.drop (at + 1) d
      deliver l TheClient bad
      c1 <- connOf l TheClient
      deliver l TheClient d
      mapM_ (deliver l TheClient) rest
      co <- outputsOf l TheClient
      p <- completes l
      pure $
        counterexample "the ServerHello read: Handshake keys" (isJust (K.writeKey HandshakeSpace (connKeys c1)))
        .&&. K.failedDecryptions (connKeys c1) === 1
        .&&. take 2 (dropsOf co) === [Undecryptable, DuplicatePacket]
        .&&. p
    _ -> pure (counterexample "the server's first datagram: an Initial and a Handshake packet" False)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.2
-- # For example, if decryption fails (because the keys are
-- # not available or for any other reason), the receiver MAY either
-- # discard or buffer the packet for later processing and MUST attempt to
-- # process the remaining packets.
bogusInFront :: Property
bogusInFront = ioProperty $ do
  l <- start defaultSetup
  deliverAll l TheServer
  ds <- held l TheClient
  let body = B.pack (take 120 (cycle [3, 141, 59, 26, 53, 89, 97]))
      bogus = longHeader Initial (suClientScid defaultSetup) (suServerId defaultSetup) B.empty 2 7 (B.length body) <> body
  case ds of
    d : rest -> do
      deliver l TheClient (bogus <> d)
      mapM_ (deliver l TheClient) rest
      co <- outputsOf l TheClient
      p <- completes l
      pure $ take 1 (dropsOf co) === [Undecryptable] .&&. p
    [] -> pure (counterexample "nothing from the server" False)

-- | The server's third datagram before its second: the third's
-- Handshake CRYPTO waits in the core, out of order.
reordered :: Property
reordered = ioProperty $ do
  l <- start defaultSetup { suCert = "rsa5-2048" }
  deliverAll l TheServer
  ds <- held l TheClient
  case ds of
    [d1, d2, d3] -> do
      mapM_ (deliver l TheClient) [d1, d3, d2]
      p <- completes l
      pure p
    _ -> pure (counterexample ("the server's flight: " ++ show (map B.length ds)) False)

-- | Each packet's plaintext and source ID, copied as the core's step is
-- given them and compared once the datagrams after it have come: they are
-- the shell's own copies, not slices of its reused receive buffer (part
-- 3.3 review C2). The core copies what it keeps, so nothing it does would
-- show it.
givenStays :: Property
givenStays = ioProperty $ do
  let su = defaultSetup { suCert = "rsa5-2048" }
  given <- newIORef []
  let keep _ i _ _ = forM_ (octets i) $ \bs -> let !was = B.copy bs in modifyIORef' given ((bs, was) :)
  sc <- serverConfigFor su
  cc <- withStepObserver keep <$> clientConfigFor su
  Right (client, sent@(Outgoing _ d _ : _, _)) <- newClient cc t0 (clientStartFor su)
  server <- serverFor sc su t0 d
  l <- newLink t0 (suClientDcid su) server client sent
  flush l
  gave <- readIORef given
  _ <- shutdown l
  pure $ counterexample "packets" (length gave > 6) .&&. [ was | (now, was) <- gave, now /= was ] === []
  where
    octets i = case i of
      PacketOpened _ op plain -> [plain, idOf (opScid op)]
      _ -> []
    idOf (ConnectionId i) = i

-- | A Retry for the client's first Initial, as a server would make it.
retryFor :: Setup -> ByteString -> ByteString -> IO ByteString
retryFor su newScid token = do
  let body = retryPacket (suClientScid su) newScid token
  tag <- retryIntegrityTag (retryPseudoPacket (suClientDcid su) body)
  pure (body <> tag)

-- | A client that took a Retry, and the server for its new Initial (its
-- own ID not the Retry's), linked, with the Retry's ID and token. The
-- Retry is the endpoint's, and it opens the token again; by hand for a
-- server's ID it does not make. The server is told another original ID,
-- if one is given.
retriedWith :: Setup -> Maybe ByteString -> IO (Link, Shell, (ByteString, ByteString))
retriedWith su wrong = do
  (sc, sf) <- observed =<< serverConfigFor su
  (cc, cf) <- observed =<< clientConfigFor su
  Right (client, (Outgoing _ first _ : _, _)) <- newClient cc t0 (clientStartFor su)
  let retryScid = B.cons 0xe7 (B.replicate 7 0x44)
      byHand = (,) "a token" $ \d -> serverByHand sc su t0 d (fromMaybe (suClientDcid su) wrong) (Just retryScid)
  (retry, (token, server')) <- if not (routable (suServerId su)) then (, byHand) <$> retryFor su retryScid "a token" else do
    es <- endpointFor su t0 [retryScid]
    answers <- datagram es t0 path first
    case answers of
      [Reply _ r] | (_, Parsed p) : _ <- parseDatagram 8 r -> pure (r, (,) (packetToken p) $
        begun sc es t0 (\nc -> maybe nc (\o -> nc { ncOriginalDcid = ConnectionId o }) wrong))
      _ -> fail ("the endpoint did not send a Retry: " ++ show answers)
  sent@(next, _) <- receive client t0 clientPath retry
  case next of
    Outgoing _ d _ : _ -> do
      server <- server' d
      l <- newLink t0 retryScid server client sent
      watch l TheServer sf
      watch l TheClient cf
      pure (l, client, (retryScid, token))
    [] -> fail "nothing after the Retry"

-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.3
-- # An endpoint MUST treat the absence of the
-- # initial_source_connection_id transport parameter from either endpoint
-- # or the absence of the original_destination_connection_id transport
-- # parameter from the server as a connection error of type
-- # TRANSPORT_PARAMETER_ERROR.
retried :: Property
retried = ioProperty $ do
  let su = defaultSetup
  (l, client, (retryScid, token)) <- retriedWith su Nothing
  -- a second Retry, and a server Initial sealed with the keys from
  -- before the first
  second <- retryFor su (B.replicate 8 0x45) "another"
  (_, o2) <- receive client t0 clientPath second
  (_, oldServer) <- initialSecrets (suClientDcid su)
  Just oldKeys <- newPacketKeys AES128GCM oldServer
  let payload = encodeFrames [Ping] <> B.replicate 1100 0
      header = longHeader Initial (suClientScid su) (suServerId su) B.empty 2 0 (B.length payload + 16)
  stale <- sealWith oldKeys (OutPacket InitialSpace (K.KeyId 0) 0 header (B.length header - 2) payload)
  (_, o3) <- receive client t0 clientPath stale
  recs <- records l
  first <- maybe (fail "nothing sent") pure (headMaybe recs)
  p <- completes l
  c <- connOf l TheClient
  -- every Initial the client sends from then on, after the receive
  -- buffer has held other datagrams, still carries the token as it was
  everyInitial <- (\rs -> [ packetToken pk | r <- rs, rFrom r == TheClient
                                            , (_, Parsed pk) <- parseDatagram 8 (rBytes r)
                                            , packetType pk == Initial ]) <$> records l
  let firstCrypto = [ o | pk <- rPkts first, Crypto o _ <- fromMaybe [] (pkFrames pk) ]
  pure $
    dropsOf o2 === [RetryDiscarded]
    .&&. dropsOf o3 === [Undecryptable]
    .&&. counterexample "the whole ClientHello again, from offset 0" (take 1 firstCrypto === [0])
    .&&. counterexample "to the Retry's ID, with its token"
           ([ (packetDcid pk, packetToken pk) | (_, Parsed pk) <- take 1 (parseDatagram 8 (rBytes first)) ] === [(retryScid, token)])
    .&&. counterexample "then to the server's own ID" (connPeerId c === ConnectionId (suServerId su))
    .&&. counterexample "the token in every later Initial" (length everyInitial > 1 .&&. all (== token) everyInitial)
    .&&. p

headMaybe :: [a] -> Maybe a
headMaybe xs = case xs of
  x : _ -> Just x
  [] -> Nothing

wrongOriginal :: Property
wrongOriginal = ioProperty $ do
  (l, _, _) <- retriedWith defaultSetup (Just (B.replicate 8 0x99))
  flush l
  co <- outputsOf l TheClient
  ps <- linkProblems l
  _ <- shutdown l
  pure $ endedBy co === [transportParameterError] .&&. counterexample (unlines ps) (null ps)

-- | The client's key share is for P-256, the server takes only X25519.
helloRetry :: Property
helloRetry = ioProperty $ do
  l <- start defaultSetup { suClientGroups = "P-256:X25519" }
  flush l
  recs <- records l
  p <- completes l
  let clientHellos = filter (== 1) (handshakeTypes (cryptoStream TheClient InitialSpace recs))
  pure $ counterexample "two ClientHellos" (length clientHellos === 2) .&&. p

twoInitials :: Property
twoInitials = ioProperty $ do
  let su = defaultSetup { suClientGroups = "X25519MLKEM768", suServerGroups = "X25519MLKEM768" }
  l <- start su
  first <- queued l TheServer
  p <- completes l
  pure $ counterexample "two datagrams" (length first === 2) .&&. p

-- = https://www.rfc-editor.org/rfc/rfc9001#section-5.3
-- # QUIC can use any of the cipher suites defined in [TLS13] with the
-- # exception of TLS_AES_128_CCM_8_SHA256.
suites :: Property
suites = ioProperty $ conjoin <$> forM
  [ ("TLS_AES_128_GCM_SHA256", AES128GCM), ("TLS_AES_256_GCM_SHA384", AES256GCM)
  , ("TLS_CHACHA20_POLY1305_SHA256", ChaCha20Poly1305) ] (\(name, suite) -> do
    l <- start defaultSetup { suSuites = Just name }
    flush l
    (keys, phase) <- clientOneRtt l
    secret <- packetKeysSecret keys
    Just mine <- newPacketKeys suite secret
    a <- sealOneRtt keys phase "12345678" 3 (encodeFrames [Ping])
    b <- sealOneRtt mine phase "12345678" 3 (encodeFrames [Ping])
    p <- completes l
    pure (counterexample (show name) (a === b .&&. p)))

noAlpn :: Property
noAlpn = ioProperty $ do
  l <- start defaultSetup { suClientAlpn = Just ["h3"] }
  flush l
  so <- outputsOf l TheServer
  live <- liveKeys (lServer l)
  ps <- linkProblems l
  _ <- shutdown l
  pure $ endedBy so === [cryptoError 120]
    .&&. counterexample "its keys freed" (live === 0)
    .&&. counterexample (unlines ps) (null ps)

-- = https://www.rfc-editor.org/rfc/rfc9001#section-6
-- # Endpoints MUST treat the
-- # receipt of a TLS KeyUpdate message as a connection error of type
-- # 0x010a, equivalent to a fatal TLS alert of unexpected_message; see
-- # Section 4.8.
keyUpdateRefused :: Property
keyUpdateRefused = ioProperty $ do
  l <- start defaultSetup
  flush l
  s <- connOf l TheServer
  Just (k, phase) <- pure (K.writeKey ApplicationSpace (connKeys s))
  Just keys <- keyFor (lServer l) k
  let pn = S.nextPacketNumber (connSpace ApplicationSpace s)
  packet <- sealOneRtt keys phase (suClientScid defaultSetup) pn
              (encodeFrames [Crypto 0 (B.pack [0x18, 0x00, 0x00, 0x01, 0x00])])
  deliver l TheClient packet
  flush l
  co <- outputsOf l TheClient
  ps <- linkProblems l
  _ <- shutdown l
  pure $ endedBy co === [cryptoError 10] .&&. counterexample (unlines ps) (null ps)

-- | The server's TLS session is freed when the handshake is confirmed;
-- the client's, and every packet key, when the connection ends, or
-- before: none is left to the collector. The keys are counted for the
-- whole process, so the count is compared before and after, less the
-- two Initial keys the link itself makes to read what is sent, and the
-- test runs alone.
freedByShell :: Property
freedByShell = ioProperty $ do
  let su = defaultSetup
  before <- unreleasedPacketKeys
  (sc, sf) <- observed =<< serverConfigFor su
  (cc, cf) <- observed =<< clientConfigFor su
  Right (client, sent@(Outgoing _ d _ : _, _)) <- newClient cc t0 (clientStartFor su)
  server <- serverFor sc su t0 d
  m0 <- unreleasedPacketKeys
  l <- newLink t0 (suClientDcid su) server client sent
  watch l TheServer sf
  watch l TheClient cf
  m1 <- unreleasedPacketKeys
  flush l
  confirmed <- (,) <$> openSessionsOf sc <*> openSessionsOf cc
  ps <- linkProblems l
  _ <- shutdown l
  ended <- (,) <$> openSessionsOf sc <*> openSessionsOf cc
  freed <- unreleasedPacketKeys
  pure $ counterexample "sessions open once confirmed (server, client)" (confirmed === (0, 1))
    .&&. counterexample "sessions open at the end" (ended === (0, 0))
    .&&. counterexample "keys not freed" (freed - before === m1 - m0)
    .&&. counterexample (unlines ps) (null ps)

-- | At the Handshake level, a message header declaring 16,000 octets,
-- then 16,384 octets held out of order and delivered at once when the
-- gap is filled: more than AWS-LC buffers for a flight, so the server's
-- TLS refuses to be given them (EXCESSIVE_MESSAGE_SIZE). The peer's
-- doing: a close as TLS's failure, not a shell bug (part 3.3b).
provideRefused :: Property
provideRefused = ioProperty $ do
  l <- start defaultSetup
  deliverAll l TheServer
  deliverAll l TheClient
  c <- connOf l TheClient
  Just (k, _) <- pure (K.writeKey HandshakeSpace (connKeys c))
  Just keys <- keyFor (lClient l) k
  let piece = 1000
      handshakePacket pn off d =
        let payload = encodeFrames [Crypto off d]
            header = longHeader Handshake (suServerId defaultSetup) (suClientScid defaultSetup) B.empty 2 pn (B.length payload + 16)
        in sealWith keys (OutPacket HandshakeSpace (K.KeyId 0) pn header (B.length header - 2) payload)
      -- [5, 16388) in pieces, then [4, 5)
      offsets = takeWhile (< 16388) [5, 5 + piece ..]
  first <- handshakePacket 100 0 (B.pack [20, 0x00, 0x3e, 0x80])
  held' <- mapM (\(pn, o) -> handshakePacket pn (fromIntegral o) (B.replicate (min piece (16388 - o)) 0)) (zip [101 ..] offsets)
  gap <- handshakePacket 200 4 (B.singleton 0)
  mapM_ (deliver l TheServer) (first : held' ++ [gap])
  flush l
  so <- outputsOf l TheServer
  live <- liveKeys (lServer l)
  ps <- linkProblems l
  _ <- shutdown l
  pure $ endedBy so === [cryptoError 40]
    .&&. counterexample "its keys freed" (live === 0)
    .&&. counterexample (unlines ps) (null ps)

-- | The client's Finished, and more CRYPTO in the same packet, in a
-- frame of its own: a server frees TLS as it completes, so TLS has it
-- all in one piece, and refuses it (AWS-LC: unexpected_message).
behindFinished :: Property
behindFinished = ioProperty $ conjoin <$> mapM one [[B.singleton 0], [B.pack [24, 0, 0, 1, 0]], [B.replicate 1000 20], [B.empty, "x", "y"]]
  where
    one more = do
      l <- start defaultSetup
      fin <- untilFinished l
      c <- connOf l TheClient
      Just (k, _) <- pure (K.writeKey HandshakeSpace (connKeys c))
      Just keys <- keyFor (lClient l) k
      Just r <- recordOf l fin
      let finished = cryptoStream TheClient HandshakeSpace [r]
          offsets = scanl (+) (B.length finished) (map B.length more)
          payload = encodeFrames (Crypto 0 finished : [ Crypto (fromIntegral o) d | (o, d) <- zip offsets more ])
          header = longHeader Handshake (suServerId defaultSetup) (suClientScid defaultSetup) B.empty 2 100 (B.length payload + 16)
      sealWith keys (OutPacket HandshakeSpace (K.KeyId 0) 100 header (B.length header - 2) payload) >>= deliver l TheServer
      flush l
      so <- outputsOf l TheServer
      s <- connOf l TheServer
      ps <- linkProblems l
      _ <- shutdown l
      live <- liveKeys (lServer l)
      pure $ counterexample (show (more, connState s, closesSent so)) $
        (connState s, endedBy so) === (Ended, [cryptoError 10])
        .&&. counterexample "its keys freed" (live === 0)
        .&&. counterexample (unlines ps) (null ps)

-- | With something in flight, every step of the core gives the timer's
-- deadline, so those tell the steps: the datagram's arrival, and the
-- first packet's drop.
junkOneStep :: Property
junkOneStep = ioProperty $ do
  l <- start defaultSetup
  -- its HANDSHAKE_DONE then waits for an ACK
  untilFinished l >>= deliver l TheServer
  before <- length <$> outputsOf l TheServer
  let one = longHeader Initial (suServerId defaultSetup) (suClientScid defaultSetup) B.empty 1 0 20 <> B.replicate 20 0
      count = 1472 `div` B.length one
  deliver l TheServer (B.concat (replicate count one))
  so <- drop before <$> outputsOf l TheServer
  _ <- shutdown l
  pure $ counterexample (show so) $
    count >= 30 .&&. length [ () | Dropped _ <- so ] === count .&&. length [ () | Deadline _ <- so ] === 2

-- | One datagram of two Handshake packets: the first completes the
-- flight TLS refuses (as 'provideRefused'), the second carries
-- NEW_TOKEN, which a Handshake packet may not. TLS's answer to the
-- first comes before the second is admitted, so TLS's verdict closes
-- (0x0128, frame type 6), and the second, in the datagram closing
-- began in, is dropped unanswered (part 5; part 3's E1, part 4's S6).
verdictFirst :: Property
verdictFirst = ioProperty $ do
  l <- start defaultSetup
  deliverAll l TheServer
  deliverAll l TheClient
  c <- connOf l TheClient
  Just (k, _) <- pure (K.writeKey HandshakeSpace (connKeys c))
  Just keys <- keyFor (lClient l) k
  let piece = 1000
      handshakePacket pn fs =
        let payload = encodeFrames fs
            header = longHeader Handshake (suServerId defaultSetup) (suClientScid defaultSetup) B.empty 2 pn (B.length payload + 16)
        in sealWith keys (OutPacket HandshakeSpace (K.KeyId 0) pn header (B.length header - 2) payload)
      offsets = takeWhile (< 16388) [5, 5 + piece ..]
  first <- handshakePacket 100 [Crypto 0 (B.pack [20, 0x00, 0x3e, 0x80])]
  held' <- mapM (\(pn, o) -> handshakePacket pn [Crypto (fromIntegral o) (B.replicate (min piece (16388 - o)) 0)]) (zip [101 ..] offsets)
  gap <- handshakePacket 200 [Crypto 4 (B.singleton 0)]
  token <- handshakePacket 201 [NewToken (B.pack [1])]
  mapM_ (deliver l TheServer) (first : held')
  deliver l TheServer (gap <> token)
  flush l
  so <- outputsOf l TheServer
  ps <- linkProblems l
  _ <- shutdown l
  pure $ endedBy so === [cryptoError 40]
    .&&. counterexample (show (closesSent so))
           (let fts = [ ft | (_, ConnectionClose _ (Just ft) _) <- closesSent so ] in not (null fts) && all (== 6) fts)
    .&&. counterexample "the NEW_TOKEN packet" (AfterClose `elem` dropsOf so)
    .&&. counterexample (unlines ps) (null ps)

-- | The client's first flight reaches the server, which answers; the
-- answer never reaches the client, and nothing the client sends after
-- it reaches the server (from step 4 its PTO probes; it ends at its 5 s
-- idle timeout). The server ends at its deadline, silently, and the
-- shell frees its TLS (a regression check: the shell frees TLS at every
-- 'Closed').
stoppedClient :: Property
stoppedClient = ioProperty $ do
  l <- start defaultSetup { suHandshake = Just (milliseconds 10000), suIdle = (0, 5000) }
  deliverAll l TheServer
  _ <- held l TheClient   -- lost
  flushWith defaultFlush { fOrder = filter ((/= TheServer) . fst) } l
  so <- outputsOf l TheServer
  now <- linkNow l
  tls <- tlsHeld (lServer l)
  live <- liveKeys (lServer l)
  _ <- shutdown l
  pure $ closedWith so === [HandshakeTimeout]
    .&&. now === later t0 10000
    .&&. counterexample "TLS held" (not tls)
    .&&. counterexample "keys held" (live === 0)

------------------------------------------------------------------------
-- The property

data Case = Case
  { caCert   :: String
  , caGroup  :: ByteString
  , caCap    :: Maybe Int
  , caIds    :: (Int, Int, Int)     -- ^ the server's, the client's Source, the client's first Destination
  , caRetry  :: Bool
  , caDups   :: [Int]               -- ^ deliveries made twice
  , caMax    :: Int                 -- ^ both sides' largest datagram
  } deriving (Show)

genCase :: Gen Case
genCase = do
  -- not Ed25519: AWS-LC's client, as browsers, does not accept it
  cert <- elements ["ec", "p384", "rsa", "rsa5-2048", "rsa5-4096"]
  group <- elements ["X25519", "P-256", "X25519MLKEM768"]
  cap <- if group == "X25519MLKEM768" then pure Nothing
         else frequency [(2, pure Nothing), (1, Just <$> choose (1200, 4000))]
  ids <- (,,) <$> oneof [pure 8, choose (8, 20)] <*> choose (8, 20) <*> choose (8, 20)
  retry <- arbitrary
  dups <- frequency [(3, pure []), (1, listOf (choose (0, 30)))]
  Case cert group cap ids retry dups <$> elements [1200, 1472]

-- Duplicates only: a swap can put a Handshake packet before the keys
-- to open it, and without loss recovery its CRYPTO would never come
-- again (step 4).
prop_handshakes :: Property
prop_handshakes = forAll genCase $ \ca -> ioProperty $ do
  let (sl, cl, dl) = caIds ca
      su = defaultSetup { suCert = caCert ca, suServerGroups = caGroup ca, suClientGroups = caGroup ca
                        , suCap = caCap ca, suMaxDatagram = caMax ca, suServerId = B.cons 0xe7 (B.replicate (sl - 1) 0x11)
                        , suClientScid = B.replicate cl 0x33, suClientDcid = B.replicate dl 0x22 }
  l <- if caRetry ca then (\(x, _, _) -> x) <$> retriedWith su Nothing else start su
  flushDuplicating (`elem` caDups ca) l
  states <- (,) <$> stateOf l TheServer <*> stateOf l TheClient
  ps <- linkProblems l
  closes <- (,) <$> (closedWith <$> outputsOf l TheServer) <*> (closedWith <$> outputsOf l TheClient)
  drops <- (,) <$> (dropsOf <$> outputsOf l TheServer) <*> (dropsOf <$> outputsOf l TheClient)
  (_, live) <- shutdown l
  pure $ cover 30 (caRetry ca) "after a Retry"
    $ cover 30 (routable (suServerId su)) "through the endpoint"
    $ cover 10 (isJust (caCap ca)) "a flight cap"
    $ cover 10 (not (null (caDups ca))) "duplicates"
    $ cover 20 (caGroup ca == "X25519MLKEM768") "a ClientHello across two Initials"
    $ counterexample (unlines ps ++ show closes ++ "\n" ++ show drops) $
    states === (Confirmed, Confirmed) .&&. null ps .&&. live === (0, 0)

