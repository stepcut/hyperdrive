{-# LANGUAGE OverloadedStrings #-}
-- | Chosen losses between two shells (docs/quic-design.md, step 4, part
-- 4d-iii), where 'LossyLinkTests' draws them: the handshake with each
-- first flight lost, at the amplification limit, on the server's timers
-- alone, and after a Retry; and what 4c left for the lossy link, the
-- burst limit with the peer's ACKs held back and the window grown again
-- after a loss.
module LossCaseTests (lossCaseTests) where

import qualified Data.ByteString as B
import Data.IORef
import Data.Maybe (fromMaybe)
import App
import HandshakeTests (completes, hasCryptoAt, levels, retriedWith, serverCounts)
import Harness
import LinkFaults
import StreamCheck
import StreamShellTests (Run(..), allEnded, appOf, cmd, running, serverUni)
import Hyperdrive.QUIC.Congestion (Congestion(..), SendStop(..))
import Hyperdrive.QUIC.Connection (connRecovery, connSendStop, connSpace, connState)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame)
import qualified Hyperdrive.QUIC.Frame as F
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..), Parsed(..), parseDatagram)
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

lossCaseTests :: TestTree
lossCaseTests = testGroup "Chosen losses (step 4, part 4d-iii)"
  [ testGroup "the handshake"
      [ testProperty "the client's Initial lost: the ClientHello again at its PTO, the first the server sees" (once clientInitialLost)
      , testProperty "the server's whole first flight lost: sent again, both levels" (once serverFlightLost)
      , testProperty "the client's ACKs lost, the server at the amplification limit: silent, no timer, until the client's anti-deadlock probe" (once acksLostAtLimit)
      , testProperty "the server on its timers alone: its probes doubling apart, up to the allowance and no further; completed once it hears the client" (once serverAlone)
      , testProperty "the client's Initial after a Retry lost: the token again with the probe" (once retriedInitialLost)
      ]
  , testGroup "a control frame lost, every datagram with it at first: sent again, and acted on (Fable's review, G1)"
      [ testProperty "RESET_STREAM" (once resetLost)
      , testProperty "STOP_SENDING" (once stopLost)
      , testProperty "MAX_STREAMS, a ninth stream waiting on it" (once maxStreamsLost)
      ]
  , testGroup "the congestion controller"
      [ testProperty "one ACK frees the window, the rest held back: a burst of the initial window, the rest 1 ms on" (once burstHeldBack)
      , testProperty "a datagram lost on a delayed link: the window halved once, then grown a datagram a round trip" (once windowRegrown)
      ]
  ]

------------------------------------------------------------------------
-- Helpers

-- | What a side sent, in order.
sentBy :: Link -> End -> IO [Rec]
sentBy l e = filter ((== e) . rFrom) <$> records l

ms :: Word -> Duration
ms = milliseconds . fromIntegral

------------------------------------------------------------------------
-- The handshake

-- | The client's PTO is three initial RTTs of 10 ms.
clientInitialLost :: Property
clientInitialLost = ioProperty $ do
  l <- start defaultSetup
  lost <- held l TheServer
  at <- fireTimer l TheClient
  probes <- queued l TheServer
  recs <- filter ((`elem` probes) . rBytes) <$> sentBy l TheClient
  nothingYet <- sentBy l TheServer
  p <- completes l
  got <- delivered l
  pure $ conjoin
    [ counterexample "one datagram, lost" (length lost === 1)
    , counterexample "sent again at the PTO" (at === addDuration t0 (ms 30))
    , counterexample "two probes, padded Initials: the ClientHello, then a PING" (map (hasCryptoAt InitialSpace) recs === [True, False] .&&. all (\r -> levels r == [InitialSpace] && B.length (rBytes r) == 1200) recs)
    , counterexample "the server silent before" (null nothingYet)
    , counterexample "the first of them the first the server had" (take 1 [ d | (TheServer, d) <- got ] === take 1 probes)
    , counterexample "the lost one never delivered" (all ((`notElem` lost) . snd) got)
    , p ]

serverFlightLost :: Property
serverFlightLost = ioProperty $ do
  l <- start defaultSetup
  deliverAll l TheServer
  lost <- held l TheClient
  first <- sentBy l TheServer
  at <- fireTimer l TheServer
  p <- completes l
  after' <- drop (length first) <$> sentBy l TheServer
  got <- delivered l
  let carried lvl rs = or [ hasCryptoAt lvl r | r <- rs ]
  pure $ conjoin
    [ counterexample "the flight at both levels" (not (null lost) .&&. length lost === length first .&&. carried InitialSpace first .&&. carried HandshakeSpace first)
    , counterexample "sent again at both, in one datagram, at the server's own PTO" (at === addDuration t0 (ms 30) .&&. map rTime (take 1 after') === [at] .&&. carried InitialSpace (take 1 after') .&&. carried HandshakeSpace (take 1 after'))
    , counterexample "the lost ones never delivered" (all ((`notElem` lost) . snd) got)
    , p ]

-- | The rsa5-4096 certificate's flight is past three times the client's
-- first datagram ('HandshakeTests.threeTimes'), so the server is held.
-- The client has had its ClientHello acknowledged and has nothing
-- ack-eliciting in flight: its timer is there for the server's sake.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-6.2.2.1
-- # That is,
-- # the client MUST set the PTO timer if the client has not received an
-- # acknowledgment for any of its Handshake packets and the handshake is
-- # not confirmed (see Section 4.1.2 of [QUIC-TLS]), even if there are no
-- # packets in flight.
acksLostAtLimit :: Property
acksLostAtLimit = ioProperty $ do
  l <- start defaultSetup { suCert = "rsa5-4096" }
  deliverAll l TheServer
  deliverAll l TheClient
  lost <- held l TheServer
  s1 <- connOf l TheServer
  c1 <- connOf l TheClient
  serverTimer <- timerAt l TheServer
  sent1 <- length <$> sentBy l TheServer
  at <- fireTimer l TheClient
  sent2 <- length <$> sentBy l TheServer
  probes <- queued l TheServer
  recs <- filter ((`elem` probes) . rBytes) <$> sentBy l TheClient
  (_, _, validBefore, doneBefore) <- serverCounts l
  -- the first probe alone, and the server goes on
  case probes of
    probe : rest -> do
      _ <- held l TheServer
      deliver l TheServer probe
      (_, _, validAfter, doneAfter) <- serverCounts l
      sent3 <- length <$> sentBy l TheServer
      mapM_ (deliver l TheServer) rest
      p <- completes l
      pure $ conjoin
        [ counterexample "the client's ACKs, lost, a padded datagram's 3600 octets of allowance with them" (1200 `elem` map B.length lost)
        , counterexample "the server at the limit, its flight not all sent" (R.amplificationBlocked (connRecovery s1) .&&. not doneBefore .&&. not validBefore .&&. connSendStop s1 === Allowance)
        , counterexample "and no timer" (serverTimer === Nothing .&&. R.lossTimer (connRecovery s1) === Nothing)
        , counterexample "the client with nothing in flight at Handshake" (S.bytesInFlight (connSpace HandshakeSpace c1) === 0)
        , counterexample "its probe a Handshake packet, ack-eliciting" (map levels (take 1 recs) === [[HandshakeSpace]] .&&. any (any S.isAckEliciting . fromMaybe [] . pkFrames) (concatMap rPkts (take 1 recs)))
        , counterexample ("the server silent until it: " ++ show at) (sent2 === sent1)
        , counterexample "validated by it, and the rest of the flight sent" (validAfter .&&. doneAfter .&&. sent3 > sent2)
        , p ]
    [] -> pure (counterexample "no probe from the client" False)

-- | Nothing the client sends arrives but its first datagram, three
-- times over (the copies count for the allowance, and validate nothing:
-- with one, the first PTO's two probes spend it all), and the server's
-- timer is all that runs: the flight, and then a PTO's probes, each PTO
-- twice the one before, until less than a datagram of the allowance is
-- left; then nothing, and no timer. What it sent reached the client.
-- (That no server sends past three times is 'record''s check, on every
-- link.)
serverAlone :: Property
serverAlone = ioProperty $ do
  l <- start defaultSetup
  first <- held l TheServer
  mapM_ (deliver l TheServer) (concat (replicate 3 first))
  (sent0, recv0, _, done0) <- serverCounts l
  fired <- alone l (10 :: Int)
  (sent1, recv1, valid1, _) <- serverCounts l
  s1 <- connOf l TheServer
  quiet <- timerAt l TheServer
  p <- completes l
  let gaps = zipWith since fired (t0 : fired)
  pure $ counterexample (show (sent0, sent1, fired)) $ conjoin
    [ counterexample "the whole flight sent at first" done0
    , counterexample "its timer fired three times or more" (length fired >= 3)
    , counterexample "30 ms on and then twice as long each time" (gaps === take (length gaps) (iterate twice (ms 30)))
    , counterexample "probes each time" (sent1 >= sent0 + 1200 * length fired)
    , counterexample "until a datagram more is past three times" (recv0 === 3600 .&&. recv1 === 3600 .&&. sent1 <= 10800 .&&. 10800 - sent1 < 1200)
    , counterexample "still not validated, and no timer" (not valid1 .&&. quiet === Nothing .&&. R.amplificationBlocked (connRecovery s1))
    , p ]
  where
    twice (Duration d) = Duration (2 * d)
    -- the server's timers fired until it has none: what it sends
    -- delivered, what the client answers lost
    alone l n = do
      deliverAll l TheClient
      _ <- held l TheServer
      t <- timerAt l TheServer
      case t of
        Just _ | n > 0 -> (:) <$> fireTimer l TheServer <*> alone l (n - 1)
        _ -> pure []

-- = https://www.rfc-editor.org/rfc/rfc9000#section-17.2.5.3
-- # The value of the
-- # Token field is copied to all subsequent Initial packets; see
-- # Section 8.1.2.
-- (Its PTO is from the core's own initial RTT: 'retriedWith' sets none.)
retriedInitialLost :: Property
retriedInitialLost = ioProperty $ do
  (l, _, _) <- retriedWith defaultSetup (suClientDcid defaultSetup)
  lost <- held l TheServer
  _ <- fireTimer l TheClient
  probes <- queued l TheServer
  recs <- filter ((`elem` probes) . rBytes) <$> sentBy l TheClient
  p <- completes l
  got <- delivered l
  let initials d = [ (packetDcid pk, packetToken pk) | (_, Parsed pk) <- parseDatagram 8 d, packetType pk == Initial ]
  pure $ conjoin
    [ counterexample "the Initial lost" (length lost === 1)
    , counterexample "again at the PTO: the ClientHello and a PING, both to the Retry's ID with its token"
        (map (hasCryptoAt InitialSpace) recs === [True, False] .&&. concatMap initials probes === map (const (B.replicate 8 0x44, "a token")) probes)
    , counterexample "the first the server had of it" (take 1 [ d | (TheServer, d) <- got ] === take 1 probes)
    , counterexample "the lost one never delivered" (all ((`notElem` lost) . snd) got)
    , p ]

------------------------------------------------------------------------
-- Control frames

-- | What is in flight delivered until nothing is, no timer fired; but
-- when a datagram for the side given has a frame asked for, all that is
-- in flight for it is lost. How many of those datagrams were lost.
losing :: Run -> End -> (Frame -> Bool) -> IO Int
losing r e wanted = go 0
  where
    l = runLink r
    go n = do
      now <- queued l e
      hits <- length . filter (\x -> rBytes x `elem` now && carries wanted x) <$> records l
      if hits > 0 then held l e >> go (n + hits) else do
        more <- deliverNext (runFlush r) l
        if more then go n else pure n

carries :: (Frame -> Bool) -> Rec -> Bool
carries wanted x = or [ any wanted (fromMaybe [] (pkFrames p)) | p <- rPkts x ]

-- | A lossless link, the frame's first datagrams lost, and the rest run:
-- how many were lost, and how many went in all.
frameLost :: Run -> End -> (Frame -> Bool) -> IO Property
frameLost r e wanted = do
  lost <- losing r e wanted
  flushWith (runFlush r) (runLink r)
  sent <- length . filter (carries wanted) <$> records (runLink r)
  pure (counterexample (show (lost, sent)) (counterexample "lost" (lost > 0) .&&. counterexample "sent again" (sent > lost)))

resetLost :: Property
resetLost = ioProperty $ do
  r <- running defaultSetup Echo Echo 16384
  cmd r TheClient (Put (StreamId 0) "abc" False)
  flushWith (runFlush r) (runLink r)
  cmd r TheClient (Reset (StreamId 0) 7)
  resent <- frameLost r TheServer (\f -> case f of { F.ResetStream {} -> True; _ -> False })
  sa <- appOf r TheServer
  ended <- allEnded r [0]
  ok <- linkOk (runLink r)
  pure (resent .&&. (streamLog (StreamId 0) sa >>= slResetByPeer) === Just 7 .&&. ended .&&. ok)

stopLost :: Property
stopLost = ioProperty $ do
  r <- running defaultSetup Echo Echo 16384
  cmd r TheClient (Put (StreamId 0) "abc" False)
  flushWith (runFlush r) (runLink r)
  cmd r TheClient (Stop (StreamId 0) 11)
  resent <- frameLost r TheServer (\f -> case f of { F.StopSending {} -> True; _ -> False })
  cmd r TheClient (Put (StreamId 0) B.empty True)
  flushWith (runFlush r) (runLink r)
  sa <- appOf r TheServer
  ca <- appOf r TheClient
  ended <- allEnded r [0]
  ok <- linkOk (runLink r)
  pure (resent .&&. ((streamLog (StreamId 0) sa >>= slStopByPeer), (streamLog (StreamId 0) ca >>= slResetByPeer)) === (Just 11, Just 11) .&&. ended .&&. ok)

maxStreamsLost :: Property
maxStreamsLost = ioProperty $ do
  r <- running defaultSetup Echo Echo 16384
  let sent = [ (serverUni i, 1024) | i <- [0 .. 8] ]
  mapM_ (\(sid, n) -> cmd r TheServer (Put (StreamId sid) (payload sid n) True)) sent
  resent <- frameLost r TheServer (\f -> case f of { F.MaxStreams {} -> True; _ -> False })
  ca <- appOf r TheClient
  ended <- allEnded r (map fst sent)
  ok <- linkOk (runLink r)
  pure (resent .&&. wrongEchoes ca sent === [] .&&. ended .&&. ok)

------------------------------------------------------------------------
-- The congestion controller

-- | On a link without delay the RTT is 0 and pacing off, so the burst
-- limit binds: the window full, its data acknowledged at once by the
-- newest of the server's ACKs, the others held back. The client then
-- has twice the window and sends the initial window's ten datagrams; its
-- timer, 1 ms on with nothing delivered between, lets the other ten go.
burstHeldBack :: Property
burstHeldBack = ioProperty $ do
  l <- start defaultSetup
  flush l
  n0 <- length <$> sentBy l TheClient
  inputAt l TheClient (StreamSend (StreamId 0) [B.replicate 60000 1] False)
  c1 <- connOf l TheClient
  n1 <- length <$> sentBy l TheClient
  deliverAll l TheServer
  acks <- held l TheClient
  before <- linkNow l
  case reverse acks of
    [] -> pure (counterexample "the server acknowledged nothing" False)
    newest : others -> do
      deliver l TheClient newest
      c2 <- connOf l TheClient
      n2 <- length <$> sentBy l TheClient
      at <- fireTimer l TheClient
      c3 <- connOf l TheClient
      n3 <- length <$> sentBy l TheClient
      mapM_ (deliver l TheClient) (reverse others)
      flush l
      ok <- linkOk l
      pure $ counterexample (show (n0, n1, n2, n3)) $ conjoin
        [ counterexample "ten, at the window" (n1 - n0 === 10 .&&. connSendStop c1 === Window)
        , counterexample "other ACKs held back" (not (null others))
        , counterexample "the window twice as large" (windowOf c2 === 2 * windowOf c1)
        , counterexample "ten, at the burst limit" (n2 - n1 === 10 .&&. connSendStop c2 === Burst)
        , counterexample "the rest 1 ms on" (since at before === ms 1 .&&. n3 - n2 === 10 .&&. connSendStop c3 === Window)
        , ok ]
  where windowOf = ccWindow . R.congestion . connRecovery

-- | 10 ms each way, and one of the client's datagrams lost in the middle
-- of a transfer: its window as it was at each event. Halved once; never
-- lowered again; from then on in congestion avoidance, at most a
-- datagram of growth for each window acknowledged, so at most two
-- between events a round trip apart, and four datagrams or more in all.
windowRegrown :: Property
windowRegrown = ioProperty $ do
  let way = noFaults { faDelay = ms 10 }
      su = defaultSetup { suInitialRtt = ms 40, suFaults = Just (1, way, way { faLoss = LossPattern (replicate 60 False ++ [True]) }) }
      size = kib 400
  r <- running su Echo Echo 16384
  seen <- newIORef []
  let l = runLink r
      look = do
        now <- linkNow l
        c <- R.congestion . connRecovery <$> connOf l TheClient
        let w = (ccWindow c, ccSsthresh c)
        modifyIORef' seen (\xs -> if take 1 (map snd xs) == [w] then xs else (now, w) : xs)
      -- after every entry, not every batch: two ACKs can arrive at once
      app e outs = look >> fApp (runFlush r) e outs
      over = (&&) <$> quiescent l <*> (maybe False slFin . streamLog (StreamId 0) <$> appOf r TheClient)
      r' = r { runFlush = (runFlush r) { fApp = app, fStop = Just (const over) } }
  look
  cmd r' TheClient (Put (StreamId 0) (payload 0 size) True)
  flushWith (runFlush r') l
  windows <- reverse <$> readIORef seen
  met <- tallies l
  ca <- appOf r TheClient
  states <- mapM (fmap connState . connOf l) [TheServer, TheClient]
  ended <- allEnded r [0]
  ok <- linkOk l
  let (rising, rest) = span ((== Nothing) . snd . snd) windows
      peak = maximum (0 : map (fst . snd) rising)
      fallen = map (\(t, (w, _)) -> (t, w)) rest
      threshold = [ s | (_, (_, Just s)) <- rest ]
      growth = zipWith (\(_, a) (_, b) -> b - a) fallen (drop 1 fallen)
      tooFast = [ (a, b) | a@(t, w) <- fallen, b@(t', w') <- fallen, t' > t, since t' t <= ms 20, w' - w > 2400 ]
  pure $ counterexample (show windows) $ conjoin
    [ counterexample "one datagram lost, the client's" (map (\(e, t) -> (e, taLost t)) met === [(TheServer, 0), (TheClient, 1)])
    , counterexample "halved" (map snd (take 1 fallen) === [peak `div` 2] .&&. take 1 threshold === [peak `div` 2])
    , counterexample "once" (all (== peak `div` 2) threshold .&&. all (> 0) growth)
    , counterexample "grown again by four datagrams" (sum growth >= 4 * 1200)
    , counterexample "no faster than congestion avoidance" (tooFast === [])
    , counterexample "echoed" (wrongEchoes ca [(0, size)] === [] .&&. states === [Confirmed, Confirmed])
    , ended, ok ]
