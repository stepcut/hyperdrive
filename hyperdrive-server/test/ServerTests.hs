{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
module ServerTests (serverTests) where

import Control.Concurrent
import Control.Exception hiding (assert)
import Control.Monad (forM, forM_, forever, unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Int (Int64)
import Data.IORef
import Data.Foldable (toList)
import Data.Maybe (fromJust)
import qualified Data.Sequence as Seq
import Data.Time.Clock.System (getSystemTime, systemSeconds)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (gcdetails_live_bytes, getRTSStats, gc)
import System.Mem (performMajorGC)
import Hyperdrive.ABNF.HTTP (httpLibrary)
import Hyperdrive.ABNF.Recognize (ListForm(..), matches)
import Hyperdrive.ABNF.Types (mkRuleName)
import Hyperdrive.HPACK.Encode (encodeBlock, newEncoder)
import Hyperdrive.HTTP2.Connection (connectionPreface)
import Hyperdrive.HTTP2.Frame (StreamId(..), renderData, renderHeaders, renderSettings)
import Hyperdrive.Semantics.Field
import Hyperdrive.Semantics.Message
import Hyperdrive.Semantics.Method (methodBytes)
import Hyperdrive.Semantics.Status (mkStatus)
import Hyperdrive.Server
import Hyperdrive.Server.Date (formatHttpDate)
import Hyperdrive.Server.Handler (addPiece)
import Hyperdrive.Server.Timer
import qualified Hyperdrive.TLS as TLS
import Hyperdrive.Testing.Client
import Hyperdrive.Testing.Model
import Hyperdrive.Testing.Session
import MemoryTransport
import Network.Socket
import qualified Network.Socket.ByteString as SB
import System.Timeout (timeout)
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, monitor, run)
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

serverTests :: TestTree
serverTests = testGroup "hyperdrive-server"
  [ testProperty "in memory: agrees with the reference model, split at random points" prop_memory
  , testProperty "over loopback sockets: agrees with the reference model" prop_sockets
  , testProperty "timeouts by phase" prop_timeouts
  , testProperty "an HTTP/1.1 body has a minimum rate (CVE-2007-6750's class)" prop_bodyRate
  , testProperty "small pieces of content are joined, large ones left alone" prop_addPiece
  , testProperty "the defaults are the design's (coverage audit)" (once prop_defaults)
  , testProperty "shutdown: idle at once, busy after the response, stuck ones killed" prop_shutdown
  , testProperty "handler failures and the time limit" prop_failures
  , testProperty "request bodies: 100 (Continue) on the wire, and bodies cut short" prop_bodies
  , testProperty "pinned connections: a capability each in turn, and only when asked" prop_pinned
  , testProperty "small writes to a client that is slow to read all arrive, in order" prop_smallWrites
  , testProperty "Date is an IMF-fixdate" prop_date
  , testProperty "coarse timers: expiries, re-arming, write aborts" prop_timers
  , testProperty "the ticker keeps the Date value current" prop_tickerDate
    -- measures the live heap, so not while another test here has megabytes in flight
  , after AllFinish "$2 == \"hyperdrive-server\" && !/accumulate memory/ && !/one-octet DATA/" $
      testProperty "a long keep-alive connection does not accumulate memory" prop_noLeak
    -- and this one after that
  , after AllFinish "$2 == \"hyperdrive-server\" && $NF != \"unread one-octet DATA frames hold a few times the window, not a hundred (HTTP/2; CVE-2026-84304's class)\"" $
      testProperty "unread one-octet DATA frames hold a few times the window, not a hundred (HTTP/2; CVE-2026-84304's class)" prop_tinyData
  ]

------------------------------------------------------------------------------
-- a scripted application
------------------------------------------------------------------------------

-- | Answers each request with the next script, recording what it saw
-- in the reference model's terms.
scripted :: IORef [Script] -> IORef [Seen] -> Application
scripted scriptsRef seenRef _ req = do
  sc <- atomicModifyIORef' scriptsRef $ \ss -> case ss of
    (x : xs) -> (xs, x)
    []       -> ([], readAll)
  let b = requestBody req
  got <- newIORef B.empty
  (end, aborted) <-
    if bodyLength b == Just 0 || sReads sc /= Nothing then pure (Nothing, False) else do
      let loop = do
            c <- readChunk b
            unless (B.null c) (modifyIORef' got (<> c) >> loop)
      r <- try (loop >> readTrailers b)
      pure $ case r of
        Right t -> (Just (pairs t), False)
        Left IncompleteBody -> (Nothing, True)
  body <- readIORef got
  modifyIORef' seenRef (( methodBytes (requestMethod req), show (requestTarget req), requestVersion req
                        , pairs (requestHeaders req), fromIntegral <$> bodyLength b, body, end, aborted ) :)
  either (throwIO . userError . show) pure (responseFor sc)

responseFor :: Script -> Either ResponseError Response
responseFor sc =
  let st = fromJust (mkStatus (sStatus sc))
      hs = fields [("X-Test", "1")]
      len = fromIntegral (sum (map B.length (sContent sc)))
      content
        | sStatus sc `elem` [204, 304] = ContentNone
        | sDeclared sc && null (sTrailers sc) = ContentBytes (B.concat (sContent sc))
        | otherwise = ContentStream (if sDeclared sc then Just len else Nothing) (map (name . fst) (sTrailers sc))
                        (\write _ -> mapM_ write (sContent sc) >> pure (fields (sTrailers sc)))
  in mkResponse st hs content

-- = https://www.rfc-editor.org/rfc/rfc9110#section-6.6.1
-- # An origin server with a clock (as defined in Section 5.6.7) MUST
-- # generate a Date header field in all 2xx (Successful), 3xx
-- # (Redirection), and 4xx (Client Error) responses, and MAY generate a
-- # Date header field in 1xx (Informational) and 5xx (Server Error)
-- # responses.

-- | The responses with their Date fields removed, after checking each
-- the application answered has exactly one.
withoutDates :: [Resp] -> Either String [Resp]
withoutDates = traverse $ \r ->
  let dates = [ v | ("date", v) <- rsFields r ]
      rest = [ f | f@(k, _) <- rsFields r, k /= "date" ]
      rejection = lookup "x-test" (rsFields r) == Nothing
  in if rejection || length dates == 1 then Right r { rsFields = rest } else Left ("Date fields: " ++ show dates)

quietSettings :: IORef [SomeException] -> Settings
quietSettings errs = defaultSettings
  { settingsHost = Just "127.0.0.1", settingsPort = 0
  , settingsOnException = \e -> modifyIORef' errs (e :) }

genSession :: Gen ([Script], ByteString)
genSession = do
  session <- resize 4 (listOf1 ((,) <$> genReq <*> (allOrNone <$> genScript)))
  let wire = B.concat (map (render . fst) session)
  w <- frequency [(1, pure wire), (2, damage wire)]
  pure (map snd session, w)

------------------------------------------------------------------------------
-- sessions
------------------------------------------------------------------------------

prop_memory :: Property
prop_memory = withMaxSuccess 500 $ forAll genSession $ \(scripts, wire) -> forAll (splitInput wire) $ \pieces ->
  monadicIO $ do
    (seen, out, errs, shut) <- run $ do
      (t, pipe) <- memoryTransport
      mapM_ (clientSend pipe) pieces
      clientEOF pipe
      scriptsRef <- newIORef scripts
      seenRef <- newIORef []
      errs <- newIORef []
      let ctx = Context (SockAddrInet 0 0) (SockAddrInet 0 0) False
      withTimers 10000 $ \timers -> serveConnection (quietSettings errs) timers t ctx (scripted scriptsRef seenRef)
      (,,,) <$> (reverse <$> readIORef seenRef) <*> clientReceived pipe <*> readIORef errs <*> serverShutWrite pipe
    let (wantSeen, wantResps) = model scripts wire
        heads = [ m == "HEAD" | (m, _, _, _, _, _, _, _) <- wantSeen ]
    monitor (counterexample (unlines [show wire, show seen, show wantSeen, show out, show wantResps, show errs]))
    assert (seen == wantSeen)
    assert ((readResponses heads out >>= withoutDates) == Right wantResps)
    assert (null errs)
    assert shut  -- closed in stages: the server half-closed first


prop_sockets :: Property
prop_sockets = withMaxSuccess 100 $ forAll genSession $ \(scripts, wire) -> forAll (splitInput wire) $ \pieces ->
  monadicIO $ do
    (seen, out, errs) <- run $ do
      scriptsRef <- newIORef scripts
      seenRef <- newIORef []
      errs <- newIORef []
      out <- withServer (quietSettings errs) (scripted scriptsRef seenRef) $ \server ->
        withClient (serverPort server) $ \s -> do
          forM_ pieces $ \p -> SB.sendAll s p >> threadDelay 50
          shutdown s ShutdownSend
          recvAll s
      (,,) <$> (reverse <$> readIORef seenRef) <*> pure out <*> readIORef errs
    let (wantSeen, wantResps) = model scripts wire
        heads = [ m == "HEAD" | (m, _, _, _, _, _, _, _) <- wantSeen ]
    monitor (counterexample (unlines [show wire, show seen, show wantSeen, show out, show wantResps, show errs]))
    assert (seen == wantSeen)
    assert ((readResponses heads out >>= withoutDates) == Right wantResps)
    assert (null errs)

-- | Send, ignoring a server that has already closed.
send' :: Socket -> ByteString -> IO ()
send' s b = SB.sendAll s b `catch` \(_ :: IOException) -> pure ()

withClient :: PortNumber -> (Socket -> IO a) -> IO a
withClient port act = do
  addr : _ <- getAddrInfo (Just defaultHints { addrSocketType = Stream }) (Just "127.0.0.1") (Just (show port))
  bracket (openSocket addr) close $ \s -> connect s (addrAddress addr) >> act s

-- | Everything until the server closes (or five seconds pass).
recvAll :: Socket -> IO ByteString
recvAll s = fmap (maybe "<timed out>" id) $ timeout 5000000 $ do
  let loop acc = do
        b <- SB.recv s 65536 `catch` \(_ :: IOException) -> pure ""
        if B.null b then pure (B.concat (reverse acc)) else loop (b : acc)
  loop []

------------------------------------------------------------------------------
-- timeouts, shutdown and failures
------------------------------------------------------------------------------

fast :: Settings -> Settings
fast s = s { settingsTimerResolution = 10000, settingsTimeouts = defaultTimeouts
  { timeoutIdle = 100000, timeoutHead = 100000, timeoutBody = 100000, timeoutDiscard = 100000, timeoutLinger = 100000 } }

ok :: Application
ok _ _ = either (throwIO . userError . show) pure (mkResponse (fromJust (mkStatus 200)) emptyFields (ContentBytes "ok"))

statusOf :: ByteString -> ByteString
statusOf = B.take 3 . B.drop 9

-- | Small pieces are sent a quicker way than large ones, which the
-- socket can refuse once the client is behind: what it did not take
-- must still be sent, and in its place.
prop_smallWrites :: Property
prop_smallWrites = once $ monadicIO $ do
  result <- run $ do
    errs <- newIORef []
    let pieces = [ B.replicate 1500 (fromIntegral i) | i <- [1 .. 6000 :: Int] ]
        stream _ _ = either (throwIO . userError . show) pure $
          mkResponse (fromJust (mkStatus 200)) emptyFields
            (ContentStream (Just (6000 * 1500)) [] (\write flush -> forM_ pieces (\p -> write p >> flush) >> pure emptyFields))
    received <- withServer (quietSettings errs) stream $ \srv -> withClient (serverPort srv) $ \c -> do
      SB.sendAll c "GET / HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\n"
      threadDelay 300000  -- the server fills the socket's buffers meanwhile
      recvAll c
    pure (B.drop 4 (snd (B.breakSubstring "\r\n\r\n" received)) == B.concat pieces, B.length received)
  monitor (counterexample (show result))
  assert (fst result)

-- | With 'settingsPinConnections', connections are given the
-- capabilities in turn and their threads stay there; without it (the
-- default) no thread is tied to a capability.
prop_pinned :: Property
prop_pinned = once $ monadicIO $ do
  results <- run $ do
    errs <- newIORef []
    let settings = quietSettings errs
        whereAmI _ _ = do
          place <- threadCapability =<< myThreadId
          either (throwIO . userError . show) pure
            (mkResponse (fromJust (mkStatus 200)) emptyFields (ContentBytes (C.pack (show place))))
        places s = withServer s whereAmI $ \srv -> forM [1 .. 5 :: Int] $ \_ -> withClient (serverPort srv) $ \c -> do
          SB.sendAll c "GET / HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\n"
          snd . B.breakSubstring "(" <$> recvAll c
    before <- getNumCapabilities
    bracket_ (setNumCapabilities 2) (setNumCapabilities before) $
      (,) <$> places settings { settingsPinConnections = True } <*> places settings
  monitor (counterexample (show results))
  assert (fst results == ["(0,True)", "(1,True)", "(0,True)", "(1,True)", "(0,True)"])
  assert (all ("False)" `B.isSuffixOf`) (snd results) && length (snd results) == 5)

-- = https://www.rfc-editor.org/rfc/rfc9110#section-15.5.9
-- # The 408 (Request Timeout) status code indicates that the server did
-- # not receive a complete request message within the time that it was
-- # prepared to wait.
-- | The defaults, written out from the design rather than read from the
-- code: S7's timeouts, T4's handshake, the shutdown grace (30 s), the
-- connection limit (10,000), C2's and V4's handler grace (5 s), T2's
-- groups and versions.
prop_defaults :: Property
prop_defaults = conjoin
  [ defaultTimeouts === Timeouts { timeoutIdle = 60000000, timeoutHead = 30000000, timeoutBody = 30000000
                                 , timeoutDiscard = 5000000, timeoutWrite = 30000000, timeoutLinger = 2000000
                                 , timeoutHandshake = 10000000 }
  , settingsBodyMinRate defaultSettings === 240
  , settingsBodyMinRateGrace defaultSettings === 5000000
  , settingsShutdownGrace defaultSettings === 30000000
  , settingsMaxConnections defaultSettings === Just 10000
  , settingsHandlerGrace defaultSettings === 5000000
  , settingsHandlerTimeLimit defaultSettings === Nothing
  , tlsGroups tls === "X25519MLKEM768:X25519:P-256"
  , tlsMinVersion tls === TLS.TLS12
  , tlsMaxHandshakeSteps tls === Nothing ]
  where tls = defaultTLSSettings (FromFile "") (FromFile "")

-- | The minimum rate of a request body: 100 octets a second here, after a
-- second's grace, beside a body timeout of two seconds that a trickle
-- never reaches.
prop_bodyRate :: Property
prop_bodyRate = once $ monadicIO $ do
  (drip, tick, steady, burst, twice, off) <- run $ do
    errs <- newIORef []
    let base = quietSettings errs
        settings = base { settingsTimerResolution = 10000, settingsBodyMinRate = 100, settingsBodyMinRateGrace = 1000000
                        , settingsTimeouts = defaultTimeouts { timeoutBody = 2000000, timeoutDiscard = 100000, timeoutLinger = 100000 } }
        readAll' _ req = do
          let loop = readChunk (requestBody req) >>= \c -> unless (B.null c) loop
          loop >> ok undefined req
        post' len = "POST / HTTP/1.1\r\nHost: a\r\nContent-Length: " <> C.pack (show (len :: Int)) <> "\r\n\r\n"
        -- pieces so many microseconds apart; the answer, and when it came
        send'' every set first len n piece = withServer set readAll' $ \srv -> withClient (serverPort srv) $ \s -> do
          SB.sendAll s (post' len)
          -- on its own: octets that come with the head were not waited for
          unless (B.null first) (threadDelay 100000 >> SB.sendAll s first)
          start <- getMonotonicSeconds
          _ <- forkIO $ forM_ [1 .. n :: Int] $ \_ -> threadDelay every >> send' s piece
          r <- recvHead s
          end <- getMonotonicSeconds
          pure (statusOf r, end - start)
        recvHead s = maybe "" id <$> timeout 6000000 (SB.recv s 65536 `catch` \(_ :: IOException) -> pure "")
    -- an octet each time, a tenth of the rate: cut off, though something
    -- always came within the timeout
    drip' <- send'' 100000 settings "" 40 40 "x"
    -- at the default rate and resolution, an octet in less than each tick:
    -- the timer never fires, and the wait is charged all the same
    tick' <- send'' 70000 settings { settingsTimerResolution = settingsTimerResolution base, settingsBodyMinRate = 240 } "" 90 90 "x"
    -- twenty each time, twice the rate: read whole, over three times the grace
    steady' <- send'' 100000 settings "" 600 30 (C.replicate 20 'x')
    -- 100 s worth at once, then the drip: a fast start does not pay for it
    burst' <- send'' 100000 settings (C.replicate 10000 'x') 10060 60 "x"
    -- two requests, each with a stall of 0.6 s: the second has its own grace
    twice' <- withServer settings readAll' $ \srv -> withClient (serverPort srv) $ \s -> forM [1, 2 :: Int] $ \_ -> do
      SB.sendAll s (post' 1)
      threadDelay 600000
      send' s "x"
      statusOf <$> recvHead s
    off' <- send'' 100000 settings { settingsBodyMinRate = 0 } "" 15 15 "x"
    pure (drip', tick', steady', burst', twice', off')
  monitor (counterexample (show (drip, tick, steady, burst, twice, off)))
  assert (fst drip == "408" && snd drip > 0.8 && snd drip < 2.5)
  assert (fst tick == "408" && snd tick > 0.8 && snd tick < 3)
  assert (fst steady == "200")
  assert (fst burst == "408" && snd burst > 1.5 && snd burst < 4)
  assert (twice == ["200", "200"])
  assert (fst off == "200")

-- | 'addPiece' keeps the octets and their order; what is held is few
-- pieces for its size, whatever the sizes that come; and a piece of 4 KiB
-- or more is passed on as it is.
prop_addPiece :: Property
prop_addPiece = forAll (listOf size) $ \sizes ->
  let pieces = [ B.replicate n (fromIntegral i) | (i, n) <- zip [0 :: Int ..] sizes ]
      held = toList (foldl (flip addPiece) Seq.empty pieces)
      lens = map B.length held
      small = takeWhile (< 4096) (reverse lens)
  in counterexample (show lens) $ conjoin
       [ B.concat held === B.concat pieces
       , filter ((>= 4096) . B.length) pieces === [ p | p <- held, B.length p >= 4096, p `elem` pieces ]
         -- two together that were not joined: over 4 KiB, or the first
         -- over twice the second
       , property (and [ a + b > 4096 || a > 2 * b | (a, b) <- zip lens (drop 1 lens) ])
       , property (length small <= 13 + sum small `div` 1024) ]
  where size = frequency [(6, choose (1, 4)), (3, choose (1, 3000)), (1, choose (4000, 9000))]

prop_timeouts :: Property
prop_timeouts = once $ monadicIO $ do
  results <- run $ do
    errs <- newIORef []
    let settings = fast (quietSettings errs)
        slowBody _ req = do
          _ <- try (readChunk (requestBody req) >> readChunk (requestBody req)) :: IO (Either IncompleteBody ByteString)
          ok undefined req
    idle <- withServer settings ok $ \srv -> withClient (serverPort srv) recvAll
    partial <- withServer settings ok $ \srv -> withClient (serverPort srv) $ \s -> SB.sendAll s "GET / HT" >> recvAll s
    -- slowloris: bytes keep arriving, but the head never ends in time;
    -- the 408 comes while the client is still sending (after 0.1 s of
    -- the 1 s it would take)
    trickle <- withServer settings ok $ \srv -> withClient (serverPort srv) $ \s -> do
      _ <- forkIO $ forM_ (C.unpack ("GET /" <> C.replicate 45 'a')) $ \c -> send' s (C.singleton c) >> threadDelay 20000
      start <- getMonotonicSeconds
      r <- recvAll s
      end <- getMonotonicSeconds
      pure (if end - start < 0.6 then r else "too late: " <> r)
    body <- withServer settings slowBody $ \srv -> withClient (serverPort srv) $ \s ->
      SB.sendAll s "POST / HTTP/1.1\r\nHost: a\r\nContent-Length: 10\r\n\r\nabc" >> recvAll s
    -- a client that stops reading: the write times out and the
    -- connection is dropped, so only part of 64 MiB ever arrives
    let huge _ _ = either (throwIO . userError . show) pure $
          mkResponse (fromJust (mkStatus 200)) emptyFields
            (ContentStream (Just (64 * 1048576)) [] (\write _ -> mapM_ (const (write (B.replicate 65536 120))) [1 .. 1024 :: Int] >> pure emptyFields))
    stalled <- withServer settings { settingsTimeouts = (settingsTimeouts settings) { timeoutWrite = 200000 } } huge $ \srv ->
      withClient (serverPort srv) $ \s -> do
        SB.sendAll s "GET / HTTP/1.1\r\nHost: a\r\n\r\n"
        threadDelay 1000000
        B.length <$> recvAll s
    -- a body that keeps coming, an octet each 40 ms for 0.4 s: the body
    -- timer (0.1 s) restarts at each, so it is read whole (coverage
    -- audit S-3)
    let readAll' _ req = do
          let loop = readChunk (requestBody req) >>= \c -> unless (B.null c) loop
          loop >> ok undefined req
    bodyTrickle <- withServer settings readAll' $ \srv -> withClient (serverPort srv) $ \s -> do
      SB.sendAll s "POST / HTTP/1.1\r\nHost: a\r\nContent-Length: 10\r\n\r\n"
      forM_ [1 .. 10 :: Int] $ \_ -> threadDelay 40000 >> send' s "x"
      recvAll s
    -- a body nobody reads, discarded after the response, an octet each
    -- 30 ms for 0.6 s: the discard timer (0.1 s) is total, so the
    -- connection closes long before the body ends (S-3)
    discardTrickle <- withServer settings ok $ \srv -> withClient (serverPort srv) $ \s -> do
      SB.sendAll s "POST / HTTP/1.1\r\nHost: a\r\nContent-Length: 20\r\n\r\nx"
      _ <- forkIO $ forM_ [1 .. 19 :: Int] $ \_ -> threadDelay 30000 >> send' s "x"
      start <- getMonotonicSeconds
      r <- recvAll s
      end <- getMonotonicSeconds
      pure (statusOf r, end - start)
    pure (idle, partial, trickle, body, stalled, bodyTrickle, discardTrickle)
  let (idle, partial, trickle, body, stalled, bodyTrickle, discardTrickle) = results
  monitor (counterexample (show (idle, partial, trickle, body, stalled, bodyTrickle, discardTrickle)))
  assert (stalled > 0 && stalled < 64 * 1048576)
  assert (statusOf bodyTrickle == "200")
  assert (fst discardTrickle == "200" && snd discardTrickle < 0.4)
  assert (idle == "")
  assert (statusOf partial == "408")
  assert (statusOf trickle == "408")
  assert (statusOf body == "408")

prop_shutdown :: Property
prop_shutdown = once $ monadicIO $ do
  results <- run $ do
    errs <- newIORef []
    let settings = (fast (quietSettings errs)) { settingsTimeouts = defaultTimeouts, settingsShutdownGrace = 300000 }
        slow _ req = threadDelay 500000 >> ok undefined req
        stuck _ _ = forever (threadDelay 1000000)
        echo _ req = do
          let loop got = readChunk (requestBody req) >>= \c -> if B.null c then pure got else loop (got <> c)
          got <- loop B.empty
          either (throwIO . userError . show) pure (mkResponse (fromJust (mkStatus 200)) emptyFields (ContentBytes got))
    -- an idle connection closes at once
    idle <- withServer settings { settingsShutdownGrace = 3000000 } ok $ \srv -> withClient (serverPort srv) $ \s -> do
      threadDelay 50000
      _ <- forkIO (serverShutdown srv)
      timeout 1000000 (recvAll s)
    -- one idle after a response (waiting in the HTTP/1.1 driver, not
    -- yet in the choice of protocol) closes at once too
    idleAfter <- withServer settings { settingsShutdownGrace = 3000000 } ok $ \srv -> withClient (serverPort srv) $ \s -> do
      SB.sendAll s "GET / HTTP/1.1\r\nHost: a\r\n\r\n"
      first <- SB.recv s 4096
      _ <- forkIO (serverShutdown srv)
      rest <- timeout 1000000 (recvAll s)
      pure (statusOf first, rest)
    -- a busy one gets its response, with Connection: close
    busy <- withServer settings { settingsShutdownGrace = 3000000 } slow $ \srv -> withClient (serverPort srv) $ \s -> do
      SB.sendAll s "GET / HTTP/1.1\r\nHost: a\r\n\r\n"
      threadDelay 150000
      _ <- forkIO (serverShutdown srv)
      recvAll s
    -- one whose handler waits for the rest of a body gets it, and answers
    reading <- withServer settings { settingsShutdownGrace = 3000000 } echo $ \srv -> withClient (serverPort srv) $ \s -> do
      SB.sendAll s "POST / HTTP/1.1\r\nHost: a\r\nContent-Length: 2\r\n\r\na"
      threadDelay 150000
      _ <- forkIO (serverShutdown srv)
      threadDelay 150000
      SB.sendAll s "b"
      recvAll s
    -- a stuck handler is killed when the grace period ends
    start <- getMonotonicSeconds
    killed <- withServer settings stuck $ \srv -> withClient (serverPort srv) $ \s -> do
      SB.sendAll s "GET / HTTP/1.1\r\nHost: a\r\n\r\n"
      threadDelay 50000
      serverShutdown srv
      recvAll s
    end <- getMonotonicSeconds
    -- a connection that begins after shutdown began closes at once,
    -- rather than waiting out its idle timeout
    late <- do
      (t, _pipe) <- memoryTransport
      withTimers 10000 $ \timers -> do
        beginShutdown timers
        timeout 1000000 (serveConnection settings { settingsTimeouts = defaultTimeouts { timeoutLinger = 100000 } } timers t
                           (Context (SockAddrInet 0 0) (SockAddrInet 0 0) False) ok)
    pure (idle, busy, killed, end - start, late, idleAfter, reading)
  let (idle, busy, killed, took, late, idleAfter, reading) = results
  monitor (counterexample (show results))
  assert (idle == Just "")
  assert (statusOf busy == "200" && "connection: close" `B.isInfixOf` busy)
  assert (statusOf reading == "200" && "connection: close" `B.isInfixOf` reading && "\r\n\r\nab" `B.isSuffixOf` reading)
  assert (late == Just ())
  assert (idleAfter == ("200", Just ""))
  assert (killed == "")
  assert (took < 2)

getMonotonicSeconds :: IO Double
getMonotonicSeconds = (/ 1e9) . fromIntegral <$> getMonotonicTimeNSec

prop_failures :: Property
prop_failures = once $ monadicIO $ do
  results <- run $ do
    errs <- newIORef []
    calls <- newIORef (0 :: Int)
    let settings = quietSettings errs
        -- the first request fails before responding, the second succeeds
        flaky _ req = do
          n <- atomicModifyIORef' calls (\c -> (c + 1, c))
          if n == 0 then throwIO (userError "boom") else ok undefined req
        broken _ _ = either (throwIO . userError . show) pure $
          mkResponse (fromJust (mkStatus 200)) emptyFields
            (ContentStream Nothing [] (\write _ -> write "partial" >> throwIO (userError "stream failed")))
        short _ _ = either (throwIO . userError . show) pure $
          mkResponse (fromJust (mkStatus 200)) emptyFields
            (ContentStream (Just 10) [] (\write _ -> write "abc" >> pure emptyFields))
        sleepy _ req = threadDelay 2000000 >> ok undefined req
        undeclared _ _ = either (throwIO . userError . show) pure $
          mkResponse (fromJust (mkStatus 200)) emptyFields
            (ContentStream Nothing [] (\write _ -> write "x" >> pure (fields [("X-Late", "1")])))
        twoRequests = "GET / HTTP/1.1\r\nHost: a\r\n\r\nGET / HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\n"
    retried <- withServer settings flaky $ \srv -> withClient (serverPort srv) $ \s -> SB.sendAll s twoRequests >> recvAll s
    cut <- withServer settings broken $ \srv -> withClient (serverPort srv) $ \s ->
      SB.sendAll s "GET / HTTP/1.1\r\nHost: a\r\n\r\n" >> recvAll s
    shortened <- withServer settings short $ \srv -> withClient (serverPort srv) $ \s ->
      SB.sendAll s "GET / HTTP/1.1\r\nHost: a\r\n\r\n" >> recvAll s
    limited <- withServer settings { settingsHandlerTimeLimit = Just 100000 } sleepy $ \srv -> withClient (serverPort srv) $ \s ->
      SB.sendAll s "GET / HTTP/1.1\r\nHost: a\r\n\r\n" >> recvAll s
    late <- withServer settings undeclared $ \srv -> withClient (serverPort srv) $ \s ->
      SB.sendAll s "GET / HTTP/1.1\r\nHost: a\r\n\r\n" >> recvAll s
    reported <- length <$> readIORef errs
    pure (retried, cut, shortened, limited, late, reported)
  let (retried, cut, shortened, limited, late, reported) = results
  monitor (counterexample (show results))
  -- S3: a 500, and the connection is kept for the next request
  assert (fmap (map rsStatus) (readResponses [False, False] retried) == Right [500, 200])
  -- after the response started: cut off, never ended normally
  assert ("7\r\npartial\r\n" `B.isSuffixOf` cut && not ("0\r\n\r\n" `B.isSuffixOf` cut))
  assert ("content-length: 10" `B.isInfixOf` shortened && "abc" `B.isSuffixOf` shortened)
  -- the handler time limit: 503 and close
  assert (statusOf limited == "503" && "connection: close" `B.isInfixOf` limited)
  -- trailers not declared: never sent, and the response cut off
  assert ("1\r\nx\r\n" `B.isSuffixOf` late && not ("x-late" `B.isInfixOf` late))
  assert (reported == 4)  -- boom, stream failed, the length mismatch, the trailers

prop_bodies :: Property
prop_bodies = once $ monadicIO $ do
  results <- run $ do
    errs <- newIORef []
    gotRef <- newIORef ""
    let settings = quietSettings errs
        -- reads chunks until the end, and answers with what it read
        echo _ req = do
          let loop acc = do
                c <- readChunk (requestBody req)
                if B.null c then pure acc else loop (acc <> c)
          r <- try (loop "")
          writeIORef gotRef (either (\IncompleteBody -> "incomplete") id r)
          ok undefined req
    -- the client waits for 100 (Continue) before sending the body
    continued <- withServer settings echo $ \srv -> withClient (serverPort srv) $ \s -> do
      SB.sendAll s "POST / HTTP/1.1\r\nHost: a\r\nExpect: 100-continue\r\nContent-Length: 5\r\nConnection: close\r\n\r\n"
      interim <- timeout 2000000 (SB.recv s 4096)
      SB.sendAll s "hello"
      rest <- recvAll s
      body <- readIORef gotRef
      pure (interim, body, statusOf rest)
    -- the client stops part way through the body
    stopped <- withServer settings echo $ \srv -> withClient (serverPort srv) $ \s -> do
      SB.sendAll s "POST / HTTP/1.1\r\nHost: a\r\nContent-Length: 10\r\n\r\nabc"
      shutdown s ShutdownSend
      _ <- recvAll s
      readIORef gotRef
    pure (continued, stopped)
  monitor (counterexample (show results))
  let ((interim, body, status), stopped) = results
  assert (interim == Just "HTTP/1.1 100 Continue\r\n\r\n" && body == "hello" && status == "200")
  assert (stopped == "incomplete")

-- = https://www.rfc-editor.org/rfc/rfc9110#section-5.6.7
-- # IMF-fixdate  = day-name "," SP date1 SP time-of-day SP GMT
prop_date :: Property
prop_date = conjoin
  [ once (formatHttpDate 784111777 === "Sun, 06 Nov 1994 08:49:37 GMT")   -- RFC 9110's example
  , forAll (choose (0, 253402300799 :: Int64)) $ \t ->
      counterexample (show (formatHttpDate t)) (isFixdate (formatHttpDate t))
  ]
  where
    isFixdate = either (error . show) id . matches Recipient httpLibrary "HTTP" (fromJust (mkRuleName "IMF-fixdate"))

prop_timers :: Property
prop_timers = once $ monadicIO $ do
  results <- run $ withTimers 5000 $ \timers -> do
    aborted <- newIORef False
    wakes <- newIORef []
    let wake w = atomicModifyIORef' wakes (\ws -> (w : ws, ()))
        woken = reverse <$> readIORef wakes
    withTimer timers wake (writeIORef aborted True) $ \t -> do
      -- a read deadline already passed wakes the connection, with its generation
      first <- armRead t =<< deadlineIn t 0
      threadDelay 50000
      afterFirst <- woken
      -- re-armed far ahead: nothing more, and a new generation
      second <- armRead t =<< deadlineIn t 10000000
      threadDelay 50000
      afterSecond <- woken
      disarm t
      -- a write past its deadline is aborted
      armWrite t =<< deadlineIn t 0
      threadDelay 50000
      wasAborted <- readIORef aborted
      -- shutdown reaches this connection, and one that starts afterwards
      beginShutdown timers
      afterShutdown <- woken
      stopping <- isShuttingDown t
      late <- withTimer timers (const (pure ())) (pure ()) isShuttingDown
      pure (first, second, afterFirst, afterSecond, wasAborted, afterShutdown, stopping, late)
  monitor (counterexample (show results))
  let (first, second, afterFirst, afterSecond, wasAborted, afterShutdown, stopping, late) = results
  assert (afterFirst == [WakeTimer first] && afterSecond == afterFirst && second /= first)
  assert (wasAborted && afterShutdown == afterFirst ++ [WakeShutdown] && stopping && late)

-- | The Date value connections read is the ticker's: it changes with
-- the second, and to the current time.
prop_tickerDate :: Property
prop_tickerDate = once $ monadicIO $ do
  (before, after, now) <- run $ withTimers 5000 $ \timers ->
    withTimer timers (const (pure ())) (pure ()) $ \t -> do
      before <- dateNow t
      let wait (n :: Int) = do
            d <- dateNow t
            if d /= before || n == 0 then pure d else threadDelay 10000 >> wait (n - 1)
      after <- wait 150
      now <- systemSeconds <$> getSystemTime
      pure (before, after, now)
  monitor (counterexample (show (before, after, now)))
  assert (after /= before && fieldValueBytes after `elem` [ formatHttpDate s | s <- [now - 1, now] ])

-- | 60,000 requests on one connection, from a transport that makes them
-- as they are read: the live heap after 10,000 and after 60,000 must be
-- about the same. (A lazy deadline once kept every earlier state of the
-- connection alive, about 170 bytes a request.)
prop_noLeak :: Property
prop_noLeak = once $ monadicIO $ do
  results <- run $ do
    left <- newIORef (60000 :: Int)
    samples <- newIORef []
    let request = "GET / HTTP/1.1\r\nHost: a\r\n\r\n"
        next = atomicModifyIORef' left (\k -> if k == 0 then (0, B.empty) else (k - 1, B.copy request))
        t = Transport
          { transportRecv = next, transportTryRecv = Just <$> next, transportTryRecvLarge = \_ -> Just <$> next
          , transportSendMany = \_ -> pure (), transportOnReadable = \_ -> pure (pure ())
          , transportTrySend = pure . sum . map B.length, transportOnWritable = \_ -> pure (pure ())
          , transportAckNow = pure ()
          , transportShutdownWrite = pure (), transportAbort = pure (), transportClose = pure () }
        sample _ req = do
          k <- readIORef left
          when (k == 50000 || k == 0) $ do
            performMajorGC
            live <- gcdetails_live_bytes . gc <$> getRTSStats
            modifyIORef' samples (live :)
          ok undefined req
    withTimers 100000 $ \timers ->
      serveConnection defaultSettings timers t (Context (SockAddrInet 0 0) (SockAddrInet 0 0) False) sample
    reverse <$> readIORef samples
  monitor (counterexample (show results))
  case results of
    [early, late] -> assert (late < early + 1000000)
    _ -> assert False

-- | A client that sends a megabyte of content an octet a frame (10 MB on
-- the wire), to a handler that never reads it. Flow control bounds the
-- octets at the window, 1 MiB; this bounds what each octet costs to
-- hold: the live heap may grow by 16 MiB, sixteen times the window.
prop_tinyData :: Property
prop_tinyData = once $ monadicIO $ do
  grown <- run $ do
    entered <- newEmptyMVar
    release <- newEmptyMVar
    samples <- newIORef []
    let (block, _) = encodeBlock (newEncoder 4096)
          [(":method", "POST"), (":scheme", "http"), (":authority", "a"), (":path", "/")]
        opening = connectionPreface <> renderSettings [] <> B.concat (renderHeaders 16384 (StreamId 1) False block)
        frames = B.concat (replicate 1000 (B.concat (renderData (StreamId 1) False "x")))
    left <- newIORef (1001 :: Int)
    let live = performMajorGC >> gcdetails_live_bytes . gc <$> getRTSStats
        next = do
          k <- atomicModifyIORef' left (\k -> (k - 1, k))
          case k of
            1001 -> pure opening
            _ | k > 0 -> do
                  when (k == 1000) (takeMVar entered >> live >>= \l -> modifyIORef' samples (l :))
                  pure (B.copy frames)
              | otherwise -> do
                  when (k == 0) $ do
                    live >>= \l -> modifyIORef' samples (l :)
                    putMVar release ()
                  pure B.empty
        t = Transport
          { transportRecv = next, transportTryRecv = Just <$> next, transportTryRecvLarge = \_ -> Just <$> next
          , transportSendMany = \_ -> pure (), transportOnReadable = \_ -> pure (pure ())
          , transportTrySend = pure . sum . map B.length, transportOnWritable = \_ -> pure (pure ())
          , transportAckNow = pure ()
          , transportShutdownWrite = pure (), transportAbort = pure (), transportClose = pure () }
        waits _ req = putMVar entered () >> takeMVar release >> ok undefined req
    withTimers 100000 $ \timers ->
      serveConnection defaultSettings timers t (Context (SockAddrInet 0 0) (SockAddrInet 0 0) False) waits
    rs <- reverse <$> readIORef samples
    pure (case rs of { [a, b] -> Just (toInteger b - toInteger a); _ -> Nothing })
  monitor (counterexample ("the live heap grew by " ++ show grown))
  assert (maybe False (< 16 * 1048576) grown)
