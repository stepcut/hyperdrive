{-# LANGUAGE LambdaCase, OverloadedStrings, PatternSynonyms, ScopedTypeVariables #-}
-- | The HTTP/3 driver (docs/quic-design.md, step 7, "The driver"), over
-- loopback with the client of "H3Client": the same application as HTTP/2's
-- tests, with the same results.
module H3Tests
  ( h3Tests, h3MemoryTests
    -- * For the attacks (H3AttackTests)
  , withH3Config, request, status, code, answer, hello
  ) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Int (Int64)
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Word (Word32, Word64)
import Foreign.C.Error (Errno(..), eACCES, eADDRINUSE, eBADF, errnoToIOError)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (gc, gcdetails_live_bytes, getRTSStats)
import qualified H2Client as H2
import H2Tests (Log(..), app, fields, large, waitFor, withLog)
import H3Client
import qualified Hyperdrive.HTTP3.Connection as H3
import Hyperdrive.HTTP3.Error (ErrorCode(..), pattern MessageError, pattern NoError, pattern RequestCancelled)
import Hyperdrive.QUIC.Connection.Types (CloseCode(..), CloseReason(..), Input(..), PathInfo(..), StreamId(..))
import Hyperdrive.QUIC.Endpoint (EndpointSettings(..))
import Hyperdrive.HTTP3.Frame (pattern HEADERS)
import Hyperdrive.QPACK.Decode (Section(..), decodeSection)
import Hyperdrive.QPACK.Encode (encodeSection)
import Hyperdrive.QUIC.Time
import Hyperdrive.Server.QUIC.Protocol (Action(..), Connection(..), Event(..), Protocol(..), Running(..), Said(..))
import Hyperdrive.Semantics.Field (emptyFields, mkFieldValue, fieldNameBytes, fieldValueBytes, fieldsToList)
import Hyperdrive.Semantics.Message
import Hyperdrive.Semantics.Status (pattern MisdirectedRequest, pattern OK)
import Hyperdrive.Semantics.Target (Target(..))
import Hyperdrive.Semantics.URI (pathBytes)
import Hyperdrive.Server (Server(..), startServer, withServer)
import Hyperdrive.Server.Beside
import Hyperdrive.Server.HTTP3
import Hyperdrive.Server.QUIC
import Hyperdrive.Server.QUIC.Clock (systemClock)
import Hyperdrive.Server.Settings
import Hyperdrive.Server.TLS (loadCredentials)
import Hyperdrive.Server.Timer
import Hyperdrive.Server.UDP (Received(..))
import Network.Socket (PortNumber, SockAddr(..))
import qualified Network.Socket as S
import OwnerTests (soon)
import QuicTests (Client(..), Clients(..), Net(..), Place(..), arrive, at, clientAt, clientTo, netSocket, newNet, quiet, serving, untilIO, withPlace, says, served, withClients)
import System.Mem (performMajorGC)
import System.IO.Error (isAlreadyInUseError)
import System.Timeout (timeout)
import Test.QuickCheck hiding (again)
import Test.Tasty (DependencyType(..), TestTree, dependentTestGroup, testGroup)
import Test.Tasty.QuickCheck (testProperty)

h3Tests :: TestTree
h3Tests = testGroup "HTTP/3 over loopback" $ beside :
  [ testProperty "requests and responses of each kind" (once kinds)
  , testProperty "many streams at once: each request's content comes back on its own stream" concurrent
  , testProperty "handler failures: 500 before the response, a reset after" (once failures)
  , testProperty "a client's reset: the handler's read throws ConnectionClosed; the connection goes on" (once resets)
  , testProperty "the handler time limit: 503, or a reset once started, on that stream alone" (once timeLimit)
  , testProperty "content shorter than declared: the handler's read throws IncompleteBody" (once shortContent)
  , testProperty "a response larger than the client takes: 500, and reported once" (once tooLargeForClient)
  , testProperty "by hand: a request's deadline is said, and is over at its time" (once atDeadline)
  , testProperty "by hand: a handler that cannot start is reported, and its request answered with 500" (once cannotFork)
  , testProperty "what a handler is told of the connection" (once contexts)
  , testProperty "graceful shutdown: two GOAWAYs, the response, the close" (once shutdown)
  , testProperty "the grace period's end: the connection closes, and the handler is killed" (once forced)
  , testProperty "the connection's end wakes a handler that reads and one that writes" (once endWakes)
  , testProperty "whatever ends a wait, whenever it comes, no handler waits for ever" (once racedWakes)
  , testProperty "one that waits for neither is killed after the grace" (once deadHandlers)
  ]

beside :: TestTree
beside = testGroup "one server for HTTP/2 and HTTP/3"
  [ testProperty "both on one port, and over HTTP/2 clients are told of HTTP/3" (once bothServed)
  , testProperty "when they are told, and of what" (once adverts)
  , testProperty "a UDP port that is taken fails the start, and leaves nothing open" (once portTaken)
  , testProperty "another is tried, ten times at most, and only if it is taken" (once triesAgain)
  , testProperty "one grace for both, whichever is busy; stopping again waits for the same" (once oneGrace)
  , testProperty "a stop that is interrupted does not wait for the grace" (once interruptedStop)
  , testProperty "QUIC lets a client have as many requests open as HTTP/3's limit" (once oneLimit)
  , testProperty "if QUIC fails, it is reported and no longer told of, and the server goes on" (once quicFails)
  , testProperty "QUIC fails with HTTP/2 busy, and the server is stopped at once: nothing is cut" (once failsWhileBusy)
  , testProperty "once QUIC fails clients are not told of it, though its end takes a while" (once toldNoMore)
  , testProperty "stopped while it starts, it leaves nothing open" (once stoppedEarly)
  ]

-- | A whole server.
withBoth :: (Settings -> Settings) -> Application -> (Server -> IO Client3 -> IORef [SomeException] -> IO a) -> IO a
withBoth adjust application act = do
  errs <- newIORef []
  withTimers 10000 $ \timers -> withClients timers $ \cs -> do
    let settings = adjust whole { settingsOnException = \e -> atomicModifyIORef' errs (\es -> (e : es, ())) }
    withServer settings application $ \server -> act server (connect3 cs (serverPort server)) errs

whole :: Settings
whole = served { settingsHost = Just "127.0.0.1", settingsTimerResolution = 10000, settingsHTTP3 = Just defaultHTTP3Settings { http3Quic = quiet } }

-- | Over HTTP/2 and TLS.
overTLS :: PortNumber -> [ByteString] -> IO (M.Map Word32 H2.Result)
overTLS port paths = do
  c <- H2.connectTLS port
  let ids = take (length paths) [1, 3 ..]
  forM_ (zip ids paths) $ \(n, p) -> H2.sendRequest c n (request "GET" p) True
  (rs, _) <- H2.collect c ids
  rs <$ H2.closeClient c

altSvc :: [(ByteString, ByteString)] -> [ByteString]
altSvc hs = [ v | ("alt-svc", v) <- hs ]

bothServed :: Property
bothServed = ioProperty $ withLog $ \lg -> withBoth id (app lg) $ \server connect errs -> do
  c <- connect
  request3 c 0 (request "GET" "/") ""
  three <- result3 c 0
  two <- (M.! 1) <$> overTLS (serverPort server) ["/"]
  es <- readIORef errs
  pure $ conjoin
    [ (status three, res3Body three, altSvc (res3Headers three)) === (Just "200", "hello", [])
    , (H2.resBody two, altSvc (H2.resHeaders two)) === ("hello", ["h3=\":" <> BC.pack (show (serverPort server)) <> "\"; ma=86400"])
    , map show es === [] ]

adverts :: Property
adverts = conjoin
  [ counterexample what $ ioProperty $ withBoth adjust application $ \server _ _ -> do
      rs <- overTLS (serverPort server) ["/", "/own", "/421"]
      pure (fmap (altSvc . H2.resHeaders) (M.elems rs) === [usual, ["clear"], []])
  | (what, adjust, usual) <-
      [ ("another port and age", h3 (\h -> h { http3AltSvc = Just (AltSvc 60 (Just 443)) }), ["h3=\":443\"; ma=60"])
      , ("not asked for", h3 (\h -> h { http3AltSvc = Nothing }), [])
      , ("no HTTP/3", \s -> s { settingsHTTP3 = Nothing }, []) ] ]
  where
    h3 f s = s { settingsHTTP3 = f <$> settingsHTTP3 s }
    application _ req = pure $ case requestTarget req of
      TargetURI _ _ p _
        | pathBytes p == "/own" -> made OK [("alt-svc", "clear")]
        | pathBytes p == "/421" -> made MisdirectedRequest []
      _ -> hello
    made st fs = either (error . show) id (mkResponse st (fields fs) (ContentBytes ""))

-- | A UDP socket on the loopback address, at a port that it is given or that
-- is free.
udpAt :: PortNumber -> IO S.Socket
udpAt port = bracketOnError (S.socket S.AF_INET S.Datagram S.defaultProtocol) S.close $ \s ->
  s <$ S.bind s (SockAddrInet port (S.tupleToHostAddress (127, 0, 0, 1)))

portTaken :: Property
portTaken = ioProperty $ bracket (udpAt 0) S.close $ \s -> do
  port <- S.socketPort s
  r <- try (withBoth (\x -> x { settingsPort = port }) (\_ _ -> pure hello) (\_ _ _ -> pure ()))
  -- TCP's is free again
  again' <- withBoth (\x -> x { settingsPort = port, settingsHTTP3 = Nothing }) (\_ _ -> pure hello) (\server _ _ -> pure (serverPort server))
  pure (counterexample (show r) (either isAlreadyInUseError (const False) r) .&&. again' === port)

triesAgain :: Property
triesAgain = ioProperty $ do
 fixed <- bracket (S.socket S.AF_INET S.Stream S.defaultProtocol) S.close $ \s ->
   S.bind s (SockAddrInet 0 (S.tupleToHostAddress (127, 0, 0, 1))) >> S.socketPort s
 pure $ conjoin
  [ counterexample (show (port, good, n e)) $ ioProperty $ do
      tried <- newIORef (0 :: Int)
      ports <- newIORef []
      net <- newNet
      let open settings _ = do
            k <- atomicModifyIORef' tried (\k -> (k + 1, k + 1))
            modifyIORef' ports (settingsPort settings :)
            if k >= good then pure (netSocket net) else throwIO (errnoToIOError "bind" e Nothing Nothing)
      r <- withTimers 10000 $ \timers -> try (bracket (startServer open whole { settingsPort = port } timers (\_ _ -> pure hello)) serverShutdown (pure . serverPort))
      k <- readIORef tried
      ps <- readIORef ports
      -- TCP's ports are free again, and the one given to both was the same
      free <- forM (take 3 ps) $ \p -> bracket (S.socket S.AF_INET S.Stream S.defaultProtocol) S.close $ \s ->
        True <$ S.bind s (SockAddrInet p (S.tupleToHostAddress (127, 0, 0, 1)))
      pure $ conjoin [ counterexample (show r) (either (const 0 :: IOException -> Int) (const 1) r === ok), k === tries, free === map (const True) (take 3 ps)
                     , either (const (property True)) (\p -> take 1 ps === [p]) r ]
  | (port, good, e, ok, tries) <- [(0, 1, eADDRINUSE, 1, 1), (0, 3, eADDRINUSE, 1, 3), (0, 10, eADDRINUSE, 1, 10), (0, 11, eADDRINUSE, 0, 10), (0, 2, eACCES, 0, 1), (fixed, 2, eADDRINUSE, 0, 1)] ]
  where
    n (Errno k) = k

oneGrace :: Property
oneGrace = conjoin
  [ counterexample (show busy) $ ioProperty $ do
      stuck <- newTVarIO (0 :: Int)
      let application _ _ = atomically (modifyTVar' stuck (+ 1)) >> forever (threadDelay 1000000)
      withBoth (\s -> s { settingsShutdownGrace = 1000000 }) application $ \server connect _ -> do
        c <- connect
        two <- H2.connectTLS (serverPort server)
        -- a client closes when the server has; until it does, the server lingers
        let closing = H2.nextEvent two >>= \case { H2.Closed -> H2.closeClient two; _ -> closing }
        _ <- forkIO closing
        when (fst busy) $ request3 c 0 (request "GET" "/") ""
        when (snd busy) $ H2.sendRequest two 1 (request "GET" "/") True
        atomically (readTVar stuck >>= check . (== length (filter id [fst busy, snd busy])))
        begun <- getMonotonicTimeNSec
        other <- newEmptyMVar
        _ <- forkIO (threadDelay 100000 >> serverShutdown server >> getMonotonicTimeNSec >>= putMVar other)
        serverShutdown server
        over <- getMonotonicTimeNSec
        other' <- takeMVar other
        let took t = fromIntegral (t - begun) / 1e9 :: Double
        pure $ counterexample (show (took over, took other')) $
          took over >= (if busy == (False, False) then 0 else 1) && took over < (if busy == (False, False) then 0.9 else 1.9) && abs (took over - took other') < 0.1
  | busy <- [(False, False), (True, False), (False, True), (True, True)] ]

interruptedStop :: Property
interruptedStop = conjoin
  [ counterexample (show tcpToo) $ ioProperty $ do
      busy <- newTVarIO (0 :: Int)
      let application _ _ = atomically (modifyTVar' busy (+ 1)) >> forever (threadDelay 1000000) `finally` atomically (modifyTVar' busy (subtract 1))
      withBoth (\s -> s { settingsShutdownGrace = 20000000, settingsHandlerGrace = 100000 }) application $ \server connect _ -> do
        c <- connect
        request3 c 0 (request "GET" "/") ""
        two <- H2.connectTLS (serverPort server)
        if tcpToo then H2.sendRequest two 1 (request "GET" "/") True else H2.closeClient two
        atomically (readTVar busy >>= check . (== if tcpToo then 2 else 1))
        interrupted <- newEmptyMVar
        t <- forkIO (serverShutdown server `finally` putMVar interrupted ())
        threadDelay 300000
        begun <- getMonotonicTimeNSec
        killThread t
        takeMVar interrupted
        -- all is over when another returns, TCP's handlers too
        serverShutdown server
        over <- getMonotonicTimeNSec
        killed <- timeout 1000000 (atomically (readTVar busy >>= check . (== 0)))
        H2.closeClient two
        let took = fromIntegral (over - begun) / 1e9 :: Double
        pure (counterexample (show took) (took < 10 && killed == Just ()))
  | tcpToo <- [False, True] ]

oneLimit :: Property
oneLimit = ioProperty $ do
  ns <- withBoth (\s -> s { settingsHTTP3 = (\h -> h { http3Core = (http3Core h) { H3.configMaxRequestStreams = 7 } }) <$> settingsHTTP3 s }) (\_ _ -> pure hello) $ \_ connect _ ->
    connect >>= requestsAllowed
  pure (take 1 (reverse ns) === [7])

quicFails :: Property
quicFails = ioProperty $ do
  errs <- newIORef []
  net <- newNet
  advert <- newAdvert
  credentials <- maybe (fail "no TLS") loadCredentials (settingsTLS whole)
  let settings = whole { settingsPort = 4433, settingsOnException = \e -> atomicModifyIORef' errs (\es -> (e : es, ())) }
      told = altSvc . map (\(n, v) -> (fieldNameBytes n, fieldValueBytes v)) . fieldsToList . responseHeaders
               <$> advertising advert (\_ _ -> pure hello) (error "no context") (error "no request")
  b <- startBeside (\_ _ -> pure (netSocket net)) settings defaultHTTP3Settings { http3Quic = quiet, http3AltSvc = Just (AltSvc 5 (Just 443)) } credentials advert (\_ _ -> pure hello)
  before <- told
  arrive net (RecvFailed eBADF)
  ended <- timeout 10000000 (besideWait b)
  after' <- told
  -- to be told to stop then does nothing
  stopped <- timeout 1000000 (besideAsk b >> besideHurry b >> besideWait b)
  es <- readIORef errs
  closed <- readTVarIO (nClosed net)
  pure $ conjoin [(before, ended, after', stopped, closed) === (["h3=\":443\"; ma=5"], Just (), [], Just (), 1), counterexample (show es) (length es === 1)]

toldNoMore :: Property
toldNoMore = withPlace' $ \p -> do
  let net = pNet p
  advert <- newAdvert
  credentials <- maybe (fail "no TLS") loadCredentials (settingsTLS whole)
  entered <- newEmptyMVar
  let told = altSvc . map (\(n, v) -> (fieldNameBytes n, fieldValueBytes v)) . fieldsToList . responseHeaders
               <$> advertising advert (\_ _ -> pure hello) (error "no context") (error "no request")
  b <- startBeside (\_ _ -> pure (netSocket net)) whole { settingsPort = 4433, settingsOnException = \_ -> pure () } defaultHTTP3Settings { http3Quic = quiet } credentials advert
         (\_ _ -> putMVar entered () >> forever (threadDelay 1000000))
  c <- clientAt (pClients p) net 50001 >>= over3
  request3 c 0 (request "GET" "/") ""
  takeMVar entered
  before <- told
  waited <- newEmptyMVar
  _ <- forkIO (besideWait b >> putMVar waited ())
  arrive net (RecvFailed eBADF)
  off <- timeout 500000 (untilIO (null <$> told))
  still <- isEmptyMVar waited
  ended <- timeout 10000000 (readMVar waited)
  pure (conjoin [length before === 1, off === Just (), counterexample "over already: this shows nothing" still, ended === Just ()])
  where withPlace' act = ioProperty $ withTimers 10000 $ \timers -> withClients timers $ \cs -> newNet >>= \net ->
          act Place { pNet = net, pTimers = timers, pClients = cs, pClock = systemClock (timersQueue timers), pReports = undefined, pServer = undefined, pSettings = whole, pQuic = quiet }

stoppedEarly :: Property
stoppedEarly = ioProperty $ do
  net <- newNet
  opening <- newEmptyMVar
  go <- newEmptyMVar
  advert <- newAdvert
  credentials <- maybe (fail "no TLS") loadCredentials (settingsTLS whole)
  r <- newEmptyMVar
  t <- forkIO $ (() <$ startBeside (\_ _ -> putMVar opening () >> uninterruptibleMask_ (takeMVar go) >> pure (netSocket net)) whole { settingsPort = 4433 }
                  defaultHTTP3Settings { http3Quic = quiet } credentials advert (\_ _ -> pure hello)) `catch` (\(_ :: AsyncException) -> putMVar r ())
  takeMVar opening
  killed <- newEmptyMVar
  _ <- forkIO (killThread t >> putMVar killed ())
  threadDelay 20000
  putMVar go ()
  ended <- timeout 10000000 (takeMVar r >> takeMVar killed)
  closed <- readTVarIO (nClosed net)
  pure ((ended, closed) === (Just (), 1))

-- | A server told to stop tells no one of HTTP/3 from then on, though a
-- handler keeps it from stopping yet. And QUIC's failure ends no exchange
-- over TCP, nor does stopping within a second of it.
failsWhileBusy :: Property
failsWhileBusy = conjoin [ counterexample (show fails) (ioProperty (one fails)) | fails <- [True, False] ]
  where
    one fails = do
      errs <- newIORef []
      net <- newNet
      go <- newTVarIO False
      entered <- newEmptyMVar
      let settings = whole { settingsOnException = \e -> atomicModifyIORef' errs (\es -> (e : es, ())) }
          application _ _ = putMVar entered () >> atomically (readTVar go >>= check) >> pure hello
      (r, took) <- withTimers 10000 $ \timers -> bracket (startServer (\_ _ -> pure (netSocket net)) settings timers application) serverShutdown $ \server -> do
        two <- H2.connectTLS (serverPort server)
        H2.sendRequest two 1 (request "GET" "/") True
        takeMVar entered
        when fails $ arrive net (RecvFailed eBADF) >> atomically (readTVar (nClosed net) >>= check . (== 1))
        begun <- getMonotonicTimeNSec
        stopped <- newEmptyMVar
        _ <- forkIO (serverShutdown server >> getMonotonicTimeNSec >>= putMVar stopped)
        threadDelay 100000
        atomically (writeTVar go True)
        (rs, _) <- H2.collect two [1]
        H2.closeClient two
        over <- takeMVar stopped
        pure (rs M.! 1, fromIntegral (over - begun) / 1e9 :: Double)
      es <- readIORef errs
      pure $ counterexample (show (r, took, es)) $ conjoin
        [ H2.resBody r === "hello", altSvc (H2.resHeaders r) === [], property (took < 2), length es === (if fails then 1 else 0) ]

-- | A server with an application, and what it reported.
withH3 :: (Settings -> Settings) -> Application -> (QuicServer -> IO Client3 -> IORef [SomeException] -> IO a) -> IO a
withH3 = withH3Config id

withH3Config :: (H3.Config -> H3.Config) -> (Settings -> Settings) -> Application -> (QuicServer -> IO Client3 -> IORef [SomeException] -> IO a) -> IO a
withH3Config config adjust application act = do
  errs <- newIORef []
  withTimers 10000 $ \timers -> withClients timers $ \cs -> do
    let settings = adjust served { settingsOnException = \e -> atomicModifyIORef' errs (\es -> (e : es, ())) }
    withQuic settings quiet (http3 settings (config H3.defaultConfig { H3.configReservedCodes = 0 }) (timersDateNow timers) application) $ \server ->
      act server (connect3 cs (quicPort server)) errs

-- | And with the application of HTTP/2's tests.
withApp :: (Settings -> Settings) -> (Log -> QuicServer -> IO Client3 -> IORef [SomeException] -> IO a) -> IO a
withApp adjust act = withLog $ \lg -> withH3 adjust (app lg) (act lg)

request :: ByteString -> ByteString -> [(ByteString, ByteString)]
request m p = [(":method", m), (":scheme", "https"), (":authority", "localhost"), (":path", p)]

status :: Result3 -> Maybe ByteString
status = lookup ":status" . res3Headers

code :: ErrorCode -> Word64
code (ErrorCode n) = n

kinds :: Property
kinds = ioProperty $ do
  (rs, errs) <- withApp id $ \_ _ connect errs -> do
    c <- connect
    let paths = [("GET", "/"), ("HEAD", "/"), ("GET", "/large"), ("GET", "/trailers"), ("GET", "/file"), ("GET", "/nothing-here")]
        ids = [0, 4 ..] :: [Word64]
    forM_ (zip ids paths) $ \(n, (m, p)) -> request3 c n (request m p) ""
    request3 c 24 (request "POST" "/echo") (B.replicate 3000000 0x41)
    (,) <$> results3 c (24 : take 6 ids) <*> readIORef errs
  let r n = rs M.! n
  pure $ counterexample (show (M.map (\x -> (status x, B.length (res3Body x), res3Ended x, res3Reset x)) rs, errs)) $ conjoin
    [ property (all res3Ended (M.elems rs)), property (null errs)
    , (status (r 0), res3Body (r 0)) === (Just "200", "hello"), property (isJust (lookup "date" (res3Headers (r 0))))
    , (status (r 4), lookup "content-length" (res3Headers (r 4)), res3Body (r 4)) === (Just "200", Just "5", "")
    , property (res3Body (r 8) == large)
    , (res3Body (r 12), res3Trailers (r 12)) === ("abcdef", [("x-sum", "6")])
    , property (res3Body (r 16) == B.take 100000 large)
    , status (r 20) === Just "404"
    , property (res3Body (r 24) == B.replicate 3000000 0x41) ]

concurrent :: Property
concurrent = withMaxSuccess 10 $ forAll (vectorOf 30 (choose (0, 70000))) $ \sizes -> ioProperty $ do
  let streams = [ (4 * i, B.replicate n (fromIntegral i)) | (i, n) <- zip [0 ..] sizes ]
  (rs, errs) <- withApp id $ \_ _ connect errs -> do
    c <- connect
    forM_ streams $ \(s, d) -> request3 c s (request "POST" "/echo") d
    (,) <$> results3 c (map fst streams) <*> readIORef errs
  pure $ counterexample (show (M.map (\x -> (B.length (res3Body x), res3Reset x)) rs, errs)) $
    null errs && and [ fmap (\r -> (res3Body r, res3Ended r)) (M.lookup s rs) == Just (d, True) | (s, d) <- streams ]

failures :: Property
failures = ioProperty $ do
  (rs, errs) <- withApp id $ \_ _ connect errs -> do
    c <- connect
    request3 c 0 (request "GET" "/fail-before") ""
    request3 c 4 (request "GET" "/fail-after") ""
    request3 c 8 (request "GET" "/") ""
    (,) <$> results3 c [0, 4, 8] <*> readIORef errs
  pure $ counterexample (show (rs, errs)) $ conjoin
    [ status (rs M.! 0) === Just "500", res3Reset (rs M.! 4) === Just (code RequestCancelled)
    , res3Body (rs M.! 8) === "hello", length errs === 2 ]

resets :: Property
resets = ioProperty $ do
  (failure, r) <- withApp id $ \lg _ connect _ -> do
    c <- connect
    begin3 c 0 (request "POST" "/read-until-reset")
    more3 c 0 [data3 "some"] False
    threadDelay 50000
    says (quicOf c) (StreamReset (StreamId 0) (code RequestCancelled))
    failure <- waitFor 5000000 (readIORef (logReadFailure lg))
    request3 c 4 (request "GET" "/") ""
    (,) failure <$> result3 c 4
  pure (counterexample (show r) (failure === Just "ConnectionClosed" .&&. res3Body r === "hello"))

timeLimit :: Property
timeLimit = ioProperty $ do
  rs <- withApp (\s -> s { settingsHandlerTimeLimit = Just 100000 }) $ \_ _ connect _ -> do
    c <- connect
    request3 c 0 (request "GET" "/slow") ""
    request3 c 4 (request "GET" "/slow-after") ""
    request3 c 8 (request "GET" "/") ""
    results3 c [0, 4, 8]
  pure $ counterexample (show rs) $ conjoin
    [ status (rs M.! 0) === Just "503", property (isJust (lookup "date" (res3Headers (rs M.! 0))))
    , res3Reset (rs M.! 4) === Just (code RequestCancelled), res3Body (rs M.! 8) === "hello" ]

tooLargeForClient :: Property
tooLargeForClient = ioProperty $ do
  errs <- newIORef []
  withTimers 10000 $ \timers -> withClients timers $ \cs -> do
    let settings = served { settingsOnException = \e -> atomicModifyIORef' errs (\es -> (e : es, ())) }
    withQuic settings quiet (http3 settings H3.defaultConfig (timersDateNow timers) (\_ _ -> pure hello)) $ \server -> do
      c <- clientTo cs (quicPort server) >>= over3With [(0x06, 50)]
      forM_ [0, 4, 8] $ \n -> request3 c n (request "GET" "/") ""
      rs <- results3 c [0, 4, 8]
      es <- readIORef errs
      pure (map status (M.elems rs) === replicate 3 (Just "500") .&&. map show es === ["ResponseTooLargeForClient"])

shortContent :: Property
shortContent = ioProperty $ do
  (failure, r) <- withApp id $ \lg _ connect _ -> do
    c <- connect
    begin3 c 0 (request "POST" "/read-until-reset" ++ [("content-length", "10")])
    more3 c 0 [data3 "abcde"] True
    (,) <$> waitFor 5000000 (readIORef (logReadFailure lg)) <*> result3 c 0
  pure (counterexample (show r) (failure === Just "IncompleteBody" .&&. res3Reset r === Just (code MessageError)))

-- | The protocol with a connection that is made up, and what it reports.
byHand :: (IO () -> IO ()) -> (Running -> IORef [SomeException] -> IO a) -> IO a
byHand forking act = do
  errs <- newIORef []
  let settings = served { settingsOnException = \e -> modifyIORef' errs (e :) }
  (running, _) <- protocolStart (http3 settings H3.defaultConfig (pure (either (error . show) id (mkFieldValue "now"))) (\_ _ -> pure hello))
    Connection { wake = pure (), fork = forking, peer = pure (SockAddrUnix ""), local = SockAddrUnix "" } (ms 0)
  act running errs

ms :: Word64 -> Time
ms = addDuration (Time 0) . milliseconds

atDeadline :: Property
atDeadline = ioProperty $ byHand (const (pure ())) $ \running _ -> do
  Said opened _ <- runEvent running (ms 1000) (Opened (StreamId 0))
  Said before due <- runEvent running (ms 1000) (Arrived (StreamId 0) (B.take 3 (headers3 (B.replicate 50 0))) False)
  Said early due' <- runTick running (ms 30999)
  Said late _ <- runTick running (ms 31000)
  pure $ conjoin [ (due, due') === (Just (ms 31000), Just (ms 31000)), property (null [ () | Reset _ _ <- opened ++ before ++ early ])
                 , counterexample (show late) (not (null late)) ]

cannotFork :: Property
cannotFork = ioProperty $ byHand (const (throwIO (userError "no thread"))) $ \running errs -> do
  _ <- runEvent running (ms 0) (Opened (StreamId 0))
  Said actions _ <- runEvent running (ms 0) (Arrived (StreamId 0) (headers3 (encodeSection (request "GET" "/"))) True)
  es <- readIORef errs
  let sent = framesOf (B.concat (concat [ bs | Send (StreamId 0) bs _ <- actions ]))
  pure $ conjoin [ map show es === ["user error (no thread)"]
                 , counterexample (show actions) ([ lookup ":status" fs | (HEADERS, p) <- sent, Right (Fields fs) <- [decodeSection 10000 100 p] ] === [Just "500"])
                 , counterexample "it ends" (or [ fin | Send (StreamId 0) _ fin <- actions ]) ]

contexts :: Property
contexts = ioProperty $ do
  seen <- newIORef Nothing
  (port, r) <- withH3 id (\context req -> hello <$ writeIORef seen (Just (context, requestVersion req))) $ \server connect _ -> do
    c <- connect
    request3 c 0 (request "GET" "/") ""
    (,) (quicPort server) <$> result3 c 0
  got <- readIORef seen
  pure $ counterexample (show (got, r)) $ case got of
    Just (Context (SockAddrInet from _) here secure, version) ->
      conjoin [ property (from /= 0 && from /= port), property secure, version === HTTP_3
              , property (case here of { SockAddrInet p _ -> p == port; SockAddrInet6 p _ _ _ -> p == port; _ -> False }) ]
    _ -> property False

-- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
-- # An endpoint that is attempting to gracefully shut down a connection
-- # can send a GOAWAY frame with a value set to the maximum possible
-- # value (2^62-4 for servers, 2^62-1 for clients).
shutdown :: Property
shutdown = ioProperty $ do
  (r, ids, ended) <- withApp id $ \_ server connect _ -> do
    c <- connect
    request3 c 0 (request "GET" "/slow") ""
    threadDelay 50000
    done <- newEmptyMVar
    _ <- forkIO (quicShutdown server `finally` putMVar done ())
    r <- result3 c 0
    ended <- ended3 c
    ids <- goAways c
    takeMVar done
    pure (r, ids, ended)
  pure $ conjoin [ res3Body r === "slow", ids === [2 ^ (62 :: Int) - 4, 4], ended === Just (ClosedByPeer (ApplicationCode (code NoError)) "") ]

forced :: Property
forced = ioProperty $ do
  (ended, killed, took) <- withApp (\s -> s { settingsShutdownGrace = 300000 }) $ \lg server connect _ -> do
    c <- connect
    request3 c 0 (request "GET" "/stuck") ""
    takeMVar (logStuck lg)
    begun <- getMonotonicTimeNSec
    quicShutdown server
    over <- getMonotonicTimeNSec
    (,,) <$> ended3 c <*> timeout 5000000 (readMVar (logKilled lg)) <*> pure (fromIntegral (over - begun) / 1e9 :: Double)
  pure $ conjoin [ ended === Just (ClosedByPeer (ApplicationCode (code NoError)) ""), killed === Just ()
                 , counterexample (show took) (took >= 0.3 && took < 5) ]

endWakes :: Property
endWakes = ioProperty $ do
  ends <- newTVarIO []
  let application _ req = do
        let noting what act = act `catch` \(e :: SomeException) -> atomically (modifyTVar' ends ((what, show e) :)) >> throwIO e
        case requestTarget req of
          TargetURI _ _ p _ | pathBytes p == "/read" -> noting ("read" :: String) (hello <$ forever (readChunk (requestBody req)))
          _ -> pure (answer (ContentStream Nothing [] (\write _ -> noting "write" (forever (write (B.replicate 100000 65))))))
  (ok, errs) <- withH3 (\s -> s { settingsHandlerGrace = 20000000 }) application $ \_ connect errs -> do
    c <- connect
    begin3 c 0 (request "POST" "/read")
    begin3 c 4 (request "POST" "/write")
    _ <- soonSeen c 4 ((> 200000) . B.length . res3Body)
    threadDelay 50000
    says (quicOf c) (Shutdown (code NoError) "")
    ok <- timeout 5000000 (atomically (readTVar ends >>= check . (== 2) . length))
    (,) ok <$> readIORef errs
  seen <- readTVarIO ends
  pure $ counterexample (show (seen, errs)) $
    ok === Just () .&&. M.fromList seen === M.fromList [("read", "ConnectionClosed"), ("write", "ConnectionClosed")] .&&. length errs === 0

-- | Handlers that read or write, and for each something that ends its wait,
-- at any moment from before it began: the end of the content, a reset, the
-- end of the connection. None is killed, as the grace is longer than the
-- test.
racedWakes :: Property
racedWakes = ioProperty $ do
  begun <- newTVarIO (0 :: Int)
  ended <- newTVarIO (0 :: Int)
  let application _ req = (atomically (modifyTVar' begun (+ 1)) >> act req) `onException` atomically (modifyTVar' ended (+ 1))
      act req = case requestTarget req of
        TargetURI _ _ p _ | pathBytes p == "/read" -> let go = readChunk (requestBody req) >>= \b -> if B.null b then throwIO (userError "the end") else go in go
        _ -> pure (answer (ContentStream Nothing [] (\write _ ->
          forever (write (B.replicate 30000 65)) `onException` atomically (modifyTVar' ended (+ 1)))))
  withH3 (\s -> s { settingsHandlerGrace = 100000000, settingsShutdownGrace = 100000000 }) application $ \_ connect _ -> do
    forM_ [0 .. 19 :: Int] $ \i -> do
      c <- connect
      forM_ [0 .. 29 :: Word64] $ \k -> do
        let sid = 4 * k
            pause = let d = (fromIntegral k * 37 + i * 101) `mod` 400 in when (d > 60) (threadDelay d)
        begin3 c sid (request "POST" (if k `mod` 3 == 0 then "/write" else "/read"))
        when (even k) $ more3 c sid [data3 "some"] False
        pause
        case k `mod` 6 of
          1 -> more3 c sid [] True
          2 -> says (quicOf c) (StreamReset (StreamId sid) (code RequestCancelled))
          3 -> says (quicOf c) (StreamReset (StreamId sid) (code RequestCancelled)) >> says (quicOf c) (StopSending (StreamId sid) (code RequestCancelled))
          _ -> pure ()  -- these wait for the connection's end
      threadDelay (i * 50)
      says (quicOf c) (Shutdown (code NoError) "")
    threadDelay 300000
    ok <- soon ((==) <$> readTVar begun <*> readTVar ended)
    n <- (,) <$> readTVarIO begun <*> readTVarIO ended
    pure (counterexample (show n) (ok .&&. fst n > 300))

h3MemoryTests :: TestTree
h3MemoryTests = dependentTestGroup "HTTP/3, by itself" AllFinish
  [ testProperty "content in frames of one octet: all of it, and little is held while it waits" (once oneOctetFrames)
  , testProperty "requests that are over leave nothing in their connection" (once longLived)
  , testProperty "connections that have ended leave nothing" (once (residency 1500))
  ]

liveBytes :: IO Int64
liveBytes = replicateM_ 3 performMajorGC >> fromIntegral . gcdetails_live_bytes . gc <$> getRTSStats

oneOctetFrames :: Property
oneOctetFrames = ioProperty $ do
  go <- newEmptyMVar
  let size = 1048576 :: Int
      application _ req = do
        takeMVar go
        let count n = readChunk (requestBody req) >>= \b -> if B.null b then pure n else count $! n + B.length b
        n <- count 0
        pure (answer (ContentBytes (BC.pack (show n))))
      sent = B.concat (replicate size (data3 "x"))
  (grown, r) <- B.length sent `seq` withH3 id application $ \_ connect _ -> do
    c <- connect
    begin3 c 0 (request "POST" "/")
    threadDelay 100000
    before <- liveBytes
    more3 c 0 [sent] True
    -- until the windows are full
    threadDelay 2000000
    held <- liveBytes
    putMVar go ()
    (,) (held - before) <$> result3 c 0
  pure $ counterexample (show (grown, res3Headers r, res3Body r)) $ res3Body r === BC.pack (show size) .&&. grown < 3000000

-- | The client's own memory is in this too. What a pinned block holds counts
-- whole, so a few octets kept of each packet would show as kilobytes.
longLived :: Property
longLived = ioProperty $ withH3 id (\_ _ -> pure hello) $ \_ connect errs -> do
  c <- connect
  let -- no list of them, which would be kept and counted
      some from to = if from > to then pure True else do
        request3 c (4 * from) (request "GET" "/") ""
        ok <- (== "hello") . res3Body <$> result3 c (4 * from)
        if ok then forget3 c (4 * from) >> some (from + 1) to else pure False
  a <- some 0 999
  before <- liveBytes
  b <- some 1000 5999
  after' <- liveBytes
  es <- readIORef errs
  let grown = after' - before
  pure (conjoin [property (a && b), map show es === [], counterexample (show grown ++ " octets") (grown < 5000 * 60)])

residency :: Int -> Property
residency n = withPlace $ \p0 -> do
  let p = p0 { pQuic = (pQuic p0) { quicEndpoint = (quicEndpoint (pQuic p0)) { esStandIns = 10 } } }
  serving p (http3 (pSettings p) H3.defaultConfig (timersDateNow (pTimers p)) (\_ _ -> pure hello)) $ \server -> do
    let alone port = do
          q <- clientAt (pClients p0) (pNet p0) (fromIntegral port)
          c <- over3 q
          forM_ [0, 4, 8] $ \sid -> request3 c sid (request "GET" "/") ""
          rs <- results3 c [0, 4, 8]
          says q (Shutdown (code NoError) "")
          -- the client stays until the close has gone, or the server would wait for its idle timeout
          _ <- timeout 20000000 (untilIO ((== 0) . countOwners <$> quicCounts server))
          cEnd q
          stop3 c
          writeIORef (csAll (pClients p0)) []
          atomically (modifyTVar' (nOut (pNet p0)) (M.delete (pathRemote (at (fromIntegral port)))))
          pure $! all ((== "hello") . res3Body) (M.elems rs)
        live = timeout 20000000 (untilIO ((== 0) . countOwners <$> quicCounts server)) >> liveBytes
    a <- mapM alone [10001 .. 10300 :: Int]
    before <- live
    b <- mapM alone [10301 .. 10300 + n]
    after' <- live
    let grown = after' - before
    pure (conjoin [property (and (a ++ b)), counterexample (show grown ++ " octets") (grown < fromIntegral n * 400)])

deadHandlers :: Property
deadHandlers = ioProperty $ do
  killed <- withApp (\s -> s { settingsHandlerGrace = 200000 }) $ \lg _ connect _ -> do
    c <- connect
    request3 c 0 (request "GET" "/stuck") ""
    takeMVar (logStuck lg)
    says (quicOf c) (Shutdown (code NoError) "")
    timeout 5000000 (readMVar (logKilled lg))
  pure (killed === Just ())

hello :: Response
hello = answer (ContentBytes "hello")

answer :: Content -> Response
answer = either (error . show) id . mkResponse OK emptyFields
