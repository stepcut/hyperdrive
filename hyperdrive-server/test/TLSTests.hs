{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
-- | TLS in the server (docs/tls-design.md, T10): a client from
-- hyperdrive-tls over a real socket.
module TLSTests (tlsTests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay, tryReadMVar)
import Control.Exception hiding (assert)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.IORef
import Data.Maybe (fromJust)
import GHC.Clock (getMonotonicTimeNSec)
import Hyperdrive.Semantics.Field (emptyFields)
import Hyperdrive.Semantics.Message
import Hyperdrive.Semantics.Status (mkStatus)
import Hyperdrive.Server
import Control.Concurrent.QSem (signalQSem, waitQSem)
import Hyperdrive.Server.HTTP2 (largeReceive)
import Hyperdrive.Server.TLS (TLSServer, handshakeSteps, maxBuffered, newTLSServer, openTLSSessions, tlsTransport)
import qualified Hyperdrive.TLS as TLS
import MemoryTransport
import Network.Socket
import qualified Network.Socket.ByteString as SB
import System.Timeout (timeout)
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, monadicIO, monitor, run)
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

tlsTests :: TestTree
tlsTests = testGroup "TLS (docs/tls-design.md)"
  [ testProperty "HTTP/1.1 over TLS; the context says secure" (once prop_http1)
  , testProperty "ALPN h2: HTTP/2 over TLS" (once prop_h2)
  , testProperty "h2 alone, HTTP/2 off: no protocol in common" (once prop_h2Off)
  , testProperty "the handshake timeout is total, from accept (T4)" (once prop_handshakeTimeout)
  , testProperty "plaintext HTTP to a TLS listener: closed, no response; a bad record: an alert" (once prop_plaintext)
  , testProperty "a key that is not the certificate's fails the start" (once prop_badConfig)
  , testProperty "a large response to a slow reader arrives whole" (once prop_large)
  , testProperty "TLS 1.3: a client with Nagle on is not held 40 ms after the handshake" (once prop_firstRequestNagle)
  , testProperty "a client's flights an octet at a time, or each after a pause: served (T10)" (once prop_slowClients)
  , testProperty "a burst of handshakes, one step at a time: all served, none refused (T5)" (once prop_burst)
  , testProperty "the server's paths: no ALPN, no h2c on http/1.1, alerts, close_notify, shutdown, the first plaintext's timer, TLS 1.2 (coverage audit T-3, T-4)" (once prop_serverPaths)
  , testProperty "handshake steps wait for the cap's semaphore (T5; coverage audit S-1)" (once prop_handshakeCap)
  , testProperty "every connection's TLS session freed at its end: served by HTTP/1.1 or HTTP/2, failed, left or timed out mid-handshake (L-5)" (once prop_sessionsFreed)
  , testProperty "trySend over a socket that takes little: only what left reported, nothing stranded" prop_trySend
  , testProperty "trySend encrypts 64 KiB at most a call, though the socket takes all (T1)" (once prop_trySendBound)
  , testProperty "a session's input bound takes HTTP/2's largest receive and a record (T1)" (once prop_inputBound)
  ]

tlsSettings :: Settings
tlsSettings = defaultSettings
  { settingsHost = Just "127.0.0.1", settingsPort = 0
  , settingsTimerResolution = 10000
  , settingsTLS = Just (defaultTLSSettings (FromFile "test/data/ec.pem") (FromFile "test/data/ec.key"))
  , settingsOnException = \_ -> pure () }

-- the body says whether the connection was secure
secureApp :: Application
secureApp ctx _ = either (throwIO . userError . show) pure
  (mkResponse (fromJust (mkStatus 200)) emptyFields (ContentBytes (C.pack ("secure=" ++ show (contextSecure ctx)))))

largeApp :: Application
largeApp _ _ = either (throwIO . userError . show) pure
  (mkResponse (fromJust (mkStatus 200)) emptyFields (ContentBytes (B.replicate 1048576 0x61)))

-- | A TLS client: connect, handshake over the socket.
withTLSClient :: PortNumber -> [ByteString] -> (Socket -> TLS.Session -> IO a) -> IO (Either TLS.TLSError a)
withTLSClient port = withTLSClientSending port SB.sendAll

-- | The same, each of the client's flights sent by the given action.
withTLSClientSending :: PortNumber -> (Socket -> ByteString -> IO ()) -> [ByteString] -> (Socket -> TLS.Session -> IO a) -> IO (Either TLS.TLSError a)
withTLSClientSending port sendFlight alpn act = do
  cfg <- TLS.newConfig (TLS.defaultConfigSettings TLS.Client) { TLS.csALPN = alpn }
           >>= either (fail . show) pure
  addr : _ <- getAddrInfo (Just defaultHints { addrSocketType = Stream }) (Just "127.0.0.1") (Just (show port))
  bracket (openSocket addr) close $ \s -> do
    connect s (addrAddress addr)
    sess <- TLS.newSession cfg (Just "localhost") 1048576
    let shake = do
          r <- TLS.handshake sess
          out <- TLS.takeOutput sess
          if B.null out then pure () else sendFlight s out
          case r of
            Left e -> pure (Left e)
            Right TLS.Done -> Right <$> act s sess
            Right TLS.WantInput -> do
              b <- SB.recv s 65536 `catch` \(_ :: IOException) -> pure ""
              if B.null b then pure (Left (TLS.TLSError "closed during the handshake"))
                else TLS.feed sess b >>= either (pure . Left) (const shake)
    shake

sendPlain :: Socket -> TLS.Session -> ByteString -> IO ()
sendPlain s sess b = do
  _ <- TLS.send sess b
  TLS.takeOutput sess >>= SB.sendAll s

-- | Plaintext until the server closes (or five seconds pass), reading
-- at the given pace.
recvPlainAll :: Int -> Socket -> TLS.Session -> IO ByteString
recvPlainAll pause s sess = fst <$> recvPlainEnd pause s sess

-- | The same, and whether it ended with the server's close_notify (not
-- just the socket's end).
recvPlainEnd :: Int -> Socket -> TLS.Session -> IO (ByteString, Bool)
recvPlainEnd pause s sess = fmap (maybe ("<timed out>", False) id) $ timeout 5000000 $ go []
  where
    go acc = TLS.receive sess 16384 >>= \r -> case r of
      TLS.Plain b -> go (b : acc)
      TLS.NeedInput -> do
        threadDelay pause
        b <- SB.recv s 65536 `catch` \(_ :: IOException) -> pure ""
        if B.null b then done acc False else TLS.feed sess b >> go acc
      TLS.PeerClosed -> done acc True
      _ -> done acc False
    done acc clean = pure (B.concat (reverse acc), clean)

request :: ByteString
request = "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"

prop_http1 :: Property
prop_http1 = ioProperty $ withServer tlsSettings secureApp $ \server -> do
  r <- withTLSClient (serverPort server) ["http/1.1"] $ \s sess -> do
    a <- TLS.agreed sess
    sendPlain s sess request
    (body, clean) <- recvPlainEnd 0 s sess
    pure (TLS.agreedALPN a, B.take 15 body, "secure=True" `B.isSuffixOf` body, clean)
  -- the server's close_notify before its socket's end (T6)
  pure (r === Right (Just "http/1.1", "HTTP/1.1 200 OK", True, True))

-- After a TLS 1.3 handshake the client's Finished is the last message and
-- the server sends nothing back; without transportAckNow the kernel
-- delays its ACK (about 40 ms), and a client with Nagle's algorithm on
-- holds its first request until then. The fastest of three: the delay,
-- when there, is never less than 40 ms, and load only adds to a time.
prop_firstRequestNagle :: Property
prop_firstRequestNagle = ioProperty $ withServer tlsSettings secureApp $ \server -> do
  times <- mapM (const (withTLSClient (serverPort server) ["http/1.1"] $ \s sess -> do
             setSocketOption s NoDelay 0
             a <- TLS.agreed sess
             (_, t) <- timed (sendPlain s sess request >> recvPlainEnd 0 s sess)
             pure (TLS.agreedVersion a, t))) [1 :: Int .. 3]
  pure $ counterexample (show times) $
    either (const False) (\ts -> all ((== TLS.TLS13) . fst) ts && minimum (map snd ts) < 0.02) (sequence times)

-- T10's robustness cases: every receive of the handshake a single octet,
-- and a client that stalls 300 ms before each flight (within the
-- handshake timeout, 10 s; the timeout itself is T4's test)
prop_slowClients :: Property
prop_slowClients = ioProperty $ withServer tlsSettings secureApp $ \server -> do
  let served sendFlight = withTLSClientSending (serverPort server) sendFlight ["http/1.1"] $ \s sess -> do
        sendPlain s sess request
        (body, _) <- recvPlainEnd 0 s sess
        pure ("secure=True" `B.isSuffixOf` body)
      octets s b = mapM_ (\i -> SB.sendAll s (B.take 1 (B.drop i b))) [0 .. B.length b - 1]
      paused s b = threadDelay 300000 >> SB.sendAll s b
  a <- served octets
  b <- served paused
  pure (counterexample (show (a, b)) (a == Right True && b == Right True))

-- A burst of handshakes against the cap on handshake steps at once (T5),
-- here one: the cap queues the steps, it refuses no one
prop_burst :: Property
prop_burst = ioProperty $ do
  let settings = tlsSettings { settingsTLS = fmap (\t -> t { tlsMaxHandshakeSteps = Just 1 }) (settingsTLS tlsSettings) }
  withServer settings secureApp $ \server -> do
    results <- newEmptyMVar
    let one = withTLSClient (serverPort server) ["http/1.1"] (\s sess -> do
                sendPlain s sess request
                (body, _) <- recvPlainEnd 0 s sess
                pure ("secure=True" `B.isSuffixOf` body))
              `catch` \(e :: SomeException) -> pure (Left (TLS.TLSError (show e)))
    mapM_ (\_ -> forkIO (one >>= putMVar results)) [1 :: Int .. 100]
    rs <- mapM (const (takeMVar results)) [1 :: Int .. 100]
    pure (counterexample (show (filter (/= Right True) rs)) (all (== Right True) rs))

prop_h2 :: Property
prop_h2 = ioProperty $ withServer tlsSettings secureApp $ \server -> do
  r <- withTLSClient (serverPort server) ["h2", "http/1.1"] $ \s sess -> do
    a <- TLS.agreed sess
    -- the client's preface and an empty SETTINGS
    sendPlain s sess ("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" <> B.pack [0, 0, 0, 4, 0, 0, 0, 0, 0])
    let first = TLS.receive sess 16384 >>= \x -> case x of
          TLS.Plain b -> pure b
          TLS.NeedInput -> SB.recv s 65536 >>= TLS.feed sess >> first
          _ -> pure ""
    b <- first
    -- the server's preface: a SETTINGS frame (type 4)
    pure (TLS.agreedALPN a, B.length b >= 9 && B.index b 3 == 4)
  pure (r === Right (Just "h2", True))

prop_h2Off :: Property
prop_h2Off = ioProperty $ withServer tlsSettings { settingsHTTP2 = Nothing } secureApp $ \server -> do
  r <- withTLSClient (serverPort server) ["h2"] $ \_ _ -> pure ()
  pure (counterexample (show r) (either (const True) (const False) r))

prop_handshakeTimeout :: Property
prop_handshakeTimeout = ioProperty $ do
  let settings = tlsSettings { settingsTimeouts = (settingsTimeouts tlsSettings) { timeoutHandshake = 300000 } }
  withServer settings secureApp $ \server -> do
    -- nothing at all
    (silent, quiet) <- timed $ withPlainClient (serverPort server) recvToClose
    -- a ClientHello trickled an octet every 20 ms: the deadline is total
    hello <- clientHello
    (trickle, slow) <- timed $ withPlainClient (serverPort server) $ \s -> do
      gone <- newIORef False
      let go b | B.null b = pure ()
               | otherwise = do
                   ok <- (SB.sendAll s (B.take 1 b) >> pure True) `catch` \(_ :: IOException) -> pure False
                   if ok then threadDelay 20000 >> go (B.drop 1 b) else writeIORef gone True
      go hello
      readIORef gone
    -- The deadline counts from the accept's own clock reading, so neither
    -- ends before 0.3 s; it fires at the next 10 ms tick. 0.55 s leaves
    -- room for a loaded machine, and still fails a deadline of twice the
    -- timeout.
    pure $ counterexample (show (silent, quiet, trickle, slow)) $
      property (quiet >= 0.3 && quiet < 0.55 && silent == "")
      .&&. property (trickle && slow >= 0.3 && slow < 0.55)

prop_plaintext :: Property
prop_plaintext = ioProperty $ withServer tlsSettings secureApp $ \server -> do
  out <- withPlainClient (serverPort server) $ \s -> SB.sendAll s request >> recvToClose s
  -- a handshake record that does not parse
  bad <- withPlainClient (serverPort server) $ \s ->
    SB.sendAll s (B.pack ([0x16, 0x03, 0x01, 0x00, 0x08] ++ replicate 8 0xEE)) >> recvToClose s
  -- never an HTTP response (AWS-LC recognizes a plaintext request and
  -- closes without an alert); for a bad handshake record, an alert
  pure $ counterexample (show (out, bad)) $
    not ("HTTP/" `B.isInfixOf` out) && B.length out < 64 && B.take 1 bad == "\x15"

prop_badConfig :: Property
prop_badConfig = ioProperty $ do
  r <- try (withServer tlsSettings { settingsTLS = Just (defaultTLSSettings (FromFile "test/data/ec.pem") (FromFile "test/data/other.key")) }
                       secureApp (\_ -> pure ()))
  pure (counterexample (show r) (either (\(_ :: IOException) -> True) (const False) r))

prop_large :: Property
prop_large = ioProperty $ withServer tlsSettings largeApp $ \server -> do
  r <- withTLSClient (serverPort server) ["http/1.1"] $ \s sess -> do
    sendPlain s sess request
    body <- recvPlainAll 2000 s sess
    let (_, rest) = B.breakSubstring "\r\n\r\n" body
    pure (B.length rest - 4)
  pure (r === Right 1048576)

prop_sessionsFreed :: Property
prop_sessionsFreed = ioProperty $ do
  server <- newTLSServer (defaultTLSSettings (FromFile "test/data/ec.pem") (FromFile "test/data/ec.key")) False
  withTimers 10000 $ \timers -> do
    served <- withOneConnection timers server $ \port ->
      withTLSClient port ["http/1.1"] $ \s sess -> do
        sendPlain s sess request
        B.take 15 . fst <$> recvPlainEnd 0 s sess
    -- a handshake record that does not parse
    failed <- withOneConnection timers server $ \port -> withPlainClient port $ \s ->
      SB.sendAll s (B.pack ([0x16, 0x03, 0x01, 0x00, 0x08] ++ replicate 8 0xEE)) >> recvToClose s
    -- a ClientHello, then the client goes
    gone <- withOneConnection timers server $ \port -> withPlainClient port $ \s -> do
      cfg <- TLS.newConfig (TLS.defaultConfigSettings TLS.Client) >>= either (fail . show) pure
      sess <- TLS.newSession cfg (Just "localhost") 65536
      _ <- TLS.handshake sess
      TLS.takeOutput sess >>= SB.sendAll s
    -- a ClientHello, then nothing past the handshake's deadline
    let shortHandshake = tlsSettings { settingsTimeouts = (settingsTimeouts tlsSettings) { timeoutHandshake = 200000 } }
    stalled <- withOneConnectionWith shortHandshake timers server $ \port -> withPlainClient port $ \s -> do
      cfg <- TLS.newConfig (TLS.defaultConfigSettings TLS.Client) >>= either (fail . show) pure
      sess <- TLS.newSession cfg (Just "localhost") 65536
      _ <- TLS.handshake sess
      TLS.takeOutput sess >>= SB.sendAll s
      _ <- recvToClose s
      TLS.freeSession sess
    open <- openTLSSessions server
    -- HTTP/2, whose TLS transport is closed by its driver and again at
    -- the connection's end (Fable review T3)
    h2server <- newTLSServer (defaultTLSSettings (FromFile "test/data/ec.pem") (FromFile "test/data/ec.key")) True
    h2 <- withOneConnection timers h2server $ \port ->
      withTLSClient port ["h2"] $ \s sess -> do
        sendPlain s sess ("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n" <> B.pack [0, 0, 0, 4, 0, 0, 0, 0, 0])
        a <- TLS.agreed sess
        pure (TLS.agreedALPN a)
    openH2 <- openTLSSessions h2server
    pure $ conjoin
      [ served === Right "HTTP/1.1 200 OK"
      , counterexample "the bad record answered with an alert" (B.take 1 failed === "\x15")
      , gone === ()
      , stalled === ()
      , counterexample "sessions not freed" (open === 0)
      , h2 === Right (Just "h2")
      , counterexample "the HTTP/2 session not freed" (openH2 === 0) ]

-- The server's side of T1, T2 and T10 that the shim's tests cannot see.
prop_serverPaths :: Property
prop_serverPaths = ioProperty $ do
  let get s sess = sendPlain s sess request >> B.take 15 . fst <$> recvPlainEnd 0 s sess
  base <- withServer tlsSettings secureApp $ \server -> do
    let port = serverPort server
    -- (a) a client that offers no ALPN: HTTP/1.1
    noAlpn <- withTLSClient port [] get
    -- (b) http/1.1 agreed, then HTTP/2's preface: never HTTP/2 (D2)
    preface <- withTLSClient port ["http/1.1"] $ \s sess -> do
      sendPlain s sess "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"
      fst <$> recvPlainEnd 0 s sess
    -- (c) a record that does not decrypt, after the handshake: the
    -- server's alert, which the client's session reports
    garbage <- withTLSClient port ["http/1.1"] $ \s sess -> do
      SB.sendAll s (B.pack ([0x17, 0x03, 0x03, 0x00, 0x20] ++ replicate 32 0xEE))
      back <- recvToClose s
      _ <- TLS.feed sess back
      r <- TLS.receive sess 16384
      pure (B.null back, isFailure r)
    -- (e) the client's close_notify after a request it lets keep the
    -- connection: the end of input, so the server closes at once
    notified <- withTLSClient port ["http/1.1"] $ \s sess -> do
      sendPlain s sess "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"
      _ <- TLS.closeNotify sess
      TLS.takeOutput sess >>= SB.sendAll s
      (body, _) <- recvPlainEnd 0 s sess
      pure (B.take 15 body)
    pure (noAlpn, preface, garbage, notified)
  -- (f) shutdown during a handshake ends it, long before its deadline
  shutdownMid <- withServer tlsSettings secureApp $ \server -> do
    hello <- clientHello
    timed $ withPlainClient (serverPort server) $ \s -> do
      SB.sendAll s (B.take 20 hello)
      threadDelay 100000
      _ <- forkIO (serverShutdown server)
      recvToClose s
  -- (g) after the handshake, the first plaintext within the idle
  -- timeout, not the handshake's
  let idleShort = tlsSettings { settingsTimeouts = (settingsTimeouts tlsSettings) { timeoutIdle = 200000, timeoutHandshake = 5000000 } }
  firstPlain <- withServer idleShort secureApp $ \server ->
    timed (withTLSClient (serverPort server) ["http/1.1"] $ \s sess -> recvPlainEnd 0 s sess)
  -- (b) again: the start of HTTP/2's preface, then nothing, is a slow
  -- HTTP/1.1 head (408 at the head timeout), not a preface awaited
  let headShort = tlsSettings { settingsTimeouts = (settingsTimeouts tlsSettings) { timeoutHead = 200000, timeoutIdle = 5000000 } }
  stalledPreface <- withServer headShort secureApp $ \server ->
    withTLSClient (serverPort server) ["http/1.1"] $ \s sess -> do
      sendPlain s sess "PRI * HTTP/2.0\r\n"
      B.take 12 . fst <$> recvPlainEnd 0 s sess
  -- (h) a ClientHello, then nothing: the server's flight, then at the
  -- deadline the close with no alert after it
  let shortHandshake = tlsSettings { settingsTimeouts = (settingsTimeouts tlsSettings) { timeoutHandshake = 300000 } }
  quietEnd <- withServer shortHandshake secureApp $ \server -> withPlainClient (serverPort server) $ \s -> do
    cfg <- TLS.newConfig (TLS.defaultConfigSettings TLS.Client) >>= either (fail . show) pure
    sess <- TLS.newSession cfg (Just "localhost") 65536
    _ <- TLS.handshake sess
    TLS.takeOutput sess >>= SB.sendAll s
    back <- recvToClose s
    _ <- TLS.feed sess back
    _ <- TLS.handshake sess
    r <- TLS.receive sess 16384
    pure (B.null back, isFailure r)
  -- T-4: the lowest version served, TLS 1.2, end to end
  tls12 <- withServer tlsSettings secureApp $ \server -> do
    cfg <- TLS.newConfig (TLS.defaultConfigSettings TLS.Client) { TLS.csALPN = ["http/1.1"], TLS.csVersions = (TLS.TLS12, TLS.TLS12) }
             >>= either (fail . show) pure
    withPlainClient (serverPort server) $ \s -> do
      sess <- TLS.newSession cfg (Just "localhost") 1048576
      let shake = do
            r <- TLS.handshake sess
            TLS.takeOutput sess >>= SB.sendAll s
            case r of
              Right TLS.WantInput -> SB.recv s 65536 >>= TLS.feed sess >> shake
              other -> pure other
      done <- shake
      v <- TLS.agreedVersion <$> TLS.agreed sess
      body <- get s sess
      pure (done, v, body)
  let (noAlpn, preface, garbage, notified) = base
  pure $ conjoin
    [ counterexample "(a) no ALPN" (noAlpn === Right "HTTP/1.1 200 OK")
    , counterexample "(b) no h2c over TLS: an HTTP/1.1 answer, not SETTINGS" (fmap (B.isPrefixOf "HTTP/1.1") preface === Right True)
    , counterexample "(b) a stalled preface is a slow HTTP/1.1 head" (stalledPreface === Right "HTTP/1.1 408")
    , counterexample "(c) an alert for a bad record" (garbage === Right (False, True))
    , counterexample "(e) close_notify is the end" (notified === Right "HTTP/1.1 200 OK")
    , counterexample "(f) shutdown mid-handshake" (snd shutdownMid < 1)
    , counterexample "(g) the first plaintext's timer is the idle timeout" (snd firstPlain < 1.5)
    , counterexample "(h) no alert at the handshake's deadline" (quietEnd === (False, False))
    , counterexample "T-4: TLS 1.2" (tls12 === (Right TLS.Done, TLS.TLS12, "HTTP/1.1 200 OK")) ]
  where
    isFailure r = case r of
      TLS.ReceiveFailed _ -> True
      _ -> False

-- With a cap of one step and the test holding it, a client's handshake
-- waits; let go, it is served. A cap of 0 is taken as 1.
prop_handshakeCap :: Property
prop_handshakeCap = ioProperty $ do
  let settings n = (defaultTLSSettings (FromFile "test/data/ec.pem") (FromFile "test/data/ec.key")) { tlsMaxHandshakeSteps = Just n }
      fetch port = withTLSClient port ["http/1.1"] $ \s sess -> do
        sendPlain s sess request
        B.take 15 . fst <$> recvPlainEnd 0 s sess
  one <- newTLSServer (settings 1) False
  zero <- newTLSServer (settings 0) False
  withTimers 10000 $ \timers -> do
    waitQSem (handshakeSteps one)
    (early, later) <- withOneConnection timers one $ \port -> do
      done <- newEmptyMVar
      _ <- forkIO (fetch port >>= putMVar done)
      threadDelay 300000
      early <- tryReadMVar done
      signalQSem (handshakeSteps one)
      later <- timeout 5000000 (takeMVar done)
      pure (early, later)
    fromZero <- timeout 5000000 (withOneConnection timers zero fetch)
    pure $ conjoin
      [ counterexample "served while the step was held" (fmap (const ()) early === Nothing)
      , later === Just (Right "HTTP/1.1 200 OK")
      , counterexample "a cap of 0" (fromZero === Just (Right "HTTP/1.1 200 OK")) ]

-- | One connection accepted on a port of its own and served with
-- 'serveConnectionTLS', the client given the port; done when both are.
withOneConnection :: Timers -> TLSServer -> (PortNumber -> IO a) -> IO a
withOneConnection = withOneConnectionWith tlsSettings

withOneConnectionWith :: Settings -> Timers -> TLSServer -> (PortNumber -> IO a) -> IO a
withOneConnectionWith settings timers server client = do
  addr : _ <- getAddrInfo (Just defaultHints { addrSocketType = Stream, addrFlags = [AI_PASSIVE] }) (Just "127.0.0.1") (Just "0")
  bracket (openSocket addr) close $ \l -> do
    bind l (addrAddress addr)
    listen l 1
    port <- socketPort l
    done <- newEmptyMVar
    _ <- forkIO $ (do
      (c, peer) <- accept l
      acceptedAt <- getMonotonicTimeNSec
      t <- socketTransport c
      local <- getSocketName c
      serveConnectionTLS settings timers server acceptedAt t (Context peer local False) secureApp)
      `finally` putMVar done ()
    r <- client port
    takeMVar done
    pure r

withPlainClient :: PortNumber -> (Socket -> IO a) -> IO a
withPlainClient port act = do
  addr : _ <- getAddrInfo (Just defaultHints { addrSocketType = Stream }) (Just "127.0.0.1") (Just (show port))
  bracket (openSocket addr) close $ \s -> connect s (addrAddress addr) >> act s

recvToClose :: Socket -> IO ByteString
recvToClose s = fmap (maybe "<timed out>" id) $ timeout 5000000 $ go []
  where
    go acc = do
      b <- SB.recv s 65536 `catch` \(_ :: IOException) -> pure ""
      if B.null b then pure (B.concat (reverse acc)) else go (b : acc)

timed :: IO a -> IO (a, Double)
timed act = do
  t0 <- getMonotonicTimeNSec
  a <- act
  t1 <- getMonotonicTimeNSec
  pure (a, fromIntegral (t1 - t0) / 1e9)

-- a client's first flight, from a session that is not used further
clientHello :: IO ByteString
clientHello = do
  cfg <- TLS.newConfig (TLS.defaultConfigSettings TLS.Client) >>= either (fail . show) pure
  sess <- TLS.newSession cfg (Just "localhost") 65536
  _ <- TLS.handshake sess
  TLS.takeOutput sess

-- | A server and a client session, the handshake done in memory.
sessionPair :: IO (TLS.Session, TLS.Session)
sessionPair = do
  certs <- B.readFile "test/data/ec.pem"
  key <- B.readFile "test/data/ec.key"
  sc <- TLS.newConfig (TLS.defaultConfigSettings TLS.Server) { TLS.csCertificate = Just (certs, key) }
          >>= either (fail . show) pure
  cc <- TLS.newConfig (TLS.defaultConfigSettings TLS.Client) >>= either (fail . show) pure
  s <- TLS.newSession sc Nothing 1048576
  c <- TLS.newSession cc (Just "localhost") 4194304
  let go :: Int -> IO ()
      go n = do
        rc <- TLS.handshake c
        TLS.takeOutput c >>= \o -> if B.null o then pure () else TLS.feed s o >>= either (fail . show) pure
        rs <- TLS.handshake s
        TLS.takeOutput s >>= \o -> if B.null o then pure () else TLS.feed c o >>= either (fail . show) pure
        case (rc, rs) of
          (Right TLS.Done, Right TLS.Done) -> pure ()
          _ | n > 20 -> fail ("the handshake does not finish: " ++ show (rc, rs))
            | otherwise -> go (n + 1)
  go 0
  pure (s, c)

-- HTTP/2's writes (V1, T1): the driver offers what it has not seen
-- reported, more joining at the end; the socket takes a random amount
-- each time. Only plaintext whose ciphertext the socket took is reported
-- (what the client can decrypt covers it), never more than was offered,
-- so the driver waits for writability while anything is held; once the
-- socket takes everything, all of it is reported and arrives once.
-- | One 'transportTrySend' encrypts at most 64 KiB of plaintext, so a
-- writer offering much is not held encrypting it all before the socket
-- is tried again (T1; coverage audit). The socket takes everything: each
-- call reports 64 KiB, the last the rest.
prop_trySendBound :: Property
prop_trySendBound = ioProperty $ do
  (s, _) <- sessionPair
  (t, pipe) <- memoryTransport
  tt <- tlsTransport s t
  clientTakes pipe maxBound
  let go offered acc
        | all B.null offered = pure (reverse acc)
        | length acc > 10 = pure (reverse acc)
        | otherwise = do
            n <- transportTrySend tt offered
            go (dropOctets n offered) (n : acc)
  ns <- go [B.replicate 100000 0x61, B.replicate 100000 0x62] []
  pure (ns === [65536, 65536, 65536, 3392])

-- | The session's input bound holds what a connection can have buffered
-- at once: part of a record, and then HTTP/2's largest receive (HTTP/1.1
-- receives 16 KiB). A record at its largest is AWS-LC's
-- SSL3_RT_MAX_PACKET_SIZE: 16,384 octets of plaintext, 320 of overhead
-- and a 5-octet header. Under it, an upload over HTTP/2 is cut off when
-- a 64 KiB receive comes while part of a record is held, which an
-- end-to-end test cannot make happen at will (T1; coverage audit).
prop_inputBound :: Property
prop_inputBound = counterexample (show (maxBuffered, largeReceive)) $
  maxBuffered >= largeReceive + 16709

prop_trySend :: Property
prop_trySend =
  forAll (listOf1 piece) $ \pieces ->
  forAll (listOf (frequency [(2, pure 0), (3, choose (1, 100)), (3, choose (101, 40000))])) $ \takes ->
  monadicIO $ do
    (s, c) <- run sessionPair
    (t, pipe) <- run memoryTransport
    tt <- run (tlsTransport s t)
    fed <- run (newIORef 0)
    plain <- run (newIORef B.empty)
    let -- the client decrypts all the socket took so far
        decrypt = do
          out <- clientReceived pipe
          n <- readIORef fed
          _ <- TLS.feed c (B.drop n out)
          writeIORef fed (B.length out)
          let go = TLS.receive c 16384 >>= \r -> case r of
                TLS.Plain b -> modifyIORef' plain (<> b) >> go
                _ -> pure ()
          go
          readIORef plain
        whole = B.concat pieces
        -- offered: not yet reported; later: pieces not yet offered
        rounds reported offered later [] = pure (Right (reported, offered ++ later))
        rounds reported offered later (k : ks) = do
          let (now, after) = splitAt 1 later
              offer = offered ++ now
          clientTakes pipe k
          n <- transportTrySend tt offer
          got <- decrypt
          let total = sum (map B.length offer)
          if n > total || B.length got < reported + n || not (got `B.isPrefixOf` whole)
            then pure (Left (reported, n, total, B.length got))
            else rounds (reported + n) (dropOctets n offer) after ks
        -- then the socket takes everything: each call makes progress
        finish :: Int -> Int -> [ByteString] -> IO (Maybe Int)
        finish i reported offered
          | all B.null offered = pure (Just reported)
          | i > 1000 = pure Nothing
          | otherwise = do
              clientTakes pipe maxBound
              n <- transportTrySend tt offered
              finish (i + 1) (reported + n) (dropOctets n offered)
    r <- run (rounds 0 [] pieces takes)
    case r of
      Left bad -> monitor (counterexample ("a round: " ++ show bad)) >> assert False
      Right (reported, left) -> do
        done <- run (finish 0 reported left)
        got <- run decrypt
        monitor (counterexample (show (done, B.length got, B.length whole)))
        assert (done == Just (B.length whole) && got == whole)
  where
    piece = do
      n <- frequency [(5, choose (0, 20)), (3, choose (21, 3000)), (1, choose (16000, 40000))]
      B.pack <$> vectorOf n (choose (0, 255))

-- the pieces after the first n octets
dropOctets :: Int -> [ByteString] -> [ByteString]
dropOctets _ [] = []
dropOctets n (b : bs)
  | n <= 0 = b : bs
  | B.length b <= n = dropOctets (n - B.length b) bs
  | otherwise = B.drop n b : bs
