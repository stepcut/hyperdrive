{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The hyperdrive HTTP server: listen, accept, and serve each
-- connection in its own thread (docs/server-design.md).
module Hyperdrive.Server
  ( -- * Running a server
    runServer
  , withServer
  , Server(..)
    -- * Applications and settings
  , Application
  , Context(..)
  , Settings(..)
  , Timeouts(..)
  , HTTP3Settings(..)
  , AltSvc(..)
  , defaultSettings
  , defaultTimeouts
  , defaultHTTP3Settings
  , ConnectionClosed(..)
  , ServerError(..)
    -- * Lower level
  , startServer
  , serveConnection
  , serveConnectionTLS
  , TLSSettings(..)
  , CertificateSource(..)
  , defaultTLSSettings
  , Timers
  , withTimers
  , beginShutdown
  , Transport(..)
  , socketTransport
  ) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (forever, void, when)
import Data.IORef
import qualified Data.Map.Strict as Map
import Foreign.C.Error (Errno(..), eADDRINUSE, eMFILE, eNFILE)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Exception (IOException(..))
import Hyperdrive.Server.Beside
import Hyperdrive.Server.Connection
import Hyperdrive.Server.QUIC (QuicSettings, openQuic)
import Hyperdrive.Server.Settings
import Hyperdrive.Server.UDP (UdpSocket)
import Hyperdrive.Server.Timer
import Hyperdrive.Server.TimerQueue (expiry, sleep)
import Hyperdrive.Server.TLS
import Hyperdrive.Server.Transport
import Network.Socket

-- | A running server.
data Server = Server
  { serverPort     :: PortNumber
    -- ^ the port it listens on (useful with 'settingsPort' 0), by TCP, and
    -- by UDP if it serves HTTP/3
  , serverShutdown :: IO ()
    -- ^ stop: no new connections; idle ones close at once, busy ones
    -- after their current exchange; after 'settingsShutdownGrace',
    -- the rest are killed. Returns when done; calling it again waits for
    -- the same.
  }

-- | Serve until the thread is interrupted (Ctrl-C, or an exception from
-- another thread), then shut down.
runServer :: Settings -> Application -> IO ()
runServer settings app = withServer settings app (\_ -> forever (threadDelay maxBound))

-- | Start a server, run the action, and shut the server down when the
-- action returns or throws.
withServer :: Settings -> Application -> (Server -> IO a) -> IO a
withServer settings app act =
  withTimers (settingsTimerResolution settings) $ \timers ->
    bracket (startServer openQuic settings timers app) serverShutdown act

-- | What opens the UDP socket is given, for the tests: 'openQuic'.
startServer :: (Settings -> QuicSettings -> IO UdpSocket) -> Settings -> Timers -> Application -> IO Server
startServer openUDP settings timers app0 = mask_ $ do
  -- TLS loaded and checked first, so that a wrong key fails the start
  credentials <- traverse loadCredentials (settingsTLS settings)
  tls <- traverse (`newTLSServerWith` maybe False (const True) (settingsHTTP2 settings)) credentials
  advert <- newAdvert
  let hints = defaultHints { addrFlags = [AI_PASSIVE], addrSocketType = Stream }
      listening = do
        addr : _ <- getAddrInfo (Just hints) (settingsHost settings) (Just (show (settingsPort settings)))
        bracketOnError (openSocket addr) close $ \s -> do
          setSocketOption s ReuseAddr 1
          bind s (addrAddress addr)
          listen s 1024
          pure s
      -- HTTP/3 on the same port number. With any port asked for, TCP has
      -- its number first, and if that is taken for UDP both try another
      taken e = settingsPort settings == 0 && ioe_errno e == Just ((\(Errno n) -> n) eADDRINUSE)
      begin = bracketOnError listening close $ \listener -> do
        port <- socketPort listener
        beside <- case (credentials, settingsHTTP3 settings) of
          (Just c, Just h3) -> Just <$> startBeside openUDP settings { settingsPort = port } h3 c advert app0
          _ -> pure Nothing
        pure (listener, port, beside)
      -- what the TCP connections are served with
      app = case (credentials, settingsHTTP3 settings >>= http3AltSvc) of
        (Just _, Just _) -> advertising advert app0
        _ -> app0
  (listener, port, beside) <- again 10 taken begin
  let abandon = close listener >> mapM_ (\b -> besideAsk b >> besideHurry b >> besideWait b) beside
  (`onException` abandon) $ do
    live <- newTVarIO (0 :: Int)
    threads <- newTVarIO (Map.empty :: Map.Map ThreadId ())
    capabilities <- getNumCapabilities
    accepted <- newIORef (0 :: Int)
    let serve acceptedAt s peer = do
          local <- getSocketName s
          transport <- socketTransport s
          -- serveConnectionTLS makes the context secure
          case tls of
            Just server -> serveConnectionTLS settings timers server acceptedAt transport (Context peer local False) app
            Nothing -> serveConnection settings timers transport (Context peer local False) app
        fork :: Int -> ((forall a. IO a -> IO a) -> IO ()) -> IO ThreadId
        fork n
          | settingsPinConnections settings = forkOnWithUnmask (n `rem` capabilities)
          | otherwise = forkIOWithUnmask
        acceptLoop = forever $ do
          -- wait below the connection limit, if there is one
          case settingsMaxConnections settings of
            Just n -> atomically (readTVar live >>= check . (< n))
            Nothing -> pure ()
          r <- try (accept listener)
          case r of
            Left (e :: IOException)
              | ioe_errno e `elem` map (Just . (\(Errno c) -> c)) [eMFILE, eNFILE] -> sleep (timersQueue timers) 10000
              | otherwise -> sleep (timersQueue timers) 1000
            Right (s, peer) -> do
              -- the handshake timeout counts from here (T4)
              acceptedAt <- getMonotonicTimeNSec
              setSocketOption s NoDelay 1 `catch` \(_ :: IOException) -> pure ()
              mask_ $ do
                atomically (modifyTVar' live (+ 1))
                n <- readIORef accepted
                writeIORef accepted (n + 1)
                void $ fork n $ \unmask -> do
                  me <- myThreadId
                  atomically (modifyTVar' threads (Map.insert me ()))
                  unmask (serve acceptedAt s peer) `catch` (\(_ :: SomeException) -> pure ()) `finally`
                    atomically (modifyTVar' threads (Map.delete me) >> modifyTVar' live (subtract 1))
    acceptor <- forkIOWithUnmask (\unmask -> unmask acceptLoop `catch` \(_ :: SomeException) -> pure ())
    begun <- newIORef False
    done <- newTVarIO False
    let -- both are told at once, so that one grace is enough for both
        stop = mask_ $ do
          already <- atomicModifyIORef' begun (\b -> (True, b))
          if already then atomically (readTVar done >>= check) else
            (((mapM_ besideAsk beside >> stopTCP) `onException` mapM_ besideHurry beside) `finally` mapM_ besideWait beside)
              `finally` atomically (writeTVar done True)
        -- interrupted, it goes on at once to the forced part, which cannot be
        stopTCP = do
          uninterruptibleMask_ (killThread acceptor `finally` close listener)
          graceful `onException` uninterruptibleMask_ (giveUp >> forced)
          forced
        giveUp = endShutdownGrace timers
        graceful = do
            -- graceful: idle connections close now, busy ones after their exchange
            beginShutdown timers
            grace <- expiry (timersQueue timers) (settingsShutdownGrace settings)
            atomically $ (readTVar live >>= check . (== 0)) `orElse` (readTVar grace >>= check)
            -- the grace period's end: HTTP/2 connections reset their
            -- streams left and send their GOAWAY (D10, V5), briefly
            busy <- (> 0) <$> readTVarIO live
            when busy $ do
              giveUp
              brief <- expiry (timersQueue timers) 1000000
              atomically $ (readTVar live >>= check . (== 0)) `orElse` (readTVar brief >>= check)
        -- kill what is left, without waiting on any one thread
        forced = do
            remaining <- Map.keys <$> readTVarIO threads
            mapM_ (\t -> forkIO (killThread t)) remaining
            when (not (null remaining)) $ do
              patience <- expiry (timersQueue timers) 1000000
              atomically $ (readTVar live >>= check . (== 0)) `orElse` (readTVar patience >>= check)
    pure (Server port stop)
