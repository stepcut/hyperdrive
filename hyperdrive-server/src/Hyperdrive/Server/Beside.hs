{-# LANGUAGE OverloadedStrings, PatternSynonyms #-}
-- | HTTP/3 beside a server's TLS listener (docs/quic-design.md, step 7, "The
-- server"): QUIC in a thread of its own, and the @Alt-Svc@ field that tells
-- the listener's clients of it.
--
-- The thread is there for QUIC's failure, which interrupts the thread that
-- runs 'withQuicBeside': here that is not the user's. The server then goes
-- on without HTTP/3.
module Hyperdrive.Server.Beside
  ( Beside(..)
  , startBeside
  , again
  , Advert
  , newAdvert
  , advertising
  ) where

import Control.Concurrent (forkIOWithUnmask)
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (unless, void, when)
import qualified Data.ByteString.Char8 as C
import Data.IORef
import Data.Maybe (fromJust, fromMaybe)
import Hyperdrive.HTTP3.Connection (configMaxRequestStreams)
import Hyperdrive.QUIC.Connection.Types (ConnSettings(..))
import Hyperdrive.QUIC.TransportParameters (TransportParameters(..))
import Hyperdrive.Semantics.Field
import Hyperdrive.Semantics.Message
import Hyperdrive.Semantics.Status (pattern MisdirectedRequest)
import Hyperdrive.Server.HTTP3 (http3)
import Hyperdrive.Server.QUIC
import Hyperdrive.Server.QUIC.Clock (systemClock)
import Hyperdrive.Server.Settings
import Hyperdrive.Server.TLS (Credentials)
import Hyperdrive.Server.UDP (UdpSocket)
import Hyperdrive.Server.Timer (timersDateNow, timersQueue, withTimers)
import Network.Socket (PortNumber)

data Beside = Beside
  { besideAsk   :: IO ()  -- ^ tell it to stop; it returns at once
  , besideHurry :: IO ()  -- ^ and not to wait for the grace
  , besideWait  :: IO ()
    -- ^ until it has: all that QUIC had is then closed. If this is
    -- interrupted, QUIC is made to hurry, and waited for all the same
  }

-- | Start QUIC on the port of the settings. It returns when QUIC listens,
-- and throws what kept it from that.
-- The socket is opened as it is given (for the tests), by 'openQuic'.
startBeside :: (Settings -> QuicSettings -> IO UdpSocket) -> Settings -> HTTP3Settings -> Credentials -> Advert -> Application -> IO Beside
startBeside open settings h3 credentials advert app = mask_ $ do
  started <- newTVarIO Nothing
  asked <- newTVarIO False
  hurried <- newTVarIO False
  over <- newTVarIO False
  let run = withTimers (settingsTimerResolution settings) $ \timers ->
        withQuicBeside credentials settings quic (http3 settings (http3Core h3) (timersDateNow timers) app) timers
            (systemClock (timersQueue timers)) (open settings quic) $ \server ->
          (do mapM_ (advertise advert (quicPort server)) (http3AltSvc h3)
              atomically (writeTVar started (Just (Right server)))
              -- a failure interrupts this, but not at once
              failing <- atomically ((True <$ (quicFailed server >>= check)) `orElse` (False <$ (readTVar asked >>= check))) <* withdraw advert
              atomically (readTVar asked >>= check)
              hurrying <- readTVarIO hurried
              when (hurrying && not failing) $ quicHurry server) `finally` withdraw advert
      -- once it has started, a failure of the server's own was told to
      -- settingsOnException, and nothing else was
      failed e = readTVarIO started >>= \s -> case s of
        Nothing -> atomically (writeTVar started (Just (Left e)))
        Just (Right server) -> do
          told <- atomically (quicFailed server)
          unless told $ settingsOnException settings e
        Just (Left _) -> pure ()
      ask = atomically (writeTVar asked True)
      hurry = atomically (writeTVar hurried True) >> readTVarIO started >>= mapM_ (either (const (pure ())) quicHurry)
      ended = atomically (readTVar over >>= check)
      wait = ended `onException` (hurry >> uninterruptibleMask_ ended)
  void $ forkIOWithUnmask $ \unmask ->
    (try (unmask run) >>= either (failed :: SomeException -> IO ()) pure) `finally` atomically (writeTVar over True)
  r <- atomically (readTVar started >>= maybe retry pure) `onException` (hurry >> ask >> uninterruptibleMask_ ended)
  case r of
    Left e -> uninterruptibleMask_ ended >> throwIO e
    Right _ -> pure (Beside ask hurry wait)
  where
    quic = (http3Quic h3) { quicConnection = connection { csParameters = (csParameters connection)
      -- one value for both, as the core judges by it what QUIC allowed
      { tpInitialMaxStreamsBidi = configMaxRequestStreams (http3Core h3) } } }
    connection = quicConnection (http3Quic h3)

-- | Do it, this many times at most while it fails in such a way.
again :: Exception e => Int -> (e -> Bool) -> IO a -> IO a
again tries such act = act `catch` \e -> if tries > 1 && such e then again (tries - 1) such act else throwIO e

------------------------------------------------------------------------------
-- Alt-Svc
------------------------------------------------------------------------------

-- | The value of the @Alt-Svc@ field, while there is something to tell.
newtype Advert = Advert (IORef (Maybe FieldValue))

newAdvert :: IO Advert
newAdvert = Advert <$> newIORef Nothing

advertise :: Advert -> PortNumber -> AltSvc -> IO ()
advertise (Advert ref) bound alt = atomicWriteIORef ref $! either (const Nothing) Just (mkFieldValue value)
  where
    value = "h3=\":" <> C.pack (show (fromMaybe bound (altSvcPort alt))) <> "\"; ma=" <> C.pack (show (max 0 (altSvcMaxAge alt)))

-- | Nothing is told from here on. (To tell clients to forget it, with
-- @clear@, would make them forget other servers of the same name.)
withdraw :: Advert -> IO ()
withdraw (Advert ref) = atomicWriteIORef ref Nothing

-- | An application whose responses have the field, unless they have one of
-- their own. Not a 421, where clients have to ignore it.
advertising :: Advert -> Application -> Application
advertising (Advert ref) app context req = do
  resp <- app context req
  advert <- readIORef ref
  pure $ case advert of
    Just v | responseStatus resp /= MisdirectedRequest, null (lookupAll hAltSvc (responseHeaders resp)) ->
      either (const resp) id (mkResponse (responseStatus resp) (appendField hAltSvc v (responseHeaders resp)) (responseContent resp))
    _ -> resp

hAltSvc :: FieldName
hAltSvc = fromJust (mkFieldName "alt-svc")
