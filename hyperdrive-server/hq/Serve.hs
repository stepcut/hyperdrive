{-# LANGUAGE LambdaCase #-}
-- | A server of a directory over HTTP/0.9 and QUIC, for the script that
-- sets other people's clients on it (scripts/interop-clients) and for the
-- interop runner's image (nix/interop-image.nix).
--
-- > hyperdrive-hq PORT CERTIFICATE KEY DIRECTORY [retry] [patient] [any-port]
--
-- * @retry@: each client is sent a Retry first;
-- * @patient@: for a link that loses a third of the packets, a handshake may
--   take 180 s, and its client be silent for as long, as the waits between
--   its probes double; and no path MTU probes are sent;
-- * @any-port@: clients may come from ports below 1024 too, as the runner's
--   NAT has them.
--
-- It says "ready PORT", then a line for each request as it begins and as it
-- ends, with the client's address; and when its standard input ends, or at a
-- SIGTERM, it stops and says what it counted. After a SIGTERM it ends with
-- status 143, not 0: when a client has failed, the runner looks no further,
-- unless the server ended with 0.
--
-- As the interop runner has it, connections are logged in qlog to the
-- directory QLOGDIR, and their secrets to the file SSLKEYLOGFILE, if these
-- are set and not empty.
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Exception (finally)
import Control.Monad
import qualified Data.ByteString.Char8 as BC
import HTTP09
import Hyperdrive.QUIC.Connection.Types (ConnSettings(..))
import Hyperdrive.QUIC.Endpoint (AdmissionSettings(..), EndpointSettings(..), PortVerdict(..))
import Hyperdrive.QUIC.Time (milliseconds)
import Hyperdrive.QUIC.TransportParameters (TransportParameters(..))
import Hyperdrive.Server.QUIC
import Hyperdrive.Server.QUIC.Protocol
import Hyperdrive.Server.Settings
import Hyperdrive.Server.TLS
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode(..), die, exitWith)
import System.IO
import System.Posix.Signals (Handler(..), installHandler, sigTERM)

main :: IO ()
main = getArgs >>= \case
  port : cert : key : root : more | all (`elem` ["retry", "patient", "any-port"]) more -> serve (read port) cert key root more
  _ -> die "hyperdrive-hq PORT CERTIFICATE KEY DIRECTORY [retry] [patient] [any-port]"

serve :: Int -> FilePath -> FilePath -> FilePath -> [String] -> IO ()
serve port cert key root options = do
  hSetBuffering stdout LineBuffering
  -- how it is to end. As a container's first process it would not be ended
  -- by a SIGTERM that it does not handle
  over <- newEmptyMVar
  void (installHandler sigTERM (Catch (void (tryPutMVar over (ExitFailure 143)))) Nothing)
  void (forkIO (getContents' >> void (tryPutMVar over ExitSuccess)))
  lock <- newMVar ()
  logs <- filled "QLOGDIR"
  secrets <- filled "SSLKEYLOGFILE"
  -- the grace is under the second that the runner gives a server to end
  let line = withMVar lock . const . putStrLn
      settings = defaultSettings
        { settingsPort = fromIntegral port, settingsShutdownGrace = 300000, settingsHandlerGrace = 1000000
        , settingsTLS = Just (defaultTLSSettings (FromFile cert) (FromFile key))
        , settingsOnException = \e -> line ("exception " ++ show e) }
      quic = defaultQuicSettings
        { quicEndpoint = endpoint
            { esAdmission = (esAdmission endpoint) { alwaysRetry = "retry" `elem` options }
            , esPortRule = if "any-port" `elem` options then const PortAllow else esPortRule endpoint }
        , quicConnection = if "patient" `elem` options
            then connection { csHandshakeTimeout = Just (milliseconds 180000), csMtuProbeAfter = maxBound
                            , csParameters = (csParameters connection) { tpMaxIdleTimeout = 180000 } }
            else connection
        , quicSay = \s -> line ("socket " ++ s)
        , quicQlog = defaultQlogSettings <$> logs, quicKeyLog = secrets }
      endpoint = quicEndpoint defaultQuicSettings
      connection = quicConnection defaultQuicSettings
      -- the site is the same for every connection, but these lines are not
      protocol = Protocol
        { protocolALPN = protocolALPN plain, protocolBug = protocolBug plain, protocolStopped = protocolStopped plain
        , protocolStart = \conn -> protocolStart (hq (noted line conn (directory root))) conn }
      plain = hq (directory root)
  status <- withQuic settings quic protocol $ \server -> do
    line ("ready " ++ show (quicPort server))
    status <- readMVar over
    quicShutdown server
    quicCounts server >>= line . ("counts " ++) . show
    pure status
  exitWith status
  where filled name = mfilter (not . null) <$> lookupEnv name

noted :: (String -> IO ()) -> Connection -> Site -> Site
noted line conn site path = do
  said "begin"
  fmap (\give put -> give put `finally` said "end") <$> site path
  where said what = peer conn >>= \p -> line (what ++ " " ++ BC.unpack path ++ " " ++ show p)
