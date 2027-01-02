{-# LANGUAGE LambdaCase #-}
-- | A server of a directory over HTTP/0.9 and QUIC, for the script that
-- sets other people's clients on it (scripts/interop-clients).
--
-- > hyperdrive-hq PORT CERTIFICATE KEY DIRECTORY [retry]
--
-- It says "ready PORT", then a line for each request as it begins and as it
-- ends, with the client's address; and when its standard input ends, it stops
-- and says what it counted.
--
-- As the interop runner has it, connections are logged in qlog to the
-- directory QLOGDIR, and their secrets to the file SSLKEYLOGFILE, if these
-- are set and not empty.
module Main (main) where

import Control.Concurrent.MVar
import Control.Exception (finally)
import Control.Monad
import qualified Data.ByteString.Char8 as BC
import HTTP09
import Hyperdrive.QUIC.Endpoint (AdmissionSettings(..), EndpointSettings(..))
import Hyperdrive.Server.QUIC
import Hyperdrive.Server.QUIC.Protocol
import Hyperdrive.Server.Settings
import Hyperdrive.Server.TLS
import System.Environment (getArgs, lookupEnv)
import System.Exit (die)
import System.IO

main :: IO ()
main = getArgs >>= \case
  port : cert : key : root : more | all (== "retry") more -> serve (read port) cert key root (not (null more))
  _ -> die "hyperdrive-hq PORT CERTIFICATE KEY DIRECTORY [retry]"

serve :: Int -> FilePath -> FilePath -> FilePath -> Bool -> IO ()
serve port cert key root retries = do
  hSetBuffering stdout LineBuffering
  lock <- newMVar ()
  logs <- filled "QLOGDIR"
  secrets <- filled "SSLKEYLOGFILE"
  let line = withMVar lock . const . putStrLn
      settings = defaultSettings
        { settingsPort = fromIntegral port, settingsShutdownGrace = 1000000, settingsHandlerGrace = 1000000
        , settingsTLS = Just (defaultTLSSettings (FromFile cert) (FromFile key))
        , settingsOnException = \e -> line ("exception " ++ show e) }
      quic = defaultQuicSettings
        { quicEndpoint = endpoint { esAdmission = (esAdmission endpoint) { alwaysRetry = retries } }
        , quicSay = \s -> line ("socket " ++ s)
        , quicQlog = defaultQlogSettings <$> logs, quicKeyLog = secrets }
      endpoint = quicEndpoint defaultQuicSettings
      -- the site is the same for every connection, but these lines are not
      protocol = Protocol
        { protocolALPN = protocolALPN plain, protocolBug = protocolBug plain, protocolStopped = protocolStopped plain
        , protocolStart = \conn -> protocolStart (hq (noted line conn (directory root))) conn }
      plain = hq (directory root)
  withQuic settings quic protocol $ \server -> do
    line ("ready " ++ show (quicPort server))
    void getContents'
    quicShutdown server
    quicCounts server >>= line . ("counts " ++) . show
  where filled name = mfilter (not . null) <$> lookupEnv name

noted :: (String -> IO ()) -> Connection -> Site -> Site
noted line conn site path = do
  said "begin"
  fmap (\give put -> give put `finally` said "end") <$> site path
  where said what = peer conn >>= \p -> line (what ++ " " ++ BC.unpack path ++ " " ++ show p)
