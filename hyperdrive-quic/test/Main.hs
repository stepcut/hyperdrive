module Main (main) where

import ClosingTests (closingTests)
import CongestionTests (congestionTests)
import ConnectionIdsTests (connectionIdsTests)
import ConnectionTests (connectionTests)
import EndpointTests (endpointTests)
import FrameTests (frameTests)
import HostileTests (hostileTests)
import KeysTests (keysTests)
import KeyUpdateTests (keyUpdateTests)
import MigrationTests (migrationTests)
import PacketTests (packetTests)
import PathMtuTests (pathMtuTests)
import PathTests (pathTests)
import QlogTests (qlogTests)
import RecoveryTests (recoveryTests)
import SendTests (sendTests)
import SpaceTests (spaceTests)
import StreamTests (streamTests)
import Test.Tasty
import TransportParametersTests (transportParametersTests)
import VarintTests (varintTests)

main :: IO ()
main = do
  rfc9000 <- readFile "test/data/rfc9000.txt"
  rfc9001 <- readFile "test/data/rfc9001.txt"
  defaultMain $ testGroup "hyperdrive-quic" [ varintTests rfc9000, packetTests rfc9000 rfc9001, frameTests rfc9000, transportParametersTests rfc9000, spaceTests, streamTests, keysTests, connectionTests, connectionIdsTests, endpointTests, closingTests, keyUpdateTests, sendTests, recoveryTests, congestionTests, pathMtuTests, pathTests, migrationTests, hostileTests, qlogTests ]
