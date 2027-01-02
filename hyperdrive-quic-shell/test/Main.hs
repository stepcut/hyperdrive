module Main (main) where

import ClosingShellTests (closingShellTests)
import EndpointShellTests (endpointShellTests)
import HandshakeTests (handshakeTests)
import HostileTests (hostileTests)
import IdsShellTests (idsShellTests)
import InterfaceTests (interfaceTests)
import KeyUpdateShellTests (keyUpdateShellTests)
import LogShellTests (logShellTests)
import LossCaseTests (lossCaseTests)
import LossyLinkTests (lossyLinkTests)
import MigrationShellTests (migrationShellTests)
import PathMtuShellTests (pathMtuShellTests)
import RecoveryShellTests (recoveryShellTests)
import ShellTests (shellTests)
import StreamShellTests (streamShellTests)
import Test.Tasty

main :: IO ()
main = do
  rfc9001 <- readFile "test/data/rfc9001.txt"
  defaultMain (testGroup "hyperdrive-quic-shell" [shellTests rfc9001, handshakeTests, closingShellTests, keyUpdateShellTests, streamShellTests, recoveryShellTests, lossyLinkTests, lossCaseTests, pathMtuShellTests, idsShellTests, endpointShellTests, migrationShellTests, hostileTests, logShellTests, interfaceTests])
