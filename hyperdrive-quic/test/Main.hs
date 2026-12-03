module Main (main) where

import PacketTests (packetTests)
import Test.Tasty
import VarintTests (varintTests)

main :: IO ()
main = do
  rfc9000 <- readFile "test/data/rfc9000.txt"
  rfc9001 <- readFile "test/data/rfc9001.txt"
  defaultMain $ testGroup "hyperdrive-quic" [ varintTests rfc9000, packetTests rfc9000 rfc9001 ]
