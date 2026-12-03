module Main (main) where

import Test.Tasty
import VarintTests (varintTests)

main :: IO ()
main = do
  rfc9000 <- readFile "test/data/rfc9000.txt"
  defaultMain $ testGroup "hyperdrive-quic" [ varintTests rfc9000 ]
