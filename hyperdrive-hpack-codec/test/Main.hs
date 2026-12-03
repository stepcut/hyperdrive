module Main (main) where

import HuffmanTests (huffmanTests)
import IntegerTests (integerTests)
import RFC7541 (huffmanTable, rfc7541)
import Test.Tasty

main :: IO ()
main = do
  text <- rfc7541
  defaultMain $ testGroup "hyperdrive-hpack-codec"
    [ integerTests, huffmanTests (huffmanTable text) ]
