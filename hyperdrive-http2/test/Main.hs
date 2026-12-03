module Main (main) where

import ConnectionTests (connectionTests)
import CorpusTests (corpusTests)
import DecodeTests (decodeTests)
import EncodeTests (encodeTests)
import FrameTests (frameTests)
import StateTests (stateTests)
import StreamTests (endingTests, priorityTests, responseTests, streamTests)
import RFC7541 (rfc7541)
import Test.Tasty

main :: IO ()
main = do
  text <- rfc7541
  corpus <- corpusTests
  defaultMain $ localOption (mkTimeout (120 * 1000000)) $ testGroup "hyperdrive-http2"
    [ decodeTests text, encodeTests, corpus, frameTests, connectionTests, streamTests, responseTests, endingTests, stateTests, priorityTests ]
