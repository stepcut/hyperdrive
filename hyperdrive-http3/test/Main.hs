module Main (main) where

import ConnectionTests (connectionTests)
import CorpusTests (corpusTests)
import FrameTests (frameTests)
import QpackTests (qpackTests)
import RFC9204 (rfc9204)
import RequestTests (requestTests)
import Test.Tasty

main :: IO ()
main = do
  text <- rfc9204
  corpus <- corpusTests
  defaultMain $ localOption (mkTimeout (120 * 1000000)) $ testGroup "hyperdrive-http3"
    [ qpackTests text, corpus, frameTests, connectionTests, requestTests ]
