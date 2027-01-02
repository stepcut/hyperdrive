module Main (main) where

import ClocksTests (clocksTests)
import ConnectionTests (connectionTests)
import CorpusTests (corpusTests)
import FrameTests (frameTests)
import InterfaceTests (interfaceTests)
import QpackTests (qpackTests)
import RFC9204 (rfc9204)
import RequestTests (requestTests)
import Test.Tasty
import TimeTests (timeTests)

main :: IO ()
main = do
  text <- rfc9204
  corpus <- corpusTests
  defaultMain $ localOption (mkTimeout (120 * 1000000)) $ testGroup "hyperdrive-http3"
    [ qpackTests text, corpus, frameTests, connectionTests, requestTests, clocksTests, timeTests, interfaceTests ]
