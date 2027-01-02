module Main (main) where

import FrameTests (frameTests)
import QpackTests (qpackTests)
import RFC9204 (rfc9204)
import Test.Tasty

main :: IO ()
main = do
  text <- rfc9204
  defaultMain $ localOption (mkTimeout (120 * 1000000)) $ testGroup "hyperdrive-http3"
    [ qpackTests text, frameTests ]
