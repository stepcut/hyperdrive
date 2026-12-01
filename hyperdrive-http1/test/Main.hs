module Main (main) where

import ChunkedTests (chunkedTests)
import ConnectionTests (connectionTests)
import FramingTests (framingTests)
import HeadTests (headTests)
import SmugglingTests (smugglingTests)
import TargetTests (targetTests)
import Test.Tasty

main :: IO ()
main = defaultMain $ localOption (mkTimeout (120 * 1000000)) $ testGroup "hyperdrive-http1"
  [ framingTests, headTests, chunkedTests, targetTests, connectionTests, smugglingTests ]
