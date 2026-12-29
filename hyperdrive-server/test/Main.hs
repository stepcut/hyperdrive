module Main (main) where

import H2Tests (h2Tests)
import InboxTests (inboxTests)
import ServerTests (serverTests)
import TLSTests (tlsTests)
import System.Environment (getArgs)
import Test.Tasty
import TurnTests (turnTests)
import UDPTests (namespaceMain, udpTests)

-- The HTTP/2 tests move megabytes; they run after the others, some of
-- which measure time or the live heap.
main :: IO ()
main = getArgs >>= \args -> if args == ["--in-a-namespace"] then namespaceMain else defaultMain $ localOption (mkTimeout (120 * 1000000)) $ testGroup "server"
  [ serverTests, udpTests, inboxTests, turnTests, after AllFinish "$2 == \"hyperdrive-server\"" h2Tests
  , after AllFinish "$2 == \"hyperdrive-server\"" tlsTests ]
