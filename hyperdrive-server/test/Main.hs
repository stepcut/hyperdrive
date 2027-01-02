module Main (main) where

import H2Tests (h2Tests)
import H3Tests (h3MemoryTests, h3Tests)
import H3AttackTests (h3AttackTests)
import HandlerTests (handlerTests)
import HostileTests (hostileTests)
import HTTP09Tests (http09Tests)
import InboxTests (inboxTests)
import LogTests (logTests)
import ServerTests (serverTests)
import TLSTests (tlsTests)
import Data.List (intercalate)
import System.Environment (getArgs)
import Test.Tasty
import OwnerTests (ownerTests)
import QuicTests (quicMemoryTests, quicTests)
import TimerQueueTests (heldTests, timerQueueTests)
import TurnTests (turnTests)
import UDPTests (namespaceMain, udpTests)

-- The HTTP/2 tests move megabytes; they run after the others, some of
-- which measure time or the live heap. So do the owners', whose threads
-- keep the CPUs busy: that holds up GHC's timers, and with them the tests
-- that use them to measure (Hyperdrive.Server.TimerQueue). The last holds
-- them up on purpose.
main :: IO ()
main = getArgs >>= \args -> if args == ["--in-a-namespace"] then namespaceMain else defaultMain $ localOption (mkTimeout (120 * 1000000)) $ testGroup "server"
  [ serverTests, udpTests, timerQueueTests, inboxTests, handlerTests, http09Tests
  , after AllFinish "$2 == \"hyperdrive-server\"" h2Tests
  , after AllFinish "$2 == \"hyperdrive-server\"" h3Tests
  , after AllFinish "$2 == \"hyperdrive-server\"" tlsTests
  , after AllFinish (others ["turn", "owner", "quic", "logs", memory, memory3, attack3, hostile, held]) turnTests
  , after AllFinish (others ["turn", "owner", "quic", "logs", memory, memory3, attack3, hostile, held]) ownerTests
  , after AllFinish (others ["turn", "owner", "quic", "logs", memory, memory3, attack3, hostile, held]) quicTests
  , after AllFinish (others ["logs", memory, memory3, attack3, hostile, held]) logTests
  , after AllFinish (others [memory, memory3, attack3, hostile, held]) quicMemoryTests
  , after AllFinish (others [memory3, attack3, hostile, held]) h3MemoryTests
  , after AllFinish (others [attack3, hostile, held]) h3AttackTests
  , after AllFinish (others [hostile, held]) hostileTests
  , after AllFinish (others [held]) heldTests ]
  where
    memory = "quic, by itself"
    memory3 = "HTTP/3, by itself"
    attack3 = "HTTP/3, under attack"
    hostile = "quic, under attack"
    held = "GHC's timers held up"
    others = intercalate " && " . map (\n -> "$2 != \"" ++ n ++ "\"")
