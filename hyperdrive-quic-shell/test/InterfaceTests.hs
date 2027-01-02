{-# LANGUAGE OverloadedStrings #-}
-- | That nothing in the core's interface is without its other end
-- (docs/quic-design.md, "The interface, checked"): type-checking cannot
-- show that a value is ever made. An output nobody handles does not
-- compile, as the shells and the test application name every one under
-- @-Werror=incomplete-patterns@. An input nobody gives fails here.
module InterfaceTests (interfaceTests) where

import Control.Monad (forM_)
import qualified Data.ByteString as B
import Data.List ((\\))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import App
import Constructors (inputConstructors)
import HandshakeTests (retriedWith, untilFinished)
import Harness
import LinkFaults
import Hyperdrive.QUIC.Connection (connOurId, connPeerId, connResetTokens)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.Priority (defaultPriority)
import Hyperdrive.QUIC.Time (milliseconds)
import RecoveryFeed (Feed, feedInputsSeen, feedLogged)
import StreamCheck
import StreamShellTests (Run(..), clientBidi, cmd, running, settle)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

interfaceTests :: TestTree
interfaceTests = testGroup "The interface, checked (step 5, part 5c)"
  [ testProperty "every constructor of the core's input is given to a connection by the shells, the endpoint, the link or the application" (once everyInput)
  , testProperty "every event that the log in qlog has, and every cause of one that a link can bring about, is in a log of these (step 6, part 6f)" (once everyEvent) ]

everyInput :: Property
everyInput = ioProperty $ do
  seen <- Set.toList . Set.unions <$> (mapM feedInputsSeen =<< everyFeed)
  pure $ counterexample "never given" (inputConstructors \\ seen === [])
    .&&. counterexample "not constructors" (seen \\ inputConstructors === [])

-- | The checks of each event are 'QlogFeed''s, which these show to have
-- been made. Four causes need what these have not: a packet out of so
-- many that it is not buffered ("rejected"), another version
-- ("unsupported"), and a close for want of time. They are the log's own
-- tests, in the core's package.
everyEvent :: Property
everyEvent = ioProperty $ do
  seen <- Map.keys . Map.unions <$> (mapM feedLogged =<< everyFeed)
  pure $ counterexample (show seen) $ map (uncurry named) everyOne \\ seen === []
  where
    named n "" = (if ':' `elem` n then n else "quic:" ++ n)
    named n t = "quic:" ++ n ++ " " ++ t
    everyOne =
      [ (n, "") | n <- ["loglevel:warning", "version_information", "connection_started", "parameters_set", "tuple_assigned", "recovery_metrics_updated"] ]
      ++ [ ("connection_closed", t) | t <- ["application", "error", "stateless_reset"] ]
      ++ [ ("key_updated", t) | t <- ["tls", "local_update", "remote_update"] ]
      ++ [ ("key_discarded", "tls"), ("packet_buffered", "keys_unavailable"), ("packet_received", "keys_available"), ("packet_sent", "pto_probe") ]
      ++ [ ("packet_lost", t) | t <- ["time_threshold", "reordering_threshold"] ]
      ++ [ ("packet_dropped", t) | t <- ["keys_unavailable", "decryption_failure", "duplicate", "connection_unknown", "invalid", "general"] ]


-- | Connections that between them are given every input, with what
-- watched them.
everyFeed :: IO [Feed]
everyFeed = do
  -- a Retry, then a handshake through it
  (retried, _, _) <- retriedWith defaultSetup Nothing
  flush retried
  -- 1-RTT before the client's Finished
  early <- start defaultSetup
  fin <- untilFinished early
  inputAt early TheClient (Probe 0)
  mapM_ (deliver early TheServer) =<< held early TheServer
  deliver early TheServer fin
  flush early
  -- updates of keys: the client's, which seals two packets to the server's one
  updated <- start defaultSetup { suLimit = Just 16 }
  flush updated
  forM_ [1 .. 20] $ \n -> advance updated 200 >> mapM_ (inputAt updated TheClient . Probe) [2 * n, 2 * n + 1] >> flush updated
  -- streams, over sockets that do not take the first probe of the path
  streams <- running defaultSetup SlowSink Echo 16384
  let s = runLink streams
      sid = StreamId . clientBidi
  mapM_ (\e -> socketTakes s e (Just 1200)) [TheServer, TheClient]
  forM_ [0 .. 2] $ \i -> cmd streams TheClient (Put (sid i) (payload (clientBidi i) (kib 20)) (i == 0))
  inputAt s TheClient (StreamPriority (sid 0) defaultPriority)
  settle streams
  cmd streams TheServer (Consume (sid 0))
  cmd streams TheClient (Reset (sid 1) 7)
  cmd streams TheServer (Stop (sid 2) 8)
  settle streams
  -- a datagram too short for a packet, one that does not open, and the end
  ConnectionId ours <- connOurId <$> connOf s TheServer
  deliver s TheServer (B.cons 0x41 ours)
  deliver s TheServer (B.cons 0x41 ours <> B.replicate 40 0x99)
  inputAt s TheServer (Shutdown 0 "")
  settle streams
  -- a stateless reset, from a server that has lost the connection
  lost <- start defaultSetup
  flush lost
  tokens <- connResetTokens clientPath <$> connOf lost TheClient
  ConnectionId theirs <- connPeerId <$> connOf lost TheClient
  forM_ tokens $ \(ResetToken t) -> deliver lost TheClient (B.cons 0x41 theirs <> B.replicate 20 0x99 <> t)
  -- the server around it stopping, during the handshake, and failing
  refused <- start defaultSetup
  _ <- untilFinished refused
  inputAt refused TheServer RefuseHandshake
  flush refused
  inputAt retried TheServer ServerFailed
  flush retried
  -- a path that loses, delivers twice, and then changes
  let faults = noFaults { faLoss = LossRate 0.1, faRate = Just 1250000, faDelay = milliseconds 10, faQueue = QueueBdp 4, faDuplicate = 0.05 }
  lossy <- running defaultSetup { suSeed = 1001, suInitialRtt = milliseconds 40, suFaults = Just (1, faults, faults) } Echo Echo 16384
  rebind (runLink lossy) (pathRemote path) { addrPort = 50001 }
  cmd lossy TheClient (Put (sid 0) (payload (clientBidi 0) (kib 200)) True)
  settle lossy
  map snd . concat <$> mapM feedsOf [retried, early, updated, s, lost, refused, runLink lossy]
