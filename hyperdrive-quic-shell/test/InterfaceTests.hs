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
import qualified Data.Set as Set
import App
import Constructors (inputConstructors)
import HandshakeTests (retriedWith, untilFinished)
import Harness
import Hyperdrive.QUIC.Connection (connOurId, connPeerId, connResetTokens)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.Priority (defaultPriority)
import RecoveryFeed (feedInputsSeen)
import StreamCheck
import StreamShellTests (Run(..), clientBidi, cmd, running, settle)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

interfaceTests :: TestTree
interfaceTests = testGroup "The interface, checked (step 5, part 5c)"
  [ testProperty "every constructor of the core's input is given to a connection by the shells, the endpoint, the link or the application" (once everyInput) ]

everyInput :: Property
everyInput = ioProperty $ do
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
  -- updates of keys
  updated <- start defaultSetup { suLimit = Just 16 }
  flush updated
  forM_ [1 .. 20] $ \n -> advance updated 200 >> inputAt updated TheClient (Probe n) >> flush updated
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
  seen <- Set.toList . Set.unions <$> (mapM (feedInputsSeen . snd) . concat =<< mapM feedsOf [retried, early, updated, s, lost, refused])
  pure $ counterexample "never given" (inputConstructors \\ seen === [])
    .&&. counterexample "not constructors" (seen \\ inputConstructors === [])
