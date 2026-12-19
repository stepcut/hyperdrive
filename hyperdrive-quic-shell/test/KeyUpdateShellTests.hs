-- | Key update between two shells (docs/quic-design.md, step 2 part 6):
-- each side starting updates with a small confidentiality limit, every
-- datagram read back with the sender's keys, the previous keys freed,
-- and a Key Phase bit changed in flight. Each test checks the link's
-- invariants ('linkOk').
module KeyUpdateShellTests (keyUpdateShellTests) where

import Control.Monad (forM_, replicateM_)
import Data.Bits (xor)
import qualified Data.ByteString as B
import Hyperdrive.QUIC.Connection (connKeys, connState)
import Hyperdrive.QUIC.Connection.Types
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Shell (liveKeys)
import Harness
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

keyUpdateShellTests :: TestTree
keyUpdateShellTests = testGroup "Key update between two shells (step 2, part 6)"
  [ testProperty "the server starts updates (limit 16): every datagram read back, the previous keys freed" (once (updates TheServer))
  , testProperty "the client starts them" (once (updates TheClient))
  , testProperty "a Key Phase bit changed in flight: a failed decryption, not an update" (once corruptedPhase)
  ]

-- | A side sends a PING every 200 ms (more than three PTOs, 78 ms),
-- forty times; the other only acknowledges, and from three quarters of
-- its own limit its ACKs carry a PING.
updates :: End -> Property
updates e = ioProperty $ do
  l <- start defaultSetup { suLimit = Just 16 }
  flush l
  replicateM_ 40 $ do
    advance l 200
    inputAt l e (Probe 0)
    flush l
  sender <- connOf l e
  receiver <- connOf l (other' e)
  -- after the last flush, every timer has fired: the previous read keys
  -- are gone, leaving the current and next of each direction
  live <- (,) <$> liveKeys (shellOf l e) <*> liveKeys (shellOf l (other' e))
  ok <- linkOk l
  pure $ conjoin
    [ counterexample "the sender updated at least twice" (property (K.writeGeneration (connKeys sender) >= 2))
    , counterexample "the receiver followed" (K.readPhase (connKeys receiver) === K.writePhase (connKeys sender))
    , connState sender === Confirmed, connState receiver === Confirmed
    , counterexample "keys held once quiet" (live === (4, 4))
    , ok ]
  where
    other' x = if x == TheServer then TheClient else TheServer

-- | A 1-RTT datagram from the server, its Key Phase bit flipped (under
-- header protection, flipping the protected bit flips the bit
-- unmasked): the client tries the next keys, which fail, and counts it.
-- The datagram as sent then opens.
corruptedPhase :: Property
corruptedPhase = ioProperty $ do
  l <- start defaultSetup
  flush l
  inputAt l TheServer (Probe 0)
  ds <- held l TheClient
  forM_ ds $ \d -> deliver l TheClient (B.cons (B.head d `xor` 0x04) (B.tail d))
  c1 <- connOf l TheClient
  forM_ ds (deliver l TheClient)
  c2 <- connOf l TheClient
  flush l
  ok <- linkOk l
  pure $ conjoin
    [ length ds === 1
    , K.failedDecryptions (connKeys c1) === 1
    , K.readPhase (connKeys c1) === False
    , K.failedDecryptions (connKeys c2) === 1
    , ok ]
