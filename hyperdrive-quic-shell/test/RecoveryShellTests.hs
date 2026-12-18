{-# LANGUAGE OverloadedStrings #-}
-- | RFC 9002 Appendix A beside each shell (docs/quic-design.md, step 4,
-- part 4a-iii). Every test that ends with 'linkProblems' compares each
-- side's loss recovery with the model at every step ('RecoveryFeed');
-- these show the comparison is not empty: the model met RTT samples,
-- losses and the timer, and found nothing different.
module RecoveryShellTests (recoveryShellTests) where

import Control.Monad (forM, forM_)
import qualified Data.ByteString as B
import Data.List (isInfixOf)
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Word (Word64)
import App
import Harness
import Data.Maybe (fromMaybe)
import Hyperdrive.QUIC.Connection (connState)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Space (SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time (Time(..))
import Hyperdrive.QUIC.TransportParameters (Role(..))
import Hyperdrive.QUIC.Shell (shellConn)
import RecoveryFeed (Counts(..), feedCounts, feedObserver, feedProblems)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

recoveryShellTests :: TestTree
recoveryShellTests = testGroup "RFC 9002 Appendix A beside each shell (step 4, part 4a-iii)"
  [ testProperty "a transfer reordered 64 deep: every step compared, RTT samples and losses on ACKs, no difference" (once reorderedTransfer)
  , testProperty "the client's first Initial held: its PTO fires, every step compared, no difference" (once heldInitial)
  , testProperty "the client's PTO due as the server's flight arrives: fired in the datagram's step, its probes owed to the Timeout, compared throughout" (once dueOnArrival)
  , testProperty "the server's first flight unanswered: its PTO probes Initial and Handshake, compared throughout" (once serverUnanswered)
  , testProperty "the handshake with any one of its first 12 datagrams lost: both confirm, every step compared (part 4b)" (once handshakeLosses)
  , testProperty "a transfer with every fifth datagram lost: every octet echoed once and in order, every step compared (part 4b)" (once transferLosses)
  , testProperty "a Timeout the connection did not take as A would: the difference reported, then nothing more compared" (once differenceFound)
  ]

-- | Each side's counts, and the link's problems (the models' among them).
countsOf :: Link -> IO ([(End, Counts)], [String])
countsOf l = do
  feeds <- feedsOf l
  cs <- forM feeds $ \(e, feed) -> (,) e <$> feedCounts feed
  ps <- linkProblems l
  pure (cs, ps)

reorderedTransfer :: Property
reorderedTransfer = ioProperty $ do
  l <- start defaultSetup
  sa <- newIORef (newApp Server Echo 16384)
  ca <- newIORef (newApp Client Echo 16384)
  let apps = M.fromList [(TheServer, sa), (TheClient, ca)]
      app e outs = atomicModifyIORef' (apps M.! e) (step (Outputs outs))
      reverseEach n xs = if null xs then [] else reverse (take n xs) ++ reverseEach n (drop n xs)
      f = defaultFlush { fApp = app, fBound = 50000, fOrder = reverseEach 64 }
  flushWith f l
  forM_ [0 .. 3 :: Word64] $ \i ->
    atomicModifyIORef' ca (step (Command (Put (StreamId (4 * i)) (B.replicate 40000 (fromIntegral i)) True))) >>= feedInputs f l TheClient
  flushWith f l
  (cs, ps) <- countsOf l
  _ <- shutdown l
  pure $ counterexample (unlines ps ++ show cs) $
    null ps .&&. length cs === 2
    .&&. conjoin [ counterexample (show e) (cSteps c > 100 && cSamples c > 0 && cLost c > 0) | (e, c) <- cs ]

heldInitial :: Property
heldInitial = ioProperty $ do
  l <- start defaultSetup
  [first] <- held l TheServer
  -- the client's timer, its PTO: one probe, then the ClientHello
  -- delivered (until part 4b a probe carries no CRYPTO)
  deadlines <- (\os -> [ t | Deadline t <- os ]) <$> outputsOf l TheClient
  now <- linkNow l
  case deadlines of
    [] -> fail "no timer at the client"
    _ -> let Time t = last deadlines; Time n = now in advance l ((t - n + 999999) `div` 1000000)
  inputAt l TheClient Timeout
  deliver l TheServer first
  flush l
  (cs, ps) <- countsOf l
  _ <- shutdown l
  pure $ counterexample (unlines ps ++ show cs) $
    null ps .&&. conjoin [ counterexample (show e) (cSteps c > 10 && (e /= TheClient || cFired c > 0)) | (e, c) <- cs ]

-- | The client's model told of a Timeout at its PTO with the connection
-- as it was before (as if the core had not fired): the model fires, the
-- two differ, and the feed says so once.
differenceFound :: Property
differenceFound = ioProperty $ do
  l <- start defaultSetup
  _ <- held l TheServer
  deadlines <- (\os -> [ t | Deadline t <- os ]) <$> outputsOf l TheClient
  feeds <- feedsOf l
  c <- shellConn (shellOf l TheClient)
  case (deadlines, lookup TheClient feeds) of
    (_ : _, Just feed) -> do
      before <- feedProblems feed
      feedObserver feed (last deadlines) Timeout c []
      feedObserver feed (last deadlines) Timeout c []
      after' <- feedProblems feed
      _ <- shutdown l
      pure $ counterexample (unlines after') $
        null before .&&. length after' === 1
        .&&. counterexample "names the step" (any ("differs from RFC 9002 Appendix A after a Timeout" `isInfixOf`) after')
    _ -> pure (counterexample "no timer at the client, or no feed" False)

-- | The server's first flight delivered 100 ms after the client's PTO
-- is due:
-- the client's timer fires in the step that takes the datagram, and
-- its probes wait for the Timeout after the entry (step 4, 4a-ii's
-- interop fix); the model must not fire again for the steps between.
dueOnArrival :: Property
dueOnArrival = ioProperty $ do
  l <- start defaultSetup
  deliverAll l TheServer
  deadlines <- (\os -> [ t | Deadline t <- os ]) <$> outputsOf l TheClient
  now <- linkNow l
  -- well past it, so the timer re-armed from the old sends has passed
  -- as well, and the steps of the datagram after the firing would fire
  -- it again but for the probes owed
  case deadlines of
    [] -> fail "no timer at the client"
    _ -> let Time t = last deadlines; Time n = now in advance l ((t - n + 999999) `div` 1000000 + 100)
  deliverAll l TheClient
  flush l
  (cs, ps) <- countsOf l
  _ <- shutdown l
  pure $ counterexample (unlines ps ++ show cs) $
    null ps .&&. conjoin [ counterexample (show e) (e /= TheClient || cFired c > 0) | (e, c) <- cs ]

-- | The server's first flight taken away before the client sees it: the
-- server's PTO fires with Initial and Handshake data in flight, and
-- probes both (RFC 9002 Section 6.2.4), within the limit.
serverUnanswered :: Property
serverUnanswered = ioProperty $ do
  l <- start defaultSetup
  deliverAll l TheServer
  _ <- held l TheClient
  deadlines <- (\os -> [ t | Deadline t <- os ]) <$> outputsOf l TheServer
  now <- linkNow l
  case deadlines of
    [] -> fail "no timer at the server"
    _ -> let Time t = last deadlines; Time n = now in advance l ((t - n + 999999) `div` 1000000)
  inputAt l TheServer Timeout
  probes <- held l TheClient
  recs <- records l
  let levels = [ pkLevel p | r <- recs, rBytes r `elem` probes, p <- rPkts r, any S.isAckEliciting (fromMaybe [] (pkFrames p)) ]
  (cs, ps) <- countsOf l
  _ <- shutdown l
  pure $ counterexample (unlines ps ++ show cs ++ show levels) $
    null ps .&&. counterexample "both levels probed" (InitialSpace `elem` levels && HandshakeSpace `elem` levels)
    .&&. conjoin [ counterexample (show e) (e /= TheServer || cFired c > 0) | (e, c) <- cs ]

-- | Each of the first 12 deliveries lost in turn (the handshake's
-- datagrams, both ways): what it carried is sent again from the loss
-- the peer's ACKs or a PTO reveals (step 4, part 4b), and both sides
-- confirm.
handshakeLosses :: Property
handshakeLosses = ioProperty $ do
  results <- forM [0 .. 11] $ \k -> do
    l <- start defaultSetup
    flushWith defaultFlush { fDrop = (== k), fBound = 2000 } l
    states <- (,) <$> (connState <$> connOf l TheServer) <*> (connState <$> connOf l TheClient)
    (cs, ps) <- countsOf l
    _ <- shutdown l
    pure (counterexample ("delivery " ++ show k ++ " lost: " ++ show states ++ "\n" ++ unlines ps ++ show cs)
            (states === (Confirmed, Confirmed) .&&. null ps))
  pure (conjoin results)

-- | The client's streams echoed with every fifth delivery lost.
transferLosses :: Property
transferLosses = ioProperty $ do
  l <- start defaultSetup
  sa <- newIORef (newApp Server Echo 16384)
  ca <- newIORef (newApp Client Echo 16384)
  let apps = M.fromList [(TheServer, sa), (TheClient, ca)]
      app e outs = atomicModifyIORef' (apps M.! e) (step (Outputs outs))
      f = defaultFlush { fApp = app, fBound = 50000, fDrop = \n -> n `mod` 5 == 4 }
      sent = [ (4 * i, 30000 + 1000 * fromIntegral i) | i <- [0 .. 3 :: Word64] ]
  flushWith f l
  forM_ sent $ \(sid, n) ->
    atomicModifyIORef' ca (step (Command (Put (StreamId sid) (B.pack (take n (cycle [fromIntegral sid .. 250]))) True))) >>= feedInputs f l TheClient
  flushWith f l
  client <- readIORef ca
  (cs, ps) <- countsOf l
  _ <- shutdown l
  let echoed = [ (sid, fmap (\lg -> (slReceived lg, slFin lg)) (streamLog (StreamId sid) client)) | (sid, _) <- sent ]
      expected = [ (sid, Just (B.pack (take n (cycle [fromIntegral sid .. 250])), True)) | (sid, n) <- sent ]
  pure $ counterexample (unlines ps ++ show cs) $
    null ps .&&. counterexample "echoes" (echoed === expected)
    .&&. conjoin [ counterexample (show e) (cLost c > 0) | (e, c) <- cs ]
