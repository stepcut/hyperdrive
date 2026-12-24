{-# LANGUAGE OverloadedStrings #-}
-- | Path MTU probes over a link with an MTU (docs/quic-design.md, step 4,
-- part 4e-iii): each side finds the largest size its direction carries,
-- and falls to 1200 when the link shrinks in the middle of a transfer,
-- by the sign that such a transfer gives.
module PathMtuShellTests
  ( pathMtuShellTests
  ) where

import Control.Monad (forM_)
import qualified Data.ByteString as B
import Data.IORef
import Data.Word (Word64)
import App
import Harness
import LinkFaults
import LossyLinkTests (firstFailure, fixedSeeds)
import StreamCheck
import StreamShellTests (Run(..), allEnded, appOf, cmd, running, serverUni)
import Hyperdrive.QUIC.Connection (connPathMtu, connRecovery)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.PathMtu (PathMtu(..))
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Time (Duration(..), milliseconds, since)
import Hyperdrive.QUIC.TransportParameters (TransportParameters(..))
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

pathMtuShellTests :: TestTree
pathMtuShellTests = testGroup "Path MTU over a link that has one (step 4, part 4e-iii)"
  [ testProperty "1400 octets one way and 1300 the other: 1392 and 1252 found, only the probes too large" (once (eachWay 0 1))
  , testProperty "the same with 5% lost, three seeds" (once (ioProperty (firstFailure [ pure (eachWay 0.05 seed) | seed <- fixedSeeds ])))
  , testProperty "the link cut to 1200 in a one-way transfer: no ACK comes, and the third PTO falls to it" (once (cut Nothing (== 2)))
  , testProperty "and in one in small chunks: the short datagrams are acknowledged, and four loss events fall to it" (once (cut (Just 2000) (< 2)))
  ]

-- | 10 Mbit/s and 10 ms each way.
way :: Faults
way = noFaults { faRate = Just 1250000, faDelay = milliseconds 10, faQueue = QueueBdp 4 }

over :: Word64 -> (Faults, Faults) -> Setup
over seed (down, up) = defaultSetup
  { suSeed = 2 * seed + 1000, suInitialRtt = milliseconds 40, suFaults = Just (seed, down, up)
  , suParams = (Just wide, Just wide) }
  where wide = (csParameters defaultConnSettings) { tpInitialMaxStreamDataUni = fromIntegral (kib 256) }

sizeOf :: Run -> End -> IO Int
sizeOf r e = pmSize . connPathMtu <$> connOf (runLink r) e

-- | Eight streams echoed, long enough for each side's search to end.
eachWay :: Double -> Word64 -> Property
eachWay p seed = ioProperty $ do
  r <- running (over seed (way { faMtu = Just 1400, faLoss = LossRate p }, way { faMtu = Just 1300, faLoss = LossRate p })) Echo Echo 16384
  let sent = [ (4 * i, kib 100) | i <- [0 .. 7] ]
  forM_ sent $ \(sid, n) -> cmd r TheClient (Put (StreamId sid) (payload sid n) True)
  flushWith (runFlush r) (runLink r)
  sizes <- mapM (sizeOf r) [TheServer, TheClient]
  tooLarge <- map (taTooLarge . snd) <$> tallies (runLink r)
  ca <- appOf r TheClient
  ended <- allEnded r (map fst sent)
  linked <- linkOk (runLink r)
  pure $ conjoin
    [ counterexample "found (server, client)" (sizes === [1392, 1252])
    , counterexample "too large for the link: three probes of each size given up" (tooLarge === [6, 12])
    , counterexample "echoes" (wrongEchoes ca sent === [])
    , ended, linked ]

-- | A stream of the server's alone, 900 KiB, all of it given at once or
-- 2000 octets each 5 ms. The link carries 1472 until a third of it has
-- arrived, then 1200. The fall, once, and the PTO count before it as the
-- sign wants; nothing larger goes after it, the search's rest being 60 s.
cut :: Maybe Int -> (Int -> Bool) -> Property
cut paced sign = ioProperty $ do
  r <- running (over 1 (way, way)) Sink Sink 16384
  let l = runLink r
      sid = serverUni 0
      size = kib 900
      whole = payload sid size
      arrived = maybe 0 (B.length . slReceived) . streamLog (StreamId sid) <$> appOf r TheClient
      put d end = cmd r TheServer (Put (StreamId sid) d end)
      serverTooLarge = maybe 0 taTooLarge . lookup TheServer <$> tallies l
      upTo stop = flushWith (runFlush r) { fStop = Just stop } l
  was <- newIORef (0, 0)
  falls <- newIORef []
  narrowed <- newIORef Nothing
  -- asked after each batch and each timer: the size before the cut, and
  -- each fall after it, with the datagrams too large by then
  let look = do
        c <- connOf l TheServer
        let now = pmSize (connPathMtu c)
        (s, n) <- readIORef was
        tooLarge <- serverTooLarge
        if now < s then modifyIORef falls ((s, now, n, tooLarge) :) else pure ()
        writeIORef was (now, R.ptoCount (connRecovery c))
        third <- (>= size `div` 3) <$> arrived
        done <- readIORef narrowed
        if third && done == Nothing then linkCarries l TheServer (Just 1200) >> writeIORef narrowed (Just now) else pure ()
      pieces n d = if B.length d <= n then [(d, True)] else (B.take n d, False) : pieces n (B.drop n d)
  forM_ (maybe [(whole, True)] (`pieces` whole) paced) $ \(d, end) -> do
    next <- (`later` 5) <$> linkNow l
    put d end
    upTo (\_ -> look >> ((||) <$> ((>= next) <$> linkNow l) <*> quiescent l))
    now <- linkNow l
    if now < next then advance l ((\(Duration d) -> d `div` 1000000 + 1) (since next now)) else pure ()
  upTo (\_ -> look >> quiescent l)
  flushWith (runFlush r) l
  before <- readIORef narrowed
  fell <- readIORef falls
  tooLargeAtEnd <- serverTooLarge
  ca <- appOf r TheClient
  ended <- allEnded r [sid]
  linked <- linkOk l
  pure $ conjoin
    [ counterexample "before the cut" (before === Just 1472)
    , counterexample ("falls (from, to, PTOs before, too large by then), and too large at the end " ++ show (fell, tooLargeAtEnd))
        (map (\(a, b, _, _) -> (a, b)) fell === [(1472, 1200)] .&&. all (\(_, _, n, _) -> sign n) fell
          .&&. map (\(_, _, _, x) -> x) fell === [tooLargeAtEnd])
    , counterexample "the stream" (wrongEchoes ca [(sid, size)] === [])
    , ended, linked ]
