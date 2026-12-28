{-# LANGUAGE OverloadedStrings #-}
-- | A client whose address changes, and an attacker beside it
-- (docs/quic-design.md, step 5, part 5d-iii), over the harness's NAT.
-- Every run must echo every octet once and in order, pass the harness's
-- checks (among them three times what each address sent, and nothing but
-- a validation's frames to one not in use) and agree with RFC 9002's
-- model after every step; and nothing of a path left behind may be left
-- over at its end ('nothingLeft').
module MigrationShellTests
  ( migrationShellTests
  ) where

import Control.Monad (forM_, when)
import qualified Data.ByteString as B
import Data.IORef
import Data.Maybe (fromMaybe)
import Data.Word (Word16, Word32, Word64)
import App
import HandshakeTests (clientOneRtt)
import Harness
import LinkFaults
import LossyLinkTests (firstFailure, fixedSeeds)
import StreamCheck
import StreamShellTests (Run(..), allEnded, appOf, clientBidi, cmd, running, settle)
import Hyperdrive.QUIC.Connection (PathView(..), connPaths, connPeerId, connRecovery, connState)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..), encodeFrames)
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Time (milliseconds)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

migrationShellTests :: TestTree
migrationShellTests = testGroup "A client whose address changes (step 5, part 5d-iii)"
  [ testProperty "between two requests, its port or its IP: the answer goes to the new address, which is validated" (once (conjoin (map idleMove [port 2, ip 1])))
  , testProperty "at any moment of a transfer: its port" (once (atAnyMoment (port 2)))
  , testProperty "at any moment of a transfer: its IP" (once (atAnyMoment (ip 1)))
  , testProperty "and back again, soon or late" (once backAgain)
  , testProperty "again and again, more often than there are connection IDs" (once manyMoves)
  , testProperty "on a lossy link, moving every 40 events, three seeds" (once lossyMoves)
  , testProperty "a copy from an attacker's address, first and then silent: the transfer goes on at the client's" (once (attacker False))
  , testProperty "the same, the attacker answering nothing and the client idle: back at the client's address" (once (attacker True))
  , testProperty "an attacker who passes on what it is sent, and copies one datagram in ten: the transfer ends at the client's address" (once passedOn)
  , testProperty "the first answer to the challenges lost: asked again, and validated" (once answerLost)
  , testProperty "at an address's limit, proved by an answer from another: loss recovery's timer is set again" (once provedElsewhere)
  , testProperty "copies from many addresses just before the client's changes" (once crowd)
  , testProperty "the client gone: small challenges alone, further and further apart, and a late return is taken" (once goneAndBack)
  ]

------------------------------------------------------------------------
-- Addresses

port :: Word16 -> Address
port n = (pathRemote path) { addrPort = 50000 + n }

ip :: Word32 -> Address
ip n = Address (IPv4 (0x0a000000 + n)) 50000

------------------------------------------------------------------------
-- A run

-- | A round trip of 20 ms at 10 Mbit/s, so that there is a middle to a
-- transfer.
steady :: Faults
steady = noFaults { faRate = Just 1250000, faDelay = milliseconds 10, faQueue = QueueBdp 4 }

over :: Word64 -> Faults -> Setup
over seed f = defaultSetup { suSeed = 2 * seed + 1000, suInitialRtt = milliseconds 40, suFaults = Just (seed, f, f) }

begin :: Setup -> IO Run
begin su = running su Echo Echo 16384

-- | The client's nth bidirectional stream, of so many octets, echoed;
-- with something done before each batch and timer.
transfer :: Run -> Int -> Int -> (Int -> Link -> IO ()) -> IO ()
transfer r n size meanwhile = do
  cmd r TheClient (Put (StreamId (clientBidi n)) (payload (clientBidi n) size) True)
  flushWith (runFlush r) { fMeanwhile = meanwhile } (runLink r)

-- | The end of a run: the streams echoed and freed, nothing left of any
-- path but the one in use, at this address, and the link's checks.
finished :: Run -> [(Int, Int)] -> Address -> IO Property
finished r streams at = do
  ca <- appOf r TheClient
  ended <- allEnded r (map (clientBidi . fst) streams)
  left <- nothingLeft (runLink r) at
  closed <- concatMap closedWith <$> mapM (outputsOf (runLink r)) [TheServer, TheClient]
  linked <- linkOk (runLink r)
  pure $ conjoin
    [ counterexample "closed" (closed === [])
    , counterexample "echoes" (wrongEchoes ca [ (clientBidi n, size) | (n, size) <- streams ] === [])
    , ended, left, linked ]

-- | One path, at the address, validated, with nothing asked or owed; one
-- recovery context, its own; and the client still on the one it had.
nothingLeft :: Link -> Address -> IO Property
nothingLeft l at = do
  s <- connOf l TheServer
  c <- connOf l TheClient
  let views = connPaths s
  pure $ conjoin
    [ counterexample "the server's paths" ([ (pathRemote (viewInfo v), viewValidated v, viewValidation v, viewOwes v) | v <- views ] === [(at, True, Nothing, False)])
    , counterexample "its recovery contexts" (R.contexts (connRecovery s) === map viewContext views)
    , counterexample "the client's path" ([ (viewInfo v, viewValidation v, viewOwes v) | v <- connPaths c ] === [(clientPath, Nothing, False)]) ]

-- | What the server did with its paths.
moves :: Link -> IO [Output]
moves l = filter isMove <$> outputsOf l TheServer
  where
    isMove o = case o of
      PathActive _ -> True
      PathAbandoned _ -> True
      PathValidated _ -> True
      PathNew _ -> True
      _ -> False

activated :: Link -> IO [Address]
activated l = (\os -> [ pathRemote p | PathActive p <- os ]) <$> moves l

------------------------------------------------------------------------
-- The client's address

idleMove :: Address -> Property
idleMove a = ioProperty $ do
  r <- begin (over 1 steady)
  transfer r 0 (kib 20) (\_ _ -> pure ())
  rebind (runLink r) a
  transfer r 1 (kib 20) (\_ _ -> pure ())
  went <- activated (runLink r)
  ok <- finished r [(0, kib 20), (1, kib 20)] a
  pure (counterexample "moved to" (went === [a]) .&&. ok)

-- | The change before the nth batch or timer, for every nth of the
-- transfer's start and a sample of the rest.
atAnyMoment :: Address -> Property
atAnyMoment a = ioProperty $ do
  took <- newIORef 0
  let run at = do
        r <- begin (over 1 steady)
        transfer r 0 (kib 60) (\n l -> modifyIORef' took (max n) >> when (n == at) (rebind l a))
        went <- activated (runLink r)
        ok <- finished r [(0, kib 60)] a
        pure (counterexample ("at event " ++ show at) (counterexample "moved to" (went === [a]) .&&. ok))
  first <- run 0
  n <- readIORef took
  rest <- firstFailure [ run at | at <- [1 .. 30] ++ [35, 42 .. n `div` 2] ]
  pure (first .&&. counterexample (show n) (n > 60) .&&. rest)

-- | Away for so many events, then where it was.
backAgain :: Property
backAgain = ioProperty (firstFailure [ run away | away <- [1, 2, 3, 5, 8, 13, 21, 34, 55] ])
  where
    run away = do
      r <- begin (over 1 steady)
      rebind (runLink r) (ip 1)
      transfer r 0 (kib 200) $ \n l -> do
        when (n == 60) (rebind l (ip 2))
        when (n == 60 + away) (rebind l (ip 1))
      counterexample ("away for " ++ show away) <$> finished r [(0, kib 200)] (ip 1)

manyMoves :: Property
manyMoves = ioProperty $ do
  r <- begin (over 1 steady)
  let sizes = [ (k, kib 10) | k <- [0 .. 19] ]
  forM_ sizes $ \(k, size) -> do
    rebind (runLink r) (if even k then ip (fromIntegral k) else (ip (fromIntegral k - 1)) { addrPort = 1024 })
    transfer r k size (\_ _ -> pure ())
  went <- activated (runLink r)
  ok <- finished r sizes (ip 18) { addrPort = 1024 }
  pure (counterexample "moves" (length went === 20) .&&. ok)

lossyMoves :: Property
lossyMoves = ioProperty (firstFailure [ run seed | seed <- fixedSeeds ])
  where
    run seed = do
      r <- begin (over seed steady { faLoss = LossRate 0.03, faJitter = milliseconds 2, faDuplicate = 0.02 })
      let at n = ip (1 + fromIntegral (min 8 (n `div` 40)))
      transfer r 0 (kib 200) (\n l -> rebind l (at n))
      now <- outside (runLink r)
      -- the last word is the client's, from its last address
      transfer r 1 (kib 10) (\_ _ -> pure ())
      counterexample ("seed " ++ show seed) <$> finished r [(0, kib 200), (1, kib 10)] now

------------------------------------------------------------------------
-- The attacker

-- | A datagram of the client's reaches the server from the attacker's
-- address before its own does, once; the attacker does nothing more. In
-- the middle of a transfer the client's next packet moves the connection
-- back; when it was the client's last, the failed validation does.
attacker :: Bool -> Property
attacker idle = ioProperty $ do
  r <- begin (over 1 steady)
  let l = runLink r
      home = pathRemote path
      size = if idle then 100 else kib 60
  done <- newIORef False
  transfer r 0 size $ \n _ -> do
    waiting <- queued l TheServer
    was <- readIORef done
    when (not was && n >= (if idle then 0 else 20)) $ forM_ (take 1 waiting) $ \d ->
      writeIORef done True >> spoof (runFlush r) l (ip 9) d
  went <- activated l
  abandoned <- (\os -> [ pathRemote p | PathAbandoned p <- os ]) <$> moves l
  missed <- throughNat l
  ok <- finished r [(0, size)] home
  pure $ conjoin
    [ counterexample "moved to" (went === [ip 9, home])
    , counterexample "given up" (abandoned === [ip 9])
    , counterexample "sent to the attacker" (missed > 0)
    , ok ]

-- | The attacker is on the way: what goes to it arrives, and a copy of
-- every tenth datagram of the client's comes from it, before the
-- client's own. The client's answers come from its own address and prove
-- the attacker's too (RFC 9000 Section 8.2.3), as it does pass them on.
passedOn :: Property
passedOn = ioProperty $ do
  r <- begin (over 1 steady)
  let l = runLink r
  alsoReaches l (ip 9)
  transfer r 0 (kib 200) $ \n _ -> when (n `mod` 10 == 0) $
    queued l TheServer >>= mapM_ (spoof (runFlush r) l (ip 9)) . take 1
  went <- activated l
  ok <- finished r [(0, kib 200)] (pathRemote path)
  pure (counterexample ("moved to " ++ show went) (length went >= 4) .&&. ok)

-- | Nothing of the client's arrives from the server's first challenge
-- until the client has answered it.
answerLost :: Property
answerLost = ioProperty $ do
  r <- begin (over 1 steady)
  let l = runLink r
      sentBy e is = (\rs -> length [ () | rec' <- rs, rFrom rec' == e, p <- rPkts rec', f <- fromMaybe [] (pkFrames p), is f ]) <$> records l
      isChallenge f = case f of { PathChallenge _ -> True; _ -> False }
      isResponse f = case f of { PathResponse _ -> True; _ -> False }
  transfer r 0 (kib 60) $ \n _ -> do
    when (n == 30) (rebind l (ip 1))
    asked <- sentBy TheServer isChallenge
    answers <- sentBy TheClient isResponse
    linkCarries l TheClient (if asked > 0 && answers == 0 then Just 0 else Nothing)
  -- the first is lost as it is sent
  lost <- maybe 0 taTooLarge . lookup TheClient <$> tallies l
  asked <- sentBy TheServer isChallenge
  ok <- finished r [(0, kib 60)] (ip 1)
  pure (counterexample ("lost, challenges " ++ show (lost, asked)) (lost > 0 .&&. asked > 1) .&&. ok)

-- | A packet of 400 octets from a new address: the challenge of 1200 that
-- answers it takes all that may be sent there, so there is no PTO to wait
-- for. The answer comes from the old address, and the new one is proved:
-- a PTO again, or a challenge lost on its way would never be missed. With
-- no larger size to look for, nothing is sent in that step that would set
-- the timer by itself. The model beside the server is asked the same.
provedElsewhere :: Property
provedElsewhere = ioProperty $ do
  l <- start defaultSetup { suMaxDatagram = 1200 }
  flush l
  (keys, phase) <- clientOneRtt l
  ConnectionId sid <- connPeerId <$> connOf l TheClient
  -- nothing the server sends after is delivered: it acknowledges packets
  -- the client never sent, which would close, and free the key used here
  let sealed pn fs = sealOneRtt keys phase sid pn (encodeFrames fs)
      from a pn fs = do
        d <- sealed pn fs
        answersIn l d [ b | PathResponse b <- fs ]
        (,) (B.length d) <$> deliverOuts l TheServer (a, d)
      timer = R.lossTimer . connRecovery <$> connOf l TheServer
  empty <- B.length <$> sealed 101 [Ping]
  (size, _) <- from (ip 1) 101 [Ping, Padding (400 - empty)]
  asked <- timer
  recs <- records l
  let challenges = [ (B.length (rBytes rec'), b) | rec' <- recs, rFrom rec' == TheServer, pathRemote (rPath rec') == ip 1
                                                 , p <- rPkts rec', PathChallenge b <- fromMaybe [] (pkFrames p) ]
  outs <- concat <$> mapM (\(pn, (_, b)) -> snd <$> from (ip 0) pn [PathResponse b]) (zip [102 ..] challenges)
  proved <- timer
  ps <- linkProblems l
  _ <- shutdown l
  pure $ conjoin
    [ size === 400
    , counterexample "one challenge, in all there is" (map fst challenges === [1200])
    , counterexample "no timer at the limit" (asked === Nothing)
    , counterexample "proved" ([ pathRemote p | PathValidated p <- outs ] === [ip 1])
    , counterexample "a timer once proved" (proved =/= Nothing)
    , counterexample (unlines ps) (null ps) ]

-- | Copies from six addresses, then the client's own change.
crowd :: Property
crowd = ioProperty $ do
  r <- begin (over 1 steady)
  let l = runLink r
  taken <- newIORef 0
  transfer r 0 (kib 200) $ \n _ -> do
    k <- readIORef taken
    waiting <- queued l TheServer
    when (n >= 40 && k < 6) $ forM_ (take 1 waiting) $ \d -> writeIORef taken (k + 1) >> spoof (runFlush r) l (ip (20 + k)) d
    when (k == 6) $ writeIORef taken 7 >> rebind l (ip 1)
  k <- readIORef taken
  ok <- finished r [(0, kib 200)] (ip 1)
  pure (counterexample "copies" (k === 7) .&&. ok)

-- | Everything to the client lost for 60 s from the middle of a
-- transfer, its address having changed just before: no stream data after
-- the validations fail, one challenge at a time, and the transfer done
-- once it is heard again.
goneAndBack :: Property
goneAndBack = ioProperty $ do
  r <- begin (over 1 steady)
  let l = runLink r
  cmd r TheClient (Put (StreamId (clientBidi 0)) (payload (clientBidi 0) (kib 60)) True)
  flushWith (runFlush r) { fStop = Just (const ((> 30) . length <$> records l)) } l
  rebind l (ip 1)
  -- one datagram from the new address, then silence both ways
  waiting <- held l TheServer
  forM_ (take 1 waiting) (spoof (runFlush r) l (ip 1))
  rebind l (ip 2)
  begun' <- linkNow l
  flushWith (runFlush r) { fDrop = const True, fStop = Just (fmap (>= later begun' 60000) . linkNow) } l
  recs <- records l
  let after' = [ rec' | rec' <- recs, rFrom rec' == TheServer, rTime rec' > later begun' 5000 ]
      frames = concat [ fromMaybe [] (pkFrames p) | rec' <- after', p <- rPkts rec' ]
  settle r
  state <- connState <$> connOf l TheServer
  ok <- finished r [(0, kib 60)] (ip 2)
  pure $ conjoin
    [ counterexample "still there" (state === Confirmed)
    , counterexample "after 5 s of silence" (frames =/= [] .&&. [ f | f <- frames, notAsking f ] === [])
    , counterexample (show (map (B.length . rBytes) after')) (length after' <= 10)
    , ok ]
  where
    notAsking f = case f of
      PathChallenge _ -> False
      Padding _ -> False
      _ -> True
