{-# LANGUAGE OverloadedStrings #-}
-- | Streams between two shells (docs/quic-design.md, part 3d-i): a test
-- application ('App') above each, over the link, with real packet
-- protection and the shell's reused receive buffer. Every test ends
-- with the link's invariants ('linkOk'), among them flow control seen
-- from the wire ('streamLimitProblems'), which has its own test here on
-- records made up for it.
module StreamShellTests
  ( streamShellTests
    -- * For the tests in other modules
  , Run(..)
  , allEnded
  , appOf
  , cmd
  , running
  , clientBidi
  , serverUni
  , settle
  ) where

import Control.Monad (forM_, replicateM_)
import Data.List (isInfixOf, sort)
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Word (Word64)
import App
import Harness
import LinkFaults (Tally(..))
import LossyLinkTests (firstFailure, fixedSeeds, onLossyLink)
import StreamCheck
import Hyperdrive.QUIC.Connection (Conn, connCredit, connMentions, connPathMtu, connRole)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..))
import Hyperdrive.QUIC.PathMtu (PathMtu(..))
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time (milliseconds, since)
import Hyperdrive.QUIC.TransportParameters (Role(..), TransportParameters(..))
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

streamShellTests :: TestTree
streamShellTests = testGroup "Streams between two shells (step 3, part 3d-i)"
  [ testProperty "the wire check, on made-up records: each limit mapped, raises read in order, the connection's, a reset's final size, stream counts, nothing after a reset, BLOCKED values, a unidirectional stream's direction" (once wireCheck)
  , testProperty "the client's streams echoed: every octet back once and in order, every stream freed at both ends, all credit back" (withMaxSuccess 3 (noShrinking echoes))
  , testProperty "both roles open: the client's streams echoed, each side's unidirectional streams read" (once bothOpen)
  , testProperty "sockets that refuse large datagrams: the search passes over them; a path that shrinks falls to 1200" (once sockets)
  , testProperty "windows of every size apart: on the wire, no frame past a limit, one STREAM_DATA_BLOCKED a limit, credit at half" (once asymmetric)
  , testProperty "250 streams against 100: held, then opened as MAX_STREAMS comes, all echoed" (once manyStreams)
  , testProperty "reordered and duplicated: the echoes exact" (once reordered)
  , testProperty "a reset each way mid-transfer and a STOP_SENDING each way: the codes arrive, the streams freed" (once resetsAndStops)
  , testProperty "the peer's unidirectional streams: 8 at once, a ninth after MAX_STREAMS" (once peerUnidirectional)
  , testGroup "the same on a lossy link, three seeds each (step 4, part 4d-iii)"
      [ testProperty "the client's streams echoed, every octet acknowledged" (once (onSeeds lossyEchoes))
      , testProperty "both roles open" (once (onSeeds lossyBothOpen))
      , testProperty "windows of every size apart" (once (onSeeds lossyAsymmetric))
      , testProperty "250 streams against 100" (once (onSeeds lossyManyStreams))
      , testProperty "delivered in reverse, 16 at a time, as well" (once (onSeeds lossyReordered))
      , testProperty "a reset each way mid-transfer and a STOP_SENDING each way" (once (onSeeds lossyResetsAndStops))
      , testProperty "the peer's unidirectional streams: 9 against 8" (once (onSeeds lossyPeerUnidirectional))
      ]
  ]

------------------------------------------------------------------------
-- Running two applications over the link

data Run = Run
  { runLink  :: Link
  , runApps  :: M.Map End (IORef App)
  , runFlush :: Flush
  }

-- | A link with an application at each side, the handshake done.
running :: Setup -> Behaviour -> Behaviour -> Int -> IO Run
running su serverB clientB chunk = do
  l <- start su
  sa <- newIORef (newApp Server serverB chunk)
  ca <- newIORef (newApp Client clientB chunk)
  let apps = M.fromList [(TheServer, sa), (TheClient, ca)]
      app e outs = atomicModifyIORef' (apps M.! e) (step (Outputs outs))
      f = defaultFlush { fApp = app, fBound = 50000 }
  flushWith f l
  pure (Run l apps f)

-- | A command to a side's application, its inputs fed.
cmd :: Run -> End -> Command -> IO ()
cmd r e c = atomicModifyIORef' (runApps r M.! e) (step (Command c)) >>= feedInputs (runFlush r) (runLink r) e

settle :: Run -> IO ()
settle r = flushWith (runFlush r) (runLink r)

appOf :: Run -> End -> IO App
appOf r e = readIORef (runApps r M.! e)


clientBidi, clientUni, serverUni :: Int -> Word64
clientBidi i = 4 * fromIntegral i
clientUni i = 4 * fromIntegral i + 2
serverUni i = 4 * fromIntegral i + 3

-- | The streams a connection still names, of those given.
unfreed :: Conn -> [Word64] -> [(Word64, [String])]
unfreed c sids = [ (sid, ms) | sid <- sids, let ms = connMentions sid c, not (null ms) ]

-- | Both connections: every stream given freed, all credit given back,
-- no misuse at either application.
allEnded :: Run -> [Word64] -> IO Property
allEnded r sids = do
  sc <- connOf (runLink r) TheServer
  cc <- connOf (runLink r) TheClient
  sa <- appOf r TheServer
  ca <- appOf r TheClient
  let credit c = let (got, _, credited) = connCredit c
                 in counterexample (show (connRole c) ++ "'s credit (received, credited)") (got === credited)
  pure $ conjoin
    [ counterexample "the server still names" (unfreed sc sids === [])
    , counterexample "the client still names" (unfreed cc sids === [])
    , credit sc, credit cc
    , counterexample "misuses (server, client)" ((misuses sa, misuses ca) === ([], [])) ]

received :: App -> Word64 -> ByteString
received a sid = maybe B.empty slReceived (streamLog (StreamId sid) a)



-- | The frames a side sent, in order.
framesFrom :: Link -> End -> IO [Frame]
framesFrom l e = (\rs -> [ f | r <- rs, rFrom r == e, p <- rPkts r, Just fs <- [pkFrames p], f <- fs ]) <$> records l

-- | Stream parameters: max_data, bidi_local, bidi_remote, uni.
params :: Word64 -> Word64 -> Word64 -> Word64 -> TransportParameters
params md bl br u = (csParameters defaultConnSettings)
  { tpInitialMaxData = md, tpInitialMaxStreamDataBidiLocal = bl
  , tpInitialMaxStreamDataBidiRemote = br, tpInitialMaxStreamDataUni = u }


------------------------------------------------------------------------
-- The wire check

wireCheck :: Property
wireCheck =
  let sp = params (kib 64) (kib 24) (kib 16) (kib 8)
      cp = params (kib 48) (kib 20) (kib 12) (kib 6)
      rec' e fs = (e, [Pkt ApplicationSpace (Just 0) (Just fs)])
      check = streamLimitProblems sp cp
      stream sid off n = Stream sid off (B.replicate n 0) False
      flagged rs = counterexample (show rs) (not (null (check rs)))
      clean rs = counterexample (show rs) (check rs === [])
      four = [ stream (4 * i) 0 (kib 16) | i <- [0 .. 3] ]
      -- defaultConnSettings' stream counts: 100 bidirectional, 8 unidirectional
      countOf = tpInitialMaxStreamsBidi sp
  in conjoin
       [ counterexample "the client's stream: the server's bidi_remote" $
           clean [rec' TheClient [stream 0 0 (kib 16)]] .&&. flagged [rec' TheClient [stream 0 0 (kib 16 + 1)]]
       , counterexample "the server on the client's stream: the client's bidi_local, not its bidi_remote" $
           clean [rec' TheServer [stream 0 0 (kib 20)]] .&&. flagged [rec' TheServer [stream 0 0 (kib 20 + 1)]]
       , counterexample "the server's own stream: the client's bidi_remote" $
           clean [rec' TheServer [stream 1 0 (kib 12)]] .&&. flagged [rec' TheServer [stream 1 0 (kib 12 + 1)]]
       , counterexample "unidirectional: the receiver's uni" $
           clean [rec' TheClient [stream 2 0 (kib 8)]] .&&. flagged [rec' TheClient [stream 2 0 (kib 8 + 1)]]
           .&&. clean [rec' TheServer [stream 3 0 (kib 6)]] .&&. flagged [rec' TheServer [stream 3 0 (kib 6 + 1)]]
       , counterexample "no STREAM on a unidirectional stream from the side that did not open it" $
           flagged [rec' TheServer [stream 2 0 1]] .&&. flagged [rec' TheClient [stream 3 0 1]]
       , counterexample "a raise sent before the frame counts, one sent after does not" $
           clean [rec' TheServer [MaxStreamData 0 (kib 20)], rec' TheClient [stream 0 (kib 16) (kib 4)]]
           .&&. flagged [rec' TheClient [stream 0 (kib 16) (kib 4)], rec' TheServer [MaxStreamData 0 (kib 20)]]
       , counterexample "a raise for another stream, or by the sender, does not count" $
           flagged [rec' TheServer [MaxStreamData 4 (kib 20)], rec' TheClient [stream 0 0 (kib 17)]]
           .&&. flagged [rec' TheClient [MaxStreamData 0 (kib 20)], rec' TheClient [stream 0 0 (kib 17)]]
       , counterexample "the connection: the sum of the streams' largest offsets, raised by MAX_DATA" $
           clean [rec' TheClient four]
           .&&. flagged [rec' TheClient (four ++ [stream 16 0 1])]
           .&&. clean [rec' TheServer [MaxData (kib 65)], rec' TheClient (four ++ [stream 16 0 1])]
           .&&. clean [rec' TheClient (four ++ [stream 0 0 (kib 16)])]
       , counterexample "a RESET_STREAM's final size: where the STREAM frames reached" $
           clean [rec' TheClient [stream 0 0 (kib 16), ResetStream 0 1 (kib 16)]]
           .&&. flagged [rec' TheClient [stream 0 0 (kib 16), ResetStream 0 1 (kib 16 + 1)]]
           .&&. flagged [rec' TheClient [stream 0 0 (kib 4), ResetStream 0 1 (kib 3)]]
           .&&. flagged [rec' TheClient [stream 0 0 (kib 4), ResetStream 0 1 (kib 5)]]
           .&&. clean [rec' TheClient [ResetStream 0 1 0]]
       , counterexample "nothing on a stream after the sender's RESET_STREAM but the peer's frames" $
           flagged [rec' TheClient [ResetStream 0 1 0], rec' TheClient [stream 0 0 1]]
           .&&. flagged [rec' TheClient [ResetStream 0 1 0, StreamDataBlocked 0 (kib 16)]]
           .&&. clean [rec' TheClient [ResetStream 0 1 0], rec' TheServer [stream 0 0 1]]
       , counterexample "stream counts: the sender's streams within the receiver's, raised by MAX_STREAMS" $
           clean [rec' TheClient [stream (4 * (countOf - 1)) 0 1]]
           .&&. flagged [rec' TheClient [stream (4 * countOf) 0 1]]
           .&&. flagged [rec' TheClient [ResetStream (4 * countOf) 1 0]]
           .&&. flagged [rec' TheClient [StreamDataBlocked (4 * countOf) (kib 16)]]
           .&&. clean [rec' TheServer [MaxStreams Bidirectional (countOf + 1)], rec' TheClient [stream (4 * countOf) 0 1]]
           .&&. flagged [rec' TheClient [stream (4 * countOf) 0 1], rec' TheServer [MaxStreams Bidirectional (countOf + 1)]]
           .&&. clean [rec' TheClient [stream (4 * tpInitialMaxStreamsUni sp - 2) 0 1]]
           .&&. flagged [rec' TheClient [stream (4 * tpInitialMaxStreamsUni sp + 2) 0 1]]
           .&&. clean [rec' TheServer [stream (4 * countOf) 0 1]]
       , counterexample "BLOCKED frames at a limit the receiver sent" $
           clean [rec' TheClient [StreamDataBlocked 0 (kib 16), DataBlocked (kib 64), StreamsBlocked Bidirectional countOf]]
           .&&. flagged [rec' TheClient [StreamDataBlocked 0 (kib 16 + 1)]]
           .&&. flagged [rec' TheClient [DataBlocked (kib 64 + 1)]]
           .&&. flagged [rec' TheClient [StreamDataBlocked 0 (kib 10)]]
           .&&. flagged [rec' TheClient [DataBlocked (kib 10)]]
           .&&. flagged [rec' TheClient [StreamsBlocked Bidirectional (countOf + 1)]]
           .&&. clean [rec' TheServer [MaxStreamData 0 (kib 40), MaxData (kib 90), MaxStreams Bidirectional 200]
                      , rec' TheClient [StreamDataBlocked 0 (kib 40), DataBlocked (kib 90), StreamsBlocked Bidirectional 200]]
           .&&. flagged [rec' TheServer [MaxStreamData 4 (kib 40)], rec' TheClient [StreamDataBlocked 0 (kib 40)]]
       , counterexample "no raise below the sender's last for the same limit (Fable's audit of part 3d, L4)" $
           clean [rec' TheServer [MaxStreamData 0 (kib 40), MaxStreamData 0 (kib 40), MaxData (kib 90), MaxStreams Bidirectional 200]]
           .&&. flagged [rec' TheServer [MaxStreamData 0 (kib 40), MaxStreamData 0 (kib 30)]]
           .&&. flagged [rec' TheServer [MaxData (kib 90), MaxData (kib 80)]]
           .&&. flagged [rec' TheServer [MaxStreams Bidirectional 200, MaxStreams Bidirectional 150]]
           .&&. clean [rec' TheServer [MaxStreamData 0 (kib 40)], rec' TheClient [MaxStreamData 0 (kib 30)]]
       ]

------------------------------------------------------------------------
-- Echoes

-- | 40 of the client's streams of 0 to 200 KiB, sent in pieces of a
-- random size, echoed: each opened at the server once, in order, and
-- every octet the client sent acknowledged to it.
echoes :: Property
echoes = forAll (vectorOf 40 (choose (0, kib 200))) $ \sizes -> forAll (choose (1000, 70000)) $ \chunk -> forAll (elements [1200, 1472]) $ \largest -> ioProperty $ do
  r <- running defaultSetup { suMaxDatagram = largest } Echo Echo chunk
  let sent = zip (map clientBidi [0 .. 39]) sizes
  forM_ sent $ \(sid, n) -> cmd r TheClient (Put (StreamId sid) (payload sid n) True)
  settle r
  ca <- appOf r TheClient
  opened <- (\os -> [ sid | StreamOpened (StreamId sid) <- os ]) <$> outputsOf (runLink r) TheServer
  let acked = [ (sid, n, maybe 0 slAcknowledged (streamLog (StreamId sid) ca)) | (sid, n) <- sent ]
      finished = [ (sid, maybe 0 slFinished (streamLog (StreamId sid) ca)) | (sid, _) <- sent ]
  ended <- allEnded r (map fst sent)
  found <- mapM (fmap (pmSize . connPathMtu) . connOf (runLink r)) [TheServer, TheClient]
  linked <- linkOk (runLink r)
  pure $ conjoin
    [ counterexample "echoes wrong (stream, octets back)" (wrongEchoes ca sent === [])
    , counterexample "opened at the server" (opened === map fst sent)
    , counterexample "acknowledged (stream, sent, told)" ([ x | x@(_, n, a) <- acked, n /= a ] === [])
    , counterexample "finished, each once (stream, told)" ([ x | x@(_, k) <- finished, k /= 1 ] === [])
    , counterexample "each path's MTU, up to what a side may send" (found === [largest, largest])
    , ended, linked ]

-- | The client's streams echoed; each side opens unidirectional
-- streams, which the other reads. (A server opens no bidirectional
-- stream: RFC 9114 Section 6.1, 'ServerBidirectional'.)
bothOpen :: Property
bothOpen = ioProperty $ do
  r <- running defaultSetup Echo Echo 16384
  let bidi = [ (clientBidi i, kib 30 + i) | i <- [0 .. 19] ]
      cUni = [ (clientUni i, kib 10 + i) | i <- [0 .. 7] ]
      sUni = [ (serverUni i, kib 12 + i) | i <- [0 .. 7] ]
  forM_ bidi $ \(sid, n) -> cmd r TheClient (Put (StreamId sid) (payload sid n) True)
  forM_ cUni $ \(sid, n) -> cmd r TheClient (Put (StreamId sid) (payload sid n) True)
  forM_ sUni $ \(sid, n) -> cmd r TheServer (Put (StreamId sid) (payload sid n) True)
  settle r
  sa <- appOf r TheServer
  ca <- appOf r TheClient
  ended <- allEnded r (map fst (bidi ++ cUni ++ sUni))
  sizes <- mapM (fmap (pmSize . connPathMtu) . connOf (runLink r)) [TheServer, TheClient]
  linked <- linkOk (runLink r)
  pure $ conjoin
    [ counterexample "echoes" (wrongEchoes ca bidi === [])
    , counterexample "the client's unidirectional streams, at the server" (wrongEchoes sa cUni === [])
    , counterexample "the server's, at the client" (wrongEchoes ca sUni === [])
    , counterexample "each path's MTU found, by a probe (step 4, part 4e-i)" (sizes === [1472, 1472])
    , ended, linked ]

-- | Sockets that refuse datagrams over 1300 octets from the start, then
-- over 1200 in the middle of a transfer (step 4, part 4e-ii): the search
-- passes over the sizes refused and finds 1252, at once and with nothing
-- lost; then each side falls to 1200, and what the refused datagrams
-- carried arrives.
sockets :: Property
sockets = ioProperty $ do
  r <- running defaultSetup Echo Echo 16384
  let l = runLink r
      both n = mapM_ (\e -> socketTakes l e (Just n)) [TheServer, TheClient]
      sizesNow = mapM (fmap (pmSize . connPathMtu) . connOf l) [TheServer, TheClient]
      first = [ (clientBidi i, kib 60) | i <- [0 .. 3] ]
      second = [ (clientBidi i, kib 60) | i <- [4 .. 7] ]
      put = mapM_ (\(sid, n) -> cmd r TheClient (Put (StreamId sid) (payload sid n) True))
      refusals = length . filter (> 1200) . map (B.length . rBytes) <$> records l
  both 1300
  put first
  settle r
  found <- sizesNow
  both 1200
  before <- refusals
  put second
  settle r
  after <- refusals
  fallen <- sizesNow
  ca <- appOf r TheClient
  ended <- allEnded r (map fst (first ++ second))
  linked <- linkOk l
  pure $ conjoin
    [ counterexample "found" (found === [1252, 1252])
    , counterexample "refused once it shrank" (property (after > before))
    , counterexample "fallen" (fallen === [1200, 1200])
    , counterexample "echoes" (wrongEchoes ca (first ++ second) === [])
    , ended, linked ]

------------------------------------------------------------------------
-- Windows

-- | Every window a different size, below Q9's 1 MiB room. (a) The
-- server a slow sink, its connection window (32 KiB) under the sum of
-- its stream windows (16 + 16 + 8): the client's streams stop at the
-- server's limits, the connection's first, until it consumes; (b) the
-- server an echo: its data on the client's stream stops at the
-- client's bidi_local. On the wire: no frame past a limit ('linkOk');
-- each stream's STREAM frames reach its window exactly before its
-- first STREAM_DATA_BLOCKED; in (a), the wire check's comparisons
-- exact on these records (each of the server's limits one lower, and a
-- STREAM frame is flagged; in (b) the client's first raise is sent
-- before the server reaches its window, so only the BLOCKED value
-- would be); one STREAM_DATA_BLOCKED or DATA_BLOCKED a limit, and
-- each MAX_STREAM_DATA or MAX_DATA at least half the window past the
-- one before (D6), the first of the echo's as soon as half is
-- consumed. Not 'StreamWritable''s silence: the room is ours, not the
-- peer's (R12; Fable's review, L8).
asymmetric :: Property
asymmetric = ioProperty $ do
  let sp = params (kib 32) (kib 24) (kib 16) (kib 8)
      cp = params (kib 48) (kib 20) (kib 12) (kib 6)
      su = defaultSetup { suParams = (Just sp, Just cp) }
  -- (a)
  r <- running su SlowSink Echo 8192
  let sent = [(0, kib 100), (4, kib 70), (2, kib 30)]
  forM_ sent $ \(sid, n) -> cmd r TheClient (Put (StreamId sid) (payload sid n) True)
  settle r
  before <- appOf r TheServer
  let heldBack = [ (sid, B.length (received before sid)) | (sid, _) <- sent ]
  replicateM_ 40 $ do
    forM_ sent $ \(sid, _) -> cmd r TheServer (Consume (StreamId sid))
    settle r
  sa <- appOf r TheServer
  endedA <- allEnded r (map fst sent)
  blockedA <- framesFrom (runLink r) TheClient
  raisesA <- framesFrom (runLink r) TheServer
  recsA <- records (runLink r)
  linkedA <- linkOk (runLink r)
  -- the wire check is part of linkOk: a frame past every limit, made up
  modifyIORef (lRecs (runLink r)) (Rec TheClient t0 0 B.empty [Pkt ApplicationSpace (Just 0) (Just [Stream 0 (kib (kib 1024)) "x" False])] clientPath :)
  madeUp <- linkProblems (runLink r)
  -- (b)
  r' <- running su Echo Echo 8192
  cmd r' TheClient (Put (StreamId 0) (payload 0 (kib 100)) True)
  settle r'
  ca <- appOf r' TheClient
  endedB <- allEnded r' [0]
  blockedB <- framesFrom (runLink r') TheServer
  raisesB <- framesFrom (runLink r') TheClient
  linkedB <- linkOk (runLink r')
  let repeated xs = [ (x, n) | (x, n) <- M.toList (M.fromListWith (+) [ (x, 1 :: Int) | x <- xs ]), n > 1 ]
      streamBlocks fs = [ (sid, v) | StreamDataBlocked sid v <- fs ]
      dataBlocks fs = [ v | DataBlocked v <- fs ]
      -- the raises, at least one, each at least half the window past
      -- the one before
      streamRaises sid fs = [ v | MaxStreamData s v <- fs, s == sid ]
      connRaises fs = [ v | MaxData v <- fs ]
      -- a limit one lower than sent, and the wire check flags a STREAM
      -- frame that reached it
      edge s c rs = let ps = streamLimitProblems s c [ (rFrom d, rPkts d) | d <- rs ]
                    in counterexample (unlines ps) (property (any ("'s STREAM on stream" `isInfixOf`) ps))
      -- the largest end of a stream's STREAM frames before the sender's
      -- first STREAM_DATA_BLOCKED on it
      reachedBefore sid fs = maximum (0 : [ off + fromIntegral (B.length d) | Stream s off d _ <- takeWhile (not . blockedOn sid) fs, s == sid ])
      firstBlocked sid fs = case [ v | StreamDataBlocked s v <- fs, s == sid ] of
        v : _ -> v
        [] -> 0
      blockedOn sid f = case f of
        StreamDataBlocked s _ -> s == sid
        _ -> False
      firstAtMost bound vs = counterexample (show vs) $ case vs of
        v : _ -> v <= bound
        [] -> False
  pure $ conjoin
    [ counterexample "held at the server's limits before it consumed: the connection's, no stream past its own"
        (sum (map snd heldBack) === kib 32 .&&. conjoin [ counterexample (show sid) (property (n <= w)) | ((sid, n), w) <- zip heldBack [kib 16, kib 16, kib 8] ])
    , counterexample "all arrived" (wrongEchoes sa sent === [])
    , counterexample "STREAM_DATA_BLOCKED or DATA_BLOCKED repeated (limit, times)"
        (repeated (streamBlocks blockedA) === [] .&&. repeated (streamBlocks blockedB) === [] .&&. repeated (dataBlocks blockedA) === [])
    , counterexample "blocked on the connection" (property (not (null (dataBlocks blockedA))))
    , counterexample "blocked on stream 0, both ways" (0 `elem` map fst (streamBlocks blockedA) .&&. (0 `elem` map fst (streamBlocks blockedB)))
    , counterexample "MAX_STREAM_DATA and MAX_DATA steps" (halfSteps (kib 16) (streamRaises 0 raisesA) .&&. halfSteps (kib 16) (streamRaises 4 raisesA)
                                                           .&&. halfSteps (kib 8) (streamRaises 2 raisesA) .&&. halfSteps (kib 32) (connRaises raisesA)
                                                           .&&. halfSteps (kib 20) (streamRaises 0 raisesB) .&&. halfSteps (kib 48) (connRaises raisesB))
    , counterexample "the echo's first raises, once half is consumed and one packet's more"
        (counterexample "MAX_STREAM_DATA" (firstAtMost (kib 30 + 1500) (streamRaises 0 raisesB))
         .&&. counterexample "MAX_DATA" (firstAtMost (kib 72 + 1500) (connRaises raisesB)))
    -- each stream's first STREAM_DATA_BLOCKED at the limit its data
    -- reached: from part 4c the window can hold the frame at a first
    -- limit until a raise makes it untrue (stream 4 at 40 KiB, not its
    -- first 16), so the limit is the frame's own
    , counterexample "each window reached exactly before STREAM_DATA_BLOCKED"
        ([ reachedBefore sid blockedA | sid <- [0, 4, 2] ] === [ firstBlocked sid blockedA | sid <- [0, 4, 2] ]
         .&&. [ firstBlocked sid blockedA | sid <- [0, 2] ] === [kib 16, kib 8]
         .&&. reachedBefore 0 blockedB === kib 20)
    , counterexample "the wire check exact on (a)'s records: the server's connection window, bidi_remote and uni, one lower"
        (edge sp { tpInitialMaxData = kib 32 - 1 } cp recsA .&&. edge sp { tpInitialMaxStreamDataBidiRemote = kib 16 - 1 } cp recsA
         .&&. edge sp { tpInitialMaxStreamDataUni = kib 8 - 1 } cp recsA)
    , counterexample "linkOk flags a made-up frame past the limits" (property (not (null madeUp)))
    , counterexample "the echo back through the client's bidi_local" (wrongEchoes ca [(0, kib 100)] === [])
    , endedA, endedB, linkedA, linkedB ]

------------------------------------------------------------------------
-- Stream limits

-- | 250 of the client's streams of 1 KiB, in turn, against the server's
-- 100: those past the limit held until MAX_STREAMS, all echoed.
manyStreams :: Property
manyStreams = ioProperty $ do
  r <- running defaultSetup Echo Echo 16384
  let sent = [ (clientBidi i, 1024) | i <- [0 .. 249] ]
  forM_ sent $ \(sid, n) -> cmd r TheClient (Put (StreamId sid) (payload sid n) True)
  settle r
  ca <- appOf r TheClient
  limits <- (\os -> [ n | PeerStreamLimit Bidirectional n <- os ]) <$> outputsOf (runLink r) TheClient
  raised <- (\fs -> [ n | MaxStreams Bidirectional n <- fs ]) <$> framesFrom (runLink r) TheServer
  ended <- allEnded r (map fst sent)
  linked <- linkOk (runLink r)
  pure $ conjoin
    [ counterexample "echoes" (wrongEchoes ca sent === [])
    , counterexample "the limits the client was told" (take 1 limits === [100] .&&. property (maximum (0 : limits) >= 250))
    , counterexample "MAX_STREAMS sent" (property (maximum (0 : raised) >= 250))
    , ended, linked ]

-- | What is in flight delivered in reverse, 64 datagrams at a time (of
-- both directions together), and every third delivery again 40
-- deliveries later, after the packets that followed it: the echoes
-- exact. Not a whole burst reversed: Section 17.1 lets a sender use a
-- one-octet packet number up to 127 past the largest acknowledged, and
-- a packet 128 or more behind the largest received cannot be recovered
-- from it; before step 4 nothing lost is resent. Fable measured it
-- (review of 3d-i, M5): reversed 120 at a time, nothing lost; 128, one
-- packet each way; 200, 73. Each copy is rejected as a duplicate
-- (Section 12.3), or, if more than 128 behind, undecryptable: one each
-- way here, 24 with copies 100 later, none with copies made at once
-- (Fable's review of the fixes, M2), so at least one shows the copies
-- were late. The bound is read from the deliveries rather than fixed:
-- every undecryptable copy is a 1-RTT packet that reached its receiver
-- 127 or more behind the largest it had been given, which a one-octet
-- packet number cannot reach (RFC 9000 Appendix A.3); one sent with a
-- two-octet number is recovered, so not every such packet is lost
-- (Fable's audit of part 3d, L3; the count moves when step 4 changes
-- packetisation).
reordered :: Property
reordered = ioProperty $ do
  r <- running defaultSetup Echo Echo 16384
  let sent = [ (clientBidi i, kib 50 + 17 * i) | i <- [0 .. 9] ]
      r' = r { runFlush = (runFlush r) { fOrder = reverseEach 64, fDup = \n -> n `mod` 3 == 0, fLate = 40 } }
      reverseEach n xs = if null xs then [] else reverse (take n xs) ++ reverseEach n (drop n xs)
  before <- length <$> records (runLink r)
  forM_ sent $ \(sid, n) -> cmd r' TheClient (Put (StreamId sid) (payload sid n) True)
  settle r'
  after <- length <$> records (runLink r)
  ca <- appOf r TheClient
  drops <- concat <$> mapM (\e -> (\os -> [ d | Dropped d <- os ]) <$> outputsOf (runLink r) e) [TheServer, TheClient]
  recs <- records (runLink r)
  deliveries <- delivered (runLink r)
  let numberOf = M.fromList [ (rBytes x, n) | x <- recs, Pkt ApplicationSpace (Just n) _ <- rPkts x ]
      tooLate = go M.empty deliveries
        where
          go _ [] = 0 :: Int
          go seen ((e, d) : rest) = case M.lookup d numberOf of
            Nothing -> go seen rest
            Just n -> let top = M.lookup e seen
                          late = maybe False (\t -> n + 127 <= t) top
                      in (if late then 1 else 0) + go (M.insertWith max e n seen) rest
      copies = length [ k | k <- [0 .. after - before - 1], k `mod` 3 == 0 ]
      rejected = length (filter (== DuplicatePacket) drops)
      undecryptable = length (filter (== Undecryptable) drops)
  ended <- allEnded r (map fst sent)
  linked <- linkOk (runLink r)
  pure $ conjoin
    [ counterexample "echoes" (wrongEchoes ca sent === [])
    , counterexample ("copies " ++ show copies ++ ", rejected as duplicates " ++ show rejected ++ ", undecryptable " ++ show undecryptable
                      ++ ", delivered out of a one-octet number's reach " ++ show tooLate)
        (property (copies > 100 && rejected + undecryptable >= copies && undecryptable >= 1 && undecryptable <= tooLate))
    , ended, linked ]

------------------------------------------------------------------------
-- Resets and STOP_SENDING

-- | Four of the client's streams, open at both ends (1 KiB each,
-- echoed), then 199 KiB more on each, part way across:
-- 0 reset by the client (the server's echo answers with its own reset);
-- 4's echo reset by the server; 8 stopped by the client (the server's
-- part reset with the code, R4); 12 stopped by the server (the
-- client's part reset with it, and the server answers the reset). The
-- ten datagrams delivered before them, part way, are all the client's.
-- The client then ends 4 and 8, which reach the server whole. Windows of
-- 32 KiB, so the transfers are still part way when the resets and
-- stops come. On the wire ('linkOk'): each RESET_STREAM's final size
-- the largest offset its STREAM frames reached, and none after it.
resetsAndStops :: Property
resetsAndStops = ioProperty $ do
  let small = params (kib 1024) (kib 32) (kib 32) (kib 4)
  r <- running defaultSetup { suParams = (Just small, Just small) } Echo Echo 16384
  let sids = [0, 4, 8, 12]
  forM_ sids $ \sid -> cmd r TheClient (Put (StreamId sid) (B.take 1024 (payload sid (kib 200))) False)
  settle r
  forM_ sids $ \sid -> cmd r TheClient (Put (StreamId sid) (B.drop 1024 (payload sid (kib 200))) False)
  replicateM_ 10 (deliverNext (runFlush r) (runLink r))
  cmd r TheClient (Reset (StreamId 0) 7)
  cmd r TheServer (Reset (StreamId 4) 9)
  cmd r TheClient (Stop (StreamId 8) 11)
  cmd r TheServer (Stop (StreamId 12) 13)
  settle r
  cmd r TheClient (Put (StreamId 4) B.empty True)
  cmd r TheClient (Put (StreamId 8) B.empty True)
  settle r
  sa <- appOf r TheServer
  ca <- appOf r TheClient
  finals <- (\fs -> [ final | ResetStream 0 _ final <- fs ]) <$> framesFrom (runLink r) TheClient
  let lg a sid = streamLog (StreamId sid) a
      resetBy a sid = lg a sid >>= slResetByPeer
      stopBy a sid = lg a sid >>= slStopByPeer
  ended <- allEnded r sids
  linked <- linkOk (runLink r)
  pure $ conjoin
    [ counterexample "0: the client's reset at the server, the server's answer at the client" ((resetBy sa 0, resetBy ca 0) === (Just 7, Just 0))
    , counterexample "4: the server's reset at the client" (resetBy ca 4 === Just 9)
    , counterexample "8: the client's STOP_SENDING at the server, its code on the server's reset" ((stopBy sa 8, resetBy ca 8) === (Just 11, Just 11))
    , counterexample "12: the server's STOP_SENDING at the client, its code on the client's reset" ((stopBy ca 12, resetBy sa 12) === (Just 13, Just 13))
    , counterexample "a partial transfer" (property (all (\sid -> B.length (received sa sid) < kib 200) [0, 12]))
    , counterexample "4 and 8 whole at the server" (wrongEchoes sa [(4, kib 200), (8, kib 200)] === [])
    , counterexample "the client's reset of 0 after some of the 199 KiB" (counterexample (show finals) (property (all (> 1024) finals && length finals == 1)))
    , ended, linked ]

------------------------------------------------------------------------
-- The peer's unidirectional streams

-- | The server opens 9 unidirectional streams of 10 KiB against the
-- client's 8: the ninth waits for the client's MAX_STREAMS, sent once
-- a stream is freed.
peerUnidirectional :: Property
peerUnidirectional = ioProperty $ do
  r <- running defaultSetup Echo Echo 16384
  let sent = [ (serverUni i, kib 10) | i <- [0 .. 8] ]
  forM_ sent $ \(sid, n) -> cmd r TheServer (Put (StreamId sid) (payload sid n) True)
  settle r
  ca <- appOf r TheClient
  limits <- (\os -> [ n | PeerStreamLimit Unidirectional n <- os ]) <$> outputsOf (runLink r) TheServer
  raised <- (\fs -> [ n | MaxStreams Unidirectional n <- fs ]) <$> framesFrom (runLink r) TheClient
  ended <- allEnded r (map fst sent)
  linked <- linkOk (runLink r)
  pure $ conjoin
    [ counterexample "all read" (wrongEchoes ca sent === [])
    , counterexample "the server told 8, then more" (take 1 limits === [8] .&&. property (maximum (0 : limits) >= 9))
    , counterexample "MAX_STREAMS sent" (property (maximum (0 : raised) >= 9))
    , ended, linked ]

------------------------------------------------------------------------
-- On a lossy link (step 4, part 4d-iii)

-- | The tests above, but for the wire check (made-up records), on
-- 'onLossyLink': only what loss cannot change is asked, that everything
-- arrives exactly and is freed at both ends, and 'linkOk'. How many
-- frames that took, and in what order streams opened, is not.
onSeeds :: (Word64 -> IO Property) -> Property
onSeeds run = ioProperty $ firstFailure [ counterexample ("seed " ++ show seed) <$> run seed | seed <- fixedSeeds ]

-- | The end of a run: every stream given freed, the link's invariants,
-- and that the link did lose something, and duplicate something.
lossyEnd :: Run -> [Word64] -> [Property] -> IO Property
lossyEnd r sids ps = do
  met <- map snd <$> tallies (runLink r)
  ended <- allEnded r sids
  linked <- linkOk (runLink r)
  pure $ conjoin (ps ++ [ ended, linked, counterexample ("nothing lost, or nothing twice: " ++ show met)
                                           (sum (map taLost met) > 0 .&&. sum (map taDuplicated met) > 0) ])

putAll :: Run -> End -> [(Word64, Int)] -> IO ()
putAll r e = mapM_ (\(sid, n) -> cmd r e (Put (StreamId sid) (payload sid n) True))

lossyEchoes :: Word64 -> IO Property
lossyEchoes seed = do
  r <- running (onLossyLink seed defaultSetup) Echo Echo 16384
  -- 0 to 50 KiB, one of them empty
  let sent = [ (clientBidi i, (i * 7919 * (fromIntegral seed + 1)) `mod` kib 50) | i <- [0 .. 39] ]
  putAll r TheClient sent
  settle r
  ca <- appOf r TheClient
  opened <- (\os -> [ sid | StreamOpened (StreamId sid) <- os ]) <$> outputsOf (runLink r) TheServer
  let acked = [ (sid, n, maybe 0 slAcknowledged (streamLog (StreamId sid) ca)) | (sid, n) <- sent ]
      finished = [ (sid, maybe 0 slFinished (streamLog (StreamId sid) ca)) | (sid, _) <- sent ]
  lossyEnd r (map fst sent)
    [ counterexample "echoes wrong (stream, octets back)" (wrongEchoes ca sent === [])
    , counterexample "opened at the server, each once" (sort opened === map fst sent)
    , counterexample "acknowledged (stream, sent, told)" ([ x | x@(_, n, a) <- acked, n /= a ] === [])
    , counterexample "finished, each once (stream, told)" ([ x | x@(_, k) <- finished, k /= 1 ] === []) ]

lossyBothOpen :: Word64 -> IO Property
lossyBothOpen seed = do
  r <- running (onLossyLink seed defaultSetup) Echo Echo 16384
  let bidi = [ (clientBidi i, kib 30 + i) | i <- [0 .. 19] ]
      cUni = [ (clientUni i, kib 10 + i) | i <- [0 .. 7] ]
      sUni = [ (serverUni i, kib 12 + i) | i <- [0 .. 7] ]
  putAll r TheClient (bidi ++ cUni)
  putAll r TheServer sUni
  settle r
  sa <- appOf r TheServer
  ca <- appOf r TheClient
  lossyEnd r (map fst (bidi ++ cUni ++ sUni))
    [ counterexample "echoes" (wrongEchoes ca bidi === [])
    , counterexample "the client's unidirectional streams, at the server" (wrongEchoes sa cUni === [])
    , counterexample "the server's, at the client" (wrongEchoes ca sUni === []) ]

-- | 'asymmetric''s two halves: a slow sink, whose raises, each lost or
-- not, let the client go on; and an echo through the client's window.
lossyAsymmetric :: Word64 -> IO Property
lossyAsymmetric seed = do
  let sp = params (kib 32) (kib 24) (kib 16) (kib 8)
      cp = params (kib 48) (kib 20) (kib 12) (kib 6)
      su = onLossyLink seed defaultSetup { suParams = (Just sp, Just cp) }
      sent = [(0, kib 100), (4, kib 70), (2, kib 30)]
  r <- running su SlowSink Echo 8192
  putAll r TheClient sent
  settle r
  replicateM_ 40 $ do
    forM_ sent $ \(sid, _) -> cmd r TheServer (Consume (StreamId sid))
    settle r
  sa <- appOf r TheServer
  a <- lossyEnd r (map fst sent) [ counterexample "all arrived" (wrongEchoes sa sent === []) ]
  r' <- running su Echo Echo 8192
  putAll r' TheClient [(0, kib 100)]
  settle r'
  ca <- appOf r' TheClient
  b <- lossyEnd r' [0] [ counterexample "echoed" (wrongEchoes ca [(0, kib 100)] === []) ]
  pure (counterexample "the slow sink" a .&&. counterexample "the echo" b)

lossyManyStreams :: Word64 -> IO Property
lossyManyStreams seed = do
  r <- running (onLossyLink seed defaultSetup) Echo Echo 16384
  let sent = [ (clientBidi i, 1024) | i <- [0 .. 249] ]
  putAll r TheClient sent
  settle r
  ca <- appOf r TheClient
  lossyEnd r (map fst sent) [ counterexample "echoes" (wrongEchoes ca sent === []) ]

-- | On a link that spaces its deliveries few are due at once, so the
-- reversal is of what is in flight, taken from the link and put back.
lossyReordered :: Word64 -> IO Property
lossyReordered seed = do
  r <- running (onLossyLink seed defaultSetup) Echo Echo 16384
  let sent = [ (clientBidi i, kib 50 + 17 * i) | i <- [0 .. 9] ]
      l = runLink r
      reverseEach n xs = if null xs then [] else reverse (take n xs) ++ reverseEach n (drop n xs)
      turns = newIORef (0 :: Int) >>= \ref -> pure $ do
        k <- atomicModifyIORef' ref (\n -> (n + 1, n))
        if k `mod` 16 /= 0 then pure () else
          reorderQueue l (reverseEach 16)
  scramble <- turns
  putAll r TheClient sent
  flushWith (runFlush r) { fStop = Just (\_ -> scramble >> quiescent l) } l
  settle r
  ca <- appOf r TheClient
  sentAt <- M.fromList . map (\x -> (rBytes x, rTime x)) <$> records l
  -- sooner than the link's 25 ms, as only the reversal has them
  early <- (\ds -> length [ () | (t, _, d) <- ds, Just t' <- [M.lookup d sentAt], since t t' < milliseconds 25 ]) <$> deliveredAt l
  lossyEnd r (map fst sent) [ counterexample "the reversal happened" (early > 0), counterexample "echoes" (wrongEchoes ca sent === []) ]

-- | 'resetsAndStops', the resets and stops coming once the server has
-- had ten datagrams of the 199 KiB.
lossyResetsAndStops :: Word64 -> IO Property
lossyResetsAndStops seed = do
  let small = params (kib 1024) (kib 32) (kib 32) (kib 4)
  r <- running (onLossyLink seed defaultSetup { suParams = (Just small, Just small) }) Echo Echo 16384
  let sids = [0, 4, 8, 12]
      toServer = length . filter ((== TheServer) . fst) <$> delivered (runLink r)
  forM_ sids $ \sid -> cmd r TheClient (Put (StreamId sid) (B.take 1024 (payload sid (kib 200))) False)
  settle r
  before <- toServer
  forM_ sids $ \sid -> cmd r TheClient (Put (StreamId sid) (B.drop 1024 (payload sid (kib 200))) False)
  flushWith (runFlush r) { fStop = Just (const ((>= before + 10) <$> toServer)) } (runLink r)
  cmd r TheClient (Reset (StreamId 0) 7)
  cmd r TheServer (Reset (StreamId 4) 9)
  cmd r TheClient (Stop (StreamId 8) 11)
  cmd r TheServer (Stop (StreamId 12) 13)
  settle r
  cmd r TheClient (Put (StreamId 4) B.empty True)
  cmd r TheClient (Put (StreamId 8) B.empty True)
  settle r
  sa <- appOf r TheServer
  ca <- appOf r TheClient
  let lg a sid = streamLog (StreamId sid) a
      resetBy a sid = lg a sid >>= slResetByPeer
      stopBy a sid = lg a sid >>= slStopByPeer
  lossyEnd r sids
    [ counterexample "0: the client's reset at the server, the server's answer at the client" ((resetBy sa 0, resetBy ca 0) === (Just 7, Just 0))
    , counterexample "4: the server's reset at the client" (resetBy ca 4 === Just 9)
    , counterexample "8: the client's STOP_SENDING at the server, its code on the server's reset" ((stopBy sa 8, resetBy ca 8) === (Just 11, Just 11))
    , counterexample "12: the server's STOP_SENDING at the client, its code on the client's reset" ((stopBy ca 12, resetBy sa 12) === (Just 13, Just 13))
    , counterexample "a partial transfer" (property (all (\sid -> B.length (received sa sid) < kib 200) [0, 12]))
    , counterexample "4 and 8 whole at the server" (wrongEchoes sa [(4, kib 200), (8, kib 200)] === []) ]

lossyPeerUnidirectional :: Word64 -> IO Property
lossyPeerUnidirectional seed = do
  r <- running (onLossyLink seed defaultSetup) Echo Echo 16384
  let sent = [ (serverUni i, kib 10) | i <- [0 .. 8] ]
  putAll r TheServer sent
  settle r
  ca <- appOf r TheClient
  lossyEnd r (map fst sent) [ counterexample "all read" (wrongEchoes ca sent === []) ]
