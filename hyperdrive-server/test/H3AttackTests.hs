{-# LANGUAGE LambdaCase, OverloadedStrings, PatternSynonyms, ScopedTypeVariables #-}
-- | Attacks on the whole server over HTTP/3 (docs/quic-design.md, step 7,
-- part 7f, and rows D9 to D13 of docs/advisories.md): each by name, and then
-- clients that do anything. Meanwhile, and after, a client that behaves is
-- served; no handler is left that waits; and nothing is reported.
module H3AttackTests (h3AttackTests) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Word (Word64)
import H3Client
import H3Tests (answer, code, hello, request, status, withH3Config)
import qualified Hyperdrive.HTTP3.Connection as H3
import Hyperdrive.HTTP3.Error
import Hyperdrive.QPACK.Encode (encodeSection)
import Hyperdrive.QUIC.Connection.Types hiding (Closed)
import Hyperdrive.QUIC.Time (milliseconds)
import Hyperdrive.QUIC.Varint (encodeVarint, maxVarint)
import Hyperdrive.Semantics.Message
import Hyperdrive.Semantics.Target (Target(..))
import Hyperdrive.Semantics.URI (pathBytes)
import Hyperdrive.Server.Settings
import OwnerTests (soon)
import QuicTests (says)
import Test.QuickCheck
import Test.Tasty (DependencyType(..), TestTree, adjustOption, dependentTestGroup)
import Test.Tasty.QuickCheck (QuickCheckTests(..), testProperty)

h3AttackTests :: TestTree
h3AttackTests = dependentTestGroup "HTTP/3, under attack" AllFinish
  [ testProperty "a head that never ends, and content that never does" (once neverEnds)
  , testProperty "a client that reads no more: the minimum rate" (once (slowReader (\c -> c { H3.configMinRate = 10000000, H3.configMinRateGrace = milliseconds 300, H3.configStreamIdleTimeout = milliseconds 0 })))
  , testProperty "a client that reads no more: the idle limit" (once (slowReader (\c -> c { H3.configMinRate = 0, H3.configStreamIdleTimeout = milliseconds 500 })))
  , testProperty "resets faster than handlers end" (once rapidResets)
  , testProperty "fields that decode to more than they are, and more than we take" (once bombs)
  , testProperty "frames of 2^62 octets" (once vast)
  , testProperty "requests that would be another's: no handler sees them" (once smuggled)
  , testProperty "streams that end and are cancelled at once" (once endedAndCancelled)
  , testProperty "unidirectional streams without end" (once endlessUnis)
  , testProperty "unidirectional streams of types we do not know, 2,000 one after another" (once manyUnis)
  , adjustOption fewer (testProperty "clients that do anything" (withMaxShrinks 30 anything))
  ]
  where fewer (QuickCheckTests n) = QuickCheckTests (if n == 100 then 40 else n)

-- | The handlers there are, and the most there were; and those that began.
data Handlers = Handlers { hNow :: TVar Int, hMost :: TVar Int, hBegun :: TVar Int }

-- | The application: @/echo@, @/read@ (to the end, or until it throws),
-- @/endless@, @/slow@ (0.2 s, whatever becomes of the client), or else a
-- word.
attacked :: Handlers -> Application
attacked h _ req = bracket_ enter leave $ case requestTarget req of
  TargetURI _ _ p _ -> case pathBytes p of
    "/echo" -> answer . ContentBytes . B.concat <$> chunks
    "/read" -> hello <$ chunks
    "/endless" -> pure (answer (ContentStream Nothing [] (\write _ -> bracket_ enter leave (forever (write (B.replicate 30000 65))))))
    "/slow" -> hello <$ uninterruptibleMask_ (threadDelay 200000)
    _ -> pure hello
  _ -> pure hello
  where
    chunks = readChunk (requestBody req) >>= \b -> if B.null b then pure [] else (b :) <$> chunks
    enter = atomically $ do
      modifyTVar' (hBegun h) (+ 1)
      modifyTVar' (hNow h) (+ 1)
      n <- readTVar (hNow h)
      modifyTVar' (hMost h) (max n)
    leave = atomically (modifyTVar' (hNow h) (subtract 1))

-- | With a client that behaves, before, and after. At the end no handler
-- is left, though the grace for them is longer than we wait.
under :: (H3.Config -> H3.Config) -> (Handlers -> IO Client3 -> IO Property) -> Property
under config act = ioProperty $ do
  h <- Handlers <$> newTVarIO 0 <*> newTVarIO 0 <*> newTVarIO 0
  withH3Config config (\s -> s { settingsHandlerGrace = 60000000 }) (attacked h) $ \_ connect errs -> do
    good <- connect
    next <- newIORef 0
    let isServed what = do
          n <- atomicModifyIORef' next (\n -> (n + 4, n))
          request3 good n (request "POST" "/echo") "are you well?"
          r <- result3 good n
          pure (counterexample ("the good one, " ++ what ++ ": " ++ show r) (res3Body r === "are you well?"))
    before <- isServed "before"
    r <- act h connect
    after <- isServed "after"
    idle <- soon ((== 0) <$> readTVar (hNow h))
    es <- readIORef errs
    -- a handler that does not catch what its read throws is told of, as with
    -- HTTP/1.1 and HTTP/2
    pure (conjoin [before, r, after, counterexample "a handler is left" idle, filter (/= "IncompleteBody") (map show es) === []])

-- | Too large a head: 431, or no answer at all.
tooLarge :: Result3 -> Property
tooLarge r = counterexample (show r) (status r == Just "431" || res3Reset r == Just (code ExcessiveLoad))

-- | How a stream ended, by its reset.
resetWith :: Result3 -> ErrorCode -> Property
resetWith r e = counterexample (show r) (res3Reset r === Just (code e))

neverEnds :: Property
neverEnds = under (\c -> c { H3.configHeadTimeout = milliseconds 300, H3.configMinRateGrace = milliseconds 300 }) $ \h connect -> do
  c <- connect
  begun <- readTVarIO (hBegun h)
  more3 c 0 [B.take 8 (headers3 (encodeSection (request "GET" "/")))] False
  begin3 c 4 (request "POST" "/read")
  more3 c 4 [data3 "x"] False
  head' <- result3 c 0
  content <- result3 c 4
  begun' <- readTVarIO (hBegun h)
  over <- soon ((== 0) <$> readTVar (hNow h))
  pure (conjoin [counterexample ("head: " ++ show head') (res3Reset head' =/= Nothing), counterexample ("content: " ++ show content) (res3Reset content =/= Nothing), begun' - begun === 1, property over])

-- | With one of the two defences at a time, as either ends it alone. What it
-- took earns it time under the minimum rate, so that is high here.
slowReader :: (H3.Config -> H3.Config) -> Property
slowReader config = under config $ \h connect -> do
  c <- connect
  hold3 c
  request3 c 0 (request "GET" "/endless") ""
  ok <- soonSeen c 0 (not . B.null . res3Body)
  r <- result3 c 0
  over <- soon ((== 0) <$> readTVar (hNow h))
  pure (conjoin [property ok, counterexample (show (res3Reset r, res3Ended r)) (res3Reset r =/= Nothing), property over])

rapidResets :: Property
rapidResets = under id $ \h connect -> do
  c <- connect
  let go n | n >= 4 * 20000 = pure n
           | otherwise = allowed3 c n >>= \case
               False -> pure n
               True -> do
                 begin3 c n (request "GET" "/slow")
                 says (quicOf c) (StreamReset (StreamId n) (code RequestCancelled))
                 says (quicOf c) (StopSending (StreamId n) (code RequestCancelled))
                 go (n + 4)
  sent <- go 0
  why <- ended3 c
  most <- readTVarIO (hMost h)
  pure (conjoin [ counterexample (show (sent, why)) (why === Just (ClosedByPeer (ApplicationCode (code ExcessiveLoad)) "")), counterexample (show most ++ " handlers at once") (most <= 200) ])

bombs :: Property
bombs = under id $ \h connect -> do
  c <- connect
  begun <- readTVarIO (hBegun h)
  let some = request "GET" "/"
      -- two octets a line (static entry 42, content-encoding: br, and the like), 20 and more each
      many n = encodeSection (some ++ replicate n ("content-encoding", "br"))
      sections = [many 101, many 900, encodeSection (some ++ [("x", B.replicate 40000 65)]), encodeSection [ (k, v) | (k, v) <- some ++ replicate 99 ("cookie", B.replicate 400 65) ]]
  forM_ (zip [0, 4 ..] sections) $ \(n, s) -> more3 c n [headers3 s] True
  -- and trailers
  begin3 c 16 (request "POST" "/read")
  more3 c 16 [data3 "x", headers3 (encodeSection (replicate 900 ("x-a", "b")))] True
  rs <- results3 c (map fst (zip [0, 4 ..] sections) ++ [16])
  begun' <- readTVarIO (hBegun h)
  pure (conjoin (counterexample "handlers" (begun' - begun === 1) : map tooLarge (take 4 (M.elems rs)) ++ [ counterexample (show r) (res3Body r =/= "hello") | r <- drop 4 (M.elems rs) ]))

vast :: Property
vast = under id $ \h connect -> do
  c <- connect
  let huge ty = encodeVarint ty <> encodeVarint maxVarint
  more3 c 0 [huge 1 <> B.replicate 100 0] False                                    -- HEADERS
  more3 c 4 [huge 0x21 <> B.replicate 5000 0] False                                -- one we do not know: it is passed over
  begin3 c 8 (request "POST" "/read")
  more3 c 8 [huge 0 <> B.replicate 5000 65] False                                  -- DATA: content like any other
  a <- result3 c 0
  reading <- soon ((>= 1) <$> readTVar (hNow h))
  request3 c 12 (request "GET" "/") ""
  d <- result3 c 12
  more3 c 8 [] True                                                                -- cut off inside the frame
  why <- ended3 c
  pure (conjoin [tooLarge a, property reading, res3Body d === "hello", why === Just (ClosedByPeer (ApplicationCode (code FrameError)) "")])

smuggled :: Property
smuggled = under id $ \h connect -> do
  c <- connect
  begun <- readTVarIO (hBegun h)
  let get' fs = [(":method", "GET"), (":scheme", "https"), (":path", "/")] ++ fs
      bad = [ get' [(":authority", "me@localhost")], request "GET" "/" ++ [("x", "a\r\nb: c")], request "GET" "/" ++ [("x", "a\0")]
            , request "GET" "/" ++ [("x\r\ny", "a")], request "GET" "/ HTTP/1.1\r\nx: y", request "GET" "/" ++ [("transfer-encoding", "chunked")]
            , request "GET" "/" ++ [("host", "other")], request "POST" "/read" ++ [("content-length", "3"), ("content-length", "4")]
            , request "GET" "/" ++ [("X-Upper", "a")], request "GET" "/" ++ [(":path", "/b")] ]
  forM_ (zip [0, 4 ..] bad) $ \(n, fs) -> more3 c n [headers3 (encodeSection fs)] True
  rs <- results3 c (map fst (zip [0, 4 ..] bad))
  begun' <- readTVarIO (hBegun h)
  -- content that is not as long as it says: a handler sees that it is not
  let n1 = 4 * fromIntegral (length bad)
  request3 c n1 (request "POST" "/echo" ++ [("content-length", "10")]) "short"
  request3 c (n1 + 4) (request "POST" "/echo" ++ [("content-length", "3")]) "longer"
  lengths <- results3 c [n1, n1 + 4]
  pure $ conjoin
    [ counterexample "handlers" (begun' === begun)
    , conjoin [ counterexample (show (fs, r)) (res3Reset r == Just (code MessageError) || status r == Just "400") | (fs, r) <- zip bad (M.elems rs) ]
    , conjoin [ resetWith r MessageError | r <- M.elems lengths ] ]

endedAndCancelled :: Property
endedAndCancelled = under (\c -> c { H3.configBudgetBurst = 100000 }) $ \_ connect -> do
  c <- connect
  let n = 1500 :: Word64
  oks <- forM [0 .. n - 1] $ \k -> do
    let sid = StreamId (4 * k)
    ok <- allowed3 c (4 * k)
    when ok $ do
      request3 c (4 * k) (request "POST" (if even k then "/echo" else "/endless")) "some content"
      when (k `mod` 3 == 0) $ threadDelay (fromIntegral (k `mod` 7) * 30)
      says (quicOf c) (StopSending sid (code RequestCancelled))
      when (k `mod` 4 == 0) $ says (quicOf c) (StreamReset sid (code RequestCancelled))
    pure ok
  _ <- allowed3 c (4 * n)
  request3 c (4 * n) (request "GET" "/") ""
  r <- result3 c (4 * n)
  why <- atomically (over3Now c)
  pure (conjoin [counterexample "every stream's place came back" (and oks), counterexample (show why) (res3Body r === "hello")])

-- | Each is stopped, and what it sent gives its credit back: the
-- connection's window, which they share with requests, stays open.
endlessUnis :: Property
endlessUnis = under id $ \_ connect -> do
  c <- connect
  forM_ [1 .. 8 :: Word64] $ \k -> says (quicOf c) (StreamSend (StreamId (4 * k + 2)) [encodeVarint (0x21 + 0x1f * k), B.replicate 4000 0] False)
  forM_ [1 .. 8 :: Word64] $ \k -> says (quicOf c) (StreamSend (StreamId (4 * k + 2)) [B.replicate 2000000 0] False)
  request3 c 0 (request "POST" "/echo") (B.replicate 3000000 66)
  r <- result3 c 0
  pure (counterexample (show (res3Reset r, B.length (res3Body r))) (res3Body r == B.replicate 3000000 66))

-- | Each is stopped and costs nothing, as they may come from a client that
-- is newer than we are (RFC 9114 Section 6.2); its place comes back.
manyUnis :: Property
manyUnis = under id $ \_ connect -> do
  c <- connect
  let go k | k > 2000 = pure k
           | otherwise = allowedUni3 c (4 * k + 2) >>= \case
               False -> pure k
               True -> says (quicOf c) (StreamSend (StreamId (4 * k + 2)) [encodeVarint (0x21 + 0x1f * k), "x"] True) >> go (k + 1)
  sent <- go 1
  request3 c 0 (request "POST" "/echo") "still?"
  r <- result3 c 0
  pure (sent === 2001 .&&. res3Body r === "still?")

------------------------------------------------------------------------------
-- Anything
------------------------------------------------------------------------------

data Move
  = Ask ByteString Bool             -- ^ a request's head on a new stream, and whether it ends there
  | Octets Int [Piece] Bool         -- ^ on one of those, and whether it ends
  | Uni Word64 [Piece] Bool         -- ^ a new unidirectional one
  | Control [Piece]
  | Raw [Piece] Bool                -- ^ a request stream that begins otherwise
  | ResetIt Int | StopIt Int
  | Hold | Pause Int | Leave
  deriving (Eq, Show)

data Piece = Whole Word64 ByteString | Claims Word64 Word64 ByteString | Junk ByteString
  deriving (Eq, Show)

octetsOf :: Piece -> ByteString
octetsOf = \case
  Whole t p -> encodeVarint t <> encodeVarint (fromIntegral (B.length p)) <> p
  Claims t n p -> encodeVarint t <> encodeVarint n <> p
  Junk p -> p

-- | Most keep to the rules of frames, or they would be gone before any
-- handler had begun.
genMoves :: Gen [Move]
genMoves = frequency [(2, pure False), (1, pure True)] >>= \rude -> resize 60 (listOf (genMove rude))

genMove :: Bool -> Gen Move
genMove rude = frequency $
  [ (8, Ask <$> elements ["/", "/echo", "/read", "/endless"] <*> arbitrary)
  , (8, Octets <$> who <*> pieces <*> frequency [(3, pure False), (1, pure True)])
  , (2, Uni 0x21 <$> pieces <*> arbitrary)
  , (3, ResetIt <$> who), (3, StopIt <$> who), (1, pure Hold), (6, Pause <$> chooseInt (0, 3000)) ]
  ++ if not rude then [] else
  [ (1, Uni <$> elements [0, 1, 2, 3, 0x40] <*> pieces <*> arbitrary), (1, Control <$> pieces), (1, Raw <$> pieces <*> arbitrary), (1, pure Leave) ]
  where
    who = chooseInt (0, 20)
    pieces = resize 3 (listOf (if rude then piece else lawful))
    lawful = frequency [(6, Whole 0 . flip B.replicate 65 <$> elements [0, 1, 100, 5000]), (1, Whole <$> elements [0x21, 0x40] <*> bytes)]
    piece = frequency
      [ (6, Whole 0 . flip B.replicate 65 <$> elements [0, 1, 100, 5000])
      , (2, pure (Whole 1 (encodeSection [("x-trailer", "1")])))
      , (1, Whole <$> elements [0x21, 0x40, 0xf0700] <*> bytes), (1, Whole <$> elements [1, 2, 3, 4, 5, 6, 7, 8, 0xd, 0xf0700, 0xf0701] <*> bytes)
      , (1, Claims <$> elements [0, 1, 4, 0x21] <*> elements [1, 100, 70000, maxVarint] <*> bytes), (1, Junk <$> bytes) ]
    bytes = B.pack <$> resize 30 (listOf arbitrary)

makes :: Client3 -> IORef (M.Map Word64 (Bool, Bool)) -> IORef Word64 -> Move -> IO ()
makes c streams unis = \case
  Ask p fin -> new fin [headers3 (encodeSection (request "POST" p))]
  Raw ps fin -> new fin (map octetsOf ps)
  Octets i ps fin -> one i $ \n (sending, stopped) -> when sending $ do
    more3 c n (map octetsOf ps) fin
    when fin $ modifyIORef' streams (M.insert n (False, stopped))
  Uni ty ps fin -> do
    k <- readIORef unis
    when (k < 9) $ do
      writeIORef unis (k + 1)
      say (StreamSend (StreamId (4 * k + 2)) (encodeVarint ty : map octetsOf ps) fin)
  Control ps -> say (StreamSend (StreamId 2) (map octetsOf ps) False)
  ResetIt i -> one i $ \n (sending, stopped) -> when sending $ do
    say (StreamReset (StreamId n) (code RequestCancelled))
    modifyIORef' streams (M.insert n (False, stopped))
  StopIt i -> one i $ \n (sending, stopped) -> unless stopped $ do
    say (StopSending (StreamId n) (code RequestCancelled))
    modifyIORef' streams (M.insert n (sending, True))
  Hold -> hold3 c
  Pause micros -> threadDelay micros
  Leave -> say (Shutdown (code NoError) "")
  where
    say = says (quicOf c)
    one i act = readIORef streams >>= \m -> unless (M.null m) (let (n, s) = M.elemAt (i `mod` M.size m) m in act n s)
    new fin bs = do
      n <- (4 *) . fromIntegral . M.size <$> readIORef streams
      over <- atomically (over3Now c)
      when (not over && n < 4 * 64) $ do
        more3 c n bs fin
        modifyIORef' streams (M.insert n (not fin, False))

anything :: Property
anything = forAllShrink (choose (1, 6) >>= \n -> vectorOf n genMoves) (shrinkList (shrinkList (const []))) $ \attackers ->
  -- an attacker holds its streams for as long as it stays
  under id $ \h connect -> do
    clients <- forM attackers $ \moves -> do
      c <- connect
      streams <- newIORef M.empty
      unis <- newIORef 1
      done <- newEmptyMVar
      _ <- forkIO (mapM_ (makes c streams unis) moves `finally` putMVar done ())
      pure (c, done)
    mapM_ (takeMVar . snd) clients
    good <- connect
    request3 good 0 (request "POST" "/echo") "fresh"
    r <- result3 good 0
    forM_ clients $ \(c, _) -> says (quicOf c) (Shutdown (code NoError) "")
    begun <- readTVarIO (hBegun h)
    pure (tabulate "handlers" [show (begun `div` 20 * 20) ++ " and more"] (counterexample (show r) (res3Body r === "fresh")))
