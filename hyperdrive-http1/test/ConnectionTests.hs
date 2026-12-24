{-# LANGUAGE MagicHash, OverloadedStrings, PatternSynonyms, UnboxedTuples #-}
module ConnectionTests (connectionTests, simulate, Run(..), Served(..)) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Internal as BI
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Ptr (minusPtr)
import GHC.Exts (Int(I#), getSizeofMutableByteArray#)
import GHC.ForeignPtr (ForeignPtr(..), ForeignPtrContents(..))
import GHC.IO (IO(..), unsafeDupablePerformIO)
import Data.Char (toLower)
import Control.Exception (evaluate)
import Data.List (isPrefixOf, sort)
import GHC.Conc (getAllocationCounter)
import HeadTests (genInput, tight)
import Hyperdrive.HTTP1.Chunked (ChunkedLimits(..))
import Hyperdrive.HTTP1.Head (Limits(..), defaultLimits)
import Data.Maybe (fromJust)
import Hyperdrive.HTTP1.Connection
import Hyperdrive.Semantics.Field
import Hyperdrive.Semantics.Message (HttpVersion(..))
import Hyperdrive.Semantics.Method (methodBytes)
import Hyperdrive.Semantics.Status (mkStatus)
import Hyperdrive.Semantics.Target (Target(..), TargetContext(..))
import Hyperdrive.Semantics.URI
import Hyperdrive.Testing.Client
import Hyperdrive.Testing.Model
import Hyperdrive.Testing.Session
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

connectionTests :: TestTree
connectionTests = testGroup "Connection (step)"
  [ testProperty "pipelined sessions: each request served, in order, and read back by a client" prop_sessions
  , testProperty "the same however the input is split" prop_splitting
  , testProperty "damaged input: responses stay well formed, and splitting does not matter" prop_damaged
  , testProperty "agrees with a reference model reading the whole input at once" prop_model
  , testProperty "heads in pieces: the same at every piece as all of it at once (L-14)" (prop_heldHeads defaultLimits)
  , testProperty "the same with tight limits, where a limit and a bad octet compete" (prop_heldHeads tight)
  , testProperty "a 32 KiB head an octet at a time: allocation linear, not quadratic (L-14)" (once prop_dripAllocation)
  , testProperty "empty lines before a request an octet at a time: not kept, still timed (Fable review P1)" (once prop_emptyLines)
  , testProperty "empty lines dropped, then the head's end split at each of its octets: found" (once prop_emptyLinesThenEnd)
  , testProperty "small heads, trailers and body pieces in a large buffer are copied; a request alone is not (L-11)" prop_keptSlices
  , testProperty "persistence and closing" prop_persistence
  , testProperty "100 (Continue)" prop_continue
  , testProperty "requests the core rejects itself" prop_rejections
  , testProperty "the application's fields: without Host and the protocol fields" prop_requestFields
  , testProperty "fields with underscores: dropped by default, or allowed, or refused (P7)" prop_underscoreFields
  , testProperty "every default, written out" prop_defaults
  , testProperty "request bodies" prop_bodies
  , testProperty "responses" prop_responses
  , testProperty "timeouts, shutdown and misuse" prop_events
  ]

-- | The core given a head in pieces, against the core given all of it
-- so far in one receive (which never holds octets, and so joins them
-- all), after every piece: the same outputs and phase, up to the first
-- piece at which the head ends or is refused. Pieces of one octet are
-- common, as a client dripping its head sends them.
prop_heldHeads :: Limits -> Property
prop_heldHeads limits = withMaxSuccess 2000 $ forAll genInput $ \s ->
  forAll (frequency [ (2, sort <$> listOf (choose (1, B.length s)))
                    , (1, pure [1 .. B.length s]) ]) $ \cuts ->
    let config = defaultConfig { configHeadLimits = limits }
        ends = dedupe (filter (> 0) cuts ++ [B.length s])
        pieces = zipWith (\a b -> B.take (b - a) (B.drop a s)) (0 : ends) ends
        observe (c, outs) = (show outs, phase c)
        inPieces = drop 1 (scanl (\(c, _) p -> step (Received p) c) (newConn config, []) pieces)
        atOnce = [ step (Received (B.take e s)) (newConn config) | e <- ends ]
        upToEnd = takeUntil ((/= show [NeedInput]) . fst) (map observe atOnce)
    in counterexample (show (s, ends)) $
         take (length upToEnd) (map observe inPieces) === upToEnd
  where
    dedupe (a : b : rest) | a == b = dedupe (b : rest)
    dedupe (a : rest) = a : dedupe rest
    dedupe [] = []
    takeUntil p xs = let (before, rest) = break p xs in before ++ take 1 rest

-- | Before L-14 the buffer was copied on every receive: this head cost
-- 534 MB here. Held, and joined once a line, it costs 19 MB, about 580
-- octets for each octet received (a step, its outputs, the piece's copy
-- and its merges); the bound leaves room above that and far below the
-- quadratic cost.
prop_dripAllocation :: Property
prop_dripAllocation = ioProperty $ do
  let s = "GET / HTTP/1.1\r\nHost: a\r\nX-Long: " <> B.replicate 32000 0x61 <> "\r\n\r\n"
      octets = [ B.singleton (B.index s i) | i <- [0 .. B.length s - 1] ]
  _ <- evaluate (sum (map B.length octets))
  start <- getAllocationCounter
  (c, outs) <- evaluate (foldl' (\(c0, _) o -> let r@(c1, outs1) = step (Received o) c0 in c1 `seq` length outs1 `seq` r)
                                (newConn defaultConfig, []) octets)
  _ <- evaluate (length (show outs))
  end <- getAllocationCounter
  let used = start - end
  pure $ counterexample (show used) $
    (used < 64000000) .&&. phase c === WaitingForApplication .&&. take 10 (show outs) === "[NewReques"


-- | 20,000 empty lines before the request line, an octet at a time: the
-- core drops them but the last, so each costs a step, not a join of
-- all those before it (about 800 MB kept). The head is still begun, so
-- the head timeout refuses it, and a request after them is read.
prop_emptyLines :: Property
prop_emptyLines = ioProperty $ do
  let octets = concat (replicate 20000 ["\r", "\n"])
      go = foldl' (\(c0, _) o -> let r@(c1, outs1) = step (Received o) c0 in c1 `seq` length outs1 `seq` r)
                  (newConn defaultConfig, [])
  start <- getAllocationCounter
  (c, _) <- evaluate (go octets)
  end <- getAllocationCounter
  let used = start - end
      (_, outs) = step (Received "GET / HTTP/1.1\r\nHost: a\r\n\r\n") c
      (_, timedOut) = step TimedOut c
  pure $ counterexample (show used) $
    (used < 64000000) .&&. phase c === ReadingHead
      .&&. take 10 (show outs) === "[NewReques"
      .&&. counterexample (show timedOut) (any ((" 408 " `B.isInfixOf`) . sent) timedOut)
  where
    sent (Send bs) = B.concat bs
    sent _ = B.empty

-- | The search for the head's end resumes in the buffer the empty lines
-- were dropped from: an end cut in two is found.
prop_emptyLinesThenEnd :: Property
prop_emptyLinesThenEnd = conjoin
  [ counterexample (show (empties, left)) (take 10 (show outs) === "[NewReques")
  | empties <- [1 .. 3], left <- [1 .. 4]
  , let input = B.concat (replicate empties "\r\n") <> "GET / HTTP/1.1\r\nHost: a\r\n\r\n"
        (start, end) = B.splitAt (B.length input - left) input
        (_, outs) = step (Received end) (fst (step (Received start) (newConn defaultConfig))) ]
------------------------------------------------------------------------------

data Served = Served
  { srvHead    :: RequestHead
  , srvBody    :: ByteString
  , srvEnd     :: Maybe Fields
  , srvAborted :: Bool
  } deriving (Show)

data Sim = Sim
  { simConn    :: Conn
  , simPieces  :: [ByteString]
  , simEOF     :: Bool
  , simScripts :: [Script]
  , simEvents  :: [Output]   -- ^ outputs not yet acted on, oldest first
  , simSent    :: [ByteString]
  , simClosed  :: Bool
  , simServed  :: [Served]   -- ^ newest first
  , simMisuse  :: [Misuse]
  , simAfterClose :: Bool    -- ^ an output followed Close
  }

data Run = Run
  { runServed  :: [Served]
  , runSent    :: ByteString
  , runClosed  :: Bool
  , runMisuse  :: [Misuse]
  , runAfterClose :: Bool
  } deriving (Show)

simulate :: Config -> [ByteString] -> [Script] -> Run
simulate config pieces scripts =
  let s = drive (Sim (newConn config) pieces False scripts [NeedInput] [] False [] [] False)
  in Run (reverse (simServed s)) (B.concat (reverse (simSent s))) (simClosed s) (reverse (simMisuse s)) (simAfterClose s)

stepSim :: Input -> Sim -> Sim
stepSim i s
  | simClosed s = s
  | otherwise = let (c, outs) = step i (simConn s) in foldl apply s { simConn = c } outs
  where
    apply s' o
      | simClosed s' = s' { simAfterClose = True }
      | otherwise = case o of
          Send bs          -> s' { simSent = reverse bs ++ simSent s' }
          Close            -> s' { simClosed = True }
          ProtocolMisuse m -> s' { simMisuse = m : simMisuse s' }
          _                -> s' { simEvents = simEvents s' ++ [o] }

feed :: Sim -> Sim
feed s = case simPieces s of
  (p : ps) -> stepSim (Received p) s { simPieces = ps }
  []       -> stepSim PeerClosed s { simEOF = True }

drive :: Sim -> Sim
drive s
  | simClosed s = s
  | otherwise = case simEvents s of
      (NeedInput : rest) | simEOF s  -> s { simEvents = rest }
                         | otherwise -> drive (feed s { simEvents = rest })
      (NewRequest h : rest) -> drive (serve h s { simEvents = rest })
      (_ : rest) -> drive s { simEvents = rest }
      [] -> s

serve :: RequestHead -> Sim -> Sim
serve h s0 =
  let (script, scripts) = case simScripts s0 of
        (x : xs) -> (x, xs)
        []       -> (readAll, [])
      s1 = s0 { simScripts = scripts, simServed = Served h "" Nothing False : simServed s0 }
      wants = if reqBodyLength h == Just 0 then 0 else maybe maxBound id (sReads script)
      s2 = readBody wants s1
  in respondWith script s2

readBody :: Int -> Sim -> Sim
readBody 0 s = s
readBody k s
  | simClosed s = s
  | otherwise = case awaitBody (stepSim WantBody s) of
      (s', True)  -> s'
      (s', False) -> readBody (k - 1) s'

-- | The answer to a WantBody, and whether the body is finished.
awaitBody :: Sim -> (Sim, Bool)
-- Outputs that came before a Close are still acted on.
awaitBody s = case simEvents s of
      (NeedInput : rest)
        | simEOF s || simClosed s -> (s { simEvents = rest }, True)
        | otherwise -> awaitBody (feed s { simEvents = rest })
      (RequestData b : RequestEnd t : rest) -> (end t (addData b s { simEvents = rest }), True)
      (RequestData b : rest) -> (addData b s { simEvents = rest }, False)
      (RequestEnd t : rest) -> (end t s { simEvents = rest }, True)
      (RequestAborted : rest) -> (modify (\v -> v { srvAborted = True }) s { simEvents = rest }, True)
      _ -> (s, True)
  where
    addData b = modify (\v -> v { srvBody = srvBody v <> b })
    end t = modify (\v -> v { srvEnd = Just t })
    modify f s' = case simServed s' of
      (v : vs) -> s' { simServed = f v : vs }
      []       -> s'

respondWith :: Script -> Sim -> Sim
respondWith sc s =
  let len = fromIntegral (sum (map B.length (sContent sc)))
      hasContent = sStatus sc `notElem` [204, 304]
      h = ResponseHead (fromJust (mkStatus (sStatus sc))) (fields [("X-Test", "1")]) hasContent
            (if sDeclared sc then Just len else Nothing) (map (name . fst) (sTrailers sc))
      s1 = stepSim (Respond h) s
      s2 = foldl (\s' c -> stepSim (WriteBody c) s') s1 (sContent sc)
  in stepSim (EndBody (fields (sTrailers sc))) s2

------------------------------------------------------------------------------
-- sessions
------------------------------------------------------------------------------

-- | How many of the requests are served before the connection closes,
-- by D5 and D6, if the client sends all of them at once.
expectedServed :: [(Req, Script)] -> Int
expectedServed = go 1
  where
    go n ((r, sc) : rest)
      | closes r sc || null rest = n
      | otherwise = go (n + 1) rest
    go n [] = n - 1
    closes r sc =
      rMinor r == 0 || rClose r
      || hasBody r && rExpect r && sReads sc == Just 0
      || untilClose r sc
    -- a chunked body may turn out to be empty, but not before it is read
    hasBody r = case rBody r of
      NoBodySpec   -> False
      LengthBody b -> not (B.null b)
      ChunkedBody _ _ -> True
    -- HTTP/1.0 cannot have chunked, so an unknown length is close-delimited
    untilClose r sc = rMinor r == 0 && not (sDeclared sc) && sStatus sc `notElem` [204, 304] && rMethod r /= "HEAD"

prop_sessions :: Property
prop_sessions = withMaxSuccess 1000 $
  forAll (resize 4 (listOf1 ((,) <$> genReq <*> genScript))) $ \session ->
  forAll (splitInput (B.concat (map (render . fst) session))) $ \pieces ->
    let run = simulate defaultConfig pieces (map snd session)
        n = expectedServed session
        served = runServed run
        expected = take n session
        heads = [ rMethod r == "HEAD" | (r, _) <- expected ]
    in counterexample (show (map fst session)) $ counterexample (show run) $
       cover 20 (length session > 1) "pipelined" $
       conjoin
         [ length served === n
         , conjoin (zipWith checkRequest expected served)
         , runClosed run === True
         , runMisuse run === []
         , runAfterClose run === False
         , case readResponses heads (runSent run) of
             Left e -> counterexample e False
             Right rs -> length rs === n .&&. conjoin (zipWith checkResponse expected rs)
         ]

checkRequest :: (Req, Script) -> Served -> Property
checkRequest (r, sc) v =
  let h = srvHead v
      body = bodyBytes (rBody r)
      readsAll = sReads sc == Nothing
  in conjoin
       [ methodBytes (reqMethod h) === rMethod r
       , reqVersion h === HttpVersion 1 (fromIntegral (rMinor r))
       , reqTarget h === targetOf (rPath r)
       , [ (fieldNameBytes k, fieldValueBytes x) | (k, x) <- fieldsToList (reqFields h) ]
           === [ (C.map toLower k, x) | (k, x) <- rFields r ] ++ [ ("expect", "100-continue") | rExpect r ]
       , reqBodyLength h === case rBody r of
           ChunkedBody _ _ -> Nothing
           _               -> Just (fromIntegral (B.length body))
       , if readsAll then srvBody v === body else property (srvBody v `B.isPrefixOf` body)
       , if readsAll && not (B.null body)
           then fmap (map (\(k, x) -> (fieldNameBytes k, fieldValueBytes x)) . fieldsToList) (srvEnd v)
                  === Just (case rBody r of { ChunkedBody _ ts -> [ (C.map toLower k, x) | (k, x) <- ts ]; _ -> [] })
           else property True
       , srvAborted v === False
       ]

targetOf :: ByteString -> Target
targetOf p = let (path, q) = C.break (== '?') p
             in TargetURI HTTP (either (error . show) id (parseAuthority "a.example")) (fromJust (mkPath path))
                  (if B.null q then Nothing else mkQuery (B.drop 1 q))

checkResponse :: (Req, Script) -> Resp -> Property
checkResponse (r, sc) rs =
  let noBody = rMethod r == "HEAD" || sStatus sc `elem` [204, 304]
      chunked = lookup "transfer-encoding" (rsFields rs) == Just "chunked"
  in conjoin
       [ rsStatus rs === sStatus sc
       , lookup "x-test" (rsFields rs) === Just "1"
       , rsBody rs === (if noBody then "" else B.concat (sContent sc))
       , if chunked then rsTrailers rs === [ (C.map toLower k, x) | (k, x) <- sTrailers sc ] else property True
       , counterexample "chunked only for HTTP/1.1" (not chunked || rMinor r == 1)
       , counterexample "trailers sent whenever there are some (D9)"
           (null (sTrailers sc) || noBody || rMinor r == 0 || chunked)
       , counterexample "100 (Continue) only when asked for and the body is read"
           (rsInterim rs == 0 || rExpect r && sReads sc /= Just 0)
       ]


prop_splitting :: Property
prop_splitting = withMaxSuccess 1000 $
  forAll (resize 4 (listOf1 ((,) <$> genReq <*> (allOrNone <$> genScript)))) $ \session ->
  let wire = B.concat (map (render . fst) session) in
  forAll (splitInput wire) $ \pieces ->
    sameRun (simulate defaultConfig pieces (map snd session)) (simulate defaultConfig [wire] (map snd session))

sameRun :: Run -> Run -> Property
sameRun a b = conjoin
  [ map summary (runServed a) === map summary (runServed b)
  , runSent a === runSent b
  , runClosed a === runClosed b
  , runMisuse a === runMisuse b ]
  where summary v = (show (srvHead v), srvBody v, fmap fieldsToList (srvEnd v), srvAborted v)

-- | Valid sessions with bytes changed, inserted or removed: whatever
-- the core makes of them, it answers each request it saw once, with a
-- well-formed response, and never misbehaves.
prop_damaged :: Property
prop_damaged = withMaxSuccess 1000 $
  forAll (resize 4 (listOf1 ((,) <$> genReq <*> (allOrNone <$> genScript)))) $ \session ->
  forAll (damage (B.concat (map (render . fst) session))) $ \wire ->
  forAll (splitInput wire) $ \pieces ->
    let run = simulate defaultConfig pieces (map snd session)
        whole = simulate defaultConfig [wire] (map snd session)
        heads = [ methodBytes (reqMethod (srvHead v)) == "HEAD" | v <- runServed run ]
    in counterexample (show wire) $
       conjoin
         [ sameRun run whole
         , runMisuse run === []
         , runAfterClose run === False
         , runClosed run === True
         , case readResponses heads (runSent run) of
             Left e -> counterexample e False
             -- a rejection adds one response for a request never served
             Right rs -> property (length rs == length (runServed run) || length rs == length (runServed run) + 1)
         ]


------------------------------------------------------------------------------
-- examples
------------------------------------------------------------------------------

-- | The method, path, field names and values handed to the application
-- are slices of what was received only when the head is most of the
-- buffer it is in, as a request sent alone is. Pipelined after other
-- requests, or received with its body, a head is copied, so that what
-- the application keeps of it keeps none of the rest alive; trailers
-- and small body pieces too (space-leak review L-11). Each slice is
-- checked by the size of the allocation it is in, which also catches a
-- buffer the core joined from several receives (Fable's review).
prop_keptSlices :: Property
prop_keptSlices = once $ conjoin
  [ counterexample "alone: kept" $
      map (shares get') (heads (outputs defaultConfig [Received get'])) === replicate 4 True
  , counterexample "pipelined: each copied" $
      let input = B.concat (replicate 8 get')
      in small (heads (outputs defaultConfig (Received input : concat (replicate 8 answer))))
  , counterexample "with its body: the head copied" $
      small (heads (outputs defaultConfig [Received (withBody 16000 <> body 16000)]))
  , counterexample "a head joined from two receives, the second with the body: copied" $
      let (a, b) = B.splitAt 30 (withBody 16000)
      in small (heads (outputs defaultConfig [Received a, Received (b <> body 16000)]))
  , counterexample "received while a response is pending, after a leftover: copied" $
      let (a, b) = B.splitAt 30 (withBody 16000)
      in small (heads (drop 1 (outputs defaultConfig ([Received (get' <> a), Received (b <> body 16000)] ++ answer))))
  , counterexample "trailers after a large chunk: copied" $
      let input = chunked <> "3e80\r\n" <> body 16000 <> "\r\n0\r\nx-t: kept\r\n\r\n"
      in small [ x | RequestEnd t <- outputs defaultConfig [Received input, WantBody, WantBody], x <- pairs' t ]
  , counterexample "a small body pipelined: copied" $
      let input = withBody 5 <> "hello" <> B.concat (replicate 7 get')
      in pieces (outputs defaultConfig [Received input, WantBody]) === [(5, Just 5)]
  , counterexample "a small chunk pipelined: copied" $
      let input = chunked <> "5\r\nhello\r\n0\r\n\r\n" <> B.concat (replicate 7 get')
      in pieces (outputs defaultConfig [Received input, WantBody]) === [(5, Just 5)]
  , counterexample "a large body: kept" $
      let input = withBody 16000 <> body 16000
      in pieces (outputs defaultConfig [Received input, WantBody]) === [(16000, Just (B.length input))] ]
  where
    get' = "GET /path HTTP/1.1\r\nHost: a\r\nx-a: kept\r\n\r\n"
    post = "POST /path HTTP/1.1\r\nHost: a\r\nx-a: kept\r\n"
    withBody n = post <> "Content-Length: " <> C.pack (show (n :: Int)) <> "\r\n\r\n"
    chunked = post <> "Transfer-Encoding: chunked\r\n\r\n"
    body n = B.replicate n 0x61
    answer = [Respond (response 200 (Just 0)), EndBody emptyFields]
    address bs = let (fp, _) = BI.toForeignPtr0 bs in unsafeForeignPtrToPtr fp
    shares input d = let off = address d `minusPtr` address input in off >= 0 && off < B.length input
    -- every slice in an allocation of at most 100 octets, about the
    -- length of the head or trailers it came from, and some slices
    small xs = counterexample (show (map allocation xs)) $
      not (null xs) && all (maybe True (<= 100) . allocation) xs
    pieces os = [ (B.length d, allocation d) | RequestData d <- os ]
    heads os = concat
      [ methodBytes (reqMethod h) : path (reqTarget h) : pairs' (reqFields h) | NewRequest h <- os ]
    path t = case t of
      TargetURI _ _ p _ -> pathBytes p
      _                 -> B.empty
    pairs' fs = concat [ [fieldNameBytes n, fieldValueBytes v] | (n, v) <- fieldsToList fs ]

-- | The size of the allocation a string is a slice of; 'Nothing' for a
-- string not on the GHC heap (a literal, or 'B.empty').
allocation :: ByteString -> Maybe Int
allocation bs = case BI.toForeignPtr0 bs of
  (ForeignPtr _ (PlainPtr mba), _)    -> Just (unsafeDupablePerformIO (size mba))
  (ForeignPtr _ (MallocPtr mba _), _) -> Just (unsafeDupablePerformIO (size mba))
  _                                   -> Nothing
  where
    size mba = IO (\s -> case getSizeofMutableByteArray# mba s of (# s', n #) -> (# s', I# n #))

-- | Run inputs from a new connection, giving all outputs.
outputs :: Config -> [Input] -> [Output]
outputs config = go (newConn config)
  where go _ [] = []
        go c (i : is) = let (c', os) = step i c in os ++ go c' is

-- | Outputs as text, for comparing.
shown :: [Output] -> [String]
shown = map s
  where
    s o = case o of
      NewRequest h  -> "request " ++ C.unpack (methodBytes (reqMethod h)) ++ " " ++ show (reqBodyLength h)
      RequestData b -> "data " ++ show b
      RequestEnd t  -> "end " ++ show (map (\(k, v) -> (fieldNameBytes k, fieldValueBytes v)) (fieldsToList t))
      Send bs       -> "send " ++ show (B.concat bs)
      other         -> show other

response :: Int -> Maybe Integer -> ResponseHead
response st len = ResponseHead (fromJust (mkStatus st)) emptyFields True (fromIntegral <$> len) []

get :: ByteString
get = "GET / HTTP/1.1\r\nHost: a\r\n\r\n"

-- = https://www.rfc-editor.org/rfc/rfc9112#section-9.3
-- # If the received protocol is HTTP/1.1 (or later), the connection
-- # will persist after the current response

-- = https://www.rfc-editor.org/rfc/rfc9112#section-9.6
-- # A server that receives a "close" connection option MUST initiate
-- # closure of the connection (see below) after it sends the final
-- # response to the request that contained the "close" connection
-- # option.
prop_persistence :: Property
prop_persistence = once $ conjoin
  [ -- HTTP/1.1 persists, and a pipelined request is read once the response is done
    shown (outputs defaultConfig [Received (get <> get), Respond (response 200 (Just 2)), WriteBody "ok", EndBody emptyFields])
      === [ "request GET Just 0", "send \"HTTP/1.1 200 OK\\r\\ncontent-length: 2\\r\\n\\r\\n\""
          , "send \"ok\"", "request GET Just 0" ]
  , shown (outputs defaultConfig [Received "GET / HTTP/1.1\r\nHost: a\r\nConnection: close\r\n\r\n", Respond (response 200 (Just 0)), EndBody emptyFields])
      === [ "request GET Just 0", "send \"HTTP/1.1 200 OK\\r\\ncontent-length: 0\\r\\nconnection: close\\r\\n\\r\\n\"", "Close" ]
  , shown (outputs defaultConfig [Received "GET / HTTP/1.1\r\nHost: a\r\nConnection: Close\r\n\r\n", Respond (response 204 Nothing), EndBody emptyFields])
      === [ "request GET Just 0", "send \"HTTP/1.1 204 No Content\\r\\nconnection: close\\r\\n\\r\\n\"", "Close" ]
  , shown (outputs defaultConfig [Received "GET / HTTP/1.1\r\nHost: a\r\nConnection: keep-alive, CLOSE\r\n\r\n", Respond (response 204 Nothing), EndBody emptyFields])
      === [ "request GET Just 0", "send \"HTTP/1.1 204 No Content\\r\\nconnection: close\\r\\n\\r\\n\"", "Close" ]
    -- HTTP/1.0 always closes (D5); an unknown length is close-delimited
  , shown (outputs defaultConfig [Received "GET / HTTP/1.0\r\nHost: a\r\n\r\n", Respond (response 200 Nothing), WriteBody "ab", EndBody emptyFields])
      === [ "request GET Just 0", "send \"HTTP/1.1 200 OK\\r\\nconnection: close\\r\\n\\r\\n\"", "send \"ab\"", "Close" ]
    -- the client closing between requests, or mid-head
  , shown (outputs defaultConfig [Received get, Respond (response 204 Nothing), EndBody emptyFields, PeerClosed])
      === [ "request GET Just 0", "send \"HTTP/1.1 204 No Content\\r\\n\\r\\n\"", "NeedInput", "Close" ]
  , shown (outputs defaultConfig [Received "GET / HT", PeerClosed]) === ["NeedInput", "Close"]
    -- the client half-closing after its request still gets the response
  , shown (outputs defaultConfig [Received get, PeerClosed, Respond (response 204 Nothing), EndBody emptyFields])
      === [ "request GET Just 0", "send \"HTTP/1.1 204 No Content\\r\\n\\r\\n\"", "Close" ]
  ]

-- = https://www.rfc-editor.org/rfc/rfc9110#section-10.1.1
-- # Upon receiving an HTTP/1.1 (or later) request that has a method,
-- # target URI, and complete header section that contains a 100-continue
-- # expectation and an indication that request content will follow, an
-- # origin server MUST send either:

-- = https://www.rfc-editor.org/rfc/rfc9110#section-10.1.1
-- # The origin server MUST NOT wait for the content before sending the
-- # 100 (Continue) response.

-- The application either responds (a final status) or asks for the

-- = https://www.rfc-editor.org/rfc/rfc9110#section-10.1.1
-- # *  A server that receives a 100-continue expectation in an HTTP/1.0
-- # request MUST ignore that expectation.
-- = https://www.rfc-editor.org/rfc/rfc9110#section-10.1.1
-- # *  A server that responds with a final status code before reading the
-- # entire request content SHOULD indicate whether it intends to close
-- # the connection (e.g., see Section 9.6 of [HTTP/1.1]) or continue
-- # reading the request content.
prop_continue :: Property
prop_continue = once $ conjoin
  [ -- sent when the body is first asked for
    shown (outputs defaultConfig [Received (expecting "1.1"), WantBody, Received "ab"])
      === [ "request POST Just 2", "send \"HTTP/1.1 100 Continue\\r\\n\\r\\n\"", "NeedInput", "data \"ab\"", "end []" ]
    -- not for HTTP/1.0
  , shown (outputs defaultConfig [Received (expecting "1.0"), WantBody, Received "ab"])
      === [ "request POST Just 2", "NeedInput", "data \"ab\"", "end []" ]
    -- not after a final response, and the connection then closes (the
    -- client may never send the body)
  , shown (outputs defaultConfig [Received (expecting "1.1"), Respond (response 413 (Just 0)), EndBody emptyFields])
      === [ "request POST Just 2", "send \"HTTP/1.1 413 Content Too Large\\r\\ncontent-length: 0\\r\\nconnection: close\\r\\n\\r\\n\"", "Close" ]
    -- not after a final response, even if the body is read after it
  , shown (outputs defaultConfig [Received (expecting "1.1"), Respond (response 200 Nothing), WantBody])
      === [ "request POST Just 2", "send \"HTTP/1.1 200 OK\\r\\ntransfer-encoding: chunked\\r\\nconnection: close\\r\\n\\r\\n\"", "NeedInput" ]
    -- not twice
  , length [ () | Send [b] <- outputs defaultConfig [Received (expecting "1.1" <> "a"), WantBody, WantBody, Received "b"], "100" `B.isInfixOf` b ] === 1
  ]
  where expecting v = "POST / HTTP/" <> v <> "\r\nHost: a\r\nExpect: 100-continue\r\nContent-Length: 2\r\n\r\n"

-- | The application gets the fields that are neither Host nor a
-- protocol field, in order, and Expect, which the core reads as well.
prop_requestFields :: Property
prop_requestFields = once $
  [ [ (fieldNameBytes n, fieldValueBytes v) | (n, v) <- fieldsToList (reqFields h) ]
  | NewRequest h <- outputs defaultConfig [Received request] ]
    === [[("x-a", "1"), ("expect", "100-continue"), ("x-b", "2"), ("x-a", "3")]]
  where
    request = "POST / HTTP/1.1\r\nX-A: 1\r\nHost: a\r\nKeep-Alive: timeout=5\r\nExpect: 100-continue\r\n"
           <> "Upgrade: x\r\nX-B: 2\r\nProxy-Connection: keep-alive\r\nConnection: keep-alive\r\nTE: trailers\r\n"
           <> "Content-Length: 1\r\nX-A: 3\r\n\r\n"

-- | Every default, written out from the design (D4, D6, P7, P8, P10)
-- rather than read from the code, so that a change to one fails here.
prop_defaults :: Property
prop_defaults = once $ defaultConfig === Config
  { configHeadLimits = Limits { maxRequestLine = 8192, maxFieldSection = 32768, maxFields = 100 }
  , configChunkLimits = ChunkedLimits { maxChunkExtensions = 1024, maxTrailerSection = 8192 }
  , configTarget = TargetContext HTTP Nothing False HostNamesOnly
  , configDiscardLimit = 65536
  , configUnderscoreFields = DropUnderscores }

-- = https://www.rfc-editor.org/rfc/rfc9110#section-17.10
-- # For example, if an attacker were to send a field named
-- # "Transfer_Encoding", a naive interface might map that to the same
-- # variable name as the "Transfer-Encoding" field, resulting in a
-- # potential request smuggling vulnerability (Section 11.2 of
-- # [HTTP/1.1]).
--
-- = https://www.rfc-editor.org/rfc/rfc9110#section-17.10
-- # For
-- # example, a field with an unusual name character might result in the
-- # request being blocked, the specific field being removed, or the name
-- # being passed with a different prefix to distinguish it from other
-- # fields.
--
-- | docs/design-notes.md, P7. Whatever the setting, @Content_Length@ is
-- not a length to the core.
prop_underscoreFields :: Property
prop_underscoreFields = once $ conjoin
  [ counterexample "dropped by default" $ got defaultConfig
      === Right ([("x-a", "1"), ("x-b", "2")], Just 0)
  , counterexample "allowed" $ got defaultConfig { configUnderscoreFields = AllowUnderscores }
      === Right ([("x-a", "1"), ("content_length", "5"), ("x-b", "2"), ("transfer_encoding", "chunked")], Just 0)
  , counterexample "refused" $ got defaultConfig { configUnderscoreFields = RefuseUnderscores }
      === Left "HTTP/1.1 400 Bad Request\r\ncontent-length: 0\r\nconnection: close\r\n\r\n"
    -- a refusal for the target or the framing is answered first
  , counterexample "a misdirected scheme first: 421" $
      statusOf "GET ftp://a/ HTTP/1.1\r\nHost: a\r\nX_Y: 1\r\n\r\n" === "421"
  , counterexample "an unsupported coding first: 501" $
      statusOf "POST / HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: gzip, chunked\r\nX_Y: 1\r\n\r\n" === "501"
  ]
  where
    request = "GET / HTTP/1.1\r\nX-A: 1\r\nHost: a\r\nContent_Length: 5\r\nX-B: 2\r\nTransfer_Encoding: chunked\r\n\r\n"
    statusOf s = case outputs defaultConfig { configUnderscoreFields = RefuseUnderscores } [Received s] of
      (Send [b] : _) -> C.unpack (B.take 3 (B.drop 9 b))
      os             -> show (shown os)
    got config = case outputs config [Received request] of
      (NewRequest h : _) -> Right ([ (fieldNameBytes n, fieldValueBytes v) | (n, v) <- fieldsToList (reqFields h) ], reqBodyLength h)
      (Send bs : _)      -> Left (B.concat bs)
      os                 -> Left (C.pack (show (shown os)))

prop_rejections :: Property
prop_rejections = once $ conjoin
  [ status "GET / HTTP/1.1\r\n\r\n" === "400"                                          -- no Host
  , status "GET / HTTP/1.1\r\nHost: a\r\nHost: b\r\n\r\n" === "400"
  , status "GET / HTTP/2.0\r\nHost: a\r\n\r\n" === "505"
  , status "POST / HTTP/1.1\r\nHost: a\r\nContent-Length: 1\r\nTransfer-Encoding: chunked\r\n\r\n" === "400"
  , status "POST / HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: gzip, chunked\r\n\r\n" === "501"
    -- field lines with the same name are read in order: chunked is last here, and not there
  , status "POST / HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: gzip\r\nTransfer-Encoding: chunked\r\n\r\n" === "501"
  , status "POST / HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: gzip\r\n\r\n" === "400"
  , status "GET https://a/ HTTP/1.1\r\nHost: a\r\n\r\n" === "421"
  , status ("GET /" <> C.replicate 9000 'a' <> " HTTP/1.1\r\n\r\n") === "414"
  , status "GET / HTTP/1.1\r\nHost: a\r\nExpect: 100-continue, x\r\n\r\n" === "417"   -- Q3
  , status "GET / HTTP/1.1\r\nHost: a\r\nExpect: x=1\r\n\r\n" === "417"
  , status "GET / HTTP/1.1\r\nHost: a\r\nConnection: \"close\"\r\n\r\n" === "400"
  , status "CONNECT a:443 HTTP/1.1\r\nHost: a:443\r\nContent-Length: 1\r\n\r\nx" === "400"  -- Q2
  , status "CONNECT a:443 HTTP/1.1\r\nHost: a:443\r\n\r\n" === "request"
  , status "GET / HTTP/1.1\r\nHost: a\r\nExpect: 100-CONTINUE\r\n\r\n" === "request"
    -- by default, host names only (docs/design-notes.md, P8 and P10)
  , status "GET / HTTP/1.1\r\nHost: 0x7f.1\r\n\r\n" === "400"
  , status "GET / HTTP/1.1\r\nHost: ho%40st\r\n\r\n" === "400"
  , status "GET http://ho%40st/ HTTP/1.1\r\nHost: a\r\n\r\n" === "400"
  , status "CONNECT 2130706433:443 HTTP/1.1\r\nHost: a:443\r\n\r\n" === "400"
  , status "GET / HTTP/1.1\r\nHost: my_service:8080\r\n\r\n" === "request"
  , status "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n" === "request"
    -- a rejection is the whole of the core's answer
  , shown (outputs defaultConfig [Received "GET / HTTP/1.1\r\n\r\n"])
      === ["send \"HTTP/1.1 400 Bad Request\\r\\ncontent-length: 0\\r\\nconnection: close\\r\\n\\r\\n\"", "Close"]
  ]
  where
    status s = case outputs defaultConfig [Received s] of
      (NewRequest _ : _) -> "request"
      (Send [b] : _)     -> C.unpack (B.take 3 (B.drop 9 b))
      os                 -> show (shown os)

prop_bodies :: Property
prop_bodies = once $ conjoin
  [ -- one answer per WantBody, as slices of what arrived
    shown (outputs defaultConfig [Received (post "5" <> "ab"), WantBody, Received "cde", WantBody])
      === [ "request POST Just 5", "data \"ab\"", "data \"cde\"", "end []" ]
    -- nothing is read until the application asks
  , shown (outputs defaultConfig [Received (post "5"), Received "abcde"]) === ["request POST Just 5"]
  , shown (outputs defaultConfig [Received chunked, WantBody, WantBody, WantBody])
      === [ "request POST Nothing", "data \"abc\"", "data \"d\"", "end [(\"x-t\",\"1\")]" ]
    -- the client closing, or an invalid chunked body, aborts the body
  , shown (outputs defaultConfig [Received (post "5" <> "ab"), PeerClosed, WantBody, WantBody])
      === [ "request POST Just 5", "data \"ab\""
          , "RequestAborted", "send \"HTTP/1.1 400 Bad Request\\r\\ncontent-length: 0\\r\\nconnection: close\\r\\n\\r\\n\"", "Close" ]
  , shown (outputs defaultConfig [Received (postChunked <> "3\r\nabcXY"), WantBody, WantBody])
      === [ "request POST Nothing", "data \"abc\""
          , "RequestAborted", "send \"HTTP/1.1 400 Bad Request\\r\\ncontent-length: 0\\r\\nconnection: close\\r\\n\\r\\n\"", "Close" ]
    -- and so does a trailer section with a field of framing
  , shown (outputs defaultConfig [Received (postChunked <> "3\r\nabc\r\n0\r\nContent-Length: 3\r\n\r\n"), WantBody, WantBody])
      === [ "request POST Nothing", "data \"abc\""
          , "RequestAborted", "send \"HTTP/1.1 400 Bad Request\\r\\ncontent-length: 0\\r\\nconnection: close\\r\\n\\r\\n\"", "Close" ]
    -- once a response has started, an aborted body cuts it off: no error response inside it
  , shown (outputs defaultConfig [Received (post "5" <> "ab"), Respond (response 200 Nothing), WantBody, WantBody, PeerClosed])
      === [ "request POST Just 5", "send \"HTTP/1.1 200 OK\\r\\ntransfer-encoding: chunked\\r\\n\\r\\n\""
          , "data \"ab\"", "NeedInput", "RequestAborted", "Close" ]
    -- D6: an unread body is discarded after the response, up to the limit
  , shown (outputs defaultConfig [Received (post "5" <> "abcde" <> get), Respond (response 204 Nothing), EndBody emptyFields])
      === [ "request POST Just 5", "send \"HTTP/1.1 204 No Content\\r\\n\\r\\n\"", "request GET Just 0" ]
  , shown (outputs small [Received (post "5" <> "ab"), Respond (response 204 Nothing), EndBody emptyFields])
      === [ "request POST Just 5", "send \"HTTP/1.1 204 No Content\\r\\n\\r\\n\"", "NeedInput" ]
  , shown (outputs small [Received (post "13" <> "ab"), Respond (response 204 Nothing), EndBody emptyFields])
      === [ "request POST Just 13", "send \"HTTP/1.1 204 No Content\\r\\n\\r\\n\"", "Close" ]
  , shown (outputs small [Received (postChunked <> "2\r\nab\r\n0\r\n\r\n" <> get), Respond (response 204 Nothing), EndBody emptyFields])
      === [ "request POST Nothing", "send \"HTTP/1.1 204 No Content\\r\\n\\r\\n\"", "request GET Just 0" ]
  , shown (outputs small [Received (postChunked <> "4\r\nabcd\r\n0\r\n\r\n" <> get), Respond (response 204 Nothing), EndBody emptyFields])
      === [ "request POST Nothing", "send \"HTTP/1.1 204 No Content\\r\\n\\r\\n\"", "Close" ]
  ]
  where
    post n = "POST / HTTP/1.1\r\nHost: a\r\nContent-Length: " <> n <> "\r\n\r\n"
    postChunked = "POST / HTTP/1.1\r\nHost: a\r\nTransfer-Encoding: chunked\r\n\r\n"
    chunked = postChunked <> "3\r\nabc\r\n1\r\nd\r\n0\r\nX-T: 1\r\n\r\n"
    small = defaultConfig { configDiscardLimit = 12 }

prop_responses :: Property
prop_responses = once $ conjoin
  [ -- chunked, with the Trailer field and the trailer section; an empty write sends nothing
    shown (outputs defaultConfig [Received get, Respond (withTrailers (response 200 Nothing)), WriteBody "ab", WriteBody "", EndBody (fields [("X-C", "1")])])
      === [ "request GET Just 0"
          , "send \"HTTP/1.1 200 OK\\r\\ntransfer-encoding: chunked\\r\\ntrailer: x-c\\r\\n\\r\\n\""
          , "send \"2\\r\\nab\\r\\n\"", "send \"0\\r\\nx-c: 1\\r\\n\\r\\n\"", "NeedInput" ]
    -- HEAD: the length GET would send, and no content
  , shown (outputs defaultConfig [Received "HEAD / HTTP/1.1\r\nHost: a\r\n\r\n", Respond (response 200 (Just 2)), WriteBody "ab", EndBody emptyFields])
      === [ "request HEAD Just 0", "send \"HTTP/1.1 200 OK\\r\\ncontent-length: 2\\r\\n\\r\\n\"", "NeedInput" ]
    -- more or less than declared is cut off, never ended normally
  , shown (outputs defaultConfig [Received get, Respond (response 200 (Just 2)), WriteBody "abc"])
      === [ "request GET Just 0", "send \"HTTP/1.1 200 OK\\r\\ncontent-length: 2\\r\\n\\r\\n\"", "Close" ]
  , shown (outputs defaultConfig [Received get, Respond (response 200 (Just 2)), WriteBody "a", EndBody emptyFields])
      === [ "request GET Just 0", "send \"HTTP/1.1 200 OK\\r\\ncontent-length: 2\\r\\n\\r\\n\"", "send \"a\"", "Close" ]
  , shown (outputs defaultConfig [Received get, Respond (response 200 Nothing), WriteBody "a", Abort])
      === [ "request GET Just 0", "send \"HTTP/1.1 200 OK\\r\\ntransfer-encoding: chunked\\r\\n\\r\\n\"", "send \"1\\r\\na\\r\\n\"", "Close" ]
    -- a status without a reason phrase we know
  , take 1 [ b | Send [b] <- outputs defaultConfig [Received get, Respond (response 299 (Just 0))] ]
      === ["HTTP/1.1 299 \r\ncontent-length: 0\r\n\r\n"]
  ]
  where withTrailers h = h { respTrailers = [name "X-C"] }

-- = https://www.rfc-editor.org/rfc/rfc9110#section-15.5.9
-- # The 408 (Request Timeout) status code indicates that the server did
-- # not receive a complete request message within the time that it was
-- # prepared to wait.
-- a head declaring 44 octets of body, and 44 octets that are a request
pauseHead, smuggled :: ByteString
pauseHead = "POST /form HTTP/1.1\r\nHost: a\r\nContent-Length: 44\r\n\r\n"
smuggled = "GET /admin HTTP/1.1\r\nHost: a\r\nX-Pad: abc\r\n\r\n"

prop_events :: Property
prop_events = once $ conjoin
  [ -- timeouts by phase (D8)
    shown (outputs defaultConfig [TimedOut]) === ["Close"]
  , shown (outputs defaultConfig [Received "GET", TimedOut])
      === ["NeedInput", "send \"HTTP/1.1 408 Request Timeout\\r\\ncontent-length: 0\\r\\nconnection: close\\r\\n\\r\\n\"", "Close"]
  , shown (outputs defaultConfig [Received post, WantBody, TimedOut])
      === [ "request POST Just 5", "NeedInput", "RequestAborted"
          , "send \"HTTP/1.1 408 Request Timeout\\r\\ncontent-length: 0\\r\\nconnection: close\\r\\n\\r\\n\"", "Close" ]
  , shown (outputs defaultConfig [Received get, TimedOut])
      === ["request GET Just 0", "ProtocolMisuse TimedOutWithoutTimer", "Close"]
    -- pause-based desync (PortSwigger, Browser-Powered Desync Attacks,
    -- 2022): the client stops mid-body past the timeout, then sends the
    -- rest, which forms a request. The connection is closed at the
    -- timeout, so the late octets are never read as one: whether the
    -- application was reading the body or the core was discarding it.
  , shown (outputs defaultConfig [Received pauseHead, WantBody, TimedOut, Received smuggled])
      === [ "request POST Just 44", "NeedInput", "RequestAborted"
          , "send \"HTTP/1.1 408 Request Timeout\\r\\ncontent-length: 0\\r\\nconnection: close\\r\\n\\r\\n\"", "Close" ]
  , let outs = shown (outputs defaultConfig [Received pauseHead, Respond (response 204 Nothing), EndBody emptyFields, TimedOut, Received smuggled])
    in counterexample (show outs) $
         last outs === "Close" .&&. not (any ("request GET" `isPrefixOf`) outs)
  , phases [Received "GET"] === ReadingHead
  , phases [] === Idle
  , phases [Received post] === WaitingForApplication
  , phases [Received post, WantBody] === ReadingBody
  , phases [Received post, Respond (response 204 Nothing), EndBody emptyFields] === DiscardingBody
  , phases [Received get, Respond (response 204 Nothing), EndBody emptyFields, Shutdown] === Closed
    -- shutdown: now when idle, after the exchange otherwise
  , shown (outputs defaultConfig [Shutdown]) === ["Close"]
  , shown (outputs defaultConfig [Received (get <> get), Shutdown, Respond (response 204 Nothing), EndBody emptyFields])
      === [ "request GET Just 0", "send \"HTTP/1.1 204 No Content\\r\\nconnection: close\\r\\n\\r\\n\"", "Close" ]
  , shown (outputs defaultConfig [Received (get <> get), Respond (response 200 (Just 1)), Shutdown, WriteBody "a", EndBody emptyFields])
      === [ "request GET Just 0", "send \"HTTP/1.1 200 OK\\r\\ncontent-length: 1\\r\\n\\r\\n\"", "send \"a\"", "Close" ]
    -- misuse by the driver (Q4), and nothing after Close
  , shown (outputs defaultConfig [Respond (response 200 Nothing)]) === ["ProtocolMisuse RespondWithoutRequest", "Close"]
  , shown (outputs defaultConfig [Received get, Respond (response 204 Nothing), Respond (response 204 Nothing)])
      === ["request GET Just 0", "send \"HTTP/1.1 204 No Content\\r\\n\\r\\n\"", "ProtocolMisuse RespondTwice", "Close"]
  , shown (outputs defaultConfig [Received get, WriteBody "a"]) === ["request GET Just 0", "ProtocolMisuse BodyWithoutResponse", "Close"]
  , shown (outputs defaultConfig [Received get, WantBody]) === ["request GET Just 0", "ProtocolMisuse WantBodyWithoutBody", "Close"]
  , shown (outputs defaultConfig [Received post, WantBody, WantBody])
      === ["request POST Just 5", "NeedInput", "ProtocolMisuse WantBodyTwice", "Close"]
  , shown (outputs defaultConfig [Shutdown, Received get, PeerClosed, TimedOut]) === ["Close"]
  ]
  where
    post = "POST / HTTP/1.1\r\nHost: a\r\nContent-Length: 5\r\n\r\n"
    phases is = phase (foldl (\c i -> fst (step i c)) (newConn defaultConfig) is)


seen :: Served -> Seen
seen v = let h = srvHead v in
  ( methodBytes (reqMethod h), show (reqTarget h), reqVersion h, pairs (reqFields h), fromIntegral <$> reqBodyLength h
  , srvBody v, pairs <$> srvEnd v, srvAborted v )
prop_model :: Property
prop_model = withMaxSuccess 2000 $
  forAll (resize 4 (listOf1 ((,) <$> genReq <*> (allOrNone <$> genScript)))) $ \session ->
  forAll (frequency [(1, pure (B.concat (map (render . fst) session))), (2, damage (B.concat (map (render . fst) session)))]) $ \wire ->
  forAll (splitInput wire) $ \pieces ->
    let scripts = map snd session
        run = simulate defaultConfig pieces scripts
        (wantSeen, wantResps) = model scripts wire
        heads = [ m == "HEAD" | (m, _, _, _, _, _, _, _) <- wantSeen ]
    in counterexample (show wire) $
       cover 30 (length wantSeen > 1) "several requests" $
       cover 10 (length wantResps > length wantSeen) "rejected" $
       conjoin
         [ map seen (runServed run) === wantSeen
         , readResponses heads (runSent run) === Right wantResps ]
