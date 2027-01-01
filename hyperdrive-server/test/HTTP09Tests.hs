{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | The HTTP/0.9 responder that other people's clients are set on
-- (docs/quic-design.md, step 6, part 6e): by itself, given events and times
-- that the test makes up, and then in a server with clients of ours.
module HTTP09Tests (http09Tests) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import HTTP09
import Hyperdrive.QUIC.Connection.Types (Input(Shutdown), Output(StreamData, StreamResetByPeer))
import Hyperdrive.QUIC.Time
import Hyperdrive.Server.QUIC
import Hyperdrive.Server.QUIC.Protocol
import Hyperdrive.Server.Timer (withTimers)
import Network.Socket (SockAddr(..))
import OwnerTests (soon)
import Hyperdrive.Server.Settings (Settings(..))
import QuicTests (Client(..), asks, hears, quiet, realClient, says, served, withClients)
import System.Timeout (timeout)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

http09Tests :: TestTree
http09Tests = testGroup "http/0.9"
  [ testProperty "which requests name a path" (once paths)
  , testProperty "a request in any pieces is answered at its end, and not before" pieces
  , testProperty "one that is too long is refused at once" (once tooLong)
  , testProperty "one that is not whole after 10 s is refused" (once tooLate)
  , testProperty "one that is reset is given up" (once resetEarly)
  , testProperty "what is wrong is a reset" (once wrong)
  , testProperty "an answer waits for room each time, and comes in order" inOrder
  , testProperty "a client that wants no more ends the handler" (once stopped)
  , testProperty "so does the end of the connection" (once theEnd)
  , testProperty "a stream the client only sends on is refused" (once oneWay)
  , testProperty "files of a directory" (once files)
  , testProperty "over loopback, 10 connections of 20 requests" (once overLoopback)
  ]

paths :: Property
paths = conjoin $
  [ pathOf r === Just p | (r, p) <-
      [ ("GET /a", "/a"), ("GET /a\n", "/a"), ("GET /a\r\n", "/a"), ("GET /", "/"), ("GET /a/b_c-D.09\r\n", "/a/b_c-D.09") ] ] ++
  [ counterexample (show r) (property (isNothing (pathOf r))) | r <-
      [ "", "GET", "GET ", "GET a", "get /a", "POST /a", "/a", "GET  /a", "GET /..", "GET /../a", "GET /a/../../b", "GET /a..b"
      , "GET /a b", "GET /a HTTP/1.1\r\n", "GET /a\r\nb", "GET /\0", "GET /a\0", "GET /%2e", "GET /\195\169", "GET /~a", "GET /a?b", "GET /a\\b" ] ]

------------------------------------------------------------------------------
-- By itself
------------------------------------------------------------------------------

data Rig = Rig
  { rRunning :: Running
  , rBegun   :: Said
  , rWoken   :: TVar Int
  , rThreads :: IORef [MVar (Either SomeException ())]  -- ^ how each handler ended
  }

rig :: Site -> IO Rig
rig site = do
  woken <- newTVarIO 0
  threads <- newIORef []
  (running, begun) <- protocolStart (hq site) Connection
    { wake = atomically (modifyTVar' woken (+ 1))
    , fork = \act -> do
        end <- newEmptyMVar
        modifyIORef' threads (end :)
        void (mask_ (forkIOWithUnmask (\u -> try (u act) >>= putMVar end)))
    , peer = pure (SockAddrUnix ""), local = SockAddrUnix "" } (at 0)
  pure (Rig running begun woken threads)

-- | Milliseconds.
at :: Int -> Time
at = addDuration (Time 0) . milliseconds . fromIntegral

-- | Actions, and when it wants to be called.
type Heard = ([Action], Maybe Time)

given :: Rig -> Int -> Event -> IO Heard
given r t e = heard <$> runEvent (rRunning r) (at t) e

heard :: Said -> Heard
heard (Said as t) = (as, t)

-- | Its turns until it has something to do.
turn :: Rig -> Int -> IO [Action]
turn r t = fst . heard <$> runTick (rRunning r) (at t) >>= \case
  [] -> do
    n <- readTVarIO (rWoken r)
    again <- fst . heard <$> runTick (rRunning r) (at t)
    if not (null again) then pure again else do
      ok <- timeout 20000000 (atomically (readTVar (rWoken r) >>= check . (/= n)))
      if ok == Just () then turn r t else fail "it was not woken"
  as -> pure as

handlers :: Rig -> IO Int
handlers = fmap length . readIORef . rThreads

-- | All of them have ended, by themselves.
over :: Rig -> IO Property
over r = do
  ends <- readIORef (rThreads r) >>= mapM (timeout 20000000 . readMVar)
  pure (counterexample (show ends) (all (\case { Just (Right ()) -> True; _ -> False }) ends))

s0 :: StreamId
s0 = StreamId 0

gives :: [ByteString] -> Site
gives bs _ = pure (Just (forM_ bs))

pieces :: Property
pieces = forAll (choose (0, B.length text)) $ \a -> forAll (choose (0, B.length text)) $ \b -> forAll arbitrary $ \alone -> ioProperty $ do
  asked <- newIORef []
  r <- rig (\p -> modifyIORef' asked (p :) >> gives ["yes"] p)
  let (x, rest) = B.splitAt (min a b) text
      (y, z) = B.splitAt (abs (a - b)) rest
      took bs = [ Consumed s0 (B.length bs) | not (B.null bs) ]
  o <- given r 0 (Opened s0)
  h1 <- given r 1 (Arrived s0 x False)
  h2 <- given r 2 (Arrived s0 y False)
  -- the end may come by itself
  h3 <- if alone then given r 3 (Arrived s0 z False) else pure (took z, Just (at 10000))
  before <- handlers r
  h4 <- given r 4 (Arrived s0 (if alone then "" else z) True)
  one <- turn r 5
  two <- given r 6 (Writable s0 100)
  end <- if null (fst two) then turn r 7 else pure (fst two)
  ps <- readIORef asked
  done <- over r
  pure $ conjoin
    [ o === ([], Just (at 10000)), h1 === (took x, Just (at 10000)), h2 === (took y, Just (at 10000)), h3 === (took z, Just (at 10000))
    , before === 0, h4 === (if alone then [] else took z, Nothing)
    , one === [Send s0 ["yes"] False], end === [Send s0 [] True, Release s0], snd two === Nothing
    , ps === ["/some/file"], done ]
  where text = "GET /some/file\r\n"

refusal :: Bool -> [Action]
refusal more = [ Stop s0 refused | more ] ++ [Reset s0 refused, Release s0]

tooLong :: Property
tooLong = ioProperty $ do
  asked <- newIORef []
  let site p = modifyIORef' asked (B.length p :) >> pure Nothing
      longest = "GET /" <> BC.replicate (requestLimit - 5) 'a'
  r <- rig site
  _ <- given r 0 (Opened s0)
  a <- given r 0 (Arrived s0 longest False)
  b <- given r 0 (Arrived s0 "a" False)
  -- what was on its way
  c <- given r 0 (Arrived s0 "a" False)
  none <- handlers r
  r' <- rig site
  _ <- given r' 0 (Opened s0)
  d <- given r' 0 (Arrived s0 (longest <> "a") True)
  none' <- handlers r'
  r'' <- rig site
  _ <- given r'' 0 (Opened s0)
  _ <- given r'' 0 (Arrived s0 longest True)
  done <- over r''
  lengths <- readIORef asked
  pure $ conjoin
    [ requestLimit === 4096
    , a === ([Consumed s0 4096], Just (at 10000)), b === (Consumed s0 1 : refusal True, Nothing), c === ([Consumed s0 1], Nothing), none === 0
    , d === (Consumed s0 4097 : refusal False, Nothing), none' === 0
    , done, lengths === [4096 - 4] ]

tooLate :: Property
tooLate = ioProperty $ do
  r <- rig (gives [])
  let s1 = StreamId 4
  _ <- given r 0 (Opened s0)
  -- each has its own time, and octets give it no more
  a <- given r 3000 (Opened s1)
  b <- given r 9000 (Arrived s0 "GET /" False)
  c <- heard <$> runTick (rRunning r) (at 9999)
  d <- heard <$> runTick (rRunning r) (at 10000)
  e <- heard <$> runTick (rRunning r) (at 10001)
  -- the end comes, but too late, and before the turn that would have seen to it
  f <- given r 13000 (Arrived s1 "GET /" True)
  none <- handlers r
  pure $ conjoin
    [ heard (rBegun r) === ([], Nothing)
    , a === ([], Just (at 10000)), b === ([Consumed s0 5], Just (at 10000)), c === ([], Just (at 10000))
    , d === (refusal True, Just (at 13000)), e === ([], Just (at 13000))
    , f === ([Consumed s1 5, Reset s1 refused, Release s1], Nothing), none === 0 ]

resetEarly :: Property
resetEarly = ioProperty $ do
  r <- rig (gives [])
  _ <- given r 0 (Opened s0)
  _ <- given r 0 (Arrived s0 "GET /" False)
  a <- given r 0 (WasReset s0 7)
  none <- handlers r
  -- one that wants no answer to what it is still asking
  _ <- given r 0 (Opened (StreamId 4))
  b <- given r 0 (WasStopped (StreamId 4) 7)
  c <- given r 0 (Arrived (StreamId 4) "GET /" True)
  none' <- handlers r
  pure $ conjoin
    [ a === (refusal False, Nothing), none === 0
    , b === ([Release (StreamId 4)], Nothing), c === ([Consumed (StreamId 4) 5], Nothing), none' === 0 ]

wrong :: Property
wrong = conjoin
  [ counterexample "no request" $ ioProperty $ do
      r <- rig (gives [])
      _ <- given r 0 (Opened s0)
      a <- given r 0 (Arrived s0 "GET /../a" True)
      none <- handlers r
      pure ((a, none) === ((Consumed s0 9 : refusal False, Nothing), 0))
  , counterexample "nothing there" (fails (const (pure Nothing)) [])
  , counterexample "the site throws" (fails (const (throwIO (userError "no"))) [])
  , counterexample "a chunk throws" (fails (const (pure (Just (\put -> put "a" >> throwIO (userError "no"))))) ["a"])
  ]
  where
    fails site before = ioProperty $ do
      r <- rig site
      _ <- given r 0 (Opened s0)
      _ <- given r 0 (Arrived s0 "GET /a" True)
      firsts <- forM before $ \_ -> turn r 0
      as <- if null before then turn r 0 else given r 0 (Writable s0 1) >>= \case
        ([], _) -> turn r 0
        (as, _) -> pure as
      done <- over r
      pure (conjoin [firsts === [ [Send s0 [b] False] | b <- before ], as === refusal False, done])

-- | Several answers at once. Each 'Send' of octets is answered by a
-- 'Writable' some time after, in any order; none may come before that.
inOrder :: Property
inOrder = forAll (choose (1, 5)) $ \n -> forAll (vectorOf n (listOf chunk)) $ \answers -> forAll (infiniteListOf (choose (0, 4))) $ \choices ->
  ioProperty $ do
    let streams = [ StreamId (4 * fromIntegral i) | i <- [0 .. n - 1] ]
        site p = pure (Just (forM_ (answers !! read (drop 1 (BC.unpack p)))))
    r <- rig site
    forM_ (zip streams [0 :: Int ..]) $ \(s, i) -> given r 0 (Opened s) >> given r 0 (Arrived s ("GET /" <> BC.pack (show i)) True)
    let go _ _ got ended | length ended == n = pure (Right got)
        go cs waiting got ended = do
          -- those that wait for room can only go on when they are given it
          as <- if length waiting + length ended == n then pure [] else turn r 0
          (as', waiting') <- case waiting of
            [] -> pure ([], [])
            _ -> do let s = waiting !! (head' cs `mod` length waiting)
                    (more, _) <- given r 0 (Writable s 1)
                    pure (more, filter (/= s) waiting)
          case foldM said (waiting, got, ended) as >>= \(_, g, e) -> foldM said (waiting' ++ [ s | Send s _ False <- as ], g, e) as' of
            Left why -> pure (Left why)
            Right (w, g, e) -> go (drop 1 cs) w g e
        said (w, g, e) = \case
          Send s bs False | s `elem` w -> Left ("sent without room on " ++ show s)
                          | s `elem` e -> Left ("sent after the end of " ++ show s)
                          | otherwise -> Right (s : w, Map.insertWith (flip (<>)) s (B.concat bs) g, e)
          Send s [] True | s `notElem` w, s `notElem` e -> Right (w, g, s : e)
          Release s | s `elem` e -> Right (w, g, e)
          a -> Left ("unexpected: " ++ show a)
    got <- go choices [] Map.empty []
    done <- over r
    pure (conjoin [got === Right (Map.fromList [ (s, B.concat bs) | (s, bs) <- zip streams answers, any (not . B.null) bs ]), done])
  where
    chunk = B.pack <$> resize 5 arbitrary
    head' = \case { c : _ -> c; [] -> 0 :: Int }

stopped :: Property
stopped = ioProperty $ do
  r <- rig (gives (replicate 100 "a"))
  _ <- given r 0 (Opened s0)
  _ <- given r 0 (Arrived s0 "GET /a" True)
  a <- turn r 0
  b <- given r 0 (WasStopped s0 7)
  done <- over r
  -- what it had said before is not sent
  c <- heard <$> runTick (rRunning r) (at 0)
  d <- given r 0 (Writable s0 1)
  pure (conjoin [a === [Send s0 ["a"] False], b === ([Release s0], Nothing), done, c === ([], Nothing), d === ([], Nothing)])

theEnd :: Property
theEnd = ioProperty $ do
  begun <- newEmptyMVar
  go <- newEmptyMVar
  r <- rig (\p -> if p == "/late" then putMVar begun () >> takeMVar go >> gives ["a"] p else gives (replicate 100 "a") p)
  forM_ (zip [0, 4] ["GET /a", "GET /late"]) $ \(s, q) -> given r 0 (Opened (StreamId s)) >> given r 0 (Arrived (StreamId s) q True)
  _ <- turn r 0
  takeMVar begun
  runEnd (rRunning r) Broke
  -- one that has not waited yet sees it too
  putMVar go ()
  over r

oneWay :: Property
oneWay = ioProperty $ do
  r <- rig (gives [])
  a <- given r 0 (Opened (StreamId 2))
  b <- given r 0 (Arrived (StreamId 2) "GET /a" True)
  none <- handlers r
  pure ((a, b, none) === (([Stop (StreamId 2) refused], Nothing), ([Consumed (StreamId 2) 6], Nothing), 0))

files :: Property
files = ioProperty $ do
  there <- B.readFile "test/data/ec.pem"
  got <- fetch "/data/ec.pem"
  none <- mapM fetch ["/data/nowhere", "/data", "/"]
  pure (got === Just there .&&. none === [Nothing, Nothing, Nothing])
  where
    fetch p = directory "test" p >>= mapM (\give -> do
      got <- newIORef []
      give (\bs -> modifyIORef' got (bs :))
      B.concat . reverse <$> readIORef got)

------------------------------------------------------------------------------
-- In a server
------------------------------------------------------------------------------

overLoopback :: Property
overLoopback = ioProperty $ do
  reports <- newTVarIO []
  withTimers 10000 $ \timers -> withClients timers $ \cs -> do
    let settings' = served { settingsOnException = \e -> atomically (modifyTVar' reports (e :)) }
        body i = B.concat (replicate (100 * i) (BC.pack (show i ++ ",")))
        site p = let i = read (drop 1 (BC.unpack p)) in
          pure (if i == 13 then Nothing else Just (\put -> let go bs = unless (B.null bs) (put (B.take 700 bs) >> go (B.drop 700 bs)) in go (body i)))
        stream i = StreamId (4 * fromIntegral i)
    (rs, counts) <- withQuic settings' quiet (hq site) { protocolALPN = "h3" } $ \server -> do
      clients <- replicateM 10 (realClient cs server)
      forM_ clients $ \c -> forM_ [0 .. 19] $ \i -> asks c (stream i) ("GET /" <> BC.pack (show i) <> "\r\n")
      rs <- forM clients $ \c -> forM [0 .. 19] $ \i ->
        if i == 13 then hears c (StreamResetByPeer (stream i) refused) else do
          let got os = [ (bs, fin) | StreamData s bs fin <- reverse os, s == stream i ]
          ok <- soon (any snd . got <$> readTVar (cHeard c))
          whole <- B.concat . map fst . got <$> readTVarIO (cHeard c)
          pure (counterexample (show (i :: Int)) (ok .&&. whole === body i))
      mapM_ (`says` Shutdown 0 "") clients
      (,) (concat rs) <$> quicCounts server
    said <- readTVarIO reports
    pure (conjoin [conjoin rs, map show said === [], countBugs counts === 0])
