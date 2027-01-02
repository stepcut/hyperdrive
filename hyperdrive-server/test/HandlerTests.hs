{-# LANGUAGE OverloadedStrings, PatternSynonyms, ScopedTypeVariables #-}
-- | What a handler says to its connection's owner and how it waits
-- ("Hyperdrive.Server.Handler"), with no protocol and no socket: the test is
-- the owner. What it is told comes in the handler's own thread, from within
-- 'post', so an answer can be put at each point between a handler's look at
-- its box and its wait.
module HandlerTests (handlerTests) where

import Control.Concurrent
import Control.Exception
import Control.Monad (forM_, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import Data.Maybe (fromJust)
import Data.Word (Word64)
import qualified Hyperdrive.HTTP2.Connection as H2
import Hyperdrive.Semantics.ControlData (requestFromFields)
import Hyperdrive.Semantics.Field
import Hyperdrive.Semantics.Message
import Hyperdrive.Semantics.Status (Status, pattern OK)
import Hyperdrive.Server.Handler
import Hyperdrive.Server.Settings
import Network.Socket (SockAddr(..))
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openBinaryTempFile)
import System.Posix.Files (setFileSize)
import System.Timeout (timeout)
import Test.QuickCheck
import Test.Tasty hiding (after)
import Test.Tasty.QuickCheck (testProperty)

handlerTests :: TestTree
handlerTests = testGroup "a handler by itself"
  [ testProperty "a read is ended by each thing that can end it, whenever it comes" (once prop_read)
  , testProperty "so is a write" (once prop_write)
  , testProperty "a wake that is not the answer ends neither, and the read asks once" (once prop_otherWake)
  , testProperty "a request without content: reading it says nothing and does not wait" (once prop_noContent)
  , testProperty "the trailers wait for the content, which is read and its credit returned" (once prop_trailers)
  , testProperty "a file: whole, a range of it, for HEAD, and cut short while it is sent" (once prop_file)
  , testProperty "a stream's end: its trailers sent; cut off if they were not declared, or if its length is not as declared" (once prop_streamEnd)
  , testProperty "a client that has gone is not an error to report" (once prop_goneUnreported)
  ]

-- | What a handler said.
data Said
  = Head Status Fields Bool (Maybe Word64)
  | Body ByteString
  | End Fields
  | Abort'
  | Want
  | Took Int
  deriving (Eq, Show)

-- | When the owner's answer comes: before the handler looks at its box,
-- between that and its wait, or while it waits.
data When = Before | Between | Waiting
  deriving (Eq, Show, Enum, Bounded)

-- | Run a handler, with what to do before it starts and at each thing it
-- says; what it said, in order, and what was reported. 'Nothing' if it has
-- not ended in five seconds.
runs :: ByteString -> Bool -> Application -> (Stream -> IO ()) -> (Stream -> Said -> IO ()) -> IO (Maybe ([Said], [String]))
runs method hasContent app start onSaid = do
  st <- newStream
  said <- newIORef []
  errs <- newIORef []
  let side = Side
        { sideVersion  = HTTP_2
        , sideSettings = defaultSettings { settingsOnException = \e -> modifyIORef errs (show e :) }
        , sideDate     = pure (value "Sat, 02 Jan 2027 00:00:00 GMT")
        , sideApp      = app
        , post         = \is -> modifyIORef said (reverse is ++) >> mapM_ (onSaid st) is
        , respond      = const Head
        , writeBody    = const Body
        , endBody      = const End
        , abort        = const Abort'
        , wantContent  = const Want
        , consumed     = const Took }
      context = Context (SockAddrInet 0 0) (SockAddrInet 0 0) False
      request = [(":method", method), (":scheme", "http"), (":authority", "localhost"), (":path", "/")]
  rc <- either (fail . show) pure (requestFromFields (H2.configUnderscoreFields H2.defaultConfig) (H2.configTarget H2.defaultConfig) request)
  start st
  ended <- timeout 5000000 (runHandler side context () st rc hasContent)
  r <- (,) . reverse <$> readIORef said <*> (reverse <$> readIORef errs)
  pure (r <$ ended)

-- | Tell the handler something at that time; the 'Said' is what it says
-- just before its wait.
at :: When -> (Said -> Bool) -> News -> (Stream -> IO (), Stream -> Said -> IO ())
at Before _ news = (\st -> tell st news, \_ _ -> pure ())
at Between is news = (\_ -> pure (), \st s -> when (is s) (tell st news))
at Waiting is news = (\_ -> pure (), \st s -> when (is s) (() <$ forkIO (threadDelay 20000 >> tell st news)))

prop_read :: Property
prop_read = conjoin
  [ counterexample (show (t, what)) $ ioProperty $ do
      got <- newIORef Nothing
      let app _ req = do
            r <- try (readChunk (requestBody req))
            writeIORef got (Just (either (\(e :: SomeException) -> Left (show e)) Right r))
            pure nothing
          (start, onSaid) = at t (== Want) news
      r <- runs "POST" True app start onSaid
      g <- readIORef got
      pure $ counterexample (show (r, g)) $
        g == Just expected .&&. fmap (filter (not . isHead) . fst) r === Just ([Want | t /= Before] ++ took)
  | t <- [minBound ..]
  , (what, news, expected, took) <-
      [ ("content" :: String, content "abc", Right "abc", [Took 3])
      , ("the end", requestEnd emptyFields, Right "", [])
      , ("gone", aborted Gone, Left (show ConnectionClosed), [])
      , ("content not as declared", aborted Incomplete, Left (show IncompleteBody), []) ] ]

prop_write :: Property
prop_write = conjoin
  [ counterexample (show (t, what)) $ ioProperty $ do
      got <- newIORef []
      let app _ _ = pure $ response $ ContentStream Nothing [] $ \write _ -> do
            forM_ ["abc", "def"] $ \b -> do
              r <- try (write b)
              modifyIORef got (either (\(e :: SomeException) -> show e) (const "written") r :)
            pure emptyFields
          (_, onSaid) = at t isBody news
      r <- runs "GET" False app (const (pure ())) onSaid
      g <- reverse <$> readIORef got
      -- each write says its content and waits for an answer of its own; one
      -- after the stream is known to be gone says nothing
      let bodies = length . filter isBody . fst <$> r
      pure $ counterexample (show (r, g)) $ g === [expected, expected] .&&. bodies === Just sent
  -- a write looks at its box after it has said its content, so 'Between' is
  -- before the look here; after it, only whether the wait blocks differs
  | t <- [Between, Waiting]
  , (what, news, expected, sent) <-
      [ ("writable" :: String, writable, "written", 2)
      , ("gone", aborted Gone, show ConnectionClosed, 1)
      , ("content not as declared", aborted Incomplete, show ConnectionClosed, 1) ] ]

-- | A handler that waits is woken by whatever is put in its box. It goes on
-- only for what it waits for: a write that returned too soon would be
-- followed by another before its 'Writable', which the cores call a misuse.
prop_otherWake :: Property
prop_otherWake = ioProperty $ do
  answered <- newIORef False
  tooSoon <- newIORef False
  got <- newIORef []
  let later st other answer = () <$ forkIO (do
        threadDelay 20000 >> tell st other
        threadDelay 20000 >> writeIORef answered True >> tell st answer)
      check = readIORef answered >>= \a -> if a then writeIORef answered False else writeIORef tooSoon True
      app _ req = do
        c <- readChunk (requestBody req)
        check
        pure $ response $ ContentStream Nothing [] $ \write _ -> do
          forM_ ["abc", "def"] $ \b -> write b >> check
          modifyIORef got (c :) >> pure emptyFields
  r <- runs "POST" True app (const (pure ())) $ \st s -> case s of
    Want   -> later st id (content "x")     -- woken for nothing
    Body _ -> later st (content "y") writable
    _      -> pure ()
  (g, soon) <- (,) <$> readIORef got <*> readIORef tooSoon
  pure $ counterexample (show (r, g)) $
    not soon .&&. g === ["x"] .&&. fmap (filter (not . isHead) . fst) r === Just [Want, Took 1]

prop_noContent :: Property
prop_noContent = ioProperty $ do
  got <- newIORef Nothing
  let app _ req = do
        c <- readChunk (requestBody req)
        t <- readTrailers (requestBody req)
        writeIORef got (Just (c, t, bodyLength (requestBody req)))
        pure nothing
  r <- runs "GET" False app (const (pure ())) (\_ _ -> pure ())
  g <- readIORef got
  pure $ counterexample (show (r, g)) $ g === Just ("", emptyFields, Just 0) .&&. fmap (filter (not . isHead) . fst) r === Just []

prop_trailers :: Property
prop_trailers = ioProperty $ do
  got <- newIORef Nothing
  let app _ req = readTrailers (requestBody req) >>= writeIORef got . Just >> pure nothing
      sum' = fieldsFromList [(name "x-sum", value "6")]
      -- pieces too large to be joined
      piece = B.replicate 5000 65
  asked <- newIORef (0 :: Int)
  r <- runs "POST" True app (\st -> tell st (content piece) >> tell st (content piece)) $ \st s -> when (s == Want) $ do
    n <- readIORef asked
    writeIORef asked (n + 1)
    tell st (if n == 0 then content "last" else requestEnd sum')
  g <- readIORef got
  pure $ counterexample (show (r, g)) $
    g === Just sum' .&&. fmap (filter (not . isHead) . fst) r === Just [Took 5000, Took 5000, Want, Took 4, Want]

prop_file :: Property
prop_file = ioProperty $ bracket newFile removeFile $ \file -> do
  let run' :: ByteString -> Maybe FileRange -> (Said -> IO ()) -> IO (Maybe ([Said], [String]))
      run' method range onSaid = runs method False (\_ _ -> pure (response (ContentFile file range))) (const (pure ())) $ \st s -> do
        onSaid s
        when (isBody s) (tell st writable)
      bodies r = B.concat [b | Body b <- r]
      told r = [s | s <- r, not (isBody s)]
      whole n = \r -> case r of { [Head _ _ True (Just m), End _] -> m == n; _ -> False }
  a <- run' "GET" Nothing (const (pure ()))
  b <- run' "GET" (mkFileRange 100 20000) (const (pure ()))
  c <- run' "HEAD" Nothing (const (pure ()))
  d <- run' "GET" Nothing (\s -> case s of { Head {} -> setFileSize file 20000; _ -> pure () })
  pure $ conjoin
    [ counterexample "whole" $ fmap (\(r, e) -> (bodies r == octets, whole 40000 (told r), e)) a === Just (True, True, [])
    , counterexample "a range" $ fmap (\(r, e) -> (bodies r == B.take 20000 (B.drop 100 octets), whole 20000 (told r), e)) b === Just (True, True, [])
    , counterexample "HEAD" $ fmap (\(r, e) -> (bodies r, whole 40000 (told r), e)) c === Just ("", True, [])
    , counterexample "cut short" $ fmap (\(r, e) -> (bodies r == B.take 20000 octets, drop 1 (told r), e)) d === Just (True, [Abort'], [show FileShrank]) ]
  where
    octets = B.pack (take 40000 (cycle [0 .. 250]))
    newFile = do
      tmp <- getTemporaryDirectory
      (file, h) <- openBinaryTempFile tmp "handler-test"
      file <$ (B.hPut h octets >> hClose h)

prop_streamEnd :: Property
prop_streamEnd = conjoin
  [ counterexample what $ ioProperty $ do
      let app _ _ = pure $ response $ ContentStream len [name "x-sum"] $ \write _ ->
            write "abc" >> pure (fieldsFromList [(name trailer, value "6")])
      r <- runs "GET" False app (const (pure ())) (\st s -> when (isBody s) (tell st writable))
      pure $ counterexample (show r) $ case r of
        Just ([Head _ _ True l, Body "abc", end], errs) -> l === len .&&. (end, length errs) === expected
        _ -> property False
  | (what, len, trailer, expected) <-
      [ ("declared", Just 3, "x-sum", (End (fieldsFromList [(name "x-sum", value "6")]), 0))
      , ("no length", Nothing, "x-sum", (End (fieldsFromList [(name "x-sum", value "6")]), 0))
      , ("another trailer", Nothing, "x-other", (Abort', 1))
      , ("too short", Just 5, "x-sum", (Abort', 1))
      , ("too long", Just 2, "x-sum", (Abort', 1)) ] ]

prop_goneUnreported :: Property
prop_goneUnreported = ioProperty $ do
  let app _ req = nothing <$ readChunk (requestBody req)
  r <- runs "POST" True app (\st -> tell st (aborted Gone)) (\_ _ -> pure ())
  pure (r === Just ([], []))

-- the response's head, or the end that comes with it
isHead, isBody :: Said -> Bool
isHead s = case s of { Head {} -> True; End _ -> True; Body _ -> True; _ -> False }
isBody s = case s of { Body _ -> True; _ -> False }

nothing :: Response
nothing = response (ContentBytes "")

response :: Content -> Response
response = either (error . show) id . mkResponse OK emptyFields

name :: ByteString -> FieldName
name = fromJust . mkFieldName

value :: ByteString -> FieldValue
value = either (error . show) id . mkFieldValue
