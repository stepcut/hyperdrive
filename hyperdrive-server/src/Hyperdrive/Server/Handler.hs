{-# LANGUAGE BangPatterns, OverloadedStrings, PatternSynonyms, ScopedTypeVariables #-}
-- | What a request's handler does on a connection that serves many at once,
-- HTTP/2 and HTTP/3 alike: it reads the request, and sends its response, by
-- saying things to the connection's owner ('Side'); and the owner answers
-- through the stream's box ('News').
--
-- The decisions are docs/http2-driver-design.md's (V2 to V4) and, by number,
-- docs/http2-core-design.md's (C5, D5, D6).
module Hyperdrive.Server.Handler
  ( -- * The handler
    Side(..)
  , runHandler
    -- * What the owner tells it
  , Stream
  , newStream
  , News
  , tell
  , content
  , requestEnd
  , aborted
  , Cut(..)
  , writable
    -- * For the tests
  , addPiece
  ) where

import Control.Concurrent.MVar
import Control.Exception
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import Data.Maybe (isJust)
import Data.Sequence (Seq, ViewL(..), ViewR(..), viewl, viewr, (|>))
import qualified Data.Sequence as Seq
import Data.Word (Word64)
import Hyperdrive.Semantics.ControlData (RequestControl(..))
import Hyperdrive.Semantics.Field
import Hyperdrive.Semantics.Message
import Hyperdrive.Semantics.Method (pattern HEAD)
import Hyperdrive.Semantics.Status (Status, pattern ServiceUnavailable)
import Hyperdrive.Server.Settings
import System.IO (IOMode(..), SeekMode(..), hFileSize, hSeek, withBinaryFile)
import System.Timeout (timeout)

-- | A connection, to its handlers: with streams named @s@, and @i@ for what
-- its owner is told. One for the connection, whose functions are the
-- protocol core's own inputs.
data Side s i = Side
  { sideVersion  :: !HttpVersion
  , sideSettings :: !Settings
  , sideDate     :: IO FieldValue            -- ^ the @Date@ field's value now
  , sideApp      :: Application
  , post         :: [i] -> IO ()
    -- ^ for the owner, in this order and with nothing of the same stream
    -- between them, and the owner is woken; it never waits
  , respond      :: s -> Status -> Fields -> Bool -> Maybe Word64 -> i  -- ^ whether content follows, and its length
  , writeBody    :: s -> ByteString -> i       -- ^ answered with 'writable', or the stream is 'aborted'
  , endBody      :: s -> Fields -> i
  , abort        :: s -> i
  , wantContent  :: s -> i
  , consumed     :: s -> Int -> i
  }

-- | What the owner and a stream's handler share (V3).
data Stream = Stream
  { streamWake :: !(MVar ())
  , streamBox  :: !(IORef Box)
  }

-- | What the owner has for a handler.
data Box = Box
  { boxContent  :: !(Seq ByteString)   -- ^ request content not yet read
  , boxEnd      :: !(Maybe Fields)     -- ^ the request's end, with its trailers
  , boxAborted  :: !(Maybe Cut)        -- ^ once set it stays
  , boxWritable :: !Bool               -- ^ the answer to the last write (C5)
  }

-- | Why a stream ended early: its content was not as declared, or anything
-- else.
data Cut = Incomplete | Gone
  deriving (Eq, Show)

newStream :: IO Stream
newStream = Stream <$> newEmptyMVar <*> newIORef (Box Seq.empty Nothing Nothing False)

-- | A change to a stream's box.
type News = Box -> Box

content :: ByteString -> News
content d b = b { boxContent = addPiece d (boxContent b) }

requestEnd :: Fields -> News
requestEnd t b = b { boxEnd = Just t }

aborted :: Cut -> News
aborted r b = b { boxAborted = Just r }

writable :: News
writable b = b { boxWritable = True }

-- | Put into the box, and the handler woken. From any thread; it never
-- waits.
tell :: Stream -> News -> IO ()
tell st news = do
  atomicModifyIORef' (streamBox st) (\b -> (news b, ()))
  void (tryPutMVar (streamWake st) ())

-- | A piece of content after those not yet read, joined with the last of
-- them while that is no more than twice its size and the two fit in 4 KiB.
--
-- Flow control counts a DATA frame's octets, but holding one costs about
-- 100 more: a megabyte sent an octet a frame to a handler that does not
-- read held 100 MB (the CVE audit, 2026-12-23; grpc-go's CVE-2026-84304).
-- Joined, a piece under 2 KiB is followed by one under half its size or
-- by one over 2 KiB, so there are about a dozen and one for each 2 KiB
-- held, and an octet is copied only into a piece half as large again, so
-- about twenty times at most. Pieces of 4 KiB or more, an ordinary
-- upload's, are never copied.
addPiece :: ByteString -> Seq ByteString -> Seq ByteString
addPiece !d ds = case viewr ds of
  before :> l | B.length l <= 2 * B.length d, B.length l + B.length d <= 4096 -> addPiece (l <> d) before
  _ -> ds |> d

-- | A request's handler, from its head to its response's end. What the
-- application throws is reported, and the owner told if the response had
-- begun; asynchronous exceptions go through. The caller then says that the
-- handler is done, in any case.
runHandler :: Side s i -> Context -> s -> Stream -> RequestControl -> Bool -> IO ()
runHandler side context sid st rc hasContent = do
  let body = RequestBody
        { bodyLength   = if hasContent then controlContentLength rc else Just 0
        , readChunk    = if hasContent then readChunkFrom side sid st else pure B.empty
        , readTrailers = if hasContent then readTrailersFrom side sid st else pure emptyFields }
  case mkRequest (sideVersion side) (controlMethod rc) (controlTarget rc) (controlFields rc) body of
    -- the core's 500 answers it when the handler is done
    Left e -> report (InvalidRequestFromCore e)
    Right req0 -> do
      let req = setAcceptsTrailers (controlAcceptsTrailers rc) req0
      started <- newIORef False
      r <- try (limited (sideApp side context req >>= sendResponse side sid st req started))
      hasStarted <- readIORef started
      case r of
        Right (Just ()) -> pure ()
        -- the handler time limit expired: 503, or the response cut off;
        -- only this stream ends (V4)
        Right Nothing
          | hasStarted -> post side [abort side sid]
          | otherwise -> do
              date <- sideDate side
              post side [ respond side sid ServiceUnavailable (withDate date emptyFields) True (Just 0)
                       , endBody side sid emptyFields ]
        Left e
          | Just ConnectionClosed <- fromException e -> pure ()
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> do
              settingsOnException (sideSettings side) e
              -- S3: the core answers 500 before the response starts;
              -- after, the stream is reset
              when hasStarted (post side [abort side sid])
  where
    report = settingsOnException (sideSettings side) . toException
    limited act' = case settingsHandlerTimeLimit (sideSettings side) of
      Nothing -> Just <$> act'
      Just t  -> timeout t act'

data Taken = Chunk !ByteString | Ended | Failed !Cut | Nothing'

-- | The next chunk of the request's content (V3, D6): what the owner has
-- passed on, its credit returned with 'Consumed'; with nothing there,
-- 'WantContent' and a wait. After the end, @""@. A stream that ended
-- early throws: 'IncompleteBody' if its content was not as declared,
-- 'ConnectionClosed' otherwise (D5).
readChunkFrom :: Side s i -> s -> Stream -> IO ByteString
readChunkFrom side sid st = go False
  where
    go asked = do
      taken <- atomicModifyIORef' (streamBox st) $ \b -> case boxAborted b of
        Just r -> (b, Failed r)
        Nothing -> case viewl (boxContent b) of
          d :< rest -> (b { boxContent = rest }, Chunk d)
          EmptyL | isJust (boxEnd b) -> (b, Ended)
                 | otherwise -> (b, Nothing')
      case taken of
        Chunk d -> post side [consumed side sid (B.length d)] >> pure d
        Ended -> pure B.empty
        Failed Incomplete -> throwIO IncompleteBody
        Failed Gone -> throwIO ConnectionClosed
        Nothing' -> do
          unless asked (post side [wantContent side sid])
          takeMVar (streamWake st)
          go True

-- | Read and drop what is left of the content, then give its trailers.
readTrailersFrom :: Side s i -> s -> Stream -> IO Fields
readTrailersFrom side sid st = do
  chunk <- readChunkFrom side sid st
  if not (B.null chunk) then readTrailersFrom side sid st else
    maybe emptyFields id . boxEnd <$> readIORef (streamBox st)

-- | Write response content and wait for its 'Writable' (C5): every
-- write gets exactly one, or the stream is aborted.
write :: Side s i -> s -> Stream -> ByteString -> IO ()
write side sid st b = do
  post side [writeBody side sid b]
  let go = do
        r <- atomicModifyIORef' (streamBox st) $ \x -> case boxAborted x of
          Just _ -> (x, Just False)
          Nothing | boxWritable x -> (x { boxWritable = False }, Just True)
                  | otherwise -> (x, Nothing)
        case r of
          Just True -> pure ()
          Just False -> throwIO ConnectionClosed
          Nothing -> takeMVar (streamWake st) >> go
  go

sendResponse :: Side s i -> s -> Stream -> Request -> IORef Bool -> Response -> IO ()
sendResponse side sid st req started resp0 = do
  resp <- either (throwIO . InvalidResponse) pure (checkResponseFor req resp0)
  date <- sideDate side
  let fields = withDate date (responseHeaders resp)
      begin hasContent len = do
        writeIORef started True
        pure (respond side sid (responseStatus resp) fields hasContent len)
      isAborted = isJust . boxAborted <$> readIORef (streamBox st)
  case responseContent resp of
    ContentNone -> begin False Nothing >>= \r -> post side [r]
    -- the head, the content and its end together: the content's
    -- Writable is not waited for, since nothing is written after it
    ContentBytes b -> begin True (Just (fromIntegral (B.length b))) >>= \r ->
      post side [r, writeBody side sid b, endBody side sid emptyFields]
    ContentFile path range -> withBinaryFile path ReadMode $ \hdl -> do
      size <- fromIntegral <$> hFileSize hdl
      (offset, len) <- case range of
        Nothing -> pure (0, size)
        Just r | rangeOffset r + rangeLength r <= size -> pure (rangeOffset r, rangeLength r)
               | otherwise -> throwIO FileRangeOutside
      begin True (Just len) >>= \r -> post side [r]
      -- a response to HEAD has no content to send; frames carry 16 KiB
      -- at most, so the file is read in pieces of that size (D5)
      unless (requestMethod req == HEAD) $ do
        hSeek hdl AbsoluteSeek (fromIntegral offset)
        let copy 0 = pure ()
            copy n = do
              chunk <- B.hGetSome hdl (fromIntegral (min n 16384))
              when (B.null chunk) (throwIO FileShrank)
              write side sid st chunk
              copy (n - fromIntegral (B.length chunk))
        copy (len :: Word64)
      post side [endBody side sid emptyFields]
    ContentStream len _ produce -> do
      begin True len >>= \r -> post side [r]
      written <- newIORef (0 :: Word64)
      let write' b = do
            gone <- isAborted
            when gone (throwIO ConnectionClosed)
            modifyIORef' written (+ fromIntegral (B.length b))
            write side sid st b
      -- V3: the core sends what a write gives it as soon as it can, so
      -- there is nothing held back to flush
      trailers <- produce write' (pure ())
      n <- readIORef written
      case len of
        Just declared | declared /= n -> throwIO (StreamLengthMismatch declared n)
        _ -> pure ()
      checked <- either (throwIO . InvalidTrailers) pure (checkTrailers resp trailers)
      post side [endBody side sid checked]
