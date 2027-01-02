{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | HTTP/0.9 over QUIC, by the name of @hq-interop@, for tests against
-- other people's clients (docs/quic-design.md, step 6, part 6e). It is not
-- for a server that anyone relies on. A request is @GET /path@ and the end
-- of its stream; the answer is the file and the end of it, with no status:
-- whatever is wrong is a reset of that stream.
--
-- A handler begins only when a request is whole, so requests that never
-- end hold no threads. HTTP/3's rules for how long an answer may take are
-- step 7's: a client that never reads holds a handler until it goes.
-- 'directory' follows links, and is for a directory of ordinary files: a
-- pipe there would hold a handler too.
module HTTP09
  ( hq
  , Site
  , directory
  , requestLimit
  , requestTime
  , refused
    -- * For its tests
  , pathOf
  ) where

import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import Hyperdrive.QUIC.Time (Duration, addDuration, milliseconds)
import Hyperdrive.Server.QUIC.Protocol
import System.Directory (doesFileExist)
import System.IO (IOMode(..), withBinaryFile)

-- | What there is at a path, if anything: an action that gives its octets,
-- a chunk at a time, to the function it is given.
type Site = ByteString -> IO (Maybe ((ByteString -> IO ()) -> IO ()))

-- | The files under a directory.
directory :: FilePath -> Site
directory root path = do
  let file = root ++ BC.unpack path
  there <- doesFileExist file
  pure $ if not there then Nothing else Just $ \put -> withBinaryFile file ReadMode $ \h ->
    let go = B.hGetSome h 32768 >>= \bs -> unless (B.null bs) (put bs >> go) in go

-- | Octets of a request.
requestLimit :: Int
requestLimit = 4096

-- | From a stream's opening to the end of its request.
requestTime :: Duration
requestTime = milliseconds 10000

-- | The code of every reset.
refused :: Word64
refused = 1

-- | The path of a request that is whole; Nothing if it is not one, or
-- could name something outside the site.
pathOf :: ByteString -> Maybe ByteString
pathOf request = do
  path <- B.stripPrefix "GET " (BC.dropWhileEnd (`elem` ("\r\n " :: String)) request)
  guard ("/" `B.isPrefixOf` path && BC.all allowed path && not (".." `B.isInfixOf` path))
  pure path
  where allowed c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("./_-" :: String)

-- | A request that is not whole yet.
data Ask = Ask
  { askText  :: !ByteString
  , askUntil :: !Time
  }

-- | An answer on its way.
data Answer = Answer
  { anPiece :: !(TVar Piece)  -- ^ what its handler has to say next
  , anRoom  :: !Bool          -- ^ the last 'Send' was answered
  , anLeft  :: !(TVar Bool)   -- ^ the client wants no more of it
  }

data Piece = Nought | Chunk !ByteString | End | Failed

-- | Thrown in a handler whose octets nobody wants any more.
data NotWanted = NotWanted
  deriving Show

instance Exception NotWanted

hq :: Site -> Protocol
hq site = Protocol
  { protocolALPN = "hq-interop"
  , protocolBug = 1
  , protocolStopped = 0
  , protocolStart = start site
  }

start :: Site -> Connection -> Time -> IO (Running, Said)
start site conn _ = do
  asks <- newIORef Map.empty
  answers <- newIORef Map.empty
  ready <- newTVarIO []
  over <- newTVarIO False
  let -- every one of these runs in the connection's thread

      said actions = Said actions . soonest <$> readIORef asks
      soonest m = if Map.null m then Nothing else Just (minimum (askUntil <$> m))

      -- a request that will not be answered. The stream may still bring some
      refuse sid stop = do
        modifyIORef' asks (Map.delete sid)
        pure ([ Stop sid refused | stop ] ++ [Reset sid refused, Release sid])

      arrived now sid bs fin = Map.lookup sid <$> readIORef asks >>= \case
        Nothing -> pure []
        Just ask
          | B.length text > requestLimit -> refuse sid (not fin)
          | not fin -> [] <$ modifyIORef' asks (Map.insert sid ask { askText = text })
          | now >= askUntil ask -> refuse sid False
          | otherwise -> case pathOf text of
              Nothing -> refuse sid False
              Just path -> do
                modifyIORef' asks (Map.delete sid)
                answer <- Answer <$> newTVarIO Nought <*> pure True <*> newTVarIO False
                modifyIORef' answers (Map.insert sid answer)
                [] <$ fork conn (handler sid answer path)
          where text = askText ask <> bs

      -- what its handler has said, if the connection may take it now
      next sid = Map.lookup sid <$> readIORef answers >>= \case
        Just answer | anRoom answer -> atomically (swapTVar (anPiece answer) Nought) >>= \case
          Nought -> pure []
          Chunk bs -> [Send sid [bs] False] <$ modifyIORef' answers (Map.insert sid answer { anRoom = False })
          End -> [Send sid [] True, Release sid] <$ modifyIORef' answers (Map.delete sid)
          Failed -> [Reset sid refused, Release sid] <$ modifyIORef' answers (Map.delete sid)
        _ -> pure []

      event now = \case
        Opened sid | bidirectional sid -> [] <$ modifyIORef' asks (Map.insert sid (Ask B.empty (addDuration now requestTime)))
                   | otherwise -> pure [Stop sid refused]
        Arrived sid bs fin -> ([ Consumed sid (B.length bs) | not (B.null bs) ] ++) <$> arrived now sid bs fin
        WasReset sid _ -> Map.member sid <$> readIORef asks >>= \waits -> if waits then refuse sid False else pure []
        -- its sending part was reset with that
        WasStopped sid _ -> do
          asked <- Map.member sid <$> readIORef asks
          answer <- Map.lookup sid <$> readIORef answers
          modifyIORef' asks (Map.delete sid)
          modifyIORef' answers (Map.delete sid)
          mapM_ (atomically . (`writeTVar` True) . anLeft) answer
          pure [ Release sid | asked || not (null answer) ]
        Writable sid _ -> modifyIORef' answers (Map.adjust (\a -> a { anRoom = True }) sid) >> next sid
        Acknowledged {} -> pure []
        Finished {} -> pure []
        PeerAllows {} -> pure []
        ProbeCame {} -> pure []

      tick now = do
        late <- Map.keys . Map.filter ((<= now) . askUntil) <$> readIORef asks
        gone <- concat <$> mapM (`refuse` True) late
        (gone ++) . concat <$> (mapM next =<< atomically (swapTVar ready []))

      -- and these in the handler's
      handler sid answer path = do
        let say piece = do
              atomically $ do
                ended <- (||) <$> readTVar over <*> readTVar (anLeft answer)
                when ended (throwSTM NotWanted)
                readTVar (anPiece answer) >>= \case { Nought -> pure (); _ -> retry }
                writeTVar (anPiece answer) piece
                modifyTVar' ready (sid :)
              wake conn
        r <- try (site path >>= mapM ($ \bs -> unless (B.null bs) (say (Chunk bs))))
        handle (\NotWanted -> pure ()) $ case r of
          Right (Just ()) -> say End
          Right Nothing -> say Failed
          Left e | Just NotWanted <- fromException e -> pure ()
                 | Just (SomeAsyncException _) <- fromException e -> throwIO e
                 | otherwise -> say Failed
  begun <- said []
  pure (Running
    { runEvent = \now e -> event now e >>= said
    , runTick = \now -> tick now >>= said
      -- HTTP/0.9 cannot say that it will answer no more, and nothing here
      -- knows when the last answer has arrived: the grace is for that
    , runStop = const (said [])
    , runEnd = \_ -> atomically (writeTVar over True) }, begun)

-- | RFC 9000 Section 2.1: the second bit of its ID.
bidirectional :: StreamId -> Bool
bidirectional (StreamId n) = n `div` 2 `mod` 2 == 0
