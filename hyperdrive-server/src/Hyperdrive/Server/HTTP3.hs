{-# LANGUAGE LambdaCase, OverloadedStrings, PatternSynonyms #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}
-- | HTTP/3 over the QUIC driver (docs/quic-design.md, step 7, "The driver"):
-- the IO around 'Hyperdrive.HTTP3.Connection.step'.
--
-- The connection's owner thread makes every call of 'Running', and holds the
-- core's state. Each request's handler runs in a thread of its own
-- ("Hyperdrive.Server.Handler"): what it says goes to the connection's inbox,
-- which the next 'runTick' empties, and what it is told goes to its box.
module Hyperdrive.Server.HTTP3
  ( http3
  ) where

import Control.Exception
import Control.Monad (forM_, unless)
import qualified Data.ByteString as B
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Hyperdrive.HTTP3.Connection (AbortReason(..), Input(..), Output(..), RequestHead(..), ResponseHead(..))
import qualified Hyperdrive.HTTP3.Connection as H3
import Hyperdrive.HTTP3.Error (ErrorCode(..), pattern InternalError, pattern NoError)
import Hyperdrive.Semantics.Field (FieldValue)
import Hyperdrive.Semantics.Message
import Hyperdrive.Server.EditRef (editRef)
import Hyperdrive.Server.Handler
import Hyperdrive.Server.QUIC.Protocol (Action, Connection(..), Protocol(..), Running(..), Said(..), StreamId(..), Time)
import Hyperdrive.Server.Settings
import Hyperdrive.TLS.QUIC (randomBytes)

-- | The protocol, for an application, given the value of the @Date@ field
-- now.
http3 :: Settings -> H3.Config -> IO FieldValue -> Application -> Protocol
http3 settings config date app = Protocol
  { protocolALPN = "h3"
  , protocolBug = code InternalError
    -- what is left after the grace was asked for and not answered; the
    -- client was told by the GOAWAY which requests were taken up
  , protocolStopped = code NoError
  , protocolStart = start settings config date app
  }
  where code (ErrorCode n) = n

-- | A connection's, for its owner thread, but for the inbox.
data Env = Env
  { envSettings :: !Settings
  , envConnection :: !Connection
  , envSide     :: !(Side StreamId Input)
  , envConn     :: !(IORef H3.Conn)
  , envInbox    :: !(IORef [Input])                   -- ^ from handlers, newest first
  , envStreams  :: !(IORef (IntMap.IntMap Stream))    -- ^ of each handler that has not said it is done
  , envTooLarge :: !(IORef Bool)                      -- ^ a response was, for this client, and that was reported
  }

start :: Settings -> H3.Config -> IO FieldValue -> Application -> Connection -> Time -> IO (Running, Said)
start settings config date app connection _ = do
  seed <- B.foldl' (\n w -> n * 256 + fromIntegral w) 0 <$> randomBytes 8
  inbox <- newIORef []
  env <- Env settings connection (http3Side settings date connection inbox app)
    <$> newIORef (H3.newConn config seed) <*> pure inbox <*> newIORef IntMap.empty <*> newIORef False
  pure (Running
    { runEvent = \now e -> said env =<< feed env now [FromQuic e]
    , runTick = tick env
    , runStop = \now -> said env =<< feed env now [Shutdown]
    , runEnd = const (end env) }, Said [] Nothing)

-- | What the handlers have said, in the order they said it, and then the
-- core's deadline. It is taken to have passed at the time given, and not
-- only after it, as the owner calls for it then (docs/quic-design.md, 7d).
tick :: Env -> Time -> IO Said
tick env now = do
  msgs <- reverse <$> editRef (envInbox env) (\m -> ([], m))
  forM_ msgs $ \case
    HandlerDone sid -> modifyIORef' (envStreams env) (IntMap.delete (key sid))
    _ -> pure ()
  due <- maybe False (<= now) . H3.nextDeadline <$> readIORef (envConn env)
  actions <- feed env now (msgs ++ [TimedOut | due])
  said env actions

-- | With the core's deadline, as every call has to say it.
said :: Env -> [Action] -> IO Said
said env actions = Said actions . H3.nextDeadline <$> readIORef (envConn env)

-- | Give the core these inputs, act on what it says for handlers, and
-- return what it says for QUIC.
feed :: Env -> Time -> [Input] -> IO [Action]
feed env now inputs = if null inputs then pure [] else do
  conn <- readIORef (envConn env)
  let (conn', outs) = H3.step now inputs conn
  writeIORef (envConn env) $! conn'
  failed <- concat <$> mapM (act env) outs
  let actions = [ a | ToQuic a <- outs ]
  -- those whose handlers could not start, which the core answers
  (actions ++) <$> feed env now failed

-- | What one output asks of the driver, and what the core is then to be
-- told at once.
act :: Env -> Output -> IO [Input]
act env = \case
  ToQuic _ -> none
  NewRequest sid h -> startHandler env sid h
  Content sid d -> deliver sid (content d)
  RequestEnd sid t -> deliver sid (requestEnd t)
  RequestAborted sid r -> deliver sid (aborted (case r of { ContentNotAsDeclared -> Incomplete; _ -> Gone }))
  Writable sid -> deliver sid writable
  -- once, as a client that takes next to nothing could fill the log
  TooLargeForClient _ -> do
    told <- readIORef (envTooLarge env)
    writeIORef (envTooLarge env) True
    [] <$ unless told (settingsOnException (envSettings env) (toException ResponseTooLargeForClient))
  ProtocolMisuse m -> [] <$ settingsOnException (envSettings env) (toException (HTTP3DriverBug m))
  where
    none = pure []
    -- a stream whose handler has returned is not there
    deliver sid news = [] <$ (readIORef (envStreams env) >>= mapM_ (`tell` news) . IntMap.lookup (key sid))

-- | The handler of a request whose head is whole. The client's address is
-- the one it has now.
startHandler :: Env -> StreamId -> RequestHead -> IO [Input]
startHandler env sid h = do
  st <- newStream
  from <- peer (envConnection env)
  let context = Context { contextPeer = from, contextLocal = local (envConnection env), contextSecure = True }
  -- it is there before its handler can say anything, and until that says it
  -- is done
  modifyIORef' (envStreams env) (IntMap.insert (key sid) st)
  r <- try $ fork (envConnection env) $
    runHandler (envSide env) context sid st (requestControl h) (requestHasContent h)
      `finally` post (envSide env) [HandlerDone sid]
  case r of
    Right () -> pure []
    Left e | Just (SomeAsyncException _) <- fromException e -> throwIO e
           | otherwise -> do
               modifyIORef' (envStreams env) (IntMap.delete (key sid))
               settingsOnException (envSettings env) e
               pure [HandlerDone sid]

-- | The connection is over, whatever ended it: every handler that waits, or
-- that is about to, finds it so.
end :: Env -> IO ()
end env = readIORef (envStreams env) >>= mapM_ (`tell` aborted Gone)

key :: StreamId -> Int
key (StreamId n) = fromIntegral n

-- | What a handler says is a list of inputs for the owner, which is then
-- woken.
http3Side :: Settings -> IO FieldValue -> Connection -> IORef [Input] -> Application -> Side StreamId Input
http3Side settings date connection inbox app = Side
  { sideVersion  = HTTP_3
  , sideSettings = settings
  , sideDate     = date
  , sideApp      = app
  , post = \inputs -> do
      editRef inbox (\m -> (reverse inputs ++ m, ()))
      wake connection
  , respond      = \sid status fields hasContent len -> Respond sid (ResponseHead status fields hasContent len)
  , writeBody    = WriteBody
  , endBody      = EndBody
  , abort        = Abort
  , wantContent  = WantContent
  , consumed     = Consumed }
