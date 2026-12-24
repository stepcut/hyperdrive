{-# LANGUAGE OverloadedStrings, PatternSynonyms, LambdaCase, BangPatterns #-}
-- | Serving one connection: the protocol chosen from its first octets
-- (docs/http2-driver-design.md, V6), and the HTTP/1.1 driver, the IO
-- around 'Hyperdrive.HTTP1.Connection.step' (docs/server-design.md).
--
-- Everything for an HTTP/1.1 connection happens in one thread, the
-- application's handler included, so the connection's state is an
-- 'IORef' that only that thread touches. HTTP/2 connections are served
-- by "Hyperdrive.Server.HTTP2".
module Hyperdrive.Server.Connection
  ( -- * Applications
    Application
  , Context(..)
    -- * Settings
  , Settings(..)
  , Timeouts(..)
  , defaultSettings
  , defaultTimeouts
    -- * Serving
  , serveConnection
  , serveConnectionTLS
  , ConnectionClosed(..)
  , ServerError(..)
  ) where

import Control.Concurrent (yield)
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import Data.Maybe (isJust)
import Data.Word (Word64)
import Hyperdrive.HTTP1.Connection
import qualified Hyperdrive.HTTP2.Connection as H2
import Hyperdrive.HTTP1.Target (TargetContext(..))
import Hyperdrive.Semantics.Field
import Hyperdrive.Semantics.Message
import Hyperdrive.Semantics.Method (pattern HEAD)
import Hyperdrive.Semantics.Status (Status, pattern InternalServerError, pattern ServiceUnavailable)
import Hyperdrive.Semantics.URI (pattern HTTP, pattern HTTPS)
import Hyperdrive.Server.HTTP2 (serveHTTP2)
import Hyperdrive.Server.Settings
import Hyperdrive.Server.Timer
import Hyperdrive.Server.TLS (TLSServer, handshakeTLS)
import Hyperdrive.Server.Transport
import qualified Hyperdrive.Server.Wait as Wait
import System.IO (IOMode(..), SeekMode(..), hFileSize, hSeek, withBinaryFile)
import System.Timeout (timeout)

------------------------------------------------------------------------------
-- State
------------------------------------------------------------------------------

data Env = Env
  { envSettings :: !Settings
  , envWake     :: !(MVar Wake)     -- ^ filled by whatever wakes the connection
  , envTransport :: !Transport
  , envContext  :: !Context
  , envApp      :: Application
  , envTimer    :: !Timer
    -- The connection's state, each part in a reference of its own: as
    -- one record in one reference, every change (a dozen a request)
    -- allocated the whole record again. Each is written evaluated:
    -- written lazily, a write leaves a thunk for the next read to run
    -- (ticky counted about ten a request), and one that refers to the
    -- value before it keeps every earlier one alive.
  , envConn     :: !(IORef Conn)
  , envPending  :: !(IORef [Output])      -- ^ outputs not yet acted on, oldest first
  , envOut      :: !(IORef [ByteString])  -- ^ to write, newest first
  , envOutBytes :: !(IORef Int)
  , envWrote    :: !(IORef Bool)          -- ^ something was written since the last wait for input
  , envClosed   :: !(IORef Bool)          -- ^ the core said Close
  , envBroken   :: !(IORef Bool)          -- ^ a write failed: the client has gone
  , envShutdownSeen :: !(IORef Bool)
  , envTimerFor :: !(IORef TimerFor)      -- ^ the phase the timer is for, and its deadline
  , envBodyCredit :: !(IORef Int)         -- ^ microseconds this request may still wait for its body ('bodyWaited')
  }

-- | Strict, and the deadline evaluated before it is stored: a lazy
-- deadline that referred to the previous state kept every earlier
-- state alive for as long as the connection lasted.
data TimerFor = TimerFor !Phase !Word64

data BodyState = BodyOpen | BodyEnded !Fields | BodyFailed

------------------------------------------------------------------------------
-- The connection
------------------------------------------------------------------------------

-- | Serve one connection until it closes. Its timeouts, and the signal
-- to shut down ('beginShutdown'), come through the given 'Timers' (see
-- 'withTimers'). The transport is closed at the end whatever happens;
-- asynchronous exceptions (the thread being killed) are rethrown after
-- that.
serveConnection :: Settings -> Timers -> Transport -> Context -> Application -> IO ()
serveConnection settings timers transport context app = do
  wake <- newEmptyMVar
  withTimer timers (void . tryPutMVar wake) (transportAbort transport) $ \timer ->
    (chooseProtocol settings timer wake transport >>= \case
       Nothing -> pure ()
       Just (True, first) | Just config <- settingsHTTP2 settings ->
         serveHTTP2 settings config timer wake transport context app first
       Just (_, first) -> serveHTTP1 settings timer wake transport context app first)
      `finally` transportClose transport

-- | Serve a TLS connection (docs/tls-design.md), given the monotonic
-- clock ('GHC.Clock.getMonotonicTimeNSec') read when it was accepted:
-- the handshake within the handshake timeout from then (T4), then
-- HTTP/2 if ALPN agreed @h2@,
-- HTTP/1.1 otherwise; never h2c on TLS (T2). The socket is closed at the
-- end whatever happens, and the TLS session freed with it (space-leak
-- review L-5).
--
-- = https://www.rfc-editor.org/rfc/rfc9113#section-3.3
-- # This only affects the
-- # establishment of HTTP/2 connections over cleartext TCP; HTTP/2
-- # connections over TLS MUST use protocol negotiation in TLS [TLS-ALPN].
serveConnectionTLS :: Settings -> Timers -> TLSServer -> Word64 -> Transport -> Context -> Application -> IO ()
serveConnectionTLS settings timers server acceptedAt sock context app = do
  wake <- newEmptyMVar
  -- the socket, until the handshake gives the TLS transport, whose close
  -- frees the session too
  closing <- newIORef sock
  withTimer timers (void . tryPutMVar wake) (transportAbort sock) $ \timer ->
    (do let deadline = deadlineFrom acceptedAt (timeoutHandshake (settingsTimeouts settings))
        handshakeTLS server timer wake sock deadline >>= \case
          Nothing -> pure ()
          Just (tls, alpn) -> do
            writeIORef closing tls
            let context' = context { contextSecure = True }
            -- the first plaintext, within the idle timeout: an HTTP/1.1
            -- driver takes no input as the end
            chooseProtocol settings { settingsHTTP2 = Nothing } timer wake tls >>= \case
              Nothing -> pure ()
              -- = https://www.rfc-editor.org/rfc/rfc7301#section-3.2
              -- # The protocol identified in the
              -- # "application_layer_protocol_negotiation" extension type in the
              -- # ServerHello SHALL be definitive for the connection, until
              -- # renegotiated.
              -- = https://www.rfc-editor.org/rfc/rfc7301#section-3.2
              -- # The server SHALL NOT respond with a selected protocol
              -- # and subsequently use a different protocol for application data
              -- # exchange.
              -- (h2 is selected only when HTTP/2 is on, so the two agree)
              Just (_, first) -> case (alpn, settingsHTTP2 settings) of
                (Just "h2", Just config) -> serveHTTP2 settings config timer wake tls context' app first
                _ -> serveHTTP1 settings timer wake tls context' app first)
      `finally` (readIORef closing >>= transportClose)

-- = https://www.rfc-editor.org/rfc/rfc9113#section-3.3
-- # A client that knows that a server supports HTTP/2 can establish a TCP
-- # connection and send the connection preface (Section 3.4) followed by
-- # HTTP/2 frames.

-- | Read the connection's first octets and choose its protocol (D2, V6):
-- HTTP/2 if they are its client preface, HTTP/1.1 otherwise, with what
-- was read. While what has arrived is a prefix of the preface (and
-- HTTP/2 is on), wait for more: an HTTP/1.1 request differs at its first
-- octet, or its second for @POST@ and @PUT@. 'Nothing' if the connection
-- ends, times out (the idle timeout) or the server shuts down before
-- there is anything to serve.
chooseProtocol :: Settings -> Timer -> MVar Wake -> Transport -> IO (Maybe (Bool, ByteString))
chooseProtocol settings timer wake transport = do
  deadline <- deadlineIn timer (timeoutIdle (settingsTimeouts settings))
  let h2 = isJust (settingsHTTP2 settings)
      decide buf
        | h2, B.length buf < B.length H2.connectionPreface, buf `B.isPrefixOf` H2.connectionPreface = go buf
        | otherwise = pure (Just (h2 && H2.connectionPreface `B.isPrefixOf` buf, buf))
      go buf = transportTryRecv transport >>= \case
        Just bs | B.null bs -> pure (if B.null buf then Nothing else Just (False, buf))
                | otherwise -> decide (buf <> bs)
        Nothing -> Wait.waitFor timer wake transport True False deadline True (pure False) >>= \case
          WakeReadable -> go buf
          _ -> pure Nothing
  go B.empty

-- | Serve an HTTP/1.1 connection whose first octets have been read.
serveHTTP1 :: Settings -> Timer -> MVar Wake -> Transport -> Context -> Application -> ByteString -> IO ()
serveHTTP1 settings timer wake transport context app first = do
    let config = settingsConfig settings
        target = configTarget config
        config' = config { configTarget = target { contextScheme = if contextSecure context then HTTPS else HTTP } }
    env <- Env settings wake transport context app timer
      <$> newIORef (newConn config') <*> newIORef [] <*> newIORef [] <*> newIORef 0
      <*> newIORef False <*> newIORef False <*> newIORef False <*> newIORef False
      <*> newIORef (TimerFor Closed 0) <*> newIORef 0
    r <- try (received env first >> mainLoop env)
    case r of
      -- what the core had to say before closing (a 400, say) is still sent
      Left e | Just ConnectionClosed <- fromException e -> linger env
             | Just (_ :: IOException) <- fromException e -> pure ()
             | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
             | otherwise -> settingsOnException settings e
      Right () -> linger env

mainLoop :: Env -> IO ()
mainLoop env = do
  closed <- readIORef (envClosed env)
  unless closed $ do
    pending <- readIORef (envPending env)
    case pending of
      [] -> waitInput env
      (o : rest) -> do
        writeIORef (envPending env) $! rest
        case o of
          NeedInput    -> waitInput env
          NewRequest h -> serveRequest env h
          _            -> pure ()
    mainLoop env

-- | Feed the core an input, and act on what it says: writes are
-- buffered, Close is noted, misuse reported, and the rest queued for
-- whoever is waiting for it.
feed :: Env -> Input -> IO ()
feed env input = do
  conn <- readIORef (envConn env)
  let (conn', outs) = step input conn
  writeIORef (envConn env) $! conn'
  mapM_ act outs
  buffered <- readIORef (envOutBytes env)
  when (buffered > 16384) (flush env)
  where
    act = \case
      Send bs -> do
        modifyIORef' (envOut env) (reverse bs ++)
        modifyIORef' (envOutBytes env) (+ sum (map B.length bs))
      Close -> writeIORef (envClosed env) True
      ProtocolMisuse m -> settingsOnException (envSettings env) (toException (DriverBug m))
      o -> modifyIORef' (envPending env) (++ [o])

-- | Write what is buffered, in one vectored write. If the client has
-- gone, or does not read within the write timeout, the connection is
-- broken and 'ConnectionClosed' thrown.
flush :: Env -> IO ()
flush env = do
  isBroken <- readIORef (envBroken env)
  when isBroken (throwIO ConnectionClosed)
  out <- readIORef (envOut env)
  unless (null out) $ do
    writeIORef (envOut env) []
    writeIORef (envOutBytes env) 0
    writeIORef (envWrote env) True
    -- a write that does not finish in time is made to fail by the
    -- ticker, which aborts the transport
    armWrite (envTimer env) =<< deadlineIn (envTimer env) (timeoutWrite (settingsTimeouts (envSettings env)))
    r <- try (transportSendMany (envTransport env) (reverse out))
    disarm (envTimer env)
    case r of
      Right () -> pure ()
      Left (_ :: IOException) -> broken
  where
    broken = do
      writeIORef (envBroken env) True
      writeIORef (envClosed env) True
      throwIO ConnectionClosed

-- | Wait for input, the phase's timer, or shutdown, whichever comes
-- first (S4), and feed the core what happened.
waitInput :: Env -> IO ()
waitInput env = do
  flush env  -- what is buffered goes out before waiting
  -- After a response the client's next request takes a round trip, so
  -- a receive straight away nearly always finds nothing, and waiting
  -- for the socket costs an epoll_ctl and a wake-up through the event
  -- manager. Letting this capability's other connections run first
  -- usually gives it time to arrive (warp does the same): with 100
  -- connections, receives that found nothing fell from one per request
  -- to under two per hundred (docs/benchmarks.md).
  wrote <- readIORef (envWrote env)
  when wrote yield
  conn <- readIORef (envConn env)
  shutdownSeen <- readIORef (envShutdownSeen env)
  TimerFor ph' deadline' <- readIORef (envTimerFor env)
  bodyLimit <- bodyWait env
  let ph = phase conn
      ts = settingsTimeouts (envSettings env)
      limit = case ph of
        Idle           -> timeoutIdle ts
        ReadingHead    -> timeoutHead ts
        ReadingBody    -> bodyLimit
        DiscardingBody -> timeoutDiscard ts
        _              -> timeoutIdle ts
  fresh <- deadlineIn (envTimer env) limit
  let -- the head and discarding timers run from the start of the phase;
      -- the others restart at each wait
      !deadline
        | ph' == ph, ph `elem` [ReadingHead, DiscardingBody] = deadline'
        | otherwise = fresh
  writeIORef (envTimerFor env) $! TimerFor ph deadline
  writeIORef (envWrote env) False
  ready <- transportTryRecv (envTransport env)
  case ready of
    Just bs -> bodyWaited env (B.length bs) >> received env bs  -- already there
    -- no waiting left: not even the tick or two that a wait of nothing takes
    Nothing | ph == ReadingBody, bodyLimit <= 0 -> feed env TimedOut
            | otherwise -> waitFor env shutdownSeen deadline

-- | Feed what was received; nothing means the end of input.
received :: Env -> ByteString -> IO ()
received env bs = feed env (if B.null bs then PeerClosed else Received bs)

-- | Nothing has arrived: wait for input, the timer or shutdown.
waitFor :: Env -> Bool -> Word64 -> IO ()
waitFor env shutdownSeen deadline = do
  woken <- wakeOn env deadline (not shutdownSeen)
  case woken of
    WakeReadable -> do
      ready <- transportTryRecv (envTransport env)
      case ready of
        Just bs -> bodyWaited env (B.length bs) >> received env bs
        Nothing -> waitFor env shutdownSeen deadline  -- woken for nothing: wait again
    WakeTimer _ -> feed env TimedOut
    WakeShutdown -> do
      writeIORef (envShutdownSeen env) True
      -- a body's wait so far is not charged: this comes once a connection
      feed env Shutdown
    -- HTTP/2's wakings; nothing here asks for them
    _ -> waitFor env shutdownSeen deadline

-- A body's timer restarts whenever octets arrive, so by itself it lets one
-- octet in each 'timeoutBody' hold the connection and its handler for as
-- long as the declared length lasts (R.U.D.Y., CVE-2007-6750; the CVE
-- audit, 2026-12-23). So there is a minimum rate too, HTTP/2's (its C8,
-- docs/http2-core-design.md): each request has an amount of waiting it is
-- allowed, the grace period to begin with. Waiting for the client spends
-- it, a handler that is not reading does not, and each octet that arrives
-- earns the time it takes at the minimum rate (those that come with the
-- head were not waited for, and earn nothing). It is capped, so that a
-- fast start cannot pay for a slow drip afterwards.
--
-- The timers are coarse, so a wait may last up to two ticks more than it
-- was allowed. All of it is charged, and what is allowed can fall below
-- nothing: charged only what it was allowed, an octet in each tick would
-- hold the connection.

-- | How long to wait for more of the body, in microseconds.
bodyWait :: Env -> IO Int
bodyWait env
  | settingsBodyMinRate s <= 0 = pure body
  | otherwise = min body <$> readIORef (envBodyCredit env)
  where
    s = envSettings env
    body = timeoutBody (settingsTimeouts s)

-- | A wait for the body has ended, with this many octets: what it took is
-- spent, and what they earn added.
bodyWaited :: Env -> Int -> IO ()
bodyWaited env n = do
  TimerFor ph deadline <- readIORef (envTimerFor env)
  when (ph == ReadingBody && settingsBodyMinRate s > 0) $ do
    limit <- bodyWait env
    credit <- readIORef (envBodyCredit env)
    now <- deadlineIn (envTimer env) 0
    let left = (fromIntegral (deadline - now) :: Int) `div` 1000  -- negative if the wait overran
        earned = n * 1000000 `div` settingsBodyMinRate s
        most = max (settingsBodyMinRateGrace s) (timeoutBody (settingsTimeouts s))
    writeIORef (envBodyCredit env) $! max (negate most) (min most (credit - (limit - left) + earned))
  where s = envSettings env

-- | Block until the socket is readable, the timer set for the deadline
-- expires, or (if asked) the server shuts down. Wakings left over from
-- earlier waits are ignored.
wakeOn :: Env -> Word64 -> Bool -> IO Wake
wakeOn env deadline forShutdown = do
  _ <- tryTakeMVar (envWake env)
  gen <- armRead (envTimer env) deadline
  stopping <- isShuttingDown (envTimer env)
  if forShutdown && stopping then disarm (envTimer env) >> pure WakeShutdown else do
    cancel <- transportOnReadable (envTransport env) (void (tryPutMVar (envWake env) WakeReadable))
    let next = takeMVar (envWake env) >>= \case
          WakeTimer g | g /= gen -> next
          WakeShutdown | not forShutdown -> next
          w -> pure w
    w <- next `onException` (cancel >> disarm (envTimer env))
    cancel
    disarm (envTimer env)
    pure w

-- = https://www.rfc-editor.org/rfc/rfc9112#section-9.6
-- # If a server performs an immediate close of a TCP connection, there is
-- # a significant risk that the client will not be able to read the last
-- # HTTP response.

-- | Close in stages: send what is left, half-close, and read and drop
-- what the client still sends until it closes or the linger timer
-- expires (RFC 9112 Section 9.6).
linger :: Env -> IO ()
linger env = do
  r <- try (flush env)
  case r of
    Left ConnectionClosed -> pure ()
    Right () -> do
      transportShutdownWrite (envTransport env)
      deadline <- deadlineIn (envTimer env) (timeoutLinger (settingsTimeouts (envSettings env)))
      let drain (n :: Int) = when (n < 1048576) $ do
            ready <- transportTryRecv (envTransport env)
            case ready of
              Just bs -> unless (B.null bs) (drain (n + B.length bs))
              Nothing -> wakeOn env deadline False >>= \case
                WakeReadable -> drain n
                _            -> pure ()
      drain 0

------------------------------------------------------------------------------
-- Requests
------------------------------------------------------------------------------

serveRequest :: Env -> RequestHead -> IO ()
serveRequest env h = do
  bodyRef <- newIORef (if reqBodyLength h == Just 0 then BodyEnded emptyFields else BodyOpen)
  writeIORef (envBodyCredit env) $! settingsBodyMinRateGrace (envSettings env)
  let body = RequestBody
        { bodyLength   = reqBodyLength h
        , readChunk    = readChunkFrom env bodyRef
        , readTrailers = readTrailersFrom env bodyRef }
  case mkRequest (reqVersion h) (reqMethod h) (reqTarget h) (reqFields h) body of
    Left e -> do
      report (InvalidRequestFromCore e)
      respondWithStatus env InternalServerError
    Right req0 -> do
      let req = setAcceptsTrailers (reqAcceptsTrailers h) req0
      started <- newIORef False
      r <- try (limited (envApp env (envContext env) req >>= sendResponse env req started))
      hasStarted <- readIORef started
      case r of
        Right (Just ()) -> pure ()
        -- the handler time limit expired: 503 and close, or cut the response off
        Right Nothing
          | hasStarted -> feed env Abort
          | otherwise -> feed env Shutdown >> respondWithStatus env ServiceUnavailable
        Left e
          | Just ConnectionClosed <- fromException e -> throwIO ConnectionClosed
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> do
              settingsOnException (envSettings env) e
              -- S3: 500 before the response starts, cut off after
              if hasStarted then feed env Abort else respondWithStatus env InternalServerError
  modifyIORef' bodyRef $ \case
    BodyOpen -> BodyFailed
    b        -> b
  where
    report = settingsOnException (envSettings env) . toException
    limited act = case settingsHandlerTimeLimit (envSettings env) of
      Nothing -> Just <$> act
      Just t  -> timeout t act

-- | The next chunk of the body: feed WantBody, and wait for the answer.
readChunkFrom :: Env -> IORef BodyState -> IO ByteString
readChunkFrom env bodyRef = readIORef bodyRef >>= \case
  BodyEnded _ -> pure B.empty
  BodyFailed  -> throwIO IncompleteBody
  BodyOpen    -> feed env WantBody >> answer
  where
    answer = do
      pending <- readIORef (envPending env)
      closed <- readIORef (envClosed env)
      waiting <- (== ReadingBody) . phase <$> readIORef (envConn env)
      let rest' outs = writeIORef (envPending env) $! outs
      case pending of
        (RequestData b : RequestEnd t : outs) -> rest' outs >> writeIORef bodyRef (BodyEnded t) >> pure b
        (RequestData b : outs) -> rest' outs >> pure b
        (RequestEnd t : outs) -> rest' outs >> writeIORef bodyRef (BodyEnded t) >> pure B.empty
        (RequestAborted : outs) -> rest' outs >> failed
        (NeedInput : outs) | not closed -> rest' outs >> waitInput env >> answer
        -- a shutdown came while waiting, which the core answers with
        -- nothing: the body is still owed
        [] | not closed, waiting -> waitInput env >> answer
        _ -> failed
    failed = writeIORef bodyRef BodyFailed >> throwIO IncompleteBody

-- | Read and drop what is left of the body, then give its trailers.
readTrailersFrom :: Env -> IORef BodyState -> IO Fields
readTrailersFrom env bodyRef = do
  chunk <- readChunkFrom env bodyRef
  if not (B.null chunk) then readTrailersFrom env bodyRef else readIORef bodyRef >>= \case
    BodyEnded t -> pure t
    _           -> throwIO IncompleteBody

------------------------------------------------------------------------------
-- Responses
------------------------------------------------------------------------------

-- | If the server began shutting down while the application worked,
-- tell the core now, so that the response says the connection closes.
noticeShutdown :: Env -> IO ()
noticeShutdown env = do
  seen <- readIORef (envShutdownSeen env)
  unless seen $ do
    stopping <- isShuttingDown (envTimer env)
    when stopping $ do
      writeIORef (envShutdownSeen env) True
      feed env Shutdown

-- | A response with no content, for errors the driver answers itself.
respondWithStatus :: Env -> Status -> IO ()
respondWithStatus env status = do
  noticeShutdown env
  date <- dateNow (envTimer env)
  feed env (Respond (ResponseHead status (withDate date emptyFields) True (Just 0) []))
  feed env (EndBody emptyFields)
  flush env

sendResponse :: Env -> Request -> IORef Bool -> Response -> IO ()
sendResponse env req started resp0 = do
  resp <- either (throwIO . InvalidResponse) pure (checkResponseFor req resp0)
  date <- dateNow (envTimer env)
  let fields = withDate date (responseHeaders resp)
      begin hasContent len trailers = do
        noticeShutdown env
        writeIORef started True
        feed env (Respond (ResponseHead (responseStatus resp) fields hasContent len trailers))
  case responseContent resp of
    ContentNone -> begin False Nothing [] >> feed env (EndBody emptyFields)
    ContentBytes b -> do
      begin True (Just (fromIntegral (B.length b))) []
      feed env (WriteBody b)
      feed env (EndBody emptyFields)
    ContentFile path range -> withBinaryFile path ReadMode $ \hdl -> do
      size <- fromIntegral <$> hFileSize hdl
      (offset, len) <- case range of
        Nothing -> pure (0, size)
        Just r | rangeOffset r + rangeLength r <= size -> pure (rangeOffset r, rangeLength r)
               | otherwise -> throwIO FileRangeOutside
      begin True (Just len) []
      -- a response to HEAD has no content to send (S6: read and write in pieces)
      unless (requestMethod req == HEAD) $ do
        hSeek hdl AbsoluteSeek (fromIntegral offset)
        let copy 0 = pure ()
            copy n = do
              chunk <- B.hGetSome hdl (fromIntegral (min n 65536))
              when (B.null chunk) (throwIO FileShrank)
              feed env (WriteBody chunk)
              copy (n - fromIntegral (B.length chunk))
        copy len
      feed env (EndBody emptyFields)
    ContentStream len names produce -> do
      begin True len names
      written <- newIORef (0 :: Word64)
      let write b = do
            closed <- readIORef (envClosed env)
            when closed (throwIO ConnectionClosed)
            modifyIORef' written (+ fromIntegral (B.length b))
            feed env (WriteBody b)
      trailers <- produce write (flush env)
      n <- readIORef written
      case len of
        Just declared | declared /= n -> throwIO (StreamLengthMismatch declared n)
        _ -> pure ()
      checked <- either (throwIO . InvalidTrailers) pure (checkTrailers resp trailers)
      feed env (EndBody checked)
  flush env
