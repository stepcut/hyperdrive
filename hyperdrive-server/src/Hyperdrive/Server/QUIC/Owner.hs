{-# LANGUAGE LambdaCase #-}
-- | An owner's life (docs/quic-design.md, step 6, "The owner"): the one
-- thread that owns a connection, from the endpoint's acceptance until its
-- last handler has gone. In between it runs the turns
-- ("Hyperdrive.Server.QUIC.Turn"), with a protocol above them.
--
-- However it ends, nothing of it is left: no key, timer, thread, nor room
-- taken from a budget; and the endpoint is told once.
module Hyperdrive.Server.QUIC.Owner
  ( Owners(..)
  , startOwner
    -- * For the tests
  , startOwnerWith
  , toInput
  ) where

import Control.Concurrent (ThreadId, forkIO, forkIOWithUnmask, killThread, myThreadId)
import Control.Concurrent.MVar
import Control.Concurrent.QSem
import Control.Concurrent.STM
import Control.Exception hiding (handle)
import Control.Monad (forM_, join, unless, void, when)
import qualified Data.ByteString as B
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (catMaybes)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Endpoint (ConnHandle(..))
import Hyperdrive.QUIC.Shell (Shell, ShellConfig, addStepObserver, closeShell, newServer)
import Hyperdrive.QUIC.Time (Duration(..), Time, addDuration)
import Hyperdrive.Server.QUIC.Clock
import Hyperdrive.Server.QUIC.Counters
import Hyperdrive.Server.QUIC.Inbox
import Hyperdrive.Server.QUIC.Log
import Hyperdrive.Server.QUIC.Protocol (Protocol(..), Running(..), Said(..))
import qualified Hyperdrive.Server.QUIC.Protocol as P
import Hyperdrive.Server.QUIC.Turn
import Hyperdrive.Server.Settings (ConnectionClosed(..), ServerError(QUICDriverBug))
import Hyperdrive.Server.Timer
import Hyperdrive.Server.UDP (sockAddrOf)

-- | What all owners share.
data Owners = Owners
  { ownersDriver   :: !Driver
  , ownersInboxes  :: !Budget        -- ^ their inboxes': counted there from the start until the inbox is closed
  , ownersShell    :: !ShellConfig
  , ownersLog      :: !(Maybe Log)
  , ownersSteps    :: !QSem          -- ^ bounds the handshake steps that run at once, TCP's among them (T5)
  , ownersTimers   :: !Timers        -- ^ for the shutdown's two stages, and nothing else
  , ownersProtocol :: !Protocol
  , ownersGrace    :: !Int           -- ^ microseconds the handlers have once the connection has ended
  , ownersReport   :: SomeException -> IO ()
  , ownersLive     :: !(TVar Int)    -- ^ the owners there are: each until its handlers have gone or been killed
  , ownersThreads  :: !(TVar (IntMap.IntMap ThreadId))
                                     -- ^ theirs, by the connection's handle, for as long
  }

------------------------------------------------------------------------------
-- From the first to the last
------------------------------------------------------------------------------

-- | Start a connection's owner. What it is to receive may be in its inbox
-- already. If there can be no thread, the endpoint is told that the
-- connection has ended.
startOwner :: Owners -> ConnHandle -> Inbox -> NewConn -> IO (Maybe ThreadId)
startOwner = startOwnerWith forkIOWithUnmask

startOwnerWith :: (((forall a. IO a -> IO a) -> IO ()) -> IO ThreadId) -> Owners -> ConnHandle -> Inbox -> NewConn -> IO (Maybe ThreadId)
startOwnerWith forking os handle inbox nc = mask_ $ do
  void (addGauge live 1)
  alive (+ 1)
  try (forking (life os handle inbox nc)) >>= \case
    Right t -> pure (Just t)
    Left (e :: SomeException) -> do
      void (closeInbox inbox >> addGauge live (-1))
      alive (subtract 1)
      post (driverMail (ownersDriver os)) (FromConnection handle ConnClosed)
      -- by a thread of its own, or whoever is told could hold up the
      -- dispatcher, whose thread this is
      if isAsync e then throwIO e else Nothing <$ tried (forkIOWithUnmask (\u -> u (report os e)))
  where
    live = budgetLive (ownersInboxes os)
    alive = atomically . modifyTVar' (ownersLive os)

-- | What an owner has besides its loop.
data Own = Own
  { ownStage :: !(IORef Stage)
  , ownTold  :: !(IORef Bool)      -- ^ the protocol was told that shutdown has begun
  , ownPeer  :: !(IORef Address)   -- ^ the client's: of the path in use, if validated, or else of the last that was
  , ownPaths :: !(IORef Paths)
  , ownHands :: !Hands
  , ownWake  :: !(IORef (IO ()))   -- ^ wakes whatever the owner waits in
  , ownLocal :: !Address
  }

data Stage
  = Shaking ![P.Event]        -- ^ the handshake's; what the protocol is to be told after it, newest first
  | Serving !Running
  | Leaving !(Maybe Running)  -- ^ the protocol threw or closed the connection, and is told of the end and nothing
                              --   more; Nothing if it threw as it started, and then not of that
  | Finished                  -- ^ it was told of the end, or never started

-- | Runs masked but for the turns, so it can be killed only in those, or
-- where it waits. What lets go of things is a chain, each link of which is
-- tried whatever became of those before it.
life :: Owners -> ConnHandle -> Inbox -> NewConn -> (forall a. IO a -> IO a) -> IO ()
life os handle@(ConnHandle number) inbox nc unmask = (listed >> lives) `finally` unlisted
  where
    listed = myThreadId >>= atomically . modifyTVar' (ownersThreads os) . IntMap.insert number
    unlisted = atomically $ modifyTVar' (ownersThreads os) (IntMap.delete number) >> modifyTVar' (ownersLive os) (subtract 1)
    driver = ownersDriver os
    lives = do
      own <- newOwn nc
      shell <- newIORef Nothing
      loops <- newIORef Nothing
      logged <- newConnLog
      withTimer (ownersTimers os) (const (join (readIORef (ownWake own)))) (pure ()) $ \timer -> do
        r <- try (serve own shell loops logged timer)
        inTurn
          [ -- first, so that handlers see the end before anything is gone
            ending os own P.Broke
          , void (closeInbox inbox)
          , void (addGauge (budgetLive (ownersInboxes os)) (-1))
          , readIORef loops >>= mapM_ dropHeld
          , do told <- maybe (pure False) handedOver =<< readIORef loops
               unless told (post (driverMail driver) (FromConnection handle ConnClosed))
          , readIORef shell >>= mapM_ closeShell
          , mapM_ (`endConnLog` logged) (ownersLog os)
            -- the handlers may take a while, and nothing is to wait with them
          , writeIORef shell Nothing >> writeIORef loops Nothing
          , either (reportIf os) pure r
          , dismiss os own timer
          ]

    serve own shell loops logged timer = do
      now <- readClock (driverClock driver)
      (sh, first) <- newServer (observing logged) now nc
      writeIORef shell (Just sh)
      loop <- newLoop driver handle inbox (ncPath nc) (stepping os own sh) (above os own timer)
      writeIORef loops (Just loop)
      -- a shutdown that begins from here on wakes it; one that had begun
      -- shows here
      atomicWriteIORef (ownWake own) (wakeAbove loop)
      stopping <- isShuttingDown timer
      when stopping (wakeAbove loop)
      unmask (begin loop now first >> runLoop loop)

    -- a step in the handshake is logged while its permit is held: to make
    -- the events takes far less than the signature
    observing logged = case ownersLog os of
      Just l | logsSteps l -> addStepObserver (observeStep l logged) (ownersShell os)
      _ -> ownersShell os

-- | Each, though those before it threw or were interrupted.
inTurn :: [IO ()] -> IO ()
inTurn = foldr finally (pure ())

------------------------------------------------------------------------------
-- The connection
------------------------------------------------------------------------------

-- | The shell. Until the handshake is complete it takes a permit for each
-- datagram, as TCP's handshakes do for each step, so that signatures do
-- not hold every capability. No other input makes TLS do anything. The
-- permit is held for the one call, never over a wait or a send.
stepping :: Owners -> Own -> Shell -> Core
stepping os own sh = core
  { coreReceive = \now path bs -> readIORef (ownStage own) >>= \case
      Shaking _ -> bracket_ (waitQSem (ownersSteps os)) (signalQSem (ownersSteps os)) (coreReceive core now path bs)
      _ -> coreReceive core now path bs }
  where core = shellCore sh

-- | The path in use, and those that were validated and not forgotten
-- since: a few, as the connection keeps no more.
data Paths = Paths !PathInfo ![PathInfo]

newOwn :: NewConn -> IO Own
newOwn nc = Own <$> newIORef (Shaking []) <*> newIORef False <*> newIORef (pathRemote path)
                <*> newIORef (Paths path [path]) <*> newHands <*> newIORef (pure ()) <*> pure (pathLocal path)
  where path = ncPath nc

-- | What the connection says of its paths.
onPaths :: Own -> (Paths -> Paths) -> IO ()
onPaths own f = do
  Paths used good <- f <$> readIORef (ownPaths own)
  -- in full: a client that moves to and fro would have thunks pile up
  writeIORef (ownPaths own) $! length good `seq` Paths used good
  when (used `elem` good) $ atomicWriteIORef (ownPeer own) $! pathRemote used

------------------------------------------------------------------------------
-- The protocol
------------------------------------------------------------------------------

above :: Owners -> Own -> Timer -> Above
above os own timer = Above
  { aboveOutput = hear os own
  , aboveTick = tick os own timer }

-- | Everything the connection can say, with no wildcard: an output added
-- later has to be decided on.
hear :: Owners -> Own -> Time -> Output -> IO (Maybe Reaction)
hear os own now = \case
  StreamOpened sid          -> event (P.Opened sid)
  StreamData sid bs fin     -> event (P.Arrived sid bs fin)
  StreamResetByPeer sid e   -> event (P.WasReset sid e)
  StreamStopSending sid e   -> event (P.WasStopped sid e)
  StreamWritable sid n      -> event (P.Writable sid n)
  StreamAcknowledged sid n  -> event (P.Acknowledged sid n)
  StreamFinished sid        -> event (P.Finished sid)
  PeerStreamLimit kind n    -> event (P.PeerAllows kind n)
  ProbeAcked n              -> event (P.ProbeCame n)
  ToEndpoint HandshakeCompleted -> Just <$> starting os own now
  -- it comes with the close, so the protocol could do nothing with it
  ProtocolMisuse m          -> Nothing <$ report os (toException (QUICDriverBug m))
  PathActive p              -> paths (\(Paths _ good) -> Paths p good)
  PathValidated p           -> paths (\(Paths used good) -> Paths used (p : filter (/= p) good))
  PathAbandoned p           -> paths (\(Paths used good) -> Paths used (filter (/= p) good))
  PathNew _                 -> nothing
  ClosingUntil _ why        -> end why
  DrainingUntil _ why       -> end why
  Closed why                -> end why
  -- the turn's, the endpoint's and the shell's
  Deadline _                -> nothing
  ToEndpoint _              -> nothing
  Dropped _                 -> nothing
  SealClose _               -> nothing
  SendClose _               -> nothing
  Transmit _ _              -> nothing
  InitialKeys _             -> nothing
  TlsProvide _ _            -> nothing
  DeriveNextKeys _          -> nothing
  KeysDiscard _             -> nothing
  HandshakeConfirmed        -> nothing
  Replay _                  -> nothing
  where
    nothing = pure Nothing
    paths f = Nothing <$ onPaths own f
    end why = Nothing <$ ending os own (P.Ended why)
    event e = readIORef (ownStage own) >>= \case
      Shaking es -> Nothing <$ writeIORef (ownStage own) (Shaking (e : es))
      Serving r -> Just <$> calls os own [runEvent r now e]
      Leaving _ -> nothing
      Finished -> nothing

-- | The handshake is complete: the protocol starts, and is told what came
-- before.
starting :: Owners -> Own -> Time -> IO Reaction
starting os own now = readIORef (ownStage own) >>= \case
  Shaking es -> do
    -- which it stays if the start throws
    writeIORef (ownStage own) (Leaving Nothing)
    owner <- myThreadId
    let start = do
          (r, said) <- protocolStart (ownersProtocol os) connection now
          said <$ (writeIORef (ownStage own) $! Serving r)
        connection = P.Connection
          { P.wake = join (readIORef (ownWake own))
          , P.fork = handler os owner (ownHands own)
          , P.peer = sockAddrOf <$> readIORef (ownPeer own)
          , P.local = sockAddrOf (ownLocal own) }
        next e = readIORef (ownStage own) >>= \case
          Serving r -> runEvent r now e
          _ -> pure (Said [] Nothing)
    calls os own (start : map next (reverse es))
  _ -> pure quiet

quiet :: Reaction
quiet = Reaction [] Nothing

-- | A wake, the protocol's deadline, or a stage of the shutdown.
--
-- A shutdown closes a handshake at once, as it has asked for nothing yet;
-- tells a protocol that has started; and closes that too when the grace is
-- over.
tick :: Owners -> Own -> Timer -> Time -> IO Reaction
tick os own timer now = do
  stopping <- isShuttingDown timer
  over <- isGraceOver timer
  told <- readIORef (ownTold own)
  readIORef (ownStage own) >>= \case
    Shaking _ -> pure (if stopping then Reaction [RefuseHandshake] Nothing else quiet)
    Serving r
      | over -> pure (Reaction [Shutdown (protocolStopped (ownersProtocol os)) B.empty] Nothing)
      | otherwise -> do
          when stopping (writeIORef (ownTold own) True)
          calls os own ([ runStop r now | stopping, not told ] ++ [ runTick r now ])
    Leaving _ -> pure quiet
    Finished -> pure quiet

-- | Calls to the protocol, one after another, until one throws or closes
-- the connection. What they say is as if said at once.
calls :: Owners -> Own -> [IO Said] -> IO Reaction
calls os own = go []
  where
    done inputs = Reaction (concat (reverse inputs))
    go inputs acts = case acts of
      [] -> pure (done inputs Nothing)
      act : rest -> tried (act >>= evaluateSaid) >>= \case
        Right (Said actions deadline)
          | any closes actions -> leaving own >> pure (done (map toInput actions : inputs) Nothing)
          | null rest -> pure (done (map toInput actions : inputs) deadline)
          | otherwise -> go (map toInput actions : inputs) rest
        Left e -> do
          leaving own >> report os e
          pure (done ([Shutdown (protocolBug (ownersProtocol os)) B.empty] : inputs) Nothing)
    closes = \case
      P.Close _ _ -> True
      _ -> False

-- | The connection is about to close, by our doing.
leaving :: Own -> IO ()
leaving own = modifyIORef' (ownStage own) $ \case
  Serving r -> Leaving (Just r)
  stage -> stage

-- | All that the connection would look at, so that what throws there is
-- the protocol's mistake here, and not the connection's.
evaluateSaid :: Said -> IO Said
evaluateSaid said@(Said actions deadline) = do
  forM_ actions $ \case
    P.Send _ bss _ -> mapM_ evaluate bss
    a -> void (evaluate a)
  mapM_ evaluate deadline
  pure said

toInput :: P.Action -> Input
toInput = \case
  P.Send sid bss fin  -> StreamSend sid bss fin
  P.Reset sid e       -> StreamReset sid e
  P.Stop sid e        -> StopSending sid e
  P.Consumed sid n    -> StreamConsumed sid n
  P.Release sid       -> StreamRelease sid
  P.Prioritise sid p  -> StreamPriority sid p
  P.Ping n            -> Probe n
  P.Close e reason    -> Shutdown e reason

-- | The protocol is told of the end, once, if it had started. That it was
-- is noted before: one that throws is not called again.
ending :: Owners -> Own -> P.Ended -> IO ()
ending os own why = do
  stage <- readIORef (ownStage own)
  let toldOf r = writeIORef (ownStage own) Finished >> tried (runEnd r why) >>= either (report os) pure
  case stage of
    Shaking _ -> writeIORef (ownStage own) Finished
    Serving r -> toldOf r
    Leaving (Just r) -> toldOf r
    -- 'dismiss' goes by this
    Leaving Nothing -> pure ()
    Finished -> pure ()

------------------------------------------------------------------------------
-- Handlers
------------------------------------------------------------------------------

-- | The handlers' threads.
data Hands = Hands
  { handsThreads :: !(IORef (IntMap.IntMap (Maybe ThreadId)))
    -- ^ Nothing: gone before its thread was noted here
  , handsNext    :: !(IORef Int)
  , handsBell    :: !(MVar ())   -- ^ filled as one goes
  }

newHands :: IO Hands
newHands = Hands <$> newIORef IntMap.empty <*> newIORef 0 <*> newEmptyMVar

ring :: Hands -> IO ()
ring hands = void (tryPutMVar (handsBell hands) ())

-- | Start one. Only the owner's thread can, so none is made once the
-- owner has begun to kill them.
handler :: Owners -> ThreadId -> Hands -> IO () -> IO ()
handler os owner hands act = mask_ $ do
  me <- myThreadId
  when (me /= owner) $ throwIO (userError "a handler is started from its connection's thread only")
  n <- readIORef (handsNext hands)
  writeIORef (handsNext hands) $! n + 1
  t <- forkIOWithUnmask $ \unmask ->
    (try (unmask act) >>= either (reportIf os) pure) `finally` (note n Nothing >> ring hands)
  note n (Just t)
  where
    -- it came and it went, in either order: the second leaves nothing
    note n t = atomicModifyIORef' (handsThreads hands) $ \m ->
      (if IntMap.member n m then IntMap.delete n m else IntMap.insert n t m, ())

-- | The connection has ended. The handlers, which were told, have the
-- grace to return, and are then killed; at once if the shutdown's grace is
-- over, or if the protocol did not start and so could tell them nothing.
dismiss :: Owners -> Own -> Timer -> IO ()
dismiss os own timer = (waits `finally` killAll) `finally` atomicWriteIORef (ownWake own) (pure ())
  where
    hands = ownHands own
    clock = driverClock (ownersDriver os)
    waits = do
      -- before it looks whether the shutdown's grace is over
      atomicWriteIORef (ownWake own) (ring hands)
      untold <- readIORef (ownStage own) >>= \case
        Leaving Nothing -> pure True
        _ -> pure False
      none <- IntMap.null <$> readIORef (handsThreads hands)
      unless (untold || none) $ do
        deadline <- (`addDuration` Duration (fromIntegral (ownersGrace os) * 1000)) <$> readClock clock
        bracket (newAlarm clock (ring hands)) stopAlarm $ \alarm -> do
          let go = do
                void (tryTakeMVar (handsBell hands))
                gone <- IntMap.null <$> readIORef (handsThreads hands)
                over <- isGraceOver timer
                now <- readClock clock
                unless (gone || over || now >= deadline) $ do
                  setAlarm alarm deadline
                  takeMVar (handsBell hands)
                  go
          go
    -- without waiting on any one
    killAll = readIORef (handsThreads hands) >>= \m -> forM_ (catMaybes (IntMap.elems m)) (forkIO . killThread)

------------------------------------------------------------------------------
-- Exceptions
------------------------------------------------------------------------------

-- | What it throws itself. What is thrown to its thread goes on.
tried :: IO a -> IO (Either SomeException a)
tried act = try act >>= \case
  Left e | isAsync e -> throwIO e
  r -> pure r

isAsync :: SomeException -> Bool
isAsync e = case fromException e of
  Just (SomeAsyncException _) -> True
  Nothing -> False

-- | What ended a thread, unless that is in the order of things: it was
-- killed, or a handler found its connection gone.
reportIf :: Owners -> SomeException -> IO ()
reportIf os e
  | Just ConnectionClosed <- fromException e = pure ()
  | Just a <- fromException e, a `elem` [StackOverflow, HeapOverflow] = report os e
  | isAsync e = pure ()
  | otherwise = report os e

-- | A report that throws is no one's loss but its own.
report :: Owners -> SomeException -> IO ()
report os e = void (tried (ownersReport os e))
