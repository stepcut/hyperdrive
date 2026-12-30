{-# LANGUAGE LambdaCase #-}
-- | An owner's turn (docs/quic-design.md, step 6, "The owner"): what the
-- one thread that owns a connection does each time it wakes. It gives the
-- connection what has come, meets its deadlines, and sends what it says.
--
-- The time is read once, at the start of the turn, and never before a
-- wait: an older reading would spoil the round-trip times, and one made
-- only after a wait would let a client that never pauses put every
-- deadline off.
module Hyperdrive.Server.QUIC.Turn
  ( -- * What owners share
    Driver(..)
  , FromOwner(..)
    -- * One owner's
  , Core(..)
  , shellCore
  , Above(..)
  , Reaction(..)
  , Loop
  , newLoop
  , begin
  , wakeAbove
  , runLoop
  , handedOver
  , dropHeld
    -- * The parts, for the tests
  , Next(..)
  , turn
  , arm
  ) where

import Control.Concurrent (yield)
import Control.Concurrent.MVar
import Control.Exception (mask_)
import Control.Monad (foldM, forM_, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Foldable (toList)
import Data.IORef
import Data.Maybe (catMaybes, isJust, listToMaybe)
import Data.Sequence (Seq, ViewL(..), viewl, (|>))
import qualified Data.Sequence as Seq
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Endpoint (ConnHandle)
import Hyperdrive.QUIC.Shell (Outgoing(..), Sent, Shell)
import qualified Hyperdrive.QUIC.Shell as Shell
import Hyperdrive.QUIC.Time (Duration, Time, addDuration, milliseconds, since)
import Hyperdrive.Server.QUIC.Clock
import Hyperdrive.Server.QUIC.Counters
import Hyperdrive.Server.QUIC.Inbox
import Hyperdrive.Server.UDP (SendResult(Gone, TooLarge, WouldBlock), UdpSocket(..))
import qualified Hyperdrive.Server.UDP as UDP

------------------------------------------------------------------------------
-- State
------------------------------------------------------------------------------

data Driver = Driver
  { driverSocket   :: !UdpSocket
  , driverClock    :: !Clock
  , driverHeld     :: !Budget            -- ^ for the datagrams the socket would not take. Not the
                                         --   inboxes': slow sending would stop receiving
  , driverMail     :: !(Mail FromOwner)
  , driverCounters :: !Counters
  }

-- | What an owner says to the dispatcher.
data FromOwner
  = FromConnection !ConnHandle !EndpointEvent
  | CloseUnsent !ConnHandle              -- ^ after its 'ConnClosing': the socket would not take the close
  deriving (Eq, Show)

-- | The connection, as the turn uses it: a shell, or a test's.
data Core = Core
  { coreReceive :: Time -> PathInfo -> ByteString -> IO Sent
  , coreInput   :: Time -> Input -> IO Sent
  }

shellCore :: Shell -> Core
shellCore sh = Core (Shell.receive sh) (Shell.input sh)

-- | What is above the connection. Both are called in the owner's thread
-- with the turn's time, and must not wait.
data Above = Above
  { aboveOutput :: Time -> Output -> IO (Maybe Reaction)
    -- ^ each output but 'Deadline' and 'ToEndpoint', in order, up to the
    -- connection's end and with it; Nothing changes nothing. And
    -- 'HandshakeCompleted', which the endpoint is told of too
  , aboveTick   :: Time -> IO Reaction
    -- ^ its deadline has passed, or 'wakeAbove' was called: once a turn at most
  }

-- | Inputs for the connection, and the deadline from now on. The inputs
-- are applied before the next output is given.
data Reaction = Reaction ![Input] !(Maybe Time)

data Loop = Loop
  { loopDriver   :: !Driver
  , loopHandle   :: !ConnHandle
  , loopInbox    :: !Inbox
  , loopCore     :: !Core
  , loopAbove    :: !Above
  , loopAlarm    :: !Alarm
  , loopDeadline :: !(IORef (Maybe Time))      -- ^ the connection's
  , loopTickAt   :: !(IORef (Maybe Time))      -- ^ the deadline of what is above
  , loopWoken    :: !(IORef Bool)              -- ^ 'wakeAbove' was called
  , loopPath     :: !(IORef PathInfo)          -- ^ the one in use
  , loopQueue    :: !(IORef (Seq Queued))      -- ^ to be sent, oldest first; those held before the others
  , loopBlocked  :: !(IORef (Maybe (IO ())))   -- ^ the socket took no more: how to cancel the
                                               --   registration that waits until it does
  , loopWritable :: !(IORef Bool)              -- ^ it does now
  , loopLast     :: !(IORef (Maybe [EndpointEvent]))
                                               -- ^ the connection has ended: what the endpoint is to be told
                                               --   once the close has gone
  , loopTold     :: !(IORef Bool)              -- ^ and it has been
  }

data Queued = Queued
  { queuedHeld :: !(Maybe Time)  -- ^ held since the socket would not take it, and paid for from
                                 --   'driverHeld'
  , queued     :: !Outgoing
  }

-- | For a connection on this path. Its first output goes to 'begin'.
newLoop :: Driver -> ConnHandle -> Inbox -> PathInfo -> Core -> Above -> IO Loop
newLoop driver handle inbox path core above = do
  alarm <- newAlarm (driverClock driver) (wake inbox)
  Loop driver handle inbox core above alarm
    <$> newIORef Nothing <*> newIORef Nothing <*> newIORef False <*> newIORef path <*> newIORef Seq.empty
    <*> newIORef Nothing <*> newIORef False <*> newIORef Nothing <*> newIORef False

wake :: Inbox -> IO ()
wake inbox = void (tryPutMVar (inboxWake inbox) ())

-- | Have 'aboveTick' called soon. From any thread, at any time; what it is
-- to find must be there before. After the end it does nothing.
wakeAbove :: Loop -> IO ()
wakeAbove loop = atomicWriteIORef (loopWoken loop) True >> wake (loopInbox loop)

------------------------------------------------------------------------------
-- The turn
------------------------------------------------------------------------------

-- | Turns until the connection has ended: its close has been sent, and the
-- endpoint told.
runLoop :: Loop -> IO ()
runLoop loop = turn loop >>= \case
  Over -> pure ()
  -- the other owners, the handlers and the dispatcher have their turn too
  Again -> yield >> runLoop loop
  Idle -> do
    nothing <- arm loop
    when nothing (takeMVar (inboxWake (loopInbox loop)))
    runLoop loop

data Next
  = Again  -- ^ there is more to do now
  | Idle
  | Over
  deriving (Eq, Show)

-- | At most so many datagrams are taken in a turn, so that a burst does
-- not put off the ACKs, and so many sent, so that a download does not put
-- off reading them.
turnMost :: Int
turnMost = 32

-- | With this many waiting to be sent, no more are taken in. The
-- connection's own limits keep the data it sends in bounds, but not the
-- answers it owes: this does.
queueMost :: Int
queueMost = 1024

turn :: Loop -> IO Next
turn loop = do
  now <- readClock (driverClock (loopDriver loop))
  takeInputs (loopInbox loop) >>= mapM_ (feed loop now)
  unsent <- Seq.length <$> readIORef (loopQueue loop)
  unless (unsent > queueMost) $ do
    -- none is left behind by an ending: they were taken, and are paid for
    ds <- takeDatagrams (loopInbox loop) turnMost
    forM_ ds $ \(Datagram path bs) -> unlessOver loop $ coreReceive (loopCore loop) now path bs >>= absorb loop now
  deadlines loop now
  send loop now
  over <- readIORef (loopLast loop)
  case over of
    Just events -> finish loop events >> pure Over
    Nothing -> (\more -> if more then Again else Idle) <$> pending loop

unlessOver :: Loop -> IO () -> IO ()
unlessOver loop act = readIORef (loopLast loop) >>= \over -> unless (isJust over) act

feed :: Loop -> Time -> Input -> IO ()
feed loop now i = unlessOver loop (coreInput (loopCore loop) now i >>= absorb loop now)

-- | Whether there is anything to do now. A datagram that waits for the
-- socket is not.
pending :: Loop -> IO Bool
pending loop = do
  waiting <- somethingCame loop
  unsent <- not . Seq.null <$> readIORef (loopQueue loop)
  blocked <- isBlocked loop
  pure (waiting || unsent && not blocked)

somethingCame :: Loop -> IO Bool
somethingCame loop = (||) <$> inboxWaiting (loopInbox loop) <*> readIORef (loopWoken loop)

-- | Before a wait: whether there is nothing to do, and then the alarm is
-- set for the first of the deadlines. Earlier wakings are forgotten before
-- it looks, so that whatever comes after the look wakes the owner.
arm :: Loop -> IO Bool
arm loop = do
  busy <- tryTakeMVar (inboxWake (loopInbox loop)) >> pending loop
  if busy then pure False else do
    core <- readIORef (loopDeadline loop)
    tick <- readIORef (loopTickAt loop)
    oldest <- heldSince loop
    let times = catMaybes [core, tick, (`addDuration` heldFor) <$> oldest]
    unless (null times) (setAlarm (loopAlarm loop) (minimum times))
    pure True

-- | The deadlines that have passed by the turn's time. One that passes
-- during the turn is met in the next.
deadlines :: Loop -> Time -> IO ()
deadlines loop now = do
  core <- readIORef (loopDeadline loop)
  forM_ core $ \t -> when (t <= now) $ do
    count (cTimeouts counters)
    when (since now t > milliseconds 2) (count (cTimeoutsLate counters))
    feed loop now Timeout
    others (4 :: Int)
    notStale (loopDeadline loop)
  unlessOver loop $ do
    tick <- readIORef (loopTickAt loop)
    woken <- readIORef (loopWoken loop)
    when (woken || maybe False (<= now) tick) $ do
      -- before it looks at what woke it: the other way round, what comes
      -- in between would not be seen
      when woken (atomicWriteIORef (loopWoken loop) False)
      react loop now =<< aboveTick (loopAbove loop) now
      notStale (loopTickAt loop)
  where
    counters = driverCounters (loopDriver loop)
    -- A Timeout meets one of loss recovery's timers. If it is late the next
    -- may have passed too: each packet number space's losses, then the PTO,
    -- which counts from the last packet sent and so is not known until the
    -- losses are sent again.
    others left = unlessOver loop $ readIORef (loopDeadline loop) >>= \next ->
      when (left > 0 && maybe False (<= now) next) $ feed loop now Timeout >> others (left - 1)
    -- a deadline just met whose next has passed too would have the owner
    -- turn for ever: a bug, which must not stop the other connections
    notStale ref = readIORef ref >>= \next -> when (maybe False (<= now) next) $ do
      count (cStaleDeadline counters)
      writeIORef ref $! Just $! addDuration now (milliseconds 1)

------------------------------------------------------------------------------
-- What the connection says
------------------------------------------------------------------------------

-- | The connection's first output.
begin :: Loop -> Time -> Sent -> IO ()
begin = absorb

react :: Loop -> Time -> Reaction -> IO ()
react loop now (Reaction inputs tick) = do
  writeIORef (loopTickAt loop) tick
  forM_ inputs (feed loop now)

-- | What the connection said to one input: its datagrams are queued, and
-- its outputs acted on. Those that the reactions to them make come after
-- them.
absorb :: Loop -> Time -> Sent -> IO ()
absorb loop now sent0 = do
  outs <- outgoing sent0
  go (Seq.fromList outs)
  where
    above = loopAbove loop

    -- the outputs to act on
    outgoing (datagrams, outs) = do
      let ends = [ () | o <- outs, isEnd o ]
      writeIORef (loopDeadline loop) $! listToMaybe [ t | Deadline t <- reverse outs ]
      forM_ outs $ \case
        PathActive path -> moved loop path
        _ -> pure ()
      if null ends then mapM_ (queueOne loop now) datagrams else do
        -- what was to be sent before the close is let go, and the close
        -- goes at once
        mask_ $ do
          letGo loop =<< readIORef (loopQueue loop)
          writeIORef (loopQueue loop) $! Seq.fromList (map (Queued Nothing) datagrams)
        -- a hand-over that another follows, as the peer's close came in the
        -- same datagram, is not told
        let final = take 1 [ e | ToEndpoint e <- reverse outs, isLast e ]
        writeIORef (loopLast loop) $! Just final
      pure outs

    go q = case viewl q of
      EmptyL -> pure ()
      o :< rest -> case o of
        Deadline _ -> go rest
        ToEndpoint HandshakeCompleted -> tellEndpoint loop (FromConnection (loopHandle loop) HandshakeCompleted) >> give o rest
        ToEndpoint e -> unless (isLast e) (tellEndpoint loop (FromConnection (loopHandle loop) e)) >> go rest
        _ -> give o rest

    give o rest = do
      reaction <- aboveOutput above now o
      more <- if isEnd o then pure [] else maybe (pure []) answers reaction
      -- after its end, what is above is told nothing more
      let rest' = foldl (|>) rest more
      go (if isEnd o then Seq.filter forEndpoint rest' else rest')

    answers (Reaction inputs tick) = do
      writeIORef (loopTickAt loop) tick
      concat <$> mapM (\i -> readIORef (loopLast loop) >>= \over ->
                         if isJust over then pure [] else coreInput (loopCore loop) now i >>= outgoing) inputs

    forEndpoint = \case
      ToEndpoint e -> e /= HandshakeCompleted
      _ -> False

isEnd :: Output -> Bool
isEnd = \case
  ClosingUntil _ _ -> True
  DrainingUntil _ _ -> True
  Closed _ -> True
  _ -> False

-- | After which the endpoint knows no connection.
isLast :: EndpointEvent -> Bool
isLast = \case
  ConnClosed -> True
  ConnClosing {} -> True
  ConnDraining _ -> True
  HandshakeCompleted -> False
  WantIds _ -> False
  RetireId _ -> False
  PeerToken {} -> False

tellEndpoint :: Loop -> FromOwner -> IO ()
tellEndpoint loop = post (driverMail (loopDriver loop))

-- | The peer is elsewhere now: what is held for where it was goes.
moved :: Loop -> PathInfo -> IO ()
moved loop path = do
  old <- readIORef (loopPath loop)
  when (path /= old) $ do
    writeIORef (loopPath loop) path
    q <- readIORef (loopQueue loop)
    let (gone, kept) = Seq.partition (\d -> isJust (queuedHeld d) && outPath (queued d) == old) q
    mask_ (letGo loop gone >> (writeIORef (loopQueue loop) $! kept))

------------------------------------------------------------------------------
-- Sending
------------------------------------------------------------------------------

-- | At most this many of a connection's datagrams are held while the
-- socket takes none.
heldMost :: Int
heldMost = 256

-- | How long one is held before it counts as lost. A buffer that empties
-- at all takes less, and older data would only make the round-trip times
-- wrong.
heldFor :: Duration
heldFor = milliseconds 100

-- | A datagram to send. While the socket takes none it is held, if there
-- is room. An owner can be killed at any point, and what 'dropHeld' is to
-- give back must be on record by then: hence the masks here and below,
-- none of them over anything that waits.
queueOne :: Loop -> Time -> Outgoing -> IO ()
queueOne loop now d = mask_ $ do
  blocked <- isJust <$> readIORef (loopBlocked loop)
  q <- readIORef (loopQueue loop)
  if blocked then hold loop now q (Queued Nothing d) >>= writeIORef (loopQueue loop)
             else writeIORef (loopQueue loop) $! q |> Queued Nothing d

-- one more after those held, if there is room; else it is let go
hold :: Loop -> Time -> Seq Queued -> Queued -> IO (Seq Queued)
hold loop now q d
  | isJust (queuedHeld d) = pure $! q |> d
  | otherwise = do
      room <- if Seq.length q >= heldMost then pure False else reserve (driverHeld driver) (costOf d)
      if room then pure $! q |> d { queuedHeld = Just now } else count (cLetGo (driverCounters driver)) >> pure q
  where driver = loopDriver loop

costOf :: Queued -> Int
costOf = datagramCost . outOctets . queued

-- | They will not be sent. Those held give back their room.
letGo :: Loop -> Seq Queued -> IO ()
letGo loop ds = forM_ ds $ \d -> count (cLetGo (driverCounters (loopDriver loop))) >> unhold loop d

unhold :: Loop -> Queued -> IO ()
unhold loop d = when (isJust (queuedHeld d)) (release (driverHeld (loopDriver loop)) (costOf d))

heldSince :: Loop -> IO (Maybe Time)
heldSince loop = do
  q <- readIORef (loopQueue loop)
  pure $ case viewl q of
    d :< _ -> queuedHeld d
    EmptyL -> Nothing

-- | The socket took no more, and has not said that it does again.
isBlocked :: Loop -> IO Bool
isBlocked loop = readIORef (loopBlocked loop) >>= \case
  Nothing -> pure False
  Just _ -> not <$> readIORef (loopWritable loop)

-- | Send what is queued: one datagram if there is one, and more until
-- something has come that may be an ACK. But with more than a turn's worth
-- queued it does not stop for that, or a client that sends without pause
-- would have the answers to it pile up.
send :: Loop -> Time -> IO ()
send loop now = do
  (old, rest) <- Seq.spanl (maybe False (\t -> addDuration t heldFor <= now) . queuedHeld) <$> readIORef (loopQueue loop)
  unless (Seq.null old) $ mask_ $ letGo loop old >> writeIORef (loopQueue loop) rest
  blocked <- isBlocked loop
  unless blocked $ do
    was <- readIORef (loopBlocked loop)
    when (isJust was) $ count (cUnblocked counters) >> writeIORef (loopBlocked loop) Nothing
    go 0
  where
    driver = loopDriver loop
    counters = driverCounters driver
    go :: Int -> IO ()
    go n = unlessOver loop $ do
      q <- readIORef (loopQueue loop)
      came <- if n > 0 && Seq.length q <= turnMost then somethingCame loop else pure False
      case viewl q of
        d :< rest | n < turnMost, not came -> do
          let gone = mask_ (unhold loop d >> writeIORef (loopQueue loop) rest)
              Outgoing path bs packets = queued d
          sendOne (driverSocket driver) path bs >>= \case
            Gone -> count (cSent counters) >> gone >> go (n + 1)
            WouldBlock -> holdAll
            TooLarge -> do
              count (cTooLarge counters)
              gone
              feed loop now (SendFailed path packets (B.length bs))
              go (n + 1)
            -- whatever else is wrong, this datagram is lost, as in the
            -- network. That the socket itself is gone the dispatcher finds
            -- out.
            UDP.SendFailed e -> countErrno (cSendErrnos counters) e >> gone >> go (n + 1)
        _ -> pure ()

    holdAll = mask_ $ do
      count (cBlocked counters)
      q <- readIORef (loopQueue loop)
      q' <- foldM (hold loop now) Seq.empty (toList q)
      writeIORef (loopQueue loop) q'
      atomicWriteIORef (loopWritable loop) False
      cancel <- onWritable (driverSocket driver) $
        atomicWriteIORef (loopWritable loop) True >> wake (loopInbox loop)
      writeIORef (loopBlocked loop) (Just cancel)

-- | The end: the close, if there is one, is given to the socket once,
-- whatever the socket said before; then the endpoint is told.
finish :: Loop -> [EndpointEvent] -> IO ()
finish loop events = mask_ $ do
  q <- readIORef (loopQueue loop)
  writeIORef (loopQueue loop) Seq.empty
  unsent <- foldM one False (toList q)
  forM_ events (tellEndpoint loop . FromConnection (loopHandle loop))
  writeIORef (loopTold loop) True
  when unsent (tellEndpoint loop (CloseUnsent (loopHandle loop)))
  where
    counters = driverCounters (loopDriver loop)
    one unsent (Queued _ (Outgoing path bs packets)) = sendOne (driverSocket (loopDriver loop)) path bs >>= \case
      Gone -> count (cSent counters) >> pure unsent
      WouldBlock -> count (cBlocked counters) >> pure (unsent || null packets)
      TooLarge -> count (cTooLarge counters) >> pure unsent
      UDP.SendFailed e -> countErrno (cSendErrnos counters) e >> pure unsent

-- | Whether the endpoint has been told of the connection's end. If the
-- owner was killed before that, whoever clears up after it has to; told
-- twice, the endpoint would forget the closed connection.
handedOver :: Loop -> IO Bool
handedOver = readIORef . loopTold

-- | What the loop has outside itself is given back: the room of the
-- datagrams held, the timer, and the wait for the socket. Once 'runLoop'
-- has ended, however it did; again, it does nothing.
dropHeld :: Loop -> IO ()
dropHeld loop = mask_ $ do
  q <- readIORef (loopQueue loop)
  writeIORef (loopQueue loop) Seq.empty
  letGo loop q
  stopAlarm (loopAlarm loop)
  cancel <- readIORef (loopBlocked loop)
  writeIORef (loopBlocked loop) Nothing
  forM_ cancel id
