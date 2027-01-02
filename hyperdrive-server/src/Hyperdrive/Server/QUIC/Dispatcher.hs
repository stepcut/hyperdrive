{-# LANGUAGE LambdaCase #-}
-- | The dispatcher (docs/quic-design.md, step 6, part 6d-iii): the one
-- thread that receives from the socket. It gives each datagram to the
-- endpoint and carries out the answers: a datagram into its connection's
-- inbox, a new connection its owner, a reply to the socket. What the
-- owners have for the endpoint comes back by its mail, which it empties
-- before each datagram.
--
-- It never waits but for the socket and its mail, so no connection can
-- hold up the others.
module Hyperdrive.Server.QUIC.Dispatcher
  ( Dispatcher(..)
  , newDispatcher
  , runDispatcher
    -- * From other threads
  , Command(..)
  , command
  , closeSocket
  , onceNone
  , expelOwners
  ) where

import Control.Concurrent (forkIO, forkIOWithUnmask, killThread, yield)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (forM_, unless, void, when)
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (isJust)
import Data.Word (Word64)
import Foreign.C.Error (Errno, eBADF, eFAULT, eINTR, eINVAL, eNOTSOCK, errnoToIOError)
import Hyperdrive.QUIC.Connection.Types (EndpointEvent(..), Input(ServerFailed), NewConn(ncPath))
import Hyperdrive.QUIC.Endpoint (ConnHandle(..))
import Hyperdrive.QUIC.Shell.Endpoint
import Hyperdrive.QUIC.Time (Time, addDuration, milliseconds, since)
import Hyperdrive.Server.QUIC.Clock
import Hyperdrive.Server.QUIC.Counters
import Hyperdrive.Server.QUIC.Inbox
import Hyperdrive.Server.QUIC.Owner
import Hyperdrive.Server.QUIC.Turn (Driver(..), FromOwner(..))
import Hyperdrive.Server.Timer (timersQueue)
import Hyperdrive.Server.TimerQueue (expiry)
import Hyperdrive.Server.UDP

data Dispatcher = Dispatcher
  { dsOwners   :: !Owners                      -- ^ with the socket, the clock and the mail in its 'Driver'
  , dsEndpoint :: !EndpointShell
  , dsInboxes  :: !(IORef (IntMap.IntMap Inbox))
                                               -- ^ of the connections the endpoint has, by handle
  , dsTold     :: !(IORef Int)                 -- ^ how many owners the endpoint was last told of
  , dsCommand  :: !(IORef Command)
  , dsRefusing :: !(TVar Bool)                 -- ^ the endpoint refuses, and no owner will start from now on
  , dsSocket   :: !(MVar (Maybe UdpSocket))    -- ^ whoever takes it closes it
  , dsFailure  :: !(TVar (Maybe SomeException))
  , dsOver     :: !(TVar Bool)                 -- ^ the thread touches neither socket nor endpoint any more
  , dsBugs     :: !Limited
  , dsErrors   :: !Limited                     -- ^ of receiving
  }

-- | What the server wants of it; each includes those before.
data Command = Serve | Refuse | Stop
  deriving (Eq, Ord, Show)

newDispatcher :: Owners -> EndpointShell -> IO Dispatcher
newDispatcher os es =
  Dispatcher os es <$> newIORef IntMap.empty <*> newIORef 0 <*> newIORef Serve <*> newTVarIO False
    <*> newMVar (Just (driverSocket (ownersDriver os))) <*> newTVarIO Nothing <*> newTVarIO False <*> newLimited <*> newLimited

-- | From one thread at a time.
command :: Dispatcher -> Command -> IO ()
command d c = atomicWriteIORef (dsCommand d) c >> void (tryPutMVar (mailWake (mailOf d)) ())

mailOf :: Dispatcher -> Mail FromOwner
mailOf = driverMail . ownersDriver . dsOwners

countersOf :: Dispatcher -> Counters
countersOf = driverCounters . ownersDriver . dsOwners

------------------------------------------------------------------------------
-- The thread
------------------------------------------------------------------------------

-- | Its whole life, to be run masked. It ends by 'Stop'; nothing kills it,
-- so any exception that comes out of the loop is a failure. That closes
-- everything down from here, as the thread that could otherwise do it is
-- most often blocked in what it was given to run. The action is run last,
-- with the failure.
runDispatcher :: Dispatcher -> (SomeException -> IO ()) -> (forall a. IO a -> IO a) -> IO ()
runDispatcher d failed unmask = try (unmask (loop d)) >>= \case
  Right () -> over
  Left e -> do
    uninterruptibleMask_ (failing e `finally` over)
    failed e
  where
    over = atomically (writeTVar (dsOver d) True)
    failing e = do
      atomically (writeTVar (dsFailure d) (Just e))
      -- by a thread of its own: it may take as long as it likes
      void (tried (forkIOWithUnmask (\u -> void (tried (u (ownersReport (dsOwners d) e))))))
      -- 'expelOwners' waits for them. What they say to the endpoint until
      -- then stays in the mail: that is bounded, as they receive nothing.
      readIORef (dsInboxes d) >>= mapM_ (`tell` ServerFailed)
      expelOwners d (pure ()) `finally` closeSocket d

-- | Wait a second for the owners to end, which they were told to; then
-- kill those left, those that wait for their handlers too, and wait a
-- second more. The action is run first, if there are any.
expelOwners :: Dispatcher -> IO () -> IO ()
expelOwners d first = do
  some <- busy
  when some $ do
    first
    patience
    left <- readTVarIO (ownersThreads os)
    -- without waiting on any one
    forM_ left (forkIO . killThread)
    patience
  where
    os = dsOwners d
    busy = (> 0) <$> readTVarIO (ownersLive os)
    patience = do
      enough <- expiry (timersQueue (ownersTimers os)) 1000000
      atomically $ (readTVar (ownersLive os) >>= check . (== 0)) `orElse` (readTVar enough >>= check)

-- | Close the socket, once. An owner that is still there, which no kill
-- has reached, could send by the descriptor's number when another file has
-- got it: then the socket is closed when the last one has gone.
closeSocket :: Dispatcher -> IO ()
closeSocket d = mask_ $
  modifyMVar (dsSocket d) (\held -> pure (Nothing, held)) >>= mapM_ (onceNone (ownersLive (dsOwners d)) . closeUdp)

-- | Do it now if there are none, or else in a thread of its own once there
-- are.
onceNone :: TVar Int -> IO () -> IO ()
onceNone live act = mask_ $ do
  n <- readTVarIO live
  if n == 0 then act else
    void (forkIOWithUnmask (\unmask -> unmask (atomically (readTVar live >>= check . (== 0))) `finally` act))

------------------------------------------------------------------------------
-- The loop
------------------------------------------------------------------------------

-- | Receiving has failed, and nothing else, since this time; and how long
-- many milliseconds to wait after the next failure.
data Streak = Streak !Time !Word64

-- | Whatever it throws is the dispatcher's failure.
loop :: Dispatcher -> IO ()
loop d = go (0 :: Int) Nothing
  where
    os = dsOwners d
    socket = driverSocket (ownersDriver os)
    clock = driverClock (ownersDriver os)
    counters = countersOf d

    go n streak = do
      stopped <- attend d
      unless stopped $ recvOne socket >>= \case
        Got path bs -> do
          count (cReceived counters)
          now <- readClock clock
          tried (datagram (dsEndpoint d) now path bs) >>= \case
            Right answers -> mapM_ (carry d now) answers
            Left e
              | Just (EndpointFailed _) <- fromException e -> throwIO e
              -- the endpoint is as it was
              | otherwise -> count (cBugs counters) >> reportLimited d (dsBugs d) now e
          next n
        Refused why -> tally (cRefused counters) why >> next n
        NothingNow -> do
          waitForEither
          go 0 Nothing
        RecvFailed e
          | e == eINTR -> if n + 1 >= turnLength then yield >> go 0 streak else go (n + 1) streak
          | otherwise -> do
              countErrno (cRecvErrnos counters) e
              when (e `elem` [eBADF, eNOTSOCK, eINVAL, eFAULT]) $ throwIO (errorOf e)
              now <- readClock clock
              let Streak began pause = maybe (Streak now 1) id streak
              when (since now began >= milliseconds 10000) $ throwIO (errorOf e)
              reportLimited d (dsErrors d) now (toException (errorOf e))
              rest (addDuration now (milliseconds pause))
              go 0 (Just (Streak began (min 100 (2 * pause))))

    -- others may have work too
    next n
      | n + 1 >= turnLength = yield >> go 0 Nothing
      | otherwise = go (n + 1) Nothing

    wake = mailWake (mailOf d)
    ring = void (tryPutMVar wake ())

    -- What came before the wake was emptied is seen here, and what comes
    -- after fills it again.
    waitForEither = do
      void (tryTakeMVar wake)
      waiting <- needed
      unless waiting $ bracket (onReadable socket ring) id (const (takeMVar wake))
    needed = do
      mail <- mailWaiting (mailOf d)
      commanded <- readIORef (dsCommand d)
      refusing <- readTVarIO (dsRefusing d)
      pure (mail || commanded == Stop || commanded == Refuse && not refusing)

    -- Do nothing until then: 100 ms at most. What wakes it earlier is seen
    -- by the loop after.
    rest until' = bracket (newAlarm clock ring) stopAlarm $ \alarm ->
      let waits = do
            now <- readClock clock
            when (now < until') $ setAlarm alarm until' >> takeMVar wake >> waits
      in waits

    errorOf :: Errno -> IOException
    errorOf e = errnoToIOError "the UDP socket: recvmsg" e Nothing Nothing

-- | Datagrams received before it yields.
turnLength :: Int
turnLength = 32

-- | What others want of the dispatcher, before each datagram. True: to
-- stop.
attend :: Dispatcher -> IO Bool
attend d = readIORef (dsCommand d) >>= \case
  -- what the last owners said before they ended
  Stop -> True <$ hearAll
  commanded -> do
    refusing <- readTVarIO (dsRefusing d)
    when (commanded == Refuse && not refusing) $ do
      now <- time
      refuseNew es now >>= mapM_ (carry d now)
      atomically (writeTVar (dsRefusing d) True)
    hearAll
    live <- readTVarIO (ownersLive (dsOwners d))
    told <- readIORef (dsTold d)
    when (live /= told) $ do
      now <- time
      ownersAlive es now live >>= mapM_ (carry d now)
      writeIORef (dsTold d) live
    pure False
  where
    es = dsEndpoint d
    time = readClock (driverClock (ownersDriver (dsOwners d)))
    hearAll = do
      mail <- takeMail (mailOf d)
      unless (null mail) $ time >>= \now -> mapM_ (hear now) mail
    hear now = \case
      FromConnection h ev -> do
        when (ends ev) $ modifyIORef' (dsInboxes d) (IntMap.delete (numberOf h))
        connectionEvent es now h ev >>= mapM_ (carry d now)
      CloseUnsent h -> closeUnsent es now h >>= mapM_ (carry d now)
    ends = \case
      ConnClosed -> True
      ConnClosing {} -> True
      ConnDraining _ -> True
      _ -> False

numberOf :: ConnHandle -> Int
numberOf (ConnHandle n) = n

-- | Do what the endpoint answered.
carry :: Dispatcher -> Time -> Answer -> IO ()
carry d now = \case
  Deliver h path bs -> inboxOf h >>= maybe (pure OwnerGone) (\box -> putDatagram box path bs) >>= tally (cPut counters)
  Begin h nc bs -> do
    box <- newInbox (ownersInboxes os)
    modifyIORef' (dsInboxes d) (IntMap.insert (numberOf h) box)
    putDatagram box (ncPath nc) bs >>= tally (cPut counters)
    void (startOwner os h box nc)
  Tell h input -> inboxOf h >>= mapM_ (`tell` input)
  Reply path bs -> void (send (cReplies counters) path bs)
  AnswerClose h path bs -> do
    went <- send (cCloses counters) path bs
    unless went $ closeUnsent (dsEndpoint d) now h >>= mapM_ (carry d now)
  Ignored cause -> tally (cDropped counters) cause
  Unauthentic -> count (cUnauthentic counters)
  where
    os = dsOwners d
    counters = countersOf d
    inboxOf h = IntMap.lookup (numberOf h) <$> readIORef (dsInboxes d)
    -- It never waits to send: whoever asked will ask again. False: the
    -- socket would not take it just then.
    send sent path bs = sendOne (driverSocket (ownersDriver os)) path bs >>= \case
      Gone -> True <$ count sent
      WouldBlock -> False <$ count (cRepliesLost counters)
      TooLarge -> True <$ count (cTooLarge counters)
      SendFailed e -> True <$ countErrno (cSendErrnos counters) e

------------------------------------------------------------------------------
-- Reports
------------------------------------------------------------------------------

-- | Of what a client may be able to bring about as often as it likes: one
-- a second at most, and none while the one before is still being made.
data Limited = Limited !(IORef (Maybe Time)) !(IORef Bool)

newLimited :: IO Limited
newLimited = Limited <$> newIORef Nothing <*> newIORef False

-- | By a thread of its own, or whoever is told could hold up the
-- dispatcher.
reportLimited :: Dispatcher -> Limited -> Time -> SomeException -> IO ()
reportLimited d (Limited lastAt busy) now e = do
  recent <- maybe False (\t -> since now t < milliseconds 1000) <$> readIORef lastAt
  still <- readIORef busy
  unless (recent || still) $ do
    writeIORef lastAt (Just now)
    atomicWriteIORef busy True
    r <- tried $ mask_ $ forkIOWithUnmask $ \unmask ->
      void (tried (unmask (ownersReport (dsOwners d) e))) `finally` atomicWriteIORef busy False
    either (const (atomicWriteIORef busy False)) (const (pure ())) r

-- | What it throws itself. What is thrown to its thread goes on.
tried :: IO a -> IO (Either SomeException a)
tried act = try act >>= \case
  Left e | isJust (fromException e :: Maybe SomeAsyncException) -> throwIO e
  r -> pure r
