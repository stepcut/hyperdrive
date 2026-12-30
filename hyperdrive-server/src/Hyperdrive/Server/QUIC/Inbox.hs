{-# LANGUAGE LambdaCase #-}
-- | What waits for a connection's owner, and for the dispatcher
-- (docs/quic-design.md, step 6, "The inboxes").
--
-- An owner's inbox has two parts. Datagrams are bounded, for each
-- connection and over all of them, and the newest is dropped: a client
-- can send without end. What the endpoint says to a connection is never
-- refused, as each is said once.
module Hyperdrive.Server.QUIC.Inbox
  ( -- * Budgets
    Budget
  , newBudget
  , budgetUsed
  , budgetLive
  , reserve
  , release
  , datagramCost
    -- * An owner's inbox
  , Inbox
  , newInbox
  , inboxWake
  , Datagram(..)
  , Put(..)
  , putDatagram
  , tell
  , takeInputs
  , takeDatagrams
  , inboxWaiting
  , closeInbox
    -- * The dispatcher's
  , Mail
  , newMail
  , mailWake
  , post
  , takeMail
  , mailWaiting
    -- * For the tests
  , putDatagramWith
  , closeInboxWith
  ) where

import Control.Concurrent.MVar
import Control.Exception (mask_)
import Control.Monad (void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Foldable (toList)
import Hyperdrive.QUIC.Connection.Types (Input(PeerReset), PathInfo)
import Hyperdrive.Server.QUIC.Gauge

------------------------------------------------------------------------------
-- Budgets
------------------------------------------------------------------------------

-- | Octets that all connections share.
data Budget = Budget
  { budgetLimit :: !Int
  , budgetGauge :: !Gauge
  , budgetLive  :: !Gauge  -- ^ how many connections share it: whoever starts and ends them says so
  }

newBudget :: Int -> IO Budget
newBudget limit = Budget limit <$> newGauge <*> newGauge

budgetUsed :: Budget -> IO Int
budgetUsed = readGauge . budgetGauge

-- | Whether there was room for so many octets, which are then taken.
reserve :: Budget -> Int -> IO Bool
reserve b = reserveUpTo (budgetLimit b) b

reserveUpTo :: Int -> Budget -> Int -> IO Bool
reserveUpTo limit b n = do
  used <- addGauge (budgetGauge b) n
  if used <= limit then pure True else release b n >> pure False

release :: Budget -> Int -> IO ()
release b n = void (addGauge (budgetGauge b) (negate n))

-- | What a waiting datagram costs: its octets, and what holding it takes,
-- about 230 octets. Without those a budget would say little of the
-- memory used: 10,000 connections could each be sent 256 datagrams of 21
-- octets, which are 54 MB in all and take 640.
datagramCost :: ByteString -> Int
datagramCost bs = B.length bs + 256

-- | What each connection may hold when the budget is short, that is when
-- half of it is used: an equal share. So a few connections cannot fill it
-- for everyone.
shareOf :: Budget -> IO (Maybe Int)
shareOf b = do
  used <- budgetUsed b
  if used * 2 <= budgetLimit b then pure Nothing else do
    live <- readGauge (budgetLive b)
    pure (Just (budgetLimit b `div` max 1 live))

------------------------------------------------------------------------------
-- An owner's inbox
------------------------------------------------------------------------------

data Inbox = Inbox !(IORef Box) !(MVar ()) !Budget

-- | Filled by whatever wakes the owner, its timer and its socket too.
inboxWake :: Inbox -> MVar ()
inboxWake (Inbox _ wake _) = wake

data Box
  = Open ![Input] !(Seq Datagram) !Int  -- ^ the inputs newest first; what the datagrams cost
  | Shut

data Datagram = Datagram !PathInfo !ByteString
  deriving (Eq, Show)

newInbox :: Budget -> IO Inbox
newInbox budget = Inbox <$> newIORef (Open [] Seq.empty 0) <*> newEmptyMVar <*> pure budget

-- | What became of a datagram.
data Put
  = Taken
  | InboxFull
  | BufferBudget  -- ^ all inboxes together hold as much as they may
  | OwnerGone     -- ^ the connection has ended, and the dispatcher has not been told yet
  deriving (Eq, Show, Enum, Bounded)

inboxMost, inboxLeast :: Int
inboxMost = 256
inboxLeast = 16

-- | A datagram for the owner. It is kept as it is, so it must not be a
-- slice of a buffer.
putDatagram :: Inbox -> PathInfo -> ByteString -> IO Put
putDatagram = putDatagramWith (pure ())

-- The room is taken before the inbox is looked at, and given back if the
-- datagram is not put there: the other way round, an inbox closed in
-- between would give back what was not yet taken.
putDatagramWith :: IO () -> Inbox -> PathInfo -> ByteString -> IO Put
putDatagramWith between (Inbox ref wake budget) path bs = mask_ $ do
  idle <- isIdle <$> readIORef ref
  room <- reserveUpTo (if idle then budgetLimit budget + budgetLimit budget `div` 16 else budgetLimit budget) budget cost
  if not room then pure BufferBudget else do
    share <- shareOf budget
    between
    put <- atomicModifyIORef' ref $ \box -> case box of
      Shut -> (Shut, OwnerGone)
      Open inputs ds held
        | n >= inboxMost || n >= inboxLeast && maybe False (held + cost >) share -> (box, InboxFull)
        | otherwise -> (Open inputs (ds |> Datagram path bs) (held + cost), Taken)
        where n = Seq.length ds
    if put == Taken then void (tryPutMVar wake ()) else release budget cost
    pure put
  where
    cost = datagramCost bs
    -- a sixteenth more is for these alone: however much the others hold,
    -- a connection whose owner keeps up still gets its datagrams
    isIdle = \case
      Open _ ds _ -> Seq.null ds
      Shut -> False

-- | What the endpoint says to the connection; False if that has ended. A
-- peer can repeat its stateless reset as often as it likes, and one is
-- enough; the rest answer what the connection asked for.
tell :: Inbox -> Input -> IO Bool
tell inbox@(Inbox ref _ _) input = do
  open <- atomicModifyIORef' ref $ \box -> case box of
    Shut -> (Shut, False)
    Open inputs ds held
      | input == PeerReset, PeerReset `elem` inputs -> (box, True)
      | otherwise -> (Open (input : inputs) ds held, True)
  void (tryPutMVar (inboxWake inbox) ())
  pure open

-- | All that the endpoint said, in order.
takeInputs :: Inbox -> IO [Input]
takeInputs (Inbox ref _ _) = atomicModifyIORef' ref $ \box -> case box of
  Open inputs ds held | not (null inputs) -> (Open [] ds held, reverse inputs)
  _ -> (box, [])

-- | The oldest datagrams, so many at most. What they cost is given back.
takeDatagrams :: Inbox -> Int -> IO [Datagram]
takeDatagrams (Inbox ref _ budget) most = mask_ $ do
  (ds, cost) <- atomicModifyIORef' ref $ \box -> case box of
    Open inputs ds held | not (Seq.null ds) ->
      let (now, later) = Seq.splitAt most ds
          cost = sum [ datagramCost bs | Datagram _ bs <- toList now ]
      in (Open inputs later (held - cost), (toList now, cost))
    _ -> (box, ([], 0))
  release budget cost
  pure ds

inboxWaiting :: Inbox -> IO Bool
inboxWaiting (Inbox ref _ _) = do
  box <- readIORef ref
  pure $ case box of
    Open inputs ds _ -> not (null inputs && Seq.null ds)
    Shut -> False

-- | Nothing is taken in from now on, and what the datagrams still there
-- cost is given back. Gives how many they were.
closeInbox :: Inbox -> IO Int
closeInbox = closeInboxWith (pure ())

closeInboxWith :: IO () -> Inbox -> IO Int
closeInboxWith between (Inbox ref _ budget) = mask_ $ do
  (n, cost) <- atomicModifyIORef' ref $ \box -> case box of
    Open _ ds held -> (Shut, (Seq.length ds, held))
    Shut -> (Shut, (0, 0))
  between
  release budget cost
  pure n

------------------------------------------------------------------------------
-- The dispatcher's
------------------------------------------------------------------------------

-- | What the owners say to the dispatcher. It has no bound: an end not
-- told would be a leak, and an owner that waited for room could stop the
-- dispatcher. It is emptied before each datagram.
data Mail a = Mail !(IORef [a]) !(MVar ())   -- ^ newest first

-- | Filled by whatever wakes the dispatcher.
mailWake :: Mail a -> MVar ()
mailWake (Mail _ wake) = wake

newMail :: IO (Mail a)
newMail = Mail <$> newIORef [] <*> newEmptyMVar

post :: Mail a -> a -> IO ()
post mail@(Mail ref _) a = mask_ $ do
  a `seq` atomicModifyIORef' ref (\as -> (a : as, ()))
  void (tryPutMVar (mailWake mail) ())

takeMail :: Mail a -> IO [a]
takeMail (Mail ref _) = do
  -- looked at before each datagram, and mostly empty
  waiting <- readIORef ref
  if null waiting then pure [] else reverse <$> atomicModifyIORef' ref (\as -> ([], as))

mailWaiting :: Mail a -> IO Bool
mailWaiting (Mail ref _) = not . null <$> readIORef ref
