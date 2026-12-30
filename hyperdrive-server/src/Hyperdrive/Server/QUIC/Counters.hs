-- | What the QUIC driver counts (docs/quic-design.md, step 6): for tests,
-- and for whoever runs the server.
module Hyperdrive.Server.QUIC.Counters
  ( -- * A number that many threads change
    Gauge
  , newGauge
  , addGauge
  , readGauge
    -- * The counts
  , Counters(..)
  , newCounters
  , count
  , countErrno
    -- * One for each kind of a thing
  , Tally
  , newTally
  , tally
  , readTally
  ) where

import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Word (Word64)
import Foreign.C.Error (Errno(..))
import Hyperdrive.QUIC.Endpoint (DropCause)
import Hyperdrive.Server.EditRef (editRef)
import Hyperdrive.Server.QUIC.Gauge
import Hyperdrive.Server.QUIC.Inbox (Put)
import Hyperdrive.Server.UDP (Refusal)

data Counters = Counters
  { cSent          :: !Gauge  -- ^ datagrams the kernel took
  , cBlocked       :: !Gauge  -- ^ times an owner found that the socket would take none (EAGAIN)
  , cUnblocked     :: !Gauge  -- ^ times one was woken because it takes them again
  , cLetGo         :: !Gauge  -- ^ datagrams given up while the socket would take none
  , cTooLarge      :: !Gauge  -- ^ datagrams refused for their size (EMSGSIZE)
  , cTimeouts      :: !Gauge  -- ^ the connections' deadlines that passed
  , cTimeoutsLate  :: !Gauge  -- ^ of those, how many were met more than 2 ms late
  , cStaleDeadline :: !Gauge  -- ^ deadlines asked for that had passed already, straight after the
                              --   one before was met: a bug, and it would spin
  , cSendErrnos    :: !(IORef (IntMap.IntMap Word64))
                              -- ^ every other error of sending, by its number
    -- The dispatcher's
  , cReceived      :: !Gauge  -- ^ datagrams for the endpoint
  , cRefused       :: !(Tally Refusal)
                              -- ^ those that did not get so far
  , cDropped       :: !(Tally DropCause)
                              -- ^ those the endpoint dropped
  , cUnauthentic   :: !Gauge  -- ^ and those it would have refused, but could not open
  , cPut           :: !(Tally Put)
                              -- ^ what became of those for a connection
  , cReplies       :: !Gauge  -- ^ sent by the dispatcher for no connection: Retry, Version Negotiation,
                              --   stateless resets, refusals
  , cCloses        :: !Gauge  -- ^ sent again for a connection that has closed
  , cRepliesLost   :: !Gauge  -- ^ of either, those the socket would not take just then
  , cBugs          :: !Gauge  -- ^ datagrams given up because the endpoint threw
  , cRecvErrnos    :: !(IORef (IntMap.IntMap Word64))
  }

newCounters :: IO Counters
newCounters = Counters <$> newGauge <*> newGauge <*> newGauge <*> newGauge <*> newGauge <*> newGauge <*> newGauge
                       <*> newGauge <*> newIORef IntMap.empty
                       <*> newGauge <*> newTally <*> newTally <*> newGauge <*> newTally <*> newGauge <*> newGauge
                       <*> newGauge <*> newGauge <*> newIORef IntMap.empty

countErrno :: IORef (IntMap.IntMap Word64) -> Errno -> IO ()
countErrno ref (Errno e) = editRef ref (\m -> (IntMap.insertWith (+) (fromIntegral e) 1 m, ()))

------------------------------------------------------------------------------
-- One for each kind of a thing
------------------------------------------------------------------------------

newtype Tally a = Tally (IntMap.IntMap Gauge)

newTally :: forall a. (Enum a, Bounded a) => IO (Tally a)
newTally = Tally . IntMap.fromList <$> mapM (\a -> (,) (fromEnum a) <$> newGauge) [minBound .. maxBound :: a]

tally :: Enum a => Tally a -> a -> IO ()
tally (Tally gauges) a = mapM_ count (IntMap.lookup (fromEnum a) gauges)

-- | Those that are not 0.
readTally :: Enum a => Tally a -> IO [(a, Int)]
readTally (Tally gauges) = do
  counts <- mapM readGauge gauges
  pure [ (toEnum a, n) | (a, n) <- IntMap.toList counts, n /= 0 ]
