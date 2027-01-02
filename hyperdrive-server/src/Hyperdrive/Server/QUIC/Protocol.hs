-- | What a protocol over QUIC is to the driver (docs/quic-design.md, step
-- 6, "The application's side"): HTTP/3 in step 7, and the tests' own until
-- then. Internal: it may change in step 7, and nothing outside this
-- repository is to be written against it.
--
-- One thread owns a connection. It makes every call of 'Running', gives
-- each the turn's time, and none of them may wait. What takes time is a
-- handler's work: a handler is a thread, started with 'fork', that puts
-- what it has to say where 'runTick' looks, and then calls 'wake'.
--
-- What is said in both directions, 'Event' and 'Action', is
-- "Hyperdrive.QUIC.Application"'s, which has no IO in it.
module Hyperdrive.Server.QUIC.Protocol
  ( Protocol(..)
  , Running(..)
  , Said(..)
  , Ended(..)
  , Connection(..)
  , Event(..)
  , Action(..)
    -- * The transport's
  , StreamId(..)
  , StreamKind(..)
  , Priority
  , CloseReason(..)
  , CloseCode(..)
  , Time
  ) where

import Data.ByteString (ByteString)
import Data.Word (Word64)
import Hyperdrive.QUIC.Application
import Hyperdrive.QUIC.Connection.Types (CloseCode(..), CloseReason(..))
import Hyperdrive.QUIC.Time (Time)
import Network.Socket (SockAddr)

data Protocol = Protocol
  { protocolALPN    :: !ByteString  -- ^ one; it goes into the shell's settings
  , protocolBug     :: !Word64      -- ^ the close's code when one of these functions throws
  , protocolStopped :: !Word64      -- ^ the close's code when the shutdown's grace is over
  , protocolStart   :: Connection -> Time -> IO (Running, Said)
    -- ^ the handshake is complete. If it throws, no 'runEnd' follows, and
    -- the handlers it had started are killed
  }

-- | A connection's, from the end of its handshake. If one of these throws,
-- the connection is closed with 'protocolBug'. After that, or after a
-- 'Close', only 'runEnd' follows. What is thrown to the thread from outside
-- must be let through: it is how the shutdown ends a call that hangs.
data Running = Running
  { runEvent :: Time -> Event -> IO Said
  , runTick  :: Time -> IO Said     -- ^ its deadline has passed, or 'wake' was called, or neither
  , runStop  :: Time -> IO Said     -- ^ shutdown has begun; at most once, and not at all if its grace is
                                    --   over before the connection's thread comes to it
  , runEnd   :: Ended -> IO ()
    -- ^ once, and the last. It has to leave a mark that stays, which every
    -- read and write of a handler looks at before it waits, and then wake
    -- them all
  }

-- | For the connection, and the protocol's deadline from now on: the last
-- one said counts, and Nothing is none.
data Said = Said ![Action] !(Maybe Time)

data Ended
  = Ended !CloseReason
  | Broke              -- ^ the driver threw, or the owner was killed
  deriving (Eq, Show)

data Connection = Connection
  { wake  :: IO ()           -- ^ from any thread, at any time; it never waits
  , fork  :: IO () -> IO ()  -- ^ starts a handler, which is killed if it outlives the connection by more than
                             --   the grace. From the owner's thread only, that is in a call of
                             --   'Running' or 'protocolStart': it throws in any other
  , peer  :: IO SockAddr     -- ^ the last address of the client's that was validated. One it returns to while the
                             --   connection still remembers it counts at once, before it is validated again
  , local :: !SockAddr       -- ^ ours, as the handshake began
  }
