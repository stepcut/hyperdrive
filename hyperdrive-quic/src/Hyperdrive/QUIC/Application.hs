-- | What a protocol over QUIC hears of a connection and says to it
-- (docs/quic-design.md, step 7, "The driver"): HTTP/3 and the tests' own.
-- Each is a 'Hyperdrive.QUIC.Connection.Types.Output' or an
-- 'Hyperdrive.QUIC.Connection.Types.Input' of the connection's under a name
-- of the application's side; the server's owner of a connection turns one
-- into the other.
--
-- Internal, as the server's Protocol is: it may change, and nothing outside
-- this repository is to be written against it.
module Hyperdrive.QUIC.Application
  ( Event(..)
  , Action(..)
    -- * The transport's
  , StreamId(..)
  , StreamKind(..)
  , Priority
  ) where

import Data.ByteString (ByteString)
import Data.Word (Word64)
import Hyperdrive.Priority (Priority)
import Hyperdrive.QUIC.Connection.Types (StreamId(..))
import Hyperdrive.QUIC.Frame (StreamKind(..))

data Event
  = Opened       !StreamId
  | Arrived      !StreamId !ByteString !Bool  -- ^ octets, and whether they are the last
  | WasReset     !StreamId !Word64
  | WasStopped   !StreamId !Word64            -- ^ STOP_SENDING; not after 'Finished'
  | Writable     !StreamId !Int               -- ^ the answer to a 'Send': there is room for this much more
  | Acknowledged !StreamId !Int
  | Finished     !StreamId                    -- ^ all that was sent and its end acknowledged: once, and never after a
                                              --   'Reset' or a 'WasStopped'. A 'Reset' after it does nothing.
                                              --   After a 'Close', or once the connection has ended, it does not
                                              --   come any more
  | PeerAllows   !StreamKind !Word64          -- ^ the streams of a kind that we may open, in all
  | ProbeCame    !Word64                      -- ^ the 'Ping' of this number was acknowledged
  deriving (Eq, Show)

data Action
  = Send       !StreamId ![ByteString] !Bool
  | Reset      !StreamId !Word64
  | Stop       !StreamId !Word64              -- ^ STOP_SENDING
  | Consumed   !StreamId !Int
  | Release    !StreamId
  | Prioritise !StreamId !Priority
  | Ping       !Word64
  | Close      !Word64 !ByteString            -- ^ what is said after it does not count
  deriving (Eq, Show)
