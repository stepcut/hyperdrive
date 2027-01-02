-- | What a QUIC server is told beside the server's own settings. In a module
-- of its own, as those ("Hyperdrive.Server.Settings") have it within them.
module Hyperdrive.Server.QUIC.Settings
  ( QuicSettings(..)
  , defaultQuicSettings
  ) where

import Hyperdrive.QUIC.Connection.Types (ConnSettings(..), defaultConnSettings)
import Hyperdrive.QUIC.Endpoint (EndpointSettings(..), defaultEndpointSettings)
import Hyperdrive.Server.QUIC.Log (QlogSettings)
import Hyperdrive.Server.UDP (UdpSettings, defaultUdpSettings)

-- | What QUIC has beside the server's 'Settings'. Of those it uses the
-- host and the port, TLS (which it must have; the least version is always
-- 1.3), the most connections, the graces, the timers' resolution and
-- 'settingsOnException'.
data QuicSettings = QuicSettings
  { quicUDP        :: !UdpSettings
  , quicEndpoint   :: !EndpointSettings
    -- ^ but for 'maxConnections', which is 'settingsMaxConnections'
  , quicConnection :: !ConnSettings
    -- ^ but for the ALPN list, which is the protocol's, and the sizes of
    -- datagrams, which are the socket's
  , quicInboxes    :: !Int
    -- ^ octets of datagrams, of all connections together, that wait for
    -- their connections' threads
  , quicHeld       :: !Int
    -- ^ and that wait for the socket to take them
  , quicSay        :: String -> IO ()
    -- ^ told, in a line each, what of the socket's options could not be had
  , quicQlog       :: !(Maybe QlogSettings)
    -- ^ a log of each connection in qlog, a file each, for finding faults:
    -- it has the clients' addresses and connection IDs. The first file that cannot be made or
    -- written ends all logging, secrets too, and is told to
    -- 'settingsOnException'
  , quicKeyLog     :: !(Maybe FilePath)
    -- ^ a file to which the connections' secrets are added, as lines of the
    -- NSS key log format. Who has it can read all that they carry. A
    -- fault of its file ends 'quicQlog' too, and the other way round
  }

defaultQuicSettings :: QuicSettings
defaultQuicSettings = QuicSettings
  { quicUDP = defaultUdpSettings
  , quicEndpoint = defaultEndpointSettings
  , quicConnection = defaultConnSettings
  , quicInboxes = 64 * 1024 * 1024
  , quicHeld = 16 * 1024 * 1024
  , quicSay = \line -> putStrLn ("hyperdrive: " ++ line)
  , quicQlog = Nothing
  , quicKeyLog = Nothing
  }
