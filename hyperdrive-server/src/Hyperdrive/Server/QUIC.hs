-- | QUIC over UDP (docs/quic-design.md, step 6): the socket, its
-- dispatcher, a thread for each connection, and a 'Protocol' above them.
--
-- For whoever deploys it:
--
-- * Datagrams from source ports below 1024 are dropped, as those are
--   services that a forged source address would have us write to
--   ('esPortRule' changes it).
--
-- * A burst larger than the socket's buffer is loss, and Linux's default
--   holds a hundred datagrams or so. 7 MiB are asked for each way; without
--   @CAP_NET_ADMIN@ that takes @net.core.rmem_max@ and
--   @net.core.wmem_max@ of as much. What was granted is in 'quicFacts'.
--
-- * The flow labels of IPv6 are the kernel's: they need
--   @net.ipv6.auto_flowlabels@ other than 0, which is Linux's default.
--
-- * A datagram from outside can claim to come from one of this host's own
--   addresses, and would be answered to it. Those of IPv4 the kernel drops
--   by itself; for IPv6 it takes a rule, such as nftables'
--   @fib saddr type local iif != "lo" drop@ in a chain that hooks
--   prerouting.
module Hyperdrive.Server.QUIC
  ( withQuic
  , QuicServer(..)
  , QuicSettings(..)
  , defaultQuicSettings
  , QlogSettings(..)
  , defaultQlogSettings
    -- * What it counts
  , QuicCounts(..)
  , LogCounts(..)
    -- * For the tests
  , withQuicOver
  , QuicFailed(..)
  ) where

import Control.Concurrent (forkIOWithUnmask, myThreadId)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (when)
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word64)
import Hyperdrive.QUIC.Connection.Types (Address(..), ConnSettings(..), defaultConnSettings)
import Hyperdrive.QUIC.Endpoint
  (AdmissionSettings(..), DropCause, EndpointSettings(..), StandInTotals, defaultEndpointSettings)
import Hyperdrive.QUIC.Shell (newShellConfig, withKeyLog)
import Hyperdrive.QUIC.Shell.Endpoint (closeEndpointShell, newEndpointShell, shellStandIns)
import Hyperdrive.QUIC.TransportParameters (TransportParameters(..))
import Hyperdrive.Server.QUIC.Clock
import Hyperdrive.Server.QUIC.Counters
import Hyperdrive.Server.QUIC.Dispatcher
import Hyperdrive.Server.QUIC.Inbox (Budget, Put, budgetUsed, newBudget, newMail)
import Hyperdrive.Server.QUIC.Log
import Hyperdrive.Server.QUIC.Owner
import Hyperdrive.Server.QUIC.Protocol (Protocol(..))
import Hyperdrive.Server.QUIC.Turn (Driver(..))
import Hyperdrive.Server.Settings
import Hyperdrive.Server.TLS
import Hyperdrive.Server.Timer
import Hyperdrive.Server.TimerQueue (expiry)
import Hyperdrive.Server.UDP
import qualified Hyperdrive.TLS as TLS
import Network.Socket hiding (close, socket)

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

-- | A running server.
data QuicServer = QuicServer
  { quicPort     :: !PortNumber     -- ^ the port it listens on
  , quicFacts    :: !UdpFacts
  , quicCounts   :: IO QuicCounts   -- ^ may be read after the end too
  , quicShutdown :: IO ()
    -- ^ stop: no new connections; handshakes are closed, and the protocol
    -- is told, for each connection; after 'settingsShutdownGrace' those
    -- left are closed with 'protocolStopped', and killed 1 s later. Returns
    -- when done, and then the socket is closed. Calling it again waits for
    -- the same. Not for a connection's own threads: it waits for them, so
    -- there it takes the whole grace.
  }

-- | The dispatcher has failed, and the server with it. Thrown to the
-- thread that runs 'withQuic''s action, as an asynchronous exception;
-- 'withQuic' itself then throws what the failure was.
newtype QuicFailed = QuicFailed SomeException
  deriving Show

instance Exception QuicFailed where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException
  displayException (QuicFailed e) = "the QUIC server has failed: " ++ displayException e

-- | Start a server, run the action, and shut the server down when the
-- action returns or throws.
--
-- If the server fails (its socket does, or the source of random octets),
-- it tells 'settingsOnException', closes its connections with
-- INTERNAL_ERROR, interrupts the action with 'QuicFailed', and throws the
-- failure.
withQuic :: Settings -> QuicSettings -> Protocol -> (QuicServer -> IO a) -> IO a
withQuic settings quic protocol act =
  withTimers (settingsTimerResolution settings) $ \timers ->
    withQuicOver settings quic protocol timers (systemClock (timersQueue timers)) open act
  where
    open = do
      let port = settingsPort settings
          hints = defaultHints { addrFlags = [AI_PASSIVE], addrSocketType = Datagram }
      address <- case settingsHost settings of
        -- by both families
        Nothing -> pure (SockAddrInet6 port 0 (0, 0, 0, 0) 0)
        host -> getAddrInfo (Just hints) host (Just (show port)) >>= \found -> case found of
          a : _ -> pure (addrAddress a)
          [] -> ioError (userError "QUIC: the host has no address")
      openUdp (quicUDP quic) (quicSay quic) address

-- | Over a socket, once it is opened, and a clock.
withQuicOver :: Settings -> QuicSettings -> Protocol -> Timers -> Clock -> IO UdpSocket -> (QuicServer -> IO a) -> IO a
withQuicOver settings quic protocol timers clock open act = mask $ \restore -> do
  -- read first, so that a missing file fails the start before anything is open
  tls <- maybe (throwIO (userError "TLS configuration: QUIC needs a certificate")) pure (settingsTLS settings)
  certs <- loadSource (tlsCertificates tls)
  key <- loadSource (tlsKey tls)
  steps <- newSteps tls
  -- RFC 9000 Section 18.2: "Values below 1200 are invalid."
  when (udpReceiveSize (quicUDP quic) < 1200) $ throwIO (userError "QUIC: datagrams of 1200 octets must be received")
  (d, server, inboxes) <- bracketOnError open closeUdp $ \socket ->
   bracketOnError (startLogging (settingsOnException settings) (quicQlog quic) (quicKeyLog quic)) (mapM_ (endLogging timers)) $ \logging -> do
    now <- readClock clock
    let connection = quicConnection quic
        conn = connection
          { csAlpn = [protocolALPN protocol]
          , csMaxDatagram = udpMaxDatagram (udpFacts socket)
          , csParameters = (csParameters connection) { tpMaxUdpPayloadSize = fromIntegral (udpReceiveSize (quicUDP quic)) } }
        endpoint = (quicEndpoint quic)
          { esAdmission = (esAdmission (quicEndpoint quic)) { maxConnections = fromMaybe maxBound (settingsMaxConnections settings) } }
    config <- newShellConfig (TLS.defaultConfigSettings TLS.Server)
      { TLS.csCertificate = Just (certs, key), TLS.csGroups = Just (tlsGroups tls) } conn
      >>= either (\(TLS.TLSError e) -> throwIO (userError ("TLS configuration: " ++ e))) pure
    shell <- maybe pure (\l -> if isJust (quicKeyLog quic) then withKeyLog (logKeys l) else pure) logging config
    driver <- Driver socket clock <$> newBudget (quicHeld quic) <*> newMail <*> newCounters
    inboxes <- newBudget (quicInboxes quic)
    live <- newTVarIO 0
    threads <- newTVarIO IntMap.empty
    let owners = Owners
          { ownersDriver = driver, ownersInboxes = inboxes, ownersShell = shell, ownersLog = logging, ownersSteps = steps, ownersTimers = timers
          , ownersProtocol = protocol, ownersGrace = settingsHandlerGrace settings
          , ownersReport = settingsOnException settings, ownersLive = live, ownersThreads = threads }
    es <- newEndpointShell endpoint now
    d <- newDispatcher owners es
    pure (d, udpFacts socket, inboxes)
  -- nothing from here to the action can be interrupted
  me <- myThreadId
  inAction <- newMVar True
  begun <- newIORef False
  done <- newTVarIO False
  hurry <- newTVarIO False
  let interrupt e = withMVar inAction (\there -> when there (throwTo me (QuicFailed e)))
      stop = orderly settings timers d begun done hurry
  _ <- forkIOWithUnmask (runDispatcher d interrupt) `onException` (closeSocket d >> closeEndpointShell (dsEndpoint d) >> mapM_ (endLogging timers) (ownersLog (dsOwners d)))
  r <- try (restore (act (QuicServer (fromIntegral (addrPort (udpLocal server))) server (readCounts d inboxes) stop)))
  -- From here on the dispatcher throws nothing at us; what it may be
  -- throwing now arrives while we wait for the lock.
  let leave met = try (takeMVar inAction) >>= \got -> case got of
        Left e -> leave (maybe (Just e) Just met)
        Right _ -> met <$ putMVar inAction False
  late <- leave Nothing
  stopped <- try stop
  case stopped of
    Left (_ :: SomeException) -> uninterruptibleMask_ (atomically (writeTVar hurry True) >> atomically (readTVar done >>= check))
    Right () -> pure ()
  failure <- readTVarIO (dsFailure d)
  case (failure, late, stopped, r) of
    (Just e, _, _, _) -> throwIO e
    (_, _, _, Left e) -> throwIO (e :: SomeException)
    (_, Just e, _, _) -> throwIO (e :: SomeException)
    (_, _, Left e, _) -> throwIO e
    (_, _, _, Right a) -> pure a

-- | An orderly stop, by whoever calls first; the others wait for it. All
-- waits have an end: but for the handlers' and the protocol's time, which
-- the graces bound, four seconds, two of them for the logs. If the first is interrupted it goes on
-- at once to the forced part, which cannot be; and so it does if
-- 'withQuic' itself is, while another is at it.
orderly :: Settings -> Timers -> Dispatcher -> IORef Bool -> TVar Bool -> TVar Bool -> IO ()
orderly settings timers d begun done hurry = mask_ $ do
  first <- atomicModifyIORef' begun (\b -> (True, not b))
  if not first then atomically (readTVar done >>= check) else do
    r <- try $ do
      command d Refuse
      beginShutdown timers
      grace <- expiry (timersQueue timers) (settingsShutdownGrace settings)
      -- once it refuses, no connection begins that this would not see
      let gone = (&&) <$> readTVar (dsRefusing d) <*> ((== 0) <$> readTVar (ownersLive (dsOwners d)))
      atomically $ mapM readTVar [grace, hurry, dsOver d] >>= \early -> gone >>= \g -> check (g || or early)
    uninterruptibleMask_ (forced `finally` atomically (writeTVar done True))
    either throwIO pure (r :: Either SomeException ())
  where
    forced = do
      -- it refuses already, or is not to begin any now
      expelOwners d (endShutdownGrace timers)
      command d Stop
      atomically (readTVar (dsOver d) >>= check)
      -- those it began just then
      expelOwners d (endShutdownGrace timers)
      closeSocket d
      closeEndpointShell (dsEndpoint d)
      mapM_ (endLogging timers) (ownersLog (dsOwners d))

-- | What is queued for the logs is written, for two seconds at most.
endLogging :: Timers -> Log -> IO ()
endLogging timers l = expiry (timersQueue timers) 2000000 >>= stopLogging l

------------------------------------------------------------------------------
-- Counts
------------------------------------------------------------------------------

-- | Since the start, but for the last four.
data QuicCounts = QuicCounts
  { countReceived     :: !Int                  -- ^ datagrams given to the endpoint
  , countRefused      :: ![(Refusal, Int)]     -- ^ dropped before that
  , countKernelDrops  :: !Word64               -- ^ dropped by the kernel: the receive buffer was full
  , countRecvErrnos   :: ![(Int, Word64)]      -- ^ errors of receiving, by number
  , countDropped      :: ![(DropCause, Int)]   -- ^ dropped by the endpoint
  , countUnauthentic  :: !Int                  -- ^ and those to be refused that did not open
  , countBugs         :: !Int                  -- ^ and those whose handling threw: a bug of ours
  , countPut          :: ![(Put, Int)]         -- ^ what became of those for a connection
  , countReplies      :: !Int                  -- ^ sent for no connection: Retry, resets and the like
  , countCloses       :: !Int                  -- ^ sent for connections that had closed
  , countRepliesLost  :: !Int                  -- ^ of both, those the socket would not take
  , countStandIns     :: !StandInTotals        -- ^ what answers for connections that have closed
  , countSent         :: !Int                  -- ^ datagrams sent by connections
  , countBlocked      :: !Int                  -- ^ times the socket would take no more of them
  , countUnblocked    :: !Int                  -- ^ times it did again, and a connection was woken
  , countLetGo        :: !Int                  -- ^ datagrams given up meanwhile
  , countTooLarge     :: !Int                  -- ^ datagrams, path MTU probes mostly, that the interface does not carry
  , countSendErrnos   :: ![(Int, Word64)]
  , countTimeouts     :: !Int                  -- ^ connections' deadlines met
  , countTimeoutsLate :: !Int                  -- ^ of those, more than 2 ms late
  , countStale        :: !Int                  -- ^ deadlines set in the past: a bug of ours
  , countLogs         :: !(Maybe LogCounts)    -- ^ if anything is logged
  , countOwners       :: !Int                  -- ^ connections now, with those whose handlers are still at work
  , countConnections  :: !Int                  -- ^ of those, the ones that have not closed
  , countInboxes      :: !Int                  -- ^ octets that wait now for connections' threads
  , countHeld         :: !Int                  -- ^ and for the socket
  } deriving (Eq, Show)

readCounts :: Dispatcher -> Budget -> IO QuicCounts
readCounts d inboxes = QuicCounts
  <$> readGauge (cReceived c) <*> readTally (cRefused c) <*> kernelDrops (driverSocket driver) <*> errnos (cRecvErrnos c)
  <*> readTally (cDropped c) <*> readGauge (cUnauthentic c) <*> readGauge (cBugs c) <*> readTally (cPut c)
  <*> readGauge (cReplies c) <*> readGauge (cCloses c) <*> readGauge (cRepliesLost c) <*> shellStandIns (dsEndpoint d)
  <*> readGauge (cSent c) <*> readGauge (cBlocked c) <*> readGauge (cUnblocked c) <*> readGauge (cLetGo c)
  <*> readGauge (cTooLarge c) <*> errnos (cSendErrnos c)
  <*> readGauge (cTimeouts c) <*> readGauge (cTimeoutsLate c) <*> readGauge (cStaleDeadline c)
  <*> mapM logCounts (ownersLog (dsOwners d))
  <*> readTVarIO (ownersLive (dsOwners d)) <*> (IntMap.size <$> readIORef (dsInboxes d)) <*> budgetUsed inboxes <*> budgetUsed (driverHeld driver)
  where
    driver = ownersDriver (dsOwners d)
    c = driverCounters driver
    errnos ref = IntMap.toList <$> readIORef ref
