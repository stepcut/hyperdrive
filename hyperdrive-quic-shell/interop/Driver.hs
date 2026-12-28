{-# LANGUAGE OverloadedStrings #-}
-- | A test-only UDP driver for one connection against aioquic
-- (docs/quic-design.md, "Part 3.4"): one socket on 127.0.0.1, the shell,
-- the clock, and @scripts/aioquic-peer@ as the other end. Our server is
-- behind an endpoint (step 5, part 5c); our client has none, and may be
-- given another port, as a NAT would ('rebind', part 5e-i).
--
-- Every datagram each way is read back, as the in-memory harness does,
-- and the same invariants are checked on what we send: packet numbers
-- rising per level, every packet read, Initial datagrams padded, at
-- most three times what was received from each address before its
-- validation ('addressProblems'), nothing at a level after its keys are
-- gone. What aioquic sends is read with our
-- own read keys: before 'receive', since the datagram with its Finished
-- takes both the Initial and the Handshake keys out of the table, and
-- after, for a 1-RTT packet whose key that same datagram installs
-- (part 3.4 review C4, C8).
--
-- aioquic pads by appending zero octets after its last packet (review
-- E2): the transcript counts such a tail as padding, and our core drops
-- it as 'Unparseable' 'FixedBitZero'.
--
-- A run may carry an application ('App', part 3d-iii): each entry
-- point's outputs go to it last, and what it answers is fed back, each
-- its own entry point. Over a run's records, both directions are held
-- to the limits each side sent ('wireProblems'), and the loss
-- witnesses say whether every packet each way arrived.
--
-- A run may drop datagrams, chosen by a seed, each way ('Drops', step
-- 4, part 4d-iv): what was dropped is recorded with its packets, and
-- marked.
module Driver
  ( -- * The peer
    Peer
  , PeerMode(..)
  , startPeer
  , peerPort
  , peerExited
  , peerReport
    -- * A run
  , Way(..)
  , Dgram(..)
  , Run
  , RunOpts(..)
  , defaultRunOpts
  , Drops(..)
  , runDrops
  , runServer
  , runClient
  , runServerWith
  , runClientWith
  , runIsServer
  , runRcvBuf
  , runApp
  , appCommand
  , runShell
  , runOutputs
  , runDgrams
  , runNewest
  , runProblems
  , runStates
  , runLogDir
  , runEnded
  , shutdownNow
  , inputNow
  , rebind
  , runPorts
  , finish
    -- * What a run's records show
  , unacknowledged
  , ackedBy
  , covers
  , unacknowledgedTheirs
  , ackAllowance
  , runLongestTurn
  , theirMissing
  , delivered
  , theirGaps
  , ourLost
  , droppedPackets
  , notResent
  , ourAckDelays
  , theirAckDelays
  , theirProbes
  , wireProblems
  , addressProblems
  , misdirected
  , sharedIds
  , datagramId
  , raisesAfterFinal
    -- * Settings
  , q13
  , serverConfig
  , serverConfigWith
  , clientConfig
  , clientConfigWith
  , clientConfigLimited
  , streamParams
  , serverConfigParams
  , clientConfigOf
  , interopSettings
  , clientConfigParams
  ) where

import Control.Concurrent (forkIO, threadDelay, threadWaitRead)
import App (App, Command, Event(..), step)
import Control.Monad (forM, forM_, replicateM, unless, when)
import Data.Bits (shiftL, shiftR, testBit, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import LinkFaults (Fate(..), Faults(..), LinkWay, Loss(..), cross, newLinkWay, noFaults)
import Harness (End(..), Pkt(..), levelOfHeader, load, openCopy, streamLimitProblems)
import RecoveryFeed (Counts(..), Feed, feedCounts, feedLost, feedObserver, feedProblems, newFeed)
import Hyperdrive.QUIC.Connection (Conn, connDiscarded, connKeys, connSpace, connState)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames)
import qualified Hyperdrive.QUIC.Frame as F
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Packet (Discard(..), Packet(..), PacketType(..), Parsed(..), parseDatagram)
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Endpoint (AdmissionSettings(..), ConnHandle, EndpointSettings(..), defaultEndpointSettings)
import Hyperdrive.QUIC.Shell
import Hyperdrive.QUIC.Shell.Endpoint
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters (TransportParameters(..))
import Hyperdrive.TLS (ConfigSettings(..), defaultConfigSettings)
import qualified Hyperdrive.TLS as T
import Hyperdrive.TLS.QUIC (PacketKeys, Suite(..), freePacketKeys, initialSecrets, newPacketKeys, nextPacketKeys, packetKeysSecret)
import Foreign.C.Types (CInt(..), CSize(..))
import Foreign.Ptr (Ptr, nullPtr)
import Network.Socket hiding (Stream)
import qualified Network.Socket.ByteString as NB
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (lookupEnv)
import System.Info (os)
import System.IO
import System.Posix.Types (CSsize(..), Fd(..))
import System.Process
import System.Timeout (timeout)

------------------------------------------------------------------------
-- The peer

-- | Each mode's last field is the script's further options (part 4c:
-- @--alpn@, @--idle@, @--wait-close@).
data PeerMode
  = PeerClient Int FilePath (Maybe String) [String]          -- ^ our server's port, the CA file, the suite
  | PeerServer FilePath FilePath (Maybe String) Bool [String]  -- ^ certificate, key, suite, Retry
  deriving (Show)

data Peer = PeerProc
  { pProc   :: ProcessHandle
  , pLines  :: IORef [String]         -- ^ newest first
  , pEnded  :: IORef Bool
  , pLogDir :: FilePath
  }

-- | The script, from AIOQUIC_PEER, run with the python3 on the path. A
-- missing AIOQUIC_PEER fails the run: the suite is never skipped.
startPeer :: FilePath -> PeerMode -> IO Peer
startPeer logDir mode = do
  script <- lookupEnv "AIOQUIC_PEER" >>= maybe (fail "AIOQUIC_PEER is not set (scripts/interop-aioquic sets it)") pure
  createDirectoryIfMissing True logDir
  let suite s = maybe [] (\n -> ["--suite", n]) s
      args = case mode of
        PeerClient port ca s more -> ["client", show port, ca] ++ suite s ++ more
        PeerServer cert key s retry more -> ["server", cert, key] ++ suite s ++ ["--retry" | retry] ++ more
  err <- openFile (logDir ++ "/peer-stderr.txt") WriteMode
  (_, Just out, _, ph) <- createProcess (proc "python3" (["-I", script] ++ args ++ ["--log-dir", logDir]))
    { std_out = CreatePipe, std_err = UseHandle err }
  ls <- newIORef []
  ended <- newIORef False
  _ <- forkIO $ let go = do
                      eof <- hIsEOF out
                      if eof then writeIORef ended True else do
                        l <- hGetLine out
                        modifyIORef ls (l :)
                        if l == "end" then writeIORef ended True else go
                in go
  pure (PeerProc ph ls ended logDir)

-- | A server peer's port, once it has printed it.
peerPort :: Peer -> IO Int
peerPort p = waitFor 5000
  where
    waitFor :: Int -> IO Int
    waitFor ms = do
      ls <- readIORef (pLines p)
      case [ read (drop 5 l) | l <- ls, take 5 l == "port=" ] of
        n : _ -> pure n
        [] | ms <= 0 -> fail ("aioquic's server printed no port; see " ++ pLogDir p)
           | otherwise -> threadDelay 10000 >> waitFor (ms - 10)

-- | Whether the peer's process has exited.
peerExited :: Peer -> IO Bool
peerExited p = (/= Nothing) <$> getProcessExitCode (pProc p)

-- | What the peer reported, once it has ended (or the empty map).
peerReport :: Peer -> IO (M.Map String String)
peerReport p = do
  ls <- reverse <$> readIORef (pLines p)
  pure (M.fromList [ (k, drop 1 v) | l <- ls, let (k, v) = break (== '=') l, not (null v) ])

------------------------------------------------------------------------
-- Settings

-- | Q13's transport parameters, the core's defaults, which differ from
-- the RFC's, so that aioquic's decoding of them is checked (part 3.4
-- review C5): idle timeout 30 s; 1 MiB for the connection and each
-- request stream; 4 KiB for each unidirectional stream; Q9's 100 and 8
-- streams. max_ack_delay 25 and ack_delay_exponent 3 are the RFC's
-- defaults, unsent.
q13 :: TransportParameters
q13 = csParameters defaultConnSettings

serverConfig :: String -> Maybe ByteString -> IO ShellConfig
serverConfig = serverConfigWith (tpMaxIdleTimeout q13)

-- | With our max_idle_timeout, in milliseconds.
serverConfigWith :: Word64 -> String -> Maybe ByteString -> IO ShellConfig
serverConfigWith idle = serverConfigParams q13 { tpMaxIdleTimeout = idle }

-- | With our transport parameters (part 3d-iii).
serverConfigParams :: TransportParameters -> String -> Maybe ByteString -> IO ShellConfig
serverConfigParams tp cert suite = do
  c <- load (cert ++ ".pem")
  k <- load (cert ++ ".key")
  either (fail . show) pure =<< newShellConfig
    (defaultConfigSettings T.Server) { csCertificate = Just (c, k), csCiphersuites = suite }
    (interopSettings tp)

-- | X25519 first: AWS-LC's default would work too (review E3), but this
-- keeps the ClientHello in one Initial.
clientConfig :: [ByteString] -> IO ShellConfig
clientConfig = clientConfigWith (tpMaxIdleTimeout q13)

-- | With our max_idle_timeout, in milliseconds.
clientConfigWith :: Word64 -> [ByteString] -> IO ShellConfig
clientConfigWith idle = clientConfigParams q13 { tpMaxIdleTimeout = idle }

-- | With our transport parameters (part 3d-iii).
clientConfigParams :: TransportParameters -> [ByteString] -> IO ShellConfig
clientConfigParams = clientConfigOf . interopSettings

-- | With our settings (step 4, part 4e-iii).
clientConfigOf :: ConnSettings -> [ByteString] -> IO ShellConfig
clientConfigOf settings alpn = either (fail . show) pure =<< newShellConfig
  (defaultConfigSettings T.Client) { csGroups = Just "X25519:P-256" }
  settings { csAlpn = alpn }

-- | With a confidentiality limit, so that a run reaches key updates
-- (part 6).
clientConfigLimited :: Word64 -> IO ShellConfig
clientConfigLimited limit = either (fail . show) pure =<< newShellConfig
  (defaultConfigSettings T.Client) { csGroups = Just "X25519:P-256" }
  (interopSettings q13) { csConfidentialityLimit = limit }

-- | Q13's parameters with these stream windows (part 3d-iii): max_data,
-- and one window for all three kinds of stream, as aioquic has one.
streamParams :: Word64 -> Word64 -> TransportParameters
streamParams md w = q13
  { tpInitialMaxData = md, tpInitialMaxStreamDataBidiLocal = w
  , tpInitialMaxStreamDataBidiRemote = w, tpInitialMaxStreamDataUni = w }

-- | The parameters, and a 100 ms initial RTT. Closing and draining run
-- on the estimate, which a run's first sample sets (part 4 review G8
-- chose 10 ms when they ran on the initial RTT). Below 100 ms our
-- client's handshake PTO (three times it) could fire before aioquic,
-- slow to answer its first ClientHello, had answered: from part 4b-ii
-- the probe carries the ClientHello again, and aioquic, seeing CRYPTO it
-- had, declares its own first flight lost (RFC 9002 Section 6.2.3),
-- which fails the run's loss witness (decided by the user, 2026-12-18).
interopSettings :: TransportParameters -> ConnSettings
interopSettings tp = defaultConnSettings { csParameters = tp, csInitialRtt = milliseconds 100 }

------------------------------------------------------------------------
-- A run

data Way = Out | In
  deriving (Eq, Ord, Show)

-- | A datagram: which way, when, from which entry point, its packets
-- read back, how many octets of padding followed them, and (for one
-- received) the 1-RTT packet numbers the core had received once
-- 'receive' returned; and whether the driver dropped it (part 4d-iv):
-- one of ours sealed and never sent, one of aioquic's never given to
-- our shell; and aioquic's address, from or to.
data Dgram = Dgram
  { dWay     :: !Way
  , dTime    :: !Time
  , dEntry   :: !Int
  , dBytes   :: !ByteString
  , dPkts    :: ![Pkt]
  , dPadding :: !Int
  , dOneRtt  :: ![(Word64, Word64)]
  , dDropped :: !Bool
  , dPeer    :: !Address
  } deriving (Show)

data Role' = OurServer | OurClient
  deriving (Eq, Show)

data Run = Run
  { rRole      :: Role'
  , rSocks     :: IORef [Socket]                           -- ^ ours now, then those a 'rebind' left
  , rLocal     :: Address
  , rShell     :: IORef (Maybe Shell)
  , rEndpoint  :: IORef (Maybe (EndpointShell, ConnHandle)) -- ^ our server's
  , rInitial   :: IORef (Maybe (PacketKeys, PacketKeys))   -- ^ the client's and the server's
  , rDgrams    :: IORef [Dgram]                            -- ^ newest first
  , rOuts      :: IORef [Output]
  , rDeadline  :: IORef (Maybe Time)
  , rLargest   :: IORef (M.Map (Way, Level) Word64)
  , rDiscarded :: IORef (M.Map Level Int)                  -- ^ the entry point that discarded each
  , rEntry     :: IORef Int
  , rProblems  :: IORef [String]
  , rStates    :: IORef [State]                            -- ^ after each entry point, newest first
  , rClose     :: IORef (Maybe (OutDatagram, Bool))        -- ^ our close as built, and whether it has gone
  , rEnded     :: IORef (Maybe Time)                       -- ^ the entry point that output Closed
  , rSecrets   :: IORef [ByteString]                       -- ^ the first 1-RTT write key's secret, kept for read-back (part 6)
  , rLogDir    :: FilePath
  , rApp       :: IORef (Maybe App)                        -- ^ the application above our connection (part 3d-iii)
  , rLimit     :: Word64                                   -- ^ the run's time limit, in milliseconds
  , rRcvBuf    :: Int                                      -- ^ our socket's receive buffer, as granted
  , rTurn      :: IORef Word64                             -- ^ the longest gap between the loop's turns, in nanoseconds
  , rDrops     :: Maybe Drops
  , rLoss      :: IORef (LinkWay, LinkWay)                 -- ^ what is dropped going out, and coming in (part 4d-iv)
  , rFeed      :: Feed                                     -- ^ RFC 9002 Appendix A beside our shell (step 4, part 4a-iii)
  }

-- | A run's application, if any, and its time limit in milliseconds
-- (part 3d-iii; Fable's plan review, M7).
data RunOpts = RunOpts
  { roApp     :: Maybe App
  , roLimitMs :: Word64
  , roDrops   :: Maybe Drops
  , roRetry   :: Bool          -- ^ our server's endpoint answers the first Initial with a Retry (part 5e-i)
  }

-- | Datagrams dropped each way (step 4, part 4d-iv): a fraction, in
-- bursts of one to three within a millisecond ('LinkFaults'), so that
-- none spans a PTO. Only 1-RTT datagrams, once our connection is
-- confirmed, and until the application is done: every one of aioquic's
-- dropped is then followed by one that arrives, which shows the gap
-- (Fable's re-review of 4d's plan, G6). The seed fixes the draws; which
-- datagrams meet them is the run's timing.
data Drops = Drops
  { drRate :: Double
  , drSeed :: Word64
  , drDone :: App -> Bool
  }

defaultRunOpts :: RunOpts
defaultRunOpts = RunOpts Nothing 10000 Nothing False

runIsServer :: Run -> Bool
runIsServer r = rRole r == OurServer

-- | Our socket's receive buffer, as the kernel granted it (getsockopt
-- reports twice what it holds for data).
runRcvBuf :: Run -> Int
runRcvBuf = rRcvBuf

runDrops :: Run -> Maybe Drops
runDrops = rDrops

runApp :: Run -> IO (Maybe App)
runApp = readIORef . rApp

-- | The longest gap between two turns of the run's loop, in
-- nanoseconds: how late an entry point could have been.
runLongestTurn :: Run -> IO Word64
runLongestTurn = readIORef . rTurn

-- | A command to the application, from a stop predicate; what it
-- answers is fed.
appCommand :: Run -> Command -> IO ()
appCommand r c = feedApp r (Command c)

-- | An event to the application, and each input it answers with fed
-- at once, its own entry point, as the harness's 'feedInputs' does.
feedApp :: Run -> Event -> IO ()
feedApp r ev = do
  ma <- readIORef (rApp r)
  forM_ ma $ \a -> do
    let (a', is) = step ev a
    writeIORef (rApp r) (Just a')
    forM_ is $ \i -> withShell r $ \sh -> do
      now <- now'
      input sh now i >>= entryPoint r now

runShell :: Run -> IO (Maybe Shell)
runShell = readIORef . rShell

runOutputs :: Run -> IO [Output]
runOutputs r = reverse <$> readIORef (rOuts r)

runDgrams :: Run -> IO [Dgram]
runDgrams r = reverse <$> readIORef (rDgrams r)

-- | The newest datagram's record.
runNewest :: Run -> IO (Maybe Dgram)
runNewest r = listToMaybe <$> readIORef (rDgrams r)

runLogDir :: Run -> FilePath
runLogDir = rLogDir

-- | When our connection ended: the time of the entry point that output
-- 'Closed'.
runEnded :: Run -> IO (Maybe Time)
runEnded = readIORef . rEnded

-- | Our application closes now (part 4c): for a stop predicate, once its
-- condition holds. What it sends is recorded and sent like any entry
-- point's.
shutdownNow :: Run -> Word64 -> ByteString -> IO ()
shutdownNow r code phrase = withShell r $ \sh -> do
  now <- now'
  input sh now (Shutdown code phrase) >>= entryPoint r now

-- | An input now, from a stop predicate (part 6: a Probe).
inputNow :: Run -> Input -> IO ()
inputNow r i = withShell r $ \sh -> do
  now <- now'
  input sh now i >>= entryPoint r now

now' :: IO Time
now' = Time <$> getMonotonicTimeNSec

problem :: Run -> String -> IO ()
problem r s = modifyIORef (rProblems r) (s :)

-- | A fresh directory for a run's logs.
logDirFor :: String -> IO FilePath
logDirFor name = do
  tmp <- getTemporaryDirectory
  t <- getMonotonicTimeNSec
  let d = tmp ++ "/hyperdrive-interop/" ++ name ++ "-" ++ show t
  createDirectoryIfMissing True d
  pure d

-- | A run's socket, its receive buffer asked to be 4 MiB: the kernel
-- clamps it to net.core.rmem_max, silently, so what it granted is read
-- back and reported (Fable's plan review, M3). Its datagrams have the
-- don't-fragment bit, which path MTU probes need (step 4, part 4e-iii).
newRun :: RunOpts -> Role' -> String -> IO Run
newRun opts role name = do
  (sock, port, rcvbuf) <- newSocket
  dir <- logDirFor name
  Run role <$> newIORef [sock] <*> pure (Address (IPv4 0x7f000001) (fromIntegral port)) <*> newIORef Nothing <*> newIORef Nothing
    <*> newIORef Nothing <*> newIORef [] <*> newIORef [] <*> newIORef Nothing <*> newIORef M.empty
    <*> newIORef M.empty <*> newIORef 0 <*> newIORef [] <*> newIORef [] <*> newIORef Nothing <*> newIORef Nothing <*> newIORef [] <*> pure dir
    <*> newIORef (roApp opts) <*> pure (roLimitMs opts) <*> pure rcvbuf <*> newIORef 0
    <*> pure (roDrops opts) <*> newIORef (let s = maybe 0 drSeed (roDrops opts) in (newLinkWay noFaults (2 * s), newLinkWay noFaults (2 * s + 1)))
    <*> newFeed (csInitialRtt (interopSettings q13))

-- | A socket on 127.0.0.1, its port, and its receive buffer as granted.
newSocket :: IO (Socket, PortNumber, Int)
newSocket = do
  sock <- socket AF_INET Datagram defaultProtocol
  setSocketOption sock RecvBuffer (4 * 1024 * 1024)
  rcvbuf <- getSocketOption sock RecvBuffer
  -- Linux's numbers: IPPROTO_IP, IP_MTU_DISCOVER and IP_PMTUDISC_PROBE,
  -- the bit set and the kernel's own path MTU not consulted
  when (os == "linux") $ setSocketOption sock (SockOpt 0 10) 3
  bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  SockAddrInet port _ <- getSocketName sock
  pure (sock, port, rcvbuf)

-- | From now on our datagrams go from another port, as after a NAT
-- forgets us: our core is not told, and keeps the address it had. The
-- old socket is still read, so that nothing on its way there is lost and
-- the loss witnesses hold.
rebind :: Run -> IO ()
rebind r = do
  (sock, _, _) <- newSocket
  modifyIORef (rSocks r) (sock :)

-- | The ports our datagrams have gone from, the one in use first; while
-- the sockets are open.
runPorts :: Run -> IO [Int]
runPorts r = readIORef (rSocks r) >>= mapM (fmap fromIntegral . socketPort)

-- | From our socket of the moment.
sendTo' :: Run -> Address -> ByteString -> IO ()
sendTo' r to d = readIORef (rSocks r) >>= \ss -> case ss of
  sock : _ -> () <$ NB.sendTo sock d (sockAddrOf to)
  [] -> problem r "no socket"

addressOf :: SockAddr -> IO Address
addressOf a = case a of
  SockAddrInet port h -> let (b1, b2, b3, b4) = hostAddressToTuple h
                         in pure (Address (IPv4 (ip b1 b2 b3 b4)) (fromIntegral port))
  _ -> fail ("not IPv4: " ++ show a)
  where
    ip b1 b2 b3 b4 = foldl (\acc b -> acc `shiftL` 8 .|. fromIntegral b) 0 [b1, b2, b3, b4]

sockAddrOf :: Address -> SockAddr
sockAddrOf (Address ip port) = SockAddrInet (fromIntegral port) $ case ip of
  IPv4 w -> let b k = fromIntegral (w `shiftR` k) in tupleToHostAddress (b 24, b 16, b 8, b 0)
  IPv6 _ _ -> error "not IPv4"

pathFor :: Run -> SockAddr -> IO PathInfo
pathFor r a = PathInfo (rLocal r) <$> addressOf a

initialKeys :: ByteString -> IO (PacketKeys, PacketKeys)
initialKeys d = do
  (cs, ss) <- initialSecrets d
  ck <- maybe (fail "Initial keys") pure =<< newPacketKeys AES128GCM cs
  sk <- maybe (fail "Initial keys") pure =<< newPacketKeys AES128GCM ss
  pure (ck, sk)

-- | Our server: starts aioquic's client at our port, waits for its
-- first datagram, then runs until @stop@ says so or 10 s pass.
runServer :: String -> ShellConfig -> (FilePath -> Int -> IO Peer) -> (Peer -> Run -> IO Bool) -> IO (Run, Peer)
runServer = runServerWith defaultRunOpts

-- | With an application and a time limit.
runServerWith :: RunOpts -> String -> ShellConfig -> (FilePath -> Int -> IO Peer) -> (Peer -> Run -> IO Bool) -> IO (Run, Peer)
runServerWith opts name sc0 startIt stop = do
  r <- newRun opts OurServer name
  let sc = withStepObserver (feedObserver (rFeed r)) sc0
  let Address _ port = rLocal r
  peer <- startIt (rLogDir r) (fromIntegral port)
  let settings = defaultEndpointSettings { esAdmission = (esAdmission defaultEndpointSettings) { alwaysRetry = roRetry opts } }
  es <- newEndpointShell settings =<< now'
  (\r' -> (r', peer)) <$> loop r (stop peer) (\now from d -> do
    -- the first datagram makes the connection; 'received' then gives the
    -- endpoint the same one again, to be routed like any other. With
    -- 'roRetry' the first draws a Retry, and the next, with its token,
    -- makes the connection, whose Initial keys come from the ID the
    -- Retry gave (RFC 9001 Section 5.2)
    path <- pathFor r from
    answers <- datagram es now path d
    case answers of
      [Begin h nc _] -> do
        let ConnectionId dcid = fromMaybe (ncOriginalDcid nc) (ncRetryScid nc)
        writeIORef (rInitial r) . Just =<< initialKeys dcid
        (sh, sent) <- newServer sc now nc
        writeIORef (rShell r) (Just sh)
        writeIORef (rEndpoint r) (Just (es, h))
        entryPoint r now sent
      [Reply to reply] | roRetry opts, to == path -> do
        n <- readIORef (rEntry r)
        modifyIORef (rDgrams r) ([ Dgram w now n x [] 0 [] False (pathRemote path) | (w, x) <- [(Out, reply), (In, d)] ] ++)
        sendTo' r (pathRemote to) reply
      _ -> fail ("aioquic's first datagram, at the endpoint: " ++ take 200 (show answers)))

-- | Our client: starts aioquic's server, then connects to its port.
runClient :: String -> ShellConfig -> (FilePath -> IO Peer) -> (Peer -> Run -> IO Bool) -> IO (Run, Peer)
runClient = runClientWith defaultRunOpts

-- | With an application and a time limit.
runClientWith :: RunOpts -> String -> ShellConfig -> (FilePath -> IO Peer) -> (Peer -> Run -> IO Bool) -> IO (Run, Peer)
runClientWith opts name cc0 startIt stop = do
  r <- newRun opts OurClient name
  let cc = withStepObserver (feedObserver (rFeed r)) cc0
  peer <- startIt (rLogDir r)
  port <- peerPort peer
  let server = SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1))
  path <- pathFor r server
  dcid <- randomBytes 8
  scid <- randomBytes 8
  spin <- randomBit
  writeIORef (rInitial r) . Just =<< initialKeys dcid
  now <- now'
  res <- newClient cc now (ClientStart path (ConnectionId dcid) (ConnectionId scid) "localhost" spin B.empty)
  case res of
    Left e -> fail e
    Right (sh, sent) -> do
      writeIORef (rShell r) (Just sh)
      entryPoint r now sent
  (\r' -> (r', peer)) <$> loop r (stop peer) (\_ _ _ -> fail "the client has a shell from the start")

-- | Waits for a datagram or the deadline, until @stop@ or the run's
-- limit (10 s unless set). The
-- first datagram from the peer goes to @first@ when there is no shell
-- yet (a server's), then to 'receive'.
loop :: Run -> (Run -> IO Bool) -> (Time -> SockAddr -> ByteString -> IO ()) -> IO Run
loop r stop first = do
  t0 <- now'
  lastTurn <- newIORef t0
  let limit = addDuration t0 (milliseconds (rLimit r))
      go = do
        done <- stop r
        now <- now'
        Time before <- readIORef lastTurn
        let Time n0 = now
        writeIORef lastTurn now
        modifyIORef' (rTurn r) (max (n0 - min n0 before))
        if done then pure () else if now >= limit then problem r ("the " ++ show (rLimit r `div` 1000) ++ " s limit") else do
          dl <- readIORef (rDeadline r)
          let Time n = now
              waitUs = case dl of
                Just (Time t) | t > n -> fromIntegral ((t - n) `div` 1000)
                              | otherwise -> 0
                Nothing -> 20000
          -- at most 20 ms at a time, so that stop and the limit are seen
          got <- recvAny r (min 20000 waitUs)
          now2 <- now'
          case got of
            Just (d, from) -> do
              sh <- readIORef (rShell r)
              when (isNothing sh) (first now2 from d)
              received r now2 from d
            Nothing -> pure ()
          -- a deadline that has passed fires at once (review S4)
          dl2 <- readIORef (rDeadline r)
          case dl2 of
            Just t | t <= now2 -> do
              writeIORef (rDeadline r) Nothing
              withShell r $ \sh -> input sh now2 Timeout >>= entryPoint r now2
            _ -> pure ()
          go
  go
  pure r

-- | A datagram, or none within this many microseconds. Only the wait
-- for the socket to be readable is under 'timeout': a timeout delivered
-- as 'NB.recvFrom' returns would lose the datagram it had taken from
-- the kernel (network imports recvfrom unsafe, so the exception lands
-- after the syscall, as the address and the ByteString are built),
-- which part 3d-iii's first runs showed as one of aioquic's packets
-- missing, and declared lost by aioquic, about one run in 30. Once the
-- socket is readable the read does not block: the socket is ours
-- alone, loopback corrupts nothing for the kernel to drop between the
-- wait and the read, and an unconnected UDP socket reports no ICMP
-- error there. With 0 microseconds (a deadline already passed) nothing
-- is read this turn: 'timeout' 0 does not run the wait, and the
-- datagram waits for the next.
recvWithin :: Socket -> Int -> IO (Maybe (ByteString, SockAddr))
recvWithin sock us = do
  ready <- withFdSocket sock $ \fd -> timeout us (threadWaitRead (Fd fd))
  case ready of
    Nothing -> pure Nothing
    Just () -> Just <$> NB.recvFrom sock 65536

-- | The same on whichever of our sockets has one. aioquic sends to the
-- address its last packet with anything but probing frames came from, so
-- whatever waits at an older port was sent before anything at a newer,
-- and is read first. Never more than 1 ms at the newest, as something may
-- come to the others meanwhile.
recvAny :: Run -> Int -> IO (Maybe (ByteString, SockAddr))
recvAny r us = readIORef (rSocks r) >>= \ss -> case ss of
  [] -> pure Nothing
  [sock] -> recvWithin sock us
  sock : old -> do
    left <- firstOf (reverse old)
    if isJust left then pure left else do
      ready <- withFdSocket sock $ \fd -> timeout (min 1000 us) (threadWaitRead (Fd fd))
      case ready of
        Nothing -> pure Nothing
        Just () -> firstOf (reverse old) >>= maybe (Just <$> NB.recvFrom sock 65536) (pure . Just)
  where
    firstOf socks = case socks of
      [] -> pure Nothing
      s : more -> do
        there <- withFdSocket s $ \fd -> recvNow fd nullPtr 0 (if os == "linux" then 0x42 else 2)
        if there < 0 then firstOf more else Just <$> NB.recvFrom s 65536

-- | recv(2). With MSG_PEEK, 2, and no octets asked for it says whether a
-- datagram is there now: -1 if none. network's sockets do not block;
-- Linux's MSG_DONTWAIT, 0x40, says so again, as one that did would hang
-- the runtime here. A short wait under 'timeout' instead can end before the runtime has looked, and
-- on a loaded machine run 28 then took the new port's datagrams first.
foreign import ccall unsafe "recv" recvNow :: CInt -> Ptr () -> CSize -> CInt -> IO CSsize

withShell :: Run -> (Shell -> IO ()) -> IO ()
withShell r act = readIORef (rShell r) >>= maybe (pure ()) act

-- | Whether to drop a datagram, given our connection and the packets
-- read from it ('Drops'). One with a close is never dropped.
drops :: Run -> Way -> Time -> Conn -> [Pkt] -> Int -> IO Bool
drops r way now c pkts size = do
  app <- readIORef (rApp r)
  case rDrops r of
    Just dr | connState c == Confirmed, not (null pkts), all plain pkts -> do
      (out, inn) <- readIORef (rLoss r)
      let f = noFaults { faLoss = LossRate (drRate dr) }
          (fate, w) = cross f now size (if way == Out then out else inn)
      writeIORef (rLoss r) (if way == Out then (w, inn) else (out, w))
      -- asked last: whether every echo is whole takes long to say
      pure (fate == Lost && maybe True (not . drDone dr) app)
    _ -> pure False
  where
    plain p = pkLevel p == ApplicationSpace && maybe False (not . any isClose) (pkFrames p)
    isClose f = case f of
      ConnectionClose {} -> True
      _ -> False

-- | A datagram that the endpoint, if there is one, gives to our
-- connection. Once that has ended, it answers for itself.
routed :: Run -> Time -> SockAddr -> ByteString -> IO () -> IO ()
routed r now from d act = readIORef (rEndpoint r) >>= \e -> case e of
  Nothing -> act
  Just (es, ours) -> do
    path <- pathFor r from
    answers <- datagram es now path d
    ended <- isJust <$> readIORef (rEnded r)
    closing <- any (>= Closing) . take 1 <$> readIORef (rStates r)
    case answers of
      [Deliver h p d'] | h == ours, p == path, d' == d -> act
      [Reply to reply] | ended -> sendTo' r (pathRemote to) reply
      -- a stand-in answers for a connection that closes
      [AnswerClose h to close] | h == ours -> do
        mine <- maybe (pure Nothing) sealedClose =<< runShell r
        when (Just close /= mine) $ problem r "the stand-in answers with something other than our close"
        sendTo' r (pathRemote to) close
      [Ignored _] | ended || closing -> pure ()
      _ -> problem r ("the endpoint, with a datagram from aioquic: " ++ take 200 (show answers))

-- | A datagram from the peer: read back with the keys before 'receive'
-- and, for what that could not read, after it. One the driver drops is
-- recorded and goes no further.
received :: Run -> Time -> SockAddr -> ByteString -> IO ()
received r now from d = routed r now from d $ withShell r $ \sh -> do
  c0 <- shellConn sh
  before <- readBack r True In sh c0 d
  gone <- drops r In now c0 (fst before) (B.length d)
  n <- readIORef (rEntry r)
  peer <- addressOf from
  if gone then modifyIORef (rDgrams r) (Dgram In now n d (fst before) (snd before) [] True peer :)
          else taken r now from d sh n c0 before

-- | One the driver lets through.
taken :: Run -> Time -> SockAddr -> ByteString -> Shell -> Int -> Conn -> ([Pkt], Int) -> IO ()
taken r now from d sh n c0 before = do
  path <- pathFor r from
  sent <- receive sh now path d
  c1 <- shellConn sh
  after <- readBack r False In sh c1 d
  let (pkts, pad) = merge before after
  discarded <- readIORef (rDiscarded r)
  -- once we are closing, a level we never had keys for stays unread
  -- (part 4c review E2)
  unless (connState c0 >= Closing) $
    forM_ pkts $ \p -> when (isNothing (pkFrames p) && not (pkLevel p `M.member` discarded)) $
      problem r ("a packet from aioquic not read: " ++ show (pkLevel p))
  modifyIORef (rDgrams r) (Dgram In now n d pkts pad (S.receivedRanges (connSpace ApplicationSpace c1)) False (pathRemote path) :)
  entryPoint r now sent
  where
    merge (ps, pad) (qs, _) = (zipWith (\p q -> if isNothing (pkFrames p) then q else p) ps qs, pad)

-- | What an entry point gave back: its datagrams read back and sent,
-- its outputs kept, its deadline, and the invariants.
entryPoint :: Run -> Time -> Sent -> IO ()
entryPoint r now (dgrams, outs) = withShell r $ \sh -> do
  n <- atomicModifyIORef' (rEntry r) (\k -> (k + 1, k))
  c <- shellConn sh
  -- the first 1-RTT write key's secret, while the key is live: a
  -- packet sealed just before an update is read back after its key is
  -- freed, with keys derived from it (part 6)
  kept <- readIORef (rSecrets r)
  when (null kept && K.writeGeneration (connKeys c) == 0) $
    forM_ (K.writeKey ApplicationSpace (connKeys c)) $ \(k, _) -> keyFor sh k >>= mapM_ (\ks -> do
      secret <- packetKeysSecret ks
      writeIORef (rSecrets r) [secret])
  modifyIORef (rStates r) (connState c :)
  modifyIORef (rOuts r) (reverse outs ++)
  when (any isClosed outs) $ writeIORef (rEnded r) (Just now)
  -- the entry's last Deadline is the timer; none, no timer
  writeIORef (rDeadline r) $ case [ t | Deadline t <- outs ] of
    [] -> Nothing
    ts -> Just (last ts)
  closedBefore <- isJust <$> readIORef (rClose r)
  forM_ [ d | SealClose d <- outs ] $ \d -> writeIORef (rClose r) (Just (d, False))
  sealedBytes <- sealedClose sh
  forM_ dgrams $ \(Outgoing path d _) -> do
    (pkts, pad) <- if Just d == sealedBytes then (\ps -> (ps, 0)) <$> closeBack r
                   else do
                     when closedBefore $ problem r "we sent something other than our close after closing"
                     readBack r True Out sh c d
    when (pad > 0) $ problem r ("we sent " ++ show pad ++ " octets after our last packet")
    secrets <- length <$> readIORef (rSecrets r)
    forM_ pkts $ \p -> when (isNothing (pkFrames p)) $ problem r ("a packet of ours not read: " ++ show (pkLevel p)
      ++ " (entry " ++ show n ++ ", " ++ show (connState c) ++ ", write generation " ++ show (K.writeGeneration (connKeys c))
      ++ ", " ++ show secrets ++ " secrets, outputs " ++ show [ o | o <- outs, isKeyOutput o ] ++ ")")
    discarded <- readIORef (rDiscarded r)
    forM_ pkts $ \p -> forM_ (M.lookup (pkLevel p) discarded) $ \k -> when (k < n) $
      problem r ("sent at " ++ show (pkLevel p) ++ " after discarding its keys")
    let initials = [ p | p <- pkts, pkLevel p == InitialSpace ]
        eliciting = any (any S.isAckEliciting . fromMaybe [] . pkFrames) initials
    when (not (null initials) && B.length d < 1200 && (rRole r == OurClient || eliciting)) $
      problem r ("an Initial in " ++ show (B.length d) ++ " octets")
    gone <- drops r Out now c pkts (B.length d)
    modifyIORef (rDgrams r) (Dgram Out now n d pkts 0 [] gone (pathRemote path) :)
    unless gone $ sendTo' r (pathRemote path) d
  forM_ (connDiscarded c) $ \lvl -> modifyIORef (rDiscarded r) (M.insertWith (\_ old -> old) lvl n)
  -- the application last, so that what it answers, each its own entry
  -- point, is recorded and sent after this entry's datagrams, and its
  -- last deadline is the timer; nothing once we have ended (Fable's
  -- plan review, M1)
  ended <- isJust <$> readIORef (rEnded r)
  unless ended $ feedApp r (Outputs outs)
  -- what is for the endpoint; a client's IDs, which none gives, at random
  endpoint <- readIORef (rEndpoint r)
  forM_ [ ev | ToEndpoint ev <- outs ] $ \ev -> case (endpoint, ev) of
    (Just (es, ours), _) -> connectionEvent es now ours ev >>= mapM_ (\a -> case a of
      Tell h i | h == ours -> inputNow r i
      _ -> problem r ("the endpoint, told " ++ show ev ++ ": " ++ take 200 (show a)))
    (Nothing, WantIds k) -> do
      ids <- replicateM k ((,) <$> (ConnectionId <$> randomBytes 8) <*> (ResetToken <$> randomBytes 16))
      inputNow r (LocalIds ids)
    _ -> pure ()

-- | Our close, read from what the core built: its write keys went in the
-- entry that sealed it. Its packet numbers are new the first time, and
-- the same octets after (RFC 9000 Section 10.2.1; part 4 review C8).
closeBack :: Run -> IO [Pkt]
closeBack r = do
  cl <- readIORef (rClose r)
  case cl of
    Nothing -> problem r "we sent a close we never built" >> pure []
    Just (OutDatagram ps, gone) -> do
      writeIORef (rClose r) (Just (OutDatagram ps, True))
      forM ps $ \p -> do
        let (lvl, ty) = levelOfHeader (B.head (outHeader p))
            pn = outNumber p
        unless gone $ do
          largest <- M.lookup (Out, lvl) <$> readIORef (rLargest r)
          forM_ largest $ \prev -> when (pn <= prev) $
            problem r ("we closed at " ++ show lvl ++ " with packet " ++ show pn ++ " after " ++ show prev)
          modifyIORef (rLargest r) (M.insertWith max (Out, lvl) pn)
        pure (Pkt lvl (Just pn) (either (const Nothing) Just (decodeFrames ty (outPayload p))))

isClosed :: Output -> Bool
isClosed o = case o of
  Closed _ -> True
  _ -> False

-- | A datagram's packets read with the keys of the side that sent it
-- (for 'Out', our write keys; for 'In', our read keys), and the
-- octets of zero padding after the last packet (review E2). A second
-- reading of a datagram (@first@ False) reports nothing and leaves the
-- Initial keys as they are.
readBack :: Run -> Bool -> Way -> Shell -> Conn -> ByteString -> IO ([Pkt], Int)
readBack r first way sh c d = do
  let readSecrets = readSecretsWith r d (K.writeGeneration (connKeys c))
  initial <- readIORef (rInitial r)
  let ourWrite = (rRole r == OurClient) == (way == Out)   -- the client's Initial key
      parsed = parseDatagram 8 d
  pkts <- forM parsed $ \(i, p') -> case p' of
    Parsed p | Just lvl <- levelOf (packetType p) -> do
      keys <- case lvl of
        InitialSpace -> pure ((if ourWrite then fst else snd) <$> initial)
        _ -> case (if way == Out then fst <$> K.writeKey lvl (connKeys c) else K.maskKey lvl (connKeys c)) of
          Just k -> keyFor sh k
          Nothing -> pure Nothing
      case keys of
        Nothing -> pure (Just (Pkt lvl Nothing Nothing))
        Just ks -> do
          largest <- M.lookup (way, lvl) <$> readIORef (rLargest r)
          o <- openCopy ks largest d i p >>= \o0 -> case o0 of
            Nothing | way == Out, lvl == ApplicationSpace -> readSecrets largest i p
            _ -> pure o0
          case o of
            Nothing -> pure (Just (Pkt lvl Nothing Nothing))
            Just (pn, fs) -> do
              when (first && way == Out) $ forM_ largest $ \prev -> when (pn <= prev) $
                problem r ("we sent " ++ show lvl ++ " packet " ++ show pn ++ " after " ++ show prev)
              modifyIORef (rLargest r) (M.insertWith max (way, lvl) pn)
              pure (Just (Pkt lvl (Just pn) (Just fs)))
    Parsed p | packetType p == Retry -> do
      -- a Retry: the Initial keys from now on come from its Source
      -- Connection ID (RFC 9001 Section 5.2)
      when first $ writeIORef (rInitial r) . Just =<< initialKeys (packetScid p)
      pure Nothing
    Discarded FixedBitZero | B.all (== 0) (B.drop i d) -> pure Nothing
    other -> do
      when first $ problem r ("a datagram " ++ show way ++ " with " ++ show other)
      pure Nothing
  let pad = case [ i | (i, Discarded FixedBitZero) <- parsed, B.all (== 0) (B.drop i d) ] of
        i : _ -> B.length d - i
        [] -> 0
  pure ([ p | Just p <- pkts ], pad)
  where
    levelOf t = case t of
      Initial -> Just InitialSpace
      Handshake -> Just HandshakeSpace
      OneRtt -> Just ApplicationSpace
      _ -> Nothing

-- | A 1-RTT packet of ours its sender's current key does not open:
-- read with the generation before the current one, the only one a
-- packet of the entry can have been sealed with (an entry updates at
-- most once; Fable's review of the build, finding 4). That generation
-- is derived from the first's secret as the shell derives it, so that
-- it keeps the first's header-protection key (RFC 9001 Section 6.1).
readSecretsWith :: Run -> ByteString -> Word64 -> Maybe Word64 -> Int -> Packet -> IO (Maybe (Word64, [Frame]))
readSecretsWith r d current largest i p = readIORef (rSecrets r) >>= \kept -> case kept of
  [secret] | current > 0 -> firstOf [ s | s <- [minBound .. maxBound], (B.length secret == 48) == (s == AES256GCM) ] secret
  _ -> pure Nothing
  where
    firstOf [] _ = pure Nothing
    firstOf (s : ss) secret = newPacketKeys s secret >>= \mk -> case mk of
      Nothing -> firstOf ss secret
      Just ks -> walk (current - 1) ks >>= maybe (firstOf ss secret) (pure . Just)
    -- forward to the generation, then that one alone is tried
    walk 0 ks = do
      o <- openCopy ks largest d i p
      freePacketKeys ks
      pure o
    walk n ks = do
      next <- nextPacketKeys ks
      freePacketKeys ks
      maybe (pure Nothing) (walk (n - 1)) next

isKeyOutput :: Output -> Bool
isKeyOutput o = case o of
  KeysDiscard _ -> True
  DeriveNextKeys _ -> True
  Closed _ -> True
  _ -> False

-- | Our connection's state after each entry point, in order.
runStates :: Run -> IO [State]
runStates r = reverse <$> readIORef (rStates r)

-- | The packets of ours declared lost, of any level.
ourLost :: Run -> IO [Word64]
ourLost r = map (fromIntegral . snd) <$> feedLost (rFeed r)

runProblems :: Run -> IO [String]
runProblems r = do
  ps <- reverse <$> readIORef (rProblems r)
  model <- feedProblems (rFeed r)
  counts <- feedCounts (rFeed r)
  states <- runStates r
  ds <- runDgrams r
  pure (ps ++ [ p | rRole r == OurServer, p <- addressProblems ds ++ misdirected ds ++ sharedIds ds ] ++ model ++ [ "RFC 9002 Appendix A compared no step of ours" | cSteps counts == 0 ]
           ++ [ "RFC 9002 Appendix A met no RTT sample in a confirmed connection" | Confirmed `elem` states, cSamples counts == 0 ])

-- | Ends a run: the peer waited for (up to 5 s), the socket closed; if
-- our connection has not ended, Shutdown and its timers run to the end,
-- what it would send going nowhere; the keys left in our table after
-- that and closeShell.
finish :: Run -> Peer -> IO Int
finish r peer = do
  let wait n = do
        e <- readIORef (pEnded peer)
        unless (e || n <= (0 :: Int)) (threadDelay 10000 >> wait (n - 1))
  wait 500
  _ <- getProcessExitCode (pProc peer)
  terminateProcess (pProc peer)
  mapM_ close =<< readIORef (rSocks r)
  mapM_ (closeEndpointShell . fst) =<< readIORef (rEndpoint r)
  sh <- readIORef (rShell r)
  case sh of
    Nothing -> pure 0
    Just s -> do
      let toEnd :: Int -> [Output] -> IO ()
          toEnd n outs = do
            c <- shellConn s
            unless (connState c == Ended || n <= 0) $ case [ t | Deadline t <- outs ] of
              [] -> pure ()
              ts -> do
                Time due <- pure (last ts)
                Time t <- now'
                when (due > t) $ threadDelay (fromIntegral ((due - t) `div` 1000))
                now <- now'
                (_, outs') <- input s now Timeout
                toEnd (n - 1) outs'
      now <- now'
      (_, outs) <- input s now (Shutdown 0 B.empty)
      toEnd 10 outs
      live <- liveKeys s
      closeShell s
      pure live

------------------------------------------------------------------------
-- What a run's records show (part 3d-iii)

-- | Ranges, merged, for membership.
newtype Covered = Covered (M.Map Word64 Word64)

covering :: [(Word64, Word64)] -> Covered
covering rs = Covered (M.fromList (merge (sortOn fst rs)))
  where
    merge ((a, b) : (c, d) : rest)
      | c <= b + 1 = merge ((a, max b d) : rest)
      | otherwise = (a, b) : merge ((c, d) : rest)
    merge xs = xs

covers :: Covered -> Word64 -> Bool
covers (Covered m) n = maybe False (\(_, b) -> n <= b) (M.lookupLE n m)

coversAll :: Covered -> Word64 -> Word64 -> Bool
coversAll (Covered m) a z = maybe False (\(_, b) -> z <= b) (M.lookupLE a m)

-- | The 1-RTT ACK ranges in the datagrams one way.
ackedBy :: Way -> [Dgram] -> Covered
ackedBy w ds = covering [ rg | d <- ds, dWay d == w, Pkt ApplicationSpace _ (Just fs) <- dPkts d, Ack { ackRanges = rs } <- fs, rg <- rs ]

-- | Our ack-eliciting 1-RTT packets no packet of aioquic's acknowledges,
-- with their frames: the witness that every one of ours arrived. A
-- close is not ack-eliciting, nor is a packet of ACKs alone.
unacknowledged :: [Dgram] -> [(Word64, [Frame])]
unacknowledged ds =
  let acked = ackedBy In ds
  in [ (pn, fs) | d <- ds, dWay d == Out, Pkt ApplicationSpace (Just pn) (Just fs) <- dPkts d
                , any S.isAckEliciting fs, not (covers acked pn) ]

-- | aioquic's ack-eliciting 1-RTT packets no packet of ours
-- acknowledges, of those received at least @allowance@ nanoseconds
-- before @until@. Our core owes an ACK for a lone ack-eliciting packet
-- 20 ms after receipt (csAckDelay), at once for two, and our close
-- carries none; the allowance is that timer and the loop's longest
-- turn, at least 40 ms ('ackAllowance'), so that a slow turn does not
-- read as an ACK fault of the core's (Fable's review of the build, L6;
-- its audit of part 3d, M5).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.2.1
-- # An endpoint MUST acknowledge all ack-eliciting Initial and Handshake
-- # packets immediately and all ack-eliciting 0-RTT and 1-RTT packets
-- # within its advertised max_ack_delay, with the following exception.
unacknowledgedTheirs :: Word64 -> Time -> [Dgram] -> [Word64]
unacknowledgedTheirs allowance (Time until') ds =
  let acked = ackedBy Out ds
  in [ pn | d <- ds, dWay d == In, let Time t = dTime d, t + allowance <= until'
          , Pkt ApplicationSpace (Just pn) (Just fs) <- dPkts d, any S.isAckEliciting fs, not (covers acked pn) ]

-- | The ACK timer (20 ms) and the loop's longest turn, at least 40 ms,
-- in nanoseconds.
ackAllowance :: Word64 -> Word64
ackAllowance longestTurn = max 40000000 (20000000 + longestTurn)

-- | The witness that every packet of aioquic's arrived: its one packet
-- number counter runs across all spaces (aioquic 1.3.0,
-- @QuicConnection._packet_number@), so the numbers missing between the
-- least and the greatest we read, less the packets we could not read
-- (at a level whose keys were gone, or not yet ours), were lost. Over
-- loopback, delivery is in order to one socket. An unread packet is
-- taken to lie inside the range; one at either end would hide a lost
-- packet, which the stream runs cannot reach (their unread packets are
-- Handshake stragglers, long before the end; Fable's review of the
-- build, L5).
theirMissing :: [Dgram] -> Int
theirMissing ds = max 0 (length (theirGaps ds) - length [ () | d <- ds, dWay d == In, Pkt _ Nothing _ <- dPkts d ])

-- | The packet numbers between the least and the greatest of aioquic's
-- that we read and are not among them.
theirGaps :: [Dgram] -> [Word64]
theirGaps ds =
  let known = Set.toAscList (Set.fromList [ n | d <- ds, dWay d == In, Pkt _ (Just n) _ <- dPkts d ])
  in concat (zipWith (\a b -> [a + 1 .. b - 1]) known (drop 1 known))

-- | The datagrams the driver did not drop.
delivered :: [Dgram] -> [Dgram]
delivered = filter (not . dDropped)

-- | The packets the driver dropped one way, with their frames.
droppedPackets :: Way -> [Dgram] -> [(Word64, [Frame])]
droppedPackets w ds = [ (pn, fs) | d <- ds, dWay d == w, dDropped d, Pkt _ (Just pn) (Just fs) <- dPkts d ]

-- | What our dropped packets carried that did not go again: that no
-- packet carries whose first acknowledgement came to us after the drop
-- (part 4d-iv; Fable's review of 4d's plan, G10). A copy acknowledged
-- before the drop does not count. One sent before it and acknowledged
-- after does: a PTO's probe repeats a packet whose ACK was dropped, and
-- that probe dropped in turn, the ACK of the first settles both. Each
-- STREAM range and fin, unless we reset the stream; each
-- limit, or a later one, a stream's unless its final size reached us;
-- each RESET_STREAM; each STOP_SENDING, with the same exception; and
-- HANDSHAKE_DONE. The BLOCKED frames go again only while they are true,
-- and are not asked for. NEW_CONNECTION_ID, RETIRE_CONNECTION_ID and
-- NEW_TOKEN our core does not send yet; when it does (step 5), they go
-- again too, and belong above the last case of @again@.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # Instead, the information that might be carried in frames is
-- # sent again in new frames as needed.
notResent :: [Dgram] -> [(Word64, Frame)]
notResent ds = [ (pn, f) | (i, d) <- indexed, (pn, fs) <- droppedPackets Out [d]
                         , let again = goneAgain [ g | (k, gs) <- carried, k > i, g <- gs ], f <- fs, not (again f) ]
  where
    indexed = zip [0 :: Int ..] ds
    sent = [ (pn, fs) | d <- ds, dWay d == Out, Pkt ApplicationSpace (Just pn) (Just fs) <- dPkts d ]
    -- each packet of ours acknowledged: where in the records that first
    -- reached us, and its frames
    carried = [ (k, fs) | (pn, fs) <- sent, Just k <- [M.lookup pn firstAcked] ]
    firstAcked = snd (foldl' ackIn (Set.fromList (map fst sent), M.empty)
      [ (k, rg) | (k, d) <- indexed, dWay d == In, not (dDropped d), Pkt ApplicationSpace _ (Just fs) <- dPkts d, Ack { ackRanges = rs } <- fs, rg <- rs ])
    ackIn (left, m) (k, (a, b)) =
      let (below, rest) = Set.partition (< a) left
          (now, above) = Set.partition (<= b) rest
      in (Set.union below above, foldl' (\m' pn -> M.insert pn k m') m (Set.toList now))
    reset = Set.fromList [ sid | d <- ds, dWay d == Out, p <- dPkts d, ResetStream sid _ _ <- fromMaybe [] (pkFrames p) ]
    final = Set.fromList (concat [ [ sid | Stream sid _ _ True <- fs ] ++ [ sid | ResetStream sid _ _ <- fs ]
                                 | d <- delivered ds, dWay d == In, p <- dPkts d, Just fs <- [pkFrames p] ])
    size = fromIntegral . B.length
    goneAgain ours = \f -> case f of
      Stream sid off x fin -> Set.member sid reset
        || ((B.null x || maybe False (\c -> coversAll c off (off + size x - 1)) (M.lookup sid ranges)) && (not fin || Set.member sid fins))
      MaxData v -> or [ w >= v | MaxData w <- ours ]
      MaxStreamData sid v -> Set.member sid final || or [ w >= v | MaxStreamData s w <- ours, s == sid ]
      MaxStreams k v -> or [ w >= v | MaxStreams k' w <- ours, k' == k ]
      ResetStream {} -> f `elem` ours
      F.StopSending sid _ -> Set.member sid final || f `elem` ours
      HandshakeDone -> f `elem` ours
      _ -> True
      where
        ranges = M.map covering (M.fromListWith (++) [ (sid, [(off, off + size x - 1)]) | Stream sid off x _ <- ours, not (B.null x) ])
        fins = Set.fromList [ sid | Stream sid _ _ True <- ours ]

-- | Our 1-RTT ACKs whose delay, decoded with our exponent, is not the
-- time from their largest packet's arrival to their sending, to the
-- field's unit; and how many were looked at. The driver gives the core
-- the times it records, so nothing is allowed for its turns (part 3.4's
-- G4, part 4d-iv).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.2.5
-- # An endpoint measures the delays intentionally introduced between the
-- # time the packet with the largest packet number is received and the
-- # time an acknowledgment is sent.
ourAckDelays :: Word64 -> [Dgram] -> (Int, [String])
ourAckDelays scale ds = (length checked, concat checked)
  where
    arrivals = M.fromListWith min [ (pn, dTime d) | d <- delivered ds, dWay d == In, Pkt ApplicationSpace (Just pn) _ <- dPkts d ]
    unit = 2 ^ scale
    checked = [ [ "our ACK of " ++ show l ++ " says " ++ show (v * unit) ++ " us, held " ++ show held ++ " us" | held < v * unit || held >= (v + 1) * unit ]
              | d <- ds, dWay d == Out, Pkt ApplicationSpace _ (Just fs) <- dPkts d, Ack { ackLargest = l, ackDelay = v } <- fs
              , let held = maybe 0 (\t -> micros t (dTime d)) (M.lookup l arrivals) ]

-- | aioquic's 1-RTT ACKs, given its exponent and the delay it put in
-- each packet by its own account: our reading of the field is not that
-- delay, or it is more than the time from our sending the largest to
-- the ACK's arrival; and how many were looked at. Not equality: the
-- field is aioquic's delay in microseconds cut to a multiple of 8
-- (@int(delay * 1000000) >> 3@), while its account is the delay uncut,
-- rounded to a microsecond by scripts/aioquic-peer.
theirAckDelays :: Word64 -> M.Map Word64 Word64 -> [Dgram] -> (Int, [String])
theirAckDelays scale said ds = (length checked, concat checked)
  where
    sent = M.fromListWith min [ (pn, dTime d) | d <- ds, dWay d == Out, Pkt ApplicationSpace (Just pn) _ <- dPkts d ]
    unit = 2 ^ scale
    checked = [ [ "aioquic's ACK in " ++ show pn ++ " read as " ++ show (v * unit) ++ " us, by its account " ++ show us ++ ", at most " ++ show most
                | maybe True (\u -> u + 1 < v * unit || u > (v + 1) * unit) us || maybe True (v * unit >) most ]
              | d <- ds, dWay d == In, Pkt ApplicationSpace (Just pn) (Just fs) <- dPkts d, Ack { ackLargest = l, ackDelay = v } <- fs
              , let us = M.lookup pn said; most = (\t -> micros t (dTime d)) <$> M.lookup l sent ]

micros :: Time -> Time -> Word64
micros (Time a) (Time b) = (b - min a b) `div` 1000

-- | aioquic's 1-RTT packets of a PING with nothing else ack-eliciting:
-- its probes.
theirProbes :: [Dgram] -> Int
theirProbes ds = length
  [ () | d <- ds, dWay d == In, Pkt ApplicationSpace _ (Just fs) <- dPkts d
       , Ping `elem` fs, all (\f -> f == Ping || not (S.isAckEliciting f)) fs ]

-- | Our MAX_STREAM_DATA on a stream after aioquic's fin or RESET_STREAM
-- on it reached us: once the final size is known, none goes out (R8;
-- Fable's audit of part 3d, L5).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.3
-- # The receiver only sends MAX_STREAM_DATA frames in the "Recv" state.
raisesAfterFinal :: [Dgram] -> [String]
raisesAfterFinal = go Set.empty
  where
    go _ [] = []
    go known (d : ds) =
      let fs = [ f | p <- dPkts d, Just xs <- [pkFrames p], f <- xs ]
      in case dWay d of
           In -> go (foldr Set.insert known ([ sid | Stream sid _ _ True <- fs ] ++ [ sid | ResetStream sid _ _ <- fs ])) ds
           Out -> [ "our MAX_STREAM_DATA on stream " ++ show sid ++ " after its final size reached us" | MaxStreamData sid _ <- fs, Set.member sid known ]
                  ++ go known ds

-- | Both directions of a run held to the limits each side sent
-- (Harness's 'streamLimitProblems'): ours to aioquic's parameters, its
-- to ours. Given whether ours is the server, our parameters and
-- aioquic's.
wireProblems :: Bool -> TransportParameters -> TransportParameters -> [Dgram] -> [String]
wireProblems ourServer ours theirs ds =
  let (us, them) = if ourServer then (TheServer, TheClient) else (TheClient, TheServer)
      sent = [ (if dWay d == Out then us else them, dPkts d) | d <- ds ]
      (sp, cp) = if ourServer then (ours, theirs) else (theirs, ours)
  in streamLimitProblems sp cp sent

-- | Our server, at each of aioquic's addresses: never more than three
-- times what came from there until the address is validated. The first
-- one is by a Handshake packet from it that can be read or an Initial
-- with the token of a Retry of ours to it; any other by a PATH_RESPONSE, from wherever, to a
-- PATH_CHALLENGE sent there. Worked out from the datagrams alone (part
-- 5e-i).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8
-- # Therefore, after receiving packets from an address that is
-- # not yet validated, an endpoint MUST limit the amount of data it sends
-- # to the unvalidated address to three times the amount of data received
-- # from that address.
addressProblems :: [Dgram] -> [String]
addressProblems = go [] M.empty Set.empty M.empty . delivered'
  where
    -- one of aioquic's the driver dropped never reached our core
    delivered' = filter (\d -> dWay d == Out || not (dDropped d))
    go _ _ _ _ [] = []
    go retries sums valid asked (d : ds) =
      let at = dPeer d
          size = B.length (dBytes d)
          fs = concat [ x | p <- dPkts d, Just x <- [pkFrames p] ]
          tokens ty = [ (at, packetToken p) | (_, Parsed p) <- parseDatagram 8 (dBytes d), packetType p == ty, not (B.null (packetToken p)) ]
          (got, sent) = M.findWithDefault (0, 0) at sums
      in case dWay d of
           In -> let valid' = foldr Set.insert valid ([ at | any (`elem` retries) (tokens Initial) || or [ True | Pkt HandshakeSpace _ (Just _) <- dPkts d ] ]
                                                     ++ [ a | PathResponse x <- fs, Just a <- [M.lookup x asked] ])
                 in go retries (M.insert at (got + size, sent) sums) valid' asked ds
           Out -> [ show (sent + size) ++ " octets sent to " ++ show at ++ ", not validated, for " ++ show got ++ " received"
                  | not (Set.member at valid), sent + size > 3 * got ]
                  ++ go (tokens Retry ++ retries) (M.insert at (got, sent + size) sums) valid (foldr (\x -> M.insert x at) asked [ x | PathChallenge x <- fs ]) ds

-- | Our server's 1-RTT packets that went elsewhere than to the address
-- aioquic's highest-numbered non-probing packet had come from, with
-- anything but what validates an address (part 5e-i).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3
-- # If the recipient permits the migration, it MUST send subsequent
-- # packets to the new peer address
misdirected :: [Dgram] -> [String]
misdirected = go Nothing Nothing
  where
    go _ _ [] = []
    go at top (d : ds) =
      let pkts = [ (pn, fs) | Pkt ApplicationSpace (Just pn) (Just fs) <- dPkts d, not (all probing fs) ]
          newest = maximum (map fst pkts)
      in case dWay d of
           In | dDropped d || null pkts || Just newest <= top -> go at top ds
              | otherwise -> go (Just (dPeer d)) (Just newest) ds
           Out -> [ "packet " ++ show pn ++ " sent to " ++ show (dPeer d) ++ ", with aioquic at " ++ show a
                  | Just a <- [at], a /= dPeer d, (pn, _) <- pkts ] ++ go at top ds
    probing f = case f of
      PathChallenge _ -> True
      PathResponse _ -> True
      NewConnectionId {} -> True
      Padding _ -> True
      _ -> False

-- | Connection IDs of aioquic's that our server sent to at two of its
-- addresses, though no ID of ours came from both: one that did says that
-- aioquic did not move, its NAT did (part 5e-i).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.5
-- # Similarly, an endpoint MUST NOT reuse a connection ID when sending to
-- # more than one destination address.
sharedIds :: [Dgram] -> [String]
sharedIds ds =
  [ "one ID of aioquic's at " ++ show a ++ " and " ++ show b
  | (a, ours) <- M.toList (used Out), (b, others) <- M.toList (used Out), a < b
  , not (Set.disjoint ours others), Set.disjoint (from a) (from b) ]
  where
    used w = M.fromListWith Set.union [ (dPeer d, Set.singleton i) | d <- ds, dWay d == w, Just i <- [datagramId d] ]
    from a = M.findWithDefault Set.empty a (used In)

-- | The Destination Connection ID of a datagram that is one 1-RTT
-- packet: 8 octets, ours and aioquic's alike.
datagramId :: Dgram -> Maybe ByteString
datagramId d = case B.uncons (dBytes d) of
  Just (b, rest) | not (testBit b 7), testBit b 6 -> Just (B.take 8 rest)
  _ -> Nothing

randomBytes :: Int -> IO ByteString
randomBytes n = withBinaryFile "/dev/urandom" ReadMode (`B.hGet` n)

-- | The spin bit for a connection ID (RFC 9000 Section 17.4).
randomBit :: IO Bool
randomBit = odd . B.head <$> randomBytes 1
