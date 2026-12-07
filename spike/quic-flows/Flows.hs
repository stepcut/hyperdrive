{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# OPTIONS_GHC -Wall -Werror -Wno-orphans #-}
{- | Flow tests for the interfaces of docs/quic-design.md (order of work,
step 0; "The interface, checked").

The glue below is the real wiring: the dispatcher's handling of the
endpoint's outputs, the connection shell's walk of a datagram and its
performing of the core's outputs (as hyperdrive-quic-shell does them,
part 3.3d), the owner's handling of the rest and of HTTP/3's outputs.
The endpoint, the connection core and HTTP/3's step are scripted stubs,
and the shell's cryptography is stood in for: the spike checks the
wiring, not AWS-LC. Two mechanical checks:

* Every output type is consumed by a `case` with no catch-all pattern,
  compiled with -Werror, so an output nobody handles fails to compile.
* After the scenarios, every constructor of every input type must have
  been delivered by the glue at least once; one that never was has no
  producer, and the run fails.

Run from the repository root:

  nix develop -c runghc -idocs -ispike/quic-flows spike/quic-flows/Flows.hs
-}
module Main (main) where

import Control.Exception (SomeException, catch, throwIO, ErrorCall (..))
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString.Char8 as B
import Data.Data
import Data.IORef
import Data.List (sort)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import QuicInterface
import System.Exit (exitFailure)

------------------------------------------------------------------------
-- Data instances, for listing constructors

deriving instance Data Time
deriving instance Data Address
deriving instance Data IP
deriving instance Data PathInfo
deriving instance Data PathId
deriving instance Data ConnectionId
deriving instance Data ResetToken
deriving instance Data StreamId
deriving instance Data ErrorCode
deriving instance Data SpaceKind
deriving instance Data Priority
deriving instance Data KeyId
deriving instance Data Direction
deriving instance Data Generation
deriving instance Data Opening
deriving instance Data Discard
deriving instance Data TlsEvent
deriving instance Data OutPacket
deriving instance Data OutDatagram
deriving instance Data SendError
deriving instance Data DropReason
deriving instance Data CloseCode
deriving instance Data CloseReason
deriving instance Data ConnHandle
deriving instance Data IncomingId
deriving instance Data NewConn
deriving instance Data EndpointEvent
deriving instance Data TokenCheck
deriving instance Data StatelessReply
deriving instance Data DropCause
deriving instance Data Input
deriving instance Data Output
deriving instance Data EInput
deriving instance Data EOutput
deriving instance Data H3Input
deriving instance Data H3Output

------------------------------------------------------------------------
-- The world: queues instead of threads, so every run is deterministic

-- | A packet in the spike is a string: its first character says what
-- it is ('I', 'H', 'S' for 1-RTT, 'R' for a Retry), and a datagram's
-- packets are joined by '|'. One character is too short to sample.
data CoreStub = CoreStub
  { csStart  :: [Output]                               -- `newConn`'s
  , csStep   :: Input -> IO [Output]
  , csAdmit  :: B.ByteString -> IO Admit
  , csPlan   :: B.ByteString -> OpenPlan
  , csWanted :: IO Int
  , csParams :: B.ByteString
  }

newtype H3Stub = H3Stub { h3s :: H3Input -> IO [H3Output] }

data Owner = Owner
  { oCore      :: CoreStub
  , oH3        :: H3Stub
  , oHandler   :: H3Output -> IO [H3Input]
  , oInbox     :: IORef [OwnerMsg]
  , oDeadline  :: IORef (Maybe Time, Maybe Time)     -- QUIC's, HTTP/3's
  , oPaths     :: IORef (M.Map PathId PathInfo)
  , oActive    :: IORef (Maybe PathId)
  , oValidated :: IORef (S.Set PathId)
  , oAlive     :: IORef Bool
  , oReplays   :: IORef [(PathInfo, Time, B.ByteString)]   -- waiting for the datagram being read
  , oClose     :: IORef (Maybe B.ByteString)          -- our CONNECTION_CLOSE, sealed once
  }

data OwnerMsg = MDatagram PathInfo B.ByteString | MInput Input

data World = World
  { wTime     :: IORef Time
  , wLog      :: IORef [String]
  , wSeen     :: IORef (S.Set String)                -- input constructors delivered
  , wSocket   :: IORef [(PathInfo, B.ByteString)]     -- datagrams sent
  , wEInbox   :: IORef [EInput]                       -- the dispatcher's inbox
  , wOwners   :: IORef (M.Map ConnHandle Owner)
  , wEndpoint :: IORef (EInput -> IO [EOutput])
  , wCounts   :: IORef (M.Map String Int)
  , wFactory  :: NewConn -> IO Owner                  -- what the driver starts on EAccepted
  , wTls      :: Level -> B.ByteString -> IO [TlsEvent]
  , wSendMax  :: Int                                  -- larger datagrams fail with EMSGSIZE
  }

note :: World -> String -> IO ()
note w s = modifyIORef' (wLog w) (s :)

seen :: Data a => World -> String -> a -> IO ()
seen w ty x = modifyIORef' (wSeen w) (S.insert (ty ++ "." ++ showConstr (toConstr x)))

count :: World -> String -> IO ()
count w k = modifyIORef' (wCounts w) (M.insertWith (+) k 1)

------------------------------------------------------------------------
-- The connection shell's cryptography, stood in for, and the endpoint's
-- null shell

-- | What hyperdrive-quic-shell does with AWS-LC, as notes in the log.
data Crypto = Crypto
  { setTransportParameters :: B.ByteString -> IO ()
  , initialKeys  :: ConnectionId -> IO (KeyId, KeyId)
  , unmask       :: KeyId -> B.ByteString -> IO ()
  , open         :: KeyId -> B.ByteString -> IO (Maybe B.ByteString)
  , seal         :: OutPacket -> IO B.ByteString
  , nextKeys     :: KeyId -> IO KeyId
  , freeKeys     :: KeyId -> IO ()
  , tlsProvide   :: Level -> B.ByteString -> IO [TlsEvent]
  , tlsFree      :: IO ()
  , retryTagOk   :: B.ByteString -> Bool
  , randomBytes  :: Int -> IO B.ByteString
  }

crypto :: World -> Crypto
crypto w = Crypto
  { setTransportParameters = \tp -> note w ("setTransportParameters " ++ B.unpack tp)
  , initialKeys  = \_ -> do note w "initialKeys"; pure (KeyId 1, KeyId 2)
  , unmask       = \_ _ -> note w "unmask"
  , open         = \_ d -> pure (if B.take 1 (B.drop 1 d) == B.pack "U" then Nothing else Just (B.drop 1 d))
  , seal         = \p -> do note w "seal"; pure (outHeader p <> outPayload p)
  , nextKeys     = \(KeyId k) -> do note w "nextKeys"; pure (KeyId (k + 1))
  , freeKeys     = \_ -> note w "freeKeys"
  , tlsProvide   = \l b -> do note w "tlsProvide"; wTls w l b
  , tlsFree      = note w "tlsFree"
  , retryTagOk   = (== B.pack "Rgood")
  , randomBytes  = \n -> pure (B.replicate n 'r')
  }

endpointShell :: World -> EndpointShell IO
endpointShell w = EndpointShell
  { makeIds = \n -> do
      note w "makeIds"
      pure [ (ConnectionId (B.pack ("cid" ++ show i)), ResetToken (B.pack ("tok" ++ show i))) | i <- [1 .. n] ]
  , resetTokenFor = \_ -> pure (ResetToken (B.replicate 16 't'))
  , openToken = \_ t -> pure $ if t == B.pack "good"
      then RetryTokenValid (ConnectionId (B.pack "odcid")) (ConnectionId (B.pack "rscid"))
      else RetryTokenInvalid
  , buildReply = \_ r -> pure (B.pack (showConstr (toConstr r)))
  }

------------------------------------------------------------------------
-- The glue: the owner

-- | Deliver one input to a connection's core and handle what it says.
deliver :: World -> ConnHandle -> Input -> IO ()
deliver w h i = do
  owners <- readIORef (wOwners w)
  case M.lookup h owners of
    Nothing -> pure ()
    Just o -> do
      alive <- readIORef (oAlive o)
      when alive $ do
        wanted <- csWanted (oCore o)
        when (wanted > 0) $ do
          e <- randomBytes (crypto w) wanted
          seen w "Input" (Entropy e)
          _ <- csStep (oCore o) (Entropy e)
          pure ()
        seen w "Input" i
        outs <- csStep (oCore o) i `catch` \(ex :: SomeException) -> do
          -- an owner that dies posts ConnClosed in a `finally`
          note w ("owner died: " ++ takeWhile (/= '\n') (show ex))
          writeIORef (oAlive o) False
          toEndpoint w h ConnClosed
          pure []
        mapM_ (output w h o) outs

-- | The shell's `newServer`: our transport parameters into TLS, then
-- `newConn`'s outputs performed.
start :: World -> ConnHandle -> Owner -> IO ()
start w h o = do
  setTransportParameters (crypto w) (csParams (oCore o))
  mapM_ (output w h o) (csStart (oCore o))
  drainReplays w h o

-- | The shell's `receive`: `DatagramArrived`, then each packet in turn,
-- its outputs performed before the next is admitted, then the replays.
receive' :: World -> ConnHandle -> PathInfo -> B.ByteString -> IO ()
receive' w h p d = do
  owners <- readIORef (wOwners w)
  forM_ (M.lookup h owners) $ \o -> do
    deliver w h (DatagramArrived p (B.length d))
    t <- readIORef (wTime w)
    mapM_ (packet w h o p t) (B.split '|' d)
    drainReplays w h o

-- | One packet: a parser discard, a Retry, or admitted by the core,
-- unmasked, planned and opened. The walk goes on whatever happens.
packet :: World -> ConnHandle -> Owner -> PathInfo -> Time -> B.ByteString -> IO ()
packet w h o p t d
  | B.length d < 2 = deliver w h (PacketDropped TooShortToSample)
  | B.take 1 d == B.pack "R" =
      deliver w h $ if retryTagOk (crypto w) d
        then RetryReceived (ConnectionId (B.pack "rscid")) (B.pack "token")
        else PacketDropped RetryDiscarded
  | otherwise = csAdmit (oCore o) d >>= \case
      Refuse r -> deliver w h (PacketDropped r)
      Buffer -> deliver w h (PacketBuffered p t (B.copy d))
      Unmask k -> do
        unmask (crypto w) k d
        case csPlan (oCore o) d of
          DropPacket r -> deliver w h (PacketDropped r)
          OpenWith k' op -> open (crypto w) k' d >>= \case
            Just pt -> deliver w h (PacketOpened p op pt)
            Nothing -> deliver w h (PacketUndecryptable p op)

-- | Replays wait until the datagram being read is done; each is admitted
-- again, at the time it arrived, and not counted as a datagram again.
drainReplays :: World -> ConnHandle -> Owner -> IO ()
drainReplays w h o = readIORef (oReplays o) >>= \case
  [] -> pure ()
  (p, t, d) : rest -> do
    writeIORef (oReplays o) rest
    packet w h o p t d
    drainReplays w h o

-- | Every output of the core, consumed: the shell performs the first
-- group, stepping the core with each answer; the owner takes the rest.
-- No catch-all: -Werror makes a new constructor without a consumer a
-- compile error.
output :: World -> ConnHandle -> Owner -> Output -> IO ()
output w h o = \case
  -- the shell's
  Transmit pid ds -> do
    paths <- readIORef (oPaths o)
    case M.lookup pid paths of
      Nothing -> note w ("Transmit on unknown path " ++ show pid)
      Just p -> do
        sent <- mapM (\(OutDatagram ps) -> B.concat <$> mapM (seal (crypto w)) ps) ds
        let (ok, rest) = span ((<= wSendMax w) . B.length) sent
        modifyIORef' (wSocket w) (++ map ((,) p) ok)
        deliver w h (Sent pid (length ok))
        unless (null rest) $ deliver w h (SendFailed pid MessageTooLarge)
  InitialKeys d -> initialKeys (crypto w) d >>= \(r, wr) ->
    deliver w h (Tls [TlsKeys InitialSpace Read r, TlsKeys InitialSpace Write wr])
  TlsProvide l b -> tlsProvide (crypto w) l b >>= deliver w h . Tls
  DeriveNextKeys k -> nextKeys (crypto w) k >>= deliver w h . KeysDerived k
  KeysDiscard k -> freeKeys (crypto w) k
  HandshakeConfirmed -> tlsFree (crypto w)
  Replay ps -> modifyIORef' (oReplays o) (++ ps)
  SealClose (OutDatagram ps) -> do
    b <- B.concat <$> mapM (seal (crypto w)) ps
    writeIORef (oClose o) (Just b)
  SendClose pid -> do
    paths <- readIORef (oPaths o)
    cl <- readIORef (oClose o)
    case (M.lookup pid paths, cl) of
      (Just p, Just b) -> modifyIORef' (wSocket w) (++ [(p, b)])
      _ -> note w ("SendClose with no path or no close: " ++ show pid)
  -- the owner's
  Deadline t -> modifyIORef' (oDeadline o) (\(_, b) -> (Just t, b))
  PathNew pid p -> modifyIORef' (oPaths o) (M.insert pid p)
  PathValidated pid -> modifyIORef' (oValidated o) (S.insert pid)
  PathActive pid -> writeIORef (oActive o) (Just pid)
  PathAbandoned pid -> modifyIORef' (oPaths o) (M.delete pid)
  x@StreamOpened{} -> toH3 w h o (FromQuic x)
  x@StreamData{} -> toH3 w h o (FromQuic x)
  x@StreamWritable{} -> toH3 w h o (FromQuic x)
  x@StreamAcknowledged{} -> toH3 w h o (FromQuic x)
  x@StreamResetByPeer{} -> toH3 w h o (FromQuic x)
  x@StreamStopSending{} -> toH3 w h o (FromQuic x)
  Dropped r -> count w ("Dropped " ++ show r)
  ToEndpoint e -> toEndpoint w h e
  ClosingUntil _ -> note w "closing"
  DrainingUntil _ -> note w "draining"
  Closed r -> do
    note w ("closed: " ++ show r)
    writeIORef (oAlive o) False
    toEndpoint w h ConnClosed

toEndpoint :: World -> ConnHandle -> EndpointEvent -> IO ()
toEndpoint w h e = modifyIORef' (wEInbox w) (++ [EEvent h e])

-- | HTTP/3's step, and every one of its outputs consumed.
toH3 :: World -> ConnHandle -> Owner -> H3Input -> IO ()
toH3 w h o i = do
  seen w "H3Input" i
  outs <- h3s (oH3 o) i
  forM_ outs $ \case
    ToQuic q -> deliver w h q
    x@NewRequest{} -> handler x
    x@RequestData{} -> handler x
    x@RequestEnd{} -> handler x
    x@RequestAborted{} -> handler x
    x@ResponseWritable{} -> handler x
    H3Deadline t -> modifyIORef' (oDeadline o) (\(a, _) -> (a, Just t))
  where handler x = oHandler o x >>= mapM_ (toH3 w h o)

-- | The address a request sees (Missing 16, (b)): the active path, if
-- validated.
contextPeer :: Owner -> IO (Maybe PathInfo)
contextPeer o = do
  a <- readIORef (oActive o)
  v <- readIORef (oValidated o)
  ps <- readIORef (oPaths o)
  pure (a >>= \pid -> if pid `S.member` v then M.lookup pid ps else Nothing)

------------------------------------------------------------------------
-- The glue: the dispatcher

-- | Step the endpoint and consume every output (no catch-all).
endpoint :: World -> EInput -> IO ()
endpoint w i = do
  seen w "EInput" i
  ep <- readIORef (wEndpoint w)
  outs <- ep i
  forM_ outs $ \case
    ERoute h p d -> do
      owners <- readIORef (wOwners w)
      forM_ (M.lookup h owners) $ \o -> do
        q <- readIORef (oInbox o)
        if length q >= 256 then count w "InboxFull" else writeIORef (oInbox o) (q ++ [MDatagram p d])
    EAccepted nc p d -> do
      o <- wFactory w nc
      modifyIORef' (wOwners w) (M.insert (ncHandle nc) o)
      start w (ncHandle nc) o
      e <- randomBytes (crypto w) 16
      toH3 w (ncHandle nc) o (H3Entropy e)
      receive' w (ncHandle nc) p d
    EGiveIds h ids -> ownerInbox h (MInput (LocalIds ids))
    EMakeIds h n -> makeIds (endpointShell w) n >>= endpoint w . EIdsMade h
    EOpenToken iid p t -> openToken (endpointShell w) p t >>= endpoint w . ETokenOpened iid
    ESend p r -> buildReply (endpointShell w) p r >>= \b -> modifyIORef' (wSocket w) (++ [(p, b)])
    EResetDetected h -> ownerInbox h (MInput PeerReset)
    EDropped c -> count w (show c)
  where
    ownerInbox h m = do
      owners <- readIORef (wOwners w)
      forM_ (M.lookup h owners) $ \o -> modifyIORef' (oInbox o) (++ [m])

-- | Run until every inbox is empty.
settle :: World -> IO ()
settle w = do
  es <- readIORef (wEInbox w)
  writeIORef (wEInbox w) []
  mapM_ (endpoint w) es
  owners <- M.toList <$> readIORef (wOwners w)
  busy <- fmap or $ mapM (\(h, o) -> do
    ms <- readIORef (oInbox o)
    writeIORef (oInbox o) []
    forM_ ms $ \case
      MDatagram p d -> receive' w h p d
      MInput i -> deliver w h i >> drainReplays w h o
    pure (not (null ms))) owners
  more <- not . null <$> readIORef (wEInbox w)
  when (busy || more) (settle w)

-- | A datagram arrives at the socket.
arrive :: World -> PathInfo -> String -> IO ()
arrive w p d
  | length d > 2048 = endpoint w (ETruncated p) >> settle w
  | otherwise = endpoint w (EDatagram p (B.pack d)) >> settle w

-- | Time passes: the token buckets tick, and due deadlines fire.
advance :: World -> Time -> IO ()
advance w t = do
  writeIORef (wTime w) t
  endpoint w ETick
  owners <- M.toList <$> readIORef (wOwners w)
  forM_ owners $ \(h, o) -> do
    (q, hd) <- readIORef (oDeadline o)
    when (maybe False (<= t) q) $ do
      modifyIORef' (oDeadline o) (\(_, b) -> (Nothing, b))
      deliver w h Timeout
      drainReplays w h o
    when (maybe False (<= t) hd) $ do
      modifyIORef' (oDeadline o) (\(a, _) -> (a, Nothing))
      toH3 w h o H3Tick
  settle w

shutdown :: World -> IO ()
shutdown w = do
  endpoint w EShutdown
  owners <- M.toList <$> readIORef (wOwners w)
  forM_ owners $ \(h, o) -> do
    toH3 w h o H3Shutdown
    deliver w h (Shutdown (ErrorCode 0) B.empty)
  settle w

------------------------------------------------------------------------
-- Scenario helpers

addr :: Word -> Address
addr n = Address (IPv4 (fromIntegral n)) 4433

pathA, pathB :: PathInfo
pathA = PathInfo (addr 1) (addr 10)
pathB = PathInfo (addr 1) (addr 11)

h1 :: ConnHandle
h1 = ConnHandle 1

newConnFor :: PathInfo -> NewConn
newConnFor p = NewConn h1 p (ConnectionId (B.pack "cid0"), ResetToken (B.pack "tok0"))
  (ConnectionId (B.pack "odcid")) Nothing (ConnectionId (B.pack "cscid")) False B.empty

newWorld :: (NewConn -> IO Owner) -> (EInput -> IO [EOutput]) -> IO World
newWorld f ep = do
  w <- World <$> newIORef (Time 0) <*> newIORef [] <*> newIORef S.empty <*> newIORef []
             <*> newIORef [] <*> newIORef M.empty <*> newIORef ep <*> newIORef M.empty
             <*> pure f <*> pure (\_ _ -> pure []) <*> pure 1500
  pure w

mkOwner :: CoreStub -> H3Stub -> (H3Output -> IO [H3Input]) -> IO Owner
mkOwner c h3 hd = Owner c h3 hd <$> newIORef [] <*> newIORef (Nothing, Nothing)
  <*> newIORef M.empty <*> newIORef Nothing <*> newIORef S.empty <*> newIORef True
  <*> newIORef [] <*> newIORef Nothing

levelOf :: B.ByteString -> Level
levelOf d = case B.take 1 d of
  s | s == B.pack "I" -> InitialSpace
    | s == B.pack "H" -> HandshakeSpace
    | otherwise       -> ApplicationSpace

openingOf :: B.ByteString -> Opening
openingOf d = Opening (levelOf d) 0 Current 0 (ConnectionId B.empty)

admitAll :: B.ByteString -> IO Admit
admitAll _ = pure (Unmask (KeyId 1))

openAll :: B.ByteString -> OpenPlan
openAll d = OpenWith (KeyId 1) (openingOf d)

core0 :: CoreStub
core0 = CoreStub
  { csStart = [], csStep = \_ -> pure [], csAdmit = admitAll, csPlan = openAll
  , csWanted = pure 0, csParams = B.empty }

-- | An endpoint that accepts the first datagram from pathA, routes the
-- rest to connection 1, and answers owners' events.
simpleEndpoint :: IORef Bool -> EInput -> IO [EOutput]
simpleEndpoint accepted = \case
  EDatagram p d -> do
    a <- readIORef accepted
    if a then pure [ERoute h1 p d]
         else pure [EMakeIds h1 1]
  EIdsMade h ids -> do
    a <- readIORef accepted
    if a then pure [EGiveIds h ids]
         else writeIORef accepted True >> pure [EAccepted (newConnFor pathA) pathA (B.pack "Ifirst")]
  EEvent h (WantIds n) -> pure [EMakeIds h n]
  EEvent _ _ -> pure []
  ETruncated _ -> pure [EDropped TruncatedDatagram]
  ETokenOpened _ _ -> pure []
  ETick -> pure []
  EShutdown -> pure []

noH3 :: H3Stub
noH3 = H3Stub (\_ -> pure [])

check :: IORef [String] -> String -> Bool -> IO ()
check failures name ok = unless ok $ modifyIORef' failures (name :)

------------------------------------------------------------------------
-- Scenarios: one per group of rows in "The interface, checked"

scenarios :: IORef [String] -> IORef (S.Set String) -> IO ()
scenarios failures allSeen = do
  let done w = readIORef (wSeen w) >>= \s -> modifyIORef' allSeen (S.union s)

  -- 1-3. a new connection, its handshake, early 1-RTT, our IDs, key update
  do accepted <- newIORef False
     got <- newIORef []
     oneRttKeys <- newIORef False
     let isDone = \case
           TlsDone{} -> True
           _ -> False
         core = core0
           { csStart = [InitialKeys (ConnectionId (B.pack "odcid"))]
           , csStep = \i -> do
               modifyIORef' got (showConstr (toConstr i) :)
               case i of
                 PacketOpened _ op pt -> case opLevel op of
                   InitialSpace -> pure [PathNew (PathId 0) pathA, PathActive (PathId 0), TlsProvide InitialSpace (B.pack "ch")]
                   HandshakeSpace -> do
                     -- the client's Finished: 1-RTT keys in, the early packet replayed
                     writeIORef oneRttKeys True
                     pure [Replay [(pathA, Time 0, B.pack "Searly")]]
                   ApplicationSpace -> do
                     modifyIORef' got (("1-RTT " ++ B.unpack pt) :)
                     pure []
                 Tls evs | any isDone evs ->
                   pure [ Transmit (PathId 0) [OutDatagram [OutPacket (KeyId 3) 0 (B.pack "H") 1 (B.pack "sh")]]
                        , HandshakeConfirmed, KeysDiscard (KeyId 1), ToEndpoint HandshakeCompleted, ToEndpoint (WantIds 3)
                        , PathValidated (PathId 0), Deadline (Time 100) ]
                 Timeout -> pure [DeriveNextKeys (KeyId 5)]
                 KeysDerived _ _ -> pure [KeysDiscard (KeyId 4)]
                 _ -> pure []
           , csAdmit = \d -> do
               keys <- readIORef oneRttKeys
               pure (if levelOf d == ApplicationSpace && not keys then Buffer else Unmask (KeyId 1))
           , csWanted = pure 8, csParams = B.pack "tp" }
     w0 <- newWorld (\_ -> mkOwner core noH3 (\_ -> pure [])) (simpleEndpoint accepted)
     let w = w0 { wTls = \_ _ -> pure [TlsSend HandshakeSpace (B.pack "sh"), TlsKeys ApplicationSpace Write (KeyId 5), TlsDone (B.pack "h3") (B.pack "tp")] }
     arrive w pathA "Ihello"
     arrive w pathA "Searly"
     arrive w pathA "Hfinished"
     advance w (Time 200)
     gs <- readIORef got
     logs <- readIORef (wLog w)
     check failures "new connection: transport parameters set" ("setTransportParameters tp" `elem` logs)
     check failures "new connection: Initial keys made before the first datagram" ("initialKeys" `elem` logs && "Tls" `elem` gs)
     check failures "new connection: first datagram opened" ("PacketOpened" `elem` gs)
     check failures "early 1-RTT: buffered before its keys" ("PacketBuffered" `elem` gs)
     check failures "early 1-RTT: replayed and opened after the Finished" ("1-RTT early" `elem` gs)
     check failures "handshake: TLS events reach the core" ("Tls" `elem` gs)
     check failures "handshake: TLS freed at confirmation" ("tlsFree" `elem` logs)
     check failures "our IDs: LocalIds delivered" ("LocalIds" `elem` gs)
     check failures "key update: KeysDerived delivered" ("KeysDerived" `elem` gs)
     check failures "key update: old keys freed" ("freeKeys" `elem` logs)
     check failures "entropy topped up" ("Entropy" `elem` gs)
     sock <- readIORef (wSocket w)
     check failures "handshake: sealed and sent" (not (null sock))
     done w

  -- 4. migration and contextPeer; send failure
  do accepted <- newIORef True
     got <- newIORef []
     let core = core0
           { csStep = \i -> do
               modifyIORef' got (showConstr (toConstr i) :)
               pure $ case i of
                 PacketOpened p op _ | p == pathB && opLevel op == ApplicationSpace ->
                   [PathNew (PathId 1) pathB, PathActive (PathId 1)
                   , Transmit (PathId 1) [OutDatagram [OutPacket (KeyId 1) 9 (B.pack "S") 1 (B.replicate 2000 'x')]] ]
                 PacketOpened p op pt | p == pathA && opLevel op == ApplicationSpace && pt == B.pack "validated" ->
                   [PathValidated (PathId 1), PathAbandoned (PathId 0)]
                 _ -> [] }
     o <- mkOwner core noH3 (\_ -> pure [])
     writeIORef (oPaths o) (M.singleton (PathId 0) pathA)
     writeIORef (oActive o) (Just (PathId 0))
     writeIORef (oValidated o) (S.singleton (PathId 0))
     w <- newWorld (\_ -> pure o) (simpleEndpoint accepted)
     modifyIORef' (wOwners w) (M.insert h1 o)
     arrive w pathB "Smoved"
     before <- contextPeer o
     check failures "migration: an unvalidated path is not contextPeer" (before == Nothing)
     arrive w pathA "Svalidated"
     after <- contextPeer o
     check failures "migration: the validated active path is contextPeer" (after == Just pathB)
     gs <- readIORef got
     check failures "send failure: SendFailed delivered" ("SendFailed" `elem` gs)
     done w

  -- 5. the client's reset, our replies, tokens, drops, a Retry, the walk
  do accepted <- newIORef True
     got <- newIORef []
     let core = core0
           { csStep = \i -> modifyIORef' got (showConstr (toConstr i) :) >> pure []
           , csAdmit = \d -> pure (if d == B.pack "Snot-ours" then Refuse WrongConnectionId else Unmask (KeyId 1))
           , csPlan = \d -> if levelOf d == HandshakeSpace then DropPacket NoKeysYet else openAll d }
     o <- mkOwner core noH3 (\_ -> pure [])
     let ep = \case
           EDatagram p d
             | d == B.pack "reset" -> pure [EResetDetected h1]
             | d == B.pack "token" -> pure [EOpenToken (IncomingId 7) p (B.pack "good")]
             | otherwise -> pure [ERoute h1 p d]
           ETokenOpened (IncomingId 7) (RetryTokenValid _ _) ->
             pure [ESend pathA (Retry (ConnectionId B.empty) (ConnectionId B.empty) (ConnectionId B.empty)), EDropped BucketEmpty]
           other -> simpleEndpoint accepted other
     w <- newWorld (\_ -> pure o) ep
     modifyIORef' (wOwners w) (M.insert h1 o)
     arrive w pathA "reset"
     -- one datagram: each packet reported, the walk going on (RFC 9000 §12.2)
     before <- length <$> readIORef got
     arrive w pathA "x|SUndecryptable-by-the-stand-in|Hwithout-keys|Snot-ours|Sfine"
     now' <- readIORef got
     let walked = reverse (take (length now' - before) now')
     arrive w pathA "Rgood"
     arrive w pathA "Rbad"
     arrive w pathA "token"
     arrive w pathA (replicate 3000 'x')
     gs <- readIORef got
     counts <- readIORef (wCounts w)
     sock <- readIORef (wSocket w)
     check failures "reset: PeerReset delivered" ("PeerReset" `elem` gs)
     check failures "undecryptable: reported" ("PacketUndecryptable" `elem` gs)
     check failures "the walk: too short, undecryptable, no keys, not ours, then opened"
       (walked == [ "DatagramArrived", "PacketDropped", "PacketUndecryptable"
                  , "PacketDropped", "PacketDropped", "PacketOpened" ])
     check failures "Retry: a good tag reaches the core" ("RetryReceived" `elem` gs)
     check failures "token: opened and answered" (any ((== B.pack "Retry") . snd) sock)
     check failures "endpoint drops counted" (M.member "BucketEmpty" counts && M.member "TruncatedDatagram" counts)
     done w

  -- 6. a request with an upload, credit, priority, resets, release
  do accepted <- newIORef True
     got <- newIORef []
     let s = StreamId 0
         core = core0
           { csStep = \i -> do
               modifyIORef' got (showConstr (toConstr i) :)
               pure $ case i of
                 PacketOpened _ _ _ ->
                   [ StreamOpened s, StreamData s (B.pack "upload") False
                   , StreamWritable s 1000, StreamAcknowledged s 10
                   , StreamResetByPeer (StreamId 4) (ErrorCode 1)
                   , StreamStopSending (StreamId 8) (ErrorCode 2) ]
                 _ -> [] }
         h3 = H3Stub $ \case
           FromQuic (StreamOpened _) -> pure [NewRequest s (B.pack "GET /"), ToQuic (StreamPriority s (Priority 3 False))]
           FromQuic (StreamData _ d _) -> pure [RequestData s d]
           FromQuic (StreamWritable _ n) -> pure [ResponseWritable s n]
           FromQuic (StreamResetByPeer t _) -> pure [RequestAborted t, ToQuic (StreamRelease t)]
           FromQuic (StreamStopSending t _) -> pure [RequestAborted t, ToQuic (StopSending t (ErrorCode 2)), ToQuic (StreamReset t (ErrorCode 2))]
           HandlerConsumed t n -> pure [ToQuic (StreamConsumed t n)]
           HandlerResponse t b -> pure [ToQuic (StreamSend t [b] False)]
           HandlerBody t b -> pure [ToQuic (StreamSend t [b] False)]
           HandlerEnd t b -> pure [ToQuic (StreamSend t [b] True), RequestEnd t]
           HandlerDone t -> pure [ToQuic (StreamRelease t)]
           _ -> pure []
         handler = \case
           RequestData t d -> pure [HandlerConsumed t (B.length d)]
           NewRequest t _ -> pure [HandlerResponse t (B.pack "200")]
           ResponseWritable t _ -> pure [HandlerBody t (B.pack "body"), HandlerEnd t B.empty]
           RequestEnd t -> pure [HandlerDone t]
           _ -> pure []
     o <- mkOwner core h3 handler
     w <- newWorld (\_ -> pure o) (simpleEndpoint accepted)
     modifyIORef' (wOwners w) (M.insert h1 o)
     arrive w pathA "Srequest"
     gs <- readIORef got
     forM_ ["StreamConsumed", "StreamSend", "StreamPriority", "StreamRelease", "StreamReset", "StopSending"] $ \c ->
       check failures ("request: " ++ c ++ " reaches the core") (c `elem` gs)
     done w

  -- 7. timers, GOAWAY's round trip, shutdown and closing
  do accepted <- newIORef True
     got <- newIORef []
     let core = core0
           { csStep = \i -> do
               modifyIORef' got (showConstr (toConstr i) :)
               pure $ case i of
                 Shutdown _ _ -> [ SealClose (OutDatagram [OutPacket (KeyId 6) 0 (B.pack "S") 1 (B.pack "close")])
                                 , SendClose (PathId 0), ClosingUntil (Time 10), DrainingUntil (Time 20)
                                 , Closed (ClosedByUs (ApplicationCode (ErrorCode 0)) B.empty) ]
                 _ -> [] }
         h3 = H3Stub $ \case
           H3Shutdown -> pure [ToQuic Probe, H3Deadline (Time 5)]
           _ -> pure []
     o <- mkOwner core h3 (\_ -> pure [])
     w <- newWorld (\_ -> pure o) (simpleEndpoint accepted)
     modifyIORef' (wOwners w) (M.insert h1 o)
     shutdown w
     advance w (Time 10)
     gs <- readIORef got
     ss <- readIORef (wSeen w)
     -- `ProbeAcked`, the answer that completes GOAWAY's round trip,
     -- comes with step 4's loss recovery
     check failures "GOAWAY: HTTP/3's Probe reaches the core" ("Probe" `elem` gs)
     check failures "timers: HTTP/3's deadline fires" ("H3Input.H3Tick" `S.member` ss)
     check failures "closing: ConnClosed reaches the endpoint" ("EInput.EEvent" `S.member` ss)
     done w

  -- 8. an owner that dies
  do accepted <- newIORef True
     let core = core0 { csStep = \_ -> throwIO (ErrorCall "a core bug") }
     o <- mkOwner core noH3 (\_ -> pure [])
     events <- newIORef []
     let ep = \case
           EEvent _ e -> modifyIORef' events (show e :) >> pure []
           other -> simpleEndpoint accepted other
     w <- newWorld (\_ -> pure o) ep
     modifyIORef' (wOwners w) (M.insert h1 o)
     arrive w pathA "Sboom"
     es <- readIORef events
     check failures "owner death: ConnClosed posted" ("ConnClosed" `elem` es)
     done w

------------------------------------------------------------------------

-- | Every constructor of every input type must have been delivered by
-- the glue at least once.
inputConstructors :: [String]
inputConstructors = concat
  [ names "Input" (undefined :: Input)
  , names "EInput" (undefined :: EInput)
  , names "H3Input" (undefined :: H3Input) ]
  where names ty x = [ ty ++ "." ++ showConstr c | c <- dataTypeConstrs (dataTypeOf x) ]

main :: IO ()
main = do
  failures <- newIORef []
  allSeen <- newIORef S.empty
  scenarios failures allSeen
  fs <- reverse <$> readIORef failures
  delivered <- readIORef allSeen
  let unproduced = [ c | c <- inputConstructors, not (c `S.member` delivered) ]
  putStrLn ("flow checks failed: " ++ show (length fs))
  mapM_ (putStrLn . ("  " ++)) fs
  putStrLn ("input constructors never delivered: " ++ show (length unproduced))
  mapM_ (putStrLn . ("  " ++)) (sort unproduced)
  unless (null fs && null unproduced) exitFailure
