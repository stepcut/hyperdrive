{-# LANGUAGE OverloadedStrings #-}
-- | A server with its endpoint, whole but for the socket, before a
-- network that keeps no rule (docs/quic-design.md, "A client that keeps
-- no rule"). Real clients connect to it; what they send is delivered,
-- lost, altered, cut, joined to other packets, sent again and sent from
-- other addresses; packets are sealed with a client's own keys around
-- frames it would never send, or around octets that are no frames; and
-- anyone sends what is no packet at all.
--
-- The core's own such test ("HostileTests" there) goes deeper into what
-- a connection does with the frames. Here is what it cannot have: real
-- octets, real TLS, the shells and their keys, the endpoint, and more
-- than one connection.
--
-- What must hold, whatever comes:
--
-- * nothing throws;
-- * no address is sent more than three times what came from it until one
--   connection holds it for validated;
-- * nothing sent is longer than 1472 octets;
-- * the endpoint names no connection that has ended, nor ends one twice;
-- * the application is never blamed;
-- * loss recovery is what RFC 9002 Appendix A says ("RecoveryFeed");
-- * once all have gone silent every connection ends, and nothing of any
--   is left: no TLS, no key, nothing in the endpoint.
module HostileTests (hostileTests) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_, replicateM_, unless, when)
import Data.Bits (shiftR, xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.IORef
import Data.List (sortOn)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import Data.Word (Word32, Word64, Word8)
import qualified App as A
import Harness
import Hyperdrive.QUIC.Connection (Conn, connKeys, connPaths, connPeerId, connSpace, connState, PathView(..))
import Hyperdrive.QUIC.Connection.Types hiding (StopSending)
import Hyperdrive.QUIC.Endpoint
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames, maxOffset)
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Packet
import qualified Hyperdrive.QUIC.PathValidation as PV
import Hyperdrive.QUIC.Shell
import Hyperdrive.QUIC.Shell.Endpoint
import Hyperdrive.QUIC.Space (SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import qualified Hyperdrive.QUIC.TransportParameters as T
import RecoveryFeed (Feed, feedObserver, feedProblems, newFeed)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

hostileTests :: TestTree
hostileTests = testGroup "A network that keeps no rule"
  [ testProperty "whatever comes, the server's own rules hold, and nothing is left" survives
  , testProperty "a path given up in a step that sends nothing" (once (survives givenUpInSilence))
  , testProperty "an address validated in the step that closes" (once (survives validatedAtTheEnd))
  , testProperty "another ID for the path in use, one retired in the same step" (once (survives anotherId)) ]

-- | Found by Fable's review of step 5 (L1): the core forgot a context
-- where the model of RFC 9002 beside it did not.
givenUpInSilence :: Attack
givenUpInSilence = Attack
  { aSeed = 61346240339949001, aRetry = False, aFew = False, aLimit = Just 24, aServes = 0
  , aMoves = [Connect 0, Pump 8, Sealed 5 2 ApplicationSpace 0 1100 (Frames [Ping]), Wait 3630, Pump 5, Pump 5, Pump 6, Pump 11, Pump 7, Again 1 0 []] }

-- | A packet from home answers the small challenge that went to the
-- eighth place, which is asked in 1200 octets at once; the last packet
-- the keys may seal, so the step closes the connection and forgets the
-- path. Before the call the address was not validated, and after it
-- there is none.
validatedAtTheEnd :: Attack
validatedAtTheEnd = Attack
  { aSeed = 813205974399180527, aRetry = False, aFew = False, aLimit = Just 8, aServes = 2
  , aMoves = [Connect 0, Pump 8, Wait 13286, Again 0 11 [], Pump 3, Pump 1, Again 7 6 [], Pump 6, Pump 12, Pump 7] }

-- | The client's new address has octets left for no probe, its own
-- challenges set aside, when a NEW_CONNECTION_ID retires the ID used there
-- and gives the next: loss recovery's timer is set again, and there is
-- none.
anotherId :: Attack
anotherId = Attack
  { aSeed = 675932520488, aRetry = False, aFew = False, aLimit = Nothing, aServes = 1
  , aMoves = [ Connect 0, Pump 6, Sealed 3 3 ApplicationSpace 0 0 (Frames [MaxStreamData 0 68070, Padding 35]), Says 3 0 500 False
             , Sealed 0 3 ApplicationSpace 0 0 (Frames [NewConnectionId 4 1 (B.replicate 20 0x44) (B.replicate 16 4)]) ] }

------------------------------------------------------------------------
-- An attack

data Attack = Attack
  { aSeed    :: !Word64
  , aRetry   :: !Bool             -- ^ every client is sent a Retry first
  , aFew     :: !Bool             -- ^ room for two connections only
  , aLimit   :: !(Maybe Word64)   -- ^ the server's keys good for so few packets, so it updates them
  , aServes  :: !Int              -- ^ what the server's application does: echo, sink or slow sink
  , aMoves   :: ![Move]
  } deriving (Show)

data Move
  = Connect !Int                        -- ^ another client, at this address
  | Pump !Int                           -- ^ so many datagrams delivered, whichever way they go
  | Lose !Int                           -- ^ so many lost
  | Again !Int !Int ![Change]           -- ^ from an address, the nth newest a client sent, changed
  | Junk !Int !ByteString               -- ^ from an address, octets
  | Shaped !Int !Word8 !Word32 !Int !ByteString
                                        -- ^ from an address, a header: its first octet, its version if long, the
                                        --   ID the nth newest datagram went to, and octets
  | Sealed !Int !Int !Level !Int !Int !Body
                                        -- ^ from an address, sealed as the nth client: the level, how far its number is
                                        --   from the client's next, octets of padding
  | Long !Int                           -- ^ from an address, longer than the buffer
  | Deaf !Int                           -- ^ the nth client hears nothing more
  | Says !Int !Word64 !Int !Bool        -- ^ the nth client's application: a stream, how many octets, the end
  | Consumes !Word64                    -- ^ the server's, slow, consumes what it holds of a stream
  | Goodbye !Int                        -- ^ the nth connection shut down
  | NoMore                              -- ^ no new connections
  | Wait !Word64                        -- ^ milliseconds, the timers firing
  deriving (Show)

data Change = Flip !Int !Word8 | Cut !Int | Join !Int | Pad !Int
  deriving (Show)

data Body = Frames ![Frame] | Octets !ByteString
  deriving (Show)

instance Arbitrary Attack where
  arbitrary = do
    -- each attack its own habits, or none would go deep
    weights <- vectorOf 8 (elements [0, 0, 1, 3])
    let moves = scale (`div` 2) (listOf (move weights))
    before <- frequency [(4, pure []), (1, moves)]
    between <- frequency [(3, pure []), (1, moves)]
    rest <- moves
    established <- frequency [(1, pure []), (6, pure [Pump 12])]
    Attack <$> arbitrary <*> frequency [(4, pure False), (1, pure True)] <*> frequency [(6, pure False), (1, pure True)]
           <*> frequency [(3, pure Nothing), (1, Just <$> elements [8, 24])] <*> choose (0, 2) <*> pure (before ++ [Connect 0, Pump 2] ++ between ++ established ++ rest)
  shrink a = [ a { aMoves = ms } | ms <- shrinkList shrinkMove (aMoves a) ]
          ++ [ a { aRetry = False } | aRetry a ] ++ [ a { aFew = False } | aFew a ] ++ [ a { aLimit = Nothing } | Just _ <- [aLimit a] ]
    where
      shrinkMove m = case m of
        Pump n -> [ Pump n' | n' <- shrink n, n' > 0 ]
        Wait n -> [ Wait n' | n' <- shrink n ]
        Again p n cs -> [ Again p n cs' | cs' <- shrinkList (const []) cs ]
        Sealed p c l n pad (Frames fs) -> [ Sealed p c l n pad (Frames fs') | fs' <- shrinkList (const []) fs, not (null fs') ]
        _ -> []

move :: [Int] -> Gen Move
move weights = frequency ((4, Pump <$> choose (1, 12)) : (2, Wait <$> elements [0, 1, 20, 300, 4000, 20000]) : zip weights
  [ Again <$> place <*> choose (0, 12) <*> resize 3 (listOf change)
  , Sealed <$> place <*> choose (0, 3) <*> level <*> elements [0, 0, 0, 1, 50, -1, -3] <*> elements [0, 0, 20, 1100] <*> body
  , Sealed <$> place <*> choose (0, 3) <*> pure ApplicationSpace <*> pure 0 <*> elements [0, 1100] <*> body
  , Shaped <$> place <*> arbitrary <*> elements [0, 1, 1, 1, 0x0a0a0a0a, 0x6b3343cf] <*> choose (0, 12) <*> octets
  , Junk <$> place <*> octets
  , oneof [ Connect <$> choose (0, 3), Lose <$> choose (1, 3), Deaf <$> choose (0, 3), Long <$> place ]
  , oneof [ Says <$> choose (0, 3) <*> elements [0, 0, 4, 2] <*> elements [0, 1, 500, 40000] <*> frequency [(3, pure False), (1, pure True)], Consumes <$> elements [0, 4, 2] ]
  , frequency [ (4, Goodbye <$> choose (0, 3)), (1, pure NoMore), (4, Lose <$> choose (1, 6)) ] ])
  where
    place = frequency [(3, pure 0), (2, choose (0, 7))]
    level = elements [InitialSpace, HandshakeSpace, ApplicationSpace]
    octets = do
      n <- elements [0, 1, 2, 20, 21, 22, 40, 100, 1200, 1500]
      B.pack <$> vectorOf n (frequency [(1, pure 0), (3, arbitrary)])
    body = frequency [(4, Frames <$> resize 4 (listOf1 frame)), (1, Octets <$> octets)]

change :: Gen Change
change = oneof [ Flip <$> oneof [choose (0, 30), choose (0, 1471)] <*> choose (1, 255), Cut <$> choose (0, 1300), Join <$> choose (0, 12), Pad <$> elements [1, 20, 1100] ]

frame :: Gen Frame
frame = oneof
  [ pure Ping, Padding <$> choose (1, 40)
  , (\top n -> Ack top 0 [(if n > top then 0 else top - n, top)] Nothing) <$> number <*> number
  , ResetStream <$> stream <*> number <*> number
  , StopSending <$> stream <*> number
  , Crypto <$> number <*> octets
  , NewToken <$> octets
  , Stream <$> stream <*> number <*> octets <*> arbitrary
  , MaxData <$> number, MaxStreamData <$> stream <*> number, MaxStreams Bidirectional <$> number
  , DataBlocked <$> number, StreamDataBlocked <$> stream <*> number, StreamsBlocked Unidirectional <$> number
  , (\s p n -> NewConnectionId s p (B.replicate n 0x44) (B.replicate 16 (fromIntegral s))) <$> number <*> number <*> elements [1, 8, 8, 20]
  , RetireConnectionId <$> number
  , PathChallenge . B.pack <$> vectorOf 8 arbitrary, PathResponse . B.pack <$> vectorOf 8 arbitrary
  , (\e t -> ConnectionClose e t "bye") <$> number <*> elements [Nothing, Just 0]
  , pure HandshakeDone ]
  where
    number = frequency [(6, choose (0, 6)), (2, choose (0, 70000)), (1, pure maxOffset)]
    stream = elements [0, 1, 2, 3, 4, 8, 12, 400, maxOffset]
    octets = (`B.replicate` 1) <$> elements [0, 1, 30, 1000]

------------------------------------------------------------------------
-- The world

data World = World
  { wEndpoint :: !EndpointShell
  , wConfig   :: !(IO (ShellConfig, Feed, IORef Freed))   -- ^ the server's, with a model for one connection more
  , wOptions :: !ShellConfig
  , wAttack   :: !Attack
  , wNow      :: !(IORef Time)
  , wServers  :: !(IORef (M.Map ConnHandle Serving))
  , wClients  :: !(IORef [Client])                         -- ^ oldest first
  , wFlying   :: !(IORef [Flying])                        -- ^ oldest first
  , wSent     :: !(IORef [ByteString])                     -- ^ what the clients sent, newest first
  , wBudget   :: !(IORef (M.Map Address (Int, Int)))       -- ^ octets from each address, and to it while it is not free
  , wIds      :: !(IORef Word64)
  , wWrong    :: !(IORef [String])
  , wSeen     :: !(IORef (Set.Set String))
  }

data Serving = Serving
  { sShell    :: !Shell
  , sFeed     :: !Feed
  , sFreed    :: !(IORef Freed)
  , sDeadline :: !(IORef (Maybe Time))
  , sApp      :: !(IORef A.App)
  , sOver     :: !(IORef Bool)
  }

-- | The paths after the last step, and the addresses that the steps of a
-- call left free, or lost.
data Freed = Freed
  { fPaths :: ![PathView]
  , fFree  :: !(Set.Set Address)
  , fLost  :: !(Set.Set Address)
  }

data Client = Client
  { cShell    :: !Shell
  , cHome     :: !Address
  , cDeadline :: !(IORef (Maybe Time))
  , cApp      :: !(IORef A.App)
  , cDeaf     :: !(IORef Bool)
  }

data Flying = ToServer !Address !ByteString | ToClient !Address !ByteString

places :: [Address]
places = [ Address (IPv4 (0xc0000200 + h)) p | (h, p) <- [(1, 50000), (1, 50001), (2, 50000), (3, 50000), (4, 50000), (5, 50000), (6, 53), (7, 11211)] ]

placeOf :: Int -> Address
placeOf n = places !! (n `mod` length places)

wrong :: World -> String -> IO ()
wrong w s = modifyIORef' (wWrong w) (++ [s])

seen :: World -> String -> IO ()
seen w s = modifyIORef' (wSeen w) (Set.insert s)

newWorld :: Attack -> IO World
newWorld a = do
  sc <- serverConfigFor su
  cc <- clientConfigFor su { suIdle = (0, 30000), suLimit = Nothing }
  draw <- seeded (aSeed a)
  es <- newEndpointShellFrom draw defaultEndpointSettings
          { esAdmission = defaultAdmissionSettings { alwaysRetry = aRetry a, maxConnections = if aFew a then 2 else 10000 } } t0
  World es (watchedFrom (suInitialRtt su) sc) cc a <$> newIORef t0 <*> newIORef M.empty <*> newIORef [] <*> newIORef [] <*> newIORef []
    <*> newIORef M.empty <*> newIORef 0 <*> newIORef [] <*> newIORef Set.empty
  where su = defaultSetup { suSeed = aSeed a, suIdle = (30000, 0), suHandshake = Just (milliseconds 10000), suLimit = aLimit a }

-- | 'observedFrom', each step's paths looked at too.
watchedFrom :: Duration -> ShellConfig -> IO (ShellConfig, Feed, IORef Freed)
watchedFrom rtt sc = do
  feed <- newFeed rtt
  freed <- newIORef (Freed [] Set.empty Set.empty)
  pure (withStepObserver (\now i c outs -> feedObserver feed now i c outs >> modifyIORef' freed (freeing i c)) sc, feed, freed)

------------------------------------------------------------------------
-- The server's side

-- | A datagram for the server's socket.
arrives :: World -> Address -> ByteString -> IO ()
arrives w from bs = do
  modifyIORef' (wBudget w) (M.insertWith (\_ (r, s) -> (r + B.length bs, s)) from (B.length bs, 0))
  now <- readIORef (wNow w)
  datagram (wEndpoint w) now (pathFrom from) bs >>= mapM_ (answer w)

pathFrom :: Address -> PathInfo
pathFrom a = path { pathRemote = a }

answer :: World -> Answer -> IO ()
answer w a = do
  now <- readIORef (wNow w)
  case a of
    Deliver h p bs -> known h $ \s -> entry w h s (receive (sShell s) now p bs)
    Tell h i -> known h $ \s -> entry w h s (input (sShell s) now i)
    Begin h nc bs -> do
      seen w "a connection begun"
      (sc, feed, freed) <- wConfig w
      (sh, sent) <- newServer sc now nc
      s <- Serving sh feed freed <$> newIORef Nothing <*> newIORef (A.newApp T.Server ([A.Echo, A.Sink, A.SlowSink] !! aServes (wAttack w)) 5000) <*> newIORef False
      modifyIORef' (wServers w) (M.insert h s)
      entry w h s (pure sent)
      entry w h s (receive sh now (ncPath nc) bs)
    Reply p bs -> seen w "a reply" >> sentTo w False p bs
    AnswerClose _ p bs -> seen w "a stand-in's close" >> sentTo w False p bs
    Ignored c -> seen w ("ignored: " ++ takeWhile (/= ' ') (show c))
    Unauthentic -> seen w "unauthentic"
  where
    known h f = M.lookup h <$> readIORef (wServers w) >>= \m -> case m of
      Just s -> readIORef (sOver s) >>= \over -> if over then wrong w ("the endpoint names one that has ended: " ++ take 100 (show a)) else f s
      Nothing -> wrong w ("the endpoint names one never begun: " ++ take 100 (show a))

-- | One call of a server's shell, and all that follows from it: what it
-- sends, its timer, its endpoint told, its application asked.
entry :: World -> ConnHandle -> Serving -> IO Sent -> IO ()
entry w h s act = do
  modifyIORef' (sFreed s) (\f -> freedBy (fPaths f) f { fFree = Set.empty, fLost = Set.empty })
  (dgrams, outs) <- act
  freed <- readIORef (sFreed s)
  -- to the only address left, asked again for ever, a challenge alone
  forM_ dgrams $ \(Outgoing p d _) -> sentTo w (pathRemote p `Set.member` fFree freed || pathRemote p `Set.member` fLost freed && B.length d < 100) p d
  writeIORef (sDeadline s) (case [ t | Deadline t <- outs ] of
    [] -> Nothing
    ts -> Just (last ts))
  c <- shellConn (sShell s)
  seen w ("a server " ++ show (connState c))
  when (or [ True | KeysDiscard _ <- outs ] && connState c == Confirmed) $ seen w "keys discarded, confirmed"
  forM_ [ r | Closed r <- outs ] $ \r -> do
    over <- readIORef (sOver s)
    when over $ wrong w "ended twice"
    writeIORef (sOver s) True
    seen w ("ended: " ++ takeWhile (/= ' ') (show r))
    left <- (,) <$> liveKeys (sShell s) <*> tlsHeld (sShell s)
    when (left /= (0, False)) $ wrong w ("left at a connection's end, keys and TLS: " ++ show left)
  now <- readIORef (wNow w)
  forM_ [ ev | ToEndpoint ev <- outs ] $ \ev -> connectionEvent (wEndpoint w) now h ev >>= mapM_ (answer w)
  is <- atomicModifyIORef' (sApp s) (A.step (A.Outputs outs))
  tellApp w h s is

tellApp :: World -> ConnHandle -> Serving -> [Input] -> IO ()
tellApp w h s is = do
  bad <- A.misuses <$> readIORef (sApp s)
  unless (null bad) $ wrong w ("the application blamed: " ++ show bad)
  forM_ is $ \i -> do
    over <- readIORef (sOver s)
    now <- readIORef (wNow w)
    unless (over || not (null bad)) $ entry w h s (input (sShell s) now i)

-- | The addresses that may be sent to without limit: those validated,
-- and with few octets one that is asked for ever, as the only one left.
freedBy :: [PathView] -> Freed -> Freed
freedBy vs f = Freed
  { fPaths = vs
  , fFree = Set.union (fFree f) (Set.fromList [ pathRemote (viewInfo v) | v <- vs, viewValidated v ])
  , fLost = Set.union (fLost f) (Set.fromList [ pathRemote (viewInfo v) | v <- vs, maybe False PV.isLost (viewValidation v) ]) }

-- | A step's: those free after it, and one its packet answered for, if it
-- went on to end the connection, and forgot it.
freeing :: Input -> Conn -> Freed -> Freed
freeing i c f = freedBy (connPaths c) f { fFree = Set.union (fFree f) (Set.fromList answered) }
  where
    answered = [ pathRemote (viewInfo v) | connState c == Closing, v <- fPaths f, Just asked <- [viewValidation v], x <- answers, isJust (PV.answer x asked) ]
    answers = case i of
      PacketOpened _ op plain -> responses op plain
      PacketOpenedAt _ _ op plain -> responses op plain
      _ -> []
    responses op plain
      | opLevel op == ApplicationSpace = either (const []) (\fs -> [ x | PathResponse x <- fs ]) (decodeFrames OneRtt plain)
      | otherwise = []

-- |
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1
-- # Prior to validating the client address, servers MUST NOT send more
-- # than three times as many bytes as the number of bytes they have
-- # received.
sentTo :: World -> Bool -> PathInfo -> ByteString -> IO ()
sentTo w free p d = do
  let to = pathRemote p
  when (B.length d > 1472) $ wrong w ("sent " ++ show (B.length d) ++ " octets")
  unless free $ do
    modifyIORef' (wBudget w) (M.insertWith (\_ (r, s) -> (r, s + B.length d)) to (0, B.length d))
    (r, s) <- M.findWithDefault (0, 0) to <$> readIORef (wBudget w)
    when (s > 3 * r) $ wrong w (show s ++ " sent for " ++ show r ++ " received, " ++ show to)
  modifyIORef' (wFlying w) (++ [ToClient to d])

------------------------------------------------------------------------
-- The clients' side

client :: World -> Client -> IO Sent -> IO ()
client w c act = do
  (dgrams, outs) <- act
  modifyIORef' (wSent w) (\ds -> take 40 (reverse (map outOctets dgrams) ++ ds))
  modifyIORef' (wFlying w) (++ [ ToServer (cHome c) d | Outgoing _ d _ <- dgrams ])
  writeIORef (cDeadline c) (case [ t | Deadline t <- outs ] of
    [] -> Nothing
    ts -> Just (last ts))
  now <- readIORef (wNow w)
  let wanted = sum [ n | ToEndpoint (WantIds n) <- outs ]
  ids <- atomicModifyIORef' (wIds w) (\k -> (k + fromIntegral wanted, [ k .. ]))
  when (wanted > 0) $ client w c (input (cShell c) now (LocalIds [ (ConnectionId (B.cons 0x33 (B.drop 1 (big64 k))), ResetToken (big64 k <> big64 k)) | k <- take wanted ids ]))
  is <- atomicModifyIORef' (cApp c) (A.step (A.Outputs outs))
  mapM_ (client w c . input (cShell c) now) is

big64 :: Word64 -> ByteString
big64 x = B.pack [ fromIntegral (x `shiftR` s) | s <- [56, 48 .. 0] ]

-- | The next datagram in flight at its end. One for an address no client
-- is at reaches them all, as if whoever is there passed it on.
fly :: World -> IO ()
fly w = atomicModifyIORef' (wFlying w) (\fs -> (drop 1 fs, take 1 fs)) >>= \fs -> case fs of
  [ToServer from d] -> arrives w from d
  [ToClient to d] -> do
    cs <- readIORef (wClients w)
    now <- readIORef (wNow w)
    let there = [ c | c <- cs, cHome c == to ]
    forM_ (if null there then cs else there) $ \c -> do
      deaf <- readIORef (cDeaf c)
      unless deaf $ client w c (receive (cShell c) now clientPath d)
  _ -> pure ()

------------------------------------------------------------------------
-- The moves

make :: World -> Move -> IO ()
make w m = readIORef (wWrong w) >>= \bad -> when (null bad) $ do
  now <- readIORef (wNow w)
  sent <- readIORef (wSent w)
  case m of
    Connect n -> do
      k <- length <$> readIORef (wClients w)
      -- each its own first ID; the same of its own, as no client is told of the others
      r <- newClient (wOptions w) now (clientStartFor defaultSetup { suClientDcid = B.cons (fromIntegral k) (B.replicate 7 0x22) })
      case r of
        Right (sh, first) -> do
          c <- Client sh (placeOf n) <$> newIORef Nothing <*> newIORef (A.newApp T.Client A.Sink 5000) <*> newIORef False
          modifyIORef' (wClients w) (++ [c])
          client w c (pure first)
        Left e -> wrong w e
    Pump n -> replicateM_ n (fly w)
    Lose n -> modifyIORef' (wFlying w) (drop n)
    Again p n cs | d : _ <- drop n sent -> arrives w (placeOf p) (foldl' (changed sent) d cs)
    Junk p bs -> arrives w (placeOf p) bs
    Shaped p b v n rest | d : _ <- drop n sent -> arrives w (placeOf p) (shaped b v (idIn d) rest)
    Sealed p n lvl off pad body -> nth n (readIORef (wClients w)) $ \c -> sealed c lvl off pad body >>= mapM_ (arrives w (placeOf p))
    Long p -> truncatedDatagram (wEndpoint w) now (pathFrom (placeOf p)) >>= mapM_ (answer w)
    Deaf n -> nth n (readIORef (wClients w)) $ \c -> writeIORef (cDeaf c) True
    Says n sid len fin -> nth n (readIORef (wClients w)) $ \c -> do
      confirmed <- (== Confirmed) . connState <$> shellConn (cShell c)
      when confirmed $ do
        is <- atomicModifyIORef' (cApp c) (A.step (A.Command (A.Put (StreamId sid) (B.replicate len 7) fin)))
        mapM_ (client w c . input (cShell c) now) is
    Consumes sid -> nth 0 (living w) $ \(h, s) -> do
      is <- atomicModifyIORef' (sApp s) (A.step (A.Command (A.Consume (StreamId sid))))
      tellApp w h s is
    Goodbye n -> nth n (living w) $ \(h, s) -> entry w h s (input (sShell s) now (Shutdown 0 "done"))
    NoMore -> refuseNew (wEndpoint w) now >>= mapM_ (answer w)
    Wait ms -> let end = later now ms in timers w end >> writeIORef (wNow w) end
    _ -> pure ()
  where
    nth n get f = get >>= \xs -> case xs of
      [] -> pure ()
      _ -> f (xs !! (n `mod` length xs))

living :: World -> IO [(ConnHandle, Serving)]
living w = readIORef (wServers w) >>= filterOver . M.toList
  where
    filterOver xs = concat <$> mapM (\x -> (\over -> [ x | not over ]) <$> readIORef (sOver (snd x))) xs

-- | The ID a datagram went to.
idIn :: ByteString -> ByteString
idIn d = case B.uncons d of
  Just (b, rest) | b >= 0x80, Just (n, r) <- B.uncons (B.drop 4 rest) -> B.take (fromIntegral n) r
                 | b < 0x80 -> B.take 8 rest
  _ -> B.empty

shaped :: Word8 -> Word32 -> ByteString -> ByteString -> ByteString
shaped b v to rest
  | b >= 0x80 = B.concat [B.singleton b, B.drop 4 (big64 (fromIntegral v)), B.singleton (fromIntegral (B.length to)), to, rest]
  | otherwise = B.concat [B.singleton b, to, rest]

changed :: [ByteString] -> ByteString -> Change -> ByteString
changed sent d c = case c of
  Flip k x | (l, r) <- B.splitAt (k `mod` max 1 (B.length d)) d, Just (y, r') <- B.uncons r -> l <> B.cons (x `xor` y) r'
           | otherwise -> d
  Cut n -> B.take (B.length d - n) d
  Join n -> B.concat (d : take 1 (drop n sent))
  Pad n -> d <> B.replicate n 0

-- | A packet of a client's own, if it has the level's keys still.
sealed :: Client -> Level -> Int -> Int -> Body -> IO (Maybe ByteString)
sealed c lvl off pad body = do
  conn <- shellConn (cShell c)
  case K.writeKey lvl (connKeys conn) of
    Nothing -> pure Nothing
    Just (k, phase) -> keyFor (cShell c) k >>= \mk -> case mk of
      Nothing -> pure Nothing
      Just keys -> do
        let ConnectionId to = connPeerId conn
            next = S.nextPacketNumber (connSpace lvl conn)
            pn = if off < 0 then next - min next (fromIntegral (negate off)) else next + fromIntegral off
            plain = B.take 1400 (case body of
              Frames fs -> encodeFrames fs
              Octets bs -> bs)
            payload = plain <> B.replicate (max (min pad (1400 - B.length plain)) (4 - B.length plain)) 0
            long ty = longHeader ty to (suClientScid defaultSetup) B.empty 2 pn (B.length payload + 16)
            header = case lvl of
              InitialSpace -> long Initial
              HandshakeSpace -> long Handshake
              ApplicationSpace -> shortHeader to False phase 2 pn
        Just <$> sealWith keys (OutPacket lvl (K.KeyId 0) pn header (B.length header - 2) payload)

-- | The timers up to a time, each at its own; what is sent meanwhile is
-- delivered only when a move says so.
timers :: World -> Time -> IO ()
timers w end = go (0 :: Int)
  where
    go n | n > 20000 = wrong w "timers without end"
    go n = do
      ss <- living w
      cs <- readIORef (wClients w)
      now <- readIORef (wNow w)
      bad <- readIORef (wWrong w)
      ds <- (++) <$> mapM (\(h, s) -> fmap (\t -> (t, writeIORef (sDeadline s) Nothing >> readIORef (wNow w) >>= \t' -> entry w h s (input (sShell s) t' Timeout))) <$> readIORef (sDeadline s)) ss
                 <*> mapM (\c -> fmap (\t -> (t, writeIORef (cDeadline c) Nothing >> readIORef (wNow w) >>= \t' -> client w c (input (cShell c) t' Timeout))) <$> readIORef (cDeadline c)) cs
      case sortOn fst [ d | Just d <- ds ] of
        (t, fire) : _ | t <= end, null bad -> writeIORef (wNow w) (max now t) >> fire >> go (n + 1)
        _ -> pure ()

------------------------------------------------------------------------
-- The property

survives :: Attack -> Property
survives a = within 60000000 $ ioProperty $ do
  w <- newWorld a
  r <- try (mapM_ (make w) (aMoves a) >> finish w) :: IO (Either SomeException ())
  bad <- readIORef (wWrong w)
  got <- readIORef (wSeen w)
  _ <- evaluate (length bad)
  pure $ tabulate "seen" (Set.toList got) $ case r of
    Left e -> counterexample ("thrown: " ++ show e) False
    Right () -> bad === []

-- | All gone silent: an hour later nothing is left.
finish :: World -> IO ()
finish w = do
  cs <- readIORef (wClients w)
  forM_ cs $ \c -> closeShell (cShell c) >> writeIORef (cDeaf c) True >> writeIORef (cDeadline c) Nothing
  writeIORef (wClients w) []
  make w (Wait 3600000)
  bad <- readIORef (wWrong w)
  when (null bad) $ do
    ss <- readIORef (wServers w)
    forM_ (M.toList ss) $ \(h, s) -> do
      over <- readIORef (sOver s)
      unless over $ wrong w (show h ++ " never ends")
      feedProblems (sFeed s) >>= mapM_ (wrong w)
    now <- readIORef (wNow w)
    _ <- truncatedDatagram (wEndpoint w) now path
    counts <- shellCounts (wEndpoint w)
    when (counts /= EndpointCounts 0 0 0 0 0 0 0 0) $ wrong w ("left in the endpoint: " ++ show counts)
  readIORef (wServers w) >>= mapM_ (closeShell . sShell)
  closeEndpointShell (wEndpoint w)
