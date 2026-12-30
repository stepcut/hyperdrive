{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Attacks on a whole QUIC server (docs/quic-design.md, step 6): its real
-- threads, over a socket the test makes up, with clients that lose,
-- repeat, alter and reorder what is sent, come and go, forge datagrams and
-- ask for what the protocol does badly; and an end that may come at any
-- moment. Whatever happened, nothing may be left, and a client that
-- behaves must have been served.
--
-- The threads take their turns as they like, so an attack that failed may
-- pass when it is made again. More of them:
-- @--quickcheck-tests=2000 -p '/under attack/'@. (100 is what tasty says when
-- nobody did, and is taken for 40.)
module HostileTests (hostileTests) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.IORef
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Word (Word16, Word64)
import Foreign.C.Error
import GHC.Conc (ThreadStatus(..), listThreads, threadStatus)
import GHC.Conc.Sync (threadLabel)
import Hyperdrive.QUIC.Connection.Types hiding (Ended, SendFailed)
import Hyperdrive.QUIC.Endpoint hiding (countConnections, countStandIns)
import Hyperdrive.QUIC.Error (connectionRefused, internalError, invalidToken)
import Hyperdrive.Server.QUIC
import Hyperdrive.Server.QUIC.Inbox
import Hyperdrive.Server.QUIC.Protocol (Action(..), Connection(..), Ended(..), Event(..), Protocol(..), Running(..), Said(..))
import Hyperdrive.Server.Settings
import Hyperdrive.Server.UDP
import OwnerTests (flipped, soon)
import QuicTests
import System.Mem (performMajorGC)
import System.Timeout (timeout)
import Test.QuickCheck hiding (within)
import Test.Tasty (TestTree, adjustOption, testGroup)
import Test.Tasty.QuickCheck (QuickCheckTests(..), testProperty)

hostileTests :: TestTree
hostileTests = adjustOption fewer $ testGroup "quic, under attack"
  [ testProperty "nothing is left, and a client that behaves is served" (withMaxShrinks 60 survives) ]
  where fewer (QuickCheckTests n) = QuickCheckTests (if n == 100 then 40 else n)

------------------------------------------------------------------------------
-- Attacks
------------------------------------------------------------------------------

data Attack = Attack
  { aSeed    :: Word64
  , aHabits  :: Habits
  , aSetting :: Setting
  , aMoves   :: [Move]
  , aEnd     :: End
  , aWhen    :: Maybe Int    -- ^ after the moves, or this many microseconds into them
  , aBlocked :: Bool         -- ^ and with a socket that takes nothing any more
  } deriving Show

-- | How many of a hundred, of the datagrams each way or of the calls.
data Habits = Habits { hLose, hTwice, hAlter, hHold, hCut, hRefuse, hStray, hBadStart :: Int }
  deriving (Eq, Show)

data Setting = Usual | EveryRetry | FewConnections | Tight
  deriving (Eq, Show, Enum, Bounded)

data End = Returns | Throws | IsShut | IsInterrupted | Fails Int
  deriving (Eq, Show)

data Move
  = Connect
  | Ask Int Ask             -- ^ by one of the attackers
  | Junk Int                -- ^ so many random octets
  | Again                   -- ^ something a client sent, from anywhere, altered or not
  | Forge Int               -- ^ the header of a packet, and nothing behind it
  | Odd Int                 -- ^ something the socket refuses
  | Errs Int                -- ^ an error of receiving, though not a fatal one
  | Block | Unblock
  | Migrate Int
  | Vanish Int
  | Leave Int
  | Burst Int
  | Pause Int               -- ^ microseconds
  deriving (Eq, Show)

data Ask = Echo Int | Throw | CloseIt | Hang | Later | Forever
  deriving (Eq, Show)

genAttack :: Gen Attack
genAttack = do
  n <- chooseInt (0, 60)
  setting <- frequency [(4, pure Usual), (1, elements [EveryRetry, FewConnections, Tight])]
  Attack <$> arbitrary <*> habits <*> pure setting <*> vectorOf n move
    <*> oneof [pure Returns, pure Throws, pure IsShut, pure IsInterrupted, Fails <$> elements (map fst fatal)]
    <*> frequency [(2, pure Nothing), (1, Just <$> chooseInt (0, 60000)), (1, Just <$> chooseInt (0, 400000))]
    <*> frequency [(4, pure False), (1, pure True)]
  where
    habit most = frequency [(2, pure 0), (3, chooseInt (1, most))]
    habits = Habits <$> habit 25 <*> habit 25 <*> habit 25 <*> habit 40 <*> habit 10 <*> habit 25 <*> habit 30 <*> habit 30
    who = chooseInt (0, 5)
    move = frequency
      [ (5, pure Connect), (8, Ask <$> who <*> ask), (3, Junk <$> chooseInt (0, 1500)), (4, pure Again), (4, Forge <$> chooseInt (0, 3))
      , (2, Odd <$> chooseInt (0, 7)), (2, Errs <$> elements [4, 105, 111, 12]), (1, pure Block), (2, pure Unblock)
      , (2, Migrate <$> who), (1, Vanish <$> who), (1, Leave <$> who), (1, Burst <$> chooseInt (1, 300)), (6, Pause <$> chooseInt (0, 20000)) ]
    ask = frequency [(4, Echo <$> elements [1, 100, 3000, 20000]), (1, pure Throw), (1, pure CloseIt), (1, pure Hang), (2, pure Later), (1, pure Forever)]

-- | The errors that end a server, and how they read.
fatal :: [(Int, String)]
fatal = [(9, "Bad file descriptor"), (88, "Socket operation on non-socket"), (22, "Invalid argument"), (14, "Bad address")]

shrinkAttack :: Attack -> [Attack]
shrinkAttack a =
  [ a { aMoves = ms } | ms <- shrinkList (const []) (aMoves a) ]
  ++ [ a { aHabits = none } | aHabits a /= none ]
  ++ [ a { aSetting = Usual } | aSetting a /= Usual ]
  ++ [ a { aBlocked = False } | aBlocked a ]
  where none = Habits 0 0 0 0 0 0 0 0

------------------------------------------------------------------------------
-- Chance, for many threads
------------------------------------------------------------------------------

newtype Dice = Dice (IORef Word64)

-- | splitmix64
draw :: Dice -> IO Word64
draw (Dice ref) = mix <$> atomicModifyIORef' ref (\s -> let s' = s + 0x9e3779b97f4a7c15 in (s', s'))
  where
    mix z0 = let z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
                 z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
             in z2 `xor` (z2 `shiftR` 31)

below :: Dice -> Int -> IO Int
below d n = (\w -> fromIntegral (w `mod` fromIntegral (max 1 n))) <$> draw d

chance :: Dice -> Int -> IO Bool
chance d percent = (< percent) <$> below d 100

octets :: Dice -> Int -> IO ByteString
octets d n = B.pack <$> replicateM n (fromIntegral <$> draw d)

altered :: Dice -> ByteString -> IO ByteString
altered d bs
  | B.null bs = pure bs
  | otherwise = do
      i <- below d (B.length bs)
      x <- below d 255
      let (a, b) = B.splitAt i bs
      pure (a <> B.cons (B.head b `xor` fromIntegral (x + 1)) (B.drop 1 b))

------------------------------------------------------------------------------
-- The protocol
------------------------------------------------------------------------------

-- | What was called of one connection's, newest first, and by which thread.
type Calls = TVar [(String, ThreadId)]

data Watch = Watch
  { wLives    :: TVar [Calls]
  , wHandlers :: TVar Int      -- ^ now
  , wBegun    :: TVar Int
  , wThrown   :: TVar Int      -- ^ by the protocol
  , wHung     :: TVar Int
  , wNoPeer   :: TVar Int      -- ^ connections whose client's address was ours
  }

-- | It gives back what a stream says, but for some words.
protocolOf :: Dice -> Habits -> IORef Bool -> Watch -> Protocol
protocolOf d habits on w = Protocol "h3" 0x102 0x100 $ \c _ -> do
  calls <- newTVarIO []
  atomically (modifyTVar' (wLives w) (calls :))
  let note what = myThreadId >>= \t -> atomically (modifyTVar' calls ((what, t) :))
  bad <- (&&) <$> readIORef on <*> chance d (hBadStart habits)
  when bad $ note "throws" >> throws
  note "start"
  same <- (== local c) <$> peer c
  when same $ more (wNoPeer w)
  ready <- newTVarIO []
  let handler act = fork c $ bracket_
        (atomically (modifyTVar' (wHandlers w) (+ 1) >> modifyTVar' (wBegun w) (+ 1)))
        (atomically (modifyTVar' (wHandlers w) (subtract 1))) act
      event = \case
        Arrived _ "throw" _ -> note "over" >> throws
        Arrived _ "close" _ -> Said [Close 5 "asked"] Nothing <$ note "over"
        Arrived _ "hang" _ -> more (wHung w) >> nothing <$ (forever (threadDelay 1000000) :: IO ())
        Arrived _ "forever" _ -> nothing <$ handler (forever (threadDelay 1000))
        Arrived s "later" _ -> do
          handler $ do
            below d 5000 >>= threadDelay
            atomically (modifyTVar' ready (Send s ["later"] True :))
            wake c
          pure nothing
        Arrived s bs fin -> pure (Said [Send s [bs] fin] Nothing)
        _ -> pure nothing
  pure (Running
    { runEvent = \_ e -> note (case e of { PeerAllows _ _ -> "allows"; Arrived {} -> "arrived"; _ -> "event" }) >> event e
    , runTick = \_ -> note "tick" >> atomically (swapTVar ready []) >>= \as -> pure (Said (reverse as) Nothing)
    , runStop = \_ -> nothing <$ note "stop"
    , runEnd = \why -> note (if why == Broke then "broke" else "end") }, nothing)
  where
    nothing = Said [] Nothing
    more v = atomically (modifyTVar' v (+ 1))
    throws :: IO a
    throws = more (wThrown w) >> throwIO (userError bug)

bug :: String
bug = "the protocol's bug"

-- | The start first; then, if it did not throw, the rest, with the end
-- once and last, and the stop once at most; what the client allows before
-- what it sends; after a close or a bug only the end; all by one thread.
inOrder :: [(String, ThreadId)] -> Property
inOrder calls = counterexample (show names) $ case names of
  ["throws"] -> property True
  "start" : rest@(_ : _) -> conjoin
    [ property (isEnd (last rest)), length (filter isEnd rest) === 1
    , property ("arrived" `notElem` takeWhile (/= "allows") rest)
    , property (length (dropWhile (/= "over") rest) `elem` [0, 2])
    , property (length (filter (== "stop") rest) <= 1)
    , property (all ((== map snd (take 1 calls)) . pure . snd) calls) ]
  _ -> property False
  where
    names = map fst calls
    isEnd = (`elem` ["end", "broke"])

------------------------------------------------------------------------------
-- What lies between
------------------------------------------------------------------------------

data Ground = Ground
  { gPlace :: Place
  , gDice  :: Dice
  , gHabits :: Habits
  , gOn    :: IORef Bool                 -- ^ whether anything goes wrong
  , gSent  :: IORef [ByteString]         -- ^ by clients, some of the last
  , gThem  :: IORef [Attacker]           -- ^ newest first
  , gAll   :: IORef [Client]             -- ^ and those that behave
  , gPort  :: IORef Word16               -- ^ the next free one
  }

data Attacker = Attacker
  { kClient :: Client
  , kPort   :: IORef Word16              -- ^ where the server sees it
  , kThere  :: IORef Bool
  , kAsked  :: IORef (Map.Map StreamId ByteString)
  , kSlow   :: IORef Bool                -- ^ its handshake was waited for in vain
  }

-- | Lose it, or give it on: twice, altered, cut or later.
mangled :: Ground -> (ByteString -> IO ()) -> ByteString -> IO ()
mangled g give bs = readIORef (gOn g) >>= \on -> if not on then give bs else do
  let does h = chance (gDice g) (h (gHabits g))
  lost <- does hLose
  unless lost $ do
    twice <- does hTwice
    when twice (give bs)
    alter <- does hAlter
    cut <- does hCut
    bs' <- if alter then altered (gDice g) bs else if cut then (`B.take` bs) <$> below (gDice g) (B.length bs) else pure bs
    late <- does hHold
    if late then void (forkIO (below (gDice g) 10000 >>= threadDelay >> give bs')) else give bs'

-- | The place's, but it refuses things, and calls for no reason.
hostileSocket :: Ground -> UdpSocket
hostileSocket g = base
  { sendOne = \p bs -> do
      open <- (== 0) <$> readTVarIO (nClosed net)
      refuse <- (&&) <$> readIORef (gOn g) <*> chance (gDice g) (hRefuse (gHabits g))
      if open && refuse then answers (B.length bs) <$> below (gDice g) 6 else sendOne base p bs
  , onReadable = stray (readTVar (nIn net) >>= check . not . null) (onReadable base)
  , onWritable = stray (readTVar (nBlocked net) >>= check . not) (onWritable base) }
  where
    net = pNet (gPlace g)
    base = netSocket net
    answers size = \case
      0 -> SendFailed eCONNREFUSED
      1 -> SendFailed eNOBUFS
      2 -> SendFailed ePERM
      -- a path that takes no 1200 octets is none for QUIC, and the end of
      -- the connection
      3 | size > 1200 -> TooLarge
      _ -> WouldBlock
    stray ready usual act = do
      early <- (&&) <$> readIORef (gOn g) <*> chance (gDice g) (hStray (gHabits g))
      if not early then usual act else do
        micros <- below (gDice g) 5000
        t <- mask_ $ forkIOWithUnmask $ \u -> u (void (timeout micros (atomically ready))) >> act
        pure (killThread t)

newPort :: Ground -> IO Word16
newPort g = atomicModifyIORef' (gPort g) (\p -> (p + 1, p))

connects :: Ground -> IO Attacker
connects g = do
  port <- newPort g
  box <- newInbox =<< newBudget 100000000
  seen <- newIORef port
  there <- newIORef True
  let path = flipped (at port)
      net = pNet (gPlace g)
      sends bs = readIORef there >>= \h -> when h $ do
        now <- readIORef seen
        let own = B.copy bs
        atomicModifyIORef' (gSent g) (\old -> (take 40 (own : old), ()))
        mangled g (arrive net . Got (at now)) own
  listens g there box path port
  c <- clientOver (pClients (gPlace g)) path (netSocket net) { sendOne = \_ bs -> Gone <$ sends bs } box
  atomicModifyIORef' (gAll g) (\cs -> (c : cs, ()))
  Attacker c seen there <$> newIORef Map.empty <*> newIORef False

-- | What is sent to this port goes to that inbox.
listens :: Ground -> IORef Bool -> Inbox -> PathInfo -> Word16 -> IO ()
listens g there box path port = atomically $ modifyTVar' (nOut (pNet (gPlace g))) $ Map.insert (pathRemote (at port)) $
  mangled g (\bs -> readIORef there >>= \h -> when h (void (putDatagram box path bs))) . B.copy

-- | On its next stream. False: not yet, within this time, or it is over.
putTo :: Int -> Attacker -> ByteString -> IO Bool
putTo micros k bs = timeout micros (atomically (readTVar (cHeard (kClient k)) >>= \os -> check (any may os || any over os) >> pure (not (any over os)))) >>= \case
  Nothing -> False <$ writeIORef (kSlow k) True
  Just False -> pure False
  Just True -> do
    s <- atomicModifyIORef' (kAsked k) $ \asked ->
      let s = StreamId (4 * fromIntegral (Map.size asked)) in (Map.insert s bs asked, s)
    True <$ says (kClient k) (StreamSend s [bs] True)
  where
    may = \case { PeerStreamLimit Bidirectional _ -> True; _ -> False }
    over = \case { ClosingUntil _ _ -> True; DrainingUntil _ _ -> True; Closed _ -> True; _ -> False }

-- | What came on a stream, and whether that is all.
gotOn :: Client -> StreamId -> STM (ByteString, Bool)
gotOn c s = (\parts -> (B.concat (map fst parts), any snd parts)) . pieces . reverse <$> readTVar (cHeard c)
  where pieces os = [ (bs, fin) | StreamData s' bs fin <- os, s' == s ]

-- | It asks, and is answered in full.
isServed :: String -> Attacker -> ByteString -> IO Property
isServed name k bs = do
  asked <- putTo 20000000 k bs
  n <- Map.size <$> readIORef (kAsked k)
  let s = StreamId (4 * fromIntegral (n - 1))
  ok <- soon ((== (bs, True)) <$> gotOn (kClient k) s)
  (got, fin) <- atomically (gotOn (kClient k) s)
  heard <- readTVarIO (cHeard (kClient k))
  let brief = reverse [ take 200 (show o) | o <- take 12 heard ]
  pure (counterexample (name ++ " was not served: " ++ show (asked, B.length got, fin) ++ unlines brief) (asked && ok))

------------------------------------------------------------------------------
-- The moves
------------------------------------------------------------------------------

makes :: Ground -> Move -> IO ()
makes g = \case
  Connect -> connects g >>= \k -> atomicModifyIORef' (gThem g) (\ks -> (k : ks, ()))
  -- time enough for a first flight that was lost, or few asks would be
  -- made; but only where it may help, and once
  Ask i what -> one i $ \k -> do
    vain <- (\there slow blocked -> not there || slow || blocked) <$> readIORef (kThere k) <*> readIORef (kSlow k) <*> readTVarIO (nBlocked net)
    void (putTo (if vain then 1000 else 1500000) k (wordOf what))
  Junk n -> octets dice n >>= from
  Again -> readIORef (gSent g) >>= \sent -> unless (null sent) $ do
    bs <- (sent !!) <$> below dice (length sent)
    change <- chance dice 50
    (if change then altered dice bs else pure bs) >>= from
  Forge n -> forged n >>= from
  Odd n -> arrive net (Refused (toEnum (n `mod` 8)))
  Errs e -> arrive net (RecvFailed (Errno (fromIntegral e)))
  Block -> atomically (writeTVar (nBlocked net) True)
  Unblock -> atomically (writeTVar (nBlocked net) False)
  Migrate i -> one i $ \k -> do
    port <- newPort g
    old <- readIORef (kPort k)
    -- what reaches it there reaches it here
    atomically $ modifyTVar' (nOut net) $ \out -> maybe out (\f -> Map.insert (pathRemote (at port)) f out) (Map.lookup (pathRemote (at old)) out)
    writeIORef (kPort k) port
  Vanish i -> one i $ \k -> writeIORef (kThere k) False
  Leave i -> one i $ \k -> says (kClient k) (Shutdown 7 "")
  Burst n -> replicateM_ n (below dice 60 >>= octets dice >>= from)
  Pause micros -> threadDelay micros
  where
    dice = gDice g
    net = pNet (gPlace g)
    one i act = readIORef (gThem g) >>= \ks -> unless (null ks) (act (ks !! (i `mod` length ks)))
    from bs = do
      port <- (\n -> if n < 2 then 53 else fromIntegral (20000 + n)) <$> below dice 40
      arrive net (Got (at port) bs)
    wordOf = \case
      Echo n -> B.replicate n 0x78
      Throw -> "throw"
      CloseIt -> "close"
      Hang -> "hang"
      Later -> "later"
      Forever -> "forever"
    forged = \case
      0 -> (\r -> B.pack [0xc0, 0, 0, 0, 1, 8] <> r) <$> octets dice 1194       -- an Initial, by its look
      1 -> (\r -> B.pack [0xc0, 0x1a, 0x2a, 0x3a, 0x4a, 8] <> r) <$> octets dice 1194
      2 -> (\r -> B.cons 0x40 r) <$> octets dice 40
      _ -> do
        r <- octets dice 100
        b <- below dice 256
        pure (B.cons (fromIntegral b .|. 0x80) (B.pack [0, 0, 0, 1] <> r))

------------------------------------------------------------------------------
-- One attack
------------------------------------------------------------------------------

data Over = Over deriving Show
instance Exception Over

survives :: Property
survives = forAllShrink genAttack shrinkAttack $ \a ->
  tabulate "end" [takeWhile (/= ' ') (show (aEnd a)) ++ maybe " after the moves" (const " during them") (aWhen a)] $
  tabulate "setting" [show (aSetting a)] $
  ioProperty (bracket (getNumCapabilities <* setNumCapabilities 4) setNumCapabilities (const (attack a)))

attack :: Attack -> IO Property
attack a = do
  before <- living
  watch <- Watch <$> newTVarIO [] <*> newTVarIO 0 <*> newTVarIO 0 <*> newTVarIO 0 <*> newTVarIO 0 <*> newTVarIO 0
  happened <- newIORef []
  r <- placed (fights a watch happened)
  let left = filter (`notElem` before) <$> living
  _ <- timeout 20000000 (untilIO (null <$> left))
  stay <- left >>= mapM (\t -> (,,) t <$> threadStatus t <*> threadLabel t)
  what <- readIORef happened
  pure $ cover 20 ("handlers" `elem` what) "a handler" $ cover 15 ("a call that threw" `elem` what) "a call that threw" $
    (tabulate "what happened" what (conjoin [r, counterexample "threads that are left" (stay === [])]))
  where
    -- one that has ended is listed for as long as anything refers to it
    living = performMajorGC >> listThreads >>= filterM (fmap (`notElem` [ThreadFinished, ThreadDied]) . threadStatus)

fights :: Attack -> Watch -> IORef [String] -> Place -> IO Property
fights a watch happened place0 = do
  dice <- Dice <$> newIORef (aSeed a)
  on <- newIORef False
  g <- Ground place dice (aHabits a) on <$> newIORef [] <*> newIORef [] <*> newIORef [] <*> newIORef 40000
  goods <- newTVarIO []
  mover <- newIORef (pure ())
  firstOne <- newIORef Nothing
  let claims p = atomically (modifyTVar' goods (p :))
      protocol = protocolOf dice (aHabits a) on watch
      net = pNet place
      action server = do
        atomically (writeTVar (pServer place) (Just server))
        good <- connects g
        writeIORef firstOne (Just good)
        isServed "the good one, before," good "before" >>= claims
        writeIORef on True
        case aWhen a of
          Nothing -> do
            mapM_ (makes g) moves
            -- nothing gets through a socket that takes nothing
            atomically (writeTVar (nBlocked net) False)
            isServed "the good one, during it," good (B.replicate 3000 0x61) >>= claims
            writeIORef on False
            isServed "the good one, after it," good "after" >>= claims
            -- which takes a handler and its 'wake'
            isServed "the good one, by a handler," good "later" >>= claims
            when (aSetting a `notElem` [FewConnections, Tight]) $ do
              fresh <- connects g
              isServed "a new one" fresh "fresh" >>= claims
          Just micros -> do
            gone <- newEmptyMVar
            t <- mask_ $ forkIOWithUnmask $ \u -> (void (try (u (mapM_ (makes g) moves)) :: IO (Either SomeException ()))) `finally` putMVar gone ()
            writeIORef mover (killThread t >> readMVar gone)
            threadDelay micros
        when (aBlocked a) $ atomically (writeTVar (nBlocked net) True)
        case aEnd a of
          Returns -> pure ()
          Throws -> throwIO Over
          IsShut -> quicShutdown server
          IsInterrupted -> do
            me <- myThreadId
            _ <- forkIO (throwTo me Over)
            threadDelay 30000000
          Fails e -> arrive net (RecvFailed (Errno (fromIntegral e))) >> threadDelay 30000000
  r <- timeout 60000000 (tryJust ours (withQuicOver (pSettings place) (pQuic place) protocol (pTimers place) (pClock place) (pure (hostileSocket g)) action))
  join (readIORef mover)
  writeIORef on False
  -- what the test holds back still goes to a socket that no one reads
  them <- readIORef (gThem g)
  honest <- forM them $ \k -> do
    asked <- readIORef (kAsked k)
    conjoin <$> forM (Map.toList asked) (\(s, bs) -> do
      (got, _) <- atomically (gotOn (kClient k) s)
      pure (counterexample ("another's octets: " ++ show (B.take 50 got)) (got `B.isPrefixOf` bs)))
  -- with habits none, it hears of the server's failure
  told <- readIORef firstOne >>= \case
    Just k | failing, aWhen a == Nothing, not (aBlocked a) ->
      soon (any (\case { DrainingUntil _ (ClosedByPeer (TransportCode e _) _) -> e == internalError; _ -> False }) <$> readTVar (cHeard (kClient k)))
    _ -> pure True
  -- what was held back for a while has come, and been read
  threadDelay 30000
  hung <- (> 0) <$> readTVarIO (wHung watch)
  heard <- mapM (readTVarIO . cHeard) =<< readIORef (gAll g)
  let unfair = [ (served', why) | os <- heard, let served' = or [ True | StreamData {} <- os ]
               , why <- [ why | ClosingUntil _ why <- os ] ++ [ why | DrainingUntil _ why <- os ], not (fair hung served' why) ]
  lives <- mapM (fmap reverse . readTVarIO) =<< readTVarIO (wLives watch)
  -- those killed at the end are not waited for
  _ <- timeout 2000000 (atomically (readTVar (wHandlers watch) >>= check . (== 0)))
  handlers <- readTVarIO (wHandlers watch)
  begun <- readTVarIO (wBegun watch)
  thrown <- readTVarIO (wThrown watch)
  strange <- readTVarIO (wNoPeer watch)
  let reported what = soon (any ((what `isInfixOf`) . show) <$> readTVar (pReports place))
  bugTold <- if thrown > 0 then reported bug else pure True
  endTold <- case aEnd a of { Fails e -> reported (reads' e); _ -> pure True }
  reports <- map show <$> readTVarIO (pReports place)
  counts <- readTVarIO (pServer place) >>= mapM quicCounts
  served' <- readTVarIO goods
  writeIORef happened $ concat
    [ [ "connections" | not (null (drop 1 lives)) ], [ "handlers" | begun > 0 ], [ "a call that threw" | any (bug `isInfixOf`) reports ]
    , [ "blocked" | Just c <- [counts], countBlocked c > 0 ], [ "sends refused" | Just c <- [counts], not (null (countSendErrnos c)) ]
    , [ "stateless replies" | Just c <- [counts], countReplies c > 0 ], [ "errors of receiving" | Just c <- [counts], not (null (countRecvErrnos c)) ] ]
  pure $ conjoin $ served' ++ honest ++
    [ counterexample "how it ended" (ended (aEnd a) r)
    , counterexample ("closed for (and whether it had been served): " ++ show unfair) (null unfair)
    , counterexample "the good one was not told of the failure" told
    , counterexample "the protocol's bug was not reported" bugTold
    , counterexample "the failure was not reported" endTold
    , counterexample "connections whose client's address is ours" (strange === 0)
    , counterexample "ended as if the driver had failed" (failing || hung || "broke" `notElem` concatMap (map fst) lives)
    , conjoin [ counted c | Just c <- [counts] ]
    , counterexample "handlers" (handlers === 0)
    , conjoin (map inOrder lives)
    , counterexample "bugs" (fmap countBugs counts === Just 0)
    , counterexample ("reports: " ++ show (sort reports)) (all expected reports) ]
  where
    -- what is altered does not open, so that neither side has a mistake of
    -- the other's to close for; but a Retry's token is looked at before,
    -- and is good for the one address
    fair hung served' = \case
      ClosedByUs (ApplicationCode 7) _ -> True
      ClosedByPeer (ApplicationCode c) _ -> c `elem` [5, 0x100, 0x102]
      ClosedByPeer (TransportCode e _) _ -> e == internalError && failing
        || not served' && (e == connectionRefused || e == invalidToken && spoilt)
      -- the close was lost, and what answers for the connection gone
      ResetByPeer -> hung || lossy
      _ -> False
    -- with the usual setting too there are Retries, from ten handshakes at once
    spoilt = hAlter (aHabits a) > 0 || or [ True | Migrate _ <- aMoves a ]
    lossy = any ((> 0) . ($ aHabits a)) [hLose, hAlter, hCut, hRefuse] || aSetting a == Tight || aBlocked a
      || or [ True | m <- aMoves a, case m of { Block -> True; Migrate _ -> True; _ -> False } ]
    reads' e = maybe "?" id (lookup e fatal)
    -- all that came was looked at before the good one was served at last
    counted c = conjoin $
      [ counterexample "datagrams counted" (countReceived c > 0 && not (null (countPut c))) ]
      ++ [ counterexample "errors of receiving"
             ([ (e, n) | (e, n) <- countRecvErrnos c, e `notElem` map fst fatal ] === Map.toList (Map.fromListWith (+) [ (e, 1) | Errs e <- aMoves a, e /= 4 ]))
         | aWhen a == Nothing ]
      ++ [ counterexample "what the socket refused" (sum (map snd (countRefused c)) === length [ () | Odd _ <- aMoves a ]) | aWhen a == Nothing ]
    failing = case aEnd a of { Fails _ -> True; _ -> False }
    place = place0
      { pSettings = few (pSettings place0) { settingsShutdownGrace = 100000, settingsHandlerGrace = 100000 }
      , pQuic = case aSetting a of
          EveryRetry -> (pQuic place0) { quicEndpoint = defaultEndpointSettings { esAdmission = defaultAdmissionSettings { alwaysRetry = True } } }
          Tight -> (pQuic place0) { quicInboxes = 60000, quicHeld = 20000 }
          _ -> pQuic place0 }
    few s = if aSetting a == FewConnections then s { settingsMaxConnections = Just 3 } else s
    -- one that hangs may keep the whole of a small budget
    moves = if aSetting a == Tight then filter (\case { Ask _ Hang -> False; _ -> True }) (aMoves a) else aMoves a
    ended end r = counterexample (maybe "not in 60 s" (either show (const "it returned")) r) $ case (end, r) of
      (_, Nothing) -> False
      (Returns, Just (Right ())) -> True
      (IsShut, Just (Right ())) -> True
      (Throws, Just (Left e)) -> isOver e
      (IsInterrupted, Just (Left e)) -> isOver e
      (Fails n, Just (Left e)) -> reads' n `isInfixOf` show e
      _ -> False
    -- the test's own end by whoever runs it is not the server's
    ours e = case fromException e of
      Just (SomeAsyncException _) -> Nothing
      Nothing -> Just (e :: SomeException)
    isOver :: SomeException -> Bool
    isOver e = maybe False (const True) (fromException e :: Maybe Over)
    expected s = any (`isInfixOf` s) (bug : [ reads' e | Fails e <- [aEnd a] ] ++ ["No buffer space", "Connection refused", "Cannot allocate memory", "resource exhausted"])
