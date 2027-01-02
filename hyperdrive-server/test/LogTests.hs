{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Where the logs in qlog and the secrets go (docs/quic-design.md, part
-- 6f): a whole server that logs; then the log alone, its steps given by
-- the test, with each limit, a writer that is held up, and files that
-- cannot be made or written.
--
-- A writer is held up by a key file that is a FIFO: it waits there until
-- someone opens the other end.
module LogTests (logTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Bits ((.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.ByteString (ByteString)
import Data.Char (isHexDigit)
import Data.IORef
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, sort)
import Data.Maybe (isJust)
import Hyperdrive.QUIC.Connection (newConn)
import Hyperdrive.QUIC.Connection.Types hiding (Ended, SendFailed)
import Hyperdrive.QUIC.Qlog (Events(..), stepEvents)
import Hyperdrive.QUIC.Time
import Hyperdrive.Server.QUIC
import Hyperdrive.Server.QUIC.Log hiding (QlogSettings(..), LogCounts(..), defaultQlogSettings)
import Hyperdrive.Server.QUIC.Protocol (Action(..), Event(..), Said(..))
import Hyperdrive.Server.Settings
import Hyperdrive.Server.QUIC.Inbox (tell)
import OwnerTests hiding (settings)
import qualified OwnerTests
import QlogCheck
import QuicTests hiding (at)
import System.Directory
import System.FilePath ((</>))
import System.IO (IOMode(..), withBinaryFile)
import System.Posix.Files (createNamedPipe, createSymbolicLink, fileMode, fileSize, getFileStatus, setFileMode)
import System.Posix.Temp (mkdtemp)
import System.Timeout (timeout)
import Test.QuickCheck hiding ((.&.), again, within)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

logTests :: TestTree
logTests = testGroup "logs"
  [ testGroup "of a server"
      [ testProperty "a file for each connection, whole, and every connection's secrets" (once serverLogs)
      , testProperty "a directory that is not there: one report, and the connections go on" (once noDirectory)
      , testProperty "a writer held up as the server ends: all is written first" (once writtenAtEnd)
      , testProperty "a connection's log ends with it: another may be open then" (once endsWithIt)
      , testProperty "events that cannot be made: that log ends, and its connection does not" (once encoderThrows)
      , testProperty "a first step whose events cannot be made: no file, and the next connection has its log" (once beginThrows)
      , testProperty "the secrets alone" (once secretsAlone)
      ]
  , testGroup "limits"
      [ testProperty "the files of a server's life" (once filesLimit)
      , testProperty "the files open at once" (once openLimit)
      , testProperty "the octets of a file" (once fileSizeLimit)
      , testProperty "the octets of all files" (once allSizeLimit)
      , testProperty "the octets that wait: what is missed is counted, and said" (once queueFull)
      , testProperty "the octets that wait, at a log's beginning: its first step is in it, or there is none" (once beginsWhole)
      , testProperty "what a step that is missed said once is said later" (once saidLater)
      , testProperty "a file that could not hold its beginning is not made" (once tooSmall)
      , testProperty "what does not fit in the queue is not in the sum of all files" (once refusedByQueue)
      , testProperty "what is missed at the end is said too" (once missedAtEnd)
      , testProperty "the secrets that wait, and those of a server's life" (once secretsLimit)
      ]
  , testGroup "the files"
      [ testProperty "one that takes nothing ends all logging, with one report" (once fullDisk)
      , testProperty "the secrets are added to a file there is, whose mode stays" (once keyFileThere)
      , testProperty "a symbolic link is not followed" (once symbolicLink)
      , testProperty "a writer that hangs is left behind" (once writerHangs)
      ]
  ]

------------------------------------------------------------------------------
-- Of a server
------------------------------------------------------------------------------

withDirectory :: (FilePath -> IO a) -> IO a
withDirectory = bracket (getTemporaryDirectory >>= \t -> mkdtemp (t </> "hyperdrive-log-")) removeDirectoryRecursive

-- | Gives back what it is sent.
echoes :: Script
echoes = script { onEvent = \_ -> \case
  Arrived s bs fin -> pure (Said [Send s [bs] fin] Nothing)
  _ -> pure silent }

-- | Three connections, one after another, each answered and closed; with
-- the server's reports and what it counted at its end. What is given is
-- done when they have gone, before the server ends.
threeServed :: (QuicSettings -> QuicSettings) -> IO () -> IO (Property, [String], QuicCounts)
threeServed change atTheEnd = do
  (protocol, _) <- scripted echoes
  reports <- newTVarIO []
  result <- newIORef Nothing
  ok <- placed $ \p -> do
    let settings = (pSettings p) { settingsOnException = \e -> atomically (modifyTVar' reports (show e :)) }
    r <- withQuicOver settings (change quiet) protocol (pTimers p) (pClock p) (pure (netSocket (pNet p))) $ \server -> do
      atomically (writeTVar (pServer p) (Just server))
      rs <- forM [50001 .. 50003] $ \port -> do
        c <- clientAt (pClients p) (pNet p) port
        asks c request "what no log may hold"
        r <- QuicTests.hears c (StreamData request "what no log may hold" True)
        says c (Shutdown 7 "done")
        pure r
      _ <- timeout 20000000 (untilIO ((== 0) . countOwners <$> quicCounts server))
      atTheEnd
      pure (conjoin rs)
    counts <- readTVarIO (pServer p) >>= mapM quicCounts
    writeIORef result counts
    pure r
  said <- readTVarIO reports
  counts <- readIORef result >>= maybe (fail "no server") pure
  pure (ok, said, counts)

serverLogs :: Property
serverLogs = ioProperty $ withDirectory $ \dir -> do
  let keys = dir </> "keys.log"
      logs = dir </> "qlog"
  createDirectory logs
  (ok, said, counts) <- threeServed (\q -> q { quicQlog = Just (defaultQlogSettings logs), quicKeyLog = Just keys }) (pure ())
  files <- sort <$> listDirectory logs
  each <- forM files $ \f -> do
    octets <- B.readFile (logs </> f)
    mode <- (.&. 0o777) . fileMode <$> getFileStatus (logs </> f)
    pure (conjoin [ counterexample f (wellNamed f octets), wholeLog octets, mode === 0o600, property (not ("what no log may hold" `B.isInfixOf` octets)) ], octets)
  secrets <- B.readFile keys
  keyMode <- (.&. 0o777) . fileMode <$> getFileStatus keys
  let ls = map BC.words (BC.lines secrets)
  pure $ conjoin
    [ ok, said === [], countLogs counts === Just (LogCounts 3 0 0 0 0)
    , length files === 3, conjoin (map fst each), keyMode === 0o600
    , counterexample "four secrets or more for each of three" (length (nub [ r | [_, r, _] <- ls ]) === 3 .&&. property (length ls >= 12))
    , counterexample "each line is whole" (all ((== 3) . length) ls)
    , counterexample "no secret in a log" (and [ not (s `B.isInfixOf` o) | [_, _, s] <- ls, (_, o) <- each ]) ]

-- | By the ID that is the group_id in it, and then as many digits as
-- nobody guesses.
wellNamed :: FilePath -> ByteString -> Property
wellNamed f octets = case span isHexDigit f of
  (group, rest) | "_server_" `isPrefixOf` rest, ".sqlog" `isSuffixOf` rest ->
    conjoin [ length rest === 8 + 32 + 6, property (all isHexDigit (take 32 (drop 8 rest)))
            , fmap (at ["trace", "common_fields", "group_id"]) (headerOf octets) === Just (Just (String group)) ]
  _ -> property False
  where headerOf = either (const Nothing) (\case { h : _ -> Just h; [] -> Nothing }) . readRecords

-- | Every record is good, and it begins and ends as a connection does.
wholeLog :: ByteString -> Property
wholeLog octets = case readRecords octets of
  Right (header : es) -> conjoin
    [ checkHeader header === [], concatMap checkEvent es === []
    , take 2 (map eventName es) === ["quic:version_information", "quic:connection_started"]
    , counterexample "closed" (length (filter ((== "quic:connection_closed") . eventName) es) === 1)
    , counterexample "nothing missed" (filter ((== "loglevel:warning") . eventName) es === []) ]
  other -> counterexample (show other) False

noDirectory :: Property
noDirectory = ioProperty $ withDirectory $ \dir -> do
  (ok, said, counts) <- threeServed (\q -> q { quicQlog = Just (defaultQlogSettings (dir </> "none")), quicKeyLog = Just (dir </> "keys.log") }) (pure ())
  pure $ conjoin [ ok, counterexample (show said) (length said === 1), property (all ("does not exist" `isInfixOf`) said)
                 , counterexample "no more was begun than before it was known" (fmap ((<= 3) . logsBegun) (countLogs counts) === Just True) ]

-- | The secrets go to a FIFO that no one reads until the server is ending.
writtenAtEnd :: Property
writtenAtEnd = ioProperty $ withDirectory $ \dir -> do
  let logs = dir </> "qlog"
  createDirectory logs
  createNamedPipe (dir </> "fifo") 0o600
  reading <- newEmptyTMVarIO
  (ok, said, counts) <- threeServed (\q -> q { quicQlog = Just (defaultQlogSettings logs), quicKeyLog = Just (dir </> "fifo") })
    (void (forkIO (threadDelay 200000 >> forkReader reading (dir </> "fifo"))))
  files <- logsIn logs
  secrets <- atomically (takeTMVar reading)
  pure $ conjoin [ ok, said === [], countLogs counts === Just (LogCounts 3 0 0 0 0), length files === 3, conjoin (map wholeLog files)
                 , property (length (BC.lines secrets) >= 12) ]

endsWithIt :: Property
endsWithIt = ioProperty $ do
  dir <- getTemporaryDirectory >>= \t -> mkdtemp (t </> "hyperdrive-log-")
  reports <- newTVarIO []
  l <- maybe (fail "no log") pure =<< startLogging (\e -> atomically (modifyTVar' reports (show e :))) (Just (defaultQlogSettings dir) { qlogOpen = 1 }) Nothing
  let a = Alone l dir reports
  r <- pure $ withScript setup { sLog = Just l } echoes $ \w calls -> do
    _ <- started w calls
    newConnLog >>= \c -> steps a c [0]
    before <- logCounts l
    void (tell (wClient w) (Shutdown 7 "done"))
    _ <- soon (any isTheEnd <$> calls)
    free <- timeout 20000000 $ untilIO $ do
      newConnLog >>= \c -> steps a c [0]
      (== 2) . logsBegun <$> logCounts l
    pure (before === LogCounts 1 1 0 0 0 .&&. counterexample "its place is free" (free === Just ()))
  pure $ r .&&. ioProperty ((`finally` removeDirectoryRecursive dir) $ do
    finished l
    said <- readTVarIO reports
    pure (said === []))

beginThrows :: Property
beginThrows = ioProperty $ withDirectory $ \dir -> do
  reports <- newTVarIO []
  l <- maybe (fail "no log") pure =<<
    startLoggingWith throwing (\e -> atomically (modifyTVar' reports (show e :))) (Just ((defaultQlogSettings dir) { qlogOpen = 1, qlogFiles = 1 })) Nothing
  let a = Alone l dir reports
  c <- newConnLog
  steps a c [1]
  counts1 <- logCounts l
  waiting1 <- logWaiting l
  steps a c [0, 100]
  counts2 <- logCounts l
  endConnLog l c
  d <- newConnLog
  steps a d [0, 100]
  endConnLog l d
  finished l
  files <- logsIn dir
  said <- readTVarIO reports
  counts3 <- logCounts l
  pure (conjoin [ counterexample "after the throw" (counts1 === LogCounts 0 0 0 1 0), counterexample "nothing waits" (waiting1 === (0, 0))
                , counterexample "later steps of it" (counts2 === counts1), counterexample "the next connection" (counts3 === LogCounts 1 0 0 1 0)
                , counterexample (show said) (length said === 1), map shape files === [[("padding", 1)]] ])
  where
    throwing now i c outs lg = case i of
      Probe 1 -> (lg, Events 1 (error "a bug at the beginning"))
      Probe 0 -> (lg, Events 0 B.empty)
      Probe n -> (lg, Events 1 (padding (fromIntegral n)))
      _ -> stepEvents now i c outs lg

secretsAlone :: Property
secretsAlone = ioProperty $ withDirectory $ \dir -> do
  (ok, said, counts) <- threeServed (\q -> q { quicKeyLog = Just (dir </> "keys.log") }) (pure ())
  there <- listDirectory dir
  secrets <- B.readFile (dir </> "keys.log")
  pure $ conjoin [ ok, said === [], there === ["keys.log"], property (length (BC.lines secrets) >= 12), countLogs counts === Just (LogCounts 0 0 0 0 0) ]

-- | What the protocol sends is a step whose events throw as their octets
-- are looked at.
encoderThrows :: Property
encoderThrows = ioProperty $ do
  dir <- getTemporaryDirectory >>= \t -> mkdtemp (t </> "hyperdrive-log-")
  reports <- newTVarIO []
  l <- startLoggingWith encoder (\e -> atomically (modifyTVar' reports (show e :))) (Just (defaultQlogSettings dir)) Nothing
  r <- pure $ withScript setup { sLog = l } echoes $ \w calls -> do
    _ <- started w calls
    void (tell (wClient w) (StreamSend request ["a question"] True))
    ok <- soon ((StreamData request "a question" True `elem`) <$> readTVar (wHeard w))
    void (tell (wClient w) (Shutdown 7 "done"))
    _ <- soon (any isTheEnd <$> calls)
    pure (counterexample "answered" ok)
  pure $ r .&&. ioProperty ((`finally` removeDirectoryRecursive dir) $ do
    forM_ l finished
    said <- readTVarIO reports
    counts <- mapM logCounts l
    files <- logsIn dir
    pure $ conjoin [ counterexample (show said) (length said === 1), counts === Just (LogCounts 1 0 0 1 0)
                   , map (take 1 . reverse . warnings) files === [["the log ends here: its next events could not be made"]]
                   , property (all ((> 5) . length . recordsOf) files) ])
  where
    encoder now i c outs lg = case i of
      StreamSend {} -> (fst (stepEvents now i c outs lg), Events 1 (error "a bug"))
      _ -> stepEvents now i c outs lg

------------------------------------------------------------------------------
-- The log alone
------------------------------------------------------------------------------

data Alone = Alone
  { aLog     :: Log
  , aDir     :: FilePath
  , aReports :: TVar [String]
  }

-- | A log whose steps are 'Probe's, each an event of so many octets, or
-- none. The writer has ended when this has, and has closed its files.
alone :: (QlogSettings -> QlogSettings) -> (FilePath -> Maybe FilePath) -> (Alone -> IO Property) -> Property
alone change key act = ioProperty $ withDirectory $ \dir -> do
  reports <- newTVarIO []
  l <- maybe (fail "no log") pure =<<
    startLoggingWith padded (\e -> atomically (modifyTVar' reports (show e :))) (Just (change (defaultQlogSettings dir))) (key dir)
  r <- act (Alone l dir reports) `finally` finished l
  there <- doesDirectoryExist "/proc/self/fd"
  fds <- if there then listDirectory "/proc/self/fd" else pure []
  paths <- forM fds $ \fd -> either (\e -> const "" (e :: IOException)) id <$> try (getSymbolicLinkTarget ("/proc/self/fd" </> fd))
  pure (r .&&. counterexample "files left open" (filter (dir `isPrefixOf`) paths === []))
  where
    padded now i c outs lg = case i of
      Probe n | n == fromIntegral real -> stepEvents now i c outs lg
      Probe 0 -> (lg, Events 0 B.empty)
      Probe n | n < 100000000 -> (lg, Events 1 (padding (fromIntegral n)))
      _ -> (lg, error "events made though the queue is full")

-- | Instead of a size: the step's own events.
real :: Int
real = 99999999

padding :: Int -> ByteString
padding n = before <> B.replicate (n - B.length before - B.length behind) 0x61 <> behind
  where
    before = "\x1e{\"time\":0,\"name\":\"padding\",\"data\":\""
    behind = "\"}\n"

finished :: Log -> IO ()
finished l = registerDelay 20000000 >>= stopLogging l

steps :: Alone -> ConnLog -> [Int] -> IO ()
steps a c = mapM_ (\n -> observeStep (aLog a) c (Time 1000) (Probe (fromIntegral n)) conn [])
  where
    conn = fst (newConn OwnerTests.settings (Time 0) NewConn
      { ncPath = home, ncOurId = (ConnectionId (B.replicate 8 0x11), ResetToken (B.replicate 16 0x55)), ncOriginalDcid = ConnectionId (B.replicate 20 0x22)
      , ncRetryScid = Nothing, ncClientScid = ConnectionId (B.replicate 8 0x33), ncValidated = False, ncSpin = False, ncEntropy = B.empty })

logsIn :: FilePath -> IO [ByteString]
logsIn dir = filter (".sqlog" `isSuffixOf`) . sort <$> listDirectory dir >>= mapM (B.readFile . (dir </>))

-- | After its header.
recordsOf :: ByteString -> [JSON]
recordsOf = either error (drop 1) . readRecords

warnings :: ByteString -> [String]
warnings octets = [ m | r <- recordsOf octets, eventName r == "loglevel:warning", Just m <- [at ["data", "message"] r >>= asText] ]

-- | The names of the events, those alike next to each other together.
shape :: ByteString -> [(String, Int)]
shape = foldr (\n acc -> case acc of { (m, k) : rest | m == n -> (m, k + 1) : rest; _ -> (n, 1) : acc }) [] . map eventName . recordsOf

filesLimit :: Property
filesLimit = alone (\q -> q { qlogFiles = 2 }) (const Nothing) $ \a -> do
  replicateM_ 3 $ newConnLog >>= \c -> steps a c [100, 100] >> endConnLog (aLog a) c
  finished (aLog a)
  files <- logsIn (aDir a)
  counts <- logCounts (aLog a)
  pure (map shape files === [[("padding", 2)], [("padding", 2)]] .&&. counts === LogCounts 2 1 0 0 0)

-- | The files in a directory that are open here and would be in a program
-- that is started (Linux alone says).
notClosedOnExec :: FilePath -> IO [FilePath]
notClosedOnExec dir = do
  there <- doesDirectoryExist "/proc/self/fdinfo"
  fds <- if there then listDirectory "/proc/self/fd" else pure []
  concat <$> forM fds (\fd -> either (\e -> const [] (e :: IOException)) id <$> try (do
    path <- getSymbolicLinkTarget ("/proc/self/fd" </> fd)
    info <- B.readFile ("/proc/self/fdinfo" </> fd)
    -- in octal; O_CLOEXEC is 02000000
    let closed = or [ B.length flags >= 7 && odd (B.index flags (B.length flags - 7) `div` 2) | ["flags:", flags] <- map BC.words (BC.lines info) ]
    pure [ path | dir `isPrefixOf` path, not closed ]))

openLimit :: Property
openLimit = alone (\q -> q { qlogOpen = 2 }) (const Nothing) $ \a -> do
  cs <- replicateM 3 newConnLog
  forM_ cs $ \c -> steps a c [0, 100]
  before <- logCounts (aLog a)
  forM_ (take 1 cs) (endConnLog (aLog a))
  again <- timeout 20000000 $ untilIO $ do
    newConnLog >>= \c -> steps a c [0]
    (== 3) . logsBegun <$> logCounts (aLog a)
  _ <- timeout 20000000 (untilIO ((== (0, 0)) <$> logWaiting (aLog a)))
  inherited <- notClosedOnExec (aDir a)
  -- and no more than that one
  newConnLog >>= \c -> steps a c [0]
  after' <- logCounts (aLog a)
  finished (aLog a)
  files <- logsIn (aDir a)
  pure $ conjoin [ before === LogCounts 2 1 0 0 0, counterexample "a place is free again" (again === Just ()), counterexample "a program that is started has them" (inherited === []), logsBegun after' === 3
                 , sort (map shape files) === [[], [("padding", 1)], [("padding", 1)]] ]

fileSizeLimit :: Property
fileSizeLimit = alone (\q -> q { qlogFileSize = 5000 }) (const Nothing) $ \a -> do
  c <- newConnLog
  -- each far shorter than the record that ends the log
  steps a c (0 : replicate 200 60)
  endConnLog (aLog a) c
  finished (aLog a)
  files <- logsIn (aDir a)
  pure $ conjoin
    [ map warnings files === [["the log ends here: its file is as large as it may be"]]
    , map (map fst . shape) files === [["padding", "loglevel:warning"]]
    , counterexample (show (map B.length files)) (all (\f -> B.length f <= 5000 && B.length f > 5000 - endRoom - 60) files) ]

allSizeLimit :: Property
allSizeLimit = alone (\q -> q { qlogAllSize = 9000 }) (const Nothing) $ \a -> do
  cs <- replicateM 2 newConnLog
  replicateM_ 20 (forM_ cs (\c -> steps a c [300]))
  newConnLog >>= \c -> steps a c [300]
  forM_ cs (endConnLog (aLog a))
  finished (aLog a)
  files <- logsIn (aDir a)
  counts <- logCounts (aLog a)
  let whole = sum (map B.length files)
  pure $ conjoin
    [ map warnings files === replicate 2 ["the log ends here: all logs together are as large as they may be"]
    , counterexample (show whole) (whole <= 9000 && whole > 9000 - 2 * endRoom - 300), counts === LogCounts 2 1 0 0 0 ]

-- | The writer waits for someone to read the secrets, and the queue has
-- been filled, to its last octet, by the log that is given. Then what is
-- given lets the writer go on, and waits until it has.
heldUp :: (Alone -> ConnLog -> Int -> IO () -> IO Property) -> Property
heldUp act = alone (\q -> q { qlogQueue = 8000, qlogOpen = 2 }) (Just . (</> "fifo")) $ \a -> do
  createNamedPipe (aDir a </> "fifo") 0o600
  logKeys (aLog a) "held\n"
  c <- newConnLog
  steps a c (0 : replicate 20 200)
  free <- (\(used, _) -> 8000 - used) <$> logWaiting (aLog a)
  missed <- logsMissed <$> logCounts (aLog a)
  steps a c [free - 128]
  full <- fst <$> logWaiting (aLog a)
  reading <- newEmptyTMVarIO
  let letGo = do
        void $ forkReader reading (aDir a </> "fifo")
        void (timeout 20000000 (untilIO ((== (0, 0)) <$> logWaiting (aLog a))))
  r <- act a c missed letGo `onException` letGo
  finished (aLog a)
  read' <- atomically (takeTMVar reading)
  pure (r .&&. counterexample "filled" (full === 8000) .&&. read' === "held\n")

-- | All that is written to a FIFO. Until its writer has come, reading it
-- is at the end too.
forkReader :: TMVar ByteString -> FilePath -> IO ()
forkReader to path = void $ forkIO $ withBinaryFile path ReadMode (go []) >>= atomically . putTMVar to
  where
    go acc h = B.hGetSome h 65536 >>= \bs -> case (B.null bs, acc) of
      (False, _) -> go (bs : acc) h
      (True, []) -> threadDelay 1000 >> go [] h
      _ -> pure (B.concat (reverse acc))

-- | What the queue has no room for is not in the sum of all files.
refusedByQueue :: Property
refusedByQueue = alone (\q -> q { qlogQueue = 8000, qlogAllSize = 20000 }) (Just . (</> "fifo")) $ \a -> do
  createNamedPipe (aDir a </> "fifo") 0o600
  logKeys (aLog a) "held\n"
  c <- newConnLog
  steps a c (0 : replicate 20 200 ++ replicate 80 1000)
  reading <- newEmptyTMVarIO
  forkReader reading (aDir a </> "fifo")
  _ <- timeout 20000000 (untilIO ((== (0, 0)) <$> logWaiting (aLog a)))
  steps a c [200]
  endConnLog (aLog a) c
  finished (aLog a)
  _ <- atomically (takeTMVar reading)
  files <- logsIn (aDir a)
  pure (map shape files === [[("padding", 20), ("loglevel:warning", 1), ("padding", 1)]] .&&. map warnings files === [["80 steps of the connection are not in the log"]])

queueFull :: Property
queueFull = heldUp $ \a c missed letGo -> do
  -- not even made, or this would be an error
  steps a c [200000000, 200000000]
  refused <- newConnLog
  steps a refused [0]
  held <- logCounts (aLog a)
  letGo
  steps a c [200]
  again <- newConnLog
  steps a again [0]
  forM_ [c, again] (endConnLog (aLog a))
  finished (aLog a)
  files <- logsIn (aDir a)
  counts <- logCounts (aLog a)
  let long = [ f | f <- files, not (null (recordsOf f)) ]
  pure $ conjoin
    [ held === LogCounts 1 1 (missed + 2) 0 0, counts === LogCounts 2 1 (missed + 2) 0 0
    , map warnings long === [[show (missed + 2) ++ " steps of the connection are not in the log"]]
    , map (map fst . shape) long === [["padding", "loglevel:warning", "padding"]]
    , map (take 1 . reverse . shape) long === [[("padding", 1)]] ]

-- | With room for the header alone, which is 459 octets here, and not for
-- the first step.
beginsWhole :: Property
beginsWhole = alone (\q -> q { qlogQueue = 8000 }) (Just . (</> "fifo")) $ \a -> do
  createNamedPipe (aDir a </> "fifo") 0o600
  logKeys (aLog a) "held\n"
  c <- newConnLog
  steps a c [0, 200, 6000]
  free <- (\(used, _) -> 8000 - used) <$> logWaiting (aLog a)
  steps a c [free - 128 - 650]
  second <- newConnLog
  steps a second [100]
  counts <- logCounts (aLog a)
  third <- newConnLog
  steps a third [0]
  after' <- logCounts (aLog a)
  reading <- newEmptyTMVarIO
  forkReader reading (aDir a </> "fifo")
  forM_ [c, second, third] (endConnLog (aLog a))
  finished (aLog a)
  _ <- atomically (takeTMVar reading)
  pure (counts === LogCounts 1 1 0 0 0 .&&. after' === LogCounts 2 1 0 0 0)

saidLater :: Property
saidLater = heldUp $ \a c missed letGo -> do
  steps a c [real]
  letGo
  steps a c [real]
  endConnLog (aLog a) c
  finished (aLog a)
  files <- logsIn (aDir a)
  pure (map (drop 1 . map fst . shape) files === [["loglevel:warning", "quic:recovery_metrics_updated"]]
        .&&. map warnings files === [[show (missed + 1) ++ " steps of the connection are not in the log"]])

tooSmall :: Property
tooSmall = alone (\q -> q { qlogFileSize = 700 }) (const Nothing) $ \a -> do
  newConnLog >>= \c -> steps a c [0]
  finished (aLog a)
  files <- logsIn (aDir a)
  counts <- logCounts (aLog a)
  pure (files === [] .&&. counts === LogCounts 0 1 0 0 0)

missedAtEnd :: Property
missedAtEnd = heldUp $ \a c missed letGo -> do
  steps a c [200000000]
  endConnLog (aLog a) c
  letGo
  finished (aLog a)
  files <- logsIn (aDir a)
  pure (map warnings files === [[show (missed + 1) ++ " steps of the connection are not in the log"]])

secretsLimit :: Property
secretsLimit = waiting .&&. whole
  where
    half = B.replicate 600000 0x62
    waiting = alone id (Just . (</> "fifo")) $ \a -> do
      createNamedPipe (aDir a </> "fifo") 0o600
      -- most find no room, and are then not among those of the server's life
      replicateM_ 120 (logKeys (aLog a) half)
      reading <- newEmptyTMVarIO
      forkReader reading (aDir a </> "fifo")
      _ <- timeout 20000000 (untilIO ((== (0, 0)) <$> logWaiting (aLog a)))
      logKeys (aLog a) half
      counts <- logCounts (aLog a)
      finished (aLog a)
      read' <- atomically (takeTMVar reading)
      left <- logWaiting (aLog a)
      pure (secretsMissed counts === 119 .&&. B.length read' === 1200000 .&&. left === (0, 0))
    whole = alone id (Just . (</> "keys.log")) $ \a -> do
      replicateM_ 120 $ logKeys (aLog a) half >> timeout 20000000 (untilIO ((== (0, 0)) <$> logWaiting (aLog a)))
      finished (aLog a)
      size <- fileSize <$> getFileStatus (aDir a </> "keys.log")
      counts <- logCounts (aLog a)
      let fit = keysWhole `div` 600000
      pure (toInteger size === toInteger (fit * 600000) .&&. secretsMissed counts === 120 - fit)

------------------------------------------------------------------------------
-- The files
------------------------------------------------------------------------------

-- | After the report nothing is opened, written or left waiting.
ended :: Alone -> String -> IO Property
ended a why = do
  _ <- soon (not . null <$> readTVar (aReports a))
  before <- logsIn (aDir a)
  c <- newConnLog
  steps a c [0, 100, 100]
  logKeys (aLog a) "more\n"
  endConnLog (aLog a) c
  finished (aLog a)
  after' <- logsIn (aDir a)
  left <- logWaiting (aLog a)
  said <- readTVarIO (aReports a)
  counts <- logCounts (aLog a)
  pure $ conjoin [ counterexample (show said) (length said === 1 .&&. property (all (why `isInfixOf`) said)), length after' === length before
                 , left === (0, 0), logsBegun counts === length before ]

fullDisk :: Property
fullDisk = alone id (const (Just "/dev/full")) $ \a -> do
  c <- newConnLog
  steps a c [0, 100]
  _ <- timeout 20000000 (untilIO ((== (0, 0)) <$> logWaiting (aLog a)))
  logKeys (aLog a) "line\n"
  _ <- soon (not . null <$> readTVar (aReports a))
  steps a c [100, 100]
  r <- ended a "No space left"
  files <- logsIn (aDir a)
  pure (r .&&. map shape files === [[("padding", 1)]])

keyFileThere :: Property
keyFileThere = alone id (Just . (</> "keys.log")) $ \a -> do
  let path = aDir a </> "keys.log"
  B.writeFile path "before\n"
  setFileMode path 0o644
  logKeys (aLog a) "line\n"
  finished (aLog a)
  octets <- B.readFile path
  mode <- (.&. 0o777) . fileMode <$> getFileStatus path
  pure (octets === "before\nline\n" .&&. mode === 0o644)

symbolicLink :: Property
symbolicLink = alone id (Just . (</> "keys.log")) $ \a -> do
  B.writeFile (aDir a </> "other") "other\n"
  createSymbolicLink (aDir a </> "other") (aDir a </> "keys.log")
  logKeys (aLog a) "line\n"
  r <- ended a "symbolic links"
  octets <- B.readFile (aDir a </> "other")
  pure (r .&&. octets === "other\n")

writerHangs :: Property
writerHangs = alone id (Just . (</> "fifo")) $ \a -> do
  createNamedPipe (aDir a </> "fifo") 0o600
  logKeys (aLog a) "held\n"
  late <- registerDelay 50000
  r <- timeout 10000000 (stopLogging (aLog a) late)
  left <- logWaiting (aLog a)
  reading <- newEmptyTMVarIO
  forkReader reading (aDir a </> "fifo")
  read' <- atomically (takeTMVar reading)
  pure (counterexample "it returns" (isJust r) .&&. counterexample "the writer is there still" (snd left > 0) .&&. read' === "held\n")
