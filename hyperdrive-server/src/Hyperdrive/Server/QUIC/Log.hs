{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Where the connections' logs in qlog go, and their secrets
-- (docs/quic-design.md, part 6f). What a log says is
-- "Hyperdrive.QUIC.Qlog"'s.
--
-- Each owner's thread makes its events' octets, and puts them in a queue.
-- One thread makes the files, writes them and closes them. So nothing
-- here makes a connection wait for a disk: when the queue is full, or a
-- limit is reached, there is less in the logs, which then say so.
--
-- The logs are for finding faults. They hold addresses and connection
-- IDs; the key log holds what it takes to read all that the connections
-- carry.
module Hyperdrive.Server.QUIC.Log
  ( -- * Settings
    QlogSettings(..)
  , defaultQlogSettings
    -- * The server's
  , Log
  , LogCounts(..)
  , logCounts
  , startLogging
  , stopLogging
  , logKeys
  , logsSteps
    -- * A connection's
  , ConnLog
  , newConnLog
  , observeStep
  , endConnLog
    -- * For the tests
  , Encoder
  , startLoggingWith
  , keysWaiting
  , keysWhole
  , endRoom
  , logWaiting
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception
import Control.Monad (forM_, unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Bits ((.|.))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Unsafe as B
import qualified Data.IntMap.Strict as IntMap
import Data.IORef
import Data.Maybe (isJust)
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt(..))
import Foreign.Ptr (castPtr, plusPtr)
import Hyperdrive.QUIC.Connection (Conn, connOriginalDcid)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Qlog (Events(..), afterGap, startLog, stepEvents, warningEvent)
import qualified Hyperdrive.QUIC.Qlog as Q
import Hyperdrive.QUIC.Time (Time)
import Hyperdrive.Server.QUIC.Gauge
import Hyperdrive.Server.QUIC.Inbox
import Hyperdrive.TLS.QUIC (randomBytes)
import System.FilePath ((</>))
import System.Posix.Error (throwErrnoPathIfMinus1Retry)
import System.Posix.IO (fdWriteBuf)
import System.Posix.Internals (withFilePath)
import System.Posix.Types (CMode(..), Fd(..))

data QlogSettings = QlogSettings
  { qlogDirectory :: !FilePath  -- ^ there already; each connection's log is a file in it
  , qlogFiles     :: !Int       -- ^ the most files, from the server's start to its end
  , qlogOpen      :: !Int       -- ^ the most at once: each takes a descriptor of the process
  , qlogFileSize  :: !Int       -- ^ the most octets of one
  , qlogAllSize   :: !Int       -- ^ and of all
  , qlogQueue     :: !Int       -- ^ octets that wait to be written
  }

-- | 1000 files, 64 at once, 64 MiB each and 1 GiB in all; 8 MiB wait.
defaultQlogSettings :: FilePath -> QlogSettings
defaultQlogSettings directory = QlogSettings
  { qlogDirectory = directory
  , qlogFiles = 1000
  , qlogOpen = 64
  , qlogFileSize = 64 * 1024 * 1024
  , qlogAllSize = 1024 * 1024 * 1024
  , qlogQueue = 8 * 1024 * 1024
  }

-- | The octets of secrets that may wait to be written. They have a room of
-- their own, so that a busy log does not lose them.
keysWaiting :: Int
keysWaiting = 1024 * 1024

-- | The most octets of secrets from the server's start to its end.
keysWhole :: Int
keysWhole = 64 * 1024 * 1024

-- | What is kept free in each file for its last record, which says why the
-- log ends before its connection does.
endRoom :: Int
endRoom = 512

type Encoder = Time -> Input -> Conn -> [Output] -> Q.Log -> (Q.Log, Events)

data Log = Log
  { logQlog    :: !(Maybe QlogSettings)
  , logKeyFile :: !(Maybe FilePath)
  , logEncoder :: !Encoder
  , logReport  :: SomeException -> IO ()
  , logMail    :: !(Mail Item)
  , logRoom    :: !Budget
  , logKeyRoom :: !Budget
  , logOff     :: !(IORef Bool)   -- ^ a file could not be made or written: nothing is logged any more
  , logDone    :: !(TVar Bool)    -- ^ the writer has ended
  , logMade    :: !Gauge          -- ^ files
  , logNumbers :: !Gauge          -- ^ the last one's number
  , logOpen    :: !Gauge
  , logSize    :: !Gauge          -- ^ the octets of all files, with each one's 'endRoom'
  , logKeySize :: !Gauge
  , logNone    :: !Gauge
  , logMissed  :: !Gauge
  , logFaults  :: !Gauge
  , logKeyMiss :: !Gauge
  }

-- | For the writer. Each but the last two has its cost, which is given
-- back once it is written.
data Item
  = Begin !Int !FilePath !ByteString
  | More !Int !ByteString
  | Secrets !ByteString
  | End !Int !ByteString  -- ^ with a last record, or none; 'endRoom' octets at most
  | Stop

-- | What is counted, since the start.
data LogCounts = LogCounts
  { logsBegun    :: !Int  -- ^ files made
  , logsRefused  :: !Int  -- ^ connections without one, for a limit's sake or a full queue's
  , logsMissed   :: !Int  -- ^ steps of connections that are not in their logs, as the queue was full
  , logsFailed   :: !Int  -- ^ logs that ended because making their events threw: a bug of ours
  , secretsMissed :: !Int -- ^ times that secrets were not written: too many waited, or had been written
  } deriving (Eq, Show)

-- | If anything is to be logged: the writer, which 'stopLogging' must be
-- called for. Nothing is opened yet.
startLogging :: (SomeException -> IO ()) -> Maybe QlogSettings -> Maybe FilePath -> IO (Maybe Log)
startLogging = startLoggingWith stepEvents

startLoggingWith :: Encoder -> (SomeException -> IO ()) -> Maybe QlogSettings -> Maybe FilePath -> IO (Maybe Log)
startLoggingWith encoder report qlog keyFile = case (qlog, keyFile) of
  (Nothing, Nothing) -> pure Nothing
  _ -> do
    l <- Log qlog keyFile encoder report <$> newMail <*> newBudget (maybe 0 qlogQueue qlog) <*> newBudget keysWaiting
           <*> newIORef False <*> newTVarIO False <*> newGauge <*> newGauge <*> newGauge <*> newGauge <*> newGauge
           <*> newGauge <*> newGauge <*> newGauge <*> newGauge
    -- no one else knows the thread, so nothing is thrown to it
    _ <- mask_ (forkIO (writer l `finally` atomically (writeTVar (logDone l) True)))
    pure (Just l)

-- | The writer ends when it has written what there is. It is waited for
-- until then, or until this is True; then it is left to itself, not
-- killed: a thread in a write to a disk that hangs takes no exception, and
-- whoever throws it one waits with it.
stopLogging :: Log -> TVar Bool -> IO ()
stopLogging l late = do
  post (logMail l) Stop
  atomically $ (||) <$> readTVar (logDone l) <*> readTVar late >>= check

logCounts :: Log -> IO LogCounts
logCounts l = LogCounts <$> readGauge (logMade l) <*> readGauge (logNone l) <*> readGauge (logMissed l) <*> readGauge (logFaults l)
                        <*> readGauge (logKeyMiss l)

-- | Whether connections have logs, or only their secrets are kept.
logsSteps :: Log -> Bool
logsSteps = isJust . logQlog

-- | The octets that wait, of events and of secrets.
logWaiting :: Log -> IO (Int, Int)
logWaiting l = (,) <$> budgetUsed (logRoom l) <*> budgetUsed (logKeyRoom l)

-- | By a thread of its own, as whoever is told may take a while.
tellOf :: Log -> SomeException -> IO ()
tellOf l e = void (try (void (forkIO (logReport l e))) :: IO (Either SomeException ()))

------------------------------------------------------------------------------
-- A connection's
------------------------------------------------------------------------------

-- | A connection's log: changed by its owner's thread alone.
newtype ConnLog = ConnLog (IORef Stage)

data Stage
  = Before
  | Going !Int !Q.Log !Int !Int !Time
    -- ^ the file's number, the octets for it, the steps missed since it was
    -- last written to, and the last step's time
  | Over

newConnLog :: IO ConnLog
newConnLog = ConnLog <$> newIORef Before

-- | One step of the connection's core. Throws nothing of its own: should
-- making the events throw, this log ends there, and its connection does
-- not.
observeStep :: Log -> ConnLog -> Time -> Input -> Conn -> [Output] -> IO ()
observeStep l (ConnLog ref) now input c outs = readIORef ref >>= \case
  Over -> pure ()
  stage -> readIORef (logOff l) >>= \off -> if off then writeIORef ref Over else
    try (step stage) >>= \case
      Right () -> pure ()
      Left e | Just (SomeAsyncException _) <- fromException e -> throwIO e
             | otherwise -> do
                 count (logFaults l)
                 endWith l ref (Just "the log ends here: its next events could not be made")
                 tellOf l e
  where
    step = \case
      Over -> pure ()
      Before -> case logQlog l of
        Nothing -> writeIORef ref Over
        Just q -> begin q
      Going n lg size missed _ -> forM_ (logQlog l) $ \q -> do
        used <- budgetUsed (logRoom l)
        -- asked first, so that a full queue costs no encoding
        if used >= qlogQueue q then miss n lg (fst (logEncoder l now input c outs lg)) size missed else do
          let (lg', events) = logEncoder l now input c outs lg
              gap = eventOctets (warningEvent now (BC.pack (show missed ++ " steps of the connection are not in the log")) lg)
          octets <- evaluate (if missed > 0 then gap <> eventOctets events else eventOctets events)
          _ <- evaluate lg'
          let more = B.length octets
          if more == 0 then writeIORef ref (Going n lg' size missed now)
          else if size + more > qlogFileSize q then endWith l ref (Just "the log ends here: its file is as large as it may be")
          else mask_ $ do
            fits <- took (logSize l) (qlogAllSize q) more
            if not fits then endWith l ref (Just "the log ends here: all logs together are as large as they may be") else do
              room <- reserve (logRoom l) (cost octets)
              if room then post (logMail l) (More n octets) >> writeIORef ref (Going n lg' (size + more) 0 now)
              else void (addGauge (logSize l) (negate more)) >> miss n lg lg' size missed

    miss n before after size missed = do
      lg <- evaluate (afterGap before $! after)
      count (logMissed l)
      writeIORef ref $! Going n lg size (missed + 1) now

    begin q = do
      wall <- BC.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%3QZ" <$> getCurrentTime
      let (header, started) = startLog wall now c
          (lg, events) = logEncoder l now input c outs started
          ConnectionId group = connOriginalDcid c
      random <- randomBytes 16
      -- the first step's with it, which says whose log it is
      first <- evaluate (header <> eventOctets events)
      _ <- evaluate lg
      let whole = B.length first + endRoom
          name = BC.unpack (hex group) ++ "_server_" ++ BC.unpack (hex random) ++ ".sqlog"
      -- each is given back if the next is refused
      begun <- mask_ $ takeAll
        [ (pure (whole <= qlogFileSize q), pure ())
        , (took (logOpen l) (qlogOpen q) 1, gives (logOpen l) 1)
        , (took (logSize l) (qlogAllSize q) whole, gives (logSize l) whole)
        , (reserve (logRoom l) (cost first), release (logRoom l) (cost first))
        , (took (logMade l) (qlogFiles q) 1, pure ()) ] $ do
            n <- addGauge (logNumbers l) 1
            post (logMail l) (Begin n (qlogDirectory q </> name) first)
            writeIORef ref (Going n lg whole 0 now)
      unless begun (count (logNone l) >> writeIORef ref Over)

    gives gauge n = void (addGauge gauge (negate n))

-- | Takes each in turn and then acts; or, if one is refused, gives back
-- those before it.
takeAll :: [(IO Bool, IO ())] -> IO () -> IO Bool
takeAll takes act = case takes of
  [] -> True <$ act
  (taking, giving) : rest -> do
    ok <- taking
    if not ok then pure False else do
      all' <- takeAll rest act
      unless all' giving
      pure all'

-- | So much more, if the gauge then shows no more than this.
took :: Gauge -> Int -> Int -> IO Bool
took gauge most n = do
  new <- addGauge gauge n
  if new <= most then pure True else False <$ addGauge gauge (negate n)

-- | What holding octets in the queue costs: most records are short.
cost :: ByteString -> Int
cost bs = B.length bs + 128

hex :: ByteString -> ByteString
hex = BL.toStrict . BB.toLazyByteString . BB.byteStringHex

-- | The connection has ended, and its log with it, if it had one that was
-- not over.
endConnLog :: Log -> ConnLog -> IO ()
endConnLog l (ConnLog ref) = endWith l ref Nothing

endWith :: Log -> IORef Stage -> Maybe ByteString -> IO ()
endWith l ref why = mask_ $ readIORef ref >>= \case
  Going n lg _ missed now -> do
    writeIORef ref Over
    let said = [ BC.pack (show missed ++ " steps of the connection are not in the log") | missed > 0 ] ++ maybe [] pure why
    post (logMail l) (End n (B.concat [ eventOctets (warningEvent now m lg) | m <- said ]))
  _ -> writeIORef ref Over

-- | Lines of the key log.
logKeys :: Log -> ByteString -> IO ()
logKeys l ls = readIORef (logOff l) >>= \off -> unless off $ mask_ $ do
  taken <- takeAll
    [ (took (logKeySize l) keysWhole (B.length ls), void (addGauge (logKeySize l) (negate (B.length ls))))
    , (reserve (logKeyRoom l) (cost ls), pure ()) ] (post (logMail l) (Secrets ls))
  unless taken (count (logKeyMiss l))

------------------------------------------------------------------------------
-- The writer
------------------------------------------------------------------------------

-- | The files that are open, each with what is to be written to it, newest
-- first. What was in the queue is written when all of it has been taken
-- from there, and not each step's alone.
data Files = Files !(IntMap.IntMap Open) !(Maybe Open)

data Open = Open !Fd ![ByteString]

writer :: Log -> IO ()
writer l = newIORef (Files IntMap.empty Nothing) >>= go
  where
    go ref = do
      takeMVar (mailWake (logMail l))
      items <- takeMail (logMail l)
      off <- readIORef (logOff l)
      unless off $ try (mapM_ (item ref) items >> flush ref) >>= \case
        Right () -> pure ()
        Left e -> do
          atomicWriteIORef (logOff l) True
          closeAll ref
          tellOf l e
      forM_ items giveBack
      if or [ True | Stop <- items ] then closeAll ref else go ref

    giveBack = \case
      Begin _ _ bs -> release (logRoom l) (cost bs)
      More _ bs -> release (logRoom l) (cost bs)
      Secrets ls -> release (logKeyRoom l) (cost ls)
      End _ _ -> pure ()
      Stop -> pure ()

    item ref i = do
      Files logs keys <- readIORef ref
      case i of
        Begin n path header -> do
          fd <- openFile path oEXCL
          writeIORef ref (Files (IntMap.insert n (Open fd [header]) logs) keys)
        More n bs -> writeIORef ref (Files (IntMap.adjust (add bs) n logs) keys)
        End n bs -> forM_ (IntMap.lookup n logs) $ \o -> do
          void (written (add bs o))
          writeIORef ref (Files (IntMap.delete n logs) keys)
          let Open fd _ = o
          closeFile fd
          void (addGauge (logOpen l) (-1))
        Secrets ls -> forM_ (logKeyFile l) $ \path -> do
          o <- maybe (opened path) pure keys
          writeIORef ref (Files logs (Just (add ls o)))
        Stop -> pure ()
    -- it may be there already, and is added to; its mode is then its owner's affair
    opened path = (`Open` []) <$> openFile path oAPPEND
    add bs (Open fd waiting) = Open fd (bs : waiting)

    flush ref = do
      Files logs keys <- readIORef ref
      logs' <- mapM written logs
      keys' <- mapM written keys
      writeIORef ref (Files logs' keys')

    closeAll ref = do
      Files logs keys <- readIORef ref
      writeIORef ref (Files IntMap.empty Nothing)
      forM_ (maybe id (:) keys (IntMap.elems logs)) $ \(Open fd _) -> (try (closeFile fd) :: IO (Either SomeException ()))

-- | A file to write to, made if it is not there, for its owner alone. A
-- link is not followed.
--
-- This and the next are safe foreign calls, as the unix package's are
-- not: a file system that hangs (or a FIFO that no one reads) then holds
-- up the writer, and not every thread of the server.
openFile :: FilePath -> CInt -> IO Fd
openFile path flags = withFilePath path $ \p ->
  Fd <$> throwErrnoPathIfMinus1Retry "open" path (c_open p (oWRONLY .|. oCREAT .|. oNOFOLLOW .|. oCLOEXEC .|. flags) 0o600)

-- | Not tried again after EINTR: the descriptor is gone by then.
closeFile :: Fd -> IO ()
closeFile (Fd fd) = throwErrnoIfMinus1_ "close" (c_close fd)

foreign import capi safe "fcntl.h open" c_open :: CString -> CInt -> CMode -> IO CInt
foreign import capi safe "unistd.h close" c_close :: CInt -> IO CInt
foreign import capi "fcntl.h value O_WRONLY" oWRONLY :: CInt
foreign import capi "fcntl.h value O_CREAT" oCREAT :: CInt
foreign import capi "fcntl.h value O_EXCL" oEXCL :: CInt
foreign import capi "fcntl.h value O_APPEND" oAPPEND :: CInt
foreign import capi "fcntl.h value O_NOFOLLOW" oNOFOLLOW :: CInt
foreign import capi "fcntl.h value O_CLOEXEC" oCLOEXEC :: CInt

written :: Open -> IO Open
written (Open fd waiting) = do
  mapM_ (writeAll fd) (BL.toChunks (BB.toLazyByteString (foldMap BB.byteString (reverse waiting))))
  pure (Open fd [])

writeAll :: Fd -> ByteString -> IO ()
writeAll fd bs = B.unsafeUseAsCStringLen bs $ \(p, n) -> go (castPtr p) n
  where
    go p n = when (n > 0) $ do
      w <- fromIntegral <$> fdWriteBuf fd p (fromIntegral n)
      when (w <= 0) $ throwIO (userError "a log's file takes no octets")
      go (p `plusPtr` w) (n - w)
