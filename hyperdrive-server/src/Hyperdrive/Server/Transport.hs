{-# LANGUAGE ForeignFunctionInterface #-}
-- | What a connection is carried over: a socket now, TLS later.
module Hyperdrive.Server.Transport
  ( Transport(..)
  , socketTransport
  , onReady
  ) where

import Control.Exception (IOException, catch)
import Control.Monad (foldM_, when, zipWithM_)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.Word (Word8)
import Foreign.C.Error (eAGAIN, eINTR, eWOULDBLOCK, getErrno, throwErrno)
import Foreign.C.Types (CInt(..), CSize(..), CULong(..))
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peek, pokeByteOff)
import GHC.Conc (threadWaitRead)
import GHC.Event (Event, Lifetime(OneShot), evtRead, evtWrite, getSystemEventManager, registerFd, unregisterFd)
import System.Info (os)
import System.Posix.Types (CSsize(..), Fd(..))
import qualified Network.Socket as S
import qualified Network.Socket.ByteString as SB

data Transport = Transport
  { transportRecv          :: IO ByteString
    -- ^ what has arrived, or @""@ at the end of input (or if the
    -- connection was reset)
  , transportTryRecv       :: IO (Maybe ByteString)
    -- ^ the same without waiting: 'Nothing' if nothing has arrived yet.
    -- On a busy connection the next request is usually there already,
    -- and trying first saves registering with the event manager and
    -- waiting for it (two system calls per request).
  , transportSendMany      :: [ByteString] -> IO ()
    -- ^ write all of these, in order; throws if the connection is gone
  , transportOnReadable    :: IO () -> IO (IO ())
    -- ^ call the action, once, when 'transportTryRecv' would have
    -- something (input or the end of it); gives an action that cancels
    -- this. The action runs on the event manager's thread, so it must
    -- be quick and must not block.
  , transportTryRecvLarge  :: Int -> IO (Maybe ByteString)
    -- ^ as 'transportTryRecv', but what is waiting, up to the given
    -- size, into a fresh buffer of exactly its size, kept without a copy
    -- (a short receive is copied out). For a connection moving a lot of
    -- data (HTTP/2's uploads): no copy out, and fewer frames split
    -- between receives. A string kept is its whole allocation, as the
    -- HTTP/2 core's bound on pinned memory (C3) assumes.
  , transportTrySend       :: [ByteString] -> IO Int
    -- ^ write as much of these as the connection takes now, in order,
    -- without waiting: the number of octets taken, 0 if none; throws if
    -- the connection is gone. The HTTP/2 driver's owner thread never
    -- blocks on a write (docs/http2-driver-design.md, V1).
  , transportOnWritable    :: IO () -> IO (IO ())
    -- ^ call the action, once, when 'transportTrySend' would take
    -- something; as 'transportOnReadable'
  , transportAckNow        :: IO ()
    -- ^ acknowledge what has been received now, not after the kernel's
    -- delay (TCP_QUICKACK on Linux; nothing elsewhere). After a TLS 1.3
    -- handshake the client's Finished is the last message and we send
    -- nothing back, so a client with Nagle's algorithm on holds its
    -- first request for the delayed ACK, about 40 ms.
  , transportShutdownWrite :: IO ()
  , transportAbort         :: IO ()
    -- ^ make a write blocked in another thread fail (shut the socket
    -- down both ways); used when a write times out
  , transportClose         :: IO ()
  }

-- | A connected TCP socket. Input is received into one buffer, kept
-- for the life of the connection, and copied out: a fresh 16 KiB
-- buffer for every receive (as 'Network.Socket.ByteString.recv' makes)
-- was most of the 46 KB a small request allocated, and the collections
-- that caused stopped every capability hundreds of times a second.
socketTransport :: S.Socket -> IO Transport
socketTransport s = do
  buffer <- mallocForeignPtrBytes bufferSize
  pure Transport
    { transportRecv          = maybe B.empty id <$> recvInto s buffer True
    , transportTryRecv       = recvInto s buffer False
    , transportTryRecvLarge  = recvFresh s buffer
    , transportSendMany      = sendPieces s
    , transportOnReadable    = onReady evtRead s
    , transportTrySend       = trySendPieces s
    , transportOnWritable    = onReady evtWrite s
    , transportAckNow        = when (os == "linux") $
        -- TCP_QUICKACK (IPPROTO_TCP 6, option 12): set while an ACK is
        -- pending, it is sent at once
        S.setSocketOption s (S.SockOpt 6 12) 1 `catch` \e -> const (pure ()) (e :: IOException)
    , transportShutdownWrite = S.shutdown s S.ShutdownSend `catch` \e -> const (pure ()) (e :: IOException)
    , transportAbort         = S.shutdown s S.ShutdownBoth `catch` \e -> const (pure ()) (e :: IOException)
    , transportClose         = S.close s
    }

bufferSize :: Int
bufferSize = 16384

-- the socket is non-blocking (network makes it so), so this returns at once
foreign import ccall unsafe "recv"
  c_recv :: CInt -> Ptr Word8 -> CSize -> CInt -> IO CSsize

-- | Receive into the connection's buffer and copy out what arrived:
-- @""@ at the end of input or on an error. When not waiting, 'Nothing'
-- if nothing has arrived; when waiting, wait for the socket and retry.
recvInto :: S.Socket -> ForeignPtr Word8 -> Bool -> IO (Maybe ByteString)
recvInto s buffer wait = S.withFdSocket s $ \fd -> loop fd
  where
    loop fd = do
      n <- withForeignPtr buffer $ \p -> c_recv fd p (fromIntegral bufferSize) 0
      if n > 0 then Just <$> withForeignPtr buffer (\p -> B.packCStringLen (castPtr p, fromIntegral n))
      else if n == 0 then pure (Just B.empty)
      else do
        errno <- getErrno
        if errno == eINTR then loop fd
        else if errno == eAGAIN || errno == eWOULDBLOCK then
          if wait then threadWaitRead (Fd fd) >> loop fd else pure Nothing
        else pure (Just B.empty)

foreign import ccall unsafe "ioctl"
  c_ioctl :: CInt -> CULong -> Ptr CInt -> IO CInt

-- | Linux's FIONREAD: how many octets are waiting to be received.
fionread :: CULong
fionread = 0x541B

-- | Receive what is waiting, up to the cap, into a fresh buffer of
-- exactly that size, without waiting: kept whole if the receive fills
-- it (it nearly always does), else copied out. With nothing waiting (or
-- the end of input, which the count does not tell apart), the ordinary
-- receive into the connection's buffer.
recvFresh :: S.Socket -> ForeignPtr Word8 -> Int -> IO (Maybe ByteString)
recvFresh s buffer cap = do
  waiting <- S.withFdSocket s $ \fd -> alloca $ \p -> do
    rc <- c_ioctl fd fionread p
    if rc < 0 then pure 0 else fromIntegral <$> peek p
  if waiting <= 0 then recvInto s buffer False else S.withFdSocket s $ \fd -> do
    let size = min cap waiting
    fp <- BI.mallocByteString size
    let loop = do
          n <- withForeignPtr fp $ \p -> c_recv fd p (fromIntegral size) 0
          if n > 0 then
            if fromIntegral n == size then pure (Just (BI.BS fp size))
            else Just <$> withForeignPtr fp (\p -> B.packCStringLen (castPtr p, fromIntegral n))
          else if n == 0 then pure (Just B.empty)
          else do
            errno <- getErrno
            if errno == eINTR then loop
            else if errno == eAGAIN || errno == eWOULDBLOCK then pure Nothing
            else pure (Just B.empty)
    loop

foreign import ccall unsafe "send"
  c_send :: CInt -> Ptr Word8 -> CSize -> CInt -> IO CSsize

-- | Output up to this size is sent as one piece.
smallSend :: Int
smallSend = 2048

-- | Write all of these. A small response is a head and its content, and
-- writing the two with one vectored write costs more than copying them
-- together and sending once, in the kernel (a check and a copy for
-- each piece) and in marshalling the vector (docs/benchmarks.md). The
-- socket nearly always takes all of something this small; if it does
-- not (or fails), what is left goes the ordinary way, which waits for
-- the socket or throws.
sendPieces :: S.Socket -> [ByteString] -> IO ()
sendPieces s pieces
  | total <= smallSend = do
      sent <- S.withFdSocket s $ \fd -> allocaBytes total $ \buffer -> do
        foldM_ (\at piece -> BU.unsafeUseAsCStringLen piece $ \(p, n) ->
                  copyBytes (buffer `plusPtr` at) (castPtr p) n >> pure (at + n)) 0 pieces
        c_send fd buffer (fromIntegral total) 0
      let done = max 0 (fromIntegral sent)
      when (done < total) (SB.sendAll s (B.drop done (B.concat pieces)))
  | otherwise = SB.sendMany s pieces
  where total = sum (map B.length pieces)

-- | Register a one-shot callback for the event with the event manager
-- of the current capability (as 'threadWaitRead' does).
onReady :: Event -> S.Socket -> IO () -> IO (IO ())
onReady event s callback = S.withFdSocket s $ \fd -> do
  manager <- maybe (ioError (userError "no event manager: the server needs the threaded RTS")) pure
               =<< getSystemEventManager
  key <- registerFd manager (\_ _ -> callback) (Fd fd) event OneShot
  pure (unregisterFd manager key)

foreign import ccall unsafe "writev"
  c_writev :: CInt -> Ptr () -> CInt -> IO CSsize

-- | At most this many pieces go in one vectored write (IOV_MAX is 1024
-- on Linux); the rest wait for the next.
maxPieces :: Int
maxPieces = 64

-- | One non-blocking write of as many of the pieces as fit in one
-- vector: what the socket took, 0 if it would block. Small output is
-- copied together and sent once, as 'sendPieces' does.
trySendPieces :: S.Socket -> [ByteString] -> IO Int
trySendPieces s pieces0 = S.withFdSocket s $ \fd -> retry fd
  where
    pieces = filter (not . B.null) (take maxPieces pieces0)
    total = sum (map B.length pieces)
    retry fd = do
      n <- if total <= smallSend
             then allocaBytes total $ \buffer -> do
               foldM_ (\at piece -> BU.unsafeUseAsCStringLen piece $ \(p, len) ->
                         copyBytes (buffer `plusPtr` at) (castPtr p) len >> pure (at + len)) 0 pieces
               c_send fd buffer (fromIntegral total) 0
             else withVector pieces $ \iov count -> c_writev fd iov count
      if n >= 0 then pure (fromIntegral n) else do
        errno <- getErrno
        if errno == eINTR then retry fd
        else if errno == eAGAIN || errno == eWOULDBLOCK then pure 0
        else throwErrno "trySend"

-- | The pieces as a struct iovec array, valid inside the action.
withVector :: [ByteString] -> (Ptr () -> CInt -> IO a) -> IO a
withVector pieces act = allocaBytes (16 * length pieces) $ \iov -> go iov pieces []
  where
    go iov [] acc = do
      zipWithM_ (\i (p, len) -> do
                   pokeByteOff iov (16 * i) p
                   pokeByteOff iov (16 * i + 8) (fromIntegral len :: CSize))
                [0 ..] (reverse acc)
      act iov (fromIntegral (length acc))
    go iov (b : bs) acc = BU.unsafeUseAsCStringLen b $ \(p, len) -> go iov bs ((p, len) : acc)
