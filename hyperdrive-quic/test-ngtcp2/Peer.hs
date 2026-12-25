{-# LANGUAGE OverloadedStrings #-}
-- | What the connection differentials against ngtcp2 share
-- (docs/quic-design.md, parts 6 and 3d-ii): ngtcp2's server
-- (test-ngtcp2/conn.c) and ours, confirmed, read 1-RTT packets a peer
-- builds; how each packet fared, and what each server sent.
module Peer
  ( Hdqc
  , c_new, c_free, c_read, c_write, c_error_code
  , c_new_streams, c_max_streams, c_stream_limit, c_conn_limit, c_held
  , Outcome(..)
  , t0ns
  , packetBytes
  , payload
  , theirRead
  , writeTheirs
  , theirPayloads
  , ackOf
  , feed
  , readGen
  , writeGen
  , ourServer
  , ourServerWith
  , path
  , ourRead
  , outcome
  , sentBy
  , acksIn
  ) where

import Control.Monad (forM)
import Data.Bits (shiftR, (.&.), (.|.))
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.List (sort)
import Data.Word (Word64, Word8)
import Foreign.C.Types (CInt(..), CSize(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import qualified Data.ByteString.Unsafe as BU
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..))
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters

------------------------------------------------------------------------
-- ngtcp2

data Hdqc

foreign import ccall unsafe "hdqc_new" c_new :: Word64 -> Word64 -> Word64 -> IO (Ptr Hdqc)
foreign import ccall unsafe "hdqc_free" c_free :: Ptr Hdqc -> IO ()
foreign import ccall unsafe "hdqc_read" c_read :: Ptr Hdqc -> Ptr Word8 -> CSize -> Word64 -> Ptr CInt -> Ptr CInt -> IO CInt
foreign import ccall unsafe "hdqc_write" c_write :: Ptr Hdqc -> Word64 -> Ptr Int64 -> Ptr CInt -> CInt -> IO CInt
foreign import ccall unsafe "hdqc_error_code" c_error_code :: CInt -> IO Word64

-- | A server with stream parameters (max_data, the three stream
-- windows, the two stream counts), whether its application consumes,
-- whether it ends its side with a reset, and the octets it sends
-- before its fin.
foreign import ccall unsafe "hdqc_new_streams" c_new_streams :: Word64 -> Word64 -> Word64 -> Ptr Word64 -> CInt -> CInt -> CSize -> IO (Ptr Hdqc)
foreign import ccall unsafe "hdqc_max_streams" c_max_streams :: Ptr Hdqc -> CInt -> IO Word64
foreign import ccall unsafe "hdqc_stream_limit" c_stream_limit :: Ptr Hdqc -> Int64 -> IO Word64
foreign import ccall unsafe "hdqc_conn_limit" c_conn_limit :: Ptr Hdqc -> IO Word64
foreign import ccall unsafe "hdqc_sent" c_sent :: Ptr Hdqc -> CInt -> Ptr Word8 -> IO CSize
foreign import ccall unsafe "hdqc_held" c_held :: Ptr Hdqc -> Int64 -> IO CInt

------------------------------------------------------------------------
-- Packets

-- | A close carries its code and, for ours, the frame type of its
-- CONNECTION_CLOSE (none for ngtcp2's, whose library error has none);
-- outcomes compare by code alone ('sameAs').
data Outcome = Taken | NotTaken | Closes !Word64 !(Maybe Word64)
  deriving (Eq, Ord, Show)

t0ns :: Word64
t0ns = 1000000000

-- | A 1-RTT packet as both servers read it: no header protection, a
-- four-octet packet number, and a stand-in tag naming the generation.
packetBytes :: Word64 -> Int -> Bool -> [Frame] -> ByteString
packetBytes pn gen phase frames =
  B.concat [ B.singleton (0x40 .|. (if phase then 0x04 else 0) .|. 0x03), B.replicate 8 0x11
           , B.pack [ fromIntegral (pn `shiftR` s) | s <- [24, 16, 8, 0] ]
           , payload frames, B.singleton (fromIntegral gen), B.replicate 15 0 ]

payload :: [Frame] -> ByteString
payload frames = encodeFrames (frames ++ [Ping, Padding 3])

theirRead :: Ptr Hdqc -> Word64 -> Word64 -> Int -> Bool -> [Frame] -> IO (Maybe Int, Outcome)
theirRead h now pn gen phase frames = do
  let bytes = packetBytes pn gen phase frames
  BU.unsafeUseAsCStringLen bytes $ \(p, n) -> alloca $ \tp -> alloca $ \op -> do
    rv <- c_read h (castPtr p) (fromIntegral n) now tp op
    t <- peek tp
    o <- peek op
    code <- c_error_code rv
    let tried = if t < 0 then Nothing else Just (fromIntegral t)
    pure (tried, if rv < 0 then Closes code Nothing else if o /= 0 then Taken else NotTaken)

-- | Everything ngtcp2 sends now: packet numbers and generations, or
-- the code a library error closes with.
writeTheirs :: Ptr Hdqc -> Word64 -> IO (Either Word64 [(Word64, Int)])
writeTheirs h now = allocaArray 64 $ \pns -> allocaArray 64 $ \gs -> do
  n <- c_write h now pns gs 64
  if n < 0 then Left <$> c_error_code n
  else if n == 0 then pure (Right []) else do
    ps <- peekArray (fromIntegral n) pns
    g <- peekArray (fromIntegral n) gs
    pure (Right (zip (map fromIntegral ps) (map fromIntegral g)))

-- | The frames of each of the packets the last 'writeTheirs' gave.
theirPayloads :: Ptr Hdqc -> Int -> IO [ByteString]
theirPayloads h n = forM [0 .. n - 1] $ \i -> allocaArray 1500 $ \p -> do
  len <- c_sent h (fromIntegral i) p
  B.packCStringLen (castPtr p, fromIntegral len)

-- | An ACK of exactly the packets sent, highest range first.
ackOf :: [(Word64, Int)] -> [Frame]
ackOf sent = case ranges (reverse (sort (map fst sent))) of
  [] -> []
  rs@((_, hi) : _) -> [Ack hi 0 rs Nothing]
  where
    ranges [] = []
    ranges (x : xs) = let (run, rest) = spanDown x xs in (minimum (x : run), x) : ranges rest
    spanDown x (y : ys) | y + 1 == x = let (r, rest) = spanDown y ys in (y : r, rest)
    spanDown _ ys = ([], ys)

------------------------------------------------------------------------
-- Ours

-- | A step, each 'DeriveNextKeys' answered as the shell answers it: a
-- generation's key is 5 + 100 g to read, 6 + 100 g to write.
feed :: Time -> Input -> Conn -> (Conn, [Output])
feed t i c0 = let (c, outs) = step t i c0 in foldl' answer (c, []) outs
  where
    answer (c, acc) o = case o of
      DeriveNextKeys (KeyId k) -> let (c', o') = feed t (KeysDerived (KeyId k) (KeyId (k + 100))) c in (c', acc ++ [o] ++ o')
      _ -> (c, acc ++ [o])

readGen, writeGen :: KeyId -> Int
readGen (KeyId k) = fromIntegral ((k - 5) `div` 100)
writeGen (KeyId k) = fromIntegral ((k - 6) `div` 100)

ourServer :: (Conn, [(Word64, Int)])
ourServer = sentBy <$> ourServerWith id

-- | Our server, its transport parameters changed as given (part 3d-ii's
-- stream limits).
ourServerWith :: (TransportParameters -> TransportParameters) -> (Conn, [Output])
ourServerWith tp =
  let ours = ConnectionId (B.replicate 8 0x11)
      peer = ConnectionId (B.replicate 8 0x33)
      st = defaultConnSettings { csHandshakeTimeout = Nothing, csParameters = tp (csParameters defaultConnSettings) }
      c0 = fst (newConn st (Time t0ns) (NewConn path (ours, ResetToken (B.replicate 16 0x55)) (ConnectionId (B.replicate 8 0x22)) Nothing peer True False B.empty))
      params = encodeTransportParameters defaultTransportParameters { tpInitialSourceConnectionId = Just (B.replicate 8 0x33) } []
      (c, outs) = foldl' (\(cn, acc) i -> let (cn', o) = feed (Time t0ns) i cn in (cn', acc ++ o)) (c0, [])
        [ Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
              , TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3) ]
        , PacketOpened path (Opening HandshakeSpace 0 Current 0xe0 peer 0) (encodeFrames [Ping])
        , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
              , TlsDone "hq-interop" params ] ]
  in (c, outs)

path :: PathInfo
path = PathInfo (Address (IPv4 0x7f000001) 4433) (Address (IPv4 0x7f000001) 50000)

ourRead :: Word64 -> Conn -> Word64 -> Int -> Bool -> [Frame] -> (Maybe Int, Conn, [Output])
ourRead now c pn gen phase frames =
  let first = 0x40 .|. (if phase then 0x04 else 0) .|. 0x03
      t = Time now
  in case planOpen c (Packet OneRtt (B.replicate 8 0x11) B.empty B.empty 0 0) first (pn .&. 0xffffffff) 4 of
       DropPacket r -> let (c', o) = feed t (PacketDropped r) c in (Nothing, c', o)
       OpenWith k op
         | readGen k == gen -> let (c', o) = feed t (PacketOpened path op (payload frames)) c in (Just gen, c', o)
         | otherwise -> let (c', o) = feed t (PacketUndecryptable path op) c in (Just (readGen k), c', o)

outcome :: Maybe Int -> [Output] -> Outcome
outcome tried outs = case [ (e, ft) | SealClose (OutDatagram ps) <- outs, p <- ps
                                    , Right fs <- [decodeFrames OneRtt (outPayload p)], ConnectionClose e ft _ <- fs ] of
  (e, ft) : _ -> Closes e ft
  [] | Nothing <- tried -> NotTaken
     | any isDrop outs -> NotTaken
     | otherwise -> Taken
  where isDrop o = case o of
          Dropped _ -> True
          _ -> False

-- | Our 1-RTT packets in the outputs: numbers and generations.
sentBy :: [Output] -> [(Word64, Int)]
sentBy outs = [ (outNumber p, writeGen (outKey p)) | p <- oneRttIn outs ]

-- | Our 1-RTT packets with an ACK in the outputs: the packet's number and
-- the largest its ACK names.
acksIn :: [Output] -> [(Word64, Word64)]
acksIn outs = [ (outNumber p, l) | p <- oneRttIn outs, Right fs <- [decodeFrames OneRtt (outPayload p)], Ack l _ _ _ <- fs ]

oneRttIn :: [Output] -> [OutPacket]
oneRttIn outs = [ p | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps, B.head (outHeader p) .&. 0x80 == 0 ]

