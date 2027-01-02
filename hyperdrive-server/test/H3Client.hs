{-# LANGUAGE LambdaCase, OverloadedStrings #-}
-- | An HTTP/3 client for the server's tests: our own QUIC client (QuicTests)
-- with this package's frames and QPACK. A thread of its own gives back the
-- credit of all that comes, and sorts it by stream.
module H3Client
  ( Client3
  , quicOf
  , connect3
  , over3
  , over3With
  , stop3
  , forget3
  , request3
  , begin3
  , more3
  , result3
  , results3
  , soonSeen
  , goAways
  , requestsAllowed
  , allowed3
  , allowedUni3
  , hold3
  , over3Now
  , Result3(..)
  , ended3
  , framesOf
  , headers3
  , data3
  ) where

import Control.Concurrent.STM
import Control.Concurrent
import Control.Exception (mask_)
import Control.Monad
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import Data.Word (Word64)
import Hyperdrive.HTTP3.Frame
import Hyperdrive.QPACK.Decode (Section(..), decodeSection)
import Hyperdrive.QPACK.Encode (encodeSection)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Varint (DecodedVarint(..), decodeVarint)
import Network.Socket (PortNumber)
import OwnerTests (soon)
import QuicTests (Client(..), Clients, clientTo, says)

data Client3 = Client3
  { quicOf  :: Client
  , c3Got   :: TVar (M.Map Word64 Got)
  , c3Sorts :: ThreadId
  , c3Holds :: TVar Bool              -- ^ credit is not given back
  , c3Rest  :: TVar [Output]          -- ^ what is not of a stream, newest first
  }

data Got = Got
  { gotOctets :: ![ByteString]        -- ^ newest first
  , gotFin    :: !Bool
  , gotReset  :: !(Maybe Word64)
  }

-- | Connect, and open the control stream with empty SETTINGS. The thread
-- ends with the client's other threads, as it then waits for ever.
connect3 :: Clients -> PortNumber -> IO Client3
connect3 cs port = clientTo cs port >>= over3

-- | Over a connection whose handshake is under way.
over3 :: Client -> IO Client3
over3 = over3With []

-- | And with these settings.
over3With :: [Setting] -> Client -> IO Client3
over3With settings c = do
  got <- newTVarIO M.empty
  rest <- newTVarIO []
  holds <- newTVarIO False
  t <- mask_ $ forkIOWithUnmask $ \u -> u (sorting c got rest holds)
  let c3 = Client3 c got t holds rest
  ok <- soon (any started <$> readTVar (c3Rest c3))
  unless ok $ fail "the handshake did not complete"
  says c (StreamSend (StreamId 2) [B.singleton 0, settingsFrame settings] False)
  pure c3
  where
    started = \case { PeerStreamLimit Bidirectional _ -> True; Closed _ -> True; _ -> False }

sorting :: Client -> TVar (M.Map Word64 Got) -> TVar [Output] -> TVar Bool -> IO ()
sorting c gots rest holds = forever $ do
  new <- atomically $ readTVar (cHeard c) >>= \os -> check (not (null os)) >> reverse os <$ writeTVar (cHeard c) []
  forM_ new $ \case
    StreamData sid@(StreamId n) bs fin -> do
      atomically (modifyTVar' gots (M.alter (\g -> let g' = orNew g in Just g' { gotOctets = bs : gotOctets g', gotFin = fin || gotFin g' }) n))
      kept <- readTVarIO holds
      unless (B.null bs || kept) $ says c (StreamConsumed sid (B.length bs))
    StreamResetByPeer (StreamId n) e ->
      atomically (modifyTVar' gots (M.alter (\g -> Just (orNew g) { gotReset = Just e }) n))
    o -> atomically (modifyTVar' rest (o :))
  where orNew = maybe (Got [] False Nothing) id

headers3, data3 :: ByteString -> ByteString
headers3 b = frameHeader HEADERS (B.length b) <> b
data3 b = frameHeader DATA (B.length b) <> b

-- | The client is not needed any more.
stop3 :: Client3 -> IO ()
stop3 c = killThread (c3Sorts c)

-- | Drop what is kept of a stream that is over, and of the connection.
forget3 :: Client3 -> Word64 -> IO ()
forget3 c n = atomically (modifyTVar' (c3Got c) (M.delete n) >> writeTVar (c3Rest c) [])

-- | A request, whole, with its content in one DATA frame if there is any.
request3 :: Client3 -> Word64 -> [(ByteString, ByteString)] -> ByteString -> IO ()
request3 c n fields body = says (quicOf c) $
  StreamSend (StreamId n) (headers3 (encodeSection fields) : [ data3 body | not (B.null body) ]) True

-- | The head of one that goes on.
begin3 :: Client3 -> Word64 -> [(ByteString, ByteString)] -> IO ()
begin3 c n fields = more3 c n [headers3 (encodeSection fields)] False

more3 :: Client3 -> Word64 -> [ByteString] -> Bool -> IO ()
more3 c n bs fin = says (quicOf c) (StreamSend (StreamId n) bs fin)

data Result3 = Result3
  { res3Headers  :: [(ByteString, ByteString)]
  , res3Body     :: ByteString
  , res3Trailers :: [(ByteString, ByteString)]
  , res3Reset    :: Maybe Word64
  , res3Ended    :: Bool              -- ^ with a fin
  } deriving (Eq, Show)

-- | A stream's response, once it has ended, or the connection has, or 20 s
-- have passed.
result3 :: Client3 -> Word64 -> IO Result3
result3 c n = do
  _ <- soon ((||) <$> over <*> (any gone <$> readTVar (c3Rest c)))
  got <- M.lookup n <$> readTVarIO (c3Got c)
  pure (maybe (Result3 [] "" [] Nothing False) resultOf got)
  where
    over = maybe False (\g -> gotFin g || gotReset g /= Nothing) . M.lookup n <$> readTVar (c3Got c)

results3 :: Client3 -> [Word64] -> IO (M.Map Word64 Result3)
results3 c ns = M.fromList . zip ns <$> mapM (result3 c) ns

gone :: Output -> Bool
gone = \case { Closed _ -> True; ClosingUntil _ _ -> True; DrainingUntil _ _ -> True; _ -> False }

-- | How the connection ended, once it has.
ended3 :: Client3 -> IO (Maybe CloseReason)
ended3 c = do
  _ <- soon (any gone <$> readTVar (c3Rest c))
  os <- readTVarIO (c3Rest c)
  pure (listToMaybe [ r | o <- reverse os, r <- case o of { ClosingUntil _ r' -> [r']; DrainingUntil _ r' -> [r']; Closed r' -> [r']; _ -> [] } ])

-- | Whether this comes to be true of a response that has not ended.
soonSeen :: Client3 -> Word64 -> (Result3 -> Bool) -> IO Bool
soonSeen c n p = soon (maybe False (p . resultOf) . M.lookup n <$> readTVar (c3Got c))

-- | From here on it gives no credit back: a client that reads no more.
hold3 :: Client3 -> IO ()
hold3 c = atomically (writeTVar (c3Holds c) True)

-- | Wait until the server allows this request stream, or the connection is
-- over: then False.
allowed3 :: Client3 -> Word64 -> IO Bool
allowed3 c n = do
  _ <- soon ((||) <$> there <*> over3Now c)
  atomically ((&&) <$> there <*> (not <$> over3Now c))
  where there = (\os -> or [ 4 * m > n | PeerStreamLimit Bidirectional m <- os ]) <$> readTVar (c3Rest c)

-- | The same, of a unidirectional one.
allowedUni3 :: Client3 -> Word64 -> IO Bool
allowedUni3 c n = do
  _ <- soon ((||) <$> there <*> over3Now c)
  atomically ((&&) <$> there <*> (not <$> over3Now c))
  where there = (\os -> or [ 4 * m > n | PeerStreamLimit Unidirectional m <- os ]) <$> readTVar (c3Rest c)

over3Now :: Client3 -> STM Bool
over3Now c = any gone <$> readTVar (c3Rest c)

-- | How many requests the server lets the client have open.
requestsAllowed :: Client3 -> IO [Word64]
requestsAllowed c = (\os -> [ n | PeerStreamLimit Bidirectional n <- os ]) <$> readTVarIO (c3Rest c)

-- | The streams named by the GOAWAYs on the server's control stream.
goAways :: Client3 -> IO [Word64]
goAways c = do
  got <- M.lookup 3 <$> readTVarIO (c3Got c)
  pure [ i | (t, p) <- maybe [] (framesOf . B.drop 1 . B.concat . reverse . gotOctets) got, t == GOAWAY, Just i <- [readId p] ]

resultOf :: Got -> Result3
resultOf g = Result3
  { res3Headers = maybe [] id (listToMaybe final)
  , res3Body = B.concat [ p | (DATA, p) <- frames ]
  , res3Trailers = concat (drop 1 final)
  , res3Reset = gotReset g, res3Ended = gotFin g }
  where
    frames = framesOf (B.concat (reverse (gotOctets g)))
    heads = [ either (\e -> error ("QPACK: " ++ show e)) listed (decodeSection 1000000 1000 p) | (HEADERS, p) <- frames ]
    listed = \case { Fields fs -> fs; SectionTooLarge -> [] }
    final = filter (maybe True (not . ("1" `B.isPrefixOf`)) . lookup ":status") heads

-- | The frames that are whole.
framesOf :: ByteString -> [(FrameType, ByteString)]
framesOf bs = case decodeVarint bs 0 of
  Decoded t i | Decoded n j <- decodeVarint bs i, B.length bs - j >= fromIntegral n ->
    (FrameType t, B.take (fromIntegral n) (B.drop j bs)) : framesOf (B.drop (j + fromIntegral n) bs)
  _ -> []
