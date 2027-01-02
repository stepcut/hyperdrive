{-# LANGUAGE OverloadedStrings #-}
-- | nghttp3's client (test-nghttp3/client.c) against HTTP/3's core on the
-- real QUIC core, in memory: what it asks is what the handlers hear, and
-- what they say is what it is told, however the octets are cut on the way.
module ClientTests (clientTests) where

import Below
import Control.Monad (foldM, forM_, unless)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust)
import Data.Word (Word64, Word8)
import Foreign.C.Types (CInt(..), CLong(..), CSize(..))
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Hyperdrive.HTTP3.Connection
import Hyperdrive.QUIC.Application (StreamId(..))
import Hyperdrive.Semantics.ControlData (RequestControl(..))
import Hyperdrive.Semantics.Field
import Hyperdrive.Semantics.Method (methodBytes)
import Hyperdrive.Semantics.Status (mkStatus)
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

data Client

foreign import ccall unsafe "hd_client_new" c_new :: IO (Ptr Client)
foreign import ccall unsafe "hd_client_free" c_free :: Ptr Client -> IO ()
foreign import ccall unsafe "hd_client_request" c_request :: Ptr Client -> CInt -> Ptr Word8 -> CLong -> CInt -> IO CInt
foreign import ccall unsafe "hd_client_write" c_write :: Ptr Client -> Ptr Word8 -> CSize -> IO CLong
foreign import ccall unsafe "hd_client_read"
  c_read :: Ptr Client -> Word64 -> Ptr Word8 -> CSize -> CInt -> Ptr Word8 -> CSize -> IO CLong

-- | More than any one call writes here.
withOutput :: (Ptr Word8 -> CSize -> IO CLong) -> IO [(Char, Word64, ByteString)]
withOutput f = do
  fp <- mallocForeignPtrBytes capacity
  n <- withForeignPtr fp $ \p -> f p (fromIntegral capacity)
  unless (n >= 0) $ fail "the output was too small"
  pure (records (B.copy (BI.BS fp (fromIntegral n))))
  where
    capacity = 4000000
    records b
      | B.null b = []
      | otherwise = let n = number 9 4 b in (BI.w2c (B.head b), number 1 8 b, B.take n (B.drop 13 b)) : records (B.drop (13 + n) b)
    number :: Num n => Int -> Int -> ByteString -> n
    number i k b = sum [ fromIntegral (B.index b (i + j)) * 256 ^ j | j <- [0 .. k - 1] ]

data Exchange = Exchange
  { exMethod   :: ByteString
  , exFields   :: [(ByteString, ByteString)]
  , exContent  :: Maybe (Int, Bool)               -- ^ the request's, and whether trailers follow
  , exStatus   :: Int
  , exAnswer   :: [(ByteString, ByteString)]
  , exWrites   :: [Int]
  , exTrailers :: [(ByteString, ByteString)]
  } deriving (Show)

exchange :: Gen Exchange
exchange = do
  content <- frequency [(1, pure Nothing), (2, Just <$> ((,) <$> frequency [(1, pure 0), (3, choose (1, 300)), (1, choose (1, 60000))] <*> arbitrary))]
  method <- maybe (elements ["GET", "OPTIONS", "DELETE"]) (const (elements ["POST", "PUT"])) content
  Exchange method <$> fields <*> pure content <*> elements [200, 404, 500, 299] <*> fields
           <*> listOf (frequency [(1, pure 0), (4, choose (1, 2000)), (1, choose (1, 200000))]) <*> oneof [pure [], fields]
  where
    fields = resize 6 (listOf ((,) <$> ((<>) "x-" . C.pack <$> listOf1 (elements "abcz09-")) <*> value))
             >>= \fs -> (fs ++) <$> sublistOf [("accept", "*/*"), ("user-agent", "nghttp3"), ("content-type", "text/html; charset=utf-8"), ("authorization", "secret")]
    value = C.pack <$> oneof [pure "", resize 30 (listOf1 (elements "abcdefgh0123~%\"")), resize 300 (listOf1 (elements "aeiou"))]

-- | What the client made of a response: its fields, content, trailers, and
-- whether it ended.
data Made = Made [(ByteString, ByteString)] ByteString [(ByteString, ByteString)] Bool deriving (Eq, Show)

exchanges :: Property
exchanges = forAll (resize 8 (listOf1 (resize 30 exchange))) $ \exs -> forAll (choose (1, 3000)) $ \piece -> ioProperty $ do
  result <- do
    client <- c_new
    unless (client /= nullPtr) $ fail "no client"
    forM_ (zip [0 ..] exs) $ \(k, ex) -> do
      r <- BU.unsafeUseAsCString (requestFields ex) $ \p ->
        c_request client k (castPtr p) (maybe (-1) (fromIntegral . fst) (exContent ex)) (if maybe False snd (exContent ex) then 1 else 0)
      unless (r == 0) $ fail ("the request was not taken: " ++ show r)
    said <- withOutput (c_write client)
    -- the requests, as the client sends them
    let w1 = foldl' (carry piece) (start 3) said
        -- and the responses, interleaved
        begun = says [ Respond (StreamId (4 * k)) (ResponseHead (fromJust (mkStatus (exStatus ex))) (fieldsOf (exAnswer ex)) True Nothing) | (k, ex) <- zip [0 ..] exs ] w1
        w2 = foldl' (\w (k, ex) -> let sid = StreamId (4 * k) in
                       drive (says [EndBody sid (fieldsOf (exTrailers ex)), HandlerDone sid]
                               (foldl' (\w' n -> drive (says [WriteBody sid (B.replicate n 0x62)] w')) w (exWrites ex)))) begun (zip [0 ..] exs)
    -- what the client makes of them
    made <- newIORef []
    forM_ (3 : map (4 *) (zipWith const [0 ..] exs)) $ \sid -> do
      let octets = octetsSent sid w2
          parts = split piece octets
      _ <- foldM (\i b -> do
             rs <- BU.unsafeUseAsCStringLen (b <> "\0") $ \(p, n) ->
               withOutput (c_read client sid (castPtr p) (fromIntegral (n - 1)) (if i == length parts && ended sid w2 then 1 else 0))
             modifyIORef made (reverse rs ++)
             pure (i + 1)) (1 :: Int) parts
      pure ()
    rest <- withOutput (c_write client)
    c_free client
    records <- reverse <$> readIORef made
    pure (w2, said ++ rest, records)
  let (w, sent, records) = result
      errors = [ e | ('X', _, e) <- sent ++ records ] ++ [ "asked for an end" | (t, _, _) <- records, t `elem` ("QR" :: String) ]
      byStream = M.fromListWith (flip (++)) [ (s, [(t, b)]) | (t, s, b) <- records ]
  pure $ conjoin
    [ counterexample "nghttp3's errors" (errors === [])
    , outcome w === Going, misuses w === []
    , counterexample "left" (streamsKept (wHttp w) === (0, 0))
    , conjoin [ counterexample (show k) (heardOf (4 * k) w === asked ex .&&. gather (M.findWithDefault [] (4 * k) byStream) === answer ex)
              | (k, ex) <- zip [0 ..] exs ] ]
  where
    requestFields ex = serialized ([(":method", exMethod ex), (":scheme", "https"), (":authority", "a.example"), (":path", "/p?q")] ++ exFields ex)
    serialized fs = word32 (length fs) <> B.concat [word32 (B.length n) <> n <> word32 (B.length v) <> v | (n, v) <- fs]
    word32 x = B.pack [fromIntegral (x `shiftR` (8 * i)) | i <- [0 .. 3]]
    carry piece w (tag, sid, b) = case tag of
      'S' -> foldl' (\w' p -> send sid (Octets p) w') w (split piece b)
      'F' -> send sid End w
      _ -> w
    -- a long string not in very many
    split piece b = pieces (max piece (B.length b `div` 200)) b
    pieces n b | B.length b <= n = [b]
               | otherwise = B.take n b : pieces n (B.drop n b)
    asked ex = ( exMethod ex, exFields ex, maybe 0 fst (exContent ex)
               , if maybe False snd (exContent ex) then [("x-sum", "abc")] else [] )
    heardOf sid w = ( B.concat [ methodBytes (controlMethod (requestControl h)) | NewRequest (StreamId s) h <- heard w, s == sid ]
                    , concat [ listed (controlFields (requestControl h)) | NewRequest (StreamId s) h <- heard w, s == sid ]
                    , sum [ B.length d | Content (StreamId s) d <- heard w, s == sid ]
                    , concat [ listed ts | RequestEnd (StreamId s) ts <- heard w, s == sid ] )
    answer ex = Made ((":status", C.pack (show (exStatus ex))) : exAnswer ex) (B.replicate (sum (exWrites ex)) 0x62) (exTrailers ex) True
    gather = go (Made [] "" [] False) False
      where
        go (Made fs c ts e) inTrailers rs = case rs of
          ('N', n) : ('V', v) : more | inTrailers -> go (Made fs c (ts ++ [(n, v)]) e) True more
                                     | otherwise -> go (Made (fs ++ [(n, v)]) c ts e) False more
          ('T', _) : more -> go (Made fs c ts e) True more
          ('D', d) : more -> go (Made fs (c <> d) ts e) inTrailers more
          ('E', _) : more -> go (Made fs c ts True) inTrailers more
          _ -> Made fs c ts e

fieldsOf :: [(ByteString, ByteString)] -> Fields
fieldsOf fs = fieldsFromList [ (fromJust (mkFieldName n), either (error . show) id (mkFieldValue v)) | (n, v) <- fs ]

listed :: Fields -> [(ByteString, ByteString)]
listed ts = [ (fieldNameBytes k, fieldValueBytes v) | (k, v) <- fieldsToList ts ]

clientTests :: TestTree
clientTests = testGroup "nghttp3's client"
  [ testProperty "it is understood, and understands" exchanges ]
