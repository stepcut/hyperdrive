{-# LANGUAGE OverloadedStrings #-}
-- | Key update at the connection, against ngtcp2 (docs/quic-design.md,
-- part 6, "The differential against ngtcp2"). A peer sends 1-RTT
-- packets to a confirmed server, ours and ngtcp2's (test-ngtcp2/conn.c):
-- it updates its keys, holds packets back and sends them late, changes
-- a Key Phase bit, acknowledges what the server sent, and lets time
-- pass. For each packet the two must try the same key generation and
-- agree whether it was taken, dropped, or ended the connection, or
-- differ in one of the known ways ('knownConn'). Each scenario is
-- compared up to its first disagreement, after which the two differ in
-- state.
module ConnDiff
  ( Event(..)
  , Outcome(..)
  , Step(..)
  , ConnVerdict(..)
  , scenario
  , runScenario
  , compareScenario
  ) where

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
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Test.QuickCheck hiding ((.&.))

------------------------------------------------------------------------
-- ngtcp2

data Hdqc

foreign import ccall unsafe "hdqc_new" c_new :: Word64 -> Word64 -> Word64 -> IO (Ptr Hdqc)
foreign import ccall unsafe "hdqc_free" c_free :: Ptr Hdqc -> IO ()
foreign import ccall unsafe "hdqc_read" c_read :: Ptr Hdqc -> Ptr Word8 -> CSize -> Word64 -> Ptr CInt -> Ptr CInt -> IO CInt
foreign import ccall unsafe "hdqc_write" c_write :: Ptr Hdqc -> Word64 -> Ptr Int64 -> Ptr CInt -> CInt -> IO CInt
foreign import ccall unsafe "hdqc_error_code" c_error_code :: CInt -> IO Word64

------------------------------------------------------------------------
-- Scenarios

-- | What the peer does next.
data Event
  = Send Bool        -- ^ a packet (with an ACK of all the server sent, or not)
  | Hold             -- ^ a packet, held back
  | Release          -- ^ the held packets, oldest first, late
  | Update           -- ^ its next packets under its next keys
  | Forge            -- ^ a packet whose Key Phase bit is changed in flight
  | Wait Word64      -- ^ milliseconds pass
  deriving (Eq, Show)

scenario :: Gen [Event]
scenario = do
  n <- choose (5, 40)
  vectorOf n $ frequency
    [ (8, Send <$> arbitrary), (2, pure Hold), (2, pure Release), (1, pure Update)
    , (1, pure Forge), (3, Wait <$> elements [1, 30, 400, 1100, 3500]) ]

-- | What became of a packet at a server: the generation it tried (none
-- if it tried none) and the outcome.
-- | A close carries its code and, for ours, the frame type of its
-- CONNECTION_CLOSE (none for ngtcp2's, whose library error has none);
-- outcomes compare by code alone ('sameAs').
data Outcome = Taken | NotTaken | Closes !Word64 !(Maybe Word64)
  deriving (Eq, Ord, Show)

sameAs :: (Maybe Int, Outcome) -> (Maybe Int, Outcome) -> Bool
sameAs (t, o) (t', o') = t == t' && codeOf o == codeOf o'
  where codeOf x = case x of
          Closes c _ -> Closes c Nothing
          _ -> x

data Step = Step
  { stPn      :: !Word64
  , stGen     :: !Int            -- ^ the generation that sealed it
  , stPhase   :: !Bool           -- ^ its Key Phase bit as received
  , stOurs    :: !(Maybe Int, Outcome)
  , stTheirs  :: !(Maybe Int, Outcome)
  , stCurrent :: !Int            -- ^ our current read generation before it
  , stLargest :: !(Maybe Word64) -- ^ the largest packet number we had received before it
  } deriving (Show)

------------------------------------------------------------------------
-- Running both

t0ns :: Word64
t0ns = 1000000000

-- | The peer's state: its next packet number and generation, the
-- packets held, and each server's sent packet numbers.
data Peer = Peer
  { pNext :: !Word64, pGen :: !Int, pHeld :: ![(Word64, Int, Bool, [Frame], [Frame])] }

-- | Both servers through the events; the packets delivered, compared.
runScenario :: [Event] -> IO [Step]
runScenario events = do
  h <- c_new t0ns maxBound 30000
  (ours0, oursSent0) <- pure (ourServer)
  theirsSent0 <- either (\e -> fail ("ngtcp2's first write: " ++ show e)) pure =<< writeTheirs h t0ns
  r <- go h (Peer 0 0 []) t0ns ours0 oursSent0 theirsSent0 events []
  c_free h
  pure r
  where
    go _ _ _ _ _ _ [] acc = pure (reverse acc)
    go h p now c oursSent theirsSent (e : es) acc = case e of
      Wait ms -> do
        let now' = now + ms * 1000000
            (c', o) = feed (Time now') Timeout c
        w <- writeTheirs h now'
        case w of
          -- an error from ngtcp2's timers or sending: a step of its own
          Left code -> pure (reverse (Step (pNext p) (-1) False (Nothing, outcome Nothing o) (Nothing, Closes code Nothing)
                                           (fromIntegral (K.readGeneration (connKeys c'))) Nothing : acc))
          Right ts -> go h p now' c' (oursSent ++ sentBy o) (theirsSent ++ ts) es acc
      Update -> go h p { pGen = pGen p + 1 } now c oursSent theirsSent es acc
      Hold -> let pn = pNext p
                  item = (pn, pGen p, odd (pGen p), ackOf oursSent, ackOf theirsSent)
              in go h p { pNext = pn + 1, pHeld = pHeld p ++ [item] } now c oursSent theirsSent es acc
      Release -> deliverAll h p { pHeld = [] } now c oursSent theirsSent (pHeld p) es acc
      Send withAck -> let pn = pNext p
                          item = (pn, pGen p, odd (pGen p), if withAck then ackOf oursSent else [], if withAck then ackOf theirsSent else [])
                      in deliverAll h p { pNext = pn + 1 } now c oursSent theirsSent [item] es acc
      Forge -> let pn = pNext p
                   item = (pn, pGen p, not (odd (pGen p)), [], [])
               in deliverAll h p { pNext = pn + 1 } now c oursSent theirsSent [item] es acc
    deliverAll h p now c oursSent theirsSent [] es acc = go h p now c oursSent theirsSent es acc
    deliverAll h p now c oursSent theirsSent ((pn, gen, phase, ackO, ackT) : rest) es acc = do
      let current = fromIntegral (K.readGeneration (connKeys c))
          largest = S.largestReceived (connSpace ApplicationSpace c)
          (tried, c', o) = ourRead now c pn gen phase ackO
          oursOut = outcome tried o
      (theirTried, theirRead') <- theirRead h now pn gen phase ackT
      w <- writeTheirs h now
      -- an error from ngtcp2's sending after the packet is its outcome
      let (ts, theirOut) = case w of
            Left code | not (isClose theirRead') -> ([], Closes code Nothing)
            Left _ -> ([], theirRead')
            Right sent -> (sent, theirRead')
          st = Step pn gen phase (tried, oursOut) (theirTried, theirOut) current largest
          stop = not (sameAs (tried, oursOut) (theirTried, theirOut)) || isClose oursOut || isClose theirOut
      if stop then pure (reverse (st : acc))
      else deliverAll h p now c' (oursSent ++ sentBy o) (theirsSent ++ ts) rest es (st : acc)
    isClose o = case o of
      Closes _ _ -> True
      _ -> False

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
ourServer =
  let ours = ConnectionId (B.replicate 8 0x11)
      peer = ConnectionId (B.replicate 8 0x33)
      st = defaultConnSettings { csHandshakeTimeout = Nothing }
      c0 = fst (newConn st (Time t0ns) (NewConn path (ours, ResetToken (B.replicate 16 0x55)) (ConnectionId (B.replicate 8 0x22)) Nothing peer True False))
      params = encodeTransportParameters defaultTransportParameters { tpInitialSourceConnectionId = Just (B.replicate 8 0x33) } []
      (c, outs) = foldl' (\(cn, acc) i -> let (cn', o) = feed (Time t0ns) i cn in (cn', acc ++ o)) (c0, [])
        [ Tls [ TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)
              , TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3) ]
        , PacketOpened path (Opening HandshakeSpace 0 Current 0xe0 peer) (encodeFrames [Ping])
        , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
              , TlsDone "hq-interop" params ] ]
  in (c, sentBy outs)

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
sentBy outs = [ (outNumber p, writeGen (outKey p)) | Transmit _ ds <- outs, OutDatagram ps <- ds, p <- ps
              , B.head (outHeader p) .&. 0x80 == 0 ]

------------------------------------------------------------------------
-- The verdict

data ConnVerdict = ConnAgree | ConnKnown String | ConnUnexplained String
  deriving (Eq, Show)

-- | The first disagreement of a scenario, if any, named.
compareScenario :: [Step] -> ConnVerdict
compareScenario steps = case [ s | s <- steps, not (sameAs (stOurs s) (stTheirs s)) ] of
  [] -> ConnAgree
  s : _ -> maybe (ConnUnexplained (describe s)) ConnKnown (knownConn s)

describe :: Step -> String
describe s = "packet " ++ show (stPn s) ++ " under generation " ++ show (stGen s) ++ " (phase bit "
  ++ show (fromEnum (stPhase s)) ++ "): ours " ++ show (stOurs s) ++ ", ngtcp2's " ++ show (stTheirs s)
  ++ "; our current read generation " ++ show (stCurrent s)

-- | The known differences, each from ngtcp2 1.23.0's source
-- (lib/ngtcp2_conn.c; the step 2 survey, Q2, and Fable's review of the
-- part 6 plan).
--
-- Each is narrowed to what it names (Fable's review of the build,
-- finding 2): our KEY_UPDATE_ERROR only as the peer's second update
-- (frame type 0, tried with the next keys), and for a packet ngtcp2
-- fails unopened, our outcome only taken, dropped, or that close. In
-- these scenarios the peer acknowledges under its current generation
-- and numbers in order, so no other KEY_UPDATE_ERROR can be right.
--
-- Three differences the plan listed cannot occur here: the integrity
-- boundary (both limits are the maximum), an update ngtcp2 starts (its
-- max_encryption is the maximum), and part 5's precedence (no long
-- headers).
knownConn :: Step -> Maybe String
knownConn s = case (stOurs s, stTheirs s) of
  ((Just g, Closes 0x0e (Just 0)), (_, NotTaken))
    | g == stCurrent s + 1 ->
        Just "we close with KEY_UPDATE_ERROR on the peer's second update; ngtcp2 never raises it, and drops the packet"
  ((Just g, o), (Nothing, NotTaken))
    | not (o `elem` [Taken, NotTaken, Closes 0x0e (Just 0)]) -> Nothing
    | g == stCurrent s + 1, maybe False (stPn s <) (stLargest s) ->
        Just "the other phase below the largest received: we try the next keys, ngtcp2 fails it unopened (conn_recv_pkt's forced failure)"
    | g == stCurrent s + 1 ->
        Just "a second update within a PTO of the last: ngtcp2 has not derived the next keys yet (conn_prepare_key_update)"
    | g == stCurrent s - 1 ->
        Just "the previous keys: ngtcp2 frees them a PTO after an update is confirmed, we three PTOs after it"
  ((Nothing, NotTaken), (Just g, Taken))
    | g == stCurrent s - 1 ->
        Just "the previous keys: we free them three PTOs after the first packet under the new ones; ngtcp2 keeps them until the update is confirmed (an ACK of its packets in the new phase) and a PTO more"
  _ -> Nothing
