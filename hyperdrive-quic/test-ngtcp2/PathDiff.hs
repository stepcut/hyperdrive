{-# LANGUAGE OverloadedStrings #-}
-- | Paths and resets, ours against ngtcp2 (docs/quic-design.md, step 5,
-- part 5e-ii): one client, heard from up to four addresses, whose
-- datagrams both servers get at the same times. After each step the two
-- must have decided alike, up to the first of the known differences
-- ('Row'), which must be exactly what its row says; and what each sent
-- must pass the judge ('PathJudge'), but for the breaches expected of
-- it.
module PathDiff
  ( Event(..)
  , What(..)
  , Row(..)
  , Step(..)
  , Result(..)
  , Wrong(..)
  , Place
  , Ending(..)
  , Sent(..)
  , Holds(..)
  , Held(..)
  , idIn
  , allRows
  , run
  , resetAfter
  , clientToken
  , writtenReset
  , trace
  , calm
  , wild
  , steered
  , shrinkSchedule
  ) where

import Control.Monad (forM, forM_, when)
import Data.Bits (shiftL, shiftR, xor, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.IORef
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Ord (Down(..))
import qualified Data.Set as Set
import Data.Word (Word16, Word64, Word8)
import Foreign.C.Types (CInt(..), CSize(..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, castPtr)
import qualified Hyperdrive.QUIC.Congestion as CC
import qualified Hyperdrive.QUIC.Endpoint as E
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (PacketType(..))
import qualified Hyperdrive.QUIC.PathValidation as PV
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters hiding (Server)
import PathJudge
import Peer (Hdqc, ackOf, c_free, t0ns)
import Test.QuickCheck hiding (Result)

------------------------------------------------------------------------
-- What a schedule is

-- | An address of the client's: its port, less 50000. The handshake was
-- at 0.
type Place = Int

data Event
  = Hear !Place !Word64 !Int ![What]   -- ^ a packet from an address, to an ID of the server's, in so many octets
  | Hold !Place !Word64 !Int ![What]   -- ^ the same, built and numbered now, and delivered at 'Late'
  | Late                               -- ^ the packet held longest
  | Queue !Int                         -- ^ the server's application sends so many octets
  | Silent !Place !Bool                -- ^ nothing sent there arrives, or it does again
  | Wait !Int                          -- ^ so many milliseconds, stopped at every timer
  deriving (Eq, Show, Read)

-- | What is in a packet. The first two make it a non-probing one.
data What
  = Say                      -- ^ PING
  | Acks                     -- ^ of all that arrived
  | Ask                      -- ^ a PATH_CHALLENGE, never the same twice
  | Answer !Place !Int       -- ^ the PATH_RESPONSE to a challenge that arrived at an address, the newest being 0: to each
                             --   server's own, so that they may be of two validations (P20, P21)
  | Answers !Place           -- ^ to all that arrived there and were not answered
  | Give !Word64             -- ^ the client's next ID, with a Retire Prior To
  | Again !Word64 !Word64    -- ^ an ID given before, with a Retire Prior To
  deriving (Eq, Show, Read)

-- | The known differences (docs/quic-design.md, part 5e-ii).
data Row = P1 | P2 | P3 | P4 | P5 | P6 | P7 | P8 | P9 | P10 | P11 | P12 | P13 | P14 | P15 | P16 | P17 | P18 | P19 | P20 | P21 | P22 | P23 | P24
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

------------------------------------------------------------------------
-- A server, either

-- | A datagram of the client's, one packet: from where, to which of the
-- server's IDs, its number, its octets, its frames.
data Datagram = Datagram { dgFrom :: !Place, dgTo :: !Word64, dgNumber :: !Word64, dgSize :: !Int, dgFrames :: ![Frame] }

-- | One of the server's: where to, the client's ID by its octets, its
-- number, its size, its frames.
data Sent = Sent { sTo :: !Place, sId :: !ByteString, sNumber :: !Word64, sSize :: !Int, sFrames :: ![Frame] }

data Server = Server
  { svRead    :: Word64 -> Datagram -> IO [Sent]  -- ^ what it sent before it had opened it
  , svExpiry  :: IO Word64                       -- ^ when it next has something to do
  , svExpire  :: Word64 -> IO ()                 -- ^ its timers, if any is due
  , svWrite   :: Word64 -> Int -> IO [Sent]      -- ^ all it sends, with so much more of the application's data
  , svHolds   :: Word64 -> IO Holds
  , svFree    :: IO ()
  , svReset   :: Place -> Word64 -> IO Bool      -- ^ whether a reset from there, with the token of an ID of the client's, would be one
  , svEnds    :: Word64 -> Place -> ByteString -> IO Bool -- ^ a datagram as it came: whether the connection drains, and what it sent
                                                 --   at that is nothing
  }

-- | What a server holds of the client's addresses.
data Holds = Holds
  { hIn       :: !Place                  -- ^ the path in use
  , hAll      :: !(M.Map Place Held)     -- ^ those held, that one among them
  , hBack     :: !(Maybe Place)          -- ^ the one to go back to if it fails
  , hList     :: ![Place]                -- ^ ngtcp2's list of addresses validated in the last ten minutes
  , hSpare    :: !Int                    -- ^ the client's IDs that no path uses
  , hWaits    :: !(Maybe Place)          -- ^ an address the client is at, and there is no ID for
  , hOwes     :: ![Place]                -- ^ where an answer waits (ours only)
  , hQueue    :: !Int                    -- ^ how many answers wait (ngtcp2's only)
  , hRoom     :: !Int                    -- ^ what its congestion window has left
  } deriving (Eq, Show)

data Held = Held
  { heId        :: !(Maybe Word64)       -- ^ the client's ID there
  , heValidated :: !Bool
  , heAsking    :: !Bool                 -- ^ a validation is running
  , heIgnored   :: !Bool                 -- ^ one whose answer changes nothing (ngtcp2's, of the address left)
  , heFails     :: !(Maybe Word64)       -- ^ when it gives that address up (ours only)
  , heGot       :: !Int
  , heGave      :: !Int
  } deriving (Eq, Show)

------------------------------------------------------------------------
-- The client's IDs

-- | By sequence number; the handshake's is 0 and has no token.
clientId, clientToken :: Word64 -> ByteString
clientId 0 = B.replicate 8 0x33
clientId n = B.pack [0x34, 0, 0, 0, 0, 0, 0, fromIntegral n]
-- what our shell makes, of the key that its test "a reset's octets" has
clientToken 1 = B.pack [0x62, 0xb9, 0xa6, 0xd6, 0x40, 0x6e, 0x53, 0x94, 0x5a, 0x43, 0x68, 0x2f, 0x1c, 0x02, 0xcc, 0xbd]
clientToken n = B.pack (0x35 : replicate 14 0 ++ [fromIntegral n])

numbered :: ByteString -> Maybe Word64
numbered i = listToMaybe [ n | n <- [0 .. 255], clientId n == i ]

------------------------------------------------------------------------
-- ngtcp2

foreign import ccall unsafe "hdqc_new_paths" c_new_paths :: Word64 -> IO (Ptr Hdqc)
foreign import ccall unsafe "hdqc_read_from" c_read_from :: Ptr Hdqc -> Word16 -> Ptr Word8 -> CSize -> Word64 -> IO CInt
foreign import ccall unsafe "hdqc_expire" c_expire :: Ptr Hdqc -> Word64 -> IO CInt
foreign import ccall unsafe "hdqc_expiry" c_expiry :: Ptr Hdqc -> IO Word64
foreign import ccall unsafe "hdqc_write_paths" c_write_paths :: Ptr Hdqc -> Word64 -> CSize -> Ptr Word8 -> CSize -> IO CInt
foreign import ccall unsafe "hdqc_paths" c_paths :: Ptr Hdqc -> Word64 -> Ptr Word64 -> IO CInt
foreign import ccall unsafe "hdqc_takes_token" c_takes_token :: Ptr Hdqc -> Word16 -> Ptr Word8 -> IO CInt
foreign import ccall unsafe "hdqc_reset" c_reset :: Ptr Word8 -> Ptr Word8 -> CSize -> Ptr Word8 -> CSize -> IO CInt

-- | A stateless reset by ngtcp2's writer: a token, and what goes before it.
writtenReset :: ByteString -> ByteString -> IO ByteString
writtenReset token random = withOctets token $ \t _ -> withOctets random $ \r n -> allocaBytes 100 $ \out -> do
  size <- c_reset t r (fromIntegral n) out 100
  when (size < 0) (fail ("ngtcp2, a reset: " ++ show size))
  B.packCStringLen (castPtr out, fromIntegral size)

portOf :: Place -> Word16
portOf p = 50000 + fromIntegral p

placeOf :: Word64 -> Maybe Place
placeOf 0 = Nothing
placeOf port = Just (fromIntegral port - 50000)

withOctets :: ByteString -> (Ptr Word8 -> Int -> IO a) -> IO a
withOctets b f = BU.unsafeUseAsCStringLen b (\(p, n) -> f (castPtr p) n)

theirs :: IO Server
theirs = do
  h <- c_new_paths t0ns
  -- its own IDs, by sequence number, as its NEW_CONNECTION_IDs gave them
  ids <- newIORef (M.singleton 0 (B.replicate 8 0x11))
  let fine what rv = when (rv < 0) (fail ("ngtcp2, " ++ what ++ ": " ++ show rv))
      rd now d = do
        known <- readIORef ids
        i <- maybe (fail ("no ID of ngtcp2's: " ++ show (dgTo d))) pure (M.lookup (dgTo d) known)
        let headed = B.concat [B.singleton 0x43, i, B.pack [ fromIntegral (dgNumber d `shiftR` s) | s <- [24, 16, 8, 0] ], encodeFrames (dgFrames d)]
        withOctets (headed <> B.replicate (dgSize d - B.length headed) 0) $ \p n ->
          c_read_from h (portOf (dgFrom d)) p (fromIntegral n) now >>= fine "read" >> pure []
      wr now more = allocaBytes 65536 $ \out -> do
        n <- c_write_paths h now (fromIntegral more) out 65536
        fine "write" n
        sents <- cut <$> B.packCStringLen (castPtr out, fromIntegral n)
        forM_ sents $ \s -> forM_ (sFrames s) $ \f -> case f of
          NewConnectionId sq _ i _ -> modifyIORef' ids (M.insert sq i)
          _ -> pure ()
        pure sents
      state now = allocaArray 44 $ \p -> c_paths h now p >>= \n -> peekArray (fromIntegral n) p
  pure Server
    { svRead = rd
    , svExpiry = c_expiry h
    , svExpire = \now -> c_expire h now >>= fine "a timer"
    , svWrite = wr
    , svHolds = fmap holds . state
    , svFree = c_free h
    , svReset = \from n -> withOctets (clientToken n) (\p _ -> (/= 0) <$> c_takes_token h (portOf from) p)
    , svEnds = \now from b -> do
        rv <- withOctets b (\p n -> c_read_from h (portOf from) p (fromIntegral n) now)
        when (rv /= draining) (fine "read" rv)
        sent <- allocaBytes 65536 $ \out -> c_write_paths h now 0 out 65536
        pure (rv == draining && sent `elem` [0, draining])
    }
  where
    draining = -224   -- NGTCP2_ERR_DRAINING
    cut b
      | B.null b = []
      | otherwise =
          let be = B.foldl' (\a w -> a `shiftL` 8 .|. fromIntegral w) (0 :: Word64)
              size = fromIntegral (be (B.take 2 (B.drop 2 b)))
              packet = B.take size (B.drop 8 b)
              after = 9 + fromIntegral (B.head packet `mod` 4) + 1
          in Sent (fromMaybe 0 (placeOf (be (B.take 2 b)))) (B.take 8 (B.drop 1 packet)) (be (B.take 4 (B.drop 4 b))) size
                  (framesOf (B.take (size - after - 16) (B.drop after packet)))
             : cut (B.drop (8 + size) b)
    holds ns =
      let five k = take 5 (drop k ns)
          held asking unheeded xs = case xs of
            [port, sq, ok, got, gave] | Just p <- placeOf port ->
              [(p, Held (Just sq) (ok /= 0) asking unheeded Nothing (fromIntegral got) (fromIntegral gave))]
            _ -> []
          ignored = ns !! 19 /= 0
          current = held False False (five 4)
          asked = held True ignored (five 9)
          back = held False False (five 14)
          bound = concat [ held False False (five (24 + 5 * i)) | i <- [0 .. 3] ]
          -- the path in use is also the one being validated: its counts are
          -- the former's
          merged = [ (p, x { heAsking = heAsking x || p `elem` map fst asked, heIgnored = ignored && p `elem` map fst asked }) | (p, x) <- current ]
      in Holds { hIn = maybe 0 fst (listToMaybe current), hAll = M.fromList (bound ++ back ++ asked ++ merged), hBack = listToMaybe (map fst back)
               , hList = [ p | Just p <- map placeOf (take 4 (drop 20 ns)) ], hSpare = fromIntegral (ns !! 2), hWaits = Nothing, hOwes = [], hQueue = fromIntegral (ns !! 3)
               , hRoom = fromIntegral (ns !! 1) }

framesOf :: ByteString -> [Frame]
framesOf b = either (error . ("a server's packet does not parse: " ++) . show) (filter notPadding) (decodeFrames OneRtt b)
  where notPadding f = case f of
          Padding _ -> False
          _ -> True

------------------------------------------------------------------------
-- Ours

data Ours = Ours { oConn :: !Conn, oOuts :: ![Output], oDrawn :: !Int, oIds :: !Word8, oDue :: !Word64, oTokens :: !(Set.Set (Address, ResetToken))
                 , oQueued :: !Int, oFree :: !Bool }   -- ^ octets not yet given to the core; whether it takes more

ourPath :: Place -> PathInfo
ourPath p = PathInfo (Address (IPv4 0xc6336401) 443) (Address (IPv4 0xc0000201) (portOf p))

ourPlace :: PathInfo -> Place
ourPlace info = let Address _ port = pathRemote info in fromIntegral port - 50000

ours :: IO Server
ours = do
  ref <- newIORef begun
  let feedAll now is = modifyIORef' ref (\o -> foldl' (one now) o is)
      deadline = oDue <$> readIORef ref
      expire now = do
        t <- deadline
        when (t <= now) (feedAll now [Timeout])
      taken = do
        o <- readIORef ref
        writeIORef ref o { oOuts = [] }
        pure (concatMap sentIn (reverse (oOuts o)))
  pure Server
    { svRead = \now d -> do
        feedAll now [DatagramArrived (ourPath (dgFrom d)) (dgSize d)]
        early <- taken
        feedAll now [opened d]
        pure early
    , svExpiry = deadline
    , svExpire = expire
    -- what a datagram's probes held waits for the Timeout that a shell gives
    -- after it
    , svWrite = \now more -> do
        expire now
        modifyIORef' ref (\o -> offered now o { oQueued = oQueued o + more })
        taken
    , svHolds = \_ -> holds . oConn <$> readIORef ref
    , svFree = pure ()
    , svReset = \from n -> Set.member (pathRemote (ourPath from), ResetToken (clientToken n)) . oTokens <$> readIORef ref
    , svEnds = \now from b -> do
        tokens <- oTokens <$> readIORef ref
        when (endpointFinds tokens (ourPath from) b) (feedAll now [PeerReset])
        sent <- taken
        ended <- (>= Draining) . connState . oConn <$> readIORef ref
        pure (ended && null sent)
    }
  where
    opened d = PacketOpened (ourPath (dgFrom d)) (Opening ApplicationSpace (dgNumber d) Current 0x40 (ConnectionId B.empty) (dgTo d)) (encodeFrames (dgFrames d))
    sentIn out = case out of
      Transmit info ds -> [ Sent (ourPlace info) (B.take 8 (B.drop 1 (outHeader p))) (outNumber p)
                                 (B.length (outHeader p) + B.length (outPayload p) + 16) (framesOf (outPayload p))
                          | OutDatagram ps <- ds, p <- ps, outKey p == KeyId 6 ]
      SealClose _ -> error "our server closed the connection"
      _ -> []
    one now o i =
      let n = entropyWanted (oConn o)
          (c, outs) = step (Time now) i (if n > 0 then addEntropy (entropy (oDrawn o) n) (oConn o) else oConn o)
      in foldl' (told now) o { oConn = c, oOuts = reverse outs ++ oOuts o, oDrawn = oDrawn o + n, oDue = last (maxBound : [ t | Deadline (Time t) <- outs ]) } outs
    offered now o
      | oQueued o > 0 && oFree o =
          offered now (one now o { oQueued = 0, oFree = False } (StreamSend (StreamId 3) [B.replicate (oQueued o) 7] False))
      | otherwise = o
    told now o out = case out of
      StreamWritable {} -> o { oFree = True }
      ToEndpoint (WantIds n) -> let k = oIds o in one now o { oIds = k + fromIntegral n }
        (LocalIds [ (ConnectionId (B.replicate 8 x), ResetToken (B.replicate 16 x)) | x <- take n [k ..] ])
      ToEndpoint (PeerToken info t True) -> o { oTokens = Set.insert (pathRemote info, t) (oTokens o) }
      ToEndpoint (PeerToken info t False) -> o { oTokens = Set.delete (pathRemote info, t) (oTokens o) }
      _ -> o
    begun = foldl' (one t0ns) (Ours start [] 0 0x81 maxBound Set.empty 0 True)
      [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
      , Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)]
      , PacketOpened (ourPath 0) (Opening HandshakeSpace 0 Current 0xe0 (ConnectionId (clientId 0)) 0) (encodeFrames [Ping])
      , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
            , TlsDone "hq-interop" (encodeTransportParameters defaultTransportParameters
                { tpInitialSourceConnectionId = Just (clientId 0), tpInitialMaxData = 1 `shiftL` 30
                , tpInitialMaxStreamDataUni = 1 `shiftL` 30, tpInitialMaxStreamsUni = 1, tpActiveConnectionIdLimit = 8 } []) ] ]
    start = fst (newConn settings (Time t0ns)
      (NewConn (ourPath 0) (ConnectionId (B.replicate 8 0x11), ResetToken (B.replicate 16 0x55)) (ConnectionId (B.replicate 8 0x22)) Nothing
               (ConnectionId (clientId 0)) False False B.empty) { ncValidated = True })
    settings = defaultConnSettings
      { csSkipPacketNumbers = False, csMaxDatagram = 1200, csPacing = False, csHandshakeTimeout = Nothing
      , csParameters = (csParameters defaultConnSettings) { tpMaxIdleTimeout = 0, tpActiveConnectionIdLimit = 8 } }
    holds c = case connPaths c of
      [] -> error "no path in use"
      vs@(v : _) -> Holds
        { hIn = ourPlace (viewInfo v)
        , hAll = M.fromList [ (ourPlace (viewInfo x), held x) | x <- reverse vs ]
        , hBack = listToMaybe [ ourPlace (viewInfo x) | x <- vs, viewHome x ], hList = [], hSpare = 0
        , hWaits = listToMaybe [ ourPlace (viewInfo x) | x <- vs, viewAwaited x ]
        , hOwes = [ ourPlace (viewInfo x) | x <- vs, viewOwes x ], hQueue = 0
        , hRoom = let r = connRecovery c in CC.ccWindow (R.congestion r) - R.inFlight (R.contextInUse r) (connSpaces c) }
    held x = let ConnectionId i = viewPeerId x
                 fails v = let t = PV.wakeAt v in if isNothing (PV.fire t v) then Just (let Time n = t in n) else Nothing
             in Held (if isJust (viewNumber x) then numbered i else Nothing) (viewValidated x) (isJust (viewValidation x)) False
                     (fails =<< viewValidation x) (viewReceived x) (viewSent x)

-- | Whether our endpoint, with one connection and its client's tokens as
-- the core told them, takes a datagram for that client's reset.
endpointFinds :: Set.Set (Address, ResetToken) -> PathInfo -> ByteString -> Bool
endpointFinds tokens path datagram = case reached of
  E.EAccepted h _ _ -> E.EResetDetected h `elem` snd (told (E.EDatagram path datagram)
    (foldl' (\e (a, ResetToken t) -> fst (told (E.EPeerToken h a (hash t) True) e)) accepted (Set.toList tokens)))
  o -> error ("our endpoint did not accept: " ++ show o)
  where
    (accepted, reached) = case told (E.EDatagram (ourPath 0) initial) (E.newEndpoint E.defaultEndpointSettings (Time t0ns)) of
      (e, [o]) -> (e, o)
      (_, os) -> error ("our endpoint did not accept: " ++ show os)
    initial = B.concat [B.pack [0xc0, 0, 0, 0, 1, 8], B.replicate 8 0x22, B.singleton 8, clientId 0, B.pack [0, 0x40, 100], B.replicate 1200 0x77]
    -- the shell's keyed hash, here any that differs from the token
    hash = E.TokenHash . B.map (`xor` 0xff)
    told input e = case E.endpointStep (Time t0ns) input e of
      (e', [E.EHashToken p b]) -> told (E.ETokenHashed p b (hash (B.takeEnd 16 b))) e'
      (e', [E.EPrepare a]) -> told (E.EPrepared a (E.Fresh (ConnectionId (B.replicate 8 0x11), ResetToken (B.replicate 16 0x55)) False (B.replicate 64 0))) e'
      done -> done

-- | Octets by their place in one long sequence, no eight of them twice.
entropy :: Int -> Int -> ByteString
entropy from n = B.pack [ byte (i `div` 8) (i `mod` 8) | i <- [from .. from + n - 1] ]
  where byte w k = fromIntegral (mix (fromIntegral w) `shiftR` (8 * k))
        mix w = let z = (w + 1) * 0x9e3779b97f4a7c15 :: Word64 in z `xor` (z `shiftR` 29)

------------------------------------------------------------------------
-- The client

-- | What the client has from one of the servers.
data Side = Side
  { sdServer  :: Server
  , sdHolds   :: !Holds
  , sdArrived :: !(Set.Set Word64)                      -- ^ the packets that arrived
  , sdAsked   :: !(M.Map Place [(ByteString, Bool)])    -- ^ the challenges that arrived at an address, newest first, and whether answered
  , sdFull    :: !(Set.Set ByteString)                  -- ^ those that came in 1200 octets
  , sdTook    :: !(Set.Set Word64)                      -- ^ the client's IDs that a path has ever had
  , sdLeft    :: !(Set.Set Word64)                      -- ^ and those said to be retired
  , sdRecords :: ![Record]                              -- ^ newest first
  }

-- | A packet as it was heard, the same by both.
data Heard = Heard { haFrom :: !Place, haTo :: !Word64, haNumber :: !Word64, haSize :: !Int, haMoves :: !Bool, haAsks :: !Bool, haAt :: !Word64 }
  deriving (Eq, Show)

data World = World
  { wNow     :: !Word64
  , wNext    :: !Word64                    -- ^ the next packet's number
  , wIds     :: !Word64                    -- ^ the client's IDs given so far, 0 among them
  , wPrior   :: !Word64                    -- ^ the highest Retire Prior To delivered
  , wGiven   :: !(Set.Set Word64)          -- ^ the IDs delivered
  , wDrawn   :: !Word64                    -- ^ the client's challenges so far
  , wHeld    :: ![(Datagram, Datagram)]    -- ^ the longest held first
  , wSilent  :: !(Set.Set Place)
  , wAt      :: !Place                     -- ^ where the client is
  , wAckAt   :: !(Maybe Word64)
  , wHeard   :: ![Heard]                   -- ^ newest first
  , wTheirs  :: !Side
  , wOurs    :: !Side
  , wSteps   :: ![Step]                    -- ^ newest first
  , wEnding  :: !(Maybe Ending)            -- ^ where the comparison ended
  , wApart   :: !(Maybe (Word64, Ending))  -- ^ a difference a timer made, and since when: the other's timer may be about
                                           --   to pass
  , wBetween :: !(Maybe Word64)            -- ^ when a packet of the client's last came between the two giving an address up
  , wTokens  :: [(String, Wrong, Word64, Place)] -- ^ what is wrong with the tokens held, newest first
  }

-- | One instant: what happened, and what each server did and held then.
data Step = Step { spAt :: !Word64, spWhat :: !String, spTheirs :: !([Sent], Holds), spOurs :: !([Sent], Holds), spEnding :: !(Maybe Ending) }

data Result = Result
  { rsSteps   :: [Step]
  , rsEnding  :: Maybe Ending                -- ^ Nothing if they agreed to the end
  , rsTokens  :: [(String, Wrong, Word64, Place)] -- ^ tokens taken for a reset that should not be, or not taken: whose, the ID, from where
  , rsTheirs  :: [Record]
  , rsOurs    :: [Record]
  }

-- | What ended a comparison before its schedule did.
data Ending
  = Differs !String      -- ^ a difference not known
  | Known !Row           -- ^ one that is
  | WindowFull           -- ^ a congestion window was full: ngtcp2 then neither challenges nor answers, and ours does not answer
  | Between              -- ^ one gave an address up, a packet of the client's came from there, then the other gave it up:
                         --   each does as it should by its own clock, and the client is not where one of them has it
  deriving (Eq, Show)

allRows :: Set.Set Row
allRows = Set.fromList [minBound ..]

wait :: Word64
wait = 1024 * ms

ms :: Word64
ms = 1000000

-- | A schedule run on both, with these rows known.
run :: Set.Set Row -> [Event] -> IO Result
run rows events = fst <$> ran rows events (\_ _ -> pure ())

-- | A schedule, then a datagram to both as it is: whether ngtcp2 drains
-- with no word more, and whether ours does.
resetAfter :: [Event] -> Place -> ByteString -> IO (Bool, Bool)
resetAfter events from datagram = snd <$> ran allRows events (\w sv -> svEnds sv (wNow w) from datagram)

ran :: Set.Set Row -> [Event] -> (World -> Server -> IO a) -> IO (Result, (a, a))
ran rows events after = do
  t <- theirs
  o <- ours
  hT <- svHolds t t0ns
  hO <- svHolds o t0ns
  let side sv h = Side sv h Set.empty M.empty Set.empty (Set.singleton 0) Set.empty []
  ref <- newIORef World
    { wNow = t0ns, wNext = 0, wIds = 1, wPrior = 0, wGiven = Set.singleton 0, wDrawn = 0, wHeld = [], wSilent = Set.empty, wAt = 0, wAckAt = Nothing
    , wHeard = [], wTheirs = side t hT, wOurs = side o hO, wSteps = [], wEnding = Nothing, wApart = Nothing, wBetween = Nothing, wTokens = [] }
  stepped rows ref "the first write" Nothing 0
  settle rows ref
  forM_ events $ \e -> event rows ref e >> settle rows ref
  w <- readIORef ref
  a <- after w t
  b <- after w o
  svFree t
  svFree o
  pure (Result (reverse (wSteps w)) (wEnding w) (reverse (wTokens w)) (reverse (sdRecords (wTheirs w))) (reverse (sdRecords (wOurs w))), (a, b))

event :: Set.Set Row -> IORef World -> Event -> IO ()
event rows ref e = case e of
  Hear from to size whats -> built ref from to size whats >>= deliver rows ref (show e)
  Hold from to size whats -> built ref from to size whats >>= \d -> modifyIORef' ref (\w -> w { wHeld = wHeld w ++ [d] })
  Late -> do
    w <- readIORef ref
    case wHeld w of
      [] -> pure ()
      d : more -> writeIORef ref w { wHeld = more } >> deliver rows ref (show e) d
  -- as much of it as ngtcp2's window takes with a challenge or two
  Queue n -> readIORef ref >>= \w -> stepped rows ref (show e) Nothing (max 0 (min n (hRoom (sdHolds (wTheirs w)) - 3600)))
  Silent p yes -> modifyIORef' ref (\w -> w { wSilent = (if yes then Set.insert else Set.delete) p (wSilent w) })
  Wait n -> readIORef ref >>= \w -> through rows ref (wNow w + fromIntegral n * ms)

-- | A packet made for both, numbered now: alike but for what answers or
-- acknowledges their own.
built :: IORef World -> Place -> Word64 -> Int -> [What] -> IO (Datagram, Datagram)
built ref from to size whats = do
  parts <- forM whats part
  n <- wNext <$> readIORef ref
  modifyIORef' ref (\w -> w { wNext = n + 1 })
  let framesT = concatMap fst parts
      framesO = concatMap snd parts
      room fs = 13 + 16 + B.length (encodeFrames fs)
      whole = maximum [size, room framesT, room framesO, 30]
      full fs = if whole > room fs then fs ++ [Padding (whole - room fs)] else fs
  pure (Datagram from to n whole (full framesT), Datagram from to n whole (full framesO))
  where
    both x = (x, x)
    part what = do
      w <- readIORef ref
      case what of
        Say -> pure (both [Ping])
        Acks -> pure (acks (wTheirs w), acks (wOurs w))
        Ask -> do
          writeIORef ref w { wDrawn = wDrawn w + 1 }
          pure (both [PathChallenge (B.pack [0x44, 0, 0, 0, 0, 0, fromIntegral (wDrawn w `shiftR` 8), fromIntegral (wDrawn w)])])
        -- one that both have asked, and in 1200 octets or fewer alike (what
        -- an answer proves differs), or neither is answered
        Answer p k | [Just inT, Just inO] <- [ (`Set.member` sdFull sd) . fst <$> listToMaybe (drop k (M.findWithDefault [] p (sdAsked sd))) | sd <- [wTheirs w, wOurs w] ], inT == inO ->
                       answering (take 1 . drop k . map fst . M.findWithDefault [] p . sdAsked)
                   | otherwise -> pure (both [])
        Answers p -> answering (\sd -> [ x | (x, False) <- M.findWithDefault [] p (sdAsked sd) ])
        Give prior
          -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
          -- # An endpoint MUST NOT provide more connection IDs than the peer's
          -- # limit.
          | all (roomFor w (max (wPrior w) prior')) [wTheirs w, wOurs w] -> do
              writeIORef ref w { wIds = wIds w + 1 }
              pure (both [new (wIds w) prior'])
          | otherwise -> pure (both [])
          where prior' = min prior (wIds w)
        Again n prior
          | n > 0 && n < wIds w -> pure (both [new n (min prior n)])
          | otherwise -> pure (both [])
    new n prior = NewConnectionId n prior (clientId n) (clientToken n)
    -- ngtcp2 counts one that it retired and goes on using
    roomFor w prior sd = length [ n | n <- [0 .. wIds w - 1], n >= prior, not (Set.member n (sdLeft sd)) || Just n `elem` map heId (M.elems (hAll (sdHolds sd))) ] < 8
    acks sd = case ackOf [ (n, 0) | n <- Set.toDescList (sdArrived sd) ] of
      [Ack hi delay ranges ecn] -> [Ack hi delay (take 8 ranges) ecn]
      _ -> [Ping]
    answering which = do
      w <- readIORef ref
      let a = take 4 (which (wTheirs w))
          b = take 4 (which (wOurs w))
          given xs sd = sd { sdAsked = M.map (map (\(x, y) -> (x, y || x `elem` xs))) (sdAsked sd) }
          frames xs = map PathResponse xs ++ [ Padding (9 * (max (length a) (length b) - length xs)) | length xs < max (length a) (length b) ]
      writeIORef ref w { wTheirs = given a (wTheirs w), wOurs = given b (wOurs w) }
      pure (frames a, frames b)

deliver :: Set.Set Row -> IORef World -> String -> (Datagram, Datagram) -> IO ()
deliver rows ref what ds = stepped rows ref what (Just ds) 0

-- | What both servers' ack-eliciting packets are owed: an ACK from where
-- the client is, 1 ms after they came.
settle :: Set.Set Row -> IORef World -> IO ()
settle rows ref = go (8 :: Int)
  where go n = do
          w <- readIORef ref
          when (n > 0) $ forM_ (wAckAt w) $ \t -> through rows ref t >> go (n - 1)

-- | The clock to a time, stopped at each timer of either server's and of
-- the client's ACKs.
through :: Set.Set Row -> IORef World -> Word64 -> IO ()
through rows ref target = go (20000 :: Int)
  where
    go n = do
      w <- readIORef ref
      when (n == 0) (fail "the clock does not move on")
      tT <- svExpiry (sdServer (wTheirs w))
      tO <- svExpiry (sdServer (wOurs w))
      let next = max (wNow w + 1000) (minimum [tT, tO, fromMaybe maxBound (wAckAt w)])
      if next > target then writeIORef ref w { wNow = max (wNow w) target } else do
        writeIORef ref w { wNow = next }
        if maybe False (<= next) (wAckAt w)
          then do
            writeIORef ref w { wNow = next, wAckAt = Nothing }
            built ref (wAt w) (latestTo w) 120 [Acks] >>= deliver rows ref "the client's ACK"
          else stepped rows ref "a timer" Nothing 0
        go (n - 1)
    -- the ID of ours that the client last used from where it is
    latestTo w = maybe 0 haTo (listToMaybe (sortOn (Down . haNumber) [ h | h <- wHeard w, haFrom h == wAt w ]))

-- | One instant on both servers: the timers due, a datagram, all they
-- send; then the comparison.
stepped :: Set.Set Row -> IORef World -> String -> Maybe (Datagram, Datagram) -> Int -> IO ()
stepped rows ref what arrival more = do
  -- a timer due by now comes before the datagram: what it sends was sent
  -- knowing nothing of it
  when (isJust arrival) $ do
    before <- readIORef ref
    due <- mapM (svExpiry . sdServer) [wTheirs before, wOurs before]
    when (any (<= wNow before) due) $ stepped rows ref "a timer" Nothing 0
  w <- readIORef ref
  let now = wNow w
      one sd d = do
        let sv = sdServer sd
        svExpire sv now
        early <- maybe (pure []) (svRead sv now) d
        after <- svWrite sv now more
        h <- svHolds sv now
        let sents = early ++ after
            went s = Went now (sTo s) (numbered (sId s)) (sNumber s) (sSize s) (sFrames s)
            -- its octets counted from the start, its frames once it was open
            heardIn x | null early = [cameAs x (dgSize x) (dgFrames x)]
                      | otherwise = cameAs x (dgSize x) [] : map went early ++ [cameAs x 0 (dgFrames x)]
            cameAs x = Came now (dgFrom x) (Just (dgTo x)) (dgNumber x)
            alive = [ s | s <- sents, not (Set.member (sTo s) (wSilent w)) ]
            asked m s = foldl' (\m' f -> case f of { PathChallenge x -> M.insertWith (++) (sTo s) [(x, False)] m'; _ -> m' }) m (sFrames s)
        pure (sents, any (any eliciting . sFrames) alive, sd
          { sdHolds = h
          , sdArrived = Set.union (sdArrived sd) (Set.fromList (map sNumber alive))
          , sdAsked = foldl' asked (sdAsked sd) alive
          , sdFull = Set.union (sdFull sd) (Set.fromList [ x | s <- alive, sSize s >= 1200, PathChallenge x <- sFrames s ])
          , sdTook = Set.union (sdTook sd) (Set.fromList [ n | x <- M.elems (hAll h), Just n <- [heId x] ])
          , sdLeft = Set.union (sdLeft sd) (Set.fromList [ n | s <- alive, RetireConnectionId n <- sFrames s ])
          , sdRecords = reverse (maybe [] heardIn d ++ map went after) ++ sdRecords sd })
  (sT, ackT, tt) <- one (wTheirs w) (fst <$> arrival)
  (sO, ackO, oo) <- one (wOurs w) (snd <$> arrival)
  let heard = [ Heard (dgFrom d) (dgTo d) (dgNumber d) (dgSize d) (not (probing (dgFrames d))) (or [ True | PathChallenge _ <- dgFrames d ]) now
              | Just (d, _) <- [arrival] ]
      topOf = maximum (0 : [ haNumber h + 1 | h <- wHeard w, haMoves h ])
      w' = w { wTheirs = tt, wOurs = oo, wHeard = heard ++ wHeard w
             , wAt = case heard of { [h] | haMoves h, haNumber h >= topOf -> haFrom h; _ -> wAt w }
             , wPrior = maximum (wPrior w : [ prior | Just (d, _) <- [arrival], NewConnectionId _ prior _ _ <- dgFrames d ])
             , wGiven = Set.union (wGiven w) (Set.fromList [ n | Just (d, _) <- [arrival], NewConnectionId n _ _ _ <- dgFrames d ])
             , wAckAt = if ackT || ackO then Just (maybe (now + ms) (min (now + ms)) (wAckAt w)) else wAckAt w }
  tokens <- concat <$> forM [("ngtcp2", tt), ("ours", oo)] (\(who, sd) -> map (\(x, n, p) -> (who, x, n, p)) <$> resets (wIds w) sd)
  let found = compared rows w (listToMaybe heard) arrival (sT, sdHolds tt) (sO, sdHolds oo)
      place h = (hIn h, maybe False heValidated (M.lookup (hIn h) (hAll h)))
      -- the other's timer, now
      gaveUp = or [ place (sdHolds a) /= place (sdHolds b) | (b, a) <- [(wTheirs w, tt), (wOurs w, oo)] ]
      alike = place (sdHolds tt) == place (sdHolds oo)
      between = if isJust (wApart w) && isJust arrival then Just now else wBetween w
      (judged, apart) = case (found, wApart w) of
        _ | any ((< 1200) . hRoom . sdHolds) [tt, oo] -> (Just WindowFull, Nothing)
        (Just (Known r), _) -> (Just (Known r), Nothing)
        (_, Just (from, e)) | alike -> (Nothing, Nothing)
                             | now > from + 20 * ms -> (Just e, Nothing)
                             | otherwise -> (Nothing, Just (from, e))
        (Just e, Nothing) | what == "a timer", not alike -> (Nothing, Just (now, e))
        _ -> (found, Nothing)
      ending = case judged of
        Just (Differs _) | what == "a timer", gaveUp, maybe False (\t -> now <= t + 100 * ms) between -> Just Between
        _ -> judged
      first = if isNothing (wEnding w) then ending else Nothing
  writeIORef ref w' { wTokens = reverse tokens ++ wTokens w, wEnding = maybe first Just (wEnding w), wApart = apart, wBetween = between
                    , wSteps = Step now what (sT, sdHolds tt) (sO, sdHolds oo) first : wSteps w }

eliciting :: Frame -> Bool
eliciting f = case f of
  Ack {} -> False
  ConnectionClose {} -> False
  Padding _ -> False
  _ -> True

data Wrong = NotTaken | TakenUnused | TakenRetired
  deriving (Eq, Show)

-- | What is wrong with the tokens a server would take for a reset now.
-- The one of the ID it uses, from where it uses it, must be among them
-- (the handshake's has none); and:
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # An endpoint MUST NOT check for any stateless reset tokens associated
-- # with connection IDs it has not used or for connection IDs that have
-- # been retired.
resets :: Word64 -> Side -> IO [(Wrong, Word64, Place)]
resets given sd = concat <$> forM [ (p, n) | p <- [0 .. 3], n <- [1 .. given] ] (\(p, n) -> do
  taken <- svReset (sdServer sd) p n
  pure ([ (NotTaken, n, p) | not taken, hIn h == p, idIn h == Just n ]
     ++ [ (TakenUnused, n, p) | taken, not (Set.member (p, n) used), (heId =<< M.lookup p (hAll h)) /= Just n ]
     ++ [ (TakenRetired, n, p) | taken, Set.member n retired ]))
  where
    h = sdHolds sd
    used = Set.fromList [ (rePort r, n) | r@Went { reId = Just n } <- sdRecords sd ]
    -- by the server, or by the client's word before the server's
    retired = Set.fromList ([ n | Went { reFrames = fs } <- sdRecords sd, RetireConnectionId n <- fs ]
      ++ [ n | Came { reFrames = fs } <- sdRecords sd, NewConnectionId _ prior _ _ <- fs, n <- [0 .. given], n < prior ])

------------------------------------------------------------------------
-- The comparison

-- | What is compared of a server after a step.
data View = View
  { vIn        :: !Place
  , vValidated :: !Bool
  , vKept      :: !(Maybe Bool)            -- ^ of a move: whether the client's ID stayed the same
  , vAsked     :: !(Maybe (Maybe Bool))    -- ^ of a move to an address new to both: whether asked at once, and in 1200 octets
  , vAnswers   :: !(Set.Set (Place, ByteString))
  } deriving (Eq, Show)

-- | Nothing if the two agree, or what ends the comparison.
compared :: Set.Set Row -> World -> Maybe Heard -> Maybe (Datagram, Datagram) -> ([Sent], Holds) -> ([Sent], Holds) -> Maybe Ending
compared rows w heard arrival (sT, aT) (sO, aO) =
  case [ (r, wrong) | (r, wrong) <- met w heard arrival (sT, aT) (sO, aO), Set.member r rows ] of
    (r, []) : _ -> Just (Known r)
    (r, wrong) : _ -> Just (Differs (show r ++ ", but " ++ unwords wrong))
    [] | vT /= vO -> Just (Differs (unwords (apart vT vO)))
       | [x] <- streamed sT, [y] <- streamed sO, x /= y -> Just (Differs ("data: ngtcp2 to " ++ show x ++ ", ours to " ++ show y))
       | otherwise -> Nothing
  where
    bT = sdHolds (wTheirs w)
    bO = sdHolds (wOurs w)
    vT = view bT aT sT
    vO = view bO aO sO
    view before after sents = View
      { vIn = hIn after
      , vValidated = maybe False heValidated (M.lookup (hIn after) (hAll after))
      , vKept = if hIn before == hIn after || lost || isNothing heard then Nothing else Just (idIn before == idIn after)
      , vAsked = case heard of
          Just h | hIn before /= hIn after, hIn after == haFrom h, haFrom h `notElem` known ->
            Just (listToMaybe [ sSize s >= 1200 | s <- sents, sTo s == haFrom h, PathChallenge _ <- sFrames s ])
          _ -> Nothing
      , vAnswers = Set.fromList [ (sTo s, x) | s <- sents, PathResponse x <- sFrames s ] }
    apart x y =
      [ name ++ ": " ++ a ++ ", ours " ++ b
      | (name, f) <- [("in use", show . vIn), ("validated", show . vValidated), ("ID kept", show . vKept), ("asked", show . vAsked), ("answers", show . map (fmap (B.drop 6)) . Set.toList . vAnswers)]
      , let { a = f x; b = f y }, a /= b ]
    known = 0 : map haFrom (wHeard w)
    -- ours goes to an address whose ID was retired and waits for another
    lost = any (isNothing . heId) (M.lookup (hIn aO) (hAll bO)) || any (retiredBy arrival) [ i | h <- [bT, bO], Just i <- [idIn h, heId =<< M.lookup (hIn aO) (hAll h)] ]
    streamed sents = nub [ sTo s | s <- sents, Stream {} <- sFrames s ]

idIn :: Holds -> Maybe Word64
idIn h = heId =<< M.lookup (hIn h) (hAll h)

-- | Whether an ID of the client's is retired by what arrives.
retiredBy :: Maybe (Datagram, Datagram) -> Word64 -> Bool
retiredBy arrival n = case arrival of
  Just (d, _) -> or [ n < prior | NewConnectionId _ prior _ _ <- dgFrames d ]
  Nothing -> False

-- | The rows whose event this is, by what was so before it, each with
-- what is not as the row says.
met :: World -> Maybe Heard -> Maybe (Datagram, Datagram) -> ([Sent], Holds) -> ([Sent], Holds) -> [(Row, [String])]
met w heard arrival (sT, aT) (sO, aO) = case (heard, arrival) of
  (Just h, Just (dT, dO)) -> packet h dT dO
  _ -> timer
  where
    now = wNow w
    bT = sdHolds (wTheirs w)
    bO = sdHolds (wOurs w)
    say what ok = [ what | not ok ]
    at h p = M.lookup p (hAll h)
    validIn h = maybe False heValidated (at h (hIn h))
    askedTo p sents = or [ True | s <- sents, sTo s == p, PathChallenge _ <- sFrames s ]
    stays = say "ngtcp2 moved" (hIn aT == hIn bT)
    follows p = say "ours did not follow" (hIn aO == p || hWaits aO == Just p)

    packet h dT dO = concat
      [ [ (P9, p9) | Just newest <- [listToMaybe (reverse asksHere)], p `elem` hOwes bO || length asksHere > 1
          , let ys = [ x | s <- sO, PathResponse x <- sFrames s, sTo s == p ]
                -- the datagram's octets may let one owed go before it is opened
                p9 = say "ours answered another" (newest `elem` ys || p `elem` hOwes aO && (null ys || p `elem` hOwes bO)) ]
      -- it asked that one again as if the client were there, the first answer
      -- being to few octets; the same packet may move the client on, and
      -- ngtcp2, which goes there first, may have no ID to follow it with
      , [ (P24, if moves then follows p else say "ours moved" (hIn aO == hIn bO || hWaits bO == Just (hIn aO)))
        | not moves || hIn aT /= p, hIn aT /= hIn bT, Just x <- [at bT (hIn aT)], heValidated x, heAsking x
        , or [ True | PathResponse y <- dgFrames dT, y `elem` map fst (M.findWithDefault [] (hIn aT) (sdAsked (wTheirs w))) ] ]
      , [ (P1, stays ++ follows p) | moves, pn > highest, p /= hIn bT, maybe False heAsking (at bT p) && hIn aT /= p || hBack bT == Just p && hIn aT /= p && maybe False heAsking (at aT p) ]
      , [ (P2, stays ++ follows p) | moves, pn < highest ]
      , [ (P17, stays)
        | moves, p /= hIn bT, maybe True (any gone . heId) (at bT p), not usedBefore, spare <= 0, hIn aO == p, hIn aT /= p || isNothing (at bT p) ]
      , [ (P16, [])
        | moves, p /= hIn bT, hIn aT == p, not (keeps bT aT), hWaits aO == Just p, null (unusedBy (wOurs w) 0 dO), Just n <- [idIn aT], n `elem` unusedBy (wTheirs w) 0 dT ]
      , [ (P7, say "ngtcp2 took another ID" (hIn aT == p && (keeps bT aT || sharedIn aT p || idIn aT == (heId =<< at bT p))))
        | moves, hWaits aO == Just p, p /= hIn bT, hIn aT == p ]
      , [ (P6, say "ngtcp2 validated it" (hIn aT == p && not (validIn aT)))
        | moves, maybe False heValidated (at bO p), validIn aO, hIn aO == p, p `notElem` hList bT, p /= hIn bT, not (maybe False heValidated (at bT p)) ]
      , [ (P14, say "ngtcp2 not there, validated" (hIn aT == p && validIn aT) ++ say "ours validated" (hIn aO == p && not (validIn aO) && (askedTo p sO || answeredAt p sO)))
        | moves, Just x <- [at bO p], not (heValidated x), hBack bO == Just p, hWaits aO /= Just p, maybe (p `elem` hList bT) heValidated (at bT p) ]
      -- it goes back by the ID it held there, and asks nothing, where ours
      -- has forgotten the address, though it may have sent something since;
      -- that ID retired by the packet itself, and no other to be had, it stays;
      -- one that was never validated there it asks, as ours does
      , [ (P14, say "ngtcp2 not there by the ID it had" (hIn aT == p && (idIn aT == (heId =<< at bT p) || any gone (heId =<< at bT p)) || hIn aT /= p && any gone (heId =<< at bT p) && spare <= 0) ++ say "ngtcp2 asked" (not (askedTo p sT)) ++ follows p)
        | moves, hBack bT == Just p, not (maybe False heAsking (at bT p)), maybe False heValidated (at bT p) || not (askedTo p sT), maybe True (\x -> not (heValidated x || heAsking x)) (at bO p) ]
      , [ (P10, say "ngtcp2 not validated, unasked" (validIn aT && not (askedTo p sT)) ++ follows p ++ say "ours validated" (hIn aO /= p || not (validIn aO)))
        | moves, not (maybe False heValidated (at bO p) && maybe False heValidated (at aO p)), p `elem` hList bT, p /= hIn bT, hIn aT == p ]
      , [ (P13, say "ngtcp2 took another ID" (keeps bT aT) ++ follows p ++ say "ours not its own" (idIn aO == (heId =<< at bO p) || any gone (heId =<< at bO p)))
        | moves, isNothing (at bT p), Just x <- [at bO p], isJust (heId x), heId x /= idIn bO, usedBefore || spare == 0 ]
      , [ (P7, say "ngtcp2 took another ID" (hIn aT == p && (keeps bT aT || idIn aT `elem` map heId (M.elems (hAll bT)))) ++ follows p)
        | moves, isNothing (at bT p), usedBefore, isNothing (heId =<< at bO p)
        , hIn aO /= p || idIn aO /= idIn bO ]
      -- the octets are not enough for an answer and a challenge in 1200 each
      , [ (P15, say "ngtcp2 asked first" (askedTo p sT))
        | moves, hIn aO == p, or [ sSize s >= 1200 | s <- sO, sTo s == p, PathResponse _ <- sFrames s ], leftO < 1200, p `notElem` hList bT
        , firstTo p sO /= firstTo p sT || not (answeredAt p sT) ]
      , [ (P11, say "ngtcp2 asked in 1200" (firstTo p sT == Just False) ++ say "ours in fewer" (firstTo p sO == Just True))
        | moves, hIn aO == p, p `notElem` hList bT, not (maybe False heAsking (at bO p)), 3 * countedT < 1200, leftO >= 1200 ]
      , [ (P11, say "ngtcp2 answered" (left >= 36 || not (answeredAt p sT)))
        | moves, answeredAt p sO, not (null asksHere), countedO > countedT, Just x <- [at aT p], not (heValidated x)
        , let left = 3 * heGot x - heGave x + sum [ sSize s | s <- sT, sTo s == p, PathResponse _ <- sFrames s ], left < 45 ]
      -- ngtcp2 may yet have one that ours used before
      , [ (P8, say "ours sent something" (all ((/= hIn aO) . sTo) sO || isNothing (idIn aO) && not (or [ probing [f] | s <- sO, sTo s == hIn aO, f <- sFrames s ]) || or [ True | Just i <- [idIn aO], x <- M.elems (hAll bO), heId x == Just i ]))
        | Just prior <- [priorOf dO], Just n <- [idIn bO], n < prior, null (unusedBy (wOurs w) prior dO), any gone (idIn bT), spare < 0, hIn aT == hIn bT ]
      , [ (P8, say "ours elsewhere" (hIn aO == hIn bO || hWaits bO == Just (hIn aO) || moves && follows p == []))
        | any gone (idIn bT), idIn aT == idIn bT, hIn aT == hIn bT, idIn aO /= idIn bO || hIn aO /= hIn bO ]
      -- it replaces the one it went on with, or one it had here, as it moves
      , [ (P8, follows p)
        | moves || hIn aO == p, hIn aT == p, p /= hIn bT, or [ i < wPrior w && idIn aT /= Just i | Just i <- [idIn bT, heId =<< at bT p] ] ]
      -- nor does it look at the validation's IDs, having none for the one in
      -- use, which comes first
      , [ (P8, say "ngtcp2 replaced it" (idIn aT == idIn bT && maybe False heAsking (at aT (hIn aT))))
        | hIn aT /= p || not moves, keepsRetired ]
      , [ (P12, say "ngtcp2 goes on" (not (maybe False heAsking (at aT (hIn aT))) && validIn aT == validIn bT) ++ say "ours stopped" (maybe False heAsking (at aO (hIn aO)) || validIn aO))
        | hIn aT /= p || not moves, Just prior <- [priorOf dT], Just back <- [hBack bT], Just n <- [heId =<< at bT back], n < prior, idIn bT /= Just n
        , let needs = length (nub [ i | q <- [hIn bT, back], Just i <- [heId =<< at bT q], i < prior ])
        , length (unusedBy (wTheirs w) prior dT) < needs ]
      , [ (P3, stays) | Just x <- [hWaits bO], hIn aO == x, not moves, x /= hIn bT ]
      , [ (P6, say "ngtcp2 validated it" (maybe True (not . heValidated) (at aT q)))
        | PathResponse x <- dgFrames dO, (q, xs) <- M.toList (sdAsked (wOurs w)), x `elem` map fst xs
        , Just o <- [at bO q], heAsking o, not (heValidated o), maybe False heValidated (at aO q), not (maybe False heAsking (at bT q)), not (maybe False heValidated (at bT q)) ]
      , [ (P16, say "ngtcp2 answered" (not (answeredAt p sT)) ++ say "ours did not" (answeredAt p sO))
        | not (null asksHere), not moves, isJust (heId =<< at aO p), answeredAt p sO, spare <= 0, isNothing (at bT p) ]
      , [ (P16, say "ours has an ID there" (isNothing (heId =<< at aO p)))
        | not (null asksHere), not moves, answeredAt p sT, p `elem` hOwes aO, isNothing (heId =<< at aO p) ]
      , waited asksHere
      -- the two addresses came to share it as the client probed
      , [ (P18, say "ngtcp2 not there" (hIn aT == p) ++ say "ours took another" (hIn aO == p && keeps bO aO))
        | moves, p /= hIn bT, isJust (idIn bO), maybe (hIn aO == p && keeps bO aO) ((== idIn bO) . heId) (at bO p), Just x <- [at bT p], heId x /= idIn bT, idIn aT /= idIn bT ]
      , [ (P13, [])
        | moves, p /= hIn bT, hIn aT == p, hIn aO == p, isJust (at bT p), keeps bT aT, Just y <- [heId =<< at bO p], Just y /= idIn bO ]
      , [ (P20, [])
        | hIn aT /= hIn bT || not (validIn aT), PathResponse x <- dgFrames dO, (q, xs) <- M.toList (sdAsked (wOurs w)), x `elem` map fst xs, q == hIn bT, Just o <- [at bO q], heAsking o, not (heValidated o)
        , or [ True | PathResponse y <- dgFrames dT, Went { rePort = q', reAt = t, reFrames = fs } <- sdRecords (wTheirs w), q' == q, PathChallenge y `elem` fs, t < sinceT q ] ]
      , [ (P21, [])
        | null (answersIn dT) /= null (answersIn dO), hIn aT == hIn aO, validIn aT /= validIn aO, validIn aT == null (answersIn dO) ]
      , [ (P21, [])
        | hIn aT == hIn aO, validIn aT, not (validIn aO), not (null (answersIn dT))
        , or [ True | PathResponse x <- dgFrames dO, Went { rePort = q, reAt = t, reFrames = fs } <- sdRecords (wOurs w), q == hIn bO, PathChallenge x `elem` fs, t < sinceIn spOurs q ] ]
      , [ (P18, say "ngtcp2 not there by another ID" (hIn aT == p && idIn aT /= idIn bT) ++ say "ours not there by its own" (hIn aO == p && (idIn aO == (heId =<< at bO p) || any gone (heId =<< at bO p))))
        | moves, p /= hIn bT, isNothing (at bT p) || doneWith, not usedBefore, spare > 0, isJust (idIn bO), (heId =<< at bO p) == idIn bO ]
      , [ (P9, say "ours holds it" (p `notElem` hOwes bO || answeredAt p sO))
        | s <- sT, sTo s == p, PathResponse x <- sFrames s, x `notElem` asksHere, x `notElem` concat [ [ y | PathResponse y <- sFrames o ] | o <- sO ] ]
      , [ (P11, [])
        | answeredAt p sT, not (answeredAt p sO), not (null asksHere), Just x <- [at aO p], not (heValidated x), 3 * heGot x - heGave x < 36 ]
      -- its own challenges took what the limit left
      , [ (P11, [])
        | answeredAt p sO, not (answeredAt p sT), not (null asksHere), Just x <- [at aT p], not (heValidated x), 3 * heGot x - heGave x < 45 ]
      ]
      where
        p = haFrom h
        asksHere = [ x | PathChallenge x <- dgFrames dO ]
        answeredAt q sents = or [ True | s <- sents, sTo s == q, PathResponse _ <- sFrames s ]
        sharedIn x q = isJust (heId =<< at x q) && or [ True | (o, y) <- M.toList (hAll x), o /= q, heId y == (heId =<< at x q) ]
        -- by this or before: one ngtcp2 went on with, having no other (P8)
        keepsRetired = or [ hIn aT == hIn bT && maybe False heAsking (at bT (hIn bT)) && n < max prior (wPrior w) && null (unusedBy (wTheirs w) prior dT) | Just prior <- [priorOf dT], Just n <- [idIn bT] ]
        gone n = retiredBy arrival n || n < wPrior w
        keeps b a = idIn a == idIn b || any gone (idIn b)
        -- ngtcp2's IDs for a new path, once the packet's own are counted and
        -- the retired one in use has been replaced
        spare = min (length (unusedBy (wTheirs w) (fromMaybe 0 (priorOf dT)) dT)) (hSpare bT + length [ () | NewConnectionId n _ _ _ <- dgFrames dT, not (Set.member n (wGiven w)) ]) - length (filter gone (nub [ i | Just i <- idIn bT : (heId =<< at bT =<< hBack bT) : [ heId x | x <- M.elems (hAll bT), heAsking x ] ]))
        -- ngtcp2's validation of the address left, answered by the packet that
        -- returns there, is gone before the return
        doneWith = hBack bT /= Just p && or [ True | PathResponse x <- dgFrames dT, x `elem` map fst (M.findWithDefault [] p (sdAsked (wTheirs w))) ]
        pn = haNumber h
        before = wHeard w
        highest = maximum (0 : map haNumber before)
        top = maximum (0 : [ haNumber x | x <- before, haMoves x ])
        moves = haMoves h && pn > top && p /= hIn bO
        usedBefore = haTo h == 0 || haTo h `elem` map haTo before
        countedO = maybe (haSize h) ((+ haSize h) . heGot) (at bO p)
        -- what is left for a challenge once ours has answered
        leftO = 3 * countedO - maybe 0 heGave (at bO p) - sum [ sSize s | s <- sO, sTo s == p, PathResponse _ <- sFrames s ]
        countedT = maybe (haSize h) ((+ haSize h) . heGot) (at bT p)
    priorOf d = listToMaybe [ prior | NewConnectionId _ prior _ _ <- dgFrames d, prior > 0 ]
    unusedBy sd prior d = [ n | n <- nub (Set.toList (wGiven w) ++ [ n | NewConnectionId n _ _ _ <- dgFrames d ]), n >= max prior (wPrior w), not (Set.member n (sdTook sd)) ]
    firstTo p sents = listToMaybe [ sSize s >= 1200 | s <- sents, sTo s == p, PathChallenge _ <- sFrames s ]

    answersIn d = [ x | PathResponse x <- dgFrames d ]
    -- since when a server has been at an address without a break
    sinceT = sinceIn spTheirs
    sinceIn of' q = case takeWhile ((== q) . hIn . snd . of') (wSteps w) of
      [] -> maxBound
      here -> spAt (last here)

    -- ours answers one that waited, and ngtcp2 has no such address by now, or
    -- no octets there before this packet, and gave it up then
    waited new =
      [ (row, [])
      | (q, x) <- [ (sTo s, x) | s <- sO, PathResponse x <- sFrames s ], x `notElem` new, q `elem` hOwes bO
      , x `notElem` [ z | s <- sT, PathResponse z <- sFrames s ]
      , row <- case (at bT q, at aT q) of
          (Nothing, _) -> [P16]
          (_, Nothing) -> [P16]
          (Just y, _) | dry y -> [P11]
          _ -> [] ]
      where dry y = not (heValidated y) && 3 * heGot y - heGave y < 45

    timer = concat
      [ waited []
      , [ (P20, say "ours neither went back nor asks on" (hIn aO /= hIn bO || not (validIn aO)))
        | ends, asksT, homeGood, hIn bT == hIn bO, or [ True | Went { rePort = q, reAt = t, reFrames = fs } <- sdRecords (wOurs w), q == hIn bO, PathChallenge _ <- fs, t < sinceT q ] ]
      -- or goes to one that answered in few octets, the last hope
      , [ (P5, say "ours validated, or where it never was" (if hIn aO == hIn bO || hBack bO == Just (hIn aO) then not (validIn aO) else maybe False heValidated (at bO (hIn aO))) ++ say "ngtcp2 not at its own" (hIn aT == hIn bT || hBack bT == Just (hIn aT)))
        | ends, asksT, not homeGood ]
      , [ (P4, say "ngtcp2 moved" (hIn aT == hIn bT) ++ say "ours neither went back nor asks on" (hIn aO /= hIn bO || not (validIn aO)))
        | ends, not asksT ]
      -- the wait after its second challenges is doubled again for each write
      -- at which it had no octets for them; and the second of its first two
      -- may have waited for octets, the other times counting from it. The
      -- wait itself is not seen: a packet of the client's from there at the
      -- instant of a challenge, not the first, stands for one that waited
      , [ (P22, say "ours did not go back" (Just (hIn aO) == hBack bO))
        | ends, asksT, homeGood, hIn aT == hIn bT, maybe False heAsking (at aT (hIn aT))
        , not (null there), maximum there >= minimum there + wait
        , or [ True | Came { rePort = q, reAt = t } <- sdRecords (wTheirs w), q == hIn bT, t `elem` there, t > minimum there ] ]
      -- with no octets for its second challenges when they were due it sets
      -- no timer again, and ends when something else wakes it
      , [ (P23, say "ours did not go back" (Just (hIn aO) == hBack bO))
        | ends, asksT, homeGood, hIn aT == hIn bT, Just x <- [at aT (hIn aT)], heAsking x, not (heValidated x), or [ 3 * heGot y - heGave y < 35 | Just y <- [atDue] ]
        , not (null there), maximum there < minimum there + wait, now > due ]
      -- the address ours goes back to answered in 1200 when the client had
      -- moved on, and ngtcp2 no longer looked
      , [ (P6, say "ours did not go back" (Just (hIn aO) == hBack bO))
        | ends, asksT, homeGood, Just q <- [hBack bO], hBack bT /= Just q, isNothing (at bT q) ]
      , [ (P19, say "ngtcp2 did not go back" (Just (hIn aT) == hBack bT) ++ say "ours moved" (hIn aO == hIn bO))
        | not ends, asksT, validIn bT, validIn bO, hIn aT /= hIn bT ] ]
      where
        ends = maybe False (<= now) (heFails =<< at bO (hIn bO))
        -- when ngtcp2 asked where it is
        there = [ t | Went { rePort = q, reAt = t, reFrames = fs } <- sdRecords (wTheirs w), q == hIn bT, t >= sinceT q, PathChallenge _ <- fs ]
        -- the address as ngtcp2 held it when its second challenges were due
        -- (the first are two, and one of those may have waited for octets too)
        due = maximum there + wait
        atDue = case takeWhile ((>= due) . spAt) (wSteps w) of
          [] -> at bT (hIn bT)
          later -> at (snd (spTheirs (last later))) (hIn bT)
        asksT = maybe False (\x -> heAsking x && not (heIgnored x)) (at bT (hIn bT))
        homeGood = case at bO =<< hBack bO of
          Just x | hBack bO /= Just (hIn bO) -> heValidated x && maybe True (> now) (heFails x)
          _ -> False

------------------------------------------------------------------------
-- Schedules

-- | One that should meet no known difference: every move is to a new
-- address, or back to the one left once every challenge was answered and
-- while ours still holds it, and there is always an ID to spare. A move
-- keeps the ID of ours the client uses, or takes one never used, and so
-- does a return.
calm :: Gen [Event]
calm = do
  moves <- choose (1, 3 :: Int)
  (Hear 0 0 100 [Give 0, Give 0, Give 0, Say] :) <$> go moves 0 0 [1, 2, 3] [1, 2, 3]
  where
    go :: Int -> Place -> Word64 -> [Place] -> [Word64] -> Gen [Event]
    go n from sq (to : places) fresh | n > 0 = do
      idle <- small from sq
      (sq', fresh') <- another sq fresh
      probed <- frequency [(2, pure []), (1, (\size -> [Hear to sq' size [Ask]]) <$> elements [100, 400, 1200])]
      let probe = if sq' == sq then [] else probed
      move <- moving to sq'
      asked <- answers to sq' from
      busy <- small to sq'
      back <- frequency [(2, pure False), (1, pure True)]
      -- the ID a return uses: a new one if the move took one, and with none
      -- left there is no return
      let home = case fresh' of
            _ | sq' == sq -> Just (sq, fresh')
            x : xs -> Just (x, xs)
            [] -> Nothing
      rest <- case home of
        Just (sq'', fresh'') | back -> do
          return' <- moving from sq''
          asked' <- answers from sq'' to
          ((return' ++ asked') ++) <$> go (n - 1) from sq'' places fresh''
        _ -> (busy ++) <$> go (n - 1) to sq' places fresh'
      pure (idle ++ probe ++ move ++ asked ++ rest)
    go _ from sq _ _ = (++) <$> small from sq <*> elements [[], [Wait 50], [Wait 4000]]
    another sq fresh = case fresh of
      x : xs -> elements [(sq, fresh), (x, xs)]
      [] -> pure (sq, [])
    moving to sq = do
      size <- elements [60, 100, 399, 400, 1200]
      -- with octets for one datagram of 1200 and not two, a challenge is P15
      extra <- sublistOf ([ Ask | size `notElem` [399, 400] ] ++ [Acks, Give 0])
      pure [Hear to sq size (Say : extra)]
    answers new sq old = do
      pauses <- vectorOf 4 (elements [[], [], [Wait 1], [Wait 5]])
      pure (concat (zipWith (:) [Hear new sq 1200 [Answers new], Hear old sq 1200 [Answers old], Hear new sq 1200 [Answers new], Hear old sq 1200 [Answers old]] pauses))
    small at sq = concat <$> resize 3 (listOf (oneof
      [ (\n -> [Queue n]) <$> choose (1, 4000)
      , (\n -> [Wait n]) <$> choose (1, 30)
      , (\size whats -> [Hear at sq size (Say : whats)]) <$> choose (40, 1200) <*> sublistOf [Acks, Ask, Give 0] ]))

-- | One that draws from everything.
wild :: Gen [Event]
wild = (Hear 0 0 100 [Give 0, Give 0, Say] :) <$> (choose (5, 40) >>= \n -> vectorOf n anything)

-- | One of these, with up to three events put in anywhere but first.
steered :: [[Event]] -> Gen [Event]
steered known = elements known >>= \es -> choose (0, 3 :: Int) >>= go es
  where
    go es 0 = pure es
    go es n = do
      e <- anything
      k <- choose (1, length es)
      go (take k es ++ e : drop k es) (n - 1)

anything :: Gen Event
anything = frequency
      [ (12, Hear <$> place <*> sq <*> size <*> whats)
      , (3, Hold <$> place <*> sq <*> size <*> whats)
      , (3, pure Late)
      , (6, (\p i s -> Hear p i s [Answers p]) <$> place <*> sq <*> size)
      , (2, (\p q i s -> Hear p i s [Answers q]) <$> place <*> place <*> sq <*> size)
      , (2, Queue <$> choose (1, 4000))
      , (1, Silent <$> place <*> arbitrary)
      , (6, Wait <$> elements [1, 5, 30, 100, 500, 1024, 1100, 2100, 3100]) ]
  where
    place = choose (0, 3)
    sq = choose (0, 3)
    size = elements [40, 60, 100, 200, 400, 1200, 1200]
    -- one thing in a packet beside what makes it non-probing: two at once
    -- (an answer and a Retire Prior To) make kinds of event without end
    whats = (++) <$> frequency [(4, pure []), (5, pure [Say]), (1, pure [Acks])] <*> frequency
      [ (5, pure []), (3, pure [Ask]), (1, (\p k -> [Answer p k]) <$> place <*> choose (0, 3)), (1, (\p -> [Answers p]) <$> place)
      , (2, (\n -> [Give n]) <$> frequency [(3, pure 0), (1, choose (0, 8))]), (1, (\n p -> [Again n p]) <$> choose (1, 5) <*> choose (0, 5)) ]

shrinkSchedule :: [Event] -> [[Event]]
shrinkSchedule = shrinkList simpler
  where
    simpler e = case e of
      Hear p i s ws -> [ Hear p i s ws' | ws' <- shrinkList (const []) ws ]
      Hold p i s ws -> Hear p i s ws : [ Hold p i s ws' | ws' <- shrinkList (const []) ws ]
      Wait n -> [ Wait m | m <- [1, 5, 30, 100, 1100], m < n ]
      Queue n -> [ Queue m | m <- [1, 100], m < n ]
      _ -> []

------------------------------------------------------------------------
-- For the eye

-- | A schedule, step by step.
trace :: Set.Set Row -> [Event] -> IO ()
trace rows events = do
  r <- run rows events
  forM_ (rsSteps r) $ \s -> do
    putStrLn ("+" ++ show (fromIntegral (spAt s - t0ns) / 1000000 :: Double) ++ " ms  " ++ spWhat s)
    line "ngtcp2" (spTheirs s)
    line "ours  " (spOurs s)
    forM_ (spEnding s) $ \e -> putStrLn ("    ==== " ++ show e)
  putStrLn (maybe "agreed to the end" show (rsEnding r))
  mapM_ print (rsTokens r)
  forM_ [("ngtcp2", rsTheirs r), ("ours", rsOurs r)] $ \(who, rs) ->
    forM_ (judge 0 wait rs) $ \b -> putStrLn (who ++ " breaks " ++ show b)
  where
    line who (sents, h) = do
      putStrLn ("    " ++ who ++ " at " ++ show (hIn h) ++ concat [ ", back to " ++ show b | Just b <- [hBack h] ] ++ concat [ ", waits to go to " ++ show b | Just b <- [hWaits h] ]
                ++ (if null (hList h) then "" else ", list " ++ show (hList h)) ++ ": "
                ++ unwords [ show p ++ "[id " ++ maybe "-" show (heId x) ++ (if heValidated x then " valid" else "") ++ (if heAsking x then " asking" else "") ++ " " ++ show (heGot x) ++ "/" ++ show (heGave x) ++ "]" | (p, x) <- M.toList (hAll h) ])
      forM_ sents $ \s -> putStrLn ("        -> " ++ show (sTo s) ++ " id " ++ maybe "?" show (numbered (sId s)) ++ " pn " ++ show (sNumber s) ++ ", " ++ show (sSize s) ++ ": " ++ unwords (map brief (sFrames s)))
    brief f = case f of
      Stream _ off x _ -> "STREAM@" ++ show off ++ "+" ++ show (B.length x)
      NewConnectionId n _ _ _ -> "NCID" ++ show n
      PathChallenge x -> "CHALLENGE" ++ show (B.unpack (B.drop 6 x))
      PathResponse x -> "RESPONSE" ++ show (B.unpack (B.drop 6 x))
      Ack hi _ _ _ -> "ACK" ++ show hi
      _ -> show f
