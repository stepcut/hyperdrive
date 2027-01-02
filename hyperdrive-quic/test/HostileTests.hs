{-# LANGUAGE OverloadedStrings #-}
-- | A client that holds the keys and keeps none of the rules
-- (docs/quic-design.md, step 5): packets that open, holding whatever
-- frames it likes, at any level, in any order, from any address, before
-- the handshake is complete, after it, and while the server closes. The
-- server is the core alone. TLS, the endpoint and the application are
-- played here, and keep to their side of the interface, so whatever goes
-- wrong is the client's doing or the core's mistake.
--
-- Nothing is said of what the server should answer, which the other
-- tests say. What must hold whatever the client does: every step ends,
-- with no exception; the timers come to rest, and a client gone silent
-- is forgotten; no key is used that is gone; what is held is bounded and
-- counted right; an address not validated is sent at most three times
-- what came from it; and the application is never blamed.
module HostileTests (hostileTests) where

import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.List (nub)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as Set
import Data.Word (Word64, Word8)
import Hyperdrive.Priority (mkPriority)
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types hiding (StopSending)
import qualified Hyperdrive.QUIC.Connection.Types as T
import Hyperdrive.QUIC.Congestion (SendStop(..))
import qualified Hyperdrive.QUIC.ConnectionIds as I
import Hyperdrive.QUIC.Frame
import Hyperdrive.QUIC.Keys (KeyId(..))
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..))
import qualified Hyperdrive.QUIC.Keys as K
import qualified Hyperdrive.QUIC.PathValidation as PV
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Test.QuickCheck hiding ((.&.))
import Thunks (octetsKept, thunkPaths)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

hostileTests :: TestTree
hostileTests = testGroup "a client that keeps no rule (step 5)"
  [ testProperty "whatever it sends, the server's own rules hold" (survives)
  , testGroup "whatever it goes on sending, what is kept of it stays as small"
      [ testProperty name (once (staysSmall habit)) | (name, habit) <- habits ]
  ]

------------------------------------------------------------------------
-- What it does

data Attack = Attack
  { aParameters :: !Parameters
  , aLargest    :: !Int             -- ^ 'csMaxDatagram'
  , aReply      :: !Int             -- ^ how much the application answers each request with
  , aSlow       :: !Bool            -- ^ it consumes nothing until 'Consume'
  , aRecords    :: !(Maybe Int)     -- ^ 'csRecordCap'
  , aKeyLimits  :: !(Maybe (Word64, Word64)) -- ^ 'csConfidentialityLimit' and 'csIntegrityLimit'
  , aMoves      :: ![Move]
  } deriving (Show)

-- | The client's transport parameters, and what TLS makes of its first
-- flight.
data Parameters
  = Given !Word64 !Word64 !Word64 !Word64   -- ^ data, a stream's data, streams, connection IDs
  | Altered !Int !Word8                     -- ^ an octet of the encoding changed
  | Alert !Word8
  deriving (Show)

data Move
  = Datagram !Int !Int ![Pkt]     -- ^ from which address, how many octets at least, its packets
  | Wait !Word64                  -- ^ milliseconds, the timers firing
  | Application !Doing
  | Refused !Bool                 -- ^ the socket refuses the newest datagram sent: any, or one above 1200
  | Forged !Int                   -- ^ a datagram from anyone, of which nothing opens
  deriving (Show)

data Doing = Open | Consume | Stop !Int | Abandon !Int | Prefer !Int !Int | Ask | Goodbye
  deriving (Show)

data Pkt = Pkt
  { kLevel  :: !(Maybe Level)     -- ^ the highest the client has keys for, or this one
  , kTo     :: !Int               -- ^ to which of our IDs
  , kNumber :: !Number
  , kPhase  :: !Int               -- ^ keys so many generations on
  , kFirst  :: !Word8             -- ^ changes to the first octet
  , kFrames :: ![Fr]
  , kAlter  :: ![(Int, Word8)]    -- ^ octets of the payload changed
  , kCut    :: !(Maybe Int)       -- ^ octets left off its end
  } deriving (Show)

data Number = Next | Skip !Word64 | Again !Word64
  deriving (Show)

-- | A number near one that means something now: which, and how far from
-- it.
data Near = Near !Int !Int
  deriving (Show)

data Fr
  = Plain !Frame
  | AckAll | AckTo !Near !Word64 | AckHoles !Int
  | More !Int !Int !Bool                 -- ^ the next octets of a stream of its own, and the end
  | StreamAt !Near !Near !Int !Bool
  | ResetAt !Near !Near | StopAt !Near
  | MoreCrypto !Int | CryptoAt !Near !Int
  | CryptoAgain                          -- ^ all of the level's so far, from the start
  | DataTo !Near | StreamDataTo !Near !Near | StreamsTo !StreamKind !Near
  | NewId !Bool | NewIdAt !Near !Near !Int
  | RetireAt !Near
  | StopMine !Int | ResetMine !Int | RoomMine !Int | RetireMine  -- ^ as a client that keeps the rules may
  | Answer !Int                          -- ^ the nth newest challenge
  deriving (Show)

------------------------------------------------------------------------
-- Choosing

-- | Each attack has its own habits, or every one would be the same
-- mixture and none would go deep: how often it breaks a rule outright,
-- which frames it favours, how much it moves.
instance Arbitrary Attack where
  arbitrary = do
    wild <- elements [0, 0, 2, 10, 50]
    favoured <- vectorOf 12 (elements [0, 1, 1, 4])
    restless <- elements [0, 0, 10, 60]
    let moves = scale (* 2) (listOf (move wild favoured restless))
    ps <- frequency [ (12, Given <$> near' [0, 1000, 100000, 100000000] <*> near' [0, 1000, 100000000] <*> elements [0, 1, 3, 100] <*> choose (2, 8))
                    , (1, Altered <$> choose (0, 80) <*> arbitrary), (1, Alert <$> arbitrary) ]
    before <- frequency [(6, pure []), (1, moves)]
    between <- frequency [ (6, pure []), (1, moves), (1, pure [Wait 50, helloAgain, Wait 50, helloAgain])
                         , (1, pure (replicate 12 (Datagram 0 60 [(polite [Plain Ping]) { kLevel = Just ApplicationSpace }]))) ]
    rest <- moves
    Attack ps <$> elements [1200, 1200, 1472] <*> elements [0, 10, 5000, 300000] <*> frequency [(4, pure False), (1, pure True)]
           <*> pure Nothing <*> frequency [(3, pure Nothing), (1, Just <$> ((,) <$> elements [16, 40, 100] <*> elements [3, 1000]))]
           <*> pure (before ++ [hello] ++ between ++ [finished] ++ rest)
    where
      near' xs = elements xs
      hello = Datagram 0 1200 [polite [MoreCrypto 300]]
      helloAgain = Datagram 0 1200 [(polite [CryptoAgain]) { kLevel = Just InitialSpace }]
      finished = Datagram 0 1200 [(polite [AckAll]) { kLevel = Just InitialSpace }, polite [AckAll, MoreCrypto 36]]
      polite fs = Pkt Nothing 0 Next 0 0 fs [] Nothing
  shrink a = [ a { aMoves = ms } | ms <- shrinkList shrinkMove (aMoves a) ]
          ++ [ a { aReply = r } | r <- shrink (aReply a), r >= 0 ]
          ++ [ a { aSlow = False } | aSlow a ]
          ++ [ a { aKeyLimits = Nothing } | aKeyLimits a /= Nothing ]
    where
      shrinkMove m = case m of
        Datagram p n ks -> [ Datagram p n ks' | ks' <- shrinkList shrinkPkt ks, not (null ks') ] ++ [ Datagram 0 n ks | p /= 0 ]
        Wait n -> [ Wait n' | n' <- shrink n ]
        _ -> []
      shrinkPkt k = [ k { kFrames = fs } | fs <- shrinkList (const []) (kFrames k) ]
                 ++ [ k { kAlter = [] } | not (null (kAlter k)) ] ++ [ k { kCut = Nothing } | kCut k /= Nothing ]
                 ++ [ k { kFirst = 0 } | kFirst k /= 0 ] ++ [ k { kPhase = 0 } | kPhase k /= 0 ]

move :: Int -> [Int] -> Int -> Gen Move
move wild favoured restless = frequency
  [ (12, Datagram <$> place <*> elements [1200, 1200, 60, 400] <*> (choose (1, 3) >>= \n -> resize n (listOf1 (pkt wild favoured))))
  , (4, Wait <$> elements [0, 1, 5, 30, 200, 1500, 9000])
  , (2, Application <$> frequency [(4, pure Open), (4, pure Consume), (2, Stop <$> choose (0, 5)), (2, Abandon <$> choose (0, 5)), (1, Prefer <$> choose (0, 5) <*> choose (0, 7)), (2, pure Ask), (if wild > 5 then 1 else 0, pure Goodbye)])
  , (1, Refused <$> (if wild == 10 then arbitrary else pure False))
  , (1, Forged <$> place) ]
  where place = chance restless (choose (0, 5)) (pure 0)

-- | The first, so many times in a hundred.
chance :: Int -> Gen a -> Gen a -> Gen a
chance n g h = choose (1, 100) >>= \x -> if x <= n then g else h

pkt :: Int -> [Int] -> Gen Pkt
pkt wild favoured = Pkt
  <$> odd' (Just <$> elements [InitialSpace, HandshakeSpace, ApplicationSpace]) (pure Nothing)
  <*> frequency [(4, pure 0), (1, choose (0, 9))]
  <*> frequency [(12, pure Next), (1, Skip <$> elements [1, 2, 200, 1 `shiftL` 30]), (1, Again <$> choose (0, 80))]
  <*> frequency [(16, pure 0), (1, pure 1), (1, pure (-1))]
  <*> odd' (elements [0x08, 0x10, 0x04]) (pure 0)
  <*> (choose (1, 4) >>= \n -> vectorOf n (odd' anyFrame lawful))
  <*> odd' (listOf1 ((,) <$> choose (0, 60) <*> arbitrary)) (pure [])
  <*> odd' (Just <$> choose (1, 40)) (pure Nothing)
  where
    odd' :: Gen a -> Gen a -> Gen a
    odd' = chance (wild `div` 2)
    -- one weight at least, or there is nothing to choose
    lawful = frequency ((1, pure AckAll) : zip favoured
      [ More <$> choose (0, 6) <*> elements [0, 1, 30, 900] <*> frequency [(3, pure False), (1, pure True)]
      , pure AckAll
      , AckHoles <$> choose (1, 5)
      , NewId <$> frequency [(3, pure False), (1, pure True)]
      , pure RetireMine
      , elements [DataTo (Near 2 5000), RoomMine 0, RoomMine 1, StreamsTo Unidirectional (Near 1 1)]
      , StopMine <$> choose (0, 3)
      , ResetMine <$> choose (0, 3)
      , pure (Plain Ping)
      , Plain . PathChallenge . B.replicate 8 <$> arbitrary
      , Answer <$> choose (0, 4)
      , elements [Plain (DataBlocked 5), Plain (StreamsBlocked Bidirectional 7), Plain (Padding 3)] ])

anyFrame :: Gen Fr
anyFrame = oneof
  [ AckTo <$> near <*> elements [0, 1, 5, maxOffset], AckHoles <$> choose (1, 200)
  , StreamAt <$> near <*> near <*> elements [0, 1, 1000] <*> arbitrary
  , ResetAt <$> near <*> near, StopAt <$> near
  , MoreCrypto <$> elements [1, 1000], pure CryptoAgain, CryptoAt <$> near <*> elements [0, 1, 1000]
  , DataTo <$> near, StreamDataTo <$> near <*> near, StreamsTo <$> elements [Bidirectional, Unidirectional] <*> near
  , NewIdAt <$> near <*> near <*> elements [1, 8, 20]
  , RetireAt <$> near, Answer <$> choose (0, 40)
  , Plain <$> elements [HandshakeDone, PathResponse "nonsense", NewToken "", MaxStreams Bidirectional maxStreamCount, StreamDataBlocked 3 0]
  , (\e t -> Plain (ConnectionClose e t "bye")) <$> elements [0, maxOffset] <*> elements [Nothing, Just 0] ]
  where near = Near <$> choose (0, 9) <*> frequency [(4, pure 0), (4, elements [-1, 1]), (1, choose (-70000, 70000))]

------------------------------------------------------------------------
-- The world

data World = World
  { wConn      :: !Conn
  , wNow       :: !Time
  , wDeadline  :: !(Maybe Time)
  , wBefore    :: ![PathView]                    -- ^ the paths before the step whose outputs these are
  , wAnswers   :: ![ByteString]                  -- ^ the PATH_RESPONSEs of the packet that step was given
  , wWrong     :: ![String]                      -- ^ what did not hold
  , wDrawn     :: !Int
    -- TLS and the keys
  , wLive      :: !(Set.Set Word64)              -- ^ the keys we hold
  , wNextKey   :: !Word64
  , wReads     :: !(M.Map (Level, Int) Word64)   -- ^ by level and generation
  , wWrites    :: !(M.Map (Level, Int) Word64)
  , wHeard     :: !(M.Map Level Int)             -- ^ CRYPTO octets given to TLS
  , wTlsFreed  :: !Bool
    -- what was sent and received
  , wSent      :: !(M.Map Level Word64)          -- ^ the largest packet number we sent
  , wOpened    :: !(Set.Set (Level, Word64))
  , wIn, wOut  :: !(M.Map PathInfo Int)          -- ^ octets, by address
  , wMost      :: !Word64                        -- ^ how many a 1-RTT key may
  , wSealed    :: !(M.Map Word64 Word64)         -- ^ packets sealed, by key
  , wLast      :: !(Maybe (PathInfo, OutDatagram))
  , wCloseSize :: !(Maybe Int)
  , wDraining  :: !Bool
  , wClosed    :: !(Maybe CloseReason)
  , wEarly     :: !(M.Map ByteString Built)      -- ^ packets the server keeps until it has the keys
  , wReplays   :: ![(PathInfo, Time, ByteString)]
    -- the endpoint
  , wOurs      :: ![ConnectionId]
  , wMade      :: !Word64
  , wWants     :: !Int                           -- ^ how many it was asked for
    -- the application
  , wApp       :: !(M.Map Word64 Str)
  , wOver      :: !(Set.Set Word64)              -- ^ streams whose sending part was told finished, or stopped
  , wCut       :: !(Set.Set Word64)              -- ^ streams the application reset before it had ended them
  , wReleased  :: !(Set.Set Word64)              -- ^ streams it is done with, in 'wApp' no more
  , wEvents    :: ![Output]                      -- ^ for it, newest first
  , wMayOpen   :: !Word64
  , wOpen      :: !Word64
  , wAsked     :: !Word64
    -- the client
  , wNumber    :: !(M.Map Level Word64)
  , wGave      :: !(M.Map Word64 Word64)         -- ^ how far it has sent on each of its streams
  , wCrypto    :: !(M.Map Level Word64)
  , wIds       :: !Word64                        -- ^ the IDs it gave
  , wPrior     :: !Word64                        -- ^ those below it are to be retired
  , wChallenges :: ![ByteString]                 -- ^ of ours, newest first
  , wLimit     :: !Word64                        -- ^ the largest MAX_DATA it gave
  , wStreams   :: !Word64                        -- ^ the largest MAX_STREAMS it gave for ours
  , wTheirs    :: !(M.Map Word64 Word64)         -- ^ how far we have sent on each stream
  }

-- | A stream as the application has it.
data Str = Str { sLeft :: !Int, sRoom :: !Int, sWaits :: !Bool, sEnded :: !Bool, sFinished :: !Bool, sReleased :: !Bool, sHolds :: !Int, sStopped :: !Bool }

-- | A packet as the client sealed it.
data Built = Built { bLevel :: !Level, bTo :: !ByteString, bNumber :: !Word64, bPhase :: !Int, bFirst :: !Word8, bPayload :: !ByteString }

t0 :: Time
t0 = Time 1000000000

home :: PathInfo
home = placed 1 50000

places :: [PathInfo]
places = home : [ placed 1 50001, placed 2 50000, placed 3 50000, placed 4 50000, placed 5 50000 ]

placed :: Word64 -> Int -> PathInfo
placed host port = PathInfo (Address (IPv4 0xc6336401) 443) (Address (IPv4 (0xc0000200 + fromIntegral host)) (fromIntegral port))

ours, original, theirs :: ConnectionId
ours = ConnectionId (B.replicate 8 0x11)
original = ConnectionId (B.replicate 8 0x22)
theirs = ConnectionId (B.replicate 8 0x33)

bytesOf :: ConnectionId -> ByteString
bytesOf (ConnectionId b) = b

big64 :: Word64 -> ByteString
big64 w = B.pack [ fromIntegral (w `shiftR` s) | s <- [56, 48 .. 0] ]

settingsOf :: Attack -> ConnSettings
settingsOf a = defaultConnSettings { csMaxDatagram = aLargest a, csMtuProbeAfter = 3, csRecordCap = aRecords a
  , csConfidentialityLimit = maybe (csConfidentialityLimit defaultConnSettings) fst (aKeyLimits a)
  , csIntegrityLimit = maybe (csIntegrityLimit defaultConnSettings) snd (aKeyLimits a) }

begin :: Attack -> World
begin a = entry a (\w -> performAll a outs w) World
  { wConn = c, wNow = t0, wDeadline = Nothing, wBefore = [], wAnswers = [], wWrong = [], wDrawn = 0
  , wLive = Set.empty, wNextKey = 1, wReads = M.empty, wWrites = M.empty, wHeard = M.empty, wTlsFreed = False
  , wSent = M.empty, wOpened = Set.empty, wIn = M.empty, wOut = M.empty, wMost = csConfidentialityLimit (settingsOf a), wSealed = M.empty, wLast = Nothing
  , wCloseSize = Nothing, wDraining = False, wClosed = Nothing, wEarly = M.empty, wReplays = []
  , wOurs = [ours], wMade = 0, wWants = 0
  , wApp = M.empty, wReleased = Set.empty, wOver = Set.empty, wCut = Set.empty, wEvents = [], wMayOpen = 0, wOpen = 0, wAsked = 0
  , wNumber = M.empty, wGave = M.empty, wCrypto = M.empty, wIds = 0, wPrior = 0, wChallenges = [], wLimit = 0, wStreams = 0, wTheirs = M.empty }
  where (c, outs) = newConn (settingsOf a) t0 (NewConn home (ours, ResetToken (B.replicate 16 0x55)) original Nothing theirs False False B.empty)

wrong :: String -> World -> World
wrong s w = w { wWrong = wWrong w ++ [s] }

-- | Something that must be so.
must :: String -> Bool -> World -> World
must s ok = if ok then id else wrong s

------------------------------------------------------------------------
-- The shell, TLS and the endpoint

-- | One call of the shell's: entropy first, the packets kept replayed at
-- the end, then the application told, until it has nothing to add.
entry :: Attack -> (World -> World) -> World -> World
entry a act = settled a . called a act

called :: Attack -> (World -> World) -> World -> World
-- the last 'Deadline' of an entry is the timer; none, no timer
called a f w = holds (replays (f (topUp w { wDeadline = Nothing })))
  where
    replays x = case wReplays x of
      [] -> x
      (path, t, bs) : rest -> replays (maybe id (opening a (Just t) path (B.length bs)) (M.lookup bs (wEarly x)) x { wReplays = rest })

-- | The endpoint and the application told, until they have no more to
-- say.
settled :: Attack -> World -> World
settled a = settle (1000 :: Int)
  where
    settle n w
      | not (null (wWrong w)) = w
      | n == 0 = wrong "the application is never left alone" w
      | wWants w > 0 = settle (n - 1) (called a (giveIds a) w)
      | otherwise = case application a w of
          (w', []) -> w'
          (w', is) -> settle (n - 1) (foldl' (\x i -> called a (feed a i) x) w' is)

topUp :: World -> World
topUp w = case entropyWanted (wConn w) of
  n | n > 0 -> w { wConn = addEntropy (B.pack (map octet [wDrawn w .. wDrawn w + n - 1])) (wConn w), wDrawn = wDrawn w + n }
  _ -> w
  where octet i = let z = (fromIntegral (i `div` 8) + 1) * 0x9e3779b97f4a7c15 :: Word64
                  in fromIntegral ((z `xor` (z `shiftR` 29)) `shiftR` (8 * (i `mod` 8)))

feed :: Attack -> Input -> World -> World
feed a i w =
  let (c, outs) = step (wNow w) i (wConn w)
      over = wClosed w /= Nothing
      isDrop o = case o of
        Dropped _ -> True
        _ -> False
      answers = case i of
        PacketOpened _ op plain -> responses op plain
        PacketOpenedAt _ _ op plain -> responses op plain
        _ -> []
      responses op plain = either (const []) (\fs -> [ x | PathResponse x <- fs ]) (decodeFrames (typeOf (opLevel op)) plain)
  in performAll a outs (must "nothing after the end" (not over || all isDrop outs) w { wConn = c, wBefore = connPaths (wConn w), wAnswers = answers })

performAll :: Attack -> [Output] -> World -> World
performAll a outs w = foldl' (flip (perform a)) w outs

perform :: Attack -> Output -> World -> World
perform a o w = case o of
  InitialKeys _ ->
    let (r, w1) = adopt w
        (s, w2) = adopt w1
    in feed a (Tls [TlsKeys InitialSpace Read (KeyId r), TlsKeys InitialSpace Write (KeyId s)])
         w2 { wReads = M.insert (InitialSpace, 0) r (wReads w2), wWrites = M.insert (InitialSpace, 0) s (wWrites w2) }
  TlsProvide lvl d ->
    let (evs, w') = tls a lvl (B.length d) w
    in feed a (Tls evs) (must "nothing for TLS once it is freed" (not (wTlsFreed w)) w')
  DeriveNextKeys (KeyId k) ->
    let (new, w1) = adopt (must "the next keys from keys we hold" (k `Set.member` wLive w) w)
        next = M.foldrWithKey (\(l, g) k' m -> if k' == k then M.insert (l, g + 1) new m else m)
    in feed a (KeysDerived (KeyId k) (KeyId new)) w1 { wReads = next (wReads w1) (wReads w1), wWrites = next (wWrites w1) (wWrites w1) }
  KeysDiscard (KeyId k) -> must "keys discarded once" (k `Set.member` wLive w) w { wLive = Set.delete k (wLive w) }
  HandshakeConfirmed -> w { wTlsFreed = True }
  Transmit path ds -> foldl' (flip (sentTo path)) (must "nothing but the close once closed" (isNothing (wCloseSize w) && not (wDraining w)) w) ds
  SealClose d -> (packets d w) { wCloseSize = Just (datagramSize d) }
  SendClose path -> case wCloseSize w of
    Just n | not (wDraining w) -> spent path n w
    _ -> wrong "a close not sealed, or sent while draining" w
  Replay ps -> w { wReplays = wReplays w ++ ps }
  Deadline t -> w { wDeadline = Just t }
  DrainingUntil _ _ -> w { wDraining = True }
  ClosingUntil _ _ -> w
  Closed r -> must "closed once, every key gone" (isNothing (wClosed w) && Set.null (wLive w)) w { wClosed = Just r }
  Dropped r -> length (show r) `seq` w
  ToEndpoint e -> case e of
    WantIds n -> w { wWants = wWants w + n }
    RetireId i -> must "an ID retired once" (i `elem` wOurs w) w { wOurs = filter (/= i) (wOurs w) }
    _ -> w
  ProtocolMisuse m -> wrong ("the application blamed: " ++ show m) w
  PathNew _ -> must "no path made once closed" open w
  PathActive _ -> must "none moved to once closed" open w
  _ -> w { wEvents = o : wEvents w }
  where open = isNothing (wCloseSize w) && not (wDraining w)

-- | The endpoint's answer to all it was asked for, once the call is over.
giveIds :: Attack -> World -> World
giveIds a w = feed a (LocalIds new) (must "few IDs of ours at once" (length (wOurs w') <= 13) w')
  where
    n = fromIntegral (wWants w)
    new = [ (ConnectionId (big64 (0x8100000000000000 + k)), ResetToken (big64 k <> big64 k)) | k <- [wMade w + 1 .. wMade w + n] ]
    w' = w { wMade = wMade w + n, wOurs = wOurs w ++ map fst new, wWants = 0 }

adopt :: World -> (Word64, World)
adopt w = (wNextKey w, w { wNextKey = wNextKey w + 1, wLive = Set.insert (wNextKey w) (wLive w) })

-- | TLS, which reads nothing: 300 octets are a ClientHello, 36 a
-- Finished.
tls :: Attack -> Level -> Int -> World -> ([TlsEvent], World)
tls a lvl n w0
  | lvl == InitialSpace, before < 300, after >= 300 = case aParameters a of
      Alert x -> ([TlsAlert x], w)
      _ -> let (hw, w1) = adopt w; (hr, w2) = adopt w1; (aw, w3) = adopt w2
           in ( [ TlsKeys HandshakeSpace Write (KeyId hw), TlsKeys HandshakeSpace Read (KeyId hr), TlsKeys ApplicationSpace Write (KeyId aw)
                , TlsSend InitialSpace (B.replicate 90 1), TlsSend HandshakeSpace (B.replicate 3000 2) ]
              , w3 { wReads = M.insert (HandshakeSpace, 0) hr (wReads w3)
                   , wWrites = M.insert (ApplicationSpace, 0) aw (M.insert (HandshakeSpace, 0) hw (wWrites w3)) } )
  | lvl == HandshakeSpace, before < 36, after >= 36 =
      let (ar, w1) = adopt w
      in ( [TlsKeys ApplicationSpace Read (KeyId ar), TlsSend ApplicationSpace (B.replicate 200 3), TlsDone "hq-interop" parameters]
         , w1 { wReads = M.insert (ApplicationSpace, 0) ar (wReads w1), wLimit = max (wLimit w1) given, wStreams = max (wStreams w1) givenStreams } )
  -- more than was asked for: TLS refuses it
  | after > 2000 = ([TlsAlert 10], w)
  | otherwise = ([], w)
  where
    before = M.findWithDefault 0 lvl (wHeard w0)
    after = before + n
    w = w0 { wHeard = M.insert lvl after (wHeard w0) }
    tp = case aParameters a of
      Given d s k i -> defaultTransportParameters
        { tpInitialMaxData = d, tpInitialMaxStreamDataBidiLocal = s, tpInitialMaxStreamDataUni = s, tpInitialMaxStreamsUni = k, tpActiveConnectionIdLimit = i }
      _ -> defaultTransportParameters { tpInitialMaxData = 100000 }
    encoded = encodeTransportParameters tp { tpInitialSourceConnectionId = Just (bytesOf theirs) } []
    parameters = case aParameters a of
      Altered k x -> alter (k `mod` B.length encoded, x) encoded
      _ -> encoded
    (given, givenStreams) = case decodeTransportParameters Client parameters of
      Right got -> (tpInitialMaxData got, tpInitialMaxStreamsUni got)
      Left _ -> (0, 0)

alter :: (Int, Word8) -> ByteString -> ByteString
alter (k, x) bs = case B.splitAt k bs of
  (l, r) | Just (y, r') <- B.uncons r -> l <> B.cons (x `xor` y) r'
         | otherwise -> bs

-- | One datagram of ours.
sentTo :: PathInfo -> OutDatagram -> World -> World
sentTo path d w =
  let n = datagramSize d
      w' = (must "a datagram's size" (n <= limit) (packets d w)) { wLast = Just (path, d) }
  in if lost && asksOnly n then w' else spent path n w'
  where
    limit = 1472
    -- the only address left, asked again for ever, a small datagram each
    -- time
    lost = or [ maybe False PV.isLost (viewValidation v) | v <- connPaths (wConn w) ++ wBefore w, viewInfo v == path ]
    asksOnly n = n < 1200 && case d of
      OutDatagram [p] | Right fs <- decodeFrames OneRtt (outPayload p) ->
        or [ True | PathChallenge _ <- fs ] && and [ case f of { PathChallenge _ -> True; Padding _ -> True; _ -> False } | f <- fs ]
      _ -> False

-- | Octets to an address, at most three times what came from there. Not
-- counted while it is validated, before the step or after it, nor when
-- the step's packet answered it and the step went on to end the
-- connection, and forgot it.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1
-- # Prior to validating the client address, servers MUST NOT send more
-- # than three times as many bytes as the number of bytes they have
-- # received.
spent :: PathInfo -> Int -> World -> World
spent path n w = if free path w then w else
  must ("three times: " ++ show (path, out, came, connPaths (wConn w))) (out <= 3 * came) w { wOut = M.insert path out (wOut w) }
  where
    out = M.findWithDefault 0 path (wOut w) + n
    came = M.findWithDefault 0 path (wIn w)

free :: PathInfo -> World -> Bool
free path w = or [ viewValidated v | v <- connPaths (wConn w) ++ wBefore w, viewInfo v == path ]
  || connState (wConn w) == Closing && or [ isJust (PV.answer x asked) | v <- wBefore w, viewInfo v == path, Just asked <- [viewValidation v], x <- wAnswers w ]

-- | Its packets: keys we hold, numbers that rise, frames that read back,
-- nothing acknowledged that did not come, no more data than allowed.
packets :: OutDatagram -> World -> World
packets (OutDatagram ps) w0 = foldl' one (must "a datagram of something" (not (null ps)) w0) ps
  where
    one w p =
      let KeyId k = outKey p
          pn = outNumber p
          sealed = M.findWithDefault 0 k (wSealed w) + 1
      in case [ lvl | ((lvl, _), k') <- M.toList (wWrites w), k' == k ] of
           lvl : _ | lvl == ApplicationSpace, sealed > wMost w -> wrong "a key used past its limit" w
                   | k `Set.member` wLive w -> case decodeFrames (typeOf lvl) (outPayload p) of
             Right fs -> foldl' (told lvl) (must ("packet numbers rise: " ++ show (lvl, pn, wSent w)) (maybe True (< pn) (M.lookup lvl (wSent w))) w { wSent = M.insert lvl pn (wSent w), wSealed = M.insert k sealed (wSealed w) }) fs
             Left e -> wrong ("a payload that does not read back: " ++ show e) w
           _ -> wrong ("sealed with a key gone: " ++ show k) w
    told lvl w' f = let w = must "a stream the client did not admit" (all admitted (ourStreamOf f)) w' in case f of
      Ack {} -> must "acknowledged, but never came" (all (\(lo, hi) -> hi - lo < 100000 && all (\n -> (lvl, n) `Set.member` wOpened w) [lo .. hi]) (ackRanges f)) w
      PathChallenge x -> w { wChallenges = take 50 (x : wChallenges w) }
      Stream sid off d _ ->
        let theirs' = M.insertWith max sid (off + fromIntegral (B.length d)) (wTheirs w)
        in must "more data than the client allowed" (sum theirs' <= wLimit w) w { wTheirs = theirs' }
      _ -> w
      where admitted sid = not (ourUni sid) || sid `shiftR` 2 < wStreams w'
    ourStreamOf f = case f of
      Stream sid _ _ _ -> [sid]
      ResetStream sid _ _ -> [sid]
      StreamDataBlocked sid _ -> [sid]
      _ -> []

typeOf :: Level -> PacketType
typeOf l = case l of
  InitialSpace -> Initial
  HandshakeSpace -> Handshake
  ApplicationSpace -> OneRtt

-- | A packet taken in as the shell does: admitted, its number and key
-- found, opened or not.
opening :: Attack -> Maybe Time -> PathInfo -> Int -> Built -> World -> World
opening a arrival path size b w = case admitPacket (wConn w) path size (bTo b) p of
  Refuse r -> feed a (PacketDropped r) w
  Buffer | isNothing arrival -> let name = big64 (fromIntegral (M.size (wEarly w)))
                                in feed a (PacketBuffered path (wNow w) name) w { wEarly = M.insert name b (wEarly w) }
         | otherwise -> wrong "a packet kept twice" w
  Unmask k -> mustHold k $ case planOpen (wConn w) p (bFirst b) (bNumber b .&. 0xffffffff) 4 of
    DropPacket r -> feed a (PacketDropped r) w
    OpenWith k'@(KeyId n) op -> mustHold k' $
      if M.lookup (bLevel b, bPhase b) (wReads w) == Just n && opNumber op == bNumber b
        then feed a (maybe (PacketOpened path op (bPayload b)) (\t -> PacketOpenedAt t path op (bPayload b)) arrival)
               w { wOpened = Set.insert (bLevel b, bNumber b) (wOpened w), wLimit = maximum (wLimit w : given), wStreams = maximum (wStreams w : givenStreams) }
        else feed a (PacketUndecryptable path op) w
  where
    -- as it reads, altered or not
    given = [ n | MaxData n <- reads' ]
    givenStreams = [ n | MaxStreams Unidirectional n <- reads' ]
    reads' = either (const []) id (decodeFrames (typeOf (bLevel b)) (bPayload b))
    mustHold (KeyId k) = must "opened with a key gone" (k `Set.member` wLive w)
    p = Packet (typeOf (bLevel b)) (bTo b) (if bLevel b == ApplicationSpace then B.empty else bytesOf theirs) B.empty 0 0

-- | What must hold between calls.
holds :: World -> World
holds w = foldl' (\x (s, ok) -> must s ok x) w
  -- each stream may be told of the same room, and a first piece is sent
  -- before any is told of
  [ ("octets held: " ++ show (connHeld c), let (n, m) = connHeld c in n == m && n >= 0 && n <= 2097152 + chunk * M.size (M.filter (not . sReleased) (wApp w)))
  , ("packets kept", connBuffered c <= 10)
  , ("paths", length vs <= 4 && nub (map viewInfo vs) == map viewInfo vs)
  , ("a path's ID is one we have", and [ not (isNothing (I.peerId n (connPeerIds c))) | connState c `elem` [Complete, Confirmed], v <- vs, Just n <- [viewNumber v] ])
  , ("credit: " ++ show (connCredit c), let (used, limit, back) = connCredit c in wCloseSize w /= Nothing || (used <= limit && back <= used))
  , ( "the timer " ++ show (wDeadline w) ++ " is after loss detection's " ++ show (R.lossTimer (connRecovery c))
    , or [ connState c >= Closing, isNothing (R.lossTimer (connRecovery c)), (wDeadline w >>= \d -> (d <=) . max (wNow w) . fst <$> R.lossTimer (connRecovery c)) == Just True ] )
  , ("every 1-RTT key has its next", connState c >= Closing || not (K.derivesDue (connKeys c)))
  , ("nothing to send kept once closing", connState c < Closing || connHeld c == (0, 0) && all isNothing [ connCrypto l c | l <- levels ]
      && and [ S.packetsInFlight sp == 0 && null (S.lostPackets sp) && S.cryptoHeld sp == 0 | l <- levels, let sp = connSpace l c ]
      && null (concatMap (`connMentions` c) (M.keys (wApp w))))
  , ("a timer is set, or it has ended", isJust (wClosed w) || isJust (wDeadline w))
  , ("packets remembered", and [ S.packetsInFlight sp <= 20003 && length (S.lostPackets sp) <= S.maxLost && length (S.receivedRanges sp) <= S.maxAckRanges
                                  && fromIntegral (S.cryptoHeld sp) <= S.maxCryptoBuffer
                               | l <- levels, let sp = connSpace l c ]) ]
  where
    c = wConn w
    vs = connPaths c
    levels = [InitialSpace, HandshakeSpace, ApplicationSpace]

------------------------------------------------------------------------
-- The application, which keeps its rules

chunk :: Int
chunk = 16384

-- | What it does with the events since, and what it has to send.
application :: Attack -> World -> (World, [Input])
application a w0 =
  let (w1, now') = foldl' event (w0 { wEvents = [] }, []) (reverse (wEvents w0))
      (app, sends) = M.mapAccumWithKey (\is sid s -> let (s', i) = pump sid s in (is ++ i, s')) [] (wApp w1) `swapped` ()
      (gone, kept) = M.partition sReleased app
  in (w1 { wApp = kept, wReleased = Set.union (wReleased w1) (M.keysSet gone) }, now' ++ sends)
  where
    swapped (x, y) () = (y, x)
    event (w, is) o
      | Just sid <- streamOf o, sid `Set.member` wReleased w = (wrong ("of a stream let go: " ++ show o) w, is)
      | otherwise = case o of
        StreamData (StreamId sid) d fin ->
          let n = B.length d
              s = strOf sid w
          in ( put sid s { sFinished = sFinished s || fin, sLeft = if fin && bidi sid then aReply a else sLeft s, sHolds = if aSlow a then sHolds s + n else 0 } w
             , is ++ [ StreamConsumed (StreamId sid) n | n > 0, not (aSlow a) ] )
        StreamOpened (StreamId sid) -> (put sid (strOf sid w) w, is)
        StreamResetByPeer (StreamId sid) _ ->
          let s = strOf sid w
              answer = bidi sid && not (sEnded s)
          in if sid `Set.member` wReleased w then (w, is) else
             (put sid s { sFinished = True, sHolds = 0, sEnded = sEnded s || answer, sWaits = False } (if answer then cut sid w else w), is ++ [ StreamReset (StreamId sid) 0 | answer ])
        StreamStopSending (StreamId sid) _ | sid `Set.member` wOver w -> (wrong ("stopped after it was over: " ++ show sid) w, is)
                                           | sid `Set.member` wReleased w -> (over sid w, is)
                                           | otherwise -> (over sid (put sid (strOf sid w) { sEnded = True } w), is)
        StreamFinished (StreamId sid)
          | sid `Set.member` wOver w || sid `Set.member` wCut w -> (wrong ("finished after it was over: " ++ show sid) w, is)
          | sid `Set.member` wReleased w || sEnded (strOf sid w) -> (over sid w, is)
          | otherwise -> (wrong ("finished with its end not sent: " ++ show sid) w, is)
        StreamWritable (StreamId sid) room -> (put sid (strOf sid w) { sWaits = False, sRoom = room } w, is)
        PeerStreamLimit Unidirectional n -> (w { wMayOpen = max n (wMayOpen w) }, is)
        _ -> (w, is)
    over sid w = w { wOver = Set.insert sid (wOver w) }
    -- a reset and a STOP_SENDING may still come, until it is freed
    streamOf o = case o of
      StreamData (StreamId sid) _ _ -> Just sid
      StreamOpened (StreamId sid) -> Just sid
      StreamWritable (StreamId sid) _ -> Just sid
      _ -> Nothing
    pump sid s
      | sEnded s, bidi sid, sFinished s || sStopped s, sHolds s == 0, not (sReleased s) = (s { sReleased = True }, [StreamRelease (StreamId sid)])
      | sEnded s || sWaits s || not (bidi sid && sFinished s || ourUni sid) || (sRoom s <= 0 && sLeft s > 0) = (s, [])
      | otherwise =
          let n = minimum [chunk, sRoom s, sLeft s]
              end = n == sLeft s
          in (s { sLeft = sLeft s - n, sWaits = not end, sEnded = end }, [StreamSend (StreamId sid) [B.replicate n 7 | n > 0] end])

bidi, ourUni :: Word64 -> Bool
bidi sid = sid .&. 3 == 0
ourUni sid = sid .&. 3 == 3

strOf :: Word64 -> World -> Str
strOf sid w = M.findWithDefault (Str 0 chunk False False False False 0 False) sid (wApp w)

cut :: Word64 -> World -> World
cut sid w = w { wCut = Set.insert sid (wCut w) }

put :: Word64 -> Str -> World -> World
put sid s w = w { wApp = M.insert sid s (wApp w) }

doing :: Attack -> Doing -> World -> World
doing a d w = case d of
  -- a few past what the client admits
  Open | wMayOpen w > 0 || wTlsFreed w, wOpen w < min 50 (wMayOpen w + 3) ->
           let sid = 4 * wOpen w + 3 in settled a (put sid (strOf sid w) { sLeft = aReply a } w { wOpen = wOpen w + 1 })
       | otherwise -> w
  Consume -> let held = [ (sid, sHolds s) | (sid, s) <- M.toList (wApp w), sHolds s > 0 ]
             in inputs [ StreamConsumed (StreamId sid) n | (sid, n) <- held ] w { wApp = M.map (\s -> s { sHolds = 0 }) (wApp w) }
  Stop n | (sid, s) : _ <- drop n [ x | x@(sid', s') <- M.toList (wApp w), not (ourUni sid'), not (sFinished s'), not (sReleased s') ] ->
             inputs [T.StopSending (StreamId sid) 9] (put sid s { sHolds = 0, sStopped = True } w)
         | otherwise -> w
  Abandon n | (sid, s) : _ <- drop n [ x | x@(sid', s') <- M.toList (wApp w), bidi sid' || ourUni sid', not (sEnded s') ] ->
                inputs [StreamReset (StreamId sid) 8] (put sid s { sEnded = True, sWaits = False } (if sEnded s then w else cut sid w))
            | otherwise -> w
  Prefer n u -> inputs [ StreamPriority (StreamId sid) p | (sid, _) <- take 1 (drop n (M.toList (wApp w))), Just p <- [mkPriority u (even n)] ] w
  Ask -> inputs [Probe (wAsked w)] w { wAsked = wAsked w + 1 }
  Goodbye -> inputs [Shutdown 0 "done"] w
  where inputs is x = foldl' (\y i -> entry a (feed a i) y) x is

------------------------------------------------------------------------
-- The client

-- | A move made, unless something is wrong already, and the timers due
-- then fired.
make :: Attack -> World -> Move -> World
make a w m
  | not (null (wWrong w)) = w
  | otherwise = due $ case m of
      Datagram from size ks ->
        let path = places !! from
            (built, w1) = foldl' (\(bs, x) k -> let (b, x') = build k x in (bs ++ [b], x')) ([], w) ks
            whole = max size (sum [ B.length (bPayload b) + 40 | b <- built ])
            arrived x = feed a (DatagramArrived path whole) x { wIn = M.insertWith (+) path whole (wIn x) }
        in entry a (\x -> foldl' (\y b -> anotherDropped (opening a Nothing path whole b y)) (arrived x) built) w1
      Wait ms -> let until' = addDuration (wNow w) (milliseconds ms) in (fire a until' w) { wNow = until' }
      Application d -> doing a d w
      Refused whole | Just (path, OutDatagram ps) <- wLast w, whole || datagramSize (OutDatagram ps) > 1200 ->
                  entry a (feed a (SendFailed path [ (lvl, outNumber p) | p <- ps, ((lvl, _), k) <- M.toList (wWrites w), KeyId k == outKey p ] (datagramSize (OutDatagram ps)))) w { wLast = Nothing }
                    | otherwise -> w
      Forged from ->
        let path = places !! from
        in entry a (feed a (PacketDropped Undecryptable) . feed a (DatagramArrived path 100)) w { wIn = M.insertWith (+) path 100 (wIn w) }
  where due x = fire a (wNow x) x

-- | A packet dropped before it is opened, after another of its datagram,
-- does nothing: the shell only counts it ('Hyperdrive.QUIC.Shell'). But
-- a path MTU probe is looked for once a send, so one that what was just
-- sent makes due waits, as after a packet opened, for the next step; and
-- a timer already due fires in the 'Timeout' that follows, not in it.
-- What the burst limit held it would let go early, a step's burst more;
-- the send says it stopped for the amplification limit if that leaves less
-- than a datagram.
-- And a path response the window held in 1200 octets goes in few, once
-- the address has no more to its credit: that, and its timer, alone.
anotherDropped :: World -> World
anotherDropped w = must ("another dropped does something: " ++ show (others, wDeadline w, wNow w)) (null others || excused) w
  where
    (_, outs) = step (wNow w) (PacketDropped KeysDiscarded) (wConn w)
    others = [ o | o <- outs, not (counted o) ]
    excused = any probe others || maybe False (<= wNow w) (wDeadline w) || connSendStop (wConn w) == Burst
      || heldSmall || any response others && all (\o -> response o || timer o) others
    timer o = case o of
      Deadline _ -> True
      _ -> False
    response o = case o of
      Transmit _ [d@(OutDatagram [p])] -> datagramSize d < 1200 && either (const False) (\fs -> or [ True | PathResponse _ <- fs ] && all answers fs) (decodeFrames OneRtt (outPayload p))
      _ -> False
    answers f = case f of
      PathResponse _ -> True
      _ -> quiet f
    heldSmall = connSendStop (wConn w) == Allowance && connAllowance (wConn w) > 0
    counted o = case o of
      Dropped _ -> True
      Deadline t -> wDeadline w == Just t
      _ -> False
    probe o = case o of
      Transmit _ [d@(OutDatagram [p])] -> datagramSize d > 1200 && either (const False) (all quiet) (decodeFrames OneRtt (outPayload p))
      _ -> False
    quiet f = case f of
      Ping -> True
      Padding _ -> True
      Ack {} -> True
      _ -> False

-- | The timers up to a time, each at its own; a few at one instant, not
-- without end.
fire :: Attack -> Time -> World -> World
fire a end = go (0 :: Int) (0 :: Int)
  where
    go same fired w
      | not (null (wWrong w)) || wClosed w /= Nothing = w
      | same > 30 = wrong "a timer that does not move" w
      | fired > 20000 = wrong "timers without end" w
      | otherwise = case wDeadline w of
          Just t | t <= end -> let now' = max t (wNow w)
                               in go (if now' == wNow w then same + 1 else 0) (fired + 1) (entry a (feed a Timeout) w { wNow = now' })
          _ -> w

-- | The packet made of what the client knows now.
build :: Pkt -> World -> (Built, World)
build k w0 =
  let lvl = maybe best id (kLevel k)
      next = M.findWithDefault 0 lvl (wNumber w0)
      pn = case kNumber k of
        Next -> next
        Skip n -> min maxOffset (next + n)
        Again n -> if n > next then 0 else next - n
      (fs, w1) = foldl' (\(gs, x) f -> let (g, x') = frame lvl f x in (gs ++ [g], x')) ([], w0) (kFrames k)
      whole = foldr alter (encodeFrames fs) (kAlter k)
      payload = maybe whole (\n -> B.take (B.length whole - n) whole) (kCut k)
      newest = maximum (0 : [ g | (l, g) <- M.keys (wReads w0), l == lvl ])
      -- the newest we made is the one after the current
      phase = max 0 (if lvl == ApplicationSpace then max 0 (newest - 1) + kPhase k else 0)
      to = case wOurs w0 of
        [] -> ours
        is -> is !! (kTo k `mod` length is)
      first = (case lvl of InitialSpace -> 0xc3; HandshakeSpace -> 0xe3; _ -> 0x43 .|. (if odd phase then 0x04 else 0)) `xor` kFirst k
  in ( Built lvl (if lvl == ApplicationSpace then bytesOf to else bytesOf ours) pn phase first payload
     , w1 { wNumber = M.insert lvl (max next (pn + 1)) (wNumber w1) } )
  where
    best | wTlsFreed w0 = ApplicationSpace
         | M.member (HandshakeSpace, 0) (wReads w0) = HandshakeSpace
         | otherwise = InitialSpace

frame :: Level -> Fr -> World -> (Frame, World)
frame lvl f w = case f of
  Plain g -> (g, w)
  AckAll -> (maybe Ping (\n -> ackOf (n, sentHere)) (Set.lookupMax sentHere), w)
  AckTo n back -> let top = value numbers n in (Ack top 0 [(if back > top then 0 else top - back, top)] Nothing, w)
  AckHoles n -> (maybe Ping (\top -> ackOf (top, Set.filter (\x -> x `mod` (fromIntegral n + 1) /= 0 || x == top) sentHere)) (Set.lookupMax sentHere), w)
  More n len fin ->
    let sid = if n == 6 then 2 else 4 * fromIntegral n
        off = M.findWithDefault 0 sid (wGave w)
    in (Stream sid off (B.replicate len 5) fin, w { wGave = M.insert sid (off + fromIntegral len) (wGave w) })
  StreamAt s o len fin -> let off = room len (value offsets o) in (Stream (value streams s) off (B.replicate len 6) fin, w)
  ResetAt s o -> (ResetStream (value streams s) 4 (value offsets o), w)
  StopMine n -> (maybe Ping (\(sid, _) -> StopSending sid 5) (mine bidi n), w)
  ResetMine n -> (maybe Ping (\(sid, off) -> ResetStream sid 4 off) (mine (const True) n), w)
  RoomMine n -> (maybe Ping (\(sid, _) -> MaxStreamData sid (wLimit w + 100000)) (mine bidi n), w)
  RetireMine -> case wOurs w of
    _ : _ : _ -> (RetireConnectionId (wMade w), w)
    _ -> (Ping, w)
  StopAt s -> (StopSending (value streams s) 5, w)
  MoreCrypto len -> let off = M.findWithDefault 0 lvl (wCrypto w)
                    in (Crypto off (B.replicate len 1), w { wCrypto = M.insert lvl (off + fromIntegral len) (wCrypto w) })
  CryptoAgain -> (Crypto 0 (B.replicate (fromIntegral (M.findWithDefault 0 lvl (wCrypto w))) 1), w)
  CryptoAt o len -> (Crypto (room len (value offsets o)) (B.replicate len 1), w)
  DataTo n -> (MaxData (value limits n), w)
  StreamDataTo s n -> (MaxStreamData (value streams s) (value limits n), w)
  StreamsTo kind n -> (MaxStreams kind (min maxStreamCount (value [0, wMayOpen w, 100] n)), w)
  NewId retiring | not retiring && wIds w >= wPrior w + 3 -> (Ping, w)
                 | otherwise -> let n = wIds w + 1
                                    prior = if retiring then n else wPrior w
                                in (newId n prior (big64 n), w { wIds = n, wPrior = prior })
  NewIdAt n p len -> let sq = value sequences n in (newId sq (min sq (value sequences p)) (B.take len (big64 sq <> big64 1 <> big64 2)), w)
  RetireAt n -> (RetireConnectionId (value [0 .. wMade w + 1] n), w)
  Answer n -> (maybe Ping PathResponse (case drop n (wChallenges w) of
    x : _ -> Just x
    [] -> Nothing), w)
  where
    newId sq prior i = NewConnectionId sq prior i (big64 sq <> big64 sq)
    sentHere = maybe Set.empty (\n -> Set.fromList [ x | x <- [(if n > 300 then n - 300 else 0) .. n], x `notElem` S.skippedNumbers (connSpace lvl (wConn w)) ]) (M.lookup lvl (wSent w))
    mine kind n = case [ x | x@(sid, _) <- M.toList (wGave w), kind sid ] of
      [] -> Nothing
      xs -> Just (xs !! (n `mod` length xs))
    room len off = min off (maxOffset - fromIntegral len)
    value pool (Near i d) =
      let v = toInteger (pool !! (i `mod` length pool)) + toInteger d
      in fromInteger (max 0 (min (toInteger maxOffset) v))
    numbers = [0, M.findWithDefault 0 lvl (wSent w), maxOffset, 5]
    streams = M.keys (wGave w) ++ [0, 1, 2, 3, 4, 7, 30, 34, 396, 400, maxOffset]
    offsets = [0, sum (wGave w), 4096, 16384, 1048576, let (_, l, _) = connCredit (wConn w) in l, maxOffset] ++ M.elems (wGave w)
    limits = [0, sum (wTheirs w), wLimit w, maxOffset]
    sequences = [0, wIds w, wIds w + 1, wIds w + 5, maxOffset]

-- | An ACK of these numbers, the largest given.
ackOf :: (Word64, Set.Set Word64) -> Frame
ackOf (top, ns) = Ack top 3 (foldl' add [] (Set.toAscList ns)) Nothing
  where
    add ((lo, hi) : rest) n | n == hi + 1 = (lo, n) : rest
    add acc n = (n, n) : acc

------------------------------------------------------------------------
-- The property

-- | The whole of it, then silence: the connection is over within an
-- hour, and says nothing more, whatever comes.
played :: Attack -> World
played a =
  let w = foldl' (make a) (begin a) (aMoves a)
      silent = make a w (Wait 3600000)
      after = foldl' (make a) silent (take 5 (reverse (aMoves a)))
  in if null (wWrong silent) then must "a client gone silent is forgotten" (wClosed silent /= Nothing) after else silent

survives :: Attack -> Property
survives a = within 60000000 $
  let w = played a
  in tabulate "ended by" [maybe "nothing" ending (wClosed w)] $
     tabulate "reached" [maybe "Initial" show (fst <$> Set.lookupMax (wOpened w))] $
     counterexample (show (wClosed w)) $ wWrong w === []
  where
    ending r = case r of
      ClosedByUs (TransportCode c _) why -> show c ++ " " ++ show why
      ClosedByUs _ _ -> "the application"
      ClosedByPeer _ _ -> "the client"
      _ -> show r

------------------------------------------------------------------------
-- For as long as it likes

-- | What a client does again and again on one connection, by turn.
habits :: [(String, Word64 -> [Move])]
habits =
  [ ("pings, every other number skipped", \_ -> [Datagram 0 60 [(simple [Plain Ping]) { kNumber = Skip 1 }]])
  , ("the same packet again, and packets of no key", \_ -> [say [Plain Ping], Datagram 0 60 [(simple [Plain Ping]) { kNumber = Again 1 }], Forged 0])
  , ("requests, each answered", \n -> [say [Plain (Stream (4 * n) 0 "x" True), AckAll]])
  , ("requests, reset", \n -> [say [Plain (Stream (4 * n) 0 "x" False), AckAll], say [Plain (ResetStream (4 * n) 5 1), Plain (StopSending (4 * n) 5), AckAll]])
  , ("streams reset before anything came on them", \n -> [say [Plain (ResetStream (4 * n) 5 0), Plain (StopSending (4 * n) 5), AckAll]])
  , ("one stream, an octet at a time", \_ -> [say [More 0 1 False, AckAll]])
  , ("new connection IDs, the old retired, and ours", \_ -> [say [NewId True, RetireMine, AckAll]])
  , ("challenges", \n -> [say [Plain (PathChallenge (big64 n)), AckAll]])
  , ("from address to address, never answering", \n -> [Datagram (fromIntegral (n `mod` 6)) 1200 [simple [Plain Ping, AckAll]]])
  , ("from address to address, answering", \n -> [Datagram (fromIntegral (n `mod` 6)) 1200 [simple [Plain Ping, Answer 0, NewId False, AckAll]], Datagram (fromIntegral (n `mod` 6)) 1200 [simple [Answer 0, Answer 1, AckAll]]])
  , ("acknowledging all but some", \_ -> [Application Ask, say [AckHoles 2]])
  , ("acknowledging nothing", \n -> [ Application Ask | n < 1000 ] ++ [say [Plain Ping]])
  , ("limits raised, and blocked", \n -> [say [Plain (MaxData (100000000 + n)), Plain (MaxStreams Unidirectional (100 + n)), Plain (DataBlocked n), Plain (StreamsBlocked Bidirectional n), AckAll]])
  , ("key updates", \_ -> [Application Ask, Datagram 0 60 [(simple [Plain Ping, AckAll]) { kPhase = 1 }], Wait 400])
  , ("challenges from address to address, with a new ID, never answering", \n -> [Datagram (fromIntegral (n `mod` 5) + 1) 1200 [simple [Plain (PathChallenge (big64 n)), NewId False, AckAll]]])
  , ("packets of no key from other addresses, then one", \n -> [Forged (fromIntegral (n `mod` 5) + 1), say [Plain Ping, AckAll]])
  , ("from address to address, the old ID retired, and ours", \n -> [Datagram (fromIntegral (n `mod` 6)) 1200 [simple [Plain Ping, NewId True, RetireMine, AckAll]]])
  , ("from address to address in few octets, asking and answering", \n -> [Datagram (fromIntegral (n `mod` 6)) 60 [simple [Plain Ping, Plain (PathChallenge (big64 n)), Answer 0, NewId False, AckAll]]])
  , ("late packets, and challenges in them", \n -> [say [Plain Ping, AckAll], Datagram 0 60 [(simple [Plain (PathChallenge (big64 n))]) { kNumber = Again 60 }]]) ]
  where
    say fs = Datagram 0 60 [simple fs]

simple :: [Fr] -> Pkt
simple fs = Pkt Nothing 0 Next 0 0 fs [] Nothing

-- | After 6000 turns as after 3000, and no thunk in it. The records of
-- packets sent are held to 200, or it would be long before they stop
-- ('recordCap'); those of ACKs alone stop at 'S.maxForgettable'.
staysSmall :: (Word64 -> [Move]) -> Property
staysSmall habit = within 120000000 $ ioProperty $ do
  let a = Attack (Given 100000000 100000000 100 8) 1200 10 False (Just 200) Nothing []
      begun = foldl' (make a) (begin a)
        [ Datagram 0 1200 [simple [MoreCrypto 300]], Datagram 0 1200 [(simple [AckAll]) { kLevel = Just InitialSpace }, simple [AckAll, MoreCrypto 36]], say [AckAll] ]
      turns from to w = foldl' (\x n -> foldl' (make a) x (habit n ++ [Wait 5])) w [from .. to]
      say fs = Datagram 0 60 [simple fs]
      early = turns 0 2999 begun
      late = turns 3000 5999 early
  kept <- early `seq` octetsKept (wConn early)
  keptLater <- late `seq` octetsKept (wConn late)
  thunks <- thunkPaths (wConn late)
  pure $ counterexample (show (kept, keptLater)) $ conjoin
    [ wWrong late === []
    , counterexample (show (wClosed late)) $ connState (wConn late) === Confirmed
    , counterexample "grows" (keptLater <= kept + kept `div` 10)
    , take 5 thunks === [] ]
