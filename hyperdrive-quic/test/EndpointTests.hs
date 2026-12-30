{-# LANGUAGE OverloadedStrings #-}
-- | The endpoint (docs/quic-design.md, "Step 5: the endpoint", part
-- 5b): against a model with random datagrams and events, and each check
-- and number by itself. The model never parses: it is told what each
-- datagram is, and keeps plain lists.
module EndpointTests (endpointTests) where

import Data.Bits (shiftL, shiftR, (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Internal as BI
import Data.ByteString (ByteString)
import Data.List (mapAccumL, nub)
import Data.Maybe (isJust)
import Data.Word (Word16, Word64, Word8)
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Ptr (minusPtr)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Endpoint
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.Varint (encodeVarint)
import Test.QuickCheck hiding (Result)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (QuickCheckTests(..), testProperty)
import Test.Tasty (adjustOption)
import Thunks (thunkPaths)

endpointTests :: TestTree
endpointTests = testGroup "Endpoint (step 5, part 5b)"
  [ adjustOption (\(QuickCheckTests n) -> QuickCheckTests (max 2000 n)) $
      testProperty "random datagrams and events: as the model, and nothing left at the end" againstModel
  , testGroup "a datagram"
    [ testProperty "the default port rule" (once portRule)
    , testProperty "a port that is dropped is dropped before its connection is looked for" (once portFirst)
    , testProperty "a throttled port is no matter to a connection" (once throttledRoute)
    , testProperty "a short header to an ID of ours is routed at any size, never answered with a reset" (once liveNeverReset)
    , testProperty "a stateless reset's size, for every trigger" (once resetSizes)
    , testProperty "a client's reset is found under any header, and never answered" (once resetForms)
    , testProperty "one too short for a reset, or from an address with no token, is not hashed" (once notHashed)
    , testProperty "Version Negotiation echoes IDs of 255 octets, from 1200 octets, never in answer to one" (once versions)
    , testProperty "a client's first ID has 8 octets or more, with a token too" (once shortIds)
    , testProperty "its original ID routes Initials only, from its address only" (once originalId)
    , testProperty "after a Retry the first flight's route is the Retry's ID; a late first Initial is a new one, by the limits" (once afterRetry)
    ]
  , testGroup "admission"
    [ testProperty "the policy, by a table" (once policy)
    , testProperty "the default limits, reached one by one" (once defaultLimits)
    , testProperty "an IPv4 address mapped into IPv6 is the IPv4 one; a /64 is one address" (once prefixes)
    , testProperty "connections whose threads are still there count, once each" (once ownersCount)
    , testProperty "shutdown refuses, and connections go on" (once shutdown)
    ]
  , testGroup "buckets"
    [ testProperty "a flood that draws one kind of reply leaves the others theirs" (once apart)
    , testProperty "the default rates" (once defaultRates)
    , testProperty "after n tokens, the next comes when the rate gives it, not a nanosecond before" refill
    , testProperty "the greatest gap, a clock that goes back, and a rate of 0" (once bucketEdges)
    ]
  , testGroup "what is kept"
    [ testProperty "what a connection keeps of its first datagram is copied" (once copied)
    , testProperty "no thunk after connections came and went" (once noThunks)
    , testProperty "nor when nobody looked inside the outputs" (once noThunksUnforced)
    , testProperty "two connections with one reset token: the last has it, and closing the first leaves it" (once sharedToken)
    ]
  , testGroup "stand-ins (step 6, part 6b)"
    [ testProperty "a client that has not heard repeats its Initial: it draws the close, and no second connection" (once standInFirst)
    , testProperty "answers after the 1st, 2nd, 4th, 8th ... datagram, for a short one too" (once standInDoubles)
    , testProperty "three times what has come, to the octet; one that could not go is owed" (once standInLimit)
    , testProperty "draining: no answer, and no second connection" (once standInDrains)
    , testProperty "no octets for a close: no answer" (once standInEmpty)
    , testProperty "from another address: dropped, and not counted" (once standInElsewhere)
    , testProperty "the peer's reset ends its answers; from an address with no token it is nothing" (once standInReset)
    , testProperty "an answer that did not go is owed, and its octets given back" (once standInUnsent)
    , testProperty "at its end, not before, it is gone, and its ID draws a reset" (once standInEnds)
    , testProperty "10,000, and that which ends soonest goes for another, be it the new one" (once standInBound)
    , testProperty "200 past at once go 64 in a step; one not gone yet answers nothing" (once standInSweep)
    , testProperty "a closed connection's place is free at once, among the live and the handshakes" (once standInPlace)
    , testProperty "no thunk, when nobody looked inside the outputs" (once standInThunks)
    ]
  ]

------------------------------------------------------------------------
-- Datagrams

-- | What a datagram is, for 'build' and for the model.
data Shape
  = Init ByteString TokenKind Int          -- ^ destination ID, token, size
  | LongTo Word8 ByteString                -- ^ a long header's first octet, destination ID
  | ShortTo ByteString Int                 -- ^ destination ID, size
  | Reset ByteString Int                   -- ^ a client's, with this token
  | OtherVersionTo ByteString Int
  | Versions
  | NoFixedBit Int
  | Cut                                    -- ^ an Initial that ends in its header
  | Empty
  | EndingIn ByteString Shape              -- ^ its last 16 octets replaced: for a long header only
  deriving Show

data TokenKind = Absent | Good ByteString | Bad | Foreign
  deriving (Eq, Show)

tokenOctets :: TokenKind -> ByteString
tokenOctets k = case k of
  Absent -> ""
  Good odcid -> "good" <> odcid
  Bad -> "bad"
  Foreign -> "foreign"

clientScid :: ByteString
clientScid = "client"

build :: Shape -> ByteString
build shape = case shape of
  Init dcid k size -> long 0xc0 1 dcid (encodeVarint (fromIntegral (B.length t)) <> t) size
    where t = tokenOctets k
  LongTo b dcid -> long b 1 dcid "" 1200
  ShortTo dcid size -> fill size (B.cons 0x41 dcid)
  Reset t size -> fill (size - 16) "\x5a" <> t
  OtherVersionTo dcid size -> fill size (invariant 0xc0 0x0a0a0a0a dcid)
  Versions -> fill 1200 (invariant 0xc0 0 "original")
  NoFixedBit size -> fill size "\x01"
  Cut -> B.take 22 (build (Init "original" Absent 1200))
  Empty -> ""
  EndingIn t s -> let bs = build s in B.dropEnd 16 bs <> t
  where
    fill n bs = B.take n (bs <> B.replicate n 0x33)
    long b version dcid extra size =
      let h = invariant b version dcid <> extra
          len = size - B.length h - 2
      in fill size (h <> B.pack [0x40 .|. fromIntegral (len `shiftR` 8), fromIntegral len])

invariant :: Word8 -> Word64 -> ByteString -> ByteString
invariant b version dcid = B.concat
  [ B.singleton b, B.drop 4 (octets8 version)
  , B.singleton (fromIntegral (B.length dcid)), dcid
  , B.singleton (fromIntegral (B.length clientScid)), clientScid ]

octets8 :: Word64 -> ByteString
octets8 n = B.pack [ fromIntegral (n `shiftR` s) | s <- [56, 48 .. 0] ]

------------------------------------------------------------------------
-- The shell

-- | The number of IDs made, and how the next question for IDs is
-- answered.
data Shell = Shell { made :: Word64, quirk :: Quirk }

data Quirk = Straight | Collides | WrongLength | OneMore
  deriving (Eq, Show, Enum, Bounded)

ourId :: Word64 -> (ConnectionId, ResetToken)
ourId n = (ConnectionId (octets8 (0xe7 `shiftL` 56 .|. n)), ResetToken (octets8 0 <> octets8 n))

hashOf :: ByteString -> TokenHash
hashOf t = TokenHash (B.reverse t)

entropyOf :: Word64 -> ByteString
entropyOf n = "entropy" <> octets8 n

data Question = Hashed | Opened | Prepared | Made
  deriving (Eq, Show)

-- | The answer to a question, if the output is one. A quirk bends one
-- answer and is gone.
respond :: Endpoint -> Shell -> EOutput -> Maybe (Question, Shell, EInput)
respond e sh out = case out of
  EHashToken path bs -> Just (Hashed, sh, ETokenHashed path bs (hashOf (B.takeEnd 16 bs)))
  EOpenToken inc -> Just (Opened, sh, ETokenOpened inc (check (inToken inc)))
  EPrepare a -> Just (Prepared, sh', EPrepared a (Fresh i True (entropyOf (made sh'))))
    where (sh', i) = one (ids' (1 :: Int))
  EMakeIds w -> Just (Made, sh', EIdsMade w ids)
    where (sh', ids) = ids' (idsMissing w)
  _ -> Nothing
  where
    check t | Just odcid <- B.stripPrefix "good" t = RetryTokenValid (ConnectionId odcid)
            | t == "bad" = RetryTokenInvalid
            | otherwise = NoToken
    one (s, is) = (s, firstOf is)
    new n = [ ourId (made sh + k) | k <- [1 .. fromIntegral n] ]
    ids' n = case quirk sh of
      Collides | countIds (endpointCounts e) > 0 -> bent (taken : new (n - 1)) (n - 1)
      WrongLength -> bent ((ConnectionId "\xe7short", ResetToken "") : new (n - 1)) (n - 1)
      OneMore -> bent (new (n + 1)) (n + 1)
      _ -> bent (new n) n
      where bent xs k = (Shell (made sh + fromIntegral k) Straight, xs)
    -- an ID that routes now: found by asking the endpoint
    taken = firstOf [ i | k <- [made sh, made sh - 1 .. 1], let i@(ConnectionId c, _) = ourId k
                     , [o] <- [snd (endpointStep (Time 0) (EDatagram (from 50000) (build (ShortTo c 100))) e)], routes o ]
    routes o = case o of
      ERoute {} -> True
      EAnswerClose {} -> True
      EDropped c -> c `elem` [ClosedQuiet, ClosedElsewhere, ClosedLimit]
      _ -> False

-- | One input with every question it leads to answered: what was asked,
-- and the outputs at the end.
settle :: Time -> EInput -> (Endpoint, Shell) -> ((Endpoint, Shell), ([Question], [EOutput]))
settle now = go (0 :: Int)
  where
    go n input (e, sh)
      | n > 10 = error "questions without end"
      | otherwise =
          let (e', outs) = endpointStep now input e
          in case outs of
               [o] | Just (q, sh', a) <- respond e' sh o ->
                 let (st, (qs, r)) = go (n + 1) a (e', sh') in (st, (q : qs, r))
               _ -> ((e', sh), ([], outs))

------------------------------------------------------------------------
-- The model

data MConn = MConn
  { mHandle :: Int, mAddr :: Address, mFirst :: ByteString
  , mIds :: [ByteString], mHandshake :: Maybe Bool
  , mGiven :: [(Address, ByteString)]   -- ^ its client's tokens, also those another has given since
  }
  deriving Show

-- | A closed connection's: every datagram counted is kept.
data MStand = MStand
  { msConn :: MConn, msEnd :: Time
  , msClose :: Maybe (Address, ByteString)   -- ^ none: silent
  , msStart :: Int, msSizes :: [Int], msSent :: Int, msOwed :: Bool
  , msGiven :: Bool }                        -- ^ the last close given to send may still be said not to have gone

data Model = Model
  { mNext   :: Int
  , mConns  :: [MConn]
  , mStands :: [MStand]
  , mTotals :: (Int, Int, Int)               -- ^ made, pushed out, ended
  , mTokens :: [((Address, ByteString), Int)]
  , mVersions, mRetries, mResets, mRefusals, mThrottled :: (Rational, Rational)   -- ^ what is in it, and since when, in seconds
  , mShut   :: Bool }

testSettings :: EndpointSettings
testSettings = defaultEndpointSettings
  { esAdmission = AdmissionSettings
      { maxConnections = 7, retryAbove = 4, retryAbovePerPrefix = 2
      , validatedAbovePerPrefix = 2, dropAbove = 6, alwaysRetry = False }
  , esVersions = BucketSettings 3 4
  , esRetries = BucketSettings 4 5
  , esResets = BucketSettings 3 3
  , esRefusals = BucketSettings 3 2
  , esThrottled = BucketSettings 2 1
  , esStandIns = 3 }

newModel :: Model
newModel = Model 0 [] [] (0, 0, 0) [] (3, 0) (4, 0) (3, 0) (3, 0) (2, 0) False

seconds :: Time -> Rational
seconds (Time t) = fromIntegral t / 1000000000

-- | A token from a bucket of a size and a rate.
draw :: Rational -> Rational -> Time -> (Rational, Rational) -> Maybe (Rational, Rational)
draw size rate now (held, at)
  | level >= 1 = Just (level - 1, seconds now)
  | otherwise = Nothing
  where level = min size (held + rate * (seconds now - at))

-- | A datagram's fate, by what it is. The number is of the IDs made
-- when it came.
fate :: Time -> Address -> Shape -> Shell -> Model -> (Model, ([Question], [EOutput]))
fate now addr shape sh m
  | addrPort addr < 1024 = (m, ([], [EDropped PortRule]))
  | Just c <- route, [s] <- standsFor c = stood s
  | Just c <- route = (m, ([], [ERoute (ConnHandle c) path bs]))
  | hashes, Just c <- lookup (addr, B.takeEnd 16 bs) (mTokens m), [s] <- standsFor c
      = (changeStand s { msClose = Nothing } m, ([Hashed], [EDropped ClosedReset]))
  | hashes, Just c <- lookup (addr, B.takeEnd 16 bs) (mTokens m) = (m, ([Hashed], [EResetDetected (ConnHandle c)]))
  | addrPort addr == 5353 = case draw 2 1 now (mThrottled m) of
      Nothing -> (m, (asked, [EDropped ThrottledPort]))
      Just b -> rest m { mThrottled = b } shape
  | otherwise = rest m shape
  where
    path = PathInfo server addr
    bs = build shape
    hashes = B.length bs >= 21 && addr `elem` map (fst . fst) (mTokens m)
    asked = [ Hashed | hashes ]
    route = routed shape
    standsFor c = [ s | s <- mStands m, mHandle (msConn s) == c ]
    stood s = case msClose s of
      Nothing -> (m, ([], [EDropped ClosedQuiet]))
      Just (a, close)
        | a /= addr -> (m, ([], [EDropped ClosedElsewhere]))
        | not owed -> (changeStand s' m, ([], [EDropped ClosedQuiet]))
        | sent > msStart s + 3 * sum sizes -> (changeStand s' { msOwed = True } m, ([], [EDropped ClosedLimit]))
        | otherwise -> (changeStand s' { msOwed = False, msSent = sent, msGiven = True } m, ([], [EAnswerClose (ConnHandle (mHandle (msConn s))) (PathInfo server a) close]))
        where
          sizes = B.length bs : msSizes s
          s' = s { msSizes = sizes }
          sent = msSent s + B.length close
          owed = msOwed s || length sizes `elem` takeWhile (<= 1000) (iterate (* 2) 1)
    routed s = case s of
      ShortTo d _ -> byId d
      LongTo _ d -> byId d
      Init d _ _ | Just c <- byId d -> Just c
                 | otherwise -> pick [ mHandle c | c <- everyone m, mAddr c == addr, mFirst c == d ]
      EndingIn _ s' -> routed s'
      _ -> Nothing
    byId d = pick [ mHandle c | c <- everyone m, d `elem` mIds c ]
    pick xs = case xs of { x : _ -> Just x; [] -> Nothing }
    rest m1 s = case s of
      Empty -> gone NotQuic
      NoFixedBit _ -> gone NotQuic
      Cut -> gone NotQuic
      Versions -> gone StrayVersionNegotiation
      EndingIn _ s' -> rest m1 s'
      ShortTo d size -> resetFor size d
      Reset _ size -> resetFor size (B.take 8 (B.drop 1 bs))
      OtherVersionTo d size
        | size < 1200 -> gone ShortUnknownVersion
        | otherwise -> negotiated (ReplyVersions 0x0a0a0a0a d clientScid)
      LongTo _ _ -> gone NoConnection
      Init d k size
        | size < 1200 -> gone ShortInitial
        | B.length d < 8 -> gone ShortConnectionId
        | inProgress >= 6 -> gone HandshakesFull
        | mShut m1 || length (mConns m1) >= 7 -> refused [] (ReplyRefuse bs connectionRefused)
        | otherwise -> case k of
            Good o | ofPrefix True >= 2 -> refused [Opened] (ReplyRefuse bs connectionRefused)
                   | otherwise -> start [Opened] d (Just o)
            Bad -> refused [Opened] (ReplyRefuse bs invalidToken)
            _ | inProgress >= 4 || ofPrefix False >= 2 ->
                  also [ Opened | k == Foreign ] (retried (ReplyRetry (ConnectionId d) (ConnectionId clientScid)))
              | otherwise -> start [ Opened | k == Foreign ] d Nothing
      where
        gone cause = (m1, (asked, [EDropped cause]))
        also qs (m', (q, o)) = (m', (q ++ qs, o))
        negotiated r = case draw 3 4 now (mVersions m1) of
          Nothing -> gone BucketEmpty
          Just b -> (m1 { mVersions = b }, (asked, [ESend path r]))
        retried r = case draw 4 5 now (mRetries m1) of
          Nothing -> gone BucketEmpty
          Just b -> (m1 { mRetries = b }, (asked, [ESend path r]))
        refused qs r = also qs $ case draw 3 2 now (mRefusals m1) of
          Nothing -> gone BucketEmpty
          Just b -> (m1 { mRefusals = b }, (asked, [ESend path r]))
        resetFor size d
          | size < 22 = gone NoConnection
          | otherwise = case draw 3 3 now (mResets m1) of
              Nothing -> gone BucketEmpty
              Just b -> (m1 { mResets = b }, (asked, [ESend path (ReplyReset (ConnectionId d) (if size <= 43 then size - 1 else 42))]))
        inProgress = length [ () | c <- mConns m1, isJust (mHandshake c) ]
        ofPrefix v = length [ () | c <- mConns m1, mHandshake c == Just v, samePrefix (mAddr c) addr ]
        start qs d o =
          let twice = quirk sh `elem` [WrongLength, Collides] && (quirk sh == WrongLength || any (not . null . mIds) (everyone m1))
              n = made sh + 1
              h = mNext m1
              conn = MConn h addr d [cidOf n] (Just (isJust o)) []
          in ( m1 { mNext = h + 1, mConns = conn : mConns m1 }
             , ( asked ++ qs ++ [ Prepared | twice ] ++ [Prepared]
               , [ EAccepted (ConnHandle h) NewConn
                     { ncPath = path, ncOurId = ourId n
                     , ncOriginalDcid = ConnectionId (maybe d id o)
                     , ncRetryScid = ConnectionId d <$ o
                     , ncClientScid = ConnectionId clientScid
                     , ncValidated = isJust o, ncSpin = True
                     , ncEntropy = entropyOf (madeAfter n) } bs ] ) )
        madeAfter n = if quirk sh == OneMore then n + 1 else n

-- | The connections that are routed, the closed ones among them.
everyone :: Model -> [MConn]
everyone m = mConns m ++ map msConn (mStands m)

changeStand :: MStand -> Model -> Model
changeStand s m = m { mStands = [ if mHandle (msConn x) == mHandle (msConn s) then s else x | x <- mStands m ] }

-- | Without the stand-ins of these handles, and their clients' tokens.
withoutStands :: [Int] -> Model -> Model
withoutStands hs m = m
  { mStands = [ s | s <- mStands m, mHandle (msConn s) `notElem` hs ]
  , mTokens = [ x | x <- mTokens m, snd x `notElem` hs ] }

-- | Without those whose time is past, as at the start of every step.
expired :: Time -> Model -> Model
expired now m = (withoutStands past m) { mTotals = (a, b, c + length past) }
  where
    past = [ mHandle (msConn s) | s <- mStands m, msEnd s <= now ]
    (a, b, c) = mTotals m

-- | One in a connection's place; a fourth, and that which ends soonest goes.
standIn :: MStand -> Model -> Model
standIn s m
  | length (mStands m1) > 3 = (withoutStands [soonest] m1) { mTotals = (a + 1, b + 1, c) }
  | otherwise = m1 { mTotals = (a + 1, b, c) }
  where
    (a, b, c) = mTotals m
    m1 = m { mConns = [ x | x <- mConns m, mHandle x /= mHandle (msConn s) ], mStands = s : mStands m }
    soonest = snd (minimum [ (msEnd x, mHandle (msConn x)) | x <- mStands m1 ])

cidOf :: Word64 -> ByteString
cidOf n = let (ConnectionId c, _) = ourId n in c

samePrefix :: Address -> Address -> Bool
samePrefix a b = key a == key b
  where
    key x = case addrIP x of
      IPv4 v -> Left (fromIntegral v :: Word64)
      IPv6 0 lo | lo >= 0xffff00000000, lo <= 0xffffffffffff -> Left (lo - 0xffff00000000)
      IPv6 hi _ -> Right hi

------------------------------------------------------------------------
-- Random scenarios

data Op
  = Arrive Int Aim Quirk
  | Wait Int                               -- ^ tenths of a second
  | Completed Int
  | Close Int
  | WeClose Int (Maybe Int) Int (Maybe Int) Int
                                           -- ^ the address, if not its first; for how long; what may go; whether it
                                           --   went; its size
  | PeerCloses Int Int
  | Unsent Int
  | Late Int Int                           -- ^ an event from a connection that has closed
  | Want Int Int Quirk
  | Retire Int Int Int                     -- ^ by one connection, an ID of another's
  | Token Int Int Int Bool                 -- ^ connection, address, token
  | Shut
  | Oversized Int
  deriving Show

-- | A datagram, with connections by number: those there are, taken in
-- turn.
data Aim = Plain Shape | AtId Int Int Bool Int | AtOldId Word64 Int | AtFirst Int TokenKind
         | AtStand Int Int Bool Int | AtStandFirst Int TokenKind   -- ^ from its address, for one of two
  deriving Show

addresses :: [Address]
addresses =
  [ Address (IPv4 0x0a000001) 50000
  , Address (IPv4 0x0a000001) 50001
  , Address (IPv6 0 0xffff0a000001) 50000
  , Address (IPv6 0x20010db800000001 1) 50000
  , Address (IPv6 0x20010db800000001 2) 50000
  , Address (IPv6 0x20010db800000002 1) 5353
  , Address (IPv4 0x0a000002) 5353
  , Address (IPv4 0x0a000003) 443 ]

server :: Address
server = Address (IPv4 0x7f000001) 4433

clientTokens :: [ByteString]
clientTokens = [tokenA, tokenB, BC.replicate 16 'c']

tokenA, tokenB :: ByteString
tokenA = BC.replicate 16 'a'
tokenB = BC.replicate 16 'b'

firstOf :: [a] -> a
firstOf xs = case xs of { x : _ -> x; [] -> error "firstOf: none" }

instance Arbitrary Op where
  arbitrary = frequency
    [ (20, Arrive <$> choose (0, length addresses - 1) <*> aim <*> aQuirk)
    , (3, Wait <$> frequency [(4, choose (1, 6)), (1, choose (7, 50))])
    , (3, Completed <$> small)
    , (1, Close <$> small)
    , (3, WeClose <$> small <*> frequency [(3, pure Nothing), (1, Just <$> choose (0, length addresses - 1))] <*> choose (1, 40)
            <*> oneof [pure Nothing, Just <$> elements [0, 30, 1200, 3600]] <*> elements [30, 200, 1200])
    , (1, PeerCloses <$> small <*> choose (1, 40))
    , (1, Unsent <$> small)
    , (1, Late <$> small <*> choose (0, 6))
    , (3, Want <$> small <*> choose (0, 4) <*> aQuirk)
    , (3, Retire <$> small <*> small <*> small)
    , (4, Token <$> small <*> choose (0, length addresses - 1) <*> choose (0, 2) <*> frequency [(3, pure True), (1, pure False)])
    , (1, Oversized <$> choose (0, length addresses - 1)) ]
    where
      small = choose (0, 8)
      aQuirk = frequency [(6, pure Straight), (1, elements [minBound ..])]
      aim = frequency
        [ (10, Plain <$> initial)
        , (4, AtId <$> small <*> small <*> arbitrary <*> shortSize)
        , (2, AtOldId <$> choose (1, 12) <*> shortSize)
        , (2, AtFirst <$> small <*> kind)
        , (9, AtStand <$> small <*> small <*> arbitrary <*> shortSize)
        , (2, AtStandFirst <$> small <*> kind)
        , (8, Plain <$> other) ]
      kind = frequency [(5, pure Absent), (3, Good <$> elements ["original", "another-one"]), (1, pure Bad), (1, pure Foreign)]
      initial = Init <$> firstId <*> kind <*> frequency [(8, pure 1200), (1, pure 1199), (1, pure 1400)]
      firstId = frequency [(9, (\n -> "client-" <> BC.pack (show n)) <$> choose (1 :: Int, 9)), (1, elements ["seven-7", "", "twenty-octets-of-one"])]
      shortSize = elements [9, 21, 22, 28, 29, 43, 44, 45, 1200]
      token = elements clientTokens
      long = oneof
        [ LongTo <$> elements [0xd0, 0xe0, 0xf0] <*> firstId
        , OtherVersionTo <$> elements ["", "client-1", B.replicate 255 7] <*> elements [600, 1199, 1200]
        , initial, pure Versions ]
      other = oneof
        [ Reset <$> token <*> elements [21, 22, 40, 100]
        , EndingIn <$> token <*> long
        , long
        , ShortTo "nobody's" <$> shortSize
        , NoFixedBit <$> elements [1, 21, 60]
        , pure Cut
        , pure Empty ]
  shrink op = case op of
    Arrive a i q | q /= Straight -> [Arrive a i Straight]
    Want i n q | q /= Straight -> [Want i n Straight]
    _ -> []

newtype Scenario = Scenario [Op]
  deriving Show

instance Arbitrary Scenario where
  arbitrary = do
    n <- choose (1, 120)
    ops <- vectorOf n arbitrary
    -- a shutdown in one of four, somewhere in its second half
    shut <- choose (0, 3 :: Int)
    at <- choose (n `div` 2, n)
    pure (Scenario (if shut == 0 then take at ops ++ [Shut] ++ drop at ops else ops))
  shrink (Scenario ops) = Scenario <$> shrinkList shrink ops

-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
-- # A server MUST discard an Initial packet that is carried in a UDP
-- # datagram with a payload that is smaller than the smallest allowed
-- # maximum datagram size of 1200 bytes.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.2
-- # Servers MUST drop incoming packets under all other circumstances.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.3
-- # When a server receives an Initial packet with an address validation
-- # token, it MUST attempt to validate the token, unless it has already
-- # completed address validation.
againstModel :: Scenario -> Property
againstModel (Scenario ops) =
  tabulate "outcome" (concatMap names results) $
  conjoin (zipWith same [0 :: Int ..] results) .&&. left === EndpointCounts 0 0 0 0 0 0 0 0
  where
    start = (Time 0, (newEndpoint testSettings (Time 0), Shell 0 Straight), newModel)
    ((end, st, model), results) = mapAccumL run start ops
    same i (op, got, want, counts, counts') =
      counterexample ("step " ++ show i ++ ": " ++ show op) (got === want .&&. counts === counts')
    -- the last a step that changes nothing, when every stand-in's time is past
    left = endpointCounts (fst (foldl' (\s (t, h) -> fst (settle t (EConnClosed (ConnHandle h)) s)) st
      ([ (end, mHandle c) | c <- mConns model ] ++ [(let Time t = end in Time (t + 10000000000), 999)])))
    names (_, (_, outs), _, _, _) = map (firstOf . words . show) outs ++ [ show c | EDropped c <- outs ]

type Counts = (EndpointCounts, StandInTotals)

type Result = (Op, ([Question], [EOutput]), ([Question], [EOutput]), Counts, Counts)

run :: (Time, (Endpoint, Shell), Model) -> Op -> ((Time, (Endpoint, Shell), Model), Result)
run (now@(Time t), st@(e, sh), m0) op = case op of
  Arrive a i q ->
    let addr = case i of
          AtStand s _ _ _ | even a, Just x <- stand s, Just (home, _) <- msClose x -> home
          AtStandFirst s _ | even a, Just x <- stand s -> mAddr (msConn x)
          _ -> addresses !! a
        shape = aimed i
        sh' = sh { quirk = q }
        (m', want) = fate now addr shape sh' m
    in step now (e, sh') (EDatagram (PathInfo server addr) (build shape)) m' want
  Wait n -> let now' = Time (t + fromIntegral n * 100000000)
            in ((now', st, m0), (op, ([], []), ([], []), (endpointCounts e, standInTotals e), counted m0))
  Completed i -> event (at i) EHandshakeCompleted (\c -> change c { mHandshake = Nothing })
  Close i -> event (at i) EConnClosed
    (\c -> m { mConns = [ x | x <- mConns m, mHandle x /= mHandle c ]
             , mTokens = [ x | x <- mTokens m, snd x /= mHandle c ] })
  WeClose i a lasts left size ->
    let to c = maybe (mAddr c) (addresses !!) a
        close = BC.replicate size 'x'
    in event' (at i) (\h c -> EConnClosing h (HandOver (ending lasts) (PathInfo server (to c)) (maybe maxBound id left) close))
         (\c -> standIn (MStand c { mHandshake = Nothing } (ending lasts) (Just (to c, close)) (maybe 0 id left) [] 0 False True) m)
  PeerCloses i lasts -> event (at i) (\h -> EConnDraining h (ending lasts))
    (\c -> standIn (MStand c { mHandshake = Nothing } (ending lasts) Nothing 0 [] 0 False False) m)
  Unsent i -> step now st (ECloseUnsent (ConnHandle (maybe 999 (mHandle . msConn) (stand i))))
    (case stand i of
       Just s | Just (_, close) <- msClose s, msGiven s -> changeStand s { msSent = msSent s - B.length close, msOwed = True, msGiven = False } m
       _ -> m) ([], [])
  Late i k ->
    let h = ConnHandle (maybe 999 (mHandle . msConn) (stand i))
        its = maybe (cidOf 999) (\s -> firstOf (mIds (msConn s) ++ [cidOf 999])) (stand i)
    in step now st ([ EHandshakeCompleted h, EConnClosed h, EWantIds h 2, ERetireId h (ConnectionId its)
                    , EPeerToken h (addresses !! 0) (hashOf tokenA) True, EConnDraining h (ending 50)
                    , EConnClosing h (HandOver (ending 50) (from 50000) maxBound "late") ] !! k) m ([], [])
  Want i n q ->
    let ids = [ made sh + k | k <- [1 .. fromIntegral n] ]
        sh' = sh { quirk = q }
        h = maybe 999 mHandle (at i)
        want = case at i of
          Nothing -> ([], [])
          -- a bent answer has one good ID fewer, unless none was asked for
          Just _ -> ( if q == WrongLength || (q == Collides && any (not . null . mIds) (everyone m))
                        then (if n == 0 then [Made] else [Made, Made]) else [Made]
                    , [EGiveIds (ConnHandle h) (map ourId ids)] )
    in if n == 0 && q /= Straight
         then run (now, st, m0) (Want i n Straight)
         else step now (e, sh') (EWantIds (ConnHandle h) n)
                (maybe m (\c -> change c { mIds = mIds c ++ map cidOf ids }) (at i)) want
  Retire i j k ->
    let theirs = maybe [] mIds (at j)
        cid = if null theirs then cidOf 999 else theirs !! (k `mod` length theirs)
    in event (at i) (\h -> ERetireId h (ConnectionId cid)) (\c -> change c { mIds = filter (/= cid) (mIds c) })
  Token i a k True ->
    let key = (addresses !! a, clientTokens !! k)
    in event (at i) (\h -> EPeerToken h (fst key) (hashOf (snd key)) True)
         (\c -> (change c { mGiven = key : filter (/= key) (mGiven c) })
                  { mTokens = (key, mHandle c) : filter ((/= key) . fst) (mTokens m) })
  Token i a k False ->
    let key = (addresses !! a, clientTokens !! k)
    in event (at i) (\h -> EPeerToken h (fst key) (hashOf (snd key)) False)
         (\c -> (change c { mGiven = filter (/= key) (mGiven c) })
                  { mTokens = filter (/= (key, mHandle c)) (mTokens m) })
  Shut -> step now st EShutdown m { mShut = True } ([], [])
  Oversized a -> step now st (ETruncated (PathInfo server (addresses !! a))) m ([], [EDropped TruncatedDatagram])
  where
    m = expired now m0
    at i = case mConns m of { [] -> Nothing; cs -> Just (cs !! (i `mod` length cs)) }
    stand i = case mStands m of { [] -> Nothing; ss -> Just (ss !! (i `mod` length ss)) }
    ending lasts = Time (t + fromIntegral (lasts :: Int) * 100000000)
    change c = m { mConns = [ if mHandle x == mHandle c then c else x | x <- mConns m ] }
    -- one for a connection that never was, when there are none
    event c input = event' c (\h _ -> input h)
    event' c input f = step now st (maybe (EConnClosed (ConnHandle 999)) (\x -> input (ConnHandle (mHandle x)) x) c) (maybe m f c) ([], [])
    step now' s input m' want =
      let (s', got) = settle now' input s
      in ((now', s', m'), (op, got, want, (endpointCounts (fst s'), standInTotals (fst s')), counted m'))
    aimed i = case i of
      Plain s -> s
      AtId c k isShort size -> case at c of
        Just x | not (null (mIds x)) ->
          let d = mIds x !! (k `mod` length (mIds x))
          in if isShort then ShortTo d size else if even k then LongTo 0xe0 d else Init d Absent 1200
        _ -> ShortTo "nobody's" size
      AtOldId n size -> ShortTo (cidOf n) size
      AtStand s k isShort size -> case stand s of
        Just x | not (null (mIds (msConn x))) ->
          let ids = mIds (msConn x)
              d = ids !! (k `mod` length ids)
          in if isShort then ShortTo d size else if even k then LongTo 0xe0 d else Init d Absent 1200
        _ -> ShortTo "nobody's" size
      AtStandFirst s k -> maybe (Init "client-1" k 1200) (\x -> Init (mFirst (msConn x)) k 1200) (stand s)
      AtFirst c k -> maybe (Init "client-1" k 1200) (\x -> Init (mFirst x) k 1200) (at c)

counted :: Model -> Counts
counted m = (\c -> (c, let (a, b, z) = mTotals m in StandInTotals a b z)) EndpointCounts
  { countConnections = length (mConns m)
  , countIds = length (concatMap mIds (everyone m))
  , countFirst = length (everyone m)
  , countTokens = length (nub (map (fst . fst) (mTokens m)))
  , countHandshakes = length progressing
  , countPrefixes = length (firsts progressing)
  , countKept = sum [ length (mIds c) + length (mGiven c) | c <- everyone m ]
  , countStandIns = length (mStands m) }
  where
    progressing = [ mAddr c | c <- mConns m, isJust (mHandshake c) ]
    firsts xs = case xs of { [] -> []; a : as -> a : firsts (filter (not . samePrefix a) as) }

------------------------------------------------------------------------
-- By hand

from :: Word16 -> PathInfo
from port = PathInfo server (Address (IPv4 0x0a000001) port)

fromHost :: Word64 -> PathInfo
fromHost n = PathInfo server (Address (IPv4 (fromIntegral n)) 50000)

type World = (Endpoint, Shell)

world :: EndpointSettings -> World
world s = (newEndpoint s (Time 0), Shell 0 Straight)

sendTo :: Time -> PathInfo -> Shape -> World -> (World, [EOutput])
sendTo now path shape w = snd <$> settle now (EDatagram path (build shape)) w

tell :: EInput -> World -> World
tell input w = fst (settle (Time 0) input w)

-- | The last of several inputs' outcome.
outcome :: Time -> PathInfo -> Shape -> World -> [EOutput]
outcome now path shape = snd . sendTo now path shape

hello :: ByteString -> Shape
hello d = Init d Absent 1200

-- | One connection, from 'from' 50000 with the ID "original".
connected :: World
connected = fst (sendTo (Time 0) (from 50000) (hello "original") (world defaultEndpointSettings))

connection :: ConnHandle
connection = ConnHandle 0

portRule :: Property
portRule = [ (p, defaultPortRule p) | p <- [0 .. maxBound], defaultPortRule p /= PortAllow ]
  === [ (p, PortDrop) | p <- [0 .. 1023] ] ++ [ (p, PortThrottle) | p <- [1900, 3702, 5353, 5355, 11211] ]

portFirst :: Property
portFirst = conjoin
  [ outcome (Time 0) (from 443) (ShortTo (cidOf 1) 100) connected === [EDropped PortRule]
  , outcome (Time 0) (from 443) (hello "client-1") connected === [EDropped PortRule] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-21.5.6
-- # Endpoints MAY
-- # choose to avoid sending datagrams to these ports or not send
-- # datagrams that match these patterns prior to validating the
-- # destination address.
throttledRoute :: Property
throttledRoute = conjoin
  [ counterexample "throttled when for no connection" $
      (nobody, drop 10 (take 11 fates)) === (10, [[EDropped ThrottledPort]])
  , outcome (Time 0) (from 5353) (ShortTo (cidOf 1) 100) empty === [ERoute connection (from 5353) (build (ShortTo (cidOf 1) 100))] ]
  where
    (empty, fates) = mapAccumL (\w _ -> sendTo (Time 0) (from 5353) (NoFixedBit 50) w) connected [1 :: Int .. 12]
    nobody = length (takeWhile (== [EDropped NotQuic]) fates)

-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2
-- # If
-- # the packet has a non-zero-length Destination Connection ID
-- # corresponding to an existing connection, QUIC processes that packet
-- # accordingly.
liveNeverReset :: Property
liveNeverReset = conjoin
  [ counterexample (show size) $
      outcome (Time 0) (from port) (ShortTo (cidOf 1) size) connected === [ERoute connection (from port) (build (ShortTo (cidOf 1) size))]
  | size <- [9 .. 60], port <- [50000, 40000] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3
-- # An
-- # endpoint that sends a Stateless Reset in response to a packet that is
-- # 43 bytes or shorter SHOULD send a Stateless Reset that is one byte
-- # shorter than the packet it responds to.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3
-- # An endpoint MUST NOT send a Stateless Reset that is three times or
-- # more larger than the packet it receives to avoid being used for
-- # amplification.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.3
-- # An endpoint MUST ensure that every Stateless Reset that it sends is
-- # smaller than the packet that triggered it, unless it maintains state
-- # sufficient to prevent looping.
resetSizes :: Property
resetSizes = conjoin
  [ counterexample (show size) $ outcome (Time 0) (from 50000) (ShortTo "nobody's" size) connected ===
      if size < 22 then [EDropped NoConnection]
      else [ESend (from 50000) (ReplyReset (ConnectionId "nobody's") (if size < 43 then size - 1 else 42))]
  | size <- [9 .. 100] ++ [1200, 1500] ]

withToken :: World
withToken = tell (EPeerToken connection (pathRemote (from 50000)) (hashOf tokenA) True) connected

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # However, the comparison MUST be performed
-- # when the first packet in an incoming datagram either cannot be
-- # associated with a connection or cannot be decrypted.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3
-- # However, endpoints MUST treat any packet ending in a
-- # valid stateless reset token as a Stateless Reset, as other QUIC
-- # versions might allow the use of a long header.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # An endpoint MUST NOT check for any stateless reset tokens associated
-- # with connection IDs it has not used or for connection IDs that have
-- # been retired.
resetForms :: Property
resetForms = conjoin
  [ conjoin [ counterexample (show s) (outcome (Time 0) (from 50000) s withToken === [EResetDetected connection])
            | s <- shapes ]
  , counterexample "from another port" $
      outcome (Time 0) (from 50001) (Reset t 40) withToken =/= [EResetDetected connection]
  , counterexample "another token" $
      outcome (Time 0) (from 50000) (Reset tokenB 21) withToken === [EDropped NoConnection]
  , counterexample "no longer in use" $
      outcome (Time 0) (from 50000) (Reset t 21)
        (tell (EPeerToken connection (pathRemote (from 50000)) (hashOf t) False) withToken) === [EDropped NoConnection] ]
  where
    t = tokenA
    shapes = [ Reset t n | n <- [21 .. 50] ] ++ map (EndingIn t)
      [ hello "client-1", LongTo 0xe0 "client-1", LongTo 0xd0 "client-1", OtherVersionTo "client-1" 1200
      , OtherVersionTo "client-1" 100, Versions, NoFixedBit 40, Cut ]

notHashed :: Property
notHashed = conjoin
  [ asks (from 50000) (NoFixedBit 20) === []
  , asks (from 50000) (NoFixedBit 21) === [Hashed]
  , asks (from 50001) (NoFixedBit 21) === []
  , counterexample "a routed one" $ asks (from 50000) (ShortTo (cidOf 1) 100) === [] ]
  where asks path s = fst (snd (settle (Time 0) (EDatagram path (build s)) withToken))

-- = https://www.rfc-editor.org/rfc/rfc9000#section-6.1
-- # An endpoint MUST NOT send a Version Negotiation packet
-- # in response to receiving a Version Negotiation packet.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.2
-- # Servers MUST drop smaller packets that specify unsupported versions.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.2
-- # If a server receives a packet that indicates an unsupported version
-- # and if the packet is large enough to initiate a new connection for
-- # any supported version, the server SHOULD send a Version Negotiation
-- # packet as described in Section 6.1.
versions :: Property
versions = conjoin
  [ outcome (Time 0) (from 50000) (OtherVersionTo big 1200) connected === [ESend (from 50000) (ReplyVersions 0x0a0a0a0a big clientScid)]
  , outcome (Time 0) (from 50000) (OtherVersionTo big 1199) connected === [EDropped ShortUnknownVersion]
  , counterexample "even to an ID of ours" $
      outcome (Time 0) (from 50000) (OtherVersionTo (cidOf 1) 1200) connected === [ESend (from 50000) (ReplyVersions 0x0a0a0a0a (cidOf 1) clientScid)]
  , outcome (Time 0) (from 50000) Versions connected === [EDropped StrayVersionNegotiation] ]
  where big = B.pack [0 .. 254]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.2
-- # This Destination Connection ID MUST be at least 8 bytes in
-- # length.
shortIds :: Property
shortIds = conjoin
  [ counterexample (show (d, k)) $ outcome (Time 0) (from 50000) (Init d k 1200) (world defaultEndpointSettings) === [EDropped ShortConnectionId]
  | n <- [0 .. 7], let d = B.replicate n 7, k <- [Absent, Good "original", Bad] ]
  .&&. isAccept (outcome (Time 0) (from 50000) (hello (B.replicate 8 7)) (world defaultEndpointSettings))

isAccept :: [EOutput] -> Bool
isAccept outs = case outs of { [EAccepted {}] -> True; _ -> False }

-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.2
-- # Clients are not able to send Handshake packets prior to
-- # receiving a server response, so servers SHOULD ignore any such
-- # packets.
originalId :: Property
originalId = conjoin
  [ outcome (Time 0) (from 50000) (hello "original") connected === [ERoute connection (from 50000) (build (hello "original"))]
  , counterexample "0-RTT" $ outcome (Time 0) (from 50000) (LongTo 0xd0 "original") connected === [EDropped NoConnection]
  , counterexample "Handshake" $ outcome (Time 0) (from 50000) (LongTo 0xe0 "original") connected === [EDropped NoConnection]
  , counterexample "1-RTT" $ outcome (Time 0) (from 50000) (ShortTo "original" 21) connected === [EDropped NoConnection]
  , counterexample "another port" $ property (isAccept (outcome (Time 0) (from 50001) (hello "original") connected))
  , counterexample "once it has closed" $ property (isAccept (outcome (Time 0) (from 50000) (hello "original") (tell (EConnClosed connection) connected)))
  , counterexample "after the handshake" $
      outcome (Time 0) (from 50000) (hello "original") (tell (EHandshakeCompleted connection) connected)
        === [ERoute connection (from 50000) (build (hello "original"))] ]

afterRetry :: Property
afterRetry = conjoin
  [ outs1 === [ESend (from 50000) (ReplyRetry (ConnectionId "original") (ConnectionId clientScid))]
  , case outs2 of
      [EAccepted h nc bs] -> conjoin
        [ h === connection, bs === build second
        , ncOriginalDcid nc === ConnectionId "original", ncRetryScid nc === Just (ConnectionId "retry-id")
        , ncValidated nc === True, ncOurId nc === ourId 1 ]
      other -> counterexample (show other) False
  , outcome (Time 0) (from 50000) second w2 === [ERoute connection (from 50000) (build second)]
  , outcome (Time 0) (from 50000) (hello "original") w2 === outs1
  , counterexample "a late first Initial, the limits relaxed" $ property (isAccept (outcome (Time 0) (from 50000) (hello "original") relaxed))
  , counterexample "the setting off" $ property (isAccept (outcome (Time 0) (from 50000) (hello "original") (world defaultEndpointSettings))) ]
  where
    always = defaultEndpointSettings { esAdmission = defaultAdmissionSettings { alwaysRetry = True } }
    second = Init "retry-id" (Good "original") 1200
    -- the tenth other handshake draws the Retry, and is over when its token comes
    (ten, _) = mapAccumL (\w n -> sendTo (Time 0) (from 50000) (hello ("client-" <> octets8 n)) w) (world defaultEndpointSettings) [1 .. 10]
    relaxed = fst (sendTo (Time 0) (from 50000) second (tell (EHandshakeCompleted connection)
      (fst (sendTo (Time 0) (from 50000) (hello "original") ten))))
    (w1, outs1) = sendTo (Time 0) (from 50000) (hello "original") (world always)
    (w2, outs2) = sendTo (Time 0) (from 50000) second w1

-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.2
-- # In response to processing an Initial packet containing a token that
-- # was provided in a Retry packet, a server cannot send another Retry
-- # packet; it can only refuse the connection or permit it to proceed.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.2
-- # Instead, the
-- # server SHOULD immediately close (Section 10.2) the connection with an
-- # INVALID_TOKEN error.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.3
-- # If the token is invalid, then the
-- # server SHOULD proceed as if the client did not have a validated
-- # address, including potentially sending a Retry packet.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.1.3
-- # If the validation succeeds, the server SHOULD then allow
-- # the handshake to proceed.
policy :: Property
policy = conjoin
  [ counterexample "unread" $ map (admitUnread s) [ok, ok { handshakesInProgress = 999 }, ok { handshakesInProgress = 1000 }
      , ok { liveConnections = 9999 }, ok { liveConnections = 10000 }, ok { shuttingDown = True }
      , ok { handshakesInProgress = 1000, shuttingDown = True }]
      === [Nothing, Nothing, Just Drop, Nothing, Just Reject, Just Reject, Just Drop]
  , counterexample "no token" $ map (\st -> admit s st NoToken) [ok, ok { handshakesInProgress = 99 }, ok { handshakesInProgress = 100 }
      , ok { handshakesForPrefix = 9 }, ok { handshakesForPrefix = 10 }, ok { validatedForPrefix = 99 }]
      === [Accept, Accept, SendRetry, Accept, SendRetry, Accept]
  , counterexample "forced" $ admit s { alwaysRetry = True } ok NoToken === SendRetry
  , counterexample "a valid token never draws a Retry" $
      [ admit s { alwaysRetry = a } (AdmissionState 5000 n p v False) (RetryTokenValid (ConnectionId "original"))
      | a <- [False, True], n <- [0, 999], p <- [0, 500], v <- [99, 100] ]
      === concat (replicate 8 [Accept, Reject])
  , counterexample "a bad one" $
      [ admit s { alwaysRetry = a } (AdmissionState 5000 n 500 v False) RetryTokenInvalid | a <- [False, True], n <- [0, 999], v <- [0, 100] ]
      === replicate 8 CloseInvalidToken ]
  where
    s = defaultAdmissionSettings
    ok = AdmissionState 0 0 0 0 False

-- | Connections from as many addresses, with or without a token.
crowd :: Bool -> [Word64] -> World -> (World, [[EOutput]])
crowd valid hosts w0 = mapAccumL (\w n -> sendTo (Time 0) (fromHost n) (Init "client-1" (if valid then Good "original" else Absent) 1200) w) w0 hosts

defaultLimits :: Property
defaultLimits = conjoin
  [ counterexample "Retry above 100" $ map kindOf open === replicate 100 "accepted" ++ ["retry"]
  , counterexample "dropped above 1000" $ map kindOf validated === replicate 1000 "accepted" ++ ["dropped"]
  , counterexample "refused above 10,000" $ map kindOf many === replicate 10000 "accepted" ++ ["refused"]
  , counterexample "one of an address's done lets another in" $
      map kindOf perAddress === replicate 10 "accepted" ++ ["retry", "accepted"]
  , counterexample "validated ones are apart, up to 100" $
      map kindOf perAddressValid === replicate 100 "accepted" ++ ["refused"] ]
  where
    w = world defaultEndpointSettings
    (_, open) = crowd False [1 .. 101] w
    (_, validated) = crowd True [1 .. 1001] w
    (_, many) = mapAccumL (\v n -> let (v', o) = crowd True [n] v in (tell (EHandshakeCompleted (ConnHandle (fromIntegral n - 1))) v', firstOf o)) w [1 .. 10001]
    oneAddress k n = Init ("client-" <> octets8 n) k 1200
    (full, first11) = mapAccumL (\v n -> sendTo (Time 0) (from 50000) (oneAddress Absent n) v) w [1 .. 11]
    perAddress = first11 ++ [outcome (Time 0) (from 50000) (oneAddress Absent 12) (tell (EHandshakeCompleted (ConnHandle 3)) full)]
    (_, perAddressValid) = mapAccumL (\v n -> sendTo (Time 0) (from 50000) (oneAddress (Good "original") n) v) full [101 .. 201]

kindOf :: [EOutput] -> String
kindOf outs = case outs of
  [EAccepted {}] -> "accepted"
  [ESend _ (ReplyRetry _ _)] -> "retry"
  [ESend _ (ReplyRefuse _ e)] | e == connectionRefused -> "refused"
  [EDropped HandshakesFull] -> "dropped"
  other -> show other

prefixes :: Property
prefixes = conjoin
  [ kinds [IPv4 0x0a000001, IPv6 0 0xffff0a000001] === replicate 10 "accepted" ++ ["retry"]
  , kinds [IPv6 7 1, IPv6 7 2, IPv6 7 maxBound] === replicate 10 "accepted" ++ ["retry"]
  , kinds [IPv6 7 1, IPv6 8 1] === replicate 11 "accepted"
  , counterexample "not mapped" $ kinds [IPv4 0x0a000001, IPv6 0 0x0a000001] === replicate 11 "accepted"
  , counterexample "not mapped" $ kinds [IPv4 0x0a000001, IPv6 1 0xffff0a000001] === replicate 11 "accepted" ]
  where
    kinds ips = map kindOf (snd (mapAccumL (\w (ip, n) -> sendTo (Time 0) (PathInfo server (Address ip 50000)) (Init ("client-" <> octets8 n) Absent 1200) w)
      (world defaultEndpointSettings) (zip (cycle ips) [1 .. 11])))

ownersCount :: Property
ownersCount = map (\n -> kindOf (snd (one (tell (EOwners n) connected)))) [0, 9999, 10000] === ["accepted", "accepted", "refused"]
  .&&. counterexample "fewer again" (kindOf (snd (one (tell (EOwners 3) (tell (EOwners 10000) connected)))) === "accepted")
  where one = sendTo (Time 0) (from 50001) (hello "client-1")

-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.2.2
-- # If a server refuses to accept a new connection, it SHOULD send an
-- # Initial packet containing a CONNECTION_CLOSE frame with error code
-- # CONNECTION_REFUSED.
shutdown :: Property
shutdown = conjoin
  [ map kindOf refusals === replicate 100 "refused" ++ [show [EDropped BucketEmpty]]
  , counterexample "its token is not opened" $ fst (snd (settle (Time 0) (EDatagram (from 50001) (build (Init "client-1" Bad 1200))) down)) === []
  , outcome (Time 0) (from 50000) (ShortTo (cidOf 1) 100) down === [ERoute connection (from 50000) (build (ShortTo (cidOf 1) 100))]
  , snd (snd (settle (Time 0) (EWantIds connection 2) down)) === [EGiveIds connection [ourId 2, ourId 3]] ]
  where
    down = tell EShutdown connected
    (_, refusals) = crowd False [1 .. 101] down

-- = https://www.rfc-editor.org/rfc/rfc9000#section-6.1
-- # A server MAY limit the number of Version Negotiation packets it
-- # sends.
apart :: Property
apart = conjoin
  [ map length [ [ () | [ESend _ _] <- floods ], [ () | [EDropped BucketEmpty] <- floods ] ] === [100, 20]
  , outcome (Time 0) (from 50000) (OtherVersionTo "client-1" 1200) flooded === [ESend (from 50000) (ReplyVersions 0x0a0a0a0a "client-1" clientScid)]
  , counterexample "refusals after resets" $ map kindOf (snd (crowd False [1] (tell EShutdown flooded))) === ["refused"]
  , counterexample "resets and Version Negotiation after refusals" $
      [ () | s <- [ShortTo "nobody's" 100, OtherVersionTo "client-1" 1200], [ESend _ _] <- [outcome (Time 0) (from 50000) s refused] ] === [(), ()]
  , map length [ [ () | [ESend _ _] <- replies ], [ () | [EDropped BucketEmpty] <- replies ] ] === [1000, 10]
  , counterexample "Retry after Version Negotiation" $ outcome (Time 0) (from 50000) (hello "client-1") negotiated === [ESend (from 50000) (ReplyRetry (ConnectionId "client-1") (ConnectionId clientScid))]
  , counterexample "Version Negotiation after Retry" $
      outcome (Time 0) (from 50000) (OtherVersionTo "client-1" 1200) retried === [ESend (from 50000) (ReplyVersions 0x0a0a0a0a "client-1" clientScid)] ]
  where
    (flooded, floods) = mapAccumL (\w _ -> sendTo (Time 0) (from 50000) (ShortTo "nobody's" 100) w) connected [1 :: Int .. 120]
    refused = fst (crowd False [1 .. 101] (tell EShutdown connected))
    (_, replies) = times 1010 (OtherVersionTo "client-1" 1200) connected
    (negotiated, _) = times 1010 (OtherVersionTo "client-1" 1200) retrying
    (retried, _) = times 1010 (hello "client-1") retrying
    times n shape w0 = mapAccumL (\w _ -> sendTo (Time 0) (from 50000) shape w) w0 [1 :: Int .. n]

defaultRates :: Property
defaultRates = conjoin
  [ counterexample name (sentAfter shape port (case name of { "refusals" -> tell EShutdown w0; "retries" -> retrying; _ -> w0 }) === (size, more))
  | (name, shape, port, size, more) <-
      [ ("resets", ShortTo "nobody's" 100, 50000, 100, 1)
      , ("refusals", hello "client-1", 50000, 100, 10)
      , ("versions", OtherVersionTo "client-1" 1200, 50000, 1000, 100)
      , ("retries", hello "client-1", 50000, 1000, 100)
      , ("throttled", OtherVersionTo "client-1" 1200, 5353, 10, 1) ] ]
  where
    -- how many are answered at once, and how many more a tenth of a second later:
    -- in a second the smallest bucket is full again at any rate
    w0 = world defaultEndpointSettings
    sentAfter shape port start =
      let burst now w = length . filter isSent <$> mapAccumL (\v _ -> sendTo now (from port) shape v) w [1 :: Int .. 1100]
          (w1, n1) = burst (Time 0) start
      in (n1, snd (burst (Time 100000000) w1))
    isSent outs = case outs of { [ESend _ _] -> True; _ -> False }

-- | A server that answers every new client with a Retry.
retrying :: World
retrying = world defaultEndpointSettings { esAdmission = defaultAdmissionSettings { alwaysRetry = True } }

bucketWorld :: BucketSettings -> World
bucketWorld b = world defaultEndpointSettings { esResets = b }

drawn :: Time -> World -> (World, Bool)
drawn now w = (== 1) . length . filter sent <$> sendTo now (from 50000) (ShortTo "nobody's" 100) w
  where sent o = case o of { ESend _ _ -> True; _ -> False }

refill :: Property
refill = forAll (choose (1, 20)) $ \size -> forAll (choose (1, 2000)) $ \rate -> forAll (choose (0, 2 * fromIntegral size)) $ \n ->
  let b = BucketSettings size rate
      wait = (fromIntegral n * 1000000000 + fromIntegral rate - 1) `div` fromIntegral rate :: Word64
      takes now k w = mapAccumL (\v _ -> drawn now v) w [1 .. k :: Int]
      count = length . filter id . snd
      emptied = fst (takes (Time 5) (fromIntegral size) (bucketWorld b))
      available = min (fromIntegral size) n
  in conjoin
       [ snd (drawn (Time 5) emptied) === False
       , count (takes (Time (5 + wait)) (n + 2) emptied) === available
       , n > 0 ==> count (takes (Time (4 + wait)) (n + 2) emptied) === min (fromIntegral size) (n - 1) ]

bucketEdges :: Property
bucketEdges = conjoin
  [ counterexample "the greatest gap fills it, no more" $
      take2 (Time maxBound) (exhausted (BucketSettings 1 maxBound)) === [True, False]
  , counterexample "a thousand-millionth of a token short" $
      [ take2 (Time t) (exhausted (BucketSettings 1 1)) | t <- [999999999, 1000000000] ] === [[False, False], [True, False]]
  , counterexample "a clock that goes back gives nothing, then or later" $
      let (w, a) = drawn (Time 0) (exhausted' (Time 1000000000) (BucketSettings 1 1))
          (_, b) = drawn (Time 1500000000) w
      in (a, b) === (False, False)
  , counterexample "nor when one was taken with it back" $
      let w1 = fst (drawn (Time 1000000000) (bucketWorld (BucketSettings 2 1)))
          w2 = fst (drawn (Time 0) w1)
      in take2 (Time 1000000000) w2 === [False, False]
  , counterexample "a rate of 0" $ take2 (Time maxBound) (exhausted (BucketSettings 1 0)) === [False, False]
  , counterexample "a size of 0" $ take2 (Time maxBound) (bucketWorld (BucketSettings 0 5)) === [False, False] ]
  where
    take2 now w = snd (mapAccumL (\v _ -> drawn now v) w [1, 2 :: Int])
    exhausted = exhausted' (Time 0)
    exhausted' now b = fst (drawn now (bucketWorld b))

copied :: Property
copied = conjoin [ counterexample (show k) (all (not . sliceOf) (kept k)) | k <- [Absent, Good "original"] ]
  where
    kept k = case outcome (Time 0) (from 50000) (Init "client-1" k 1200) (world defaultEndpointSettings) of
      [EAccepted _ nc bs] -> [ (bs, c) | ConnectionId c <- [ncOriginalDcid nc | k == Absent] ++ [ncClientScid nc] ++ maybe [] pure (ncRetryScid nc) ]
      other -> error (show other)
    sliceOf (BI.BS whole n, BI.BS part _) = let d = unsafeForeignPtrToPtr part `minusPtr` unsafeForeignPtrToPtr whole in d >= 0 && d < n

noThunks :: Property
noThunks = ioProperty $ do
  paths <- e `seq` thunkPaths e
  pure (counterexample (unlines (map unwords paths)) (null paths))
  where
    (e, _) = foldl' (flip busy) (world defaultEndpointSettings) [0 .. 60]
    busy n w0 =
      let h = ConnHandle n
          path = from (50000 + fromIntegral (n `mod` 7))
          (w1, _) = sendTo (Time (fromIntegral n * 1000000)) path (Init ("client-" <> octets8 (fromIntegral n)) (if even n then Absent else Good "original") 1200) w0
          w2 = foldl' (flip tell) w1
            [ EWantIds h 3, EPeerToken h (pathRemote path) (hashOf tokenA) True
            , EPeerToken h (pathRemote path) (hashOf tokenB) True
            , ERetireId h (fst (ourId (4 * fromIntegral n + 2))) ]
          w3 = if n `mod` 3 == 0 then w2 else tell (EHandshakeCompleted h) w2
          w4 = if n `mod` 4 == 0 then tell (EConnClosed h) w3 else tell (EPeerToken h (pathRemote path) (hashOf tokenA) False) w3
      in fst (sendTo (Time 5) path (ShortTo "nobody's" 100) (fst (sendTo (Time 5) path (OtherVersionTo "x" 1200) w4)))

-- | 'settle' forces every output, and so what the state shares with
-- them; here only the questions' own fields are looked at.
noThunksUnforced :: Property
noThunksUnforced = ioProperty $ do
  paths <- end `seq` thunkPaths end
  pure (counterexample (unlines (map unwords paths)) (null paths))
  where
    end = foldl' (\e i -> fst (endpointStep (Time 0) i e)) begun
      [ EPeerToken connection (pathRemote (from 50000)) (hashOf tokenA) True
      , EIdsMade (IdsWanted connection 2 []) [ourId 7, ourId 8] ]
    begun = foldl' start (newEndpoint defaultEndpointSettings (Time 0)) [(50000, 1), (50001, 2)]
    start e (port, n) = case endpointStep (Time 0) (EDatagram (from port) (build (hello "original"))) e of
      (e', [EPrepare a]) -> fst (endpointStep (Time 0) (EPrepared a (Fresh (ourId n) True (entropyOf n))) e')
      _ -> error "not admitted"

------------------------------------------------------------------------
-- Stand-ins

-- | The same connection, closed by us: its close, for a time, on a
-- validated address, sent already.
theClose :: ByteString
theClose = BC.replicate 60 'x'

handOver :: HandOver
handOver = HandOver (Time 1000000000) (from 50000) maxBound theClose

closedBy :: HandOver -> World
closedBy ho = tell (EConnClosing connection ho) connected

closesIt :: ByteString -> [EOutput]
closesIt bs = [EAnswerClose connection (from 50000) bs]

-- | What each of some datagrams in turn draws.
answersTo :: [(PathInfo, Shape)] -> World -> (World, [[EOutput]])
answersTo ds w = mapAccumL (\v (p, s) -> sendTo (Time 0) p s v) w ds

toOurs :: Int -> (PathInfo, Shape)
toOurs size = (from 50000, ShortTo (cidOf 1) size)

quiet, limited :: [EOutput]
quiet = [EDropped ClosedQuiet]
limited = [EDropped ClosedLimit]

standInFirst :: Property
standInFirst = conjoin
  [ outcome (Time 0) (from 50000) (hello "original") (closedBy handOver) === closesIt theClose
  , counterexample "with a token" $ outcome (Time 0) (from 50000) (Init "original" (Good "another-one") 1200) (closedBy handOver) === closesIt theClose
  , counterexample "a stateless reset for none of its IDs" $ outcome (Time 0) (from 50000) (ShortTo (cidOf 1) 100) (closedBy handOver) === closesIt theClose
  , counterexample "another client's is its own" $ property (isAccept (outcome (Time 0) (from 50000) (hello "client-1") (closedBy handOver))) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # An endpoint SHOULD limit the rate at which it generates packets in
-- # the closing state.
standInDoubles :: Property
standInDoubles = conjoin
  [ [ n | (n, outs) <- zip [1 :: Int ..] (snd (answersTo (replicate 40 (toOurs size)) (closedBy handOver))), outs == closesIt theClose ]
      === [1, 2, 4, 8, 16, 32]
  | size <- [21, 100, 1200] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # To avoid being used for an amplification attack,
-- # such endpoints MUST limit the cumulative size of packets it sends to
-- # three times the cumulative size of the packets that are received and
-- # attributed to the connection.
standInLimit :: Property
standInLimit = conjoin
  [ counterexample "on a validated address, from nothing" $
      snd (answersTo (replicate 5 (toOurs 20)) (closedBy handOver { hoOctets = theClose <> "y" }))
        -- the 2nd draws the 1st's and its own at once
        === [limited, closesIt (theClose <> "y"), quiet, closesIt (theClose <> "y"), quiet]
  , counterexample "on one that is not, what was left to it" $
      [ take 1 (snd (answersTo [toOurs 100] (closedBy handOver { hoLeft = left, hoOctets = big }))) | left <- [899, 900] ]
        === [[limited], [closesIt big]]
  , counterexample "nothing left" $
      snd (answersTo (replicate 6 (toOurs 100)) (closedBy handOver { hoLeft = 0, hoOctets = big }))
        === [limited, limited, limited, closesIt big, quiet, quiet] ]
  where big = BC.replicate 1200 'x'

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.2
-- # While otherwise identical to the closing state, an
-- # endpoint in the draining state MUST NOT send any packets.
standInDrains :: Property
standInDrains = conjoin
  [ snd (answersTo ((from 50000, hello "original") : replicate 9 (toOurs 1200)) drained) === replicate 10 quiet
  , outcome (Time 0) (from 50000) (hello "original") (fst (settle (Time 1000000000) (EConnClosed (ConnHandle 999)) drained)) =/= quiet ]
  where drained = tell (EConnDraining connection (Time 1000000000)) connected

-- | A hand-over with nothing in it, as it leaves the core.
standInEmpty :: Property
standInEmpty = snd (answersTo (replicate 9 (toOurs 1200)) (closedBy handOver { hoOctets = B.empty })) === replicate 9 quiet

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # An endpoint in the closing state MUST either discard
-- # packets received from an unvalidated address or limit the cumulative
-- # size of packets it sends to an unvalidated address to three times the
-- # size of packets it receives from that address.
standInElsewhere :: Property
standInElsewhere = snd (answersTo ([ (from p, ShortTo (cidOf 1) 1200) | p <- [50001, 50002, 50001] ] ++ replicate 3 (toOurs 20)) (closedBy handOver))
  === replicate 3 [EDropped ClosedElsewhere] ++ [closesIt theClose, closesIt theClose, quiet]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # If the last 16 bytes of the datagram are identical in value to a
-- # stateless reset token, the endpoint MUST enter the draining period
-- # and not send any further packets on this connection.
standInReset :: Property
standInReset = conjoin
  [ snd (answersTo [(from 50000, Reset tokenA 40), toOurs 1200, toOurs 1200] closing') === [[EDropped ClosedReset], quiet, quiet]
  , counterexample "elsewhere" $ snd (answersTo [(from 50001, NoFixedBit 40), toOurs 1200] closing') === [[EDropped NotQuic], closesIt theClose]
  , counterexample "its token goes with it" $
      countTokens (endpointCounts (fst (fst (settle (Time 1000000000) (EConnClosed (ConnHandle 999)) closing')))) === 0 ]
  where closing' = tell (EConnClosing connection handOver) withToken

standInUnsent :: Property
standInUnsent = conjoin
  [ counterexample "owed" $ snd (answersTo (replicate 2 (toOurs 100)) (tell (ECloseUnsent connection) after3)) === [closesIt theClose, quiet]
  , counterexample "its octets given back" $
      -- 60 may go after the 20 octets, and 60 went, unsent: the next may go whatever its size
      snd (answersTo [toOurs 9] (tell (ECloseUnsent connection) (fst (answersTo [toOurs 20] (closedBy handOver))))) === [closesIt theClose]
  , counterexample "said twice, given back once" $
      -- room for one of 1200, and none for the next, which the doubling calls for
      snd (answersTo [toOurs 9, toOurs 9] (tell (ECloseUnsent connection) (tell (ECloseUnsent connection) (closedBy handOver { hoOctets = big }))))
        === [closesIt big, limited]
  , counterexample "each of two that did not go" $
      snd (answersTo [toOurs 9] (tell (ECloseUnsent connection) (fst (answersTo [toOurs 9] (tell (ECloseUnsent connection) (fst (answersTo [toOurs 20] (closedBy handOver))))))))
        === [closesIt theClose]
  , counterexample "the connection's own" $ snd (answersTo [toOurs 9] (tell (ECloseUnsent connection) (closedBy handOver))) === [closesIt theClose]
  , counterexample "sent, it is not" $ snd (answersTo [toOurs 9] (fst (answersTo [toOurs 20] (closedBy handOver)))) === [limited]
  , counterexample "nothing to one that drains" $
      snd (answersTo [toOurs 100] (tell (ECloseUnsent connection) (tell (EConnDraining connection (Time 1)) connected))) === [quiet] ]
  where
    after3 = fst (answersTo (replicate 5 (toOurs 100)) (closedBy handOver))
    big = BC.replicate 1200 'x'

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2
-- # Once its closing or draining state ends, an endpoint SHOULD discard
-- # all connection state.
standInEnds :: Property
standInEnds = conjoin
  [ outcome (Time 999999999) (from 50000) (ShortTo (cidOf 1) 100) w === closesIt theClose
  , outcome (Time 1000000000) (from 50000) (ShortTo (cidOf 1) 100) w === [ESend (from 50000) (ReplyReset (ConnectionId (cidOf 1)) 42)]
  , counterexample "its first Initial begins another" $ property (isAccept (outcome (Time 1000000000) (from 50000) (hello "original") w))
  , let (e, _) = fst (settle (Time 1000000000) (EConnClosed (ConnHandle 999)) w)
    in (endpointCounts e, standInTotals e) === (EndpointCounts 0 0 0 0 0 0 0 0, StandInTotals 1 0 1) ]
  where w = closedBy handOver

-- | So many connections, each closed at once, ending when it is said.
manyClosed :: [Word64] -> World
manyClosed ends = foldl' one (world defaultEndpointSettings) (zip [1 ..] ends)
  where one w (n, end) = tell (EConnClosing (ConnHandle (fromIntegral n - 1)) handOver { hoUntil = Time end, hoPath = fromHost n })
                           (fst (sendTo (Time 0) (fromHost n) (hello "client-1") w))

standInBound :: Property
standInBound = conjoin
  [ counterexample "the 5,000th" $ gone 5000 [ if n == 5000 then 7 else 10 + n | n <- [1 .. 10001] ]
  , counterexample "the new one" $ gone 10001 [ 20000 - n | n <- [1 .. 10001] ]
  , countStandIns (endpointCounts (fst (manyClosed [10 .. 10009]))) === 10000 ]
  where
    gone k ends =
      let w@(e, _) = manyClosed ends
          at n = outcome (Time 0) (fromHost n) (ShortTo (cidOf n) 100) w
      in conjoin
           [ (countStandIns (endpointCounts e), countIds (endpointCounts e), countFirst (endpointCounts e)) === (10000, 10000, 10000)
           , standInTotals e === StandInTotals 10001 1 0
           , [ n | n <- [1 .. 10001], [EAnswerClose {}] <- [at n] ] === filter (/= k) [1 .. 10001]
           , at k === [ESend (fromHost k) (ReplyReset (ConnectionId (cidOf k)) 42)] ]

standInSweep :: Property
standInSweep = conjoin
  [ map fst steps === [136, 72, 8, 0]
  , map snd steps === replicate 3 quiet ++ [[ESend (fromHost 200) (ReplyReset (ConnectionId (cidOf 200)) 42)]] ]
  where
    -- each a datagram for the last to end
    steps = snd (mapAccumL (\w _ -> let (w', outs) = sendTo (Time 1000) (fromHost 200) (ShortTo (cidOf 200) 100) w
                                    in (w', (countStandIns (endpointCounts (fst w')), outs))) (manyClosed [1 .. 200]) [1 :: Int .. 4])

standInPlace :: Property
standInPlace = conjoin
  [ (countConnections c, countHandshakes c, countPrefixes c, countStandIns c) === (0, 0, 0, 1)
  , counterexample "validated" $ countPrefixes (endpointCounts (fst (tell (EConnDraining connection (Time 9)) valid))) === 0 ]
  where
    c = endpointCounts (fst (closedBy handOver))
    valid = fst (sendTo (Time 0) (from 50000) (Init "retry-id" (Good "original") 1200) (world defaultEndpointSettings))

standInThunks :: Property
standInThunks = ioProperty $ conjoin <$> mapM look
  [ [], [closing'], [EConnDraining connection (Time 1000)]
  , [closing', to 100], [closing', to 100, to 100, to 100], [EConnClosing connection handOver { hoLeft = 0, hoOctets = BC.replicate 1200 'x' }, to 50]
  , [closing', to 100, ECloseUnsent connection], [closing', EDatagram (from 9999) (build (ShortTo (cidOf 1) 100))]
  , [closing', ETokenHashed (from 50000) (build (Reset tokenA 40)) (hashOf tokenA)] ]
  where
    closing' = EConnClosing connection handOver
    to size = EDatagram (from 50000) (build (ShortTo (cidOf 1) size))
    look is = do
      let e = foldl' (\s i -> fst (endpointStep (Time 0) i s)) (fst withToken) is
      paths <- e `seq` thunkPaths e
      swept <- let e' = fst (endpointStep (Time 2000000000) (EConnClosed (ConnHandle 999)) e) in e' `seq` thunkPaths e'
      pure (counterexample (show is ++ "\n" ++ unlines (map unwords (paths ++ swept))) (null paths && null swept))

sharedToken :: Property
sharedToken = conjoin
  [ outcome (Time 0) (from 50000) (Reset t 40) both === [EResetDetected (ConnHandle 1)]
  , outcome (Time 0) (from 50000) (Reset t 40) (tell (EConnClosed connection) both) === [EResetDetected (ConnHandle 1)]
  , counterexample "gone with the one that had it" $
      [ h | EResetDetected h <- outcome (Time 0) (from 50000) (Reset t 40) (tell (EConnClosed (ConnHandle 1)) both) ] === [] ]
  where
    t = tokenA
    second = fst (sendTo (Time 0) (from 50000) (hello "client-2") withToken)
    both = tell (EPeerToken (ConnHandle 1) (pathRemote (from 50000)) (hashOf t) True) second
