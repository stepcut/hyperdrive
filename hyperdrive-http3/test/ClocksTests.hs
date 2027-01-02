-- | The minimum rate, its reserve and the idle timeout (docs/quic-design.md,
-- "Step 7", "Time"), by themselves.
module ClocksTests (clocksTests) where

import Data.List (nub, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import Data.Word (Word64)
import Hyperdrive.HTTP3.Clocks
import Hyperdrive.QUIC.Time
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

clocksTests :: TestTree
clocksTests = testGroup "The minimum rate (step 7, 7d)"
  [ testProperty "who goes, and when" $ once examples
  , testProperty "against a model that counts each millisecond" modelled
  , testProperty "the timers and the reserve keep in step, whatever happens" inStep
  ]

usual :: Limits
usual = Limits 240 (milliseconds 5000) (milliseconds 300000)

at :: Word64 -> Time
at ms = addDuration (Time 0) (milliseconds ms)

inMs :: Time -> Word64
inMs (Time t) = t `div` 1000000

-- | The streams reset, and when, with the changes made at their times, and a
-- look at each deadline on the way, at the next whole millisecond, until a
-- time.
run :: Limits -> Word64 -> [(Word64, Word64, Change)] -> ([(Word64, Word64)], [String])
run l end = go (10000 :: Int) newClocks
  where
    go 0 _ _ = error "a deadline that does not move on"
    go steps cs changes = case (whole <$> deadline l cs, changes) of
      (Just d, _) | d <= at (case changes of { (t, _, _) : _ -> min t end; [] -> end }) ->
        let (sids, cs') = expire l d cs
            cs'' = foldl' (\c sid -> forget l d sid c) cs' sids
            (more, bad) = go (steps - 1) cs'' changes
        in ([ (inMs d, sid) | sid <- sids ] ++ more
           , faults l d cs'' ++ [ "a deadline that has passed" | maybe False (<= d) (deadline l cs'') ] ++ bad)
      (_, (t, sid, x) : rest) | t <= end ->
        let cs' = change l (at t) sid x cs
            (more, bad) = go (steps - 1) cs' rest
        in (more, faults l (at t) cs' ++ bad)
      _ -> ([], [])
    whole (Time t) = at ((t + 999999) `div` 1000000)

examples :: Property
examples = conjoin
  [ counterexample why (out === expected .&&. bad === [])
  | (why, l, end, changes, expected) <- rows, let (out, bad) = run l end changes ]
  where
    held t = [ (t, sid, Change True False 0) | sid <- [4, 8, 12] ]
    joint t sids = [ (t, sid, Change True True 0) | sid <- sids ]
    rows =
      [ ("a client that moves nothing gets the grace", usual, 20000, held 0, [(5000, 12), (5000, 8), (5000, 4)])
      , ("one that is not held up is not timed", usual, 4000000, [(0, 4, Change False False 0)], [])
      , ("nor when it is no more", usual, 4000000, [(0, 4, Change True False 0), (4999, 4, Change False False 0)], [])
      , ("its allowance is kept meanwhile", usual, 1000000, [(0, 4, Change True False 0), (3000, 4, Change False False 0), (900000, 4, Change True False 0)], [(902000, 4)])
      -- as in HTTP/2's test: 8 and 12 draw 480 a second from 5 s, from the
      -- 1,800 in reserve
      , ("as many go as what was moved does not carry", usual, 20000
        , held 0 ++ [(3000, 4, Change True False 1200), (5000, 4, Change True False 600)], [(8750, 12), (9750, 8), (12500, 4)])
      , ("those that have drawn the longest first", usual, 20000
        , [(0, 8, Change True False 0), (100, 4, Change True False 0), (200, 12, Change True False 0), (3000, 12, Change True False 1200), (5000, 12, Change True False 600)]
        , [(8800, 8), (9800, 4), (12700, 12)])
      , ("five minutes with nothing moved, whatever the others do", usual, 301000
        , [(0, 4, Change True False 0), (0, 8, Change True False 0)] ++ [ (t, 4, Change True False 1000) | t <- [1000, 2000 .. 301000] ], [(300000, 8)])
      , ("which is without the rate too", usual { limitRate = 0 }, 400000, held 0, [(300000, 4), (300000, 8), (300000, 12)])
      , ("neither", Limits 0 (milliseconds 5000) (Duration 0), 4000000, held 0, [])
      , ("no idle timeout", usual { limitIdle = Duration 0 }, 400000
        , [(0, 4, Change True False 0), (0, 8, Change True False 0)] ++ [ (t, 4, Change True False 1000) | t <- [1000, 2000 .. 400000] ], [])
      , ("no more is kept than the grace, or the idle timeout, is worth: 1,200 of its own, and as much in reserve", usual { limitIdle = Duration 0 }, 100000
        , [(0, 4, Change True False 1000000)], [(10000, 4)])
      , ("one that is idle as the reserve ends goes once", usual { limitIdle = milliseconds 10000 }, 20000
        , [(0, 4, Change True False 0), (0, 0, Change False False 1200)], [(10000, 4)])
      -- joint ones
      , ("100 that are joint draw as one: 300 octets a second carry them", usual, 400000
        , joint 0 ids ++ [ (t, 0, Change True True 300) | t <- [1000, 2000 .. 400000] ], [])
      , ("and so do 210, which is less than they draw, but not by a sixth", usual, 400000
        , joint 0 ids ++ [ (t, 0, Change True True 210) | t <- [1000, 2000 .. 400000] ], [])
      , ("100 of which each draws for itself are not carried", usual, 20000
        , [ (0, sid, Change True False 0) | sid <- ids ] ++ [ (t, 0, Change True False 300) | t <- [1000, 2000 .. 20000] ]
        , [ (5064, sid) | sid <- reverse (drop 2 ids) ])
      , ("joint ones go together, when nothing is moved", usual, 20000, joint 0 [4, 8, 12], [(5000, 4), (5000, 8), (5000, 12)])
      , ("and after all others", usual, 20000
        , joint 0 [8, 12] ++ [(0, 4, Change True False 0), (4000, 0, Change False False 2000)], [(9167, 4), (10167, 8), (10167, 12)])
      , ("a stream that becomes joint while it draws draws with them", usual, 400000
        , [(0, sid, Change True False 0) | sid <- ids] ++ [(4000, 0, Change True False 100000)] ++ joint 6000 (drop 1 ids)
          ++ [ (t, 0, Change True True 300) | t <- [7000, 8000 .. 400000] ], [])
      ]
    ids = [0, 4 .. 396] :: [Word64]

-- | What becomes of a stream: octets moved, and whether it is held up, is
-- joint (for good) or is over.
data Move = Moves Int Int Bool | Joins Int deriving (Show)

-- | Times in milliseconds, of a stream's number.
modelled :: Property
modelled = forAll (choose (1, 6)) $ \n -> forAll (listOf1 ((,) <$> choose (0, 2500) <*> move n)) $ \gaps ->
  let moves = zip (scanl1 (+) (map fst gaps)) (map snd gaps)
      end = fst (last moves) + 12000
      expected = model n end moves
      (out, bad) = run usual end ([ (0, fromIntegral i, Change True False 0) | i <- [1 .. n] ] ++ changes S0 moves)
      -- a stream that was reset is not changed any more
      goneAt i = [ t | (t, sid) <- expected, sid == fromIntegral i ]
      changes joined ((t, m) : rest) = case m of
        _ | any (<= t) (goneAt (number m)) -> changes joined rest
        Moves i k h -> (t, fromIntegral i, Change h (isJoint i joined) k) : changes joined rest
        Joins i -> (t, fromIntegral i, Change True True 0) : changes (Joined i joined) rest
      changes _ [] = []
  in cover 20 (length expected < n) "some live" $ cover 10 (length (nub (map fst expected)) > 1) "at different times" $
     sort out === sort expected .&&. bad === []
  where
    move n = frequency
      [ (6, Moves <$> choose (1, n) <*> oneof [choose (1, 50), choose (100, 1500), choose (2000, 10000)] <*> frequency [(4, pure True), (1, pure False)])
      , (1, (\i -> Moves i 0 True) <$> choose (1, n)), (2, Joins <$> choose (1, n)) ]
    number m = case m of { Moves i _ _ -> i; Joins i -> i }

data Joined = S0 | Joined Int Joined

isJoint :: Int -> Joined -> Bool
isJoint _ S0 = False
isJoint i (Joined j more) = i == j || isJoint i more

-- a stream's allowance, in thousandths of an octet; whether it is held up and
-- joint; and since when it draws
data Waiter = Waiter { wAllowance :: !Int, wHeld, wJoint :: !Bool, wDraws :: !(Maybe Word64) }

data Model = Model { mWaiters :: !(M.Map Int Waiter), mReserve :: !Int, mNext :: !Word64, mMoved :: ![(Word64, Int)], mOut :: ![(Word64, Word64)] }

-- a millisecond at a time. The idle timeout is not reached
model :: Int -> Word64 -> [(Word64, Move)] -> [(Word64, Word64)]
model n end = go 0 (Model (M.fromList [ (i, Waiter 1200000 True False Nothing) | i <- [1 .. n] ]) 0 0 [] [])
  where
    cap = 72000000
    go t m moves
      | t > end = reverse (mOut m)
      | otherwise = let (here, later) = span ((== t) . fst) moves
                    in go (t + 1) (drain (foldl' (\m' -> look t . moved t m') (look t m) (map snd here))) later
    drawers m = let (js, own) = M.partition wJoint (M.filter (isJust . wDraws) (mWaiters m)) in (M.keys js, M.toList own)
    count (js, own) = length own + (if null js then 0 else 1)
    look t m0
      | k > 0 && mReserve m == 0 && t >= mNext m =
          m { mWaiters = foldr M.delete (mWaiters m) out, mNext = t + 1000, mOut = [ (t, fromIntegral i) | i <- out ] ++ mOut m }
      | otherwise = m
      where
        m = m0 { mWaiters = M.map begin (mWaiters m0) }
        begin w = if wHeld w && wAllowance w == 0 && isNothing (wDraws w) then w { wDraws = Just t } else w
        d@(js, own) = drawers m
        k = count d
        lately = sum [ x | (when', x) <- mMoved m, when' `div` 1000 + 5 >= t `div` 1000 ]
        carried = lately * 1200 `div` (240 * (5000 + fromIntegral (t `mod` 1000)))
        out | null own = if carried == 0 then js else []
            | otherwise = map (negate . snd) (take (length own - max 0 (carried - (k - length own))) (sort [ (wDraws w, negate i) | (i, w) <- own ]))
    moved t m (Moves i x h) = case M.lookup i (mWaiters m) of
      Nothing -> m
      Just w -> m { mWaiters = M.insert i w { wAllowance = min cap (wAllowance w + 1000 * x), wHeld = h, wDraws = if x > 0 || not h then Nothing else wDraws w } (mWaiters m)
                  , mReserve = min cap (mReserve m + 1000 * x), mMoved = (t, x) : mMoved m }
    moved _ m (Joins i) = m { mWaiters = M.adjust (\w -> w { wHeld = True, wJoint = True }) i (mWaiters m) }
    drain m = m { mWaiters = M.map (\w -> if wHeld w then w { wAllowance = max 0 (wAllowance w - 240) } else w) (mWaiters m)
                , mReserve = max 0 (mReserve m - 240 * count (drawers m)) }

-- | With other limits, at any nanosecond, deadlines met up to some seconds
-- late, and a stream that is reset forgotten or only not held up any more, as
-- the core does while its handler runs.
inStep :: Property
inStep = forAll (elements [ (r, i) | r <- [0, 240, 240], i <- [0, 3000, 20000] ]) $ \(rate, idle) ->
  forAll (elements [0, 1, 700000000, 3000000000]) $ \late -> forAll arbitrary $ \forgets ->
  forAllBlind (listOf1 ((,) <$> choose (0, 4000000000) <*> ((,) <$> choose (1, 6) <*> (Change <$> arbitrary <*> frequency [(4, pure False), (1, pure True)] <*> oneof [pure 0, choose (1, 3000)])))) $ \gaps ->
    let l = Limits rate (milliseconds 500) (milliseconds idle)
        go _ _ [] = []
        go joined cs ((t, (sid, x)) : rest) = case deadline l cs of
          Just d0 | d0 <= Time t ->
            let d = min (Time t) (addDuration d0 (Duration late))
                (sids, c1) = expire l d cs
                c2 = foldl' (\c s -> if forgets then forget l d s c else change l d s (Change False False 0) c) c1 sids
            in (faults l d c2 ++ [ "a deadline that has passed" | maybe False (<= d) (deadline l c2) ]) `before` go joined c2 ((t, (sid, x)) : rest)
          _ -> let j = nowJoint x || sid `elem` joined
                   c1 = change l (Time t) sid x { nowJoint = j, nowHeld = j || nowHeld x } cs
               in faults l (Time t) c1 `before` go ([ sid | j ] ++ joined) c1 rest
        before bad more = bad ++ more
    in counterexample (show [ (t, sid, nowHeld x, nowJoint x, octets x) | (t, (sid, x)) <- gaps ]) $
       take 3 (go [] newClocks (zip (scanl1 (+) (map fst gaps)) (map snd gaps))) === []
