-- | The minimum rate, and the idle timeout, of a connection's request
-- streams (docs/quic-design.md, "Step 7", "Time"), as HTTP/2's core has
-- them (docs/http2-core-design.md, C8).
--
-- A stream's clock runs only while the client is what holds it up. It
-- has an allowance, which drains at the rate meanwhile and grows by each
-- octet moved. When that is used up, it draws from a reserve that the
-- connection's streams share, to which each octet moved on any of them
-- adds too. Only when the reserve is empty are streams to be reset. And
-- a stream that has moved nothing for the idle timeout is, whatever the
-- others do.
--
-- Streams whose handlers have returned and all of whose octets are QUIC's
-- are /joint/: they draw as one, however many, go last, and have no idle
-- timeout. They hold no thread, and QUIC bounds their octets.
module Hyperdrive.HTTP3.Clocks
  ( Limits(..)
  , Clocks
  , newClocks
  , Change(..)
  , change
  , forget
  , deadline
  , expire
    -- * For the tests
  , clocksKept
  , faults
  ) where

import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import Data.Ord (Down(..))
import Data.Set (Set)
import qualified Data.Set as S
import Data.Word (Word64)
import Hyperdrive.QUIC.Time

-- | 0 of any turns off what it limits.
data Limits = Limits
  { limitRate  :: !Word64     -- ^ octets a second that a stream held up must move
  , limitGrace :: !Duration   -- ^ how long a stream's first allowance lasts
  , limitIdle  :: !Duration   -- ^ held up with nothing moved
  }

data Clock = Clock
  { kHeld      :: !Bool           -- ^ the client holds the stream up: the clock runs
  , kJoint     :: !Bool
  , kSince     :: !Time           -- ^ when the clock was last run up to
  , kAllowance :: !Word64         -- ^ in units
  , kIdleLeft  :: !Duration
  , kTimer     :: !(Maybe Time)   -- ^ the stream's entry in 'csTimers'
  }

-- | An allowance's unit is a thousand-millionth of an octet, so that a
-- nanosecond of a rate of one octet a second is one.
type Units = Word64

second :: Word64
second = 1000000000

data Clocks = Clocks
  { csStreams :: !(M.Map Word64 Clock)
  , csTimers  :: !(Set (Time, Word64))
    -- ^ one entry for each stream that is held up, but for joint ones that
    -- draw. One may be earlier than the stream's deadline, as progress moves
    -- that later, and is then renewed when it expires
  , csReserve :: !Units
  , csAt      :: !Time                     -- ^ when the reserve was last drawn from
  , csDrawing :: !(M.Map Word64 Time)      -- ^ the streams that draw from it each for itself, and since when
  , csJoint   :: !(Set Word64)             -- ^ those that draw as one
  , csNext    :: !Time                     -- ^ while it is empty: not looked at again before this
  , csSecond  :: !Word64                   -- ^ the second, of the clock, in which octets last moved
  , csMoved   :: !Word64                   -- ^ the octets moved in it
  , csBefore  :: ![Word64]                 -- ^ those moved in each of the 5 seconds before it, latest first
  }

newClocks :: Clocks
newClocks = Clocks M.empty S.empty 0 (Time 0) M.empty S.empty (Time 0) 0 0 []

-- | How many streams have a clock.
clocksKept :: Clocks -> Int
clocksKept = M.size . csStreams

-- | What has become of a stream: whether the client holds it up now, whether
-- it is joint, and the octets that it has moved.
data Change = Change
  { nowHeld  :: !Bool
  , nowJoint :: !Bool
  , octets   :: !Int
  }

change :: Limits -> Time -> Word64 -> Change -> Clocks -> Clocks
change l now sid (Change isHeld joint moved) cs0 = arm l now sid k3 { kTimer = if stops then Nothing else kTimer k3 } cs2
  where
    cs1 = (if moved > 0 then credit l now moved else id) (draw l now cs0)
    k0 = M.findWithDefault (Clock False False now (limitRate l * nanoseconds (limitGrace l)) (limitIdle l) Nothing) sid (csStreams cs1)
    k1 = run l now k0
    k2 | moved > 0 = k1 { kAllowance = min (most l) (kAllowance k1 + second * fromIntegral moved), kIdleLeft = limitIdle l }
       | otherwise = k1
    k3 = k2 { kHeld = isHeld, kJoint = joint }
    -- it draws no more once it has an allowance again, or is not held up;
    -- and one that becomes joint draws with the others. Its entry in
    -- 'csTimers' was for the idle timeout alone, and may be too late now
    stops = draws sid cs1 && (moved > 0 || not isHeld || joint /= kJoint k0)
    cs2 = if stops then unarmed sid cs1 else cs1

-- | A stream that is over.
forget :: Limits -> Time -> Word64 -> Clocks -> Clocks
forget l now sid cs = cs1 { csStreams = M.delete sid (csStreams cs1) }
  where cs1 = unarmed sid (draw l now cs)

-- its timer taken out, and the stream from those that draw
unarmed :: Word64 -> Clocks -> Clocks
unarmed sid cs = cs
  { csTimers = maybe id (\t -> S.delete (t, sid)) (kTimer =<< M.lookup sid (csStreams cs)) (csTimers cs)
  , csDrawing = M.delete sid (csDrawing cs)
  , csJoint = S.delete sid (csJoint cs) }

draws :: Word64 -> Clocks -> Bool
draws sid cs = M.member sid (csDrawing cs) || S.member sid (csJoint cs)

nanoseconds :: Duration -> Word64
nanoseconds (Duration d) = d

-- | The most that an allowance, and the reserve, may hold.
most :: Limits -> Units
most l = limitRate l * max (nanoseconds (limitGrace l)) (nanoseconds (limitIdle l))

-- the clock run up to now, if it runs
run :: Limits -> Time -> Clock -> Clock
run l now k
  | kHeld k = k { kSince = now, kAllowance = kAllowance k - min (kAllowance k) (limitRate l * e), kIdleLeft = Duration (left - min left e) }
  | otherwise = k { kSince = now }
  where
    Duration e = now `since` kSince k
    Duration left = kIdleLeft k

-- | When the stream has moved nothing for the idle timeout, if its clock
-- runs on.
idleEnd :: Limits -> Clock -> Maybe Time
idleEnd l k
  | kJoint k || nanoseconds (limitIdle l) == 0 = Nothing
  | otherwise = Just $! kSince k `addDuration` kIdleLeft k

-- | When its own allowance is used up, if its clock runs on.
allowanceEnd :: Limits -> Clock -> Maybe Time
allowanceEnd l k
  | limitRate l == 0 = Nothing
  | otherwise = Just $! kSince k `addDuration` Duration (kAllowance k `div` limitRate l)

-- | The stream stored, with the entry in 'csTimers' that it needs, if it is
-- held up and has none: for the end of its allowance, or for the idle
-- timeout if that is sooner. With its allowance used up it draws from the
-- reserve, and the idle timeout alone is left.
arm :: Limits -> Time -> Word64 -> Clock -> Clocks -> Clocks
arm l now sid k cs
  | not (kHeld k) || isJust (kTimer k) || draws sid cs = stored (kTimer k) cs
  | Just t <- allowanceEnd l k, t > now = stored (Just $! maybe t (min t) idle) cs
  | limitRate l > 0 = stored idle $ if kJoint k then cs { csJoint = S.insert sid (csJoint cs) }
                                    else cs { csDrawing = M.insert sid now (csDrawing cs) }
  | otherwise = stored idle cs
  where
    idle = idleEnd l k
    stored !timer c = c { csStreams = M.insert sid k { kTimer = timer } (csStreams c)
                       , csTimers = maybe id (\t -> S.insert (t, sid)) timer (csTimers c) }

-- | Octets moved, added to the reserve and to the count of their second.
credit :: Limits -> Time -> Int -> Clocks -> Clocks
credit l (Time now) moved cs
  | this == csSecond cs = cs { csReserve = reserve, csMoved = csMoved cs + n }
  | otherwise =
      let gone = fromIntegral (min 6 (this - csSecond cs))
          before = take 5 (replicate (gone - 1) 0 ++ csMoved cs : csBefore cs)
      -- 'sum', so that no thunk is kept
      in sum before `seq` cs { csReserve = reserve, csSecond = this, csMoved = n, csBefore = before }
  where
    !n = fromIntegral moved
    !reserve = min (most l) (csReserve cs + second * n)
    !this = now `div` second

-- | The octets moved in this second, as far as it has gone, and the 5
-- before it.
movedLately :: Time -> Clocks -> Word64
movedLately (Time now) cs = sum (take (6 - gone) (csMoved cs : csBefore cs))
  where gone = fromIntegral (min 6 (now `div` second - csSecond cs))

-- | How many draw: the joint ones are one.
drawers :: Clocks -> Int
drawers cs = M.size (csDrawing cs) + (if S.null (csJoint cs) then 0 else 1)

-- | What the streams have drawn from the reserve up to now, taken out.
draw :: Limits -> Time -> Clocks -> Clocks
draw l now cs = cs { csReserve = csReserve cs - min (csReserve cs) (drawRate l cs * e), csAt = max now (csAt cs) }
  where Duration e = now `since` csAt cs

-- units a nanosecond, or octets a second
drawRate :: Limits -> Clocks -> Word64
drawRate l cs = limitRate l * fromIntegral (drawers cs)

-- | When the reserve is empty, if streams draw from it and nothing moves.
reserveEnd :: Limits -> Clocks -> Maybe Time
reserveEnd l cs
  | drawers cs == 0 = Nothing
  | otherwise = Just (max (csNext cs) (csAt cs `addDuration` Duration (csReserve cs `div` drawRate l cs)))

-- | When 'expire' is next to be called.
deadline :: Limits -> Clocks -> Maybe Time
deadline l cs = case [ t | Just (t, _) <- [S.lookupMin (csTimers cs)] ] ++ [ t | Just t <- [reserveEnd l cs] ] of
  [] -> Nothing
  ts -> Just $! minimum ts

-- | The streams to reset now, which are still to be 'forget'-ed.
expire :: Limits -> Time -> Clocks -> ([Word64], Clocks)
expire l now cs0 = (idles ++ empties, cs2)
  where
    (idles, cs1) = timers [] (draw l now cs0)
    (empties, cs2) = emptied l now (S.fromList idles) cs1
    timers over cs = case S.minView (csTimers cs) of
      Just ((t, sid), rest) | t <= now, Just k0 <- M.lookup sid (csStreams cs) ->
        let k = (run l now k0) { kTimer = Nothing }
            c = cs { csTimers = rest, csStreams = M.insert sid k (csStreams cs) }
        in if maybe False (<= now) (idleEnd l k) then timers (sid : over) c
           else timers over (rearm sid k c)
      _ -> (reverse over, cs)
    -- one that draws has an entry for the idle timeout alone
    rearm sid k cs
      | draws sid cs, Just t <- idleEnd l k = cs { csStreams = M.insert sid k { kTimer = Just t } (csStreams cs), csTimers = S.insert (t, sid) (csTimers cs) }
      | otherwise = arm l now sid k cs

-- | If the reserve is empty: of the streams that draw from it, as many as
-- are needed for the rest to draw no more than six fifths of what was moved
-- over the last 5 to 6 s, so that a second in which nothing came, a lost
-- packet's, is not taken for a slower link. Those that have drawn the longest
-- go first, and of equals the latest opened; the joint ones go last, and
-- together. If it is empty still a second later, the same again.
emptied :: Limits -> Time -> Set Word64 -> Clocks -> ([Word64], Clocks)
emptied l now@(Time at) over cs
  | maybe True (> now) (reserveEnd l cs) = ([], cs)
  | M.null own, kept == 0 = (S.toList (csJoint cs), again)
  | otherwise = (take (M.size own - max 0 (kept - joint)) longest, again)
  where
    again = cs { csNext = now `addDuration` Duration second }
    own = csDrawing cs `M.withoutKeys` over
    joint = drawers cs - M.size (csDrawing cs)
    -- in milliseconds, as nanoseconds could be too many
    kept = fromIntegral (movedLately now cs * 1200 `div` (limitRate l * (5000 + at `div` 1000000 `mod` 1000))) :: Int
    longest = map fst (sortOn (\(sid, from) -> (from, Down sid)) (M.toList own))

-- | What is out of step: nothing, ever.
faults :: Limits -> Time -> Clocks -> [String]
faults l now cs =
  [ "the entries are not the streams' own" | csTimers cs /= S.fromList [ (t, sid) | (sid, k) <- streams, Just t <- [kTimer k] ] ]
  ++ [ "draws and should not: " ++ show sid
     | sid <- M.keys (csDrawing cs) ++ S.toList (csJoint cs)
     , maybe True (\k -> not (kHeld k) || maybe True (> now) (allowanceEnd l k)) (M.lookup sid (csStreams cs)) ]
  ++ [ "draws as what it is not: " ++ show sid | (sid, k) <- streams, if kJoint k then M.member sid (csDrawing cs) else S.member sid (csJoint cs) ]
  ++ [ "held up with no entry, or one too late: " ++ show sid
     | (sid, k) <- streams, kHeld k
     , let ends = [ t | not (draws sid cs), Just t <- [allowanceEnd l k] ] ++ [ t | Just t <- [idleEnd l k] ]
     , not (null ends), isNothing (kTimer k) || kTimer k > Just (minimum ends) ]
  ++ [ "a time to come" | any (> now) (csAt cs : M.elems (csDrawing cs)) ]
  ++ [ "more seconds kept than five" | length (csBefore cs) > 5 ]
  where streams = M.toList (csStreams cs)
