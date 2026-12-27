-- | One validation of one path (RFC 9000 Section 8.2; docs/quic-design.md,
-- "Step 5: the endpoint", part 5d-iii): the challenges out, how many are
-- still to be sent, and the one timer. Pure: the core sends them, and
-- decides what a validated or a failed path means.
module Hyperdrive.QUIC.PathValidation
  ( Validation
  , start
  , startLost
  , isLost
  , due
  , toCome
  , sent
  , again
  , answer
  , wakeAt
  , fire
  , outstanding
  , maxChallenges
  ) where

import Data.ByteString (ByteString)
import Data.List (find)
import Hyperdrive.QUIC.Time

data Validation = Validation
  { vOut   :: ![Challenge]   -- ^ newest first, at most 'maxChallenges'
  , vDue   :: !Int           -- ^ to be sent as soon as the path's budget lets them
  , vWakes :: !Time          -- ^ when the timer fires
  , vWait  :: !Duration      -- ^ how long it was set for
  , vAsked :: !Bool          -- ^ whether a challenge of this validation has gone
  , vStage :: !Stage
  } deriving (Eq, Show)

-- | A PATH_CHALLENGE sent: its data, and whether its datagram had the
-- 1200 octets.
data Challenge = Challenge !ByteString !Bool
  deriving (Eq, Show)

data Stage
  = First     -- ^ the timer sends two more
  | Second    -- ^ the timer gives the path up
  | Lost      -- ^ no path answers: the timer sends one, for as long as the connection lasts
  deriving (Eq, Show)

-- | The challenges kept, any of which may be answered.
maxChallenges :: Int
maxChallenges = 3

-- | A validation of a path, given the timer: the larger of the PTO in use
-- and one of the initial RTT. One challenge at once, two when the timer
-- fires, and twice that wait again before the path is given up. A first
-- challenge that had to wait, for an ID or for octets, has those three
-- waits from when it goes ('sent'); one that never goes, from the start.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.1
-- # An endpoint MAY send multiple PATH_CHALLENGE frames to guard against
-- # packet loss.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.1
-- # An endpoint SHOULD NOT probe a new path with packets containing a
-- # PATH_CHALLENGE frame more frequently than it would send an Initial
-- # packet.
--
-- As a server sends its Initial, once and then two for each PTO.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.4
-- # A value of
-- # three times the larger of the current PTO or the PTO for the new path
-- # (using kInitialRtt, as defined in [QUIC-RECOVERY]) is RECOMMENDED.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.4
-- # If the timer fires
-- # before the PATH_RESPONSE is received, the endpoint might send a new
-- # PATH_CHALLENGE and restart the timer for a longer period of time.
-- # This timer SHOULD be set as described in Section 6.2.1 of
-- # [QUIC-RECOVERY] and MUST NOT be more aggressive.
start :: Time -> Duration -> Validation
start now wait = Validation { vOut = [], vDue = 1, vWakes = addDuration now wait, vWait = wait, vAsked = False, vStage = First }

-- | No address answers (question 5): this one, the last that did, is
-- asked again at each firing, the wait doubling, and is never given up.
startLost :: Time -> Duration -> Validation
startLost now wait = (start now wait) { vStage = Lost }

isLost :: Validation -> Bool
isLost v = vStage v == Lost

-- | The challenges to send now.
due :: Validation -> Int
due = vDue

-- | Those due and those the timer will add: what data must leave room for
-- in the budget of an address not validated. A lost path's are outside
-- the budget.
toCome :: Validation -> Int
toCome v = case vStage v of
  Lost -> 0
  Second | vAsked v -> vDue v
  _ -> vDue v + 2

-- | A challenge went: its data, and whether in 1200 octets. With the
-- first of them the timer starts, as 'start' would set it: the path has
-- had nothing to answer until now.
sent :: Time -> Duration -> ByteString -> Bool -> Validation -> Validation
sent now wait bytes full v
  | vAsked v || isLost v = went
  | otherwise = (start now wait) { vOut = vOut went, vDue = vDue went, vAsked = True }
  where went = v { vOut = foldr seq out out, vDue = max 0 (vDue v - 1) }
        out = take maxChallenges (Challenge bytes full : vOut v)

-- | Begun again, at a sign of life from a path that was lost: the
-- challenges out may still be answered.
again :: Time -> Duration -> Validation -> Validation
again now wait v = (start now wait) { vOut = vOut v }

-- | A PATH_RESPONSE, if it answers one of the challenges: whether that one
-- had the 1200 octets.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.3
-- # Path validation succeeds when a PATH_RESPONSE frame is received that
-- # contains the data that was sent in a previous PATH_CHALLENGE frame.
answer :: ByteString -> Validation -> Maybe Bool
answer bytes v = (\(Challenge _ full) -> full) <$> find (\(Challenge b _) -> b == bytes) (vOut v)

wakeAt :: Validation -> Time
wakeAt = vWakes

-- | The timer fired: more to send, or nothing, the path given up.
fire :: Time -> Validation -> Maybe Validation
fire now v = case vStage v of
  First -> Just $! (more (if vAsked v then 2 else 0)) { vStage = Second }
  Second -> Nothing
  Lost -> Just $! more 1
  where
    more n = v { vDue = min maxChallenges (n + if vStage v == Lost then 0 else vDue v), vWakes = addDuration now wait, vWait = wait }
    wait = let Duration d = vWait v in Duration (if d > maxBound `div` 2 then maxBound else 2 * d)

-- | For the tests: the challenges out.
outstanding :: Validation -> Int
outstanding = length . vOut
