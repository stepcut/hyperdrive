-- | A judge of a server's paths, from its client's side of the wire
-- (docs/quic-design.md, step 5, part 5e-ii): what came to it, what it
-- sent, and rules written from RFC 9000 alone. The same judge reads
-- ngtcp2's records and ours, and knows nothing of either.
module PathJudge
  ( Record(..)
  , Rule(..)
  , Breach(..)
  , judge
  , leftBehind
  , probing
  ) where

import Data.ByteString (ByteString)
import Data.List (nub, partition, sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Ord (Down(..))
import qualified Data.Set as Set
import Data.Word (Word64)
import Hyperdrive.QUIC.Frame (Frame(..))

-- | A datagram of one packet, when it reached the server or left it. An
-- address is the client's port. The ID is one of the server's or of the
-- client's, by its sequence number: Nothing if it was never given.
data Record
  = Came { reAt :: !Word64, rePort :: !Int, reId :: !(Maybe Word64), reNumber :: !Word64, reSize :: !Int, reFrames :: ![Frame] }
  | Went { reAt :: !Word64, rePort :: !Int, reId :: !(Maybe Word64), reNumber :: !Word64, reSize :: !Int, reFrames :: ![Frame] }
  deriving (Eq, Show)

data Rule
  = ThreeTimes   -- ^ Section 8: at most three times what an address sent, until it is validated
  | Challenges   -- ^ Section 8.2: 1200 octets, never the same twice, answered once and where asked
  | Whereto      -- ^ Section 9.3: to the address of the highest-numbered non-probing packet
  | OneAddress   -- ^ Section 9.5: an ID at two addresses only if the client kept its own
  | Retired      -- ^ Section 5.1.2: no ID after its retirement, nor retired twice
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

data Breach = Breach
  { brRule    :: !Rule
  , brRecord  :: !Int
  , brGivenUp :: !Bool     -- ^ three waits had passed at the client's address with no answer, or
                           --   at another that the ID was used at
  , brWhat    :: !String }
  deriving (Eq, Show)

-- | What the judge remembers.
data Seen = Seen
  { got       :: !(M.Map Int Int)                     -- ^ the octets that ever came from an address
  , gave      :: !(M.Map Int Int)                     -- ^ and went to it
  , shook     :: !Int                                 -- ^ the address of the handshake
  , lately    :: !(M.Map Int Int)                     -- ^ what every server must count as left of three times: from
                                                      --   the last datagram that moved the client there or had a
                                                      --   challenge, as a server may forget what came before
  , asked     :: !(M.Map ByteString (Int, Int, Word64)) -- ^ the server's challenges: where to, the datagram's size, when
  , nth       :: !(M.Map ByteString Int)              -- ^ and which of them all, some going at one instant
  , answered  :: !(M.Map Int Word64)                  -- ^ when a challenge sent there was last answered
  , owned     :: !(M.Map Int Word64)                  -- ^ the same, however late: the address is the client's
  , proven    :: !Bool                                -- ^ whether one to the client's address was since it came there
  , waiting   :: !(M.Map Int Word64)                  -- ^ when the first challenge went to an address that no answer
                                                      --   to one has followed, nor the client's coming there; or when
                                                      --   one in few octets was answered, as another is owed then
  , owed      :: !(M.Map (Int, ByteString) Bool)      -- ^ the client's challenges: whether answered yet
  , highest   :: !(Maybe Word64)                      -- ^ the highest packet number of all
  , top       :: !(Maybe (Word64, Int))               -- ^ the highest-numbered non-probing packet: its number and address
  , since     :: !Word64                              -- ^ when the client came to that address, or came again after
                                                      --   the server could give it up
  , arrived   :: !Word64                              -- ^ when it came there from another, or called on three waits after:
                                                      --   a validation begun then ends so long after, whatever was asked
                                                      --   there before
  , cameAt    :: !Word64                              -- ^ when the client last came there from elsewhere
  , ended     :: !(M.Map Int Word64)                  -- ^ when a validation of an address was last given up by then
  , before    :: !(Maybe Int)                         -- ^ the address the client was at before that one
  , active    :: !Bool                                -- ^ whether anything went to the client's address since it came there
  , wasActive :: !Bool                                -- ^ and to the one before, while the client was there
  , left      :: !(M.Map Int Word64)                  -- ^ when the client left an address, no answer to a challenge
                                                      --   sent there having come since
  , home      :: !Int                                 -- ^ the last address of the client's that was validated
  , firm      :: !Int                                 -- ^ and the last that was in 1200 octets, or that was once left, if
                                                      --   later than this one was: the one to go back to until the
                                                      --   client's is too
  , latest    :: !(M.Map Int (Word64, Maybe Word64))        -- ^ the newest packet from an address: its number, which of our IDs
  , joined    :: !(Set.Set (Int, Int))                -- ^ addresses a packet joined, either first: it came from one to
                                                      --   the ID that the client last used at the other, by
                                                      --   the packets' numbers or as they came
  , newly     :: !(M.Map Int (Maybe Word64))          -- ^ which of our IDs the last packet to come from an address was to
  , wants     :: !(M.Map Int Word64)                  -- ^ since when addresses had none of the client's IDs when it was there, and
                                                      --   that nothing went to since: a server may hold one for each
  , bare      :: !(M.Map Int Word64)                  -- ^ since when an address has had none of them, the client having
                                                      --   had them retired: its validation may end with nothing sent,
                                                      --   or so long after this and not after its first challenge
  , done      :: !(Set.Set Int)                       -- ^ addresses that answered while the client was elsewhere, nothing
                                                      --   having gone there since: done with, and their ID with them,
                                                      --   though there may be no room to say so
  , forgot    :: !(Set.Set Int)                       -- ^ those of them that the client went to again since, and that did
                                                      --   not answer there: a server may have forgotten that they were
                                                      --   validated, and with that their octets
  , given     :: !(Set.Set Word64)                    -- ^ the client's IDs
  , prior     :: !Word64                              -- ^ the highest Retire Prior To
  , usedAt    :: !(M.Map Word64 (Set.Set Int))        -- ^ where each went
  , retiring  :: !(M.Map Word64 (Set.Set Word64))     -- ^ the packets that said an ID is retired
  , confirmed :: !(Set.Set Word64)                    -- ^ the IDs whose retirement the client acknowledged
  , late      :: ![(Int, Octets)]                     -- ^ the addresses validated, wherever the client was, the last
                                                      --   first, and in how many octets
  , full      :: ![(Int, Bool)]                       -- ^ those that answered in 1200 octets, the last first, though they
                                                      --   may have answered in fewer since; whether that is surely known
                                                      --   yet, the address not having been forgotten in between
  , kept      :: !Int                                 -- ^ where the client was at the last answer, if that was
                                                      --   validated by then, and else the address that answered,
                                                      --   unless the server may have gone back before
  , gone      :: !Bool                                -- ^ the client has moved on from where the server may have gone back
  , quit      :: !(M.Map Int Word64)                  -- ^ the packet that the client last left an address with
  , lastIn    :: !Int                                 -- ^ the last address the client was at that anything went to then
  , stayed    :: !(M.Map Int Word64)                  -- ^ when the server first sent to the client's address, having
                                                      --   been here till then
  , behind    :: !(Set.Set Int)                       -- ^ the addresses left whose last answer, come after the server
                                                      --   went on too, was to what was sent before: it says nothing
                                                      --   of the validation begun then
  , unmet     :: !(Set.Set Int)                       -- ^ the addresses left while they still wanted an ID: a server
                                                      --   stayed where it was, and that was in use after them
  , begun     :: !(M.Map Int Word64)                  -- ^ when a packet came from one that had not answered in time,
                                                      --   and that may be asked anew for it: the first in three
                                                      --   waits
  , doubtful  :: !(M.Map Int Word64)                  -- ^ when one last gave an answer that may have come too late: the
                                                      --   next validation may have begun with it
  , stale     :: !(Set.Set ByteString)                -- ^ the challenges that were out when their address answered another
  , taken     :: !(Set.Set ByteString)                -- ^ the challenges answered: the same answer again says nothing
  , dues      :: ![Due]                               -- ^ what the server must do yet
  }

-- | The size of the challenge that an address answered. One in 1200 octets
-- may go unnoticed, if a small one's answer came before its own: a server
-- may have begun again by then.
data Octets = Few | Either | Full
  deriving (Eq, Show)

-- | Something a server must do, whatever else it does.
data Due = Due
  { duRule   :: !Rule
  , duWhat   :: !String
  , duDone   :: Record -> Bool     -- ^ this does it
  , duBy     :: Maybe Word64       -- ^ when it must be done, if that is known yet
  , duSets   :: Seen -> Record -> Bool -- ^ this, after what was so, says when: at the same instant
  , duVoid   :: Seen -> Bool }     -- ^ it need not be done any more

-- | The breaches in a server's records, oldest first. The handshake was
-- at the first address, with the client's ID 0; a validation waits as
-- long as is given, three times over, before it is given up.
judge :: Int -> Word64 -> [Record] -> [Breach]
judge first wait records = concat (reverse (snd (foldl' one (start first, []) (zip [0 ..] records))))
  where
    one (s, out) (i, r) = case r of
      Came {} -> (let s' = came wait r cleared in s' { dues = still s' (dues s' ++ owing first wait r cleared s') }, undone : out)
      Went {} -> (let s' = went wait r cleared in s' { dues = still s' (dues s') }, ([ Breach rule i (gaveUp rule r s) what | (rule, what) <- breaches first wait r s ] ++ undone) : out)
      where
        waits = filter (\d -> not (duDone d r)) (dues s)
        (missed, yet) = partition (maybe False (reAt r >) . duBy) waits
        undone = [ Breach (duRule d) i False (duWhat d) | d <- missed ]
        cleared = s { dues = [ if duBy d == Nothing && duSets d s r then d { duBy = Just (reAt r) } else d | d <- yet ] }
        still s' = filter (\d -> not (duVoid d s'))

    gaveUp rule r s = case rule of
      ThreeTimes -> asked' port || here s == Just port && starved first wait now s port
      Challenges -> asked' port || M.lookup port (ended s) > M.lookup port (answered s)
        -- the address left is asked again from when the client left it, though
        -- there may have been no ID to ask it with
        || lapsed wait now s port || unasked wait now s port
        -- the client's own was given up, and not asked again since it called on
        || goneBack && maybe False (\x -> x /= port && M.member x (ended s) && M.notMember x (waiting s)) (here s)
      -- the ID of one given up goes with the server to where it goes back,
      -- and on to where the client is, if that shares the ID of the latter
      OneAddress -> (goneBack || here s == Just port && any (\x -> Set.member (x, port) (joined s)) backs)
        && (inVain || any (\x -> waitedAt wait now s x || lapsed wait now s x || M.lookup x (ended s) > M.lookup x (answered s)) (maybe [] Set.toList (reId r >>= \n -> M.lookup n (usedAt s))))
      _ -> inVain
      where
        port = rePort r
        now = reAt r
        asked' x = waitedAt wait now s x || here s == Just x && overdue wait now s x
        inVain = maybe False asked' (here s)
        goneBack = port `elem` backs
        backs = first : maybe id (:) (before s) (home s : firm s : map fst (late s))

start :: Int -> Seen
start first = Seen
  { got = M.empty, gave = M.empty, shook = first, lately = M.empty, asked = M.empty, nth = M.empty, answered = M.empty, owned = M.empty, proven = False, waiting = M.empty, ended = M.empty, owed = M.empty
  , highest = Nothing, top = Nothing, since = 0, arrived = 0, cameAt = 0, before = Nothing, active = False, wasActive = False, left = M.empty, home = first, firm = first, latest = M.singleton first (0, Just 0)
  , joined = Set.empty, newly = M.singleton first (Just 0), wants = M.empty, bare = M.empty, done = Set.empty, forgot = Set.empty, given = Set.singleton 0, prior = 0, usedAt = M.empty, retiring = M.empty, confirmed = Set.empty, late = [], full = [], kept = first, gone = False, quit = M.empty, lastIn = first, stayed = M.empty, behind = Set.empty, unmet = Set.empty, begun = M.empty, doubtful = M.empty, stale = Set.empty, taken = Set.empty, dues = [] }

came :: Word64 -> Record -> Seen -> Seen
came wait r s0 = wanting . keeping . homeward $ (foldl' frame moved (reFrames r))
  where
    port = rePort r
    pn = reNumber r
    counted = s0
      { got = M.insertWith (+) port (reSize r) (got s0)
      , highest = max (Just pn) (highest s0)
      , joined = linked (Set.fromList [ x | (x, sq) <- M.toList (fmap snd (latest s0)) ++ M.toList (newly s0), x /= port, sq == reId r ])
      , latest = M.insertWith max port (pn, reId r) (latest s0)
      , newly = M.insert port (reId r) (newly s0)
      , begun = if waitedAt wait (reAt r) s0 port || M.lookup port (ended s0) > M.lookup port (answered s0) then M.insertWith (\new was -> if new < was + 3 * wait then was else new) port (reAt r) (begun s0) else begun s0 }
    -- through a third address too: a server may have given the ID there
    -- with nothing sent to show it
    linked with = Set.union (joined s0) (Set.fromList [ (x, y) | x <- group, y <- group, x /= y ])
      where group = if Set.null with then [] else port : Set.toList (Set.delete port (Set.union with (Set.map snd (Set.filter ((`Set.member` Set.insert port with) . fst) (joined s0)))))
    newest = maybe True ((pn >) . fst) (top s0)
    still = probing (reFrames r) || not newest
    -- given up, an address may be forgotten with its octets
    moved = (if not still && (Just port /= here s0 || reAt r >= arrived s0 + 3 * wait) then \s -> s { arrived = came' } else id) $ (if (not still && (Just port /= here s0 || waited wait (reAt r) s0 || lapsed wait (reAt r) s0 port)) || or [ True | PathChallenge _ <- reFrames r ]
               then id else \s -> s { lately = lately s0 }) moved' { lately = M.insert port (3 * reSize r) (lately s0) }
    -- the validation under way there may have begun as it last called on
    came' = case M.lookup port (begun s0) of
      Just t | Just port /= here s0, reAt r < t + 3 * wait -> t
      _ -> reAt r
    moved'
      | still = counted
      | Just port /= here s0 = counted { top = Just (pn, port), since = reAt r, cameAt = reAt r, before = here s0, proven = False, active = active s0 && here s0 == Nothing && port == home s0, wasActive = active s0
          , left = maybe id (\x -> M.insertWith (\new was -> if M.lookup x (answered s0) >= Just was then new else was) x (reAt r)) (here s0) (left s0)
          -- a validation under way there goes on (9.3 asks for none beside it)
          , forgot = if port `elem` map fst (late s0) && M.notMember port (waiting s0) then Set.insert port (forgot s0) else forgot s0
          , quit = maybe id (`M.insert` pn) (here s0) (quit s0)
          , gone = gone s0 || strays s0
          , lastIn = if active s0 then fromMaybe (lastIn s0) (here s0) else lastIn s0
          , behind = Set.delete port (behind s0)
          , unmet = maybe id (\x -> if M.member x (wants s0) then Set.insert x else Set.delete x) (here s0) (unmet s0)
          , ended = over
          , waiting = renewed }
      | waited wait (reAt r) s0 = counted { ended = over, gone = True, top = Just (pn, port), since = reAt r, proven = False, active = False, waiting = renewed }
      | otherwise = counted { top = Just (pn, port) }
    -- once a validation there has been given up, the wait is the next one's,
    -- which may have begun before the client came
    over = maybe id (\began -> if reAt r < began + 3 * wait then id else M.insert port (began + 3 * wait)) (M.lookup port (waiting s0)) (ended s0)
    renewed = M.update (\began -> if reAt r < began + 3 * wait then Just began
                                  else fmap fst (Set.minView (Set.fromList [ t | (x, _, t) <- M.elems (asked s0), x == port, t >= began + 3 * wait ]))) port (waiting s0)
    frame s f = case f of
      PathChallenge x -> s { owed = M.insertWith (\_ was -> was) (port, x) False (owed s) }
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.3
      -- # A PATH_RESPONSE frame received on any network path validates the path
      -- # on which the PATH_CHALLENGE was sent.
      -- too late, it is an answer to a validation given up
      PathResponse x -> (validating x s) { owned = maybe id (\(to, _, _) -> M.insert to (reAt r)) (M.lookup x (asked s)) (owned s) }
      NewConnectionId n p _ _ -> retiredNow s { given = Set.insert n (given s), prior = max p (prior s) }
      Ack _ _ ranges _ -> s { confirmed = Set.union (confirmed s)
        (Set.fromList [ n | (n, pns) <- M.toList (retiring s), any (\q -> any (\(lo, hi) -> lo <= q && q <= hi) ranges) (Set.toList pns) ]) }
      _ -> s
    retiredNow s = s { bare = M.union (bare s) (M.fromList [ (x, reAt r) | x <- Set.toList (Set.unions (M.elems (usedAt s))), null (liveAt x s) ]) }
    -- an answer to any but the last three challenges may go unnoticed, as a
    -- server needs a bound on what it remembers
    validating x s = case M.lookup x (asked s) of
      Just (to, size, sent) | Set.notMember x (taken s), reAt r < sent + 3 * wait, length [ () | (c, (y, _, _)) <- M.toList (asked s), y == to, M.lookup c (nth s) > M.lookup x (nth s) ] < 3, maybe True (\t -> reAt r < t + 3 * wait || sent >= t + 3 * wait) (M.lookup to (waiting s)), maybe True (sent >=) (M.lookup to (ended s)) ->
        -- the validation begun as the client left there may have been given up,
        -- and so may one begun as it came, whatever went there before, or
        -- before that, by a server that had gone back there, or as it
        -- called on after three waits, or before the one begun as it last
        -- called on; or the one begun with an answer of which that is so
        if lapsed wait (reAt r) s to && fmap (+ 3 * wait) (M.lookup to (left s)) > Just sent
          || Just to == here s0 && sinceCame wait (reAt r) s0 to && sent < arrived s0 + 3 * wait
          || Just to == here s0 && any (\t -> sent < t + 3 * wait && reAt r >= t + 3 * wait) (concat [ take 1 (sort [ t | (y, _, t) <- M.elems (asked s), y == to, since' t ]) | since' <- [(>= cameAt s0), (> M.lookup to (answered s)) . Just] ])
          || Just to == here s0 && maybe False (\t -> sent < t + 3 * wait && reAt r >= t + 3 * wait) (M.lookup to (doubtful s0))
          || Just to == here s0 && Just sent < M.lookup to (begun s0) then s { late = later to size, full = fuller to size, doubtful = M.insert to (reAt r) (doubtful s) } else
        s { answered = M.insert to (reAt r) (answered s)
          , taken = Set.insert x (taken s)
          , stale = Set.union (stale s) (Set.fromList [ y | (y, (q, _, _)) <- M.toList (asked s), q == to ])
          , bare = M.delete to (bare s)
          , behind = (if active s && Just to /= here s && Just sent < M.lookup to (left s) then Set.insert else Set.delete) to (behind s)
          , forgot = Set.delete to (forgot s)
          , done = if Just to == here s then done s else Set.insert to (done s)
          , proven = proven s || Just to == here s && sent >= since s
          , firm = if octets to size == Full && (Just to == here s || Just (firm s) /= here s && M.lookup to (quit s) > M.lookup (firm s) (quit s)) then to else firm s
          , late = later to size
          , full = fuller to size
          -- an answer to an earlier validation's says nothing of this one
          , waiting = M.update (\began -> if sent > began || sent == began && Set.notMember x (stale s) then (case octets to size of { Full -> Nothing; Either -> Just began; Few -> Just (reAt r) }) else Just began) to (waiting s) }
      _ -> s
      where later to size = (to, octets to size) : filter ((/= to) . fst) (late s)
            fuller to size
              | octets to size == Full = (to, True) : filter ((/= to) . fst) (full s)
              | otherwise = [ (y, sure && not (y == to && lost to)) | (y, sure) <- full s ]
            -- an answer in few octets, coming beside, takes nothing back
            octets to size
              | size >= 1200 = if Set.notMember x (stale s) || was == Just Full then Full else Either
              | was == Just Full && M.lookup to (answered s) == Just (reAt r) = Full
              | otherwise = if maybe True (== Few) was then Few else Either
              where -- given up since, or left and come to again, it may have
                    -- been forgotten with its octets
                    was | lost to = Nothing
                        | otherwise = lookup to (late s)
            lost to = Set.member to (forgot s) || M.lookup to (ended s) > M.lookup to (answered s)
    keeping s = case late s of
      (to, _) : _ | taken s /= taken s0 -> if maybe False (`M.member` answered s) (here s) then s { kept = home s } else if strays s || gone s then s else s { kept = to }
      _ -> s
    -- the server may have gone back from where the client is
    strays s = maybe False (\x -> waited wait (reAt r) s || waitedAt wait (reAt r) s x || overdue wait (reAt r) s x) (here s)
    homeward s = case here s of
      Just x | M.member x (answered s) -> s { home = x }
      _ -> s

    -- the client's address wants an ID, or the one gone back to, that having
    -- failed; and what is over the one it left, to be challenged there, and the one
    -- to go back to or one asked, if the client had its own retired
    wanting s = s { wants = foldr (\x -> M.insertWith (\_ was -> was) x (reAt r)) (wants s) (first' ++ (if length unused > length first' then [ x | x <- maybe id (:) (before s) (filter robbed (home s : firm s : M.keys (waiting s))), null (liveAt x s) ] else [])) }
      where first' = [ x | x <- maybe id (:) (here s) (if waited wait (reAt r) s then nub [home s, firm s] else []), null (liveAt x s) ]
            unused = [ n | n <- live s, M.notMember n (usedAt s) ]
            robbed x = or [ True | (n, xs) <- M.toList (usedAt s), n < prior s, Set.member x xs ]

-- | The client's IDs that may be used.
live :: Seen -> [Word64]
live s = [ n | n <- Set.toList (given s), n >= prior s, not (M.member n (retiring s)) ]

liveAt :: Int -> Seen -> [Word64]
liveAt x s = [ n | n <- live s, maybe False (Set.member x) (M.lookup n (usedAt s)) ]

here :: Seen -> Maybe Int
here = fmap snd . top

-- | A small challenge past the limit is a breach by itself, named apart as
-- one that may be excused; it does not count toward the next.
went :: Word64 -> Record -> Seen -> Seen
went wait r s0 = foldl' frame s0
    { gave = if loneChallenge r && reSize r > remaining port s0 then gave s0 else M.insertWith (+) port (reSize r) (gave s0)
    , lately = M.adjust (subtract (reSize r)) port (lately s0)
    , wants = M.delete port (wants s0)
    -- an answer to it begins nothing there
    , done = if all answering (reFrames r) then done s0 else Set.delete port (done s0)
    , active = active s0 || maybe True (== port) (here s0)
    -- it may have waited for an ID to follow the client with, till now
    , stayed = if active s0 || Just port /= here s0 || port == lastIn s0 then stayed s0 else M.insert (lastIn s0) (reAt r) (stayed s0)
    , ended = if unasked wait (reAt r) s0 port then M.insert port (reAt r) (ended s0) else ended s0
    -- a challenge after the wait it was left in is another validation's, and so
    -- is the first after one was given up
    , bare = if unasked wait (reAt r) s0 port || (waitedAt wait (reAt r) s0 port || overWith) && or [ True | PathChallenge _ <- reFrames r ] then M.delete port (bare s0) else bare s0
    , usedAt = maybe id (\n -> M.insertWith Set.union n (Set.singleton port)) (reId r) (usedAt s0) } (reFrames r)
  where
    port = rePort r
    overWith = M.notMember port (waiting s0) && M.lookup port (ended s0) > M.lookup port (answered s0)
    answering f = case f of { PathResponse _ -> True; Padding _ -> True; _ -> False }
    frame s f = case f of
      PathChallenge x -> s { asked = M.insert x (port, reSize r, reAt r) (asked s)
                           , nth = M.insert x (M.size (nth s)) (nth s)
                           , waiting = M.insertWith (\_ was -> was) port (reAt r) (waiting s) }
      PathResponse x -> s { owed = M.insert (port, x) True (owed s) }
      RetireConnectionId n -> s { retiring = M.insertWith Set.union n (Set.singleton (reNumber r)) (retiring s) }
      _ -> s

-- | Of three times what came from an address, what has not been sent.
remaining :: Int -> Seen -> Int
remaining x s = 3 * M.findWithDefault 0 x (got s) - M.findWithDefault 0 x (gave s)

loneChallenge :: Record -> Bool
loneChallenge r = reSize r < 100 && case [ f | f <- reFrames r, not (padding f) ] of { [PathChallenge _] -> True; _ -> False }
  where padding f = case f of { Padding _ -> True; _ -> False }

-- | Whether three waits have passed since a challenge to the client's
-- address, sent since it came there, with no answer after it.
waited :: Word64 -> Word64 -> Seen -> Bool
waited wait now s = maybe False (waitedAt wait now s) (here s)

waitedAt :: Word64 -> Word64 -> Seen -> Int -> Bool
waitedAt wait now s x = maybe False (\t -> now >= t + 3 * wait) (M.lookup x (waiting s))

unasked :: Word64 -> Word64 -> Seen -> Int -> Bool
unasked wait now s x = maybe False (\t -> now >= t + 3 * wait) (M.lookup x (bare s))

-- | Whether three waits have passed since the first challenge to go to the
-- client's address after it came there, and no answer; or after the last
-- answer, if that was to few octets, as a validation that they left to do.
overdue :: Word64 -> Word64 -> Seen -> Int -> Bool
overdue wait now s x = sinceCame wait now s x || or [ half | (y, _, t) <- M.elems (asked s), y == x, now >= t + 3 * wait, Just t >= was ]
  where was = M.lookup x (answered s)
        half = maybe False (/= Full) (lookup x (late s))

-- | The first of those.
sinceCame :: Word64 -> Word64 -> Seen -> Int -> Bool
sinceCame wait now s x = M.lookup x (answered s) < Just (arrived s)
  && or [ True | (y, _, t) <- M.elems (asked s), y == x, t >= arrived s, now >= t + 3 * wait ]

-- | Whether three waits have passed since the client left an address, with
-- no answer from it, or none but to what was sent before: the validation
-- begun then is given up, whoever is there by now; or since the server did,
-- as it could not follow the client at once. A challenge went to it, or there was no ID to ask it with,
-- or few octets, where there is a limit: neither at the handshake's address
-- nor at one that answered.
lapsed :: Word64 -> Word64 -> Seen -> Int -> Bool
lapsed wait now s x = any (\t -> now >= t + 3 * wait && (maybe True (<= t) (M.lookup x (answered s)) || Set.member x (behind s))
  && (or [ True | (y, _, sent) <- M.elems (asked s), y == x, sent >= t ] || null (liveAt x s) || M.findWithDefault 0 x (lately s) < 300 && x /= shook s && M.notMember x (answered s))) (catMaybes [M.lookup x (left s), M.lookup x (stayed s)])

-- | Whether three waits have passed since the client came to an address
-- that was never asked, as answers took all the octets there were.
starved :: Int -> Word64 -> Word64 -> Seen -> Int -> Bool
starved first wait now s x = now >= arrived s + 3 * wait && not (unlimited first wait now s x) && M.findWithDefault 0 x (lately s) < 35
  && null [ () | (y, _, t) <- M.elems (asked s), y == x, t >= arrived s ]

breaches :: Int -> Word64 -> Record -> Seen -> [(Rule, String)]
breaches first wait r s = threeTimes ++ concatMap challenge frames ++ whereto ++ oneAddress ++ retired
  where
    port = rePort r
    size = reSize r
    now = reAt r
    frames = reFrames r

    -- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3
    -- # An endpoint MAY send data to an unvalidated peer address, but it MUST
    -- # protect against potential attacks as described in Sections 9.3.1 and
    -- # 9.3.2.  An endpoint MAY skip validation of a peer address if that
    -- # address has been seen recently.
    known = port == first || maybe False (\t -> now < t + 600 * 1000000000) (M.lookup port (owned s))
    remains = remaining port s
    threeTimes =
      [ (ThreeTimes, (if loneChallenge r then "a small challenge alone, " else "") ++ show size ++ " octets to " ++ show port ++ " with " ++ show remains ++ " left") | not known, size > remains ]

    -- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.1
    -- # An endpoint MUST expand datagrams that contain a PATH_CHALLENGE frame
    -- # to at least the smallest allowed maximum datagram size of 1200 bytes,
    -- # unless the anti-amplification limit for the path does not permit
    -- # sending a datagram of this size.
    --
    -- No limit where the client is and was validated since it came there.
    small = size < 1200 && (settled || M.findWithDefault 0 port (lately s) >= 1200)
    settled = here s == Just port && not (waited wait now s)
      && (proven s || port == first && before s == Nothing)
    challenge f = case f of
      PathChallenge x ->
        [ (Challenges, "a challenge in " ++ show size ++ " octets") | small ]
        ++ [ (Challenges, "a challenge's data used twice") | M.member x (asked s) ]
      PathResponse x ->
        [ (Challenges, "an answer in " ++ show size ++ " octets") | small ]
        ++ case M.lookup (port, x) (owed s) of
             Just False -> []
             Just True -> [(Challenges, "a challenge answered twice")]
             Nothing -> [(Challenges, "an answer to no challenge from there")]
      _ -> []

    -- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3
    -- # Receiving a packet from a new peer address containing a non-probing
    -- # frame indicates that the peer has migrated to that address.
    -- #
    -- # If the recipient permits the migration, it MUST send subsequent
    -- # packets to the new peer address and MUST initiate path validation
    -- # (Section 8.2) to verify the peer's ownership of the address if
    -- # validation is not already underway.
    whereto = case top s of
      Just (n, x)
        | probing frames || x == port -> []
        -- with no ID for where the client is, a server stays where it was, and
        -- if that has gone on for two moves, that is an address left, not the
        -- one before; which of them, the datagrams do not say
        | (port `elem` back x || M.member port (left s)) && (noneFor (reId r) x told || spent x && noneUnused (reId r) x told) || (port `elem` kept s : back x || home s == x && port `elem` (first : map fst (late s)) || port `elem` (first : map fst (late s)) && all over (filter (/= x) (back x))) && (Just n < highest s || waited wait now s || overdue wait now s x || lapsed wait now s x || starved first wait now s x) -> []
        | otherwise -> [(Whereto, "to " ++ show port ++ " while the client is at " ++ show x)]
      Nothing -> []
    -- the packet itself may be the first with room to say that an ID is gone
    told = s { retiring = foldr (\n -> M.insertWith Set.union n Set.empty) (retiring s) [ n | RetireConnectionId n <- frames ] }
    -- all that went to it were answers to probes: its ID may be done with,
    -- and no octets here to say so
    spent x = null [ () | (q, _, _) <- M.elems (asked s), q == x ] && not known && M.findWithDefault 0 port (lately s) < 300
    -- given up, or, with nothing asked since it answered, forgotten
    over y = waitedAt wait now s y || Set.member y (done s) && now >= M.findWithDefault 0 y (answered s) + 3 * wait
    -- where to go back to; if each was asked again since and three waits have
    -- passed, any that was ever validated; and the same if the client's own
    -- address was the last validated, and failed when it was asked again
    back x = maybe id (:) (before s) (home s : firm s : others x)
    -- the last address validated, but for the client's: the last to answer, or
    -- the last it left, of those that have an ID yet, one given up with the
    -- client's address being gone, or one done with, or forgotten;
    -- and the last that was in 1200 octets, to answer or to be left, with any
    -- later one that may be forgotten or that was never sent to
    others x = take 1 able ++ concat [ lastLeft ys ++ lastLeft (filter (not . waitedAt wait now s) ys)
        ++ lastLeft (filter (\y -> Set.notMember y (done s) && not (waitedAt wait now s y)) ys) | ys <- [able, filter (`Set.notMember` forgot s) able] ]
        ++ firstSure (filter (\y -> lookup y (late s) /= Just Few) able)
        ++ inFull (full s) ++ inFull (sortOn (\(y, _) -> Down (M.lookup y (quit s))) (full s))
      where
            -- the last to answer, and those before one that was never sent to
            firstSure ys = let (unsure, sure) = span (`Set.member` unmet s) ys in unsure ++ take 1 sure
            inFull ys = let (unsure, sure) = span (\(y, known') -> not known' || Set.member y (forgot s)) (filter ((/= x) . fst) ys) in map fst (unsure ++ take 1 sure)
            lastLeft ys = take 1 (sortOn (\y -> Down (M.lookup y (quit s))) (filter (`M.member` quit s) ys))
            able = [ y | (y, _) <- late s, y /= x, y == port || or [ True | n <- liveAt y s, maybe False (Set.notMember x) (M.lookup n (usedAt s)) ] ]

    -- = https://www.rfc-editor.org/rfc/rfc9000#section-9.5
    -- # Similarly, an endpoint MUST NOT reuse a connection ID when sending to
    -- # more than one destination address.  Due to network changes outside
    -- # the control of its peer, an endpoint might receive packets from a new
    -- # source address with the same Destination Connection ID field value,
    -- # in which case it MAY continue to use the current connection ID with
    -- # the new remote address while still sending from the same local
    -- # address.
    oneAddress = case reId r >>= \n -> (,) n <$> M.lookup n (usedAt s) of
      Just (n, ports) | not (Set.member port ports), not (any (\x -> Set.member (x, port) (joined s)) ports) ->
        [(OneAddress, "ID " ++ show n ++ " at " ++ show port ++ ", used at " ++ show (Set.toList ports))]
      _ -> []

    -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.2
    -- # Upon receipt of an increased Retire Prior To field, the peer MUST
    -- # stop using the corresponding connection IDs and retire them with
    -- # RETIRE_CONNECTION_ID frames before adding the newly provided
    -- # connection ID to the set of active connection IDs.
    retired = (case reId r of
      Nothing -> [(Retired, "to an ID the client never gave")]
      Just n -> [ (Retired, "ID " ++ show n ++ " used after Retire Prior To " ++ show (prior s)) | n < prior s ]
             ++ [ (Retired, "ID " ++ show n ++ " used after its retirement") | M.member n (retiring s) ])
      ++ concat [ [ (Retired, "ID " ++ show n ++ " retired, never given") | not (Set.member n (given s)) ]
               ++ [ (Retired, "ID " ++ show n ++ " retired in a packet to it") | reId r == Just n ]
               ++ [ (Retired, "ID " ++ show n ++ " retired again after an acknowledgement") | Set.member n (confirmed s) ]
                | RetireConnectionId n <- frames ]

-- | No ID to be had for an address: none of its own and none unused, one
-- being the other address's; to share one is allowed, not asked; and the
-- one it had is gone with a validation given up, or answered with the
-- client elsewhere, whether that could be said yet or not. One that only
-- answered probes may be forgotten, and its ID be with an address the
-- client left, joined to it, though nothing went there with it. One that wanted an
-- ID may have been given it, and its validation given up, before anything
-- went there: that ID is gone too.
noneFor :: Maybe Word64 -> Int -> Seen -> Bool
noneFor taken x s = not (ownFor taken x s) && noneUnused taken x s

noneUnused :: Maybe Word64 -> Int -> Seen -> Bool
noneUnused taken x s = length [ () | n <- live s, Just n /= taken, M.notMember n (usedAt s) ] <= M.size (M.filterWithKey (\y t -> y /= x || M.lookup x (ended s) > Just t) (wants s))

ownFor :: Maybe Word64 -> Int -> Seen -> Bool
ownFor taken x s = or [ M.lookup n (usedAt s) == Just (Set.singleton x) | n <- live s, Just n /= taken ]
  && (M.notMember x (ended s) || M.member x (waiting s)) && Set.notMember x (done s)
  && (M.member x (quit s) || or [ True | (y, _, _) <- M.elems (asked s), y == x ] || null [ y | (y, z) <- Set.toList (joined s), z == x, M.member y (quit s), here s /= Just y ])

-- | What a packet that came makes the server owe, from what was so before
-- it and after. Only where nothing the judge cannot see may excuse it: with
-- an ID to be had, and octets.
owing :: Int -> Word64 -> Record -> Seen -> Seen -> [Due]
owing first wait r s0 s =
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.2
  -- # On receiving a PATH_CHALLENGE frame, an endpoint MUST respond by
  -- # echoing the data contained in the PATH_CHALLENGE frame in a
  -- # PATH_RESPONSE frame.
  [ Due Challenges "a challenge not answered" (\q -> to port q && PathResponse x `elem` reFrames q) (Just now) (\_ _ -> False) (const False)
  | [x] <- [[ x | PathChallenge x <- reFrames r ]], reSize r >= 1200, ownFor Nothing port s && not (letGo port) || not (noneUnused Nothing port s), here s0 == Just port && active s0 || canSay port, not (waitedAt wait now s0 port) ]
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3
  -- # If the recipient permits the migration, it MUST send subsequent
  -- # packets to the new peer address and MUST initiate path validation
  -- # (Section 8.2) to verify the peer's ownership of the address if
  -- # validation is not already underway.
  --
  -- if all it has is the ID it answered a probe there with, it may have
  -- done with that, and have none to say so with; and an answer that took
  -- the octets there were leaves none for a challenge
  ++ [ asking "a move, and no challenge there" port
     | here s == Just port, here s0 /= Just port, unknown port, M.notMember port (waiting s), remaining port s >= 120
     , canSay port ]
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-9.3.3
  -- # In response to an apparent migration, endpoints MUST validate the
  -- # previously active path using a PATH_CHALLENGE frame.
  --
  -- at the latest once the new one is validated; one under way as the
  -- client left, and answered since, will do; and an address that nothing
  -- went to while the client was there, for want of an ID, was never active;
  -- and one that may be forgotten may have no octets left for a challenge;
  -- nor is another begun beside one that was begun anew as it called on;
  -- and with no ID to ask it with for three waits, that is over
  ++ [ asking "no challenge to the address left" x
     | proven s, not (proven s0), wasActive s, Just x <- [before s], not (unknown x), M.notMember x (waiting s), Just gone <- [M.lookup x (left s)]
     , M.lookup x (owned s) < Just gone, not (underWay x gone), unlimited first wait now s x || M.findWithDefault 0 x (lately s) >= 35
     , now < gone + 3 * wait || not (null (liveAt x s)) ]
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.2
  -- # Upon receipt of an increased Retire Prior To field, the peer MUST
  -- # stop using the corresponding connection IDs and retire them with
  -- # RETIRE_CONNECTION_ID frames before adding the newly provided
  -- # connection ID to the set of active connection IDs.
  --
  -- when a non-probing packet is next sent and there is room, in it or
  -- beside it, by what last came from there: a server may have forgotten
  -- the address since, and what came before, or have given it up, with no
  -- answer to three waits; and two challenges may be waiting for an answer
  -- to go first
  ++ [ Due Retired ("ID " ++ show n ++ " not retired") (\q -> wentOut q && RetireConnectionId n `elem` reFrames q)
         Nothing (\was q -> wentOut q && reAt q > now && not (probing (reFrames q)) && (unlimited first wait (reAt q) was (rePort q) || not (waitedAt wait (reAt q) was (rePort q)) && M.findWithDefault 0 (rePort q) (lately was) >= reSize q + (if or [ True | PathResponse _ <- reFrames q ] then 2700 else 300))) (const False)
     | or [ True | NewConnectionId {} <- reFrames r ], n <- Set.toList (given s), n < prior s, M.notMember n (retiring s), n >= prior s0 || Set.notMember n (given s0) ]
  where
    port = rePort r
    now = reAt r
    wentOut q = case q of { Went {} -> True; Came {} -> False }
    to x q = wentOut q && rePort q == x
    -- an ID to say something of x's with: one unused, or that of the address
    -- that non-probing packets go to until x's has one, if it is not forgotten, nor given up, with octets for it
    canSay x = or [ maybe True (any (`elem` kept x)) (M.lookup n (usedAt s)) | n <- live s ]
    kept x = [ y | y <- fromMaybe (home s) (before s) : maybe [] pure (here s), y /= x
                 , unlimited first wait now s y || not (waitedAt wait now s y) && M.findWithDefault 0 y (lately s) >= 300 ]
    unknown = unknownAt first now s
    -- its validation, given up before, may have been given up again since the
    -- last challenge there, whichever it began with, and its ID with it
    letGo x = M.member x (ended s) && or [ True | t <- sent, let over = t + 3 * wait, over <= now, over >= maximum sent ]
      where sent = [ t | (y, _, t) <- M.elems (asked s), y == x ]
    underWay x gone = or [ gone < t + 3 * wait && M.lookup x (answered s) < Just t && or [ True | (y, _, sent) <- M.elems (asked s), y == x, sent >= t ] | Just t <- [M.lookup x (begun s)] ]
    asking what x = Due Whereto what (\q -> to x q && or ([ True | PathChallenge _ <- reFrames q ] ++ [ M.findWithDefault 0 x (lately s) - reSize q < 35 | PathResponse _ <- reFrames q, unknown x ])) (Just (now + wait)) (\_ _ -> False)
      (\s' -> here s' /= here s || since s' /= since s || noneFor Nothing x s')

-- | Whether an address has not answered in ten minutes.
unknownAt :: Int -> Word64 -> Seen -> Int -> Bool
unknownAt first now s x = x /= first && maybe True (\t -> now >= t + 600 * 1000000000) (M.lookup x (owned s))

-- | Whether one has no limit: validated, and neither given up since nor
-- forgotten.
unlimited :: Int -> Word64 -> Word64 -> Seen -> Int -> Bool
unlimited first wait now s x = not (unknownAt first now s x) && Set.notMember x (forgot s) && M.lookup x (ended s) <= M.lookup x (answered s) && not (waitedAt wait now s x)

-- | The client's IDs that a server used, uses no more at the end, and
-- never retired: counted, not judged (Section 5.1.2 has a SHOULD).
leftBehind :: [Record] -> Set.Set Word64 -> [Word64]
leftBehind records inUse =
  [ n | n <- Set.toList used, not (Set.member n inUse), not (Set.member n said) ]
  where
    used = Set.fromList [ n | Went { reId = Just n } <- records ]
    said = Set.fromList [ n | Went { reFrames = fs } <- records, RetireConnectionId n <- fs ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.1
-- # PATH_CHALLENGE, PATH_RESPONSE, NEW_CONNECTION_ID, and PADDING frames
-- # are "probing frames", and all other frames are "non-probing frames".
-- # A packet containing only probing frames is a "probing packet", and a
-- # packet containing any other frame is a "non-probing packet".
probing :: [Frame] -> Bool
probing = all isProbing
  where isProbing f = case f of
          PathChallenge _ -> True
          PathResponse _ -> True
          NewConnectionId {} -> True
          Padding _ -> True
          _ -> False
