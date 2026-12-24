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

import Data.Word (Word64)
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types (DropReason(..), Input(..), Output(..))
import Hyperdrive.QUIC.Frame (Frame(..))
import qualified Hyperdrive.QUIC.Keys as K
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Peer
import Test.QuickCheck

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
  , stDropped :: ![DropReason]   -- ^ why we dropped it, if we did
  , stSeen    :: !(Maybe Word64) -- ^ the largest an ACK of ours had named that the peer had acknowledged before it
  } deriving (Show)

------------------------------------------------------------------------
-- Running both

-- | The peer's state: its next packet number and generation, the
-- packets held, the packets of ours with an ACK and the largest number
-- each names, and the largest of those it has acknowledged.
data Peer = Peer
  { pNext :: !Word64, pGen :: !Int, pHeld :: ![(Word64, Int, Bool, [Frame], [Frame])]
  , pNamed :: ![(Word64, Word64)], pSeen :: !(Maybe Word64) }

-- | Both servers through the events; the packets delivered, compared.
runScenario :: [Event] -> IO [Step]
runScenario events = do
  h <- c_new t0ns maxBound 30000
  (ours0, oursSent0) <- pure (ourServer)
  theirsSent0 <- either (\e -> fail ("ngtcp2's first write: " ++ show e)) pure =<< writeTheirs h t0ns
  r <- go h (Peer 0 0 [] [] Nothing) t0ns ours0 oursSent0 theirsSent0 events []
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
                                           (fromIntegral (K.readGeneration (connKeys c'))) Nothing [] (pSeen p) : acc))
          Right ts -> go h (naming o p) now' c' (oursSent ++ sentBy o) (theirsSent ++ ts) es acc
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
          st = Step pn gen phase (tried, oursOut) (theirTried, theirOut) current largest [ r | Dropped r <- o ] (pSeen p)
          p' = naming o (if oursOut == Taken then seeing ackO p else p)
          stop = not (sameAs (tried, oursOut) (theirTried, theirOut)) || isClose oursOut || isClose theirOut
      if stop then pure (reverse (st : acc))
      else deliverAll h p' now c' (oursSent ++ sentBy o) (theirsSent ++ ts) rest es (st : acc)
    isClose o = case o of
      Closes _ _ -> True
      _ -> False
    naming o p = p { pNamed = acksIn o ++ pNamed p }
    -- a packet of the peer's taken, with this ACK or none
    seeing fs p = p { pSeen = maximum (pSeen p : [ Just l | Ack _ _ rs _ <- fs, (n, l) <- pNamed p, any (\(lo, hi) -> lo <= n && n <= hi) rs ]) }

------------------------------------------------------------------------
-- The verdict

data ConnVerdict = ConnAgree | ConnKnown String | ConnUnexplained String
  deriving (Eq, Show)

-- | The first disagreement of a scenario, if any, named.
compareScenario :: [Step] -> ConnVerdict
compareScenario steps = case [ s | s <- steps, not (sameAs (stOurs s) (stTheirs s)) ] of
  [] -> ConnAgree
  s : _ -> maybe (ConnUnexplained (describe s)) ConnKnown (knownConn steps s)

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
knownConn :: [Step] -> Step -> Maybe String
knownConn steps s = case (stOurs s, stTheirs s) of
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
  -- a packet older than the keys ngtcp2 kept fails under them
  ((Nothing, NotTaken), (Just g, o))
    | g == stCurrent s - 1, o == (if stGen s == g then Taken else NotTaken) ->
        Just "the previous keys: we free them three PTOs after the first packet under the new ones; ngtcp2 keeps them until the update is confirmed (an ACK of its packets in the new phase) and a PTO more"
  -- a packet never received, below an ACK of ours the peer has
  -- acknowledged (RFC 9000 Section 13.2.3's minimum packet number)
  ((Just g, NotTaken), (Just g', Taken))
    | g == g', stDropped s == [DuplicatePacket], Just (stPn s) <= stSeen s, Just (stPn s) < stLargest s
    , length [ () | s' <- steps, stPn s' == stPn s ] == 1 ->
        Just "a late packet below what the peer knows we acknowledged: we no longer tell it from a duplicate, ngtcp2 keeps the gaps"
  _ -> Nothing
