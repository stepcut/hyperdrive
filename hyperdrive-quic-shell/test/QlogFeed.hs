-- | A log in qlog beside each shell of the harness (step 6, part 6f):
-- told of every step, as the model of loss recovery is ('RecoveryFeed',
-- which has it), it writes the step's events and reads them back
-- ('QlogCheck'). Each must be as the draft defines it, and together they
-- must say what the step did:
--
-- * the packets received, buffered and sent are those of the input and of
--   the outputs, each once, with their numbers;
-- * the packets dropped are the outputs' 'Dropped', in number;
-- * the packets lost are those that the model declares lost, for as long
--   as it is asked;
-- * the metrics that were told, each the last time it was, are the
--   connection's;
-- * every tuple that is named has been assigned, and is the packet's
--   path; those assigned are the connection's paths until it closes, and
--   then none is taken back;
-- * the connection is closed once, when it is, and by whom it was;
-- * times do not go back.
module QlogFeed
  ( LogFeed
  , newLogFeed
  , logStep
  , logProblems
  , logSeen
  ) where

import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString as B
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)

import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import qualified Hyperdrive.QUIC.Congestion as CC
import Hyperdrive.QUIC.Qlog
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import QlogCheck

data LogFeed = LogFeed
  { lfLog      :: !(Maybe Log)
  , lfTime     :: !Rational
  , lfMetrics  :: !(Map.Map String JSON)     -- ^ each metric, as last told
  , lfTuples   :: !(Map.Map String PathInfo) -- ^ the tuples assigned
  , lfClosed   :: !Bool
  , lfSealed   :: ![OutDatagram]             -- ^ our close, once sealed: it may be sent in a later step
  , lfSeen     :: !(Map.Map String Int)      -- ^ how many events of each name, and of each trigger
  , lfProblems :: ![String]                  -- ^ newest first; after the first, no more
  }

newLogFeed :: LogFeed
newLogFeed = LogFeed Nothing 0 Map.empty Map.empty False [] Map.empty []

logProblems :: LogFeed -> [String]
logProblems = map ("qlog: " ++) . reverse . lfProblems

-- | How many events there were of each name, and for each trigger of
-- them, as "packet_lost time_threshold".
logSeen :: LogFeed -> Map.Map String Int
logSeen = lfSeen

-- | A step, with the packets that the model declared lost in it, unless
-- it is not asked any more.
logStep :: Maybe [(SpaceKind, Integer)] -> Time -> Input -> Conn -> [Output] -> LogFeed -> LogFeed
logStep modelLost now i c outs lf
  | not (null (lfProblems lf)) = lf
  | otherwise = lf
      { lfLog = Just $! lg, lfTime = maximum (lfTime lf : times), lfMetrics = metrics, lfTuples = tuples'
      , lfClosed = lfClosed lf || not (null closes), lfSealed = sealed, lfSeen = foldr (\k -> Map.insertWith (+) k 1) (lfSeen lf) (concatMap names events)
      , lfProblems = reverse (take 3 found) }
  where
    (header, lg0) = case lfLog lf of
      Just l -> (B.empty, l)
      Nothing -> startLog (BC.pack "2027-01-01T00:00:00Z") now c
    (lg, es) = stepEvents now i c outs lg0
    headers = either (const []) id (readRecords header)
    events = either (const []) id (readRecords (eventOctets es))
    times = map eventTime events
    named n = [ e | e <- events, eventName e == n ]
    names e = eventName e : [ eventName e ++ " " ++ t | Just t <- [at ["data", "trigger"] e >>= asText] ]

    found = [ e | Left e <- [readRecords header, readRecords (eventOctets es)] ]
      ++ [ "no header" | Nothing <- [lfLog lf], length headers /= 1 ] ++ concatMap checkHeader headers
      ++ concatMap checkEvent events
      ++ [ "the count of events" | eventCount es /= length events ]
      ++ [ "the times go back" | or (zipWith (>) (lfTime lf : times) times) ]
      ++ same "received" (map packetOf (named "quic:packet_received")) expectReceived
      ++ same "buffered" (length (named "quic:packet_buffered")) (length [ () | PacketBuffered {} <- [i], not dropped ])
      ++ same "dropped" (length (named "quic:packet_dropped")) (length [ () | Dropped _ <- outs ])
      ++ same "sent" (map packetOf (named "quic:packet_sent")) expectSent
      ++ concat [ same "lost" (sort (map packetOf (named "quic:packet_lost"))) (sort [ (nameOf k, Just n, "") | (k, n) <- ls ]) | Just ls <- [modelLost] ]
      ++ concat [ same ("metric " ++ k) (asInt =<< Map.lookup k metrics) (Just (toInteger v)) | connState c < Closing, (k, v) <- expectMetrics ]
      ++ [ "a tuple not assigned: " ++ t | e <- events, Just t <- [at ["data", "tuple"] e >>= asText], t `Map.notMember` tuples ]
      ++ (if connState c < Closing then same "tuples" (sort (Map.elems tuples')) (sort (map viewInfo (connPaths c)))
          else same "tuples taken back" [ t | (t, Nothing) <- assigned ] [])
      ++ same "closes" (length closes) (if lfClosed lf then 0 else min 1 (length reasons))
      ++ concat [ same "closed by" (at ["data", "initiator"] e >>= asText) (Just (side r)) | (e, r) <- zip closes reasons ]

    same :: (Eq a, Show a) => String -> a -> a -> [String]
    same what got want = [ what ++ ": " ++ show got ++ " in the log, " ++ show want ++ " in the step " ++ take 300 (show i) | got /= want ]

    sealed = case [ dg | SealClose dg <- outs ] of
      [] -> lfSealed lf
      dgs -> take 1 dgs
    dropped = or [ True | Dropped _ <- outs ]
    packetOf e = ( fromMaybe "" (at ["data", "header", "packet_type"] e >>= asText), at ["data", "header", "packet_number"] e >>= asInt
                 , fromMaybe "" (at ["data", "tuple"] e >>= asText) )
    expectReceived = case i of
      _ | dropped -> []
      PacketOpened p o _ -> [(nameOf (opLevel o), Just (toInteger (opNumber o)), tupleOf p)]
      PacketOpenedAt _ p o _ -> [(nameOf (opLevel o), Just (toInteger (opNumber o)), tupleOf p)]
      RetryReceived {} -> [("retry", Nothing, "")]
      PeerReset -> [("stateless_reset", Nothing, "")]
      _ -> []
    expectSent = [ (nameOf (outLevel o), Just (toInteger (outNumber o)), tupleOf p)
                 | (p, dgs) <- [ (p, dgs) | Transmit p dgs <- outs ] ++ [ (p, sealed) | SendClose p <- outs ]
                 , OutDatagram ps <- dgs, o <- ps ]

    -- the tuples as the log assigns them; the first is the handshake's
    assigned = [ (t, p) | e <- named "quic:tuple_assigned", Just t <- [at ["data", "tuple_id"] e >>= asText], let p = at ["data", "tuple_remote"] e ]
    fresh = [ t | (t, Just _) <- assigned ]
    unknownPaths = dedupe [ p | p <- map viewInfo (connPaths c) ++ cameFrom ++ [ p | Transmit p _ <- outs ] ++ [ p | SendClose p <- outs ]
                              , p `notElem` Map.elems (lfTuples lf) ]
    tuples = foldr (uncurry Map.insert) (lfTuples lf) (zip ([ "" | Map.null (lfTuples lf) ] ++ fresh) unknownPaths)
    tuples' = foldr Map.delete tuples [ t | (t, Nothing) <- assigned ]
    tupleOf p = case [ t | (t, q) <- Map.toList tuples, q == p ] of
      t : _ -> t
      [] -> "none for " ++ show p
    cameFrom = case i of
      PacketOpened p _ _ -> [p]
      PacketOpenedAt _ p _ _ -> [p]
      PacketBuffered p _ _ -> [p]
      _ -> []
    dedupe = foldr (\x xs -> x : filter (/= x) xs) []

    metrics = Map.unions [ Map.fromList kvs | Just (Object kvs) <- map (at ["data"]) (named "quic:recovery_metrics_updated") ] `Map.union` lfMetrics lf
    r0 = connRecovery c
    expectMetrics = [ ("congestion_window", CC.ccWindow (R.congestion r0)), ("bytes_in_flight", R.inFlight (R.contextInUse r0) (connSpaces c)), ("pto_count", R.ptoCount r0) ]

    closes = named "quic:connection_closed"
    reasons = mapMaybe (\o -> case o of { ClosingUntil _ r -> Just r; DrainingUntil _ r -> Just r; Closed r -> Just r; _ -> Nothing }) outs
    side r = case r of
      ClosedByPeer {} -> "remote"
      ResetByPeer -> "remote"
      _ -> "local"

nameOf :: SpaceKind -> String
nameOf k = case k of
  InitialSpace -> "initial"
  HandshakeSpace -> "handshake"
  ApplicationSpace -> "1RTT"
