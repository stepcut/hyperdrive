-- | RFC 9002 Appendix A ('RecoveryModel') beside a shell (step 4, part
-- 4a-iii): told of every step of the core ('withStepObserver'), it
-- gives the model the events A names, in the order the core takes them,
-- and after every step compares the model with the connection's loss
-- recovery ('RecoveryView').
--
-- The events come from what the step was given and what it sent, never
-- from loss recovery's own state:
--
-- * the timer: before the input, when the model's has passed and the
--   connection is neither closing nor owed a PTO's probes (the core's
--   rule, which A does not have: its probes go at once);
-- * a datagram's size: A.6, the amplification limit then reckoned with
--   it;
-- * a packet opened and not refused: its ACK frames in order (A.7), at
--   its arrival if replayed (RFC 9000 Section 13.2.5), the ACK Delay at
--   the peer's ack_delay_exponent. A duplicate's ACKs are given too: they
--   change nothing in A, so a fresh packet the core wrongly took for a
--   duplicate shows as a difference. Not those of a number used again
--   for other ACKs, which is no duplicate;
-- * a Retry the core took (it asks for new Initial keys): A.4 again,
--   with the round trip from the first Initial, floored at 10 ms;
-- * the levels the step discarded: after the input, before the step's
--   sends; but a client's Initial after the first datagram it sent with
--   a Handshake packet (RFC 9001 Section 4.9.1), which may carry an
--   Initial too (a PTO's probes in both);
-- * each packet sent: its level, number and size from the 'Transmit',
--   ack-eliciting from its frames, in flight if ack-eliciting or padded
--   (RFC 9002 Section 2); whether it is a path MTU probe from
--   'connPathMtu' (part 4e: a wire's view cannot tell);
-- * a datagram the socket refused ('SendFailed'): its packets never
--   sent;
-- * a new datagram size, from 'connPathMtu' after the step. A larger one
--   after the packet's ACKs, one of which must have acknowledged a probe
--   of it; 1200 again after the event that is a sign of a path that has
--   shrunk (part 4e-ii): the third PTO in a row, where the model falls by
--   itself; a loss of a packet above 1200, on the timer or an ACK; a
--   refused datagram.
--
-- * a move to another address (step 5, part 5d-iii), from 'PathActive':
--   by a timer before the input, by a packet after its frames. Which of
--   the contexts goes with it is judged here, from the addresses: the
--   same IPs, the one in use; a path used before and still known, its
--   own; else a new one. Those of no path are forgotten as anything is
--   sent. A datagram on a path not in use is in none of them, but for an
--   answer on one validated, in its own;
-- * what may be sent on the path in use changed: it was validated or
--   given up, had an answer after it was given up, or got an ID, lost
--   it or changed it: the timer is set again.
--
-- What A asks of the endpoint is the connection's, never its loss
-- recovery's: 'connState' (confirmation, and half of
-- PeerCompletedAddressValidation; the other half, a Handshake ACK, the
-- model sees itself), 'connKeys' and 'connDiscarded' (the Handshake
-- keys, and which levels went), 'connPeerParameters' (max_ack_delay, the
-- ACK Delay's exponent), all before the step for the timer and the
-- input and after it for the discards and the sends; 'connAllowance'
-- and 'connProbeSize', the core's own judgement of whether a probe fits
-- under the amplification limit (A.8's "at the limit": the allowance at
-- each point of the step, the probe's size as after the step); and
-- 'connProbesOwed', the gate on the timer.
--
-- So that those inputs are not taken on the core's word alone, and what
-- A does is checked as well as what it computes, after each step:
--
-- * a step that is not taking a datagram in leaves no probe owed (the
--   gate's promise);
-- * a PTO the model fired is followed, in the next step that sends, by
--   an ack-eliciting packet in every space with ack-eliciting packets
--   in flight (Application Data once confirmed), which takes in A.9's
--   one (RFC 9002 Section 6.2.4); an anti-deadlock probe at its level
--   (Fable's review of 4a-iii, G1);
-- * a confirmed connection has discarded its Handshake keys; a server
--   that opened a Handshake packet, and a client that sent one, their
--   Initial keys (RFC 9001 Section 4.9; G2);
-- * the 'Deadline' is no later than the model's timer, when no probe is
--   owed (G4);
-- * our own packets' frames decode;
-- * no datagram is larger than the path's size after the step but its
--   probe, which is alone in it (part 4e).
--
-- The first difference or broken promise is reported, and nothing more
-- is compared; nor once the connection closes.
module RecoveryFeed
  ( Feed
  , newFeed
  , feedObserver
  , feedProblems
  , feedCounts
  , feedLost
  , feedLogged
  , feedInputsSeen
  , sealedThenDiscarded
  , Counts(..)
  , diffView
  ) where

import Data.Bits (shiftR, testBit)
import qualified Data.ByteString as B
import Data.IORef
import Data.List (find, (\\))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word64, Word8)
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames)
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Packet (PacketType(..))
import Hyperdrive.QUIC.PathMtu (PathMtu(..), minDatagram)
import Hyperdrive.QUIC.Congestion (SendStop)
import qualified Hyperdrive.QUIC.Congestion as CC
import qualified Hyperdrive.QUIC.PathValidation as PV
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Shell (Observer)
import Hyperdrive.QUIC.Space (SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters (Role(..), TransportParameters(..))
import Constructors (constructorOf)
import QlogFeed
import qualified RecoveryModel as M
import RecoveryView

-- | One connection's model, fed by its shell, and its log ('QlogFeed').
data Feed = Feed !(IORef F) !(IORef LogFeed)

-- | What the model met, so a test can see the comparison was not empty.
data Counts = Counts
  { cSteps   :: !Int   -- ^ steps compared
  , cSamples :: !Int   -- ^ RTT samples
  , cFired   :: !Int   -- ^ the timer's firings, A.6's among them: losses, PTOs, anti-deadlock probes
  , cLost    :: !Int   -- ^ packets declared lost, on an ACK or the timer
  } deriving (Show)

data F = F
  { fModel    :: !M.Model
  , fPrev     :: !(Maybe Conn)       -- ^ the connection after the last step
  , fInitial  :: !Integer            -- ^ the initial RTT, for a Retry with no Initial sent
  , fOwed     :: ![M.Space]          -- ^ the levels of PTOs the model fired whose probe has not been seen
  , fDone     :: !Bool
  , fProblems :: ![String]
  , fCounts   :: !Counts
  , fLost     :: ![(M.Space, Integer)]  -- ^ the packets declared lost, newest first
  , fMtuProbes :: ![(Integer, Int)]  -- ^ the path MTU probes sent, number and size
  , fSent     :: !Bool               -- ^ a 'Transmit' since the harness last asked ('sealedThenDiscarded')
  , fSealedThenDiscarded :: !Bool    -- ^ and a 'KeysDiscard' after it
  , fContexts :: !(Map.Map PathInfo Int)   -- ^ the paths that have been in use, each with the model's context for it
  , fAcks     :: !(Map.Map (SpaceKind, Word64) [Frame])   -- ^ the ACKs of each packet opened, as they first came
  , fInputs   :: !(Set.Set String)   -- ^ the constructors of the inputs the core was given ('InterfaceTests')
  }

-- | A model for a connection with this initial RTT.
newFeed :: Duration -> IO Feed
newFeed rtt = (\ref -> Feed ref <$> newIORef newLogFeed) =<< newIORef F
  { fModel = M.initialize (dur rtt) windowDatagram, fPrev = Nothing, fInitial = dur rtt, fOwed = [], fDone = False
  , fProblems = [], fCounts = Counts 0 0 0 0, fLost = [], fMtuProbes = [], fSent = False, fSealedThenDiscarded = False
  , fContexts = Map.empty, fAcks = Map.empty, fInputs = Set.empty }

-- | The datagram size the core reckons its window in at first.
windowDatagram :: Integer
windowDatagram = toInteger minDatagram

-- | The core's application-limited predicate, for the model: on the stop
-- reason before the step and the model's own bytes in flight before the
-- ACK, window after its losses and datagram size, so after the step's
-- 'expire' as the core judges it (Fable's review of 4c-i, C1).
limitedFor :: Integer -> SendStop -> Integer -> Integer -> Maybe Integer -> Bool
limitedFor mds st b w ss = R.applicationLimited st (fromInteger b)
  (CC.NewReno { CC.ccWindow = fromInteger w, CC.ccSsthresh = fromInteger <$> ss, CC.ccRecoveryFrom = Nothing
              , CC.ccMds = fromInteger mds, CC.ccPending = 0 })

feedProblems :: Feed -> IO [String]
feedProblems (Feed ref logged) = (\f l -> reverse (fProblems f) ++ logProblems l) <$> readIORef ref <*> readIORef logged

feedCounts :: Feed -> IO Counts
feedCounts (Feed ref _) = fCounts <$> readIORef ref

-- | The packets declared lost, newest first.
feedLost :: Feed -> IO [(M.Space, Integer)]
feedLost (Feed ref _) = fLost <$> readIORef ref

-- | How many events of each name its log has ('logSeen').
feedLogged :: Feed -> IO (Map.Map String Int)
feedLogged (Feed _ logged) = logSeen <$> readIORef logged

-- | The constructors of the inputs the core was given.
feedInputsSeen :: Feed -> IO (Set.Set String)
feedInputsSeen (Feed ref _) = fInputs <$> readIORef ref

feedObserver :: Feed -> Observer
feedObserver (Feed ref logged) now i c outs = do
  f0 <- readIORef ref
  -- the order of sealing and discarding, across the steps of one entry
  let isTransmit o = case o of
        Transmit {} -> True
        _ -> False
      after = if fSent f0 then outs else dropWhile (not . isTransmit) outs
      f = f0 { fSent = fSent f0 || any isTransmit outs
             , fSealedThenDiscarded = fSealedThenDiscarded f0 || or [ True | KeysDiscard _ <- after ]
             , fInputs = Set.insert (constructorOf i) (fInputs f0) }
      f' = if fDone f then f else observe f (time now) i c outs
  writeIORef ref $! f'
  modifyIORef' logged (logStep (if fDone f' then Nothing else Just [ (toKind s, n) | (s, n) <- take (length (fLost f') - length (fLost f)) (fLost f') ]) now i c outs)

-- | Whether, since the last ask, a step sent something and a step at
-- or after it discarded a key: in one shell entry, a packet then sealed
-- with a key the shell has since freed (the harness's 'readBack').
-- Asking starts again.
sealedThenDiscarded :: Feed -> IO Bool
sealedThenDiscarded (Feed ref _) = atomicModifyIORef' ref (\f -> (f { fSent = False, fSealedThenDiscarded = False }, fSealedThenDiscarded f))

-- | The connection before the step, as A asks about it.
data Before = Before
  { bState     :: State
  , bProbes    :: Int
  , bDiscarded :: [SpaceKind]
  , bEnv       :: Int -> M.Env           -- ^ given the allowance
  , bAllowance :: Int
  , bExponent  :: Word
  , bStop      :: SendStop               -- ^ why the last send stopped, for the application-limited verdict (part 4c)
  }

-- | Before the first step, the connection is as after it in all A asks:
-- that step takes TLS's Initial keys and sends nothing.
before :: Conn -> Maybe Conn -> Before
before post = maybe (known post) { bState = Handshaking, bProbes = 0, bDiscarded = [] } known
  where
    known c = Before (connState c) (connProbesOwed c) (connDiscarded c) (envOf c) (connAllowance c)
                     (maybe 3 (fromIntegral . tpAckDelayExponent) (connPeerParameters c))
                     (connSendStop c)

-- | What A asks of the endpoint, from the connection, with the
-- allowance given.
envOf :: Conn -> Int -> M.Env
envOf c allowance' = M.Env
  { M.isServer = connRole c == Server
  , M.handshakeConfirmed = time <$> connConfirmedAt c
  , M.hasHandshakeKeys = isJust (K.writeKey HandshakeSpace (connKeys c)) && HandshakeSpace `notElem` connDiscarded c
  , M.max_ack_delay = dur (milliseconds (maybe 25 tpMaxAckDelay (connPeerParameters c)))
  , M.probeFits = \s -> allowance' >= connProbeSize c (toKind s) }

-- | A packet sent, as read from the 'Transmit'.
data Out = Out
  { oLevel     :: SpaceKind
  , oNumber    :: Integer
  , oSize      :: Int
  , oEliciting :: Bool
  , oInFlight  :: Bool
  , oDecoded   :: Bool
  , oFrames    :: [Frame]
  }

-- | What a step's events did to the model, besides its state.
data Seen = Seen
  { sFired   :: [(M.Fire, [M.Space])]   -- ^ each firing, with the levels its probes must reach
  , sLost    :: [(M.Space, [Integer])]
  , sSamples :: Int
  }

noneSeen :: Seen
noneSeen = Seen [] [] 0

observe :: F -> Integer -> Input -> Conn -> [Output] -> F
observe f0 now i post outs
  | bState b >= Closing = f0 { fDone = True }
  | otherwise =
      let (fired, m0) = expire (fModel f0)
          m1t = fallAtTimer fired m0
          (m1, contexts1) = if byPacket then (m1t, contexts0) else moves (m1t, contexts0)
          (m2, seen) = input' m1 noneSeen { sFired = [(fired, probeLevels (bEnv b 0) fired (fModel f0))] }
          m3d = foldl discard m2 early
          (m3m, contexts2) = if byPacket then moves (m3d, contexts1) else (m3d, contexts1)
          m3r = if limitChanged then M.onLimitChanged (postEnv (allowanceAfter spentTotal)) now m3m else m3m
          -- the contexts of no path, as anything is to be sent
          named = [ k | (p, k) <- Map.toList contexts2, isJust (viewOf p) ]
          -- the core forgets them at a move and with a path too, whether or
          -- not the step sends (Fable's review of step 5, L1)
          m3 = if sending || not (null moved) || or [ True | PathAbandoned _ <- outs ] then M.onContextsForgotten named m3r else m3r
          (m4, _) = foldl send (m3, spentTotal) (zip [0 :: Int ..] datagrams)
          m5 = if lateInitial && not (any hasHandshake packets) then discard m4 InitialSpace else m4
          seen' = seen { sLost = [ (s, pns) | (M.LostOnTimer s pns, _) <- sFired seen ] ++ sLost seen }
          counts = (fCounts f0)
            { cFired = cFired (fCounts f0) + length [ () | (fr, _) <- sFired seen, fr /= M.NoFire ]
            , cLost = cLost (fCounts f0) + sum (map (length . snd) (sLost seen'))
            , cSamples = cSamples (fCounts f0) + sSamples seen }
          -- at a move, or with no path left, no probe is owed
          owed = if not (null moved) || lostNow && not (wasLost activePre) then [] else fOwed f0 ++ concatMap snd (sFired seen)
          f1 = f0 { fModel = m5, fPrev = Just post, fCounts = counts, fLost = [ (s, pn) | (s, pns) <- sLost seen', pn <- pns ] ++ fLost f0, fOwed = if null onActive then owed else []
                  , fContexts = Map.filterWithKey (\p _ -> isJust (viewOf p)) contexts2
                  , fAcks = maybe id (\(k, fs) -> Map.insertWith (\_ old -> old) k fs) acksNow (fAcks f0)
                  , fMtuProbes = [ (oNumber o, oSize o) | [o] <- packets, isMtuProbe o ] ++ fMtuProbes f0 }
      in if connState post >= Closing then f1 { fDone = True }
         else check f1 (promises owed ++ unproven (map fst (sFired seen)) (sLost seen'))
  where
    b = before post (fPrev f0)
    -- the allowance at a point of the step: after it, with what was
    -- sent after that point
    allowanceAfter sentLater
      | connAllowance post == maxBound = maxBound
      | otherwise = connAllowance post + sentLater
    datagrams = [ (to, map outOf ps) | Transmit to ds <- outs, OutDatagram ps <- ds ]
    packets = map snd datagrams
    onActive = [ ps | (to, ps) <- datagrams, to == activePost ]
    -- what a datagram took from the allowance of the path in use: its
    -- octets, less the 64 kept for it if it was a challenge there. (A
    -- lost path's challenges are outside its budget, which is none
    -- before and after them.)
    spent (to, ps)
      | to /= activePost = 0
      | otherwise = sum (map oSize ps) - (if any isChallenge (concatMap oFrames ps) then 64 else 0)
    spentTotal = sum (map spent datagrams)
    postEnv = envOf post
    isChallenge fr = case fr of
      PathChallenge _ -> True
      _ -> False

    -- the paths before and after, the one in use first
    viewsPre = connPaths (fromMaybe post (fPrev f0))
    viewsPost = connPaths post
    activePre = viewInfo (head' viewsPre)
    activePost = viewInfo (head' viewsPost)
    head' vs = case vs of { v : _ -> v; [] -> error "a connection with no path" }
    viewOf p = find ((== p) . viewInfo) viewsPost
    lostIn vs p = or [ PV.isLost v | w <- vs, viewInfo w == p, Just v <- [viewValidation w] ]
    wasLost = lostIn viewsPre
    lostNow = lostIn viewsPost activePost
    contexts0 = if Map.null (fContexts f0) then Map.singleton activePre 0 else fContexts f0

    -- where the connection went in this step: by a packet after its
    -- frames, by anything else before the input, as a timer has it
    moved = [ p | PathActive p <- outs ]
    byPacket = case i of
      PacketOpened {} -> True
      PacketOpenedAt {} -> True
      _ -> False
    moves (m, cs) = foldl move (m, cs) (zip (activePre : moved) moved)
    move (m, cs) (from, to) =
      let env = postEnv (allowanceAfter spentTotal)
          its = Map.lookup to cs
          m' | hosts from == hosts to = M.onContextReturned env now (M.current m) m
             | Just k <- its, k == M.current m || Map.member k (M.others m) = M.onContextReturned env now k m
             | otherwise = M.onNewContext env now (fInitial f0) windowDatagram m
      in (M.onMtuChanged (sizeOf to windowDatagram) m', Map.insert to (M.current m') cs)
    hosts p = (addrIP (pathLocal p), addrIP (pathRemote p))
    sizeOf p absent = maybe absent (toInteger . pmSize . viewMtu) (viewOf p)
    -- the path whose datagram size the input's ACKs change
    activeThen = if byPacket then activePre else activePost

    -- what may be sent on the path in use changed, but for octets received
    limitChanged = lostNow /= wasLost activePost || otherId || answers
    -- got, lost, or another for one retired, whose length may differ
    otherId = or [ viewNumber v /= viewNumber w | v <- viewsPre, viewInfo v == activePost, Just w <- [viewOf activePost] ]
    answers = byPacket && not (null [ () | v <- viewsPre, viewInfo v == activePost, isJust (viewValidation v)
                                         , Just w <- [viewOf activePost], viewValidation w /= viewValidation v, viewValidated w ])
    -- the core sends in every step but these ('step'): not one
    -- whose input asks for something. An update of ours is no such: it
    -- asks as it sends, or finds that nothing is to go
    -- Nor the first answer of two, as a peer's update asks for both keys
    sending = not (receiving i && connProbesOwed post > 0) && not (any asks outs) && not another
    another = case i of
      KeysDerived {} -> K.derivesDue (connKeys post)
      _ -> False
    asks o = case o of
      TlsProvide {} -> True
      DeriveNextKeys {} -> case i of
        Tls {} -> True
        PacketOpened _ op _ -> opGeneration op == K.Next
        PacketOpenedAt _ _ op _ -> opGeneration op == K.Next
        _ -> False
      _ -> False

    -- the timer, before the input
    expire m
      | bProbes b == 0, Just (t, _) <- M.loss_detection_timer m, t <= now =
          M.onLossDetectionTimeout (bEnv b (bAllowance b)) now m
      | otherwise = (M.NoFire, m)

    -- a packet the core opened and then refused whole: its ACKs are not
    -- acted on (an Initial with an error, a level discarded earlier in
    -- the datagram)
    refused = or [ r `elem` [ForgeableInitial, KeysDiscarded] | Dropped r <- outs ] || otherAcks

    -- a number used again for other ACKs, by a peer that keeps no rule
    -- ("HostileTests"): A has no such packet, and it is no duplicate
    otherAcks = or [ True | Dropped DuplicatePacket <- outs, Just (k, fs) <- [acksNow], Just old <- [Map.lookup k (fAcks f0)], old /= fs ]
    acksNow = case i of
      PacketOpened _ op payload -> Just (acksOf op payload)
      PacketOpenedAt _ _ op payload -> Just (acksOf op payload)
      _ -> Nothing
    acksOf op payload = ((opLevel op, opNumber op), [ fr | Right fs <- [decodeFrames (typeOf (opLevel op)) payload], fr@Ack {} <- fs ])

    input' m seen = case i of
      DatagramArrived from _ | from == activePost ->
        let (fired6, m') = M.onDatagramReceived (bEnv b (allowanceAfter spentTotal)) now m
        in (fallAtTimer fired6 m', seen { sFired = (fired6, probeLevels (bEnv b 0) fired6 m) : sFired seen })
      PacketOpened _ op payload | not refused -> resized (opened now op payload m seen)
      PacketOpenedAt arrival _ op payload | not refused -> resized (opened (time arrival) op payload m seen)
      RetryReceived _ _ | any isInitialKeys outs ->
        let sentTimes = [ M.time_sent p | p <- Map.elems (Map.findWithDefault Map.empty M.Initial (M.sent_packets m)) ]
            rtt = case sentTimes of
              [] -> fInitial f0
              ts -> max (dur R.retryRttFloor) (now - minimum ts)
        in (M.initialize rtt windowDatagram, seen)
      SendFailed _ pkts _ -> resized (foldl (\mm (lvl, pn) -> M.onPacketUnsent (bEnv b (allowanceAfter spentTotal)) now (toInteger pn) (toSpace lvl) mm) m pkts, seen)
      _ -> (m, seen)

    -- the size goes up only on an ACK of a probe of the new one (Fable's
    -- review of 4e-i, 2), and down only to 1200, on a sign
    unproven fires lost = if not (null moved || byPacket) then [] else
      [ "the datagram size went from " ++ show old ++ " to " ++ show new ++ ", and no probe of it was acknowledged"
      | new > old, null [ () | (pn, size) <- fMtuProbes f0, toInteger size == new, any (covers pn) ackedNow ] ]
      ++ [ "the datagram size went from " ++ show old ++ " to " ++ show new ++ " with no sign of a smaller path"
         | new < old, new /= windowDatagram || not (thirdPto || any (uncurry anyLarge) lost || refusedNow) ]
      where
        old = M.max_datagram_size (fModel f0)
        new = sizeOf activeThen old
        thirdPto = or [ M.pto_count (fModel f0) >= 2 | M.Probed _ <- fires ]
        refusedNow = or [ toInteger size <= old | SendFailed _ _ size <- [i] ]
        covers pn (lo, hi) = toInteger lo <= pn && pn <= toInteger hi
        ackedNow = case i of
          PacketOpened _ op payload -> rangesOf op payload
          PacketOpenedAt _ _ op payload -> rangesOf op payload
          _ -> []
        rangesOf op payload = [ r | opLevel op == ApplicationSpace, Right fs <- [decodeFrames OneRtt payload], Ack _ _ rs _ <- fs, r <- rs ]

    resized (m, seen)
      | size /= M.max_datagram_size m = (M.onMtuChanged size m, seen)
      | otherwise = (m, seen)
      where size = sizeOf activeThen (M.max_datagram_size m)
    sizeAfter = toInteger (pmSize (connPathMtu post))

    -- 1200 again before the input, or as a datagram's octets let a timer
    -- held by the limit fire: at the third PTO in a row, whatever the core
    -- did; at a loss of a large packet, if the core did
    fallAtTimer fired m = case fired of
      M.Probed _ | M.pto_count m >= 3, M.max_datagram_size m > windowDatagram -> M.onMtuChanged windowDatagram m
      M.LostOnTimer s pns | sizeOf activePre (M.max_datagram_size m) < M.max_datagram_size m, anyLarge s pns -> M.onMtuChanged windowDatagram m
      _ -> m

    -- whether any of these packets, tracked before the step, was above 1200
    anyLarge s pns = or [ M.sent_bytes p > windowDatagram && not (M.is_probe p)
                        | pn <- pns, Just p <- [Map.lookup pn =<< Map.lookup s (M.sent_packets (fModel f0))] ]

    opened at op payload m seen = case decodeFrames (typeOf (opLevel op)) payload of
      Left _ -> (m, seen)
      Right fs -> foldl (ack at (opLevel op)) (m, seen) fs

    ack at lvl (m, seen) fr = case fr of
      Ack largest delay ranges _ ->
        let env = bEnv b (bAllowance b)
            ackDelay = dur (R.decodeAckDelay (fromIntegral (bExponent b)) delay)
            (lost, m') = M.onAckReceived env at (toSpace lvl) (toInteger largest)
                           [ (toInteger lo, toInteger hi) | (lo, hi) <- ranges ] ackDelay (limitedFor (M.max_datagram_size m) (bStop b)) m
            -- packets declared lost before, acknowledged now: their
            -- context is answered
            late = [ pn | not (Map.null (M.others m)) || M.current m `Set.notMember` M.answered m
                        , ((s, pn), _) <- Map.toList (M.lost_contexts m), s == toSpace lvl
                        , any (\(lo, hi) -> toInteger lo <= pn && pn <= toInteger hi) ranges ]
        in (M.onLateAcked (toSpace lvl) late m', seen { sLost = sLost seen ++ [ (toSpace lvl, lost) | not (null lost) ]
                     , sSamples = sSamples seen + M.samples m' - M.samples m })
      _ -> (m, seen)

    newlyDiscarded = connDiscarded post \\ bDiscarded b
    lateInitial = connRole post == Client && InitialSpace `elem` newlyDiscarded
    early = [ k | k <- newlyDiscarded, not (lateInitial && k == InitialSpace) ]
    discard m k = M.onPacketNumberSpaceDiscarded (postEnv (allowanceAfter spentTotal)) now (toSpace k) m

    -- each datagram's packets, with the allowance after the datagram;
    -- a client's Initial discarded after its first with a Handshake packet
    send (m, remaining) (n, (to, ps)) =
      let remaining' = remaining - spent (to, ps)
          env = postEnv (allowanceAfter remaining')
          -- on another path, an answer is in the path's context, if it
          -- is validated and has one; anything else in none
          its = case Map.lookup to (fContexts f0) of
            Just k | k == M.current m || Map.member k (M.others m), maybe False viewValidated (viewOf to)
                   , not (any isChallenge (concatMap oFrames ps)) -> k
            _ -> M.outside
          context = if to == activePost then M.current m else its
          m' = foldl (\mm o -> M.onPacketSentIn context (isMtuProbe o || asksOnly o) env now (oNumber o) (toSpace (oLevel o)) (oEliciting o)
                                 (oInFlight o && context /= M.outside) (toInteger (oSize o)) mm) m ps
          firstHandshake = hasHandshake ps && not (any hasHandshake (take n packets))
      in (if lateInitial && firstHandshake then M.onPacketNumberSpaceDiscarded env now M.Initial m' else m', remaining')

    hasHandshake = any ((== HandshakeSpace) . oLevel)
    isMtuProbe o = oLevel o == ApplicationSpace && fmap (toInteger . fst) (pmOut (connPathMtu post)) == Just (oNumber o)

    -- a challenge and nothing else but padding: read from the frames, not
    -- from the core's record of it
    asksOnly o = case filter (not . isPadding) (oFrames o) of
      [fr] -> isChallenge fr
      _ -> False
    isPadding fr = case fr of
      Padding _ -> True
      _ -> False

    -- what the step promised, beside what A computes
    promises owed =
      [ "a probe still owed after " ++ describe i | not (receiving i), connProbesOwed post > 0 ]
      ++ [ "the PTO's probe at " ++ show (toKind s) ++ " did not go in the step that sent next (" ++ describe i ++ ")"
         | not (null onActive), s <- owed, toKind s `notElem` connDiscarded post
         , not (any (\o -> oLevel o == toKind s && oEliciting o) (concat onActive)) ]
      ++ [ "confirmed, its Handshake keys kept" | connState post == Confirmed, HandshakeSpace `notElem` connDiscarded post ]
      ++ [ "a server that opened a Handshake packet kept its Initial keys"
         | connRole post == Server, openedAt HandshakeSpace, not refused, InitialSpace `notElem` connDiscarded post ]
      ++ [ "a client that sent a Handshake packet kept its Initial keys"
         | connRole post == Client, any hasHandshake packets, InitialSpace `notElem` connDiscarded post ]
      ++ [ "sent " ++ show n ++ " octets on a path of " ++ show sizeAfter ++ ", and no probe"
         | ps <- packets, let n = sum (map oSize ps), toInteger n > sizeAfter
         , not (case ps of { [o] -> isMtuProbe o && fmap snd (pmOut (connPathMtu post)) == Just n; _ -> False }) ]
      ++ [ "our " ++ show (oLevel o) ++ " packet " ++ show (oNumber o) ++ " does not decode" | o <- concat packets, not (oDecoded o) ]
    openedAt k = case i of
      PacketOpened _ op _ -> opLevel op == k
      PacketOpenedAt _ _ op _ -> opLevel op == k
      _ -> False

    check f extra =
      let ours = ourView (connDiscarded post) (connSpaces post) (connRecovery post)
          theirs = modelView (connDiscarded post) (fModel f)
          counts = (fCounts f) { cSteps = cSteps (fCounts f) + 1 }
          -- the shell woken no later than the model's timer
          deadlineLate = [ "the Deadline " ++ show (time d) ++ " after the model's timer " ++ show t
                         | connProbesOwed post == 0, Just (t, _) <- [M.loss_detection_timer (fModel f)]
                         , d : _ <- [reverse [ d' | Deadline d' <- outs ]], time d > t ]
          broken = extra ++ deadlineLate
          header = " after " ++ describe i ++ " at " ++ show now ++ " (" ++ show (connRole post) ++ ")"
      in if ours /= theirs
           then f { fDone = True, fCounts = counts
                  , fProblems = ("loss recovery differs from RFC 9002 Appendix A" ++ header ++ ": "
                                  ++ unwords (diffView ours theirs) ++ "\n  ours:  " ++ show ours ++ "\n  model: " ++ show theirs)
                                : fProblems f }
         else if not (null broken)
           then f { fDone = True, fCounts = counts, fProblems = (unlines' broken ++ header) : fProblems f }
         else f { fCounts = counts }
    unlines' = foldr1 (\a z -> a ++ "; " ++ z)

-- | The levels a firing's probes must reach: a PTO's, every space with
-- ack-eliciting packets in flight before it (Application Data once
-- confirmed); an anti-deadlock probe's, its own.
probeLevels :: M.Env -> M.Fire -> M.Model -> [M.Space]
probeLevels env fr m = case fr of
  M.Probed _ -> [ s | (s, sent) <- Map.toList (M.sent_packets m), any (\p -> M.ack_eliciting p && M.in_flight p) (Map.elems sent)
                    , s /= M.ApplicationData || M.confirmed env ]
  M.AntiDeadlock s -> [s]
  _ -> []

-- | The inputs of a datagram taken in, and the answers they ask for:
-- the core holds a PTO's probes through them (step 4, part 4a-ii).
receiving :: Input -> Bool
receiving i = case i of
  DatagramArrived {} -> True
  PacketOpened {} -> True
  PacketOpenedAt {} -> True
  PacketUndecryptable {} -> True
  PacketDropped {} -> True
  PacketBuffered {} -> True
  RetryReceived {} -> True
  Tls {} -> True
  KeysDerived {} -> True
  _ -> False

-- | The fields of two views that differ, named.
diffView :: View -> View -> [String]
diffView a z =
  [ name ++ ": ours " ++ x ++ ", the model's " ++ y ++ ";"
  | (name, x, y) <-
      [ ("rtt (latest, smoothed, variation, min)", show (vRtt a), show (vRtt z))
      , ("first sample", show (vFirst a), show (vFirst z))
      , ("pto_count", show (vPto a), show (vPto z))
      , ("loss_time", show (vLoss a), show (vLoss z))
      , ("last ack-eliciting", show (vLast a), show (vLast z))
      , ("largest acknowledged", show (vLargest a), show (vLargest z))
      , ("timer", show (vTimer a), show (vTimer z))
      , ("at the limit", show (vBlocked a), show (vBlocked z))
      , ("bytes in flight", show (vInFlight a), show (vInFlight z))
      , ("outstanding in flight", show (vOutstanding a), show (vOutstanding z))
      , ("congestion window", show (vWindow a), show (vWindow z))
      , ("ssthresh", show (vSsthresh a), show (vSsthresh z))
      , ("recovery period", show (vRecovery a), show (vRecovery z))
      , ("avoidance's remainder", show (vPending a), show (vPending z))
      , ("datagram size", show (vDatagram a), show (vDatagram z))
      , ("context", show (vContext a), show (vContext z))
      , ("contexts", show (vContexts a), show (vContexts z)) ]
  , x /= y ]

isInitialKeys :: Output -> Bool
isInitialKeys o = case o of
  InitialKeys _ -> True
  _ -> False

outOf :: OutPacket -> Out
outOf p =
  let (lvl, ty) = levelOfFirst (B.head (outHeader p))
      decoded = decodeFrames ty (outPayload p)
      fs = either (const []) id decoded
      eliciting = any S.isAckEliciting fs
  in Out lvl (toInteger (outNumber p)) (B.length (outHeader p) + B.length (outPayload p) + 16)
         eliciting (eliciting || any isPadding fs) (either (const False) (const True) decoded) fs
  where
    isPadding fr = case fr of
      Padding _ -> True
      _ -> False

-- | A packet's level and type from its first octet, header protection
-- removed (as the harness's 'levelOfHeader').
levelOfFirst :: Word8 -> (SpaceKind, PacketType)
levelOfFirst w
  | not (w `testBit` 7) = (ApplicationSpace, OneRtt)
  | (w `shiftR` 4) `mod` 4 == 0 = (InitialSpace, Initial)
  | otherwise = (HandshakeSpace, Handshake)

typeOf :: SpaceKind -> PacketType
typeOf k = case k of
  InitialSpace -> Initial
  HandshakeSpace -> Handshake
  ApplicationSpace -> OneRtt

describe :: Input -> String
describe i = case i of
  DatagramArrived _ n -> "a datagram of " ++ show n
  PacketOpened _ op _ -> "a " ++ show (opLevel op) ++ " packet " ++ show (opNumber op)
  PacketOpenedAt t _ op _ -> "a replayed " ++ show (opLevel op) ++ " packet " ++ show (opNumber op) ++ " (arrived " ++ show t ++ ")"
  Timeout -> "a Timeout"
  RetryReceived _ _ -> "a Retry"
  Tls _ -> "TLS's answer"
  other -> takeWhile (/= ' ') (show other)
