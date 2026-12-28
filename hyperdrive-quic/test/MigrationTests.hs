{-# LANGUAGE OverloadedStrings #-}
-- | Validation and migration (docs/quic-design.md, step 5, part 5d-iii):
-- a confirmed server, and a client heard from any address the test likes.
-- The link's tests have the same with a client of ours behind a NAT.
module MigrationTests (migrationTests) where

import Data.Bits (shiftR, xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.List (nub, sort)
import Data.Maybe (isJust, isNothing)
import Data.Word (Word64, Word8)
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import qualified Hyperdrive.QUIC.Congestion as CC
import qualified Hyperdrive.QUIC.ConnectionIds as I
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames, encodeFrames)
import Hyperdrive.QUIC.Keys (Generation(..), KeyId(..))
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..))
import Hyperdrive.QUIC.PathMtu (pmOut, pmSize)
import qualified Hyperdrive.QUIC.PathValidation as PV
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (ContextId(..), SentPacket(..), SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

migrationTests :: TestTree
migrationTests = testGroup "validation and migration (step 5, part 5d-iii)"
  [ testGroup "one validation"
    [ testProperty "one challenge, two more after the wait, given up after twice that" (once validationTimes)
    , testProperty "a lost path is asked once a firing, the wait doubling, for ever" (once lostTimes)
    , testProperty "any of the last three challenges may be answered, and whether it had 1200 octets is known" (once answers)
    ]
  , testGroup "the peer's IDs, and packets outside every window"
    [ testProperty "the lowest ID no path uses; an empty one, for every path" (once spares)
    , testProperty "retired unasked: once, and never an empty one" (once retiredUnasked)
    , testProperty "a packet sent outside: in no flight, ack-eliciting, acknowledged or lost like any" (once outside)
    ]
  , testGroup "which addresses"
    [ testProperty "no other host is at a loopback, unspecified, multicast or broadcast address" (once ruledPaths)
    , testProperty "none before the handshake is confirmed, nor in closing; at a client, the server's alone" (once elsewhere)
    , testProperty "a packet copied from another address takes no slot" (once copied)
    , testProperty "a response waits for the budget" (once responseWaits)
    , testProperty "the address to go back to keeps its place once it has answered too" (once homeKept)
    , testProperty "four at most: the one longest unused goes, never the one in use, the one to go back to, nor the one moved to; one being validated last" (once slots)
    ]
  , testGroup "moving"
    [ testProperty "a probing packet from a new address is answered there, 1200 octets, and moves nothing; forgotten after three PTOs, its ID retired" (once probed)
    , testProperty "any other with the largest number moves the connection at once, and both addresses are challenged" (once moves)
    , testProperty "the challenge there overtaken by the other, and lost: no window halved; a packet of data lost with it halves one" (once challengeLost)
    , testProperty "one that is not the largest moves nothing" (once reordered)
    , testProperty "a new port and our same ID: the peer's ID and the window kept; a new IP: the ID kept, the window anew" (once rebound)
    , testProperty "without a spare ID nothing is sent there; the move is made when one comes, unless undone since" (once waitsForId)
    , testProperty "the ID in use retired by the packet that moves, and one given: it is for the new address" (once movesWithLast)
    , testProperty "and two given: the address left has the other, and is asked at once" (once movesWithSpare)
    , testProperty "an address with no octets left to ask it with takes none" (once noBudget)
    , testProperty "an ID retired where a challenge waits for its answer: another is taken when the next challenge goes" (once takenToAsk)
    , testProperty "an address left with a challenge out takes none for having been in use" (once leftTakesNone)
    , testProperty "the ID in use retired and none given: nothing is sent; when one comes, what had waited goes" (once withoutId)
    , testProperty "a move that waits for an ID outlives a revert, and not its path" (once waitsOn)
    , testProperty "back at a validated address: its window and RTT, sent to freely at once, and challenged again" (once returns)
    , testProperty "the size of a datagram is each path's own, and starts at 1200" (once sizes)
    , testProperty "the search for it starts when the address is validated, and what was lost before the move says nothing" (once searches)
    , testProperty "a probe out as the connection moves is forgotten; a size given up is not tried again" (once probesLeft)
    , testProperty "packets of another path that are lost say nothing of this one's size" (once othersLost)
    ]
  , testGroup "validating"
    [ testProperty "answered by whichever path; anything else answers nothing" (once answeredAnywhere)
    , testProperty "three times what was received: a challenge of 1200 for 400 octets, a small one for 399, asked again with 1200; a response before either" (once budget)
    , testProperty "data leaves the challenges their room" (once reserve)
    , testProperty "not answered: back to the last address validated, the other forgotten and its ID retired" (once fails)
    , testProperty "back to one that has no ID: it takes the failed one's" (once takesOver)
    , testProperty "and a third address that shared it waits for one of its own" (once sharedTaken)
    , testProperty "the same, of an address of ours: its token is still looked for" (once sameRemote)
    , testProperty "a PTO at the same moment sends no probe to the address gone back to" (once failsLate)
    , testProperty "a second move before the first is validated: still back to the last validated" (once twice)
    , testProperty "neither answers: challenges alone, at the address in use, until one is answered" (once neither)
    , testProperty "neither answers, but the first sent something since: asked in 1200 octets when there is room" (once neitherQuiet)
    , testProperty "the connection gone from there, the last of them may still be answered" (once lostThenLeft)
    , testProperty "one that answers after the peer has left it is gone back to" (once answersLate)
    , testProperty "but not if the peer had left it for an address validated before" (once answersLater)
    , testProperty "the old address fails while the new is not validated: it is kept" (once oldFails)
    , testProperty "but one that answered in few octets is gone back to before it" (once oldFailsFew)
    , testProperty "and not before it while it is validated" (once oldAnswersFew)
    , testProperty "one that answers as the client moves there is the one to go back to" (once answersMoving)
    , testProperty "an address that could not be asked at first has its three waits from when it is" (once askedLate)
    , testProperty "a datagram of 1200 refused by the socket: as a validation failed" (once refused)
    ]
  , testGroup "being challenged"
    [ testProperty "on the path in use, with a PING; the newest challenge alone" (once challengedHere)
    , testProperty "a flood on a validated path not in use is held by its window" (once flooded)
    , testProperty "at a client as well" (once clientAnswers)
    ]
  , testProperty "a close goes to the address in use, and the others are forgotten" (once closes)
  , testProperty "closed as a path is dropped for another: nothing of the new one" (once closedInMakePath)
  , testProperty "without entropy a challenge waits" (once noEntropy)
  , testProperty "any addresses, any answers: the bounds hold, and nothing is left over" anything
  ]

------------------------------------------------------------------------
-- Building

t0 :: Time
t0 = Time 1000000000

at :: Word64 -> Time
at ms = addDuration t0 (milliseconds ms)

cid :: Word8 -> ConnectionId
cid n = ConnectionId (B.replicate 8 n)

bytesOf :: ConnectionId -> ByteString
bytesOf (ConnectionId i) = i

tok :: Word8 -> ResetToken
tok n = ResetToken (B.replicate 16 n)

address :: Word8 -> Word64 -> PathInfo
address host port = PathInfo (Address (IPv4 0xc6336401) 443) (Address (IPv4 (0xc0000200 + fromIntegral host)) (fromIntegral port))

-- | Where the handshake was; the same host by another port; three other
-- hosts.
a, a', b, c, d :: PathInfo
a = address 1 50000
a' = address 1 50001
b = address 2 50000
c = address 3 50000
d = address 4 50000

ours, original :: ConnectionId
ours = cid 0x11
original = cid 0x22

-- | The client's ID and token of a sequence number.
peerIdOf :: Word64 -> ConnectionId
peerIdOf n = if n == 0 then cid 0x33 else cid (0x60 + fromIntegral n)

peerTokenOf :: Word64 -> ResetToken
peerTokenOf n = tok (0xa0 + fromIntegral n)

new :: Word64 -> Frame
new n = newPrior n 0

newPrior :: Word64 -> Word64 -> Frame
newPrior n prior = NewConnectionId n prior (bytesOf (peerIdOf n)) (let ResetToken t = peerTokenOf n in t)

-- | A server and all it gave back, with the octets of entropy drawn and
-- the client's next packet number.
data Run = Run { rConn :: Conn, rOuts :: [Output], rDrawn :: Int, rNext :: Word64, rNow :: Time }

-- | A fixed sequence of octets, no eight of them twice.
octets :: Int -> Int -> ByteString
octets from n = B.pack [ byte (i `div` 8) (i `mod` 8) | i <- [from .. from + n - 1] ]
  where byte w k = fromIntegral (mix (fromIntegral w) `shiftR` (8 * k)) :: Word8
        mix w = let z = (w + 1) * 0x9e3779b97f4a7c15 :: Word64 in z `xor` (z `shiftR` 29)

-- | Inputs at a time, the entropy topped up before each, as the shell
-- does; 'rOuts' is what these gave.
inputs :: Word64 -> [Input] -> Run -> Run
inputs ms is r0 = foldl' one r0 { rOuts = [], rNow = at ms } is
  where
    one r i =
      let n = entropyWanted (rConn r)
          (c', outs) = step (at ms) i (if n > 0 then addEntropy (octets (rDrawn r) n) (rConn r) else rConn r)
      in r { rConn = c', rOuts = rOuts r ++ outs, rDrawn = rDrawn r + n }

-- | A 1-RTT packet of the client's in a datagram of its own: from where,
-- to which of our IDs, its number, the datagram's octets, its frames.
packet :: PathInfo -> Word64 -> Word64 -> Int -> [Frame] -> [Input]
packet info sq pn size fs =
  [ DatagramArrived info size, PacketOpened info (Opening ApplicationSpace pn Current 0x40 (ConnectionId B.empty) sq) (encodeFrames fs) ]

-- | The client's next packet, in 1200 octets, to our first ID or another.
hear, hearNew :: Word64 -> PathInfo -> [Frame] -> Run -> Run
hear = hearTo 0 1200
hearNew = hearTo 1 1200

hearTo :: Word64 -> Int -> Word64 -> PathInfo -> [Frame] -> Run -> Run
hearTo sq size ms info fs r = probes (inputs ms (packet info sq (rNext r) size fs) r { rNext = rNext r + 1 })
  where
    -- a PTO's probes wait for the Timeout that the shell fires after the
    -- datagram
    probes r' = case deadlineOf r' of
      Just t | t <= at ms -> let r'' = inputs ms [Timeout] r' in r'' { rOuts = rOuts r' ++ rOuts r'' }
      _ -> r'

settingsHere :: ConnSettings
settingsHere = defaultConnSettings { csSkipPacketNumbers = False }

-- | A server confirmed at address 'a', whose client gave it so many IDs
-- more and lets it send much.
serverWith :: Word64 -> ConnSettings -> Run
serverWith spareIds st = hear 0 a (map new [1 .. spareIds] ++ [Ping]) (serverUnheard st)

-- | 'serverWith' before the client's packet of IDs, no entropy given.
serverUnheard :: ConnSettings -> Run
serverUnheard = serverOf (peerIdOf 0)

-- | The same, with the client's ID given.
serverOf :: ConnectionId -> ConnSettings -> Run
serverOf peer st = Run (fst (foldl' (\(c', os) i -> let (c'', o) = step t0 i c' in (c'', os ++ o)) (start, []) ready)) [] 0 0 t0
  where
    ready =
      [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
      , Tls [TlsKeys HandshakeSpace Write (KeyId 4), TlsKeys HandshakeSpace Read (KeyId 3)]
      , PacketOpened a (Opening HandshakeSpace 0 Current 0xe0 peer 0) (encodeFrames [Ping])
      , Tls [ TlsKeys ApplicationSpace Write (KeyId 6), TlsKeys ApplicationSpace Read (KeyId 5)
            , TlsDone "hq-interop" (encodeTransportParameters defaultTransportParameters
                { tpInitialSourceConnectionId = Just (bytesOf peer), tpInitialMaxData = 10000000
                , tpInitialMaxStreamDataUni = 10000000, tpInitialMaxStreamsUni = 1 } []) ]
      , LocalIds [(cid 0x81, tok 0x81)] ]
    start = fst (newConn st t0 (NewConn a (ours, tok 0x55) original Nothing peer False False B.empty) { ncValidated = True })

-- | And with an ACK of something it sent, so that its window and RTT are
-- the address's own, and a new address has others.
server :: Run
server = used settingsHere

used :: ConnSettings -> Run
used st = ackAll 2 a (inputs 1 [data' 100] (serverWith 3 st))

-- | Our 1-RTT datagrams: where to, the Destination Connection ID, the
-- octets, the packet number, the frames but PADDING.
data Sent = Sent { sTo :: PathInfo, sId :: ConnectionId, sSize :: Int, sNumber :: Word64, sFrames :: [Frame] }
  deriving (Eq, Show)

sent :: Run -> [Sent]
sent r = [ Sent info (ConnectionId (B.take 8 (B.drop 1 (outHeader p)))) (B.length (outHeader p) + B.length (outPayload p) + 16)
             (outNumber p) [ f | f <- either (const []) id (decodeFrames OneRtt (outPayload p)), notPadding f ]
         | Transmit info ds <- rOuts r, OutDatagram [p] <- ds, outKey p == KeyId 6 ]
  where notPadding f = case f of
          Padding _ -> False
          _ -> True

challenges :: Run -> [(PathInfo, Int, ByteString)]
challenges r = [ (sTo s, sSize s, x) | s <- sent r, PathChallenge x <- sFrames s ]

-- | The newest challenge to an address, if this step sent one.
challengeTo :: PathInfo -> Run -> ByteString
challengeTo info r = case [ x | (to, _, x) <- reverse (challenges r), to == info ] of
  x : _ -> x
  [] -> error ("no challenge to " ++ show info)

responses :: Run -> [(PathInfo, Int, ByteString)]
responses r = [ (sTo s, sSize s, x) | s <- sent r, PathResponse x <- sFrames s ]

retired :: Run -> [Word64]
retired r = [ n | s <- sent r, RetireConnectionId n <- sFrames s ]

-- | What was said of the paths.
events :: Run -> [Output]
events r = [ o | o <- rOuts r, about o ]
  where about o = case o of
          PathNew _ -> True
          PathValidated _ -> True
          PathActive _ -> True
          PathAbandoned _ -> True
          _ -> False

views :: Run -> [PathView]
views = connPaths . rConn

infos :: Run -> [PathInfo]
infos = map viewInfo . views

view :: PathInfo -> Run -> PathView
view info r = case [ v | v <- views r, viewInfo v == info ] of
  v : _ -> v
  [] -> error ("no path " ++ show info)

-- | The timers fired, one after another, up to a time; every step's
-- outputs kept.
until' :: Word64 -> Run -> Run
until' ms r0 = go r0 { rOuts = [] }
  where
    go r = case deadlineOf r of
      Just t | t <= at ms -> let r' = fire t r in go r' { rOuts = rOuts r ++ rOuts r' }
      _ -> r { rNow = at ms }
    fire t r = let n = entropyWanted (rConn r)
                   (c', outs) = step t Timeout (addEntropy (octets (rDrawn r) n) (rConn r))
               in r { rConn = c', rOuts = outs, rDrawn = rDrawn r + n, rNow = t }

-- | The timer now set: what a step that does nothing says.
deadlineOf :: Run -> Maybe Time
deadlineOf r = case reverse [ t | Deadline t <- snd (step (rNow r) (PacketDropped DuplicatePacket) (rConn r)) ] of
  t : _ -> Just t
  [] -> Nothing

-- | Everything of ours acknowledged, from an address, in a probing
-- packet's size of datagram.
ackAll :: Word64 -> PathInfo -> Run -> Run
ackAll = ackFrom 0

-- | From a number: one before it was refused by the socket, and to
-- acknowledge what was never sent is an error.
ackFrom :: Word64 -> Word64 -> PathInfo -> Run -> Run
ackFrom low ms info r = hear ms info [Ack n 0 [(low, n)] Nothing] r
  where n = S.nextPacketNumber (S.spaceIn ApplicationSpace (connSpaces (rConn r))) - 1

windowOf :: Run -> Int
windowOf = CC.ccWindow . R.congestion . connRecovery . rConn

contextNow :: Run -> ContextId
contextNow = R.contextInUse . connRecovery . rConn

data' :: Int -> Input
data' n = StreamSend (StreamId 3) [B.replicate n 7] False

streamed :: Run -> [(PathInfo, Int)]
streamed r = [ (sTo s, B.length x) | s <- sent r, Stream _ _ x _ <- sFrames s ]

------------------------------------------------------------------------
-- One validation

wentAt :: Word64 -> ByteString -> Bool -> PV.Validation -> PV.Validation
wentAt ms = PV.sent (at ms) (milliseconds 100)

validationTimes :: Property
validationTimes =
  let wait = milliseconds 100
      v0 = PV.start t0 wait
      v1 = wentAt 0 "11111111" True v0
      v2 = PV.fire (at 100) v1
      v3 = wentAt 100 "33333333" True . wentAt 100 "22222222" True <$> v2
      held = PV.fire (at 100) v0
      late = wentAt 290 "11111111" True <$> held
  in conjoin
       [ (PV.due v0, PV.toCome v0, PV.wakeAt v0) === (1, 3, at 100)
       , (PV.due v1, PV.toCome v1) === (0, 2)
       , (fmap PV.due v2, fmap PV.toCome v2, fmap PV.wakeAt v2) === (Just 2, Just 2, Just (at 300))
       , fmap PV.due v3 === Just 0
       , counterexample "one the budget held is still due, alone" ((fmap PV.due held, fmap PV.toCome held, fmap PV.wakeAt held) === (Just 1, Just 3, Just (at 300)))
       , counterexample "and never sent, given up" ((held >>= PV.fire (at 300)) === Nothing)
       , counterexample "sent late, it has its three waits" ((fmap PV.due late, fmap PV.toCome late, fmap PV.wakeAt late) === (Just 0, Just 2, Just (at 390)))
       , counterexample "two more, and twice the wait" (let two = PV.fire (at 390) =<< late in (fmap PV.due two, fmap PV.wakeAt two) === (Just 2, Just (at 590)))
       , counterexample "given up" ((v3 >>= PV.fire (at 300)) === Nothing)
       , counterexample "not lost" (PV.isLost v0 === False) ]

lostTimes :: Property
lostTimes =
  let go v = PV.fire (PV.wakeAt v) (wentAt 50 "11111111" False v)
      chain = take 40 (iterate (>>= go) (Just (PV.startLost t0 (milliseconds 100))))
      revived = PV.again (at 1000) (milliseconds 100) (wentAt 0 "11111111" True (PV.startLost t0 (milliseconds 100)))
  in conjoin
       [ fmap (fmap PV.wakeAt) (take 4 chain) === map (Just . at) [100, 300, 700, 1500]
       , counterexample "one at a time, outside the budget" (map (fmap (\v -> (PV.due v, PV.toCome v, PV.isLost v))) chain === replicate 40 (Just (1, 0, True)))
       , counterexample "none sent: one still" (fmap PV.due (PV.fire (at 100) (PV.startLost t0 (milliseconds 100))) === Just 1)
       , counterexample "the wait stops growing before it wraps" (maybe False ((> at 1000000) . PV.wakeAt) (last chain) === True)
       , (PV.isLost revived, PV.due revived, PV.wakeAt revived, PV.answer "11111111" revived) === (False, 1, at 1100, Just True) ]

answers :: Property
answers =
  let v = foldl' (\w (x, full) -> wentAt 0 x full w) (PV.start t0 (milliseconds 100))
            [("aaaaaaaa", True), ("bbbbbbbb", False), ("cccccccc", True), ("dddddddd", False)]
  in conjoin
       [ map (`PV.answer` v) ["aaaaaaaa", "bbbbbbbb", "cccccccc", "dddddddd", "eeeeeeee"] === [Nothing, Just False, Just True, Just False, Nothing]
       , PV.outstanding v === PV.maxChallenges ]

------------------------------------------------------------------------
-- IDs and packets

issuedTo :: Word64 -> I.Peers -> I.Peers
issuedTo n p = either (error . show) id (I.peerIssued n 0 (peerIdOf n) (peerTokenOf n) p)

peers3, peersEmpty :: I.Peers
peers3 = issuedTo 2 (issuedTo 1 (I.newPeers 4 (peerIdOf 0) Nothing Nothing))
peersEmpty = I.newPeers 4 (ConnectionId B.empty) Nothing Nothing

spares :: Property
spares = conjoin
  [ map (`I.spare` peers3) [[], [0], [0, 1], [1], [0, 1, 2]] === [Just 0, Just 1, Just 2, Just 0, Nothing]
  , map (`I.spare` peersEmpty) [[], [0]] === [Just 0, Just 0]
  , I.peerId 1 peers3 === Just (peerIdOf 1, Just (peerTokenOf 1))
  , I.peerId 0 peers3 === Just (peerIdOf 0, Nothing)
  , I.peerId 3 peers3 === Nothing ]

retiredUnasked :: Property
retiredUnasked =
  let once' = I.retireOurselves 1 peers3
      twice' = once' >>= I.retireOurselves 1 . I.retireSent 1
  in conjoin
       [ fmap I.retiring once' === Right [1], fmap (I.peerId 1) once' === Right Nothing
       , counterexample "not twice" (fmap I.retiring twice' === Right [])
       , counterexample "an empty one" (I.retireOurselves 0 peersEmpty === Right peersEmpty) ]

outside :: Property
outside =
  let sp0 = S.newSpace ApplicationSpace
      sp1 = S.packetSentOutside t0 Nothing 1200 sp0
      record = S.sentUpTo maxBound sp1
      sps = S.withSpace ApplicationSpace sp1 S.newSpaces
  in conjoin
       [ S.nextPacketNumber sp1 === S.nextPacketNumber sp0 + 1
       , S.bytesInFlight sp1 === 0
       , [ (sentNumber p, sentAckEliciting p, sentInFlight p, sentContext p, sentSize p) | p <- record ] === [(0, True, False, S.noContext, 1200)]
       , counterexample "in no context's flight" (R.inFlight (ContextId 0) sps === 0 .&&. R.inFlight S.noContext sps === 0)
       , counterexample "acknowledged" (either (const []) (map sentNumber . S.ackedSent . fst) (S.acknowledge 0 [(0, 0)] sp1) === [0]) ]

------------------------------------------------------------------------
-- Which addresses

ruledPaths :: Property
ruledPaths =
  let PathRule allowed = csPathRule defaultConnSettings
      v4 w = Address (IPv4 w) 1
      v6 hi lo = Address (IPv6 hi lo) 1
      mapped w = v6 0 (0xffff00000000 + w)
      ordinary = [v4 0xc0000201, v4 0x01010101, v4 0x0a000001, v4 0xdfffffff, v6 0x20010db800000000 1, v6 0xfe80000000000000 1, mapped 0xc0000201]
      loopback = [v4 0x7f000001, v4 0x7fffffff, v6 0 1, mapped 0x7f000001]
      nowhere = [v4 0, v4 0x00000001, v4 0xe0000001, v4 0xffffffff, v6 0 0, v6 0xff02000000000000 1, mapped 0, mapped 0xe0000001, mapped 0xffffffff]
  in conjoin
       [ counterexample "ordinary" ([ to | from <- ordinary ++ loopback, to <- ordinary, not (allowed from to) ] === [])
       , counterexample "loopback" ([ to | from <- ordinary, to <- loopback, allowed from to ] === [])
       , counterexample "loopback from loopback" ([ to | from <- loopback, to <- loopback, not (allowed from to) ] === [])
       , counterexample "nowhere" ([ to | from <- ordinary ++ loopback, to <- nowhere, allowed from to ] === []) ]

-- | How a packet to our first ID is admitted from an address.
admittedFrom :: PathInfo -> Conn -> Admit
admittedFrom info conn = admitPacket conn info 1200 (bytesOf ours) (Packet OneRtt (bytesOf ours) B.empty B.empty 0 0)

elsewhere :: Property
elsewhere =
  let early = fst (newConn settingsHere t0 (NewConn a (ours, tok 0x55) original Nothing (peerIdOf 0) False False B.empty) { ncValidated = True })
      closing = rConn (inputs 10 [Shutdown 0 B.empty] server)
      loop = PathInfo (pathLocal a) (Address (IPv4 0x7f000001) 50000)
      moved = rConn (hearNew 10 b [Ping] server)
      strict = serverWith 3 settingsHere { csPathRule = PathRule (\from to -> addrIP from == addrIP to) }
      client = rConn clientRun
  in conjoin
       [ counterexample "early" (admittedFrom b early === Refuse EarlyMove)
       , counterexample "closing" (admittedFrom b closing === Refuse AfterClose .&&. admittedFrom a closing =/= Refuse AfterClose)
       , counterexample "loopback" (admittedFrom loop (rConn server) === Refuse RefusedAddress)
       , counterexample "a rule of the caller's" (admittedFrom b (rConn strict) === Refuse RefusedAddress .&&. taken (admittedFrom a' (rConn strict)))
       , counterexample "anywhere else" (taken (admittedFrom b (rConn server)) .&&. taken (admittedFrom a moved))
       , counterexample "a client" (admittedFrom b client === Refuse UnknownServer) ]
  where
    taken x = counterexample (show x) $ case x of
      Refuse _ -> False
      _ -> True

copied :: Property
copied =
  let r1 = hear 10 a [Ping] server
      copy = inputs 11 (packet b 0 (rNext r1 - 1) 1200 [Ping]) r1
      undecryptable = inputs 12 [DatagramArrived b 1200, PacketUndecryptable b (Opening ApplicationSpace 90 Current 0x40 (ConnectionId B.empty) 0)] r1
      -- its octets are counted for the address once it is heard from, and
      -- only those of the datagram that made it a path
      then' = hearTo 1 100 13 b [Ping] copy
  in conjoin
       [ infos copy === [a], [ x | Dropped x <- rOuts copy ] === [DuplicatePacket], events copy === []
       , infos undecryptable === [a]
       , viewReceived (view b then') === 100 ]

-- | A short packet with a PATH_CHALLENGE: its response would be more than
-- three times what came, so it waits for more.
responseWaits :: Property
responseWaits =
  let short = hearTo 1 9 10 b [Ping, PathChallenge "12345678"] server
      more = hearTo 1 400 20 b [Ping] short
      toB r = [ x | (to, _, x) <- responses r, to == b ]
  in conjoin [ toB short === [], viewOwes (view b short) === True, toB more === ["12345678"] ]

-- | The address left answers, so nothing of it is being validated; the new
-- one has not, and may yet fail. Three more then ask for a slot.
homeKept :: Property
homeKept =
  let probe ms info = hearTo 1 1200 ms info [PathChallenge "12345678"]
      e = address 5 50000
      left = hearNew 10 b [Ping] server
      -- the address left answers its own challenge; b has not
      said = hearTo 0 1200 11 a [PathResponse (challengeTo a left)] left
      r = probe 14 e (probe 13 d (probe 12 c said))
  in conjoin
       [ (take 1 (infos said), viewHome (view a said), viewValidation (view a said)) === ([b], True, Nothing)
       , events r === [PathAbandoned c, PathNew e]
       , sort (infos r) === sort [a, b, d, e] ]

-- | Probed from b, c and d, one at a time, then from a fifth.
slots :: Property
slots =
  let probe ms info = hearTo 1 1200 ms info [PathChallenge "12345678"]
      three = probe 12 d (probe 11 c (probe 10 b server))
      e = address 5 50000
      five = probe 13 e three
      moved = hearNew 13 b [Ping] three                      -- a is to go back to, b in use
      crowded = probe 15 a' (probe 14 e moved)
      -- moved to e, without an ID: b, c and d have taken them
      waiting = hearNew 13 e [Ping] three
      after' = probe 14 a' waiting
      -- the one moved to the longest unused of all
      waits = hearTo 2 1200 10 e [Ping] (serverWith 0 settingsHere)
      full = foldl' (\r (ms, info) -> probe ms info r) waits [(11, b), (12, c), (13, d), (14, a')]
      -- b left, its validation running, and longest unused
      left = probe 13 d (probe 12 c (hear 11 a [Ping] (hearNew 10 b [Ping] server)))
      ranked = probe 14 e left
  in conjoin
       [ infos three === [a, d, c, b]
       , counterexample "the oldest" (sort (infos five) === sort [a, c, d, e] .&&. events five === [PathAbandoned b, PathNew e])
       , counterexample "moved" (sort (infos crowded) === sort [a, b, e, a'])
       , counterexample "waiting" (property (e `elem` infos waiting && e `elem` infos after'))
       , counterexample "waiting longest" (viewAwaited (view e full) .&&. sort (infos full) === sort [a, a', d, e])
       , counterexample "being validated" (sort (infos ranked) === sort [a, b, d, e] .&&. events ranked === [PathAbandoned c, PathNew e])
       , counterexample "never past four" (map (length . infos) [three, five, moved, crowded, waiting, after'] === replicate 6 4) ]

------------------------------------------------------------------------
-- Moving

probed :: Property
probed =
  let r1 = hearNew 10 b [PathChallenge "12345678"] server
      r2 = inputs 11 [data' 100] r1
      r3 = until' 5000 (ackAll 12 a r2)
      -- the first millisecond at which b is gone; three PTOs with the
      -- client's max_ack_delay of 25 ms
      gone r = head' [ ms | ms <- [10 ..], b `notElem` infos (until' ms r) ]
      Duration three = let Duration d1 = R.ptoPeriod (milliseconds 25) (connRecovery (rConn r1)) in Duration (3 * d1)
      later = hearNew 40 b [Padding 4] r1
      head' xs = case xs of { x : _ -> x; [] -> error "never gone" }
  in conjoin
       [ events r1 === [PathNew b]
       , counterexample "in no window" (map (\(to, _, _) -> to) (responses (hearNew 10 b [PathChallenge "12345678"] (inputs 5 [data' 60000] server))) === [b])
       , counterexample "three PTOs" (gone r1 === 10 + (three + 999999) `div` 1000000)
       , counterexample "after the last packet from there" (gone later === gone r1 + 30)
       , responses r1 === [(b, 1200, "12345678")]
       , [ sId s | s <- sent r1, sTo s == b ] === [peerIdOf 1]
       , counterexample "nothing asked of it" (challenges r1 === [])
       , counterexample "a response alone there, no PING" ([ sFrames s | s <- sent r1, sTo s == b ] === [[PathResponse "12345678"]])
       , counterexample "in no window" (contextNow r1 === ContextId 0 .&&. viewContext (view b r1) === S.noContext)
       , counterexample "data where it went before" (streamed r2 === [(a, 100)])
       , counterexample "told its token" ([ (i, t, u) | ToEndpoint (PeerToken i t u) <- rOuts r1 ] === [(b, peerTokenOf 1, True)])
       , events r3 === [PathAbandoned b], nub (retired r3) === [1], infos r3 === [a]
       , [ (i, t, u) | ToEndpoint (PeerToken i t u) <- rOuts r3 ] === [(b, peerTokenOf 1, False)] ]

moves :: Property
moves =
  let r1 = hearNew 10 b [Ping] server
      r2 = inputs 11 [data' 100] r1
      r3 = hearNew 20 b [PathResponse (challengeTo b r1)] r2
      r4 = hearNew 30 b [PathResponse (challengeTo a r1)] r3
      r5 = until' 5000 (ackAll 40 b r4)
  in conjoin
       [ events r1 === [PathNew b, PathActive b]
       , [ (to, n) | (to, n, _) <- challenges r1 ] === [(b, 1200), (a, 1200)]
       , counterexample "two challenges" (challengeTo b r1 =/= challengeTo a r1)
       , counterexample "a reset is judged by the token of the ID of its own address"
           (let r = hearTo 2 1200 11 c [Ping] r1 in map (`connResetTokens` rConn r) [a, b, c, d] === [[], [peerTokenOf 1], [peerTokenOf 2], []])
       , counterexample "each to its own ID" (nub [ (sTo s, sId s) | s <- sent r1 ] === [(b, peerIdOf 1), (a, peerIdOf 0)])
       , map viewInfo (views r1) === [b, a], map viewValidated (views r1) === [False, True], map viewHome (views r1) === [False, True]
       , counterexample "a new window" (contextNow r1 === ContextId 1 .&&. windowOf r1 === 12000)
       , counterexample "a challenge there is in its flight, the old address's in none"
           (map (`flying` r1) [ContextId 1, ContextId 0] === [1200, flying (ContextId 0) server])
       , streamed r2 === [(b, 100)]
       , events r3 === [PathValidated b], map viewHome (views r3) === [True, False]
       , events r4 === [PathValidated a]
       , counterexample "the old one forgotten" (events r5 === [PathAbandoned a] .&&. nub (retired r5) === [0])
       , counterexample "and its context" (R.contexts (connRecovery (rConn r5)) === [ContextId 1]) ]

-- | Of a move's challenges the second, to the old address, and what is
-- sent after it are acknowledged, and the first is not: it is lost by
-- the packet threshold. It leaves flight, and the window grows by what
-- was acknowledged and nothing more.
challengeLost :: Property
challengeLost =
  let r1 = hearNew 10 b [Ping] server
      first = head' [ sNumber s | s <- sent r1, sTo s == b ]
      r2 = foldl' (\r t -> inputs t [data' 100] r) r1 [11 .. 14]
      only = ackFrom (first + 1) 40 b r2
      firstData = head' [ sNumber s | s <- sent (inputs 11 [data' 100] r1), Stream {} <- sFrames s ]
      withData = ackFrom (firstData + 1) 40 b r2
      state r = (windowOf r, CC.ccSsthresh (R.congestion (connRecovery (rConn r))))
      lostIn r = [ sentNumber p | p <- S.lostPackets (S.spaceIn ApplicationSpace (connSpaces (rConn r))) ]
  in conjoin
       [ counterexample "the first is to the new address" ([ (sTo s, sNumber s) | s <- sent r1, PathChallenge _ <- sFrames s ] === [(b, first), (a, first + 1)])
       , counterexample "the challenge lost" (lostIn only === [first] .&&. flying (contextNow only) only === 0)
       , counterexample "no congestion event" (snd (state only) === Nothing .&&. fst (state only) >= 12000)
       , counterexample "data lost with it" (property (all (`elem` lostIn withData) [first, firstData]) .&&. state withData === (6000, Just 6000)) ]
  where head' xs = case xs of
          x : _ -> x
          [] -> error "not sent"

flying :: ContextId -> Run -> Int
flying k r = R.inFlight k (connSpaces (rConn r))

reordered :: Property
reordered =
  let r1 = inputs 10 (packet a 0 9 1200 [Ping]) server       -- 9, and then 5 from b
      r2 = inputs 11 (packet b 1 5 1200 [Ping]) r1
      -- the largest number, but probing: 5 is still not the largest of the others
      r3 = inputs 11 (packet b 1 12 1200 [PathChallenge "12345678", Padding 3, new 3]) r1
      r4 = inputs 12 (packet b 1 10 1200 [Ping]) r3
  in conjoin
       [ events r2 === [PathNew b], take 1 (infos r2) === [a]
       , events r3 === [PathNew b], take 1 (infos r3) === [a]
       , counterexample "above every other that was not probing" (events r4 === [PathActive b]) ]

rebound :: Property
rebound =
  let grown = ackAll 60 a (inputs 10 [data' 20000] server)
      port = hear 70 a' [Ping] grown
      host = hear 70 b [Ping] grown
      later = ackAll 80 b host
  in conjoin
       [ counterexample "grown" (windowOf grown > 12000)
       , counterexample "a port" ((contextNow port, windowOf port) === (contextNow grown, windowOf grown))
       , counterexample "the same RTT" (R.smoothedRtt (connRecovery (rConn port)) === R.smoothedRtt (connRecovery (rConn grown)))
       , counterexample "the same ID" (map viewNumber (views port) === [Just 0, Just 0] .&&. map viewPeerId (views port) === [peerIdOf 0, peerIdOf 0])
       , counterexample "the ID of ours that a uses now, not the one it used first"
           (map viewNumber (views (hearNew 71 b [Ping] (hearNew 70 a [Ping] grown))) === [Just 0, Just 0])
       , counterexample "a host" ((contextNow host, windowOf host) === (ContextId 1, 12000))
       , counterexample "the same ID there too" (map viewNumber (views host) === [Just 0, Just 0])
       , counterexample "forgotten, and its ID kept" (let r = until' 9000 (hear 90 b [PathResponse (challengeTo b host)] later) in retired r === [] .&&. infos r === [b]) ]

waitsForId :: Property
waitsForId =
  let none = serverWith 0 settingsHere
      r1 = hearNew 10 b [Ping, PathChallenge "12345678"] none
      r2 = inputs 11 [data' 100] r1
      comes = hearNew 20 b [new 1] r2
      elsewhere' = hear 20 a [new 1] r2                      -- a non-probing packet or not: NEW_CONNECTION_ID is probing
      undone = hear 20 a [Ping, new 1] r2
  in conjoin
       [ counterexample "a path, and nothing sent there" (events r1 === [PathNew b] .&&. [ s | s <- sent r1, sTo s == b ] === [])
       , take 1 (infos r1) === [a], (viewReceived (view b r1), viewOwes (view b r1)) === (1200, True)
       , streamed r2 === [(a, 100)]
       , counterexample "the packet that brings it" (events comes === [PathActive b] .&&. responses comes === [(b, 1200, "12345678")])
       , counterexample "the newest challenge, whenever the other came"
           (responses (hearNew 20 b [new 1] (hearNew 12 b [PathChallenge "87654321"] r2)) === [(b, 1200, "87654321")])
       , counterexample "from where it was" (events elsewhere' === [PathActive b])
       , counterexample "undone" (events undone === [] .&&. responses undone === [(b, 1200, "12345678")] .&&. challenges undone === [])
       , counterexample "kept while it waits" (sort (infos (until' 5000 r2)) === sort [a, b]) ]

-- | Found by the comparison with ngtcp2 (part 5e-ii): the address left
-- took the one ID there was, and the client, no longer there, heard
-- nothing more.
movesWithLast :: Property
movesWithLast =
  let moved = hearNew 10 b [Ping, newPrior 1 1] (serverWith 0 settingsHere)
      home = until' 3500 moved
  in conjoin
       [ events moved === [PathNew b, PathActive b]
       , map (\v -> (viewInfo v, viewNumber v)) (views moved) === [(b, Just 1), (a, Nothing)]
       , counterexample "and says so there" (retired moved === [0] .&&. nub (map sTo (sent moved)) === [b])
       , counterexample "a move that fails still has an ID to go back with" (map (\v -> (viewInfo v, viewNumber v)) (views home) === [(a, Just 1)]) ]

-- | The same with an ID more: the address left is asked at once.
movesWithSpare :: Property
movesWithSpare =
  let moved = hearNew 10 b [Ping, newPrior 2 1] (serverWith 1 settingsHere)
  in conjoin
       [ sort (map (\v -> (viewInfo v, viewNumber v)) (views moved)) === sort [(a, Just 2), (b, Just 1)]
       , sort (map (\(to, _, _) -> to) (challenges moved)) === sort [a, b] ]

-- | Found by the same comparison: neither address had answered, and the
-- one left had taken an ID while nothing could be sent there, so that
-- there was none for where the client went next.
noBudget :: Property
noBudget =
  let failed = until' 3500 (hearNew 10 b [Ping] (serverWith 1 settingsHere))
      more = hearTo 2 1200 3510 b [Ping, new 2] failed       -- b's ID, a having gone back to its own
      bare = hearTo 2 1200 3520 b [newPrior 3 1] more         -- a's
      moved = hearTo 3 1200 3530 c [Ping] bare
      heard = hearTo 2 1200 3530 a [new 4] bare
      numbers r = sort (map (\v -> (viewInfo v, viewNumber v)) (views r))
  in conjoin
       [ counterexample "a not asked" (numbers more === sort [(a, Just 0), (b, Just 2)] .&&. [ () | (to, _, _) <- challenges more, to == a ] === [])
       , counterexample "none taken" (numbers bare === sort [(a, Nothing), (b, Just 2)])
       , counterexample "followed at once" (numbers moved === sort [(a, Nothing), (b, Just 2), (c, Just 3)])
       , counterexample "heard from, it is asked" (numbers heard === sort [(a, Just 3), (b, Just 2)] .&&. take 1 [ to | (to, _, _) <- challenges heard ] === [a]) ]

-- | Found by the same comparison: the address left had taken an ID that
-- it sent nothing to, and there was none for where the client went next.
takenToAsk :: Property
takenToAsk =
  let left = hearNew 10 b [Ping] (serverWith 2 settingsHere)
      both = hearNew 20 b [newPrior 3 2] left                 -- a's ID and b's
      moved = hearTo 2 1200 30 c [Ping] both
      given = hearTo 2 1200 40 c [new 4] moved
      asks = until' 1100 given
      numbers r = sort (map (\v -> (viewInfo v, viewNumber v)) (views r))
  in conjoin
       [ counterexample "both asked" (sort (map (\(to, _, _) -> to) (challenges left)) === sort [a, b])
       , counterexample "b alone sends" (numbers both === sort [(a, Nothing), (b, Just 2)])
       , counterexample "followed at once" (events moved === [PathNew c, PathActive c] .&&. numbers moved === sort [(a, Nothing), (b, Just 2), (c, Just 3)])
       , counterexample "not for being there" (numbers given === numbers moved)
       , counterexample "asked again" (numbers asks === sort [(a, Just 4), (b, Just 2), (c, Just 3)] .&&. length [ () | (to, _, _) <- challenges asks, to == a ] === 2) ]

-- | Found by the same comparison: the address in use, about to be left,
-- took one as such.
leftTakesNone :: Property
leftTakesNone =
  let left = hearNew 10 b [Ping] (serverWith 2 settingsHere)
      back = hearTo 2 1200 20 a [Ping, newPrior 3 2] left     -- a's ID and b's
      moved = hearTo 3 1200 30 c [Ping] back
      numbers r = sort (map (\v -> (viewInfo v, viewNumber v)) (views r))
  in conjoin
       [ counterexample "a alone sends" (numbers back === sort [(a, Just 2), (b, Nothing)])
       , counterexample "followed at once" (events moved === [PathNew c, PathActive c] .&&. numbers moved === sort [(a, Just 2), (b, Nothing), (c, Just 3)]) ]

-- | A server whose client gave it two IDs, the second retired since, with
-- a path that is forgotten; so that the first can be retired without
-- another ('bared').
oneId :: Run
oneId = ackAll 3000 a (until' 2999 (ackAll 12 a (hearNew 10 b [PathChallenge "12345678"] (serverWith 1 settingsHere))))

bared :: Frame
bared = newPrior 1 1

withoutId :: Property
withoutId =
  let full = inputs 3001 [data' 60000] oneId
      bare = hear 3002 a [bared] full
      more = inputs 3003 [data' 10] (hear 3003 a [MaxData 20000000] bare)
      comes = hear 3004 a [newPrior 2 1] more
      -- and with no window in the way
      idle = inputs 3003 [data' 10] (hear 3002 a [bared] oneId)
      -- an address that no longer answers, its ID retired by a packet from
      -- another
      lost = until' 3500 (hearNew 10 b [Ping] (serverWith 1 settingsHere))
      unnamed = hearTo 2 1200 3501 c [bared] lost
      handed r = [ n | ToEndpoint n <- rOuts (inputs 3003 [Shutdown 0 B.empty] r), closes n ]
      closes n = case n of { ConnClosing {} -> True; ConnDraining _ -> True; _ -> False }
  in conjoin
       [ counterexample "one ID" (retiredOf oneId === [1] .&&. map viewNumber (views oneId) === [Just 0])
       , map viewNumber (views bare) === [Nothing], sent bare === [], sent more === [], sent idle === []
       , map viewNumber (views comes) === [Just 2]
       , counterexample "a PTO" (streamed (until' 5000 comes) =/= [])
       -- closed there, no stand-in sends the close to the retired ID either
       , counterexample "closed" (case handed bare of { [ConnDraining _] -> property True; other -> counterexample (show other) False })
       , counterexample "closed with one" (case handed oneId of { [ConnClosing _ p _ _] -> p === a; other -> counterexample (show other) False })
       , counterexample "nor a challenge" (fmap PV.isLost (viewValidation (view a unnamed)) === Just True .&&. viewNumber (view a unnamed) === Nothing
                                           .&&. sent (until' 25000 unnamed) === []) ]
  where retiredOf r = [ n | n <- [0, 1], isNothing (I.peerId n (connPeerIds (rConn r))) ]

waitsOn :: Property
waitsOn =
  let r1 = hearTo 2 1200 20 c [Ping] (hearNew 10 b [Ping] (serverWith 1 settingsHere))
      home = hear 30 a [PathResponse (challengeTo a (hearNew 10 b [Ping] (serverWith 1 settingsHere)))] r1
      reverted = until' 3500 home
      comes = hear 3501 a [new 2] reverted
      -- b, left with its validation running, its ID retired, is moved to;
      -- the validation fails, and b is heard from as if new
      r2 = hear 30 a [newPrior 2 2] (hear 20 a [Ping] (hearNew 10 b [Ping] (serverWith 1 settingsHere)))
      r3 = until' 6000 (hearNew 40 b [Ping] r2)
      r4 = hearNew 6001 b [PathChallenge "12345678", newPrior 3 2] r3
  in conjoin
       [ viewAwaited (view c r1) === True, take 1 (infos r1) === [b]
       , counterexample "reverted" (take 1 (infos reverted) === [a] .&&. viewAwaited (view c reverted) === True)
       , counterexample "followed" (events comes === [PathActive c])
       , counterexample "awaited" (viewAwaited (view b (hearNew 40 b [Ping] r2)) === True)
       , counterexample "forgotten" (infos r3 === [a])
       , counterexample "and moves nothing" (events r4 === [PathNew b]) ]

returns :: Property
returns =
  let grown = ackAll 60 a (inputs 10 [data' 20000] server)
      away = hearNew 70 b [Ping] grown
      valid = hearNew 80 b [PathResponse (challengeTo b away), PathResponse (challengeTo a away)] away
      back = hear 90 a [Ping] valid
      full = inputs 91 [data' 60000] back
      sentThere = sum [ sSize s | s <- sent full, sTo s == a ]
      soon = hear 75 a [Ping] away
  in conjoin
       [ (contextNow back, windowOf back) === (contextNow grown, windowOf grown)
       , events back === [PathActive a]
       , counterexample "both challenged again" (map (\(to, _, _) -> to) (challenges back) === [a, b])
       , map viewValidated (views back) === [True, True]
       , counterexample ("more than three times what came: " ++ show sentThere) (connAllowance (rConn back) === maxBound)
       , property (sentThere > 3600)
       , counterexample "a validation running goes on" (challenges soon === [])
       , counterexample "and keeps its path" (b `elem` infos (until' 900 soon))
       -- its RTT known, and a context for the challenge there
       , counterexample "b's context kept" (R.contexts (connRecovery (rConn back)) === [ContextId 0, ContextId 1]) ]

sizes :: Property
sizes =
  let probing = settingsHere { csMaxDatagram = 1472, csMtuProbeAfter = 0 }
      (r1, big) = searched (used probing)
      away = hearNew 2000 b [Ping] r1
      sent' = inputs 2001 [data' 5000] away
      back = hear 2010 a [Ping] sent'
  in conjoin
       [ counterexample "found" (big > 1200)
       , viewSize a away === big, viewSize b away === 1200
       , counterexample "there" (maximum (0 : [ sSize s | s <- sent sent', sTo s == b ]) <= 1200)
       , counterexample "back" (connPathMtuSize back === big)
       , counterexample "the window's too, though the port alone changed"
           (map (CC.ccMds . R.congestion . connRecovery . rConn) [r1, hear 2000 a' [Ping] r1] === [big, 1200])
       , counterexample "refused by the socket, there" (viewSize a (inputs 2002 [SendFailed a [] big] away) === 1200) ]
  where
    viewSize info = pmSize . viewMtu . view info
    connPathMtuSize = pmSize . connPathMtu . rConn

-- | A path's size searched for until nothing more is tried: every probe
-- acknowledged.
searched :: Run -> (Run, Int)
searched = searchedFrom 100

searchedFrom :: Word64 -> Run -> (Run, Int)
searchedFrom = go (20 :: Int)
  where
    go n ms r
      | n == 0 = (r, pmSize (connPathMtu (rConn r)))
      | otherwise = let r1 = inputs ms [Probe 0] r in go (n - 1) (ms + 20) (ackFrom 1 (ms + 10) (viewInfo (firstOf (views r1))) r1)
    firstOf vs = case vs of
      v : _ -> v
      [] -> error "no path"

searches :: Property
searches =
  let probing = settingsHere { csMaxDatagram = 1472, csMtuProbeAfter = 0 }
      (r1, big) = searched (used probing)
      away = hearNew 2000 b [Ping] (inputs 1990 [data' 9000] r1)
      quiet = inputs 2001 [data' 3000] away
      valid = hearNew 2010 b [PathResponse (challengeTo b away)] quiet
      probe = inputs 2011 [data' 100] valid
      -- everything sent to a before the move is lost: b's size, and a's,
      -- stay
      lost = hearNew 2400 b [let n = sNumber (last (sent valid')) in Ack n 0 [(n, n)] Nothing] valid'
      valid' = inputs 2020 [data' 6000] probe
      larger r = [ sSize s | s <- sent r, sTo s == b, sSize s > 1200 ]
  in conjoin
       [ counterexample "none before" (larger away ++ larger quiet === [])
       , counterexample "after" (not (null (larger valid ++ larger probe ++ larger valid')))
       , counterexample "a's as it was" (pmSize (viewMtu (view a lost)) === big) ]

probesLeft :: Property
probesLeft =
  let -- confirmed, it has a probe of the largest size out, at a
      out = serverWith 3 probing
      tried = maybe [] pure (pmOut (viewMtu (view a out)))
      roundTrip ms r = let away = hearNew ms b [Ping] r
                           there = hearNew (ms + 10) b [PathResponse (challengeTo b away), PathResponse (challengeTo a away)] away
                           back = hear (ms + 20) a [Ping] there
                       in [back, hear (ms + 30) a [PathResponse (challengeTo a back)] back]
      larger rs = [ sSize s | r <- rs, s <- sent r, sTo s == a, sSize s > 1200 ]
      afterwards rs = let r = last rs in rs ++ [inputs (millisOf r + 10) [Probe 0] r]
      -- that size refused, the next found
      (found, size) = searchedFrom 200 (inputs 110 [ SendFailed a [(ApplicationSpace, n)] big | (n, big) <- take 1 tried ] out)
  in conjoin
       [ counterexample "one out" (map snd tried === [1472])
       , counterexample "another goes" (larger (afterwards (roundTrip 120 out)) =/= [])
       , size === 1464
       , counterexample "searched" (larger (afterwards (roundTrip 1000 found)) === []) ]
  where probing = settingsHere { csMaxDatagram = 1472, csMtuProbeAfter = 0 }

-- | Both a and its other port carry large datagrams. From a go four large
-- ones, each with three small ones after it; at the other port, the small
-- ones are acknowledged, three at a time: four loss events in a row of
-- nothing but large ones, a path that has shrunk, if they were its own.
othersLost :: Property
othersLost =
  let (r1, big) = searched (used settingsHere { csMaxDatagram = 1472, csMtuProbeAfter = 0 })
      away = hearNew 1000 a' [Ping] (hear 995 a [Ping] r1)
      -- its search takes one probe; a is not forgotten meanwhile
      r2 = ackAll 1020 a' (hearNew 1010 a' [PathResponse (challengeTo a' away), PathResponse (challengeTo a away)] away)
      back = ackAll 1040 a (hear 1030 a [Ping] r2)
      (r3, groups) = foldl' group (back, []) [1050, 1060, 1070, 1080]
      group (r, gs) ms = let rs = tail' (scanl (\x (k, n) -> inputs (ms + k) [data' n] x) r [(0, 1400), (1, 10), (2, 10), (3, 10)])
                         in (last rs, gs ++ [[ (sNumber s, sSize s) | x <- rs, s <- sent x, sTo s == a ]])
      there = hearNew 1090 a' [Ping] r3
      acked = foldl' (\r (k, g) -> let n = fst (last g) in hearNew (1091 + k) a' [Ack n 0 [(n - 2, n)] Nothing] r) there (zip [0 ..] groups)
      tail' = drop 1
  in conjoin
       [ (big, pmSize (connPathMtu (rConn r2))) === (1472, 1472)
       , counterexample "one large, three small" (map (map ((> 1200) . snd)) groups === replicate 4 [True, False, False, False])
       , take 1 (infos acked) === [a']
       , counterexample "lost" (property (flying (contextNow acked) acked < flying (contextNow there) there))
       , pmSize (viewMtu (view a' acked)) === 1472 ]

millisOf :: Run -> Word64
millisOf r = let Time t = rNow r in (t - 1000000000) `div` 1000000

------------------------------------------------------------------------
-- Validating

answeredAnywhere :: Property
answeredAnywhere =
  let r1 = hearNew 10 b [Ping] server
      by info = hearTo (if info == a then 0 else 1) 1200 20 info
      wrong = by b [PathResponse "nothing!"] r1
  in conjoin
       [ events (by b [PathResponse (challengeTo b r1)] r1) === [PathValidated b]
       , counterexample "by the old address" (events (by a [PathResponse (challengeTo b r1)] r1) === [PathValidated b])
       , counterexample "by neither" (events (by c [PathResponse (challengeTo b r1)] r1) === [PathNew c, PathValidated b])
       , counterexample "never sent" (events wrong === [] .&&. map viewValidated (views wrong) === [False, True])
       , counterexample "twice" (events (by b [PathResponse (challengeTo b r1)] (by b [PathResponse (challengeTo b r1)] r1)) === []) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-8.2.1
-- # Sending UDP datagrams of this size
-- # ensures that the network path from the endpoint to the peer can be
-- # used for QUIC; see Section 14.
budget :: Property
budget =
  let move size = hearTo 1 size 10 b [Ping] server
      toB r = [ n | (to, n, _) <- challenges r, to == b ]
      small = move 399
      larger' = hearTo 1 1200 20 b [PathResponse (challengeTo b small)] small
      done = hearTo 1 1200 30 b [PathResponse (challengeTo b larger')] larger'
      tiny = move 30
      nothing' = move 9
      -- validated by an answer from the other address, with nothing to
      -- send but what is out already; the same host, so its RTT is known
      -- and a PTO comes long before a validation's timer
      moved = hearTo 1 400 10 a' [Ping] server
      byOther = hear 20 a [PathResponse (challengeTo a' moved)] moved
      -- a client whose ID is empty: the shortest header
      nameless = hearTo 1 30 10 b [Ping] (hear 0 a [Ping] (serverOf (ConnectionId B.empty) settingsHere))
      -- 180 octets, for a response and a challenge
      asking = hearTo 1 60 10 b [Ping, PathChallenge "12345678"] server
      -- 1200, all of them for the response
      filled = hearTo 1 400 10 b [Ping, PathChallenge "12345678"] server
      later = hearTo 1 400 20 b [Ping] filled
      -- the octets come with a packet that brings nothing, and only then
      arrived = inputs 20 [DatagramArrived b 400] nothing'
      dropped = [ inputs 20 [i] arrived | i <- [PacketDropped DuplicatePacket, PacketUndecryptable b (Opening ApplicationSpace 99 Current 0x40 (ConnectionId B.empty) 1), Timeout] ]
      newer = hearTo 1 400 20 b [Ping, PathChallenge "87654321"] filled
  in conjoin
       [ toB (move 400) === [1200]
       , counterexample "399" (all (\n -> n >= 30 && n < 100) (toB small) .&&. length (toB small) === 1)
       , counterexample "validated, but not for 1200 octets" (viewValidated (view b larger') .&&. events larger' === [])
       , counterexample "nor yet to go back to" (viewHome (view b larger') === False)
       , toB larger' === [1200]
       , counterexample "a PTO may go" (map (maybe False (<= at 500) . deadlineOf) [moved, byOther] === [False, True])
       , counterexample "30 octets at least" (map sSize [ s | s <- sent nameless, sTo s == b ] === [30])
       , counterexample "a response waits for no challenge to come" ([ (to, x) | (to, _, x) <- responses asking ] === [(b, "12345678")] .&&. length (toB asking) === 1)
       , counterexample "nor for one due, which has what it leaves" (responses filled === [(b, 1200, "12345678")] .&&. toB filled === [])
       , counterexample "and goes when there is more" (toB later === [1200] .&&. responses later === [])
       , counterexample "but not before the packets with them are read" (responses newer === [(b, 1200, "87654321")] .&&. toB newer === [])
       , counterexample "one dropped too" (toB arrived === [] .&&. isJust (deadlineOf arrived) .&&. map toB dropped === [[1200], [1200], [1200]])
       , events done === [PathValidated b], isNothing (viewValidation (view b done)) === True
       , counterexample "90 octets" (sum (toB tiny) <= 90 .&&. toB tiny =/= [])
       , counterexample "27 octets: none" (toB nothing' === [])
       , counterexample "counted" ([ (viewReceived v, viewSent v) | v <- [view b tiny] ] === [(30, sum (toB tiny))]) ]

reserve :: Property
reserve =
  let r1 = hearTo 1 1000 10 b [Ping] server
      r2 = inputs 11 [data' 60000] r1
      toB r = sum [ sSize s | s <- sent r, sTo s == b ]
      r3 = until' 1200 r2
      later = [ (to, n) | (to, n, _) <- challenges r3, to == b ]
  in conjoin
       [ counterexample "some data" (property (toB r2 > 1000))
       , counterexample "room for two" (toB r1 + toB r2 <= 3000 - 128)
       , counterexample "which go" (length later === 2)
       , counterexample "within the budget" (toB r1 + toB r2 + toB r3 <= 3000) ]

fails :: Property
fails =
  let r1 = inputs 11 [data' 100] (hearNew 10 b [Ping] server)
      r2 = hear 20 a [PathResponse (challengeTo a (hearNew 10 b [Ping] server))] r1
      times = [ (t, map (\(to, _, _) -> to) (challenges r)) | t <- [1033, 3090], let r = until' t r2 ]
      gone = until' 3090 r2
      rest = inputs 3091 [data' 100] gone
  in conjoin
       [ counterexample (show times) (map (length . filter (== b) . snd) times === [0, 2])
       , events gone === [PathActive a, PathAbandoned b]
       , infos gone === [a], contextNow gone === ContextId 0
       , counterexample "retired" (nub (retired gone) === [1])
       , counterexample "a, challenged again, is still validated" (viewValidated (view a gone))
       , counterexample "data goes back" (map fst (streamed rest) === [a])
       , counterexample "what was sent to b too" (R.contexts (connRecovery (rConn (ackAll 3095 a rest))) === [ContextId 0]) ]

takesOver :: Property
takesOver =
  let r1 = hearNew 10 b [Ping] (serverWith 1 settingsHere)
      r2 = hear 20 a [PathResponse (challengeTo a r1)] r1
      r3 = hearNew 30 b [newPrior 2 2] r2                    -- 2 alone is left, and b has it
      gone = until' 3500 r3
      rest = inputs 3501 [data' 100] gone
  in conjoin
       [ map viewNumber (views r3) === [Just 2, Nothing]
       , infos gone === [a], map viewNumber (views gone) === [Just 2], viewPeerId (view a gone) === peerIdOf 2
       , counterexample "kept" (2 `notElem` retired gone)
       , counterexample "its token is a's" ([ (i, t, u) | ToEndpoint (PeerToken i t u) <- rOuts gone ] === [(a, peerTokenOf 2, True), (b, peerTokenOf 2, False)])
       , counterexample "data goes" (streamed rest === [(a, 100)])
       , counterexample "but one left first"
           (let spare = until' 3500 (hearNew 31 b [new 3] r3) in (map viewNumber (views spare), 2 `elem` retired spare) === ([Just 3], True)) ]

-- | c is b behind a NAT that moved, and has its ID when b fails: a and c
-- must not both use it, and a needs it.
sharedTaken :: Property
sharedTaken =
  let r1 = hearTo 2 1200 10 b [Ping] (serverWith 1 settingsHere)
      r2 = hear 20 a [PathResponse (challengeTo a r1)] r1
      r3 = hearTo 2 1200 30 b [newPrior 2 2] r2
      both = hearTo 2 1200 3000 c [PathChallenge "12345678"] (until' 2999 r3)
      gone = until' 3500 both
      asks = hearTo 2 1200 3510 c [PathChallenge "87654321"] gone
      given = hear 3520 a [new 3] asks
      -- d comes to the ID of ours that a last did
      probing = hearTo 0 1200 3510 d [PathChallenge "87654321"] gone
      moved = hearTo 0 1200 3511 d [Ping] probing
      -- a has an ID of its own again
      own = hearTo 0 1200 3512 d [PathChallenge "87654321"] (hear 3511 a [newPrior 3 3] gone)
      numbers r = sort (map (\v -> (viewInfo v, viewNumber v)) (views r))
      told r = [ (i, t, u) | ToEndpoint (PeerToken i t u) <- rOuts r ]
  in conjoin
       [ numbers both === sort [(a, Nothing), (b, Just 2), (c, Just 2)]
       , numbers gone === sort [(a, Just 2), (c, Nothing)]
       , counterexample "its token is a's alone" (sort (told gone) === sort [(a, peerTokenOf 2, True), (b, peerTokenOf 2, False), (c, peerTokenOf 2, False)])
       , counterexample "nothing to c" ([ s | s <- sent asks, sTo s == c ] === [])
       , counterexample "nor does one that would share it with a" (lookup d (numbers probing) === Just Nothing .&&. [ s | s <- sent probing, sTo s == d ] === [])
       , counterexample "unless the client moves there" (lookup d (numbers moved) === Just (Just 2) .&&. take 1 (infos moved) === [d])
       , counterexample "or a has another" (map (`lookup` numbers own) [a, d] === [Just (Just 3), Just (Just 3)])
       , counterexample "until it has one" (numbers given === sort [(a, Just 2), (c, Just 3)] .&&. responses given === [(c, 1200, "87654321")]) ]

-- | The client moves to another address of ours, keeping its own, and it
-- fails. The endpoint knows tokens by the client's address, so the one that
-- a takes over is told and never untold; one that a does not take is.
sameRemote :: Property
sameRemote =
  let there = a { pathLocal = Address (IPv4 0xc6336402) 443 }
      r1 = hearTo 2 1200 10 there [Ping] (serverWith 1 settingsHere)
      r2 = hear 20 a [PathResponse (challengeTo a r1)] r1
      r3 = hearTo 2 1200 30 there [newPrior 2 2] r2
      gone = until' 3500 r3
      told r = [ (i, t, u) | ToEndpoint (PeerToken i t u) <- rOuts r ]
  in conjoin
       [ take 1 (infos r1) === [there], map viewNumber (views r3) === [Just 2, Nothing]
       , infos gone === [a], map viewNumber (views gone) === [Just 2]
       , counterexample "told for a" (told gone === [(a, peerTokenOf 2, True)])
       , counterexample "each its own ID" (told (until' 3500 (hear 31 a [new 2] r2)) === [(there, peerTokenOf 1, False)]) ]

-- | The timers fire late, a PTO's and the failed validation's in one
-- step: what was owed to the address left is not sent as a probe.
failsLate :: Property
failsLate =
  let r1 = inputs 11 [data' 100] (hearNew 10 b [Ping] server)
      r2 = until' 2900 (hear 20 a [PathResponse (challengeTo a (hearNew 10 b [Ping] server))] r1)
      late = inputs 9000 [Timeout] r2
  in conjoin
       [ events late === [PathActive a, PathAbandoned b]
       , counterexample "challenged alone, the ID retired" (nub [ f | s <- sent late, f <- sFrames s, notAsking f ] === [RetireConnectionId 1]) ]
  where notAsking f = case f of
          PathChallenge _ -> False
          _ -> True

twice :: Property
twice =
  let r1 = hearNew 10 b [Ping] server
      r2 = hearTo 2 1200 20 c [Ping] r1
      r3 = until' 6000 (hear 30 a [PathResponse (challengeTo a r1)] r2)
  in conjoin
       [ events r2 === [PathNew c, PathActive c], map viewHome (views r2) === [False, True, False], take 2 (infos r2) === [c, a]
       , counterexample "one window for both, neither answered" (contextNow r2 === contextNow r1)
       , [ e | e <- events r3, e == PathActive a ] === [PathActive a]
       , infos r3 === [a]
       , counterexample "nor for a third and a fourth" (map contextNow [r4, r5] === [contextNow r1, contextNow r1] .&&. map (length . infos) [r4, r5] === [4, 4])
       , counterexample "nor going back and on again" (contextNow onward === ContextId 2 .&&. windowOf onward === 12000 .&&. contextNow back === ContextId 0) ]
  where
    r2' = hearTo 2 1200 20 c [Ping] (hearNew 10 b [Ping] server)
    r4 = hearTo 2 1200 21 d [Ping] r2'
    r5 = hearTo 2 1200 22 b [Ping] r4
    -- back at a, whose window is its own again, and then to another host
    back = hear 23 a [Ping] (hearNew 10 b [Ping] server)
    onward = hearTo 2 1200 24 c [Ping] back

neither :: Property
neither =
  let r1 = hearNew 10 b [Ping] server
      lost = until' 3500 r1
      asked = inputs 3501 [data' 3000] lost
      longer = until' 25000 asked
      gaps = [ sTo s | s <- sent longer ]
      found = hear 25010 a [PathResponse (challengeTo a longer)] longer
      -- heard from, but not answered: the budget again
      sign = hearTo 0 300 25010 a [Ping] longer
  in conjoin
       [ events lost === [PathActive a, PathAbandoned b] .||. events lost === [PathAbandoned b, PathActive a]
       , infos lost === [a], viewValidated (view a lost) === False
       , counterexample "challenged as lost" (fmap PV.isLost (viewValidation (view a lost)) === Just True)
       , counterexample "no data" (streamed asked ++ streamed longer === [])
       , counterexample "challenges alone" (nub [ length (sFrames s) | s <- sent longer ] === [1] .&&. length (challenges longer) === length (sent longer))
       , counterexample "ever fewer" (length gaps >= 3 && length gaps <= 6)
       , counterexample "small" (all (\(_, n, _) -> n >= 30 && n < 100) (challenges longer))
       , counterexample "found" (viewValidated (view a found) .&&. map fst (streamed found) =/= [])
       , counterexample "a sign" (viewValidated (view a sign) === False .&&. fmap PV.isLost (viewValidation (view a sign)) === Just False)
       , counterexample "within its budget" (sum [ sSize s | s <- sent sign ] <= 900) ]

-- | Found by the comparison with ngtcp2 (test-ngtcp2/PathDiff.hs): the
-- first address has failed, and sends a probe, before the client's own
-- fails too.
neitherQuiet :: Property
neitherQuiet =
  let r1 = until' 2000 (hearNew 10 b [Ping] server)
      r2 = until' 3199 (hearTo 2 1200 2010 c [Ping] r1)
      probe = hearTo 0 1200 3200 a [PathChallenge "12345678"] r2
      lost = until' 60000 probe
      sizes = [ n | (to, n, _) <- challenges lost, to == a ]
  in conjoin
       [ infos lost === [a], viewValidated (view a lost) === False
       , counterexample "failed before" (viewValidated (view a r2) === False .&&. viewReceived (view a r2) === 0)
       , counterexample "the answer first" ([ n | (_, n, _) <- responses probe ] === [1200])
       , counterexample "then one of 1200 octets, for which there is room" (take 1 sizes === [1200])
       , counterexample "then small, an ACK having had some" (length sizes > 2 .&&. all (< 100) (drop 1 sizes) === True)
       , counterexample "each counted" (viewSent (view a lost) === sum [ sSize s | s <- sent probe ++ sent lost, sTo s == a ]) ]

-- | Found by the comparison with ngtcp2 (test-ngtcp2/PathDiff.hs).
lostThenLeft :: Property
lostThenLeft =
  let lost = until' 3500 (hearNew 10 b [Ping] server)
      left = hearNew 3510 b [Ping] lost
      reply = hearNew 3520 b [PathResponse (challengeTo a lost)] left
  in conjoin
       [ infos left === [b, a], viewValidated (view a left) === False
       , counterexample "answered" (viewValidated (view a reply) === True) ]

answersLate :: Property
answersLate =
  let r1 = hearNew 10 b [Ping] server
      r2 = hearTo 2 1200 20 c [Ping] r1
      r3 = hearNew 30 b [PathResponse (challengeTo b r1)] r2
      r4 = until' 9000 r3
  in conjoin
       [ take 1 (infos r3) === [c]
       , [ i | i <- infos r3, viewHome (view i r3) ] === [b]
       , counterexample "gone back to" (take 1 (infos r4) === [b]) ]

answersLater :: Property
answersLater =
  let r1 = hearNew 10 b [Ping] server
      r2 = hearNew 20 a [Ping] r1
      r3 = hearNew 30 b [PathResponse (challengeTo b r1)] r2
      r4 = hearTo 2 1200 40 c [Ping] r3
      r5 = until' 9000 r4
  in conjoin
       [ take 1 (infos r2) === [a]
       , [ i | i <- infos r4, viewHome (view i r4) ] === [a]
       , counterexample "gone back to" (take 1 (infos r5) === [a]) ]

oldFails :: Property
oldFails =
  let -- b was moved to at 10, and again from c at 2900: a's validation, begun
      -- at 10, fails while c's runs
      r1 = hearNew 10 b [Ping] server
      r2 = hearTo 2 1200 2900 c [Ping] (until' 2899 r1)
      r3 = until' 3300 r2
      r4 = until' 9000 r3
  in conjoin
       [ counterexample "kept" (a `elem` infos r3 .&&. viewValidated (view a r3) === False .&&. viewHome (view a r3) === True)
       , take 1 (infos r3) === [c]
       , counterexample "and gone back to, to be asked" (infos r4 === [a] .&&. fmap PV.isLost (viewValidation (view a r4)) === Just True) ]

oldFailsFew :: Property
oldFailsFew =
  let r1 = hearTo 1 100 10 b [Ping] server
      r2 = hearTo 2 1200 20 c [Ping] r1
      r3 = hearTo 2 1200 1000 c [PathResponse (challengeTo b r1)] r2
      r4 = until' 3500 r3
      r5 = until' 9000 r4
  in conjoin
       [ counterexample "answered in few octets" (viewValidated (view b r3) === True .&&. viewHome (view b r3) === False)
       , counterexample "gone back to" (take 1 (infos r4) === [b] .&&. viewValidated (view a r4) === False)
       , counterexample "and with no answer in 1200, the old one" (infos r5 === [a] .&&. fmap PV.isLost (viewValidation (view a r5)) === Just True) ]

oldAnswersFew :: Property
oldAnswersFew =
  let r1 = hearTo 1 100 10 b [Ping] server
      r2 = hearTo 2 1200 20 c [Ping] r1
      r3 = hear 30 a [PathResponse (challengeTo a r1)] r2
      r4 = hearTo 2 1200 1000 c [PathResponse (challengeTo b r1)] r3
      r5 = until' 3500 r4
  in conjoin
       [ counterexample "both validated" (map (\i -> viewValidated (view i r4)) [a, b] === [True, True] .&&. take 1 (infos r4) === [c])
       , counterexample "gone back to" (take 1 (infos r5) === [a] .&&. b `elem` infos r5) ]

-- | c is validated, and b by the packet that the client moves there with:
-- b is the last in use when a fails.
answersMoving :: Property
answersMoving =
  let r1 = hearTo 1 1200 10 b [Ping] server
      r2 = hearTo 2 1200 20 c [Ping] r1
      r3 = hearTo 2 1200 30 c [PathResponse (challengeTo c r2)] r2
      r4 = hearTo 1 1200 40 b [Ping, PathResponse (challengeTo b r1)] r3
      r5 = until' 3100 (hear 50 a [Ping] r4)
      home r = [ i | i <- [a, b, c], i `elem` infos r, viewHome (view i r) ]
  in conjoin
       [ counterexample "the one to go back to" (map home [r2, r3, r4] === [[a], [c], [b]])
       , counterexample "gone back to" (take 1 (infos r5) === [b]) ]

-- | b validated, and a, gone back to and left again, with no octets to ask
-- it with until 2.9 seconds later.
askedLate :: Property
askedLate =
  let failed = until' 3500 (hearNew 10 b [Ping] (serverWith 1 settingsHere))
      moved = hearTo 2 1200 3510 b [Ping, new 2] failed
      there = hearTo 2 1200 3520 b [PathResponse (challengeTo b moved)] moved
      late = hearTo 2 1200 6400 a [new 2] (until' 6399 there)
      asked r = length [ () | (to, _, _) <- challenges r, to == a ]
  in conjoin
       [ counterexample "not asked" (asked moved + asked there === 0 .&&. a `elem` infos (until' 6399 there))
       , counterexample "asked" (asked late === 1)
       , counterexample "still there" (a `elem` infos (until' 9300 late))
       , counterexample "twice more" (asked (until' 9300 late) === 2)
       , counterexample "then given up" (infos (until' 9700 late) === [b])
       , counterexample "never asked: given up from the start" (infos (until' 6700 there) === [b]) ]

refused :: Property
refused =
  let r1 = hearNew 10 b [Ping] server
      number to r = maximum [ sNumber s | s <- sent r, sTo s == to ]
      back = inputs 11 [SendFailed b [(ApplicationSpace, number b r1)] 1200] r1
      other = inputs 11 [SendFailed a [(ApplicationSpace, number a r1)] 1200] r1
      only = inputs 11 [SendFailed a [] 1200] server
      probe = hearNew 10 b [PathChallenge "12345678"] server
      answer = inputs 11 [SendFailed b [(ApplicationSpace, number b probe)] 1200] probe
  in conjoin
       [ events back === [PathActive a, PathAbandoned b], connState (rConn back) === Confirmed
       , counterexample "the one to go back to: not validated" (infos other === [b, a] .&&. viewValidated (view a other) === False)
       , connState (rConn only) === Closing
       , events answer === [PathAbandoned b], connState (rConn answer) === Confirmed ]

------------------------------------------------------------------------
-- Challenged

challengedHere :: Property
challengedHere =
  let r1 = hear 10 a [PathChallenge "11111111", PathChallenge "22222222"] server
      small = hearTo 1 100 10 b [PathChallenge "33333333"] server
  in conjoin
       [ responses r1 === [(a, 1200, "22222222")]
       , [ Ping `elem` sFrames s | s <- sent r1, PathResponse _ <- sFrames s ] === [True]
       , counterexample "not expanded past the budget" (map (\(to, n, _) -> (to, n < 300)) (responses small) === [(b, True)])
       , counterexample "and counted" (viewSent (view b small) === sum [ n | (_, n, _) <- responses small ]) ]

flooded :: Property
flooded =
  let away = hearNew 10 b [Ping] server
      valid = hearNew 20 b [PathResponse (challengeTo b away), PathResponse (challengeTo a away)] away
      (n, r) = go (40 :: Int) valid
      go k x | k == 0 = (0 :: Int, x)
             | otherwise = let x' = hear 21 a [PathChallenge (B.replicate 8 (fromIntegral k))] x
                               (m, end) = go (k - 1) x'
                           in (m + length (responses x'), end)
  in conjoin
       [ counterexample (show n) (n > 0 && n <= 10)
       , counterexample "its window, not the one in use" (flying (ContextId 0) r <= 12000 .&&. contextNow r === ContextId 1)
       , counterexample "one still owed" (viewOwes (view a r))
       , counterexample "answered as room comes" (let r' = ackAll 60 b r in map (\(to, _, _) -> to) (responses r') === [a]) ]

-- | A client confirmed with the server at 'a'.
clientRun :: Run
clientRun = Run (fst (foldl' (\(c', os) i -> let (c'', o) = step t0 i c' in (c'', os ++ o)) (either error fst (newClient settingsHere t0 (ClientStart a original (peerIdOf 0) "localhost" False B.empty)), [])
  [ Tls [TlsKeys InitialSpace Read (KeyId 1), TlsKeys InitialSpace Write (KeyId 2)]
  , PacketOpened a (Opening InitialSpace 0 Current 0xc0 ours 0) (encodeFrames [Ping])
  , Tls [TlsKeys HandshakeSpace Read (KeyId 3), TlsKeys HandshakeSpace Write (KeyId 4)]
  , Tls [ TlsKeys ApplicationSpace Read (KeyId 5), TlsKeys ApplicationSpace Write (KeyId 6)
        , TlsDone "hq-interop" (encodeTransportParameters defaultTransportParameters
            { tpInitialSourceConnectionId = Just (bytesOf ours), tpOriginalDestinationConnectionId = Just (bytesOf original) } []) ]
  , PacketOpened a (Opening ApplicationSpace 0 Current 0x40 (ConnectionId B.empty) 0) (encodeFrames [HandshakeDone]) ])) [] 0 1 t0

clientAnswers :: Property
clientAnswers =
  let r = hear 10 a [PathChallenge "12345678"] clientRun
  in conjoin
       [ connState (rConn clientRun) === Confirmed
       , responses r === [(a, 1200, "12345678")], infos r === [a], events r === []
       , entropyWanted (rConn clientRun) === 1 ]

------------------------------------------------------------------------

closes :: Property
closes =
  let away = hearNew 10 b [Ping, PathChallenge "12345678"] server
      r = inputs 11 [Shutdown 0 B.empty] away
      drained = hearNew 11 b [ConnectionClose 0 Nothing B.empty] away
      more = until' 100000 r
  in conjoin
       [ [ info | SendClose info <- rOuts r ] === [b], infos r === [b]
       , viewValidation (view b r) === Nothing, challenges more === [], responses more === []
       , [ () | Closed _ <- rOuts more ] === [()]
       , infos drained === [b], viewValidation (view b drained) === Nothing ]

-- | Shape of msquic CVE-2026-62815: eight retirements of ours not
-- acknowledged, four paths each with its own ID, and a packet from a
-- fifth address: the path dropped for it retires a ninth. Nor
-- is the shell asked for keys, if that packet starts a key update, as it
-- is where nothing closes.
closedInMakePath :: Property
closedInMakePath =
  let e = address 5 50000
      r1 = hear 3 a [newPrior n 4 | n <- [4 .. 7]] server
      r2 = hear 4 a [newPrior n 8 | n <- [8 .. 11]] r1
      p1 = hearTo 1 1200 5 b [PathChallenge "11111111"] r2
      p2 = hearTo 2 1200 6 c [PathChallenge "22222222"] p1
      p3 = hearTo 3 1200 7 d [PathChallenge "33333333"] p2
      r = hearTo 1 1200 8 e [Ping] p3
      derived = [KeysDerived (KeyId 5) (KeyId 105), KeysDerived (KeyId 6) (KeyId 106)]
      updated info = inputs 8 (map underNext (packet info 1 (rNext p3) 1200 [Ping])) (inputs 8 derived p3)
      after = hearTo 1 1200 9 e [Ping] r
  in counterexample (show (map connState (map rConn [r1, r2, p1, p2, p3, r]), I.peerCounts (connPeerIds (rConn p3)), views p3))
       $ counterexample (show (events r, [ x | x@(SendClose _) <- rOuts r ], [ x | x@(ClosingUntil _ _) <- rOuts r ], views r))
       $ counterexample (show (rOuts after))
       $ conjoin
       [ connState (rConn p3) === Confirmed, length (views p3) === 4
       , connState (rConn r) === Closing
       , connState (rConn (updated b)) === Confirmed, connState (rConn (updated e)) === Closing
       , counterexample "keys asked for" ((length (asked (updated b)), asked (updated e)) === (2, []))
       , counterexample "paths" (infos r === [a])
       , counterexample "events after the close" ([ o | o <- dropWhile (not . closing) (rOuts r), o `elem` events r ] === []) ]
  where closing o = case o of { ClosingUntil _ _ -> True; _ -> False }
        asked k = [ x | DeriveNextKeys x <- rOuts k ]
        underNext i = case i of
          PacketOpened info op payload -> PacketOpened info op { opGeneration = Next } payload
          _ -> i

noEntropy :: Property
noEntropy =
  let -- the client's IDs heard, and no octets ever given
      conn = foldl' (\k i -> fst (step t0 i k)) (rConn (serverUnheard settingsHere)) (packet a 0 0 1200 (map new [1 .. 3] ++ [Ping]))
      (c1, o1) = foldl' (\(k, os) i -> let (k', o) = step (at 10) i k in (k', os ++ o)) (conn, []) (packet b 1 7 1200 [Ping])
      (c2, o2) = step (at 11) (PacketDropped DuplicatePacket) (addEntropy (octets 4000 16) c1)
      asked o = length (challenges (Run conn o 0 0 t0))
  in conjoin
       [ counterexample "asked for" (entropyWanted conn === 40)
       , asked o1 === 0, take 1 (map viewInfo (connPaths c1)) === [b]
       , asked o2 === 2, counterexample "none left" (entropyWanted c2 === 40) ]

------------------------------------------------------------------------
-- Any events

data Event
  = Heard Int Int Bool Bool Int   -- ^ from an address, to our ID, probing or not, all acknowledged or not, the datagram's octets
  | Answer Int Int                -- ^ from an address, the nth newest challenge
  | Challenged Int Int            -- ^ from an address, the datagram's octets
  | Issue
  | Data Int
  | Wait Word64
  deriving (Show)

instance Arbitrary Event where
  arbitrary = frequency
    [ (6, Heard <$> choose (0, 5) <*> choose (0, 1) <*> arbitrary <*> arbitrary <*> elements [30, 60, 399, 400, 1200])
    , (4, Answer <$> choose (0, 5) <*> choose (0, 5))
    , (2, Challenged <$> choose (0, 5) <*> elements [60, 399, 400, 1200])
    , (2, pure Issue)
    , (3, Data <$> choose (1, 20000))
    , (4, Wait <$> elements [1, 10, 100, 1000, 5000]) ]

-- | After any events: at most four paths of different addresses, each
-- with a live ID or none; an address not validated is sent no more than
-- three times what came from it, but for a lost one's challenges; the
-- contexts are the paths'; a response waits only for an ID, octets or, on
-- the path in use, its window; every datagram at least 30 octets. Then, the
-- client answering all from where it is, one path is left, validated,
-- with nothing running.
anything :: [Event] -> Property
anything es =
  let (_, _, _, steps, end) = foldl' one (10, 3, [], [], server) es
      -- long enough for three PTOs after an RTT of ten seconds
      home = settle (40 :: Int) end
  in conjoin (map holds steps ++ [counterexample "in the end" (atRest home)])
  where
    place n = [a, a', b, c, d, address 5 50000] !! n
    one (ms, issued, asked, steps, r) e =
      let (ms', issued', r') = act ms issued asked r e
      in (ms' + 1, issued', reverse (map (\(_, _, x) -> x) (challenges r')) ++ asked, r' : steps, r')
    act ms issued asked r e = case e of
      Heard p sq probing acks size -> (ms, issued, hearTo (fromIntegral sq) size ms (place p) (if probing then [Padding 4] else Ping : [ allOf r | acks ]) r)
      Answer p n | x : _ <- drop n asked -> (ms, issued, hearTo 0 1200 ms (place p) [PathResponse x] r)
                 | otherwise -> (ms, issued, r { rOuts = [] })
      Challenged p size -> (ms, issued, hearTo 0 size ms (place p) [PathChallenge "12345678"] r)
      Issue | live r < 4 -> (ms, issued + 1, hear ms (viewInfo (firstOf r)) [new (issued + 1)] r)
            | otherwise -> (ms, issued, r { rOuts = [] })
      Data n -> (ms, issued, inputs ms [data' n] r)
      Wait n -> (ms + n, issued, until' (ms + n) r)
    live r = let (n, _, _) = I.peerCounts (connPeerIds (rConn r)) in n
    allOf r = let n = S.nextPacketNumber (S.spaceIn ApplicationSpace (connSpaces (rConn r))) - 1 in Ack n 0 [(0, n)] Nothing
    firstOf r = case views r of
      v : _ -> v
      [] -> error "no path"
    holds r =
      let vs = views r
          lost v = maybe False PV.isLost (viewValidation v)
      in counterexample (show (rOuts r, vs)) $ conjoin
           [ counterexample "open" (connState (rConn r) === Confirmed)
           , counterexample "four" (length vs <= 4 && nub (map viewInfo vs) == map viewInfo vs)
           , counterexample "one home at most" (length (filter viewHome vs) <= 1)
           , counterexample "live IDs" (and [ isJust (I.peerId n (connPeerIds (rConn r))) | v <- vs, Just n <- [viewNumber v] ])
           , counterexample "three times" (and [ viewSent v <= 3 * viewReceived v | v <- vs, not (viewValidated v), not (lost v) ])
           , counterexample "a response where the connection is not waits for an ID and octets, nothing else"
               (and [ isNothing (viewNumber v) || 3 * viewReceived v - viewSent v < 64 | v <- drop 1 vs, viewOwes v, not (viewValidated v) ])
           , counterexample "contexts" (all (`elem` map viewContext vs) [ k | k <- R.contexts (connRecovery (rConn r)), flying k r == 0 ])
           , counterexample "lost: the one in use alone" (not (any lost (drop 1 vs)))
           , counterexample "one awaited at most, not in use, without an ID"
               (length (filter viewAwaited vs) <= 1 && and [ isNothing (viewNumber v) && place' > 0 | (place', v) <- zip [0 :: Int ..] vs, viewAwaited v ])
           , counterexample "the context in use" (take 1 (map viewContext vs) === [contextNow r])
           , counterexample "30 octets" (all ((>= 30) . sSize) (sent r)) ]
    settle n r
      | n == 0 = hear (millisOf r + 1) (viewInfo (firstOf r)) [allOf r] r   -- nothing to answer: our 20th ACK in a row carries a PING
      | otherwise =
          let here = viewInfo (firstOf r)
              answer x = hear (millisOf x + 1) here ([ PathResponse y | (to, _, y) <- challenges x, to == here ] ++ [allOf x, Ping]) x
              r1 = answer r
          in settle (n - 1) (answer (until' (millisOf r1 + 2000) r1))
    atRest r = conjoin
      [ map viewValidated (views r) === [True], map viewValidation (views r) === [Nothing], map viewOwes (views r) === [False]
      , S.bytesInFlight (S.spaceIn ApplicationSpace (connSpaces (rConn r))) === 0
      , R.contexts (connRecovery (rConn r)) === [contextNow r] ]
