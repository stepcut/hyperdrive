-- | One packet-number space (RFC 9000 Sections 12.3, 13.1, 13.2; RFC
-- 9001 Section 4.1.3): received ranges and duplicates, the ACKs owed,
-- sent packets acknowledged, and CRYPTO reassembly.
module SpaceTests (spaceTests) where

import Control.Exception (evaluate)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Ptr (minusPtr)
import Data.List (nub, sort, sortOn)
import qualified Data.Set as S
import Data.Word (Word64)
import Hyperdrive.QUIC.Frame (Frame(..), StreamKind(..))
import Hyperdrive.QUIC.Space
import Hyperdrive.QUIC.Time
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)
import Thunks (thunkPaths)

spaceTests :: TestTree
spaceTests = testGroup "Space (RFC 9000 Sections 12.3 and 13)"
  [ testGroup "received packets"
    [ testProperty "the ranges are the packet numbers received, merged, highest first" prop_ranges
    , testProperty "every packet number seen before is a duplicate" prop_duplicates
    , testProperty "at 64 ranges the oldest is dropped, and everything up to it is a duplicate" (once rangeCap)
    , testProperty "once the peer has an ACK of ours, what it named and all below is no longer acknowledged; a late packet is still taken, once" prop_forgetReceived
    , testProperty "the largest received is kept; an ACK declared lost, then acknowledged, counts; an older one changes nothing" (once forgetEdges)
    ]
  , testGroup "acknowledgements owed"
    [ testProperty "every frame but ACK, PADDING and CONNECTION_CLOSE elicits an ACK" (once eliciting)
    , testProperty "a packet of only ACKs is never acknowledged, in any space" (once ackOnlyNotAcked)
    , testProperty "Initial and Handshake acknowledge at once" (once handshakeAckNow)
    , testProperty "application data: one packet waits for the delay from its arrival" (once oneWaits)
    , testProperty "application data: two packets, or reordering, are acknowledged at once" (once twoOrReordered)
    , testProperty "nothing is owed after an ACK is sent" (once nothingAfterAck)
    , testProperty "the ACK frame: largest, ranges, and the delay in its units" (once ackFrameFields)
    ]
  , testGroup "sent packets"
    [ testProperty "an ACK returns the packets it newly covers, highest first" prop_ackReceived
    , testProperty "an ACK of a packet never sent is refused, the largest sent is not" (once ackUnsent)
    , testProperty "packet numbers are sent in order from 0" (once sentInOrder)
    , testProperty "the packets in flight: ack-eliciting and padded, not ACKs alone; acknowledged ones leave (step 4, part 4c-iii)" (once packetsCounted)
    , testProperty "the largest acknowledged only grows" (once largestAckedGrows)
    , testProperty "packets received past the range cap, sent and acknowledged, leave no thunk (L-9)" (once spaceNoThunks)
    , testProperty "packets in flight are all tracked, the newest 1000 of the rest (step 4, R C4)" (once forgettableKept)
    , testProperty "lost packets out of flight, kept for a late ACK: the newest 256, for their lifetime (step 4)" (once lostKept)
    ]
  , testGroup "CRYPTO"
    [ testProperty "pieces in any order are delivered in order, once" prop_cryptoReassembled
    , testProperty "a shorter piece at an offset already held does not replace it" (once cryptoShorterRepeat)
    , testProperty "16 KiB past what was delivered is held, one octet more is CRYPTO_BUFFER_EXCEEDED" (once cryptoCap)
    , testProperty "overlapping pieces hold each octet once: never more than 16 KiB" (once cryptoOverlap)
    , testProperty "4096 pieces held apart, one more is CRYPTO_BUFFER_EXCEEDED" (once cryptoPieces)
    , testProperty "each piece is a copy, holding none of its packet (space-leak review L-4)" (once cryptoCopied)
    , testProperty "data at a closed level past what was received is PROTOCOL_VIOLATION" (once cryptoClosed)
    , testProperty "closing a level with data not delivered is PROTOCOL_VIOLATION" (once cryptoUnconsumed)
    ]
  ]

t0 :: Time
t0 = Time 1000000000

ms :: Word64 -> Time
ms n = addDuration t0 (milliseconds n)

recv :: Word64 -> Bool -> Space -> Space
recv = recvAt t0

recvAt :: Time -> Word64 -> Bool -> Space -> Space
recvAt t pn e sp = case receivePacket t pn e sp of
  Fresh sp' -> sp'
  Duplicate -> sp

fresh :: Received -> Bool
fresh (Fresh _) = True
fresh Duplicate = False

-- | The ranges a set of packet numbers makes.
rangesOf :: [Word64] -> [(Word64, Word64)]
rangesOf = foldl' add [] . S.toAscList . S.fromList
  where
    add ((lo, hi) : rs) pn | pn == hi + 1 = (lo, pn) : rs
    add rs pn = (pn, pn) : rs

-- Packet numbers below 120, so at most 60 ranges.
smallPns :: Gen [Word64]
smallPns = listOf (choose (0, 119))

------------------------------------------------------------------------
-- Received packets

prop_ranges :: Property
prop_ranges = forAll smallPns $ \pns ->
  receivedRanges (foldl' (\sp pn -> recv pn True sp) (newSpace ApplicationSpace) pns) === rangesOf pns

-- = https://www.rfc-editor.org/rfc/rfc9000#section-12.3
-- # A receiver MUST discard a newly unprotected packet unless it is
-- # certain that it has not processed another packet with the same
-- # packet number from the same packet number space.
prop_duplicates :: Property
prop_duplicates = forAll smallPns $ \pns -> forAll (choose (0, 119)) $ \pn ->
  let sp = foldl' (\s p -> recv p True s) (newSpace ApplicationSpace) pns
  in fresh (receivePacket t0 pn True sp) === (pn `notElem` pns)

rangeCap :: Property
rangeCap =
  let -- 0, 2, 4, ..., 140: 71 ranges, so the seven lowest (0 to 12) go
      sp = foldl' (\s p -> recv p True s) (newSpace ApplicationSpace) [0, 2 .. 140]
  in conjoin
       [ length (receivedRanges sp) === maxAckRanges
       , last (receivedRanges sp) === (14, 14)
       , counterexample "12 was received and dropped" (not (fresh (receivePacket t0 12 True sp)))
       , counterexample "11 was never received but is below the dropped" (not (fresh (receivePacket t0 11 True sp)))
       , counterexample "13 is above every dropped range" (fresh (receivePacket t0 13 True sp))
       , counterexample "and still, after a packet that drops nothing" (not (fresh (receivePacket t0 12 True (recv 141 True sp))))
       , counterexample "a dropped range's top is the floor, not its bottom"
           (let sp2 = foldl' (\s p -> recv p True s) (newSpace ApplicationSpace) ([0, 1] ++ [3, 5 .. 129])
            in conjoin [ length (receivedRanges sp2) === 64
                       , counterexample "1" (not (fresh (receivePacket t0 1 True sp2)))
                       , counterexample "2" (fresh (receivePacket t0 2 True sp2)) ])
       , counterexample "64 ranges are all kept"
           (length (receivedRanges (foldl' (\s p -> recv p True s) (newSpace ApplicationSpace) [0, 2 .. 126])) === 64)
       , counterexample "at 64 ranges nothing is dropped, so 0 is still new"
           (fresh (receivePacket t0 0 True (foldl' (\s p -> recv p True s) (newSpace ApplicationSpace) [1, 3 .. 127])))
       ]

data Exchange
  = Arrives Word64        -- ^ a packet of the peer's
  | ArriveApart Int       -- ^ this many above the largest, each with a gap under it
  | SendAck               -- ^ a packet of ours with an ACK
  | SendOther             -- ^ one without
  | PeerHas Int Int       -- ^ the peer acknowledges some of ours in a row, by their places among those sent
  deriving (Eq, Show)

-- | What 'prop_forgetReceived' keeps beside the space.
data Known = Known
  { kGot   :: S.Set Word64    -- ^ every packet number taken
  , kFloor :: Integer         -- ^ the top of the highest range dropped at the cap
  , kOwed  :: S.Set Word64    -- ^ those to acknowledge
  , kSent  :: [Maybe Word64]  -- ^ the Largest Acknowledged of each packet sent, until it is acknowledged
  }

-- | Against sets: a packet is new if it was not taken before and is above
-- the floor, which only the cap raises; those to acknowledge are the ones
-- taken, but for what an ACK the peer has seen named or passed, the
-- largest kept, and what the cap dropped.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.2.4
-- # When a packet
-- # containing an ACK frame is acknowledged, the receiver can stop
-- # acknowledging packets less than or equal to the Largest Acknowledged
-- # field in the sent ACK frame.
prop_forgetReceived :: Property
prop_forgetReceived = forAllShrink (listOf exchange) (shrinkList (const [])) $ \es ->
  let steps = scanl apply (newSpace ApplicationSpace, Known S.empty (-1) S.empty []) es
      (_, end) = last steps
      top = maybe 0 id (S.lookupMax (kGot end)) + 1
      forgotten = kGot end S.\\ kOwed end
      late = or [ pn `S.notMember` kGot k && S.size (S.filter (> pn) (kGot k S.\\ kOwed k)) > 0
                | ((_, k), (_, k'), Arrives pn) <- zip3 steps (drop 1 steps) es, pn `S.member` kGot k' ]
  in checkCoverage $ cover 30 (not (S.null forgotten)) "something forgotten"
     $ cover 20 late "a packet taken below what is forgotten"
     $ cover 5 (kFloor end >= 0) "the floor raised"
     $ conjoin
       [ conjoin [ counterexample "those to acknowledge" (receivedRanges sp === rangesOf (S.toList (kOwed k))) .&&. largestReceived sp === S.lookupMax (kGot k)
                 | (sp, k) <- steps ]
       , conjoin [ counterexample (show pn) (fresh (receivePacket t0 pn True (fst (last steps))) === isNew pn end) | pn <- [0 .. top] ] ]
  where
    exchange = frequency [(6, Arrives <$> choose (0, 119)), (1, ArriveApart <$> choose (1, 30)), (3, pure SendAck), (1, pure SendOther), (3, PeerHas <$> choose (0, 20) <*> choose (0, 3))]
    isNew pn k = toInteger pn > kFloor k && pn `S.notMember` kGot k
    apply :: (Space, Known) -> Exchange -> (Space, Known)
    apply (sp, k) e = case e of
      Arrives pn -> arrive (sp, k) pn
      ArriveApart n -> let from = maybe 0 (+ 2) (S.lookupMax (kGot k)) in foldl' arrive (sp, k) (take n [from, from + 2 ..])
      SendAck | Just l <- S.lookupMax (kGot k) -> (packetSentAcking (Just l) firstContext t0 False Nothing 50 [] sp, k { kSent = kSent k ++ [Just l] })
      SendAck -> (sp, k)
      SendOther -> (packetSent firstContext t0 True Nothing 50 sp, k { kSent = kSent k ++ [Nothing] })
      PeerHas i more | i < length (kSent k) ->
        let (before, rest) = splitAt i (kSent k)
            (named, after) = splitAt (more + 1) rest
            seen = maximum (map (maybe (-1) toInteger) named)
            capped = min seen (maybe (-1) toInteger (S.lookupMax (kGot k)) - 1)
            sp' = either (error . show) snd (ackReceived [(fromIntegral i, fromIntegral (i + length named - 1))] sp)
        -- acknowledged once: their records are gone, and again changes nothing
        in (sp', k { kOwed = S.filter ((> capped) . toInteger) (kOwed k), kSent = before ++ map (const Nothing) named ++ after })
      PeerHas _ _ -> (sp, k)
    arrive (sp, k) pn
      | isNew pn k =
          let got' = S.insert pn (kGot k)
              owed' = S.insert pn (kOwed k)
              above f = S.filter ((> f) . toInteger)
              floor' = maybe (kFloor k) (toInteger . snd) (pastCap (above (kFloor k) got'))
          in (recv pn True sp, k { kGot = got', kFloor = floor', kOwed = maybe owed' (\(_, hi) -> above (toInteger hi) owed') (pastCap owed') })
      | otherwise = (recv pn True sp, k)
    -- the 65th range from the top, if there is one
    pastCap s = case drop maxAckRanges (rangesOf (S.toList s)) of
      r : _ -> Just r
      [] -> Nothing

-- | The peer acknowledges one packet of ours.
acked1 :: Word64 -> Space -> Space
acked1 pn = either (error . show) snd . ackReceived [(pn, pn)]

forgetEdges :: Property
forgetEdges = conjoin
  [ counterexample "packet 0 alone, acknowledged: still the largest" (receivedRanges (acked1 0 (acking 0 (got [0]))) === [(0, 0)])
  , counterexample "all of them: the largest left" (receivedRanges (acked1 0 (acking 5 (got [0 .. 5]))) === [(5, 5)])
  , counterexample "inside a range" (receivedRanges (acked1 0 (got' [4, 5] (acking 3 (got [0, 1, 3])))) === [(4, 5)])
  , counterexample "a packet without an ACK" (receivedRanges (acked1 0 (packetSent firstContext t0 True Nothing 50 (got [0, 2, 4]))) === [(4, 4), (2, 2), (0, 0)])
  , counterexample "the older ACK acknowledged last" (receivedRanges (acked1 0 (acked1 1 two)) === [(8, 8)])
  , counterexample "both at once: the newer" (fmap (receivedRanges . snd) (ackReceived [(0, 1)] two) === Right [(8, 8)])
  , counterexample "at once, one with an ACK and a later one without"
      (fmap (receivedRanges . snd) (ackReceived [(0, 1)] (packetSent firstContext t0 True Nothing 50 (acking 2 (got [0, 2, 4])))) === Right [(4, 4)])
  , counterexample "the same, both declared lost before"
      (fmap (receivedRanges . snd) (ackReceived [(0, 1)] (declareLost (ms 1) [0, 1] (packetSentAcking Nothing firstContext t0 True Nothing 50 [CarriedMaxData 0] (packetSentAcking (Just 2) firstContext t0 True Nothing 50 [CarriedMaxData 0] (got [0, 2, 4])))))
        === Right [(4, 4)])
  , counterexample "a late packet below them: taken, acknowledged, and then a duplicate"
      (let late = got' [3] (acked1 0 (acking 5 (got [0, 1, 2, 4, 5]))) in conjoin
        [ receivedRanges late === [(5, 5), (3, 3)]
        , map (\pn -> fresh (receivePacket t0 pn True late)) [0 .. 6] === [False, False, False, False, False, False, True] ])
  , counterexample "64 late ones, each by itself: all acknowledged, and one more drops the lowest, which is still a duplicate"
      (let gaps = got ([0, 2 .. 126] ++ [127 .. 130])
           apart = acked1 0 (acking 130 gaps)
           -- every second gap filled, so those seen make fewer ranges
           late n = got' (take n [1, 5 .. 125] ++ take (n - 32) [132, 134 ..]) apart
       in conjoin
        [ length (receivedRanges (late 63)) === 64
        , last (receivedRanges (late 63)) === (1, 1)
        , length (receivedRanges (late 64)) === 64
        , last (receivedRanges (late 64)) === (5, 5)
        , counterexample "1" (not (fresh (receivePacket t0 1 True (late 64))))
        , counterexample "3" (fresh (receivePacket t0 3 True (late 64))) ])
  , counterexample "declared lost, then acknowledged"
      (receivedRanges (acked1 0 (declareLost (ms 1) [0] (got' [6] (packetSentAcking (Just 4) firstContext t0 True Nothing 50 [CarriedMaxData 0] (got [0, 2, 4])))))
        === [(6, 6)])
  ]
  where
    got ns = got' ns (newSpace ApplicationSpace)
    got' ns sp = foldl' (\s pn -> recv pn True s) sp ns
    acking l = packetSentAcking (Just l) firstContext t0 False Nothing 50 []
    -- an ACK up to 2, one up to 6, then 8
    two = got' [8] (acking 6 (got' [4, 6] (acking 2 (got [0, 2]))))

------------------------------------------------------------------------
-- Acknowledgements owed

delay :: Duration
delay = milliseconds 20

eliciting :: Property
eliciting = conjoin
  [ map isAckEliciting [Ack 0 0 [(0, 0)] Nothing, Padding 3, ConnectionClose 0 Nothing B.empty, ConnectionClose 0 (Just 6) B.empty]
      === replicate 4 False
  , map isAckEliciting [Ping, Crypto 0 B.empty, HandshakeDone, MaxData 1, PathChallenge (B.replicate 8 0)]
      === replicate 5 True ]

ackOnlyNotAcked :: Property
ackOnlyNotAcked = conjoin
  [ counterexample (show k) (ackOwed delay (recv 1 False (recv 0 False (newSpace k))) === NoAckOwed)
  | k <- [minBound .. maxBound] ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.2.1
-- # An endpoint MUST acknowledge all ack-eliciting Initial and Handshake
-- # packets immediately and all ack-eliciting 0-RTT and 1-RTT packets
-- # within its advertised max_ack_delay, with the following exception.
handshakeAckNow :: Property
handshakeAckNow = conjoin
  [ counterexample (show k) (ackOwed delay (recv 0 True (newSpace k)) === AckNow)
  | k <- [InitialSpace, HandshakeSpace] ]

oneWaits :: Property
oneWaits =
  let sp = recvAt (ms 5) 1 True (recvAt (ms 3) 0 False (newSpace ApplicationSpace))
  in conjoin
       [ ackOwed delay sp === AckAt (ms 25)
         -- a later ACK-only packet does not move the time
       , ackOwed delay (recvAt (ms 9) 2 False sp) === AckAt (ms 25) ]

twoOrReordered :: Property
twoOrReordered = conjoin
  [ counterexample "two in order" (ackOwed delay (recv 1 True (recv 0 True app)) === AckNow)
  , counterexample "one after the next" (ackOwed delay (recv 1 True (recv 0 False app)) =/= AckNow)
  , counterexample "one skipped" (ackOwed delay (recv 2 True (recv 0 False app)) === AckNow)
  , counterexample "one below" (ackOwed delay (recv 1 True (recv 2 False app)) === AckNow)
  , counterexample "the first, at any number" (ackOwed delay (recv 7 True app) =/= AckNow)
  , counterexample "an ACK-only packet out of order" (ackOwed delay (recv 5 False (recv 0 False app)) === NoAckOwed)
  , counterexample "an ACK-only packet out of order, then one in order"
      (ackOwed delay (recv 6 True (recv 5 False (recv 0 False app))) =/= AckNow)
  ]
  where app = newSpace ApplicationSpace

nothingAfterAck :: Property
nothingAfterAck = conjoin
  [ ackOwed delay (ackSent (recv 2 True (recv 0 True (newSpace ApplicationSpace)))) === NoAckOwed
  , ackOwed delay (recv 3 True (ackSent (recv 2 True (recv 0 True (newSpace ApplicationSpace))))) =/= AckNow
  ]

ackFrameFields :: Property
ackFrameFields =
  let sp k = recvAt (ms 2) 4 True (recvAt (ms 1) 0 True (recvAt (ms 1) 1 True (newSpace k)))
  in conjoin
       [ ackFrame (ms 10) 3 (sp ApplicationSpace) === Just (Ack 4 1000 [(4, 4), (0, 1)] Nothing)
       , ackFrame (ms 10) 0 (sp ApplicationSpace) === Just (Ack 4 8000 [(4, 4), (0, 1)] Nothing)
       , ackFrame (ms 10) 3 (sp HandshakeSpace) === Just (Ack 4 0 [(4, 4), (0, 1)] Nothing)
       , ackFrame (ms 10) 3 (newSpace ApplicationSpace) === Nothing ]

------------------------------------------------------------------------
-- Sent packets

sendN :: Int -> Space
sendN n = iterate (packetSent firstContext t0 True Nothing 50) (newSpace ApplicationSpace) !! n

prop_ackReceived :: Property
prop_ackReceived = forAll (choose (1, 40)) $ \n ->
  forAll (sublistOf [0 .. fromIntegral n - 1]) $ \acked ->
  forAll (sublistOf [0 .. fromIntegral n - 1]) $ \acked2 ->
    let sp = sendN n
        ranges = rangesOf acked
        ranges2 = rangesOf acked2
    in not (null acked) && not (null acked2) ==>
       case ackReceived ranges sp of
         Left e -> counterexample (show e) False
         Right (ps, sp') -> conjoin
           [ map sentNumber ps === reverse (nub (sortOn id acked))
           , case ackReceived ranges2 sp' of
               Left e -> counterexample (show e) False
               Right (ps2, _) -> map sentNumber ps2 === reverse (S.toAscList (S.fromList acked2 S.\\ S.fromList acked)) ]

largestAckedGrows :: Property
largestAckedGrows =
  let step1 = ackReceived [(3, 5)] (sendN 8)
      step2 = step1 >>= ackReceived [(1, 1)] . snd
  in conjoin
       [ largestAcked (sendN 8) === Nothing
       , fmap (largestAcked . snd) step1 === Right (Just 5)
       , fmap (largestAcked . snd) step2 === Right (Just 5) ]

-- | Space-leak review L-9: the floor held the ranges dropped at the cap,
-- and the oldest unacknowledged arrival its previous value, each in a
-- thunk until the next packet. The kept ranges' spine and the largest
-- acknowledged were selectors, holding the dropped ranges and the packets
-- just acknowledged until the next packet, ACK or garbage collection.
spaceNoThunks :: Property
spaceNoThunks = ioProperty $ do
  -- 71 ranges, so the lowest are dropped under the floor
  received <- evaluate (foldl' (\s p -> recv p True s) (newSpace ApplicationSpace) [0, 2 .. 140])
  let sent = iterate (packetSent firstContext t0 True Nothing 50) received !! 8
  acked <- either (error . show) (evaluate . snd) (ackReceived [(3, 5)] sent)
  -- an ACK of ours up to 135, inside no range, acknowledged; and one inside
  -- the last range
  let forgets l sp = evaluate (acked1 (nextPacketNumber sp) (packetSentAcking (Just l) firstContext t0 False Nothing 50 [] sp))
  before <- mapM thunkPaths [received, acked]
  forgot <- forgets 135 received
  forgotPart <- forgets 141 (recv 142 True (recv 141 True received))
  after <- mapM thunkPaths [forgot, forgotPart]
  pure (before ++ after === replicate 4 [])

ackUnsent :: Property
ackUnsent = conjoin
  [ fmap (map sentNumber . fst) (ackReceived [(5, 5)] (sendN 5)) === Left (AcknowledgedUnsent 5)
  , fmap (map sentNumber . fst) (ackReceived [(4, 4)] (sendN 5)) === Right [4]
  , fmap (map sentNumber . fst) (ackReceived [(0, 0)] (newSpace InitialSpace)) === Left (AcknowledgedUnsent 0) ]

sentInOrder :: Property
sentInOrder = conjoin
  [ nextPacketNumber (newSpace HandshakeSpace) === 0
  , nextPacketNumber (sendN 3) === 3
  , fmap fst (ackReceived [(0, 2)] (packetSent firstContext (ms 7) False (Just 3) 40 (sendN 2)))
      === Right [SentPacket 2 (ms 7) False (Just 3) [] 40 False False Nothing firstContext, SentPacket 1 t0 True Nothing [] 50 True False Nothing firstContext, SentPacket 0 t0 True Nothing [] 50 True False Nothing firstContext] ]

-- | Step 4 (R E2, F1, F5): packets declared lost leave flight; those
-- that carried something are kept, the newest 256, until their lifetime
-- passes, and an ACK reaching them gives them back apart from the newly
-- acknowledged. The largest acknowledged is the frame's, even with its
-- record gone.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # A sender SHOULD avoid retransmitting information from packets once
-- # they are acknowledged.  This includes packets that are acknowledged
-- # after being declared lost, which can happen in the presence of
-- # network reordering.
lostKept :: Property
lostKept =
  let carrying n = [ CarriedMaxData 0 | even n ]
      sent = foldl (\sp n -> packetSentCarrying firstContext t0 True Nothing 100 (carrying n) sp) (newSpace ApplicationSpace) [0 .. 9 :: Word64]
      lost = declareLost (ms 1) [0 .. 5] sent
      acked = acknowledge 9 [(0, 9)] lost
      many = foldl (\sp _ -> packetSentCarrying firstContext t0 True Nothing 100 [CarriedMaxData 0] sp) (newSpace ApplicationSpace) [0 .. 299 :: Word64]
      bare = declareLost (ms 1) [2] (sendN 3)
  in conjoin
       [ map sentNumber (lostPackets lost) === [0, 2, 4]
       , bytesInFlight lost === 400 .&&. elicitingInFlight lost === 4
       , fmap (\(a, _) -> (map sentNumber (ackedSent a), map sentNumber (ackedLost a))) acked === Right ([9, 8, 7, 6], [4, 2, 0])
       , fmap (\(_, sp) -> (lostPackets sp, bytesInFlight sp, elicitingInFlight sp)) acked === Right ([], 0, 0)
       , counterexample "kept until their lifetime passes"
           (map sentNumber (lostPackets (pruneLost (ms 10) (Duration 9000001) lost)) === [0, 2, 4]
            .&&. lostPackets (pruneLost (ms 10) (Duration 9000000) lost) === [])
       , counterexample "the newest 256" (map sentNumber (lostPackets (declareLost (ms 1) [0 .. 299] many)) === [44 .. 299])
       , counterexample "the largest from the frame, its record gone"
           (fmap (\(a, sp) -> (ackedSent a, ackedLost a, largestAcked sp)) (acknowledge 2 [(2, 2)] bare) === Right ([], [], Just 2))
       , acknowledge 3 [(2, 2)] bare === Left (AcknowledgedUnsent 3) ]

------------------------------------------------------------------------
-- CRYPTO

-- | A stream cut into pieces (overlapping, some repeated), in any order.
pieces :: Gen (B.ByteString, [(Word64, B.ByteString)])
pieces = do
  n <- choose (0, 3000)
  let stream = B.pack (take n (cycle [0 .. 250]))
  cuts <- listOf (choose (0, n))
  let bounds = S.toAscList (S.fromList (0 : n : cuts))
      exact = zipWith (\a b -> (fromIntegral a, B.take (b - a) (B.drop a stream))) bounds (drop 1 bounds)
  extra <- listOf $ do
    a <- choose (0, n)
    b <- choose (a, n)
    pure (fromIntegral a, B.take (b - a) (B.drop a stream))
  order <- shuffle (exact ++ extra)
  pure (stream, order)

prop_cryptoReassembled :: Property
prop_cryptoReassembled = forAll pieces $ \(stream, ps) ->
  case foldl' step (Right (B.empty, newSpace HandshakeSpace)) ps of
    Left e -> counterexample (show e) False
    Right (out, sp) -> out === stream .&&. counterexample "nothing left held" (isRight (cryptoClose sp))
  where
    step acc (o, d) = acc >>= \(out, sp) -> fmap (\(got, sp') -> (out <> got, sp')) (cryptoReceived o d sp)
    isRight = either (const False) (const True)

cryptoShorterRepeat :: Property
cryptoShorterRepeat =
  let stream = B.pack [0 .. 14]
      sp = snd (unwrap (cryptoReceived 10 (B.take 2 (B.drop 10 stream))
                 (snd (unwrap (cryptoReceived 10 (B.drop 10 stream) (newSpace HandshakeSpace))))))
  in fmap fst (cryptoReceived 0 (B.take 10 stream) sp) === Right stream

-- = https://www.rfc-editor.org/rfc/rfc9000#section-7.5
-- # Implementations MUST support buffering at least 4096 bytes of data
-- # received in out-of-order CRYPTO frames.
cryptoCap :: Property
cryptoCap =
  let sp = snd (unwrap (cryptoReceived 0 (B.replicate 100 1) (newSpace InitialSpace)))
  in conjoin
       [ fmap fst (cryptoReceived 101 (B.replicate 16383 2) sp) === Right B.empty
       , fmap fst (cryptoReceived 101 (B.replicate 16384 2) sp) === Left CryptoBufferExceeded
       , fmap fst (cryptoReceived 100 (B.replicate 16384 2) sp) === Right (B.replicate 16384 2)
       , fmap fst (cryptoReceived 0 (B.replicate 100 1) sp) === Right B.empty ]

-- | Q9 and step 4 (R C4): 2500 packets, every third ack-eliciting and
-- so in flight, packet 7 padded after it was built and so in flight too,
-- the rest ACK-only; then an ACK of all of them: every packet in flight
-- is there, of the rest only the newest 1000, and the forgotten ones are
-- not taken for packets never sent.
--
-- = https://www.rfc-editor.org/rfc/rfc9002#section-2
-- # Packets are considered in flight when they are ack-eliciting or
-- # contain a PADDING frame, and they have been sent but are not
-- # acknowledged, declared lost, or discarded along with old keys.
forgettableKept :: Property
forgettableKept =
  let inFlight n = n `mod` 3 == 0 || n == 7
      one sp n = (if n == 7 then packetPadded 7 1200 else id)
                   (packetSentCarrying firstContext t0 (n `mod` 3 == 0) Nothing 100 [ CarriedMaxStreams Unidirectional n | n `mod` 3 == 0 ] sp)
      sent = foldl one (newSpace ApplicationSpace) [0 .. 2499 :: Word64]
      acked = ackReceived [(0, 2499)] sent
      rest = [ n | n <- [0 .. 2499], not (inFlight n) ]
      kept = drop (length rest - 1000) rest
      expected = reverse (sort ([ n | n <- [0 .. 2499], inFlight n ] ++ kept))
  in conjoin
       [ counterexample "the oldest of the rest kept is 1000" (take 1 kept === [1000])
       , bytesInFlight sent === 834 * 100 + 1200 .&&. elicitingInFlight sent === 834
       , fmap (map sentNumber . fst) acked === Right expected
       , fmap (\(_, sp) -> (bytesInFlight sp, elicitingInFlight sp)) acked === Right (0, 0) ]

-- | 16,284 pieces of 100 octets, each one octet past the last, over a
-- gap at 0 (the coverage audit of 2026-12-07, Q-1): held as one run of
-- 16,383 octets, not 1.6 MB, and delivered whole once the gap fills.
cryptoOverlap :: Property
cryptoOverlap =
  let stream = B.pack [ fromIntegral (i `mod` 251) | i <- [0 .. 16383 :: Int] ]
      piece k = cryptoReceived (fromIntegral k) (B.take 100 (B.drop k stream))
      held = foldl (\acc k -> acc >>= \(_, sp) -> piece k sp) (Right (B.empty, newSpace InitialSpace)) [1 .. 16284]
  in case held of
       Left e -> counterexample (show e) False
       Right (_, sp) -> conjoin
         [ cryptoHeld sp === 16383
         , fmap fst (cryptoReceived 0 (B.take 1 stream) sp) === Right stream ]

-- | A piece is copied as it is taken in, so that, held, it does not keep
-- its packet's plaintext alive (L-4). Copied before it is delivered, as
-- every piece is, a piece delivered alone is the copy itself: it shares
-- no octet with the packet.
cryptoCopied :: Property
cryptoCopied =
  let packet = B.replicate 1200 0x61
      address bs = let (fp, _) = BI.toForeignPtr0 bs in unsafeForeignPtrToPtr fp
      shares d = let off = address d `minusPtr` address packet in off >= 0 && off < B.length packet
      (out, _) = unwrap (cryptoReceived 0 (B.take 100 (B.drop 50 packet)) (newSpace HandshakeSpace))
  in out === B.replicate 100 0x61 .&&. counterexample "shares the packet" (not (shares out))

-- | Q9's 4096 pieces: one-octet pieces with a gap before each. Filling
-- the gaps joins them into one run, which makes room again.
cryptoPieces :: Property
cryptoPieces =
  let put o acc = acc >>= cryptoReceived o (B.singleton 7) . snd
      start = Right (B.empty, newSpace HandshakeSpace)
      held n = foldr put start [ 2 * k | k <- [1 .. n] ]
      filled = foldr put (held 4096) [ 2 * k + 1 | k <- [1 .. 4095] ]
  in conjoin
       [ fmap (cryptoHeld . snd) (held 4096) === Right 4096
       , fmap fst (held 4097) === Left CryptoBufferExceeded
       , counterexample "the gaps filled: one run" (fmap (cryptoHeld . snd) filled === Right 8191)
       , counterexample "then room for more" (fmap fst (put 9000 filled) === Right B.empty) ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.1.3
-- # *  If the packet is from a previously installed encryption level, it
-- #    MUST NOT contain data that extends past the end of previously
-- #    received data in that flow.  Implementations MUST treat any
-- #    violations of this requirement as a connection error of type
-- #    PROTOCOL_VIOLATION.
cryptoClosed :: Property
cryptoClosed =
  let sp = unwrap (cryptoClose (snd (unwrap (cryptoReceived 0 (B.replicate 100 1) (newSpace InitialSpace)))))
  in conjoin
       [ fmap fst (cryptoReceived 40 (B.replicate 60 1) sp) === Right B.empty
       , fmap fst (cryptoReceived 40 (B.replicate 61 1) sp) === Left CryptoPastOldLevel
       , fmap fst (cryptoReceived 100 (B.replicate 1 1) sp) === Left CryptoPastOldLevel ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-4.1.3
-- # When TLS
-- #    provides keys for a higher encryption level, if there is data from
-- #    a previous encryption level that TLS has not consumed, this MUST
-- #    be treated as a connection error of type PROTOCOL_VIOLATION.
cryptoUnconsumed :: Property
cryptoUnconsumed =
  let sp = snd (unwrap (cryptoReceived 10 (B.replicate 5 1) (newSpace HandshakeSpace)))
  in conjoin
       [ fmap (const ()) (cryptoClose sp) === Left CryptoUnconsumed
       , fmap (const ()) (cryptoClose (newSpace HandshakeSpace)) === Right () ]

unwrap :: Show e => Either e a -> a
unwrap = either (error . show) id

packetsCounted :: Property
packetsCounted =
  let sp1 = foldl (\sp el -> packetSent firstContext t0 el Nothing 100 sp) (newSpace ApplicationSpace) [True, False, True, False, False]
      sp2 = packetPadded 3 1200 sp1
  in conjoin
       [ counterexample "two ack-eliciting, three ACKs alone" (packetsInFlight sp1 === 2)
       , counterexample "one of them padded" (packetsInFlight sp2 === 3)
       , counterexample "acknowledged" (fmap (packetsInFlight . snd) (ackReceived [(0, 1)] sp2) === Right 2) ]
