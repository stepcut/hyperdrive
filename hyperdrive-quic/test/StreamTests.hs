-- | A stream's receiving part (step 3, part 3a): reassembly, the final
-- size, flow control, the credit given back, a reset, and a stop. Its
-- sending part (part 3b-i): what goes next within the peer's limit, the
-- fin once, the acknowledged prefix; the limit raised, the blocked state,
-- a reset, the priority (part 3b-ii).
module StreamTests (streamTests) where

import Control.Exception (evaluate)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Ptr (minusPtr)
import Data.ByteString (ByteString)
import Data.Maybe (isJust)
import Data.Word (Word64)
import Hyperdrive.Priority (defaultPriority, mkPriority)
import Hyperdrive.QUIC.Stream
import System.Mem (getAllocationCounter)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

streamTests :: TestTree
streamTests = testGroup "a stream" [receiving, sending, resending]

resending :: TestTree
resending = testGroup "its sending part, resent (step 4, part 4b)"
  [ testProperty "a model: frames lost and acknowledged in any order; each slice is the octets at its offset, none acknowledged; all resent and acknowledged, everything is" (withMaxSuccess 500 resendModel)
  , testProperty "the later octets lost, the earlier still in flight: only those lost are sent again" (once resendOnlyLost)
  , testProperty "the fin lost: sent again at the end, alone if no octet is owed; not once acknowledged" (once resendFin)
  , testProperty "a reset: nothing owed again; a Retry's restart: everything from offset 0" (once resendResetRestart)
  , testProperty "one frame lost among 10,000: neither the acknowledged ranges nor the octets kept are walked (the full review of step 4, M1)" (once resendNoWalk)
  ]

sending :: TestTree
sending = testGroup "its sending part (step 3, part 3b-i)"
  [ testProperty "a model: the octets appended are taken once, in order, within the limit; acknowledged in any order, the prefix frees them all" (withMaxSuccess 500 sendModel)
  , testProperty "the peer's limit: no octet past it; the fin only with the last octet, or alone after it" (once sendLimit)
  , testProperty "acknowledgements: only the prefix's growth frees; repeats, overlaps and ranges below it nothing" (once sendAcks)
  , testProperty "empty chunks are not held" (once sendEmpty)
  , testProperty "done: the fin's frame and every octet acknowledged, in either order; a fin alone counts" (once sendFinAcked)
  , testProperty "the limit raised: a smaller one ignored; the priority kept (part 3b-ii)" (once sendRaise)
  , testProperty "blocked: octets queued at the limit, once a limit; none with nothing queued (R16)" (once sendBlockedOnce)
  , testProperty "a reset: everything dropped, the code and final size kept, later ACKs free nothing (R10, F2)" (once sendResetDrops)
  , testProperty "a model: appends, takes, raises and a reset at random; no octet past the limit, nothing after the reset" (withMaxSuccess 500 sendResetModel)
  ]

receiving :: TestTree
receiving = testGroup "its receiving part (step 3, part 3a)"
  [ testProperty "stream IDs: initiator, direction, index (RFC 9000 Section 2.1)" (once ids)
  , testProperty "a model: a string split, overlapped, duplicated and reordered arrives once, in order, the fin last" (withMaxSuccess 500 reassembly)
  , testProperty "delivered data is a copy, never a slice of the packet's plaintext (Q3)" (once copied)
  , testProperty "the final size: a change, a fin below what arrived, data past it" (once finalSize)
  , testProperty "flow control: the largest offset against the limit sent, not the octets" (once flowControl)
  , testProperty "an empty frame without fin moves nothing" (once emptyFrame)
  , testProperty "consumed: credit back, MAX_STREAM_DATA at half the window, none once the size is known" (once consumed)
  , testProperty "a reset: the size checked, held data dropped, the credit back; ignored once all was delivered" (once reset)
  , testProperty "a stop: held data dropped, credit back now and as more arrives, up to the final size" (once stop)
  , testProperty "a model: credit given back over a stream's life is its final size, whatever ends it" (withMaxSuccess 500 creditTotal)
  , testProperty "complete once every octet has arrived; stopped by a stop or a reset (part 3b-ii)" (once completeStopped)
  ]

ids :: Property
ids = conjoin
  [ map initiator [0, 1, 2, 3] === [ByClient, ByServer, ByClient, ByServer]
  , map isUnidirectional [0, 1, 2, 3] === [False, False, True, True]
  , map streamIndex [0, 4, 8, 3, 7] === [0, 1, 2, 0, 1] ]

right :: Either RecvError a -> a
right = either (error . show) id

feed :: [(Word64, ByteString, Bool)] -> Recv -> ([Received], Recv)
feed frames r0 = foldl' (\(acc, r) (o, d, f) -> let (g, r') = right (recvData o d f r) in (acc ++ [g], r')) ([], r0) frames

-- | A string, and frames that cover it: random slices, some repeated,
-- one of them reaching the end with the fin, in random order.
data Split = Split ByteString [(Word64, ByteString, Bool)]
  deriving Show

instance Arbitrary Split where
  arbitrary = do
    n <- choose (0, 3000)
    s <- B.pack <$> vectorOf n arbitrary
    -- a cover: consecutive cuts, then extra overlapping slices
    cuts <- sortedCuts n
    let base = [ (fromIntegral a, B.take (b - a) (B.drop a s)) | (a, b) <- zip (0 : cuts) (cuts ++ [n]), b > a ]
    extra <- listOf $ do
      a <- choose (0, max 0 (n - 1))
      l <- choose (0, n - a)
      pure (fromIntegral a, B.take l (B.drop a s))
    let frames = [ (o, d, o + fromIntegral (B.length d) == fromIntegral n) | (o, d) <- base ++ extra ]
          -- the fin on every frame reaching the end, and at least one
          ++ [ (fromIntegral n, B.empty, True) ]
    Split s <$> shuffle frames
    where
      sortedCuts n = do
        k <- choose (0, 20)
        cs <- vectorOf k (choose (1, max 1 (n - 1)))
        pure (dedupe (filter (< n) (sortNub cs)))
      sortNub = foldr insert []
      insert x [] = [x]
      insert x (y : ys) | x < y = x : y : ys | x == y = y : ys | otherwise = y : insert x ys
      dedupe = id

reassembly :: Split -> Property
reassembly (Split s frames) =
  let (gots, r) = feed frames (newRecv 1000000)
      out = B.concat (map gotData gots)
      fins = length (filter gotFin gots)
      finLast = case [ i | (i, g) <- zip [0 :: Int ..] gots, gotFin g ] of
        [i] -> all (B.null . gotData) (drop (i + 1) gots)
        _ -> False
  in conjoin
       [ out === s
       , fins === 1
       , property finLast
       , recvPieces r === 0
       , recvDelivered r === fromIntegral (B.length s) ]

-- | Data delivered at once and data held then delivered: neither points
-- into the buffer it came from.
copied :: Property
copied =
  let buffer = B.pack [0 .. 199]
      inBuffer b = let (fp, n) = BI.toForeignPtr0 b
                       (bp, m) = BI.toForeignPtr0 buffer
                       d = unsafeForeignPtrToPtr fp `minusPtr` unsafeForeignPtrToPtr bp
                   in n > 0 && d >= 0 && d < m
      (g1, _) = right (recvData 0 (B.take 50 (B.drop 100 buffer)) False (newRecv 1000))
      (_, r) = right (recvData 10 (B.take 10 (B.drop 20 buffer)) False (newRecv 1000))
      (g2, _) = right (recvData 0 (B.take 10 (B.drop 30 buffer)) False r)
  in conjoin [ property (not (inBuffer (gotData g1))), property (not (inBuffer (gotData g2)))
             , B.length (gotData g2) === 20 ]

finalSize :: Property
finalSize = conjoin
  [ counterexample "a fin at another size" (recvData 5 (B.pack [1]) True (snd (right (recvData 0 (bytes 4) True fresh))) === Left FinalSize)
  , counterexample "a fin below what arrived" (recvData 0 (bytes 3) True (snd (right (recvData 0 (bytes 5) False fresh))) === Left FinalSize)
  , counterexample "data past the size" (recvData 4 (bytes 1) False (snd (right (recvData 0 (bytes 4) True fresh))) === Left FinalSize)
  , counterexample "data up to the size" (fmap (gotNew . fst) (recvData 2 (bytes 2) False (snd (right (recvData 0 (bytes 4) True fresh)))) === Right 0)
  , counterexample "the same fin again" (fmap (gotFin . fst) (recvData 0 (bytes 4) True (snd (right (recvData 0 (bytes 4) True fresh)))) === Right False)
    -- the window first (R6; Fable's audit of part 3d, L1)
  , counterexample "past the size and the window" (recvData 100 (bytes 1) False (snd (right (recvData 0 (bytes 4) True fresh))) === Left FlowControl)
  , counterexample "a fin past the size and the window" (recvData 0 (bytes 101) True (snd (right (recvData 0 (bytes 4) True fresh))) === Left FlowControl) ]
  where fresh = newRecv 100

bytes :: Int -> ByteString
bytes n = B.replicate n 7

flowControl :: Property
flowControl = conjoin
  [ fmap (gotNew . fst) (recvData 90 (bytes 10) False r) === Right 100
  , recvData 91 (bytes 10) False r === Left FlowControl
  , counterexample "a fin at the limit" (fmap (gotNew . fst) (recvData 100 B.empty True r) === Right 100)
  , counterexample "a fin past it" (recvData 101 B.empty True r === Left FlowControl) ]
  where r = newRecv 100

emptyFrame :: Property
emptyFrame =
  let (g, r) = right (recvData 50 B.empty False (newRecv 100))
  in conjoin [ gotData g === B.empty, gotNew g === 0, recvHighest r === 0
             , counterexample "past a known size" (recvData 9 B.empty False (snd (right (recvData 0 (bytes 8) True (newRecv 100)))) === Left FinalSize) ]

-- | Window 100: consuming 49 gives credit and no MAX_STREAM_DATA; 50
-- more (99 consumed) raises the limit to 199; after the fin, consuming
-- gives credit but no limit.
consumed :: Property
consumed =
  let r0 = snd (right (recvData 0 (bytes 100) False (newRecv 100)))
      (c1, l1, r1) = recvConsumed 49 r0
      (c2, l2, r2) = recvConsumed 1 r1
      (c3, l3, _) = recvConsumed 1000 r2
      done = snd (right (recvData 0 (bytes 100) True (newRecv 100)))
      (c4, l4, _) = recvConsumed 100 done
  in conjoin
       [ (c1, l1) === (49, Nothing)
       , (c2, l2) === (1, Just 150)
       , counterexample "never past what was delivered" ((c3, l3) === (50, Just 200))
       , counterexample "no MAX_STREAM_DATA once the size is known" ((c4, l4) === (100, Nothing)) ]

reset :: Property
reset =
  let held = snd (right (recvData 50 (bytes 10) False (snd (right (recvData 0 (bytes 20) False (newRecv 100))))))
      (out, r) = right (recvReset 80 held)
      allIn = snd (right (recvData 0 (bytes 20) True (newRecv 100)))
  in conjoin
       [ out === ResetTaken 20 80, recvPieces r === 0, recvCredited r === 80
       , counterexample "consumed later is ignored" ((\(c, _, _) -> c) (recvConsumed 20 r) === 0)
       , counterexample "a repeat" (fmap fst (recvReset 80 r) === Right ResetIgnored)
       , counterexample "another size" (recvReset 81 r === Left FinalSize)
       , counterexample "below the highest" (recvReset 59 held === Left FinalSize)
       , counterexample "past the limit" (recvReset 101 held === Left FlowControl)
       , counterexample "another size, past the limit: the window first (R6)" (recvReset 101 r === Left FlowControl)
       , counterexample "all delivered: ignored (R15)" (fmap fst (recvReset 20 allIn) === Right ResetIgnored)
       , counterexample "all delivered: still checked" (recvReset 21 allIn === Left FinalSize) ]

stop :: Property
stop =
  let r0 = snd (right (recvData 0 (bytes 30) False (newRecv 100)))
      (_, _, r1) = recvConsumed 10 r0
      (c, r2) = recvStop r1
      (g, r3) = right (recvData 30 (bytes 20) True r2)
      (g', _) = right (recvData 0 (bytes 50) True r3)
  in conjoin
       [ c === 20, gotData g === B.empty, gotCredit g === 20, recvCredited r3 === 50
       , counterexample "a repeat gives nothing" (gotCredit g' === 0)
       , counterexample "a stop with the size known gives it all" (fst (recvStop (snd (right (recvData 40 (bytes 10) True (newRecv 100))))) === 50) ]

-- | Random frames of a 1000-octet stream, consumption in between, and
-- an end (a reset, a stop, or reading it all): the credit given back is
-- the final size, never more.
creditTotal :: Property
creditTotal = forAll (vectorOf 12 (choose (0, 999))) $ \offs ->
  forAll (choose (0 :: Int, 2)) $ \ending ->
  forAll (vectorOf 12 (choose (0, 200))) $ \reads' ->
  let size = 1000 :: Word64
      frames = [ (fromIntegral o, bytes (min 100 (1000 - o)), o + min 100 (1000 - o) == 1000) | o <- offs ]
      step (r, credit) ((o, d, f), n) =
        let (g, r') = right (recvData o d f r)
            (c, _, r'') = recvConsumed n r'
        in (r'', credit + gotCredit g + c)
      (r1, credit1) = foldl' step (newRecv 1000, 0) (zip frames reads')
      (r2, credit2) = case ending of
        0 -> case right (recvReset size r1) of
               (ResetTaken _ c, r) -> (r, credit1 + c)
               -- everything was delivered (R15): the rest comes back as read
               (ResetIgnored, r) -> let (c, _, r') = recvConsumed 1000 r in (r', credit1 + c)
        1 -> let (c, r) = recvStop r1
                 (g, r') = right (recvData 0 (bytes 1000) True r)
             in (r', credit1 + c + gotCredit g)
        _ -> let (g, r) = right (recvData 0 (bytes 1000) True r1)
                 (c, _, r') = recvConsumed 1000 r
             in (r', credit1 + gotCredit g + c)
  in counterexample (show (ending, credit2)) $ conjoin [ credit2 === size, recvCredited r2 === size ]

-- | Chunks appended (the last with the fin) and takes of random sizes
-- interleaved, the limit raised past the total; then the ranges taken
-- acknowledged in a random order, some twice.
sendModel :: Property
sendModel =
  forAll (listOf1 (B.pack <$> listOf arbitrary)) $ \chunks ->
  forAll (vectorOf (length chunks) (choose (0, 300))) $ \takes ->
  let total = sum (map B.length chunks)
      limit = fromIntegral total
      appendAt i s = sendAppend [chunks !! i] (i == length chunks - 1) s
      -- append one, take some, for each chunk; then take the rest
      step (s, acc) (i, n) = let (ps, f, s') = sendTake n (appendAt i s) in (s', (sendNext s, ps, f) : acc)
      (s1, acc1) = foldl' step (newSend limit, []) (zip [0 ..] takes)
      (ps2, f2, s2) = sendTake maxBound s1
      frames = reverse ((sendNext s1, ps2, f2) : acc1)
      ranges = [ (o, fromIntegral (sum (map B.length ps)), f) | (o, ps, f) <- frames, f || not (null ps) ]
  in forAll (shuffle (ranges ++ take 3 ranges)) $ \order ->
     let (freed, s3) = foldl' (\(t, s) (o, l, f) -> let (n, s') = sendAcked o l f s in (t + n, s')) (0, s2) order
     in conjoin
          [ counterexample "in order, once" (B.concat [ B.concat ps | (_, ps, _) <- frames ] === B.concat chunks)
          , counterexample "offsets follow" (and [ o' == o + fromIntegral (sum (map B.length ps)) | ((o, ps, _), (o', _, _)) <- zip frames (drop 1 frames) ])
          , counterexample "no empty piece" (all (all (not . B.null)) [ ps | (_, ps, _) <- frames ])
          , counterexample "the fin once, last" (map (\(_, _, f) -> f) (filter (\(_, _, f) -> f) frames) === [True] .&&. (\(_, _, f) -> f) (last (filter (\(_, ps, f) -> f || not (null ps)) frames)) === True)
          , counterexample "held before acknowledging" (sendHeld s2 === total .&&. sendInFlight s2 === total)
          , counterexample "kept in flight: the offsets' difference, as acknowledgements come"
              (snd (foldl' (\(s, ok) (o, l, f) -> let s' = snd (sendAcked o l f s) in (s', ok .&&. sendInFlight s' === sendHeld s')) (s2, property True) order))
          , counterexample "all freed" (freed === total .&&. sendHeld s3 === 0)
          , counterexample "done once all is acknowledged, the fin with it" (sendDone s2 === False .&&. sendDone s3 === True)
          , counterexample "nothing more wanted" (sendWants s2 === False) ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-19.8
-- # The FIN bit (0x01) indicates that the frame marks the end of the
-- #    stream.  The final size of the stream is the sum of the offset and
-- #    the length of this frame.
sendLimit :: Property
sendLimit =
  let s = sendAppend [bytes 10] True (newSend 6)
      (ps1, f1, s1) = sendTake 100 s
      atLimit = sendAppend [bytes 6] True (newSend 6)
      (ps2, f2, _) = sendTake 100 atLimit
      noData = sendAppend [] True (newSend 0)
      (ps3, f3, s3) = sendTake 100 noData
  in conjoin
       [ (B.concat ps1, f1) === (bytes 6, False)
       , counterexample "nothing more until the limit rises" (sendWants s1 === False .&&. sendAvailable s1 === 0)
       , counterexample "the fin with the last octet at the limit" ((B.concat ps2, f2) === (bytes 6, True))
       , counterexample "the fin alone, with no credit" ((B.concat ps3, f3) === (B.empty, True) .&&. sendWants s3 === False)
       , counterexample "a take of 2" ((\(ps, f, _) -> (B.concat ps, f)) (sendTake 2 s) === (bytes 2, False)) ]

sendAcks :: Property
sendAcks =
  let (_, _, s) = sendTake 100 (sendAppend [bytes 10, bytes 10] False (newSend 100))
      (n1, s1) = sendAcked 5 5 False s       -- above the prefix
      (n2, s2) = sendAcked 12 3 False s1     -- apart
      (n3, s3) = sendAcked 0 5 False s2      -- the prefix: to 10
      (n4, s4) = sendAcked 0 8 False s3      -- below it
      (n5, s5) = sendAcked 9 4 False s4      -- across it, touching 12
      (n6, s6) = sendAcked 15 5 False s5     -- touching 15: to 20
  in conjoin
       [ (n1, n2, n3, n4, n5, n6) === (0, 0, 10, 0, 5, 5)
       , map sendHeld [s1, s3, s5, s6] === [20, 10, 5, 0] ]

sendEmpty :: Property
sendEmpty =
  let (ps, _, s) = sendTake 100 (sendAppend [B.empty, bytes 3, B.empty] False (newSend 100))
  in conjoin [ ps === [bytes 3], sendHeld s === 3 ]

-- | Ten octets sent as two frames, the second with the fin; then a
-- stream whose fin goes alone, after its octets.
sendFinAcked :: Property
sendFinAcked =
  let (_, _, s0) = sendTake 5 (sendAppend [bytes 10] True (newSend 100))
      (_, f, s) = sendTake 100 s0
      finFirst = snd (sendAcked 5 5 True s)
      dataFirst = snd (sendAcked 0 5 False s)
      (_, _, a0) = sendTake 100 (sendAppend [bytes 4] False (newSend 100))
      (_, aloneFin, a) = sendTake 100 (sendAppend [] True a0)
      a1 = snd (sendAcked 0 4 False a)
  in conjoin
       [ counterexample "the fin on the second frame" (f === True)
       , counterexample "the fin's frame first: not done" (sendDone finFirst === False)
       , counterexample "then the rest: done" (sendDone (snd (sendAcked 0 5 False finFirst)) === True)
       , counterexample "the octets first: not done" (sendDone (snd (sendAcked 5 5 False dataFirst)) === False)
       , counterexample "then the fin's frame: done" (sendDone (snd (sendAcked 5 5 True dataFirst)) === True)
       , counterexample "the fin alone" (aloneFin === True .&&. sendDone a1 === False .&&. sendDone (snd (sendAcked 4 0 True a1)) === True) ]

-- | Four octets of ten taken at a limit of 4.
atFour :: Send
atFour = let (_, _, s) = sendTake 100 (sendAppend [bytes 10] False (newSend 4)) in s

-- = https://www.rfc-editor.org/rfc/rfc9000#section-4.1
-- # A sender MUST ignore any MAX_STREAM_DATA or MAX_DATA frames that do
-- # not increase flow control limits.
sendRaise :: Property
sendRaise =
  let p = maybe defaultPriority id (mkPriority 0 True)
  in counterexample "urgency 0 incremental" (p /= defaultPriority) .&&. conjoin
       [ counterexample "stopped at its limit" (sendWants atFour === False)
       , counterexample "a smaller limit ignored" (sendPeerLimit (sendRaiseLimit 3 atFour) === 4 .&&. sendWants (sendRaiseLimit 3 atFour) === False)
       , counterexample "a larger one: two more" (sendAvailable (sendRaiseLimit 6 atFour) === 2 .&&. sendWants (sendRaiseLimit 6 atFour) === True)
       , counterexample "the priority: the default, then kept across a raise and a take"
           (sendPriority atFour === defaultPriority
            .&&. sendPriority ((\(_, _, s) -> s) (sendTake 1 (sendRaiseLimit 6 (sendSetPriority p atFour)))) === p) ]

sendBlockedOnce :: Property
sendBlockedOnce =
  let noted = sendBlocked atFour
      raised = (\(_, _, s) -> s) (sendTake 100 (sendRaiseLimit 6 (maybe atFour id noted)))
      finAlone = (\(_, _, s) -> s) (sendTake 100 (sendAppend [] True (sendAppend [bytes 4] False (newSend 4))))
  in conjoin
       [ counterexample "at the limit with octets queued" (isJust noted)
       , counterexample "once a limit" (fmap sendBlocked noted === Just Nothing)
       , counterexample "again at the raised limit" (fmap sendPeerLimit (sendBlocked raised) === Just 6)
       , counterexample "under the limit" (sendBlocked (sendAppend [bytes 10] False (newSend 4)) === Nothing)
       , counterexample "nothing queued, the fin sent" (sendBlocked finAlone === Nothing) ]

-- | Six octets of ten sent, the fin queued; then all ten sent with the
-- fin.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.3
-- # A sender MUST NOT send a STREAM or
-- # STREAM_DATA_BLOCKED frame for a stream in the "Reset Sent" state or
-- # any terminal state -- that is, after sending a RESET_STREAM frame.
sendResetDrops :: Property
sendResetDrops =
  let (_, _, s) = sendTake 6 (sendAppend [bytes 10] True (newSend 100))
      r = sendReset 9 s
      (_, _, whole) = sendTake 100 (sendAppend [bytes 10] True (newSend 100))
      afterFin = sendReset 9 whole
      (ps, f, _) = sendTake 100 r
  in conjoin
       [ counterexample "nothing held or in flight" (sendHeld r === 0 .&&. sendInFlight r === 0)
       , counterexample "nothing to send, not even the fin" (sendWants r === False .&&. (ps, f) === ([], False))
       , counterexample "the final size and the code" (sendNext r === 6 .&&. sendResetCode r === Just 9 .&&. sendStopped r === False)
       , counterexample "an ACK frees nothing" (sendAcked 0 6 False r === (0, r))
       , counterexample "nor makes it done, the fin's frame acknowledged after the reset"
           (sendDone (snd (sendAcked 0 10 True afterFin)) === False .&&. sendDone (snd (sendAcked 0 10 True whole)) === True)
       , counterexample "the peer's STOP_SENDING" (sendStopped (sendStop 3 s) === True .&&. sendResetCode (sendStop 3 s) === Just 3)
       -- = https://www.rfc-editor.org/rfc/rfc9000#section-3.1
       -- # Once a packet containing a RESET_STREAM has been acknowledged, the
       -- # sending part of the stream enters the "Reset Recvd" state, which is a
       -- # terminal state.
       , counterexample "Reset Recvd once acknowledged, only after a reset"
           (sendResetRecvd r === False .&&. sendResetRecvd (sendResetAcked r) === True .&&. sendResetRecvd (sendResetAcked s) === False) ]

data SendOp = OpAppend ByteString Bool | OpTake Int | OpRaise Word64 | OpReset
  deriving Show

-- | What a take gave: its offset, octets and fin, the limit then, and
-- whether it came after the reset.
data Took = Took Word64 [ByteString] Bool Word64 Bool
  deriving Show

-- | Appends (never after the fin or the reset, as the connection
-- ensures), takes and raises of the peer's limit at random, with one
-- reset at a random point; then every range taken acknowledged in a
-- random order.
sendResetModel :: Property
sendResetModel =
  forAll (choose (0, 500)) $ \limit0 ->
  forAll (listOf1 op) $ \ops0 ->
  forAll (choose (0, length ops0)) $ \at ->
  let ops = take at ops0 ++ [OpReset] ++ drop at ops0
      step (s, ended, appended, took) o = case o of
        OpAppend d fin
          | ended || sendFin s -> (s, ended, appended, took)
          | otherwise -> (sendAppend [d] fin s, ended, d : appended, took)
        OpTake n -> let (ps, f, s') = sendTake n s in (s', ended, appended, Took (sendNext s) ps f (sendPeerLimit s) ended : took)
        OpRaise n -> (sendRaiseLimit n s, ended, appended, took)
        OpReset -> (sendReset 7 s, True, appended, took)
      (s1, _, appendedR, tookR) = foldl' step (newSend limit0, False, [], []) ops
      tooks = reverse tookR
      taken = B.concat [ B.concat ps | Took _ ps _ _ _ <- tooks ]
      ranges = [ (o, fromIntegral (sum (map B.length ps)), f) | Took o ps f _ _ <- tooks ]
  in forAll (shuffle ranges) $ \order ->
     let (freed, s2) = foldl' (\(t, s) (o, l, f) -> let (n, s') = sendAcked o l f s in (t + n, s')) (0, s1) order
     in conjoin
          [ counterexample "no octet past the limit of its take"
              (and [ o + fromIntegral (sum (map B.length ps)) <= l | Took o ps _ l _ <- tooks ])
          , counterexample "the octets taken: those appended, in order" (taken `B.isPrefixOf` B.concat (reverse appendedR))
          , counterexample "nothing taken after the reset" (and [ null ps && not f | Took _ ps f _ True <- tooks ])
          , counterexample "the final size: what was taken" (sendNext s1 === fromIntegral (B.length taken))
          , counterexample "nothing held, nothing freed, never done" (sendHeld s2 === 0 .&&. freed === 0 .&&. sendDone s2 === False)
          , sendResetCode s2 === Just 7 ]
  where
    op = frequency [ (3, OpAppend <$> (B.pack <$> listOf arbitrary) <*> frequency [(1, pure True), (5, pure False)])
                   , (3, OpTake <$> choose (0, 300))
                   , (1, OpRaise <$> choose (0, 2000)) ]

completeStopped :: Property
completeStopped =
  let (_, r1) = right (recvData 0 (bytes 5) False (newRecv 100))
      (_, r2) = right (recvData 5 (bytes 5) True r1)
      (_, gap) = right (recvData 5 (bytes 5) True (newRecv 100))
  in conjoin
       [ counterexample "not before the fin" (recvComplete r1 === False)
       , counterexample "every octet" (recvComplete r2 === True)
       , counterexample "the size known, data missing" (recvComplete gap === False)
       , counterexample "stopped" (map recvStopped [r1, snd (recvStop r1), snd (right (recvReset 5 r1))] === [False, True, True])
       , counterexample "after a stop, the rest in order" (recvComplete (after (snd (recvStop r1))) === True)
       , counterexample "after a stop, past a gap" (recvComplete (after (snd (recvStop (newRecv 100)))) === False)
       , counterexample "reset by the peer, not by our stop"
           (map recvResetByPeer [r1, snd (recvStop r1), snd (right (recvReset 5 r1))] === [False, False, True]) ]
  where after = snd . right . recvData 5 (bytes 5) True

------------------------------------------------------------------------
-- Resending (step 4, part 4b)

data ResendOp = LoseFrame Int | AckFrame Int | Slice Int
  deriving (Show)

-- | The stream's octets taken in frames; then frames lost and
-- acknowledged, and what is owed again sliced, at random. Each slice is
-- the original octets at its offset, owes no octet acknowledged before
-- it, and is itself a frame that can be lost or acknowledged. At the
-- end every frame still unacknowledged is lost and everything owed
-- resent and acknowledged: the part is done.
resendModel :: Property
resendModel =
  forAll (listOf1 (choose (1, 300))) $ \sizes ->
  forAll (choose (1, 400)) $ \room ->
  let total = sum sizes
      original = B.pack (take total (cycle [0 .. 250]))
      chunks = splitPlaces sizes original
      s0 = sendAppend chunks True (newSend 1000000)
      takeAll s acc = let (ps, fin, s') = sendTake room s
                          len = sum (map B.length ps)
                      in if len == 0 && not fin then (reverse acc, s)
                         else takeAll s' ((sendNext s, fromIntegral len, fin) : acc)
      (frames0, s1) = takeAll s0 []
  in forAll (listOf (genOp (length frames0))) $ \ops ->
     -- a frame is declared lost at most once, and not once acknowledged
     -- (a late ACK of a lost frame is allowed); the frames by index, and
     -- which were lost or acknowledged
     let step' (s, frames, done', acked, bad) op = case op of
           LoseFrame i | let j = i `mod` length frames, j `notElem` done' ->
             let (o, l, f) = frames !! j in (sendLost o l f s, frames, j : done', acked, bad)
           AckFrame i | let j = i `mod` length frames ->
             let (o, l, f) = frames !! j
             in (snd (sendAcked o l f s), frames, j : done', [ x | x <- [o .. o + l - 1] ] ++ acked, bad)
           Slice n -> case sendSlice n s of
             Just (o, ps, f, s') ->
               let d = B.concat ps
                   l = fromIntegral (B.length d)
                   wrong = [ "slice at " ++ show o ++ " not the original" | d /= B.take (B.length d) (B.drop (fromIntegral o) original) ]
                           ++ [ "slice at " ++ show o ++ " owes acknowledged octets" | any (`elem` acked) [o .. o + l - 1] ]
                           ++ [ "fin not at the end" | f, o + l /= fromIntegral total ]
               in (s', frames ++ [(o, l, f)], done', acked, wrong ++ bad)
             Nothing -> (s, frames, done', acked, bad)
           _ -> (s, frames, done', acked, bad)
         (sEnd, framesEnd, doneEnd, _, problems) = foldl step' (s1, frames0, [], [], []) ops
         -- every frame neither lost nor acknowledged is lost, then what is
         -- owed resent and acknowledged until done: an owed range dropped
         -- would leave the part never done
         lostAll = foldl (\s (o, l, f) -> sendLost o l f s) sEnd [ fr | (j, fr) <- zip [0 ..] framesEnd, j `notElem` doneEnd ]
         drain s n = case sendSlice room s of
           Just (o, ps, f, s') | n > (0 :: Int) -> drain (snd (sendAcked o (fromIntegral (sum (map B.length ps))) f s')) (n - 1)
           _ -> s
         final = drain lostAll 100000
     in counterexample (unlines problems) (null problems)
        .&&. counterexample "done at the end" (sendDone final && not (sendResending final))
  where
    genOp n = oneof [LoseFrame <$> choose (0, n), AckFrame <$> choose (0, n), Slice <$> choose (0, 500)]
    splitPlaces [] _ = []
    splitPlaces (k : ks) b = B.take k b : splitPlaces ks (B.drop k b)

resendOnlyLost :: Property
resendOnlyLost =
  let (_, _, s1) = sendTake 100 (sendAppend [B.replicate 5 1, B.replicate 5 2] False (newSend 1000))
  in fmap (\(o, ps, f, _) -> (o, B.concat ps, f)) (sendSlice 100 (sendLost 5 5 False s1)) === Just (5, B.replicate 5 2, False)

resendFin :: Property
resendFin =
  let (_, _, s1) = sendTake 100 (sendAppend [B.replicate 10 1] True (newSend 1000))
      lostAll = sendLost 0 10 True s1
      -- the octets acknowledged, the fin's frame not
      octetsOnly = sendLost 0 10 True (snd (sendAcked 0 5 False (snd (sendAcked 5 5 False s1))))
      finAcked = sendLost 0 10 True (snd (sendAcked 0 10 True s1))
      -- lost, then acknowledged late
      lostThenAcked = snd (sendAcked 0 10 True (sendLost 0 10 True s1))
  in conjoin
       [ fmap (\(o, ps, f, _) -> (o, B.concat ps, f)) (sendSlice 100 lostAll) === Just (0, B.replicate 10 1, True)
       , counterexample "the fin alone" (fmap (\(o, ps, f, _) -> (o, B.concat ps, f)) (sendSlice 100 octetsOnly) === Just (10, B.empty, True))
       , counterexample "acknowledged: nothing" (isJust (sendSlice 100 finAcked) === False .&&. sendResending finAcked === False)
       , counterexample "lost, then acknowledged: nothing" (sendResending lostThenAcked === False) ]

resendResetRestart :: Property
resendResetRestart =
  let (_, _, s1) = sendTake 100 (sendAppend [B.replicate 10 1, B.replicate 5 2] False (newSend 1000))
      reset = sendLost 0 15 False (sendReset 3 s1)
      -- owed again, then reset: nothing owed
      owedThenReset = sendReset 3 (sendLost 0 15 False s1)
      restarted = sendRestart (sendAppend [B.replicate 3 3] False s1)
      (ps, _, _) = sendTake 100 restarted
  in conjoin
       [ counterexample "reset" (sendResending reset === False .&&. isJust (sendSlice 100 reset) === False)
       , counterexample "owed, then reset" (sendResending owedThenReset === False .&&. sendWants owedThenReset === False)
       , counterexample "restart" (sendNext restarted === 0 .&&. B.concat ps === B.replicate 10 1 <> B.replicate 5 2 <> B.replicate 3 3) ]

-- | 10,000 frames of an octet, every other one but the first
-- acknowledged, so 5,000 ranges apart; then the last but one is lost,
-- and taken to be sent again. A walk of the ranges was 720 KB for
-- 10,000 of them, and one of the octets kept 1.7 MB, for each frame
-- lost.
resendNoWalk :: Property
resendNoWalk = ioProperty $ do
  let n = 10000 :: Int
      sent = foldl' (\s _ -> let (_, _, s') = sendTake 1 s in s') (sendAppend [B.replicate n 7] False (newSend 1000000)) [1 .. n]
      s0 = foldl' (\s o -> snd (sendAcked o 1 False s)) sent [1, 3 .. fromIntegral n - 1]
      off = fromIntegral n - 2
  _ <- evaluate s0
  (lost, s1) <- allocated (evaluate (sendLost off 1 False s0))
  (sliced, r) <- allocated (evaluate (case sendSlice 1 s1 of
    Just (o, ps, _, s2) | sum (map B.length ps) == 1 -> s2 `seq` Just o
    _ -> Nothing))
  pure $ conjoin
    [ r === Just off
    , counterexample ("sendLost: " ++ show lost) (lost < 20000)
    , counterexample ("sendSlice: " ++ show sliced) (sliced < 20000) ]
  where
    allocated act = do
      before <- getAllocationCounter
      x <- act
      after <- getAllocationCounter
      pure (before - after, x)
