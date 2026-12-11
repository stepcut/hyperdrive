-- | A stream's receiving part (step 3, part 3a): reassembly, the final
-- size, flow control, the credit given back, a reset, and a stop.
module StreamTests (streamTests) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Ptr (minusPtr)
import Data.ByteString (ByteString)
import Data.Word (Word64)
import Hyperdrive.QUIC.Stream
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

streamTests :: TestTree
streamTests = testGroup "a stream's receiving part (step 3, part 3a)"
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
  , counterexample "the same fin again" (fmap (gotFin . fst) (recvData 0 (bytes 4) True (snd (right (recvData 0 (bytes 4) True fresh)))) === Right False) ]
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
  in conjoin [ gotNothing g === True, gotNew g === 0, recvHighest r === 0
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
