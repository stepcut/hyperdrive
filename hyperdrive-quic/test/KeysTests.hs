-- | Which key is used for what (RFC 9001 Sections 4.9 and 6): levels
-- installed and discarded, the 1-RTT generations chosen by key phase
-- and packet number, and key updates started by either side.
module KeysTests (keysTests) where

import Control.Exception (evaluate)
import Data.Word (Word64)
import Hyperdrive.QUIC.Keys
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Test.QuickCheck hiding (Discard)
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)
import Thunks (thunkPaths)

keysTests :: TestTree
keysTests = testGroup "Keys (RFC 9001 Section 6)"
  [ testGroup "levels"
    [ testProperty "Initial and Handshake keys are used once installed, and not after discarding" (once levels)
    , testProperty "1-RTT keys ask for their next generation when installed" (once oneRttInstalled)
    ]
  , testGroup "choosing the read key (Section 6.5)"
    [ testProperty "the current phase's bit uses the current keys, at any packet number" prop_currentBit
    , testProperty "the other bit: below every packet of the current phase is previous, else next" prop_otherBit
    , testProperty "old keys are not tried above the current phase's lowest packet" (once oldKeysNotAbove)
    , testProperty "older keys above newer is KEY_UPDATE_ERROR, both ways it can arise (Section 6.4)" (once olderAbove)
    , testProperty "an update's packets in any order all open, with no error" prop_reorderedUpdate
    , testProperty "no next keys, or none to answer with, drops the packet" (once noNextKeys)
    ]
  , testGroup "updates"
    [ testProperty "the peer's update advances both phases, and frees and asks for keys" (once peerUpdate)
    , testProperty "a second update before we acknowledged the first is KEY_UPDATE_ERROR" (once consecutive)
    , testProperty "our update: write first, read when the peer answers" (once ourUpdate)
    , testProperty "an update cannot start without next keys, or while one is under way" (once cannotStart)
    , testProperty "the previous read keys are freed when asked" (once previousFreed)
    ]
  , testGroup "counters (Section 6.6)"
    [ testProperty "packets sealed count per write generation" (once sealedCount)
    , testProperty "failed decryptions count for the connection" (once failedCount)
    , testProperty "100,000 packets opened leave no thunk in the keys (space-leak review L-1)" (once noThunks)
    , testProperty "Initial and Handshake keys installed and kept for closing leave no thunk (L-8)" (once levelsNoThunks)
    ]
  ]

k :: Word64 -> KeyId
k = KeyId

-- | 1-RTT installed: read 1, write 2, next read 3, next write 4.
oneRtt :: Keys
oneRtt =
  let (a, _) = installRead ApplicationSpace (k 1) noKeys
      (b, _) = installWrite ApplicationSpace (k 2) a
  in keysDerived (k 2) (k 4) (keysDerived (k 1) (k 3) b)

-- | 1-RTT with packets 10 to 20 opened in phase 0.
received :: Keys
received = foldr (\pn ks -> right (opened Current pn ks)) oneRtt [10 .. 20]

-- | The lowest and highest packet numbers of a phase are updated with
-- every packet for the connection's life; a field left lazy would grow
-- a chain of min and max as long as the connection (L-1). No thunk is
-- reachable from the keys, each forced as it is kept.
noThunks :: Property
noThunks = ioProperty $ do
  ks <- evaluate (foldl' (\s pn -> right (opened Current pn s)) oneRtt [100000, 99999 .. 1])
  paths <- thunkPaths ks
  pure (paths === [])

-- | Keys installed and discarded at the Initial and Handshake levels
-- hold no thunk (space-leak review L-8), nor any of the caller's: the
-- key identifiers are forced as they are kept. (The review's thunk,
-- @snd (kInitial ks)@ kept in the new pair, was a selector, which the
-- garbage collector may remove before the walk sees it; it is gone from
-- the source all the same.)
levelsNoThunks :: Property
levelsNoThunks = ioProperty $ do
  let installs = [ installRead InitialSpace (k 1), installWrite InitialSpace (k 2)
                 , installRead HandshakeSpace (k 3), installWrite HandshakeSpace (k 4)
                 , installRead InitialSpace (k 5), installWrite HandshakeSpace (k 6) ]
  installed <- evaluate (foldl' (\s f -> fst (f s)) noKeys installs)
  closing <- evaluate (fst (discardForClosing installed))
  (,) <$> thunkPaths installed <*> thunkPaths closing >>= \paths -> pure (paths === ([], []))

right :: Show e => Either e (a, b) -> a
right = either (error . show) fst

levels :: Property
levels =
  let (a, _) = installRead InitialSpace (k 1) noKeys
      (b, _) = installWrite InitialSpace (k 2) a
      (c, _) = installRead HandshakeSpace (k 3) b
      (d, _) = installWrite HandshakeSpace (k 4) c
      (e, acts) = discardLevel InitialSpace d
      (f, acts2) = discardLevel HandshakeSpace e
  in conjoin
       [ chooseRead InitialSpace False 0 d === ReadWith (k 1) Current
       , writeKey InitialSpace d === Just (k 2, False)
       , chooseRead HandshakeSpace True 9 d === ReadWith (k 3) Current
       , writeKey HandshakeSpace d === Just (k 4, False)
       , chooseRead HandshakeSpace False 0 b === NoReadKey
       , acts === [Discard (k 1), Discard (k 2)]
       , chooseRead InitialSpace False 0 e === NoReadKey
       , writeKey InitialSpace e === Nothing
       , chooseRead HandshakeSpace False 0 e === ReadWith (k 3) Current
       , acts2 === [Discard (k 3), Discard (k 4)]
       , writeKey HandshakeSpace f === Nothing
       , snd (discardLevel InitialSpace f) === []
       , writeKey ApplicationSpace f === Nothing
       , chooseRead ApplicationSpace False 0 f === NoReadKey ]

oneRttInstalled :: Property
oneRttInstalled = conjoin
  [ snd (installRead ApplicationSpace (k 1) noKeys) === [DeriveNext (k 1)]
  , snd (installWrite ApplicationSpace (k 2) noKeys) === [DeriveNext (k 2)]
  , snd (installRead HandshakeSpace (k 1) noKeys) === []
  , writeKey ApplicationSpace oneRtt === Just (k 2, False)
  , chooseRead ApplicationSpace False 0 oneRtt === ReadWith (k 1) Current
  , chooseRead ApplicationSpace True 0 oneRtt === ReadWith (k 3) Next
  , readPhase oneRtt === False
  , writePhase oneRtt === False ]

prop_currentBit :: Word64 -> Property
prop_currentBit pn = chooseRead ApplicationSpace False pn received === ReadWith (k 1) Current

-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.5
-- # A recovered packet number that is lower than any
-- # packet number from the current key phase uses the previous packet
-- # protection keys; a recovered packet number that is higher than any
-- # packet number from the current key phase requires the use of the next
-- # packet protection keys.
prop_otherBit :: Property
prop_otherBit = forAll (choose (0, 40)) $ \pn ->
  let -- the peer's update at 30, then 25 to 29 in the new phase
      ks = foldr (\p s -> right (opened Current p s)) (right (opened Next 30 (ackSentInPhase received))) [25 .. 29]
      ks' = keysDerived (k 3) (k 5) (keysDerived (k 4) (k 6) ks)
  in chooseRead ApplicationSpace False pn ks'
       === (if pn < 25 then ReadWith (k 1) Previous else ReadWith (k 5) Next)

oldKeysNotAbove :: Property
oldKeysNotAbove =
  let ks = right (opened Next 30 received)
  in conjoin
       -- 31 under the old bit: tried with the next keys, which fail on
       -- a packet sealed with old ones, so it is never opened
       [ chooseRead ApplicationSpace False 31 ks =/= ReadWith (k 1) Previous
       , chooseRead ApplicationSpace False 29 ks === ReadWith (k 1) Previous
       , chooseRead ApplicationSpace False 30 ks === NoReadKey ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.4
-- # An endpoint that successfully removes protection with old
-- # keys when newer keys were used for packets with lower packet numbers
-- # MUST treat this as a connection error of type KEY_UPDATE_ERROR.
olderAbove :: Property
olderAbove =
  let ks = right (opened Previous 25 (right (opened Next 30 received)))
  in conjoin
       [ counterexample "the current phase below a packet opened with previous keys"
           (fmap snd (opened Current 24 ks) === Left OlderKeysAbove)
       , fmap snd (opened Current 26 ks) === Right []
       , fmap snd (opened Current 24 (right (opened Next 30 received))) === Right []
       , counterexample "the highest packet opened with previous keys is kept"
           (fmap snd (opened Current 24 (right (opened Previous 22 ks))) === Left OlderKeysAbove)
       , counterexample "the new phase below the old phase's packets"
           (fmap snd (opened Current 19 (right (opened Next 30 received))) === Left OlderKeysAbove)
       , counterexample "next keys below a packet of the current phase"
           (fmap snd (opened Next 19 received) === Left OlderKeysAbove)
       , fmap (const ()) (opened Next 20 received) === Right ()
       , fmap (const ()) (opened Next 21 received) === Right () ]

-- | The peer sends 0 to n-1 and updates at s; they arrive in any order.
-- Each opens only with the key it was sealed with.
prop_reorderedUpdate :: Property
prop_reorderedUpdate = forAll (choose (1, 30 :: Word64)) $ \n -> forAll (choose (0, n)) $ \s ->
  forAll (shuffle [0 .. n - 1]) $ \order ->
    let sealedWith pn = if pn < s then k 1 else k 3
        go _ [] = property True
        go ks (pn : rest) = case chooseRead ApplicationSpace (pn >= s) pn ks of
          ReadWith key gen
            | key == sealedWith pn -> case opened gen pn ks of
                Left e -> counterexample (show (pn, gen, e)) False
                Right (ks', _) -> go ks' rest
          other -> counterexample ("packet " ++ show pn ++ " not opened: " ++ show other) False
    in go oneRtt order

noNextKeys :: Property
noNextKeys =
  let (a, _) = installRead ApplicationSpace (k 1) noKeys
      (b, _) = installWrite ApplicationSpace (k 2) a
  in conjoin
       [ counterexample "no next read keys" (chooseRead ApplicationSpace True 5 (keysDerived (k 2) (k 4) b) === NoReadKey)
       , counterexample "no next write keys" (chooseRead ApplicationSpace True 5 (keysDerived (k 1) (k 3) b) === NoReadKey)
       , counterexample "no keys at all" (chooseRead ApplicationSpace False 5 noKeys === NoReadKey) ]

peerUpdate :: Property
peerUpdate = case opened Next 30 received of
  Left e -> counterexample (show e) False
  Right (ks, acts) -> conjoin
    [ acts === [DeriveNext (k 3), Discard (k 2), DeriveNext (k 4)]
    , readPhase ks === True
    , writePhase ks === True
    , writeKey ApplicationSpace ks === Just (k 4, True)
    , chooseRead ApplicationSpace True 31 ks === ReadWith (k 3) Current
    , chooseRead ApplicationSpace True 2 ks === ReadWith (k 3) Current
    , chooseRead ApplicationSpace False 29 ks === ReadWith (k 1) Previous
      -- a later update frees the keys before the previous
    , fmap snd (opened Next 40 (keysDerived (k 4) (k 6) (keysDerived (k 3) (k 5) (ackSentInPhase ks))))
        === Right [Discard (k 1), DeriveNext (k 5), Discard (k 4), DeriveNext (k 6)] ]

-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.2
-- # If an endpoint detects a second update before it has
-- # sent any packets with updated keys containing an acknowledgment for
-- # the packet that initiated the key update, it indicates that its peer
-- # has updated keys twice without awaiting confirmation.  An endpoint
-- # MAY treat such consecutive key updates as a connection error of type
-- # KEY_UPDATE_ERROR.
consecutive :: Property
consecutive =
  let ks = keysDerived (k 4) (k 6) (keysDerived (k 3) (k 5) (right (opened Next 30 received)))
  in conjoin
       [ fmap snd (opened Next 31 ks) === Left ConsecutiveUpdate
       , either (const False) (const True) (opened Next 31 (ackSentInPhase ks)) === True
       , fmap snd (opened Current 31 ks) === Right [] ]

ourUpdate :: Property
ourUpdate = case startUpdate received of
  Nothing -> counterexample "did not start" False
  Just (ks, acts) -> conjoin
    [ acts === [Discard (k 2), DeriveNext (k 4)]
    , writeKey ApplicationSpace ks === Just (k 4, True)
    , readPhase ks === False
    , chooseRead ApplicationSpace False 21 ks === ReadWith (k 1) Current
    , chooseRead ApplicationSpace True 21 ks === ReadWith (k 3) Next
      -- the peer's answer is not a second update, acknowledged or not
    , fmap snd (opened Next 40 (keysDerived (k 3) (k 5) (keysDerived (k 4) (k 6) (maybe noKeys fst (startUpdate
        (keysDerived (k 3) (k 5) (keysDerived (k 4) (k 6) (right (opened Next 30 received))))))))) === Right [Discard (k 1), DeriveNext (k 5)]
    , case opened Next 21 ks of
        Left e -> counterexample (show e) False
        Right (ks', acts') -> conjoin
          [ acts' === [DeriveNext (k 3)]
          , readPhase ks' === True
          , writeKey ApplicationSpace ks' === Just (k 4, True) ] ]

cannotStart :: Property
cannotStart =
  let (a, _) = installRead ApplicationSpace (k 1) noKeys
      (b, _) = installWrite ApplicationSpace (k 2) a
  in conjoin
       [ counterexample "no next write keys" (fmap snd (startUpdate (keysDerived (k 1) (k 3) b)) === Nothing)
       , counterexample "one under way"
           (fmap snd (startUpdate (keysDerived (k 4) (k 6) (maybe noKeys fst (startUpdate received)))) === Nothing) ]

previousFreed :: Property
previousFreed =
  let ks = right (opened Next 30 received)
      (ks', acts) = discardPrevious ks
  in conjoin
       [ acts === [Discard (k 1)]
       , chooseRead ApplicationSpace False 29 ks' === NoReadKey
       , snd (discardPrevious ks') === []
       , snd (discardPrevious received) === [] ]

sealedCount :: Property
sealedCount =
  let ks = iterate sealed received !! 5
  in conjoin
       [ sealedInPhase ks === 5
       , sealedInPhase (maybe noKeys fst (startUpdate ks)) === 0
       , sealedInPhase (right (opened Next 30 ks)) === 0 ]

failedCount :: Property
failedCount = conjoin
  [ failedDecryptions (iterate failedDecryption noKeys !! 3) === 3
  , failedDecryptions (right (opened Next 30 (failedDecryption received))) === 1 ]
