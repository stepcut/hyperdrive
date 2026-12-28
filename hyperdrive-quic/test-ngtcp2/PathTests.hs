-- | The paths differential's tests (docs/quic-design.md, step 5, part
-- 5e-ii): the judge, on records made up for it; a scenario for each
-- known difference and for the server's half of each of ngtcp2's own
-- tests of paths, with what each server does written out; random
-- schedules; and stateless resets.
module PathTests (pathTests, surveyPaths) where

import Control.Exception (evaluate)
import Control.Monad (foldM, forM_)
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.List (intercalate, isPrefixOf, nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ord (Down(..))
import qualified Data.Set as Set
import Data.Word (Word64)
import Hyperdrive.QUIC.Frame (Frame(..))
import PathDiff
import PathJudge
import Test.QuickCheck hiding (Result)
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

pathTests :: [TestTree]
pathTests =
  [ testGroup "the judge, on records made up for it"
      [ testProperty name (once (map brief (judge 0 100 records) === breaches)) | (name, records, breaches) <- judged ]
  , testGroup "what each does, written out" (map scenarioTest scenarios)
  , testGroup "what ngtcp2 breaks, in each of its known ways" (testProperty "takes a retired ID's token" (once retiredToken) : map breachTest broken)
  , testProperty "calm schedules: agreed to the end" (withMaxSuccess 2000 (checkCoverage (random calm oftenCalm (=== Nothing))))
  , testProperty "schedules of anything: agreed, or a known difference" (withMaxSuccess 4000 (checkCoverage (random wild oftenWild known)))
  , testProperty "schedules near each known difference: agreed, or a known one" (withMaxSuccess 4000 (checkCoverage (random (steered (map scEvents scenarios)) oftenSteered known)))
  , testGroup "stateless resets" resetTests
  ]
  where
    brief b = (brRule b, brRecord b, brGivenUp b)
    known e = counterexample (show e) $ case e of
      Just (Differs _) -> False
      _ -> True

------------------------------------------------------------------------
-- The judge

-- | Records, and the breaches in them: the rule, the record, and whether
-- the address had been given up. The client's address is a port, the
-- handshake's 0; a wait is 100.
judged :: [(String, [Record], [(Rule, Int, Bool)])]
judged =
  [ ("three times what came, and no more", [came 1 0 1 100 [Ping], went 1 0 300 [Ping], went 1 0 1 [Ping]], [(ThreeTimes, 2, False)])
  , ("all that came counts, whenever", [came 1 0 1 100 [ask 1], came 1 0 2 100 [Ping], went 1 0 600 [Ping]], [])
  , ("no limit once a challenge there is answered", [came 1 0 1 400 [Ping], went 1 0 1200 [ask 9], came 1 0 2 40 [answer 9], went 1 0 5000 [Ping]], [])
  , ("but one answered ten minutes ago", [came 1 0 1 400 [Ping], went 1 0 1200 [ask 9], came 1 0 2 40 [answer 9], at (600 * 1000000000) (went 1 0 5000 [Ping])]
    , [(ThreeTimes, 3, False)])
  , ("nor at the handshake's address", [went 0 0 5000 [Ping]], [])
  , ("a small challenge alone is named", [came 1 0 1 10 [Ping], went 1 0 35 [ask 9]], [(ThreeTimes, 1, False)])
  , ("and counts toward no other's limit", [came 1 0 1 10 [Ping], went 1 0 35 [ask 9], came 1 0 2 40 [Ping], went 1 0 150 [Ping], went 1 0 1 [Ping]], [(ThreeTimes, 1, False), (ThreeTimes, 4, False)])
  , ("but one within the limit does", [came 1 0 1 40 [Ping], went 1 0 35 [ask 9], went 1 0 86 [Ping]], [(ThreeTimes, 2, False)])
  , ("another address's answer lifts no limit", [came 1 0 1 100 [Ping], came 2 0 2 40 [answer 9], went 1 0 301 [Ping]], [(ThreeTimes, 2, False)])

  , ("a challenge in 1200 octets where three times allow it", [came 1 0 1 400 [Ping], went 1 0 1199 [ask 9]], [(Challenges, 1, False)])
  , ("and in fewer where they do not", [came 1 0 1 399 [Ping], went 1 0 1197 [ask 9]], [])
  , ("a challenge's data twice", [came 1 0 1 1200 [Ping], went 1 0 1200 [ask 9], went 1 0 1200 [ask 9]], [(Challenges, 2, False)])
  , ("an answer in 1200 octets where three times allow it", [came 1 0 1 400 [ask 1], went 1 0 1199 [answer 1]], [(Challenges, 1, False)])
  , ("a challenge answered twice", [came 1 0 1 1200 [ask 1], went 1 0 1200 [answer 1], went 1 0 1200 [answer 1]], [(Challenges, 2, False)])
  , ("an answer to no challenge", [came 1 0 1 1200 [ask 1], went 1 0 1200 [answer 2]], [(Challenges, 1, False)])
  , ("an answer to another address than asked", [came 1 0 1 1200 [ask 1], went 0 0 1200 [answer 1]], [(Challenges, 1, False)])
  , ("a small challenge where the client is, once three waits have passed", [came 1 0 1 1200 [Ping], went 1 0 1200 [ask 9], at 300 (went 1 0 100 [ask 8])]
    , [(Challenges, 2, True)])
  , ("not once they are nearly over", [came 1 0 1 1200 [Ping], went 1 0 1200 [ask 9], at 299 (went 1 0 100 [ask 8])], [(Challenges, 2, False)])
  , ("nor where the first was answered", [came 1 0 1 1200 [Ping], went 1 0 1200 [ask 9], came 1 0 2 40 [answer 9], at 300 (went 1 0 100 [ask 8])]
    , [(Challenges, 3, False)])
  , ("nor long after the client came back to a validation begun anew"
    , [ came 1 0 1 1200 [Ping], went 1 0 1200 [ask 9], came 0 0 2 100 [Ping], at 400 (went 1 0 1200 [ask 8]), at 401 (came 1 0 3 1200 [Ping]), at 402 (went 1 0 100 [ask 7]) ]
    , [(Challenges, 5, True)])
  , ("an answer to a validation begun after those waits", [spare, came 1 0 1 1200 [Ping], went 1 0 1200 [ask 9], at 300 (went 1 0 1200 [ask 8]), at 301 (came 1 0 2 40 [answer 8]), at 302 (went 1 0 100 [ask 7])]
    , [(Challenges, 5, False)])
  , ("and to one that they ended", [spare, came 1 0 1 1200 [Ping], went 1 0 1200 [ask 9], at 100 (went 1 0 1200 [ask 8]), at 301 (came 1 0 2 40 [answer 8]), at 302 (went 1 0 100 [ask 7])]
    , [(Challenges, 5, True)])
  , ("few for one after the wait since the client left, though it came back", back [at 300 (came 0 0 3 40 [Ping]), at 300 (went 0 0 40 [ask 8])], [])
  , ("not before that", back [at 299 (came 0 0 3 40 [Ping]), at 299 (went 0 0 40 [ask 8])], [(Challenges, 5, False)])
  , ("an answer then may be to none", back [at 300 (came 0 0 3 1200 [answer 9]), at 301 (came 0 0 4 40 [Ping]), at 301 (went 0 0 40 [ask 8])], [])
  , ("and before it is to that one", back [at 299 (came 0 0 3 1200 [answer 9]), at 301 (came 0 0 4 40 [Ping]), at 301 (went 0 0 40 [ask 8])], [(Challenges, 6, False)])
  , ("to the last challenge but three", old [1, 2, 3], [])
  , ("all sent at once", old [0, 0, 0], [])
  , ("and but two", old [1, 2], [(Challenges, 7, False)])
  , ("those sent at once", old [0, 0], [(Challenges, 7, False)])

  , ("to the address the client left", [spare, came 1 0 1 1200 [Ping], went 1 1 100 [Ping], went 0 0 100 [Ping]], [(Whereto, 3, False)])
  , ("but a packet of probing frames", [spare, came 1 0 1 1200 [Ping], went 0 0 1200 [ask 9]], [])
  , ("a probing packet moves nobody", [spare, came 1 0 1 1200 [ask 1], went 0 0 100 [Ping]], [])
  , ("nor does one numbered below the highest non-probing one", [spare, came 0 0 3 100 [Ping], came 1 0 2 1200 [Ping], went 0 0 100 [Ping]], [])
  , ("a move by a packet that was not the highest of all may be missed", [spare, came 0 0 3 100 [ask 1], came 1 0 2 1200 [Ping], went 0 0 100 [Ping]], [])
  , ("to the last validated in 1200 octets, and in few by the same packet"
    , [ came 0 0 0 1200 [Ping, new 1 0, new 2 0, new 3 0], came 1 1 1 40 [Ping], went 1 1 40 [ask 9], came 1 1 2 1200 [Ping], went 1 1 1200 [ask 8], came 2 2 3 1200 [Ping], went 2 2 1200 [ask 7]
      , came 1 1 4 40 [answer 8, answer 9], at 5 (came 3 3 5 40 [Ping]), at 5 (went 3 3 100 [ask 6]), at 6 (came 3 3 6 40 [Ping, answer 6]), at 7 (came 2 2 7 100 [Ping]), at 310 (went 1 1 100 [Ping]) ], [])
  , ("to the last validated that was sent to, the client gone on from one it had no ID for", passedBy 5, [])
  , ("but not if it had one", passedBy 0, [(Whereto, 8, True)])
  , ("to where it was, the client back at an address done with", again [], [])
  , ("but not if it was sent to since", again [went 1 1 1200 [ask 8]], [(Whereto, 7, False)])
  , ("in few, once given up, though the answer to one sent as that began came", askedAsCame 8, [(Challenges, 8, True)])
  , ("but not if it was one of its own", askedAsCame 7, [(Challenges, 8, False)])
  , ("to one that answered when asked anew, its IDs retired since it was first", anew 604, [])
  , ("but not before the client's was given up", anew 603, [(Whereto, 12, False)])
  , ("to the one the client was at as the last answer came from another", lastAt [Ping, answer 7], [])
  , ("but not if it was not there", lastAt [answer 7], [(Whereto, 13, True)])
  , ("but if only an answer went there", again [came 1 1 4 1200 [ask 1], went 1 1 1200 [answer 1]], [])
  , ("back with the ID of one given up before the client called on from there", calledOn 300, [(OneAddress, 5, True)])
  , ("not of one that was not", calledOn 299, [(OneAddress, 5, False)])
  , ("with none to be had, a third address asked having taken one as all were retired", allRetired [went 1 1 1200 [ask 8]], [])
  , ("but not one never asked", allRetired [went 1 1 1200 [Ping]], [(Whereto, 9, False)])
  , ("to the last left of those not given up", leftLast 3, [])
  , ("but not while a later one is not", leftLast 4, [(Whereto, 12, True)])
  , ("to the last left of those not done with", leftDone [], [])
  , ("but not while a later one is not", leftDone [at 4 (went 1 1 40 [ask 4])], [(Whereto, 11, True)])
  , ("nor with one, the address left before having it", twoLeft [], [])
  , ("but with another", twoLeft [new 4 2], [(Whereto, 5, False)])
  , ("with no ID to be had, to the address left", [went 0 0 100 [Ping], came 1 1 1 1200 [Ping], went 0 0 100 [Ping]], [])
  , ("nor with one that the packet retires", [went 0 0 100 [Ping], came 1 1 1 1200 [Ping, new 1 0], went 0 0 100 [RetireConnectionId 1]], [])
  , ("back once three waits have passed", [spare, came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], at 300 (went 0 0 100 [Ping])], [])
  , ("not before", [spare, came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], at 299 (went 0 0 100 [Ping])], [(Whereto, 3, False)])
  , ("nor to a third address then", [spare, came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], at 300 (came 2 0 0 1200 [ask 2]), at 301 (went 2 0 100 [Ping])], [(Whereto, 4, True)])

  , ("an ID at two addresses, the client's having changed", [went 0 0 100 [Ping], came 1 1 1 1200 [Ping], went 1 0 1200 [ask 9]], [(OneAddress, 2, False)])
  , ("one of the address the client left, at its new one, though that was asked in vain", unsaidTo 301, [(OneAddress, 4, False)])
  , ("or not yet", unsaidTo 300, [(OneAddress, 4, False)])
  , ("the client's having stayed", [went 0 0 100 [Ping], came 1 0 1 1200 [Ping], went 1 0 1200 [ask 9]], [])

  , ("an ID under Retire Prior To", [came 0 0 1 100 [new 1 1], went 0 0 100 [Ping], went 0 1 100 [Ping]], [(Retired, 1, False)])
  , ("one not retired for want of octets, the address given up", unretired 300, [])
  , ("and not for that, validated as it is", unretired 200, [(Retired, 6, False)])
  , ("an ID after its retirement was sent", [spare, went 0 1 100 [RetireConnectionId 0], went 0 0 100 [Ping]], [(Retired, 2, False)])
  , ("an ID never given, used", [Went 0 0 Nothing 0 100 [Ping]], [(Retired, 0, False)])
  , ("an ID never given, retired", [went 0 0 100 [RetireConnectionId 1]], [(Retired, 0, False)])
  , ("an ID retired in a packet to it", [went 0 0 100 [RetireConnectionId 0]], [(Retired, 0, False)])
  , ("an ID retired again, the first packet lost", [spare, Went 0 0 (Just 1) 7 100 [RetireConnectionId 0], went 0 1 100 [RetireConnectionId 0]], [])
  , ("and acknowledged", [spare, Went 0 0 (Just 1) 7 100 [RetireConnectionId 0], came 0 0 2 100 [Ack 8 0 [(6, 8)] Nothing], went 0 1 100 [RetireConnectionId 0]]
    , [(Retired, 3, False)])

  , ("a challenge not answered at once", [spare, came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], came 1 0 2 1200 [ask 1], at 1 (went 1 1 100 [Ping])], [(Challenges, 4, False)])
  , ("and answered", [spare, came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], came 1 0 2 1200 [ask 1], went 1 1 1200 [answer 1], at 1 (went 1 1 100 [Ping])], [])
  , ("another's answered instead", [spare, came 1 0 1 1200 [Ping, ask 2], went 1 1 1200 [ask 9], came 1 0 2 1200 [ask 1], went 1 1 1200 [answer 2], at 1 (went 1 1 100 [Ping])]
    , [(Challenges, 5, False)])
  , ("one from where the client is not, the only ID being that address's", mute [], [])
  , ("or not the only one", mute [new 3 2], [(Challenges, 5, False)])
  , ("the address with the other having no octets to say it", unsaid 40, [])
  , ("and having them", unsaid 1200, [(Challenges, 8, False)])
  , ("owed by nobody who gave the address up", [spare, came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], at 300 (came 1 0 2 1200 [ask 1]), at 301 (went 1 1 100 [Ping])], [])
  , ("nor with no ID there", [went 0 0 100 [Ping], came 1 0 1 1200 [ask 1], at 1 (went 0 0 100 [Ping])], [])

  , ("nor by one that nothing went to since the client came, its ID perhaps done with"
    , [came 0 0 0 1200 [new 1 0, new 2 0], came 1 0 1 1200 [ask 1], went 1 2 1200 [answer 1], came 0 0 2 100 [new 2 2], came 1 0 3 1200 [Ping], came 1 0 4 1200 [ask 3], at 1 (came 1 0 5 40 [Ping])], [])

  , ("a move, and no challenge within a wait", [spare, came 1 0 1 1200 [Ping], at 100 (went 1 1 100 [Ping]), at 101 (went 1 1 100 [Ping])], [(Whereto, 3, False)])
  , ("and one as it ends", [spare, came 1 0 1 1200 [Ping], at 100 (went 1 1 1200 [ask 9]), at 101 (went 1 1 100 [Ping])], [])
  , ("one to another address", [spare, came 1 0 1 1200 [Ping], at 100 (went 0 0 1200 [ask 9]), at 101 (went 1 1 100 [Ping])], [(Whereto, 3, False)])
  , ("the client gone back by then", [spare, came 1 0 1 1200 [Ping], at 1 (came 0 0 2 100 [Ping]), at 101 (went 0 0 100 [Ping])], [])
  , ("one under way already", [spare, came 1 0 1 1200 [ask 1], went 1 1 1200 [answer 1, ask 9], came 1 0 2 1200 [Ping], at 101 (went 1 1 100 [Ping])], [])
  , ("no octets for one", [spare, came 1 0 1 39 [Ping], at 101 (went 1 1 100 [Ping])], [])
  , ("no ID but one that answered a probe there"
    , [came 0 0 0 1200 [new 1 0, new 2 0], came 1 0 1 1200 [ask 1], went 1 2 1200 [answer 1], came 0 0 2 100 [new 2 2], came 1 0 3 1200 [Ping], at 101 (came 1 0 4 40 [Ping])], [])
  , ("nor but that and one of another only probed", between 3, [])
  , ("but one the address left has", between 0, [(Challenges, 6, False), (Whereto, 7, False)])
  , ("nor but that and one of the address validated before those, which is told nothing"
    , [ came 0 0 0 1200 [Ping, new 1 0], came 3 2 1 1200 [ask 1], went 3 1 1200 [answer 1], went 0 0 1200 [Ping], came 1 0 2 60 [Ping], went 1 0 35 [ask 9], came 3 0 3 1200 [Ping, ask 2], at 1 (came 3 0 4 40 [Ping]) ], [])
  , ("no ID for one", [went 0 0 100 [Ping], came 1 1 1 1200 [Ping], at 101 (went 0 0 100 [Ping])], [])

  , ("the address left not challenged", [spare, came 0 0 1 100 [Ping], went 0 0 100 [Ping], came 1 0 2 1200 [Ping], went 1 1 1200 [ask 9], came 1 0 3 40 [answer 9], at 101 (went 1 1 100 [Ping])]
    , [(Whereto, 6, False)])
  , ("and challenged, before the new one answers", [spare, came 0 0 1 100 [Ping], went 0 0 100 [Ping], came 1 0 2 1200 [Ping], went 1 1 1200 [ask 9], went 0 0 1200 [ask 8], came 1 0 3 40 [answer 9], at 101 (went 1 1 100 [Ping])], [])
  , ("or within a wait after", [spare, came 0 0 1 100 [Ping], went 0 0 100 [Ping], came 1 0 2 1200 [Ping], went 1 1 1200 [ask 9], came 1 0 3 40 [answer 9], at 100 (went 0 0 1200 [ask 8]), at 101 (went 1 1 100 [Ping])], [])

  , ("nor to one left without an ID for three waits", leftWithout 1 300, [])
  , ("but not so long", leftWithout 1 299, [(Whereto, 6, False)])
  , ("or with the one it had", leftWithout 0 300, [(Whereto, 6, False)])
  , ("nor to one forgotten, whose octets an answer took", answerTook 411, [])
  , ("but if it left some", answerTook 412, [(Whereto, 10, False)])
  , ("nor where one begun anew goes on as the client leaves", begunAnew 699 Nothing [ask 6] [], [])
  , ("but if it is over", begunAnew 700 Nothing [ask 6] [], [(Whereto, 13, False)])
  , ("nor if that was its last packet there", begunAnew 699 (Just 610) [ask 6] [], [])
  , ("but for the same time", begunAnew 700 (Just 610) [ask 6] [], [(Whereto, 13, False)])
  , ("or was answered", begunAnew 699 Nothing [ask 6] [answer 6], [(Whereto, 13, False)])
  , ("or nothing was asked", begunAnew 699 Nothing [Ping] [], [(Whereto, 13, False)])
  , ("one that nothing went to, there being no ID", [came 1 1 1 1200 [Ping], came 2 0 2 1200 [Ping, new 1 0, new 2 0, new 3 0], went 2 1 1200 [ask 9], went 0 0 1200 [ask 8], came 2 0 3 40 [answer 9], at 101 (went 2 1 100 [Ping])], [])
  , ("an ID not retired", [came 0 0 1 100 [new 1 1], at 1 (went 0 1 100 [Ping]), at 2 (went 0 1 100 [Ping])], [(Retired, 2, False)])
  , ("nor beside an answer that leaves room for two challenges and no more", besideAnswer 1299, [])
  , ("or that leaves more", besideAnswer 1300, [(Retired, 5, False)])
  , ("and retired beside the packet", [came 0 0 1 100 [new 1 1], at 1 (went 0 1 100 [Ping]), at 1 (went 0 1 100 [RetireConnectionId 0]), at 2 (went 0 1 100 [Ping])], [])
  , ("only probing packets sent", [came 0 0 1 100 [new 1 1], at 1 (went 0 1 1200 [ask 9]), at 2 (went 0 1 1200 [ask 8])], [])
  , ("none but what came before the server may have forgotten the address"
    , [went 0 0 100 [Ping], came 1 0 1 1200 [ask 1], came 1 0 2 100 [Ping, new 1 1], at 1 (went 1 1 100 [Ping]), at 2 (went 1 1 100 [Ping])], [])
  , ("no octets to retire it with", [came 1 0 1 100 [Ping, new 1 1], at 1 (went 1 1 100 [Ping]), at 2 (went 1 1 100 [Ping])], [])

  , ("three waits after the client left it, wherever it is now", [spare, went 0 0 100 [Ping], came 1 0 1 1200 [Ping], at 10 (came 0 0 2 100 [Ping]), at 290 (came 1 0 3 1200 [Ping]), at 310 (went 0 0 100 [Ping])], [])
  , ("not before those", [spare, went 0 0 100 [Ping], came 1 0 1 1200 [Ping], at 10 (came 0 0 2 100 [Ping]), at 290 (came 1 0 3 1200 [Ping]), at 309 (went 0 0 100 [Ping])], [(Whereto, 5, False)])
  , ("to the handshake's, the one validated since having been asked again in vain", askedAgain ++ [at 500 (went 0 0 100 [Ping])], [])
  , ("not while it may answer", askedAgain ++ [at 499 (went 0 0 100 [Ping])], [(Whereto, 9, True)])
  , ("nor to one only probed from, its ID perhaps done with and no octets to say it", onlyProbed 40, [])
  , ("but not with octets", onlyProbed 600, [(Whereto, 7, False)])
  , ("a small challenge to another, the client's given up and calling on", callsOn 300, [(Challenges, 7, True)])
  , ("and not given up", callsOn 298, [(Challenges, 7, False)])
  , ("or if asked in vain since the client came there, whatever was asked before", askedBefore 601, [])
  , ("and not sooner", askedBefore 600, [(Whereto, 11, False)])
  , ("or if answers took the octets and it was never asked", starved 400 [] 300, [])
  , ("and not sooner", starved 400 [] 299, [(Whereto, 4, False)])
  , ("nor if they left some", starved 412 [] 300, [(Whereto, 4, False), (Whereto, 4, False)])
  , ("nor if it was asked then", starved 400 [at 50 (came 1 1 2 400 [Ping]), at 50 (went 1 1 1200 [ask 9])] 300, [(Whereto, 6, False)])
  , ("but it may have been asked before it was forgotten", [spare, went 0 0 100 [Ping], came 1 1 1 400 [Ping], went 1 1 1200 [ask 9], at 10 (came 1 1 2 1200 [answer 9]), at 10 (went 1 1 9600 [Ping]), at 20 (came 0 0 3 100 [Ping]), at 30 (came 1 1 4 400 [Ping, ask 1]), at 30 (went 1 1 1200 [answer 1]), at 330 (went 0 0 100 [Ping])]
    , [])
  , ("nor if it has no limit", [spare, went 0 0 9600 [Ping], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], at 10 (came 1 1 2 1200 [answer 9]), at 11 (went 1 1 100 [Ping]), at 20 (came 0 0 3 100 [Ping, ask 1]), at 20 (went 0 0 1200 [answer 1]), at 320 (went 1 1 100 [Ping])]
    , [(Whereto, 8, False)])
  , ("a small challenge to one the server was at until the client went on from an address with no ID", heldAt [] 330, [(Challenges, 11, True), (OneAddress, 11, True)])
  , ("and not sooner", heldAt [] 329, [(Challenges, 11, False), (OneAddress, 11, True)])
  , ("and sooner if it had gone to that", heldAt [at 10 (went 2 2 100 [Ping, RetireConnectionId 0, RetireConnectionId 1])] 330, [(OneAddress, 8, False), (Challenges, 12, True), (OneAddress, 12, True)])
  , ("though the client had been at two such", heldAt [at 15 (came 4 4 5 1200 [Ping])] 330, [(Challenges, 12, True), (OneAddress, 12, True)])
  , ("nor if it was asked since the client left it", answeredBehind [at 3 (went 1 1 1200 [ask 6]), at 4 (came 1 1 4 1200 [answer 6])] 301, [(Challenges, 9, False)])
  , ("a small challenge to one left, whose answer came after, to what was sent before", answeredBehind [] 301, [(Challenges, 7, True)])
  , ("and not sooner", answeredBehind [] 300, [(Challenges, 7, False)])
  , ("nor if the client is back", answeredBehind [at 3 (came 1 1 4 1200 [Ping]), at 3 (went 1 1 100 [Ping])] 301, [(Challenges, 9, False)])
  , ("nor if it had been back", answeredBehind [at 3 (came 1 1 4 1200 [Ping]), at 3 (went 1 1 100 [Ping]), at 200 (came 2 2 5 1200 [Ping]), at 200 (went 2 2 100 [Ping])] 301, [(Challenges, 11, False)])
  , ("back first, then its answer to what was sent before", backAnswers 301, [(Challenges, 9, False)])
  , ("nor if the server had not gone on", stayedBehind [] 301, [(Challenges, 5, False), (Whereto, 5, False)])
  , ("a small challenge to one the server was at, held for want of an ID till it answered", stayedBehind [at 30 (came 2 2 4 1200 [Ping, new 3 0]), at 30 (went 2 3 1200 [ask 7]), at 30 (went 1 1 1200 [ask 6])] 330, [(Challenges, 8, True)])
  , ("and not sooner", stayedBehind [at 30 (came 2 2 4 1200 [Ping, new 3 0]), at 30 (went 2 3 1200 [ask 7]), at 30 (went 1 1 1200 [ask 6])] 329, [(Challenges, 8, False)])
  , ("the same, its ID retired then and nothing asked", stayedBehind [at 30 (came 2 2 4 1200 [Ping, new 3 0]), at 30 (went 2 3 1200 [ask 7, RetireConnectionId 1])] 330, [(Challenges, 7, True), (Retired, 7, True)])
  , ("and not sooner", stayedBehind [at 30 (came 2 2 4 1200 [Ping, new 3 0]), at 30 (went 2 3 1200 [ask 7, RetireConnectionId 1])] 329, [(Challenges, 7, False), (Retired, 7, False)])
  , ("nor counted from what went elsewhere", stayedBehind [at 25 (went 0 0 100 [Ping, RetireConnectionId 1])] 325, [(Challenges, 6, False), (Retired, 6, False)])
  , ("nor when the client came back to it", stayedBehind [at 30 (came 1 1 4 1200 [Ping]), at 30 (went 1 1 100 [Ping]), at 40 (went 1 1 1200 [ask 6])] 330, [(Challenges, 8, False)])
  , ("nor from the second to go to the client", answeredBehind [at 4 (went 1 1 1200 [ask 6]), at 5 (came 1 1 4 1200 [answer 6]), at 30 (went 2 2 100 [Ping, RetireConnectionId 1])] 330, [(Challenges, 10, False), (Retired, 10, True)])
  , ("to the first to answer, two that did since having been passed over", passedOver, [])
  , ("to the last that the client left, the validation begun as it last called on given up", calledBefore 1006, [])
  , ("and not sooner", calledBefore 1005, [(Whereto, 12, False)])
  , ("to one validated, the others having answered as the client was elsewhere", othersDone [] 510, [])
  , ("to one left that answered in few octets, then in 1200", fewThenFull, [])
  , ("and not sooner", othersDone [] 509, [(Whereto, 11, True)])
  , ("nor if another was asked again", othersDone [at 250 (went 2 2 1200 [ask 5])] 510, [(Whereto, 12, True)])
  , ("the ID of one given up, where the client is, that being joined to the one gone back to", takenOn 300 0 [Ping], [(OneAddress, 8, True)])
  , ("and not sooner", takenOn 299 0 [Ping], [(OneAddress, 8, False)])
  , ("nor if it is not joined", takenOn 300 2 [Ping], [(OneAddress, 8, False)])
  , ("nor if it only probed", takenOn 300 0 [ask 1], [(OneAddress, 8, False)])
  , ("to where it went back at the last answer, both in few octets", fourth [(1, 9, 292), (2, 8, 301)] 35 [] 302, [])
  , ("to where it went back at the last answer in 1200 octets, one in fewer after", fourth [(1, 9, 292), (2, 8, 301)] 1200 [at 303 (came 4 4 7 1200 [Ping, new 4 0]), at 303 (went 4 4 1200 [ask 5]), at 304 (came 0 1 8 100 [answer 7])] 604, [])
  , ("or to the last to answer in 1200, though left before another", fourth [(2, 8, 292), (1, 9, 301)] 1200 [at 302 (came 0 1 7 100 [answer 7])] 303, [])
  , ("an answer counts for nothing once a validation begun on a return was given up", againAt 200 505, [])
  , ("but before that", againAt 200 499, [(Challenges, 10, False)])
  , ("nor once one begun with that packet was, one having waited", stayedLong 931, [])
  , ("but before that packet's was, it does", stayedLong 910, [(Challenges, 6, False)])
  , ("nor once one begun as it called on after three waits was", stayedOn 823, [])
  , ("but before that, too", stayedOn 819, [(Challenges, 7, False)])
  , ("or if it was asked after that", againAt 0 505, [(Challenges, 6, False)])
  , ("to where it went back, though another answers after", backBy 301, [])
  , ("nor one that answers when the client has moved on from where the server went back", wentOn [], [])
  , ("or was last heard from there after it did", wentOn [at 313 (came 3 1 7 120 [Ping])], [])
  , ("to the one that answered before the last, that being forgotten and it not", forgets, [])
  , ("but not to one that answered before that", [ came 2 3 1 100 [Ping, new 1 0], went 2 1 35 [ask 9], came 2 2 2 1200 [answer 9], came 2 0 3 200 [answer 7], at 10 (came 3 0 4 62 [Ping, new 2 0]), at 110 (went 3 1 35 [ask 8])
      , at 110 (came 3 3 5 65 [answer 8]), at 110 (came 0 2 6 1200 [Ping]), at 300 (went 2 1 30 [RetireConnectionId 0]) ], [(Whereto, 8, False)])
  , ("but not if that answers before", backBy 299, [(Whereto, 10, True)])
  , ("one that had the last ID till its validation was given up, though nothing said so", hadIt 190, [])
  , ("but not if it wanted it only after", hadIt 304, [(Whereto, 9, False), (Whereto, 9, False)])
  , ("not back to the last but one that answered"
    , [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0], came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], came 1 0 2 40 [answer 9]
      , at 1 (came 2 0 3 1200 [Ping]), at 1 (went 2 2 1200 [ask 8]), at 1 (came 2 0 4 40 [answer 8]), at 2 (came 3 0 5 1200 [Ping]), at 2 (went 3 3 1200 [ask 7])
      , at 302 (went 1 1 100 [Ping]) ], [(Whereto, 9, True)])
  , ("with no ID for the client's address, not to a third"
    , [went 0 0 100 [Ping], came 2 0 1 1200 [ask 1], came 1 1 2 1200 [Ping], went 2 0 100 [Ping]], [(Whereto, 3, False)])
  , ("nor if its own answered a probe"
    , [ came 0 0 0 1200 [new 1 0, new 2 0], went 0 0 100 [Ping], came 2 0 1 60 [ask 1], went 2 1 50 [answer 1], came 3 0 2 60 [ask 2], went 3 2 50 [answer 2]
      , came 2 0 3 1200 [Ping], went 3 2 50 [Ping] ], [(Whereto, 7, False)])
  , ("but its ID may be with an address the client left since, that shared one of ours", shares 1 [], [])
  , ("not if that shared none", shares 0 [], [(Whereto, 8, False)])
  , ("nor if it was asked, not only answered", shares 1 [ask 8], [(Whereto, 8, False)])
  , ("not away from one left and come back to, never asked"
    , [ spare, came 0 0 1 100 [Ping], went 0 0 100 [Ping], came 1 0 2 1200 [Ping], went 1 1 1200 [ask 9], at 10 (came 0 0 3 100 [Ping]), at 300 (went 1 1 100 [Ping]) ], [(Whereto, 6, False)])
  , ("nor three waits after the client came, but fewer after the challenge"
    , [spare, came 1 0 1 1200 [Ping], at 90 (went 1 1 1200 [ask 9]), at 300 (went 0 0 100 [Ping])], [(Whereto, 3, False)])
  , ("a challenge not answered, with an ID unused"
    , [spare, came 1 0 1 1200 [ask 1], at 1 (went 0 0 100 [Ping]), at 50 (went 0 0 100 [Ping])], [(Challenges, 2, False)])
  , ("to one that answered in fewer, if the last", probed 1200 300 ++ [at 300 (went 2 2 100 [Ping])], [])
  , ("or if the last the client left", [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0], came 2 0 1 100 [Ping], went 2 2 300 [ask 8], at 1 (came 1 0 2 100 [Ping]), at 1 (went 1 1 300 [ask 9])
      , at 2 (came 3 0 3 100 [Ping]), at 2 (came 1 0 4 40 [answer 9]), at 2 (came 2 0 5 40 [answer 8]), at 3 (came 0 0 6 100 [Ping]), at 3 (went 0 0 1200 [ask 6]), at 303 (went 1 1 100 [Ping]) ], [])
  , ("and if the last has no ID now", probed 300 1200 ++ [went 3 3 100 [RetireConnectionId 2], at 300 (went 1 1 100 [Ping])], [])
  , ("or only the one given up"
    , [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0], came 1 0 1 100 [ask 1], went 1 1 300 [ask 9], came 1 0 2 40 [answer 9], came 2 0 3 100 [ask 2], went 2 3 300 [ask 8]
      , came 2 0 4 40 [answer 8], came 3 0 5 1200 [Ping], went 3 3 1200 [ask 7], at 300 (went 1 1 100 [Ping]) ], [])
  , ("or to any, the client being back at the last validated", probed 300 300 ++ [came 0 0 6 100 [Ping], went 0 0 1200 [ask 6], at 300 (went 1 1 100 [Ping])], [])
  , ("the handshake's among those", [spare, came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], at 100 (went 1 1 1200 [ask 8]), at 300 (came 1 0 2 40 [answer 8]), at 300 (went 0 0 1200 [ask 7]), at 700 (went 0 0 100 [Ping])], [])
  , ("not if the last but one", probed 300 1200 ++ [at 300 (went 1 1 100 [Ping])], [(Whereto, 9, True)])

  -- those below tell the judge from a changed one, and were searched for
  , ("to the handshake's, the client back at the one that answered, the third asked in vain"
    , [ came 0 0 0 1200 [new 1 0, new 2 0], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], came 1 1 2 40 [answer 9], came 2 2 3 1200 [Ping], came 1 1 4 1200 [Ping]
      , at 300 (went 0 0 1200 [ask 8]), at 300 (went 0 0 1200 [Ping]) ], [])
  , ("to the handshake's, an answer for the client's having come from there"
    , [came 0 0 0 1200 [new 1 0], came 2 2 1 1200 [Ping], came 1 1 2 1200 [Ping], went 1 1 1200 [ask 9], came 0 2 3 1200 [answer 9], went 0 2 1200 [Ping]], [])
  , ("a challenge from where the client was, with the only ID"
    , [came 0 0 0 100 [Ping], went 0 0 1200 [Ping], came 0 0 1 1200 [ask 1], at 1 (came 1 1 2 1200 [Ping])], [(Challenges, 3, False)])
  , ("an ID of an address the client left three waits ago"
    , [ came 2 2 1 1200 [Ping], at 1 (came 3 3 2 1200 [ask 1]), at 1 (went 0 0 1200 [Ping]), at 1 (came 0 0 3 1200 [Ping]), at 300 (went 2 2 1200 [ask 9]), at 300 (went 3 0 1200 [answer 1]) ]
    , [(OneAddress, 5, False)])
  , ("no move owed a challenge, the one ID left being the address before's"
    , [came 0 0 0 1200 [Ping, new 3 0], came 2 2 1 1200 [Ping], went 2 2 1200 [ask 101], came 1 1 2 1200 [Ping], at 300 (came 0 0 3 1200 [ask 1])], [])
  , ("but the client's own address comes first"
    , [came 0 0 0 1200 [new 3 0], went 0 0 1200 [ask 101], came 2 2 1 1200 [Ping, new 1 3], at 300 (came 1 1 2 1200 [ask 1])], [(Whereto, 3, False)])
  , ("no move owed one, the ID being for the address to go back to, whose own was retired"
    , [came 0 0 0 1200 [new 2 0], went 0 0 1200 [ask 101], came 1 3 1 1200 [Ping], came 2 2 2 1200 [Ping, new 3 2], at 300 (came 0 3 3 1200 [ask 1])], [])
  , ("back to the last the client left, though it first left it before another"
    , [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0], came 2 2 1 40 [Ping], went 2 1 40 [ask 9], at 1 (came 1 1 2 40 [Ping]), at 1 (went 1 2 40 [ask 8]), at 2 (came 2 2 3 40 [Ping]), at 3 (came 0 0 4 1200 [Ping])
      , at 4 (came 3 3 5 1200 [Ping]), at 4 (went 3 3 1200 [ask 7]), at 5 (came 2 2 6 40 [answer 9]), at 5 (came 1 1 7 40 [answer 8]), at 305 (went 2 1 1200 [Ping]) ], [])
  , ("not back, a small answer giving three waits more, though one in 1200 octets came before the address was given up"
    , [ came 0 0 0 1200 [new 1 0], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], came 1 1 2 1200 [answer 9], at 10 (went 1 1 1200 [ask 8]), at 310 (came 1 1 3 40 [Ping]), at 310 (went 1 1 35 [ask 7])
      , at 400 (came 1 1 4 40 [Ping, answer 7]), at 650 (went 0 0 1200 [Ping]) ], [(Whereto, 8, False)])
  , ("not settled by an answer three waits after the first challenge since the client came", answeredAnew 650 [], [(Challenges, 10, True)])
  , ("one that answered in the packet the client left it with, its ID retired, three waits after", leaves 300, [(Challenges, 8, True), (OneAddress, 8, True)])
  , ("and not sooner", leaves 299, [(Challenges, 8, False), (OneAddress, 8, False)])
  , ("nor if it calls on us with it", answeredAnew 650 [Ping], [])
  , ("but if the challenge it answers was sent after those", answeredAnew 800 [], [(Challenges, 10, False)])
  , ("nor by an answer in time"
    , [came 0 0 0 1200 [new 1 0], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], at 299 (came 1 1 2 1200 [Ping, answer 9]), at 300 (went 0 0 1200 [Ping])], [(Whereto, 4, False)])
  , ("a move with an ID to be had, the address left owing itself none"
    , [came 0 0 0 1200 [new 3 0], went 0 0 1200 [Ping], came 2 1 1 1200 [Ping, new 2 3], at 299 (came 2 2 2 1200 [Ping])], [(Whereto, 3, False)])
  , ("to one that answered a challenge sent when its first was given up"
    , [ came 0 0 0 1200 [new 2 0], came 3 3 1 1200 [Ping], came 0 0 2 1200 [Ping], at 300 (came 0 0 3 1200 [Ping]), at 300 (went 0 0 1200 [ask 9]), at 300 (came 0 3 4 1200 [answer 9])
      , at 300 (came 0 0 5 1200 [Ping]), at 300 (went 3 2 1200 [Ping]) ], [(Whereto, 7, False)])
  , ("to one probed from, though the client's own answered"
    , [came 0 0 0 1200 [new 1 0], came 2 2 1 1200 [ask 1], came 1 1 2 1200 [Ping], went 1 1 1200 [ask 9], went 1 1 1200 [Ping], came 1 1 3 1200 [answer 9], went 2 0 1200 [answer 1, Ping]]
    , [(Whereto, 6, False)])
  , ("too much for a third, the client's asked in vain", [came 1 1 1 1200 [Ping], at 1 (went 1 1 1200 [ask 9]), at 300 (went 3 3 1200 [Ping])], [(ThreeTimes, 2, False), (Whereto, 2, False)])
  , ("too much, the client's never asked", [came 1 1 1 1200 [Ping], at 300 (went 3 0 1200 [Ping])], [(ThreeTimes, 1, False), (Whereto, 1, False), (Whereto, 1, False)])
  , ("to one only probed from", [came 2 2 1 1200 [ask 1], went 2 0 1200 [answer 1, Ping]], [])
  , ("an address asked, not only probed"
    , [came 0 0 0 1200 [new 2 0], came 3 3 1 1200 [ask 1], came 2 2 2 1200 [ask 2], went 2 2 1200 [ask 9], came 2 2 3 1200 [Ping], went 3 3 1200 [Ping]], [(Whereto, 5, False)])
  , ("not retired for want of octets, the answer there too late"
    , [ came 0 0 0 1200 [new 1 0, new 2 0], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], at 300 (came 1 1 2 40 [Ping]), at 350 (came 1 1 3 40 [answer 9])
      , at 360 (came 1 1 4 40 [Ping, new 3 1]), at 361 (went 1 1 40 [Ping]), at 362 (went 1 1 40 [Ping]) ], [])
  , ("a small challenge where none ever came from, another asked in vain", [spare, came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], at 300 (went 2 0 50 [ask 8])], [(ThreeTimes, 3, False)])
  , ("a challenge not answered where a validation given up was begun again", begunAgain, [(Challenges, 7, False)])
  , ("nor where none was ever given up", askedOnce, [(Challenges, 7, False)])
  , ("a small challenge to the client's, answers having taken its octets and it never asked", lastAsked 1 300, [(ThreeTimes, 3, True)])
  , ("and not sooner", lastAsked 1 299, [(ThreeTimes, 3, False)])
  , ("nor to another", lastAsked 2 300, [(ThreeTimes, 3, False), (OneAddress, 3, False)])
  , ("an ID at three addresses, one asked in vain", [spare, came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], at 300 (went 2 1 1200 [ask 8]), at 300 (went 3 1 1200 [ask 7])]
    , [(ThreeTimes, 3, False), (OneAddress, 3, False), (ThreeTimes, 4, False), (OneAddress, 4, False)])
  , ("a small challenge where 1200 are allowed, another asked in vain"
    , [spare, came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], came 2 0 2 1200 [ask 1], at 300 (went 2 0 100 [ask 8])], [(Challenges, 4, False), (Challenges, 4, False)])

  -- and those below are traces of the surveys, or random ones, made as short as
  -- still tell the judge from one changed so
  , ("not to one that answered in 1200 octets, the last to do so having answered in few since"
    , [ went 1 1 1200 [ask 9], went 2 2 1200 [ask 8], went 2 0 35 [ask 7], came 1 1 5 40 [answer 9], came 2 2 6 40 [answer 8], came 4 4 7 1200 [Ping]
      , at 1 (came 0 1 8 100 [answer 7]), at 1 (went 1 1 100 [Ping]) ], [(ThreeTimes, 0, False), (ThreeTimes, 1, False), (ThreeTimes, 2, False), (Whereto, 7, False)])
  , ("to one that did before the last, that one's octets having perhaps been forgotten"
    , [ went 3 1 1200 [ask 9], went 0 0 1200 [ask 10], went 0 0 1200 [ask 8], came 0 0 2 1200 [answer 9, answer 8], came 0 6 5 100 [Ping, answer 10], came 2 5 6 400 [Ping]
      , went 3 7 100 [Ping] ], [(ThreeTimes, 0, False)])
  , ("an answer to a challenge of a validation given up, another begun since"
    , [ at 146 (went 0 0 1200 [ask 2]), at 761 (went 0 0 1200 [ask 23]), at 961 (came 0 1 30 1200 [Ping]), at 964 (came 1 3 32 1200 [answer 23]), at 964 (went 0 3 100 [ask 26]) ], [(Challenges, 4, True)])
  , ("found for: an ID goes with an address asked in vain since the client left it"
    , [ came 0 0 0 1200 [Ping], came 1 1 1 1200 [Ping], came 0 0 2 1200 [Ping], at 300 (went 0 1 1200 [ask 101]), at 300 (went 1 1 1200 [Ping]) ], [(OneAddress, 4, True)])
  , ("found for: nor is one that may have been forgotten"
    , [ at 723 (went 1 0 1200 [ask 2]), at 831 (came 1 1 20 1200 [answer 2]), at 831 (came 1 2 21 1200 [Ping]), at 831 (went 1 0 100 [ask 8]), at 1046 (came 1 0 39 1200 [answer 8]), at 1157 (went 2 0 1200 [Ping]) ]
    , [(ThreeTimes, 0, False), (Challenges, 3, False), (ThreeTimes, 5, False), (Whereto, 5, False), (OneAddress, 5, False)])
  , ("found for: and one with few octets"
    , [ came 0 0 0 1200 [Ping, new 1 0, new 2 0], came 2 1 1 1200 [Ping], came 1 1 2 1200 [Ping], went 2 2 1200 [Ping], came 3 3 3 1200 [Ping], at 300 (came 2 2 4 40 [Ping]), at 300 (went 0 0 1200 [RetireConnectionId 1]) ], [])
  , ("found for: nor at one that answered"
    , [ at 97 (came 0 0 1 1200 [new 1 0]), at 205 (went 2 1 1200 [ask 3]), at 205 (came 2 3 6 100 [Ping]), at 208 (came 2 3 8 1200 [answer 3]), at 505 (came 0 0 19 1200 [Ping]), at 508 (went 2 1 1200 [RetireConnectionId 0]), at 866 (went 0 1 1200 [Ping]) ]
    , [(ThreeTimes, 1, False), (OneAddress, 6, False)])
  , ("found for: and the first after one was given up, the client gone since"
    , [ at 97 (went 0 0 1200 [Ping]), at 97 (came 0 1 3 1200 [Ping]), at 97 (came 1 0 4 1200 [new 3 0]), at 97 (went 1 0 1200 [ask 2]), at 108 (came 1 3 18 1200 [new 4 1]), at 397 (came 1 3 21 1200 [Ping]), at 397 (went 1 1 1200 [ask 6]), at 411 (went 1 1 1200 [Ping]), at 411 (came 1 3 26 1200 [answer 6]), at 763 (came 0 2 38 1200 [Ping]) ]
    , [(OneAddress, 3, False), (Retired, 9, False), (Whereto, 9, False)])
  , ("found for: so is the last that answered in 1200 octets"
    , [ at 97 (came 0 0 1 1200 [new 2 0, Ping]), at 302 (went 0 0 1200 [ask 2]), at 303 (came 3 3 12 1200 [answer 2]), at 303 (went 2 2 1200 [ask 5])
      , at 304 (came 3 1 27 1200 [Ping, answer 5]), at 453 (went 1 2 100 [ask 16]), at 553 (came 1 3 37 1200 [answer 16])
      , at 603 (went 2 2 1200 [RetireConnectionId 1]) ], [(ThreeTimes, 3, False), (ThreeTimes, 5, False), (OneAddress, 5, False), (Retired, 7, False)])
  , ("found for: so is the last that the client was at"
    , [ at 97 (came 0 0 1 1200 [new 1 0]), at 97 (went 0 0 1200 [ask 2]), at 97 (came 3 0 7 1200 [answer 2]), at 149 (went 1 1 1200 [ask 5])
      , at 150 (went 2 1 1200 [ask 7]), at 150 (came 2 3 21 1200 [answer 7]), at 150 (came 2 2 24 1200 [Ping]), at 150 (came 0 1 25 1200 [Ping, new 4 0])
      , at 150 (came 3 2 28 1200 [Ping]), at 150 (came 0 2 29 1200 [answer 5]), at 449 (went 2 1 1200 [RetireConnectionId 2]) ], [(ThreeTimes, 3, False), (ThreeTimes, 4, False), (OneAddress, 4, False), (Retired, 10, False), (Whereto, 10, False)])
  , ("found for: or whose 1200 octets may have gone unnoticed"
    , [ at 97 (came 0 0 1 1200 [new 2 0]), at 97 (went 1 0 1200 [ask 3]), at 97 (came 1 0 6 1200 [Ping]), at 197 (went 0 0 1200 [ask 5])
      , at 197 (came 3 1 13 1200 [Ping]), at 246 (went 3 2 1200 [ask 11]), at 246 (went 3 2 100 [ask 12]), at 247 (came 3 3 17 1200 [answer 3])
      , at 247 (came 1 3 18 1200 [new 3 0]), at 247 (came 2 3 19 1200 [answer 12, answer 11]), at 355 (came 2 3 25 1200 [Ping])
      , at 357 (came 0 1 26 1200 [answer 5]), at 397 (went 1 0 1200 [RetireConnectionId 1]) ], [(ThreeTimes, 1, False), (Challenges, 6, False), (Retired, 12, False)])
  , ("found for: and none that answered in fewer"
    , [ at 97 (came 0 0 1 1200 [new 2 0]), at 97 (went 1 1 1200 [ask 1]), at 97 (went 0 0 1200 [ask 2]), at 97 (went 3 0 1200 [ask 3])
      , at 98 (came 2 2 7 1200 [answer 1]), at 98 (went 2 2 100 [ask 5]), at 98 (came 2 3 12 1200 [answer 5]), at 98 (came 2 3 13 1200 [Ping])
      , at 98 (came 3 2 14 1200 [answer 3]), at 198 (came 0 0 20 1200 [Ping]), at 397 (went 1 1 1200 [RetireConnectionId 0]) ], [(ThreeTimes, 1, False), (ThreeTimes, 3, False), (OneAddress, 3, False)])
  , ("found for: and one to that one does not"
    , [ at 398 (went 0 2 1200 [ask 13]), at 498 (went 0 2 1200 [ask 14]), at 713 (came 1 0 32 1200 [answer 14]), at 714 (came 1 2 41 1200 [new 2 2])
      , at 1017 (went 0 2 1200 [Ping]), at 1018 (came 3 2 63 1200 [Ping]) ], [])
  , ("found for: and one of an address that non-probing packets may go to"
    , [ at 705 (came 1 1 10 1200 [new 4 0]), at 705 (came 0 0 13 1200 [new 3 3]), at 805 (went 3 4 1200 [ask 7]), at 845 (went 0 3 1200 [RetireConnectionId 2])
      , at 855 (came 2 3 30 1200 [Ping]), at 855 (came 3 1 31 1200 [Ping, ask 8]), at 1105 (went 0 3 1200 [ask 12]) ], [(ThreeTimes, 2, False), (Retired, 3, False), (Retired, 4, False)])
  , ("the ID of an address that was left and never asked, though there was an ID and no limit"
    , [ at 97 (came 0 0 1 100 [Ping]), at 97 (went 0 0 1200 [Ping]), at 98 (came 3 2 13 1200 [Ping]), at 401 (went 3 0 1200 [Ping]) ], [(OneAddress, 3, False)])
  , ("the same of one that had answered"
    , [ came 0 0 1 100 [Ping], went 0 0 1200 [ask 5], came 0 0 2 1200 [answer 5], went 0 0 1200 [Ping], came 3 2 13 1200 [Ping], at 301 (went 3 0 1200 [Ping]) ], [(OneAddress, 5, False)])
  , ("nor to one left and never asked, whatever octets it had left"
    , [ spare, came 0 0 1 99 [Ping], went 0 0 100 [Ping], came 1 0 2 1200 [Ping], went 1 1 1200 [ask 9], at 10 (came 0 0 3 99 [Ping]), at 300 (went 1 1 100 [Ping]) ], [(Whereto, 6, False)])
  , ("found for: that is, with no answer since"
    , [ at 197 (went 1 1 100 [ask 2]), at 198 (came 3 0 9 1200 [answer 2]), at 198 (went 1 1 1200 [ask 4]), at 501 (went 1 2 1200 [ask 14])
      , at 501 (came 1 3 32 1200 [Ping]), at 501 (came 1 3 33 1200 [answer 14]), at 501 (went 0 0 1200 [answer 19]) ], [(ThreeTimes, 0, False), (Challenges, 6, True)])
  , ("found for: an answer in few octets, beside one in 1200, takes nothing back"
    , [ at 107 (went 1 0 100 [ask 3]), at 108 (went 3 2 1200 [RetireConnectionId 0]), at 108 (went 1 2 1200 [ask 9])
      , at 108 (came 1 1 22 1200 [answer 9, answer 3]), at 208 (went 1 2 1200 [ask 20]), at 626 (came 1 1 51 1200 [Ping]), at 626 (went 1 0 1200 [ask 27]) ], [(ThreeTimes, 0, False), (ThreeTimes, 1, False), (ThreeTimes, 2, False), (OneAddress, 2, False), (Retired, 6, False)])
  , ("found for: nor does a later one, for certain"
    , [ at 98 (went 1 0 1200 [ask 2]), at 199 (came 1 0 19 1200 [Ping, answer 2]), at 199 (went 1 1 100 [ask 9]), at 210 (came 1 0 37 1200 [answer 9])
      , at 500 (went 0 2 1200 [RetireConnectionId 1]) ], [(ThreeTimes, 0, False), (Challenges, 2, False), (Retired, 4, True)])
  , ("found for: one in 1200 after a small one's may go unnoticed"
    , [ at 197 (went 1 1 1200 [ask 6]), at 197 (went 1 1 100 [ask 7]), at 303 (came 1 2 14 1200 [Ping, answer 7, answer 6])
      , at 508 (went 0 0 1200 [RetireConnectionId 1]) ], [(ThreeTimes, 0, False), (ThreeTimes, 1, False), (Retired, 3, False)])
  , ("found for: but not if one did not"
    , [ at 97 (went 1 1 1200 [ask 1]), at 97 (went 1 1 1200 [ask 2]), at 97 (came 3 1 4 1200 [answer 2, answer 1]), at 401 (went 1 1 1200 [ask 12])
      , at 808 (came 1 3 50 1200 [Ping]), at 808 (went 1 4 1200 [RetireConnectionId 2]) ], [(ThreeTimes, 0, False), (ThreeTimes, 1, False), (Retired, 5, False)])
  , ("found for: the wait goes on from then"
    , [ at 107 (went 3 1 1200 [ask 2]), at 109 (came 3 0 23 1200 [Ping, answer 2]), at 109 (went 3 1 100 [ask 7]), at 314 (came 3 2 31 1200 [answer 7])
      , at 729 (went 3 3 100 [ask 19]) ], [(ThreeTimes, 0, False), (Challenges, 2, False), (Challenges, 4, True)])
  , ("found for: joined to it, no other"
    , [ came 0 0 0 1200 [Ping, new 1 0, new 2 0, new 3 0], came 2 2 1 1200 [Ping], came 1 1 2 1200 [Ping], came 3 3 3 1200 [Ping], came 2 0 4 40 [ask 1]
      , went 3 3 1200 [Ping], at 300 (came 3 3 5 1200 [Ping]) ], [(Whereto, 6, False)])
  , ("found for: and one given up is one whose wait is over"
    , [ at 514 (went 3 2 100 [ask 14]), at 514 (came 3 2 30 1200 [answer 14]), at 514 (went 3 2 1200 [ask 15]), at 818 (came 3 1 49 1200 [Ping])
      , at 818 (went 2 3 1200 [ask 23]), at 818 (went 3 3 1200 [ask 25]) ], [(ThreeTimes, 0, False), (ThreeTimes, 4, False), (OneAddress, 5, True)])
  , ("found for: the handshake's too"
    , [ at 365 (went 1 1 1200 [ask 9]), at 686 (went 2 2 1200 [ask 17]), at 686 (came 2 2 40 1200 [Ping]), at 686 (came 3 0 41 1200 [answer 17])
      , at 686 (went 0 1 1200 [ask 19]) ], [(ThreeTimes, 0, False), (ThreeTimes, 1, False), (OneAddress, 4, True)])
  , ("found for: the one left is asked again from when the client left it"
    , [ came 0 0 0 1200 [Ping], came 1 1 1 1200 [Ping], came 0 0 2 1200 [Ping], at 300 (went 1 1 40 [ask 101]) ], [(Challenges, 3, True)])
  , ("found for: but only if none is unused"
    , [ at 347 (came 1 3 23 100 [Ping]), at 347 (went 1 2 1200 [ask 8]), at 347 (came 3 1 26 1200 [Ping, new 3 2])
      , at 347 (went 1 2 1200 [RetireConnectionId 0]) ], [(ThreeTimes, 1, False), (ThreeTimes, 3, False), (Whereto, 3, False)])
  , ("found for: and one asked is not that"
    , [ came 0 0 0 1200 [Ping, new 2 0], came 1 1 1 40 [Ping], came 2 1 2 1200 [Ping], went 2 2 1200 [ask 101], went 1 1 40 [Ping] ], [(Whereto, 4, False)])
  , ("found for: after three waits"
    , [ at 97 (came 1 0 4 1200 [Ping]), at 97 (went 1 0 100 [ask 1]), at 97 (came 1 0 9 1200 [answer 1]), at 97 (went 1 0 1200 [ask 3])
      , at 306 (went 1 2 1200 [answer 15]) ], [(Challenges, 1, False), (Challenges, 4, False)])
  , ("found for: and not since it answered"
    , [ at 97 (went 3 1 1200 [ask 2]), at 397 (went 3 0 100 [ask 6]), at 459 (came 3 1 15 1200 [answer 6]), at 665 (came 3 0 39 1200 [Ping])
      , at 665 (went 3 3 1200 [ask 19]), at 765 (went 3 3 1200 [ask 21]), at 968 (came 3 2 45 1200 [answer 21]), at 968 (went 3 3 100 [ask 23]) ], [(ThreeTimes, 0, False), (ThreeTimes, 1, True), (Challenges, 7, True)])
  , ("found for: the first call in three waits is the one"
    , [ at 197 (went 1 1 1200 [ask 4]), at 706 (came 1 0 21 1200 [Ping]), at 706 (went 1 0 1200 [ask 14]), at 903 (came 1 0 26 100 [Ping])
      , at 911 (came 0 3 27 1200 [Ping]), at 911 (went 1 0 1200 [ask 18]), at 1006 (came 1 0 32 100 [Ping]), at 1214 (went 1 0 1200 [ask 22]) ], [(ThreeTimes, 0, False), (ThreeTimes, 7, False)])
  , ("found for: until it answers"
    , [ at 97 (went 1 0 1200 [ask 4]), at 98 (came 1 3 15 1200 [answer 4]), at 117 (came 2 3 25 1200 [new 2 2]), at 117 (came 1 3 26 100 [Ping])
      , at 117 (went 1 1 1200 [ask 11]), at 117 (came 1 3 28 1200 [answer 11]), at 118 (went 1 1 1200 [Ping]), at 736 (came 3 0 53 1200 [Ping]) ], [(ThreeTimes, 0, False), (Retired, 4, False), (Retired, 6, False), (Retired, 7, False)])
  , ("found for: the same answer again says nothing"
    , [ at 497 (went 2 0 100 [ask 8]), at 615 (came 0 0 11 1200 [answer 8]), at 615 (went 2 0 1200 [ask 9]), at 626 (came 0 3 23 1200 [answer 8])
      , at 915 (came 2 3 30 1200 [Ping]), at 929 (went 3 0 1200 [Ping]) ], [(ThreeTimes, 0, False), (ThreeTimes, 5, False), (Whereto, 5, True), (OneAddress, 5, False)])
  , ("found for: a challenge after the wait an address was left in is another validation's"
    , [ at 700 (went 2 3 1200 [ask 13]), at 703 (came 2 2 17 1200 [Ping, new 5 0]), at 1000 (went 2 3 1200 [ask 17]), at 1006 (went 2 3 1200 [Ping])
      , at 1007 (came 0 2 30 1200 [answer 17]), at 1007 (went 3 3 1200 [Ping]) ], [(ThreeTimes, 0, False), (ThreeTimes, 5, False), (Whereto, 5, False), (OneAddress, 5, False)])
  , ("found for: and the first after one was given up"
    , [ at 700 (went 2 3 1200 [ask 13]), at 703 (came 2 2 17 1200 [new 5 0]), at 1000 (came 2 2 20 1200 [Ping]), at 1000 (went 2 3 1200 [ask 17])
      , at 1006 (went 2 3 1200 [Ping]), at 1007 (came 0 2 30 1200 [answer 17]), at 1007 (came 3 0 36 1200 [Ping]), at 1007 (went 3 3 1200 [Ping]) ], [(ThreeTimes, 0, False), (OneAddress, 7, False)])
  , ("found for: where the client was at the last answer"
    , [ at 97 (came 0 3 2 1200 [new 3 0]), at 97 (went 3 0 1200 [ask 1]), at 97 (went 0 0 1200 [ask 2]), at 97 (went 1 3 1200 [ask 3])
      , at 98 (came 3 3 11 1200 [answer 3]), at 98 (came 1 1 17 1200 [Ping, answer 2]), at 98 (went 0 3 1200 [ask 6]), at 98 (came 0 0 19 1200 [Ping])
      , at 98 (came 3 2 20 1200 [Ping, new 4 0]), at 397 (went 1 3 1200 [RetireConnectionId 2]) ], [(ThreeTimes, 1, False), (OneAddress, 2, False), (ThreeTimes, 3, False), (OneAddress, 6, False), (Retired, 9, True)])
  , ("found for: if that was validated, and else the one that answered"
    , [ at 97 (came 0 0 1 1200 [new 2 0]), at 97 (came 2 2 4 1200 [new 3 0]), at 97 (went 2 1 1200 [ask 1]), at 97 (came 1 0 7 1200 [Ping])
      , at 97 (came 2 2 11 1200 [answer 1]), at 97 (came 3 1 8 1200 [Ping]), at 97 (went 3 2 1200 [answer 5]), at 97 (went 1 1 1200 [Ping])
      , at 98 (came 0 2 9 1200 [Ping]), at 106 (went 1 0 1200 [RetireConnectionId 2]) ], [(Challenges, 6, False), (OneAddress, 7, False), (Whereto, 9, False)])
  , ("found for: the address before is one to go back to"
    , [ at 97 (came 2 3 3 1200 [Ping, new 3 0]), at 100 (came 0 1 7 1200 [Ping]), at 100 (came 3 1 5 1200 [Ping]), at 100 (went 2 1 1200 [Ping]) ], [(Whereto, 3, False)])
  , ("found for: and the last in 1200 octets"
    , [ at 97 (went 1 1 1200 [ask 1]), at 98 (came 1 0 12 1200 [answer 1]), at 99 (came 1 0 26 1200 [Ping]), at 409 (went 0 0 1200 [RetireConnectionId 1]) ], [(ThreeTimes, 0, False), (Retired, 3, False)])
  ]
  where
    -- 1 answers at 10 and is asked at 100, the client coming back there at
    -- 300, asked at 301, and calling on at 450
    askedBefore t = [ came 0 0 0 1200 [Ping, new 1 0], went 0 0 100 [Ping], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], at 10 (came 0 0 2 1200 [Ping]), at 11 (came 1 1 3 40 [answer 9])
      , at 100 (went 1 1 1200 [ask 8]), at 300 (came 1 1 4 1200 [Ping]), at 301 (went 1 1 1200 [ask 7]), at 450 (came 1 1 5 40 [Ping]), at 460 (went 1 1 1200 [ask 6]), at t (went 0 0 100 [Ping]) ]
    -- the client goes to 1 and back to 0, and answers from there as it goes
    -- to 2; 0 is asked again at t
    leaves t = [ came 0 0 0 1200 [Ping, new 1 0, new 2 0], went 0 0 100 [Ping], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], went 0 0 1200 [ask 8], at 1 (came 0 0 2 1200 [Ping])
      , at 2 (came 2 2 3 1200 [Ping, answer 8, new 3 2]), at 2 (went 2 2 1200 [ask 7]), at (t + 2) (went 0 2 40 [ask 6]) ]
    -- 2 is probed from; the client uses one of our IDs at 0, goes to 1 and
    -- then to 2
    shares ours more = [ came 0 0 0 1200 [Ping, new 1 0, new 2 0], went 0 0 100 [Ping], came 2 1 1 1200 [ask 1], went 2 1 1200 (answer 1 : more), came 0 ours 2 1200 [Ping]
      , came 1 3 3 1200 [Ping], went 1 2 1200 [ask 9], came 2 4 4 1200 [Ping], went 1 2 100 [Ping] ]
    -- the client goes to 1 with so many octets, probes from 3 and goes there
    onlyProbed size = [ came 0 0 0 1200 [Ping, new 1 0, new 2 0], went 0 0 100 [Ping], came 1 1 1 size [Ping], went 1 1 (if size < 400 then 40 else 1200) [ask 9]
      , came 3 2 2 1200 [ask 1], went 3 2 1200 [answer 1], came 3 2 3 1200 [Ping], went 1 1 30 [Ping] ]
    -- the client goes to 1, 0 answers, and 1 does not but is heard from again
    callsOn t = [ came 0 0 0 1200 [Ping], came 1 0 1 1200 [Ping], went 1 0 1200 [ask 9], went 0 0 1200 [ask 7], at 5 (came 0 0 2 40 [answer 7])
      , at t (came 1 0 3 40 [Ping]), at t (came 0 0 4 1200 [ask 1]), at (t + 1) (went 0 0 100 [ask 8]) ]
    -- the client goes to 1 and comes back at 1; 0 is asked at 5
    back more = [came 0 0 0 1200 [Ping, new 1 0], came 1 1 1 1200 [Ping], at 1 (came 0 0 2 1200 [Ping]), at 5 (went 0 0 1200 [ask 9])] ++ more
    -- the client goes to 1, comes back, answers from 1, and goes there again
    again more = [came 0 0 0 1200 [Ping, new 1 0], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], came 0 0 2 1200 [Ping], came 1 1 3 1200 [answer 9]] ++ more
      ++ [came 1 1 4 1200 [Ping], went 0 0 100 [Ping]]
    -- 1 answers as it is asked again, and the client being back, once more
    askedAsCame n = [ came 0 0 0 1200 [new 1 0], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], at 50 (came 0 0 2 1200 [Ping]), at 60 (went 1 1 1200 [ask 8])
      , at 60 (came 1 1 3 1200 [Ping, answer 9]), at 60 (went 1 1 1200 [ask 7]), at 61 (came 1 1 4 40 [answer n]), at 360 (went 1 1 35 [ask 5]) ]
    -- 1 is given up and asked again, answers when the client is at 2, and
    -- is gone back to
    anew t = [ came 0 0 0 1200 [new 1 0], went 0 0 100 [Ping], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], at 2 (came 1 1 2 1200 [new 2 2, new 3 2]), at 3 (went 1 2 100 [Ping, RetireConnectionId 0, RetireConnectionId 1])
      , at 301 (came 1 1 3 1200 [Ping]), at 301 (went 1 2 1200 [ask 8]), at 303 (went 1 2 100 [Ping]), at 304 (came 2 2 5 1200 [Ping]), at 304 (went 2 3 1200 [ask 7]), at 305 (came 1 2 4 1200 [answer 8]), at t (went 1 2 100 [Ping]) ]
    -- the client goes to 1, 3, 0, perhaps 1, 0 and 2; 1 answers when it is at
    -- 3, and then 0
    lastAt fs = [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0], went 0 0 100 [Ping], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], went 0 0 1200 [ask 7], came 3 3 2 1200 [Ping], went 3 3 1200 [ask 8]
      , came 3 3 3 100 [answer 9], came 0 0 4 1200 [Ping], came 1 1 5 1200 fs, came 0 0 6 1200 [Ping], came 2 2 7 1200 [Ping], went 2 2 1200 [ask 6], at 300 (went 1 1 100 [Ping]) ]
    -- 1 does not answer, but is heard from
    calledOn t = [ came 0 0 0 1200 [Ping, new 1 0], went 0 0 100 [Ping], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], at t (came 1 1 2 1200 [Ping]), at t (went 0 1 1200 [ask 7]) ]
    -- the client goes to 1, 2, 0, where it has all its IDs but the two new
    -- ones retired, and 2
    allRetired asked = [ came 0 0 0 1200 [Ping, new 1 0, new 2 0], went 0 0 100 [Ping], came 1 1 1 1200 [Ping] ] ++ asked ++ [came 2 2 2 1200 [Ping], went 2 2 1200 [ask 9]
      , came 0 0 3 1200 [Ping, new 3 3, new 4 3], went 0 3 100 [Ping, RetireConnectionId 0, RetireConnectionId 1, RetireConnectionId 2], came 2 2 4 1200 [Ping], went 0 3 100 [Ping]]
    -- the client goes to 2, 1, 3 and 4; 3, 1 and 2 answer, the first when given
    leftLast t = [ came 0 0 0 1200 [Ping, new 1 0, new 2 0, new 3 0, new 4 0], came 2 2 1 40 [Ping], went 2 2 40 [ask 8], at 1 (came 1 1 2 40 [Ping]), at 1 (went 1 1 40 [ask 9])
      , at 2 (came 3 3 3 40 [Ping]), at 2 (went 3 3 40 [ask 7]), at 3 (came 4 4 4 1200 [Ping]), at 3 (went 4 4 1200 [ask 6]), at t (came 3 3 5 40 [answer 7])
      , at 10 (came 1 1 6 40 [answer 9]), at 11 (came 2 2 7 40 [answer 8]), at 303 (went 1 1 100 [Ping]) ]
    -- the client goes to 2, 1 and 3; 2 answers and is asked again, then 1
    leftDone more = [ came 0 0 0 1200 [Ping, new 1 0, new 2 0, new 3 0], came 2 2 1 40 [Ping], went 2 2 40 [ask 8], at 1 (came 1 1 2 40 [Ping]), at 1 (went 1 1 40 [ask 9])
      , at 2 (came 3 3 3 1200 [Ping]), at 2 (went 3 3 1200 [ask 7]), at 3 (came 2 2 4 40 [answer 8]), at 3 (went 2 2 40 [ask 5]), at 4 (came 1 1 5 40 [answer 9]) ] ++ more ++ [at 302 (went 2 2 100 [Ping])]
    -- the client goes to 1 at 1, and 1 is sent to by 0's ID
    unsaidTo t = [ came 0 0 0 1200 [Ping, new 1 0], went 0 0 100 [Ping], at 1 (came 1 1 1 1200 [Ping]), at 1 (went 1 1 1200 [ask 9]), at t (went 1 0 1200 [ask 8]) ]
    -- 1 answers in few octets, and an ID is to be retired when given
    -- the client is back at 0 long after leaving it, asks, and goes to 1
    answerTook n = [ came 0 0 0 1200 [new 1 0, new 2 0], came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], went 0 0 1200 [ask 8], came 1 0 2 40 [answer 9], at 400 (came 0 2 3 n [Ping, ask 5]), at 400 (went 0 0 1200 [answer 5])
      , at 400 (came 1 0 4 1200 [Ping]), at 400 (went 1 1 1200 [ask 7]), at 401 (came 1 0 5 40 [answer 7]), at 502 (went 1 1 100 [Ping]) ]
    -- 0 is given up, asked again at 300, heard from at 400 and sent this, and
    -- the client goes to 1 at t, 0 having been heard from last then or before
    begunAnew t last' asks more = [ spare, came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], went 0 0 1200 [ask 8], at 300 (went 0 0 1200 [ask 7]), at 400 (came 0 0 2 1200 [Ping, new 2 0]), at 400 (went 0 0 1200 asks)
      , at 500 (came 0 0 3 1200 more), at (fromMaybe t last') (came 0 0 4 1200 [Ping]), at (fromMaybe t last') (went 0 0 100 [Ping]), at t (came 1 1 5 1200 [Ping]), at t (went 1 1 1200 [ask 5]), at t (came 1 1 6 40 [answer 5]), at (t + 101) (went 1 1 100 [Ping]) ]
    -- the client goes to 1 with so many octets, all or most of them taken by
    -- an answer
    -- the client goes to 1, giving an ID and having those before p retired,
    -- and at t gives another and answers
    leftWithout p t =
      [ came 0 0 0 1200 [Ping, new 1 0], went 0 0 100 [Ping], came 1 1 1 1200 [Ping, new 2 p], at 10 (went 1 1 1200 (ask 9 : [ RetireConnectionId 0 | p > 0 ]))
      , at t (came 1 1 2 1200 [new 3 p, answer 9]), at t (went 1 1 100 [Ping]), at (t + 101) (went 1 1 100 [Ping]) ]
    -- 1 is given up, and asked again as the client calls on; then it asks
    begunAgain = [ spare, went 0 0 100 [Ping], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], at 301 (came 1 1 2 1200 [Ping]), at 301 (went 1 1 1200 [ask 8]), at 302 (came 1 1 3 1200 [ask 1]), at 303 (went 1 1 100 [Ping]) ]
    -- 1 answers, is asked once more, and asks
    askedOnce = [ spare, went 0 0 100 [Ping], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], at 1 (came 1 1 2 40 [answer 9]), at 90 (went 1 1 1200 [ask 8]), at 300 (came 1 1 3 1200 [ask 1]), at 301 (went 1 1 100 [Ping]) ]
    lastAsked port t = [spare, came 1 1 1 400 [Ping, ask 1], went 1 1 1200 [answer 1], at t (went port 1 35 [ask 9])]
    starved size more t = [spare, went 0 0 100 [Ping], came 1 1 1 size [Ping, ask 1], went 1 1 1200 [answer 1]] ++ more ++ [at t (went 0 0 100 [Ping])]
    -- the client goes to 3, 1, 2 and 3, only 3 having an ID from then on,
    -- and 1 answers as it is at 2
    heldAt between' t = [ came 0 0 0 1200 [Ping, new 1 0, new 2 0], went 0 0 100 [Ping], came 3 3 1 1200 [Ping], went 3 2 1200 [ask 8], came 1 1 2 1200 [Ping], went 1 1 1200 [ask 9], came 1 1 3 40 [new 2 2]
      , at 10 (came 2 2 4 1200 [Ping]) ] ++ between' ++ [ at 20 (came 1 1 6 40 [answer 9]), at 30 (came 3 3 7 1200 [Ping]), at 30 (went 3 2 100 [Ping, RetireConnectionId 0, RetireConnectionId 1]), at t (went 1 2 35 [ask 7]) ]
    -- 1 is asked, the client goes to 2, and the server with it, asking 1 again; it
    -- answers the first, and is asked once more at t
    answeredBehind more t = [ came 0 0 0 1200 [new 1 0, new 2 0], came 1 1 1 2400 [Ping], went 1 1 1200 [ask 9], at 1 (came 2 2 2 1200 [Ping]), at 1 (went 2 2 1200 [ask 8]), at 1 (went 1 1 1200 [ask 5]), at 2 (came 1 1 3 1200 [answer 9]) ]
      ++ more ++ [ at t (went 1 1 35 [ask 7]) ]
    -- the same, but the client comes back before the answer does
    backAnswers t = [ came 0 0 0 1200 [new 1 0, new 2 0], came 1 1 1 2400 [Ping], went 1 1 1200 [ask 9], at 1 (came 2 2 2 1200 [Ping]), at 1 (went 2 2 1200 [ask 8]), at 1 (went 1 1 1200 [ask 5]), at 2 (came 1 1 3 1200 [Ping]), at 2 (went 1 1 100 [Ping])
      , at 3 (came 1 1 4 1200 [answer 9]), at t (went 1 1 35 [ask 7]) ]
    -- the same, with no ID to go to 2 with
    stayedBehind more t = [ came 0 0 0 1200 [new 1 0], came 1 1 1 2400 [Ping], went 1 1 1200 [ask 9], at 10 (came 2 2 2 1200 [Ping]), at 20 (came 1 1 3 1200 [answer 9]) ]
      ++ more ++ [ at t (went 1 1 35 [ask 8]) ]
    -- 2, 3 and 1 are asked; they answer in this order, 3 and 1 once the client
    -- is at 0; it goes to 3 and back, and the server to 2
    passedOver = [ came 2 3 1 100 [Ping, new 1 0], went 2 1 35 [ask 9], at 1 (came 3 1 4 1200 [Ping]), at 1 (went 3 0 1200 [ask 8]), at 2 (came 1 3 6 400 [Ping]), at 2 (went 1 1 1200 [ask 7])
      , at 10 (came 2 2 9 1200 [answer 9]), at 10 (went 2 1 1200 [ask 6]), at 11 (came 0 3 12 120 [Ping]), at 11 (came 2 0 13 200 [answer 8]), at 20 (came 0 2 14 100 [answer 7]), at 20 (came 3 0 15 62 [Ping, new 2 0])
      , at 20 (went 3 1 35 [ask 5]), at 120 (came 0 2 21 1200 [Ping]), at 300 (went 2 1 30 [RetireConnectionId 0]) ]
    -- 0 answers, the client being at 3, and is asked in vain, and again; it
    -- calls on, the client goes to 3 again, and back; the server goes to 3 at t
    calledBefore t = [ came 0 0 1 100 [new 1 0, new 2 0], came 3 2 2 400 [Ping], went 3 1 1200 [ask 9], went 0 0 1200 [ask 8], at 1 (came 2 3 5 400 [answer 8]), at 300 (went 0 0 1200 [ask 7]), at 600 (went 0 0 35 [ask 6])
      , at 706 (came 0 3 9 60 []), at 706 (went 0 0 35 [ask 5]), at 707 (came 3 3 13 58 [Ping, new 3 0]), at 814 (came 0 0 19 120 [Ping]), at 914 (came 0 0 20 120 [Ping]), at t (went 3 0 30 [RetireConnectionId 2]) ]
    -- 1 answers in few octets, then, with 0, in 1200; the client comes from
    -- 3, goes back to 2, and is not heard from there
    fewThenFull = [ came 0 0 0 100 [new 1 0, new 2 0, new 3 0], came 1 0 1 200 [Ping], went 1 1 35 [ask 9], went 0 1 1200 [ask 8], came 2 1 2 1200 [Ping], went 2 2 1200 [ask 7]
      , came 1 2 3 60 [answer 9], went 1 1 1200 [ask 6], at 107 (came 1 1 4 1200 [answer 6]), at 107 (came 0 2 5 1200 [answer 8]), at 107 (came 3 2 6 200 [Ping]), at 107 (went 3 1 35 [ask 5])
      , at 156 (came 3 0 7 1200 [answer 5]), at 156 (came 2 2 8 1200 [ask 1]), at 156 (went 2 2 1200 [answer 1, Ping]), at 256 (came 2 1 9 120 [Ping]), at 300 (went 1 1 30 [RetireConnectionId 2]) ]
    -- 1 and 2 are asked and answer in few octets, and 2 in 1200 once the
    -- client is at 0, which has had no answer; the server goes to 1 at t
    othersDone more t = [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0], came 1 2 1 100 [Ping], went 1 3 35 [ask 9], came 1 3 2 1200 [answer 9], came 2 1 3 100 [Ping], went 2 2 35 [ask 8], came 2 0 4 1200 [answer 8], went 2 2 1200 [ask 7]
      , at 200 (came 0 2 5 1200 [Ping]), at 200 (went 0 0 1200 [ask 6]), at 210 (came 2 2 6 100 [answer 7]) ] ++ more ++ [ at t (went 1 3 30 [RetireConnectionId 0]) ]
    -- 2 answers, the client goes back to 0, having its IDs there retired, and
    -- comes from 3 to one of ours; what 0 used is at 3 at t
    takenOn t ours what = [ came 0 1 0 1200 [new 1 0, new 2 0], came 2 0 1 1200 [Ping], went 2 1 1200 [ask 9], went 0 0 1200 [ask 8], at 10 (came 2 0 2 1200 [answer 9])
      , at 20 (came 0 1 3 1200 [Ping, new 3 3]), at 20 (went 0 3 100 [Ping, RetireConnectionId 0, RetireConnectionId 1, RetireConnectionId 2]), at 30 (came 3 ours 4 1200 what), at t (went 3 3 1200 [ask 7]) ]
    -- the same, 1 and 2 asked in so many octets and 0 in few, and those answer
    -- in this order; then more, and the server goes to 1
    fourth answers size more t = [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0], came 3 3 1 1200 [Ping], went 3 3 1200 [ask 6], at 289 (came 1 1 2 (max 100 size) [Ping]), at 289 (went 1 1 size [ask 9]), at 290 (came 2 2 3 (max 100 size) [Ping]), at 290 (went 2 2 size [ask 8])
      , at 290 (went 0 0 35 [ask 7]), at 291 (came 3 3 4 1200 [Ping]) ] ++ [ at u (came x (fromIntegral x) pn 40 [answer n]) | (pn, (x, n, u)) <- zip [5 ..] answers ] ++ more ++ [at t (went 1 1 100 [Ping])]
    -- 1 is asked, the client goes to 2, and back at 200; it answers at t what
    -- went there at 312
    againAt back t = [ came 0 0 0 1200 [new 1 0, new 2 0], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 6] ] ++ [ r | back > 0, r <- [at 10 (came 2 2 2 1200 [Ping]), at 10 (went 2 2 1200 [ask 7]), at 200 (came 1 1 3 1200 [Ping]), at 200 (went 1 1 1200 [ask 8])] ]
      ++ [ at 301 (came 1 1 4 100 [Ping]), at 312 (went 1 1 1200 [ask 9]), at t (came 1 1 5 100 [answer 9]), at t (went 1 1 35 [ask 10]) ]
    -- the client's one address is asked, and again as it calls on after three
    -- waits; it answers all at t
    stayedOn t = [ went 0 0 1200 [ask 6], at 300 (went 0 0 35 [ask 7]), at 312 (came 0 3 0 200 []), at 520 (came 0 3 1 400 [Ping]), at 520 (went 0 3 1200 [ask 8]), at 620 (went 0 3 35 [ask 9])
      , at t (came 0 1 2 65 [answer 9, answer 6, answer 8, answer 7]), at t (went 0 4 35 [ask 10]) ]
    -- the client's address is asked long after it came, and again as it calls
    -- on; it answers at t
    stayedLong t = [ at 107 (came 1 0 0 60 [Ping]), at 415 (went 1 0 35 [ask 6]), at 620 (came 1 3 1 120 [Ping]), at 620 (went 1 0 35 [ask 7]), at 720 (went 1 0 35 [ask 8])
      , at t (came 1 0 2 200 [answer 8, answer 7, answer 6]), at t (went 1 0 35 [ask 9]) ]
    -- 3 answers, and then 0 and 1, asked again, the client being at 3 again,
    -- which it leaves for 2 three waits later; 1 answers once more
    wentOn more = [ came 0 0 0 1200 [new 1 0, new 2 0], came 3 3 1 1200 [Ping], went 3 1 1200 [ask 9], went 0 0 1200 [ask 8], came 3 1 2 40 [answer 9], came 1 0 3 1200 [Ping], went 1 0 1200 [ask 7], went 3 1 1200 [ask 6]
      , at 107 (came 2 2 4 1200 [Ping, answer 7]), at 107 (went 1 0 1200 [ask 5]), at 108 (came 0 0 5 1200 [answer 8]), at 108 (came 3 1 6 60 [Ping]) ] ++ more
      ++ [ at 313 (came 2 2 8 1200 [Ping]), at 313 (came 2 3 9 1200 [answer 5]), at 407 (went 0 0 30 [RetireConnectionId 2]) ]
    -- the client goes to 3, 1, 2 and 3, all with IDs; 1 answers, and then 2 at t
    backBy t = [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0], came 3 3 1 1200 [Ping], went 3 3 1200 [ask 6], came 1 1 2 1200 [Ping], went 1 1 1200 [ask 9], at 290 (came 2 2 3 1200 [Ping]), at 290 (went 2 2 1200 [ask 8])
      , at 291 (came 3 3 4 1200 [Ping]), at 291 (came 1 1 5 1200 [answer 9]), at t (came 2 2 6 1200 [answer 8]), at 302 (went 1 1 100 [Ping]) ]
    -- 0 answers, then 1, as the client is at 3, and 2, as it is at 0; it goes
    -- to 2 again, then to 3, and the server back to 1
    forgets = [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0, new 4 0], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], went 0 0 1200 [ask 8], came 2 0 2 458 [Ping], went 2 0 1200 [ask 7], came 2 1 3 40 [answer 8]
      , at 10 (came 3 2 4 1200 [Ping]), at 10 (went 3 2 1200 [ask 6]), at 10 (went 0 0 1200 [ask 5]), at 10 (came 1 1 5 1200 [answer 9]), at 10 (came 1 1 6 120 [Ping]), at 10 (came 0 0 7 200 [Ping])
      , at 10 (came 3 1 8 200 [answer 7]), at 10 (came 2 2 9 200 [Ping]), at 110 (came 3 3 10 120 [Ping]), at 310 (went 1 1 30 [RetireConnectionId 2]) ]
    -- 1 is asked, has its ID retired at t, and nothing goes to it as the
    -- client comes there; the client goes back to 0, and to 1 again
    hadIt t = [ came 0 0 0 1200 [new 1 0], came 1 1 1 1200 [Ping], went 1 0 1200 [ask 9], at t (came 0 0 2 1200 [Ping, new 2 1]), at t (went 0 1 100 [Ping, RetireConnectionId 0]), at (t + 1) (came 1 1 3 1200 [Ping])
      , at 306 (came 0 0 4 1200 [Ping]), at 306 (went 0 1 100 [Ping]), at 310 (came 1 1 5 1200 [Ping]), at 411 (went 0 1 100 [Ping]) ]
    -- the client goes to 3, back to 0 and to 2; 3 answers, then 0
    passedBy retire = [ came 0 0 0 1200 [Ping, new 1 0], came 3 1 1 1200 [Ping], went 3 1 1200 [ask 9], went 0 0 1200 [ask 8], came 0 0 2 1200 [Ping, new 1 retire, answer 9, answer 8]
      , came 2 0 3 1200 [Ping, new 5 retire, new 6 retire, new 7 retire], went 2 5 1200 (ask 7 : (if retire > 0 then [RetireConnectionId 0, RetireConnectionId 1] else [])), at 100 (went 0 6 1200 [ask 6])
      , at 305 (went 3 7 100 [Ping]) ]
    besideAnswer n = [ came 0 0 0 1200 [Ping, new 1 0], came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], came 1 0 2 n [ask 5, new 2 1], at 1 (went 1 1 1200 [answer 5, Ping]), at 2 (went 1 1 40 [Ping]) ]
    unretired t = [ came 0 0 0 1200 [Ping, new 1 0, new 2 0], came 1 1 1 40 [Ping], went 1 1 40 [ask 9], came 1 1 2 40 [answer 9]
      , at t (came 1 1 3 40 [Ping, new 3 1]), at (t + 1) (went 1 1 40 [Ping]), at (t + 2) (went 1 1 40 [Ping]) ]
    twoLeft more = [ came 0 0 0 1200 [Ping, new 1 0, new 2 0], went 0 0 100 [Ping], came 1 1 1 1200 (Ping : new 3 2 : more), went 1 2 1200 [ask 9, RetireConnectionId 0, RetireConnectionId 1]
      , came 2 2 2 1200 [Ping], went 1 2 100 [Ping] ]
    -- 1 is probed from with ID 2, and another address has ID 1; 0 is retired,
    -- and the client goes to 1
    between other = [ came 0 0 0 1200 [new 1 0, new 2 0], came 3 3 1 1200 [ask 1], went other 1 1200 [answer 1 | other == 3], came 1 2 2 1200 [ask 2], went 1 2 1200 [answer 2]
      , came 2 2 3 400 [new 2 1], at 100 (came 1 3 4 1200 [Ping]), at 201 (came 1 3 5 40 [Ping]) ]
    -- the client is back at 0, given up in the meantime, with so many
    -- octets; 2 is probed from, and again later
    unsaid size = [ came 0 0 0 1200 [Ping, new 1 0, new 2 0], came 3 3 1 1200 [Ping], went 3 1 1200 [ask 9], went 0 0 1200 [ask 8], at 300 (came 0 0 2 size [Ping])
      , at 300 (came 2 2 3 1200 [ask 1]), at 300 (went 2 2 1200 [answer 1]), at 400 (came 2 0 4 1200 [ask 2]), at 401 (came 2 0 5 40 []) ]
    mute more = [ came 0 0 0 1200 (new 2 0 : [NewConnectionId 1 0 (B.replicate 8 1) (B.replicate 16 1)]), came 1 0 1 1200 [ask 1], went 1 2 1200 [answer 1], came 0 0 2 100 (new 2 2 : more)
      , at 100 (came 1 0 3 1200 [ask 2]), at 101 (came 1 0 4 40 [Ping]) ]
    old later = [spare, came 1 0 1 1200 [Ping], came 1 0 2 1200 [Ping], went 1 0 1200 [ask 9]] ++ [ at t (went 1 0 1200 [ask n]) | (t, n) <- zip later [8, 7 ..] ]
      ++ [at 4 (came 1 0 3 40 [answer 9]), at 5 (went 1 0 100 [ask 5])]
    -- the client goes to 1, which answers, and at 100 to 2; 1 is asked again at 200
    askedAgain =
      [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0], went 0 0 100 [Ping], came 1 0 1 1200 [Ping], went 1 1 1200 [ask 9], came 1 0 2 40 [answer 9]
      , at 100 (came 2 0 3 1200 [Ping]), at 100 (went 2 2 1200 [ask 8]), at 100 (went 0 0 1200 [ask 6]), at 200 (went 1 1 1200 [ask 7]) ]
    -- 1 and 2 are probed and answer, in so many octets, and the client goes on to 3
    probed one two =
      [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0], came 1 0 1 (one `div` 3) [ask 1], went 1 1 one [ask 9], came 1 0 2 40 [answer 9]
      , came 2 0 3 (two `div` 3) [ask 2], went 2 2 two [ask 8], came 2 0 4 40 [answer 8], came 3 0 5 1200 [Ping], went 3 3 1200 [ask 7] ]
    came port sq pn size = Came 0 port (Just sq) pn size
    went port n size = Went 0 port (Just n) 0 size
    at t r = r { reAt = t }
    spare = came 0 0 0 1200 [new 1 0]
    answeredAnew t more = [ came 0 0 0 1200 [new 1 0, new 2 0, new 3 0], came 1 1 1 1200 [Ping], went 1 1 1200 [ask 9], at 50 (came 0 0 2 1200 [Ping]), at 300 (went 1 1 1200 [ask 8]), at 500 (came 1 1 3 1200 [Ping]), at 500 (went 1 1 1200 [ask 7])
      , at 600 (came 1 1 4 1200 [Ping]), at t (went 1 1 1200 [ask 6]), at 801 (came 1 1 5 40 (answer 6 : more)), at 802 (went 1 1 35 [ask 5]) ]
    new n prior = NewConnectionId n prior (B.replicate 8 (fromIntegral n)) (B.replicate 16 (fromIntegral n))
    ask, answer :: Word64 -> Frame
    ask = PathChallenge . octets
    answer = PathResponse . octets
    octets n = B.replicate 8 (fromIntegral n)

-- | The breaches expected of a server, by kind. ngtcp2's are of its
-- known differences: an ID at two addresses (P7), one used and retired
-- after Retire Prior To (P8), the client not followed, or followed with
-- no challenge to its address or the one it left (P1, P17, P24),
-- challenges and answers in fewer octets than an address allows, whose
-- count begins again with a validation (P11), and a challenge with no
-- answer. Ours: an ID taken to the address gone back to (P12), what comes
-- of a validation given up, and, when no address answers, the small challenges that
-- go to the last whatever came from there (docs/quic-design.md, "Step 5:
-- the endpoint", question 5).
expected :: String -> Breach -> Bool
expected who b = case (who, brRule b) of
  ("ours", ThreeTimes) -> brGivenUp b && "a small challenge alone" `isPrefixOf` brWhat b
  (_, ThreeTimes) -> False
  ("ngtcp2", OneAddress) -> True
  (_, OneAddress) -> brGivenUp b
  ("ngtcp2", Challenges) -> kind b `elem` ["a challenge in  octets", "an answer in  octets", "a challenge not answered"]
  ("ngtcp2", Whereto) -> kind b `elem` ["to  while the client is at ", "a move, and no challenge there", "no challenge to the address left"]
  ("ngtcp2", Retired) -> kind b `elem` ngtcp2Retired
  (_, Challenges) -> brGivenUp b && kind b `elem` ["a challenge in  octets", "an answer in  octets"]
  (_, Whereto) -> False
  (_, Retired) -> False

ngtcp2Retired :: [String]
ngtcp2Retired = ["ID  used after Retire Prior To ", "ID  used after its retirement", "ID  retired in a packet to it", "ID  retired again after an acknowledgement", "ID  not retired"]

kind :: Breach -> String
kind = filter (`notElem` ['0' .. '9']) . brWhat

breaking :: Result -> [(String, Breach)]
breaking r = [ (who, b) | (who, records) <- [("ngtcp2", rsTheirs r), ("ours", rsOurs r)], b <- judge 0 1024000000 records ]

-- | What holds of a schedule, wherever its comparison ended. ngtcp2 goes
-- on taking the token of an ID it retired where it had the ID at two
-- addresses, the one to go back to being the other.
sound :: Result -> Property
sound r = tokens === [] .&&. breaks === [] where (tokens, breaks) = unexpected r

unexpected :: Result -> ([(String, Wrong, Word64, Place)], [(String, Breach)])
unexpected r =
  ( [ t | t@(who, wrong, _, _) <- rsTokens r, (who, wrong) /= ("ngtcp2", TakenRetired) ]
  , [ x | x@(who, b) <- breaking r, not (expected who b), not (full && kind b `elem` undone) ] )
  where
    -- a full window holds back what is owed, and the judge sees none
    full = or [ hRoom h < 1200 | s <- rsSteps r, h <- [snd (spTheirs s), snd (spOurs s)] ]
    undone = ["a challenge not answered", "a move, and no challenge there", "no challenge to the address left", "ID  not retired"]

------------------------------------------------------------------------
-- The scenarios

-- | What each server does, up to the step that ends the comparison (or
-- from the last packet, if they agree to the end), and then to the end.
data Scenario = Scenario
  { scName   :: String
  , scEvents :: [Event]
  , scEnding :: Maybe Ending
  , scTheirs :: [String]
  , scOurs   :: [String]
  }

scenarioTest :: Scenario -> TestTree
scenarioTest s = testProperty (scName s) $ once $ ioProperty $ do
  r <- run allRows (scEvents s)
  let (_, t, o) = told r
  pure (rsEnding r === scEnding s .&&. counterexample "ngtcp2" (t === scTheirs s) .&&. counterexample "ours" (o === scOurs s) .&&. sound r)

-- | The step a comparison ended at, and what each server did then and
-- after.
told :: Result -> (String, [String], [String])
told r = (concatMap spWhat (take 1 there), both spTheirs, both spOurs)
  where
    (before, rest) = break (isJust . spEnding) (rsSteps r)
    (there, later) = case rest of
      x : more -> ([x], more)
      [] -> (reverse (untilPacket (reverse before)), [])
    untilPacket xs = let (quiet, more) = break (("Hear" ==) . take 4 . spWhat) xs in quiet ++ take 1 more
    both side = said (over side there) : [ said (over side later) | not (null later) ]
    over side xs = (concatMap (fst . side) xs, snd (side (last xs)))

-- | A server in words: where it holds the client to be, by which of the
-- client's IDs, and what of paths and IDs it sent, by address.
said :: ([Sent], Holds) -> String
said (sents, h) = intercalate "; " (holding : [ show to ++ ": " ++ unwords whats | to <- nub (map sTo sents), let { whats = nub (concat [ what s f | s <- sents, sTo s == to, f <- sFrames s ]) }, not (null whats) ])
  where
    what s f = case f of
      PathChallenge _ -> ["challenge" ++ inFew s]
      PathResponse _ -> ["answer" ++ inFew s]
      RetireConnectionId n -> ["retires-" ++ show n]
      _ -> []
    inFew s = if sSize s >= 1200 then "" else "-in-few"
    holding = "at " ++ show (hIn h) ++ maybe "" (\x -> maybe " with no ID" ((" by ID " ++) . show) (heId x) ++ (if heValidated x then ", validated" else "") ++ (if heAsking x then ", asking" else "")) (M.lookup (hIn h) (hAll h))
      ++ maybe "" ((", wants to go to " ++) . show) (hWaits h)

-- | The client gives so many IDs.
given :: Int -> Event
given n = Hear 0 0 200 (replicate n (Give 0) ++ [Say])

-- | The first are the server's half of ngtcp2's tests:
-- server_path_validation (V), recv_path_challenge (C),
-- retire_stale_bound_dcid (R); recv_stateless_reset is among the resets
-- below. Then one for each known difference, P1 to P24, as the design's
-- table has them. Quotes are of RFC 9000.
scenarios :: [Scenario]
scenarios =
    -- The first three are ngtcp2's own test of the server's half, but for the
    -- preferred address and empty IDs. The return meets no challenge from
    -- ngtcp2: 9.3, "An endpoint MAY skip validation of a peer address if that
    -- address has been seen recently." Ours asks both ends of every move.
  [ Scenario "V1 three moves, each answered, and a return"
      [given 3, Hear 1 0 1200 [Say], Hear 1 0 1200 [Answers 1], Hear 0 0 1200 [Answers 0], Hear 2 1 1200 [Say], Hear 2 1 1200 [Answers 2], Hear 1 1 1200 [Answers 1], Hear 1 2 60 [Say]] Nothing
      ["at 1 by ID 2, validated"]
      ["at 1 by ID 0, validated, asking; 1: challenge; 2: challenge"]
    -- 8.2.1: "the endpoint MUST perform a second path validation by sending a
    -- PATH_CHALLENGE frame in a datagram of at least 1200 bytes". Its failure
    -- is one of the address: 9.3.2, "an endpoint MUST revert to using the last
    -- validated peer address".
  , Scenario "V2 asked in few octets, then in 1200, with no answer to that"
      [given 3, Hear 1 0 100 [Say], Hear 1 0 100 [Answers 1], Hear 0 0 1200 [Answers 0], Silent 1 True, Silent 0 True, Wait 3100] Nothing
      ["at 0 by ID 0, validated; 1: challenge"]
      ["at 0 by ID 0, validated, asking; 1: challenge; 0: challenge"]
    -- 8.2.3: "Path validation succeeds when a PATH_RESPONSE frame is received
    -- that contains the data that was sent in a previous PATH_CHALLENGE
    -- frame", whatever its datagram's size. ngtcp2 then asks the address left,
    -- as ours did at the move (9.3.3).
  , Scenario "V3 an answer in few octets to a challenge in 1200"
      [given 1, Hear 1 1 1200 [Say], Hear 1 1 100 [Answers 1]] Nothing
      ["at 1 by ID 1, validated; 0: challenge"]
      ["at 1 by ID 1, validated"]
    -- 8.2.2: "A PATH_RESPONSE frame MUST be sent on the network path where the
    -- PATH_CHALLENGE frame was received", and nobody moves: 9.3, "a non-probing
    -- frame indicates that the peer has migrated".
  , Scenario "C1 two challenges from an address the client only probes from"
      [given 1, Hear 1 1 1200 [Ask], Hear 1 1 60 [Ask]] Nothing
      ["at 0 by ID 0, validated; 1: answer"]
      ["at 0 by ID 0, validated; 1: answer"]
    -- The same sentence of 8.2.2.
  , Scenario "C2 a challenge on the path in use"
      [given 1, Hear 0 0 1200 [Ask]] Nothing
      ["at 0 by ID 0, validated; 0: answer"]
      ["at 0 by ID 0, validated; 0: answer"]
    -- 5.1.2: "Endpoints SHOULD retire connection IDs when they are no longer
    -- actively using either the local or destination address". The answer is in
    -- few octets for the 100 that came.
  , Scenario "R1 an address probed from and left"
      [given 1, Hear 1 1 100 [Ask], Wait 3100] Nothing
      ["at 0 by ID 0, validated; 1: answer-in-few; 0: retires-1"]
      ["at 0 by ID 0, validated; 1: answer-in-few; 0: retires-1"]
    -- 9.3: "it MUST send subsequent packets to the new peer address". ngtcp2
    -- does not, nor at the next packet.
  , Scenario "P1 a return while ngtcp2 still asks the address left"
      [given 3, Hear 1 1 1200 [Say], Hear 1 1 100 [Answers 1], Hear 0 2 60 [Say], Hear 0 2 60 [Say]] (Just (Known P1))
      ["at 1 by ID 1, validated", "at 1 by ID 1, validated"]
      ["at 0 by ID 0, validated, asking; 1: challenge", "at 0 by ID 0, validated, asking"]
    -- 9.3: "An endpoint only changes the address to which it sends packets in
    -- response to the highest-numbered non-probing packet." This was the
    -- highest of those, though not of all. ngtcp2 follows at the next, with
    -- the ID in use (P7).
  , Scenario "P2 a move by a packet overtaken by a probing one"
      [given 3, Hold 1 1 1200 [Say], Hear 2 0 100 [], Late, Hear 1 1 60 [Say]] (Just (Known P2))
      ["at 0 by ID 0, validated", "at 1 by ID 0, asking; 1: challenge-in-few"]
      ["at 1 by ID 1, asking; 1: challenge; 0: challenge", "at 1 by ID 1, asking"]
    -- 9.3: "it will not be able to send anything on the new path until the peer
    -- provides one". When to go after that is not said.
  , Scenario "P3 a move with no ID to be had, and then one"
      [given 0, Hear 1 1 1200 [Say], Hear 1 1 100 [Give 0], Hear 1 1 60 [Say]] (Just (Known P3))
      ["at 0 by ID 0, validated", "at 1 by ID 0, asking; 1: challenge-in-few"]
      ["at 1 by ID 1, asking; 1: challenge; 0: challenge", "at 1 by ID 1, asking"]
    -- ngtcp2 asked nothing there, as 9.3 lets it ("MAY skip validation of a
    -- peer address"). Ours asked, had no answer, went to the other, and was
    -- brought back by the client's ACK.
  , Scenario "P4 a return to where no answer comes from any more"
      [given 3, Hear 1 1 1200 [Say], Hear 1 1 1200 [Answers 1], Hear 0 0 1200 [Answers 0], Silent 0 True, Hear 0 2 1200 [Say], Wait 3100] (Just (Known P4))
      ["at 0 by ID 2, validated", "at 0 by ID 2, validated"]
      ["at 1 by ID 1, asking; 1: challenge-in-few", "at 0 by ID 2, asking; 0: challenge-in-few retires-0"]
    -- 9.3.2: "an endpoint MUST revert to using the last validated peer
    -- address". Both do; ours, having asked that one too and had no answer,
    -- sends it challenges alone.
  , Scenario "P5 nor the old, one between having answered in few octets"
      [Hear 3 0 60 [Acks], Wait 1024, Hear 2 0 400 [Say], Wait 1100, Hear 2 3 60 [Answers 2], Hear 3 0 40 [Say], Wait 1100] (Just (Known P5))
      ["at 3 by ID 0, asking", "at 3 by ID 0, asking; 3: challenge-in-few"]
      ["at 2 by ID 0, validated, asking", "at 2 by ID 0, validated, asking, wants to go to 3; 2: challenge"]
    -- Ours went back to 0 with none of the octets that came before, and what
    -- 60 more allow is kept for the challenges still to go: the retirement
    -- that the client asked for waits. The judge counted the 1200 of [Ask].
  , Scenario "P5 and back to the old, what it had sent forgotten, a retirement owed"
      [Hear 0 0 100 [Give 0, Give 0], Hear 2 3 200 [Acks], Wait 3100, Hear 3 1 400 [Say], Wait 1100, Queue 2217, Hear 1 1 1200 [Say, Again 1 3], Hear 0 1 1200 [Ask], Hear 1 2 100 [], Wait 3100, Hear 0 3 60 []] (Just (Known P5))
      ["at 0 by ID 0, validated; 0: retires-1", "at 1 by ID 2, asking; 2: challenge-in-few; 3: challenge challenge-in-few retires-0; 1: challenge retires-0 challenge-in-few"]
      ["at 0 by ID 0, asking; 0: challenge-in-few", "at 0 by ID 2, asking, wants to go to 1; 2: challenge-in-few retires-1; 0: challenge-in-few answer-in-few"]
  , Scenario "P5 neither the new address nor the old answers"
      [given 3, Silent 1 True, Silent 0 True, Hear 1 1 1200 [Say], Wait 3100] (Just (Known P5))
      ["at 0 by ID 0, validated; 0: retires-1"]
      ["at 0 by ID 0, asking; 0: challenge-in-few"]
  , Scenario "P5 as a validation begun before the client came back ends"
      [Hear 0 0 100 [Give 0, Give 0], Hear 1 1 40 [Say], Wait 2100, Wait 1100, Hear 0 3 200 [], Wait 1024, Wait 1100, Hear 1 2 400 [Answers 1], Hear 1 2 400 [Answers 1], Hear 0 3 400 [Say], Hear 0 1 400 [Answers 0], Wait 3100, Hear 0 1 60 [Answers 0], Hear 1 2 1200 [Give 0]] (Just (Known P5))
      ["at 0 by ID 0, validated; 0: retires-1", "at 0 by ID 0, validated; 1: challenge-in-few challenge; 0: challenge"]
      ["at 0 by ID 0, asking; 0: challenge-in-few", "at 0 by ID 3, asking; 1: challenge-in-few retires-1 challenge; 0: challenge-in-few challenge retires-0"]
    -- 8.2.3: "A PATH_RESPONSE frame received on any network path validates the
    -- path on which the PATH_CHALLENGE was sent." 8.2.4 lets ngtcp2 have
    -- abandoned it.
  , Scenario "P6 an answer to a validation that a later move ended"
      [given 3, Hear 1 1 1200 [Say], Hear 2 2 1200 [Say], Hear 1 1 100 [Answers 1], Hear 1 3 60 [Say]] (Just (Known P6))
      ["at 2 by ID 2, asking", "at 1 by ID 3, asking; 1: challenge-in-few retires-2"]
      ["at 2 by ID 2, asking", "at 1 by ID 1, validated, asking; 1: challenge"]
    -- 9.5: "an endpoint MUST NOT reuse a connection ID when sending to more
    -- than one destination address". The client's packet had not the "same
    -- Destination Connection ID field value" as its last.
  , Scenario "P7 a move to an ID of ours that the client had used, and left"
      [given 3, Hear 0 1 60 [Say], Hear 0 2 60 [Say], Hear 1 1 1200 [Say]] (Just (Known P7))
      ["at 1 by ID 0, asking; 1: challenge", "at 1 by ID 0, asking"]
      ["at 1 by ID 1, asking; 1: challenge; 0: challenge", "at 1 by ID 1, asking"]
    -- 5.1.2: "Upon receipt of an increased Retire Prior To field, the peer MUST
    -- stop using the corresponding connection IDs". Ours has none, and is
    -- silent, until the next.
  , Scenario "P8 Retire Prior To over the ID in use, and none unused"
      [given 2, Hear 1 1 1200 [Say], Hear 2 2 1200 [Ask], Hear 1 1 60 [Again 2 2], Hear 1 1 60 [Give 2]] (Just (Known P8))
      ["at 1 by ID 1, asking", "at 1 by ID 3; 1: retires-0 retires-1"]
      ["at 1 with no ID, asking", "at 1 by ID 3, asking; 1: retires-0 retires-1"]
    -- 8.2.2: "On receiving a PATH_CHALLENGE frame, an endpoint MUST respond".
    -- ngtcp2 had bound no ID and dropped both; ours keeps the newest.
  , Scenario "P8 and none for the ID of the address being validated"
      [Hear 0 0 100 [Give 0, Give 0], Hold 3 2 40 [Ask], Hear 2 0 400 [Give 0], Hear 0 2 400 [], Late, Hear 1 3 400 [Again 2 1], Hear 1 1 100 [Ask], Hear 3 3 1200 [Acks], Hear 2 3 400 [Again 3 4]] (Just (Known P8))
      ["at 3 by ID 1, asking", "at 3 by ID 1, asking"]
      ["at 3 by ID 3, asking; 3: retires-1 retires-2", "at 3 by ID 3, asking"]
  , Scenario "P8 and none for it still, at an ID given again"
      [Hear 0 0 100 [Give 0, Give 0], Hear 2 3 200 [Say], Hear 3 0 100 [Ask], Hear 0 1 40 [], Hear 1 3 60 [Say], Hear 2 1 40 [Say, Again 2 2], Hear 2 3 60 [Again 1 5]] (Just (Known P8))
      ["at 2 by ID 1, asking; 2: retires-1", "at 2 by ID 1, asking"]
      ["at 2 by ID 2, asking", "at 2 by ID 2, asking"]
  , Scenario "P8 and one retired before replaced on the way back"
      [Hear 0 0 100 [Give 0, Give 0], Hear 1 3 1200 [Say, Again 1 5], Hear 0 1 60 [Acks], Hear 2 1 100 [Say, Again 2 5], Hear 0 1 40 [Say, Give 0]] (Just (Known P8))
      ["at 0 by ID 3, validated; 0: retires-1", "at 0 by ID 3, validated"]
      ["at 0 by ID 2, validated, asking", "at 0 by ID 2, validated, asking"]
  , Scenario "P8 and one retired before replaced on a move"
      [Hear 0 0 100 [Give 0, Give 0], Hear 1 3 1200 [Say, Again 1 5], Hear 0 1 60 [Acks], Hear 2 1 100 [Again 2 5], Hear 3 0 1200 [Say, Give 0]] (Just (Known P7))
      ["at 3 by ID 3, asking; 3: challenge retires-1", "at 3 by ID 3, asking"]
      ["at 3 by ID 3, asking; 3: challenge", "at 3 by ID 3, asking"]
  , Scenario "P8 and one retired before replaced on a move to a known ID"
      [Hear 0 0 100 [Give 0, Give 0], Hear 1 3 1200 [Say, Again 1 5], Hear 0 1 60 [Acks], Hear 2 1 100 [Again 2 5], Hear 3 1 100 [Say, Give 0]] (Just (Known P8))
      ["at 3 by ID 3, asking; 3: challenge-in-few retires-1", "at 3 by ID 3, asking"]
      ["at 3 by ID 2, asking; 3: challenge-in-few", "at 3 by ID 2, asking"]
  , Scenario "P8 no ID left, and data that the datagram's octets let go before"
      [Hear 0 0 100 [Give 0, Give 0], Silent 1 True, Hear 1 1 400 [Say], Hear 2 2 40 [Ask], Wait 100, Queue 1027, Hear 1 2 1200 [Again 2 2]] (Just (Known P8))
      ["at 1 by ID 1, asking"]
      ["at 1 with no ID, asking"]
  , Scenario "P8 and the only one had by an address left"
      [Hear 0 0 100 [Give 0, Give 0], Hear 1 0 100 [Say, Give 0], Hear 3 3 1200 [Say, Again 1 5], Hear 0 1 200 [], Wait 1100, Hear 0 2 1200 [Again 3 4]] (Just (Known P8))
      ["at 3 by ID 3; 3: retires-1 retires-2", "at 3 by ID 3"]
      ["at 3 with no ID, asking", "at 3 with no ID, asking"]
  , Scenario "P9 two challenges that wait for an ID"
      [given 0, Hear 1 1 1200 [Ask], Hear 1 1 1200 [Ask], Hear 0 0 100 [Give 0]] (Just (Known P9))
      ["at 0 by ID 0, validated", "at 0 by ID 0, validated"]
      ["at 0 by ID 0, validated", "at 0 by ID 0, validated; 1: answer"]
    -- 9.3: "An endpoint MAY skip validation of a peer address if that address
    -- has been seen recently." Ours has forgotten it and asks.
  , Scenario "P10 a return to an address validated three seconds before"
      [given 3, Hear 1 1 1200 [Say], Hear 1 1 1200 [Answers 1], Hear 0 1 1200 [Answers 0], Wait 3300, Hear 0 2 60 [Say]] (Just (Known P10))
      ["at 0 by ID 2, validated", "at 0 by ID 2, validated"]
      ["at 0 by ID 2, asking; 0: challenge-in-few; 1: challenge", "at 0 by ID 2, asking"]
    -- 8.2.1: 1200 octets "unless the anti-amplification limit for the path does
    -- not permit sending a datagram of this size". ngtcp2 does not count what
    -- came before the move.
  , Scenario "P6 and a return to an address done with, asked by its count anew"
      [Hear 2 0 400 [Say, Give 0], Hear 3 3 100 [Say], Hear 3 0 40 [Answers 3], Hear 3 1 100 [Answers 2], Wait 100, Hear 3 2 400 [Answers 3], Silent 2 True, Hear 3 0 60 [], Hear 2 2 400 [Say, Give 8], Wait 30, Hear 2 1 60 [Ask], Hear 1 0 40 [Say]] (Just (Known P6))
      ["at 3 by ID 1, validated, asking", "at 1 by ID 2, asking; 0: challenge; 2: challenge challenge-in-few answer-in-few retires-0 retires-1; 1: challenge-in-few retires-0 retires-1"]
      ["at 3 by ID 1, validated, asking", "at 2 by ID 2, asking, wants to go to 1; 2: challenge answer-in-few"]
  , Scenario "P7 and one done with and returned to, not gone back to"
      [Hear 2 3 100 [Say, Give 0], Hear 0 1 1200 [], Hear 3 1 1200 [Say], Hear 2 2 1200 [Answers 2], Hear 0 3 100 [Say], Hear 2 0 200 [Answer 3 0], Wait 100, Hear 3 0 40 [Acks, Give 0], Wait 1024, Hear 0 2 1200 [Say], Wait 2100] (Just (Known P7))
      ["at 3 by ID 1, asking; 3: challenge", "at 0 by ID 0, validated; 3: challenge-in-few; 0: retires-1"]
      ["at 3 by ID 0, asking; 3: challenge", "at 0 by ID 2, asking; 2: challenge retires-0; 0: challenge challenge-in-few retires-1; 3: challenge-in-few"]
  , Scenario "P12 back to the handshake's by an ID of two addresses"
      [Hear 0 0 100 [Give 0, Give 0], Hear 3 0 400 [Say], Wait 1024, Hear 3 1 1200 [Answers 3], Hear 2 2 1200 [Say], Hear 1 3 60 [Again 2 3], Wait 2100, Wait 1100] (Just (Known P12))
      ["at 2 by ID 2; 2: retires-0 retires-1", "at 2 by ID 2"]
      ["at 2 by ID 2, asking; 2: retires-0 retires-1", "at 0 by ID 2, asking, wants to go to 2; 2: challenge; 0: challenge-in-few"]
  , Scenario "P7 and an answer to the second validation's, as the first's come"
      [Hear 0 0 100 [Give 0], Hear 0 2 100 [], Hear 2 0 1200 [Say], Hear 3 3 100 [Say], Hear 1 0 200 [Say, Give 5], Wait 1100, Hear 1 3 1200 [Answers 1], Wait 3100] (Just (Known P7))
      ["at 2 by ID 0, asking; 2: challenge", "at 1 by ID 2, asking; 3: challenge-in-few retires-0; 1: challenge-in-few retires-0 retires-1 challenge"]
      ["at 2 by ID 1, asking; 2: challenge; 0: challenge", "at 0 by ID 2, asking, wants to go to 1; 1: challenge-in-few retires-0 retires-1 challenge; 2: challenge; 0: challenge-in-few"]
  , Scenario "P11 a move from where 1200 octets came before"
      [given 3, Hear 1 1 1200 [], Hear 1 2 60 [Say]] (Just (Known P11))
      ["at 1 by ID 1, asking; 1: challenge-in-few", "at 1 by ID 1, asking"]
      ["at 1 by ID 1, asking; 1: challenge; 0: challenge", "at 1 by ID 1, asking"]
    -- 8.2.4: "Endpoints SHOULD abandon path validation based on a timer."
    -- ngtcp2 stops asking and stays, for ever unvalidated. Ours goes on, goes
    -- back when that fails, by the ID of the address that failed, and is told
    -- by the ACK that the client is at 1.
  , Scenario "P12 Retire Prior To over the ID of the address left, and none unused"
      [given 1, Hear 1 1 1200 [Say], Hear 1 1 60 [Give 2, Say], Wait 3100] (Just (Known P12))
      ["at 1 by ID 2; 1: retires-0 retires-1", "at 1 by ID 2"]
      ["at 1 by ID 2, asking; 1: retires-0 retires-1", "at 0 by ID 2, asking, wants to go to 1; 1: challenge; 0: challenge-in-few"]
  , Scenario "P12 at a third address, by the ID that the failed one shared"
      [Hear 0 0 200 [Give 0, Say], Hear 1 1 1200 [Say], Hear 1 1 60 [Again 1 1, Say], Wait 3000, Hear 2 1 100 [Ask], Wait 100, Hear 2 1 100 [Ask]] (Just (Known P12))
      ["at 1 by ID 1; 1: retires-0", "at 1 by ID 1"]
      ["at 1 by ID 1, asking; 1: retires-0", "at 0 by ID 1, asking, wants to go to 1; 1: challenge; 2: answer-in-few; 0: challenge-in-few"]
    -- 9.5, as in P7: ngtcp2 has given up the ID that the first probe took there
    -- and keeps the one in use.
  , Scenario "P13 probed twice, moved to three PTO after the first"
      [given 3, Hear 1 1 1200 [Ask], Wait 50, Hear 1 1 1200 [Ask], Wait 60, Hear 1 1 60 [Say]] (Just (Known P13))
      ["at 1 by ID 0, asking; 1: challenge-in-few", "at 1 by ID 0, asking"]
      ["at 1 by ID 1, asking; 1: challenge; 0: challenge", "at 1 by ID 1, asking"]
    -- 9.3, "MAY skip validation of a peer address" once more: ngtcp2 never knew
    -- that it had stopped.
  , Scenario "P14 a return to an address that had stopped answering"
      [given 3, Hear 2 1 100 [Say], Wait 1100, Hear 3 2 60 [Say], Wait 2100, Hear 0 0 100 [Say]] (Just (Known P14))
      ["at 0 by ID 0, validated; 0: retires-2", "at 0 by ID 0, validated"]
      ["at 0 by ID 0, asking; 0: challenge-in-few", "at 0 by ID 0, asking"]
    -- 8.2.2: "An endpoint MUST NOT delay transmission of a packet containing a
    -- PATH_RESPONSE frame unless constrained by congestion control." With
    -- octets for one datagram of 1200, ours answers with it, and asks when more
    -- has come; ngtcp2 asks, and answers then.
  , Scenario "but none when there are octets for both"
      [Hear 2 0 40 [Say], Hear 0 3 60 [Acks], Hear 2 0 1200 [Say, Ask]] Nothing
      ["at 2 by ID 0, asking; 2: challenge answer"]
      ["at 2 by ID 0, asking; 2: answer"]
  , Scenario "P15 a challenge in the small packet that moves"
      [given 1, Hear 1 1 400 [Say,Ask], Hear 1 1 400 [Say]] (Just (Known P15))
      ["at 1 by ID 1, asking; 1: challenge", "at 1 by ID 1, asking; 1: challenge-in-few answer-in-few"]
      ["at 1 by ID 1, asking; 1: answer; 0: challenge", "at 1 by ID 1, asking; 1: challenge-in-few"]
    -- 8.2.2, "an endpoint MUST respond". The client kept its ID, so 9.5 lets the
    -- answer go by the one in use: "it MAY continue to use the current
    -- connection ID with the new remote address". ngtcp2 never answers.
  , Scenario "P16 and a return that has the ID there retired, ours having spent the last"
      [Hear 0 0 100 [Give 0, Give 0], Hear 1 0 60 [Say], Hear 2 1 1200 [Ask], Hear 0 0 60 [Say], Wait 100, Hear 2 3 1200 [Say], Hear 0 1 400 [Say, Again 1 5]] (Just (Known P16))
      ["at 0 by ID 2, validated; 0: retires-1 retires-0", "at 0 by ID 2, validated"]
      ["at 2 by ID 2, asking, wants to go to 0; 2: retires-0", "at 2 by ID 2, asking, wants to go to 0"]
  , Scenario "P16 a probe answered as the client goes back, the address in ngtcp2's list"
      [Hear 1 2 1200 [Say, Give 0], Hear 1 3 400 [Answers 1], Hear 1 2 1200 [Give 5], Hear 0 1 60 [Ask], Hear 1 0 40 [], Hear 3 2 40 [Ask], Hear 0 0 100 [Say]] (Just (Known P16))
      ["at 0 by ID 2, validated", "at 0 by ID 2, validated"]
      ["at 0 by ID 2, validated, asking; 0: answer; 1: challenge", "at 0 by ID 2, validated, asking"]
  , Scenario "P6 and back to the last that answered in 1200 octets, though in fewer since"
      [Hear 0 0 100 [Give 0, Give 0], Hear 3 2 400 [Say], Hear 2 2 1200 [Say], Hold 3 1 40 [Say], Hear 3 1 1200 [Answers 3], Late, Hear 2 3 40 [Say, Give 0], Wait 3100, Hear 3 3 200 [Say], Hear 1 0 1200 [Answers 3], Hear 0 1 60 [Say], Hear 2 1 1200 [Give 0], Hear 0 0 100 [Answers 0], Hear 2 1 200 [Say], Wait 1024, Wait 2100] (Just (Known P6))
      ["at 2 by ID 1, asking", "at 2 by ID 0, asking; 2: challenge-in-few retires-1 challenge; 3: challenge-in-few challenge; 0: retires-2"]
      ["at 2 by ID 1, asking", "at 2 by ID 4, asking; 3: challenge challenge-in-few retires-2; 2: challenge retires-0 challenge-in-few retires-3; 0: challenge challenge-in-few"]
  , Scenario "P6 the same, another having done so later, but been forgotten since"
      [Hear 0 0 100 [Give 0, Give 0], Hear 3 2 400 [Say], Hear 2 2 1200 [Say], Hold 3 1 40 [Say], Hear 3 1 1200 [Answers 3], Hear 0 2 60 [Answers 0], Late, Hear 2 3 40 [Say, Give 0], Wait 3100, Hear 3 3 200 [Say], Hear 1 0 1200 [Answers 3], Hear 0 1 60 [Say], Hear 2 1 1200 [Give 0], Hear 0 0 100 [Answers 0], Hear 2 1 200 [Say], Wait 1024, Wait 2100] (Just (Known P6))
      ["at 2 by ID 1, asking", "at 2 by ID 0, asking; 2: challenge-in-few retires-1 challenge; 3: challenge-in-few challenge; 0: retires-2"]
      ["at 2 by ID 1, asking", "at 2 by ID 4, asking; 3: challenge challenge-in-few retires-2; 2: retires-0 challenge challenge-in-few retires-3; 0: challenge-in-few challenge"]
  , Scenario "P6 the same, that other having been left before"
      [Hear 0 0 100 [Give 0, Give 0], Hear 3 2 400 [Say], Hear 2 2 1200 [Say], Hold 3 1 40 [Say], Hear 3 1 1200 [Answers 3], Late, Hear 2 3 40 [Say, Give 0], Wait 3100, Hear 1 3 1200 [Say], Hear 3 3 200 [Say], Hear 1 0 1200 [Answers 3], Hear 0 1 60 [Say], Hear 2 1 1200 [Give 0], Hear 0 0 100 [Answers 0], Hear 2 1 200 [Say], Wait 1024, Hear 3 2 100 [Answers 1], Wait 2100] (Just (Known P6))
      ["at 2 by ID 1, asking", "at 2 by ID 0, asking; 2: challenge-in-few retires-1 challenge; 3: challenge-in-few challenge; 0: retires-2; 1: challenge"]
      ["at 2 by ID 1, asking", "at 2 by ID 4, asking; 3: challenge challenge-in-few retires-2; 2: challenge retires-0 challenge-in-few retires-3; 0: challenge challenge-in-few; 1: challenge"]
  , Scenario "P14 but the packet has that ID retired, and there is no other"
      [Hear 0 0 200 [Give 0], Wait 100, Hear 2 0 400 [Say], Hear 3 1 100 [Answers 0], Hear 2 1 60 [Answers 2], Hear 3 2 400 [Acks], Hear 0 3 40 [Say, Again 1 4]] (Just (Known P14))
      ["at 3 by ID 1; 3: retires-0", "at 0 by ID 1, validated"]
      ["at 3 by ID 1, asking, wants to go to 0; 3: retires-0", "at 3 by ID 1, asking, wants to go to 0"]
  , Scenario "P11 the same once an ID comes, ngtcp2 having counted nothing from there"
      [Hear 0 2 40 [], Hear 2 2 1200 [Say], Hear 2 1 200 [Give 8], Hear 1 2 40 [Ask], Hear 0 0 100 [Acks, Give 0], Hear 0 2 1200 []] (Just (Known P11))
      ["at 0 by ID 1, validated", "at 0 by ID 1, validated"]
      ["at 0 by ID 2, validated, asking; 1: answer-in-few", "at 0 by ID 2, validated, asking"]
  , Scenario "P11 and a packet from there with octets, ngtcp2 having given the answer up"
      [Hear 0 2 40 [], Hear 2 2 1200 [Say], Hear 2 1 200 [Give 8], Hear 1 2 40 [Ask], Hear 0 0 100 [Acks, Give 0], Hear 3 3 200 [Ask], Hear 1 2 40 [Say, Give 7]] (Just (Known P11))
      ["at 1 by ID 3, asking; 1: challenge-in-few retires-1 retires-2", "at 1 by ID 3, asking"]
      ["at 1 by ID 3, asking; 1: answer-in-few challenge-in-few retires-1 retires-2", "at 1 by ID 3, asking"]
  , Scenario "P14 and a return to one that ngtcp2 holds by the ID in use, ours having forgotten it"
      [Hear 0 0 100 [Give 0, Give 0], Hear 1 1 200 [Say], Wait 2100, Hear 2 0 1200 [Ask], Hear 3 1 400 [Say, Again 1 3], Wait 1100, Hear 1 2 100 [Acks]] (Just (Known P14))
      ["at 1 by ID 1", "at 1 by ID 1"]
      ["at 1 by ID 2, asking; 1: challenge-in-few", "at 1 by ID 2, asking"]
  , Scenario "P14 the same, that one having sent something since"
      [Hear 0 0 100 [Give 0, Give 0], Hear 1 1 200 [Say], Wait 2100, Hear 2 0 1200 [Ask], Hear 3 1 400 [Say, Again 1 3], Wait 1100, Hear 1 3 100 [], Hear 1 3 400 [Say, Ask]] (Just (Known P14))
      ["at 1 by ID 1; 1: answer", "at 1 by ID 1"]
      ["at 1 by ID 2, asking; 1: answer challenge-in-few", "at 1 by ID 2, asking"]
  , Scenario "a return to one that both hold as validated: no difference (not P14)"
      [Hear 0 0 100 [Give 0], Hear 2 1 200 [Acks], Hear 0 0 40 [Answers 0], Hear 0 0 60 [Say]] Nothing
      ["at 0 by ID 0, validated; 0: retires-1"]
      ["at 0 by ID 0, validated, asking; 0: challenge"]
  -- the ID it had went with the validation given up, and the client's one
  -- address has no octets to say so: ours cannot answer the last challenge
  , Scenario "P13 asked again from an address given up, whose ID is gone"
      [Hear 0 0 100 [Give 0, Give 0], Hear 1 2 100 [Ask], Hear 2 1 60 [Say], Hear 1 1 40 [Say, Give 0], Hear 2 1 40 [Acks], Wait 3100, Hold 0 3 40 [Answers 2], Wait 2100, Late, Wait 2100, Hear 2 2 1200 [Say], Hold 2 0 1200 [Ask], Wait 1100, Late] (Just (Known P13))
      ["at 2 by ID 1, asking; 2: challenge-in-few", "at 2 by ID 0, asking; 2: challenge-in-few challenge answer; 0: retires-1"]
      ["at 2 by ID 2, asking", "at 0 by ID 0, asking, wants to go to 2; 2: challenge-in-few retires-1 retires-2 challenge; 0: challenge challenge-in-few; 1: challenge-in-few"]
  -- ours went back there, and asked, just before the client came; the answer
  -- is to a later challenge, but the validation was over
  , Scenario "P17 an answer late for a validation begun before the client was back"
      [Hear 0 0 100 [Give 0], Hear 3 1 60 [Say], Hear 2 2 400 [Say, Give 8], Hear 2 3 40 [Answers 3], Hear 0 2 1200 [], Wait 3100, Hear 3 1 200 [Say], Wait 3100, Hear 3 2 100 [Answers 3]] (Just (Known P17))
      ["at 3 by ID 2; 3: retires-0 retires-1", "at 3 by ID 2; 2: challenge-in-few"]
      ["at 2 by ID 2, asking; 2: challenge", "at 3 by ID 2, asking; 2: retires-0 retires-1 challenge-in-few; 3: challenge challenge-in-few; 0: challenge-in-few"]
  -- ngtcp2 would go back to 1, which never answered it
  , Scenario "a return to one that ngtcp2 holds, but not as validated (not P14)"
      [Hear 0 0 100 [Give 0, Give 0], Hear 1 1 200 [Say], Wait 2100, Hear 2 0 1200 [Ask], Hear 3 1 400 [Say, Again 1 3], Hear 2 3 40 [Say], Wait 1100, Hear 1 3 100 [Acks, Give 6]] (Just (Known P18))
      ["at 1 by ID 3, asking; 1: challenge-in-few retires-1 retires-2", "at 1 by ID 3, asking"]
      ["at 1 by ID 3, asking; 1: challenge-in-few retires-1 retires-2", "at 1 by ID 3, asking"]
  -- the first answer may have come too late or not, and so may the second,
  -- if a validation began with the first
  , Scenario "P13 an answer to a validation that one perhaps too late began"
      [Hear 0 0 100 [Give 0, Give 0], Hear 1 2 100 [Ask], Hear 2 1 60 [Say], Hear 1 1 40 [Say, Give 0], Hear 2 1 40 [Acks], Wait 3100, Hold 0 3 40 [Answers 2], Wait 2100, Hear 0 3 100 [], Late, Wait 2100, Wait 1100, Hear 2 3 40 [Answers 2]] (Just (Known P13))
      ["at 2 by ID 1, asking; 2: challenge-in-few", "at 2 by ID 0, validated, asking; 2: challenge-in-few challenge; 0: retires-1"]
      ["at 2 by ID 2, asking", "at 2 by ID 0, asking; 2: challenge-in-few retires-1 retires-2 challenge retires-3; 0: challenge challenge-in-few; 1: challenge-in-few"]
  -- the last to answer is 2, but ours goes back to 1, which answered after
  -- the client had left it, and was left after 2 was
  , Scenario "P7 back to the last left of those that answered"
      [Hear 0 0 100 [Give 0, Give 0], Hear 3 0 1200 [], Hear 2 1 400 [], Hear 3 1 100 [Say], Hear 3 0 100 [Answers 3], Hear 1 0 400 [], Hear 1 3 200 [Say], Hear 2 3 100 [Say], Hear 1 3 400 [Answers 1], Hear 1 2 100 [Say], Hear 3 1 100 [Acks], Hear 2 2 400 [Answers 2], Hear 0 3 60 [Say, Give 0], Wait 3100] (Just (Known P7))
      ["at 3 by ID 0, asking; 3: challenge-in-few", "at 0 by ID 2, validated; 3: challenge retires-0; 1: challenge-in-few retires-0 retires-1; 2: challenge-in-few"]
      ["at 3 by ID 1, asking; 3: challenge; 0: challenge", "at 0 by ID 3, asking; 1: challenge retires-0; 3: challenge; 2: challenge; 0: challenge challenge-in-few retires-1"]
  , Scenario "P16 a challenge from a new address to the ID of ours in use, none unused"
      [given 0, Hear 1 0 1200 [Ask], Hear 0 0 100 [Give 0]] (Just (Known P16))
      ["at 0 by ID 0, validated", "at 0 by ID 0, validated"]
      ["at 0 by ID 0, validated; 1: answer", "at 0 by ID 0, validated"]
    -- 9.3: "it MUST send subsequent packets to the new peer address". ngtcp2
    -- gives the ID that is left to the address left, and follows at the next
    -- packet, with it (9.5).
  , Scenario "P17 a move in the packet that retires all but one of the client's IDs"
      [given 3, Hear 1 1 1200 [Say, Again 3 3], Hear 1 1 60 [Say]] (Just (Known P17))
      ["at 0 by ID 3, validated; 0: retires-0 retires-2 retires-1", "at 1 by ID 3, asking; 1: challenge-in-few"]
      ["at 1 by ID 3, asking; 1: challenge retires-0 retires-1 retires-2", "at 1 by ID 3, asking"]
    -- As P17.
  , Scenario "P17b the same with one ID to retire"
      [given 0, Hear 0 0 1200 [Give 0], Hear 1 1 1200 [Say, Again 1 1], Hear 1 1 60 [Say]] (Just (Known P17))
      ["at 0 by ID 1, validated; 0: retires-0", "at 1 by ID 1, asking; 1: challenge-in-few"]
      ["at 1 by ID 1, asking; 1: challenge retires-0", "at 1 by ID 1, asking"]
    -- 9.5: "At any time, endpoints MAY change the Destination Connection ID they
    -- transmit with". ngtcp2 has let the address go and takes another; ours
    -- still holds it, with the ID it had there.
  , Scenario "P18 a return to an address held by the ID in use, with a new ID of ours"
      [given 3, Hear 2 0 400 [Say], Hear 3 0 100 [Say], Hear 2 2 40 [Say]] (Just (Known P18))
      ["at 2 by ID 1, asking; 2: challenge-in-few retires-0", "at 2 by ID 1, asking"]
      ["at 2 by ID 0, asking", "at 2 by ID 0, asking"]
    -- 8.2.3: "the path is validated but not the path MTU". ngtcp2 goes back, and
    -- the client's ACK moves it here again. Ours stays.
  , Scenario "P19 validated in few octets, then no answer in 1200"
      [given 3, Hear 2 1 400 [Say], Hear 2 1 60 [Answers 2], Wait 3100] (Just (Known P19))
      ["at 0 by ID 0, validated; 0: retires-1", "at 2 by ID 0, asking; 2: challenge-in-few"]
      ["at 2 by ID 1, validated", "at 2 by ID 1, validated"]
  , Scenario "P19 beside an answer to another's challenge"
      [Hear 0 0 200 [Give 0], Hear 2 1 400 [Say], Hear 3 1 1200 [Answer 2 0], Hear 2 1 60 [Answers 2], Wait 3100] (Just (Known P19))
      ["at 0 by ID 0, validated; 0: retires-1", "at 2 by ID 0, asking; 2: challenge-in-few"]
      ["at 2 by ID 1, validated", "at 2 by ID 1, validated"]
    -- 8.2.3, as in P6: ngtcp2 began again at the client's return to 3 and has
    -- forgotten what it asked before.
  , Scenario "P20 an answer to the validation before the last of the same address"
      [given 3, Hear 3 1 400 [Say], Hear 0 0 1200 [Acks], Hear 3 3 100 [Say], Hear 0 2 60 [Say,Answers 3]] (Just (Known P20))
      ["at 0 by ID 0, validated; 0: retires-2", "at 0 by ID 0, validated"]
      ["at 0 by ID 0, validated, asking; 3: challenge", "at 0 by ID 0, validated, asking"]
    -- 8.2.3 again. ngtcp2 sends two at once and ours one, so that what answers
    -- the first of ngtcp2's need not answer ours; ours is answered by the
    -- packet that comes late.
  , Scenario "P21 one of two challenges answered"
      [given 3, Hear 1 0 40 [Say], Hold 3 2 100 [Answer 1 0], Hear 0 1 100 [Answers 1], Late] (Just (Known P21))
      ["at 1 by ID 0, validated, asking; 1: challenge", "at 1 by ID 0, validated, asking"]
      ["at 1 by ID 0, asking", "at 1 by ID 0, validated, asking; 1: challenge"]
    -- 8.2.4: "three times the larger of the current PTO or the PTO for the new
    -- path". ngtcp2 doubles the wait at each write that finds none, and is
    -- later. Ours goes back; the client's ACK moves it again.
  , Scenario "P22 a validation with no octets left for its second challenges"
      [given 3, Silent 1 True, Hear 1 1 400 [Say], Hear 0 1 1200 [Answers 0], Wait 1024, Hear 1 1 100 [Say], Wait 6000] (Just (Known P22))
      ["at 1 by ID 1, asking", "at 1 by ID 0, asking; 0: retires-1; 1: challenge-in-few"]
      ["at 0 by ID 0, validated, asking; 0: challenge retires-1", "at 1 by ID 0, asking; 1: challenge-in-few; 0: challenge challenge-in-few"]
    -- 8.2.4 as for P22. ngtcp2 1.23.0 had no octets for its second
    -- challenges when they were due, set no timer again, and gives up when
    -- something else wakes it; later versions keep the timer.
  , Scenario "P22 the second of the first two having waited for octets"
      [ given 2, Hear 1 1 400 [Say], Silent 3 True, Wait 1024, Hear 1 0 1200 [Answers 1], Hear 2 0 400 [Say], Hear 3 1 100 [Answers 0], Hear 3 2 400 [Acks], Wait 3100 ] (Just (Known P22))
      ["at 3 by ID 2, asking", "at 3 by ID 2, asking"]
      ["at 0 by ID 0, validated, asking; 0: challenge retires-2", "at 0 by ID 0, validated, asking, wants to go to 3; 0: retires-1"]
  , Scenario "P22 at an address returned to, its challenge from before unanswered"
      [Hear 0 0 100 [Give 0, Give 0], Hear 3 2 400 [Say], Silent 0 True, Hear 2 3 400 [Answers 0], Wait 1024, Wait 3100, Wait 3100, Hear 3 3 40 [Say, Give 0], Hear 0 0 400 [Say], Wait 1100, Hear 3 3 40 [Answers 3], Wait 2100] (Just (Known P22))
      ["at 3 by ID 1, asking", "at 0 by ID 0, validated; 0: retires-1; 3: challenge-in-few retires-1"]
      ["at 0 by ID 0, validated, asking; 0: challenge retires-1", "at 0 by ID 3, asking; 0: retires-1 challenge challenge-in-few; 3: challenge-in-few retires-1 challenge retires-0"]
  , Scenario "P23 a validation that nothing ends"
      [given 3, Silent 1 True, Hear 1 1 400 [Say], Hear 0 1 1200 [Answers 0], Wait 6000] (Just (Known P23))
      ["at 1 by ID 1, asking", "at 1 by ID 0, asking; 1: challenge-in-few; 0: retires-1"]
      ["at 0 by ID 0, validated, asking; 0: challenge retires-1", "at 1 by ID 0, asking; 1: challenge-in-few; 0: challenge"]
  , Scenario "P23 at an address probed, lost, and moved to"
      [Hear 0 0 200 [Give 0], Silent 1 True, Hear 1 1 400 [Say], Hear 0 1 1200 [Answers 0], Wait 1100, Hear 1 1 100 [], Wait 6000] (Just (Known P23))
      ["at 1 by ID 1, asking", "at 0 by ID 0, validated; 0: retires-1; 1: challenge-in-few"]
      ["at 0 by ID 0, validated, asking; 0: challenge retires-1", "at 1 by ID 0, asking; 1: challenge-in-few; 0: challenge challenge-in-few"]
    -- 9.3: "An endpoint only changes the address to which it sends packets in
    -- response to the highest-numbered non-probing packet." That came from 1.
    -- ngtcp2 goes to 3, whose last packet was a probing one: when an address
    -- left has answered in few octets, it asks it again as it asks one that
    -- the client is at.
  , Scenario "P24 an address left that answers twice"
      [given 1, Hear 1 3 200 [Say], Hear 3 3 1200 [Say], Hear 1 0 1200 [Say, Give 4], Hear 1 0 60 [Answers 1], Hear 3 1 1200 [Answers 3], Hear 3 3 100 [Answers 3]] (Just (Known P24))
      ["at 3 by ID 2, validated"]
      ["at 1 by ID 2, validated, asking"]
    -- The same with a move that neither has an ID for.
  , Scenario "P24 an address left that answers twice, the client moving on"
      [given 1, Hear 1 3 200 [Say], Hear 3 3 1200 [Say], Hear 1 0 1200 [Say, Give 4], Hear 1 0 60 [Answers 1], Hear 3 1 1200 [Answers 3], Hear 0 2 60 [Say, Answers 3]] (Just (Known P24))
      ["at 3 by ID 2, validated"]
      ["at 1 by ID 2, validated, asking, wants to go to 0"]
    -- And one that ours has an ID for by the time of the answer.
  , Scenario "P24 an address left that answers twice, the client followed late"
      [given 1, Hear 1 3 200 [Say], Hear 3 3 1200 [Say], Hear 1 0 1200 [Say, Give 4], Hear 1 0 60 [Answers 1], Hear 3 1 1200 [Answers 3], Hear 2 2 200 [Say], Hear 2 0 40 [Answers 3]] (Just (Known P24))
      ["at 3 by ID 2, validated", "at 2 by ID 2, asking; 2: challenge-in-few"]
      ["at 2 by ID 2, asking; 2: challenge-in-few", "at 2 by ID 2, asking"]
    -- 9.3.2: "an endpoint MUST revert to using the last validated peer
    -- address when validation of a new peer address fails". That is 1, whose
    -- answer ngtcp2 did not look at once the client had moved on.
  , Scenario "P6b back to the address that answered after the client left it"
      [given 3, Hear 1 0 100 [Say], Hear 1 0 100 [Answers 1], Hear 3 0 100 [Say], Silent 1 True, Hear 1 3 1200 [Answers 1], Wait 3100] (Just (Known P6))
      ["at 0 by ID 0, validated", "at 0 by ID 0, validated"]
      ["at 1 by ID 0, validated, asking; 1: challenge", "at 1 by ID 0, validated, asking"]
  ]

-- | Every kind of breach that is expected of ngtcp2 does occur: were one
-- to be mended there, or the judge to miss it, this says so.
broken :: [(Rule, String, [Event])]
broken =
  [ (OneAddress, "", [given 1, Hear 3 1 1200 [Say], Hear 2 0 40 [Say]])
  , (Whereto, "to  while the client is at ", [given 1, Hear 1 1 1200 [Say], Hear 1 1 100 [Answers 1], Hear 0 2 60 [Say]])
  , (Challenges, "a challenge in  octets", [given 0, Hear 1 3 400 [Say, Give 8]])
  , (Challenges, "an answer in  octets", [given 2, Hear 1 1 400 [Say], Hear 1 3 1200 [Again 1 2], Hear 3 2 1200 [Say, Ask]])
  , (Retired, "ID  used after Retire Prior To ", [given 2, Hear 2 1 400 [Say], Hear 3 2 60 [Again 1 4], Hear 2 1 200 [Again 2 3]])
  , (Retired, "ID  used after its retirement", [given 1, Hear 0 3 40 [], Hear 3 3 60 [Say], Hear 1 2 1200 [Say], Hear 0 3 1200 [Ask]])
  , (Retired, "ID  retired in a packet to it", [given 1, Hear 1 0 40 [Say], Silent 2 True, Hear 2 3 1200 [Say], Wait 3100])
  , (Whereto, "no challenge to the address left", [given 1, Hear 2 1 400 [Say], Hear 2 1 60 [Answers 2], Wait 1100])
  , (Whereto, "a move, and no challenge there", [given 2, Hear 2 1 1200 [Say], Hear 1 0 100 [Say, Give 8], Wait 1100, Wait 2100, Hear 3 3 1200 [Give 5], Hear 2 2 400 [Say, Give 4, Give 0], Wait 1024])
  , (Retired, "ID  not retired", [given 1, Hear 1 1 100 [Ask], Hear 1 0 200 [Again 1 5]])
  , (Retired, "ID  retired again after an acknowledgement", [given 2, Hear 3 3 1200 [Give 6], Hear 0 1 1200 [Again 2 5]])
  ]

retiredToken :: Property
retiredToken = ioProperty $ do
  r <- run allRows [given 2, Hear 1 0 40 [Say], Hear 3 2 1200 [Say, Again 1 2]]
  pure (nub (rsTokens r) === [("ngtcp2", TakenRetired, 1, 0)])

breachTest :: (Rule, String, [Event]) -> TestTree
breachTest (rule, what, es) = testProperty (show rule ++ (if null what then "" else ": " ++ what)) $ once $ ioProperty $ do
  r <- run allRows es
  pure (counterexample (show (breaking r)) (or [ brRule b == rule && what `elem` ["", kind b] | ("ngtcp2", b) <- breaking r ]) .&&. sound r)

------------------------------------------------------------------------
-- Random schedules

-- | Schedules, with what must come up in at least so many of a hundred.
random :: Gen [Event] -> [(Double, String)] -> (Maybe Ending -> Property) -> Property
random gen often ok = forAllShrink gen shrinkSchedule $ \es -> ioProperty $ do
  r <- run allRows es
  let ended = maybe "agreed to the end" ending (rsEnding r)
      facts = ended : [ "compared" | ended `notElem` ["a full window", "a packet between the two's giving up"] ] ++ nub (exercised r)
      covers p = foldr (\(least, fact) -> cover least (fact `elem` facts) fact) p often
  pure (covers (ok (rsEnding r) .&&. sound r))
  where
    ending e = case e of
      Known row -> show row
      WindowFull -> "a full window"
      Between -> "a packet between the two's giving up"
      Differs _ -> "a difference"

-- | About half of what they were when written.
oftenCalm, oftenWild, oftenSteered :: [(Double, String)]
oftenCalm =
  [ (45, "validated"), (40, "two moves or more, to the end"), (35, "asked again in 1200"), (35, "moved, with another"), (35, "moved, with the same ID")
  , (15, "moved to an address that probed") ]
oftenWild =
  [ (98, "compared"), (9, "agreed to the end"), (20, "moved, with another"), (11, "moved, with the same ID"), (7, "validated"), (6, "went back during a validation")
  , (5, "asked again in 1200"), (5, "moved to an address that probed"), (2, "two moves or more, to the end"), (0.6, "failed") ]
oftenSteered =
  [ (98, "compared"), (9, "agreed to the end"), (23, "moved, with another"), (8, "moved, with the same ID"), (11, "validated"), (2.5, "went back during a validation")
  , (2, "asked again in 1200"), (1.5, "two moves or more, to the end"), (1.2, "failed") ]
  ++ [ (0.8, show row) | row <- [minBound .. maxBound :: Row] ]

-- | What of paths came up before the comparison ended, on our side.
exercised :: Result -> [String]
exercised r = concat (zipWith fact steps (drop 1 steps))
  ++ [ "two moves or more, to the end" | isNothing (rsEnding r), length [ () | (a, b) <- zip steps (drop 1 steps), moved a b ] >= 2 ]
  where
    steps = takeWhile (isNothing . spEnding) (rsSteps r)
    state = snd . spOurs
    here h = M.lookup (hIn h) (hAll h)
    moved a b = hIn (state a) /= hIn (state b) && "Hear" == take 4 (spWhat b)
    fact a b =
      [ "validated" | hIn (state a) == hIn (state b), not (valid a), valid b ]
      ++ [ "asked again in 1200" | s <- fst (spOurs b), PathChallenge _ <- sFrames s, sSize s >= 1200, sTo s `elem` small a ]
      ++ [ "failed" | hIn (state a) /= hIn (state b), spWhat b == "a timer" ]
      ++ [ "moved, with the same ID" | moved a b, idIn (state a) == idIn (state b) ]
      ++ [ "moved, with another" | moved a b, idIn (state a) /= idIn (state b) ]
      ++ [ "moved to an address that probed" | moved a b, hIn (state b) /= 0, Just x <- [M.lookup (hIn (state b)) (hAll (state a))], not (heValidated x), not (heAsking x) ]
      ++ [ "went back during a validation" | moved a b, hBack (state a) == Just (hIn (state b)), maybe False heAsking (here (state a)) ]
    valid = maybe False heValidated . here . state
    small a = [ sTo s | x <- takeWhile ((<= spAt a) . spAt) steps, s <- fst (spOurs x), PathChallenge _ <- sFrames s, sSize s < 1200 ]

------------------------------------------------------------------------
-- Stateless resets

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # If the last 16 bytes of the datagram are identical in value to a
-- # stateless reset token, the endpoint MUST enter the draining period
-- # and not send any further packets on this connection.
resetTests :: [TestTree]
resetTests =
  [ resets "ngtcp2's, of 21 octets and of 42: both drain" $ do
      small <- writtenReset (clientToken 1) (B.replicate 5 0xa5)
      large <- writtenReset (clientToken 1) (B.replicate 26 0x5a)
      pure [ (r, 1, (True, True)) | r <- [small, large] ]
  , resets "one bit of the token wrong: neither" $ do
      r <- writtenReset (clientToken 1) (B.replicate 26 0xa5)
      pure [ (B.init r <> B.singleton (B.last r + 1), 1, (False, False)), (B.take 26 r <> B.cons (B.index r 26 - 1) (B.drop 27 r), 1, (False, False)) ]
  , resets "from where that ID is not used: neither" $ do
      r <- writtenReset (clientToken 1) (B.replicate 26 0xa5)
      pure [ (r, p, (False, False)) | p <- [0, 2] ]
  , resets "the token of an ID not used: neither" $ do
      r <- writtenReset (clientToken 2) (B.replicate 26 0xa5)
      pure [(r, 1, (False, False))]
  , resets "of 20 octets: neither" $ do
      r <- writtenReset (clientToken 1) (B.replicate 5 0xa5)
      pure [(B.drop 1 r, 1, (False, False))]
  , resets "ours, as the shell makes them: both drain" (pure [ (r, 1, (True, True)) | r <- shellsResets ])
  ]
  where
    -- the client is at 1, reached by its ID 1
    resets name made = testProperty name $ once $ ioProperty $ do
      cases <- made
      got <- mapM (\(r, from, _) -> resetAfter [given 2, Hear 1 1 1200 [Say], Hear 1 1 1200 [Answers 1]] from r) cases
      pure (got === [ x | (_, _, x) <- cases ])

-- | Pinned by the shell's test "a reset's octets".
shellsResets :: [ByteString]
shellsResets =
  [ B.pack [0x71, 0xf2, 0xf3, 0xf4, 0xf5] <> clientToken 1
  , B.pack (0x41 : [0x82 .. 0x9a]) <> clientToken 1 ]

------------------------------------------------------------------------
-- For the eye

-- | Schedules of paths by how their comparison ended, with these of the
-- known differences.
surveyPaths :: Set.Set Row -> Int -> IO ()
surveyPaths rows n = forM_ [("calm", calm), ("wild", wild), ("steered", steered (map scEvents scenarios))] $ \(name, gen) -> do
  -- one schedule kept of each kind: all of them would be gigabytes
  found <- foldM (\seen i -> do
    -- as long as the tests' are: 'generate' alone stops at size 30
    es <- generate (resize (i `mod` 101) gen)
    foldl' (\m k -> M.insertWith (\_ (a, x) -> let a' = a + 1 in a' `seq` (a', if length es < length x then es else x)) k (1 :: Int, es) m) seen <$> kinds es) M.empty [1 .. n]
  putStrLn ("paths, " ++ name ++ ": " ++ show n)
  forM_ (sortOn (Down . fst . snd) (M.toList found)) $
    \(k, (c, es)) -> do
      least <- if k == "agreed to the end" then pure es else smaller k es
      putStrLn ("  " ++ show c ++ "  " ++ k ++ "\n      " ++ show least)
  where
  smaller k es = do
    less <- firstM (fmap (k `elem`) . kinds) (shrinkSchedule es)
    maybe (pure es) (smaller k) less
  firstM p xs = case xs of
    [] -> pure Nothing
    x : more -> p x >>= \yes -> if yes then pure (Just x) else firstM p more
  kinds es = do
    r <- run rows es
    let ended = maybe "agreed to the end" (filter (`notElem` ['0' .. '9']) . show) (rsEnding r)
        named = case rsEnding r of { Just (Known row) -> show row; _ -> ended }
        tokens = [ who ++ ": a token " ++ show wrong | (who, wrong, _, _) <- rsTokens r ]
        breaches who records = [ who ++ " breaks " ++ show (brRule b) ++ ": " ++ filter (`notElem` ['0' .. '9']) (brWhat b) ++ (if brGivenUp b then ", given up" else "") | b <- judge 0 1024000000 records ]
        what = named : [ "UNEXPECTED" | unexpected r /= ([], []) ] ++ Set.toList (Set.fromList (breaches "ngtcp2" (rsTheirs r) ++ breaches "ours" (rsOurs r) ++ tokens))
    _ <- evaluate (sum (map length what))
    pure what

