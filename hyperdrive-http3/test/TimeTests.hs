{-# LANGUAGE OverloadedStrings, PatternSynonyms #-}
-- | The HTTP/3 core (docs/quic-design.md, step 7): part 7d, the shutdown,
-- priorities, time and the budget, on the real QUIC core.
module TimeTests (timeTests) where

import Below
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.List (nub)
import Data.Maybe (fromJust)
import Data.Word (Word64)
import Hyperdrive.HTTP3.Connection
import Hyperdrive.HTTP3.Error
import Hyperdrive.HTTP3.Frame
import Hyperdrive.Priority (Priority, mkPriority)
import qualified Hyperdrive.QUIC.Application as Q
import Hyperdrive.QUIC.Application (StreamId(..))
import qualified Hyperdrive.QUIC.Frame as F
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.Varint
import Hyperdrive.Semantics.Field hiding (Fields)
import RequestTests
import Test.QuickCheck
import Test.Tasty hiding (after)
import Test.Tasty.QuickCheck (testProperty)

timeTests :: TestTree
timeTests = testGroup "The connection: shutdown, priorities, time, the budget (step 7, 7d)"
  [ testProperty "a shutdown: two GOAWAYs, and the close" $ once shutdowns
  , testProperty "a request that crosses it" $ once crossing
  , testProperty "the close waits for the client, and not for ever" $ once waits
  , testProperty "the client's GOAWAY" $ once clientsGoAway
  , testProperty "the priority that QUIC is told" $ once priorities
  , testProperty "how far ahead a PRIORITY_UPDATE may look" $ once ahead
  , testProperty "what costs, and what does not" $ once budget
  , testProperty "a head has 30 s" $ once headTimeout
  , testProperty "a stream that the client holds up" $ once heldUp
  , testGroup "slow links" [ testProperty why (once p) | (why, p) <- slowLinks ]
  ]

s0 :: StreamId
s0 = StreamId 0

-- | The frames on our control stream, after its SETTINGS: the GOAWAYs'
-- streams.
goAways :: World -> [Word64]
goAways w = go (B.drop 1 (octetsSent 3 w))
  where
    go bs | B.null bs = []
          | Header ty n rest <- readFrame newReader bs, (p, more) <- B.splitAt (fromIntegral n) rest =
              [ sid | ty == GOAWAY, Just sid <- [readId p] ] ++ go more
          | otherwise = []

biggest :: Word64
biggest = 4611686018427387900

-- | After how many milliseconds a thing that stays so is so first.
firstTime :: Word64 -> (World -> Bool) -> World -> Maybe Word64
firstTime most is w = if is (later most w) then Just (go 0 most) else Nothing
  where go a b | a == b = a
               | is (later m w) = go a m
               | otherwise = go (m + 1) b
          where m = (a + b) `div` 2

closed :: World -> Bool
closed w = outcome w /= Going

------------------------------------------------------------------------------
-- Shutdown
------------------------------------------------------------------------------

-- = https://www.rfc-editor.org/rfc/rfc9114#section-3.3
-- # When either endpoint chooses to close the HTTP/3 connection, the
-- # terminating endpoint SHOULD first send a GOAWAY frame (Section 5.2) so
-- # that both endpoints can reliably determine whether previously sent
-- # frames have been processed and gracefully complete or terminate any
-- # necessary remaining tasks.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
-- # Servers SHOULD send a GOAWAY frame when the closing of a connection is
-- # known in advance, even if the advance notice is small, so that the
-- # remote peer can know whether or not a request has been partially
-- # processed.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
-- # An endpoint that completes a graceful shutdown SHOULD use the
-- # H3_NO_ERROR error code when closing the connection.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
-- # The sender MUST NOT close the control stream, and the receiver MUST NOT
-- # request that the sender close the control stream.
shutdowns :: Property
shutdowns = conjoin
  [ counterexample "the first is for no request yet" $ let w = says [Shutdown] (start 3) in goAways w === [biggest] .&&. outcome w === Going
  , counterexample "an idle connection" $ let w = drive (says [Shutdown] (start 3)) in goAways w === [biggest, 0] .&&. outcome w === ClosedWith NoError .&&. fine w
  , counterexample "the close comes after the client has the last" $
      let w = ping (says [Shutdown] (start 3)) in goAways w === [biggest, 0] .&&. outcome w === Going .&&. outcome (ping w) === ClosedWith NoError
  , counterexample "a Send at a time, and what waited goes with the next" $
      let (c, o1) = step (Time 1000) [FromQuic (Q.PeerAllows Q.Unidirectional 3), Shutdown, FromQuic (Q.ProbeCame 1), TimedOut] (newConn tight 1)
          (_, o2) = step (Time 1000) [FromQuic (Q.Writable (StreamId 3) 1000)] c
          sent o = [ B.concat bs | ToQuic (Q.Send _ bs _) <- o ]
      in (length (sent o1), sent o2) === (1, [frame GOAWAY (encodeVarint biggest) <> frame GOAWAY (encodeVarint 0)])
  , counterexample "twice is once" $ goAways (says [Shutdown, Shutdown] (start 3)) === [biggest]
  , counterexample "with a request that runs" $
      let w = drive (says [Shutdown] (after [Last (headers get')]))
          w' = drive (says (small 0) w)
      in goAways w === [biggest, 4] .&&. outcome (later 3600000 w) === Going .&&. outcome w' === ClosedWith NoError .&&. fine w'
         .&&. sees 0 w' === Seen [Headers [(":status", "200")], Data "hello"] True [] []
  , counterexample "the response is acknowledged before the close" $
      let w = silently (says (small 0)) (drive (says [Shutdown] (after [Last (headers get')]))) in outcome w === Going .&&. outcome (ping w) === ClosedWith NoError
  , counterexample "a reserved code, now and then" $
      let w = drive (says [Shutdown] (startWith defaultConfig { configReservedCodes = 1 } 3))
      in case outcome w of { ClosedWith (ErrorCode e) -> counterexample (show e) ((e - 0x21) `mod` 0x1f == 0); o -> counterexample (show o) False } ]

crossing :: Property
crossing = conjoin
  [ counterexample "between the two it is served" $
      let w = drive (says (small 4) (ping (silently (send 4 (Last (headers get')) . says [Shutdown]) (after [Last (headers get')]))))
      in goAways w === [biggest, 8] .&&. sees 4 w === Seen [Headers [(":status", "200")], Data "hello"] True [] []
  , counterexample "one that comes with the PING's answer too" $
      let w = send 0 (Last (headers get')) (silently (says [Shutdown]) (start 3))
      in goAways w === [biggest, 4] .&&. length (hears 0 w) === 1 .&&. resets w === []
  , counterexample "another PING's answer is not it" $
      nextDeadline (fst (step (wNow (start 3)) [FromQuic (Q.ProbeCame 2)] (wHttp (says [Shutdown] (start 3))))) === nextDeadline (wHttp (says [Shutdown] (start 3)))
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.1
  -- # The server SHOULD abort its response stream with the error code
  -- # H3_REQUEST_REJECTED.
  --
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
  -- # Upon sending a GOAWAY frame, the endpoint SHOULD explicitly cancel
  -- # (see Sections 4.1.1 and 7.2.3) any requests or pushes that have
  -- # identifiers greater than or equal to the one indicated, in order to
  -- # clean up transport state for the affected streams.
  --
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
  -- # The endpoint SHOULD continue to do so as more requests or pushes
  -- # arrive.
  , counterexample "after the second it is rejected" $
      let w0 = drive (says [Shutdown] (after [Last (headers get')]))
          w = send 4 (Octets (headers post)) w0
      in hears 4 w === [] .&&. sees 4 w === Seen [] False [0x10b] [0x10b] .&&. outcome w === Going .&&. fine w
         .&&. streamsKept (wHttp w) === (1, 0) .&&. outcome (drive (says (small 0) w)) === ClosedWith NoError
  , counterexample "which costs nothing while the client may not have heard" $
      let w0 = ping (silently (says [Shutdown]) (send 0 (Last (headers get')) (startWith tight 3)))
          w = foldl' (\w' n -> send n (Last (headers get')) w') w0 { wAcks = False } [4, 8 .. 80]
      in outcome w === Going .&&. [ n | (n, 0x10b) <- resets w ] === [4, 8 .. 80]
  , counterexample "and costs when it has" $
      let w0 = drive (says [Shutdown] (send 0 (Last (headers get')) (startWith tight 3)))
          w n = foldl' (\w' i -> send i (Last (headers get')) w') w0 [4, 8 .. 4 * n]
      in outcome (w 5) === Going .&&. outcome (w 6) === ClosedWith ExcessiveLoad ]

waits :: Property
waits = conjoin
  [ counterexample "a client that says nothing: a second, and four" $
      let w = silently (says [Shutdown]) (start 3)
          quiet = w { wAcks = False }
      in firstTime 9000 ((== [biggest, 0]) . goAways) quiet === Just 1000 .&&. firstTime 9000 closed quiet === Just 5000
         .&&. nextDeadline (wHttp (later 9000 quiet)) === Nothing
  , counterexample "a TimedOut before the second is over" $
      let w = says [TimedOut] (ping' (silently (says [Shutdown]) (start 3))) in goAways w === [biggest]
  , counterexample "a quick one that loses the last: a second" $
      let w = (ping (silently (says [Shutdown]) (start 3))) { wAcks = False }
      in goAways w === [biggest, 0] .&&. firstTime 9000 closed w === Just 1000
  , counterexample "a slow one: four times what the PING took" $
      let w = (ping (later 499 (silently (says [Shutdown]) (start 3)))) { wAcks = False }
      in goAways w === [biggest, 0] .&&. firstTime 9000 closed w === Just 2000
  , counterexample "counted from the end of the last request" $
      let w0 = (ping (silently (says [Shutdown]) (after [Last (headers get')]))) { wAcks = False }
          w = says [Respond s0 ok, Abort s0, HandlerDone s0] (later 20000 w0)
      in goAways w0 === [biggest, 4] .&&. outcome w === Going .&&. firstTime 9000 closed w === Just 1000
  , counterexample "a client that allows no control stream" $
      let w = ping (says [Shutdown] (start 0)) in actions w === [Q.Ping 1] .&&. firstTime 9000 closed w === Just 1000
  , counterexample "the packet with the last is lost: it is sent again, and waited for" $
      let w = ping (silently (says [Shutdown]) (start 3))
          lost = last (packets w)
          -- the client has the later ones
          w' = gap lost (ping (ping (ping w { wAcks = False })))
      in goAways w === [biggest, 0] .&&. outcome w' === Going .&&. counterexample "again" (length (packets w') > length (packets w))
         .&&. outcome (ping w' { wAcks = True }) === ClosedWith NoError
  , counterexample "and one that allows it then" $
      let w = allow 3 (ping (says [Shutdown] (start 0))) in goAways w === [biggest, 0] .&&. outcome (drive w) === ClosedWith NoError .&&. fine w ]
  where
    -- a millisecond goes by
    ping' w = (ping w { wAcks = False }) { wAcks = wAcks w }
    packets w = [ n | (n, fs) <- packetsOf w, or [ True | F.Stream 3 _ _ _ <- fs ] ]
    gap n w = let top = maximum (map fst (packetsOf w)) in frames [F.Ack top 0 [(n + 1, top), (0, n - 1)] Nothing] w

clientsGoAway :: Property
clientsGoAway = conjoin
  [ counterexample "without requests" $ let w = drive (away (start 3)) in goAways w === [biggest, 0] .&&. outcome w === ClosedWith NoError
  , counterexample "its requests are served first" $
      let w = drive (away (after [Last (headers get')])); w' = drive (says (small 0) w)
      in goAways w === [] .&&. goAways w' === [biggest, 4] .&&. outcome w' === ClosedWith NoError
         .&&. sees 0 w' === Seen [Headers [(":status", "200")], Data "hello"] True [] [] ]
  where away = control (frame GOAWAY (encodeVarint 0))

-- | A control stream of the client's, and these frames after its SETTINGS.
control :: ByteString -> World -> World
control bs = send 2 (Octets (B.cons 0 (settingsFrame []) <> bs))

------------------------------------------------------------------------------
-- Priorities
------------------------------------------------------------------------------

update :: Word64 -> ByteString -> ByteString
update sid value = frame PRIORITY_UPDATE_REQUEST (encodeVarint sid <> value)

-- = https://www.rfc-editor.org/rfc/rfc9218#section-10
-- # It is RECOMMENDED that, when possible, servers respect the incremental
-- # parameter (Section 4.2).
priorities :: Property
priorities = conjoin
  [ counterexample why ([ p | Q.Prioritise (StreamId n) p <- actions w, n == sid ] === expected .&&. fine w .&&. outcome w === Going .&&. timerFaults (wHttp w) === [])
  | (why, sid, w, expected) <- rows ]
  where
    u n i = fromJust (mkPriority n i) :: Priority
    with v = headers (get' ++ [("priority", v)])
    respond v = says [Respond s0 ok { respFields = fieldsOf [("priority", v)] }]
    begun = control "" (start 3)
    more bs = send 2 (Octets bs)
    long = [Respond s0 ok, WriteBody s0 (B.replicate 200000 7), EndBody s0 emptyFields, HandlerDone s0]
    rows =
      [ ("no signal: side by side", 0, after [Last (headers get')], [u 3 True])
      , ("a field", 0, after [Last (with "u=1")], [u 1 False])
      , ("a field that says the default, which QUIC has", 0, after [Last (with "u=3")], [])
      , ("one that cannot be read is none", 0, after [Last (with "u=")], [u 3 True])
      , ("after a signal, the default", 4, send 4 (Last (headers get')) (after [Last (with "u=1")]), [])
      , ("without one, as at first", 4, send 4 (Last (headers get')) (after [Last (headers get')]), [u 3 True])
      , ("an update before the request", 0, send 0 (Last (headers get')) (more (update 0 "u=5,i") begun), [u 5 True])
      , ("the latest of two", 0, send 0 (Last (headers get')) (more (update 0 "u=5" <> update 0 "u=6") begun), [u 6 False])
      , ("it goes over the field", 0, send 0 (Last (with "u=1")) (more (update 0 "u=5") begun), [u 5 False])
      , ("one within the head", 0, send 0 (Last (B.drop 3 (headers get'))) (more (update 0 "u=5") (send 0 (Octets (B.take 3 (headers get'))) begun)), [u 5 False])
      , ("an update is a signal, for others too", 4, send 4 (Last (headers get')) (more (update 0 "u=5") begun), [])
      , ("an update after the request", 0, more (update 0 "u=5") (send 0 (Last (with "u=1")) begun), [u 1 False, u 5 False])
      , ("which leaves out what it does not say", 0, more (update 0 "u=5") (send 0 (Last (with "u=1,i")) begun), [u 1 True, u 5 False])
      , ("when the handler has returned", 0, silently (more (update 0 "u=0") . says long) (send 0 (Last (with "u=1")) begun), [u 1 False, u 0 False])
      , ("the server's over the client's", 0, respond "u=6" (after [Last (with "u=1,i")]), [u 1 True, u 6 True])
      , ("and over the client's next", 0, more (update 0 "u=2,i") (respond "u=6" (send 0 (Last (with "u=1")) begun)), [u 1 False, u 6 False, u 6 True])
      , ("the server's that cannot be read", 0, respond "u=" (after [Last (with "u=1")]), [u 1 False])
      , ("through a proxy a field counts for nothing", 0, after [Last (headers (get' ++ [("priority", "u=1"), ("via", "1.1 p")]))], [u 3 True])
      , ("nor does that of a later request", 4, send 4 (Last (with "u=1")) (after [Last (headers (get' ++ [("x-forwarded-for", "::1")]))]), [u 3 True])
      , ("but an update does", 0, more (update 0 "u=1") (send 0 (Last (headers (get' ++ [("forwarded", "for=x")]))) begun), [u 3 True, u 1 False])
      , ("nothing for what was broken off", 0, says [Respond s0 ok { respFields = fieldsOf [("priority", "u=6")] }, Abort s0] (after [Last (with "u=1")]), [u 1 False])
      , ("nothing after the end", 0, more (update 0 "u=0") (drive (says (small 0) (send 0 (Last (with "u=1")) begun))), [u 1 False])
      , ("before its Send", 0, says (small 0) (after [Last (with "u=1")]), [u 1 False]) ]

-- = https://www.rfc-editor.org/rfc/rfc9218#section-7.2
-- # If a server receives a PRIORITY_UPDATE (type=0xF0700) with a stream ID
-- # that is beyond the stream limits, this SHOULD be treated as a connection
-- # error of type H3_ID_ERROR.
ahead :: Property
ahead = conjoin
  [ counterexample "the client may open 100" $ outcome (says' 396 (start 3)) === Going
  , counterexample "not 101" $ outcome (says' 400 (start 3)) === ClosedWith IdError
  , counterexample "one more for each that is over" $ outcome (says' 400 done) === Going .&&. outcome (says' 404 done) === ClosedWith IdError
  , counterexample "what is kept goes with the stream, if its head never comes" $
      let w = send 0 Cut (send 2 (Octets (update 0 "u=1")) (send 0 (Octets "\x01") (control "" (start 3)))) in timerFaults (wHttp w) === [] ]
  where
    says' sid = control (update sid "u=1")
    done = drive (says (small 0) (after [Last (headers get')]))

------------------------------------------------------------------------------
-- The budget
------------------------------------------------------------------------------

-- | Five, and no more with time.
tight :: Config
tight = defaultConfig { configReservedCodes = 0, configBudgetBurst = 5, configBudgetRate = 0 }

-- | Each thing five times, and once more.
budget :: Property
budget = conjoin $
  [ counterexample why (outcome (times 5 f w) === Going .&&. outcome (times 6 f w) === ClosedWith ExcessiveLoad .&&. fine (times 6 f w)) | (why, w, f) <- costs ] ++
  [ counterexample why (outcome (times 20 f w) === Going .&&. fine (times 20 f w)) | (why, w, f) <- free ] ++
  [ counterexample "the usual: a burst of 1,000" $ outcome (times 1000 empty (open usual)) === Going .&&. outcome (times 1001 empty (open usual)) === ClosedWith ExcessiveLoad
  , counterexample "and 100 a second" $
      let spent = later 1000 (times 1000 empty (open refilling)) in outcome (times 200 empty spent) === Going .&&. outcome (times 230 empty spent) === ClosedWith ExcessiveLoad
  , counterexample "but never more than the burst" $ outcome (times 1200 empty (later 60000 (open refilling))) === ClosedWith ExcessiveLoad ]
  where
    times n f w = foldl' (\w' i -> f i w') w [0 .. n - 1 :: Word64]
    usual = defaultConfig { configReservedCodes = 0, configBudgetRate = 0 }
    refilling = defaultConfig { configReservedCodes = 0 }
    t = startWith tight 3
    open config = send 0 (Octets (headers post)) (startWith config 3)
    empty _ = send 0 (Octets (body 0))
    requests what i = send (4 * i) what
    done i = says [HandlerDone (StreamId (4 * i))]
    ctl = control "" t
    more bs = send 2 (Octets bs)
    costs =
      [ ("a request refused", t, requests (Last (headers (post ++ [("expect", "x")]))))
      , ("one that is too large", t, requests (Octets (frameHeader HEADERS 40000)))
      , ("a malformed one", t, requests (Last (headers (take 3 post))))
      , ("malformed trailers", t, \i -> done i . requests (Last (headers post <> headers [(":path", "/")])) i)
      , ("one without a head", t, requests End)
      , ("one shorter than it said", t, \i -> done i . requests (Last (headers (post ++ [("content-length", "3")]) <> body 2)) i)
      , ("one longer", t, \i -> done i . requests (Last (headers (post ++ [("content-length", "3")]) <> body 4)) i)
      , ("the client's reset", t, \i -> done i . requests Cut i . requests (Octets (headers post)) i)
      , ("before the head", t, \i -> requests Cut i . requests (Octets "\x01") i)
      , ("its stop", t, \i -> done i . requests Halt i . requests (Last (headers post)) i)
      , ("a reset within the response", t, \i -> done i . requests Cut i . says [Respond (StreamId (4 * i)) ok] . requests (Octets (headers post)) i)
      , ("an empty DATA frame", open tight, empty)
      , ("an update that changes nothing", send 0 (Octets (headers (post ++ [("priority", "u=1")]))) ctl, \_ -> more (update 0 "u=1"))
      , ("the same, of a stream to come", send 2 (Octets (update 0 "u=1")) ctl, \_ -> more (update 0 "u=1"))
      , ("one that cannot be read", ctl, \_ -> more (update 0 "u="))
      , ("one for a stream that is over", drive (says (small 0) (send 0 (Last (headers get')) ctl)), \i -> more (update 0 ("u=" <> digit i)))
      , ("one for a response that was reset", says [Respond s0 ok, Abort s0] (send 0 (Last (headers get')) ctl), \i -> more (update 0 ("u=" <> digit i)))
      , ("MAX_PUSH_ID again", more (frame MAX_PUSH_ID "\x05") ctl, \_ -> more (frame MAX_PUSH_ID "\x05"))
      , ("GOAWAY again", more (frame GOAWAY "\x05") (open' ctl), \_ -> more (frame GOAWAY "\x05"))
      , ("a stream that ends before its type", t, \i -> send (4 * i + 2) End)
      , ("or is reset", t, \i -> send (4 * i + 2) Cut) ]
    open' = send 0 (Octets (headers post))
    free =
      [ ("requests that are served", t, \i -> says (small (4 * i)) . requests (Last (headers get')) i)
      , ("a handler that fails", t, \i -> says [Respond (StreamId (4 * i)) ok, HandlerDone (StreamId (4 * i))] . requests (Last (headers get')) i)
      , ("the reset that answers our stop", t, \i -> requests Cut i . says (small (4 * i)) . requests (Octets (headers post)) i)
      , ("a reset when the response is whole", t, \i -> done i . requests Cut i . says (take 3 (small (4 * i))) . requests (Octets (headers post)) i)
      , ("a stop then", t, \i -> done i . silently (requests Halt i . says (take 3 (small (4 * i)))) . requests (Last (headers post)) i)
      , ("unknown frames", open tight, \_ -> send 0 (Octets (frame grease "")))
      , ("on the control stream", ctl, \_ -> more (frame grease ""))
      , ("unknown streams", t, \i -> send (4 * i + 2) (Last "\x21"))
      , ("updates that change something", open' ctl, \i -> more (update 0 ("u=" <> digit (i `mod` 2))))
      , ("a larger MAX_PUSH_ID", ctl, \i -> more (frame MAX_PUSH_ID (encodeVarint i)))
      , ("content", open tight, \_ -> send 0 (Octets (body 1))) ]
    digit i = B.singleton (0x30 + fromIntegral i)

------------------------------------------------------------------------------
-- Time
------------------------------------------------------------------------------

headTimeout :: Property
headTimeout = conjoin
  [ counterexample "none at all" $ goes (after [Octets ""]) .&&. goes (after [Octets "\x21"])
  , counterexample "some, and more later: the time is in all" $
      let w = send 0 (Octets "\x40") (later 20000 (after [Octets "\x01"])) in firstTime 20000 (isReset 0) w === Just 9998
  , counterexample "each for itself" $
      let w = send 4 (Octets "\x01") (later 10000 (after [Octets "\x01"]))
          w' = later 20000 w
      in (isReset 0 w', isReset 4 w') === (True, False) .&&. isReset 4 (later 10000 w')
  , counterexample "not once it is whole" $ outcome w1 === Going .&&. resets w1 === [] .&&. nextDeadline (wHttp w1) === Nothing
  , counterexample "nothing is left" $ streamsKept (wHttp (later 31000 (after [Octets "\x01"]))) === (0, 0)
  , counterexample "a request that comes with the deadline is served" $
      let w = after [Octets "\x01"]
          d = fromJust (nextDeadline (wHttp w))
          (_, outs) = step d [TimedOut, FromQuic (Q.Arrived s0 (B.drop 1 (headers get')) True)] (wHttp w)
      in length [ () | NewRequest _ _ <- outs ] === 1 ]
  where
    isReset n w = (n, 0x10b) `elem` resets w
    goes w = firstTime 31000 (isReset 0) w === Just 30000 .&&. stops (later 30000 w) === [(0, 0x10b)] .&&. fine (later 30000 w)
    w1 = later 3600000 (after [Octets (headers post)])

heldUp :: Property
heldUp = conjoin
  [ counterexample "a handler that says nothing for an hour" $ alive 3600000 (after [Last (headers get')])
  , counterexample "and one within its response, once the client has it" $ alive 3600000 (drive (says [Respond s0 ok, WriteBody s0 "x"] (after [Last (headers get')])))
  , counterexample "a response that the client does not take: 5 s" $ gone' 5000 (quiet [Respond s0 ok, WriteBody s0 "x"] (after [Last (headers get')]))
  , counterexample "its end alone" $ gone' 5000 (quiet [EndBody s0 emptyFields] (drive (says [Respond s0 ok] (after [Last (headers get')]))))
  , counterexample "one whose handler has returned" $
      let w = quiet (small 0) (after [Last (headers get')])
      in between 5000 5800 (firstTime 9000 ((== [(0, 0x10c)]) . nub . resets) w) .&&. hears 0 (later 9000 w) === [Began "Method \"GET\"" False] .&&. streamsKept (wHttp (later 9000 w)) === (0, 0) .&&. fine (later 9000 w)
  , counterexample "content that does not come" $ gone' 5000 (says [WantContent s0] (after [Octets (headers post)]))
  , counterexample "it came, and the handler is busy" $ alive 3600000 (send 0 (Octets (body 5)) (says [WantContent s0] (after [Octets (headers post)])))
  , counterexample "it is there, and the handler has not seen it yet" $ alive 3600000 (says [WantContent s0] (after [Octets (headers post <> body 5)]))
  , counterexample "the request has ended" $ alive 3600000 (send 0 End (says [WantContent s0] (after [Octets (headers post)])))
  , counterexample "a 100 that was sent: the client is to go on" $ gone' 5000 (drive' (says [WantContent s0] (after [Octets (headers (post ++ [("expect", "100-continue")]))])))
  , counterexample "one that is not sent, as the response has begun: it is to go on too" $
      gone' 5000 (drive' (says [Respond s0 ok, WantContent s0] (after [Octets (headers (post ++ [("expect", "100-continue")]))])))
  , counterexample "300 octets a second are enough" $
      let w = foldl' (\w' _ -> later 1000 (says [Consumed s0 300, WantContent s0] (send 0 (Octets (body 300)) w'))) (says [WantContent s0] (after [Octets (headers post)])) [1 .. 60 :: Int]
      in outcome w === Going .&&. resets w === []
  , counterexample "octets that are acknowledged count" $
      let w0 = says [Respond s0 ok] (after [Last (headers get')])
          w = foldl' (\w' _ -> (later 990 (silently (says [WriteBody s0 (B.replicate 300 7)]) (ping w'))) { wAcks = True }) w0 [1 .. 60 :: Int]
      in resets w === [] .&&. timerFaults (wHttp w) === []
  , counterexample "what moved in the step in which the time was up counts" $
      let w = says [WantContent s0] (after [Octets (headers post)])
          -- the time at which it goes, if nothing comes
          up c = let d = fromJust (nextDeadline c); (c', o) = step d [TimedOut] c in if null (gone o) then up c' else (d, c)
          (at, before) = up (wHttp w)
          gone o = [ r | RequestAborted _ r <- o ]
      in gone (snd (step at [TimedOut, FromQuic (Q.Arrived s0 (body 300) False)] before)) === []
  , counterexample "octets that we keep, as QUIC is full, and the client has all the others" $
      let at = wNow (start 3)
          (c, outs) = step at [Respond s0 ok, WriteBody s0 (B.replicate 100000 7)] (wHttp (after [Last (headers get')]))
          acked = sum [ B.length b | ToQuic (Q.Send _ bs _) <- outs, b <- bs ]
          (c', _) = step at [FromQuic (Q.Acknowledged s0 acked)] c
                -- each deadline met, until there is none
          goes n x = case nextDeadline x of
            Just d | n > (0 :: Int) -> let (x', o) = step d [TimedOut] x in or [ True | RequestAborted _ StreamTimedOut <- o ] || goes (n - 1) x'
            _ -> False
      in counterexample (show acked) (acked < 100000 && acked > 0) .&&. goes 20 c'
  , counterexample "TimedOut before the time does nothing" $ let (c, outs) = step (wNow (start 3)) [TimedOut] (wHttp (after [Octets "\x01"])) in (length outs, streamsKept c) === (0, (1, 0))
  , counterexample "a connection without requests has no time" $ nextDeadline (wHttp (drive (says (small 0) (after [Last (headers get')])))) === Nothing ]
  where
    between a b t = counterexample (show t) (maybe False (\x -> x >= a && x <= b) t)
    quiet inputs w = says inputs w { wAcks = False }
    drive' = ping
    alive ms w = outcome (later ms w) === Going .&&. resets (later ms w) === [] .&&. fine w
    gone' ms w = let w' = later 9000 w in
      -- what the request's octets brought with them comes on top
      between ms (ms + 800) (firstTime 9000 ((/= []) . resets) w) .&&. nub (resets w') === [(0, 0x10c)] .&&. [ r | Aborted r <- hears 0 w' ] === [StreamTimedOut] .&&. fine w'

-- | 56 kbit/s are 7,000 octets a second, and carry 29 that wait.
slowLinks :: [(String, Property)]
slowLinks =
  [ ( "a small response behind a large one that the client takes at 32 KB/s",
      let l = overLink 32000 120000 endless (\_ w -> w) () $
                says [Respond (StreamId 4) ok, WriteBody (StreamId 4) "small", EndBody (StreamId 4) emptyFields] $ says [Respond s0 ok, WriteBody s0 piece] $
                  send 4 (Last (headers (get' ++ [("priority", "u=5")]))) (send 0 (Last (headers (get' ++ [("priority", "u=0")]))) slow)
      in resets' l === [] .&&. lDone l === [] )
  , ( "100 images at 56 kbit/s, whose handlers have returned",
      let l = overLink 7000 400000 idle (\_ w -> w) () (images [0, 4 .. 396] slow)
      in resets' l === [] .&&. length (nub (lDone l)) === 100 )
  , ( "30 of them beside 40 handlers that wait: all arrive, and some of the 40 go",
      let l = overLink 7000 120000 idle (\_ w -> w) () (images [160, 164 .. 276] (waiting [0, 4 .. 156] slow))
      in counterexample (show (lResets l)) $ filter (>= 160) (resets' l) === [] .&&. length (nub (filter (>= 160) (lDone l))) === 30
         .&&. length [ () | (t, _) <- lResets l, t < 20000 ] <= 12 )
  , ( "100 responses that do not fit in QUIC: each draws for itself",
      let l = overLink 7000 60000 idle (\_ w -> w) () (foldl' (\w n -> says (whole n 300000) (send n (Last (headers get')) w)) slow [0, 4 .. 396])
      in counterexample (show (lResets l)) $ length (nub (resets' l)) >= 60 .&&. length (nub (resets' l)) < 100 )
  , ( "an octet a second on each of 100: all go",
      let drip t w | t `mod` 1040 == 0 = foldl' (\w' n -> send n (Octets (body 1)) w') w [0, 4 .. 396]
                   | otherwise = w
          l = overLink 100000 9000 reads' drip () (waiting [0, 4 .. 396] slow)
      in length (nub (resets' l)) === 100 ) ]
  where
    slow = (start 3) { wAcks = False }
    resets' l = map snd (lResets l)
    piece = B.replicate 16384 7
    idle s _ = (s, [])
    endless s o = case o of { Writable sid | sid == s0 -> (s, [WriteBody sid piece]); _ -> (s, []) }
    reads' s o = case o of { Content sid d -> (s, [Consumed sid (B.length d), WantContent sid]); _ -> (s, []) }
    whole n size = let sid = StreamId n in [Respond sid ok, WriteBody sid (B.replicate size 7), EndBody sid emptyFields, HandlerDone sid]
    images ns w = foldl' (\w' n -> says (whole n 15000) (send n (Last (headers get')) w')) w ns
    waiting ns w = foldl' (\w' n -> says [WantContent (StreamId n)] (send n (Octets (headers post)) w')) w ns
