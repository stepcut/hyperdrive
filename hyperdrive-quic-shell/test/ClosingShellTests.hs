{-# LANGUAGE OverloadedStrings #-}
-- | Closing between two shells (docs/quic-design.md, step 2 part 4b):
-- each side's close, draining, the end three PTOs later, and the idle
-- timeout. The harness runs with a 10 ms initial RTT, so a PTO is 30 ms
-- before confirmation and 55 ms after (the peer's max_ack_delay of
-- 25 ms added). Each test checks the link's invariants ('linkOk').
module ClosingShellTests (closingShellTests) where

import qualified Data.ByteString as B
import Data.Word (Word64)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error (TransportError(..), applicationError)
import Hyperdrive.QUIC.Frame (Frame(..))
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Harness
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

closingShellTests :: TestTree
closingShellTests = testGroup "Closing between two shells (step 2, part 4b)"
  [ testProperty "the client closes after confirmation: the server drains, sends nothing" (once clientCloses)
  , testProperty "a datagram after the peer's close: its phrase reported as it was sent" (once phraseKept)
  , testProperty "the client's close read as the server's ACK is due: the ACK, sealed before it, is not sent" (once closeAsAckDue)
  , testProperty "the server closes after its first flight: Initial, Handshake and 1-RTT; the client drains on the Initial" (once serverClosesEarly)
  , testProperty "both close at once: each drains on the other's close, keeping its end" (once bothClose)
  , testProperty "silence: both end with the idle timeout, sending nothing" (once idle)
  ]

-- | Three PTOs once confirmed, after the harness's RTT samples, all 0 ns
-- (step 4: the fake clock does not move while datagrams are delivered):
-- 3 × (0 + 1 ms of granularity + 25) ms.
threePtoConfirmed :: Word64
threePtoConfirmed = 78

-- | Datagrams a side sent after the first n records.
sentSince :: Link -> End -> Int -> IO [Rec]
sentSince l e n = filter ((== e) . rFrom) . drop n <$> records l

-- | The records so far, to count from.
mark :: Link -> IO Int
mark l = length <$> records l

clientCloses :: Property
clientCloses = ioProperty $ do
  l <- start defaultSetup
  flush l
  t <- linkNow l
  n <- mark l
  inputAt l TheClient (Shutdown 0x100 "bye")
  flush l
  co <- outputsOf l TheClient
  so <- outputsOf l TheServer
  fromServer <- sentSince l TheServer n
  fromClient <- sentSince l TheClient n
  ok <- linkOk l
  pure $ counterexample (show [ (rFrom r, rTime r, rPkts r) | r <- fromClient ++ fromServer ]) $ conjoin
    [ counterexample "the client's close: one 1-RTT packet, 0x1d with its phrase"
        (closesSent co === [(ApplicationSpace, ConnectionClose 0x100 Nothing "bye")])
    , counterexample "sent once" (length fromClient === 1)
    , counterexample "the server sends nothing after it" (map rBytes fromServer === [])
    , [ u | ClosingUntil u <- co ] === [later t threePtoConfirmed]
    , [ u | DrainingUntil u <- so ] === [later t threePtoConfirmed]
    , closedWith co === [ClosedByUs (ApplicationCode 0x100) "bye"]
    , closedWith so === [ClosedByPeer (ApplicationCode 0x100) "bye"]
    , ok ]

-- | The peer's phrase is a slice of its packet's plaintext, reported when
-- draining ends: a datagram that arrives before then, into the same
-- receive buffer, leaves it as it was.
phraseKept :: Property
phraseKept = ioProperty $ do
  l <- start defaultSetup
  flush l
  inputAt l TheClient (Shutdown 0x100 "bye")
  deliverAll l TheServer
  before <- outputsOf l TheServer
  deliver l TheServer (B.replicate 1200 0xff)
  flush l
  so <- outputsOf l TheServer
  pure $ conjoin
    [ counterexample "the server drains, its end not yet reported" (length [ () | DrainingUntil _ <- before ] === 1 .&&. closedWith before === [])
    , closedWith so === [ClosedByPeer (ApplicationCode 0x100) "bye"] ]

-- | The server owes an ACK whose delay has passed when the client's
-- close arrives: the step for the datagram sends it, and the next, in
-- the same entry, drains. What was sealed first is not given to the
-- caller, who would send it from the draining state (step 4, part
-- 4d-iv: an interop run on a busy machine).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.2
-- # While otherwise identical to the closing state, an
-- # endpoint in the draining state MUST NOT send any packets.
closeAsAckDue :: Property
closeAsAckDue = ioProperty $ do
  l <- start defaultSetup
  flush l
  inputAt l TheClient (Probe 1)
  deliverAll l TheServer
  owed <- held l TheClient
  n <- mark l
  inputAt l TheClient (Shutdown 0x100 "bye")
  before <- timerAt l TheServer
  now <- linkNow l
  advance l 25
  deliverAll l TheServer
  so <- outputsOf l TheServer
  fromServer <- sentSince l TheServer n
  flush l
  ok <- linkOk l
  pure $ conjoin
    [ counterexample "the ACK waits for its delay" (owed === [])
    , counterexample "due within the 25 ms" (maybe False (\t -> t > now && t <= later now 25) before)
    , counterexample "the server drains" (length [ () | DrainingUntil _ <- so ] === 1)
    , counterexample "and sends nothing" (map rPkts fromServer === [])
    , ok ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # Under these circumstances, a server SHOULD send a CONNECTION_CLOSE
-- # frame in both Handshake and Initial packets to ensure that at least
-- # one of them is processable by the client.
serverClosesEarly :: Property
serverClosesEarly = ioProperty $ do
  l <- start defaultSetup
  deliverAll l TheServer
  _ <- held l TheClient   -- the server's flight, lost
  inputAt l TheServer (Shutdown 0x100 "bye")
  closes <- held l TheClient
  mapM_ (deliver l TheClient) closes
  co <- outputsOf l TheClient
  flush l
  so <- outputsOf l TheServer
  co' <- outputsOf l TheClient
  let converted = ConnectionClose (let TransportError a = applicationError in a) (Just 0) B.empty
  ok <- linkOk l
  pure $ conjoin
    [ counterexample "one close datagram, not padded" (map B.length closes === filter (< 1200) (map B.length closes) .&&. length closes === 1)
    , closesSent so === [ (InitialSpace, converted), (HandshakeSpace, converted)
                        , (ApplicationSpace, ConnectionClose 0x100 Nothing "bye") ]
      -- the Initial opens; the Handshake and 1-RTT packets after it are
      -- refused, the client draining
    , counterexample "the rest of the datagram dropped" (dropsOf co === [AfterClose, AfterClose])
    , counterexample "the client drains" (length [ () | DrainingUntil _ <- co ] === 1)
    , closedWith co' === [ClosedByPeer (TransportCode applicationError 0) B.empty]
    , closedWith so === [ClosedByUs (ApplicationCode 0x100) "bye"]
    , ok ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.2
-- # In this case, the draining state ends
-- # when the closing state would have ended.
bothClose :: Property
bothClose = ioProperty $ do
  l <- start defaultSetup
  flush l
  t <- linkNow l
  n <- mark l
  inputAt l TheServer (Shutdown 1 "s")
  inputAt l TheClient (Shutdown 2 "c")
  flush l
  so <- outputsOf l TheServer
  co <- outputsOf l TheClient
  fromServer <- sentSince l TheServer n
  fromClient <- sentSince l TheClient n
  ok <- linkOk l
  let ends outs = ([ u | ClosingUntil u <- outs ], [ u | DrainingUntil u <- outs ])
      end = later t threePtoConfirmed
  pure $ conjoin
    [ ends so === ([end], [end]), ends co === ([end], [end])
    , counterexample "each close sent once" ((length fromServer, length fromClient) === (1, 1))
    , closedWith so === [ClosedByUs (ApplicationCode 1) "s"]
    , closedWith co === [ClosedByUs (ApplicationCode 2) "c"]
    , ok ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.1
-- # If a max_idle_timeout is specified by either endpoint in its
-- # transport parameters (Section 18.2), the connection is silently
-- # closed and its state is discarded when it remains idle for longer
-- # than the minimum of the max_idle_timeout value advertised by both
-- # endpoints.
idle :: Property
idle = ioProperty $ do
  l <- start defaultSetup { suIdle = (1000, 2000) }
  flush l
  so <- outputsOf l TheServer
  co <- outputsOf l TheClient
  recs <- records l
  Time end <- linkNow l
  let Time lastSent = maximum (map rTime recs)
      Time begin = t0
  ok <- linkOk l
  pure $ conjoin
    [ closedWith so === [IdleTimeout], closedWith co === [IdleTimeout]
    , counterexample "no close sent" (closesSent so ++ closesSent co === [])
      -- the smaller timeout, 1 s, from the last packet either side
      -- processed or sent, which is the last datagram's time at most
    , counterexample (show (lastSent - begin, end - begin))
        (end - lastSent <= 1000000000 && end - begin >= 1000000000)
    , ok ]
