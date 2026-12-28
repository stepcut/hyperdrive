{-# LANGUAGE OverloadedStrings #-}
-- | The handshake and closing against aioquic 1.3.0 over loopback UDP
-- (docs/quic-design.md, "Part 3.4" and "Part 4c", with their changes
-- after Fable's reviews): the differential test of the TLS key handoff,
-- and of our CONNECTION_CLOSE, draining and idle timeout. Every earlier
-- test runs our client against our server, so a mistake both of our
-- sides share passes there; aioquic's TLS and QUIC are its own.
-- Streams (part 3d-iii): 3d-i's application above our connection,
-- against aioquic's echo and its client, both directions held to the
-- limits each side sent.
--
-- Run by scripts/interop-aioquic, or the flake check interop-aioquic;
-- needs AIOQUIC_PEER and a python3 with aioquic.
module Main (main) where

import App
import qualified Data.Bits as Bits
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (intToDigit)
import Data.IORef
import qualified Data.Map.Strict as M
import Data.List (nub, sort, (\\))
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Word (Word64, Word8)
import Control.Monad (forM_, unless, when)
import Driver
import GHC.Clock (getMonotonicTimeNSec)
import Harness (Pkt(..))
import StreamCheck
import Hyperdrive.QUIC.Connection (Conn, connCredit, connHeld, connPathMtu, connSendStop, connRecovery, connDiscarded, connBuffered, connKeys, connMentions, connOurId, connPeerParameters, connSpace, connState)
import Hyperdrive.QUIC.Congestion (SendStop(..))
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error (TransportError(..))
import Hyperdrive.QUIC.Frame (Frame(..))
import qualified Hyperdrive.QUIC.Frame as F
import Hyperdrive.QUIC.Packet (Discard(..), Packet(..), PacketType(..), Parsed(..), parseDatagram)
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.PathMtu (PathMtu(..))
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Shell (shellConn, wipedAtFree)
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters (Role(..), TransportParameters(..))
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck

suites :: [String]
suites = ["TLS_AES_128_GCM_SHA256", "TLS_AES_256_GCM_SHA384", "TLS_CHACHA20_POLY1305_SHA256"]

main :: IO ()
main = defaultMain $ testGroup "Interop with aioquic (docs/quic-design.md, parts 3.4, 4c, 6, 3d-iii, 4d-iv, 4e-iii and 5e-i)"
  [ testGroup "aioquic's client to our server"
      ([ testProperty s (once (ioProperty (toOurServer s))) | s <- suites ]
       ++ [ testProperty "a 5-certificate chain past 3 x 1200 (run 2)" (once (ioProperty chain)) ])
  , testGroup "our client to aioquic's server"
      ([ testProperty s (once (ioProperty (toTheirServer s False))) | s <- suites ]
       ++ [ testProperty "after aioquic's Retry (run 4)" (once (ioProperty (toTheirServer "TLS_AES_128_GCM_SHA256" True)))
          , testProperty "no common ALPN: aioquic's close in an Initial (run 5)" (once (ioProperty noAlpn)) ])
  , testGroup "closing (part 4c)"
      [ testProperty "our server closes once confirmed: 0x1d in 1-RTT (run 6)" (once (ioProperty serverCloses))
      , testProperty "our client closes mid-handshake: 0x1c in Handshake, answered (run 7)" (once (ioProperty clientClosesMid))
      , testProperty "our client closes at once: an Initial padded to 1200 (run 7b)" (once (ioProperty clientClosesAtOnce))
      , testProperty "our server refuses aioquic's ALPN: 0x0178 in an Initial (run 8)" (once (ioProperty refusesAlpn))
      , testProperty "idle, ours the larger: both end on their own (run 9)" (once (ioProperty idleOursLarger))
      , testProperty "idle, ours the smaller: aioquic takes ours (run 10)" (once (ioProperty idleOursSmaller)) ]
    , testGroup "Key update (part 6)"
      [ testProperty "aioquic's client updates three times: our server answers each (run 11)" (once (ioProperty theirUpdates))
      , testProperty "our client updates (limit 16) against aioquic's server (run 12)" (once (ioProperty ourUpdates)) ]
  , testGroup "Streams (step 3, part 3d-iii)"
      [ testProperty "aioquic's client, 4 x 128 KiB, to our echo: every octet back, both sides' raises, all freed (run 13)" (once (ioProperty theirStreams))
      , testProperty "our client, 4 x 128 KiB, to aioquic's echo: our BLOCKED frames and its raises, every octet back (run 14)" (once (ioProperty ourStreams))
      , testProperty "aioquic's client resets one stream and stops another: the codes, our answers (run 15)" (once (ioProperty theirResets))
      , testProperty "our client resets one stream and stops another: the codes, aioquic's answers (run 16)" (once (ioProperty ourResets))
      , testProperty "150 streams from aioquic's client against our 100: STREAMS_BLOCKED, our MAX_STREAMS, all back (run 17)" (once (ioProperty manyStreams))
      , testProperty "aioquic's client resets a stream after its fin was delivered: our application is not told (R15, run 18)" (once (ioProperty resetAfterFin)) ]
  , testGroup "Streams with datagrams dropped each way (step 4, part 4d-iv)"
      [ testProperty "aioquic's client, 4 x 128 KiB, to our echo: all recovered, every octet back (run 19)" (once (ioProperty theirStreamsDropped))
      , testProperty "our client, 4 x 128 KiB, to aioquic's echo: all recovered, every octet back (run 20)" (once (ioProperty ourStreamsDropped))
      , testProperty "aioquic's client resets one stream and stops another: the codes all the same (run 21)" (once (ioProperty theirResetsDropped))
      , testProperty "our client resets one stream and stops another: the codes all the same (run 22)" (once (ioProperty ourResetsDropped)) ]
  , testGroup "Path MTU probes (step 4, part 4e-iii)"
      [ testProperty "our client, 4 x 128 KiB, to aioquic's echo: 1472 found, and received (run 23)" (once (ioProperty ourStreamsProbed)) ]
  , testGroup "Retry, connection IDs and addresses (step 5, part 5e-i)"
      [ testProperty "our server's Retry, taken by aioquic's client; then the chain at once (run 24)" (once (ioProperty ourRetry))
      , testProperty "aioquic's client changes the ID it sends to, three times (run 25)" (once (ioProperty theirIdChanges))
      , testProperty "aioquic's client from another port, as behind a NAT: challenged, followed (run 26)" (once (ioProperty theirRebinding))
      , testProperty "aioquic's client moves to another host, and back, each time to another ID (run 27)" (once (ioProperty theirMigration))
      , testProperty "our client behind a NAT that forgets it: aioquic's challenge answered (run 28)" (once (ioProperty ourRebinding))
      , testProperty "aioquic's server changes the ID it sends to, three times (run 29)" (once (ioProperty theirServerIdChanges)) ]
  ]

hex :: B.ByteString -> String
hex = concatMap (\b -> [digit (b `div` 16), digit (b `mod` 16)]) . B.unpack
  where
    digit :: Word8 -> Char
    digit = intToDigit . fromIntegral

-- | The report's value, for a counterexample.
says :: M.Map String String -> String -> String -> Property
says rep k v = counterexample ("aioquic's " ++ k) (M.lookup k rep === Just v)

-- | Drops allowed in every run against aioquic: the zero octets it
-- appends as padding (review E2), and anything at a level whose keys
-- are gone, after one of its PTO re-sends (review C3).
allowedDrop :: DropReason -> Bool
allowedDrop r = r `elem` [Unparseable FixedBitZero, KeysDiscarded]

-- | Q13's parameters, as aioquic decoded them (review C5).
q13Decoded :: M.Map String String -> Property
q13Decoded rep = conjoin
  [ says rep "param.max_idle_timeout" "30000"
  , says rep "param.initial_max_data" "1048576"
  , says rep "param.initial_max_stream_data_bidi_remote" "1048576"
  , says rep "param.initial_max_stream_data_uni" "4096"
  , says rep "param.initial_max_streams_bidi" "100"
  , says rep "param.initial_max_streams_uni" "8" ]

-- | What every run checks on our side: the drops, beyond the ones every
-- run allows and the run's own (part 4c review E2); Closed and
-- ConnClosed once, last of all; no key left.
common :: [DropReason] -> Int -> [Output] -> Property
common more live outs = conjoin
  [ counterexample "only the drops allowed" (filter (\d -> not (allowedDrop d || d `elem` more)) [ d | Dropped d <- outs ] === [])
  , counterexample "Closed and ConnClosed once each, last"
      (length (filter isEnd outs) === 2 .&&. all isEnd (drop (length outs - 2) outs))
  , counterexample "no key left after Shutdown" (live === 0) ]
  where
    isEnd o = case o of
      Closed _ -> True
      ToEndpoint ConnClosed -> True
      _ -> False

------------------------------------------------------------------------
-- Closing, as every run sees it

-- | The datagrams of ours that carry our close.
ourCloses :: [Dgram] -> [Dgram]
ourCloses ds = [ d | d <- ds, dWay d == Out, any isClose (concat [ fromMaybe [] (pkFrames p) | p <- dPkts d ]) ]

isClose :: Frame -> Bool
isClose f = case f of
  ConnectionClose {} -> True
  _ -> False

-- | Each close packet: its level and its CONNECTION_CLOSE frames.
closeFrames :: Dgram -> [(Level, [Frame])]
closeFrames d = [ (pkLevel p, filter isClose (fromMaybe [] (pkFrames p))) | p <- dPkts d ]

-- | aioquic closed: we drain from the datagram carrying its close, send
-- nothing after it, end with its close, and pass through Draining.
drained :: Duration -> CloseCode -> [Dgram] -> [Output] -> [State] -> Property
drained threePto code ds outs states =
  case [ d | d <- ds, dWay d == In, any (any isClose . fromMaybe [] . pkFrames) (dPkts d) ] of
    carrier : _ -> conjoin
      [ counterexample "draining ends three PTOs after aioquic's close"
          ([ t | DrainingUntil t _ <- outs ] === [addDuration (dTime carrier) threePto])
      , counterexample "nothing of ours after it"
          ([ B.length (dBytes d) | d <- ds, dWay d == Out, dEntry d >= dEntry carrier ] === [])
      , counterexample "aioquic's close" ([ c | Closed (ClosedByPeer c _) <- outs ] === [code])
      , counterexample ("draining, then the end: " ++ show states) (endsWith Draining states) ]
    [] -> counterexample "no close from aioquic" False

-- | The states end with the given one (repeated, perhaps), then Ended.
endsWith :: State -> [State] -> Bool
endsWith st states = case reverse states of
  Ended : rest -> case dropWhile (== Ended) rest of
    s' : _ -> s' == st
    [] -> False
  _ -> False

-- | Our close: what it holds, and how many times it went, all copies the
-- same octets.
closeSent :: [Dgram] -> ([(Level, [Frame])], Int, Bool, Int)
closeSent ds = case ourCloses ds of
  c : cs -> (closeFrames c, 1 + length cs, all ((== dBytes c) . dBytes) cs, B.length (dBytes c))
  [] -> ([], 0, True, 0)

-- | The closing state's answers (part 4c review E1, C2): the packets of
-- aioquic's we opened after our close, counted one by one, and a send
-- after the 1st, 2nd, 4th, 8th, ...; how many, and the sends expected.
answersExpected :: [Dgram] -> (Int, Int)
answersExpected ds = case ourCloses ds of
  c : _ ->
    let counted = length [ () | d <- ds, dWay d == In, dEntry d > dEntry c, p <- dPkts d, isJust (pkFrames p) ]
    in (counted, 1 + length [ n | n <- [1 .. counted], (n Bits..&. (n - 1)) == 0 ])
  [] -> (0, 0)

-- | From aioquic's transcript: it sent nothing after our first close
-- reached it (part 4c review G3). Our datagrams reach it in order, so
-- that close is its receipt numbered by how many we sent before it.
quietAfterOurClose :: Run -> [Dgram] -> IO Property
quietAfterOurClose r ds = do
  t <- readFile (runLogDir r ++ "/transcript.txt")
  let events = [ (w !! 3, w !! 4) | l <- lines t, let w = words l, length w >= 5 ]
      before = length [ () | d <- ds, dWay d == Out, Just c <- [firstClose], dEntry d < dEntry c ]
      firstClose = case ourCloses ds of
        c : _ -> Just c
        [] -> Nothing
      afterIt = drop 1 (dropUntilRecv before events)
  pure $ counterexample ("aioquic's transcript: " ++ show events)
    (counterexample "aioquic sent after our close reached it" ([ e | e@("send", _) <- afterIt ] === []))
  where
    dropUntilRecv n es = case es of
      [] -> []
      e@("recv", _) : rest | n == (0 :: Int) -> e : rest
                           | otherwise -> dropUntilRecv (n - 1) rest
      _ : rest -> dropUntilRecv n rest

-- | The run's log directory and aioquic's report with any failure (so
-- that a rare one carries its cause in the test output: Fable's review
-- of the 3d-iii fixes), and the driver's problems.
withLogs :: Run -> M.Map String String -> [String] -> Property -> Property
withLogs r rep problems p = counterexample ("logs: " ++ runLogDir r) $
  counterexample ("aioquic's report: " ++ show (M.toList (M.filterWithKey (\k _ -> take 6 k /= "param." && take 10 k /= "ack-delays") rep))) $
  counterexample (unlines problems) (null problems) .&&. p

------------------------------------------------------------------------
-- Run 1: aioquic's client to our server, each suite

toOurServer :: String -> IO Property
toOurServer suite = do
  sc <- serverConfig "ec" (Just (BC.pack suite))
  (r, peer) <- runServer ("server-" ++ suite) sc
    (\dir port -> startPeer dir (PeerClient port "test/data/ec.pem" (Just suite) []))
    (\_ r -> closed r)
  ourServer r peer suite

-- | Every run stops on our own Closed (part 4 review C3): aioquic's
-- close drains our connection, which ends three PTOs later.
closed :: Run -> IO Bool
closed r = any isClosed <$> runOutputs r
  where isClosed o = case o of
          Closed _ -> True
          _ -> False

ourServer :: Run -> Peer -> String -> IO Property
ourServer r peer suite = do
  Just sh <- runShell r
  c <- shellConn sh
  wiped <- wipedAtFree sh
  outs <- runOutputs r
  ds <- runDgrams r
  states <- runStates r
  problems <- runProblems r
  pto3 <- threePtoOf True r
  live <- finish r peer
  rep <- peerReport peer
  let firstIn = [ dBytes d | d <- ds, dWay d == In ]
      odcid = case firstIn of
        d : _ | (_, Parsed p) : _ <- parseDatagram 8 d -> hex (packetDcid p)
        _ -> "?"
      ConnectionId ours = connOurId c
      -- review C8: aioquic's Finished datagram carries a 1-RTT packet,
      -- which the core takes in the same receive (AWS-LC installs our
      -- 1-RTT read key in the Finished's TLS step), not buffered. Its
      -- ACK waits for our 20 ms timer, and aioquic closes sooner, so
      -- what is checked is that the core received it then.
      coalesced = [ (n, any (\(a, b) -> a <= n && n <= b) (dOneRtt d)) | d <- ds, dWay d == In
                  , HandshakeSpace `elem` map pkLevel (dPkts d)
                  , Pkt ApplicationSpace (Just n) (Just _) <- dPkts d ]
  pure $ withLogs r rep problems $ conjoin
    [ says rep "handshake" "completed"
    , says rep "alpn" "hq-interop"
    , says rep "suite" (drop 4 suite)
    , says rep "confirmed" "True"
    , says rep "param.original_destination_connection_id" odcid
    , says rep "param.initial_source_connection_id" (hex ours)
    , counterexample "our reset token, 16 octets" (fmap length (M.lookup "param.stateless_reset_token" rep) === Just 32)
    , q13Decoded rep
    , counterexample "confirmed: HandshakeCompleted to the endpoint" (ToEndpoint HandshakeCompleted `elem` outs)
    , counterexample "Initial and Handshake keys discarded" (all (`elem` connDiscarded c) [InitialSpace, HandshakeSpace])
    , counterexample "TLS freed, its secrets wiped" (wiped === Just True)
    , counterexample "the client's parameters taken" (connPeerParameters c /= Nothing)
    , counterexample ("the 1-RTT packet after aioquic's Finished taken in the same receive (review C8): " ++ show coalesced)
        (not (null coalesced) && all snd coalesced && connBuffered c == 0)
    -- review C1: aioquic's close is an APPLICATION_CLOSE (0x1d), code 0
    , drained pto3 (ApplicationCode 0) ds outs states
    , common [] live outs ]

------------------------------------------------------------------------
-- Run 2: the RSA-4096 chain, past the amplification limit

chain :: IO Property
chain = do
  sc <- serverConfig "interop-rsa5-4096" Nothing
  (r, peer) <- runServer "server-chain" sc
    (\dir port -> startPeer dir (PeerClient port "test/data/interop-rsa5-4096.root.pem" (Just "TLS_AES_128_GCM_SHA256") []))
    (\_ r -> closed r)
  ds <- runDgrams r
  base <- ourServer r peer "TLS_AES_128_GCM_SHA256"
  -- review E4: held at 3 x 1200 until aioquic's first reply, which
  -- carries a Handshake packet and so validates the address; then the
  -- rest of the flight at once
  let ins = [ d | d <- ds, dWay d == In ]
      beforeReply = case drop 1 ins of
        reply : _ -> [ d | d <- ds, dWay d == Out, dEntry d < dEntry reply ]
        [] -> []
      held = sum (map (B.length . dBytes) beforeReply)
      sentAll = sum [ B.length (dBytes d) | d <- ds, dWay d == Out ]
  pure $ conjoin
    [ counterexample ("held at the limit, 3000 to 3600 octets, before aioquic's reply: " ++ show held ++ "\n"
                      ++ unlines [ show (dWay d, dEntry d, B.length (dBytes d), map pkLevel (dPkts d)) | d <- ds ])
        (held >= 3000 && held <= 3600)
    , counterexample ("the rest after it: " ++ show (held, sentAll)) (sentAll > held + 2000)
    , base ]

------------------------------------------------------------------------
-- Runs 3 and 4: our client to aioquic's server

toTheirServer :: String -> Bool -> IO Property
toTheirServer suite retry = do
  cc <- clientConfig ["hq-interop"]
  (r, peer) <- runClient ("client-" ++ suite ++ (if retry then "-retry" else "")) cc
    (\dir -> startPeer dir (PeerServer "test/data/ec.pem" "test/data/ec.key" (Just suite) retry []))
    (\_ r -> closed r)
  Just sh <- runShell r
  c <- shellConn sh
  outs <- runOutputs r
  ds <- runDgrams r
  states <- runStates r
  problems <- runProblems r
  pto3 <- threePtoOf True r
  live <- finish r peer
  rep <- peerReport peer
  let ConnectionId ours = connOurId c
      retries = [ () | d <- ds, dWay d == In, (_, Parsed p) <- parseDatagram 8 (dBytes d), packetType p == Retry ]
  pure $ withLogs r rep problems $ conjoin
    [ says rep "handshake" "completed"
    , says rep "suite" (drop 4 suite)
    , says rep "param.initial_source_connection_id" (hex ours)
    , q13Decoded rep
    , counterexample "confirmed on HANDSHAKE_DONE" (Confirmed `elem` states)
    , counterexample "Initial and Handshake keys discarded" (all (`elem` connDiscarded c) [InitialSpace, HandshakeSpace])
    -- the script's server.close() at its end: an application close
    -- in 1-RTT, code 0, as aioquic's client sends (review C1)
    , drained pto3 (ApplicationCode 0) ds outs states
    , if retry
        then conjoin
          [ counterexample "one Retry from aioquic" (length retries === 1)
          , counterexample "its retry_source_connection_id checked and kept"
              ((tpRetrySourceConnectionId =<< connPeerParameters c) /= Nothing) ]
        else counterexample "no Retry" (retries === [])
    , common [] live outs ]

------------------------------------------------------------------------
-- Run 5: no common ALPN

noAlpn :: IO Property
noAlpn = do
  cc <- clientConfig ["h3"]
  (r, peer) <- runClient "client-no-alpn" cc
    (\dir -> startPeer dir (PeerServer "test/data/ec.pem" "test/data/ec.key" Nothing False []))
    (\_ r -> closed r)
  outs <- runOutputs r
  ds <- runDgrams r
  states <- runStates r
  problems <- runProblems r
  pto3 <- threePtoOf False r
  live <- finish r peer
  rep <- peerReport peer
  -- review G3: the close comes in a 73-octet Initial, which a client
  -- takes (only a server checks the 1200 minimum)
  let closeIn = [ B.length (dBytes d) | d <- ds, dWay d == In
                                      , Pkt InitialSpace _ (Just fs) <- dPkts d, ConnectionClose {} <- fs ]
  pure $ withLogs r rep problems $ conjoin
    [ says rep "handshake" "failed"
    , counterexample "handshake_failure (0x0128) from aioquic, for its CRYPTO frame"
        (drained pto3 (TransportCode (TransportError 0x128) 6) ds outs states)
    , counterexample ("in an Initial under 1200 octets: " ++ show closeIn) (any (< 1200) closeIn)
    , counterexample "nothing dropped" ([ d | Dropped d <- outs ] === [])
    , counterexample "no key left after Shutdown" (live === 0) ]

------------------------------------------------------------------------
-- Run 6: our server closes once aioquic is confirmed

-- | A stop predicate that shuts down once, when the condition first
-- holds, and stops on our Closed.
closingWhen :: (Run -> IO Bool) -> Word64 -> B.ByteString -> IO (Peer -> Run -> IO Bool)
closingWhen cond code phrase = do
  done <- newIORef False
  pure $ \_ r -> do
    d <- readIORef done
    go <- if d then pure False else cond r
    if go then writeIORef done True >> shutdownNow r code phrase else pure ()
    closed r

connNow :: Run -> IO (Maybe Conn)
connNow r = runShell r >>= maybe (pure Nothing) (fmap Just . shellConn)

-- | Three PTOs of our connection's RTT estimate (step 4), with the
-- peer's max_ack_delay if the close came once confirmed: closing and
-- draining process no frames, so the estimate at the end is the one
-- the close was timed with.
threePtoOf :: Bool -> Run -> IO Duration
threePtoOf confirmed r = do
  mc <- connNow r
  c <- maybe (fail "no connection") pure mc
  let delay = if confirmed then milliseconds (maybe 25 tpMaxAckDelay (connPeerParameters c)) else Duration 0
      Duration d = R.ptoPeriod delay (connRecovery c)
  pure (Duration (3 * d))

serverCloses :: IO Property
serverCloses = do
  sc <- serverConfig "ec" (Just "TLS_AES_128_GCM_SHA256")
  -- aioquic's first ACK of our 1-RTT packets, the first of which holds
  -- HANDSHAKE_DONE: it is confirmed (part 4 review C3)
  stop <- closingWhen (\r -> maybe False (isJust . S.largestAcked . connSpace ApplicationSpace) <$> connNow r) 0x100 "bye"
  (r, peer) <- runServer "close-server" sc
    (\dir port -> startPeer dir (PeerClient port "test/data/ec.pem" (Just "TLS_AES_128_GCM_SHA256") ["--wait-close", "2"]))
    stop
  pto3 <- threePtoOf True r
  closingRun r peer [] $ \ds outs states rep -> do
    let (frames, sends, same, _) = closeSent ds
    quiet <- quietAfterOurClose r ds
    pure $ conjoin
      [ says rep "handshake" "completed", says rep "confirmed" "True"
      , says rep "terminated" "0x100,none,bye"
      , counterexample "our close: one 1-RTT packet, 0x1d with its phrase"
          (frames === [(ApplicationSpace, [ConnectionClose 0x100 Nothing "bye"])])
      , counterexample "sent once" ((sends, same) === (1, True))
      , closingEnded pto3 ds outs
      , [ c | Closed (ClosedByUs c _) <- outs ] === [ApplicationCode 0x100]
      , counterexample ("closing, then the end: " ++ show states) (endsWith Closing states)
      , quiet ]

-- | Our closing ran three PTOs from the close, and nothing but the close
-- went after it.
closingEnded :: Duration -> [Dgram] -> [Output] -> Property
closingEnded threePto ds outs = case ourCloses ds of
  c : _ -> conjoin
    [ counterexample "closing ends three PTOs after our close"
        ([ t | ClosingUntil t _ <- outs ] === [addDuration (dTime c) threePto])
    , counterexample "nothing of ours after the close but the close"
        ([ B.length (dBytes d) | d <- ds, dWay d == Out, dEntry d > dEntry c, dBytes d /= dBytes c ] === []) ]
  [] -> counterexample "no close of ours" False

-- | A closing run's common part: the records, the peer's report, the
-- invariants.
closingRun :: Run -> Peer -> [DropReason]
           -> ([Dgram] -> [Output] -> [State] -> M.Map String String -> IO Property) -> IO Property
closingRun r peer drops check = do
  outs <- runOutputs r
  ds <- runDgrams r
  states <- runStates r
  problems <- runProblems r
  live <- finish r peer
  rep <- peerReport peer
  p <- check ds outs states rep
  pure $ withLogs r rep problems $ p .&&. common drops live outs

------------------------------------------------------------------------
-- Runs 7 and 7b: our client closes during the handshake

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.3
-- # A CONNECTION_CLOSE of type 0x1d MUST be replaced by a
-- # CONNECTION_CLOSE of type 0x1c when sending the frame in Initial or
-- # Handshake packets.
clientClosesMid :: IO Property
clientClosesMid = do
  cc <- clientConfig ["hq-interop"]
  -- after aioquic's first datagram: Handshake keys, not complete
  stop <- closingWhen (\r -> maybe False (\c -> connState c == Handshaking && isJust (K.writeKey HandshakeSpace (connKeys c))) <$> connNow r) 0x100 "bye"
  (r, peer) <- runClient "close-client-mid" cc
    (\dir -> startPeer dir (PeerServer "test/data/interop-rsa5-4096.pem" "test/data/interop-rsa5-4096.key" (Just "TLS_AES_128_GCM_SHA256") False ["--wait-close", "2"]))
    stop
  pto3 <- threePtoOf False r
  closingRun r peer [] $ \ds outs states rep -> do
    let (frames, sends, same, size) = closeSent ds
        (counted, expected) = answersExpected ds
    quiet <- quietAfterOurClose r ds
    pure $ conjoin
      [ says rep "handshake" "failed"
      , says rep "terminated" "0xc,0x0,"
      , counterexample "our close: one Handshake packet, converted to 0x1c, no phrase"
          (frames === [(HandshakeSpace, [ConnectionClose 0x0c (Just 0) B.empty])])
      , counterexample "under 1200 octets" (size < 1200)
        -- aioquic's flight is 3 + 3 + 1 datagrams (part 4c review E1)
      , counterexample ("answers: " ++ show (counted, sends)) (counted >= 4 && sends == expected && same)
      , closingEnded pto3 ds outs
      , [ c | Closed (ClosedByUs c _) <- outs ] === [ApplicationCode 0x100]
      , counterexample ("closing, then the end: " ++ show states) (endsWith Closing states)
      , quiet ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.1
-- # A client MUST expand the payload of all UDP datagrams carrying
-- # Initial packets to at least the smallest allowed maximum datagram
-- # size of 1200 bytes by adding PADDING frames to the Initial packet or
-- # by coalescing the Initial packet; see Section 12.2.
clientClosesAtOnce :: IO Property
clientClosesAtOnce = do
  cc <- clientConfig ["hq-interop"]
  -- the first turn of the loop, before anything is read; the close goes
  -- to the original Destination Connection ID, under which aioquic's
  -- server keeps the connection (part 4c review G2)
  stop <- closingWhen (\_ -> pure True) 0x100 "bye"
  (r, peer) <- runClient "close-client-at-once" cc
    (\dir -> startPeer dir (PeerServer "test/data/ec.pem" "test/data/ec.key" (Just "TLS_AES_128_GCM_SHA256") False ["--wait-close", "2"]))
    stop
  -- aioquic's Handshake packet finds no key of ours (part 4c review E2)
  pto3 <- threePtoOf False r
  closingRun r peer [NoKeysYet] $ \ds outs states rep -> do
    let (frames, sends, same, size) = closeSent ds
        (counted, expected) = answersExpected ds
    quiet <- quietAfterOurClose r ds
    pure $ conjoin
      [ says rep "handshake" "failed"
      , says rep "terminated" "0xc,0x0,"
      , counterexample "our close: an Initial alone, converted to 0x1c, no phrase"
          (frames === [(InitialSpace, [ConnectionClose 0x0c (Just 0) B.empty])])
      , counterexample "padded to 1200" (size === 1200)
      , counterexample ("answers: " ++ show (counted, sends)) (sends == expected && sends == 2 && same)
      , closingEnded pto3 ds outs
      , counterexample ("closing, then the end: " ++ show states) (endsWith Closing states)
      , quiet ]

------------------------------------------------------------------------
-- Run 8: our server refuses aioquic's ALPN

-- = https://www.rfc-editor.org/rfc/rfc9001#section-8.1
-- # When using ALPN, endpoints MUST immediately close a connection (see
-- # Section 10.2 of [QUIC-TRANSPORT]) with a no_application_protocol TLS
-- # alert (QUIC error code 0x0178; see Section 4.8) if an application
-- # protocol is not negotiated.
refusesAlpn :: IO Property
refusesAlpn = do
  sc <- serverConfig "ec" Nothing
  (r, peer) <- runServer "close-server-alpn" sc
    (\dir port -> startPeer dir (PeerClient port "test/data/ec.pem" Nothing ["--alpn", "h3", "--wait-close", "2"]))
    (\_ r -> closed r)
  pto3 <- threePtoOf False r
  closingRun r peer [] $ \ds outs states rep -> do
    let (frames, sends, _, size) = closeSent ds
    pure $ conjoin
      [ says rep "handshake" "failed", says rep "alpn" "None"
      , says rep "terminated" "0x178,0x6,TLS alert"
      , counterexample "our close: one Initial, 0x0178 for its CRYPTO frame"
          (frames === [(InitialSpace, [ConnectionClose 0x178 (Just 6) "TLS alert"])])
      , counterexample "unpadded" (size < 1200), sends === 1
      , closingEnded pto3 ds outs
      , [ r' | Closed r' <- outs ] === [ClosedByUs (TransportCode (TransportError 0x178) 6) "TLS alert"]
      , counterexample ("closing, then the end: " ++ show states) (endsWith Closing states) ]

------------------------------------------------------------------------
-- Runs 9 and 10: idle

-- | Both sides end on their own idle timeout of 1 s, silently: ours
-- 1000-1100 ms after the last datagram we received, or three PTOs and up
-- to 100 ms after it where those are longer (a slow first round trip, on
-- a busy machine; RFC 9000 Section 10.1), with nothing
-- ack-eliciting sent after it and no close at all; aioquic's its own,
-- 950-1150 ms after its last receipt. aioquic ends about 20 ms after
-- us, our ACK delay (part 4c review G4).
idleEnded :: Run -> [Dgram] -> [Output] -> M.Map String String -> IO Property
idleEnded r ds outs rep = do
  ended <- runEnded r
  Duration pto3 <- threePtoOf True r
  let due = max 1000 (pto3 `div` 1000000)
      ins = [ d | d <- ds, dWay d == In ]
      lastIn = last ins
      Time e = fromMaybe (Time 0) ended
      Time l = dTime lastIn
      after' = [ d | d <- ds, dWay d == Out, dEntry d > dEntry lastIn ]
      eliciting = [ f | d <- after', p <- dPkts d, f <- fromMaybe [] (pkFrames p), S.isAckEliciting f ]
      ms = (e - l) `div` 1000000
      theirs = maybe (0 :: Double) read (M.lookup "ended-after" rep)
  pure $ conjoin
    [ says rep "handshake" "completed"
    , says rep "terminated" "0x1,0x0,Idle timeout"
    , [ r' | Closed r' <- outs ] === [IdleTimeout]
    , counterexample ("ours ended " ++ show ms ++ " ms after the last datagram, due after " ++ show due) (ms >= due && ms <= due + 100)
    , counterexample ("aioquic's ended " ++ show theirs ++ " ms after its last") (theirs >= 950 && theirs <= 1150)
    , counterexample "nothing ack-eliciting of ours after the last datagram received" (eliciting === [])
    , counterexample "no close of ours" (map dBytes (ourCloses ds) === [] .&&. [ () | SealClose _ <- outs ] === []) ]

idleOursLarger :: IO Property
idleOursLarger = do
  sc <- serverConfig "ec" (Just "TLS_AES_128_GCM_SHA256")   -- 30 s
  (r, peer) <- runServer "idle-server" sc
    (\dir port -> startPeer dir (PeerClient port "test/data/ec.pem" (Just "TLS_AES_128_GCM_SHA256") ["--idle", "1", "--wait-close", "3"]))
    (\_ r -> closed r)
  closingRun r peer [] $ \ds outs _ rep -> idleEnded r ds outs rep

idleOursSmaller :: IO Property
idleOursSmaller = do
  cc <- clientConfigWith 1000 ["hq-interop"]
  (r, peer) <- runClient "idle-client" cc
    (\dir -> startPeer dir (PeerServer "test/data/ec.pem" "test/data/ec.key" (Just "TLS_AES_128_GCM_SHA256") False ["--idle", "30", "--wait-close", "3"]))
    (\_ r -> closed r)
  -- aioquic ends at about 1 s too: it took our max_idle_timeout
  closingRun r peer [] $ \ds outs _ rep -> idleEnded r ds outs rep

------------------------------------------------------------------------
-- Runs 11 and 12: key update (part 6)

-- | aioquic's client asks for three updates, each with a PING it waits
-- to see acknowledged: our server follows each, answering under the
-- new keys, and ends in generation 3.
theirUpdates :: IO Property
theirUpdates = do
  sc <- serverConfig "ec" (Just "TLS_AES_128_GCM_SHA256")
  -- the generations while the connection lives: its end frees every key
  gens <- newIORef (0, 0)
  (r, peer) <- runServer "key-update-server" sc
    (\dir port -> startPeer dir (PeerClient port "test/data/ec.pem" (Just "TLS_AES_128_GCM_SHA256") ["--key-update", "3"]))
    (\_ r -> do
       mc <- connNow r
       case mc of
         Just c | connState c < Closing ->
           modifyIORef gens (max (K.readGeneration (connKeys c), K.writeGeneration (connKeys c)))
         _ -> pure ()
       closed r)
  seen <- readIORef gens
  outs <- runOutputs r
  problems <- runProblems r
  live <- finish r peer
  rep <- peerReport peer
  pure $ withLogs r rep problems $ conjoin
    [ says rep "handshake" "completed"
    , says rep "key-updates" "3"
    , says rep "key-phase" "1"
    , counterexample "our read and write generations" (seen === (3, 3))
    , common [] live outs ]

-- | Our client, its confidentiality limit 16, sends a PING every 50 ms
-- and updates at three quarters once a packet of the generation is
-- acknowledged; after three updates it closes. aioquic follows each.
ourUpdates :: IO Property
ourUpdates = do
  cc <- clientConfigLimited 16
  lastProbe <- newIORef 0
  done <- newIORef False
  let stop _ r = do
        mc <- connNow r
        d <- readIORef done
        case mc of
          Just c | not d, connState c == Confirmed ->
            if K.writeGeneration (connKeys c) >= 3
              then writeIORef done True >> shutdownNow r 0x100 "bye"
              else do
                now <- getMonotonicTimeNSec
                before <- readIORef lastProbe
                when (now - before >= 50000000) $ writeIORef lastProbe now >> inputNow r (Probe 0)
          _ -> pure ()
        closed r
  (r, peer) <- runClient "key-update-client" cc
    (\dir -> startPeer dir (PeerServer "test/data/ec.pem" "test/data/ec.key" (Just "TLS_AES_128_GCM_SHA256") False ["--wait-close", "6"]))
    stop
  closingRun r peer [] $ \_ outs _ rep ->
    pure $ conjoin
      [ says rep "handshake" "completed"
      , says rep "terminated" "0x100,none,bye"
      , says rep "key-phase" "1"
      , [ x | Closed (ClosedByUs x _) <- outs ] === [ApplicationCode 0x100] ]

------------------------------------------------------------------------
-- Streams (part 3d-iii)

-- | Runs 13-17's windows, on both sides: 16 KiB a stream and 64 KiB the
-- connection, so that each side's uploads need the other's
-- MAX_STREAM_DATA and MAX_DATA. Ours keep Q13's counts, 100 and 8.
streamWindows :: TransportParameters
streamWindows = streamParams (kib 64) (kib 16)

theirWindows :: [String]
theirWindows = ["--max-data", show (kib 64 :: Int), "--max-stream-data", show (kib 16 :: Int)]

-- | The stream runs' time limit (Fable's plan review, M7).
streamOpts :: App -> RunOpts
streamOpts a = RunOpts { roApp = Just a, roLimitMs = 20000, roDrops = Nothing, roRetry = False }

-- | Our connection and application when a stream run was done.
data Snap = Snap Conn App

-- | Which side closes a stream run.
data Closer = Ours | Theirs
  deriving (Eq)

-- | A stream run's stop predicate. Each turn, @drive@ (our client's
-- commands); then, once the application's streams are done, every
-- ack-eliciting packet of ours is acknowledged and no datagram has come
-- or gone for 100 ms, the snapshot the freeing and credit checks read,
-- and our shutdown (Fable's plan review, H2). It stops on our Closed.
--
-- Our side closes, server or client: aioquic's client closing 100 ms
-- after its last stream ended was, on a busy machine, before the last
-- of our raises were acknowledged (part 4d-iv).
--
-- A run with drops (part 4d-iv) is done when we owe nothing: nothing in
-- flight, held or left to send. It waits for 500 ms without a datagram,
-- so that aioquic, whose own PTO is well within that, has found every
-- loss of its own too.
--
-- Run 18 is aioquic's to close, so that our server drains with streams
-- just freed ('Theirs'): the snapshot is taken as the last of ours is
-- acknowledged, and nothing is asked of our side.
streamsDone :: Closer -> (Run -> IO ()) -> (App -> Bool) -> IORef (Maybe Snap) -> Peer -> Run -> IO Bool
streamsDone closer drive appDone snap _ r = do
  drive r
  taken <- isJust <$> readIORef snap
  unless taken $ do
    ma <- runApp r
    mc <- connNow r
    case (ma, mc) of
      (Just a, Just c) | appDone a, connState c == Confirmed -> do
        ds <- runDgrams r
        newest <- runNewest r
        Time now <- Time <$> getMonotonicTimeNSec
        let lossy = isJust (runDrops r)
            Time latest = maybe (Time 0) dTime newest
            owesNothing = S.bytesInFlight (connSpace ApplicationSpace c) == 0 && connHeld c == (0, 0) && connSendStop c == Drained
            quiet ms = now >= latest + ms * 1000000
        when (if lossy then owesNothing && quiet 500 else null (unacknowledged ds) && (closer == Theirs || quiet 100)) $ do
          writeIORef snap (Just (Snap c a))
          when (closer == Ours) $ shutdownNow r 0x100 "bye"
      _ -> pure ()
  closed r

released :: [Word64] -> App -> Bool
released sids a = all (\sid -> maybe False slReleased (streamLog (StreamId sid) a)) sids

-- | Echoed whole: every octet back with the fin, and all of ours
-- acknowledged.
echoedWhole :: [(Word64, Int)] -> App -> Bool
echoedWhole sent a = null (wrongEchoes a sent) && and [ maybe False ((== n) . slAcknowledged) (streamLog (StreamId sid) a) | (sid, n) <- sent ]

-- | aioquic's raises: each twice the one before, from the initial window,
-- and at least one.
doubling :: Word64 -> [Word64] -> Property
doubling window vs = counterexample (show vs) (not (null vs) .&&. vs === take (length vs) (drop 1 (iterate (* 2) window)))

framesOf :: Way -> [Dgram] -> [Frame]
framesOf w ds = [ f | d <- ds, dWay d == w, p <- dPkts d, Just fs <- [pkFrames p], f <- fs ]

-- | What every stream run checks. First the loss witnesses: ours, that
-- the run was done with every packet of ours acknowledged; aioquic's,
-- no packet number missing and none it declared lost. On a run with
-- loss either way, the run fails as loss and nothing else is examined.
-- A run with drops says instead that what was lost is what was dropped
-- and that it was recovered ('lossRecovered').
-- Then: aioquic's packets acknowledged by ours, both directions within
-- the limits each side sent, at the snapshot every stream freed and all
-- credit back, no misuse, the ACK delays both ways, and 'common'. The
-- receive buffers, aioquic's probes and the run's length are labelled.
streamRun :: Run -> Peer -> TransportParameters -> [Word64] -> IORef (Maybe Snap)
          -> ([Dgram] -> [Output] -> M.Map String String -> Property) -> IO Property
streamRun r peer ours sids snapRef check = do
  snap <- readIORef snapRef
  outs <- runOutputs r
  ds <- runDgrams r
  problems <- runProblems r
  mc <- connNow r
  turn <- runLongestTurn r
  ourLosses <- ourLost r
  live <- finish r peer
  rep <- peerReport peer
  let missing = theirMissing ds
      allowance = ackAllowance turn
      lost = M.lookup "packets-lost" rep
      unacked = unacknowledged ds
      closeTimes = [ dTime d | d <- ds, any (any isClose . fromMaybe [] . pkFrames) (dPkts d) ]
      came = delivered ds
      lossy = isJust (runDrops r)
      delays k = M.fromList [ (read a, read (drop 1 b)) | v <- maybe [] (splitOn ',') (M.lookup k rep), (a, b@(_ : _)) <- [break (== ':') v] ]
      -- 3, the default: aioquic 1.3.0 reads every peer's field with 3,
      -- whatever exponent it was sent (it assigns its
      -- _remote_ack_delay_exponent to itself), so @decoded@ below would
      -- fail for aioquic's reason were ours another
      ourScale = fromIntegral (tpAckDelayExponent ours)
      (ourDelays, ourDelaysWrong) = ourAckDelays ourScale ds
      (theirDelays, theirDelaysWrong) = theirAckDelays (maybe 3 (fromIntegral . tpAckDelayExponent) theirs) (delays "ack-delays-sent") ds
      -- as aioquic decoded ours, by its account
      decoded = [ (pn, us, v * 2 ^ ourScale) | d <- ds, dWay d == Out, Pkt ApplicationSpace (Just pn) (Just fs) <- dPkts d
                                             , Ack { ackDelay = v } <- fs, Just us <- [M.lookup pn (delays "ack-delays-read")] ]
      stopAt = case closeTimes of
        t : _ -> t
        [] -> maybe (Time 0) dTime (listToMaybe (reverse ds))
      theirs = mc >>= connPeerParameters
      wire = maybe ["no parameters from aioquic"] (\tp -> wireProblems (runIsServer r) ours tp ds) theirs
      Time t0' = maybe (Time 0) dTime (listToMaybe ds)
      took = let Time e = stopAt in (e - t0') `div` 1000000
      info = "rcvbuf ours " ++ show (runRcvBuf r) ++ ", aioquic's " ++ fromMaybe "?" (M.lookup "rcvbuf" rep)
             ++ "; aioquic's probes " ++ show (theirProbes ds) ++ "; " ++ show took ++ " ms"
             ++ "; longest turn " ++ show (turn `div` 1000000) ++ " ms, allowance " ++ show (allowance `div` 1000000) ++ " ms"
      atSnap = case snap of
        Nothing -> counterexample ("never done with every packet acknowledged; unacknowledged: "
                                   ++ show [ (pn, filter S.isAckEliciting fs) | (pn, fs) <- take 10 unacked ]) False
        Just (Snap c a) ->
          let (got, _, credited) = connCredit c
          in conjoin
            [ counterexample "streams our connection still names" ([ (sid, ms) | sid <- sids, let ms = connMentions sid c, not (null ms) ] === [])
            , counterexample "our credit (received, credited)" (got === credited)
            , counterexample "the application's misuses" (misuses a === []) ]
  -- an allowance reaching the 100 ms before our close leaves its last
  -- exchange unchecked: said, not silent (Fable's review of the audit's
  -- fixes, L6)
  pure $ classify (allowance >= 100000000) "acknowledgement check vacuous: allowance at or past the 100 ms before our close"
       $ label info $ withLogs r rep problems $
    if isNothing lost
      then counterexample ("no stream report from aioquic: handshake " ++ fromMaybe "?" (M.lookup "handshake" rep)
                           ++ maybe "" (", " ++) (M.lookup "error" rep) ++ " (see its peer-stderr.txt)") False
    else if not lossy && (missing > 0 || lost /= Just "0")
      then counterexample ("loss: " ++ show missing ++ " of aioquic's packet numbers missing, aioquic declared "
                           ++ fromMaybe "?" lost ++ " lost") False
    else if not lossy && not (null ourLosses)
      then counterexample ("loss: ours declared lost, with none dropped: " ++ show ourLosses) False
      else conjoin
        [ atSnap
        , if lossy then lossRecovered ds ourLosses rep else property True
        , counterexample "our ACKs' delays" (ourDelays > 0 .&&. ourDelaysWrong === [])
        , counterexample "aioquic's ACKs' delays" (theirDelays > 0 .&&. theirDelaysWrong === [])
        , counterexample "our ACKs' delays, as aioquic decoded them" (not (null decoded) .&&. [ x | x@(_, us, v) <- decoded, us /= v ] === [])
        , counterexample ("aioquic's packets we never acknowledged (allowance " ++ show (allowance `div` 1000000) ++ " ms)")
            (unacknowledgedTheirs allowance stopAt came === [])
        , counterexample "the wire check, both ways" (wire === [])
        , counterexample "no MAX_STREAM_DATA of ours once a stream's final size reached us" (raisesAfterFinal came === [])
        , counterexample "no ProtocolMisuse" ([ m | ProtocolMisuse m <- outs ] === [])
        , check ds outs rep
        , common [] live outs ]

-- | What a run with drops lost, and that it was sent again (step 4,
-- part 4d-iv). Datagrams with something ack-eliciting dropped each way;
-- the numbers missing from aioquic's, those dropped, beyond as many as
-- we could not read; the 1-RTT packets aioquic declared lost, all of
-- them dropped, and every ack-eliciting one dropped among them; the
-- same of ours, by our own account; none of ours dropped is
-- acknowledged; and what ours carried, acknowledged after the drop in
-- another packet.
lossRecovered :: [Dgram] -> [Word64] -> M.Map String String -> Property
lossRecovered ds ourLosses rep =
  let theirs = droppedPackets In ds
      ours = droppedPackets Out ds
      gaps = theirGaps (delivered ds)
      unread = length [ () | d <- ds, dWay d == In, Pkt _ Nothing _ <- dPkts d ]
      declared = maybe [] (map read . filter (not . null) . splitOn ',') (M.lookup "lost-1rtt" rep) :: [Word64]
      eliciting ps = [ pn | (pn, fs) <- ps, any S.isAckEliciting fs ]
      acked = ackedBy In (delivered ds)
  in label ("dropped: ours " ++ show (length ours, length (eliciting ours)) ++ ", aioquic's " ++ show (length theirs, length (eliciting theirs)) ++ " (packets, ack-eliciting)")
     $ counterexample ("dropped: ours " ++ show (map fst ours) ++ ", aioquic's " ++ show (map fst theirs)) $ conjoin
    [ counterexample "something ack-eliciting dropped each way" (not (null (eliciting ours)) .&&. not (null (eliciting theirs)))
    , counterexample "every one of aioquic's dropped is missing" (map fst theirs \\ gaps === [])
    , counterexample "nothing else is" (let more = gaps \\ map fst theirs in counterexample (show (more, unread)) (length more <= unread))
    , counterexample "aioquic declared lost only what was dropped" (declared \\ map fst theirs === [])
    , counterexample "and all of it that was ack-eliciting" (eliciting theirs \\ declared === [])
    , counterexample "we declared lost only what was dropped" (ourLosses \\ map fst ours === [])
    , counterexample "and all of it that was ack-eliciting" (eliciting ours \\ ourLosses === [])
    , counterexample "none of ours dropped was acknowledged" (filter (covers acked) (map fst ours) === [])
    , counterexample "what ours carried went again, and was acknowledged" (notResent ds === []) ]

-- | The loss witnesses on made-up records: a packet of aioquic's
-- numbered one past a gap, missing one; a packet of ours, ack-eliciting,
-- that no ACK covers; a packet of aioquic's, ack-eliciting and long
-- before the end, that none of ours covers; a MAX_STREAM_DATA of ours
-- after a stream's fin reached us (Fable's audit of part 3d, L5); and
-- ACKs of aioquic's whose delay we read as more than it says it was, as
-- less, and as it says but longer than our packet had been gone
-- (Fable's review of part 4d-iv, L5).
-- Each made-up packet is named, whatever else is (the real records are
-- judged elsewhere, with their allowances).
witnessesBite :: [Dgram] -> Property
witnessesBite ds =
  let numbers w = [ n | d <- ds, dWay d == w, Pkt _ (Just n) _ <- dPkts d ]
      theirTop = maximum (0 : numbers In)
      ourTop = maximum (0 : numbers Out)
      Time end = maybe (Time 0) dTime (listToMaybe (reverse ds))
      made w t n = Dgram w (Time t) 0 B.empty [Pkt ApplicationSpace (Just n) (Just [Ping])] 0 [] False nowhere
      -- an ACK read as this many microseconds, and aioquic's account of
      -- it, 10 s after what it acknowledges went
      delayed v us = snd (theirAckDelays 3 (M.singleton 0 us)
        [made Out 0 0, Dgram In (Time 10000000000) 0 B.empty [Pkt ApplicationSpace (Just 0) (Just [Ack 0 (v `div` 8) [(0, 0)] Nothing])] 0 [] False nowhere])
  in conjoin
    [ counterexample "a gap in aioquic's numbers, counted" (theirMissing (ds ++ [made In end (theirTop + 2)]) === 1)
    , counterexample "a packet of ours unacknowledged, named"
        ((ourTop + 1) `elem` map fst (unacknowledged (ds ++ [made Out end (ourTop + 1)])))
    , counterexample "a MAX_STREAM_DATA of ours after a stream's fin reached us, named"
        (not (null (raisesAfterFinal (ds ++ [ Dgram Out (Time end) 0 B.empty [Pkt ApplicationSpace (Just (ourTop + 1)) (Just [MaxStreamData sid 1])] 0 [] False nowhere
                                             | sid <- take 1 [ s' | d <- ds, dWay d == In, p <- dPkts d, Just fs <- [pkFrames p], Stream s' _ _ True <- fs ] ]))))
    , counterexample "ACK delays right, over, under and too long: named but the first"
        (map (length . uncurry delayed) [(1000000, 1000007), (1000000, 0), (0, 1000000), (20000000, 20000000)] === [0, 1, 1, 1])
    , counterexample "a packet of aioquic's we never acknowledged, named"
        ((theirTop + 1000) `elem` unacknowledgedTheirs (ackAllowance 0) (Time (end + 1000000000)) (made In 0 (theirTop + 1000) : ds)) ]

-- | A made-up record's address.
nowhere :: Address
nowhere = Address (IPv4 0) 0

-- | aioquic's client to our echo server.
theirStreamsRun :: String -> [Word64] -> [String] -> IO (Run, Peer, IORef (Maybe Snap))
theirStreamsRun = theirStreamsRunWith Ours Nothing

-- | Given who closes and, with drops, a seed.
theirStreamsRunWith :: Closer -> Maybe Word64 -> String -> [Word64] -> [String] -> IO (Run, Peer, IORef (Maybe Snap))
theirStreamsRunWith closer seed name sids more = do
  sc <- serverConfigParams streamWindows "ec" (Just "TLS_AES_128_GCM_SHA256")
  snap <- newIORef Nothing
  (r, peer) <- runServerWith (streamOpts (newApp Server Echo 16384)) { roDrops = dropping (released sids) <$> seed } name sc
    (\dir port -> startPeer dir (PeerClient port "test/data/ec.pem" (Just "TLS_AES_128_GCM_SHA256") (theirWindows ++ (if closer == Ours then ["--wait-close", "15"] else ["--settle"]) ++ more)))
    (streamsDone closer (\_ -> pure ()) (released sids) snap)
  pure (r, peer, snap)

-- | Our client to aioquic's echo server: @start@ once confirmed, then
-- @drive@ each turn.
ourStreamsRun :: String -> (Run -> IO ()) -> (Run -> IO ()) -> (App -> Bool) -> IO (Run, Peer, IORef (Maybe Snap))
ourStreamsRun = ourStreamsRunWith Nothing

ourStreamsRunWith :: Maybe Word64 -> String -> (Run -> IO ()) -> (Run -> IO ()) -> (App -> Bool) -> IO (Run, Peer, IORef (Maybe Snap))
ourStreamsRunWith = ourStreamsRunOf (interopSettings streamWindows)

-- | And our settings.
ourStreamsRunOf :: ConnSettings -> Maybe Word64 -> String -> (Run -> IO ()) -> (Run -> IO ()) -> (App -> Bool) -> IO (Run, Peer, IORef (Maybe Snap))
ourStreamsRunOf = ourStreamsRunMore []

-- | And further options for aioquic.
ourStreamsRunMore :: [String] -> ConnSettings -> Maybe Word64 -> String -> (Run -> IO ()) -> (Run -> IO ()) -> (App -> Bool) -> IO (Run, Peer, IORef (Maybe Snap))
ourStreamsRunMore more settings seed name start' drive appDone = do
  cc <- clientConfigOf settings ["hq-interop"]
  snap <- newIORef Nothing
  started <- newIORef False
  let go r = do
        s <- readIORef started
        mc <- connNow r
        case mc of
          Just c | not s, connState c == Confirmed -> writeIORef started True >> start' r
          _ -> pure ()
        drive r
  (r, peer) <- runClientWith (streamOpts (newApp Client Echo 16384)) { roDrops = dropping appDone <$> seed } name cc
    (\dir -> startPeer dir (PeerServer "test/data/ec.pem" "test/data/ec.key" (Just "TLS_AES_128_GCM_SHA256") False
                                       (["--echo", "--wait-close", "15"] ++ theirWindows ++ more)))
    (streamsDone Ours go appDone snap)
  pure (r, peer, snap)

-- | One datagram in ten dropped, each way, until the application is
-- done.
dropping :: (App -> Bool) -> Word64 -> Drops
dropping done seed = Drops { drRate = 0.1, drSeed = seed, drDone = done }

fourStreams :: [Word64]
fourStreams = [0, 4, 8, 12]

------------------------------------------------------------------------
-- Run 13: aioquic's client to our echo

-- | Our raises at half (D6), each stream's and the connection's;
-- aioquic's by doubling; every stream back whole at aioquic. And the
-- loss witnesses bite: made-up records, added to the run's, are named
-- (Fable's review of the build, M1).
theirStreams :: IO Property
theirStreams = do
  (r, peer, snap) <- theirStreamsRun "streams-server" fourStreams ["--streams", "4", "--size", show (kib 128 :: Int)]
  streamRun r peer streamWindows fourStreams snap $ \ds _ rep ->
    let ours = framesOf Out ds
        theirs = framesOf In ds
    in conjoin
      [ says rep "streams-ok" "4", says rep "streams-bad" "", says rep "terminated" "0x100,none,bye"
      , witnessesBite ds
      , conjoin [ counterexample ("our MAX_STREAM_DATA on " ++ show sid) (halfSteps (kib 16) [ v | MaxStreamData s v <- ours, s == sid ]) | sid <- fourStreams ]
      , counterexample "our MAX_DATA" (halfSteps (kib 64) [ v | MaxData v <- ours ])
      , conjoin [ counterexample ("aioquic's MAX_STREAM_DATA on " ++ show sid) (doubling (kib 16) [ v | MaxStreamData s v <- theirs, s == sid ]) | sid <- fourStreams ]
      , counterexample "aioquic's MAX_DATA" (doubling (kib 64) [ v | MaxData v <- theirs ]) ]

------------------------------------------------------------------------
-- Run 14: our client to aioquic's echo

-- | Where our sending meets a real receiver, which 3d-ii did not
-- compare (Fable's plan review, M5): our first turn reaches aioquic's
-- windows before any raise can come, so a STREAM_DATA_BLOCKED at 16384
-- on each stream and a DATA_BLOCKED at 65536, and one more at each
-- later limit we reach; aioquic's raises by
-- doubling; every echo exact; no close but ours. And the wire check
-- bites: a frame past every limit, made up and added to the records, is
-- flagged.
ourStreams :: IO Property
ourStreams = do
  let sent = [ (sid, kib 128) | sid <- fourStreams ]
  (r, peer, snap) <- ourStreamsRun "streams-client"
    (\r -> forM_ sent $ \(sid, n) -> appCommand r (Put (StreamId sid) (payload sid n) True))
    (\_ -> pure ()) (echoedWhole sent)
  a <- runApp r
  mc <- connNow r
  streamRun r peer streamWindows fourStreams snap $ \ds outs rep ->
    let theirs = framesOf In ds
        madeUp = Dgram Out (Time 0) 0 B.empty [Pkt ApplicationSpace (Just 0) (Just [Stream 0 (kib (kib 1024)) "x" False])] 0 [] False nowhere
    in conjoin
      [ counterexample "echoes wrong (stream, octets back)" (maybe [] (`wrongEchoes` sent) a === [])
      , ourBlocked ds
      , conjoin [ counterexample ("aioquic's MAX_STREAM_DATA on " ++ show sid) (doubling (kib 16) [ v | MaxStreamData s v <- theirs, s == sid ]) | sid <- fourStreams ]
      , counterexample "aioquic's MAX_DATA" (doubling (kib 64) [ v | MaxData v <- theirs ])
      , says rep "terminated" "0x100,none,bye"
      , [ c | Closed (ClosedByUs c _) <- outs ] === [ApplicationCode 0x100]
      , counterexample "a made-up frame past every limit, flagged"
          (not (null (maybe [] (\tp -> wireProblems False streamWindows tp (ds ++ [madeUp])) (mc >>= connPeerParameters)))) ]

-- | Our BLOCKED frames, one a limit: on each of the four streams, a
-- STREAM_DATA_BLOCKED at 16384 or a later limit first (aioquic doubles;
-- from step 4's part 4c the congestion window can hold the frame at the
-- first limit until aioquic's raise makes it untrue, and then none may
-- go at all), then one at each later limit we reached, rising; a
-- DATA_BLOCKED from 65536, the same.
-- That each is a limit aioquic sent is the wire check's.
ourBlocked :: [Dgram] -> Property
ourBlocked ds =
  let ours = framesOf Out ds
      oneALimit first' vs = counterexample (show vs)
        (take 1 vs `elem` ([] : [ [first' * 2 ^ k] | k <- [0 .. 10 :: Int] ]) .&&. and (zipWith (<) vs (drop 1 vs)))
  in conjoin
    ([ counterexample ("our STREAM_DATA_BLOCKED on " ++ show sid) (oneALimit (kib 16) [ v | StreamDataBlocked s v <- ours, s == sid ]) | sid <- fourStreams ]
     ++ [ counterexample "our DATA_BLOCKED" (oneALimit (kib 64) [ v | DataBlocked v <- ours ])
        -- at least one BLOCKED frame in the run, of either kind (Fable's
        -- review of 4c-i, G2)
        , counterexample "some BLOCKED frame" (not (null ([ () | StreamDataBlocked {} <- ours ] ++ [ () | DataBlocked {} <- ours ]))) ])

------------------------------------------------------------------------
-- Run 15: aioquic's client resets and stops

-- | aioquic's client sends stream 4 without the fin and resets it with
-- 7 once half of it is in STREAM frames, the rest perhaps queued or in
-- flight, and
-- sends STOP_SENDING with 9 on stream 8 as it opens it. Our application
-- answers the reset with its own, code 0; our connection answers the
-- STOP_SENDING with a reset with 9 (R4), final size 0, since aioquic's
-- STOP_SENDING comes in the packet with 8's first STREAM frame, before
-- our echo has anything to send on it (Fable's plan review, M4).
theirResets :: IO Property
theirResets = do
  (r, peer, snap) <- theirStreamsRun "resets-server" fourStreams
    ["--streams", "4", "--size", show (kib 128 :: Int), "--reset", "4:7", "--stop", "8:9"]
  streamRun r peer streamWindows fourStreams snap $ \ds outs rep ->
    let ours = framesOf Out ds
        theirs = framesOf In ds
    in conjoin
      [ says rep "streams-ok" "2", says rep "streams-bad" "", says rep "terminated" "0x100,none,bye"
      , says rep "resets-seen" "4:0,8:9", says rep "stops-seen" ""
      , counterexample "aioquic's reset" ([ () | StreamResetByPeer (StreamId 4) 7 <- outs ] === [()])
      , counterexample "aioquic's STOP_SENDING" ([ () | StreamStopSending (StreamId 8) 9 <- outs ] === [()])
      , counterexample "aioquic's RESET_STREAM on 4, from half to all of 128 KiB"
          (let fs = [ f | ResetStream 4 7 f <- theirs ] in counterexample (show fs) (length fs == 1 && all (\f -> f >= kib 64 && f <= kib 128) fs))
      , counterexample "our RESET_STREAMs" (sort [ (sid, code) | ResetStream sid code _ <- ours ] === [(4, 0), (8, 9)])
      , counterexample "ours on 8, final size 0" ([ f | ResetStream 8 _ f <- ours ] === [0]) ]

------------------------------------------------------------------------
-- Run 16: our client resets and stops

-- | Our client puts all of stream 4 without the fin and resets it with
-- 7 once 64 KiB is acknowledged, data perhaps still in flight, so its
-- final size is from 64 to 128 KiB, and the wire check holds it to
-- what our STREAM frames reached (Fable's review of the build, L4); it
-- sends STOP_SENDING with 9 on stream 8 right after
-- the Put that opens it (our connection never opens a stream on a
-- STOP_SENDING, so the Put's first datagram goes first). aioquic's echo
-- answers our reset with its own, code 7, and its connection answers
-- our STOP_SENDING with a reset, NO_ERROR: our STOP_SENDING arrives long
-- before our fin on 8, so aioquic's echo has not finished 8. That
-- reset's final size is what aioquic sent on 8, which the wire check
-- holds it to.
ourResets :: IO Property
ourResets = do
  (r, peer, snap) <- ourResetsRun Nothing "resets-client"
  a <- runApp r
  streamRun r peer streamWindows fourStreams snap $ \ds outs rep ->
    let ours = framesOf Out ds
        theirs = framesOf In ds
    in conjoin
      [ counterexample "echoes wrong (stream, octets back)" (maybe [] (`wrongEchoes` resetsWhole) a === [])
      , says rep "resets-seen" "4:7", says rep "stops-seen" "8:9"
      , counterexample "aioquic's resets" (sort [ (sid, code) | StreamResetByPeer (StreamId sid) code <- outs ] === [(4, 7), (8, 0)])
      , counterexample "our RESET_STREAM on 4, final size from 64 to 128 KiB"
          (let rs = [ (code, f) | ResetStream 4 code f <- ours ] in counterexample (show rs) (map fst rs == [7] && all (\(_, f) -> f >= kib 64 && f <= kib 128) rs))
      , counterexample "aioquic's RESET_STREAMs" (sort [ (sid, code) | ResetStream sid code _ <- theirs ] === [(4, 7), (8, 0)])
      , ourBlocked ds
      , says rep "terminated" "0x100,none,bye" ]

-- | The streams run 16 leaves whole.
resetsWhole :: [(Word64, Int)]
resetsWhole = [(0, kib 128), (12, kib 128)]

ourResetsRun :: Maybe Word64 -> String -> IO (Run, Peer, IORef (Maybe Snap))
ourResetsRun seed name = do
  let whole = resetsWhole
      put r sid n fin = appCommand r (Put (StreamId sid) (payload sid n) fin)
  resetDone <- newIORef False
  let start' r = do
        put r 0 (kib 128) True
        put r 4 (kib 128) False
        put r 8 (kib 128) True
        appCommand r (Stop (StreamId 8) 9)
        put r 12 (kib 128) True
      drive r = do
        d <- readIORef resetDone
        a <- runApp r
        case a >>= streamLog (StreamId 4) of
          Just l | not d, slAcknowledged l >= kib 64 -> writeIORef resetDone True >> appCommand r (Reset (StreamId 4) 7)
          _ -> pure ()
      appDone a =
        echoedWhole whole a
        && fmap slResetByPeer (streamLog (StreamId 4) a) == Just (Just 7)
        && fmap slResetByPeer (streamLog (StreamId 8) a) == Just (Just 0)
        && fmap slAcknowledged (streamLog (StreamId 8) a) == Just (kib 128)
  ourStreamsRunWith seed name start' drive appDone

------------------------------------------------------------------------
-- Run 17: more streams than our count

-- | aioquic's client opens 150 streams of 1 KiB against our 100: it
-- holds the rest and sends STREAMS_BLOCKED, once, at 100 (it sends one
-- each time a stream is created past the limit, not on each raise;
-- Fable's plan review, M6); our MAX_STREAMS goes past 100 as our echo
-- releases streams; all 150 come back.
manyStreams :: IO Property
manyStreams = do
  let sids = [ 4 * i | i <- [0 .. 149] ]
  (r, peer, snap) <- theirStreamsRun "many-streams-server" sids ["--streams", "150", "--size", "1024"]
  streamRun r peer streamWindows sids snap $ \ds _ rep ->
    let theirs = framesOf In ds
        ours = framesOf Out ds
        blocked = M.lookup "streams-blocked-sent" rep
    in conjoin
      [ says rep "streams-ok" "150", says rep "streams-bad" "", says rep "terminated" "0x100,none,bye"
      , counterexample ("aioquic's STREAMS_BLOCKED, by its count: " ++ show blocked)
          (maybe False (\v -> not (null v) && all (== "bidi:100") (splitOn ',' v)) blocked)
      , counterexample "aioquic's STREAMS_BLOCKED, read back"
          (let vs = [ (k, v) | StreamsBlocked k v <- theirs ] in counterexample (show vs) (not (null vs) && all (== (Bidirectional, 100)) vs))
      , counterexample "our MAX_STREAMS past 100" (any (> 100) [ v | MaxStreams Bidirectional v <- ours ]) ]

splitOn :: Char -> String -> [String]
splitOn c s' = case break (== c) s' of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitOn c rest

------------------------------------------------------------------------
-- Run 18: a reset after everything was delivered

-- | aioquic's client sends two streams of 1 KiB with their fins, and
-- resets the first with 7 once that has gone, at its final size. By
-- then every octet of it was delivered to our application, so the
-- reset is not told (R15) and our echo goes on to its fin: both streams
-- come back whole (Fable's audit of part 3d, L5).
--
-- aioquic closes this one, once it has nothing in flight and no ACK to
-- send: our server drains just after its streams, as it did in the runs
-- that found an ACK sent on draining (part 4d-iv).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-3.2
-- # A RESET_STREAM signal might be suppressed or withheld
-- # if stream data is completely received and is buffered to be read by
-- # the application.
resetAfterFin :: IO Property
resetAfterFin = do
  (r, peer, snap) <- theirStreamsRunWith Theirs Nothing "reset-after-fin-server" [0, 4]
    ["--streams", "2", "--size", "1024", "--reset-after-fin", "0:7"]
  states <- runStates r
  pto3 <- threePtoOf True r
  streamRun r peer streamWindows [0, 4] snap $ \ds outs rep ->
    let theirs = framesOf In ds
    in conjoin
      [ says rep "streams-ok" "2", says rep "streams-bad" ""
      , counterexample "aioquic's RESET_STREAM on 0, at its final size" ([ (code, f) | ResetStream 0 code f <- theirs ] === [(7, 1024)])
      , counterexample "not told" ([ () | StreamResetByPeer (StreamId 0) _ <- outs ] === [])
      , drained pto3 (ApplicationCode 0) ds outs states ]

------------------------------------------------------------------------
-- Runs 19-22: datagrams dropped each way (step 4, part 4d-iv)

-- | Run 13 with drops. What loss changes is not asked for: how often a
-- limit is sent. Every octet comes back, what was dropped was found lost
-- and sent again ('lossRecovered'), and the witness bites. A made-up
-- packet of ours, dropped before all the rest, whose data and limits
-- never went, is named; one range in it is ours but for its last four
-- octets. So is one dropped after all the rest, whose octet went and was
-- acknowledged, but before the drop.
theirStreamsDropped :: IO Property
theirStreamsDropped = do
  (r, peer, snap) <- theirStreamsRunWith Ours (Just 19) "streams-server-drops" fourStreams ["--streams", "4", "--size", show (kib 128 :: Int)]
  streamRun r peer streamWindows fourStreams snap $ \ds _ rep ->
    let never = [ Stream 0 (kib 1024) "x" False, Stream 0 (kib 128 - 4) "12345678" False, Stream 5 0 B.empty True, MaxData maxBound, MaxStreamData 1 1, MaxStreams Bidirectional maxBound
                , ResetStream 1 0 0, F.StopSending 1 0 ]
        before = [Stream 0 0 "x" False]
        madeUp fs = Dgram Out (Time 0) 0 B.empty [Pkt ApplicationSpace (Just maxBound) (Just fs)] 0 [] True nowhere
    in conjoin
      [ says rep "streams-ok" "4", says rep "streams-bad" "", says rep "terminated" "0x100,none,bye"
      , counterexample "what a made-up dropped packet carried, named" (map snd (notResent (madeUp never : ds)) === never)
      , counterexample "what one dropped at the end carried, acknowledged only before, named" (map snd (notResent (ds ++ [madeUp before])) === before)
      , counterexample "and not when dropped at the start" (map snd (notResent (madeUp before : ds)) === []) ]

-- | Run 14 with drops.
ourStreamsDropped :: IO Property
ourStreamsDropped = do
  let sent = [ (sid, kib 128) | sid <- fourStreams ]
  (r, peer, snap) <- ourStreamsRunWith (Just 20) "streams-client-drops"
    (\r -> forM_ sent $ \(sid, n) -> appCommand r (Put (StreamId sid) (payload sid n) True))
    (\_ -> pure ()) (echoedWhole sent)
  a <- runApp r
  streamRun r peer streamWindows fourStreams snap $ \_ _ rep -> conjoin
    [ counterexample "echoes wrong (stream, octets back)" (maybe [] (`wrongEchoes` sent) a === [])
    , says rep "terminated" "0x100,none,bye" ]

-- | Run 15 with drops: each reset and stop told once, with its code. Our
-- echo may have sent some of 8 before aioquic's STOP_SENDING arrives.
theirResetsDropped :: IO Property
theirResetsDropped = do
  (r, peer, snap) <- theirStreamsRunWith Ours (Just 21) "resets-server-drops" fourStreams
    ["--streams", "4", "--size", show (kib 128 :: Int), "--reset", "4:7", "--stop", "8:9"]
  streamRun r peer streamWindows fourStreams snap $ \_ outs rep -> conjoin
    [ says rep "streams-ok" "2", says rep "streams-bad" "", says rep "terminated" "0x100,none,bye"
    , says rep "resets-seen" "4:0,8:9", says rep "stops-seen" ""
    , counterexample "aioquic's reset" ([ () | StreamResetByPeer (StreamId 4) 7 <- outs ] === [()])
    , counterexample "aioquic's STOP_SENDING" ([ () | StreamStopSending (StreamId 8) 9 <- outs ] === [()]) ]

-- | Run 16 with drops.
ourResetsDropped :: IO Property
ourResetsDropped = do
  (r, peer, snap) <- ourResetsRun (Just 22) "resets-client-drops"
  a <- runApp r
  streamRun r peer streamWindows fourStreams snap $ \_ outs rep -> conjoin
    [ counterexample "echoes wrong (stream, octets back)" (maybe [] (`wrongEchoes` resetsWhole) a === [])
    , says rep "resets-seen" "4:7", says rep "stops-seen" "8:9"
    , counterexample "aioquic's resets" (sort [ (sid, code) | StreamResetByPeer (StreamId sid) code <- outs ] === [(4, 7), (8, 0)])
    , says rep "terminated" "0x100,none,bye" ]

------------------------------------------------------------------------
-- Run 23: a path MTU probe

-- | Run 14 with a client of ours that may send 1472 octets. aioquic
-- acknowledges the one probe, loopback carrying it, and our size is
-- 1472: nothing of ours is larger than 1200 before the probe, a PING and
-- PADDING alone; the data then goes in datagrams of 1472, and that is
-- the largest aioquic says it received.
ourStreamsProbed :: IO Property
ourStreamsProbed = do
  let sent = [ (sid, kib 128) | sid <- fourStreams ]
  (r, peer, snap) <- ourStreamsRunOf (interopSettings streamWindows) { csMaxDatagram = 1472 } Nothing "streams-client-probes"
    (\r -> forM_ sent $ \(sid, n) -> appCommand r (Put (StreamId sid) (payload sid n) True))
    (\_ -> pure ()) (echoedWhole sent)
  a <- runApp r
  mc <- connNow r
  streamRun r peer streamWindows fourStreams snap $ \ds _ rep ->
    let large = [ d | d <- ds, dWay d == Out, B.length (dBytes d) > 1200 ]
        framesIn d = concat [ fs | p <- dPkts d, Just fs <- [pkFrames p] ]
        padding f = case f of
          Padding _ -> True
          _ -> False
        isProbe d = filter (not . padding) (framesIn d) == [Ping]
        full = length [ () | d <- large, B.length (dBytes d) == 1472, Stream {} <- framesIn d ]
    in conjoin
      [ counterexample "echoes wrong (stream, octets back)" (maybe [] (`wrongEchoes` sent) a === [])
      , says rep "terminated" "0x100,none,bye"
      , counterexample "our datagram size" (fmap (pmSize . connPathMtu) mc === Just 1472)
      , counterexample "our probes, and the first large datagram" (map (B.length . dBytes) (filter isProbe large) === [1472] .&&. map isProbe (take 1 large) === [True])
      , counterexample ("full datagrams of data: " ++ show full) (full > 100)
      , says rep "largest-received" "1472" ]

------------------------------------------------------------------------
-- Run 24: our server's Retry

-- | Run 2's chain, after a Retry of ours. aioquic checks the Retry's tag
-- and that our retry_source_connection_id is the ID the Retry gave; its
-- next Initial goes to that ID with the token. The token validates its
-- address, so the whole flight goes at once: more than three times both
-- its datagrams, where run 2 is held at 3600 octets.
ourRetry :: IO Property
ourRetry = do
  sc <- serverConfig "interop-rsa5-4096" Nothing
  (r, peer) <- runServerWith defaultRunOpts { roRetry = True } "server-retry" sc
    (\dir port -> startPeer dir (PeerClient port "test/data/interop-rsa5-4096.root.pem" (Just "TLS_AES_128_GCM_SHA256") []))
    (\_ r -> closed r)
  ds <- runDgrams r
  base <- ourServer r peer "TLS_AES_128_GCM_SHA256"
  rep <- peerReport peer
  let packets w ty = [ p | d <- ds, dWay d == w, (_, Parsed p) <- parseDatagram 8 (dBytes d), packetType p == ty ]
      initials = [ (packetDcid p, packetToken p) | p <- packets In Initial ]
      flight = sum [ B.length (dBytes d) | d <- takeWhile ((== Out) . dWay) (drop 3 ds) ]
  pure $ conjoin
    [ base
    , counterexample "aioquic's Initial, our Retry, its next" (map dWay (take 3 ds) === [In, Out, In])
    , counterexample "the first Initial without a token" (map snd (take 1 initials) === [B.empty])
    , case packets Out Retry of
        [p] -> counterexample "the next to the Retry's ID" (map fst (take 1 (drop 1 initials)) === [packetScid p])
               .&&. counterexample "all after the first with its token" (nub (map snd (drop 1 initials)) === [packetToken p])
               .&&. says rep "param.retry_source_connection_id" (hex (packetScid p))
        ps -> counterexample ("our Retries: " ++ show (length ps)) False
    , counterexample ("our flight, at once: " ++ show flight) (flight > 3 * 2 * 1200) ]

------------------------------------------------------------------------
-- Runs 25-27: aioquic's client changes its IDs and addresses

-- | Run 13 with aioquic's client taking these steps on the way. All of
-- 'streamRun' holds, so nothing is lost, and every stream is whole.
steppedRun :: String -> [String] -> ([Dgram] -> [Output] -> M.Map String String -> Property) -> IO Property
steppedRun name steps check = do
  (r, peer, snap) <- theirStreamsRun name fourStreams (["--streams", "4", "--size", show (kib 128 :: Int)] ++ stepArgs steps)
  streamRun r peer streamWindows fourStreams snap $ \ds outs rep -> conjoin
    [ says rep "streams-ok" "4", says rep "streams-bad" "", says rep "terminated" "0x100,none,bye"
    , stepsTaken steps rep
    , check ds outs rep ]

stepArgs :: [String] -> [String]
stepArgs steps = concat [ ["--step", s] | s <- steps ]

stepsTaken :: [String] -> M.Map String String -> Property
stepsTaken steps rep = counterexample "aioquic's steps" (map actions (listed "steps" rep) === map actions steps)
  where actions = drop 1 . dropWhile (/= ':')

-- | A list in aioquic's report.
listed :: String -> M.Map String String -> [String]
listed k rep = filter (not . null) (splitOn ',' (M.findWithDefault "" k rep))

-- | aioquic changes the ID it sends to at these many octets received.
idSteps :: [String]
idSteps = ["65536:cid", "196608:cid", "327680:cid"]

-- | The IDs one side's 1-RTT datagrams went to, one for every stretch
-- with the same.
idsUsed :: Way -> [Dgram] -> [B.ByteString]
idsUsed w ds = stretches [ i | d <- ds, dWay d == w, Just i <- [datagramId d] ]

-- | Neighbours that are equal, once.
stretches :: Eq a => [a] -> [a]
stretches (a : as) = a : stretches (dropWhile (== a) as)
stretches [] = []

-- | aioquic went through this many of the IDs we gave it, in their
-- order, and none again once left. It retired each it left, and got
-- another from us for each.
idsChanged :: Int -> [Dgram] -> Property
idsChanged n ds =
  let -- each once: a probe may send them again
      given = nub [ (sq, i) | NewConnectionId sq _ i _ <- framesOf Out ds ]
  in conjoin
    [ counterexample "the IDs aioquic went on to" (drop 1 (idsUsed In ds) === map snd (take n given))
    , counterexample "the IDs it retired" (nub [ s | RetireConnectionId s <- framesOf In ds ] === take n [0 ..])
    , counterexample "the IDs we gave" (map fst given === take (3 + n) [1 ..]) ]

-- | Another ID from the same address is no move: no address is
-- challenged, and we keep to the one ID of aioquic's.
stayed :: [Dgram] -> [Output] -> M.Map String String -> Property
stayed ds outs rep = conjoin
  [ counterexample "our packets to one ID" (length (idsUsed Out ds) === 1)
  , says rep "cids-retired" "0"
  , counterexample "no challenge of ours" ([ x | PathChallenge x <- framesOf Out ds ] === [])
  , counterexample "no path but the first" (pathOutputs outs === []) ]

-- | Run 25.
theirIdChanges :: IO Property
theirIdChanges = steppedRun "ids-server" idSteps $ \ds outs rep -> idsChanged 3 ds .&&. stayed ds outs rep

pathOutputs :: [Output] -> [Output]
pathOutputs = filter $ \o -> case o of
  PathNew _ -> True
  PathValidated _ -> True
  PathActive _ -> True
  PathAbandoned _ -> True
  _ -> False

-- | Our server follows aioquic from address to address. At each move it
-- asks for both the address gone to and the one left, aioquic answers
-- every challenge, and 1200 octets are shown to reach each. That nothing
-- but this goes to an address left, that no address gets more than it
-- may, and that no two share an ID that should not, 'runProblems' says
-- of every run of our server's.
--
-- An address left is forgotten three PTOs after its last packet, so
-- whether that is before the run's end is the run's timing.
followed :: [Dgram] -> [Output] -> M.Map String String -> Property
followed ds outs rep =
  let route = stretches [ dPeer d | d <- ds, dWay d == In ]
      challenges = [ (x, (dPeer d, B.length (dBytes d))) | d <- ds, dWay d == Out, p <- dPkts d, Just fs <- [pkFrames p], PathChallenge x <- fs ]
      paths = pathOutputs outs
      moves = [ pathRemote p | PathActive p <- paths ]
      -- each move's outputs, to the next
      ended ps = case dropWhile (not . isActive) ps of
        _ : rest -> let (these, more) = break isActive rest in [ pathRemote p | PathValidated p <- these ] : ended more
        [] -> []
      isActive o = case o of
        PathActive _ -> True
        _ -> False
  in counterexample (unlines (map show paths)) $ conjoin
    [ counterexample "aioquic's addresses, by its own account" (map shown (nub route) === listed "addresses" rep)
    , counterexample "where we followed it" (moves === drop 1 route)
    , counterexample "validated at each move" (map (sort . nub) (ended paths) === [ sort [a, b] | (a, b) <- zip route (drop 1 route) ])
    , counterexample "each address new, then forgotten if at all" (accounted (take 1 route) paths === [])
    , counterexample "each challenge answered, once" (sort [ x | PathResponse x <- framesOf In ds ] === sort (map fst challenges))
    , counterexample "1200 octets to each address" (sort (nub [ a | (_, (a, n)) <- challenges, n >= 1200 ]) === sort (nub route)) ]
  where
    -- the outputs that do not fit the addresses held when they came
    accounted held ps = case ps of
      [] -> []
      o : rest -> case o of
        PathNew p | pathRemote p `notElem` held -> accounted (held ++ [pathRemote p]) rest
        PathAbandoned p | pathRemote p `elem` held -> accounted (held \\ [pathRemote p]) rest
        PathActive p | pathRemote p `elem` held -> accounted held rest
        PathValidated p | pathRemote p `elem` held -> accounted held rest
        _ -> o : accounted held rest

-- | As aioquic's report has it.
shown :: Address -> String
shown (Address ip port) = case ip of
  IPv4 w -> concatMap (\k -> show ((w `Bits.shiftR` k) Bits..&. 255) ++ (if k == 0 then ":" else ".")) [24, 16, 8, 0] ++ show port
  IPv6 _ _ -> show ip

-- | Run 26: aioquic goes on from another port with the same ID, as when
-- its NAT gives it one. The IDs stay as they are both ways, as Section
-- 9.5 allows. And the checks of our server's addresses bite
-- ('addressesBite').
theirRebinding :: IO Property
theirRebinding = steppedRun "rebinding-server" ["131072:127.0.0.1"] $ \ds outs rep -> conjoin
  [ followed ds outs rep
  , counterexample "one ID each way" ((length (idsUsed In ds), length (idsUsed Out ds)) === (1, 1))
  , addressesBite ds ]

-- | Run 27: aioquic moves to another IP address with another ID, and
-- back to the first with a third.
theirMigration :: IO Property
theirMigration = steppedRun "migration-server" ["131072:cid+127.0.0.2", "327680:cid+back"] $ \ds outs rep -> conjoin
  [ followed ds outs rep
  , counterexample "there and back" (length [ () | PathActive _ <- outs ] === 2)
  , idsChanged 2 ds ]

-- | On made-up records: more than three times what an address sent;
-- stream data to an address aioquic has left; and one ID at two
-- addresses, with and without one of ours from both. Each is named, and
-- what may be sent is not.
addressesBite :: [Dgram] -> Property
addressesBite ds =
  let a = Address (IPv4 1) 1
      b = Address (IPv4 2) 2
      made w at bytes n fs = Dgram w (Time 0) 0 bytes [Pkt ApplicationSpace (Just n) (Just fs)] 0 [] False at
      octets n = B.replicate n 0
      to i = B.cons 0x40 (B.replicate 30 i)
      -- an Initial with the token "made"
      tokened = B.concat ["\xc0\0\0\0\1\8", octets 8, "\0\4made\x40\x14", octets 20]
      moved = [made In a (to 1) 0 [Ping], made In b (to 1) 1 [Ping]]
      ids i = [made In a (to 1) 0 [Ping], made Out a (to 9) 0 [Ping], made In b (to i) 1 [Ping], made Out b (to 9) 1 [Ping]]
  in conjoin
    [ counterexample "three times, and one octet more"
        ([ length (addressProblems [made In a (octets 100) 0 [Ping], made Out a (octets n) 0 [Ping]]) | n <- [300, 301] ] === [0, 1])
    , counterexample "an address validated by a Handshake packet that can be read only"
        ([ length (addressProblems [(made In a (octets 100) 0 []) { dPkts = [Pkt HandshakeSpace (Just 0) fs] }, made Out a (octets 1200) 0 [Ping]]) | fs <- [Just [Ping], Nothing] ] === [0, 1])
    , counterexample "and not by a token no Retry of ours gave"
        (length (addressProblems [made In a tokened 0 [], made Out a (octets 1200) 0 [Ping]]) === 1)
    , counterexample "an address validated by the answer to its own challenge only"
        ([ length (addressProblems [ made In a (octets 100) 0 [Ping], made Out a (octets 100) 0 [PathChallenge "12345678"]
                                   , made In b (octets 100) 1 [PathResponse x], made Out a (octets 1200) 1 [Ping] ]) | x <- ["12345678", "87654321"] ] === [0, 1])
    , counterexample "a stream to the address left"
        ([ length (misdirected (moved ++ [made Out at (to 9) 0 fs])) | (at, fs) <- [(b, [Stream 0 0 "x" False]), (a, [PathChallenge "12345678", Padding 9]), (a, [Stream 0 0 "x" False])] ] === [0, 0, 1])
    , counterexample "an older packet from the address left moves nothing"
        (length (misdirected (reverse moved ++ [made Out a (to 9) 0 [Ping]])) === 1)
    , counterexample "an ID at two addresses" ([ length (sharedIds (ids i)) | i <- [1, 2] ] === [0, 1])
    , counterexample "the run has 1-RTT IDs to judge" (not (null (idsUsed Out ds))) ]

------------------------------------------------------------------------
-- Runs 28 and 29: our client's address, and aioquic's server's IDs

-- | Run 14 with something to do each turn, and steps for aioquic's
-- server. The checks are asked for once the run is over.
ourSteps :: String -> [String] -> (Run -> IO ()) -> IO ([Dgram] -> [Output] -> M.Map String String -> Property) -> IO Property
ourSteps name steps drive checks = do
  let sent = [ (sid, kib 128) | sid <- fourStreams ]
  (r, peer, snap) <- ourStreamsRunMore (stepArgs steps) (interopSettings streamWindows) Nothing name
    (\r -> forM_ sent $ \(sid, n) -> appCommand r (Put (StreamId sid) (payload sid n) True))
    drive (echoedWhole sent)
  a <- runApp r
  check <- checks
  streamRun r peer streamWindows fourStreams snap $ \ds outs rep -> conjoin
    [ counterexample "echoes wrong (stream, octets back)" (maybe [] (`wrongEchoes` sent) a === [])
    , says rep "terminated" "0x100,none,bye"
    , stepsTaken steps rep
    , check ds outs rep ]

-- | Our client goes on from another port, once 32 KiB of a stream are
-- back, and is not told. aioquic challenges the new address and we
-- answer, with the same octets and in 1200, from the port we now have;
-- by its account that validates it, and is the address it sends to.
ourRebinding :: IO Property
ourRebinding = do
  ports <- newIORef []
  ourSteps "rebinding-client" [] (\r -> do
      before <- readIORef ports
      ma <- runApp r
      when (null before && maybe False ((> kib 32) . maybe 0 (B.length . slReceived) . streamLog (StreamId 0)) ma) $
        rebind r >> runPorts r >>= writeIORef ports) $ do
    ours <- readIORef ports
    pure $ \ds outs rep ->
      let asked = [ x | PathChallenge x <- framesOf In ds ]
          answers = [ (x, B.length (dBytes d)) | d <- ds, dWay d == Out, p <- dPkts d, Just fs <- [pkFrames p], PathResponse x <- fs ]
      in conjoin
        [ counterexample "aioquic's challenge, and our answer" (length asked === 1 .&&. answers === [ (x, 1200) | x <- asked ])
        , counterexample "our two addresses, by aioquic's account" (length ours === 2 .&&. listed "paths" rep === [ "127.0.0.1:" ++ show p ++ ":True" | p <- ours ])
        , counterexample "our core has one path" (pathOutputs outs === []) ]

-- | Run 29: run 25 the other way about.
theirServerIdChanges :: IO Property
theirServerIdChanges = ourSteps "ids-client" idSteps (\_ -> pure ()) $ pure $ \ds outs rep -> idsChanged 3 ds .&&. stayed ds outs rep
