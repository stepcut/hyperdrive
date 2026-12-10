{-# LANGUAGE OverloadedStrings #-}
-- | The handshake and closing against aioquic 1.3.0 over loopback UDP
-- (docs/quic-design.md, "Part 3.4" and "Part 4c", with their changes
-- after Fable's reviews): the differential test of the TLS key handoff,
-- and of our CONNECTION_CLOSE, draining and idle timeout. Every earlier
-- test runs our client against our server, so a mistake both of our
-- sides share passes there; aioquic's TLS and QUIC are its own.
--
-- Run by scripts/interop-aioquic, or the flake check interop-aioquic;
-- needs AIOQUIC_PEER and a python3 with aioquic.
module Main (main) where

import qualified Data.Bits as Bits
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (intToDigit)
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word64, Word8)
import Control.Monad (when)
import Driver
import GHC.Clock (getMonotonicTimeNSec)
import Harness (Pkt(..), later)
import Hyperdrive.QUIC.Connection (Conn, connDiscarded, connBuffered, connKeys, connOurId, connPeerParameters, connSpace, connState)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error (TransportError(..))
import Hyperdrive.QUIC.Frame (Frame(..))
import Hyperdrive.QUIC.Packet (Discard(..), Packet(..), PacketType(..), Parsed(..), parseDatagram)
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Shell (shellConn, wipedAtFree)
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters (TransportParameters(..))
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck

suites :: [String]
suites = ["TLS_AES_128_GCM_SHA256", "TLS_AES_256_GCM_SHA384", "TLS_CHACHA20_POLY1305_SHA256"]

main :: IO ()
main = defaultMain $ testGroup "Interop with aioquic (step 2, parts 3.4 and 4c)"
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
drained :: Word64 -> CloseCode -> [Dgram] -> [Output] -> [State] -> Property
drained threePto code ds outs states =
  case [ d | d <- ds, dWay d == In, any (any isClose . fromMaybe [] . pkFrames) (dPkts d) ] of
    carrier : _ -> conjoin
      [ counterexample "draining ends three PTOs after aioquic's close"
          ([ t | DrainingUntil t <- outs ] === [later (dTime carrier) threePto])
      , counterexample "nothing of ours after it"
          ([ B.length (dBytes d) | d <- ds, dWay d == Out, dEntry d > dEntry carrier ] === [])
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

withLogs :: Run -> [String] -> Property -> Property
withLogs r problems p = counterexample ("logs: " ++ runLogDir r) $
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
  pure $ withLogs r problems $ conjoin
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
    , drained 165 (ApplicationCode 0) ds outs states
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
  live <- finish r peer
  rep <- peerReport peer
  let ConnectionId ours = connOurId c
      retries = [ () | d <- ds, dWay d == In, (_, Parsed p) <- parseDatagram 8 (dBytes d), packetType p == Retry ]
  pure $ withLogs r problems $ conjoin
    [ says rep "handshake" "completed"
    , says rep "suite" (drop 4 suite)
    , says rep "param.initial_source_connection_id" (hex ours)
    , q13Decoded rep
    , counterexample "confirmed on HANDSHAKE_DONE" (Confirmed `elem` states)
    , counterexample "Initial and Handshake keys discarded" (all (`elem` connDiscarded c) [InitialSpace, HandshakeSpace])
    -- the script's server.close() at its end: an application close
    -- in 1-RTT, code 0, as aioquic's client sends (review C1)
    , drained 165 (ApplicationCode 0) ds outs states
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
  live <- finish r peer
  rep <- peerReport peer
  -- review G3: the close comes in a 73-octet Initial, which a client
  -- takes (only a server checks the 1200 minimum)
  let closeIn = [ B.length (dBytes d) | d <- ds, dWay d == In
                                      , Pkt InitialSpace _ (Just fs) <- dPkts d, ConnectionClose {} <- fs ]
  pure $ withLogs r problems $ conjoin
    [ says rep "handshake" "failed"
    , counterexample "handshake_failure (0x0128) from aioquic, for its CRYPTO frame"
        (drained 90 (TransportCode (TransportError 0x128) 6) ds outs states)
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

serverCloses :: IO Property
serverCloses = do
  sc <- serverConfig "ec" (Just "TLS_AES_128_GCM_SHA256")
  -- aioquic's first ACK of our 1-RTT packets, the first of which holds
  -- HANDSHAKE_DONE: it is confirmed (part 4 review C3)
  stop <- closingWhen (\r -> maybe False (isJust . S.largestAcked . connSpace ApplicationSpace) <$> connNow r) 0x100 "bye"
  (r, peer) <- runServer "close-server" sc
    (\dir port -> startPeer dir (PeerClient port "test/data/ec.pem" (Just "TLS_AES_128_GCM_SHA256") ["--wait-close", "2"]))
    stop
  closingRun r peer [] $ \ds outs states rep -> do
    let (frames, sends, same, _) = closeSent ds
    quiet <- quietAfterOurClose r ds
    pure $ conjoin
      [ says rep "handshake" "completed", says rep "confirmed" "True"
      , says rep "terminated" "0x100,none,bye"
      , counterexample "our close: one 1-RTT packet, 0x1d with its phrase"
          (frames === [(ApplicationSpace, [ConnectionClose 0x100 Nothing "bye"])])
      , counterexample "sent once" ((sends, same) === (1, True))
      , closingEnded 165 ds outs
      , [ c | Closed (ClosedByUs c _) <- outs ] === [ApplicationCode 0x100]
      , counterexample ("closing, then the end: " ++ show states) (endsWith Closing states)
      , quiet ]

-- | Our closing ran three PTOs from the close, and nothing but the close
-- went after it.
closingEnded :: Word64 -> [Dgram] -> [Output] -> Property
closingEnded threePto ds outs = case ourCloses ds of
  c : _ -> conjoin
    [ counterexample "closing ends three PTOs after our close"
        ([ t | ClosingUntil t <- outs ] === [later (dTime c) threePto])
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
  pure $ withLogs r problems $ p .&&. common drops live outs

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
      , closingEnded 90 ds outs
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
      , closingEnded 90 ds outs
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
  closingRun r peer [] $ \ds outs states rep -> do
    let (frames, sends, _, size) = closeSent ds
    pure $ conjoin
      [ says rep "handshake" "failed", says rep "alpn" "None"
      , says rep "terminated" "0x178,0x6,TLS alert"
      , counterexample "our close: one Initial, 0x0178 for its CRYPTO frame"
          (frames === [(InitialSpace, [ConnectionClose 0x178 (Just 6) "TLS alert"])])
      , counterexample "unpadded" (size < 1200), sends === 1
      , closingEnded 90 ds outs
      , [ r' | Closed r' <- outs ] === [ClosedByUs (TransportCode (TransportError 0x178) 6) "TLS alert"]
      , counterexample ("closing, then the end: " ++ show states) (endsWith Closing states) ]

------------------------------------------------------------------------
-- Runs 9 and 10: idle

-- | Both sides end on their own idle timeout of 1 s, silently: ours
-- 1000-1100 ms after the last datagram we received, with nothing
-- ack-eliciting sent after it and no close at all; aioquic's its own,
-- 950-1150 ms after its last receipt. aioquic ends about 20 ms after
-- us, our ACK delay (part 4c review G4).
idleEnded :: Run -> [Dgram] -> [Output] -> M.Map String String -> IO Property
idleEnded r ds outs rep = do
  ended <- runEnded r
  let ins = [ d | d <- ds, dWay d == In ]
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
    , counterexample ("ours ended " ++ show ms ++ " ms after the last datagram") (ms >= 1000 && ms <= 1100)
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
  pure $ withLogs r problems $ conjoin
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
                when (now - before >= 50000000) $ writeIORef lastProbe now >> inputNow r Probe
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
