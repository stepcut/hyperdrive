{-# LANGUAGE OverloadedStrings #-}
-- | The handshake against aioquic 1.3.0 over loopback UDP
-- (docs/quic-design.md, "Part 3.4" and its changes after Fable's
-- review): the differential test of the TLS key handoff. Every earlier
-- test runs our client against our server, so a key at the wrong level,
-- direction or suite on both of our sides passes there; aioquic's TLS
-- and QUIC are its own.
--
-- Run by scripts/interop-aioquic, or the flake check interop-aioquic;
-- needs AIOQUIC_PEER and a python3 with aioquic.
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (intToDigit)
import qualified Data.Map.Strict as M
import Data.Word (Word8)
import Driver
import Harness (Pkt(..))
import Hyperdrive.QUIC.Connection (connDiscarded, connBuffered, connOurId, connPeerParameters)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Error (TransportError(..))
import Hyperdrive.QUIC.Frame (Frame(..))
import Hyperdrive.QUIC.Packet (Discard(..), Packet(..), PacketType(..), Parsed(..), parseDatagram)
import Hyperdrive.QUIC.Shell (shellConn, wipedAtFree)
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.QUIC.TransportParameters (TransportParameters(..))
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck

suites :: [String]
suites = ["TLS_AES_128_GCM_SHA256", "TLS_AES_256_GCM_SHA384", "TLS_CHACHA20_POLY1305_SHA256"]

main :: IO ()
main = defaultMain $ testGroup "Interop with aioquic (step 2, part 3.4)"
  [ testGroup "aioquic's client to our server"
      ([ testProperty s (once (ioProperty (toOurServer s))) | s <- suites ]
       ++ [ testProperty "a 5-certificate chain past 3 x 1200 (run 2)" (once (ioProperty chain)) ])
  , testGroup "our client to aioquic's server"
      ([ testProperty s (once (ioProperty (toTheirServer s False))) | s <- suites ]
       ++ [ testProperty "after aioquic's Retry (run 4)" (once (ioProperty (toTheirServer "TLS_AES_128_GCM_SHA256" True)))
          , testProperty "no common ALPN: aioquic's close in an Initial (run 5)" (once (ioProperty noAlpn)) ])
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

-- | What every run checks on our side: the invariants, the drops, no
-- key left after Shutdown.
common :: Int -> [Output] -> Property
common live outs = conjoin
  [ counterexample "only E2's and C3's drops" (filter (not . allowedDrop) [ d | Dropped d <- outs ] === [])
  , counterexample "no key left after Shutdown" (live === 0) ]

withLogs :: Run -> [String] -> Property -> Property
withLogs r problems p = counterexample ("logs: " ++ runLogDir r) $
  counterexample (unlines problems) (null problems) .&&. p

------------------------------------------------------------------------
-- Run 1: aioquic's client to our server, each suite

toOurServer :: String -> IO Property
toOurServer suite = do
  sc <- serverConfig "ec" (Just (BC.pack suite))
  (r, peer) <- runServer ("server-" ++ suite) sc
    (\dir port -> startPeer dir (PeerClient port "test/data/ec.pem" (Just suite)))
    (\peer r -> (||) <$> closed r <*> peerExited peer)
  ourServer r peer suite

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
    -- review C1: aioquic's close is an APPLICATION_CLOSE (0x1d), code 0;
    -- the core keeps it as a transport code, marked only by no frame type
    , counterexample "aioquic's application close, code 0"
        ([ (closedBy x, closeCode x, closeFrame x) | Closed x <- outs ] === [(Peer, TransportError 0, Nothing)])
    , common live outs ]

------------------------------------------------------------------------
-- Run 2: the RSA-4096 chain, past the amplification limit

chain :: IO Property
chain = do
  sc <- serverConfig "interop-rsa5-4096" Nothing
  (r, peer) <- runServer "server-chain" sc
    (\dir port -> startPeer dir (PeerClient port "test/data/interop-rsa5-4096.root.pem" (Just "TLS_AES_128_GCM_SHA256")))
    (\peer r -> (||) <$> closed r <*> peerExited peer)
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
    (\dir -> startPeer dir (PeerServer "test/data/ec.pem" "test/data/ec.key" (Just suite) retry))
    (\peer r -> (||) <$> closed r <*> peerExited peer)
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
    , counterexample "aioquic's application close, code 0"
        ([ (closedBy x, closeCode x, closeFrame x) | Closed x <- outs ] === [(Peer, TransportError 0, Nothing)])
    , if retry
        then conjoin
          [ counterexample "one Retry from aioquic" (length retries === 1)
          , counterexample "its retry_source_connection_id checked and kept"
              ((tpRetrySourceConnectionId =<< connPeerParameters c) /= Nothing) ]
        else counterexample "no Retry" (retries === [])
    , common live outs ]

------------------------------------------------------------------------
-- Run 5: no common ALPN

noAlpn :: IO Property
noAlpn = do
  cc <- clientConfig ["h3"]
  (r, peer) <- runClient "client-no-alpn" cc
    (\dir -> startPeer dir (PeerServer "test/data/ec.pem" "test/data/ec.key" Nothing False))
    (\peer r -> (||) <$> closed r <*> peerExited peer)
  outs <- runOutputs r
  ds <- runDgrams r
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
        ([ (closedBy x, closeCode x, closeFrame x) | Closed x <- outs ] === [(Peer, TransportError 0x128, Just 6)])
    , counterexample ("in an Initial under 1200 octets: " ++ show closeIn) (any (< 1200) closeIn)
    , counterexample "nothing dropped" ([ d | Dropped d <- outs ] === [])
    , counterexample "no key left after Shutdown" (live === 0) ]
