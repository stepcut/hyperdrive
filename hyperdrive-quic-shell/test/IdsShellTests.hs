{-# LANGUAGE OverloadedStrings #-}
-- | Connection IDs and stateless resets between two shells
-- (docs/quic-design.md, "Step 5: the endpoint", part 5a).
module IdsShellTests (idsShellTests) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Maybe (fromMaybe)
import Data.Word (Word64)
import Hyperdrive.QUIC.Connection (connKeys, connOurId, connPeerId, connResetTokens, connState)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..), encodeFrames)
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Packet (Discard(FixedBitZero), PacketType(Handshake), longHeader)
import Hyperdrive.QUIC.Shell
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.TLS.QUIC (PacketKeys)
import Harness
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

idsShellTests :: TestTree
idsShellTests = testGroup "Connection IDs and stateless resets between two shells (step 5, part 5a)"
  [ testProperty "both sides move to new IDs of the other's, and go on" (once bothMove)
  , testProperty "a datagram ending in the token in use, its first packet not opened: drained, silent, the rest of it not looked at" (once resets)
  , testProperty "under 21 octets, another ending, or the token of an ID not in use: only a packet dropped" (once notResets)
  , testProperty "a first packet that opens is no stateless reset, whatever it ends with" (once openedIsNot)
  ]

-- | A side's 1-RTT write key, and its phase.
oneRttOf :: Link -> End -> IO (PacketKeys, Bool)
oneRttOf l e = do
  c <- connOf l e
  case K.writeKey ApplicationSpace (connKeys c) of
    Just (k, phase) -> (\ks -> (fromMaybe (error "no key") ks, phase)) <$> keyFor (shellOf l e) k
    Nothing -> fail "no 1-RTT key"

-- | A packet from the server, sealed by the test, to the client's
-- handshake ID.
fromServer :: Link -> Word64 -> [Frame] -> IO ByteString
fromServer l pn frames = do
  (keys, phase) <- oneRttOf l TheServer
  ConnectionId cid <- connOurId <$> connOf l TheClient
  sealOneRtt keys phase cid pn (encodeFrames frames)

-- | A datagram to the client: what it sent and its outputs.
toClient :: Link -> ByteString -> IO Sent
toClient l d = receive (lClient l) t0 clientPath d

-- the server's next ID, which retires those before it, and one in reserve
moving, spare :: ByteString -> Frame
moving = NewConnectionId 4 4 "server-4"
spare = NewConnectionId 5 4 "server-5"

inUseToken, spareToken :: ByteString
inUseToken = B.replicate 16 0xc4
spareToken = B.replicate 16 0xc5

-- | A link whose client has been moved to an ID with the token given;
-- 'spareToken' is an ID's that it has and does not use.
movedTo :: ByteString -> IO Link
movedTo token = do
  l <- start defaultSetup
  flush l
  _ <- toClient l =<< fromServer l 1000 [moving token, spare spareToken]
  pure l

-- | Each side told by the other to retire its IDs, over the link: what
-- it sends goes to the new one and is opened there.
bothMove :: Property
bothMove = conjoin [ ioProperty (moves TheClient), ioProperty (moves TheServer) ]
  where
    moves e = do
      l <- start defaultSetup
      flush l
      let other = if e == TheClient then TheServer else TheClient
      -- an ID the other side has been routing since the handshake, by
      -- its own NEW_CONNECTION_ID sent again with a Retire Prior To
      recs <- records l
      let issued = [ (n, i, t) | r <- recs, rFrom r == other, p <- rPkts r, NewConnectionId n _ i t <- fromMaybe [] (pkFrames p) ]
      (i2, t2) <- case [ (i, t) | (2, i, t) <- issued ] of
        x : _ -> pure x
        [] -> fail "no ID of sequence number 2"
      -- in the place of a PING of its own, lost, so that the ACK is of a
      -- packet it sent
      inputAt l other (Probe 0)
      _ <- held l e
      lost <- concatMap rPkts . drop (length recs) <$> records l
      pn <- case [ n | p <- lost, Just n <- [pkNumber p] ] of
        [n] -> pure n
        ns -> fail ("the PING lost: " ++ show ns)
      (keys, phase) <- oneRttOf l other
      ConnectionId mine <- connOurId <$> connOf l e
      d <- sealOneRtt keys phase mine pn (encodeFrames [NewConnectionId 2 2 i2 t2])
      deliver l e d
      out <- held l other
      moved <- connPeerId <$> connOf l e
      token <- connResetTokens (if e == TheServer then path else clientPath) <$> connOf l e
      mapM_ (deliver l other) out
      inputAt l e (Probe 0)
      ping <- held l other
      mapM_ (deliver l other) ping
      so <- outputsOf l other
      s <- connState <$> connOf l other
      let new = ConnectionId i2
          to bs = B.take (B.length i2) (B.drop 1 bs)
      pure $ conjoin
        [ length issued === 3
        , moved === new, token === [ResetToken t2]
        , counterexample "sent to the new ID" (length (out ++ ping) >= 2 .&&. all ((== new) . ConnectionId . to) (out ++ ping))
        , counterexample "opened there" (dropsOf so === [])
        , counterexample "the two retired replaced" (sum [ n | ToEndpoint (WantIds n) <- so ] === 5)
        , s === Confirmed ]

-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # An endpoint detects a potential Stateless Reset using the trailing 16
-- # bytes of the UDP datagram.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # If the last 16 bytes of the datagram are identical in value to a
-- # stateless reset token, the endpoint MUST enter the draining period
-- # and not send any further packets on this connection.
resets :: Property
resets = conjoin
  [ counterexample name . ioProperty $ do
      l <- movedTo inUseToken
      ConnectionId cid <- connOurId <$> connOf l TheClient
      (sent, outs) <- toClient l (front cid <> inUseToken)
      c <- connOf l TheClient
      pure $ conjoin [ dropsOf outs === [why], connState c === Draining, sent === [], length [ () | DrainingUntil _ _ <- outs ] === 1 ]
  | (name, front, why) <-
      [ ("to an ID not ours", const (B.cons 0x41 (B.replicate 20 0x99)), WrongConnectionId)
      , ("the least there is", const (B.cons 0x41 (B.replicate 4 0x99)), TooShortToSample)
      , ("to our ID, not opened", \cid -> B.cons 0x41 cid <> B.replicate 20 0x99, Undecryptable)
      , ("a Fixed Bit of zero", const (B.replicate 21 0), Unparseable FixedBitZero)
      , ("another version's", const (B.pack [0xc0, 0x0a, 0x1a, 0x2a, 0x3a, 0, 0] <> B.replicate 14 0x99), UnknownVersion)
      , ("a Version Negotiation's", const (B.pack [0xc0, 0, 0, 0, 0, 0, 0] <> B.replicate 14 0x99), UnknownVersion)
      , ("a packet of keys gone, and another after it", \cid ->
            longHeader Handshake cid "server-0" "" 2 0 40 <> B.replicate 40 0x99 <> B.cons 0x41 cid <> B.replicate 20 0x99, KeysDiscarded) ] ]

notResets :: Property
notResets = conjoin
  [ counterexample name . ioProperty $ do
      l <- movedTo inUseToken
      (sent, outs) <- toClient l datagram
      c <- connOf l TheClient
      pure $ conjoin [ length (dropsOf outs) === 1, connState c === Confirmed, sent === [], connResetTokens clientPath c === [ResetToken inUseToken] ]
  | (name, datagram) <-
      [ ("20 octets", B.cons 0x41 (B.replicate 3 0x99) <> inUseToken)
      , ("an octet after the token", junk <> inUseToken <> "x")
      , ("its last bit another", junk <> B.init inUseToken <> B.singleton 0xc5)
      , ("the token of the ID in reserve", junk <> spareToken) ] ]
  where junk = B.cons 0x41 (B.replicate 20 0x99)

-- | The token is the packet's own tag, so the two differ only in that it
-- opens.
openedIsNot :: Property
openedIsNot = ioProperty $ do
  first <- start defaultSetup
  flush first
  ping <- fromServer first 1001 [Ping]
  let token = B.takeEnd 16 ping
  _ <- toClient first =<< fromServer first 1000 [moving token, spare spareToken]
  (_, outs) <- toClient first ping
  c <- connOf first TheClient
  -- the same end after a packet that does not
  (_, outs2) <- toClient first (B.cons 0x41 (B.replicate 20 0x99) <> token)
  c2 <- connOf first TheClient
  pure $ conjoin [ dropsOf outs === [], connState c === Confirmed, connResetTokens clientPath c === [ResetToken token]
                 , length (dropsOf outs2) === 1, connState c2 === Draining ]
