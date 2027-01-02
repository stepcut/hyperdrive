{-# LANGUAGE OverloadedStrings #-}
-- | What a log is given by the shell (docs/quic-design.md, step 6, part
-- 6f): every packet dropped, in its order; the observers each told; and
-- the key log. The events themselves are checked beside every shell of
-- the harness ('QlogFeed').
module LogShellTests (logShellTests) where

import Control.Monad (void)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.List (sort)
import Data.Maybe (fromMaybe)
import HandshakeTests (untilFinished)
import Harness
import Hyperdrive.QUIC.Connection (connKeys)
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Frame (Frame(..), encodeFrames)
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Packet (Packet(..), PacketType(..), Parsed(..), longHeader, parseDatagram)
import Hyperdrive.QUIC.Shell
import Hyperdrive.QUIC.Space (SpaceKind(..))
import Hyperdrive.TLS.QUIC (packetKeysSecret)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

logShellTests :: TestTree
logShellTests = testGroup "What a log is given (step 6, part 6f)"
  [ testProperty "a packet, then that packet between two that are dropped: told of all, in their order" (once dropsInOrder)
  , testProperty "a close, and the packets after it in its datagram: told of each" (once dropsAfterClose)
  , testProperty "two observers: each told of every step, in the order in which they were added" (once twoObservers)
  , testProperty "the key log: the same lines at both ends, and the secrets are those of the keys in use" (once keyLogged)
  , testProperty "the key log of a handshake that the client's Finished fails: still every line" (once failedLogged)
  ]

-- | A link whose shells' configurations are changed first.
startWith :: (ShellConfig -> IO ShellConfig) -> (ShellConfig -> IO ShellConfig) -> IO Link
startWith server client = do
  sc <- server =<< serverConfigFor defaultSetup
  cc <- client =<< clientConfigFor defaultSetup
  newClient cc t0 (clientStartFor defaultSetup) >>= \r -> case r of
    Right (c, sent@(Outgoing _ d _ : _, _)) -> do
      s <- serverFor sc defaultSetup t0 d
      newLink t0 (suClientDcid defaultSetup) s c sent
    _ -> fail "the client did not start"

-- | What the steps were for packets: each opened, or dropped and why.
packetSteps :: IORef [Either DropReason SpaceKind] -> Observer
packetSteps ref _ i _ outs = modifyIORef ref (reverse told ++)
  where
    told = case ([ Left r | Dropped r <- outs ], i) of
      ([], PacketOpened _ o _) -> [Right (opLevel o)]
      (drops, _) -> drops

-- | The server's first datagram is an Initial and a Handshake packet.
-- The client has discarded its Initial keys by the third: it answered
-- the second.
dropsInOrder :: Property
dropsInOrder = ioProperty $ do
  steps <- newIORef []
  l <- startWith pure (pure . addStepObserver (packetSteps steps))
  deliverAll l TheServer
  ds <- held l TheClient
  case ds of
    d : _ | [(_, Parsed i), (_, Parsed _)] <- parseDatagram 8 d -> do
      let initial = B.take (packetEnd i) d
      deliver l TheClient initial
      deliver l TheClient (d <> initial)
      told <- reverse <$> readIORef steps
      pure $ told === [Right InitialSpace, Left DuplicatePacket, Right HandshakeSpace, Left KeysDiscarded]
    _ -> pure (counterexample "the server's first datagram: an Initial and a Handshake packet" False)

-- | The server closes before the client has its flight, in a datagram of
-- a packet at each level.
dropsAfterClose :: Property
dropsAfterClose = ioProperty $ do
  steps <- newIORef []
  l <- startWith pure (pure . addStepObserver (packetSteps steps))
  deliverAll l TheServer
  _ <- held l TheClient
  inputAt l TheServer (Shutdown 0x100 "bye")
  mapM_ (deliver l TheClient) =<< held l TheClient
  told <- reverse <$> readIORef steps
  pure $ told === [Right InitialSpace, Left AfterClose, Left AfterClose]

twoObservers :: Property
twoObservers = ioProperty $ do
  told <- newIORef []
  let observer name _ i _ _ = modifyIORef told ((name :: String, takeWhile (/= ' ') (show i)) :)
  l <- startWith (pure . addStepObserver (observer "second") . withStepObserver (observer "first")) pure
  flush l
  ts <- reverse <$> readIORef told
  let (firsts, seconds) = ([ i | ("first", i) <- ts ], [ i | ("second", i) <- ts ])
  pure $ counterexample "steps" (length firsts > 4)
    .&&. firsts === seconds
    .&&. map fst ts === take (length ts) (cycle ["first", "second"])

-- | The lines given to a key log, in order.
keysTo :: IORef B.ByteString -> ShellConfig -> IO ShellConfig
keysTo ref = withKeyLog (\ls -> modifyIORef ref (<> ls))

linesOf :: IORef B.ByteString -> IO [[B.ByteString]]
linesOf ref = sort . map BC.words . BC.lines <$> readIORef ref

keyLogged :: Property
keyLogged = ioProperty $ do
  (server, client) <- (,) <$> newIORef B.empty <*> newIORef B.empty
  l <- startWith (keysTo server) (keysTo client)
  flush l
  (s, c) <- (,) <$> linesOf server <*> linesOf client
  conn <- connOf l TheServer
  used <- mapM (\k -> maybe (pure Nothing) (fmap Just . packetKeysSecret) =<< maybe (pure Nothing) (keyFor (lServer l)) k)
    [fst <$> K.writeKey ApplicationSpace (connKeys conn)]
  pure $ counterexample (show s) $
    s === c
    .&&. [ name | [name, _, _] <- s ] === secretNames
    .&&. [ Just x | ["SERVER_TRAFFIC_SECRET_0", _, x] <- s ] === map (fmap hex) used
  where hex = BL.toStrict . BB.toLazyByteString . BB.byteStringHex

-- | TLS 1.3's secrets without early data.
secretNames :: [B.ByteString]
secretNames = ["CLIENT_HANDSHAKE_TRAFFIC_SECRET", "CLIENT_TRAFFIC_SECRET_0", "EXPORTER_SECRET", "SERVER_HANDSHAKE_TRAFFIC_SECRET", "SERVER_TRAFFIC_SECRET_0"]

-- | A Finished of zeros in the client's place.
failedLogged :: Property
failedLogged = ioProperty $ do
  (server, client) <- (,) <$> newIORef B.empty <*> newIORef B.empty
  l <- startWith (keysTo server) (keysTo client)
  _ <- untilFinished l
  c <- connOf l TheClient
  keys <- maybe (pure Nothing) (keyFor (lClient l) . fst) (K.writeKey HandshakeSpace (connKeys c))
  let header = longHeader Handshake (suServerId defaultSetup) (suClientScid defaultSetup) B.empty 2 9 (B.length payload + 16)
      payload = encodeFrames [Crypto 0 (B.pack [20, 0, 0, 32] <> B.replicate 32 0)]
  forged <- sealWith (fromMaybe (error "no Handshake key") keys) (OutPacket HandshakeSpace (K.KeyId 0) 9 header (B.length header - 2) payload)
  deliver l TheServer forged
  so <- outputsOf l TheServer
  flush l
  (s, t) <- (,) <$> linesOf server <*> linesOf client
  void (shutdown l)
  pure $ counterexample "closed by TLS" (not (null (closesSent so)))
    .&&. s === t .&&. [ name | [name, _, _] <- s ] === secretNames
