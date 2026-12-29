{-# LANGUAGE OverloadedStrings #-}
-- | The UDP socket (docs/quic-design.md, step 6, part 6c): what is asked
-- of the system, against one that refuses; then real sockets, on
-- loopback; and what needs interfaces of our own, in a network namespace.
module UDPTests (udpTests, namespaceMain) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad
import Data.Char (digitToInt)
import Data.Bits (complement, testBit, shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.IORef
import Data.List (isInfixOf, isPrefixOf, nub)
import Data.Maybe (isNothing)
import Data.Word (Word16, Word32, Word64, Word8)
import Foreign.C.Error
import Hyperdrive.QUIC.Connection.Types (Address(..), IP(..), PathInfo(..))
import Hyperdrive.Server.UDP
import qualified Network.Socket as S
import qualified Network.Socket.ByteString as SB
import System.Directory (getSymbolicLinkTarget)
import System.Environment (getEnvironment, getExecutablePath, lookupEnv, unsetEnv, withArgs)
import System.Exit (ExitCode(..))
import System.IO (hPutStrLn, stderr)
import System.Process (callCommand, readProcessWithExitCode)
import System.Timeout (timeout)
import Test.QuickCheck hiding ((.&.))
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

udpTests :: TestTree
udpTests = testGroup "udp" [opening, loopback, addresses, namespaced]

------------------------------------------------------------------------------
-- What is asked of the system
------------------------------------------------------------------------------

data Asked = Opened Family | Set Option Int | Bound Address
  deriving (Eq, Show)

-- | The real system, refusing what is said, with what was asked of it, the
-- lines said, and whether its sockets were left open. Its buffers are
-- granted up to a limit.
fakeSystem :: Int -> (Asked -> Maybe Errno) -> S.SockAddr
           -> IO (Either IOException UdpFacts, [Asked], [String], [Bool])
fakeSystem limit refuse wanted = do
  asked <- newIORef []
  said <- newIORef []
  sockets <- newIORef []
  granted <- newIORef (0 :: Int)
  let ask what act = do
        modifyIORef asked (what :)
        maybe act (pure . Left) (refuse what)
      sys = System
        { sysSocket = \f -> ask (Opened f) $ do
            r <- sysSocket theSystem f
            either (const (pure ())) (\s -> modifyIORef sockets (s :)) r
            pure r
        , sysSet = \s o v -> either id (const eOK) <$> ask (Set o v) (do
            when (o `elem` [ReceiveBufferForced, SendBufferForced]) (writeIORef granted v)
            when (o `elem` [ReceiveBuffer, SendBuffer]) (writeIORef granted (min limit v))
            e <- if o `elem` [ReceiveBufferForced, SendBufferForced] then pure eOK else sysSet theSystem s o v
            pure (if e == eOK then Right () else Left e))
        , sysGet = \_ _ -> Right <$> readIORef granted
        , sysBind = \s a -> either id (const eOK) <$> ask (Bound a) (do
            e <- sysBind theSystem s a
            pure (if e == eOK then Right () else Left e))
        , sysLabels = pure (Just 1)
        }
  r <- try (openWith sys defaultUdpSettings (\l -> modifyIORef said (l :)) wanted)
  open <- mapM (\s -> S.withFdSocket s (pure . (>= 0))) =<< readIORef sockets
  either (const (pure ())) (S.close . fst) r
  (,,,) (snd <$> r) <$> (reverse <$> readIORef asked) <*> (reverse <$> readIORef said) <*> pure open

anyV6, anyV4, oneV6, oneV4 :: S.SockAddr
anyV6 = S.SockAddrInet6 0 0 (0, 0, 0, 0) 0
anyV4 = S.SockAddrInet 0 0
oneV6 = S.SockAddrInet6 0 0 (0, 0, 0, 1) 0
oneV4 = S.SockAddrInet 0 (S.tupleToHostAddress (127, 0, 0, 1))

size7 :: Int
size7 = 7340032

opening :: TestTree
opening = testGroup "opening"
  [ testProperty "each address is asked for what it needs, and bound last" $ once $ ioProperty $ do
      let buffers = [Set ReceiveBufferForced size7, Set SendBufferForced size7, Set DropCount 1]
          expect wanted options others = do
            (r, asked, said, open) <- fakeSystem 0 (const Nothing) wanted
            let address = addressIn wanted
                family = if addrIP address `elem` [IPv4 0, IPv4 0x7f000001] then V4 else V6
            pure $ counterexample (show wanted) $ conjoin
              [ asked === Opened family : [Set o 1 | o <- options] ++ buffers ++ [Set o 1 | o <- others] ++ [Bound address]
              , said === [], open === [True]
              , either (const (False, 0, 0)) (\f -> (udpDontFragment f, udpReceiveBuffer f, udpSendBuffer f)) r
                  === (True, size7, size7) ]
      conjoin <$> sequence
        [ expect anyV6 [DualStack, PacketInfo4, PacketInfo6, DontFragment4, DontFragment6] [AutoFlowLabel]
        , expect anyV4 [PacketInfo4, DontFragment4] []
        , expect oneV6 [DontFragment6] [AutoFlowLabel]
        , expect oneV4 [DontFragment4] [] ]
  , testProperty "without an option it needs, a socket is not opened; without another, that is said" $ once $ ioProperty $ do
      rs <- forM [minBound .. maxBound] $ \o -> do
        let refuse a = case a of Set o' _ | o' == o -> Just eNOPROTOOPT; _ -> Nothing
        (r, _, said, open) <- fakeSystem size7 refuse anyV6
        let fatal = o `elem` [DualStack, PacketInfo4, PacketInfo6]
            quiet = o `elem` [ReceiveBufferForced, ReceiveBuffer, SendBufferForced, SendBuffer]
        pure $ counterexample (show (o, r, said, open)) $ case r of
          Left e -> property fatal .&&. show o `isInfixOf` show e .&&. open === [False]
          Right facts -> property (not fatal) .&&. open === [True]
            .&&. udpDontFragment facts === (o `notElem` [DontFragment4, DontFragment6])
            .&&. (if quiet then said === [] else map (show o `isInfixOf`) said === [True])
      pure (conjoin rs)
  , testProperty "a buffer is asked for within the limit where it cannot be had past it, and a small one is said" $ once $ ioProperty $ do
      let refuse a = case a of
            Set o _ | o `elem` [ReceiveBufferForced, SendBufferForced] -> Just ePERM
            _ -> Nothing
      (r, asked, said, _) <- fakeSystem 100000 refuse anyV4
      (_, _, enough, _) <- fakeSystem size7 refuse anyV4
      pure $ [a | a@(Set o _) <- asked, o `elem` [ReceiveBufferForced, ReceiveBuffer, SendBufferForced, SendBuffer]]
               === [Set o size7 | o <- [ReceiveBufferForced, ReceiveBuffer, SendBufferForced, SendBuffer]]
        .&&. either (const (0, 0)) (\f -> (udpReceiveBuffer f, udpSendBuffer f)) r === (100000, 100000)
        .&&. map (\l -> ("100000" `isInfixOf` l, "rmem_max" `isInfixOf` l, "wmem_max" `isInfixOf` l)) said
               === [(True, True, False), (True, False, True)]
        .&&. enough === []
  , testProperty "without IPv6 the wildcard address is served over IPv4, and no other is" $ once $ ioProperty $ do
      let refuse e a = if a == Opened V6 then Just e else Nothing
      (r, asked, said, _) <- fakeSystem size7 (refuse eAFNOSUPPORT) anyV6
      (one, asked1, _, _) <- fakeSystem size7 (refuse eAFNOSUPPORT) oneV6
      (other, asked2, _, _) <- fakeSystem size7 (refuse eMFILE) anyV6
      pure $ either (const (IPv6 0 0)) (addrIP . udpLocal) r === IPv4 0
        .&&. take 3 asked === [Opened V6, Opened V4, Set PacketInfo4 1]
        .&&. length said === 1
        .&&. isLeft one .&&. asked1 === [Opened V6]
        .&&. isLeft other .&&. asked2 === [Opened V6]
  , testProperty "flow labels turned off are said, for IPv6" $ once $ ioProperty $ do
      rs <- forM [(anyV6, Just 0), (anyV6, Just 2), (anyV6, Nothing), (anyV4, Just 0)] $ \(wanted, labels) -> do
        said <- newIORef []
        let sys = theSystem { sysLabels = pure labels }
        bracket (openWith sys defaultUdpSettings { udpBufferSize = 5000 } (\l -> modifyIORef said (l :)) wanted) (S.close . fst) (const (pure ()))
        map ("auto_flowlabels" `isInfixOf`) <$> readIORef said
      pure (rs === [[True], [], [], []])
  , testProperty "a program started later does not have the socket" $ once $ ioProperty $
      bracket (openWith theSystem defaultUdpSettings (const (pure ())) oneV4) (S.close . fst) $ \(s, _) -> do
        fd <- S.withFdSocket s pure
        here <- getSymbolicLinkTarget ("/proc/self/fd/" ++ show fd)
        (_, there, _) <- readProcessWithExitCode "sh" ["-c", "readlink /proc/$$/fd/" ++ show fd] ""
        pure $ counterexample (show (here, there)) $ "socket:" `isInfixOf` here && not (here `isInfixOf` there)
  , testProperty "an address in use fails the opening, and leaves nothing open" $ once $ ioProperty $
      bracket (openUdp defaultUdpSettings (const (pure ())) oneV4) closeUdp $ \u -> do
        (r, _, _, open) <- fakeSystem size7 (const Nothing) (sockAddrOf (udpLocal (udpFacts u)))
        pure $ either (isInfixOf "bind" . show) (const False) r .&&. open === [False]
  , testProperty "each option is set, as the system reads it back" $ once $ ioProperty $ do
      rs <- forM [(anyV6, [DualStack, PacketInfo4, PacketInfo6, DontFragment4, DontFragment6, DropCount, AutoFlowLabel])
                 , (anyV4, [PacketInfo4, DontFragment4, DropCount])
                 , (oneV6, [DontFragment6, DropCount, AutoFlowLabel])] $ \(wanted, options) ->
        bracket (openWith theSystem defaultUdpSettings (const (pure ())) wanted) (S.close . fst) $ \(s, facts) -> do
          on <- mapM (sysGet theSystem s) options
          Right received <- sysGet theSystem s ReceiveBuffer
          Right sent <- sysGet theSystem s SendBuffer
          pure $ counterexample (show wanted) $ [v | Right v <- on] === map (const 1) options
            .&&. (udpReceiveBuffer facts, udpSendBuffer facts) === (received, sent)
      pure (conjoin rs)
  , testProperty "an option turned off is read as off" $ once $ ioProperty $ do
      opened <- sysSocket theSystem V6
      case opened of
        Left e -> pure (counterexample (errnoName e) False)
        Right s0 -> bracket (pure s0) S.close $ \s -> do
          let options = [DualStack, PacketInfo4, PacketInfo6, DontFragment4, DontFragment6, DropCount, AutoFlowLabel]
          vs <- forM options $ \o -> forM [1, 0] $ \v -> do
            _ <- sysSet theSystem s o v
            either (const (-1)) id <$> sysGet theSystem s o
          pure (vs === map (const [1, 0]) options)
  , testProperty "a buffer's size is read as it was asked for" $ once $ ioProperty $
      bracket (openWith theSystem defaultUdpSettings { udpBufferSize = 50000 } (const (pure ())) oneV4) (S.close . fst) $
        \(_, facts) -> pure $ (udpReceiveBuffer facts, udpSendBuffer facts) === (50000, 50000)
  , testProperty "probes are sent only where nothing is fragmented" $ once $
      let facts = UdpFacts { udpLocal = Address (IPv4 0) 0, udpDontFragment = True, udpReceiveBuffer = 0, udpSendBuffer = 0 }
      in (udpMaxDatagram facts, udpMaxDatagram facts { udpDontFragment = False }) === (1472, 1200)
  , testProperty "what is not of IP is refused" $ once $ ioProperty $ do
      r <- try (openUdp defaultUdpSettings (const (pure ())) (S.SockAddrUnix "/tmp/x"))
      pure (either (\e -> const True (e :: IOException)) (const False) r)
  ]
  where isLeft = either (const True) (const False)

------------------------------------------------------------------------------
-- On loopback
------------------------------------------------------------------------------

withUdp :: S.SockAddr -> (UdpSocket -> IO a) -> IO a
withUdp = withUdpAs defaultUdpSettings

withUdpAs :: UdpSettings -> S.SockAddr -> (UdpSocket -> IO a) -> IO a
withUdpAs settings wanted = bracket (openWith theSystem settings (const (pure ())) wanted) (S.close . fst) . \act (s, facts) -> do
  neverWaits s
  udpOver settings s facts >>= act

-- | A socket that blocked would not fail a test but stop them all, as the
-- calls are @unsafe@.
neverWaits :: S.Socket -> IO ()
neverWaits s = do
  fd <- S.withFdSocket s pure
  info <- readFile ("/proc/self/fdinfo/" ++ show fd)
  let flags = sum [foldl (\n c -> n * 8 + digitToInt c) 0 w | ["flags:", w] <- map words (lines info)]
  unless (testBit flags 11) (fail "the socket blocks") -- O_NONBLOCK

-- | A client's socket, bound to an address.
withClient :: S.SockAddr -> (S.Socket -> IO a) -> IO a
withClient local = bracket open S.close
  where
    open = do
      s <- S.socket (case local of S.SockAddrInet {} -> S.AF_INET; _ -> S.AF_INET6) S.Datagram S.defaultProtocol
      S.setSocketOption s S.Broadcast 1
      s <$ S.bind s local

v4At :: (Word8, Word8, Word8, Word8) -> Word16 -> S.SockAddr
v4At a port = S.SockAddrInet (fromIntegral port) (S.tupleToHostAddress a)

addressIn :: S.SockAddr -> Address
addressIn name = maybe (error ("not of IP: " ++ show name)) id (addressOf name)

portOf :: UdpSocket -> Word16
portOf = addrPort . udpLocal . udpFacts

-- | The next that comes within a second, its octets copied.
next :: UdpSocket -> IO String
next u = fmap render (nextOf u)

nextOf :: UdpSocket -> IO Received
nextOf u = go (200 :: Int)
  where
    go n = recvOne u >>= \r -> case r of
      NothingNow | n > 0 -> threadDelay 5000 >> go (n - 1)
      Got path octets -> pure (Got path (B.copy octets))
      _ -> pure r

render :: Received -> String
render r = case r of
  Got path octets -> show (path, octets)
  Refused why -> show why
  NothingNow -> "nothing"
  RecvFailed e -> "failed: " ++ errnoName e

result :: SendResult -> String
result r = case r of
  Gone -> "gone"
  WouldBlock -> "would block"
  TooLarge -> "too large"
  SendFailed e -> "failed: " ++ errnoName e

errnoName :: Errno -> String
errnoName e = maybe (let Errno n = e in show n) id (lookup' [(eBADF, "EBADF"), (eINVAL, "EINVAL"), (eAFNOSUPPORT, "EAFNOSUPPORT"), (eNETUNREACH, "ENETUNREACH")])
  where lookup' names = case [n | (x, n) <- names, x == e] of { n : _ -> Just n; [] -> Nothing }

-- | A client writes to one of our addresses; the path says which, and the
-- answer leaves from there.
exchange :: UdpSocket -> S.SockAddr -> S.SockAddr -> IO Property
exchange u from to = withClient from $ \client -> do
  me <- S.getSocketName client
  _ <- SB.sendTo client "hello" to
  got <- nextOf u
  let remote = addressIn me
      local = addressIn to
  case got of
    Got path octets -> do
      sent <- sendOne u path "answer"
      answer <- timeout 1000000 (SB.recvFrom client 100)
      pure $ counterexample (show to) $ (path, octets) === (PathInfo local remote, "hello")
        .&&. result sent === "gone"
        .&&. fmap (\(o, a) -> (o, addressOf a)) answer === Just ("answer", Just local)
    _ -> pure (counterexample (show to ++ ": " ++ render got) False)

loopback :: TestTree
loopback = testGroup "loopback"
  [ testProperty "an answer leaves from the address written to" $ once $ ioProperty $ do
      dual <- withUdp anyV6 $ \u -> sequence $
        [exchange u (v4At (127, 0, 0, 1) 0) (v4At (127, 0, 0, d) (portOf u)) | d <- [1, 2, 77]]
          ++ [exchange u oneV6 (S.SockAddrInet6 (fromIntegral (portOf u)) 0 (0, 0, 0, 1) 0)]
      v4 <- withUdp anyV4 $ \u -> exchange u oneV4 (v4At (127, 0, 0, 2) (portOf u))
      one4 <- withUdp (v4At (127, 0, 0, 2) 0) $ \u -> exchange u oneV4 (v4At (127, 0, 0, 2) (portOf u))
      one6 <- withUdp oneV6 $ \u -> exchange u oneV6 (S.SockAddrInet6 (fromIntegral (portOf u)) 0 (0, 0, 0, 1) 0)
      pure (conjoin (dual ++ [v4, one4, one6]))
  , testProperty "no octets and too many are refused, and what follows is received" $ once $ ioProperty $
      withUdp anyV6 $ \u -> withClient oneV4 $ \client -> do
        forM_ [0, 2049, 2048] $ \n -> SB.sendTo client (B.replicate n 7) (v4At (127, 0, 0, 1) (portOf u))
        a <- next u
        b <- next u
        c <- nextOf u
        d <- render <$> recvOne u
        pure $ (a, b, d) === ("Empty", "TooLong", "nothing")
          .&&. case c of { Got _ octets -> octets === B.replicate 2048 7; _ -> counterexample (render c) False }
  , testProperty "a datagram whose control messages were cut is refused" $ once $ ioProperty $
      withUdpAs defaultUdpSettings { udpControlSize = 40 } anyV6 $ \u -> withClient oneV4 $ \client -> do
        _ <- SB.sendTo client "x" (v4At (127, 0, 0, 1) (portOf u))
        (=== "ControlCut") <$> next u
  , testProperty "a datagram is refused if the kernel did not say where to" $ once $ ioProperty $
      bracket (openWith theSystem defaultUdpSettings (const (pure ())) anyV6) (S.close . fst) $ \(s, facts) -> do
        neverWaits s
        u <- udpOver defaultUdpSettings s facts
        withClient oneV4 $ \c4 -> withClient oneV6 $ \c6 -> do
          let four = SB.sendTo c4 "x" (v4At (127, 0, 0, 1) (portOf u))
              six = SB.sendTo c6 "x" (S.SockAddrInet6 (fromIntegral (portOf u)) 0 (0, 0, 0, 1) 0)
          _ <- sysSet theSystem s PacketInfo4 0
          _ <- four
          a <- next u
          _ <- sysSet theSystem s PacketInfo4 1
          _ <- sysSet theSystem s PacketInfo6 0
          _ <- six
          b <- next u
          pure ((a, b) === ("NoDestination", "NoDestination"))
  , testProperty "a broadcast is refused" $ once $ ioProperty $
      withUdp anyV6 $ \u -> withClient oneV4 $ \client -> do
        _ <- SB.sendTo client "x" (v4At (127, 255, 255, 255) (portOf u))
        (=== "NotToOneHost") <$> next u
  , testProperty "what the kernel drops is counted" $ once $ ioProperty $
      withUdpAs defaultUdpSettings { udpBufferSize = 4096 } anyV6 $ \u -> withClient oneV4 $ \client -> do
        let send = SB.sendTo client (B.replicate 1000 1) (v4At (127, 0, 0, 1) (portOf u))
            -- what the kernel has not dealt with yet comes later
            settled = do
              n <- drain u
              threadDelay 10000
              if n == 0 then pure 0 else (n +) <$> settled
            -- the count comes with what is queued after the loss
            burst = do
              replicateM_ 100 send
              kept <- settled
              _ <- send
              Got _ _ <- nextOf u
              pure (kept + 1)
        none <- kernelDrops u
        kept1 <- burst
        first <- kernelDrops u
        kept2 <- burst
        second <- kernelDrops u
        pure $ counterexample (show (kept1, kept2)) $ none === 0 .&&. property (kept1 < 101)
          .&&. (first, second) === (fromIntegral (101 - kept1), fromIntegral (202 - kept1 - kept2))
  , testProperty "a waiter is called when something comes, once, unless it was cancelled" $ once $ ioProperty $
      withUdp anyV6 $ \u -> withClient oneV4 $ \client -> do
        let send = SB.sendTo client "x" (v4At (127, 0, 0, 1) (portOf u))
        calls <- newIORef (0 :: Int)
        called <- newEmptyMVar
        _ <- onReadable u (modifyIORef calls (+ 1) >> putMVar called ())
        threadDelay 20000
        early <- readIORef calls
        _ <- send
        r <- timeout 1000000 (takeMVar called)
        _ <- next u
        cancel <- onReadable u (modifyIORef calls (+ 1))
        cancel
        _ <- send
        threadDelay 20000
        n <- readIORef calls
        pure ((early, r, n) === (0, Just (), 1))
  , testProperty "a closed socket is no other's, and its waiters are called" $ once $ ioProperty $
      withUdp anyV6 $ \u -> do
        called <- newEmptyMVar
        _ <- onReadable u (putMVar called ())
        closeUdp u
        r <- timeout 1000000 (takeMVar called)
        -- the next to open has its number
        withUdp anyV6 $ \_ -> do
          closeUdp u
          a <- render <$> recvOne u
          b <- result <$> sendOne u (PathInfo (Address (IPv4 0x7f000001) 1) (Address (IPv4 0x7f000001) 1)) "x"
          pure ((r, a, b) === (Just (), "failed: EBADF", "failed: EBADF"))
  , testProperty "a send that fails says why" $ once $ ioProperty $ do
      let home = Address (IPv4 0x7f000001)
      a <- withUdp anyV6 $ \u -> result <$> sendOne u (PathInfo (home (portOf u)) (home 0)) "x"
      b <- withUdp oneV4 $ \u -> result <$> sendOne u (PathInfo (home (portOf u)) (Address (IPv6 0 1) 9)) "x"
      c <- withUdp anyV6 $ \u -> result <$> sendOne u (PathInfo (home (portOf u)) (home 9)) (B.replicate 65508 0)
      pure ((a, b, c) === ("failed: EINVAL", "failed: EAFNOSUPPORT", "too large"))
  ]

-- | Receive all there is: how many.
drain :: UdpSocket -> IO Int
drain u = go 0
  where go n = recvOne u >>= \r -> case r of { Got _ _ -> go (n + 1); _ -> pure (n :: Int) }

------------------------------------------------------------------------------
-- Addresses
------------------------------------------------------------------------------

addresses :: TestTree
addresses = testGroup "addresses"
  [ testProperty "an address comes back the same" $ forAll anAddress $ \a -> addressOf (sockAddrOf a) === Just a
  , testProperty "the network library's words are in our order" $ once $
      addressOf (v4At (10, 9, 8, 7) 443) === Just (Address (IPv4 0x0a090807) 443)
        .&&. addressOf (S.SockAddrInet6 443 5 (0x20010db8, 2, 3, 4) 0)
               === Just (Address (IPv6 0x20010db800000002 0x0000000300000004) 443)
        .&&. sockAddrOf (Address (IPv6 0x20010db800000002 0x0000000300000004) 443)
               === S.SockAddrInet6 443 0 (0x20010db8, 2, 3, 4) 0
  , testProperty "a mapped IPv4 address is the IPv4 one, and one like it is not" $ once $
      addressOf (S.SockAddrInet6 1 0 (0, 0, 0xffff, 0x7f000001) 0) === Just (Address (IPv4 0x7f000001) 1)
        .&&. addressOf (S.SockAddrInet6 1 0 (0, 1, 0xffff, 0x7f000001) 0) === Just (Address (IPv6 1 0xffff7f000001) 1)
        .&&. addressOf (S.SockAddrInet6 1 0 (0, 0, 0, 0x7f000001) 0) === Just (Address (IPv6 0 0x7f000001) 1)
  , testProperty "an address that is no other host's is not answered" $ once $
      let v6 = Address (IPv6 0xfd09000000000000 1) 443
          v4 = Address (IPv4 0x0a090001) 443
          from ip = Address ip 5000
      in conjoin
        [ counterexample (show (to, peer)) (answerable to peer === expected)
        | (to, peer, expected) <-
            [ (v6, from (IPv6 0xfd09000000000000 9), True), (v4, from (IPv4 0x0a090009), True)
            , (v6, from (IPv6 0xfe80000000000003 9), True)
            , (v6, from (IPv6 0 0), False), (v4, from (IPv4 0), False)
            , (v6, from (IPv6 0 1), False), (v4, from (IPv4 0x7f000001), False)
            , (Address (IPv6 0 1) 443, from (IPv6 0 1), True)
            , (Address (IPv4 0x7f000002) 443, from (IPv4 0x7f000001), True)
            , (v6, from (IPv6 0xff02000000000000 1), False), (v4, from (IPv4 0xe0000001), False)
            , (v4, from (IPv4 0xffffffff), False)
            , (v6, from (IPv6 0 0x0a090009), False), (v6, from (IPv4 0x0a090009), False)
            , (v6, v6, False), (v4, v4, False)
            , (Address (IPv6 0xfe80000000000000 5) 443, from (IPv6 0xfe80000000000003 5), False)
            , (Address (IPv6 0xfe80000000000000 5) 443, from (IPv6 0xfe80000000000003 6), True)
            , (Address (IPv6 0 1) 443, Address (IPv6 0 1) 443, False)
            , (v6, v6 { addrPort = 5000 }, False), (v4, v4 { addrPort = 5000 }, True) ] ]
  , testProperty "a link-local address keeps its scope" $ once $
      let at scope = S.SockAddrInet6 1 0 (0xfe800000, 0, 0, 5) scope
      in addressOf (at 3) === Just (Address (IPv6 0xfe80000000000003 5) 1)
           .&&. fmap sockAddrOf (addressOf (at 3)) === Just (at 3)
           .&&. addressOf (S.SockAddrInet6 1 0 (0xfebf0000, 0, 0, 5) 3) === Just (Address (IPv6 0xfebf000000000003 5) 1)
           .&&. addressOf (S.SockAddrInet6 1 0 (0xfec00000, 0, 0, 5) 3) === Just (Address (IPv6 0xfec0000000000000 5) 1)
           .&&. isNothing (addressOf (S.SockAddrInet6 1 0 (0xfe800000, 1, 0, 5) 3))
  ]
  where
    anAddress = Address <$> oneof [IPv4 <$> arbitrary, IPv6 <$> high <*> low, IPv6 . (0xfe80 `shiftL` 48 .|.) . fromIntegral <$> (arbitrary :: Gen Word32) <*> arbitrary]
                        <*> arbitrary
    high = arbitrary `suchThat` (\hi -> hi /= 0 && hi `shiftR` 54 /= (0x3fa :: Word64))
    low = arbitrary

------------------------------------------------------------------------------
-- In a network namespace
------------------------------------------------------------------------------

-- | The tests of 'namespaceTests', in a user and network namespace of their
-- own. Where the system lets no one make those (Ubuntu's AppArmor), that
-- is a failure, unless HYPERDRIVE_NO_NAMESPACE is set to leave them out.
namespaced :: TestTree
namespaced = testProperty "in a network namespace" $ once $ ioProperty $ do
  allowed <- try (readProcessWithExitCode "unshare" ["-Urn", "true"] "")
  case allowed of
    Right (ExitSuccess, _, _) -> do
      self <- getExecutablePath
      (code, out, err) <- readProcessWithExitCode "unshare" ["-Urn", self, "--in-a-namespace"] ""
      pure (counterexample (out ++ err) (code === ExitSuccess))
    other -> do
      let why = "NOT RUN: the UDP tests that need a network namespace: " ++ either (\e -> show (e :: IOException)) show other
      leave <- lookupEnv "HYPERDRIVE_NO_NAMESPACE"
      hPutStrLn stderr why
      pure (counterexample (why ++ " (HYPERDRIVE_NO_NAMESPACE=1 leaves them out)") (leave === Just "1"))

-- | Two interfaces joined to one another, hd0 with addresses and hd1 with
-- none but its link-local one. No one answers on hd0.
namespaceMain :: IO ()
namespaceMain = do
  callCommand "echo 0 > /proc/sys/net/ipv6/conf/default/accept_dad"
  mapM_ (callCommand . ("ip " ++))
    [ "link set lo up", "link add hd0 type veth peer name hd1"
    , "addr add 10.9.0.1/24 broadcast 10.9.0.255 dev hd0"
    , "addr add fd09::1/64 dev hd0", "addr add fd09::5/64 dev hd0"
    , "link set hd0 up", "link set hd1 up"
    , "addr add fe80::5/64 dev hd0", "addr add fe80::6/64 dev hd0", "addr add fe80:0:1::5/64 dev hd0" ]
  -- the pattern and such are for the tests outside
  mapM_ (unsetEnv . fst) . filter (isPrefixOf "TASTY_" . fst) =<< getEnvironment
  withArgs [] (defaultMain (localOption (mkTimeout 30000000) namespaceTests))

namespaceTests :: TestTree
namespaceTests = dependentTestGroup "namespace" AllFinish
  [ testProperty "a datagram over the interface's MTU is refused, never fragmented" $ once $ ioProperty $
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-14
      -- # UDP datagrams MUST NOT be fragmented at the IP layer.
      flip finally (callCommand "ip link set lo mtu 65536") $ do
        callCommand "ip link set lo mtu 1400"
        withUdp anyV6 $ \u -> withUdp anyV6 $ \peer -> conjoin <$> sequence
          [ do fits <- result <$> sendOne u path (B.replicate (1400 - header) 1)
               whole <- nextOf peer
               over <- result <$> sendOne u path (B.replicate (1401 - header) 1)
               threadDelay 20000
               after' <- render <$> recvOne peer
               pure $ counterexample (show home) $ (fits, over, after') === ("gone", "too large", "nothing")
                 .&&. case whole of { Got _ o -> B.length o === 1400 - header; _ -> counterexample (render whole) False }
          | (home, header) <- [(IPv4 0x7f000001, 28), (IPv6 0 1, 48)]
          , let path = PathInfo (Address home (portOf u)) (Address home (portOf peer)) ]
  , testProperty "a forged ICMP message does not change what may be sent" $ once $ ioProperty $
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-14.2.1
      -- # An endpoint MUST ignore an ICMP message that claims the PMTU has
      -- # decreased below QUIC's smallest allowed maximum datagram size.
      -- The IPv4 message claims that; the IPv6 one only a smaller size, as
      -- Linux itself believes none below 1280.
      withUdp anyV6 $ \u -> withClient anyV6 $ \believer -> do
        -- a socket that believes them, to show that they are believed
        S.setSocketOption believer (S.SockOpt 0 10) 2
        S.setSocketOption believer (S.SockOpt 41 23) 2
        let send home there = result <$> sendOne u (PathInfo (Address home (portOf u)) (Address there 4433)) (B.replicate 1400 1)
            both = (,) <$> send (IPv4 0x0a090001) (IPv4 0x0a090002) <*> send (IPv6 0xfd09000000000000 1) (IPv6 0xfd09000000000000 2)
            believed to = either (\e -> const False (e :: IOException)) (const True) <$> try (SB.sendTo believer (B.replicate 1400 1) to)
            believers = (,) <$> believed (S.SockAddrInet6 4433 0 (0, 0, 0xffff, 0x0a090002) 0)
                            <*> believed (S.SockAddrInet6 4433 0 (0xfd090000, 0, 0, 2) 0)
        before <- both
        before' <- believers
        forgeIcmp (portOf u)
        threadDelay 50000
        later <- both
        later' <- believers
        pure $ (before, before') === (("gone", "gone"), (True, True))
          .&&. (later, later') === (("gone", "gone"), (False, False))
  , testProperty "each path has a flow label of its own, and keeps it" $ once $ ioProperty $
      -- 2: only for the sockets that ask
      flip finally (callCommand "echo 1 > /proc/sys/net/ipv6/auto_flowlabels") $ do
        callCommand "echo 2 > /proc/sys/net/ipv6/auto_flowlabels"
        withUdp anyV6 $ \u -> do
          labels <- replicateM 4 $ withClient oneV6 $ \client -> do
            S.setSocketOption client (S.SockOpt 41 11) 1 -- IPV6_FLOWINFO, to be told it
            remote <- addressIn <$> S.getSocketName client
            replicateM 2 $ do
              _ <- sendOne u (PathInfo (Address (IPv6 0 1) (portOf u)) remote) "x"
              told <- timeout 1000000 (SB.recvMsg client 100 100 mempty)
              pure [B.unpack (S.cmsgData c) | Just (_, _, cs, _) <- [told], c <- cs, S.cmsgId c == S.CmsgId 41 11]
          let firsts = map (take 1) labels
          pure $ counterexample (show labels) $ conjoin
            [ property (all (\ls -> all ((== 1) . length) ls && length (nub ls) == 1) labels)
            , property ([[0, 0, 0, 0]] `notElem` concat firsts), length (nub firsts) === 4 ]
  , testProperty "a datagram from port 0 is refused" $ once $ ioProperty $ withUdp anyV6 $ \u ->
      bracket (S.socket S.AF_INET S.Raw 17) S.close $ \raw -> do
        _ <- SB.sendTo raw (B.concat [w16 0, w16 (portOf u), w16 9, w16 0, "x"]) (v4At (127, 0, 0, 1) 0)
        (=== "NoSourcePort") <$> next u
  , testProperty "an IPv6 datagram from no other host is refused" $ once $ ioProperty $
      withUdp anyV6 $ \u -> withUdp (S.SockAddrInet6 0 0 (0xfd090000, 0, 0, 1) 0) $ \one -> do
        let us = [0xfd090000, 0, 0, 1]
            forge to port source = do
              let udp0 = B.concat [w16 port, w16 (portOf to), w16 10, w16 0, "hi"]
                  pseudo = B.concat (map w32 (source ++ us ++ [10, 17]))
                  udp = B.take 6 udp0 <> w16 (checksum (pseudo <> udp0)) <> B.drop 8 udp0
              bracket (S.socket S.AF_INET6 S.Raw 255) S.close $ \raw -> do
                S.setSocketOption raw (S.SockOpt 41 36) 1 -- IPV6_HDRINCL
                _ <- SB.sendTo raw (B.concat (map w32 ([0x60000000, 0x000a1140] ++ source ++ us)) <> udp)
                       (S.SockAddrInet6 0 0 (0xfd090000, 0, 0, 1) 0)
                next to
            sources = [[0, 0, 0, 0], [0, 0, 0, 1], [0, 0, 0, 0x0a090009]]
        fromAny <- mapM (forge u 5000) sources
        self <- (,) <$> forge u (portOf u) us <*> forge u 5000 us
        mapped <- forge u 5000 [0, 0, 0xffff, 0x0a090009]
        mapped1 <- forge one 5000 [0, 0, 0xffff, 0x0a090009]
        honest <- forge u 5000 [0xfd090000, 0, 0, 9]
        pure $ (fromAny, self, mapped, mapped1)
            === (map (const "NoSuchPeer") sources, ("NoSuchPeer", "NoSuchPeer"), "NoDestination", "NoSuchPeer")
          .&&. counterexample honest ("\"hi\"" `isInfixOf` honest)
  , testProperty "what is written to many hosts is refused" $ once $ ioProperty $ withUdp anyV6 $ \u -> do
      hd0 <- interface "hd0"
      a <- withClient (v4At (10, 9, 0, 1) 0) $ \c -> do
        _ <- SB.sendTo c "x" (v4At (10, 9, 0, 255) (portOf u))
        next u
      -- it comes back on hd0, and arrives on hd1
      b <- withClient anyV6 $ \c -> do
        _ <- SB.sendTo c "x" (S.SockAddrInet6 (fromIntegral (portOf u)) 0 (0xff020000, 0, 0, 1) hd0)
        (,) <$> next u <*> next u
      pure ((a, b) === ("NotToOneHost", ("NotToOneHost", "NotToOneHost")))
  , testProperty "an IPv6 answer leaves from the address written to" $ once $ ioProperty $ withUdp anyV6 $ \u -> do
      let at n port = S.SockAddrInet6 (fromIntegral port) 0 (0xfd090000, 0, 0, n) 0
      a <- exchange u (at 1 (0 :: Word16)) (at 5 (portOf u))
      b <- exchange u (at 5 (0 :: Word16)) (at 1 (portOf u))
      pure (a .&&. b)
  , testProperty "a link-local peer is known by its link, and is answered there" $ once $ ioProperty $ withUdp anyV6 $ \u -> do
      hd0 <- interface "hd0"
      let at n port = S.SockAddrInet6 port 0 (0xfe800000, 0, 0, n) hd0
          ours = at 5 (fromIntegral (portOf u))
      -- the address written to, as a forgery would have it
      self <- withClient (at 5 0) $ \client -> SB.sendTo client "x" ours >> next u
      withClient (at 6 0) $ \client -> do
        port <- S.socketPort client
        _ <- SB.sendTo client "x" ours
        got <- nextOf u
        case got of
          Got path _ -> do
            sent <- result <$> sendOne u path "answer"
            answer <- timeout 1000000 (SB.recv client 100)
            pure $ pathRemote path === Address (IPv6 (0xfe80000000000000 .|. fromIntegral hd0) 6) (fromIntegral port)
              .&&. (self, sent, answer) === ("NoSuchPeer", "gone", Just "answer")
          _ -> pure (counterexample (render got) False)
  , testProperty "a socket can be opened on a link-local address" $ once $ ioProperty $ do
      hd0 <- interface "hd0"
      withUdp (S.SockAddrInet6 0 0 (0xfe800000, 0, 0, 5) hd0) $ \u ->
        pure (addrIP (udpLocal (udpFacts u)) === IPv6 (0xfe80000000000000 .|. fromIntegral hd0) 5)
  , testProperty "a link-local address with no place for a scope is refused" $ once $ ioProperty $ withUdp anyV6 $ \u -> do
      hd0 <- interface "hd0"
      withClient (S.SockAddrInet6 0 0 (0xfe800000, 0x10000, 0, 5) hd0) $ \client -> do
        _ <- SB.sendTo client "x" (S.SockAddrInet6 (fromIntegral (portOf u)) 0 (0xfe800000, 0, 0, 5) hd0)
        (=== "OddLinkLocal") <$> next u
  , testProperty "an unreachable network is an error of its own" $ once $ ioProperty $ withUdp anyV6 $ \u ->
      (=== "failed: ENETUNREACH") . result
        <$> sendOne u (PathInfo (Address (IPv4 0x0a090001) (portOf u)) (Address (IPv4 0x08080808) 9)) "x"
  , testProperty "a full socket would block, and says when it no longer does" $ once $ ioProperty $
      -- datagrams to a host that does not answer wait for its address
      withUdpAs defaultUdpSettings { udpBufferSize = 4096 } anyV6 $ \u -> do
        let send = result <$> sendOne u (PathInfo (Address (IPv4 0x0a090001) (portOf u)) (Address (IPv4 0x0a09004d) 9)) (B.replicate 1200 1)
            fill n = send >>= \r -> if r == "gone" && n < (100 :: Int) then fill (n + 1) else pure (n, r)
        (n, r) <- fill 0
        called <- newEmptyMVar
        _ <- onWritable u (putMVar called ())
        early <- timeout 100000 (takeMVar called)
        callCommand "ip neigh replace 10.9.0.77 lladdr 02:00:00:00:00:01 dev hd0"
        late <- timeout 1000000 (takeMVar called)
        sent <- send
        pure $ counterexample (show n) $ property (n > 0) .&&. (r, early, late, sent) === ("would block", Nothing, Just (), "gone")
  ]

interface :: String -> IO Word32
interface name = maybe (fail ("no interface " ++ name)) (pure . fromIntegral) =<< S.ifNameToIndex name

w16 :: Word16 -> ByteString
w16 w = B.pack [fromIntegral (w `shiftR` 8), fromIntegral w]

w32 :: Word32 -> ByteString
w32 w = w16 (fromIntegral (w `shiftR` 16)) <> w16 (fromIntegral w)

-- | "Fragmentation needed" (MTU 600) and "Packet Too Big" (1280, the
-- least that Linux takes from one, whatever it says), for a datagram from
-- our port to a host that never sent them.
forgeIcmp :: Word16 -> IO ()
forgeIcmp port = do
  let udp = B.concat [w16 port, w16 4433, w16 1408, w16 0]
      ip4 = B.concat [B.pack [0x45, 0], w16 1428, w16 0, w16 0x4000, B.pack [64, 17], w16 0, w32 0x0a090001, w32 0x0a090002]
      body = B.concat [w16 0, w16 600, ip4, udp]
      icmp = B.concat [B.pack [3, 4], w16 (checksum (B.pack [3, 4, 0, 0] <> body)), body]
      host n = B.concat [w32 0xfd090000, w32 0, w32 0, w32 n]
      ip6 = B.concat [w32 0x60000000, w16 1408, B.pack [17, 64], host 1, host 2]
  bracket (S.socket S.AF_INET S.Raw 1) S.close $ \s -> void (SB.sendTo s icmp (v4At (10, 9, 0, 1) 0))
  -- the kernel fills in this one's checksum
  bracket (S.socket S.AF_INET6 S.Raw 58) S.close $ \s ->
    void (SB.sendTo s (B.concat [B.pack [2, 0], w16 0, w32 1280, ip6, udp]) (S.SockAddrInet6 0 0 (0xfd090000, 0, 0, 1) 0))

-- | RFC 1071's, of an even number of octets.
checksum :: ByteString -> Word16
checksum bs = complement (fromIntegral (folded .&. 0xffff))
  where
    words' = sum [fromIntegral (B.index bs i) `shiftL` 8 .|. fromIntegral (B.index bs (i + 1)) | i <- [0, 2 .. B.length bs - 2]] :: Word32
    folded = let once' = (words' .&. 0xffff) + (words' `shiftR` 16) in (once' .&. 0xffff) + (once' `shiftR` 16)
