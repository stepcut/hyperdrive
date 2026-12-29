{-# LANGUAGE ForeignFunctionInterface #-}
-- | The UDP socket under QUIC (docs/quic-design.md, step 6, part 6c;
-- Q16): one for each listening address, one datagram a call, over
-- @cbits/hd_udp.c@. The rest of the driver sees 'UdpSocket', a record of
-- functions, so that its tests can give it any errno.
--
-- Only Linux is tested. Another system may refuse to open the socket for
-- want of an option, and sends no path MTU probes.
module Hyperdrive.Server.UDP
  ( -- * The socket as the driver sees it
    UdpSocket(..)
  , Received(..)
  , Refusal(..)
  , SendResult(..)
  , UdpFacts(..)
  , udpMaxDatagram
    -- * Opening one
  , UdpSettings(..)
  , defaultUdpSettings
  , openUdp
    -- * Addresses
  , addressOf
  , sockAddrOf
  , answerable
    -- * The parts, for the tests
  , System(..)
  , Family(..)
  , Option(..)
  , theSystem
  , openWith
  , udpOver
  ) where

import Control.Exception (IOException, bracketOnError, throwIO, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Bits (complement, shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.IORef
import Data.Word (Word16, Word32, Word64, Word8)
import Foreign.C.Error (Errno(..), eAFNOSUPPORT, eAGAIN, eMSGSIZE, eOK, eWOULDBLOCK, errnoToIOError)
import Foreign.C.Types (CInt(..), CSize(..))
import Foreign.ForeignPtr (mallocForeignPtrArray, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek, peekElemOff)
import GHC.Event (evtRead, evtWrite)
import Hyperdrive.QUIC.Connection.Types (Address(..), IP(..), PathInfo(..), PathRule(..), defaultPathRule)
import Hyperdrive.Server.Transport (onReady)
import qualified Network.Socket as S

data UdpSocket = UdpSocket
  { recvOne     :: IO Received
    -- ^ never waits. One thread only: each datagram is received into the
    -- same buffer.
  , sendOne     :: PathInfo -> ByteString -> IO SendResult
    -- ^ from the path's local address to its remote one; never waits. Any
    -- thread.
  , onReadable  :: IO () -> IO (IO ())
    -- ^ call the action, once, when 'recvOne' would have something; gives
    -- an action that cancels this. The action runs on an event manager's
    -- thread, so it must be quick and must not block. 'closeUdp' calls it
    -- too.
  , onWritable  :: IO () -> IO (IO ())
    -- ^ the same, for 'sendOne' after 'WouldBlock'
  , kernelDrops :: IO Word64
    -- ^ how many datagrams the kernel has dropped instead of giving them
    -- to us, as told with the last one received: for want of room in the
    -- receive buffer, or for a bad checksum
  , closeUdp    :: IO ()
    -- ^ may be called again. What is called afterwards fails with EBADF.
    -- Only once no thread is in 'recvOne' or 'sendOne': one that has read
    -- the descriptor's number may use it after another file has got it.
  , udpFacts    :: !UdpFacts
  }

data Received
  = Got !PathInfo !ByteString
    -- ^ the octets are the receive buffer's own, and stand until the next
    -- 'recvOne': what is kept is copied (the endpoint's shell does so)
  | Refused !Refusal  -- ^ a datagram, dropped here; there may be more
  | NothingNow
  | RecvFailed !Errno

-- | Why a datagram is dropped before anything reads it.
data Refusal
  = TooLong         -- ^ more octets than we take ('udpReceiveSize')
  | ControlCut      -- ^ the kernel had more to say than fits
  | Empty
  | NoSourcePort    -- ^ from port 0, which cannot be answered
  | NoDestination   -- ^ the kernel did not say which of our addresses it came to
  | NotToOneHost    -- ^ to a broadcast or multicast address: many hosts would answer
  | OddLinkLocal    -- ^ from a link-local address with no place for its scope ('scoped')
  | NoSuchPeer      -- ^ from an address that is no other host's ('answerable')
  deriving (Eq, Show, Enum, Bounded)

data SendResult
  = Gone            -- ^ the kernel took it, which is not to say that it was sent
  | WouldBlock
  | TooLarge        -- ^ for the interface; never fragmented instead
  | SendFailed !Errno

-- | What was found when the socket was opened.
data UdpFacts = UdpFacts
  { udpLocal         :: !Address  -- ^ as bound, so with the port the system chose
  , udpDontFragment  :: !Bool     -- ^ set for every family the socket serves
  , udpReceiveBuffer :: !Int      -- ^ octets, as granted
  , udpSendBuffer    :: !Int
  } deriving (Eq, Show)

-- | The largest datagram path MTU discovery may try ('csMaxDatagram').
-- Without the don't-fragment bit a probe says nothing of the path, as it
-- may arrive in pieces.
udpMaxDatagram :: UdpFacts -> Int
udpMaxDatagram facts = if udpDontFragment facts then 1472 else 1200

data UdpSettings = UdpSettings
  { udpReceiveSize :: !Int
    -- ^ the largest datagram taken, our @max_udp_payload_size@
  , udpBufferSize  :: !Int
    -- ^ asked of the kernel, each way. Linux's default, about 208 KiB,
    -- holds a hundred datagrams or so, and a burst beyond that is loss.
  , udpControlSize :: !Int
    -- ^ for what the kernel says of a datagram, 256 at most: 96 octets
    -- are used
  } deriving (Eq, Show)

defaultUdpSettings :: UdpSettings
defaultUdpSettings = UdpSettings { udpReceiveSize = 2048, udpBufferSize = 7 * 1024 * 1024, udpControlSize = 256 }

------------------------------------------------------------------------------
-- Opening
------------------------------------------------------------------------------

data Family = V4 | V6
  deriving (Eq, Show)

-- | In @hd_udp.h@'s order.
data Option
  = DualStack | PacketInfo4 | PacketInfo6 | DontFragment4 | DontFragment6
  | ReceiveBufferForced | ReceiveBuffer | SendBufferForced | SendBuffer | DropCount
  | AutoFlowLabel
  deriving (Eq, Show, Enum, Bounded)

-- | What opening asks of the operating system, so that the tests can
-- refuse any of it. 'eOK' where it was done.
data System = System
  { sysSocket :: Family -> IO (Either Errno S.Socket)
  , sysSet    :: S.Socket -> Option -> Int -> IO Errno
  , sysGet    :: S.Socket -> Option -> IO (Either Errno Int)
  , sysBind   :: S.Socket -> Address -> IO Errno
  , sysLabels :: IO (Maybe Int)
    -- ^ Linux's @net.ipv6.auto_flowlabels@, of which 0 turns flow labels
    -- off whatever a socket asks for
  }

theSystem :: System
theSystem = System
  { sysSocket = \family -> do
      fd <- c_socket (if family == V6 then 1 else 0)
      if fd < 0 then pure (Left (Errno (negate fd))) else Right <$> S.mkSocket fd
  , sysSet = \s option value -> S.withFdSocket s $ \fd ->
      errnoOf <$> c_set fd (fromIntegral (fromEnum option)) (fromIntegral value)
  , sysGet = \s option -> S.withFdSocket s $ \fd -> alloca $ \p -> do
      rc <- c_get fd (fromIntegral (fromEnum option)) p
      if rc < 0 then pure (Left (errnoOf rc)) else Right . fromIntegral <$> peek p
  , sysBind = \s (Address ip port) -> S.withFdSocket s $ \fd ->
      let (hi, lo, scope) = wire ip in errnoOf <$> c_bind fd hi lo port scope
  , sysLabels = either (\e -> const Nothing (e :: IOException)) (fmap fst . BC.readInt)
      <$> try (BC.readFile "/proc/sys/net/ipv6/auto_flowlabels")
  }

errnoOf :: CInt -> Errno
errnoOf = Errno . negate

-- | Open a socket on an address, saying (a line each) what could not be
-- had. Throws an 'IOError' if it cannot serve the address. To be called
-- by 'Control.Exception.bracket', or an asynchronous exception can leave
-- the socket open.
openUdp :: UdpSettings -> (String -> IO ()) -> S.SockAddr -> IO UdpSocket
openUdp settings say wanted = do
  (s, facts) <- openWith theSystem settings say wanted
  udpOver settings s facts

-- | The socket itself, and what was found.
openWith :: System -> UdpSettings -> (String -> IO ()) -> S.SockAddr -> IO (S.Socket, UdpFacts)
openWith sys settings say wanted = case addressOf wanted of
  Nothing -> ioError (userError ("QUIC cannot listen on " ++ show wanted))
  Just address -> do
    opened <- sysSocket sys (familyOf address)
    case opened of
      -- a system without IPv6, as some containers are, still has every
      -- address of its own to listen on
      Left e | e == eAFNOSUPPORT, addrIP address == IPv6 0 0 -> do
        say "UDP: this system has no IPv6; listening on IPv4 alone"
        again <- sysSocket sys V4
        either (failed "socket") (settle address { addrIP = IPv4 0 }) again
      Left e -> failed "socket" e
      Right s -> settle address s
  where
    failed :: String -> Errno -> IO a
    failed what e = throwIO (errnoToIOError ("UDP on " ++ show wanted ++ ": " ++ what) e Nothing Nothing)

    -- The options come before the address: a datagram that arrived
    -- between them would lack what they ask for.
    settle address s0 = bracketOnError (pure s0) S.close $ \s -> do
      let v6 = familyOf address == V6
          dual = addrIP address == IPv6 0 0
          serves4 = not v6 || dual
          must option = do
            e <- sysSet sys s option 1
            unless (e == eOK) (failed (show option) e)
          may option = do
            e <- sysSet sys s option 1
            unless (e == eOK) (say ("UDP: " ++ show (errnoToIOError (show option) e Nothing Nothing)))
            pure (e == eOK)
      when dual (must DualStack)
      -- without these, answers leave from whichever address routing
      -- picks, which the client does not know
      forM_ ([PacketInfo4 | isAny address, serves4] ++ [PacketInfo6 | dual]) must
      -- Each family's option rules its own datagrams only.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-14
      -- # UDP datagrams MUST NOT be fragmented at the IP layer.  In IPv4
      -- # [IPv4], the Don't Fragment (DF) bit MUST be set if possible, to
      -- # prevent fragmentation on the path.
      --
      -- With the same option the socket sends by the interface's MTU, and
      -- not by what the kernel has learnt of the path from ICMP messages,
      -- so none changes what we send:
      --
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-14.2.1
      -- # An endpoint MUST ignore an ICMP message that claims the PMTU has
      -- # decreased below QUIC's smallest allowed maximum datagram size.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-14.2.1
      -- # An endpoint MUST NOT increase the PMTU based on ICMP messages; see
      -- # Item 6 in Section 3 of [DPLPMTUD].
      dontFragment <- forM ([DontFragment4 | serves4] ++ [DontFragment6 | v6]) may
      received <- buffer s ReceiveBufferForced ReceiveBuffer "net.core.rmem_max"
      sent <- buffer s SendBufferForced SendBuffer "net.core.wmem_max"
      _ <- may DropCount
      -- without it Linux labels only by its default setting
      when v6 $ do
        _ <- may AutoFlowLabel
        labels <- sysLabels sys
        when (labels == Just 0) $
          say "UDP: IPv6 datagrams go without flow labels (net.ipv6.auto_flowlabels is 0)"
      e <- sysBind sys s address
      unless (e == eOK) (failed "bind" e)
      name <- S.getSocketName s
      bound <- maybe (ioError (userError ("QUIC cannot listen on " ++ show name))) pure (addressOf name)
      pure (s, UdpFacts { udpLocal = bound, udpDontFragment = and dontFragment
                        , udpReceiveBuffer = received, udpSendBuffer = sent })

    -- past the system's limit if we may, else up to it
    buffer s forced plain limit = do
      let size = udpBufferSize settings
      e <- sysSet sys s forced size
      unless (e == eOK) (() <$ sysSet sys s plain size)
      granted <- either (const 0) id <$> sysGet sys s plain
      when (granted < size) $
        say ("UDP: " ++ show plain ++ " is " ++ show granted ++ " octets, not " ++ show size ++ " (" ++ limit ++ ")")
      pure granted

familyOf :: Address -> Family
familyOf address = case addrIP address of
  IPv4 _ -> V4
  IPv6 _ _ -> V6

-- | The wildcard address, on which any of ours is written to.
isAny :: Address -> Bool
isAny address = addrIP address `elem` [IPv4 0, IPv6 0 0]

------------------------------------------------------------------------------
-- Receiving and sending
------------------------------------------------------------------------------

-- | The driver's functions over an open socket.
udpOver :: UdpSettings -> S.Socket -> UdpFacts -> IO UdpSocket
udpOver settings s facts = do
  let size = udpReceiveSize settings
      local = udpLocal facts
      anywhere = isAny local
      any' = if anywhere then 1 else 0
      v6 = if familyOf local == V6 then 1 else 0
  octets <- mallocForeignPtrBytes size
  out <- mallocForeignPtrArray outWords
  drops <- newIORef (0 :: Word64)
  let receive = S.withFdSocket s $ \fd -> withForeignPtr octets $ \p -> withForeignPtr out $ \o -> do
        n <- c_recv fd p (fromIntegral size) (fromIntegral (udpControlSize settings)) any' o
        if n < 0
          then let e = errnoOf n in pure (if e == eAGAIN || e == eWOULDBLOCK then NothingNow else RecvFailed e)
          else do
            let word = peekElemOff o
            fromHi <- word 0
            fromLo <- word 1
            port <- word 2
            scope <- word 3
            toHi <- word 4
            toLo <- word 5
            total <- word 6
            refused <- word 7
            -- the kernel's count is of 32 bits and goes round
            when (total /= maxBound) $ modifyIORef' drops $ \was ->
              was + fromIntegral (fromIntegral total - fromIntegral was :: Word32)
            let to = if anywhere then local { addrIP = unmapped toHi toLo } else local
            pure $! if refused /= 0 then Refused (toEnum (fromIntegral refused - 1)) else
              case (`Address` fromIntegral port) <$> scoped (unmapped fromHi fromLo) (fromIntegral scope) of
                Nothing -> Refused OddLinkLocal
                Just from
                  | not (answerable to from) -> Refused NoSuchPeer
                  | otherwise -> Got (PathInfo to from) (BI.BS octets (fromIntegral n))
      -- The kernel sets the flow label ('AutoFlowLabel'): a keyed hash of
      -- the addresses and ports, so another path has another label.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-9.7
      -- # Endpoints that send data using IPv6 SHOULD apply an IPv6 flow label
      -- # in compliance with [RFC6437], unless the local API does not allow
      -- # setting IPv6 flow labels.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-9.7
      -- # The flow label generation MUST be designed to minimize the chances of
      -- # linkability with a previously used flow label, as a stable flow label
      -- # would enable correlating activity on multiple paths; see Section 9.5.
      send path datagram = S.withFdSocket s $ \fd -> BU.unsafeUseAsCStringLen datagram $ \(p, n) -> do
        let (fromHi, fromLo, _) = wire (addrIP (pathLocal path))
            (toHi, toLo, scope) = wire (addrIP (pathRemote path))
        rc <- c_send fd v6 any' fromHi fromLo toHi toLo (addrPort (pathRemote path)) scope (castPtr p) (fromIntegral n)
        let e = errnoOf rc
        pure $! if rc >= 0 then Gone
          else if e == eAGAIN || e == eWOULDBLOCK then WouldBlock
          else if e == eMSGSIZE then TooLarge
          else SendFailed e
  pure UdpSocket
    { recvOne = receive
    , sendOne = send
    , onReadable = onReady evtRead s
    , onWritable = onReady evtWrite s
    , kernelDrops = readIORef drops
      -- by GHC's 'closeFdWith', which ends the event managers'
      -- registrations: with C's close alone they would be left to fire for
      -- whatever has the number next
    , closeUdp = S.close s
    , udpFacts = facts
    }

------------------------------------------------------------------------------
-- Addresses
------------------------------------------------------------------------------

-- | An address from the network library; 'Nothing' if it is not of IP. A
-- mapped IPv4 address is the IPv4 one.
addressOf :: S.SockAddr -> Maybe Address
addressOf name = case name of
  S.SockAddrInet port host ->
    let (a, b, c, d) = S.hostAddressToTuple host
    in Just (Address (IPv4 (foldl (\w o -> w `shiftL` 8 .|. fromIntegral o) 0 [a, b, c, d])) (fromIntegral port))
  S.SockAddrInet6 port _ (a, b, c, d) scope ->
    (`Address` fromIntegral port) <$> scoped (unmapped (two a b) (two c d)) scope
  _ -> Nothing
  where two x y = fromIntegral x `shiftL` 32 .|. fromIntegral y

-- | The same back.
sockAddrOf :: Address -> S.SockAddr
sockAddrOf (Address ip port) = case ip of
  IPv4 w -> S.SockAddrInet (fromIntegral port)
    (S.tupleToHostAddress (octet (w `shiftR` 24), octet (w `shiftR` 16), octet (w `shiftR` 8), octet w))
  IPv6 _ _ -> let (hi, lo, scope) = wire ip
              in S.SockAddrInet6 (fromIntegral port) 0 (high hi, low hi, high lo, low lo) scope
  where
    octet = fromIntegral :: Word32 -> Word8
    high w = fromIntegral (w `shiftR` 32)
    low w = fromIntegral w

-- | Whether a datagram to our address can have come from this one, and be
-- answered. The kernel drops IPv4 datagrams from addresses that are no
-- host's, but not IPv6 ones, and it sends what is written to @::@ to this
-- host: a forged source would have us write to ports here that no one
-- outside can reach.
--
-- Refused are the core's own kinds (unspecified, multicast, and loopback
-- unless we were written to on it), an IPv4 address in an IPv6 datagram,
-- mapped or in the old compatible form (@::a.b.c.d@), and ourselves: by
-- IPv6 the address written to, whatever the port, as Linux takes such a
-- datagram from the network too, and nothing it says tells that from a
-- client on this host. So a client here has to use @::1@, or IPv4. From
-- another of our IPv6 addresses is not refused: we do not know them all.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-21.5.6
-- # Endpoints SHOULD NOT allow
-- # connections or migration to a loopback address if the same service
-- # was previously available at a different interface or if the address
-- # was provided by a service at a non-loopback address.
answerable :: Address -> Address -> Bool
answerable to from = allowed to from && not ourselves && familyOf from == familyOf to && not compatible
  where
    PathRule allowed = defaultPathRule
    ourselves = from == to || (familyOf from == V6 && addrIP from /= IPv6 0 1 && host from == host to)
    -- a link-local address may have its scope on one side only
    host address = let (hi, lo, _) = wire (addrIP address) in (hi, lo)
    compatible = case addrIP from of
      IPv6 0 lo -> lo /= 1
      _ -> False

unmapped :: Word64 -> Word64 -> IP
unmapped 0 lo | lo `shiftR` 32 == 0xffff = IPv4 (fromIntegral lo)
unmapped hi lo = IPv6 hi lo

-- | A link-local address is of one link, so it is kept with its scope
-- (the interface's number), without which it can be neither answered nor
-- told from the same address on another link. The scope goes into the
-- second 32 bits, as BSD's kernels keep it: they are always zero there
-- (RFC 4291, Section 2.5.6). An address in which they are not is
-- 'Nothing'.
scoped :: IP -> Word32 -> Maybe IP
scoped ip scope = case ip of
  IPv6 hi lo
    | linkLocal hi -> if hi .&. scopeBits /= 0 then Nothing else Just (IPv6 (hi .|. fromIntegral scope) lo)
  _ -> Just ip

-- | An address as the C has it: mapped, and the scope apart.
wire :: IP -> (Word64, Word64, Word32)
wire ip = case ip of
  IPv4 w -> (0, 0xffff `shiftL` 32 .|. fromIntegral w, 0)
  IPv6 hi lo
    | linkLocal hi -> (hi .&. complement scopeBits, lo, fromIntegral (hi .&. scopeBits))
    | otherwise -> (hi, lo, 0)

scopeBits :: Word64
scopeBits = 0xffffffff

-- | fe80::/10
linkLocal :: Word64 -> Bool
linkLocal hi = hi `shiftR` 54 == 0x3fa

------------------------------------------------------------------------------
-- cbits/hd_udp.c
------------------------------------------------------------------------------

-- | @HD_OUT_WORDS@
outWords :: Int
outWords = 8

foreign import ccall unsafe "hd_udp_socket"
  c_socket :: CInt -> IO CInt

foreign import ccall unsafe "hd_udp_bind"
  c_bind :: CInt -> Word64 -> Word64 -> Word16 -> Word32 -> IO CInt

foreign import ccall unsafe "hd_udp_set"
  c_set :: CInt -> CInt -> CInt -> IO CInt

foreign import ccall unsafe "hd_udp_get"
  c_get :: CInt -> CInt -> Ptr CInt -> IO CInt

foreign import ccall unsafe "hd_udp_recv"
  c_recv :: CInt -> Ptr Word8 -> CSize -> CSize -> CInt -> Ptr Word64 -> IO CInt

foreign import ccall unsafe "hd_udp_send"
  c_send :: CInt -> CInt -> CInt -> Word64 -> Word64 -> Word64 -> Word64 -> Word16 -> Word32
         -> Ptr Word8 -> CSize -> IO CInt
