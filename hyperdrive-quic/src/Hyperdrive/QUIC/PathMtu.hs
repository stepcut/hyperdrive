-- | The size of datagram a path carries (RFC 9000 Section 14):
-- DPLPMTUD with a fixed list of sizes, tried once the handshake is
-- confirmed, largest first, one probe in flight at a time
-- (docs/quic-design.md, "Plan: part 4e"). The state of one path, and
-- its transitions; the connection sends the probes and says which were
-- acknowledged and lost. Pure.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.2
-- # An endpoint SHOULD use DPLPMTUD (Section 14.3) or PMTUD
-- # (Section 14.2.1) to determine whether the path to a destination will
-- # support a desired maximum datagram size without fragmentation.
module Hyperdrive.QUIC.PathMtu
  ( PathMtu(..)
  , newPathMtu
  , minDatagram
  , probeSizes
  , search
  , nextProbe
  , probeSent
  , probeAcked
  , probeLost
  , maxProbeLosses
  ) where

import Data.Bits (shiftR)
import Data.List (nub)
import Data.Word (Word64)
import Hyperdrive.QUIC.Connection.Types (IP(..))

data PathMtu = PathMtu
  { pmSize   :: !Int                     -- ^ the largest datagram we send, probes aside
  , pmList   :: ![Int]                   -- ^ the sizes still to try, largest first
  , pmLosses :: !Int                     -- ^ probes of the first of them lost
  , pmOut    :: !(Maybe (Word64, Int))   -- ^ the probe in flight: its number and size
  , pmFrom   :: !Word64                  -- ^ an ACK of a probe numbered below this says nothing
  } deriving (Eq, Show)

-- | A path not yet searched.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.3
-- # Endpoints SHOULD set the initial value of BASE_PLPMTU (Section 5.1 of
-- # [DPLPMTUD]) to be consistent with QUIC's smallest allowed maximum
-- # datagram size.
newPathMtu :: PathMtu
newPathMtu = PathMtu { pmSize = minDatagram, pmList = [], pmLosses = 0, pmOut = Nothing, pmFrom = 0 }

-- | The smallest allowed maximum datagram size, which every path QUIC
-- runs on carries.
minDatagram :: Int
minDatagram = 1200

-- | The sizes to try on a path to an address, given the peer's
-- max_udp_payload_size and our own limit, largest first: IP packets of
-- 1500 octets (Ethernet), 1492 (PPPoE), 1420 (WireGuard), 1380 (other
-- tunnels) and 1280 (IPv6's minimum), less the IP and UDP headers. One
-- past a limit is tried at the limit; one that is no gain, or tried
-- already, is not. An IPv4-mapped IPv6 address is reached over IPv4.
probeSizes :: IP -> Word64 -> Int -> [Int]
probeSizes ip peer ours = nub [ s | mtu <- [1500, 1492, 1420, 1380, 1280], let s = min limit (mtu - headers), s > minDatagram ]
  where
    limit = min ours (fromIntegral (min peer 65527))
    headers = case ip of
      IPv4 _ -> 28
      IPv6 0 lo | lo `shiftR` 32 == 0xffff -> 28
      IPv6 _ _ -> 48

-- | A search of the sizes starts, the path's next packet having the
-- number given: a probe sent before says nothing in it.
search :: [Int] -> Word64 -> PathMtu -> PathMtu
search sizes from pm = pm { pmList = foldr seq sizes sizes, pmLosses = 0, pmOut = Nothing, pmFrom = from }

-- | The size of the probe that may go now: none while one is in flight,
-- or once the search has ended.
nextProbe :: PathMtu -> Maybe Int
nextProbe pm = case (pmOut pm, pmList pm) of
  (Nothing, size : _) -> Just size
  _ -> Nothing

probeSent :: Word64 -> Int -> PathMtu -> PathMtu
probeSent !pn !size pm = pm { pmOut = Just (pn, size) }

-- | A probe acknowledged, declared lost before or not: the path carries
-- its size, and the search ends: the smaller sizes need no trying, and
-- every larger one was given up before this one was tried.
probeAcked :: Word64 -> Int -> PathMtu -> PathMtu
probeAcked pn size pm
  | pn < pmFrom pm = pm
  | otherwise = pm { pmSize = max size (pmSize pm), pmList = [], pmLosses = 0
                   , pmOut = if fmap fst (pmOut pm) == Just pn then Nothing else pmOut pm }

-- | A probe declared lost. The third of a size gives that size up.
probeLost :: Word64 -> PathMtu -> PathMtu
probeLost pn pm
  | fmap fst (pmOut pm) /= Just pn = pm
  | pmLosses pm + 1 < maxProbeLosses = gone { pmLosses = pmLosses pm + 1 }
  | otherwise = gone { pmList = drop 1 (pmList pm), pmLosses = 0 }
  where gone = pm { pmOut = Nothing }

-- | The losses that give a size up (DPLPMTUD's MAX_PROBES, 3).
maxProbeLosses :: Int
maxProbeLosses = 3
