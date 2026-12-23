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
    -- * A path that shrinks
  , fall
  , fallRest
  , largeAcked
  , lossEvent
  , maxBursts
  , maxPtos
  , refused
  ) where

import Data.Bits (shiftR)
import Data.List (nub)
import Data.Word (Word64)
import Hyperdrive.QUIC.Connection.Types (IP(..))
import Hyperdrive.QUIC.Time

data PathMtu = PathMtu
  { pmSize   :: !Int                     -- ^ the largest datagram we send, probes aside
  , pmList   :: ![Int]                   -- ^ the sizes still to try, largest first
  , pmLosses :: !Int                     -- ^ probes of the first of them lost
  , pmOut    :: !(Maybe (Word64, Int))   -- ^ the probe in flight: its number and size
  , pmFrom   :: !Word64                  -- ^ an ACK of a probe numbered below this says nothing
  , pmSearchAt   :: !(Maybe Time)        -- ^ after a fall: no probe before this
  , pmBursts     :: !Int                 -- ^ loss events in a row of nothing but packets above 1200 ('lossEvent')
  , pmLargeAcked :: !(Maybe Word64)      -- ^ the newest packet above 1200 acknowledged
  } deriving (Eq, Show)

-- | A path not yet searched.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-14.3
-- # Endpoints SHOULD set the initial value of BASE_PLPMTU (Section 5.1 of
-- # [DPLPMTUD]) to be consistent with QUIC's smallest allowed maximum
-- # datagram size.
newPathMtu :: PathMtu
newPathMtu = PathMtu { pmSize = minDatagram, pmList = [], pmLosses = 0, pmOut = Nothing, pmFrom = 0
                    , pmSearchAt = Nothing, pmBursts = 0, pmLargeAcked = Nothing }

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
-- once the search has ended, or for a while after a fall.
nextProbe :: Time -> PathMtu -> Maybe Int
nextProbe now pm = case (pmOut pm, pmList pm) of
  (Nothing, size : _) | maybe True (<= now) (pmSearchAt pm) -> Just size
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

------------------------------------------------------------------------
-- A path that shrinks (docs/quic-design.md, "Plan: part 4e", P2)

-- | The path no longer carries the size found: 1200 again, and a new
-- search of the sizes, from the path's next packet number, after
-- 'fallRest'.
fall :: Time -> [Int] -> Word64 -> PathMtu -> PathMtu
fall now sizes from pm =
  (search sizes from pm) { pmSize = minDatagram, pmSearchAt = Just $! addDuration now fallRest, pmBursts = 0 }

-- | How long after a fall no probe goes: 60 s, as quinn's and
-- s2n-quic's.
fallRest :: Duration
fallRest = milliseconds 60000

-- | A packet above 1200 acknowledged, a probe or not, declared lost
-- before or not: one newer than any before it says that the path still
-- carries such packets.
largeAcked :: Word64 -> PathMtu -> PathMtu
largeAcked pn pm
  | maybe True (pn >) (pmLargeAcked pm) = pm { pmLargeAcked = Just pn, pmBursts = 0 }
  | otherwise = pm

-- | The packets one event declared lost, by number and size: those in
-- flight, path MTU probes aside. All above 1200, and one of them newer
-- than any such acknowledged: a sign that the path has shrunk, and
-- 'maxBursts' of them in a row are taken for it. Any other loss breaks
-- the row; an event with no such packet says nothing. Only the
-- connection falls ('fall').
lossEvent :: [(Word64, Int)] -> PathMtu -> PathMtu
lossEvent lost pm
  | pmSize pm <= minDatagram || null lost = pm
  | all ((> minDatagram) . snd) lost, any (\(pn, _) -> maybe True (pn >) (pmLargeAcked pm)) lost = pm { pmBursts = pmBursts pm + 1 }
  | otherwise = pm { pmBursts = 0 }

-- | The loss events in a row that are a fall.
maxBursts :: Int
maxBursts = 4

-- | The PTOs in a row, with no ACK between, that are a fall (lsquic's).
maxPtos :: Int
maxPtos = 3

-- | The socket refused a datagram of this size: no size from it up is
-- tried in this search, and a probe in flight of one is over.
refused :: Int -> PathMtu -> PathMtu
refused size pm = pm { pmList = foldr seq smaller smaller, pmLosses = 0, pmOut = if maybe False ((>= size) . snd) (pmOut pm) then Nothing else pmOut pm }
  where smaller = filter (< size) (pmList pm)
