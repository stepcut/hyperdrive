{-# LANGUAGE MultiWayIf #-}
-- | A connection's IDs (RFC 9000 Section 5.1; docs/quic-design.md, "Step
-- 5: the endpoint", part 5a): ours, which the endpoint makes and routes
-- and the peer retires; and the peer's, which it issues and we retire.
-- Pure tables with their checks: the core sends the frames, arms the
-- timer and talks to the endpoint.
module Hyperdrive.QUIC.ConnectionIds
  ( Fault(..)
    -- * Ours
  , Ours
  , newOurs
  , wantUpTo
  , ask
  , issue
  , sequenceOf
  , issuing
  , issueSent
  , issueLost
  , issueAcked
  , peerRetired
  , nextExpiry
  , expired
  , ourCounts
    -- * The peer's
  , Peers
  , newPeers
  , noPeers
  , handshakeId
  , preferredId
  , peerIssued
  , peerId
  , spare
  , retireOurselves
  , retiring
  , retireSent
  , retireLost
  , retireAcked
  , peerCounts
    -- * Stateless resets
  , resetMatches
    -- * Limits
  , maxOurs
  , maxWaiting
  , maxRetiredRanges
  ) where

import Control.Monad (foldM)
import Data.Bits (xor, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.List (find)
import qualified Data.Map.Strict as M
import qualified Data.Set as Set
import Data.Word (Word64)
import Hyperdrive.QUIC.Connection.Types (ConnectionId(..), ResetToken(..))
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame (AckRange)
import Hyperdrive.QUIC.Space (insertRange)
import Hyperdrive.QUIC.Time

-- | A frame the peer may not send: the connection's error, and why.
data Fault = Fault !TransportError !String
  deriving (Eq, Show)

------------------------------------------------------------------------
-- Ours

-- | Our connection IDs, by sequence number.
data Ours = Ours
  { oursLive    :: !(M.Map Word64 OurId)               -- ^ issued, or about to be, and not retired
  , oursWaiting :: !(M.Map Word64 Waiting)             -- ^ retired by the peer, still accepted for a PTO
  , oursNext    :: !Word64                             -- ^ the next ID's sequence number
  , oursSent    :: !Word64                             -- ^ one more than the largest sequence number sent
  , oursTarget  :: !Int                                -- ^ how many the peer should have
  , oursAsked   :: !Int                                -- ^ asked of the endpoint and not yet given
  } deriving (Eq, Show)

data OurId = OurId !ConnectionId !(Maybe ResetToken) !Issued
  deriving (Eq, Show)

data Issued = Owed | Sent | Acked
  deriving (Eq, Show)

data Waiting = Waiting !Time !ConnectionId
  deriving (Eq, Show)

-- | The most of our IDs the peer has at once, the handshake's among
-- them.
maxOurs :: Int
maxOurs = 4

-- | While this many retired IDs wait out their PTO no more are asked
-- for (as picoquic): a peer that retires each as it comes would have us
-- route without end.
maxWaiting :: Int
maxWaiting = 8

-- | The handshake's ID; its token, a server's, is in the transport
-- parameters.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
-- # The sequence number of the
-- # initial connection ID is 0.
newOurs :: ConnectionId -> Ours
newOurs i = Ours (M.singleton 0 (OurId i Nothing Acked)) M.empty 1 1 0 0

-- | The handshake is complete, and the peer keeps up to so many. None if
-- ours are empty.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
-- # An endpoint MUST NOT
-- # provide more connection IDs than the peer's limit.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
-- # An endpoint that selects a zero-length connection ID during the
-- # handshake cannot issue a new connection ID.
wantUpTo :: Word64 -> Ours -> Ours
wantUpTo limit o
  | ourEmpty o = o
  | otherwise = o { oursTarget = fromIntegral (min limit (fromIntegral maxOurs)) }

ourEmpty :: Ours -> Bool
ourEmpty o = or [ B.null i | OurId (ConnectionId i) _ _ <- M.elems (oursLive o) ]

-- | How many IDs to ask the endpoint for now: what the peer is short of,
-- unless too many retired ones are still routed.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
-- # An endpoint SHOULD supply a new connection ID when the peer retires a
-- # connection ID.
ask :: Ours -> (Int, Ours)
ask o
  | short > 0, M.size (oursWaiting o) < maxWaiting = (short, o { oursAsked = oursAsked o + short })
  | otherwise = (0, o)
  where short = oursTarget o - M.size (oursLive o) - oursAsked o

-- | The endpoint's answer: the IDs numbered, their frames owed. Never
-- more than were asked for.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
-- # The sequence number on
-- # each newly issued connection ID MUST increase by 1.
issue :: [(ConnectionId, ResetToken)] -> Ours -> Ours
issue ids o0 = foldl' one o0 (take (oursAsked o0) ids)
  where one o (i, t) = o { oursLive = M.insert (oursNext o) (OurId i (Just t) Owed) (oursLive o)
                         , oursNext = oursNext o + 1, oursAsked = oursAsked o - 1 }

-- | The sequence number of an ID of ours that packets may still come to,
-- one retired less than a PTO ago among them.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
-- # When an endpoint issues a connection ID, it MUST accept packets that
-- # carry this connection ID for the duration of the connection or until
-- # its peer invalidates the connection ID via a RETIRE_CONNECTION_ID
-- # frame (Section 19.16).
sequenceOf :: ByteString -> Ours -> Maybe Word64
sequenceOf d o =
  M.foldrWithKey (\n (OurId (ConnectionId i) _ _) other -> if i == d then Just n else other)
    (M.foldrWithKey (\n (Waiting _ (ConnectionId i)) other -> if i == d then Just n else other) Nothing (oursWaiting o))
    (oursLive o)

-- | The IDs whose NEW_CONNECTION_ID is owed, lowest first.
issuing :: Ours -> [(Word64, ConnectionId, ResetToken)]
issuing o = [ (n, i, t) | (n, OurId i (Just t) Owed) <- M.toAscList (oursLive o) ]

issueSent :: Word64 -> Ours -> Ours
issueSent n o = (issued (const Sent) n o) { oursSent = max (oursSent o) (n + 1) }

-- | Owed again, unless acknowledged since or retired.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # New connection IDs are sent in NEW_CONNECTION_ID frames and
-- #    retransmitted if the packet containing them is lost.
-- #    Retransmissions of this frame carry the same sequence number
-- #    value.
issueLost :: Word64 -> Ours -> Ours
issueLost = issued (\s -> if s == Acked then Acked else Owed)

issueAcked :: Word64 -> Ours -> Ours
issueAcked = issued (const Acked)

issued :: (Issued -> Issued) -> Word64 -> Ours -> Ours
issued f n o = o { oursLive = M.adjust (\(OurId i t s) -> OurId i t (f s)) n (oursLive o) }

-- | The peer's RETIRE_CONNECTION_ID, given until when the ID is still
-- accepted (packets sent before it may come after) and the sequence
-- number of the ID that its packet came to. One retired already changes
-- nothing.
peerRetired :: Time -> Word64 -> Word64 -> Ours -> Either Fault Ours
peerRetired until' packetTo n o
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.16
  -- # An endpoint that provides a zero-
  -- # length connection ID MUST treat receipt of a RETIRE_CONNECTION_ID
  -- # frame as a connection error of type PROTOCOL_VIOLATION.
  | ourEmpty o = Left (Fault protocolViolation "RETIRE_CONNECTION_ID for an empty connection ID")
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.16
  -- # Receipt of a RETIRE_CONNECTION_ID frame containing a sequence number
  -- # greater than any previously sent to the peer MUST be treated as a
  -- # connection error of type PROTOCOL_VIOLATION.
  | n >= oursSent o = Left (Fault protocolViolation "a retirement of a connection ID never issued")
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.16
  -- # The sequence number specified in a RETIRE_CONNECTION_ID frame MUST
  -- # NOT refer to the Destination Connection ID field of the packet in
  -- # which the frame is contained.  The peer MAY treat this as a
  -- # connection error of type PROTOCOL_VIOLATION.
  | n == packetTo = Left (Fault protocolViolation "a retirement of its own packet's connection ID")
  | Just (OurId i _ _) <- M.lookup n (oursLive o) =
      Right o { oursLive = M.delete n (oursLive o), oursWaiting = M.insert n (Waiting until' i) (oursWaiting o) }
  | otherwise = Right o

-- | When the first retired ID stops being accepted.
nextExpiry :: Ours -> Maybe Time
nextExpiry o = case [ t | Waiting t _ <- M.elems (oursWaiting o) ] of
  [] -> Nothing
  ts -> Just (minimum ts)

-- | The retired IDs whose time has passed, for the endpoint to route no
-- more.
expired :: Time -> Ours -> ([ConnectionId], Ours)
expired now o =
  let (gone, kept) = M.partition (\(Waiting t _) -> now >= t) (oursWaiting o)
  in ([ i | Waiting _ i <- M.elems gone ], o { oursWaiting = kept })

-- | For the tests: the IDs issued and not retired, those waiting out
-- their PTO, and those asked for.
ourCounts :: Ours -> (Int, Int, Int)
ourCounts o = (M.size (oursLive o), M.size (oursWaiting o), oursAsked o)

------------------------------------------------------------------------
-- The peer's

-- | The peer's connection IDs, by sequence number.
data Peers = Peers
  { peersFirst   :: !(Maybe ConnectionId)    -- ^ the handshake's, once that is complete, retired or not
  , peersLive    :: !(M.Map Word64 PeerId)   -- ^ issued and not retired
  , peersPrior   :: !Word64                  -- ^ the largest Retire Prior To
  , peersRetired :: ![AckRange]              -- ^ every sequence number retired, highest first
  , peersOwed    :: !(Set.Set Word64)        -- ^ retired, the RETIRE_CONNECTION_ID owed
  , peersOut     :: !(Set.Set Word64)        -- ^ retired, the frame sent and not acknowledged
  , peersLimit   :: !Int                     -- ^ our active_connection_id_limit
  } deriving (Eq, Show)

data PeerId = PeerId !ConnectionId !(Maybe ResetToken)
  deriving (Eq, Show)

-- | The ranges of retired sequence numbers kept. An honest peer numbers
-- without gaps, so has one or, as its frames are reordered, a few.
maxRetiredRanges :: Int
maxRetiredRanges = 16

-- | Before the handshake is complete.
noPeers :: Peers
noPeers = Peers Nothing M.empty 0 [] Set.empty Set.empty 0

-- | The peer's IDs as the handshake completes: our limit, the
-- handshake's ID, a server's token for it, and what a server's
-- preferred_address gives.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
-- # If the preferred_address transport
-- # parameter is sent, the sequence number of the supplied connection ID
-- # is 1.
newPeers :: Word64 -> ConnectionId -> Maybe ResetToken -> Maybe (ConnectionId, ResetToken) -> Peers
newPeers limit i token preferred = noPeers
  { peersFirst = Just i
  , peersLive = M.fromList ((0, PeerId i token) : [ (1, PeerId p (Just t)) | Just (p, t) <- [preferred] ])
  , peersLimit = fromIntegral (min limit 1000) }

-- | The peer's ID of the handshake, which its long headers carry
-- whichever of its IDs is in use.
handshakeId :: Peers -> Maybe ConnectionId
handshakeId = peersFirst

-- | The connection ID and token in a preferred_address the decoder took:
-- after an IPv4 and an IPv6 address, each with its port (RFC 9000 Section
-- 18.2).
preferredId :: ByteString -> (ConnectionId, ResetToken)
preferredId bs =
  let n = fromIntegral (B.index bs 24)
      (i, rest) = B.splitAt n (B.drop 25 bs)
  in (ConnectionId (B.copy i), ResetToken (B.copy (B.take 16 rest)))

-- | The peer's NEW_CONNECTION_ID: its sequence number, Retire Prior To,
-- ID and token. One that a path uses may be retired by it: the path looks
-- it up again ('peerId'), and takes a 'spare'.
peerIssued :: Word64 -> Word64 -> ConnectionId -> ResetToken -> Peers -> Either Fault Peers
peerIssued n prior i token p
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.15
  -- # An endpoint that is sending packets with a zero-length Destination
  -- # Connection ID MUST treat receipt of a NEW_CONNECTION_ID frame as a
  -- # connection error of type PROTOCOL_VIOLATION.
  | or [ B.null e | PeerId (ConnectionId e) _ <- M.elems (peersLive p) ] =
      Left (Fault protocolViolation "NEW_CONNECTION_ID from a peer with an empty connection ID")
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.15
  -- # If an endpoint receives a NEW_CONNECTION_ID frame that repeats a
  -- # previously issued connection ID with a different Stateless Reset
  -- # Token field value or a different Sequence Number field value, or if a
  -- # sequence number is used for different connection IDs, the endpoint
  -- # MAY treat that receipt as a connection error of type
  -- # PROTOCOL_VIOLATION.
  --
  -- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.2
  -- # Endpoints are not required to compare new values
  -- # against all previous values, but a duplicate value MAY be treated as
  -- # a connection error of type PROTOCOL_VIOLATION.
  --
  -- Compared with the IDs not retired: the others' contents are not kept.
  | or [ if m == n then i' /= i || t /= Just token else i' == i || t == Just token
       | (m, PeerId i' t) <- M.toList (peersLive p) ] =
      Left (Fault protocolViolation "a connection ID, its sequence number or its token repeated with other contents")
  | otherwise = do
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.15
      -- # A receiver
      -- # MUST ignore any Retire Prior To fields that do not increase the
      -- # largest received Retire Prior To value.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.2
      -- # Upon receipt of an increased Retire Prior To field, the peer MUST
      -- # stop using the corresponding connection IDs and retire them with
      -- # RETIRE_CONNECTION_ID frames before adding the newly provided
      -- # connection ID to the set of active connection IDs.
      p1 <- if prior > peersPrior p
              then foldM (flip retire) p { peersPrior = prior } (takeWhile (< prior) (M.keys (peersLive p)))
              else Right p
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.15
      -- # Receipt
      -- # of the same frame multiple times MUST NOT be treated as a connection
      -- # error.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-19.15
      -- # An endpoint that receives a NEW_CONNECTION_ID frame with a sequence
      -- # number smaller than the Retire Prior To field of a previously
      -- # received NEW_CONNECTION_ID frame MUST send a corresponding
      -- # RETIRE_CONNECTION_ID frame that retires the newly received connection
      -- # ID, unless it has already done so for that sequence number.
      p2 <- if | any (\(lo, hi) -> n >= lo && n <= hi) (peersRetired p1) -> Right p1
               | n < peersPrior p1 -> retire n p1
               | otherwise -> Right p1 { peersLive = M.insert n (PeerId i (Just token)) (peersLive p1) }
      -- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.1
      -- # After processing a NEW_CONNECTION_ID frame and
      -- # adding and retiring active connection IDs, if the number of active
      -- # connection IDs exceeds the value advertised in its
      -- # active_connection_id_limit transport parameter, an endpoint MUST
      -- # close the connection with an error of type CONNECTION_ID_LIMIT_ERROR.
      if | M.size (peersLive p2) > peersLimit p2 -> Left (Fault connectionIdLimitError "more connection IDs than our limit")
         | otherwise -> Right p2

-- | Every retirement of one of the peer's IDs: the frame owed, the number
-- remembered.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.2
-- # An endpoint SHOULD limit the number of connection IDs it has retired
-- # locally for which RETIRE_CONNECTION_ID frames have not yet been
-- # acknowledged.  An endpoint SHOULD allow for sending and tracking a
-- # number of RETIRE_CONNECTION_ID frames of at least twice the value of
-- # the active_connection_id_limit transport parameter.  An endpoint MUST
-- # NOT forget a connection ID without retiring it, though it MAY choose
-- # to treat having connection IDs in need of retirement that exceed this
-- # limit as a connection error of type CONNECTION_ID_LIMIT_ERROR.
retire :: Word64 -> Peers -> Either Fault Peers
retire n p
  | Set.size owed + Set.size (peersOut p) > 2 * peersLimit p =
      Left (Fault connectionIdLimitError "too many retirements not acknowledged")
  | length ranges > maxRetiredRanges = Left (Fault connectionIdLimitError "too many gaps in the retired sequence numbers")
  | otherwise = Right p { peersLive = M.delete n (peersLive p), peersRetired = ranges, peersOwed = owed }
  where
    owed = Set.insert n (peersOwed p)
    ranges = insertRange n (peersRetired p)

-- | The ID of a sequence number and its reset token, if it came with one
-- (a client's handshake ID has none): nothing once it is retired. Which
-- path uses which is the paths' to say (step 5, part 5d-iii).
peerId :: Word64 -> Peers -> Maybe (ConnectionId, Maybe ResetToken)
peerId n p = (\(PeerId i t) -> (i, t)) <$> M.lookup n (peersLive p)

-- | The lowest ID not among those the paths use. A peer with an empty ID
-- has only that one, and every path uses it.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.5
-- # An endpoint MUST NOT reuse a connection ID when sending from more than
-- # one local address -- for example, when initiating connection migration
-- # as described in Section 9.2 or when probing a new network path as
-- # described in Section 9.1.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-9.5
-- # Similarly, an endpoint MUST NOT reuse a connection ID when sending to
-- # more than one destination address.
spare :: [Word64] -> Peers -> Maybe Word64
spare used p = case M.toList (peersLive p) of
  [(n, PeerId (ConnectionId i) _)] | B.null i -> Just n
  live -> fst <$> find ((`notElem` used) . fst) live

-- | An ID no path uses any more, retired unasked; not an empty one, nor
-- one retired already.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-5.1.2
-- # An endpoint can change the connection ID it uses for a peer to
-- # another available one at any time during the connection.
retireOurselves :: Word64 -> Peers -> Either Fault Peers
retireOurselves n p = case M.lookup n (peersLive p) of
  Just (PeerId (ConnectionId i) _) | not (B.null i) -> retire n p
  _ -> Right p

-- | The sequence numbers whose RETIRE_CONNECTION_ID is owed.
retiring :: Peers -> [Word64]
retiring = Set.toAscList . peersOwed

retireSent :: Word64 -> Peers -> Peers
retireSent n p = p { peersOwed = Set.delete n (peersOwed p), peersOut = Set.insert n (peersOut p) }

-- | Owed again, unless acknowledged since.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-13.3
-- # Likewise, retired connection IDs are sent in
-- #    RETIRE_CONNECTION_ID frames and retransmitted if the packet
-- #    containing them is lost.
retireLost :: Word64 -> Peers -> Peers
retireLost n p
  | Set.member n (peersOut p) = p { peersOut = Set.delete n (peersOut p), peersOwed = Set.insert n (peersOwed p) }
  | otherwise = p

retireAcked :: Word64 -> Peers -> Peers
retireAcked n p = p { peersOwed = Set.delete n (peersOwed p), peersOut = Set.delete n (peersOut p) }

-- | For the tests: the IDs not retired, the retirements not acknowledged,
-- and the ranges of retired numbers.
peerCounts :: Peers -> (Int, Int, Int)
peerCounts p = (M.size (peersLive p), Set.size (peersOwed p) + Set.size (peersOut p), length (peersRetired p))

------------------------------------------------------------------------
-- Stateless resets

-- | Whether a datagram's last 16 octets are one of the tokens. Every
-- octet of every token is looked at, whatever the others were, so the
-- time says nothing of a token (checked by reading: no test sees it).
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.3.1
-- # When comparing a datagram to stateless reset token values, endpoints
-- # MUST perform the comparison without leaking information about the
-- # value of the token.
resetMatches :: ByteString -> [ResetToken] -> Bool
resetMatches trailing = foldl' (\found (ResetToken t) -> same t .|. found) False
  where
    same t = B.length t == B.length trailing && B.foldl' (.|.) 0 (B.packZipWith xor t trailing) == 0
