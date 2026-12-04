-- | Our codecs' results in the shim's record form (test-ngtcp2/shim.c).
module Ours
  ( oursFrames
  , frameRec
  , oursTransportParameters
  , oursHeader
  ) where

import qualified Data.ByteString as B
import Data.ByteString (ByteString)
import Data.Word (Word64)
import Hyperdrive.QUIC.Frame
import Hyperdrive.QUIC.Packet
import Hyperdrive.QUIC.TransportParameters
import Shim (Rec(..))

-- | A 1-RTT payload, where every frame type is permitted.
oursFrames :: ByteString -> Either FrameError [Rec]
oursFrames = fmap (map frameRec) . decodeFrames OneRtt

frameRec :: Frame -> Rec
frameRec f = case f of
  Padding n -> r 0x00 [fromIntegral n] []
  Ping -> r 0x01 [] []
  Ack l d rs ecn ->
    r (maybe 0x02 (const 0x03) ecn)
      ([l, d] ++ concat [ [hi, lo] | (lo, hi) <- rs ] ++ maybe [] (\(a, b, c) -> [a, b, c]) ecn) []
  ResetStream s e z -> r 0x04 [s, e, z] []
  StopSending s e -> r 0x05 [s, e] []
  Crypto o d -> r 0x06 [o] [d]
  NewToken t -> r 0x07 [] [t]
  Stream s o d fin -> r 0x08 [s, o, if fin then 1 else 0] [d]
  MaxData v -> r 0x10 [v] []
  MaxStreamData s v -> r 0x11 [s, v] []
  MaxStreams Bidirectional v -> r 0x12 [v] []
  MaxStreams Unidirectional v -> r 0x13 [v] []
  DataBlocked v -> r 0x14 [v] []
  StreamDataBlocked s v -> r 0x15 [s, v] []
  StreamsBlocked Bidirectional v -> r 0x16 [v] []
  StreamsBlocked Unidirectional v -> r 0x17 [v] []
  NewConnectionId sq rpt c t -> r 0x18 [sq, rpt] [c, t]
  RetireConnectionId sq -> r 0x19 [sq] []
  PathChallenge d -> r 0x1a [] [d]
  PathResponse d -> r 0x1b [] [d]
  ConnectionClose e (Just ft) why -> r 0x1c [e, ft] [why]
  ConnectionClose e Nothing why -> r 0x1d [e] [why]
  HandshakeDone -> r 0x1e [] []
  where r = Rec

-- | Parameters as a server sends them, the role in which every
-- parameter is allowed, in the shim's order.
oursTransportParameters :: ByteString -> Either TransportParameterError Rec
oursTransportParameters bs = do
  tp <- decodeTransportParameters Server bs
  let present = maybe 0 (const 1)
      (pcid, ptoken) = maybe (B.empty, B.empty) preferred (tpPreferredAddress tp)
  pure $ Rec 0
    [ present (tpOriginalDestinationConnectionId tp), present (tpInitialSourceConnectionId tp)
    , present (tpRetrySourceConnectionId tp), present (tpStatelessResetToken tp)
    , present (tpPreferredAddress tp)
    , tpMaxIdleTimeout tp, tpMaxUdpPayloadSize tp, tpInitialMaxData tp
    , tpInitialMaxStreamDataBidiLocal tp, tpInitialMaxStreamDataBidiRemote tp
    , tpInitialMaxStreamDataUni tp, tpInitialMaxStreamsBidi tp, tpInitialMaxStreamsUni tp
    , tpAckDelayExponent tp, tpMaxAckDelay tp
    , if tpDisableActiveMigration tp then 1 else 0, tpActiveConnectionIdLimit tp ]
    [ orEmpty (tpOriginalDestinationConnectionId tp), orEmpty (tpInitialSourceConnectionId tp)
    , orEmpty (tpRetrySourceConnectionId tp), orEmpty (tpStatelessResetToken tp)
    , pcid, ptoken ]
  where
    orEmpty = maybe B.empty id
    -- IPv4 address and port, IPv6 address and port, then the connection
    -- ID with its length, then the reset token (RFC 9000 Section 18.2)
    preferred v =
      let n = fromIntegral (B.index v 24)
      in if B.length v < 25 then (B.empty, B.empty)
         else (B.take n (B.drop 25 v), B.take 16 (B.drop (25 + n) v))

-- | A header as ngtcp2's record: its packet type code, the offset of
-- the packet number, version (long headers), the long-form flag, the
-- Length field; the connection IDs and token.
oursHeader :: Int -> ByteString -> Either Discard Rec
oursHeader dcidLen bs = case parsePacket dcidLen bs 0 of
  Parsed p -> Right $ Rec (code (packetType p))
    [ fromIntegral (packetNumberOffset p)
    , if packetType p == OneRtt then 0 else 1
    , if packetType p == OneRtt then 0 else 1
    , if packetType p `elem` [OneRtt, Retry] then 0
      else fromIntegral (packetEnd p - packetNumberOffset p) ]
    [packetDcid p, packetScid p, packetToken p]
  OtherVersion _ _ _ -> Left Truncated   -- not compared: see Main
  VersionNegotiationReceived -> Left Truncated
  Discarded d -> Left d
  where
    code :: PacketType -> Word64
    code t = case t of
      Initial -> 0x10
      ZeroRtt -> 0x11
      Handshake -> 0x12
      Retry -> 0x13
      OneRtt -> 0x40
