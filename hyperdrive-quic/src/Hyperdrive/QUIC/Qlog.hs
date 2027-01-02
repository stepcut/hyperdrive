{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | A connection's log in qlog (docs/quic-design.md, part 6f): from each
-- step's time, input, connection and outputs to the octets of its
-- events, as draft-ietf-quic-qlog-main-schema-16 and
-- draft-ietf-quic-qlog-quic-events-16 have them, in a JSON text sequence
-- (RFC 7464). Pure, and the core does not know of it: a shell's observer
-- calls it.
--
-- Nothing secret goes in: no keys, tokens or reset tokens, and of
-- streams and of CRYPTO only the lengths. Addresses and connection IDs
-- do.
--
-- A peer chooses most of what is in an event, so each has a bound: at
-- most 'maxFrames' frames a packet and 'maxRanges' ranges an ACK, with a
-- warning that says how many were left out.
module Hyperdrive.QUIC.Qlog
  ( Log
  , startLog
  , stepEvents
  , warningEvent
  , afterGap
  , Events(..)
  , noEvents
    -- * For the tests
  , maxFrames
  , maxRanges
  ) where

import Control.Monad ((<$!>))
import Data.Bits (shiftL, shiftR, testBit, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.ByteString.Builder (Builder)
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Builder.Extra as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.List (intersperse, sortOn)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Word (Word64, Word8)
import qualified Hyperdrive.QUIC.Congestion as CC
import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types hiding (StopSending)
import Hyperdrive.QUIC.Error
import Hyperdrive.QUIC.Frame (Frame(..), decodeFrames)
import qualified Hyperdrive.QUIC.Keys as K
import Hyperdrive.QUIC.Packet (PacketType(..))
import qualified Hyperdrive.QUIC.Packet as P
import Hyperdrive.QUIC.PathMtu (PathMtu(..))
import qualified Hyperdrive.QUIC.Recovery as R
import Hyperdrive.QUIC.Space (SentPacket(..), SpaceKind(..))
import qualified Hyperdrive.QUIC.Space as S
import Hyperdrive.QUIC.Time
import Hyperdrive.QUIC.TransportParameters (Role(..), TransportParameters(..), decodeTransportParameters)

-- | The most frames of one packet that are logged: a packet of 1200
-- PINGs is 1200 frames.
maxFrames :: Int
maxFrames = 64

-- | The most ranges of one ACK that are logged.
maxRanges :: Int
maxRanges = 64

-- | What the log must know of the steps before.
data Log = Log
  { lgStart    :: !Time                -- ^ what the events' times are counted from
  , lgBefore   :: !(Maybe Conn)        -- ^ the connection before the step; none before the first. One that has ended holds nothing ('end')
  , lgTuples   :: ![Tuple]             -- ^ the paths' names
  , lgNext     :: !Int                 -- ^ the next of them
  , lgNamed    :: !Int                 -- ^ those below it are logged
  , lgMetrics  :: !Metrics             -- ^ the recovery metrics last logged
  , lgPeer     :: !(Maybe Word64)      -- ^ the peer's ack_delay_exponent, once its parameters are logged
  , lgPeerTold :: !Bool                -- ^ they are logged
  , lgExponent :: !Word64              -- ^ ours
  , lgClose    :: !(Maybe OutDatagram) -- ^ our close, sealed and not yet sent
  , lgClosed   :: !(Maybe CloseReason) -- ^ why it closed, once it has
  , lgEndTold  :: !Bool                -- ^ connection_closed is logged
  }

-- | A path and its tuple's number: 0 is the handshake's, whose name is
-- the empty string.
data Tuple = Tuple !PathInfo !Int

-- | Some events: how many, and their records' octets, which refer to
-- nothing else.
data Events = Events { eventCount :: !Int, eventOctets :: !ByteString }
  deriving (Eq, Show)

noEvents :: Events
noEvents = Events 0 B.empty

-- | A connection's log, begun after its first step, which is then given
-- to 'stepEvents': the header's record first. The wall clock's time is
-- for people: RFC 3339, as the draft has it.
startLog :: ByteString -> Time -> Conn -> (ByteString, Log)
startLog wall now c = (eventOctets (packed [header]), Log
  { lgStart = now, lgBefore = Nothing, lgTuples = [], lgNext = 0, lgNamed = 1, lgMetrics = noMetrics
  , lgPeer = Nothing, lgPeerTold = False, lgExponent = maybe 3 tpAckDelayExponent (ours c), lgClose = Nothing
  , lgClosed = Nothing, lgEndTold = False })
  where
    header = object
      [ ("file_schema", text "urn:ietf:params:qlog:file:sequential")
      , ("serialization_format", text "application/qlog+json-seq")
      , ("trace", object
          [ ("common_fields", object
              [ ("group_id", idHex (connOriginalDcid c))
              , ("time_format", text "relative_to_epoch")
              , ("reference_time", object
                  [ ("clock_type", text "monotonic"), ("epoch", text "unknown"), ("wall_clock_time", text wall) ]) ])
          , ("vantage_point", object [ ("type", text (case connRole c of Server -> "server"; Client -> "client")) ])
          , ("event_schemas", array [ text "urn:ietf:params:qlog:events:quic-16", text "urn:ietf:params:qlog:events:loglevel" ]) ]) ]

-- | Our own transport parameters, as they are sent.
ours :: Conn -> Maybe TransportParameters
ours c = either (const Nothing) Just (decodeTransportParameters (connRole c) (ourTransportParameters c))

-- | The events of one step of the core: its time, its input, the
-- connection after it and its outputs. A packet dropped is told by its
-- 'Dropped' alone, whatever the input was, so each is told once.
--
-- Both parts are thunks over the connection until they are forced, which
-- is for the caller to do before it keeps them: the next log without the
-- events, where there is no room for them.
stepEvents :: Time -> Input -> Conn -> [Output] -> Log -> (Log, Events)
stepEvents now input c outs lg = (lg', packed (map (uncurry (event lg now)) events))
  where
    before = lgBefore lg
    lg' = lg { lgBefore = Just c
             , lgTuples = kept, lgNext = next, lgNamed = max 1 next, lgMetrics = metrics, lgPeer = peer, lgPeerTold = isJust peer
             , lgClose = if connState c == Ended then Nothing else sealed
             , lgClosed = reason, lgEndTold = isJust reason }

    events = first ++ named ++ overdue ++ received ++ [ packetDropped r | Dropped r <- outs ] ++ losses ++ keys ++ remote ++ sent ++ refused ++ measured ++ closed ++ gone

    first = case before of
      Just _ -> []
      Nothing -> version : started ++ [ ("parameters_set", ("initiator", text "local") : parameters p) | Just p <- [ours c] ]
    version = case connRole c of
      Server -> ("version_information", [("server_versions", array [v1]), ("chosen_version", v1)])
      Client -> ("version_information", [("client_versions", array [v1]), ("chosen_version", v1)])
    started = [ ("connection_started", [ ("local", endpointInfo (pathLocal (viewInfo p)) (connOurId c))
                                       , ("remote", endpointInfo (pathRemote (viewInfo p)) (connPeerId c)) ])
              | p <- take 1 (connPaths c) ]

    -- The paths: a name for each that the core has, or that a packet came
    -- from or went to; the name gone with the path, but all go untold with
    -- the connection.
    here = map viewInfo (connPaths c)
    used = here ++ cameFrom ++ [ p | Transmit p _ <- outs ] ++ [ p | SendClose p <- outs ]
    (tuples, next) = foldl name (lgTuples lg, lgNext lg) used
    name (ts, n) p | any (\(Tuple q _) -> q == p) ts = (ts, n)
                   | otherwise = (ts ++ [Tuple p n], n + 1)
    (kept, left) = (forced [ t | t@(Tuple p _) <- tuples, p `elem` here ], [ n | Tuple p n <- tuples, p `notElem` here ])
    named = [ ("tuple_assigned", [ ("tuple_id", tupleId n), ("tuple_remote", addressInfo (pathRemote p)), ("tuple_local", addressInfo (pathLocal p)) ])
            | Tuple p n <- tuples, n >= lgNamed lg ]
    gone = [ ("tuple_assigned", [("tuple_id", tupleId n)]) | connState c < Closing, n <- left ]
    tuple p = [ ("tuple", tupleId n) | Tuple q n <- tuples, q == p, n > 0 ]

    -- What arrived, if the core took it.
    dropped = not (null [ () | Dropped _ <- outs ])
    cameFrom = case input of
      _ | dropped -> [] -- a path that the core refused has no name
      PacketOpened p _ _ -> [p]
      PacketOpenedAt _ p _ _ -> [p]
      PacketBuffered p _ _ -> [p]
      _ -> []
    opened = case input of
      PacketOpened p o payload -> Just (p, o, payload, [])
      PacketOpenedAt _ p o payload -> Just (p, o, payload, [("trigger", text "keys_available")])
      _ -> Nothing
    openedFrames = case opened of
      Just (_, o, payload, _) -> either (const []) id (decodeFrames (packetType (opLevel o)) payload)
      Nothing -> []
    received = case input of
      _ | dropped -> []
      PacketBuffered p _ octets -> [ ("packet_buffered", [ ("header", object [("packet_type", text "1RTT")]), ("raw", object [("length", int (B.length octets))])
                                                        ] ++ tuple p ++ [("trigger", text "keys_unavailable")]) ]
      RetryReceived scid _ -> [ ("packet_received", [("header", object [("packet_type", text "retry"), ("version", v1), ("scid", idHex scid)])]) ]
      PeerReset -> [ ("packet_received", [("header", object [("packet_type", text "stateless_reset")])]) ]
      _ -> case opened of
        Nothing -> []
        Just (p, o, payload, why) ->
          let (frames, notes) = framesOf (fromMaybe 3 (lgPeer lg)) (opLevel o) (opNumber o) openedFrames
          in ("packet_received", [ ("header", receivedHeader o), ("frames", frames), ("raw", object [("payload_length", int (B.length payload))])
                                 ] ++ tuple p ++ why) : notes
    receivedHeader o = object ([ ("packet_type", text (typeName (opLevel o))) ] ++ phase ++
      [ ("packet_number_length", int (fromIntegral (opFirst o .&. 3) + 1 :: Int)), ("packet_number", number (opNumber o)) ] ++ long)
      where
        oneRtt = opLevel o == ApplicationSpace
        phase = if not oneRtt then [] else ("spin_bit", bool (opFirst o `testBit` 5)) :
          [ ("key_phase", number (K.generationOf (opGeneration o) (connKeys b))) | Just b <- [before] ]
        long = if oneRtt then [] else [("version", v1), ("scid", idHex (opScid o))]

    -- The losses that the timer declares, which is before the input: a
    -- step that closes or discards keys leaves nothing to see them by, so
    -- they are found again as the core found them.
    overdue = [ packetLost lvl largest p | (lvl, ps) <- timed, Just largest <- [S.largestAcked (sentBefore lvl)], p <- ps ]
    timed = case before of
      Just b | connState b < Closing, connState c /= Ended, connProbesOwed b == 0
             , Just (t, R.LossMode lvl) <- R.lossTimer (connRecovery b), t <= now ->
                 let (ps, _, _) = R.detectLost now lvl (sentBefore lvl) (connRecovery b) in [(lvl, reverse ps)]
      _ -> []
    -- Any other loss: a packet sent that is tracked no more, numbered no
    -- higher than the largest acknowledged (RFC 9002 Section 6.1), was
    -- acknowledged now or is lost. None is, whatever became of it, once
    -- the connection closes, when its keys are discarded (the space is
    -- then a new one, with none acknowledged), or when the socket refused
    -- it. Looked for only if fewer are tracked than were
    -- and were sent; then by all up to the largest acknowledged, as the
    -- core does.
    losses = case before of
      Just _ | connState c < Closing -> concatMap lostIn [InitialSpace, HandshakeSpace, ApplicationSpace]
      _ -> []
    sentBefore lvl = maybe (S.spaceIn lvl S.newSpaces) (S.spaceIn lvl . connSpaces) before
    lostIn lvl
      | S.packetsSent after >= S.packetsSent (sentBefore lvl) + sentNow = []
      | otherwise = case S.largestAcked after of
          Nothing -> []
          Just largest ->
            let still = map sentNumber (S.sentUpTo largest after)
                known = acknowledged lvl ++ [ (n, n) | (l, n) <- told, l == lvl ]
            in [ packetLost lvl largest p
               | p <- outside (sortOn fst known) (missing still (S.sentUpTo largest (sentBefore lvl))), sentInFlight p || not forgetful ]
      where
        after = S.spaceIn lvl (connSpaces c)
        sentNow = length [ () | (_, OutDatagram ps) <- transmitted, o <- ps, outLevel o == lvl ]
        -- with so many packets that are not in flight, the oldest is
        -- forgotten as another is sent: not lost. None that is not in
        -- flight is then told of, which is at most a lost ACK
        forgetful = S.packetsSent after - S.packetsInFlight after >= S.maxForgettable
    told = [ (lvl, sentNumber p) | (lvl, ps) <- timed, p <- ps ] ++ case input of
      SendFailed _ ps _ -> ps
      _ -> []
    packetLost lvl largest p = ("packet_lost",
      [ ("header", object [("packet_type", text (typeName lvl)), ("packet_number", number (sentNumber p))]) ]
      ++ [ ("is_mtu_probe_packet", bool True) | S.isMtuProbe p ]
      ++ [ ("trigger", text (if largest >= sentNumber p + R.packetThreshold then "reordering_threshold" else "time_threshold")) ])
    acknowledged lvl = case opened of
      Just (_, o, _, _) | opLevel o == lvl -> concat [ ranges | Ack { ackRanges = ranges } <- openedFrames ]
      _ -> []

    keys = installed ++ updated ++ discarded
    installed = case input of
      Tls es -> [ ("key_updated", ("key_type", keyType lvl dir) : [ ("key_phase", int (0 :: Int)) | lvl == ApplicationSpace ] ++ [("trigger", text "tls")])
                | TlsKeys lvl dir _ <- es ]
      _ -> []
    -- A 1-RTT key update is the peer's if our read keys pass our write
    -- keys (RFC 9001 Section 6).
    updated = case before of
      Nothing -> []
      Just b ->
        let (r0, w0, r1, w1) = (K.readGeneration (connKeys b), K.writeGeneration (connKeys b), K.readGeneration (connKeys c), K.writeGeneration (connKeys c))
            update dir n theirs = ("key_updated", [ ("key_type", keyType ApplicationSpace dir), ("key_phase", number n)
                                                 , ("trigger", text (if theirs then "remote_update" else "local_update")) ])
        in [ update Read r1 (r1 > w0) | r1 > r0 ] ++ [ update Write w1 (r1 > r0 && r1 >= w1 && r1 > w0) | w1 > w0 ]
    discarded = [ ("key_discarded", [("key_type", keyType lvl dir), ("trigger", text "tls")])
                | lvl <- connDiscarded c, lvl `notElem` maybe [] connDiscarded before, dir <- [Read, Write] ]
    keyType lvl dir = text (side <> "_" <> secret)
      where
        side = if (connRole c == Server) == (dir == Write) then "server" else "client"
        secret = case lvl of
          InitialSpace -> "initial_secret"
          HandshakeSpace -> "handshake_secret"
          ApplicationSpace -> "1rtt_secret"

    (peer, remote) = case connPeerParameters c of
      Just p | not (lgPeerTold lg) -> (Just $! tpAckDelayExponent p, [ ("parameters_set", ("initiator", text "remote") : parameters p) ])
      _ -> (lgPeer lg, [])

    -- What was sent. The probes that a PTO asks for go first, but for the
    -- paths' own packets, each a datagram that begins with its
    -- PATH_CHALLENGE or PATH_RESPONSE. While a datagram is taken in none
    -- is sent, though those owed may be given up then, with a level's keys
    -- or for another path. (A path that fails in a later step can give them
    -- up too, if a PTO had fired just before; what that step sends is then
    -- marked wrongly. And a client that probes with nothing in flight owes
    -- one and not two: a second datagram of that step is marked too.)
    sent = concat (marked probes transmitted)
      ++ concat [ datagramSent False p dg | SendClose p <- outs, Just dg <- [sealed] ]
    transmitted = [ (p, dg) | Transmit p dgs <- outs, dg <- dgs ]
    marked n ((p, dg) : rest)
      | n > 0, not (ofPath dg) = datagramSent True p dg : marked (n - 1) rest
      | otherwise = datagramSent False p dg : marked n rest
    marked _ [] = []
    ofPath (OutDatagram ps) = or [ octet (outPayload o) 0 `elem` [0x1a, 0x1b] | o <- take 1 ps ]
    probes = case before of
      Just b | not (whileReceiving input) -> (if R.ptoCount (connRecovery c) > R.ptoCount (connRecovery b) then 2 else connProbesOwed b) - connProbesOwed c
      _ -> 0
    sealed = case [ dg | SealClose dg <- outs ] of
      dg : _ -> Just dg
      [] -> lgClose lg
    datagramSent probe p (OutDatagram ps) = concatMap (packetSent probe p) ps
    packetSent probe p o =
      let lvl = outLevel o
          (frames, notes) = framesOf (lgExponent lg) lvl (outNumber o) (either (const []) id (decodeFrames (packetType lvl) (outPayload o)))
      in ("packet_sent", [ ("header", sentHeader o), ("frames", frames)
                         , ("raw", object [ ("length", int (B.length (outHeader o) + B.length (outPayload o) + 16)), ("payload_length", int (B.length (outPayload o))) ]) ]
                         ++ [ ("is_mtu_probe_packet", bool True) | lvl == ApplicationSpace, outNumber o `elem` mtuProbes ]
                         ++ tuple p ++ [ ("trigger", text "pto_probe") | probe ]) : notes
    mtuProbes = [ n | p <- connPaths c, Just (n, _) <- [pmOut (viewMtu p)] ]
    sentHeader o = object ([ ("packet_type", text (typeName (outLevel o))) ] ++ phase ++
      [ ("packet_number_length", int (fromIntegral (octet h 0 .&. 3) + 1 :: Int)), ("packet_number", number (outNumber o)) ] ++ ids)
      where
        h = outHeader o
        generation = K.writeGeneration (connKeys c)
        -- the keys may have been updated after it, in the same step
        phase | outLevel o /= ApplicationSpace = []
              | otherwise = [ ("spin_bit", bool (octet h 0 `testBit` 5))
                            , ("key_phase", number (if odd generation == octet h 0 `testBit` 2 then generation else max 1 generation - 1)) ]
        ids | outLevel o == ApplicationSpace = [("dcid", hex (B.drop 1 (B.take (outPnOffset o) h)))]
            | otherwise = let (dcid, rest) = B.splitAt (fromIntegral (octet h 5)) (B.drop 6 h)
                          in [("version", v1), ("scid", hex (B.take (fromIntegral (octet rest 0)) (B.drop 1 rest))), ("dcid", hex dcid)]

    refused = case input of
      SendFailed _ ps size -> [ warning ("the socket refused a datagram of " <> BB.intDec size <> " octets for its size: packets "
                                         <> mconcat (intersperse ", " [ BB.byteString (typeName lvl) <> " " <> BB.word64Dec n | (lvl, n) <- ps ])) ]
      _ -> []

    metrics = if connState c < Closing then metricsOf c else lgMetrics lg
    measured = [ ("recovery_metrics_updated", fields) | let fields = changed (lgMetrics lg) metrics, not (null fields) ]

    reason = case lgClosed lg of
      Nothing -> copied <$!> listToMaybe (concatMap reasonOf outs)
      known -> known
    -- kept, it must not be a part of the receive buffer
    copied why = case why of
      ClosedByUs code r -> ClosedByUs code (B.copy r)
      ClosedByPeer code r -> ClosedByPeer code (B.copy r)
      _ -> why
    reasonOf o = case o of
      ClosingUntil _ why -> [why]
      DrainingUntil _ why -> [why]
      Closed why -> [why]
      _ -> []
    closed = [ ("connection_closed", closeFields why) | not (lgEndTold lg), Just why <- [reason] ]

-- | A packet dropped, and why.
packetDropped :: DropReason -> Event
packetDropped r = ("packet_dropped", [("details", object [("reason", text why)]), ("trigger", text trigger)])
  where
    (trigger, why) = case r of
      NoKeysYet -> ("keys_unavailable", "no_keys_yet")
      KeysDiscarded -> ("keys_unavailable", "keys_discarded")
      Undecryptable -> ("decryption_failure", "undecryptable")
      BufferedKeysFull -> ("rejected", "too_many_buffered")
      DuplicatePacket -> ("duplicate", "duplicate")
      WrongConnectionId -> ("connection_unknown", "wrong_connection_id")
      ShortInitialDatagram -> ("invalid", "short_initial_datagram")
      TokenFromServer -> ("invalid", "token_from_server")
      ForgeableInitial -> ("invalid", "error_in_initial")
      RetryDiscarded -> ("invalid", "retry_discarded")
      AfterClose -> ("general", "after_close")
      TooShortToSample -> ("invalid", "too_short_to_sample")
      Unparseable d -> ("invalid", discardName d)
      EarlyMove -> ("rejected", "early_move")
      UnknownServer -> ("rejected", "unknown_server")
      RefusedAddress -> ("rejected", "refused_address")
      UnknownVersion -> ("unsupported", "unknown_version")
    discardName d = case d of
      P.Truncated -> "truncated"
      P.FixedBitZero -> "fixed_bit_zero"
      P.ConnectionIdTooLong -> "connection_id_too_long"
      P.TooShortToSample -> "too_short_to_sample"

-- | Something to say that no event is for.
warningEvent :: Time -> ByteString -> Log -> Events
warningEvent now message lg = packed [event lg now "loglevel:warning" [("message", escaped message)]]

-- | The log after a step whose events were lost, from the one before it:
-- what is logged once, and was for the first time in that step, is logged
-- with the next step that is; and the metrics, which are logged as they
-- change, all again. The log does not say that a path's name went with it.
afterGap :: Log -> Log -> Log
afterGap before lg = lg { lgMetrics = noMetrics, lgNamed = lgNamed before, lgPeerTold = lgPeerTold before
                        , lgEndTold = lgEndTold before }

------------------------------------------------------------------------
-- Parts of events

type Field = (ByteString, Builder)

-- | An event's name, and its data's fields.
type Event = (ByteString, [Field])

warning :: Builder -> Event
warning message = ("loglevel:warning", [("message", "\"" <> message <> "\"")])

-- | The frames of a packet, and a warning for those left out.
framesOf :: Word64 -> Level -> Word64 -> [Frame] -> (Builder, [Event])
framesOf ackExponent lvl n fs = (array (map (frame ackExponent) some), [ about more " frames" | more > 0 ] ++ [ about r " ranges of an ACK" | r <- ranges ])
  where
    (some, rest) = splitAt maxFrames fs
    more = length rest
    ranges = [ r | Ack { ackRanges = rs } <- some, let r = length (drop maxRanges rs), r > 0 ]
    about :: Int -> Builder -> Event
    about k what = warning (BB.byteString (typeName lvl) <> " packet " <> BB.word64Dec n <> ": " <> BB.intDec k <> what <> " left out")

frame :: Word64 -> Frame -> Builder
frame ackExponent f = case f of
  Padding n -> typed "padding" [("raw", object [("length", int n)])]
  Ping -> typed "ping" []
  Ack _ delay ranges ecn -> typed "ack" $
    [ ("ack_delay", micros (toInteger delay * 2 ^ min 20 ackExponent))
    , ("acked_ranges", array [ array (if lo == hi then [number lo] else [number lo, number hi]) | (lo, hi) <- take maxRanges ranges ]) ]
    ++ maybe [] (\(e0, e1, ce) -> [("ect0", number e0), ("ect1", number e1), ("ce", number ce)]) ecn
  ResetStream sid err final -> typed "reset_stream" ([stream sid] ++ unknownError err ++ [("final_size", number final)])
  StopSending sid err -> typed "stop_sending" (stream sid : unknownError err)
  Crypto off octets -> typed "crypto" [("offset", number off), payload octets]
  NewToken token -> typed "new_token" [("token", object [("type", text "new_token"), ("raw", object [("length", int (B.length token))])])]
  Stream sid off octets fin -> typed "stream" [stream sid, ("offset", number off), ("fin", bool fin), payload octets]
  MaxData n -> typed "max_data" [("maximum", number n)]
  MaxStreamData sid n -> typed "max_stream_data" [stream sid, ("maximum", number n)]
  MaxStreams kind n -> typed "max_streams" [streamType kind, ("maximum", number n)]
  DataBlocked n -> typed "data_blocked" [("limit", number n)]
  StreamDataBlocked sid n -> typed "stream_data_blocked" [stream sid, ("limit", number n)]
  StreamsBlocked kind n -> typed "streams_blocked" [streamType kind, ("limit", number n)]
  NewConnectionId sq prior cid _ -> typed "new_connection_id"
    [("sequence_number", number sq), ("retire_prior_to", number prior), ("connection_id_length", int (B.length cid)), ("connection_id", hex cid)]
  RetireConnectionId n -> typed "retire_connection_id" [("sequence_number", number n)]
  PathChallenge d -> typed "path_challenge" [("data", hex d)]
  PathResponse d -> typed "path_response" [("data", hex d)]
  ConnectionClose e ty reason -> typed "connection_close" (case ty of
    Just t -> ("error_space", text "transport") : transportError "error" (TransportError e) ++ reasonFields reason ++ causedBy t
    Nothing -> ("error_space", text "application") : unknownError e ++ reasonFields reason)
  HandshakeDone -> typed "handshake_done" []
  where
    typed name fields = object (("frame_type", text name) : fields)
    stream sid = ("stream_id", number sid)
    payload octets = ("raw", object [("payload_length", int (B.length octets))])
    streamType kind = ("stream_type", text (case kind of Bidirectional -> "bidirectional"; Unidirectional -> "unidirectional"))
    unknownError e = [("error", text "unknown"), ("error_code", number e)]
    causedBy t = case lookup t frameNames of
      Just name -> [("trigger_frame_type", text name)]
      Nothing -> [("trigger_frame_type", text "unknown"), ("trigger_frame_type_value", number t)]

-- | RFC 9000 Section 19's frame types. Of 0 the draft says: "A value of 0
-- means that the sender did not know the frame type, so it is also
-- logged as "unknown", not "padding"".
frameNames :: [(Word64, ByteString)]
frameNames =
  [ (0x01, "ping"), (0x02, "ack"), (0x03, "ack"), (0x04, "reset_stream"), (0x05, "stop_sending"), (0x06, "crypto"), (0x07, "new_token") ]
  ++ [ (t, "stream") | t <- [0x08 .. 0x0f] ] ++
  [ (0x10, "max_data"), (0x11, "max_stream_data"), (0x12, "max_streams"), (0x13, "max_streams"), (0x14, "data_blocked")
  , (0x15, "stream_data_blocked"), (0x16, "streams_blocked"), (0x17, "streams_blocked"), (0x18, "new_connection_id")
  , (0x19, "retire_connection_id"), (0x1a, "path_challenge"), (0x1b, "path_response"), (0x1c, "connection_close")
  , (0x1d, "connection_close"), (0x1e, "handshake_done") ]

-- | An error's name and its code.
transportError :: ByteString -> TransportError -> [Field]
transportError field (TransportError code) = [(field, name), ("error_code", number code)]
  where
    name | code >= 0x100 && code <= 0x1ff = "\"crypto_error_0x" <> BB.word64Hex code <> "\""
         | otherwise = text (fromMaybe "unknown" (lookup code errorNames))

-- | RFC 9000 Section 20.1's codes.
errorNames :: [(Word64, ByteString)]
errorNames = zip [0 ..]
  [ "no_error", "internal_error", "connection_refused", "flow_control_error", "stream_limit_error", "stream_state_error"
  , "final_size_error", "frame_encoding_error", "transport_parameter_error", "connection_id_limit_error", "protocol_violation"
  , "invalid_token", "application_error", "crypto_buffer_exceeded", "key_update_error", "aead_limit_reached", "no_viable_path" ]

-- | A reason phrase, which should be UTF-8 (RFC 9000 Section 19.19) and
-- may be anything.
reasonFields :: ByteString -> [Field]
reasonFields r
  | B.null r = []
  | B.isValidUtf8 r = [("reason", escaped r)]
  | otherwise = [("reason_bytes", hex r)]

closeFields :: CloseReason -> [Field]
closeFields why = case why of
  ClosedByUs code r -> by "local" code r
  ClosedByPeer code r -> by "remote" code r
  IdleTimeout -> [side "local", trigger "idle_timeout"]
  HandshakeTimeout -> [side "local", ("reason", text "the handshake took too long"), trigger "aborted"]
  ResetByPeer -> [side "remote", trigger "stateless_reset"]
  where
    side s = ("initiator", text s)
    trigger t = ("trigger", text t)
    by s code r = side s : (case code of
      TransportCode e _ -> transportError "connection_error" e
      ApplicationCode e -> [("application_error", text "unknown"), ("error_code", number e)])
      ++ [ ("reason", escaped r) | not (B.null r), B.isValidUtf8 r ]
      ++ [ trigger (case code of TransportCode {} -> "error"; ApplicationCode _ -> "application") ]

-- | Transport parameters, but for the two that hold reset tokens:
-- stateless_reset_token, and preferred_address, which the draft requires
-- to have one.
parameters :: TransportParameters -> [Field]
parameters p =
  [ (name, hex v) | (name, Just v) <- [ ("original_destination_connection_id", tpOriginalDestinationConnectionId p)
                                      , ("initial_source_connection_id", tpInitialSourceConnectionId p)
                                      , ("retry_source_connection_id", tpRetrySourceConnectionId p) ] ]
  ++ [("disable_active_migration", bool (tpDisableActiveMigration p))]
  ++ [ (name, number (get p)) | (name, get) <-
       [ ("max_idle_timeout", tpMaxIdleTimeout), ("max_udp_payload_size", tpMaxUdpPayloadSize), ("ack_delay_exponent", tpAckDelayExponent)
       , ("max_ack_delay", tpMaxAckDelay), ("active_connection_id_limit", tpActiveConnectionIdLimit), ("initial_max_data", tpInitialMaxData)
       , ("initial_max_stream_data_bidi_local", tpInitialMaxStreamDataBidiLocal), ("initial_max_stream_data_bidi_remote", tpInitialMaxStreamDataBidiRemote)
       , ("initial_max_stream_data_uni", tpInitialMaxStreamDataUni), ("initial_max_streams_bidi", tpInitialMaxStreamsBidi)
       , ("initial_max_streams_uni", tpInitialMaxStreamsUni) ] ]

-- | What recovery_metrics_updated tells. The RTTs before any sample are
-- none but the smoothed one's first value and its variance.
data Metrics = Metrics
  { mtMin, mtSmoothed, mtLatest, mtVariance :: !(Maybe Duration)
  , mtPtoCount, mtWindow, mtInFlight, mtThreshold, mtPackets :: !(Maybe Int) }

noMetrics :: Metrics
noMetrics = Metrics Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

metricsOf :: Conn -> Metrics
metricsOf c = Metrics
  { mtMin = sampled R.minRtt, mtSmoothed = given (R.smoothedRtt r), mtLatest = sampled R.latestRtt, mtVariance = given (R.rttVar r)
  , mtPtoCount = given (R.ptoCount r), mtWindow = given (CC.ccWindow (R.congestion r)), mtInFlight = given (R.inFlight (R.contextInUse r) spaces)
  , mtThreshold = CC.ccSsthresh (R.congestion r)
  , mtPackets = given (sum [ S.packetsInFlight (S.spaceIn k spaces) | k <- [InitialSpace, HandshakeSpace, ApplicationSpace] ]) }
  where
    r = connRecovery c
    spaces = connSpaces c
    given !x = Just x
    sampled f = if isJust (R.firstRttSample r) then given (f r) else Nothing

-- | The metrics that changed.
changed :: Metrics -> Metrics -> [Field]
changed a b =
  [ (name, duration d) | (name, get) <- [("min_rtt", mtMin), ("smoothed_rtt", mtSmoothed), ("latest_rtt", mtLatest), ("rtt_variance", mtVariance)]
                       , get a /= get b, Just d <- [get b] ]
  ++ [ (name, int n) | (name, get) <- [ ("pto_count", mtPtoCount), ("congestion_window", mtWindow), ("bytes_in_flight", mtInFlight)
                                      , ("ssthresh", mtThreshold), ("packets_in_flight", mtPackets) ]
                     , get a /= get b, Just n <- [get b] ]

endpointInfo :: Address -> ConnectionId -> Builder
endpointInfo a cid = object [addressField a, ("connection_ids", array [idHex cid])]

addressInfo :: Address -> Builder
addressInfo a = object [addressField a]

-- | An address as text. An IPv4 address mapped into IPv6 (RFC 4291
-- Section 2.5.5.2) is the IPv4 address; IPv6 is its eight groups, none
-- left out.
addressField :: Address -> Field
addressField (Address ip port) = case ip of
  IPv4 w -> v4 (fromIntegral w)
  IPv6 0 lo | lo `shiftR` 32 == 0xffff -> v4 (lo .&. 0xffffffff)
  IPv6 hi lo -> ("address_v6", at (separated ":" [ BB.word64Hex ((w `shiftR` s) .&. 0xffff) | w <- [hi, lo], s <- [48, 32, 16, 0] ]))
  where
    v4 :: Word64 -> Field
    v4 w = ("address_v4", at (separated "." [ BB.word64Dec ((w `shiftR` s) .&. 0xff) | s <- [24, 16, 8, 0] ]))
    at b = object [("ip", "\"" <> b <> "\""), ("port", BB.word16Dec port)]
    separated s = mconcat . intersperse s

tupleId :: Int -> Builder
tupleId n = if n == 0 then "\"\"" else "\"" <> BB.intDec n <> "\""

typeName :: Level -> ByteString
typeName lvl = case lvl of
  InitialSpace -> "initial"
  HandshakeSpace -> "handshake"
  ApplicationSpace -> "1RTT"

packetType :: Level -> PacketType
packetType lvl = case lvl of
  InitialSpace -> Initial
  HandshakeSpace -> Handshake
  ApplicationSpace -> OneRtt

v1 :: Builder
v1 = object [("value", text "00000001"), ("name", text "v1")]

idHex :: ConnectionId -> Builder
idHex (ConnectionId i) = hex i

-- | The packets that are not among those numbered; both in order.
missing :: [Word64] -> [SentPacket] -> [SentPacket]
missing (n : ns) (p : ps) = case compare n (sentNumber p) of
  LT -> missing ns (p : ps)
  EQ -> missing ns ps
  GT -> p : missing (n : ns) ps
missing _ ps = ps

-- | The packets whose numbers are in none of the ranges; the packets in
-- order, and the ranges by their lower ends. One pass over both: a peer
-- chooses how many ranges there are.
outside :: [(Word64, Word64)] -> [SentPacket] -> [SentPacket]
outside ((lo, hi) : rs) (p : ps)
  | hi < sentNumber p = outside rs (p : ps)
  | lo <= sentNumber p = outside ((lo, hi) : rs) ps
  | otherwise = p : outside ((lo, hi) : rs) ps
outside _ ps = ps

octet :: ByteString -> Int -> Word8
octet bs i = fromMaybe 0 (bs B.!? i)

forced :: [a] -> [a]
forced xs = foldr seq xs xs

------------------------------------------------------------------------
-- JSON (RFC 8259), and its records

-- | An event's record, but for what frames it ('packed'). Its time is in
-- milliseconds from the log's start.
event :: Log -> Time -> ByteString -> [Field] -> Builder
event lg now name fields = object [("time", duration (now `since` lgStart lg)), ("name", text named), ("data", object fields)]
  where named = if BC.elem ':' name then name else "quic:" <> name

-- | Each text in its record (RFC 7464 Section 2.2), in octets that are a
-- copy of their own: what is queued holds on to nothing else.
packed :: [Builder] -> Events
packed [] = noEvents
packed es = Events (length es) octets
  where
    octets = case BL.toChunks (BB.toLazyByteStringWith (BB.untrimmedStrategy 1024 4096) BL.empty (foldMap record es)) of
      [one] -> B.copy one
      chunks -> B.concat chunks
    record e = BB.word8 0x1e <> e <> BB.word8 0x0a

object :: [Field] -> Builder
object fields = "{" <> mconcat (intersperse "," [ text name <> ":" <> value | (name, value) <- fields ]) <> "}"

array :: [Builder] -> Builder
array values = "[" <> mconcat (intersperse "," values) <> "]"

-- | A string of ours, in which nothing needs an escape.
text :: ByteString -> Builder
text t = "\"" <> BB.byteString t <> "\""

-- | A string of the peer's: UTF-8, with every control character, DEL,
-- the quote and the backslash escaped.
escaped :: ByteString -> Builder
escaped t = "\"" <> go t <> "\""
  where
    go bs = case B.break special bs of
      (plain, rest) -> BB.byteString plain <> maybe mempty (\(w, more) -> "\\u00" <> BB.word8HexFixed w <> go more) (B.uncons rest)
    special w = w < 0x20 || w == 0x7f || w == 0x22 || w == 0x5c

hex :: ByteString -> Builder
hex t = "\"" <> BB.byteStringHex t <> "\""

bool :: Bool -> Builder
bool b = if b then "true" else "false"

int :: Int -> Builder
int = BB.intDec

-- | An integer, as a string if a reader that keeps numbers as doubles
-- would not read it exactly (the main schema's Section 11.3).
number :: Word64 -> Builder
number n | n < 1 `shiftL` 53 = BB.word64Dec n
         | otherwise = "\"" <> BB.word64Dec n <> "\""

-- | Milliseconds, to the microsecond.
duration :: Duration -> Builder
duration (Duration ns) = micros (toInteger (ns `div` 1000))

micros :: Integer -> Builder
micros us = BB.integerDec ms <> "." <> mconcat [ BB.integerDec (rest `div` d `mod` 10) | d <- [100, 10, 1] ]
  where (ms, rest) = us `divMod` 1000
