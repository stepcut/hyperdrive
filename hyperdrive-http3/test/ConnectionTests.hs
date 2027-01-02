{-# LANGUAGE OverloadedStrings, PatternSynonyms #-}
-- | The HTTP/3 core (docs/quic-design.md, step 7): part 7c-i, the
-- unidirectional streams, on the real QUIC core.
module ConnectionTests (connectionTests) where

import Below
import Control.Exception (evaluate)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Maybe (isNothing)
import Data.Word (Word64)
import Hyperdrive.HTTP3.Connection hiding (Consumed, Writable)
import Hyperdrive.HTTP3.Error
import Hyperdrive.HTTP3.Frame
import Hyperdrive.Priority (mkPriority)
import Hyperdrive.QUIC.Application
import Hyperdrive.QUIC.Time (Time(..))
import Hyperdrive.QUIC.Varint
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)
import Thunks (octetsKept, thunkPaths)

connectionTests :: TestTree
connectionTests = testGroup "The connection: streams without requests (step 7, 7c-i)"
  [ testProperty "our control stream: its type, our SETTINGS, its priority after them" $ once ourStream
  , testProperty "it opens once, when the client allows it" $ once opensOnce
  , testProperty "the reserved setting is one, and not always the same" reservedSetting
  , testProperty "each rule of the client's streams, at every cut" $ once rules
  , testProperty "any frames of a control stream, cut anywhere, against the rules told again" controlStream
  , testProperty "a stream of a type we do not know is stopped once, unless it has ended" $ once stopped
  , testProperty "the client's SETTINGS are used" $ once settingsUsed
  , testProperty "the credit for all we read or pass over comes back" $ once creditBack
  , testProperty "nothing that is kept holds a datagram or a thunk" $ once keptSmall
  , testProperty "events in one step are as in one each" $ once together
  , testProperty "nothing is said after a close" $ once silence
  ]

frame :: FrameType -> ByteString -> ByteString
frame ty payload = frameHeader ty (B.length payload) <> payload

-- | Of no meaning, as RFC 9114, Section 7.2.8, reserves them.
grease :: FrameType
grease = FrameType (0x1f * 7 + 0x21)

number :: Word64 -> ByteString
number = encodeVarint

-- | The client's, by their order: 2, 6, 10 ...
uni :: Word64 -> Word64
uni n = 4 * n + 2

fine :: World -> Property
fine w = counterexample "misuse" (misuses w === [])

------------------------------------------------------------------------------
-- Ours
------------------------------------------------------------------------------

-- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
-- # Each side MUST initiate a single control stream at the beginning of the
-- # connection and send its SETTINGS frame as the first frame on this
-- # stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-3.2
-- # After the QUIC connection is established, a SETTINGS frame MUST be sent
-- # by each endpoint as the initial frame of their respective HTTP control
-- # stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.2
-- # The server MUST include all settings that differ from their default
-- # values.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4
-- # A SETTINGS frame MUST be sent as the first frame of each control stream
-- # (see Section 6.2.1) by each peer, and it MUST NOT be sent subsequently.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.1
-- # Endpoints SHOULD include at least one such setting in their SETTINGS
-- # frame.
ourStream :: Property
ourStream = case B.uncons sent of
  Just (0x00, rest) | Header SETTINGS n r <- readFrame newReader rest, Kept payload left <- readFrame (keep n) r -> conjoin
    [ left === B.empty
    , case readSettings payload of
        Right [limit, (other, _)] -> limit === (0x06, 32768) .&&. counterexample (show other) (isReserved other)
        s -> counterexample (show s) False
    , counterexample "the order" $ case actions w of
        Send a _ False : Prioritise b p : _ -> (a, b, Just p) === (StreamId 3, StreamId 3, mkPriority 0 False)
        as -> counterexample (show as) False
    , fine w, outcome w === Going ]
  _ -> counterexample (show sent) False
  where
    w = start 3
    sent = octetsSent 3 w

isReserved :: Word64 -> Bool
isReserved k = k >= 0x21 && (k - 0x21) `mod` 0x1f == 0

-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.2
-- # Endpoints MUST NOT require any data to be received from the peer prior
-- # to sending the SETTINGS frame; settings MUST be sent as soon as the
-- # transport is ready to send data.
opensOnce :: Property
opensOnce = conjoin
  [ counterexample "none allowed" (opens w0 === 0)
  , counterexample "then one" (opens w1 === 1)
  , counterexample "then more" (opens (allow 9 (allow 3 w1)) === 1)
  , counterexample "for requests, which a server opens none of" $
      length (snd (step (Time 0) [FromQuic (PeerAllows Bidirectional 5)] (newConn defaultConfig 1))) === 0
  , fine w1 ]
  where
    w0 = start 0
    w1 = allow 1 w0
    opens w = length [ () | Send (StreamId 3) _ _ <- actions w ]

reservedSetting :: Word64 -> Word64 -> Property
reservedSetting a b = a /= b ==> conjoin [ counterexample (show s) (all (isReserved . fst) [s]) | s <- [of' a, of' b] ]
                                 .&&. of' a =/= of' b
  where
    of' seed = case snd (step (Time 0) [FromQuic (PeerAllows Unidirectional 3)] (newConn defaultConfig seed)) of
      ToQuic (Send _ bss _) : _ | Header _ n r <- readFrame newReader (B.drop 1 (B.concat bss)), Kept p _ <- readFrame (keep n) r
                                , Right [_, s] <- readSettings p -> s
      _ -> (0, 0)

------------------------------------------------------------------------------
-- The client's
------------------------------------------------------------------------------

-- | What the client sends, in order, and how the connection is after it.
-- It is sent as it is, and with each of its strings of octets in two, at
-- each place, and an octet at a time.
rules :: Property
rules = conjoin
  [ counterexample (why ++ ": " ++ show sent) $
      -- a request is open, as without one the client's GOAWAY is the end
      let w = foldl' (flip (uncurry send)) (send 0 (Octets "\x01") (start 3)) sent
      in outcome w === expected .&&. fine w
  | (why, steps, expected) <- rows, sent <- cuts steps ]
  where
    rows =
      -- types
      [ ("a control stream", [ctl ""], Going)
      , ("its type in two octets", [(uni 0, Octets ("\x40\x00" <> frame SETTINGS "" <> frame DATA ""))], ClosedWith FrameUnexpected)
      , ("its type in eight", [(uni 0, Octets (encodeVarintLength 8 0 <> frame SETTINGS "" <> frame DATA ""))], ClosedWith FrameUnexpected)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
      -- # Only one control stream per peer is permitted; receipt of a second
      -- # stream claiming to be a control stream MUST be treated as a
      -- # connection error of type H3_STREAM_CREATION_ERROR.
      , ("a second one", [ctl "", (uni 1, Octets "\x00")], ClosedWith StreamCreationError)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.2
      -- # Only servers can push; if a server receives a client-initiated
      -- # push stream, this MUST be treated as a connection error of type
      -- # H3_STREAM_CREATION_ERROR.
      , ("a push stream", [(uni 0, Octets "\x01\x05")], ClosedWith StreamCreationError)
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.2
      -- # An endpoint MUST allow its peer to create an encoder stream and a
      -- # decoder stream even if the connection's settings prevent their
      -- # use.
      , ("QPACK's two", [(uni 0, Octets "\x02"), (uni 1, Octets "\x03")], Going)
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.2
      -- # Receipt of a second instance of either stream type MUST be treated
      -- # as a connection error of type H3_STREAM_CREATION_ERROR.
      , ("a second encoder stream", [(uni 0, Octets "\x02"), (uni 1, Octets "\x02")], ClosedWith StreamCreationError)
      , ("a second decoder stream", [(uni 0, Octets "\x03"), (uni 1, Octets "\x03")], ClosedWith StreamCreationError)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
      -- # The recipient MUST NOT consider unknown stream types to be a
      -- # connection error of any kind.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.3
      -- # Endpoints MUST NOT consider these streams to have any meaning upon
      -- # receipt.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-9
      -- # Implementations MUST discard data or abort reading on
      -- # unidirectional streams that have unknown or unsupported types.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
      -- # As certain stream types can affect connection state, a recipient
      -- # SHOULD NOT discard data from incoming unidirectional streams prior
      -- # to reading the stream type.
      , ("unknown types, more than once", [(uni 0, Octets "\x21 and more"), (uni 1, Octets "\x21"), (uni 2, Octets (number 0x123456789 <> "x"))], Going)
      , ("unknown, and ended", [(uni 0, Last "\x21 and more")], Going)
      , ("unknown, and reset after we stopped it", [(uni 0, Octets "\x21 and more"), (uni 0, Cut)], Going)
      -- ends
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
      -- # A receiver MUST tolerate unidirectional streams being closed or
      -- # reset prior to the reception of the unidirectional stream header.
      , ("ended before its type", [(uni 0, End)], Going)
      , ("ended within its type", [(uni 0, Octets "\x40"), (uni 0, End)], Going)
      , ("reset before its type", [(uni 0, Cut)], Going)
      , ("reset within its type", [(uni 0, Octets "\xc0\x00\x00"), (uni 0, Cut)], Going)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
      -- # If either control stream is closed at any point, this MUST be
      -- # treated as a connection error of type H3_CLOSED_CRITICAL_STREAM.
      , ("the control stream ended", [ctl "", (uni 0, End)], ClosedWith ClosedCriticalStream)
      , ("ended with its type", [(uni 0, Last "\x00")], ClosedWith ClosedCriticalStream)
      , ("the control stream reset", [ctl "", (uni 0, Cut)], ClosedWith ClosedCriticalStream)
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.2
      -- # Closure of either unidirectional stream type MUST be treated as a
      -- # connection error of type H3_CLOSED_CRITICAL_STREAM.
      , ("the encoder stream ended", [(uni 0, Octets "\x02"), (uni 0, End)], ClosedWith ClosedCriticalStream)
      , ("the encoder stream reset", [(uni 0, Octets "\x02"), (uni 0, Cut)], ClosedWith ClosedCriticalStream)
      , ("the decoder stream ended", [(uni 0, Octets "\x03"), (uni 0, End)], ClosedWith ClosedCriticalStream)
      , ("the decoder stream reset", [(uni 0, Octets "\x03"), (uni 0, Cut)], ClosedWith ClosedCriticalStream)
      , ("ours stopped", [(3, Halt)], ClosedWith ClosedCriticalStream)
      -- SETTINGS
      , ("another frame first", [(uni 0, Octets ("\x00" <> frame GOAWAY (number 0)))], ClosedWith MissingSettings)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
      -- # If the first frame of the control stream is any other frame type,
      -- # this MUST be treated as a connection error of type
      -- # H3_MISSING_SETTINGS.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-9
      -- # However, where a known frame type is required to be in a specific
      -- # location, such as the SETTINGS frame as the first frame of the
      -- # control stream (see Section 6.2.1), an unknown frame type does not
      -- # satisfy that requirement and SHOULD be treated as an error.
      , ("one of no meaning first", [(uni 0, Octets ("\x00" <> frame grease ""))], ClosedWith MissingSettings)
      , ("one of HTTP/2's first", [(uni 0, Octets ("\x00" <> frame (FrameType 0x06) ""))], ClosedWith MissingSettings)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4
      -- # If an endpoint receives a second SETTINGS frame on the control
      -- # stream, the endpoint MUST respond with a connection error of type
      -- # H3_FRAME_UNEXPECTED.
      , ("SETTINGS twice", [ctl (frame SETTINGS "")], ClosedWith FrameUnexpected)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4
      -- # The same setting identifier MUST NOT occur more than once in the
      -- # SETTINGS frame.
      , ("an identifier twice", [settings (number 0x21 <> number 1 <> number 0x21 <> number 1)], ClosedWith SettingsError)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.1
      -- # These reserved settings MUST NOT be sent, and their receipt MUST
      -- # be treated as a connection error of type H3_SETTINGS_ERROR.
      , ("an identifier of HTTP/2's", [settings (number 0x04 <> number 1)], ClosedWith SettingsError)
      , ("SETTINGS cut short", [settings (number 0x06)], ClosedWith FrameError)
      , ("SETTINGS of 1 KiB", [(uni 0, Octets ("\x00" <> frameHeader SETTINGS 1024))], Going)
      , ("SETTINGS over it", [(uni 0, Octets ("\x00" <> frameHeader SETTINGS 1025))], ClosedWith ExcessiveLoad)
      -- frames
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.1
      -- # If a DATA frame is received on a control stream, the recipient
      -- # MUST respond with a connection error of type H3_FRAME_UNEXPECTED.
      , ("DATA", [ctl (frame DATA "")], ClosedWith FrameUnexpected)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.2
      -- # If a HEADERS frame is received on a control stream, the recipient
      -- # MUST respond with a connection error of type H3_FRAME_UNEXPECTED.
      , ("HEADERS", [ctl (frame HEADERS "")], ClosedWith FrameUnexpected)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.5
      -- # A server MUST treat the receipt of a PUSH_PROMISE frame as a
      -- # connection error of type H3_FRAME_UNEXPECTED.
      , ("PUSH_PROMISE", [ctl (frame PUSH_PROMISE "")], ClosedWith FrameUnexpected)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.8
      -- # These frame types MUST NOT be sent, and their receipt MUST be
      -- # treated as a connection error of type H3_FRAME_UNEXPECTED.
      , ("HTTP/2's PRIORITY", [ctl (frame (FrameType 0x02) "")], ClosedWith FrameUnexpected)
      , ("HTTP/2's PING", [ctl (frame (FrameType 0x06) "")], ClosedWith FrameUnexpected)
      , ("HTTP/2's WINDOW_UPDATE", [ctl (frame (FrameType 0x08) "")], ClosedWith FrameUnexpected)
      , ("HTTP/2's CONTINUATION", [ctl (frame (FrameType 0x09) "")], ClosedWith FrameUnexpected)
      , ("one of no meaning, and the next is read", [ctl (frame grease "anything" <> frame DATA "")], ClosedWith FrameUnexpected)
      , ("one of no meaning of any length", [ctl (number 0x21 <> number maxVarint <> "anything")], Going)
      -- identifiers
      , ("GOAWAY the same and smaller", [ctl (frame GOAWAY (number 9) <> frame GOAWAY (number 9) <> frame GOAWAY (number 0))], Going)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
      -- # Receiving a GOAWAY containing a larger identifier than previously
      -- # received MUST be treated as a connection error of type
      -- # H3_ID_ERROR.
      , ("GOAWAY larger", [ctl (frame GOAWAY (number 9) <> frame GOAWAY (number 10))], ClosedWith IdError)
      , ("GOAWAY larger than the last, not the first", [ctl (frame GOAWAY (number 9) <> frame GOAWAY (number 5) <> frame GOAWAY (number 6))], ClosedWith IdError)
      , ("MAX_PUSH_ID the same and larger", [ctl (frame MAX_PUSH_ID (number 0) <> frame MAX_PUSH_ID (number 0) <> frame MAX_PUSH_ID (number 7))], Going)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.7
      -- # A MAX_PUSH_ID frame cannot reduce the maximum push ID; receipt of
      -- # a MAX_PUSH_ID frame that contains a smaller value than previously
      -- # received MUST be treated as a connection error of type
      -- # H3_ID_ERROR.
      , ("MAX_PUSH_ID smaller", [ctl (frame MAX_PUSH_ID (number 7) <> frame MAX_PUSH_ID (number 6))], ClosedWith IdError)
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.3
      -- # If a server receives a CANCEL_PUSH frame for a push ID that has
      -- # not yet been mentioned by a PUSH_PROMISE frame, this MUST be
      -- # treated as a connection error of type H3_ID_ERROR.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.3
      -- # If a CANCEL_PUSH frame is received that references a push ID
      -- # greater than currently allowed on the connection, this MUST be
      -- # treated as a connection error of type H3_ID_ERROR.
      , ("CANCEL_PUSH", [ctl (frame MAX_PUSH_ID (number 7) <> frame CANCEL_PUSH (number 0))], ClosedWith IdError)
      , ("PRIORITY_UPDATE of a request", [ctl (frame PRIORITY_UPDATE_REQUEST (number 4 <> "u=1"))], Going)
      -- = https://www.rfc-editor.org/rfc/rfc9218#section-7.2
      -- # If a server receives a PRIORITY_UPDATE (type=0xF0700) for a stream
      -- # ID that is not a request stream, this MUST be treated as a
      -- # connection error of type H3_ID_ERROR.
      , ("of a stream that is none", [ctl (frame PRIORITY_UPDATE_REQUEST (number 2 <> "u=1"))], ClosedWith IdError)
      -- = https://www.rfc-editor.org/rfc/rfc9218#section-7.2
      -- # If a server receives a PRIORITY_UPDATE (type=0xF0701) with a push
      -- # ID that is greater than the maximum push ID or that has not yet
      -- # been promised, this MUST be treated as a connection error of type
      -- # H3_ID_ERROR.
      , ("of a push", [ctl (frame PRIORITY_UPDATE_PUSH (number 0 <> "u=1"))], ClosedWith IdError)
      -- lengths
      , ("PRIORITY_UPDATE of 1 KiB", [ctl (frameHeader PRIORITY_UPDATE_REQUEST 1024)], Going)
      , ("PRIORITY_UPDATE over it", [ctl (frameHeader PRIORITY_UPDATE_REQUEST 1025)], ClosedWith ExcessiveLoad)
      , ("PRIORITY_UPDATE of nothing", [ctl (frame PRIORITY_UPDATE_REQUEST "")], ClosedWith FrameError) ]
      ++ concat
      [ [ (show ty ++ " of 8 octets", [ctl (frameHeader ty 8)], Going)
        , (show ty ++ " of 9", [ctl (frameHeader ty 9)], ClosedWith FrameError)
        , (show ty ++ " of nothing", [ctl (frame ty "")], ClosedWith FrameError)
        -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.1
        -- # A frame payload that contains additional bytes after the
        -- # identified fields or a frame payload that terminates before the
        -- # end of the identified fields MUST be treated as a connection
        -- # error of type H3_FRAME_ERROR.
        --
        -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.1
        -- # Each frame's payload MUST contain exactly the fields identified
        -- # in its description.
        --
        -- = https://www.rfc-editor.org/rfc/rfc9114#section-10.8
        -- # An implementation MUST ensure that the length of a frame exactly
        -- # matches the length of the fields it contains.
        --
        -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.1
        -- # In particular, redundant length encodings MUST be verified to be
        -- # self-consistent; see Section 10.8.
        , (show ty ++ " with more after the identifier", [ctl (frame ty (number 0 <> "x"))], ClosedWith FrameError) ]
      | ty <- [GOAWAY, MAX_PUSH_ID, CANCEL_PUSH] ] ++
      -- QPACK's streams
      [ ("a table of no size", [(uni 0, Octets "\x02\x20\x20")], Going)
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.3.1
      -- # The decoder MUST treat a new dynamic table capacity value that
      -- # exceeds this limit as a connection error of type
      -- # QPACK_ENCODER_STREAM_ERROR.
      , ("a table of 1", [(uni 0, Octets "\x02\x21")], ClosedWith EncoderStreamError)
      , ("a table of 31 and more", [(uni 0, Octets "\x02\x3f")], ClosedWith EncoderStreamError)
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-3.1
      -- # If this index is received on the encoder stream, this MUST be
      -- # treated as a connection error of type QPACK_ENCODER_STREAM_ERROR.
      --
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-3.2.2
      -- # It is an error if the encoder attempts to add an entry that is
      -- # larger than the dynamic table capacity; the decoder MUST treat
      -- # this as a connection error of type QPACK_ENCODER_STREAM_ERROR.
      , ("an insert with a name of the static table", [(uni 0, Octets "\x02\xc1")], ClosedWith EncoderStreamError)
      , ("an insert with a literal name", [(uni 0, Octets "\x02\x41")], ClosedWith EncoderStreamError)
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-2.2.3
      -- # If the decoder encounters a reference in an encoder instruction to
      -- # a dynamic table entry that has already been evicted, it MUST treat
      -- # this as a connection error of type QPACK_ENCODER_STREAM_ERROR.
      , ("a duplicate", [(uni 0, Octets "\x02\x20\x00")], ClosedWith EncoderStreamError)
      , ("cancellations, short and long", [(uni 0, Octets "\x03\x40\x7e\x7f\x00\x7f\x80\x01\x44")], Going)
      , ("a cancellation of 31, and an increment", [(uni 0, Octets "\x03\x5f\x00")], ClosedWith DecoderStreamError)
      , ("a cancellation of 2^62 - 1, and an increment", [(uni 0, Octets ("\x03\x7f\xc0" <> B.replicate 7 0xff <> "\x3f\x00"))], ClosedWith DecoderStreamError)
      , ("a cancellation of 2^62 - 1", [(uni 0, Octets ("\x03\x7f\xc0" <> B.replicate 7 0xff <> "\x3f\x40"))], Going)
      , ("a cancellation of 2^62", [(uni 0, Octets ("\x03\x7f\xc1" <> B.replicate 7 0xff <> "\x3f"))], ClosedWith DecoderStreamError)
      , ("a cancellation with no end", [(uni 0, Octets ("\x03\x7f" <> B.replicate 10 0x80))], ClosedWith DecoderStreamError)
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.4.1
      -- # If an encoder receives a Section Acknowledgment instruction
      -- # referring to a stream on which every encoded field section with a
      -- # non-zero Required Insert Count has already been acknowledged, this
      -- # MUST be treated as a connection error of type
      -- # QPACK_DECODER_STREAM_ERROR.
      , ("an acknowledgement", [(uni 0, Octets "\x03\x80")], ClosedWith DecoderStreamError)
      , ("an increment", [(uni 0, Octets "\x03\x01")], ClosedWith DecoderStreamError)
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.4.3
      -- # An encoder that receives an Increment field equal to zero, or one
      -- # that increases the Known Received Count beyond what the encoder
      -- # has sent, MUST treat this as a connection error of type
      -- # QPACK_DECODER_STREAM_ERROR.
      , ("an increment of 0", [(uni 0, Octets "\x03\x00")], ClosedWith DecoderStreamError) ]
    ctl more = (uni 0, Octets ("\x00" <> frame SETTINGS "" <> more))
    settings payload = (uni 0, Octets ("\x00" <> frame SETTINGS payload))

-- | The same, its octets sent otherwise.
cuts :: [(Word64, Sent)] -> [[(Word64, Sent)]]
cuts steps = steps : [ (sid, x) | (sid, what) <- steps, x <- octetwise what ] : twos [] steps
  where
    -- each string at each place, those before and after it whole
    twos _ [] = []
    twos before (s@(sid, what) : rest) =
      [ before ++ [ (sid, x) | x <- splitAt' i what ] ++ rest | i <- [1 .. size what - 1] ] ++ twos (before ++ [s]) rest
    size what = case what of { Octets b -> B.length b; Last b -> B.length b; _ -> 0 }
    splitAt' i what = case what of
      Octets b -> [Octets (B.take i b), Octets (B.drop i b)]
      Last b -> [Octets (B.take i b), Last (B.drop i b)]
      _ -> [what]
    octetwise what = case what of
      Octets b -> [ Octets (B.singleton o) | o <- B.unpack b ]
      Last b -> [ Octets (B.singleton o) | o <- B.unpack b ] ++ [End]
      _ -> [what]

data ControlFrame = Unknown Int | GoAway Word64 | MaxPush Word64 | Update Word64 | Wrong FrameType
  deriving (Eq, Show)

-- | Frames of a control stream after its SETTINGS, in any order.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.8
-- # Endpoints MUST NOT consider these frames to have any meaning upon
-- # receipt.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-9
-- # Implementations MUST ignore unknown or unsupported values in all
-- # extensible protocol elements.
controlStream :: Property
controlStream = forAll (oneof [listOf gen, zipWith inOrder [0 ..] <$> listOf gen]) $ \fs -> forAll (chop (B.cons 0 (frame SETTINGS "") <> B.concat (map octets fs))) $ \pieces ->
  let w = foldl' (\w' p -> send (uni 0) (Octets p) w') (send 0 (Octets "\x01") (start 3)) pieces
  in classify (isNothing (judge Nothing Nothing fs)) "no error" $ outcome w === maybe Going ClosedWith (judge Nothing Nothing fs) .&&. fine w
  where
    gen = frequency [ (4, Unknown <$> choose (0, 300)), (4, GoAway <$> choose (0, 30)), (4, MaxPush <$> choose (0, 30))
                    , (4, Update . (* 4) <$> choose (0, 30)), (1, Update <$> choose (0, 30)), (1, Wrong <$> elements [DATA, HEADERS, SETTINGS]) ]
    -- without an error
    inOrder i f = case f of
      GoAway _ -> GoAway (maxVarint - i)
      MaxPush _ -> MaxPush i
      Update n -> Update (n * 4 `mod` 400)
      Wrong _ -> Unknown 3
      Unknown n -> Unknown n
    octets f = case f of
      Unknown n -> frame grease (B.replicate n 7)
      GoAway n -> frame GOAWAY (number n)
      MaxPush n -> frame MAX_PUSH_ID (number n)
      Update n -> frame PRIORITY_UPDATE_REQUEST (number n <> "u=2, i")
      Wrong ty -> frame ty ""
    judge _ _ [] = Nothing
    judge away push (f : fs) = case f of
      Unknown _ -> judge away push fs
      GoAway n | maybe True (n <=) away -> judge (Just n) push fs
      MaxPush n | maybe True (n >=) push -> judge away (Just n) fs
      Update n | n `mod` 4 == 0, n < 400 -> judge away push fs
      Wrong _ -> Just FrameUnexpected
      _ -> Just IdError

chop :: ByteString -> Gen [ByteString]
chop b | B.null b = pure []
       | otherwise = do
           n <- frequency [(3, choose (1, 4)), (1, choose (1, 900))]
           (B.take n b :) <$> chop (B.drop n b)

-- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
-- # Recipients of unknown stream types MUST either abort reading of the
-- # stream or discard incoming data without further processing.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
-- # If reading is aborted, the recipient SHOULD use the
-- # H3_STREAM_CREATION_ERROR error code or a reserved error code (Section
-- # 8.1).
stopped :: Property
stopped = conjoin
  [ counterexample (show sent) $
      let w = foldl' (flip (uncurry send)) (start 3) sent
      in [ (s, e) | Stop s e <- actions w ] === expected .&&. fine w
  | (steps, expected) <- rows, sent <- cuts steps ]
  where
    rows = [ ([(uni 0, Octets "\x21 and more"), (uni 0, Octets "still more")], [(StreamId (uni 0), 0x103)])
           , ([(uni 0, Octets (number 0x123456789 <> "x")), (uni 1, Octets "\x40\x41")], [(StreamId (uni 0), 0x103), (StreamId (uni 1), 0x103)])
           , ([(uni 0, Octets "\x40"), (uni 0, End)], []), ([(uni 0, Octets "\x02"), (uni 1, Octets "\x03")], []) ]

-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4
-- # An implementation MUST ignore any parameter with an identifier it does
-- # not understand.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.1
-- # Endpoints MUST NOT consider such settings to have any meaning upon
-- # receipt.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.2
-- # Each endpoint SHOULD use these initial values to send messages before
-- # the peer's SETTINGS frame has arrived, as packets carrying the settings
-- # can be lost or delayed.
settingsUsed :: Property
settingsUsed = conjoin
  [ peerSettings (wHttp (start 3)) === PeerSettings Nothing
  , told [] === PeerSettings Nothing
  , told [(0x06, 4096), (0x01, 100), (0x21, 5)] === PeerSettings (Just 4096)
  , told [(0x00, 1), (0x07, 16), (0x06, 0)] === PeerSettings (Just 0) ]
  where told s = peerSettings (wHttp (send (uni 0) (Octets (B.cons 0 (settingsFrame s))) (start 3)))

-- | The client may send 4 KiB on a stream and 1 MiB in all before it is
-- given more.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
-- # Because the contents of the control stream are used to manage the
-- # behavior of other streams, endpoints SHOULD provide enough flow-control
-- # credit to keep the peer's control stream from becoming blocked.
creditBack :: Property
creditBack = conjoin
  [ counterexample "a control stream's frames" $ going $
      many 100 (send (uni 0) (Octets (B.replicate 1000 7))) (send (uni 0) (Octets (B.cons 0 (settingsFrame []) <> number 0x21 <> number 1000000)) (start 3))
  , counterexample "an encoder stream" $ going $
      many 20 (send (uni 0) (Octets (B.replicate 1000 0x20))) (send (uni 0) (Octets "\x02") (start 3))
  , counterexample "streams that end at once" $ going $
      foldl' (\w n -> send (uni n) (Last (B.cons 0x21 (B.replicate 1000 7))) w) (start 3) [0 .. 1499]
  , counterexample "streams that we stop" $ going $
      foldl' (\w n -> send (uni n) Cut (send (uni n) (Octets (B.replicate 1000 7)) (send (uni n) (Octets (B.cons 0x21 (B.replicate 1000 7))) w)))
             (start 3) [0 .. 799]
  , counterexample "streams that end or are reset before their type" $ going $
      foldl' (\w n -> send (uni n) (if even n then End else Cut) (send (uni n) (Octets "\x40") w)) (start 3) [0 .. 99]
  ]
  where
    -- and of streams that are over nothing is left
    going w = outcome w === Going .&&. fine w .&&. counterexample "streams read" (unisRead (wHttp w) <= 1)
    many n f w = iterate f w !! (n :: Int)

-- | At each place where octets are kept: within a type, a frame's header, and
-- a payload of one piece and of more. Each delivery is a slice of 100,000
-- octets.
keptSmall :: Property
keptSmall = ioProperty $ do
  let conns = drop 1 (scanl (\c es -> fst (step (Time 0) (map FromQuic es) c)) (newConn defaultConfig 1) deliveries)
  -- each before the next, which would force what it left undone
  conjoin <$> mapM (\c -> evaluate c >>= judged) conns
  where
    slice b = B.take (B.length b) (b <> B.replicate 100000 0)
    arrived n b = Arrived (StreamId (uni n)) (slice b) False
    deliveries = [ [Opened (StreamId (uni 0)), arrived 0 "\x40"], [arrived 0 "\x00"], [arrived 0 "\x04"], [arrived 0 "\x0a\x21"]
                 , [arrived 0 "\x01\x22"], [arrived 0 "\x01"], [arrived 0 "\x23\x01\x24\x01\x25\x01"], [PeerAllows Unidirectional 3]
                 , [Opened (StreamId (uni 1)), arrived 1 "\x03\x7f\x80"], [arrived 1 "\x80"] ]
    judged c = do
      kept <- octetsKept c
      thunks <- thunkPaths c
      pure (counterexample (show (kept, thunks)) (kept < 5000 .&&. thunks === []))

together :: Property
together = conjoin
  [ map (\e -> [e]) events `gives` [events], take 5 (map (\e -> [e]) events) `gives` [take 5 events] ]
  where
    gives a b = said a === said b
    said = map show . reverse . snd . foldl' (\(c, acc) es -> let (c', o) = step (Time 0) (map FromQuic es) c in (c', reverse o ++ acc)) (newConn defaultConfig 1, [])
    events = [ PeerAllows Unidirectional 3, Opened (StreamId 2), Arrived (StreamId 2) "\x40" False, Opened (StreamId 6)
             , Arrived (StreamId 6) "\x21" False, Arrived (StreamId 2) ("\x00" <> frame SETTINGS "") False, Opened (StreamId 0)
             , Arrived (StreamId 2) (frame DATA "") False, Arrived (StreamId 2) "more" False ]

silence :: Property
silence = snd (step (Time 0) events (newConn defaultConfig 1)) `shows'` [ToQuic (Close 0x103 "")]
  where
    events = map FromQuic [ Opened (StreamId 2), Arrived (StreamId 2) "\x01" False, Opened (StreamId 6), Arrived (StreamId 6) "\x21" False
                          , Arrived (StreamId 2) "\x01" True, PeerAllows Unidirectional 3, Opened (StreamId 0) ]
    shows' a b = show a === show b
