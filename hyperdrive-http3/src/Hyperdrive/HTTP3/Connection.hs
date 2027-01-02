{-# LANGUAGE PatternSynonyms #-}
-- | The HTTP/3 connection core (docs/quic-design.md, "Step 7"): a pure
-- 'step' between a QUIC connection and the handlers of its requests, as
-- HTTP/2's is between its octets and them. It runs on the connection's
-- owner thread.
--
-- Built in parts. 7c-i: the unidirectional streams, which are the client's
-- control stream and QPACK's two, and our control stream with our SETTINGS.
-- Every request is rejected until 7c-ii serves them.
module Hyperdrive.HTTP3.Connection
  ( -- * Configuration
    Config(..)
  , defaultConfig
  , Time
    -- * The connection
  , Conn
  , newConn
  , step
  , peerSettings
  , PeerSettings(..)
    -- * Inputs and outputs
  , Input(..)
  , Output(..)
    -- * For the tests
  , unisRead
  ) where

import Control.Monad (foldM)
import Data.Bits (shiftL, shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust)
import Data.Word (Word32, Word64, Word8)
import Hyperdrive.HTTP3.Error
import Hyperdrive.HTTP3.Frame
import Hyperdrive.Priority (mkPriority)
import Hyperdrive.QUIC.Application
import Hyperdrive.QUIC.Time (Time)
import Hyperdrive.QUIC.Varint

-- | The connection's limits, each with the default the design gives it.
newtype Config = Config
  { configMaxFieldSectionSize :: Word32  -- ^ Q17: 32 KiB, as decoded: names, values, and 32 octets a field
  } deriving (Eq, Show)

defaultConfig :: Config
defaultConfig = Config
  { configMaxFieldSectionSize = 32768
  }

-- | What the client's SETTINGS have told us so far. Of QPACK's two
-- nothing is kept: our encoder uses no dynamic table, whatever the client
-- allows.
newtype PeerSettings = PeerSettings
  { peerMaxFieldSectionSize :: Maybe Word64  -- ^ Nothing, as it is at first: no limit
  } deriving (Eq, Show)

------------------------------------------------------------------------------
-- Inputs and outputs
------------------------------------------------------------------------------

newtype Input
  = FromQuic Event
  deriving (Show)

newtype Output
  = ToQuic Action
  deriving (Eq, Show)

------------------------------------------------------------------------------
-- State
------------------------------------------------------------------------------

data Conn = Conn
  { cConfig     :: !Config
  , cRandom     :: !Word64                 -- ^ the generator's state
  , cUnis       :: !(M.Map Word64 Uni)
    -- ^ the client's unidirectional streams that we read, 8 at most, as
    -- QUIC lets it have no more at once
  , cOurControl :: !Bool                   -- ^ our control stream is open
  , cPeer       :: !PeerSettings
  , cMaxPushId  :: !(Maybe Word64)         -- ^ the client's last MAX_PUSH_ID
  , cPeerGoAway :: !(Maybe Word64)         -- ^ the client's last GOAWAY: a push's identifier
  , cClosed     :: !Bool                   -- ^ we said 'Close'
  }

-- | A unidirectional stream of the client's.
data Uni
  = Untyped !ByteString          -- ^ the octets of a type not yet whole, 7 at most
  | ControlStream !Control
  | EncoderStream
  | DecoderStream !Within

data Control = Control
  { ctlSettings :: !Bool         -- ^ the client's SETTINGS have come
  , ctlFrame    :: !FrameType    -- ^ of the frame that is being read, if one is
  , ctlReader   :: !Reader
  }

-- | Where a decoder stream is: between instructions, or within an
-- instruction's integer, at a bit and with the value so far.
data Within = Between | Within !Int !Word64

-- | A connection whose handshake is complete, and a random
-- seed for the reserved values that we send.
newConn :: Config -> Word64 -> Conn
newConn config seed = Conn
  { cConfig = config
  , cRandom = seed
  , cUnis = M.empty
  , cOurControl = False
  , cPeer = PeerSettings Nothing
  , cMaxPushId = Nothing
  , cPeerGoAway = Nothing
  , cClosed = False
  }

peerSettings :: Conn -> PeerSettings
peerSettings = cPeer

-- | How many of the client's unidirectional streams we read.
unisRead :: Conn -> Int
unisRead = M.size . cUnis

-- | The next of the generator's numbers (SplitMix64). Nobody gains by
-- guessing them: they only keep clients used to values they do not know.
random :: Conn -> (Word64, Conn)
random c = (mixed, c { cRandom = s })
  where
    s = cRandom c + 0x9e3779b97f4a7c15
    a = (s `xor` (s `shiftR` 30)) * 0xbf58476d1ce4e5b9
    b = (a `xor` (a `shiftR` 27)) * 0x94d049bb133111eb
    mixed = b `xor` (b `shiftR` 31)

------------------------------------------------------------------------------
-- Stepping
------------------------------------------------------------------------------

-- | The inputs in order, and what they come to. After a 'Close' nothing
-- more is said.
step :: Time -> [Input] -> Conn -> (Conn, [Output])
step _now inputs c0 = c `seq` (c, map ToQuic (concat (reverse said)))
  where
    (c, said) = foldl' one (c0, []) inputs
    one (c', acc) (FromQuic e)
      | cClosed c' = (c', acc)
      | otherwise = let (c'', actions) = event e c' in (c'', actions : acc)

event :: Event -> Conn -> (Conn, [Action])
event e c = case e of
  Opened s@(StreamId sid)
    | unidirectional sid -> (c { cUnis = M.insert sid (Untyped B.empty) (cUnis c) }, [])
    -- until requests are served (7c-ii)
    | otherwise -> (c, [Reset s (code RequestRejected), Stop s (code RequestRejected), Release s])
  Arrived (StreamId sid) bs fin
    | Just u <- M.lookup sid (cUnis c) -> either (close c) id (uniOctets sid bs fin u c)
    | otherwise -> (c, [])
  WasReset (StreamId sid) _
    | Just u <- M.lookup sid (cUnis c) -> either (close c) (\c' -> (c', [])) (uniOver sid u c)
    | otherwise -> (c, [])
  WasStopped s _
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
    -- # If either control
    -- # stream is closed at any point, this MUST be treated as a connection
    -- # error of type H3_CLOSED_CRITICAL_STREAM.
    | s == ourControl -> close c ClosedCriticalStream
    | otherwise -> (c, [])
  PeerAllows Unidirectional n | n > 0, not (cOurControl c) -> openControl c
  PeerAllows _ _ -> (c, [])
  Writable _ _ -> (c, [])
  Acknowledged _ _ -> (c, [])
  Finished _ -> (c, [])
  ProbeCame _ -> (c, [])

-- | A connection error.
close :: Conn -> ErrorCode -> (Conn, [Action])
close c e = (c { cClosed = True }, [Close (code e) B.empty])

code :: ErrorCode -> Word64
code (ErrorCode e) = e

-- | Of the client's streams (RFC 9000, Section 2.1).
unidirectional :: Word64 -> Bool
unidirectional sid = sid .&. 2 /= 0

------------------------------------------------------------------------------
-- Our control stream
------------------------------------------------------------------------------

-- | A server's first unidirectional stream.
ourControl :: StreamId
ourControl = StreamId 3

-- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
-- # Each side MUST initiate a single control stream at the beginning of
-- # the connection and send its SETTINGS frame as the first frame on this
-- # stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.2
-- # Endpoints MUST NOT require any data to be received from
-- # the peer prior to sending the SETTINGS frame; settings MUST be sent
-- # as soon as the transport is ready to send data.

-- | It opens when the client first allows us a unidirectional stream,
-- which is right after the start, but for a client that breaks RFC 9114's
-- Section 6.2 by allowing none at first. QPACK's two streams of ours are
-- not opened, which RFC 9204 allows where no dynamic table is used
-- (Section 4.2).
--
-- QUIC hears of the stream's priority after the 'Send' that opens it: a
-- priority for a stream that is not open yet is a misuse, or ignored.
openControl :: Conn -> (Conn, [Action])
openControl c0 = (c2 { cOurControl = True }, [Send ourControl [B.cons 0x00 (settingsFrame settings)] False, Prioritise ourControl first])
  where
    (r1, c1) = random c0
    (r2, c2) = random c1
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.1
    -- # Endpoints SHOULD include at least one such setting in their
    -- # SETTINGS frame.
    --
    -- QPACK's two settings are 0, which is their default.
    settings = [ (maxFieldSectionSize, fromIntegral (configMaxFieldSectionSize (cConfig c0)))
               , (reserved r1, r2 .&. 0x3fffffff) ]

-- | Before any response.
first :: Priority
first = fromJust (mkPriority 0 False)

-- | SETTINGS_MAX_FIELD_SECTION_SIZE (RFC 9114, Section 7.2.4.1).
maxFieldSectionSize :: Word64
maxFieldSectionSize = 0x06

-- | One of the values that are reserved so that peers learn to ignore what
-- they do not know, of settings and of all else (RFC 9114, Section
-- 7.2.4.1): 0x1f * N + 0x21, here for an N below 2^24.
reserved :: Word64 -> Word64
reserved r = 0x1f * (r .&. 0xffffff) + 0x21

------------------------------------------------------------------------------
-- The client's unidirectional streams
------------------------------------------------------------------------------

-- | Octets of one that we read, and whether it ends with them. Their
-- credit is given back at once: of them we keep a type's 7 octets, or a
-- frame of 1 KiB at most.
uniOctets :: Word64 -> ByteString -> Bool -> Uni -> Conn -> Either ErrorCode (Conn, [Action])
uniOctets sid bs fin u0 c0 = do
  (c1, read') <- uniRead bs u0 c0
  case read' of
    Just u1 -> do
      c2 <- if fin then uniOver sid u1 c1 else Right c1 { cUnis = M.insert sid u1 (cUnis c1) }
      Right (c2, credit)
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
    -- # Recipients of unknown stream types MUST
    -- # either abort reading of the stream or discard incoming data without
    -- # further processing.  If reading is aborted, the recipient SHOULD use
    -- # the H3_STREAM_CREATION_ERROR error code or a reserved error code
    -- # (Section 8.1).
    --
    -- QUIC gives the credit back then, for what comes later too. If the
    -- stream has ended there is nothing to stop.
    Nothing -> Right ( c1 { cUnis = M.delete sid (cUnis c1) }
                     , if fin then credit else [Stop (StreamId sid) (code StreamCreationError)] )
  where
    credit = [Consumed (StreamId sid) (B.length bs) | not (B.null bs)]

-- | One that ended or was reset.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
-- # A receiver MUST tolerate unidirectional streams being
-- # closed or reset prior to the reception of the unidirectional stream
-- # header.
--
-- = https://www.rfc-editor.org/rfc/rfc9204#section-4.2
-- # Closure of either unidirectional stream type MUST be treated as a
-- # connection error of type H3_CLOSED_CRITICAL_STREAM.
uniOver :: Word64 -> Uni -> Conn -> Either ErrorCode Conn
uniOver sid u c = case u of
  Untyped _ -> Right c { cUnis = M.delete sid (cUnis c) }
  _ -> Left ClosedCriticalStream

-- | Read on. Nothing for a stream of a type that we do not know.
uniRead :: ByteString -> Uni -> Conn -> Either ErrorCode (Conn, Maybe Uni)
uniRead bs u c = case u of
  Untyped before ->
    -- only as many octets as a type may take are joined
    let joined = before <> B.take (8 - B.length before) bs
    in case decodeVarint joined 0 of
         Decoded ty i -> do
           typed <- uniType ty c
           maybe (Right (c, Nothing)) (\u' -> uniRead (B.drop (i - B.length before) bs) u' c) typed
         Incomplete -> Right (c, Just (Untyped (B.copy joined)))
  ControlStream ctl -> fmap (Just . ControlStream) <$> controlRead bs ctl c
  -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.3.1
  -- # The decoder MUST treat a new dynamic table capacity
  -- # value that exceeds this limit as a connection error of type
  -- # QPACK_ENCODER_STREAM_ERROR.
  --
  -- The limit that we give is 0. A capacity of 0 is allowed, and is the
  -- one octet 0x20; anything else would put an entry in a table that holds
  -- none.
  EncoderStream
    | B.all (== 0x20) bs -> Right (c, Just u)
    | otherwise -> Left EncoderStreamError
  DecoderStream w -> (\w' -> (c, Just (DecoderStream w'))) <$> foldM decoderOctet w (B.unpack bs)

-- | What a stream of this type is to us.
uniType :: Word64 -> Conn -> Either ErrorCode (Maybe Uni)
uniType ty c = case ty of
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
  -- # Only one control stream per peer is permitted;
  -- # receipt of a second stream claiming to be a control stream MUST be
  -- # treated as a connection error of type H3_STREAM_CREATION_ERROR.
  0x00 -> once [ () | ControlStream _ <- open ] (ControlStream (Control False SETTINGS newReader))
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.2
  -- # Only servers can push; if a server receives a client-initiated push
  -- # stream, this MUST be treated as a connection error of type
  -- # H3_STREAM_CREATION_ERROR.
  0x01 -> Left StreamCreationError
  -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.2
  -- # Receipt of a second instance of either stream type MUST be
  -- # treated as a connection error of type H3_STREAM_CREATION_ERROR.
  --
  -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.2
  -- # An endpoint MUST allow its peer to create an encoder stream and a
  -- # decoder stream even if the connection's settings prevent their use.
  0x02 -> once [ () | EncoderStream <- open ] EncoderStream
  0x03 -> once [ () | DecoderStream _ <- open ] (DecoderStream Between)
  _ -> Right Nothing
  where
    -- one that came before is still there: its end closes the connection
    open = M.elems (cUnis c)
    once before u = if null before then Right (Just u) else Left StreamCreationError

-- | An octet of the client's decoder stream (RFC 9204, Section 4.4). A
-- client with a dynamic table of its own sends a Stream Cancellation for
-- each request that it gives up, whether or not we ever used the table.
-- Which stream it names is nothing to us.
decoderOctet :: Within -> Word8 -> Either ErrorCode Within
decoderOctet w o = case w of
  Between
    | o .&. 0xc0 == 0x40 -> Right (if o .&. 0x3f == 0x3f then Within 0 0x3f else Between)
    -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.4.1
    -- # If an encoder receives a Section Acknowledgment instruction referring
    -- # to a stream on which every encoded field section with a non-zero
    -- # Required Insert Count has already been acknowledged, this MUST be
    -- # treated as a connection error of type QPACK_DECODER_STREAM_ERROR.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.4.3
    -- # An encoder that receives an Increment field equal to zero, or one
    -- # that increases the Known Received Count beyond what the encoder has
    -- # sent, MUST treat this as a connection error of type
    -- # QPACK_DECODER_STREAM_ERROR.
    --
    -- Our encoder never inserts an entry, so that is every one of either.
    | otherwise -> Left DecoderStreamError
  Within bit n
    -- an integer is of 62 bits at most, nine octets after the prefix
    | bit > 56 || n' > maxVarint -> Left DecoderStreamError
    | o >= 0x80 -> Right (Within (bit + 7) n')
    | otherwise -> Right Between
    where n' = n + (fromIntegral (o .&. 0x7f) `shiftL` bit)

------------------------------------------------------------------------------
-- The client's control stream
------------------------------------------------------------------------------

controlRead :: ByteString -> Control -> Conn -> Either ErrorCode (Conn, Control)
controlRead bs ctl c = case readFrame (ctlReader ctl) bs of
  More r -> Right (c, ctl { ctlReader = r })
  Header ty n rest -> do
    r <- controlHeader (ctlSettings ctl) ty n
    controlRead rest ctl { ctlFrame = ty, ctlReader = r } c
  Kept payload rest -> do
    c' <- controlPayload (ctlFrame ctl) payload c
    controlRead rest ctl { ctlSettings = True, ctlReader = newReader } c'
  -- none is passed on
  Passed _ r rest -> controlRead rest ctl { ctlReader = r } c

-- | What becomes of a frame, from its type and its length alone, and
-- whether the client's SETTINGS have come.
controlHeader :: Bool -> FrameType -> Word64 -> Either ErrorCode Reader
controlHeader settings ty n
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
  -- # If the first frame of the control stream is any other frame
  -- # type, this MUST be treated as a connection error of type
  -- # H3_MISSING_SETTINGS.
  --
  -- One of no meaning (Section 7.2.8) too: it is another type.
  | not settings, ty /= SETTINGS = Left MissingSettings
  | otherwise = case ty of
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4
      -- # If an endpoint receives a second SETTINGS
      -- # frame on the control stream, the endpoint MUST respond with a
      -- # connection error of type H3_FRAME_UNEXPECTED.
      SETTINGS | settings -> Left FrameUnexpected
               | otherwise -> upTo 1024 ExcessiveLoad
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.1
      -- # If
      -- # a DATA frame is received on a control stream, the recipient MUST
      -- # respond with a connection error of type H3_FRAME_UNEXPECTED.
      DATA -> Left FrameUnexpected
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.2
      -- # If a HEADERS frame is received on a control stream, the recipient
      -- # MUST respond with a connection error of type H3_FRAME_UNEXPECTED.
      HEADERS -> Left FrameUnexpected
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.5
      -- # A server MUST treat the
      -- # receipt of a PUSH_PROMISE frame as a connection error of type
      -- # H3_FRAME_UNEXPECTED.
      PUSH_PROMISE -> Left FrameUnexpected
      -- = https://www.rfc-editor.org/rfc/rfc9218#section-7.2
      -- # If a server receives a
      -- # PRIORITY_UPDATE (type=0xF0701) with a push ID that is greater than
      -- # the maximum push ID or that has not yet been promised, this MUST be
      -- # treated as a connection error of type H3_ID_ERROR.
      --
      -- We promise none, so that is every one.
      PRIORITY_UPDATE_PUSH -> Left IdError
      PRIORITY_UPDATE_REQUEST -> upTo 1024 ExcessiveLoad
      -- one integer, so 8 octets at most (Section 7.1)
      GOAWAY -> upTo 8 FrameError
      MAX_PUSH_ID -> upTo 8 FrameError
      CANCEL_PUSH -> upTo 8 FrameError
      _ | fromHTTP2 ty -> Left FrameUnexpected
        -- = https://www.rfc-editor.org/rfc/rfc9114#section-9
        -- # Implementations MUST ignore unknown or unsupported values in all
        -- # extensible protocol elements.
        | otherwise -> Right (skip n)
  where upTo most e = if n > most then Left e else Right (keep n)

controlPayload :: FrameType -> ByteString -> Conn -> Either ErrorCode Conn
controlPayload ty payload c = case ty of
  SETTINGS -> case readSettings payload of
    Right settings -> Right c { cPeer = PeerSettings (lookup maxFieldSectionSize settings) }
    Left SettingsCut -> Left FrameError
    Left _ -> Left SettingsError
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
  -- # Like the server,
  -- # the client MAY send subsequent GOAWAY frames so long as the specified
  -- # push ID is no greater than any previously sent value.
  GOAWAY -> do
    pushId <- identifier
    if maybe False (pushId >) (cPeerGoAway c) then Left IdError else Right c { cPeerGoAway = Just pushId }
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.7
  -- # A MAX_PUSH_ID frame cannot reduce the maximum push
  -- # ID; receipt of a MAX_PUSH_ID frame that contains a smaller value than
  -- # previously received MUST be treated as a connection error of type
  -- # H3_ID_ERROR.
  MAX_PUSH_ID -> do
    pushId <- identifier
    if maybe False (pushId <) (cMaxPushId c) then Left IdError else Right c { cMaxPushId = Just pushId }
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.3
  -- # If a server receives a CANCEL_PUSH frame for a push
  -- # ID that has not yet been mentioned by a PUSH_PROMISE frame, this MUST
  -- # be treated as a connection error of type H3_ID_ERROR.
  CANCEL_PUSH -> identifier >> Left IdError
  -- = https://www.rfc-editor.org/rfc/rfc9218#section-7.2
  -- # If a server receives a PRIORITY_UPDATE
  -- # (type=0xF0700) for a stream ID that is not a request stream, this
  -- # MUST be treated as a connection error of type H3_ID_ERROR.
  PRIORITY_UPDATE_REQUEST -> case readPriorityUpdate payload of
    Nothing -> Left FrameError
    -- what it says is used in 7d
    Just (sid, _) | sid .&. 3 == 0 -> Right c
                  | otherwise -> Left IdError
  _ -> Right c
  where identifier = maybe (Left FrameError) Right (readId payload)
