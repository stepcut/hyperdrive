{-# LANGUAGE OverloadedStrings, PatternSynonyms #-}
-- | The HTTP/3 connection core (docs/quic-design.md, "Step 7"): a pure
-- 'step' between a QUIC connection and the handlers of its requests, as
-- HTTP/2's is between its octets and them. It runs on the connection's
-- owner thread.
--
-- Built in parts. 7c-i: the unidirectional streams, which are the client's
-- control stream and QPACK's two, and our control stream with our SETTINGS.
-- 7c-ii: requests and their responses. To come, in 7d: GOAWAY and the
-- shutdown, priorities, the timers, and the budget.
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
  , AbortReason(..)
  , RequestHead(..)
  , ResponseHead(..)
  , Misuse(..)
    -- * For the tests
  , unisRead
  , streamsKept
  ) where

import Control.Monad (foldM)
import Data.Bits (shiftL, shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Unsafe as BU
import Data.Char (toLower)
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Set (Set)
import qualified Data.Set as S
import Data.Word (Word32, Word64, Word8)
import Hyperdrive.HTTP3.Error
import Hyperdrive.HTTP3.Frame
import Hyperdrive.HTTP3.Slice (owned)
import Hyperdrive.Priority (mkPriority)
import qualified Hyperdrive.QPACK.Decode as Qpack
import Hyperdrive.QPACK.Encode (encodeSection)
import Hyperdrive.QUIC.Application hiding (Event(..), Action(..))
import Hyperdrive.QUIC.Application (Action, Event)
import qualified Hyperdrive.QUIC.Application as Q
import Hyperdrive.QUIC.Time (Time)
import Hyperdrive.QUIC.Varint
import Hyperdrive.Semantics.ControlData hiding (Refused)
import qualified Hyperdrive.Semantics.ControlData as CD
import Hyperdrive.Semantics.Field (Fields, UnderscoreFields(..), emptyFields, fieldNameBytes, fieldValueBytes, fieldsToList)
import Hyperdrive.Semantics.Method (pattern CONNECT, pattern HEAD)
import Hyperdrive.Semantics.Status (Status, StatusClass(..), mkStatus, statusClass, statusCode, pattern ExpectationFailed, pattern InternalServerError)
import Hyperdrive.Semantics.Target (HostNames(..), TargetContext(..))
import Hyperdrive.Semantics.URI (pattern HTTPS)

-- | The connection's limits, each with the default the design gives it.
data Config = Config
  { configMaxFieldSectionSize :: !Word32  -- ^ Q17: 32 KiB, as decoded: names, values, and 32 octets a field
  , configMaxFields           :: !Int     -- ^ D9: field lines in a section, 100
  , configTarget              :: !TargetContext
    -- ^ as HTTP/2's: the connection's scheme, and the host names it accepts.
    -- Its default authority is not used: a request has to have one
  , configUnderscoreFields    :: !UnderscoreFields
    -- ^ as HTTP/2's: header fields with @_@ in their names; dropped
  , configReservedCodes       :: !Word64
    -- ^ one H3_NO_ERROR in this many is a reserved code instead, 32; 0, none
  } deriving (Eq, Show)

defaultConfig :: Config
defaultConfig = Config
  { configMaxFieldSectionSize = 32768
  , configMaxFields = 100
  , configTarget = TargetContext HTTPS Nothing False HostNamesOnly
  , configUnderscoreFields = DropUnderscores
  , configReservedCodes = 32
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

-- | What the handlers say is named, and means, what it does for HTTP/2's
-- core, and so is what they hear.
data Input
  = FromQuic    !Event
  | Respond     !StreamId !ResponseHead -- ^ the handler's response head
  | WriteBody   !StreamId !ByteString   -- ^ response content; no other before its 'Writable'
  | EndBody     !StreamId !Fields       -- ^ the end of the content, with trailers
  | Abort       !StreamId               -- ^ the handler failed after responding
  | WantContent !StreamId               -- ^ the handler read with nothing queued
  | Consumed    !StreamId !Int          -- ^ the handler took this much request content
  | HandlerDone !StreamId               -- ^ the handler returned, or could not start
  deriving (Show)

data Output
  = ToQuic         !Action
  | NewRequest     !StreamId !RequestHead
  | Content        !StreamId !ByteString  -- ^ request content, never none
  | RequestEnd     !StreamId !Fields      -- ^ the end of the request's content, with its trailers
  | RequestAborted !StreamId !AbortReason -- ^ once at most, and not after the handler returned
  | Writable       !StreamId
    -- ^ the answer to a 'WriteBody': write again. There may be none for a
    -- write with the response's end after it, and there is none for one that
    -- waited when 'RequestAborted' came
  | ProtocolMisuse !Misuse                -- ^ the driver's bug; the connection closes
  deriving (Show)

-- | Why a request ended early.
data AbortReason
  = ResetByClient !ErrorCode
  | ResetByServer !ErrorCode              -- ^ a stream error: the request was malformed, say
  | ContentNotAsDeclared                  -- ^ not of the length that @content-length@ gave
  | ConnectionEnded
  deriving (Eq, Show)

-- | A request for a handler, and whether content may follow.
data RequestHead = RequestHead
  { requestControl    :: !RequestControl
  , requestHasContent :: !Bool
  } deriving (Show)

-- | A handler's response head: the status, the header fields (the driver has
-- added @date@), whether there is content, and its length if known.
data ResponseHead = ResponseHead
  { respStatus     :: !Status
  , respFields     :: !Fields
  , respHasContent :: !Bool
  , respLength     :: !(Maybe Word64)
  } deriving (Show)

-- | An input that makes no sense in the stream's state.
data Misuse
  = ConsumedMoreThanQueued    -- ^ 'Consumed' for content never passed on
  | RespondTwice
  | BodyBeforeRespond         -- ^ 'WriteBody' or 'EndBody' before 'Respond'
  | WroteBeforeWritable       -- ^ 'WriteBody' before the last one's 'Writable'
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
  , cRequests   :: !(M.Map Word64 Request)
    -- ^ the request streams that are not released
  , cFinishing  :: !(Set Word64)
    -- ^ those released, all of whose response QUIC has and the client has
    -- not acknowledged
  , cTouched    :: !(Set Word64)
    -- ^ within a 'step': the requests that may have something to say to QUIC
    -- at its end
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

-- | A request stream that is not released.
data Request = Request
  { rReading  :: !Reading
  , rReader   :: !Reader
  , rEnded    :: !Bool             -- ^ nothing more comes: the client ended or reset the stream
  , rOwed     :: !Int              -- ^ octets that came, are no content, and whose credit is not given back
  , rQueued   :: !Int              -- ^ content passed on and not yet consumed
  , rLength   :: !(Maybe Word64)   -- ^ the request's @content-length@
  , rReceived :: !Word64           -- ^ content, with what is still to come of the DATA frame that is being read
  , rHandler  :: !Handler
  , rExpects  :: !Bool             -- ^ a 100 (Continue) is owed
  , rIsHead   :: !Bool             -- ^ the method is HEAD
  , rConnect  :: !Bool             -- ^ the method is CONNECT
  , rResponse :: !Response
  , rOut      :: !(Seq ByteString) -- ^ octets that QUIC has not been given
  , rOutLength :: !Int
  , rWrite    :: !Write
  , rWaiting  :: !Bool             -- ^ QUIC has not answered the last 'Q.Send'
  , rSending  :: !Sending
  , rReset    :: !(Maybe ErrorCode) -- ^ to say at the end of the 'step'
  , rStop     :: !(Maybe ErrorCode) -- ^ the same
  }

-- | Where the client's side of a request is.
data Reading
  = ReadingHead                    -- ^ until its HEADERS are whole
  | ReadingContent
  | AfterTrailers !Fields
  | AllRead                        -- ^ its end was passed on
  | Dropped                        -- ^ nobody reads what comes
  deriving (Show)

data Handler
  = NoHandler
  | Running
  | Told                           -- ^ it runs, and has heard that its request is aborted
  | Returned
  deriving (Eq, Show)

data Response
  = Awaiting
  | Sending !(Maybe Word64) !Word64 -- ^ the length declared, and the content written
  | Complete                       -- ^ the handler, or we, have said its end
  deriving (Eq, Show)

-- | The handler's last write.
data Write
  = Answered
  | Partly !Int                    -- ^ not all of it is QUIC's: it ends after this many octets of 'rOut'
  | Given                          -- ^ it is QUIC's, whose answer is the write's
  deriving (Eq, Show)

-- | Our part of the stream, as QUIC has heard of it.
data Sending
  = Open
  | EndGiven
  | Acked                          -- ^ the client has all of it
  | Broken                         -- ^ reset by us, or stopped by the client
  deriving (Eq, Show)

newRequest :: Request
newRequest = Request
  { rReading = ReadingHead, rReader = newReader, rEnded = False
  , rOwed = 0, rQueued = 0, rLength = Nothing, rReceived = 0
  , rHandler = NoHandler, rExpects = False, rIsHead = False, rConnect = False
  , rResponse = Awaiting, rOut = Seq.empty, rOutLength = 0, rWrite = Answered, rWaiting = False
  , rSending = Open, rReset = Nothing, rStop = Nothing }

-- | A connection whose handshake is complete, and a random
-- seed for the reserved values that we send.
newConn :: Config -> Word64 -> Conn
newConn config seed = Conn
  { cConfig = config
  , cRandom = seed
  , cUnis = M.empty
  , cRequests = M.empty
  , cFinishing = S.empty
  , cTouched = S.empty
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

-- | How many request streams are not released, and how many of the others
-- are not finished.
streamsKept :: Conn -> (Int, Int)
streamsKept c = (M.size (cRequests c), S.size (cFinishing c))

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

-- | The inputs in order, and what they come to; and at the end, for each
-- request stream that they touched, what it has to say to QUIC, so that
-- a small response is one 'Q.Send'. After a 'Q.Close' nothing more is said.
--
-- Of several events in one step, a later one may end a stream that an earlier
-- one has us stop: the 'Q.Stop' is said all the same, and is how its credit
-- comes back.
step :: Time -> [Input] -> Conn -> (Conn, [Output])
step _now inputs c0 = c `seq` (c, concat (reverse said))
  where
    (c1, said1) = foldl' one (c0, []) inputs
    (c, said) | cClosed c1 = (c1, said1)
              | otherwise = S.foldl' settled (c1 { cTouched = S.empty }, said1) (cTouched c1)
    one (c', acc) i
      | cClosed c' = (c', acc)
      | otherwise = let (c'', outs) = input i c' in (c'', outs : acc)
    settled (c', acc) sid = let (c'', outs) = settle sid c' in (c'', map ToQuic outs : acc)

input :: Input -> Conn -> (Conn, [Output])
input i = case i of
  FromQuic e                -> event e
  Respond (StreamId sid) h  -> onRequest sid (respond h)
  WriteBody (StreamId sid) d -> \c -> case M.lookup sid (cRequests c) of
    Just r -> put sid (writeBody sid d r) c
    Nothing -> (c, [Writable (StreamId sid)])
  EndBody (StreamId sid) ts -> onRequest sid (endBody ts)
  Abort (StreamId sid)      -> onRequest sid (\_ s r -> abort s r)
  WantContent (StreamId sid) -> onRequest sid (\_ _ r -> wantContent r)
  Consumed (StreamId sid) n -> onRequest sid (\_ s r -> consumed s n r)
  HandlerDone (StreamId sid) -> onRequest sid (\_ s r -> handlerDone s r)
  where
    -- a stream that is gone: its handler had said that it returned
    onRequest sid f c = case M.lookup sid (cRequests c) of
      Just r -> put sid (f c sid r) c
      Nothing -> (c, [])

-- | What a request came to.
data Outcome
  = Went !Request [Output]
  | Failed !Request [Output] !ErrorCode  -- ^ a connection error, after these
  | Misused !Misuse

put :: Word64 -> Outcome -> Conn -> (Conn, [Output])
put sid o c = case o of
  Went r outs -> (with r, outs)
  Failed r outs e -> (outs ++) <$> close (with r) e
  Misused m -> (ProtocolMisuse m :) <$> close c InternalError
  where with r = c { cRequests = M.insert sid r (cRequests c), cTouched = S.insert sid (cTouched c) }

event :: Event -> Conn -> (Conn, [Output])
event e c = case e of
  Q.Opened (StreamId sid)
    | unidirectional sid -> (c { cUnis = M.insert sid (Untyped B.empty) (cUnis c) }, [])
    | otherwise -> (c { cRequests = M.insert sid newRequest (cRequests c) }, [])
  Q.Arrived (StreamId sid) bs fin
    | Just r <- M.lookup sid (cRequests c) -> put sid (arrived (cConfig c) sid bs fin r) c
    | Just u <- M.lookup sid (cUnis c) -> either (close c) (fmap (map ToQuic)) (uniOctets sid bs fin u c)
    | otherwise -> (c, [])
  Q.WasReset (StreamId sid) code'
    | Just r <- M.lookup sid (cRequests c) -> put sid (wasReset sid (ErrorCode code') r) c
    | Just u <- M.lookup sid (cUnis c) -> either (close c) (\c' -> (c', [])) (uniOver sid u c)
    | otherwise -> (c, [])
  Q.WasStopped s@(StreamId sid) code'
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
    -- # If either control
    -- # stream is closed at any point, this MUST be treated as a connection
    -- # error of type H3_CLOSED_CRITICAL_STREAM.
    | s == ourControl -> close c ClosedCriticalStream
    | Just r <- M.lookup sid (cRequests c) -> put sid (wasStopped sid (ErrorCode code') r) c
    | otherwise -> (c { cFinishing = S.delete sid (cFinishing c) }, [])
  Q.PeerAllows Unidirectional n | n > 0, not (cOurControl c) -> map ToQuic <$> openControl c
  Q.PeerAllows _ _ -> (c, [])
  Q.Writable (StreamId sid) _
    | Just r <- M.lookup sid (cRequests c) ->
        put sid (Went r { rWaiting = False, rWrite = if rWrite r == Given then Answered else rWrite r }
                      [ Writable (StreamId sid) | rWrite r == Given ]) c
    | otherwise -> (c, [])
  Q.Acknowledged _ _ -> (c, [])
  Q.Finished (StreamId sid)
    | Just r <- M.lookup sid (cRequests c) -> (c { cRequests = M.insert sid r { rSending = Acked } (cRequests c) }, [])
    | otherwise -> (c { cFinishing = S.delete sid (cFinishing c) }, [])
  Q.ProbeCame _ -> (c, [])

-- | A connection error: whoever still waits on a stream hears of it.
close :: Conn -> ErrorCode -> (Conn, [Output])
close c e = ( c { cClosed = True, cUnis = M.empty, cRequests = M.empty, cFinishing = S.empty, cTouched = S.empty }
            , [ RequestAborted (StreamId sid) ConnectionEnded | (sid, r) <- M.toList (cRequests c), rHandler r == Running ]
              ++ [ToQuic (Q.Close (code e) B.empty)] )

code :: ErrorCode -> Word64
code (ErrorCode e) = e

-- | Of the client's streams (RFC 9000, Section 2.1).
unidirectional :: Word64 -> Bool
unidirectional sid = sid .&. 2 /= 0

------------------------------------------------------------------------------
-- Requests: what the client sends
------------------------------------------------------------------------------

-- | Octets of a request stream, and whether it ends with them.
--
-- Their credit goes back at once, but for content, which the handler
-- gives back, and for a field section that is not whole: what it may hold
-- here is bounded by the client's credit for the connection.
arrived :: Config -> Word64 -> ByteString -> Bool -> Request -> Outcome
arrived config sid bs0 fin r0 = case rReading r0 of
  Dropped -> Went r0 []
  _ -> go r0 { rEnded = fin, rOwed = rOwed r0 + B.length bs0 } [] bs0
  where
    stream = StreamId sid
    -- what was said so far, latest first
    go r said bs
      | Dropped <- rReading r = Went r (reverse said)
      | otherwise = case readFrame (rReader r) bs of
          More reader -> over r { rReader = reader } said
          Header ty n rest -> case requestHeader config sid ty n r of
            Went r' outs -> go r' (outs `onto` said) rest
            Failed r' outs e -> Failed r' (reverse (outs `onto` said)) e
            o -> o
          Kept payload rest -> case section config sid (owned payload) (fin && B.null rest) r { rReader = newReader } of
            Went r' outs -> go r' (outs `onto` said) rest
            Failed r' outs e -> Failed r' (reverse (outs `onto` said)) e
            o -> o
          Passed d reader rest ->
            let !d' = owned d
                n = B.length d
            in go r { rReader = reader, rOwed = rOwed r - n, rQueued = rQueued r + n } (Content stream d' : said) rest
    onto outs said = reverse outs ++ said
    -- the octets are used up
    over r said
      | not fin = giveBack r said
      | AllRead <- rReading r = giveBack r said
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.1
      -- # When a stream terminates cleanly, if the last frame on the stream was
      -- # truncated, this MUST be treated as a connection error of type
      -- # H3_FRAME_ERROR.
      | not (betweenFrames (rReader r)) = Failed r (reverse said) FrameError
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
      -- # If a client-initiated
      -- # stream terminates without enough of the HTTP message to provide a
      -- # complete response, the server SHOULD abort its response stream with
      -- # the error code H3_REQUEST_INCOMPLETE.
      | ReadingHead <- rReading r = after said (cancel (ResetByServer RequestIncomplete) RequestIncomplete sid r)
      | maybe False (/= rReceived r) (rLength r) = after said (cancel ContentNotAsDeclared MessageError sid r)
      | otherwise =
          let trailers = case rReading r of { AfterTrailers ts -> ts; _ -> emptyFields }
          in giveBack r { rReading = AllRead, rExpects = False } (RequestEnd stream trailers : said)
    after said (r, outs) = Went r (reverse (outs `onto` said))
    giveBack r said
      | rOwed r == 0 || keeping (rReader r) = Went r (reverse said)
      | otherwise = Went r { rOwed = 0 } (reverse (ToQuic (Q.Consumed stream (rOwed r)) : said))

-- | What becomes of a frame, from its type and its length alone.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
-- # Receipt of an invalid sequence of frames MUST be treated as a
-- # connection error of type H3_FRAME_UNEXPECTED.  In particular, a DATA
-- # frame before any HEADERS frame, or a HEADERS or DATA frame after the
-- # trailing HEADERS frame, is considered invalid.
requestHeader :: Config -> Word64 -> FrameType -> Word64 -> Request -> Outcome
requestHeader config sid ty n r = case ty of
  DATA | ReadingContent <- rReading r
       -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.2
       -- # A request or response that is defined as having content when it
       -- # contains a Content-Length header field (Section 8.6 of [HTTP]) is
       -- # malformed if the value of the Content-Length header field does not
       -- # equal the sum of the DATA frame lengths received.
       --
       -- More than it is known before the frame is read.
       -> if maybe False (< received) (rLength r) then cancelled ContentNotAsDeclared MessageError
          else Went r { rReceived = received, rReader = pass n, rExpects = rExpects r && n == 0 } []
       | otherwise -> unexpected
  HEADERS -> case rReading r of
    ReadingHead
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.2.2
      -- # A
      -- # server that receives a larger header section than it is willing to
      -- # handle can send an HTTP 431 (Request Header Fields Too Large) status
      -- # code ([RFC6585]).
      | n > longest -> answered (answer tooLarge sid r)
      | otherwise -> Went r { rReader = keep n } []
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.4
    -- # Once the CONNECT method has completed, only DATA frames are permitted
    -- # to be sent on the stream.  Extension frames MAY be used if
    -- # specifically permitted by the definition of the extension.  Receipt
    -- # of any other known frame type MUST be treated as a connection error
    -- # of type H3_FRAME_UNEXPECTED.
    ReadingContent
      | tunnel -> unexpected
      | n > longest -> cancelled (ResetByServer ExcessiveLoad) ExcessiveLoad
      | otherwise -> Went r { rReader = keep n } []
    _ -> unexpected
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4
  -- # If an endpoint receives a SETTINGS frame on a different
  -- # stream, the endpoint MUST respond with a connection error of type
  -- # H3_FRAME_UNEXPECTED.
  SETTINGS -> unexpected
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.3
  -- # Receiving a
  -- # CANCEL_PUSH frame on a stream other than the control stream MUST be
  -- # treated as a connection error of type H3_FRAME_UNEXPECTED.
  CANCEL_PUSH -> unexpected
  PUSH_PROMISE -> unexpected
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.6
  -- # The GOAWAY frame is always sent on the control stream.
  GOAWAY -> unexpected
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.7
  -- # The MAX_PUSH_ID frame is always sent on the control stream.  Receipt
  -- # of a MAX_PUSH_ID frame on any other stream MUST be treated as a
  -- # connection error of type H3_FRAME_UNEXPECTED.
  MAX_PUSH_ID -> unexpected
  -- = https://www.rfc-editor.org/rfc/rfc9218#section-7.2
  -- # Receiving a PRIORITY_UPDATE frame on a
  -- # stream other than the client control stream MUST be treated as a
  -- # connection error of type H3_FRAME_UNEXPECTED.
  PRIORITY_UPDATE_REQUEST -> unexpected
  PRIORITY_UPDATE_PUSH -> unexpected
  _ | fromHTTP2 ty -> unexpected
    | otherwise -> Went r { rReader = skip n } []
  where
    received = rReceived r + n
    longest = fromIntegral (configMaxFieldSectionSize config)
    tunnel = rConnect r && rResponse r /= Awaiting
    unexpected = Failed r [] FrameUnexpected
    cancelled why e = answered (cancel why e sid r)

answered :: (Request, [Output]) -> Outcome
answered = uncurry Went

tooLarge :: Status
tooLarge = fromJust (mkStatus 431)

-- | A field section, whole: the request's head, or its trailers. And whether
-- the stream ends with it.
section :: Config -> Word64 -> ByteString -> Bool -> Request -> Outcome
section config sid payload isLast r = case Qpack.decodeSection (fromIntegral (configMaxFieldSectionSize config)) (configMaxFields config) payload of
  Left e -> case Qpack.errorScope e of
    Qpack.ConnectionScope -> Failed r [] DecompressionFailed
    Qpack.StreamScope -> cancelled (ResetByServer DecompressionFailed) DecompressionFailed
  Right decoded -> case rReading r of
    ReadingHead -> requestHead config sid decoded isLast r
    _ -> case decoded of
      Qpack.SectionTooLarge -> cancelled (ResetByServer ExcessiveLoad) ExcessiveLoad
      Qpack.Fields fs -> case trailersFromFields fs of
        Left _ -> cancelled (ResetByServer MessageError) MessageError
        Right ts -> Went r { rReading = AfterTrailers ts } []
  where cancelled why e = answered (cancel why e sid r)

-- | As HTTP/2's core does it: what is malformed is a stream error, and
-- what HTTP/1.1 would refuse is refused.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.2
-- # Malformed requests or responses that are
-- # detected MUST be treated as a stream error of type H3_MESSAGE_ERROR.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.3.1
-- # If the :scheme pseudo-header field identifies a scheme that has a
-- # mandatory authority component (including "http" and "https"), the
-- # request MUST contain either an :authority pseudo-header field or a
-- # Host header field.
requestHead :: Config -> Word64 -> Qpack.Section -> Bool -> Request -> Outcome
requestHead config sid decoded isLast r = case decoded of
  Qpack.SectionTooLarge -> refuse tooLarge
  Qpack.Fields fs -> case requestFromFields (configUnderscoreFields config) (configTarget config) { contextDefaultAuthority = Nothing } fs of
    Left (Malformed _) -> malformed
    Left (CD.Refused status _) -> refuse status
    Right rc -> accept rc
  where
    refuse status = answered (answer status sid r)
    malformed = answered (cancel (ResetByServer MessageError) MessageError sid r)
    accept rc
      | any (/= "100-continue") expectations = refuse ExpectationFailed
      | isLast, maybe False (/= 0) (controlContentLength rc) = malformed
      | otherwise = Went r
          { rReading = if isLast then AllRead else ReadingContent
          , rLength = controlContentLength rc
          , rHandler = Running
          , rExpects = not isLast && not (null expectations)
          , rIsHead = controlMethod rc == HEAD
          , rConnect = controlMethod rc == CONNECT
          } [NewRequest (StreamId sid) (RequestHead rc (not isLast))]
      where expectations = [ C.map toLower (fieldValueBytes v) | (n, v) <- fieldsToList (controlFields rc), fieldNameBytes n == "expect" ]

-- | The client's RESET_STREAM.
--
-- It is how a client answers our STOP_SENDING (RFC 9000, Section 3.5),
-- and then it says nothing of the response, which goes on; and nor does
-- it once QUIC has the response whole (docs/quic-design.md, "Cancelling").
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.1
-- # Upon receipt of this error code, a server MAY abruptly
-- # terminate the response using the error code H3_REQUEST_REJECTED if no
-- # processing was performed.
wasReset :: Word64 -> ErrorCode -> Request -> Outcome
wasReset sid e r0 = case rReading r of
  Dropped -> Went r []                            -- it is the answer to our stop
  ReadingHead -> answered (cancel (ResetByClient e) RequestRejected sid r)
  _ | rSending r == Open -> answered (cancel (ResetByClient e) RequestCancelled sid r)
    | otherwise -> answered (tell (ResetByClient e) sid (fst (dropped RequestCancelled sid r)))
  -- QUIC has given the credit back
  where r = r0 { rEnded = True, rOwed = 0, rQueued = 0 }

-- | The client's STOP_SENDING, upon which QUIC has reset our part.
wasStopped :: Word64 -> ErrorCode -> Request -> Outcome
wasStopped sid e r
  | rSending r == Broken = Went r []
  | otherwise = let (r', outs) = cancel (ResetByClient e) RequestCancelled sid r in Went r' { rReset = Nothing } outs

------------------------------------------------------------------------------
-- Requests: how they end early
------------------------------------------------------------------------------

-- | Our part is reset with this code, and the client's stopped with it if
-- it goes on; the handler, if it runs, hears why.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.1
-- # Implementations SHOULD cancel requests by abruptly terminating any
-- # directions of a stream that are still open.  To do so, an
-- # implementation resets the sending parts of streams and aborts reading
-- # on the receiving parts of streams; see Section 2.4 of
-- # [QUIC-TRANSPORT].
cancel :: AbortReason -> ErrorCode -> Word64 -> Request -> (Request, [Output])
cancel why e sid r = (r2, given ++ told)
  where
    (r1, given) = dropped e sid r
    (r2, told) = tell why sid r1 { rSending = Broken, rReset = Just e, rResponse = Complete, rExpects = False
                                 , rOut = Seq.empty, rOutLength = 0, rWrite = Answered }

tell :: AbortReason -> Word64 -> Request -> (Request, [Output])
tell why sid r
  | rHandler r == Running = (r { rHandler = Told }, [RequestAborted (StreamId sid) why])
  | otherwise = (r, [])

-- | Nobody reads the rest of the request: if there may be more, the
-- client is asked to stop, upon which QUIC gives back all its credit; if
-- not, we give back what we still have of it.
dropped :: ErrorCode -> Word64 -> Request -> (Request, [Output])
dropped e sid r = case rReading r of
  Dropped -> (r, [])
  _ | rEnded r -> (r', [ ToQuic (Q.Consumed (StreamId sid) left) | left > 0 ])
    | otherwise -> (r' { rStop = Just e }, [])
  where
    -- what it owed is of no more use, so it stays as it is
    r' = r { rReading = Dropped, rReader = newReader }
    left = rOwed r + rQueued r

-- | A response that we write: this status, and no content. The rest of the
-- request is not read.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
-- # The error code H3_NO_ERROR
-- # SHOULD be used when requesting that the client stop sending on the
-- # request stream.
answer :: Status -> Word64 -> Request -> (Request, [Output])
answer status sid r = dropped NoError sid (ownResponse status r)

ownResponse :: Status -> Request -> Request
ownResponse status r =
  (sends (headersFrame [(":status", C.pack (show (statusCode status))), ("content-length", "0")]) r) { rResponse = Complete }

------------------------------------------------------------------------------
-- Requests: what the handler says
------------------------------------------------------------------------------

headersFrame :: [(ByteString, ByteString)] -> ByteString
headersFrame fields = frameHeader HEADERS (B.length s) <> s
  where s = encodeSection fields

-- | Octets that go after those that wait.
sends :: ByteString -> Request -> Request
sends !bs r = r { rOut = rOut r |> bs, rOutLength = rOutLength r + B.length bs }

-- | The handler's response head. One with no content, or to a HEAD, ends the
-- response.
respond :: ResponseHead -> Conn -> Word64 -> Request -> Outcome
respond h c _ r
  | rSending r /= Open = Went r []                -- the handler's answer crossed the abort
  | rResponse r /= Awaiting = Misused RespondTwice
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.2.2
  -- # An implementation that
  -- # has received this parameter SHOULD NOT send an HTTP message header
  -- # that exceeds the indicated size, as the peer will likely refuse to
  -- # process it.
  | tooLong c fields = Went (ownResponse InternalServerError r) []
  | otherwise = Went (sends (headersFrame fields) r)
      { rResponse = if headerOnly then Complete else Sending (respLength h) 0
      -- only a 2xx makes a tunnel of it
      , rConnect = rConnect r && statusClass (respStatus h) == Successful } []
  where
    headerOnly = not (respHasContent h) || rIsHead r
    fields = responseToFields (respStatus h) (respFields h)
             ++ [("content-length", C.pack (show n)) | Just n <- [respLength h], respHasContent h]

-- | Larger than the client wants a field section.
tooLong :: Conn -> [(ByteString, ByteString)] -> Bool
tooLong c fields = case peerMaxFieldSectionSize (cPeer c) of
  Nothing -> False
  Just most -> fromIntegral (sum [ B.length n + B.length v + 32 | (n, v) <- fields ]) > most

-- | Response content, as one DATA frame. What is more than the declared
-- length breaks the response off.
writeBody :: Word64 -> ByteString -> Request -> Outcome
writeBody sid d r = case rResponse r of
  Awaiting -> Misused BodyBeforeRespond
  -- a response that has no content, or is broken off
  Complete -> Went r [Writable (StreamId sid)]
  Sending declared written
    | rWrite r /= Answered -> Misused WroteBeforeWritable
    | maybe False (< written') declared -> abort sid r
    | n == 0 -> Went r [Writable (StreamId sid)]
    | otherwise ->
        let r' | n <= 1024 = sends (header <> d) r
               | otherwise = sends (owned d) (sends header r)
        in Went r' { rResponse = Sending declared written', rWrite = Partly (rOutLength r') } []
    where
      n = B.length d
      written' = written + fromIntegral n
      header = frameHeader DATA n

-- | The end of the content, with trailers. Short of the declared length,
-- the response is broken off; and so it is if the client does not want
-- trailers of that size.
endBody :: Fields -> Conn -> Word64 -> Request -> Outcome
endBody ts c sid r = case rResponse r of
  Awaiting -> Misused BodyBeforeRespond
  Complete -> Went r []
  Sending declared written
    | maybe False (/= written) declared || tooLong c fields -> abort sid r
    | otherwise -> Went (if null fields then r else sends (headersFrame fields) r) { rResponse = Complete } []
  where fields = trailersToFields ts

-- | The response is broken off, if it is not whole.
abort :: Word64 -> Request -> Outcome
abort sid r
  | rSending r == Open = answered (cancel (ResetByServer RequestCancelled) RequestCancelled sid r)
  | otherwise = Went r []

-- | The handler read with nothing queued: a 100 (Continue) goes, if one is
-- owed and the response has not begun.
wantContent :: Request -> Outcome
wantContent r
  | rExpects r, rResponse r == Awaiting = Went (sends (headersFrame [(":status", "100")]) r) { rExpects = False } []
  | otherwise = Went r []

-- | The handler took content: the client may send as much again.
consumed :: Word64 -> Int -> Request -> Outcome
consumed sid n r = case rReading r of
  Dropped -> Went r []                            -- its credit came back then
  _ | n < 0 || n > rQueued r -> Misused ConsumedMoreThanQueued
    | otherwise -> Went r { rQueued = rQueued r - n } [ ToQuic (Q.Consumed (StreamId sid) n) | n > 0 ]

-- | The handler returned. Without a response, it failed: a 500; within
-- one, that is broken off. What is left of the request nobody will read.
handlerDone :: Word64 -> Request -> Outcome
handlerDone sid r0
  | rSending r /= Open = answered (dropped NoError sid r)
  | otherwise = case rResponse r of
      Awaiting -> answered (answer InternalServerError sid r)
      Sending _ _ -> abort sid r
      Complete -> answered (dropped NoError sid r)
  where r = r0 { rHandler = Returned }

------------------------------------------------------------------------------
-- Requests: what QUIC is told
------------------------------------------------------------------------------

-- | The most octets of a response in one 'Q.Send'. QUIC takes what it is
-- given, whatever its size, so this is what one stream may take of the room
-- that all share before the others have their turn.
largestSend :: Int
largestSend = 65536

-- | What a request stream has to say at the end of a 'step': a 'Q.Send', a
-- 'Q.Reset' or 'Q.Stop', and a 'Q.Release', in this order, as QUIC takes the
-- other ways round for a misuse. The release is for a stream with no handler,
-- or none any more, of whose response QUIC has the end.
settle :: Word64 -> Conn -> (Conn, [Action])
settle sid c0 = case M.lookup sid (cRequests c0) of
  Nothing -> (c0, [])
  Just r0
    | released -> ( c1 { cRequests = M.delete sid (cRequests c1)
                       , cFinishing = if rSending r1 == EndGiven then S.insert sid (cFinishing c1) else cFinishing c1 }
                  , said ++ [Q.Release stream] )
    | otherwise -> (c1 { cRequests = M.insert sid r1 { rReset = Nothing, rStop = Nothing } (cRequests c1) }, said)
    where
      (r1, sent) = sendOut stream r0
      (c1, stops) = case rStop r1 of
        Nothing -> (c0, [])
        Just e -> let (e', c') = spoken e c0 in (c', [Q.Stop stream (code e')])
      said = sent ++ [ Q.Reset stream (code e) | Just e <- [rReset r1] ] ++ stops
      released = (rHandler r1 == NoHandler || rHandler r1 == Returned) && rSending r1 /= Open
  where stream = StreamId sid

-- | The next octets for QUIC, unless it has yet to answer for the last.
sendOut :: StreamId -> Request -> (Request, [Action])
sendOut stream r
  | rSending r /= Open || rWaiting r || (Seq.null (rOut r) && not ended) = (r, [])
  | otherwise =
      ( r { rOut = rest, rOutLength = rOutLength r - n, rWaiting = not fin
          , rSending = if fin then EndGiven else Open
          , rWrite = case rWrite r of
              Partly k | k > n -> Partly (k - n)
                       -- nobody waits for a write that went with the end
                       | fin -> Answered
                       | otherwise -> Given
              w -> w }
      , [Q.Send stream pieces fin] )
  where
    ended = rResponse r == Complete
    fin = ended && Seq.null rest
    (pieces, n, rest) = takeOut largestSend (rOut r)

-- | The first octets, at most this many: the pieces, their length, and what
-- is left.
takeOut :: Int -> Seq ByteString -> ([ByteString], Int, Seq ByteString)
takeOut most = go 0 []
  where
    go !n acc out = case Seq.viewl out of
      b Seq.:< more
        | n == most -> (reverse acc, n, out)
        | B.length b <= most - n -> go (n + B.length b) (b : acc) more
        | otherwise ->
            let !now = BU.unsafeTake (most - n) b
                !later = BU.unsafeDrop (most - n) b
            in (reverse (now : acc), most, later Seq.<| more)
      Seq.EmptyL -> (reverse acc, n, out)

-- | A code as it is sent: for H3_NO_ERROR now and then another.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-8.1
-- # Implementations SHOULD select an error code from this space with some
-- # probability when they would have sent H3_NO_ERROR.
spoken :: ErrorCode -> Conn -> (ErrorCode, Conn)
spoken e c
  | e /= NoError || often == 0 = (e, c)
  | a `mod` often == 0 = let (b, c2) = random c1 in (ErrorCode (reserved b), c2)
  | otherwise = (e, c1)
  where
    often = configReservedCodes (cConfig c)
    (a, c1) = random c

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
-- QUIC hears of the stream's priority after the 'Q.Send' that opens it: a
-- priority for a stream that is not open yet is a misuse, or ignored.
openControl :: Conn -> (Conn, [Action])
openControl c0 = (c2 { cOurControl = True }, [Q.Send ourControl [B.cons 0x00 (settingsFrame settings)] False, Q.Prioritise ourControl first])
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
                     , if fin then credit else [Q.Stop (StreamId sid) (code StreamCreationError)] )
  where
    credit = [Q.Consumed (StreamId sid) (B.length bs) | not (B.null bs)]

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
