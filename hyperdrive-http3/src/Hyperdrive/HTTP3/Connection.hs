{-# LANGUAGE OverloadedStrings, PatternSynonyms #-}
-- | The HTTP/3 connection core (docs/quic-design.md, "Step 7"): a pure
-- 'step' between a QUIC connection and the handlers of its requests, as
-- HTTP/2's is between its octets and them. It runs on the connection's
-- owner thread.
--
-- Built in parts. 7c-i: the unidirectional streams, which are the client's
-- control stream and QPACK's two, and our control stream with our SETTINGS.
-- 7c-ii: requests and their responses. 7d: the shutdown, priorities, time
-- ('Hyperdrive.HTTP3.Clocks' has the minimum rate), and the budget.
module Hyperdrive.HTTP3.Connection
  ( -- * Configuration
    Config(..)
  , defaultConfig
  , Time
    -- * The connection
  , Conn
  , newConn
  , step
  , nextDeadline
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
  , timerFaults
  ) where

import Control.Monad (foldM)
import Data.Bits (shiftL, shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Unsafe as BU
import Data.Char (toLower)
import Data.List (mapAccumL)
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust, fromMaybe, isJust)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Word (Word32, Word64, Word8)
import qualified Hyperdrive.HTTP3.Clocks as Clocks
import Hyperdrive.HTTP3.Clocks (Change(..), Clocks, Limits(..))
import Hyperdrive.HTTP3.Error
import Hyperdrive.HTTP3.Frame
import Hyperdrive.HTTP3.Slice (owned)
import Hyperdrive.Priority (defaultPriority, mkPriority)
import qualified Hyperdrive.QPACK.Decode as Qpack
import Hyperdrive.QPACK.Encode (encodeSection)
import Hyperdrive.QUIC.Application hiding (Event(..), Action(..))
import Hyperdrive.QUIC.Application (Action, Event)
import qualified Hyperdrive.QUIC.Application as Q
import Hyperdrive.QUIC.Time (Duration(..), Time(..), addDuration, milliseconds, since)
import Hyperdrive.QUIC.Varint
import Hyperdrive.Semantics.ControlData hiding (Refused)
import qualified Hyperdrive.Semantics.ControlData as CD
import Hyperdrive.Semantics.Field (Fields, UnderscoreFields(..), emptyFields, fieldNameBytes, fieldValueBytes, fieldsToList)
import Hyperdrive.Semantics.Priority (PriorityParams, applyParams, noParams, parsePriorityParams)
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
  , configMaxRequestStreams   :: !Word64
    -- ^ the request streams that QUIC lets the client have open at once,
    -- 100: how far ahead a PRIORITY_UPDATE may look
  , configBudgetBurst         :: !Word64    -- ^ C10: 1,000
  , configBudgetRate          :: !Word64    -- ^ C10: 100 a second
  , configHeadTimeout         :: !Duration  -- ^ C8: from a stream's opening to its whole head, 30 s. 0 does not turn it off
  , configPingTimeout         :: !Duration  -- ^ C8: the shutdown's PING unanswered, 1 s
  , configStreamIdleTimeout   :: !Duration  -- ^ C8: a stream the client holds up with no progress, 5 min; 0, off
  , configMinRate             :: !Word64    -- ^ C8: octets a second such a stream must move, 240; 0, off
  , configMinRateGrace        :: !Duration  -- ^ C8: the minimum rate's grace, 5 s
  } deriving (Eq, Show)

defaultConfig :: Config
defaultConfig = Config
  { configMaxFieldSectionSize = 32768
  , configMaxFields = 100
  , configTarget = TargetContext HTTPS Nothing False HostNamesOnly
  , configUnderscoreFields = DropUnderscores
  , configReservedCodes = 32
  , configMaxRequestStreams = 100
  , configBudgetBurst = 1000
  , configBudgetRate = 100
  , configHeadTimeout = milliseconds 30000
  , configPingTimeout = milliseconds 1000
  , configStreamIdleTimeout = milliseconds 300000
  , configMinRate = 240
  , configMinRateGrace = milliseconds 5000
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
  | Shutdown                            -- ^ graceful shutdown; given again, nothing more
  | TimedOut                            -- ^ 'nextDeadline' has passed; before it, nothing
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
  | TooLargeForClient !StreamId
    -- ^ the response's head or trailers are larger than the client takes: a
    -- 500 went instead, or the response was broken off. For a log
  | ProtocolMisuse !Misuse                -- ^ the driver's bug; the connection closes
  deriving (Show)

-- | Why a request ended early.
data AbortReason
  = ResetByClient !ErrorCode
  | ResetByServer !ErrorCode              -- ^ a stream error: the request was malformed, say
  | StreamTimedOut                        -- ^ the client held the stream up for too long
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
  , cFinishing  :: !(M.Map Word64 Urgency)
    -- ^ those released, all of whose response QUIC has and the client has
    -- not acknowledged
  , cTouched    :: !(M.Map Word64 Int)
    -- ^ within a 'step': the request streams that may have something to say
    -- to QUIC at its end, and the octets that each has moved
  , cNow        :: !Time                   -- ^ the latest time that a step was given
  , cBudget     :: !Word64                 -- ^ nuisance budget left, in thousand-millionths (C10)
  , cNext       :: !Word64                 -- ^ the first request stream that the client has not opened
  , cReleased   :: !Word64                 -- ^ how many were released
  , cHeads      :: !(M.Map Word64 Time)    -- ^ when the head of each that has none is to be whole
  , cClocks     :: !Clocks                 -- ^ the minimum rate of each
  , cSignals    :: !Signals                -- ^ what the client has said of priorities
  , cEnding     :: !Ending
  , cOurControl :: !Bool                   -- ^ our control stream is open
  , cOurWaiting :: !Bool                   -- ^ QUIC has not answered the last 'Q.Send' on it
  , cOurKept    :: !ByteString             -- ^ what is still to be sent on it
  , cOurUnacked :: !Int                    -- ^ octets sent on it that the client has not acknowledged
  , cPeer       :: !PeerSettings
  , cMaxPushId  :: !(Maybe Word64)         -- ^ the client's last MAX_PUSH_ID
  , cPeerGoAway :: !(Maybe Word64)         -- ^ the client's last GOAWAY: a push's identifier
  , cClosed     :: !Bool                   -- ^ we said 'Close'
  }

-- | A stream's priority.
data Urgency = Urgency
  { uScheduled :: !Priority        -- ^ the server's parameters over the client's: what QUIC is to use
  , uClient    :: !Priority        -- ^ the request's, or the latest PRIORITY_UPDATE's (P5, P9, P10)
  , uServer    :: !PriorityParams  -- ^ the response's @priority@ field (P4)
  , uTold      :: !Priority        -- ^ what QUIC was told
  }

-- | What the client has said of priorities.
data Signals = Signals
  { gUpdates   :: !(M.Map Word64 PriorityParams)
    -- ^ the latest PRIORITY_UPDATE for each stream whose head is not whole (P5)
  , gSignalled :: !Bool            -- ^ it has sent a signal (P9)
  , gProxied   :: !Bool            -- ^ a request came through a proxy (P10)
  }

-- | How far a graceful shutdown has come.
data Ending
  = Serving
  | Pinging !Time                  -- ^ the first GOAWAY and a PING sent, then
  | Crossed !Time                  -- ^ that PING, sent then, is answered: the last GOAWAY is due
  | Draining !Word64 !Duration !(Maybe Time)
    -- ^ the last GOAWAY sent, with this stream; how long it is given to
    -- arrive, and from when, if no request is left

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
  , rUnacked  :: !Int              -- ^ octets of QUIC's that the client has not acknowledged
  , rWanting  :: !Bool             -- ^ the handler waits for content
  , rCharges  :: !Word64           -- ^ what the last input costs the budget
  , rUrgency  :: !Urgency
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
  , rSending = Open, rUnacked = 0, rWanting = False, rCharges = 0
  , rUrgency = Urgency defaultPriority defaultPriority noParams defaultPriority
  , rReset = Nothing, rStop = Nothing }

-- | A connection whose handshake is complete, and a random
-- seed for the reserved values that we send.
newConn :: Config -> Word64 -> Conn
newConn config seed = Conn
  { cConfig = config
  , cRandom = seed
  , cUnis = M.empty
  , cRequests = M.empty
  , cFinishing = M.empty
  , cTouched = M.empty
  , cNow = Time 0
  , cBudget = configBudgetBurst config * 1000000000
  , cNext = 0
  , cReleased = 0
  , cHeads = M.empty
  , cClocks = Clocks.newClocks
  , cSignals = Signals M.empty False False
  , cEnding = Serving
  , cOurControl = False
  , cOurWaiting = False
  , cOurKept = B.empty
  , cOurUnacked = 0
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
streamsKept c = (M.size (cRequests c), M.size (cFinishing c))

-- | What is out of step in the timers, between two steps: nothing, ever.
timerFaults :: Conn -> [String]
timerFaults c =
  Clocks.faults (limits (cConfig c)) (cNow c) (cClocks c)
  ++ [ "a clock for each stream" | not (cClosed c), Clocks.clocksKept (cClocks c) /= M.size (cRequests c) + M.size (cFinishing c) ]
  ++ [ "a time for each stream without a head" | M.keys (cHeads c) /= [ sid | (sid, r) <- M.toList (cRequests c), ReadingHead <- [rReading r] ] ]
  -- which is what their order is taken for
  ++ [ "a later stream whose time is up sooner" | let ts = M.elems (cHeads c), or (zipWith (>) ts (drop 1 ts)) ]
  ++ [ "an update for a stream that is over" | any (\sid -> sid < cNext c && M.notMember sid (cHeads c)) (M.keys (gUpdates (cSignals c))) ]
  ++ [ "streams left touched" | not (M.null (cTouched c)) ]

limits :: Config -> Limits
limits config = Limits (configMinRate config) (configMinRateGrace config) (configStreamIdleTimeout config)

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
step now inputs c0 = c `seq` (c, concat (reverse said))
  where
    -- what was moved counts before the time that is up
    (c, said) = then' windUp (then' late (settled (foldl' (\acc i -> one (input i) acc) (refilled now c0, []) inputs)))
    late | or [ True | TimedOut <- inputs ] = timedOut
         | otherwise = \c' -> (c', [])
    one f (c', acc)
      | cClosed c' = (c', acc)
      | otherwise = let (c'', outs) = f c' in (c'', outs : acc)
    then' f = settled . one f
    settled (c', acc)
      | cClosed c' || M.null (cTouched c') = (c', acc)
      | otherwise = M.foldlWithKey' (\(c1, acc1) sid moved -> let (c2, outs) = settle sid moved c1 in (c2, map ToQuic outs : acc1))
                      (c' { cTouched = M.empty }, acc) (cTouched c')

-- | The time of a step, which never runs backwards, and the budget refilled
-- up to it (C10).
refilled :: Time -> Conn -> Conn
refilled now c
  | now <= cNow c = c
  | otherwise = c { cNow = now, cBudget = min most (cBudget c + min most gained) }
  where
    most = configBudgetBurst (cConfig c) * 1000000000
    Duration e = now `since` cNow c
    -- no longer than fills it
    gained = min e most * configBudgetRate (cConfig c)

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
  Shutdown                  -> shutdown
  TimedOut                  -> \c -> (c, [])          -- looked at when all else is done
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
  Went r outs
    | rCharges r == 0 -> (with r, outs)
    | otherwise -> either ((outs ++) <$>) (\c' -> (c', outs)) (charged (rCharges r) (with r { rCharges = 0 }))
  Failed r outs e -> (outs ++) <$> close (with r) e
  Misused m -> (ProtocolMisuse m :) <$> close c InternalError
  where with r = touch sid 0 c { cRequests = M.insert sid r (cRequests c) }

-- | A stream that 'settle' is to look at, and the octets that it has moved.
touch :: Word64 -> Int -> Conn -> Conn
touch sid moved c = c { cTouched = M.insertWith (+) sid moved (cTouched c) }

-- | Nuisance budget spent; or the connection closed, when there is none left
-- (C10).
charged :: Word64 -> Conn -> Either (Conn, [Output]) Conn
charged n c = either (Left . close c) Right (spend n c)

-- = https://www.rfc-editor.org/rfc/rfc9114#section-10.5
-- # Implementations SHOULD track the use of these features and set limits on
-- # their use.
spend :: Word64 -> Conn -> Either ErrorCode Conn
spend n c
  | cBudget c < n * 1000000000 = Left ExcessiveLoad
  | otherwise = Right c { cBudget = cBudget c - n * 1000000000 }

-- | What the client did with a request costs it one of the budget.
fault :: Request -> Request
fault r = r { rCharges = rCharges r + 1 }

event :: Event -> Conn -> (Conn, [Output])
event e c = case e of
  Q.Opened (StreamId sid)
    | unidirectional sid -> (c { cUnis = M.insert sid (Untyped B.empty) (cUnis c) }, [])
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
    -- # Requests or pushes with the indicated identifier or greater are
    -- # rejected (Section 4.1.1) by the sender of the GOAWAY.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.1
    -- # The server SHOULD abort its response stream with the error code
    -- # H3_REQUEST_REJECTED.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
    -- # Upon sending a GOAWAY frame, the endpoint SHOULD explicitly cancel
    -- # (see Sections 4.1.1 and 7.2.3) any requests or pushes that have
    -- # identifiers greater than or equal to the one indicated, in order to
    -- # clean up transport state for the affected streams.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
    -- # The endpoint SHOULD continue to do so as more requests or pushes
    -- # arrive.
    | Draining limit _ _ <- cEnding c, sid >= limit ->
        -- which costs, once the client has that GOAWAY: a shutdown may last
        put sid (answered (cancel (ResetByServer RequestRejected) RequestRejected sid (if goAwayCame c then fault newRequest else newRequest))) opened
    | otherwise -> (touch sid 0 opened { cRequests = M.insert sid newRequest (cRequests c)
                                       , cHeads = M.insert sid (cNow c `addDuration` configHeadTimeout (cConfig c)) (cHeads c) }, [])
    where opened = c { cNext = max (cNext c) (sid + 4) }
  Q.Arrived (StreamId sid) bs fin
    | Just r <- M.lookup sid (cRequests c) ->
        let (c', outs) = put sid (arrived (cConfig c) sid bs fin r) (touch sid (B.length bs) c)
        in case rReading r of
             ReadingHead -> (foldl' (prioritised sid) c' [ requestControl h | NewRequest _ h <- outs ], outs)
             _ -> (c', outs)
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
    | otherwise -> (finished sid c, [])
  Q.PeerAllows Unidirectional n | n > 0, not (cOurControl c) -> map ToQuic <$> openControl c
  Q.PeerAllows _ _ -> (c, [])
  Q.Writable s@(StreamId sid) _
    | s == ourControl -> map ToQuic <$> sayControl B.empty c { cOurWaiting = False }
    | Just r <- M.lookup sid (cRequests c) ->
        put sid (Went r { rWaiting = False, rWrite = if rWrite r == Given then Answered else rWrite r }
                      [ Writable (StreamId sid) | rWrite r == Given ]) c
    | otherwise -> (c, [])
  Q.Acknowledged s@(StreamId sid) n
    | s == ourControl -> (c { cOurUnacked = cOurUnacked c - n }, [])
    | Just r <- M.lookup sid (cRequests c) -> (touch sid n c { cRequests = M.insert sid r { rUnacked = rUnacked r - n } (cRequests c) }, [])
    | M.member sid (cFinishing c) -> (touch sid n c, [])
    | otherwise -> (c, [])
  Q.Finished (StreamId sid)
    | Just r <- M.lookup sid (cRequests c) -> (touch sid 0 c { cRequests = M.insert sid r { rSending = Acked } (cRequests c) }, [])
    | otherwise -> (finished sid c, [])
  -- the last GOAWAY goes at the next 'TimedOut', which is due now. The
  -- owner gives it when it has told all that the datagram had: requests that
  -- came with the answer are served
  Q.ProbeCame n | n == 1, Pinging sent <- cEnding c -> (c { cEnding = Crossed sent }, [])
                | otherwise -> (c, [])

-- | A stream that was released, and of whose response nothing is left.
finished :: Word64 -> Conn -> Conn
finished sid c = c { cFinishing = M.delete sid (cFinishing c), cClocks = Clocks.forget (limits (cConfig c)) (cNow c) sid (cClocks c) }

-- | A connection error: whoever still waits on a stream hears of it.
close :: Conn -> ErrorCode -> (Conn, [Output])
close c e = ( c { cClosed = True, cUnis = M.empty, cRequests = M.empty, cFinishing = M.empty, cTouched = M.empty
                , cHeads = M.empty, cClocks = Clocks.newClocks, cSignals = Signals M.empty False False }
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
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
-- # Because some messages are large or unbounded, endpoints SHOULD begin
-- # processing partial HTTP messages once enough of the message has been
-- # received to make progress.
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
            in go r { rReader = reader, rOwed = rOwed r - n, rQueued = rQueued r + n, rWanting = False } (Content stream d' : said) rest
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
      | ReadingHead <- rReading r = after said (cancel (ResetByServer RequestIncomplete) RequestIncomplete sid (fault r))
      | maybe False (/= rReceived r) (rLength r) = after said (cancel ContentNotAsDeclared MessageError sid (fault r))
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
          -- one of nothing costs
          else Went (if n == 0 then fault r else r) { rReceived = received, rReader = pass n, rExpects = rExpects r && n == 0 } []
       | otherwise -> unexpected
  HEADERS -> case rReading r of
    ReadingHead
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.2.2
      -- # A
      -- # server that receives a larger header section than it is willing to
      -- # handle can send an HTTP 431 (Request Header Fields Too Large) status
      -- # code ([RFC6585]).
      | n > longest -> answered (answer tooLarge sid (fault r))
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
    cancelled why e = answered (cancel why e sid (fault r))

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
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
      -- # On a given stream, receipt of multiple requests or receipt of an
      -- # additional HTTP response following a final HTTP response MUST be
      -- # treated as malformed.
      Qpack.Fields fs -> case trailersFromFields fs of
        Left _ -> cancelled (ResetByServer MessageError) MessageError
        Right ts -> Went r { rReading = AfterTrailers ts } []
  where cancelled why e = answered (cancel why e sid (fault r))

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
    refuse status = answered (answer status sid (fault r))
    malformed = answered (cancel (ResetByServer MessageError) MessageError sid (fault r))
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
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-8
-- # Because new error codes can be defined without negotiation (see Section
-- # 9), use of an error code in an unexpected context or receipt of an
-- # unknown error code MUST be treated as equivalent to H3_NO_ERROR.
wasReset :: Word64 -> ErrorCode -> Request -> Outcome
wasReset sid e r0 = case rReading r of
  Dropped -> Went r []                            -- it is the answer to our stop
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.1
  -- # Servers MUST NOT use the H3_REQUEST_REJECTED error code for requests
  -- # that were partially or fully processed.
  ReadingHead -> answered (cancel (ResetByClient e) RequestRejected sid (fault r))
  _ | rSending r == Open -> answered (cancel (ResetByClient e) RequestCancelled sid (fault r))
    | otherwise -> answered (tell (ResetByClient e) sid (fst (dropped RequestCancelled sid r)))
  -- QUIC has given the credit back
  where r = r0 { rEnded = True, rOwed = 0, rQueued = 0 }

-- | The client's STOP_SENDING, upon which QUIC has reset our part.
wasStopped :: Word64 -> ErrorCode -> Request -> Outcome
wasStopped sid e r
  | rSending r == Broken = Went r []
  | otherwise = let (r', outs) = cancel (ResetByClient e) RequestCancelled sid (if rSending r == Open then fault r else r) in Went r' { rReset = Nothing } outs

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
respond h c sid r
  | rSending r /= Open = Went r []                -- the handler's answer crossed the abort
  | rResponse r /= Awaiting = Misused RespondTwice
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.2.2
  -- # An implementation that
  -- # has received this parameter SHOULD NOT send an HTTP message header
  -- # that exceeds the indicated size, as the peer will likely refuse to
  -- # process it.
  | tooLong c fields = Went (ownResponse InternalServerError r) [TooLargeForClient (StreamId sid)]
  | otherwise = Went (sends (headersFrame fields) r)
      { rResponse = if headerOnly then Complete else Sending (respLength h) 0
      -- only a 2xx makes a tunnel of it
      , rConnect = rConnect r && statusClass (respStatus h) == Successful
      , rUrgency = if server == noParams then rUrgency r else scheduled (uClient (rUrgency r)) server (rUrgency r) } []
  where
    -- = https://www.rfc-editor.org/rfc/rfc9218#section-8
    -- # An origin can use the Priority response header field to indicate its
    -- # view on how an HTTP response should be prioritized.
    --
    -- Its parameters over the client's (P4); the field is sent as it is
    server = case [ fieldValueBytes v | (n, v) <- fieldsToList (respFields h), fieldNameBytes n == "priority" ] of
      [] -> noParams
      ls -> fromMaybe noParams (parsePriorityParams ls)
    headerOnly = not (respHasContent h) || rIsHead r
    fields = responseToFields (respStatus h) (respFields h)
             ++ [("content-length", C.pack (show n)) | Just n <- [respLength h], respHasContent h]

-- | Larger than the client wants a field section.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.2
-- # An HTTP implementation MUST NOT send frames or requests that would be
-- # invalid based on its current understanding of the peer's settings.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.2
-- # Each endpoint SHOULD use these initial values to send messages before
-- # the peer's SETTINGS frame has arrived, as packets carrying the settings
-- # can be lost or delayed.
tooLong :: Conn -> [(ByteString, ByteString)] -> Bool
tooLong c fields = case peerMaxFieldSectionSize (cPeer c) of
  Nothing -> False
  Just most -> fromIntegral (sum [ B.length n + B.length v + 32 | (n, v) <- fields ]) > most

-- | Response content, as one DATA frame. What is more than the declared
-- length breaks the response off.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.1
-- # DATA frames MUST be associated with an HTTP request or response.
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
    | maybe False (/= written) declared -> abort sid r
    | tooLong c fields -> answered ((TooLargeForClient (StreamId sid) :) <$> cancel (ResetByServer RequestCancelled) RequestCancelled sid r)
    | otherwise -> Went (if null fields then r else sends (headersFrame fields) r) { rResponse = Complete } []
  where fields = trailersToFields ts

-- | The response is broken off, if it is not whole.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.1
-- # When a server abandons a response after partial processing, it SHOULD
-- # abort its response stream with the error code H3_REQUEST_CANCELLED.
abort :: Word64 -> Request -> Outcome
abort sid r
  | rSending r == Open = answered (cancel (ResetByServer RequestCancelled) RequestCancelled sid r)
  | otherwise = Went r []

-- | The handler read with nothing queued: a 100 (Continue) goes, if one is
-- owed and the response has not begun. Once it has, the client does not get
-- one, and is to send its content all the same, or to end the request: the
-- handler is held up (Fable's review, E1).
wantContent :: Request -> Outcome
wantContent r
  | rExpects r, rResponse r == Awaiting = Went (sends (headersFrame [(":status", "100")]) r) { rExpects = False, rWanting = True } []
  | otherwise = Went r { rWanting = rQueued r == 0 } []

-- | The handler took content: the client may send as much again.
consumed :: Word64 -> Int -> Request -> Outcome
consumed sid n r = case rReading r of
  Dropped -> Went r []                            -- its credit came back then
  _ | n < 0 || n > rQueued r -> Misused ConsumedMoreThanQueued
    | otherwise -> Went r { rQueued = rQueued r - n } [ ToQuic (Q.Consumed (StreamId sid) n) | n > 0 ]

-- | The handler returned. Without a response, it failed: a 500; within
-- one, that is broken off. What is left of the request nobody will read.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.1
-- # When possible, it is RECOMMENDED that servers send an HTTP response with
-- # an appropriate status code rather than cancelling a request it has
-- # already begun processing.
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
settle :: Word64 -> Int -> Conn -> (Conn, [Action])
settle sid moved c0 = case M.lookup sid (cRequests c0) of
  Nothing -> case M.lookup sid (cFinishing c0) of
    Just u -> let (u', says) = urged stream u in (clock True True c0 { cFinishing = M.insert sid u' (cFinishing c0) }, says)
    Nothing -> (c0, [])
  Just r0
    | released ->
        let c2 = headDone c1 { cRequests = M.delete sid (cRequests c1), cReleased = cReleased c1 + 1 }
        in ( if rSending r1 == EndGiven then clock True True c2 { cFinishing = M.insert sid (rUrgency r1) (cFinishing c2) }
             else finished sid c2
           , said ++ [Q.Release stream] )
    | otherwise ->
        let c2 = c1 { cRequests = M.insert sid r1 { rReset = Nothing, rStop = Nothing } (cRequests c1) }
        in (clock (heldUp r1) False (case rReading r1 of { ReadingHead -> c2; _ -> headDone c2 }), said)
    where
      (u0, urgency) = if rSending r0 == Broken then (rUrgency r0, []) else urged stream (rUrgency r0)
      (r1, sent) = (urgency ++) <$> sendOut stream r0 { rUrgency = u0 }
      (c1, stops) = case rStop r1 of
        Nothing -> (c0, [])
        Just e -> let (e', c') = spoken e c0 in (c', [Q.Stop stream (code e')])
      said = sent ++ [ Q.Reset stream (code e) | Just e <- [rReset r1] ] ++ stops
      released = (rHandler r1 == NoHandler || rHandler r1 == Returned) && rSending r1 /= Open
  where
    stream = StreamId sid
    clock isHeld joint c = c { cClocks = Clocks.change (limits (cConfig c)) (cNow c) sid (Change isHeld joint moved) (cClocks c) }
    -- its head is whole, or will not come
    headDone c = c { cHeads = M.delete sid (cHeads c), cSignals = (cSignals c) { gUpdates = M.delete sid (gUpdates (cSignals c)) } }

-- | Whether the client holds the stream up: it has not acknowledged all that
-- we have for it, or the handler waits for content. A handler that computes is not timed.
heldUp :: Request -> Bool
heldUp r = rSending r /= Broken && (owes || wants)
  where
    owes = not (Seq.null (rOut r)) || rUnacked r > 0 || rSending r == EndGiven
    wants = rWanting r && case rReading r of
      ReadingContent -> True
      AfterTrailers _ -> True
      _ -> False

-- | The next octets for QUIC, unless it has yet to answer for the last.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
-- # After sending a final response, the server MUST close the stream for
-- # sending.
sendOut :: StreamId -> Request -> (Request, [Action])
sendOut stream r
  | rSending r /= Open || rWaiting r || (Seq.null (rOut r) && not ended) = (r, [])
  | otherwise =
      ( r { rOut = rest, rOutLength = rOutLength r - n, rWaiting = not fin, rUnacked = rUnacked r + n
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
-- Priorities (RFC 9218)
------------------------------------------------------------------------------

-- | The client's priority and the server's parameters over it (P4).
scheduled :: Priority -> PriorityParams -> Urgency -> Urgency
scheduled client server u = u { uScheduled = applyParams server client, uClient = client, uServer = server }

-- | What QUIC has to hear of a stream's priority.
--
-- = https://www.rfc-editor.org/rfc/rfc9218#section-10
-- # It is RECOMMENDED that, when possible, servers respect the incremental
-- # parameter (Section 4.2).
urged :: StreamId -> Urgency -> (Urgency, [Action])
urged stream u
  | uScheduled u == uTold u = (u, [])
  | otherwise = (u { uTold = uScheduled u }, [Q.Prioritise stream (uScheduled u)])

-- | The priority of a request whose head has come, as HTTP/2's core has it.
prioritised :: Word64 -> Conn -> RequestControl -> Conn
prioritised sid c rc = c
  { cRequests = M.adjust (\r -> r { rUrgency = scheduled priority noParams (rUrgency r) }) sid (cRequests c)
  , cSignals = g { gSignalled = signalled, gProxied = proxied } }
  where
    g = cSignals c
    fields = [ (fieldNameBytes n, fieldValueBytes v) | (n, v) <- fieldsToList (controlFields rc) ]
    -- = https://www.rfc-editor.org/rfc/rfc9218#section-13.2
    -- # Backend
    -- # servers SHOULD only schedule based on client priority information
    -- # where that information can be scoped to individual end clients.
    --
    -- Once a request says it came through a proxy, which multiplexes many
    -- clients, their priority fields are ignored (P10)
    proxied = gProxied g || any ((`elem` ["via", "forwarded", "x-forwarded-for"]) . fst) fields
    update = M.lookup sid (gUpdates g)
    asked = case [ v | ("priority", v) <- fields ] of
      [] -> Nothing
      ls | proxied -> Nothing
         | otherwise -> parsePriorityParams ls
    signalled = gSignalled g || isJust asked || isJust update
    -- = https://www.rfc-editor.org/rfc/rfc9218#section-7
    -- # To solve this condition, for the purposes of scheduling,
    -- # the most recently received PRIORITY_UPDATE frame can be considered as
    -- # the most up-to-date information that overrides any other signal.
    priority = case (update, asked) of
      (Just u, _) -> applyParams u defaultPriority
      (_, Just a) -> applyParams a defaultPriority
      -- no signal on the connection yet: incremental, so that a client that
      -- sends none has its responses side by side (P9)
      _ | signalled -> defaultPriority
        | otherwise -> fromJust (mkPriority 3 True)

-- | A PRIORITY_UPDATE for a request stream. One for a stream whose head is
-- not whole is kept until it is, the latest for each (P5).
--
-- = https://www.rfc-editor.org/rfc/rfc9218#section-7
-- # Servers SHOULD buffer the most recently received PRIORITY_UPDATE
-- # frame and apply it once the referenced stream is opened.
priorityUpdate :: Word64 -> ByteString -> Conn -> Either ErrorCode Conn
priorityUpdate sid value c
  -- = https://www.rfc-editor.org/rfc/rfc9218#section-7.2
  -- # The
  -- # stream ID MUST be within the client-initiated bidirectional stream
  -- # limit.  If a server receives a PRIORITY_UPDATE (type=0xF0700) with a
  -- # stream ID that is beyond the stream limits, this SHOULD be treated as
  -- # a connection error of type H3_ID_ERROR.
  --
  -- QUIC lets the client open one more for each that is over, which is
  -- after its release: this is never less than it allows.
  | sid `div` 4 >= configMaxRequestStreams (cConfig c) + cReleased c = Left IdError
  | otherwise = case parsePriorityParams [value] of
      -- = https://www.rfc-editor.org/rfc/rfc9218#section-7
      -- # Failure to parse the
      -- # Priority Field Value MAY be treated as a connection error.
      --
      -- Not taken (P5): it is ignored, and costs
      Nothing -> spend 1 c
      Just params
        | sid >= cNext c || M.member sid (cHeads c) ->
            if M.lookup sid (gUpdates g) == Just params then spend 1 c
            else Right c { cSignals = g { gUpdates = M.insert sid params (gUpdates g), gSignalled = True } }
        | Just r <- M.lookup sid (cRequests c), rSending r /= Broken, rSending r /= Acked ->
            anew (rUrgency r) (\u -> signalled { cRequests = M.insert sid r { rUrgency = u } (cRequests c) })
        | Just u0 <- M.lookup sid (cFinishing c) -> anew u0 (\u -> signalled { cFinishing = M.insert sid u (cFinishing c) })
        -- nothing more will be sent
        | otherwise -> spend 1 c
        where
          client = applyParams params defaultPriority
          anew u f | client == uClient u = spend 1 signalled
                   | otherwise = Right (touch sid 0 (f (scheduled client (uServer u) u)))
  where
    g = cSignals c
    signalled = c { cSignals = g { gSignalled = True } }

------------------------------------------------------------------------------
-- Shutdown, and time
------------------------------------------------------------------------------

-- | Graceful shutdown: a GOAWAY that refuses nothing yet, and a PING; when
-- that is answered, or its time is up, the GOAWAY that does ('drain').
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
-- # An endpoint that is attempting to gracefully shut down a connection
-- # can send a GOAWAY frame with a value set to the maximum possible value
-- # (2^62-4 for servers, 2^62-1 for clients).  This ensures that the peer
-- # stops creating new requests or pushes.  After allowing time for any
-- # in-flight requests or pushes to arrive, the endpoint can send another
-- # GOAWAY frame indicating which requests or pushes it might accept
-- # before the end of the connection.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-3.3
-- # When either endpoint chooses to close the HTTP/3 connection, the
-- # terminating endpoint SHOULD first send a GOAWAY frame (Section 5.2) so
-- # that both endpoints can reliably determine whether previously sent
-- # frames have been processed and gracefully complete or terminate any
-- # necessary remaining tasks.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
-- # Servers SHOULD send a GOAWAY frame when the closing of a connection is
-- # known in advance, even if the advance notice is small, so that the
-- # remote peer can know whether or not a request has been partially
-- # processed.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-5.1
-- # Servers SHOULD NOT actively keep connections open.
shutdown :: Conn -> (Conn, [Output])
shutdown c = case cEnding c of
  Serving -> (\outs -> map ToQuic (outs ++ [Q.Ping 1])) <$> sayControl (goAwayFrame 0x3ffffffffffffffc) c { cEnding = Pinging (cNow c) }
  _ -> (c, [])

-- | The last GOAWAY, with the first stream that the client has not opened;
-- the PING was sent then. What it is given to arrive, when no request is
-- left, is four times what the PING took, and a second at least.
drain :: Time -> Conn -> (Conn, [Output])
drain sent c = map ToQuic <$> sayControl (goAwayFrame (cNext c)) c { cEnding = Draining (cNext c) (Duration (max 1000000000 (4 * took))) Nothing }
  where Duration took = cNow c `since` sent

-- | The end of every step: a client that said GOAWAY and has no requests
-- left is done with the connection; and a shutdown closes it once no request
-- is left and the client has our GOAWAY, or its time is up. Closing drops
-- what QUIC has not sent, and a client that has not heard which requests
-- were refused cannot tell that they may be sent again.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
-- # An endpoint that completes a graceful shutdown SHOULD use the
-- # H3_NO_ERROR error code when closing the connection.
windUp :: Conn -> (Conn, [Output])
windUp c = case cEnding c of
  Serving | isJust (cPeerGoAway c), idle -> shutdown c
  Draining limit wait from
    | not idle -> (if isJust from then c { cEnding = Draining limit wait Nothing } else c, [])
    | goAwayCame c || maybe False (\t -> t `addDuration` wait <= cNow c) from -> let (e, c') = spoken NoError c in close c' e
    | otherwise -> (if isJust from then c else c { cEnding = Draining limit wait (Just (cNow c)) }, [])
  _ -> (c, [])
  where
    idle = M.null (cRequests c) && M.null (cFinishing c)

-- | The client has all that we said on our control stream. What is kept may
-- be waiting for the stream to be allowed.
goAwayCame :: Conn -> Bool
goAwayCame c = B.null (cOurKept c) && cOurUnacked c == 0

-- | When 'TimedOut' is next to be given. It may come to nothing then, as
-- what has moved since puts a stream's time off without a word; and a
-- shutdown's close may come at any step.
nextDeadline :: Conn -> Maybe Time
nextDeadline c
  | null ts = Nothing
  | otherwise = Just $! minimum ts
  where
    ts = [ t | not (cClosed c), Just t <- [snd <$> M.lookupMin (cHeads c), Clocks.deadline (limits (cConfig c)) (cClocks c), ending] ]
    ending = case cEnding c of
      Pinging sent -> Just (sent `addDuration` configPingTimeout (cConfig c))
      Crossed _ -> Just (cNow c)
      Draining _ wait (Just t) -> Just (t `addDuration` wait)
      _ -> Nothing

timedOut :: Conn -> (Conn, [Output])
timedOut c0 = (c3, concat heads ++ pinged ++ concat slow)
  where
    now = cNow c0
    -- the streams in the order that they were opened in, which is that of
    -- their times
    (c1, heads) = mapAccumL (\c sid -> over (ResetByServer RequestRejected) RequestRejected sid c) c0 [ sid | (sid, _) <- takeWhile ((<= now) . snd) (M.toAscList (cHeads c0)) ]
    (c2, pinged) = case cEnding c1 of
      Pinging sent | sent `addDuration` configPingTimeout (cConfig c1) <= now -> drain sent c1
      Crossed sent -> drain sent c1
      _ -> (c1, [])
    (sids, clocks) = Clocks.expire (limits (cConfig c2)) now (cClocks c2)
    (c3, slow) = mapAccumL (\c sid -> over StreamTimedOut RequestCancelled sid c) c2 { cClocks = clocks } sids
    -- a stream's time is up, which costs the client nothing else
    over why e sid c
      | Just r <- M.lookup sid (cRequests c) = put sid (answered (cancel why e sid r)) c
      | otherwise = (finished sid c, [ ToQuic (Q.Reset (StreamId sid) (code e)) | M.member sid (cFinishing c) ])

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
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-3.2
-- # After the QUIC connection is established, a SETTINGS frame MUST be sent
-- # by each endpoint as the initial frame of their respective HTTP control
-- # stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4
-- # A SETTINGS frame MUST be sent as the first frame of each control stream
-- # (see Section 6.2.1) by each peer, and it MUST NOT be sent subsequently.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4
-- # SETTINGS frames MUST NOT be sent on any stream other than the control
-- # stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.2
-- # The server MUST include all settings that differ from their default
-- # values.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
-- # Endpoints SHOULD create the HTTP control stream as well as the
-- # unidirectional streams required by mandatory extensions (such as the
-- # QPACK encoder and decoder streams) first, and then create additional
-- # streams as allowed by their peer.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
-- # However, stream types that could modify the state or semantics of
-- # existing protocol components, including QPACK or other extensions, MUST
-- # NOT be sent until the peer is known to support them.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-9
-- # Extensions that could change the semantics of existing protocol
-- # components MUST be negotiated before being used.
--
-- = https://www.rfc-editor.org/rfc/rfc9204#section-4.2
-- # Each endpoint MUST initiate, at most, one encoder stream and, at most,
-- # one decoder stream.
openControl :: Conn -> (Conn, [Action])
openControl c0 = (c2 { cOurControl = True, cOurWaiting = True, cOurKept = B.empty, cOurUnacked = B.length said }, [Q.Send ourControl [said] False, Q.Prioritise ourControl first])
  where
    said = B.cons 0x00 (settingsFrame settings) <> cOurKept c0
    (r1, c1) = random c0
    (r2, c2) = random c1
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.1
    -- # Endpoints SHOULD include at least one such setting in their
    -- # SETTINGS frame.
    --
    -- QPACK's two settings are 0, which is their default.
    settings = [ (maxFieldSectionSize, fromIntegral (configMaxFieldSectionSize (cConfig c0)))
               , (reserved r1, r2 .&. 0x3fffffff) ]

-- | Said on our control stream, now or when it is open and QUIC has answered
-- for what was said before.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.1
-- # The sender MUST NOT close the control stream, and the receiver MUST NOT
-- # request that the sender close the control stream.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.7
-- # A server MUST NOT send a MAX_PUSH_ID frame.
--
-- = https://www.rfc-editor.org/rfc/rfc9218#section-7.2
-- # Servers MUST NOT send PRIORITY_UPDATE frames of either type.
--
-- All that its callers say is GOAWAY; SETTINGS are 'openControl''s.
sayControl :: ByteString -> Conn -> (Conn, [Action])
sayControl bs c
  | B.null kept || not (cOurControl c) || cOurWaiting c = (c { cOurKept = kept }, [])
  | otherwise = (c { cOurWaiting = True, cOurKept = B.empty, cOurUnacked = cOurUnacked c + B.length kept }, [Q.Send ourControl [kept] False])
  where kept = cOurKept c <> bs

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
  Untyped _ -> spend 1 c { cUnis = M.delete sid (cUnis c) }
  _ -> Left ClosedCriticalStream

-- | Read on. Nothing for a stream of a type that we do not know.
uniRead :: ByteString -> Uni -> Conn -> Either ErrorCode (Conn, Maybe Uni)
uniRead bs u c = case u of
  Untyped before ->
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
    -- # As certain stream types can affect connection state, a recipient
    -- # SHOULD NOT discard data from incoming unidirectional streams prior
    -- # to reading the stream type.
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
    -- = https://www.rfc-editor.org/rfc/rfc9204#section-2.2.3
    -- # If the decoder encounters a reference in an encoder instruction to a
    -- # dynamic table entry that has already been evicted, it MUST treat
    -- # this as a connection error of type QPACK_ENCODER_STREAM_ERROR.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9204#section-3.1
    -- # If this index is received on the encoder stream, this MUST be
    -- # treated as a connection error of type QPACK_ENCODER_STREAM_ERROR.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9204#section-3.2.2
    -- # It is an error if the encoder attempts to add an entry that is
    -- # larger than the dynamic table capacity; the decoder MUST treat this
    -- # as a connection error of type QPACK_ENCODER_STREAM_ERROR.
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
  --
  -- = https://www.rfc-editor.org/rfc/rfc9204#section-4.2
  -- # The sender MUST NOT close either of these streams, and the receiver
  -- # MUST NOT request that the sender close either of these streams.
  0x02 -> once [ () | EncoderStream <- open ] EncoderStream
  0x03 -> once [ () | DecoderStream _ <- open ] (DecoderStream Between)
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2.3
  -- # Endpoints MUST NOT consider these streams to have any meaning upon
  -- # receipt.
  --
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-6.2
  -- # The recipient MUST NOT consider unknown stream types to be a
  -- # connection error of any kind.
  --
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-9
  -- # Implementations MUST discard data or abort reading on unidirectional
  -- # streams that have unknown or unsupported types.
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
  --
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-9
  -- # However, where a known frame type is required to be in a specific
  -- # location, such as the SETTINGS frame as the first frame of the control
  -- # stream (see Section 6.2.1), an unknown frame type does not satisfy
  -- # that requirement and SHOULD be treated as an error.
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
        --
        -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.8
        -- # Endpoints MUST NOT consider these frames to have any meaning
        -- # upon receipt.
        | otherwise -> Right (skip n)
  where upTo most e = if n > most then Left e else Right (keep n)

controlPayload :: FrameType -> ByteString -> Conn -> Either ErrorCode Conn
controlPayload ty payload c = case ty of
  SETTINGS -> case readSettings payload of
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4
    -- # An implementation MUST ignore any parameter with an identifier it
    -- # does not understand.
    --
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.1
    -- # Endpoints MUST NOT consider such settings to have any meaning upon
    -- # receipt.
    Right settings -> Right c { cPeer = PeerSettings (lookup maxFieldSectionSize settings) }
    Left SettingsCut -> Left FrameError
    Left _ -> Left SettingsError
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
  -- # Like the server,
  -- # the client MAY send subsequent GOAWAY frames so long as the specified
  -- # push ID is no greater than any previously sent value.
  GOAWAY -> do
    -- = https://www.rfc-editor.org/rfc/rfc9114#section-5.2
    -- # Receiving a GOAWAY containing a larger identifier than previously
    -- # received MUST be treated as a connection error of type H3_ID_ERROR.
    pushId <- identifier
    if maybe False (pushId >) (cPeerGoAway c) then Left IdError
      -- the same again costs
      else if cPeerGoAway c == Just pushId then spend 1 c else Right c { cPeerGoAway = Just pushId }
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.7
  -- # A MAX_PUSH_ID frame cannot reduce the maximum push
  -- # ID; receipt of a MAX_PUSH_ID frame that contains a smaller value than
  -- # previously received MUST be treated as a connection error of type
  -- # H3_ID_ERROR.
  MAX_PUSH_ID -> do
    pushId <- identifier
    if maybe False (pushId <) (cMaxPushId c) then Left IdError
      else if cMaxPushId c == Just pushId then spend 1 c else Right c { cMaxPushId = Just pushId }
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.3
  -- # If a server receives a CANCEL_PUSH frame for a push
  -- # ID that has not yet been mentioned by a PUSH_PROMISE frame, this MUST
  -- # be treated as a connection error of type H3_ID_ERROR.
  --
  -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.3
  -- # If a CANCEL_PUSH frame is received that references a push ID greater
  -- # than currently allowed on the connection, this MUST be treated as a
  -- # connection error of type H3_ID_ERROR.
  CANCEL_PUSH -> identifier >> Left IdError
  -- = https://www.rfc-editor.org/rfc/rfc9218#section-7.2
  -- # If a server receives a PRIORITY_UPDATE
  -- # (type=0xF0700) for a stream ID that is not a request stream, this
  -- # MUST be treated as a connection error of type H3_ID_ERROR.
  PRIORITY_UPDATE_REQUEST -> case readPriorityUpdate payload of
    Nothing -> Left FrameError
    Just (sid, value) | sid .&. 3 == 0 -> priorityUpdate sid value c
                      | otherwise -> Left IdError
  _ -> Right c
  where identifier = maybe (Left FrameError) Right (readId payload)
