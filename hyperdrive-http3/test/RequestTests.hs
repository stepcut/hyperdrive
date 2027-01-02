{-# LANGUAGE OverloadedStrings, PatternSynonyms #-}
-- | The HTTP/3 core (docs/quic-design.md, step 7): part 7c-ii, requests
-- and their responses, on the real QUIC core.
-- Its ways to say things are 'TimeTests'' too.
module RequestTests
  ( requestTests
  , Heard(..), Part(..), Seen(..)
  , after, body, fieldsOf, fine, frame, get', grease, headers, hears, ok, post, sees, small
  ) where

import Below
import Control.Exception (evaluate)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (nub, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust)
import Data.Word (Word64)
import Hyperdrive.HTTP3.Connection
import Hyperdrive.HTTP3.Error
import Hyperdrive.HTTP3.Frame
import Hyperdrive.HTTP3.Slice (bufferLength)
import Hyperdrive.QPACK.Decode (Section(..), decodeSection)
import Hyperdrive.QPACK.Encode (encodeSection)
import qualified Hyperdrive.QUIC.Application as Q
import Hyperdrive.QUIC.Application (StreamId(..))
import qualified Hyperdrive.QUIC.Frame as F
import Hyperdrive.QUIC.Frame (Frame(Ping))
import Hyperdrive.QUIC.Time (Time(..))
import Hyperdrive.QUIC.Varint
import Hyperdrive.Semantics.ControlData (RequestControl(..))
import Hyperdrive.Semantics.Field hiding (Fields)
import qualified Hyperdrive.Semantics.Field as F
import Hyperdrive.Semantics.Status (mkStatus)
import Hyperdrive.Semantics.Target (TargetContext(..))
import Hyperdrive.Semantics.URI (parseAuthority)
import Test.QuickCheck
import Test.Tasty hiding (after)
import Test.Tasty.QuickCheck (testProperty)
import Thunks (octetsKept, thunkPathsForcing)

requestTests :: TestTree
requestTests = testGroup "The connection: requests and responses (step 7, 7c-ii)"
  [ testProperty "what becomes of a request, at every cut" $ once requests
  , testProperty "any frames on a request stream, cut anywhere, against Section 4.1 told again" sequences
  , testProperty "what goes out for a response" $ once responses
  , testProperty "a 100 (Continue), once, when it is wanted" $ once continues
  , testProperty "a response no longer than the client wants" $ once clientsLimit
  , testProperty "the order of what QUIC is told" $ once order
  , testProperty "the client breaks off: each way, at each point" $ once breaks
  , testProperty "a large write goes in pieces, and others have their turn" $ once largeWrite
  , testProperty "each write is answered once" $ once answers
  , testProperty "misuses" $ once misused
  , testProperty "the credit for all that came goes back, however the request ended" $ once credit
  , testProperty "heads that are not whole keep their credit" $ once heads
  , testProperty "a client's events in one step are as in one each" together
  , testProperty "an authority is the request's own" $ once authority
  , testProperty "trailers that end past a piece" $ once longTrailers
  , testProperty "any client with any handlers: no misuse, and nothing is left" anyone
  , testProperty "what is kept holds no larger buffer and no thunk" $ once kept
  , testProperty "H3_NO_ERROR is now and then another code" $ once reservedCodes
  ]

------------------------------------------------------------------------------
-- Saying things
------------------------------------------------------------------------------

frame :: FrameType -> ByteString -> ByteString
frame ty payload = frameHeader ty (B.length payload) <> payload

grease :: FrameType
grease = FrameType (0x1f * 7 + 0x21)

headers :: [(ByteString, ByteString)] -> ByteString
headers = frame HEADERS . encodeSection

body :: Int -> ByteString
body n = frame DATA (B.replicate n 0x61)

get', post :: [(ByteString, ByteString)]
get' = [(":method", "GET"), (":scheme", "https"), (":authority", "a.example"), (":path", "/x")]
post = [(":method", "POST"), (":scheme", "https"), (":authority", "a.example"), (":path", "/x")]

fieldsOf :: [(ByteString, ByteString)] -> F.Fields
fieldsOf fs = fieldsFromList [ (fromJust (mkFieldName n), either (error . show) id (mkFieldValue v)) | (n, v) <- fs ]

-- | With content, and of no length said.
ok :: ResponseHead
ok = ResponseHead (fromJust (mkStatus 200)) emptyFields True Nothing

small :: Word64 -> [Input]
small n = [Respond sid ok, WriteBody sid "hello", EndBody sid emptyFields, HandlerDone sid] where sid = StreamId n

-- | What handlers heard of a stream: adjacent content is joined, as how it was
-- cut is not theirs to know.
data Heard = Began ByteString Bool | Got ByteString | Over [(ByteString, ByteString)] | Aborted AbortReason | MayWrite | Wrong Misuse
  deriving (Eq, Show)

hears :: Word64 -> World -> [Heard]
hears n w = joined (concatMap one (heard w))
  where
    one o = case o of
      NewRequest s h | s == StreamId n -> [Began (C.pack (show (controlMethod (requestControl h)))) (requestHasContent h)]
      Content s d | s == StreamId n -> [Got d]
      RequestEnd s ts | s == StreamId n -> [Over (listed ts)]
      RequestAborted s r | s == StreamId n -> [Aborted r]
      Writable s | s == StreamId n -> [MayWrite]
      ProtocolMisuse m -> [Wrong m]
      _ -> []
    joined (Got a : Got b : more) = joined (Got (a <> b) : more)
    joined (x : more) = x : joined more
    joined [] = []

listed :: F.Fields -> [(ByteString, ByteString)]
listed ts = [ (fieldNameBytes k, fieldValueBytes v) | (k, v) <- fieldsToList ts ]

-- | What the client was sent on a stream: its frames, whether it ended, and
-- the codes of a reset and a stop.
data Seen = Seen [Part] Bool [Word64] [Word64] deriving (Eq, Show)
data Part = Headers [(ByteString, ByteString)] | Data ByteString | Cut' | Other deriving (Eq, Show)

sees :: Word64 -> World -> Seen
sees n w = Seen (parts (octetsSent n w)) (ended n w) [ e | (s, e) <- resets w, s == n ] [ e | (s, e) <- stops w, s == n ]
  where
    parts bs | B.null bs = []
             | otherwise = case readFrame newReader bs of
                 Header ty len rest | fromIntegral len <= B.length rest ->
                   let (p, more) = B.splitAt (fromIntegral len) rest in part ty p : parts more
                 _ -> [Cut']
    part ty p | ty == DATA = Data p
              | ty == HEADERS, Right (Fields fs) <- decodeSection maxBound maxBound p = Headers fs
              | otherwise = Other

status :: ByteString -> Part
status s = Headers [(":status", s), ("content-length", "0")]

fine :: World -> Property
fine w = counterexample "QUIC's misuse" (misuses w === []) .&&. counterexample "ours" ([ m | ProtocolMisuse m <- heard w ] === [])

-- | Nothing is left of any request stream once the client has acknowledged
-- all, and each was released once.
gone :: World -> Property
gone w = counterexample "left" $ streamsKept (wHttp (drive w)) === (0, 0)

after :: [Sent] -> World
after = foldl' (flip (send 0)) (start 3)

-- | The client acknowledges this many times: some of a long response is sent,
-- and not all.
rounds :: Int -> World -> World
rounds n w = iterate (frames [Ping]) w !! n

codeOf :: ErrorCode -> Word64
codeOf (ErrorCode e) = e

------------------------------------------------------------------------------
-- What the client sends
------------------------------------------------------------------------------

-- | What is sent, and then: what the handler hears and the client sees, or the
-- error that closes the connection. The handler does nothing.
requests :: Property
requests = conjoin $
  [ counterexample (why ++ ": " ++ show cut) $
      let w = after cut in case expected of
        Right (h, s) -> outcome w === Going .&&. sees 0 w === s .&&. hears 0 w === h .&&. fine w
        Left e -> outcome w === ClosedWith e .&&. fine w
                  .&&. counterexample "a handler that runs hears of the end"
                       ([ () | Began _ _ <- hears 0 w ] === [ () | Aborted ConnectionEnded <- hears 0 w ])
  | (why, sent, expected) <- rows, cut <- cuts sent ]
  where
    silent = Seen [] False [] []
    served hs = Right (hs, silent)
    broken e hs = Right (hs, Seen [] False [codeOf e] [codeOf e])   -- reset, and stopped
    reset e hs = Right (hs, Seen [] False [codeOf e] [])            -- the client had ended
    answered s ended' = Right ([], Seen [status s] True [] [ 0x100 | not ended' ])
    began = Began "Method \"POST\"" True
    p = headers post
    with n = headers (post ++ [("content-length", C.pack (show (n :: Int)))])
    rows =
      [ ("a GET", [Last (headers get')], Right ([Began "Method \"GET\"" False], silent))
      , ("its end later", [Octets (headers get'), End], served [Began "Method \"GET\"" True, Over []])
      , ("content", [Last (p <> body 5 <> body 2)], served [began, Got "aaaaaaa", Over []])
      , ("content and trailers", [Last (p <> body 5 <> headers [("x", "y")])], served [began, Got "aaaaa", Over [("x", "y")]])
      , ("trailers alone", [Last (p <> headers [("x", "y")])], served [began, Over [("x", "y")]])
      , ("empty frames of content", [Last (p <> body 0 <> body 3 <> body 0)], served [began, Got "aaa", Over []])
      , ("unknown frames everywhere", [Last (frame grease "ab" <> p <> frame grease "" <> body 1 <> frame grease "c" <> headers [("x", "y")] <> frame grease "d")]
        , served [began, Got "a", Over [("x", "y")]])
      -- the order of frames (Section 4.1)
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
      -- # Receipt of an invalid sequence of frames MUST be treated as a
      -- # connection error of type H3_FRAME_UNEXPECTED.
      , ("content first", [Octets (body 1)], Left FrameUnexpected)
      , ("HEADERS after the trailers", [Octets (p <> headers [("x", "y")] <> headers [("x", "y")])], Left FrameUnexpected)
      , ("DATA after the trailers", [Octets (p <> headers [("x", "y")] <> body 1)], Left FrameUnexpected) ] ++
      concat [ [ (show ty ++ " first", [Octets (frame ty "")], Left FrameUnexpected)
               -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4
               -- # If an endpoint receives a SETTINGS frame on a different
               -- # stream, the endpoint MUST respond with a connection error
               -- # of type H3_FRAME_UNEXPECTED.
               --
               -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.3
               -- # Receiving a CANCEL_PUSH frame on a stream other than the
               -- # control stream MUST be treated as a connection error of
               -- # type H3_FRAME_UNEXPECTED.
               --
               -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.7
               -- # Receipt of a MAX_PUSH_ID frame on any other stream MUST
               -- # be treated as a connection error of type
               -- # H3_FRAME_UNEXPECTED.
               --
               -- = https://www.rfc-editor.org/rfc/rfc9218#section-7.2
               -- # Receiving a PRIORITY_UPDATE frame on a stream other than
               -- # the client control stream MUST be treated as a connection
               -- # error of type H3_FRAME_UNEXPECTED.
               , (show ty ++ " after the head", [Octets (p <> frame ty "")], Left FrameUnexpected) ]
             | ty <- [SETTINGS, CANCEL_PUSH, PUSH_PROMISE, GOAWAY, MAX_PUSH_ID, PRIORITY_UPDATE_REQUEST, PRIORITY_UPDATE_PUSH]
                     ++ map FrameType [0x02, 0x06, 0x08, 0x09] ] ++
      -- ends (Sections 4.1 and 7.1)
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
      -- # If a client-initiated stream terminates without enough of the HTTP
      -- # message to provide a complete response, the server SHOULD abort
      -- # its response stream with the error code H3_REQUEST_INCOMPLETE.
      [ ("no frame at all", [End], reset RequestIncomplete [])
      , ("only an unknown one", [Last (frame grease "ab")], reset RequestIncomplete [])
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.1
      -- # When a stream terminates cleanly, if the last frame on the stream
      -- # was truncated, this MUST be treated as a connection error of type
      -- # H3_FRAME_ERROR.
      , ("the end in a frame's header", [Octets (p <> "\x00"), End], Left FrameError)
      , ("in an unknown frame", [Octets (p <> frameHeader grease 3 <> "ab"), End], Left FrameError)
      , ("in the head", [Octets (B.init p), End], Left FrameError)
      , ("in content", [Octets (p <> B.init (body 4)), End], Left FrameError)
      , ("in the trailers", [Octets (p <> B.init (headers [("x", "y")])), End], Left FrameError)
      , ("before a payload", [Octets (p <> frameHeader DATA 3), End], Left FrameError)
      -- content-length
      , ("as long as it says", [Last (with 7 <> body 5 <> body 2)], served [began, Got "aaaaaaa", Over []])
      , ("nothing, as it says", [Octets (with 0), End], served [began, Over []])
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
      -- # Because some messages are large or unbounded, endpoints SHOULD
      -- # begin processing partial HTTP messages once enough of the message
      -- # has been received to make progress.
      , ("longer", [Octets (with 7 <> body 5), Octets (frameHeader DATA 3)], broken MessageError [began, Got "aaaaa", Aborted ContentNotAsDeclared])
      , ("shorter", [Octets (with 7 <> body 5), End], reset MessageError [began, Got "aaaaa", Aborted ContentNotAsDeclared])
      , ("shorter, with trailers", [Octets (with 7 <> body 5 <> headers [("x", "y")]), End], reset MessageError [began, Got "aaaaa", Aborted ContentNotAsDeclared])
      -- CONNECT
      , ("a tunnel's octets", [Octets (headers [(":method", "CONNECT"), (":authority", "a.example:443")] <> body 3)], served [Began "Method \"CONNECT\"" True, Got "aaa"])
      , ("its trailers, before there is a tunnel", [Octets (headers [(":method", "CONNECT"), (":authority", "a.example:443")] <> headers [("x", "y")])], served [Began "Method \"CONNECT\"" True])
      , ("a length, and the end with the head", [Last (with 7)], reset MessageError [])
      -- refused
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
      -- # The error code H3_NO_ERROR SHOULD be used when requesting that the
      -- # client stop sending on the request stream.
      , ("an expectation that we do not know", [Octets (headers (post ++ [("expect", "x")]))], answered "417" False)
      , ("it does not depend on case", [Octets (headers (post ++ [("expect", "100-Continue")]))], served [began])
      , ("two hosts", [Octets (headers (post ++ [("host", "a.example"), ("host", "a.example")]))], answered "400" False)
      , ("too many fields", [Octets (headers (post ++ replicate 97 ("x", "y")))], answered "431" False)
      , ("as many as may be", [Octets (headers (post ++ replicate 96 ("x", "y")))], served [began])
      -- malformed
      --
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.2
      -- # Malformed requests or responses that are detected MUST be treated
      -- # as a stream error of type H3_MESSAGE_ERROR.
      , ("no path", [Octets (headers (take 3 post))], broken MessageError [])
      , ("an upper-case name", [Octets (headers (post ++ [("X", "y")]))], broken MessageError [])
      , ("a field of a connection", [Octets (headers (post ++ [("connection", "close")]))], broken MessageError [])
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
      -- # On a given stream, receipt of multiple requests or receipt of an
      -- # additional HTTP response following a final HTTP response MUST be
      -- # treated as malformed.
      , ("a pseudo-header field among the trailers", [Octets (p <> headers [(":path", "/")])], broken MessageError [began, Aborted (ResetByServer MessageError)])
      -- QPACK
      --
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-2.2.3
      -- # If the decoder encounters a reference in a field line
      -- # representation to a dynamic table entry that has already been
      -- # evicted or that has an absolute index greater than or equal to the
      -- # declared Required Insert Count (Section 4.5.1), it MUST treat this
      -- # as a connection error of type QPACK_DECOMPRESSION_FAILED.
      , ("a dynamic reference", [Octets (frame HEADERS "\0\0\x80")], Left DecompressionFailed)
      -- = https://www.rfc-editor.org/rfc/rfc9204#section-7.4
      -- # If an implementation encounters a value larger than it is able to
      -- # decode, this MUST be treated as a stream error of type
      -- # QPACK_DECOMPRESSION_FAILED if on a request stream or a connection
      -- # error of the appropriate type if on the encoder or decoder stream.
      , ("an integer that is too large", [Octets (frame HEADERS ("\0\0\xff" <> B.replicate 10 0xff <> "\x01"))], broken DecompressionFailed [])
      , ("a section of nothing", [Octets (frame HEADERS "")], Left DecompressionFailed)
      , ("in the trailers, a dynamic reference", [Octets (p <> frame HEADERS "\0\0\x80")], Left DecompressionFailed)
      , ("and an integer", [Octets (p <> frame HEADERS ("\0\0\xff" <> B.replicate 10 0xff <> "\x01"))]
        , broken DecompressionFailed [began, Aborted (ResetByServer DecompressionFailed)]) ] ++
      -- lengths, judged before the payload comes
      [ ("a head of 32 KiB", [Octets (frameHeader HEADERS 32768)], Right ([], silent))
      , ("a longer one", [Octets (frameHeader HEADERS 32769)], answered "431" False)
      , ("of any length", [Octets (B.singleton 1 <> encodeVarint maxVarint)], answered "431" False)
      , ("trailers of 32 KiB", [Octets (p <> frameHeader HEADERS 32768)], served [began])
      , ("longer ones", [Octets (p <> frameHeader HEADERS 32769)], broken ExcessiveLoad [began, Aborted (ResetByServer ExcessiveLoad)])
      , ("too many trailers", [Octets (p <> headers (replicate 101 ("x", "y")))], broken ExcessiveLoad [began, Aborted (ResetByServer ExcessiveLoad)]) ]

-- | The same octets sent whole, in two at each place, and one at a time.
-- (For those in two only the first 200 places, and only the last of the
-- strings.)
cuts :: [Sent] -> [[Sent]]
cuts sent = sent : case reverse sent of
  Octets b : before -> split (reverse before) b Octets
  Last b : before -> split (reverse before) b Last
  end : Octets b : before -> [ c ++ [end] | c <- split (reverse before) b Octets ]
  _ -> []
  where
    split before b final =
      [ before ++ [Octets (B.take i b), final (B.drop i b)] | i <- [1 .. min 200 (B.length b - 1)] ]
      ++ [ before ++ map (Octets . B.singleton) (B.unpack (B.init b)) ++ [final (B.drop (B.length b - 1) b)] | B.length b < 400 ]

data Piece = Head | Body Int | Trailer | Unknown Int | Misplaced deriving (Eq, Show)

-- | The sequences of Section 4.1: what the handler hears and what becomes
-- of the stream, from the frames as a list.
sequences :: Property
sequences = forAll pieces $ \ps -> forAll arbitrary $ \declares -> forAll arbitrary $ \closes ->
  let everything = sum [ n | Body n <- ps ]
      declared = case declares of { Nothing -> Nothing; Just True -> Just everything; Just False -> Just (everything + 1) }
      bytes = B.concat (map (octets declared) ps)
      expected = judge declared closes ps
  in forAll (chop bytes) $ \chunks ->
       let w0 = after (map Octets chunks ++ [ End | closes ])
       in classify (either (const False) ((== []) . snd) expected) "no error" $ fine w0 .&&. case expected of
            Left e -> outcome w0 === ClosedWith e
            Right (hs, fault) -> conjoin
              [ outcome w0 === Going, hears 0 w0 === hs, sees 0 w0 === Seen [] False [ codeOf e | (e, _) <- fault ] [ codeOf e | (e, True) <- fault ] ]
  where
    pieces = oneof [listOf piece, (\a b t c -> a ++ [Head] ++ b ++ t ++ c) <$> listOf unknown <*> listOf (oneof [content, unknown])
                                     <*> elements [[], [Trailer]] <*> listOf unknown]
    piece = frequency [(3, pure Head), (4, content), (2, pure Trailer), (3, unknown), (1, pure Misplaced)]
    content = Body <$> frequency [(1, pure 0), (4, choose (1, 300))]
    unknown = Unknown <$> choose (0, 100)
    octets declared x = case x of
      Head -> headers (post ++ [ ("content-length", C.pack (show n)) | Just n <- [declared] ])
      Body n -> body n
      Trailer -> headers [("x", "y")]
      Unknown n -> frame grease (B.replicate n 1)
      Misplaced -> frame GOAWAY "\0"
    -- what the handler hears, and the code of a reset and whether the client
    -- is stopped too; or a connection error. A second Head is trailers with
    -- pseudo-header fields, and Trailer a head without them: what comes after
    -- either is not looked at
    judge declared closes ps0 = start' ps0
      where
        start' ps = case dropWhile isUnknown ps of
          [] -> Right ([], [ (RequestIncomplete, False) | closes ])
          Head : more -> content' (0 :: Int) more
          Trailer : _ -> Right ([], [(MessageError, True)])
          _ -> Left FrameUnexpected
        content' n ps = case dropWhile isUnknown ps of
          [] -> finish n []
          Body k : more -> content' (n + k) more
          Trailer : more -> case dropWhile isUnknown more of
            [] -> finish n [("x", "y")]
            _ -> Left FrameUnexpected
          Head : _ -> Right (soFar n ++ [Aborted (ResetByServer MessageError)], [(MessageError, True)])
          _ -> Left FrameUnexpected
        finish n ts
          | not closes = Right (soFar n, [])
          | maybe False (/= n) declared = Right (soFar n ++ [Aborted ContentNotAsDeclared], [(MessageError, False)])
          | otherwise = Right (soFar n ++ [Over ts], [])
        soFar n = Began "Method \"POST\"" True : [ Got (B.replicate n 0x61) | n > 0 ]
    isUnknown (Unknown _) = True
    isUnknown _ = False

chop :: ByteString -> Gen [ByteString]
chop b | B.null b = pure []
       | otherwise = do
           n <- frequency [(2, choose (1, 4)), (2, choose (1, 200)), (1, pure (B.length b))]
           (B.take n b :) <$> chop (B.drop n b)

------------------------------------------------------------------------------
-- Responses
------------------------------------------------------------------------------

asked :: [(ByteString, ByteString)] -> World
asked fs = after [Last (headers fs)]

-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1
-- # After sending a final response, the server MUST close the stream for
-- # sending.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.1
-- # DATA frames MUST be associated with an HTTP request or response.
responses :: Property
responses = conjoin
  [ counterexample why (sees 0 w === s .&&. fine w .&&. outcome w === Going .&&. gone w)
  | (why, fs, inputs, s) <- rows, let w = drive (says inputs (asked fs)) ]
  where
    sid = StreamId 0
    whole parts = Seen parts True [] []
    made code' fs has len = ResponseHead (fromJust (mkStatus code')) (fieldsOf fs) has len
    rows =
      [ ("a small one", get', small 0, whole [Headers [(":status", "200")], Data "hello"])
      , ("no content", get', [Respond sid (made 204 [("x", "y")] False Nothing), HandlerDone sid], whole [Headers [(":status", "204"), ("x", "y")]])
      , ("its length is not said", get', [Respond sid (made 304 [] False (Just 9)), HandlerDone sid], whole [Headers [(":status", "304")]])
      , ("to a HEAD", (":method", "HEAD") : drop 1 get', [Respond sid (made 200 [] True (Just 5)), WriteBody sid "hello", EndBody sid emptyFields, HandlerDone sid]
        , whole [Headers [(":status", "200"), ("content-length", "5")]])
      , ("a length that is so", get', [Respond sid (made 200 [] True (Just 5)), WriteBody sid "hello", EndBody sid emptyFields, HandlerDone sid]
        , whole [Headers [(":status", "200"), ("content-length", "5")], Data "hello"])
      , ("more", get', [Respond sid (made 200 [] True (Just 4)), WriteBody sid "hello", HandlerDone sid], Seen [] False [0x10c] [])
      , ("less", get', [Respond sid (made 200 [] True (Just 6)), WriteBody sid "hello", EndBody sid emptyFields, HandlerDone sid], Seen [] False [0x10c] [])
      , ("no end", get', [Respond sid ok, WriteBody sid "hello", HandlerDone sid], Seen [] False [0x10c] [])
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.1
      -- # When a server abandons a response after partial processing, it
      -- # SHOULD abort its response stream with the error code
      -- # H3_REQUEST_CANCELLED.
      , ("an abort", get', [Respond sid ok, WriteBody sid "hello", Abort sid, HandlerDone sid], Seen [] False [0x10c] [])
      , ("trailers", get', [Respond sid ok, WriteBody sid "hello", EndBody sid (fieldsOf [("x", "y")]), HandlerDone sid]
        , whole [Headers [(":status", "200")], Data "hello", Headers [("x", "y")]])
      , ("nothing but the head and the end", get', [Respond sid ok, WriteBody sid "", EndBody sid emptyFields, HandlerDone sid], whole [Headers [(":status", "200")]])
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.1
      -- # When possible, it is RECOMMENDED that servers send an HTTP
      -- # response with an appropriate status code rather than cancelling a
      -- # request it has already begun processing.
      , ("a handler that fails before it", get', [HandlerDone sid], whole [status "500"]) ]
      ++ [ ("a write of " ++ show n, get', [Respond sid ok, WriteBody sid (B.replicate n 7), EndBody sid emptyFields, HandlerDone sid]
           , whole [Headers [(":status", "200")], Data (B.replicate n 7)]) | n <- [1, 63, 64, 1023, 1024, 1025, 16383, 16384, 65535, 65536, 200000] ]

continues :: Property
continues = conjoin
  [ counterexample "asked for" $ shown (says [want, want] expecting) === [hundred]
  , counterexample "not twice" $ shown (says [want] (says [want] expecting)) === [hundred]
  , counterexample "only when it is" $ shown expecting === []
  , counterexample "nor if nobody expects it" $ shown (says [want] (after [Octets (headers post)])) === []
  , counterexample "nor once content has come" $ shown (says [want] (send 0 (Octets (body 1)) expecting)) === []
  , counterexample "an empty frame is none" $ shown (says [want] (send 0 (Octets (body 0)) expecting)) === [hundred]
  , counterexample "nor once the request has ended" $ shown (says [want] (send 0 End expecting)) === []
  , counterexample "nor after the response has begun" $ shown (says [Respond sid ok, want] expecting) === [Headers [(":status", "200")]]
  , counterexample "before the response" $ shown (drive (says [want, Respond sid ok, WriteBody sid "x"] expecting)) === [hundred, Headers [(":status", "200")], Data "x"]
  , counterexample "no handler hears of QUIC's answer to it" $ [ () | MayWrite <- hears 0 (drive (says [Respond sid ok] (says [want] expecting))) ] === [] ]
  where
    sid = StreamId 0
    want = WantContent sid
    expecting = after [Octets (headers (post ++ [("expect", "100-continue")]))]
    hundred = Headers [(":status", "100")]
    shown w = let Seen parts _ _ _ = sees 0 w in parts

-- | The client's SETTINGS_MAX_FIELD_SECTION_SIZE: a head past it is a 500, and
-- trailers past it break the response off. ":status: 200" is 42.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.2.2
-- # An implementation that has received this parameter SHOULD NOT send an
-- # HTTP message header that exceeds the indicated size, as the peer will
-- # likely refuse to process it.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.2
-- # An HTTP implementation MUST NOT send frames or requests that would be
-- # invalid based on its current understanding of the peer's settings.
clientsLimit :: Property
clientsLimit = conjoin
  [ counterexample "as large" $ said 42 (small 4) === Seen [Headers [(":status", "200")], Data "hello"] True [] []
  , counterexample "larger" $ said 41 (small 4) === Seen [status "500"] True [] []
  , counterexample "trailers as large" $ said 42 (trailing 7) === Seen [Headers [(":status", "200")], Headers [("xyz", "1234567")]] True [] []
  , counterexample "larger trailers" $ said 42 (trailing 8) === Seen [] False [0x10c] []
  , counterexample "it is said, for a log" $ map logged [(42, small 4), (41, small 4), (42, trailing 7), (42, trailing 8)] === [0, 1, 0, 1]
  , counterexample "but not of a response that the client has broken off" $
      [ () | TooLargeForClient _ <- heard (says (drop 1 (trailing 8)) (send 4 Halt (after' 42 (take 1 (trailing 8))))) ] === [] ]
  where
    sid = StreamId 4
    trailing n = [Respond sid ok, EndBody sid (fieldsOf [("xyz", C.take n "12345678")]), HandlerDone sid]
    logged (limit, inputs) = length [ () | TooLargeForClient s <- heard (after' limit inputs), s == sid ]
    said limit inputs = sees 4 (after' limit inputs)
    after' limit inputs = says inputs (send 4 (Last (headers get')) (send 2 (Octets (B.cons 0 (settingsFrame [(0x06, limit)]))) (start 3)))

-- | What QUIC is told of the stream 0, in order.
told :: World -> [String]
told w = concatMap one (actions w)
  where
    one a = case a of
      Q.Send (StreamId 0) _ fin -> [if fin then "last" else "send"]
      Q.Reset (StreamId 0) _ -> ["reset"]
      Q.Stop (StreamId 0) _ -> ["stop"]
      Q.Release (StreamId 0) -> ["release"]
      _ -> []

order :: Property
order = conjoin
  [ row "one Send, and then its release" ["last", "release"] (says (small 0) whole)
  , row "the release waits for the handler" ["last"] (says (take 3 (small 0)) whole)
  , row "which comes" ["last", "release"] (says [HandlerDone sid] (says (take 3 (small 0)) whole))
  , row "the request is stopped when the handler returns" ["last", "stop", "release"] (says (small 0) unfinished)
  , counterexample "it does not wait for a long response, and the release does" $
      let w = silently (says (long ++ [HandlerDone sid])) unfinished
      in take 3 (told w) === ["send", "stop", "send"] .&&. filter (== "release") (told w) === []
         .&&. filter (/= "send") (told (drive w)) === ["stop", "last", "release"]
  , row "and so with the response whole before it" ["last", "stop", "release"] (says [HandlerDone sid] (says (take 3 (small 0)) unfinished))
  , row "a request that is reset is not stopped" ["reset", "release"] (says [HandlerDone sid] (send 0 Cut unfinished))
  , row "a large response that goes on when the client answers our stop" ["stop", "last", "release"] $
      let w = drive (send 0 Cut (silently (says (long ++ [HandlerDone sid])) unfinished))
      in w { wSaid = [ o | o <- wSaid w, case o of { ToQuic (Q.Send _ _ False) -> False; _ -> True } ] }
  , row "a response that QUIC has whole is not reset" ["last", "release"] (says [HandlerDone sid] (send 0 Cut (silently (says (take 3 (small 0))) unfinished)))
  , counterexample "a small write is one string with its header" $
      [ length bs | Q.Send (StreamId 0) bs _ <- actions (says (small 0) whole) ] === [2]
  , counterexample "in a tunnel there is only DATA" $
      outcome (send 0 (Octets (headers [("x", "y")])) (says [Respond sid ok] (after [Octets (headers [(":method", "CONNECT"), (":authority", "a.example:443")])]))) === ClosedWith FrameUnexpected
  , row "more than was declared is not sent, whatever follows" ["reset", "stop"] (says [Respond sid ok { respLength = Just 4 }, WriteBody sid "hello"] unfinished)
  , counterexample "nor without a 2xx" $
      outcome (send 0 (Octets (headers [("x", "y")])) (says [Respond sid ok { respStatus = fromJust (mkStatus 403) }] (after [Octets (headers [(":method", "CONNECT"), (":authority", "a.example:443")])]))) === Going
  , row "a length that is wrong, after the response, is an error yet" ["last", "reset", "release"] $
      says [HandlerDone sid] (send 0 End (silently (says (take 3 (small 0))) (after [Octets (headers (post ++ [("content-length", "3")]))])))
  , row "a 500 to a request that goes on" ["last", "stop", "release"] (says [HandlerDone sid] unfinished)
  , row "a failure after the response began" ["send", "reset", "stop", "release"] (says [HandlerDone sid] (says [Respond sid ok] unfinished))
  , row "one in the same call leaves only the reset" ["reset", "stop", "release"] (says [Respond sid ok, WriteBody sid "x", HandlerDone sid] unfinished)
  , row "the release after a reset waits for the handler" ["reset", "stop"] (says [Abort sid] unfinished)
  , row "a refusal" ["last", "stop", "release"] (after [Octets (headers (post ++ [("expect", "x")]))])
  , row "a head that is malformed" ["reset", "stop", "release"] (after [Octets (headers (take 3 post))])
  , counterexample "a stream is finished once it is acknowledged" $ conjoin
      [ streamsKept (wHttp (silently (says (small 0)) whole)) === (0, 1), streamsKept (wHttp (drive (says (small 0) whole))) === (0, 0) ] ]
  where
    sid = StreamId 0
    whole = asked get'
    unfinished = after [Octets (headers post)]
    long = [Respond sid ok, WriteBody sid (B.replicate 3000000 7), EndBody sid emptyFields]
    row why expected w = counterexample why (told w === expected) .&&. fine w

-- | The client resets its request, or stops our response, at each point of the
-- exchange.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-4.1.1
-- # Implementations SHOULD cancel requests by abruptly terminating any
-- # directions of a stream that are still open.
breaks :: Property
breaks = conjoin
  [ counterexample why (hears' w === hs .&&. sees' w === (rs, ss) .&&. fine w .&&. outcome w === Going .&&. gone (says [HandlerDone sid] w))
  | (why, w, hs, rs, ss) <- rows ]
  where
    sid = StreamId 0
    hears' w = [ r | Aborted r <- hears 0 w ]
    sees' w = let Seen _ _ r s = sees 0 w in (r, s)
    byClient = [ResetByClient RequestCancelled]
    p = headers post
    rows =
      [ ("reset before the head", after [Octets "\x01", Cut], [], [0x10b], [])
      , ("before the response", after [Octets p, Cut], byClient, [0x10c], [])
      , ("within it", send 0 Cut (says [Respond sid ok] (after [Octets p])), byClient, [0x10c], [])
      , ("once the response is whole, which goes on", send 0 Cut (says (take 3 (small 0)) (after [Octets p])), byClient, [], [])
      , ("after our stop, which asks for it", send 0 Cut (says (small 0) (after [Octets p])), [], [], [0x100])
      , ("the same, with the response kept", send 0 Cut (rounds 3 (says long (after [Octets p]))), [], [], [0x100])
      , ("after the end of the request", after [Octets p, End, Cut], [], [], [])
      , ("stopped before the response", after [Octets p, Halt], byClient, [0x10c], [0x10c])
      , ("when the request has ended", after [Last p, Halt], byClient, [0x10c], [])
      , ("within the response", send 0 Halt (says [Respond sid ok] (after [Last p])), byClient, [0x10c], [])
      , ("with a write that waits", send 0 Halt (silently (says long') (after [Last p])), byClient, [0x10c], [])
      , ("when QUIC has the response whole", silently (send 0 Halt . says (take 3 (small 0))) (after [Last p]), byClient, [0x10c], [])
      , ("before the head", after [Octets "\x01", Halt], [], [0x10c], [0x10c])
      , ("both", after [Octets p, Halt, Cut], byClient, [0x10c], [0x10c]) ]
    long' = [Respond sid ok, WriteBody sid (B.replicate 3000000 7)]
    long = long' ++ [EndBody sid emptyFields, HandlerDone sid]

-- | 5 MiB in one write to a client that acknowledges nothing, and small
-- responses on other streams meanwhile.
largeWrite :: Property
largeWrite = conjoin
  [ counterexample "no piece is over 64 KiB" $ maximum sizes === 65536
  , counterexample "QUIC is given what it has room for, and a piece" $ property (sum sizes <= 1048576 + 65536)
  , counterexample "the handler waits" $ [ () | MayWrite <- hears 0 stuck ] === []
  , counterexample "the others are given theirs" $ [ n | Q.Send (StreamId n) _ True <- actions others ] === [4, 8 .. 80]
  , counterexample "then it is all there" $ sees 0 finished' === Seen [Headers [(":status", "200")], Data big, Data "x"] True [] []
  , counterexample "the handler was let on once" $ [ () | MayWrite <- hears 0 finished' ] === [()]
  , counterexample "the pieces are not copied" $ property (all (maybe False (>= 5000000) . bufferLength) [ b | Q.Send (StreamId 0) bs _ <- take 9 (actions stuck), b <- bs, B.length b > 50000 ])
  , fine finished', gone finished' ]
  where
    sid = StreamId 0
    big = B.replicate 5242880 7
    stuck = silently (says [Respond sid ok, WriteBody sid big]) (asked get')
    sizes = [ sum (map B.length bs) | Q.Send (StreamId 0) bs _ <- actions stuck ]
    others = silently (\w -> foldl' (\w' n -> says (small n) (send n (Last (headers get')) w')) w [4, 8 .. 80]) stuck
    finished' = drive (says [WriteBody sid "x", EndBody sid emptyFields, HandlerDone sid] (drive others))

answers :: Property
answers = conjoin
  [ counterexample "after a write" $ writes [Respond sid ok, WriteBody sid "x"] === 1
  , counterexample "after none" $ writes [Respond sid ok] === 0
  , counterexample "after one of nothing" $ writes [Respond sid ok, WriteBody sid ""] === 1
  , counterexample "none after one that went with the end" $ writes [Respond sid ok, WriteBody sid "x", EndBody sid emptyFields] === 0
  , counterexample "one to a response that has no content" $ writes [Respond sid ok { respHasContent = False }, WriteBody sid "x"] === 1
  , counterexample "one after an abort" $ writes [Respond sid ok, Abort sid, WriteBody sid "x"] === 1
  , counterexample "one in the call that frees the stream" $ writes [Respond sid ok, Abort sid, HandlerDone sid, WriteBody sid "x"] === 1
  , counterexample "one on a stream that is gone" $
      length [ () | MayWrite <- hears 0 (says [WriteBody sid "x"] (says [Respond sid ok, Abort sid, HandlerDone sid] (asked get'))) ] === 1
  , counterexample "the abort is told once" $ [ () | Aborted _ <- hears 0 (says [Abort sid, Abort sid] (says [Respond sid ok, Abort sid] (asked get'))) ] === [()] ]
  where
    sid = StreamId 0
    writes inputs = length [ () | MayWrite <- hears 0 (drive (says inputs (asked get'))) ]

misused :: Property
misused = conjoin
  [ counterexample (show m) ([ x | Wrong x <- hears 0 w ] === [m] .&&. outcome w === ClosedWith InternalError .&&. misuses w === [])
  | (inputs, m) <- rows, let w = silently (says inputs) (after [Octets (headers post <> body 5)]) ]
  where
    sid = StreamId 0
    rows = [ ([Consumed sid 6], ConsumedMoreThanQueued), ([Consumed sid 5, Consumed sid 1], ConsumedMoreThanQueued), ([Consumed sid (-1)], ConsumedMoreThanQueued)
           , ([Respond sid ok, Respond sid ok], RespondTwice), ([WriteBody sid "x"], BodyBeforeRespond), ([EndBody sid emptyFields], BodyBeforeRespond)
           , ([Respond sid ok, WriteBody sid "x", WriteBody sid "y"], WroteBeforeWritable) ]

------------------------------------------------------------------------------
-- Credit
------------------------------------------------------------------------------

-- | The client may have 1 MiB under way in all, and sends much more, in
-- requests that end in each way. If credit were lost anywhere, it would at
-- last send more than it may, which closes the connection.
credit :: Property
credit = conjoin $
  [ counterexample why (outcome w === Going .&&. fine w .&&. gone w)
  | (why, one) <- ways, let w = foldl' (\w' n -> one (4 * n) w') (start 3) [0 .. 149] ] ++
  [ counterexample "one long upload, taken as it comes" $
      let w = iterate (\w' -> says [Consumed (StreamId 0) 10000] (send 0 (Octets (body 10000)) w')) (after [Octets p]) !! 300
      in outcome w === Going .&&. fine w
  , counterexample "of content, only what the handler took; and no octet twice" $
      let w1 = after [Octets (p <> body 5)]
          w2 = says [Consumed (StreamId 0) 2] w1
          w3 = says [HandlerDone (StreamId 0)] (send 0 End w2)
          given' w = sum [ n | Q.Consumed _ n <- actions w ]
          frames' = B.length (p <> body 5) - 5
      in map given' [w1, w2, w3] === [frames', frames' + 2, frames' + 5]
  , counterexample "unknown frames before the head" $
      let w = iterate (send 0 (Octets (frame grease (B.replicate 10000 1)))) (start 3) !! 300 in outcome w === Going .&&. fine w
  , counterexample "an upload that nobody reads, behind a response that is under way" $
      let w = send 4 (Last (p <> body 900000)) (rounds 3 (says long (send 0 (Last (p <> body 900000)) (start 3)))) in outcome w === Going .&&. fine w
  , counterexample "the same, if the upload goes on" $
      let w = send 4 (Last (p <> body 900000)) (rounds 3 (says long (send 0 (Octets (p <> body 900000)) (start 3)))) in outcome w === Going .&&. fine w ]
  where
    p = headers post
    long = [Respond (StreamId 0) ok, WriteBody (StreamId 0) (B.replicate 3000000 7), EndBody (StreamId 0) emptyFields, HandlerDone (StreamId 0)]
    upload = p <> body 20000
    ways =
      [ ("read", \n -> says (Consumed (StreamId n) 20000 : small n) . send n (Last upload))
      , ("not read", \n -> says (small n) . send n (Last upload))
      , ("not read, and stopped", \n -> send n Cut . says (small n) . send n (Octets upload))
      , ("half read, and stopped", \n -> send n End . says (Consumed (StreamId n) 10000 : small n) . send n (Octets upload))
      , ("reset by the client", \n -> says [HandlerDone (StreamId n)] . send n Cut . send n (Octets upload))
      , ("our response stopped", \n -> says [HandlerDone (StreamId n)] . send n Halt . send n (Last upload))
      , ("refused", \n -> send n (Last (body 20000)) . send n (Octets (headers (post ++ [("expect", "x")]))))
      , ("malformed", \n -> send n Cut . send n (Octets (headers (take 3 post) <> body 20000)))
      , ("shorter than it said", \n -> says [HandlerDone (StreamId n)] . send n (Last (headers (post ++ [("content-length", "20001")]) <> body 20000)))
      , ("the handler fails", \n -> says [Respond (StreamId n) ok, HandlerDone (StreamId n)] . send n (Last upload))
      , ("trailers", \n -> says (small n) . send n (Last (upload <> headers [("x", B.replicate 20000 0x79)]))) ]

-- | The heads of 31 requests, each short of its last octet, hold all the
-- credit that there is; and 40 one after the other take none for long.
heads :: Property
heads = conjoin
  [ counterexample "kept" $ [ s | Q.Consumed s _ <- actions waiting ] === []
  , counterexample "given back" $ sum [ n | Q.Consumed _ n <- actions done ] === 31 * B.length h
  , counterexample "each is served" $ length [ () | NewRequest _ _ <- heard done ] === 31
  , fine done, outcome done === Going
  , counterexample "40 more" $ let w = foldl' (\w' n -> says (small n) (send n (Last h) w')) done [124, 128 .. 280]
                               in outcome w === Going .&&. length [ () | NewRequest _ _ <- heard w ] === 71 ]
  where
    h = headers (post ++ [("x", B.replicate 32000 0x26)])
    ids = [0, 4 .. 120]
    waiting = foldl' (\w n -> send n (Octets (B.init h)) w) (start 3) ids
    done = foldl' (\w n -> send n (Octets (B.drop (B.length h - 1) h)) w) waiting ids

------------------------------------------------------------------------------
-- Anything at all
------------------------------------------------------------------------------

-- | A step of the client's on a stream, or of its handler's.
data Move = Sends Word64 Sent | Says Word64 Int | Quiet Bool | Catch | Passes Word64 | Shuts | Updates Word64 Int deriving (Show)

data Play = Play
  { pWorld    :: World
  , pEnded    :: [Word64]                    -- ^ streams that the client ended or reset
  , pHandlers :: M.Map Word64 Driver
  , pFaults   :: [String] }

-- | What a driver knows of a handler.
data Driver = Driver { dResponded, dDone :: Bool, dWrites, dTaken :: Int }

-- | Up to five requests, whose handlers do what a driver lets them, several
-- things in one call at times. At the end they return and the client
-- acknowledges all.
anyone :: Property
anyone = forAll (listOf move) $ \moves ->
  let p = foldl' (\q m -> let q' = play q m in q' { pFaults = pFaults q' ++ timerFaults (wHttp (pWorld q')) }) (Play begun [] M.empty []) moves
      begun = send 2 (Octets (B.cons 0 (settingsFrame []))) (start 3)
      -- a request of which the client sends no more is not over
      w1 = foldl' (\w' n -> if n `elem` pEnded p then w' else send n Cut w') (pWorld p) (opened p)
      -- QUIC's pacer may hold back what is left for some seconds
      w = iterate (drive . later 5000) (drive (says [ HandlerDone (StreamId n) | n <- running p { pWorld = w1 } ] w1 { wAcks = True })) !! 10
      served = outcome w `elem` [Going, ClosedWith NoError]
  in classify (outcome w == Going) "no error" $ classify (outcome w == ClosedWith NoError) "shut down"
     $ classify (or [ True | RequestAborted _ StreamTimedOut <- heard w ]) "timed out" $ conjoin
       [ fine w
       , counterexample "the clocks" (pFaults p === [])
       , counterexample "left" (not served .||. streamsKept (wHttp w) === (0, 0))
       , counterexample "one release each" (not served .||. sort (released w) === sort (reached p w))
       , counterexample "no more credit than came" (conjoin [ counterexample (show n) (sum [ fromIntegral k | Q.Consumed (StreamId s) k <- actions w, s == n ] <= M.findWithDefault 0 n (wOffsets w)) | n <- opened p ])
       , counterexample "one abort each at most" (let as = aborts w in as === nub as)
       , counterexample "none after the handler returned" (conjoin [ length (filter isAbort (hears n (pWorld p))) === length (filter isAbort (hears n w)) | n <- finished' p ])
       , conjoin [ counterexample (show (n, [ (pn, o, B.length b, f) | (pn, fs) <- packetsOf w, F.Stream s o b f <- fs, s == n ], [ a | a <- reverse (wSaid w), about n a ])) (wholeOrReset w n (sees n w)) | served, n <- reached p w ] ]
  where
    move = frequency [ (8, Sends <$> stream <*> sent), (10, Says <$> stream <*> choose (0, 999)), (1, Quiet <$> arbitrary), (2, pure Catch)
                     , (2, Passes <$> elements [10, 900, 3000, 20000, 400000]), (1, Updates <$> stream <*> choose (0, 7)), (1, frequency [(1, pure Shuts), (3, pure Catch)]) ]
    stream = (4 *) <$> choose (0, 4)
    sent = frequency [ (8, Octets <$> octets), (3, Last <$> octets), (1, pure End), (1, pure Cut), (1, pure Halt) ]
    octets = frequency [ (6, pure (headers post)), (2, pure (headers get')), (4, body <$> choose (0, 3000)), (1, pure (headers [("x", "y")]))
                       , (1, pure (headers post <> body 10)), (1, pure (frame grease "abc")), (1, pure (B.take 3 (headers post)))
                       , (2, pure (headers (post ++ [("expect", "100-continue")]))) ]
    play p m = case m of
      _ | outcome (pWorld p) /= Going -> p
      Quiet a -> p { pWorld = (pWorld p) { wAcks = a } }
      Catch -> p { pWorld = drive (pWorld p) }
      Passes ms -> p { pWorld = later ms (pWorld p) }
      Shuts -> p { pWorld = says [Shutdown] (pWorld p) }
      Updates n u -> p { pWorld = send 2 (Octets (frame PRIORITY_UPDATE_REQUEST (encodeVarint n <> "u=" <> C.pack (show u)))) (pWorld p) }
      Sends n s | n `elem` pEnded p -> p
                | otherwise -> p { pWorld = send n s (pWorld p), pEnded = [ n | over s ] ++ pEnded p }
      Says n k | n `elem` running p -> act n k p
               | otherwise -> p
    over s = case s of { Last _ -> True; End -> True; Cut -> True; _ -> False }
    -- the streams that HTTP/3 heard of: a shutdown may close the connection
    -- with the packet that opens one
    reached p w = if outcome w == Going then opened p else [ n | n <- opened p, n `elem` released w || n `elem` [ s | NewRequest (StreamId s) _ <- heard w ] ]
    -- to use one is to open those below it
    opened p = case M.lookupMax (M.filterWithKey (\n _ -> n `mod` 4 == 0) (wOffsets (pWorld p))) of { Just (n, _) -> [0, 4 .. n]; _ -> [] }
    running p = [ n | NewRequest (StreamId n) _ <- heard (pWorld p), maybe True (not . dDone) (M.lookup n (pHandlers p)) ]
    finished' p = [ n | (n, d) <- M.toList (pHandlers p), dDone d ]
    act n k p = p { pWorld = says inputs w, pHandlers = M.insert n d' (pHandlers p) }
      where
        w = pWorld p
        s = StreamId n
        d = M.findWithDefault (Driver False False 0 0) n (pHandlers p)
        queued = sum [ B.length b | Got b <- hears n w ] - dTaken d
        answered = length [ () | MayWrite <- hears n w ]
        waits = dWrites d > answered
        bytes m = B.replicate m 7
        choices
          | not (dResponded d) = [ [Respond s ok], [Respond s ok, WriteBody s (bytes 40), EndBody s emptyFields, HandlerDone s], [WantContent s], [HandlerDone s]
                                 , [Respond s ok { respLength = Just 3000 }], [Respond s ok { respHasContent = False }], [Consumed s queued], [Consumed s (queued `div` 2)] ]
          | waits = [ [Consumed s queued], [Abort s], [WantContent s] ]
          | otherwise = [ [WriteBody s (bytes (3 * k))], [WriteBody s (bytes 1500000)], [EndBody s (fieldsOf [("x", "y")])], [WriteBody s "x", EndBody s emptyFields, HandlerDone s]
                        , [HandlerDone s], [WantContent s], [Consumed s queued], [WriteBody s ""] ]
        inputs = choices !! (k `mod` length choices)
        d' = d { dResponded = dResponded d || or [ True | Respond _ _ <- inputs ], dDone = or [ True | HandlerDone _ <- inputs ]
               , dWrites = dWrites d + length [ () | WriteBody _ _ <- inputs ], dTaken = dTaken d + sum [ m | Consumed _ m <- inputs ] }
    released w = [ n | Q.Release (StreamId n) <- actions w ]
    aborts w = [ n | RequestAborted (StreamId n) _ <- heard w ]
    isAbort h = case h of { Aborted _ -> True; _ -> False }
    about n a = case a of { ToQuic (Q.Send (StreamId s) bs f) -> s == n && (length bs > 0 || f); ToQuic (Q.Reset (StreamId s) _) -> s == n; ToQuic (Q.Release (StreamId s)) -> s == n; RequestAborted (StreamId s) _ -> s == n; _ -> False }
    -- the close at a shutdown's end may overtake a reset that the pacer
    -- holds back; the client has no end of that response either way
    wholeOrReset w n (Seen parts end rs _) = counterexample (show (end, rs)) (rs /= [] || outcome w == ClosedWith NoError && not end && or [ True | Q.Reset (StreamId s) _ <- actions w, s == n ] || end && Cut' `notElem` parts)

-- | What handlers hear, what is left, and how the stream is broken off.
together :: Property
together = forAll (resize 6 (listOf (elements pieces'))) $ \ps -> forAll (chop (B.concat ps)) $ \chunks -> forAll arbitrary $ \ends ->
  let events = Q.Opened (StreamId 0) : [ Q.Arrived (StreamId 0) b False | b <- chunks ] ++ [ Q.Arrived (StreamId 0) "" True | ends ]
      new = newConn defaultConfig { configReservedCodes = 0 } 1
      one = step (Time 0) (map FromQuic events) new
      each = foldl' (\(c, outs) e -> let (c', o) = step (Time 0) [FromQuic e] c in (c', outs ++ o)) (new, []) events
      seen (c, outs) = let w = (start 3) { wSaid = reverse outs } in
        (hears 0 w, streamsKept c, [ a | a@(Q.Reset _ _) <- actions w ], [ a | a@(Q.Close _ _) <- actions w ], [ a | a@(Q.Release _) <- actions w ])
      stopped (_, outs) = [ () | ToQuic (Q.Stop _ _) <- outs ]
  in seen one === seen each .&&. counterexample "a stop too few" (length (stopped one) >= length (stopped each))
  where pieces' = [headers post, headers get', headers (take 3 post), headers (post ++ [("expect", "x")]), body 5, headers [("x", "y")], frame grease "ab", "\x07"]

authority :: Property
authority = sees 0 w === Seen [status "400"] True [] []
  where
    w = send 0 (Last (headers [ f | f@(n, _) <- get', n /= ":authority" ])) (startWith config 3)
    config = defaultConfig { configReservedCodes = 0, configTarget = (configTarget defaultConfig) { contextDefaultAuthority = Just a } }
    a = either (error . show) id (parseAuthority "b.example")

-- | A write that ends within a 'Q.Send', whose next is the trailers' rest.
longTrailers :: Property
longTrailers = conjoin
  [ counterexample (show n) $ sees 0 w === Seen [Headers [(":status", "200")], Data (B.replicate n 7), Headers long] True [] [] .&&. fine w
      .&&. counterexample "the writes' answers" (length [ () | MayWrite <- hears 0 w ] <= 1)
  | n <- [1, 60000, 65000, 65536, 65540]
  , let w = drive (says [EndBody sid (fieldsOf long), HandlerDone sid] (silently (says [Respond sid ok, WriteBody sid (B.replicate n 7)]) (asked get'))) ]
  where
    sid = StreamId 0
    long = [("x", B.replicate 30000 0x26), ("y", B.replicate 70000 0x26)]

------------------------------------------------------------------------------
-- What is kept
------------------------------------------------------------------------------

-- | A request in each state, each thing it was given a slice of a large
-- buffer; looked at after each step, before the next can force what it left.
kept :: Property
kept = ioProperty $ do
  steps <- mapM judged results
  pure $ conjoin steps
         .&&. counterexample "content is handed on as a copy" (and [ maybe True (<= 400) (bufferLength d) | (_, outs) <- results, Content _ d <- outs ])
         .&&. counterexample "and so are the fields" (and [ maybe True (<= 4000) (bufferLength (fieldValueBytes v))
                                                          | (_, outs) <- results, NewRequest _ rh <- outs, (_, v) <- fieldsToList (controlFields (requestControl rh)) ])
         .&&. counterexample "a slice of more than a quarter is not copied" (bufferLength large === Just 400 .&&. [ bufferLength d | Content _ d <- snd one ] === [Just 400])
  where
    results = drop 1 (scanl (\(c, _) (t, is) -> step (Time (t * 1000000000)) is c) (newConn defaultConfig { configReservedCodes = 0 } 1, []) (zip [0 ..] script))
    sid = StreamId 0
    slice b = B.take (B.length b) (b <> B.replicate 100000 0)
    arrives b = FromQuic (Q.Arrived sid (slice b) False)
    large = B.take 200 (B.replicate 400 0x61)
    one = step (Time 0) [FromQuic (Q.Arrived sid large False)] (fst (step (Time 0) [FromQuic (Q.Opened sid), FromQuic (Q.Arrived sid (headers post <> frameHeader DATA 200) False)] (newConn defaultConfig 1)))
    h = headers (post ++ [("x", "abc")])
    other = StreamId 4
    script = [ [FromQuic (Q.PeerAllows Q.Unidirectional 3)], [FromQuic (Q.Opened (StreamId 2)), FromQuic (Q.Arrived (StreamId 2) (slice (B.cons 0 (settingsFrame []))) False)]
             , [FromQuic (Q.Arrived (StreamId 2) (slice (frame PRIORITY_UPDATE_REQUEST (encodeVarint 4 <> "u=1, i"))) False)]
             , [FromQuic (Q.Opened sid)], [arrives (B.take 1 h)], [arrives (B.take 20 (B.drop 1 h))], [arrives (B.drop 21 h)], [arrives (body 90)]
             , [Consumed sid 40], [arrives (headers [("t", "u")])], [Respond sid ok], [WriteBody sid (slice (B.replicate 2000 7))]
             , [EndBody sid (fieldsOf [("x", "y")])], [FromQuic (Q.Writable sid 9)], [HandlerDone sid], [FromQuic (Q.Finished sid)]
             , [FromQuic (Q.Opened other)], [FromQuic (Q.Arrived other (slice h) False)], [Respond other ok, WriteBody other (slice (B.replicate 2000 7))], [WantContent other]
             , [FromQuic (Q.Opened (StreamId 8))], [Shutdown], [TimedOut], [FromQuic (Q.Acknowledged other 100)], [WriteBody other (slice (B.replicate 2000 7))]
             , [TimedOut], [HandlerDone other], [FromQuic (Q.Finished other)] ] ++ replicate 30 [TimedOut]
    judged r@(c, _) = do
      _ <- evaluate c
      n <- octetsKept c
      thunks <- thunkPathsForcing lazySeq c
      pure (counterexample (show (n, thunks, length (snd r))) (n < 12000 .&&. thunks === []))
    -- the middle of a sequence is lazy by design
    lazySeq path = any (`elem` ["Deep#1", "Deep#2"]) (take 1 (reverse path))

-- = https://www.rfc-editor.org/rfc/rfc9114#section-8.1
-- # Implementations SHOULD select an error code from this space with some
-- # probability when they would have sent H3_NO_ERROR.
reservedCodes :: Property
reservedCodes = conjoin
  [ counterexample "none" $ codesOf 0 === replicate 200 0x100
  , counterexample "all" $ property (all reservedOne (codesOf 1))
  , counterexample "some" $ property (let n = length (filter reservedOne (codesOf 32)) in n > 0 && n < 30)
  , counterexample "the others are as they were" $ property (all (\e -> e == 0x100 || reservedOne e) (codesOf 32))
  , counterexample "not for an error" $ [ e | Q.Stop _ e <- actions (send 0 (Octets (headers (take 3 post))) (startWith (config 1) 3)) ] === [0x10e] ]
  where
    config n = defaultConfig { configReservedCodes = n }
    reservedOne e = e >= 0x21 && (e - 0x21) `mod` 0x1f == 0
    codesOf n = [ e | Q.Stop _ e <- actions (foldl' (\w s -> send s Cut (says [HandlerDone (StreamId s)] (send s (Octets (headers post)) w))) (startWith (config n) 3) [0, 4 .. 796]) ]
