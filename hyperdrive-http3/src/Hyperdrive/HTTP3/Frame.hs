{-# LANGUAGE PatternSynonyms #-}
-- | HTTP/3's frames (RFC 9114, Section 7): reading them from a stream's
-- octets, cut anywhere, and writing them.
--
-- The reader says what a frame's header holds as soon as it is whole, and
-- the connection core, which knows what may come on the stream and how
-- long, chooses what becomes of the payload before any of it is read:
-- kept until it is whole, passed on as it comes, or skipped
-- (docs/quic-design.md, "Step 7", "Frames and streams"). So a length that
-- is declared costs nothing.
module Hyperdrive.HTTP3.Frame
  ( -- * Types
    FrameType(..)
  , pattern DATA
  , pattern HEADERS
  , pattern CANCEL_PUSH
  , pattern SETTINGS
  , pattern PUSH_PROMISE
  , pattern GOAWAY
  , pattern MAX_PUSH_ID
  , pattern PRIORITY_UPDATE_REQUEST
  , pattern PRIORITY_UPDATE_PUSH
  , fromHTTP2
    -- * Reading
  , Reader
  , newReader
  , Read(..)
  , readFrame
  , keep
  , pass
  , skip
  , betweenFrames
  , keeping
  , held
    -- * Payloads
  , Setting
  , readSettings
  , SettingsFault(..)
  , readId
  , readPriorityUpdate
    -- * Writing
  , frameHeader
  , frameHeaderLength
  , settingsFrame
  , goAwayFrame
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import qualified Data.Set as S
import Data.Word (Word64)
import Hyperdrive.QUIC.Varint
import Prelude hiding (Read)

-- | A frame's type, at most 2^62 - 1. Any value may come.
newtype FrameType = FrameType Word64
  deriving (Eq, Ord, Show)

pattern DATA, HEADERS, CANCEL_PUSH, SETTINGS, PUSH_PROMISE, GOAWAY, MAX_PUSH_ID,
  PRIORITY_UPDATE_REQUEST, PRIORITY_UPDATE_PUSH :: FrameType
pattern DATA = FrameType 0x00
pattern HEADERS = FrameType 0x01
pattern CANCEL_PUSH = FrameType 0x03
pattern SETTINGS = FrameType 0x04
pattern PUSH_PROMISE = FrameType 0x05
pattern GOAWAY = FrameType 0x07
pattern MAX_PUSH_ID = FrameType 0x0d
-- | For a request stream, and for a push stream (RFC 9218, Section 7.2).
pattern PRIORITY_UPDATE_REQUEST = FrameType 0xF0700
pattern PRIORITY_UPDATE_PUSH = FrameType 0xF0701

-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.8
-- # Frame types that were used in HTTP/2 where there is no corresponding
-- # HTTP/3 frame have also been reserved (Section 11.2.1).  These frame
-- # types MUST NOT be sent, and their receipt MUST be treated as a
-- # connection error of type H3_FRAME_UNEXPECTED.

-- | HTTP/2's PRIORITY, PING, WINDOW_UPDATE and CONTINUATION.
fromHTTP2 :: FrameType -> Bool
fromHTTP2 (FrameType t) = t == 0x02 || t == 0x06 || t == 0x08 || t == 0x09

------------------------------------------------------------------------------
-- Reading
------------------------------------------------------------------------------

-- | Where a stream is between and within its frames.
data Reader
  = InHeader !ByteString             -- ^ the octets of a header not yet whole, 15 at most
  | Keeping !Int ![ByteString]       -- ^ the octets to come, and those that came, latest first
  | Passing !Word64                  -- ^ the octets to come
  | Skipping !Word64
  deriving (Eq, Show)

-- | At the start of a stream's frames.
newReader :: Reader
newReader = InHeader B.empty

data Read
  = More !Reader                     -- ^ the octets are used up
  | Header !FrameType !Word64 !ByteString
    -- ^ a frame begins: its type, its payload's length, and the octets
    -- after its header. Go on with 'keep', 'pass' or 'skip' of the length,
    -- at once, even if no octets are left: a payload of none that is kept
    -- is 'Kept' only then, and the stream may end only after it
  | Kept !ByteString !ByteString     -- ^ a payload kept, whole, and the octets after it. Go on with 'newReader'
  | Passed !ByteString !Reader !ByteString
    -- ^ octets of a payload passed on, never none, how to go on, and the octets after them
  deriving (Eq, Show)

-- | Keep the payload until it is whole: for a length that was judged. One
-- that comes whole is a slice of what it came in; one in pieces, a copy.
keep :: Word64 -> Reader
keep n = Keeping (fromIntegral (min n (fromIntegral (maxBound :: Int)))) []

-- | Pass the payload on as it comes.
pass :: Word64 -> Reader
pass 0 = newReader
pass n = Passing n

skip :: Word64 -> Reader
skip 0 = newReader
skip n = Skipping n

-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.1
-- # When a stream terminates cleanly, if the last frame on the stream was
-- # truncated, this MUST be treated as a connection error of type
-- # H3_FRAME_ERROR.

-- | Whether the stream may end here: not inside a frame.
betweenFrames :: Reader -> Bool
betweenFrames (InHeader b) = B.null b
betweenFrames _ = False

-- | Whether it is within a payload that is kept.
keeping :: Reader -> Bool
keeping (Keeping _ _) = True
keeping _ = False

-- | Read on, as far as the next thing to say.
readFrame :: Reader -> ByteString -> Read
readFrame reader bs = case reader of
  InHeader before
    | B.null bs -> More reader
    | B.null before -> header bs
    | otherwise ->
        -- only as many octets as a header may take are joined
        let joined = before <> B.take (16 - B.length before) bs
        in case header joined of
             Header t n rest -> Header t n (B.drop (B.length joined - B.length rest - B.length before) bs)
             other -> other
  Keeping n pieces
    -- all there at once: a slice of the input
    | null pieces, B.length bs >= n -> Kept (BU.unsafeTake n bs) (BU.unsafeDrop n bs)
    | B.length bs >= n -> Kept (B.concat (reverse (BU.unsafeTake n bs : pieces))) (BU.unsafeDrop n bs)
    | B.null bs -> More reader
    | otherwise -> More (Keeping (n - B.length bs) (piled (B.copy bs) pieces))
  Passing n
    | B.null bs -> More reader
    | otherwise ->
        let k = within n bs
        in Passed (BU.unsafeTake k bs) (pass (n - fromIntegral k)) (BU.unsafeDrop k bs)
  Skipping n
    | B.null bs -> More reader
    | otherwise ->
        let k = within n bs
        in readFrame (skip (n - fromIntegral k)) (BU.unsafeDrop k bs)
  where
    within n b = if n < fromIntegral (B.length b) then fromIntegral n else B.length b
    header b = case decodeVarint b 0 of
      Decoded t i | Decoded n i' <- decodeVarint b i -> Header (FrameType t) n (B.drop i' b)
      -- fewer than 16 octets, or both integers would be there
      _ -> More (InHeader (B.copy b))

-- | A piece on the pile of those before it. Each is a copy, since a slice
-- would hold the whole datagram that it came in, and two are joined
-- when the older is not twice as long as the newer. So each is at least twice
-- as long as the next, and there are only as many as the payload's
-- length has binary digits; and an octet is copied only into a piece half
-- as long again at least, so not often, however the payload was cut.
--
-- The bang, which is for both equations: a copy not yet made would hold
-- the datagram as a slice does.
piled :: ByteString -> [ByteString] -> [ByteString]
piled !new (old : older) | B.length old < 2 * B.length new = piled (old <> new) older
piled new pieces = new : pieces

-- | The octets that a reader holds, in pieces, latest first. For the
-- tests.
held :: Reader -> [ByteString]
held (InHeader b) = [b | not (B.null b)]
held (Keeping _ pieces) = pieces
held _ = []

------------------------------------------------------------------------------
-- Payloads
------------------------------------------------------------------------------

-- | An identifier and a value.
type Setting = (Word64, Word64)

data SettingsFault
  = SettingsCut                      -- ^ it ends inside a setting: H3_FRAME_ERROR
  | SettingTwice !Word64             -- ^ H3_SETTINGS_ERROR
  | SettingFromHTTP2 !Word64         -- ^ H3_SETTINGS_ERROR
  deriving (Eq, Show)

-- | The settings in a SETTINGS frame's payload, known or not, in order.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-10.8
-- # An implementation MUST ensure that the length of a frame exactly matches
-- # the length of the fields it contains.
readSettings :: ByteString -> Either SettingsFault [Setting]
readSettings bs = go S.empty 0
  where
    go seen i
      | i >= B.length bs = Right []
      -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.1
      -- # A frame payload that contains additional bytes
      -- # after the identified fields or a frame payload that terminates before
      -- # the end of the identified fields MUST be treated as a connection
      -- # error of type H3_FRAME_ERROR.
      | Decoded k i1 <- decodeVarint bs i, Decoded v i2 <- decodeVarint bs i1 = setting k v i2
      | otherwise = Left SettingsCut
      where
        setting k v i2
          -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4.1
          -- # Setting identifiers that were defined in [HTTP/2] where there is no
          -- # corresponding HTTP/3 setting have also been reserved
          -- # (Section 11.2.2).  These reserved settings MUST NOT be sent, and
          -- # their receipt MUST be treated as a connection error of type
          -- # H3_SETTINGS_ERROR.
          --
          -- 0x00 is reserved too, but was never one of HTTP/2's: it is ignored,
          -- as any identifier that we do not know.
          | k >= 0x02 && k <= 0x05 = Left (SettingFromHTTP2 k)
          -- = https://www.rfc-editor.org/rfc/rfc9114#section-7.2.4
          -- # The same setting identifier MUST NOT occur more than once in the
          -- # SETTINGS frame.  A receiver MAY treat the presence of duplicate
          -- # setting identifiers as a connection error of type H3_SETTINGS_ERROR.
          | S.member k seen = Left (SettingTwice k)
          | otherwise = ((k, v) :) <$> go (S.insert k seen) i2

-- | The payload of a GOAWAY, MAX_PUSH_ID or CANCEL_PUSH: one identifier,
-- and nothing more (else H3_FRAME_ERROR).
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.1
-- # Each frame's payload MUST contain exactly the fields identified in its
-- # description.
--
-- = https://www.rfc-editor.org/rfc/rfc9114#section-7.1
-- # In particular, redundant length encodings MUST be verified to be
-- # self-consistent; see Section 10.8.
readId :: ByteString -> Maybe Word64
readId bs = case decodeVarint bs 0 of
  Decoded v i | i == B.length bs -> Just v
  _ -> Nothing

-- | The payload of a PRIORITY_UPDATE (RFC 9218, Section 7.2): the stream's
-- or push's identifier, and the Priority Field Value, not yet parsed.
readPriorityUpdate :: ByteString -> Maybe (Word64, ByteString)
readPriorityUpdate bs = case decodeVarint bs 0 of
  Decoded v i -> Just (v, B.drop i bs)
  Incomplete -> Nothing

------------------------------------------------------------------------------
-- Writing
------------------------------------------------------------------------------

-- | A frame's header, for a payload of this length that the caller sends
-- after it.
frameHeader :: FrameType -> Int -> ByteString
frameHeader ty@(FrameType t) n =
  BI.unsafeCreate (frameHeaderLength ty n) $ \p -> () <$ (pokeVarint t p >>= pokeVarint (fromIntegral n))

frameHeaderLength :: FrameType -> Int -> Int
frameHeaderLength (FrameType t) n = varintLength t + varintLength (fromIntegral n)

settingsFrame :: [Setting] -> ByteString
settingsFrame settings = frameHeader SETTINGS (B.length payload) <> payload
  where payload = B.concat [encodeVarint k <> encodeVarint v | (k, v) <- settings]

-- | A GOAWAY with the first stream that will not be served.
goAwayFrame :: Word64 -> ByteString
goAwayFrame sid = frameHeader GOAWAY (varintLength sid) <> encodeVarint sid
