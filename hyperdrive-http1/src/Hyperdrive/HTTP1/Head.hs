{-# LANGUAGE BangPatterns, OverloadedStrings, PatternSynonyms #-}
-- | Parsing the head of an HTTP/1.1 request: the request line and the
-- header section (RFC 9112, Sections 2 to 5).
--
-- The parser is strict wherever RFC 9112 allows a choice, since a
-- server that accepts what others reject, or reads it differently, is
-- how request smuggling works: lines end with CRLF, the request line's
-- parts are separated by single spaces, and lines beginning with
-- whitespace are rejected.
module Hyperdrive.HTTP1.Head
  ( RawRequestHead(..)
  , headFields
  , Limits(..)
  , defaultLimits
  , HeadResult(..)
  , HeadError(..)
  , parseRequestHead
  , quietLength
  , emptyLinesBefore
  , headErrorStatus
    -- * Field lines, also used for trailer sections
  , parseFieldLine
  , checkLine
  , scanFieldLines
  , indexCRLFCRLF
  , indexCRLF
  , breakCRLF
  , allValueOctets
  ) where

import Data.ByteString (ByteString)
import Data.Array (Array, accumArray)
import Data.Array.Base (unsafeAt)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.List (minimumBy)
import Data.Maybe (fromJust)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import Data.Bits (complement, countTrailingZeros, unsafeShiftL, unsafeShiftR, xor, (.&.), (.|.))
import GHC.ByteOrder (ByteOrder(..), targetByteOrder)
import Data.Word (Word64, Word8, byteSwap64)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekByteOff)
import Hyperdrive.Semantics.Field (FieldName, FieldValue, FieldValueError, Fields, mkFieldName, mkFieldValue)
import Hyperdrive.Semantics.Internal (FieldName(..), FieldValue(..), Fields(..))
import Hyperdrive.Semantics.Message (HttpVersion(..))
import Hyperdrive.Semantics.Method (Method, mkMethod)
import Hyperdrive.Semantics.Status (Status, mkStatus, pattern BadRequest, pattern HTTPVersionNotSupported, pattern NotImplemented, pattern URITooLong)
import Hyperdrive.Semantics.Syntax (isOWS, isTChar)

-- | A request head as received. The request target is checked only for
-- its characters here; it is turned into a 'Hyperdrive.Semantics.Target.Target',
-- together with @Host@, in a later step.
data RawRequestHead = RawRequestHead
  { headMethod  :: !Method
  , headTarget  :: !ByteString
  , headVersion :: !HttpVersion
  , headLinesReversed :: ![(FieldName, FieldValue)]
    -- ^ the field lines, the last one first, as reading them leaves
    -- them: the connection sorts them into its own and the
    -- application's from this, so no 'Fields' is built to be taken
    -- apart again
  } deriving (Show)

-- | The header section's fields, in the order received.
headFields :: RawRequestHead -> Fields
headFields = Fields . Seq.fromList . reverse . headLinesReversed

-- | Limits on the head of a request.
data Limits = Limits
  { maxRequestLine  :: !Int  -- ^ octets in the request line, without its CRLF
  , maxFieldSection :: !Int  -- ^ octets in the header section, with its CRLFs
  , maxFields       :: !Int  -- ^ field lines in the header section
  } deriving (Eq, Show)

-- = https://www.rfc-editor.org/rfc/rfc9112#section-3
-- # It is RECOMMENDED that all HTTP senders and recipients
-- # support, at a minimum, request-line lengths of 8000 octets.

-- | A request line of 8 KiB, a header section of 32 KiB and 100 field
-- lines (docs/http1-core-design.md, D4).
defaultLimits :: Limits
defaultLimits = Limits { maxRequestLine = 8192, maxFieldSection = 32768, maxFields = 100 }

data HeadResult
  = HeadIncomplete !Int
    -- ^ no complete head yet. The number is how far the input has been
    -- searched: pass it back with the longer input so that the search
    -- resumes there, rather than starting over on every read.
  | HeadComplete !RawRequestHead !Int
    -- ^ the head, and the number of octets it took (with any empty
    -- lines before it): the body or the next request starts there
  | HeadError !HeadError
  deriving (Show)

data HeadError
  = MethodTooLong                -- ^ a method longer than the request line allows
  | RequestTargetTooLong         -- ^ a request target longer than the request line allows
  | RequestLineTooLong           -- ^ a request line too long for another reason
  | InvalidRequestLine           -- ^ not method SP request-target SP HTTP-version
  | UnsupportedVersion !Int      -- ^ an HTTP major version other than 1
  | BareLineFeed                 -- ^ a line ending in LF without CR
  | BareCarriageReturn           -- ^ a CR not followed by LF
  | LineFolding                  -- ^ a line starting with whitespace: obsolete line folding, or
                                 -- whitespace between the request line and the first field
  | WhitespaceBeforeColon        -- ^ whitespace between a field name and its colon
  | InvalidFieldLine             -- ^ not field-name ":" OWS field-value OWS
  | InvalidFieldValue !FieldValueError
  | FieldSectionTooLarge         -- ^ more octets than 'maxFieldSection'
  | TooManyFields                -- ^ more field lines than 'maxFields'
  deriving (Eq, Show)

-- = https://www.rfc-editor.org/rfc/rfc9112#section-3
-- # A server that receives a method longer than any that it implements
-- # SHOULD respond with a 501
-- # (Not Implemented) status code.  A server that receives a request-
-- # target longer than any URI it wishes to parse MUST respond with a 414
-- # (URI Too Long) status code

-- = https://www.rfc-editor.org/rfc/rfc9110#section-6.2
-- # A server can send a 505
-- # (HTTP Version Not Supported) response if it wishes, for any reason,
-- # to refuse service of the client's major protocol version.

-- = https://www.rfc-editor.org/rfc/rfc9110#section-15.6.6
-- # The 505 (HTTP Version Not Supported) status code indicates that the
-- # server does not support, or refuses to support, the major version of
-- # HTTP that was used in the request message.

-- | The status to respond with, before closing the connection.
-- A header section too large gets 431 (Request Header Fields Too
-- Large, RFC 6585).
headErrorStatus :: HeadError -> Status
headErrorStatus e = case e of
  MethodTooLong          -> NotImplemented
  RequestTargetTooLong   -> URITooLong
  UnsupportedVersion _   -> HTTPVersionNotSupported
  FieldSectionTooLarge   -> requestHeaderFieldsTooLarge
  TooManyFields          -> requestHeaderFieldsTooLarge
  _                      -> BadRequest
  where requestHeaderFieldsTooLarge = fromJust (mkStatus 431)

-- = https://www.rfc-editor.org/rfc/rfc9112#section-2.2
-- # In the interest of robustness, a server that is expecting to receive
-- # and parse a request-line SHOULD ignore at least one empty line (CRLF)
-- # received prior to the request-line.

-- | Parse the head of a request from the start of the input, resuming
-- the search for its end where an earlier, shorter input left off.
--
-- Empty lines before the request line are skipped. The head is parsed
-- once all of it (up to the empty line that ends it) has arrived, but
-- an error is reported as soon as the octet that shows it arrives
-- ('firstHeadError'), so that a head that cannot be valid does not wait
-- for the head timeout.
parseRequestHead :: Limits -> Int -> ByteString -> HeadResult
parseRequestHead limits searched input
  | searched == 0, Just complete <- inOneRead = complete
  | otherwise = case findEnd (max start (searched - 3)) of
      Just end -> parseHead (B.take (end - start) (B.drop start input)) (end + 4)
      Nothing
        | Just e <- firstHeadError limits (max 0 (searched - start)) fromStart -> HeadError e
        | otherwise -> HeadIncomplete (B.length input)
  where
    -- A head that is all here, valid and within the limits, read once:
    -- its end is the empty line the field lines come to, rather than
    -- searched for first. Anything else is left to the search below,
    -- which waits for the rest or finds the error that comes first.
    inOneRead = case indexCRLF fromStart of
      Just k
        | k <= maxRequestLine limits
        , Right (method, target, major, minor) <- parseRequestLine (BU.unsafeTake k fromStart)
        , major == 1
        , Just (fields, after) <- scanLines True (maxFields limits) (BU.unsafeDrop (k + 2) fromStart)
        , B.length fromStart - B.length after - k - 2 <= maxFieldSection limits
        -> Just (HeadComplete (RawRequestHead method target (HttpVersion 1 minor) fields) (B.length input - B.length after))
      _ -> Nothing
    fromStart = B.drop start input
    !start = emptyLinesBefore input
    -- the index of the CRLF CRLF that ends the head, at or after i
    findEnd !i = (+ i) <$> indexCRLFCRLF (B.drop i input)
    parseHead head' consumed =
      let (requestLine, rest) = breakCRLF head'
          fieldLines = if B.null rest then [] else splitLines (B.drop 2 rest)
          -- A head that parses has no CR or LF in it (names are tokens,
          -- values are checked by mkFieldValue, the request line is
          -- visible characters), so the line checks are skipped when it
          -- does, and the field lines are read by scanFieldLines
          -- without splitting them first; any failure takes the full path, which finds
          -- the error that comes first.
          withinLimits = B.length requestLine <= maxRequestLine limits
            && B.length head' + 4 - B.length requestLine - 2 <= maxFieldSection limits
          fast | B.null rest = Just []
               | otherwise   = fst <$> scanLines False (maxFields limits) (B.drop 2 rest)
      in if not withinLimits then full requestLine fieldLines else
         case parseRequestLine requestLine of
           Right (method, target, 1, minor)
             | Just fields <- fast -> HeadComplete (RawRequestHead method target (HttpVersion 1 minor) fields) consumed
           _ -> full requestLine fieldLines
      where
       -- the error a reader meets first, the same as reading in pieces
       -- finds; with none, the head parses
       full requestLine fieldLines
         | Just e <- firstHeadError limits 0 (B.take (B.length head' + 4) (B.drop start input)) = HeadError e
         | otherwise = either HeadError (\h -> HeadComplete h consumed) $ do
             (method, target, _, minor) <- parseRequestLine requestLine
             fields <- mapM parseFieldLine fieldLines
             Right (RawRequestHead method target (HttpVersion 1 minor) (reverse fields))


-- | The length of the empty lines before the request line.
emptyLinesBefore :: ByteString -> Int
emptyLinesBefore input = go 0
  where
    go i | B.take 2 (B.drop i input) == "\r\n" = go (i + 2)
         | otherwise                          = i

-- | For input a head was found incomplete in: the length it can grow to
-- by octets that are neither CR nor LF and still be incomplete, with no
-- error, as 'firstHeadError' finds them. Such octets end no line and
-- show no bare CR or LF, so only a limit can be passed: the request
-- line's, while it is unfinished, and then the field section's. If the
-- input ends in CR, its own length: the next octet shows a bare CR or
-- ends a line. The connection holds such octets without parsing them
-- (space-leak review L-14).
quietLength :: Limits -> ByteString -> Int
quietLength limits input
  | not (B.null input), B.last input == 0x0D = B.length input
  | otherwise = case indexCRLF fromStart of
      Nothing -> start + maxRequestLine limits
      Just k  -> start + k + 2 + maxFieldSection limits
  where
    fromStart = B.drop start input
    start = emptyLinesBefore input

-- | The first error in a head, or in as much of it as has arrived (from
-- the request line on), in the order a reader receiving it one octet at
-- a time meets them: each error belongs to the octet that shows it, and
-- the first such octet decides. A bare LF shows at itself, a bare CR at
-- the octet after it, a line or a header section over its limit at the
-- octet past the limit, an invalid line (or one field line too many) at
-- the LF that ends it, a version we do not serve at the end of the head.
-- On a tie the limit comes first. Lines that ended before @from@ were
-- checked by an earlier call and are not checked again (a client
-- sending an octet at a time would otherwise have every line parsed on
-- every receive).
firstHeadError :: Limits -> Int -> ByteString -> Maybe HeadError
firstHeadError limits from s = case indexCRLF s of
    -- the request line, unfinished (a CR at the end may be the start of
    -- its CRLF, not part of it)
    Nothing -> earliest [ if pendingCR (maxRequestLine limits) then Nothing
                          else overAt (maxRequestLine limits) (lineTooLong (B.take (maxRequestLine limits + 1) s))
                        , bare 0 (B.length s) ]
    Just k
      | from < k + 2, Just e <- requestLine k -> Just e
      | otherwise -> let r = resume (k + 2) in fields k r (B.count 0x0A (BU.unsafeTake (r - k - 2) (BU.unsafeDrop (k + 2) s)))
  where
    -- the request line, ending at e: too long, a bare CR or LF, or invalid
    requestLine e = earliest
      [ if maxRequestLine limits < e then Just (maxRequestLine limits, lineTooLong (B.take (maxRequestLine limits + 1) s)) else Nothing
      , bare 0 e
      , (,) (e + 1) <$> either Just (const Nothing) (parseRequestLine (BU.unsafeTake e s)) ]
    -- the field lines from the line at i (n before it), the request line
    -- ending at k; the field section's limit is passed at its octet
    fields k !i !n = case indexCRLF (BU.unsafeDrop i s) of
        Nothing -> earliest [ overAt sectionOver FieldSectionTooLarge, bare i (B.length s) ]
        -- the empty line: the head is complete
        Just 0 -> earliest
          [ overAt sectionOver FieldSectionTooLarge
          , case parseRequestLine (BU.unsafeTake k s) of
              Right (_, _, major, _) | major /= 1 -> Just (i + 1, UnsupportedVersion major)
              _ -> Nothing ]
        Just m -> case earliest' [ overUpTo sectionOver (i + m + 1) FieldSectionTooLarge
                                 , bare i (i + m)
                                 , (,) (i + m + 1) <$> lineError (BU.unsafeTake m (BU.unsafeDrop i s)) ] of
          Just (_, e) -> Just e
          Nothing -> fields k (i + m + 2) (n + 1)
      where
        sectionOver = k + 2 + maxFieldSection limits
        lineError line
          | n + 1 > maxFields limits = Just TooManyFields
          | otherwise = either Just (const Nothing) (parseFieldLine line)
    -- where to resume: the start of the line that was unfinished when
    -- the input was @from@ octets long (its lines end in CRLF: a bare LF
    -- was refused)
    resume f
      | from <= f = f
      | otherwise = maybe f (\j -> max f (j + 1)) (B.elemIndexEnd 0x0A (BU.unsafeTake (min from (B.length s)) s))
    -- whether the octet at p is a CR that is the last octet so far
    pendingCR p = p == B.length s - 1 && BU.unsafeIndex s p == 0x0D
    -- the octet past a limit, if it has arrived
    overAt p e = if p < B.length s then Just (p, e) else Nothing
    -- the same, within a line whose LF is at j
    overUpTo p j e = if p < B.length s && p <= j then Just (p, e) else Nothing
    -- the first bare LF or bare CR in [a, b): an LF at itself, a CR at
    -- the octet after it, once that has arrived
    bare a b = case B.findIndex (\w -> w == 0x0A || w == 0x0D) (BU.unsafeTake (b - a) (BU.unsafeDrop a s)) of
      Nothing -> Nothing
      Just j
        | BU.unsafeIndex s (a + j) == 0x0A -> Just (a + j, BareLineFeed)
        | a + j + 1 < B.length s -> Just (a + j + 1, BareCarriageReturn)
        | otherwise -> Nothing
    earliest = fmap snd . earliest'
    earliest' cs = case [ c | Just c <- cs ] of
      [] -> Nothing
      found -> Just (minimumBy (comparing fst) found)

lineTooLong :: ByteString -> HeadError
lineTooLong line
  | not (B.elem 0x20 line) = MethodTooLong
  | otherwise              = RequestTargetTooLong

-- | The index of the first CRLF CRLF, or CRLF. A short pattern made
-- breakSubstring roll a word through the input an octet at a time,
-- which for a browser's head of 500 octets cost more than parsing its
-- fields; jumping from CR to CR with memchr passes over the rest.
indexCRLFCRLF, indexCRLF :: ByteString -> Maybe Int
indexCRLFCRLF = indexFromCR 4
indexCRLF = indexFromCR 2

-- | The index of the first CRLF repeated to this many octets (2 or 4).
-- The octets after each CR are compared in place: comparing with
-- isPrefixOf called memcmp for every CR.
-- (Top-level loops taking everything as arguments: as local functions
-- they were closures allocated on every call.)
indexFromCR :: Int -> ByteString -> Maybe Int
indexFromCR !n !bs = fromCR n bs 0

fromCR :: Int -> ByteString -> Int -> Maybe Int
fromCR !n !bs !i = case B.elemIndex 0x0D (BU.unsafeDrop i bs) of
  Nothing -> Nothing
  Just k0 -> let k = i + k0 in if k + n <= B.length bs && follows n bs k 1 then Just k else fromCR n bs (k + 1)

-- | Whether the octets after the CR at k alternate LF, CR, ... up to n.
follows :: Int -> ByteString -> Int -> Int -> Bool
follows !n !bs !k !j
  | j == n    = True
  | otherwise = BU.unsafeIndex bs (k + j) == (if odd j then 0x0A else 0x0D) && follows n bs k (j + 1)

-- | As @B.breakSubstring "\r\n"@.
breakCRLF :: ByteString -> (ByteString, ByteString)
breakCRLF bs = case indexCRLF bs of
  Just k  -> (BU.unsafeTake k bs, BU.unsafeDrop k bs)
  Nothing -> (bs, B.empty)

-- | Split on CRLF.
splitLines :: ByteString -> [ByteString]
splitLines bs = case breakCRLF bs of
  (line, rest) | B.null rest -> [line]
               | otherwise   -> line : splitLines (B.drop 2 rest)

-- | The field lines of a header section (without the CRLF CRLF that
-- ends it), if every line is a valid field line and there are at most
-- this many; 'Nothing' otherwise, for the full path to report. Each
-- line is found with one search for CR (memchr) and checked with one
-- scan of its value. It accepts exactly what 'splitLines', 'checkLine' and
-- 'parseFieldLine' do and gives the same fields: a name of tchars
-- (lower-cased), a colon, and a value of field-vchars, SP and HTAB
-- with the whitespace at either end left out.
scanFieldLines :: Int -> ByteString -> Maybe Fields
scanFieldLines limit section = Fields . Seq.fromList . reverse . fst <$> scanLines False limit section

-- | 'scanFieldLines', or, for a head, the field lines up to the empty
-- line that ends them (each ending with CRLF), with what follows it.
-- The lines are given the last one first.
scanLines :: Bool -> Int -> ByteString -> Maybe ([(FieldName, FieldValue)], ByteString)
scanLines toEmptyLine limit section0 = line 0 [] section0
  where
    line :: Int -> [(FieldName, FieldValue)] -> ByteString -> Maybe ([(FieldName, FieldValue)], ByteString)
    line !count acc s
      | toEmptyLine, B.length s >= 2, BU.unsafeIndex s 0 == 0x0D, BU.unsafeIndex s 1 == 0x0A =
          Just (acc, BU.unsafeDrop 2 s)
      | count >= limit = Nothing
      -- the line ends at the end of the section, or at a CRLF
      | otherwise = case B.elemIndex 0x0D s of
          Nothing -> case fieldLine s of
            Just field | not toEmptyLine -> Just (field : acc, B.empty)
            _ -> Nothing
          Just k
            | k + 1 < B.length s, BU.unsafeIndex s (k + 1) == 0x0A -> case fieldLine (BU.unsafeTake k s) of
                Just field -> line (count + 1) (field : acc) (BU.unsafeDrop (k + 2) s)
                Nothing    -> Nothing
            | otherwise -> Nothing
    fieldLine :: ByteString -> Maybe (FieldName, FieldValue)
    fieldLine l = case nameSpan l of
      spanned
        | B.null name || B.null afterName || BU.unsafeHead afterName /= 0x3A
          || not (allValueOctets raw) -> Nothing
        | otherwise ->
            let !v = trimOWS raw
                !n = if spanned < 0 then lowerName name else name
            in Just (FieldName n, FieldValue v)
        where
          !name = BU.unsafeTake (abs spanned) l
          !afterName = BU.unsafeDrop (abs spanned) l
          raw = BU.unsafeTail afterName
    {-# INLINE fieldLine #-}

-- | A field value without the whitespace around it. The usual line has
-- one space after the colon and none at the end, which two octets
-- show; the searches from either end are for the rest.
trimOWS :: ByteString -> ByteString
trimOWS raw
  | len >= 2, BU.unsafeIndex raw 0 == 0x20, not (isOWS (BU.unsafeIndex raw 1)), not (isOWS (BU.unsafeIndex raw (len - 1))) =
      BU.unsafeDrop 1 raw
  | otherwise = B.dropWhileEnd isOWS (B.dropWhile isOWS raw)
  where len = B.length raw
{-# INLINE trimOWS #-}

-- | A name of tchars (not empty) in lower case: the one copy of a
-- well-known name, or else a new string. A browser's names all have
-- an upper-case letter, and nearly all are well known.
lowerName :: ByteString -> ByteString
lowerName name = among (knownNames `unsafeAt` nameHash name)
  where
    among (known : others)
      | B.length known == B.length name, sameName known name = known
      | otherwise = among others
    among [] = B.map lowerTChar name

-- | Whether a name of tchars is this well-known name, of the same
-- length, in any case: eight octets at a time. A well-known name is
-- of lower-case letters, digits and "-", which all have bit 5 set, and
-- the only tchars that differ from one of those in bit 5 alone are the
-- upper-case letters.
sameName :: ByteString -> ByteString -> Bool
sameName (BI.BS kfp len) (BI.BS nfp _) = BI.accursedUnutterablePerformIO $
  BI.unsafeWithForeignPtr kfp $ \k -> BI.unsafeWithForeignPtr nfp $ \n -> sameOctets k n len 0
{-# INLINE sameName #-}

sameOctets :: Ptr Word8 -> Ptr Word8 -> Int -> Int -> IO Bool
sameOctets !k !n !len = go
  where
    go !i
      | i + 8 <= len = do
          known <- peekByteOff k i :: IO Word64
          w <- peekByteOff n i :: IO Word64
          if w .|. 0x2020202020202020 == known then go (i + 8) else pure False
      | i < len = do
          known <- peekByteOff k i :: IO Word8
          w <- peekByteOff n i :: IO Word8
          if w .|. 0x20 == known then go (i + 1) else pure False
      | otherwise = pure True

lowerTChar :: Word8 -> Word8
lowerTChar w = BU.unsafeIndex nameTable (fromIntegral w)
{-# INLINE lowerTChar #-}

-- | Where a name is in 'knownNames', whatever its case: from its
-- length and its first and last octets.
nameHash :: ByteString -> Int
nameHash name = (B.length name + 3 * lowered (BU.unsafeHead name) + 5 * lowered (BU.unsafeLast name)) .&. 255
  where lowered = fromIntegral . lowerTChar
{-# INLINE nameHash #-}

-- | The names requests usually have, in lower case, each at its 'nameHash'.
knownNames :: Array Int [ByteString]
knownNames = accumArray (flip (:)) [] (0, 255) [ (nameHash n, n) | n <- names, B.all plain n ]
  where
    -- what 'sameName' can compare
    plain w = w >= 0x61 && w <= 0x7A || w >= 0x30 && w <= 0x39 || w == 0x2D
    names =
      [ "accept", "accept-charset", "accept-encoding", "accept-language", "authorization"
      , "cache-control", "connection", "content-encoding", "content-length", "content-type"
      , "cookie", "date", "dnt", "expect", "forwarded", "host", "if-match"
      , "if-modified-since", "if-none-match", "if-range", "if-unmodified-since", "keep-alive"
      , "origin", "pragma", "priority", "proxy-authorization", "range", "referer"
      , "sec-ch-ua", "sec-ch-ua-mobile", "sec-ch-ua-platform", "sec-fetch-dest"
      , "sec-fetch-mode", "sec-fetch-site", "sec-fetch-user", "sec-gpc", "te", "trailer"
      , "transfer-encoding", "upgrade", "upgrade-insecure-requests", "user-agent", "via"
      , "x-forwarded-for", "x-forwarded-host", "x-forwarded-proto", "x-real-ip"
      , "x-requested-with"
      ]
{-# NOINLINE knownNames #-}

-- | For each octet: itself in lower case if it is a tchar, and 0 if it
-- is not (no tchar is 0).
nameTable :: ByteString
nameTable = B.pack [ if isTChar w then toLower w else 0 | w <- [minBound .. maxBound] ]
  where toLower w = if w >= 0x41 && w <= 0x5A then w + 0x20 else w
{-# NOINLINE nameTable #-}

-- | How many tchars the line begins with, negated if any of them is an
-- upper-case letter: one pass. Letters and "-", which most names are
-- made of, are passed over eight at a time; any other octet is looked
-- up in 'nameTable'.
nameSpan :: ByteString -> Int
nameSpan (BI.BS fp len) = BI.accursedUnutterablePerformIO $ BI.unsafeWithForeignPtr fp $ \p ->
  case nameTable of
    BI.BS tfp _ -> BI.unsafeWithForeignPtr tfp $ \table -> nameOctets table p len 0 0
{-# INLINE nameSpan #-}

nameOctets :: Ptr Word8 -> Ptr Word8 -> Int -> Int -> Word64 -> IO Int
nameOctets !table !p !len = go
  where
    go !i !upper
      | i + 8 <= len = do
          w <- littleEndian <$> peekByteOff p i
          -- the octets before the first that is neither a letter nor "-"
          let other = lettersAndHyphens w `xor` highBits
              k = if other == 0 then 8 else countTrailingZeros other `unsafeShiftR` 3
              -- of those, the upper-case letters: bit 5 is not set (taking
              -- in the octets after them would only lower-case a name
              -- that has no need of it)
              before = if other == 0 then complement 0 else (1 `unsafeShiftL` (8 * k)) - 1
              uppers = upper .|. (complement w .&. bit5s .&. before)
          if k == 8 then go (i + 8) uppers else octet (i + k) uppers
      | i >= len = done i upper
      | otherwise = octet i upper
      where
        octet !j !upper' = do
          w <- peekByteOff p j :: IO Word8
          lower <- peekByteOff table (fromIntegral w) :: IO Word8
          if lower == 0 then done j upper' else go (j + 1) (upper' .|. fromIntegral (xor w lower))
    done i upper = pure $! if upper == 0 then i else negate i
    littleEndian w = case targetByteOrder of
      LittleEndian -> w
      BigEndian    -> byteSwap64 w

-- | The high bit of each octet that is a letter or "-". Each test is
-- exact for its octet: with the high bit cleared, no sum carries into
-- the next.
lettersAndHyphens :: Word64 -> Word64
lettersAndHyphens w = (letter .|. hyphen) .&. highBits
  where
    lowered = (w .|. bit5s) .&. lows
    -- "a" (0x61) to "z" (0x7A), and not an octet above 0x7F
    letter = (lowered + 0x1F * ones) .&. complement (lowered + 0x05 * ones) .&. complement w
    -- 0x2D: no bit differs
    differs = w `xor` (0x2D * ones)
    hyphen = complement (((differs .&. lows) + lows) .|. differs)
    ones = 0x0101010101010101
    lows = 0x7F * ones
{-# INLINE lettersAndHyphens #-}

highBits, bit5s :: Word64
highBits = 0x8080808080808080
bit5s = 0x2020202020202020

-- | Whether every octet is a field-vchar, SP or HTAB, eight at a time:
-- a word with no octet below 0x20 and none equal to 0x7F is all valid
-- (both tests are exact for "any octet"); a word with one goes to the
-- octet loop, which allows HTAB and finds what is wrong.
allValueOctets :: ByteString -> Bool
allValueOctets (BI.BS fp len) = BI.accursedUnutterablePerformIO $ BI.unsafeWithForeignPtr fp $ \p ->
  valueWords p len 0
{-# INLINE allValueOctets #-}

-- (top level, rather than local to allValueOctets, where the loops were
-- closures allocated on every call)
valueWords :: Ptr Word8 -> Int -> Int -> IO Bool
valueWords !p !len = go
  where
    go !i
      | i + 8 <= len = do
          w <- peekByteOff p i :: IO Word64
          if suspicious w then valueOctets p i (i + 8) >>= \ok -> if ok then go (i + 8) else pure False
          else go (i + 8)
      | otherwise = valueOctets p i len
    ones = 0x0101010101010101 :: Word64
    highs = 0x8080808080808080 :: Word64
    -- some octet below n (exact for n <= 0x80), or equal to zero
    below n x = (x - ones * n) .&. complement x .&. highs /= 0
    suspicious w = below 0x20 w || below 1 (w `xor` (ones * 0x7F))

valueOctets :: Ptr Word8 -> Int -> Int -> IO Bool
valueOctets !p = go
  where
    go !i !j
      | i >= j = pure True
      | otherwise = do
          o <- peekByteOff p i :: IO Word8
          if isValueOctet o then go (i + 1) j else pure False

-- | field-vchar, SP or HTAB
isValueOctet :: Word8 -> Bool
isValueOctet w = (w >= 0x20 && w /= 0x7F) || w == 0x09

-- = https://www.rfc-editor.org/rfc/rfc9112#section-2.2
-- # A recipient of such a bare CR MUST consider that element to be
-- # invalid or replace each bare CR with SP before processing the element
-- # or forwarding the message.

-- | A line (without its CRLF) may not contain CR or LF.
checkLine :: ByteString -> Either HeadError ()
checkLine line
  | B.elem 0x0A line = Left BareLineFeed
  | B.elem 0x0D line = Left BareCarriageReturn
  | otherwise        = Right ()

-- = https://www.rfc-editor.org/rfc/rfc9112#section-3
-- # request-line   = method SP request-target SP HTTP-version

-- = https://www.rfc-editor.org/rfc/rfc9112#section-2.3
-- # HTTP-version  = HTTP-name "/" DIGIT "." DIGIT
-- # HTTP-name     = %s"HTTP"

-- | The parts of a request line, separated by exactly one space each,
-- with the major and minor version. The request target is any run of
-- visible ASCII characters here; its grammar is checked when it is
-- turned into a target.
parseRequestLine :: ByteString -> Either HeadError (Method, ByteString, Int, Word8)
parseRequestLine line = case parts of
  Just (m, target, v)
    | Just method <- mkMethod m
    , not (B.null target), B.all (\w -> w >= 0x21 && w <= 0x7E) target
    , B.length v == 8, B.take 5 v == "HTTP/", BU.unsafeIndex v 6 == 0x2E  -- "HTTP/" DIGIT "." DIGIT
    , digit (BU.unsafeIndex v 5), digit (BU.unsafeIndex v 7)
    -> Right (method, target, fromIntegral (BU.unsafeIndex v 5 - 0x30), BU.unsafeIndex v 7 - 0x30)
  _ -> Left InvalidRequestLine
  where
    digit w = w >= 0x30 && w <= 0x39
    -- the parts before the first space, between it and the second, and
    -- after that; a third space can only be in the version, which is
    -- then rejected for its form
    parts = do
      i <- B.elemIndex 0x20 line
      let rest = BU.unsafeDrop (i + 1) line
      j <- B.elemIndex 0x20 rest
      Just (BU.unsafeTake i line, BU.unsafeTake j rest, BU.unsafeDrop (j + 1) rest)

-- = https://www.rfc-editor.org/rfc/rfc9112#section-5
-- # field-line   = field-name ":" OWS field-value OWS

-- = https://www.rfc-editor.org/rfc/rfc9112#section-5.1
-- # A
-- # server MUST reject, with a response status code of 400 (Bad Request),
-- # any received request message that contains whitespace between a
-- # header field name and colon.

-- = https://www.rfc-editor.org/rfc/rfc9112#section-5.2
-- # A server that receives an obs-fold in a request message that is not
-- # within a "message/http" container MUST either reject the message by
-- # sending a 400 (Bad Request), preferably with a representation
-- # explaining that obsolete line folding is unacceptable, or replace
-- # each received obs-fold with one or more SP octets prior to
-- # interpreting the field value or forwarding the message downstream.

-- = https://www.rfc-editor.org/rfc/rfc9112#section-2.2
-- # A recipient that receives whitespace between the start-line and the
-- # first header field MUST either reject the message as invalid or
-- # consume each whitespace-preceded line without further processing of
-- # it

-- | A field line. A line that starts with whitespace is rejected: it is
-- either obsolete line folding or whitespace after the request line.
parseFieldLine :: ByteString -> Either HeadError (FieldName, FieldValue)
parseFieldLine line
  | Just (w, _) <- B.uncons line, w == 0x20 || w == 0x09 = Left LineFolding
  | otherwise =
      let (name, rest) = B.span isTChar line
      in case B.uncons rest of
           Just (0x3A, value)
             | Just n <- mkFieldName name -> either (Left . InvalidFieldValue) (\v -> Right (n, v)) (mkFieldValue value)
           Just (w, _)
             | w == 0x20 || w == 0x09, not (B.null name)
             , B.take 1 (B.dropWhile (\x -> x == 0x20 || x == 0x09) rest) == ":" -> Left WhitespaceBeforeColon
           _ -> Left InvalidFieldLine
