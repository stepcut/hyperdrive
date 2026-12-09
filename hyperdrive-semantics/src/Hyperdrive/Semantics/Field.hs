{-# LANGUAGE OverloadedStrings #-}
-- | Fields (RFC 9110, Section 5)
module Hyperdrive.Semantics.Field
  ( -- * Field names
    FieldName
  , mkFieldName
  , fieldNameBytes
    -- * Field values
  , FieldValue
  , FieldValueError(..)
  , mkFieldValue
  , fieldValueBytes
  , combineValues
    -- * Field sections
  , Fields
  , emptyFields
  , fieldsFromList
  , fieldsToList
  , appendField
  , partitionFields
  , lookupSingleton
  , RepeatedField(..)
  , lookupFirst
  , lookupAll
    -- * Common field names
  , hConnection
  , hContentLength
  , hContentType
  , hHost
  , hSetCookie
  , hTransferEncoding
    -- * Field names with underscores
  , UnderscoreFields(..)
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Foldable (toList)
import Data.Maybe (listToMaybe)
import Data.Sequence ((|>))
import qualified Data.Sequence as Seq
import Data.Word (Word8)
import Hyperdrive.Semantics.Internal (FieldName(..), FieldValue(..), Fields(..))
import Hyperdrive.Semantics.Syntax (isFieldVChar, isOWS, isToken)

------------------------------------------------------------------------------
-- Field names
------------------------------------------------------------------------------

-- = https://www.rfc-editor.org/rfc/rfc9110#section-5.1
-- # field-name     = token
-- # Field names are case-insensitive

-- | Validate a field name. Because field names are case-insensitive,
-- the name is normalized to lower case, which is also the form that
-- HTTP/2 and HTTP/3 require on the wire.
mkFieldName :: ByteString -> Maybe FieldName
mkFieldName bs
  -- most names on the wire are already lower case (always, in HTTP/2
  -- and HTTP/3); those are not copied
  | isToken bs = Just (FieldName (if B.any isUpper bs then B.map toLower bs else bs))
  | otherwise  = Nothing
  where
    isUpper :: Word8 -> Bool
    isUpper w = w >= 0x41 && w <= 0x5A
    toLower :: Word8 -> Word8
    toLower w
      | isUpper w = w + 0x20
      | otherwise = w

-- | the field name, in lower case
fieldNameBytes :: FieldName -> ByteString
fieldNameBytes (FieldName bs) = bs

hConnection, hContentLength, hContentType, hHost, hSetCookie, hTransferEncoding :: FieldName
hConnection       = FieldName "connection"
hContentLength    = FieldName "content-length"
hContentType      = FieldName "content-type"
hHost             = FieldName "host"
hSetCookie        = FieldName "set-cookie"
hTransferEncoding = FieldName "transfer-encoding"

------------------------------------------------------------------------------
-- Field values
------------------------------------------------------------------------------

data FieldValueError
  = ContainsCRLFNUL -- ^ the value contains CR, LF or NUL
  | ContainsCTL     -- ^ the value contains some other control character
  deriving (Eq, Show)

-- = https://www.rfc-editor.org/rfc/rfc9110#section-5.5
-- # field-value    = *field-content
-- # field-content  = field-vchar
-- # [ 1*( SP / HTAB / field-vchar ) field-vchar ]

-- = https://www.rfc-editor.org/rfc/rfc9110#section-5.5
-- # When
-- # a specific version of HTTP allows such whitespace to appear in a
-- # message, a field parsing implementation MUST exclude such whitespace
-- # prior to evaluating the field value.

-- = https://www.rfc-editor.org/rfc/rfc9110#section-5.5
-- # Field values containing CR, LF, or NUL characters are invalid and
-- # dangerous, due to the varying ways that implementations might parse
-- # and interpret those characters; a recipient of CR, LF, or NUL within
-- # a field value MUST either reject the message or replace each of those
-- # characters with SP before further processing or forwarding of that
-- # message.

-- = https://www.rfc-editor.org/rfc/rfc9110#section-5.5
-- = type=exception
-- = reason=Other control characters are rejected too: a server has no safe context in which to retain them.
-- # Field values containing other CTL characters are also
-- # invalid; however, recipients MAY retain such characters for the sake
-- # of robustness when they appear within a safe context (e.g., an
-- # application-specific quoted string that will not be processed by any
-- # downstream HTTP parser).

-- | Validate a field value as received from the wire.
--
-- Leading and trailing whitespace is removed. Values containing CR,
-- LF or NUL are rejected rather than repaired. Values containing any
-- other control character are also rejected: we do not take up the
-- option to retain them.
--
-- RFC 9110 requires rejecting the whole /message/, not just the field
-- line, so a 'Left' must lead to the request being refused (typically
-- with 400 Bad Request). Dropping the field line and carrying on is
-- neither of the two behaviours the RFC allows.
mkFieldValue :: ByteString -> Either FieldValueError FieldValue
mkFieldValue bs
  -- one pass for a valid value; which error, only for an invalid one
  | B.all (\w -> isFieldVChar w || isOWS w) v   = Right (FieldValue v)
  | B.any isCRLFNUL v                            = Left ContainsCRLFNUL
  | otherwise                                    = Left ContainsCTL
  where
    v = stripOWS bs
    isCRLFNUL w = w == 0x0D || w == 0x0A || w == 0x00

stripOWS :: ByteString -> ByteString
stripOWS = B.dropWhileEnd isOWS . B.dropWhile isOWS

fieldValueBytes :: FieldValue -> ByteString
fieldValueBytes (FieldValue bs) = bs

-- = https://www.rfc-editor.org/rfc/rfc9110#section-5.3
-- # A recipient MAY combine multiple field lines within a field section
-- # that have the same field name into one field line, without changing
-- # the semantics of the message, by appending each subsequent field line
-- # value to the initial field line value in order, separated by a comma
-- # (",") and optional whitespace (OWS, defined in Section 5.6.3).  For
-- # consistency, use comma SP.

-- | Combine the values of several field lines with the same name into
-- a single value. Returns 'Nothing' for an empty list.
--
-- This is only meaningful for fields whose definition allows a
-- comma-separated list. Notably, @Set-Cookie@ does not.
combineValues :: [FieldValue] -> Maybe FieldValue
combineValues [] = Nothing
combineValues vs =
  -- an empty value at either end would leave a stray SP behind
  Just (FieldValue (stripOWS (B.intercalate ", " (map fieldValueBytes vs))))

------------------------------------------------------------------------------
-- Field sections
------------------------------------------------------------------------------

-- = https://www.rfc-editor.org/rfc/rfc9110#section-5.3
-- # The order in which field lines with the same name are received is
-- # therefore significant to the interpretation of the field value

emptyFields :: Fields
emptyFields = Fields Seq.empty

fieldsFromList :: [(FieldName, FieldValue)] -> Fields
fieldsFromList = Fields . Seq.fromList

-- | the field lines, in order
fieldsToList :: Fields -> [(FieldName, FieldValue)]
fieldsToList (Fields fs) = toList fs

-- | add a field line after all existing field lines. /O(1)/
appendField :: FieldName -> FieldValue -> Fields -> Fields
appendField n v (Fields fs) = Fields (fs |> (n, v))

-- | The field lines whose names satisfy the predicate, and the others,
-- each in their original order. /O(n)/
partitionFields :: (FieldName -> Bool) -> Fields -> (Fields, Fields)
partitionFields p (Fields fs) = case Seq.partition (p . fst) fs of
  (yes, no) -> (Fields yes, Fields no)

-- = https://www.rfc-editor.org/rfc/rfc9110#section-8.3
-- # Although Content-Type is defined as a singleton field, it is
-- # sometimes incorrectly generated multiple times, resulting in a
-- # combined field value that appears to be a list.  Recipients often
-- # attempt to handle this error by using the last syntactically valid
-- # member of the list, leading to potential interoperability and
-- # security issues if different implementations have different error
-- # handling behaviors.

-- = https://www.rfc-editor.org/rfc/rfc9110#section-5.5
-- # This is true for both list-based and singleton fields, since
-- # a singleton field might be erroneously sent with multiple members and
-- # detecting such errors improves interoperability.

-- | A singleton field appeared on more than one field line.
newtype RepeatedField = RepeatedField FieldName
  deriving (Eq, Show)

-- | The value of a singleton field: one that may appear at most once,
-- such as @Host@, @Content-Type@ or @Authorization@. More than one
-- field line with the name is an error rather than a choice.
--
-- This is the lookup to use for any field that is not list-based.
-- Taking the first or the last of several lines is what makes duplicate
-- fields dangerous: a component in front of the server, such as a
-- proxy, cache or firewall, may make the opposite choice, and then the
-- two act on different values.
--
-- This only detects repeated field lines. A single line carrying
-- several members (@Content-Type: text/plain, text/html@) can only be
-- detected by the parser for that field, since some singleton fields,
-- such as @Date@, legitimately contain commas. /O(n)/
lookupSingleton :: FieldName -> Fields -> Either RepeatedField (Maybe FieldValue)
lookupSingleton n fs =
  case lookupAll n fs of
    []  -> Right Nothing
    [v] -> Right (Just v)
    _   -> Left (RepeatedField n)

-- | The value of the first field line with this name, ignoring any
-- others. For singleton fields use 'lookupSingleton' instead: silently
-- picking one of several values is unsafe. /O(n)/
lookupFirst :: FieldName -> Fields -> Maybe FieldValue
lookupFirst n = listToMaybe . lookupAll n

-- | the values of every field line with this name, in order. /O(n)/
lookupAll :: FieldName -> Fields -> [FieldValue]
lookupAll n (Fields fs) = reverse (foldl' (\acc (n', v) -> if n' == n then v : acc else acc) [] fs)

------------------------------------------------------------------------------
-- Field names with underscores
------------------------------------------------------------------------------

-- = https://www.rfc-editor.org/rfc/rfc9110#section-17.10
-- # For example, if an attacker were to send a field named
-- # "Transfer_Encoding", a naive interface might map that to the same
-- # variable name as the "Transfer-Encoding" field, resulting in a
-- # potential request smuggling vulnerability (Section 11.2 of
-- # [HTTP/1.1]).
--
-- = https://www.rfc-editor.org/rfc/rfc9110#section-17.10
-- # For
-- # example, a field with an unusual name character might result in the
-- # request being blocked, the specific field being removed, or the name
-- # being passed with a different prefix to distinguish it from other
-- # fields.

-- | What a server does with a request header field whose name contains
-- @_@ (docs/design-notes.md, P7). Gateway interfaces such as CGI map
-- @-@ to @_@, so @Content_Length@ and @Content-Length@ can reach an
-- application as the same variable. Fields the protocol layer
-- interprets itself are never affected: @Transfer_Encoding@ is not
-- @Transfer-Encoding@ to it.
data UnderscoreFields
  = AllowUnderscores   -- ^ passed to the application like any other field
  | DropUnderscores    -- ^ removed from the request (the default, as nginx does)
  | RefuseUnderscores  -- ^ the request answered with 400 (Bad Request)
  deriving (Eq, Show)
