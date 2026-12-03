{-# LANGUAGE OverloadedStrings #-}
-- | Extensible priorities (RFC 9218): the urgency and incremental
-- parameters, read from the @Priority@ field or a PRIORITY_UPDATE
-- frame's value (docs/priorities-design.md, P2). Shared by HTTP/2 and
-- HTTP/3. The 'Priority' type itself is in "Hyperdrive.Priority"
-- (hyperdrive-schedule), re-exported here.
module Hyperdrive.Semantics.Priority
  ( Priority
  , priorityUrgency
  , priorityIncremental
  , mkPriority
  , defaultPriority
  , PriorityParams(..)
  , noParams
  , parsePriorityParams
  , applyParams
  ) where

import Data.ByteString (ByteString)
import Hyperdrive.Priority
import Hyperdrive.Semantics.StructuredField

-- | The parameters a field value names; those it does not name are
-- 'Nothing'. What that means differs: defaults in a request and in
-- PRIORITY_UPDATE (Sections 4 and 7), the client's values kept in a
-- response (Section 8).
data PriorityParams = PriorityParams
  { paramUrgency     :: !(Maybe Int)
  , paramIncremental :: !(Maybe Bool)
  } deriving (Eq, Show)

noParams :: PriorityParams
noParams = PriorityParams Nothing Nothing

-- | The parameters of a @Priority@ field's lines, or of a PRIORITY_UPDATE
-- frame's value (one line); 'Nothing' if they are not a Dictionary, and
-- then the field is as if absent (RFC 9651, Section 4.2).
--
-- = https://www.rfc-editor.org/rfc/rfc9218#section-4
-- # Receivers parse the Dictionary as described in Section 4.2 of
-- # [STRUCTURED-FIELDS].  Where the Dictionary is successfully parsed,
-- # this document places the additional requirement that unknown priority
-- # parameters, priority parameters with out-of-range values, or values
-- # of unexpected types MUST be ignored.
parsePriorityParams :: [ByteString] -> Maybe PriorityParams
parsePriorityParams fieldLines = do
  dict <- parseDictionary (combineFieldLines fieldLines)
  pure PriorityParams
    { paramUrgency = case dictionaryMember "u" dict of
        Just (MemberItem (Item (SFInteger u) _)) | u >= 0 && u <= 7 -> Just (fromInteger u)
        _ -> Nothing
    , paramIncremental = case dictionaryMember "i" dict of
        Just (MemberItem (Item (SFBoolean i) _)) -> Just i
        _ -> Nothing
    }

-- | The parameters named replace those of the priority given; the rest
-- are kept, and so is the urgency if one named is out of range. Over
-- 'defaultPriority', a request's or a PRIORITY_UPDATE's priority:
--
-- = https://www.rfc-editor.org/rfc/rfc9218#section-4
-- # When receiving an HTTP request that does not carry these
-- # priority parameters, a server SHOULD act as if their default values
-- # were specified.
--
-- = https://www.rfc-editor.org/rfc/rfc9218#section-7
-- # A PRIORITY_UPDATE frame communicates a complete set of all priority
-- # parameters in the Priority Field Value field.  Omitting a priority
-- # parameter is a signal to use its default value.
--
-- Over the client's, a response's (P4):
--
-- = https://www.rfc-editor.org/rfc/rfc9218#section-8
-- # The absence of a priority parameter in an HTTP response indicates the
-- # server's disinterest in changing the client-provided value.
applyParams :: PriorityParams -> Priority -> Priority
applyParams (PriorityParams u i) p0 =
  maybe p0 id (mkPriority urgency incremental) -- always in range
  where
    urgency = maybe (priorityUrgency p0) priorityUrgency (u >>= \u' -> mkPriority u' (priorityIncremental p0))
    incremental = maybe (priorityIncremental p0) id i
