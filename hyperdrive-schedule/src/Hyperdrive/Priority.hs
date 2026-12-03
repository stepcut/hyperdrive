-- | Extensible priorities (RFC 9218): a response's urgency and whether
-- it is incremental. Nothing HTTP-version-specific here, so that the
-- HTTP/2 core and the QUIC transport share it with the scheduler
-- (docs/quic-design.md, Q1); reading the parameters from a @Priority@
-- field is in "Hyperdrive.Semantics.Priority".
module Hyperdrive.Priority
  ( Priority
  , priorityUrgency
  , priorityIncremental
  , mkPriority
  , defaultPriority
  ) where

-- | A response's priority: urgency 0 (first) to 7 (last), and whether
-- the client can use it in parts. Made only with 'mkPriority', so the
-- urgency is always in range.
data Priority = Priority !Int !Bool
  deriving (Eq, Ord, Show)

priorityUrgency :: Priority -> Int
priorityUrgency (Priority u _) = u

priorityIncremental :: Priority -> Bool
priorityIncremental (Priority _ i) = i

mkPriority :: Int -> Bool -> Maybe Priority
mkPriority u i
  | u >= 0 && u <= 7 = Just (Priority u i)
  | otherwise = Nothing

-- = https://www.rfc-editor.org/rfc/rfc9218#section-4.1
-- # The urgency (u) parameter value is Integer (see Section 3.3.1 of
-- # [STRUCTURED-FIELDS]), between 0 and 7 inclusive, in descending order
-- # of priority.  The default is 3.
--
-- = https://www.rfc-editor.org/rfc/rfc9218#section-4.2
-- # The default value of the incremental parameter is false (0).
defaultPriority :: Priority
defaultPriority = Priority 3 False
