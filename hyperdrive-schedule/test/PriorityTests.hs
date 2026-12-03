-- | The priority type's range and defaults (RFC 9218 Sections 4.1, 4.2).
module PriorityTests (priorityTests) where

import Hyperdrive.Priority
import Test.QuickCheck
import Test.Tasty
import Test.Tasty.QuickCheck (testProperty)

priorityTests :: TestTree
priorityTests = testGroup "Priority (RFC 9218)"
  [ testProperty "urgency only 0 to 7, and the defaults" (once urgencies) ]

-- = https://www.rfc-editor.org/rfc/rfc9218#section-4.1
-- # The urgency (u) parameter value is Integer (see Section 3.3.1 of
-- # [STRUCTURED-FIELDS]), between 0 and 7 inclusive, in descending order
-- # of priority.  The default is 3.
--
-- = https://www.rfc-editor.org/rfc/rfc9218#section-4.2
-- # The default value of the incremental parameter is false (0).
urgencies :: Property
urgencies = conjoin
  [ (priorityUrgency <$> mkPriority u False) === (if u >= 0 && u <= 7 then Just u else Nothing)
  | u <- [-2 .. 9] ]
  .&&. priorityUrgency defaultPriority === 3
  .&&. priorityIncremental defaultPriority === False
