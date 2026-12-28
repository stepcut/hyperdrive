{-# LANGUAGE BangPatterns #-}

-- | A step with the shell's part in it: each 'DeriveNextKeys' answered
-- in place. A step that asks for keys sends nothing and sets no timer,
-- but leaves both to the answer's step, so a test that doesn't answer
-- sees neither.
module Answered (stepAnswered, feedAnswered) where

import Hyperdrive.QUIC.Connection
import Hyperdrive.QUIC.Connection.Types
import Hyperdrive.QUIC.Keys (KeyId (..))
import Hyperdrive.QUIC.Time (Time)

-- | The next generation's key is the old one's number plus 100, so where
-- the 1-RTT keys are 5 (read) and 6 (write), theirs are 105 and 106.
stepAnswered :: Time -> Input -> Conn -> (Conn, [Output])
stepAnswered t i c0 = let (c, outs) = step t i c0 in foldl' answer (c, []) outs
  where
    answer (!c, acc) o = case o of
      DeriveNextKeys (KeyId k) ->
        let (c', o') = stepAnswered t (KeysDerived (KeyId k) (KeyId (k + 100))) c in (c', acc ++ [o] ++ o')
      _ -> (c, acc ++ [o])

-- | Several, one after the other: the connection after, with all they
-- asked for.
feedAnswered :: Time -> [Input] -> Conn -> (Conn, [Output])
feedAnswered t ins c0 = foldl' (\(c, outs) i -> let (c', o) = stepAnswered t i c in (c', outs ++ o)) (c0, []) ins
