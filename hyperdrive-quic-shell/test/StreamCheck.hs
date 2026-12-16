-- | What the stream tests between two shells (part 3d-i) and the runs
-- against aioquic (part 3d-iii) check alike: one copy of each, so that
-- the two cannot drift (Fable's audit of part 3d, L2). The peer script
-- (scripts/aioquic-peer, @payload@) has its own copy of 'payload'.
module StreamCheck
  ( payload
  , kib
  , wrongEchoes
  , halfSteps
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Word (Word64)
import App
import Hyperdrive.QUIC.Connection.Types (StreamId(..))
import Test.QuickCheck

-- | Stream data: a pattern of its own for each stream.
payload :: Word64 -> Int -> ByteString
payload sid n = fst (B.unfoldrN n (\i -> Just (fromIntegral ((i * 7 + fromIntegral sid * 13) `mod` 251), i + 1)) (0 :: Int))

kib :: Num a => a -> a
kib = (* 1024)

-- | The streams whose echo is not the payload, with its fin.
wrongEchoes :: App -> [(Word64, Int)] -> [(Word64, Int)]
wrongEchoes a sent =
  [ (sid, B.length got) | (sid, n) <- sent, let l = streamLog (StreamId sid) a
                        , let got = maybe B.empty slReceived l
                        , got /= payload sid n || not (maybe False slFin l) ]

-- | Each value at least half the window past the one before, and at
-- least one (D6).
halfSteps :: Word64 -> [Word64] -> Property
halfSteps window vs = counterexample (show vs) (not (null vs) .&&. [ (a, b) | (a, b) <- zip (window : vs) vs, b - a < window `div` 2 ] === [])
