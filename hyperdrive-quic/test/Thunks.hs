{-# LANGUAGE BangPatterns #-}
-- | The thunks reachable from a value, for the space-leak review's
-- tests: a field left lazy keeps what its thunk refers to alive.
--
-- The walk sees the heap as compiled, so what it finds can depend on
-- optimisation: GHC may evaluate a cheap expression where the source
-- leaves it lazy. The fixes these tests guard are written so that they
-- hold at any level, and the tests pass at -O0 as well.
module Thunks (thunkPaths, thunkPathsForcing, octetsKept) where

import Control.Exception (evaluate)
import GHC.Exts.Heap (Box(..), GenClosure(..), asBox, getClosureData)

-- | The path to each thunk reachable from the value through
-- constructors, as constructor names and pointer-field positions
-- (@Space#2@ is a 'Space''s third pointer field; strict small fields
-- unpacked by optimisation are not pointers, so the numbers can differ
-- between optimisation levels). Functions and other closures are not
-- looked into.
thunkPaths :: a -> IO [[String]]
thunkPaths = thunkPathsForcing (const False)

-- | 'thunkPaths', but a thunk at a path the predicate accepts is
-- evaluated and walked into, for a structure lazy by design, such as the
-- middle of a 'Data.Sequence.Seq', whose elements must still be checked.
-- Walks deeper than 100,000 constructors (a cycle, say) end in a path
-- marked so, which fails the test rather than hanging it.
thunkPathsForcing :: ([String] -> Bool) -> a -> IO [[String]]
thunkPathsForcing force = go (0 :: Int) [] . asBox
  where
    go depth path (Box a)
      | depth > 100000 = pure [reverse ("depth limit" : path)]
      | otherwise = do
          c <- getClosureData a
          let thunk kind
                | force (reverse path) = evaluate a >> go (depth + 1) path (Box a)
                | otherwise = pure [reverse (kind : path)]
          case c of
            ThunkClosure{}    -> thunk "thunk"
            APClosure{}       -> thunk "thunk"
            SelectorClosure{} -> thunk "selector thunk"
            IndClosure{indirectee = b}        -> go depth path b
            BlackholeClosure{indirectee = b}  -> go depth path b
            ConstrClosure{ptrArgs = bs, name = n} ->
              concat <$> mapM (\(i, b) -> go (depth + 1) ((n ++ "#" ++ show i) : path) b) (zip [0 :: Int ..] bs)
            _                 -> pure []

-- | The octets of heap reachable from the value through constructors and
-- arrays: a 'Data.ByteString.ByteString''s whole buffer, however short a
-- slice of it is kept. What is shared is counted each time it is met.
octetsKept :: a -> IO Int
octetsKept = go (0 :: Int) (0 :: Int) . (: []) . asBox
  where
    go n !total boxes = case boxes of
      [] -> pure total
      _ | n > 20000000 -> pure maxBound
      Box a : rest -> do
        c <- getClosureData a
        case c of
          IndClosure{indirectee = b}       -> go (n + 1) total (b : rest)
          BlackholeClosure{indirectee = b} -> go (n + 1) total (b : rest)
          ConstrClosure{ptrArgs = bs, dataArgs = ws} -> go (n + 1) (total + 8 * (1 + length bs + length ws)) (bs ++ rest)
          ArrWordsClosure{bytes = k}       -> go (n + 1) (total + 16 + fromIntegral k) rest
          MutArrClosure{mccPayload = bs}   -> go (n + 1) (total + 24 + 8 * length bs) (bs ++ rest)
          SmallMutArrClosure{mccPayload = bs} -> go (n + 1) (total + 16 + 8 * length bs) (bs ++ rest)
          _                                -> go (n + 1) (total + 16) rest
