{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | An 'IORef' that many threads change.
module Hyperdrive.Server.EditRef (editRef) where

import GHC.Exts (casMutVar#, readMutVar#)
import GHC.IO (IO(..))
import GHC.IORef (IORef(..))
import GHC.STRef (STRef(..))

-- | As 'Data.IORef.atomicModifyIORef'', but the new value is evaluated
-- before it is put in, and then only if the old one is still there; if
-- not, it begins again. So the function can run more than once.
--
-- @atomicModifyIORef'@ puts in a thunk, and evaluates it after. A thread
-- that loses its capability in between holds up whoever comes next, whose
-- thunk holds up the one after; and once they can go on, each waits for a
-- turn at the back of its run queue. With the CPUs busy such a chain has
-- held up every timer of a process for more than a second (GHC's #9809,
-- in its timer manager; docs/quic-design.md, "The timers").
--
-- The function must be quick, and the changes not without a pause: one
-- that takes longer than those of other threads can be too late each time.
--
-- The old value is compared by its address. Opaque, so that GHC
-- cannot take the value apart, or use the evaluated value's own address,
-- which may be another than the one that was read: it would then try for
-- ever.
editRef :: IORef a -> (a -> (a, b)) -> IO b
editRef (IORef (STRef ref)) f = IO go
  where
    go s0 = case readMutVar# ref s0 of
      (# s1, old #) -> case f old of
        (new, b) -> new `seq` case casMutVar# ref old new s1 of
          (# s2, 0#, _ #) -> (# s2, b #)
          (# s2, _, _ #) -> go s2
{-# OPAQUE editRef #-}
