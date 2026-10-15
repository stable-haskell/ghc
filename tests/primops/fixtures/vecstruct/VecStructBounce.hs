-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Vector-live-over-bounce consumer source for the SIMD struct slice
-- (Goal 0024 SIMD-S1 STRUCT lane, Lane B).
--
-- The STRUCT soundness review requires a real-path probe with a valid
-- compiled vector live across a real generated bounce (INV-STACK-003:
-- no unique live Haskell state may exist only in Java frames at a safe
-- point). This module provides both halves of that probe in the
-- established @MVarBlockCont@ shape:
--
-- * 'entry' is the febuild-able @Int# -> Int#@ twin: a @DoubleX2#@
--   floating-carrier vector is built before, and consumed after, a
--   non-parking @MVar#@ roundtrip (the MVar is pre-filled, so the take
--   never parks on this tip). The vector value is used on both sides of
--   the take, hence live across it; the coordinator's O0/O1 JSTG check
--   must prove the liveness survives (a sunk construction would vacate
--   the probe).
-- * 'blockingMain' is the TRUE parking shape: an empty-MVar take with
--   the same floating-carrier vector live across it, released by a
--   @forkIO@ barrier. It runs natively once the coordinator adds the
--   driver leg; the JVM half needs @fork#@ lowering plus a
--   scheduler-driving runner (both coordinator-owned: @fork#@ is not
--   lowered on this tip, and the reg_suite @--haskell@ runner drives a
--   bare Fiber with no scheduler).
--
-- Lane observation mirrors the adopted slice (@double2Int#@ folds over
-- finite lanes); exact bitwise lane transport is pinned by
-- @VecStructCheck@/@VecStructEmitCheck@, not here. Execution is
-- coordinator-owned; this source is parked unexecuted in the authoring
-- lane.
module VecStructBounce (entry, blockingMain) where

import GHC.Exts
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)

-- | NOINLINE floating-carrier vector builder: pinning the construction
-- behind a call boundary keeps GHC from proving it foldable; liveness
-- across the take below comes from using the value on both sides.
{-# NOINLINE mkVec #-}
mkVec :: Int# -> DoubleX2#
mkVec n = packDoubleX2# (# (+##) (int2Double# n) 0.5##, (+##) (int2Double# n) 1.5## #)

-- | Non-parking twin: pre-filled MVar roundtrip with the vector live
-- across the take (used above via @d0@ and below via @e0@/@e1@, so the
-- construction cannot sink past the take without cloning). Deterministic
-- in @n@ on both legs; the final state is dropped (established worker
-- idiom).
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case newMVar# realWorld# of
  (# s0, m #) ->
    let v = mkVec n
    in case unpackDoubleX2# v of
      (# d0, _ #) -> case putMVar# m (I# (double2Int# d0)) s0 of
        s1 -> case takeMVar# m s1 of
          (# _, I# t #) -> case unpackDoubleX2# v of
            (# e0, e1 #) -> double2Int# e0 +# double2Int# e1 +# t

-- | True parking shape (native driver; future JVM shape): the take
-- blocks on an empty MVar until the @forkIO@ barrier puts, with the
-- floating-carrier vector live across the park.
blockingMain :: IO ()
blockingMain = do
  m <- newEmptyMVar
  _ <- forkIO (putMVar m (I# 7#))
  let v = mkVec 3#
  (I# t) <- takeMVar m
  case unpackDoubleX2# v of
    (# d0, d1 #) -> print (I# (double2Int# d0 +# double2Int# d1 +# t))
