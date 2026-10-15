-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Compiled entry corpus for the fd-wait Haskell proof.
--
-- STATUS: adopted; oracle capture + JVM differential owned by Main.
-- Arms 0-1 cover the tail stdio shapes; 3-6 cover non-tail waits
-- with live word/ref continuations (emitter extent/frame review);
-- 2 and 7 pin the default arm. NON-THREADED oracle profile with
-- stdin at EOF (</dev/null): arm 1/4/6 observe EOF-ready without
-- consuming bytes. Full pipe-matrix coverage (empty/readable/EOF/
-- full, cancel, lifecycle) lives in FdWaitCheck, not here.
module FdWaitEntry (entry) where

import GHC.Exts

-- Fingerprint (native oracle, EOF stdin): 0 -> 1, 1 -> 0, 2 -> DEF,
-- 3 -> 103, 4 -> 204, 5 -> 42, 6 -> 8, 7 -> DEF, 8 -> 6.
entry :: Int# -> Int#
entry n = case n of
  0# -> waitWriteFd 1#
  1# -> waitReadFd 0#
  2# -> 987654321#
  3# -> nonTailWrite 3#
  4# -> nonTailRead 4#
  5# -> liveRefWrite 41#
  6# -> liveRefRead 7#
  7# -> 987654321#
  8# -> forkRepro 0#
  _ -> 987654321#

{-# NOINLINE waitWriteFd #-}
waitWriteFd :: Int# -> Int#
waitWriteFd fd =
  case runRW# (\s0 -> case waitWrite# fd s0 of
      s1 -> (# s1, fd #)) of
    (# _, v #) -> v

{-# NOINLINE waitReadFd #-}
waitReadFd :: Int# -> Int#
waitReadFd fd =
  case runRW# (\s0 -> case waitRead# fd s0 of
      s1 -> (# s1, fd #)) of
    (# _, v #) -> v

-- | Non-tail write wait: @tag@ is live across the call and observed
-- after (3 -> 103). The wait sits in scrutinee position with a
-- non-trivial continuation (ToBlock/Scrut, never Tail).
{-# NOINLINE nonTailWrite #-}
nonTailWrite :: Int# -> Int#
nonTailWrite tag =
  case runRW# (\s0 -> case waitWrite# 1# s0 of
      s1 -> (# s1, tag +# 100# #)) of
    (# _, v #) -> v

-- | Non-tail read wait on EOF stdin: @tag@ live across (4 -> 204).
{-# NOINLINE nonTailRead #-}
nonTailRead :: Int# -> Int#
nonTailRead tag =
  case runRW# (\s0 -> case waitRead# 0# s0 of
      s1 -> (# s1, tag +# 200# #)) of
    (# _, v #) -> v

{-# NOINLINE mkThunk #-}
mkThunk :: Int# -> Int
mkThunk x = I# (x +# 1#)

-- | Live lifted reference across a write wait: the thunk is used
-- only after (41 -> 42), so it must survive uncollected.
{-# NOINLINE liveRefWrite #-}
liveRefWrite :: Int# -> Int#
liveRefWrite n =
  let t = mkThunk n
   in case runRW# (\s0 -> case waitWrite# 1# s0 of
          s1 -> (# s1, () #)) of
        _ -> case t of I# v -> v

-- | Live lifted reference across an EOF-stdin read wait (7 -> 8).
{-# NOINLINE liveRefRead #-}
liveRefRead :: Int# -> Int#
liveRefRead n =
  let t = mkThunk n
   in case runRW# (\s0 -> case waitRead# 0# s0 of
          s1 -> (# s1, () #)) of
        _ -> case t of I# v -> v

-- | Child-wait/root-MVar reproducer (8 -> 6): the root forks a
-- child that wait-reads fd 0 then hands 6 over an MVar while the
-- root takeMVars. Under EOF stdin the child observes EOF-ready
-- (structural fork/wait/MVar integration); the true parked-child
-- scheduling (root MVar-blocked, child FD-lane-blocked, foreign
-- root pending) is covered deterministically with real pipes in
-- FdWaitCheck, where stdin cannot be both live-empty and
-- oracle-deterministic for one process.
{-# NOINLINE forkRepro #-}
forkRepro :: Int# -> Int#
forkRepro _ =
  case runRW# (\s0 -> case newMVar# s0 of
      (# s1, done #) -> case fork# (forkChild done) s1 of
        (# s2, _tid #) -> case takeMVar# done s2 of
          (# s3, I# v #) -> (# s3, v #)) of
    (# _, v #) -> v

{-# NOINLINE forkChild #-}
forkChild :: MVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int# #)
forkChild done s0 = case waitRead# 0# s0 of
  s1 -> case putMVar# done (I# 6#) s1 of
    s2 -> (# s2, 0# #)
