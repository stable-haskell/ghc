-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | S1 primop-site probe: catchRetry# with an immediate-retry left branch
-- and a 1-void PAP right branch (STM read plus 7 over a TVar seeded with
-- 10). Covers the left-branch enterNullary and the right-branch
-- CatchRetryFrame resume. Fingerprint 17.
module StmCatchRetryPap (entry) where

import GHC.Exts

stmAct :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
stmAct t s = case readTVar# t s of
  (# s', I# v #) -> (# s', I# (v +# 7#) #)
{-# NOINLINE stmAct #-}

entry :: Int# -> Int#
entry _ = case runRW# (\s0 ->
  case newTVar# (I# 10#) s0 of
    (# s1, t #) ->
      case atomically# (\s -> catchRetry# (\sL -> retry# sL) (stmAct t) s) s1 of
        (# s2, I# r #) -> (# s2, r #)) of
  (# _, x #) -> x
