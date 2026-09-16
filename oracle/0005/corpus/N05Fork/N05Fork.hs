-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | fork# of a thread whose result is discarded; the parent returns n without
-- synchronising, so the native run is deterministic. The forked action is a
-- top-level NOINLINE function, not a lambda, so no let-bound closure stands
-- between admission and the primop.
module N05Fork (entry) where

import GHC.Exts

child :: State# RealWorld -> (# State# RealWorld, Int #)
child s = (# s, I# 0# #)
{-# NOINLINE child #-}

entry :: Int# -> Int#
entry n = case runRW# (\s -> case fork# child s of (# s2, _ #) -> (# s2, n #)) of
  (# _, r #) -> r
