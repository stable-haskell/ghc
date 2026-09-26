-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: atomically# / catchRetry# / retry# / readTVar# / newTVar#.
-- Fingerprint 2 (RO StmOrElse shape). Left builds its own TVar so catchRetry#
-- arguments stay top-level (no free-var PAP).
module StmOrElse (entry) where

import GHC.Exts

left :: State# RealWorld -> (# State# RealWorld, Int #)
left s0 =
  case newTVar# (I# 0#) s0 of
    (# s1, t #) ->
      case readTVar# t s1 of
        (# s2, I# x #) ->
          case x of
            0# -> retry# s2
            _  -> (# s2, I# 1# #)
{-# NOINLINE left #-}

right :: State# RealWorld -> (# State# RealWorld, Int #)
right s = (# s, I# 2# #)
{-# NOINLINE right #-}

body :: State# RealWorld -> (# State# RealWorld, Int #)
body s = catchRetry# left right s
{-# NOINLINE body #-}

entry :: Int# -> Int#
entry _ = case runRW# (\s -> atomically# body s) of
  (# _, I# r #) -> r
