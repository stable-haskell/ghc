-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module YieldEntry (entry) where

import GHC.Exts

-- Entry-style differential corpus for the yield# T0 slice: arms 0-3 run
-- a bounded yield loop N times and return the trip count, proving the
-- continuation resumes with live vars intact across every yield. State
-- is threaded explicitly off realWorld# (no runRW#, no IO unwrap).
-- N=0 is the no-yield control through the same code. All NOINLINE.

{-# NOINLINE yieldN #-}
yieldN :: Int# -> Int#
yieldN n = case go n 0# realWorld# of (# _, r #) -> r
  where
    go :: Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
    go i acc s = case i ==# 0# of
      1# -> (# s, acc #)
      _ -> case yield# s of
        s' -> go (i -# 1#) (acc +# 1#) s'

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> yieldN 0#
  1# -> yieldN 1#
  2# -> yieldN 2#
  _ -> yieldN 7#
