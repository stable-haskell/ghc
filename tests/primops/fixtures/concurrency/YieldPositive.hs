-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module YieldPositive (yieldCount) where

import GHC.Exts
  ( Int#, State#, Int(..), RealWorld
  , yield#, (==#), (-#), (+#)
  )
import GHC.Types (IO(..))

-- Bounded yield loop with an observable counter: N iterations, one
-- yield# each, threading the count through the yielded state token.
-- The counter proves the continuation resumes with live vars intact
-- across every yield (Goal 0024 concurrency T0 case sketch).
{-# NOINLINE yieldCount #-}
yieldCount :: Int -> IO Int
yieldCount (I# n) = IO $ \s0 -> loop n 0# s0
  where
    loop :: Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int #)
    loop i acc s = case i ==# 0# of
      1# -> (# s, I# acc #)
      _  -> case yield# s of
        s' -> loop (i -# 1#) (acc +# 1#) s'
