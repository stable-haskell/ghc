-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module YieldNegative (yieldZero, yieldOne) where

import GHC.Exts
  ( Int#, State#, Int(..), RealWorld
  , yield#, (==#), (-#), (+#)
  )
import GHC.Types (IO(..))

-- Boundary legs for the yield loop: yield# is total, so there are no
-- value-level failures — a zero-trip loop must yield nothing and still
-- return 0, a one-trip loop yields exactly once and returns 1. The
-- fail-closed negatives for yield# are arity/lane refusals (arity-0,
-- arity-2, non-void state lane), proven by ConcurrencyCheck family
-- mode; this module records the Haskell boundary sites for future
-- native/JVM differential runs.
{-# NOINLINE yieldBounded #-}
yieldBounded :: Int# -> State# RealWorld -> (# State# RealWorld, Int #)
yieldBounded n s0 = loop n 0# s0
  where
    loop :: Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int #)
    loop i acc s = case i ==# 0# of
      1# -> (# s, I# acc #)
      _  -> case yield# s of
        s' -> loop (i -# 1#) (acc +# 1#) s'

{-# NOINLINE yieldZero #-}
yieldZero :: IO Int
yieldZero = IO $ yieldBounded 0#

{-# NOINLINE yieldOne #-}
yieldOne :: IO Int
yieldOne = IO $ yieldBounded 1#
