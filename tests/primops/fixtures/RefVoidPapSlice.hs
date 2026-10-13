-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Genuine-Haskell instance of the ka6 blocker shape (Goal 0024): an
-- UNKNOWN local function tail-applied to [LIFTED sat, global void#].
-- Real instance: Backtrace.collectExceptionAnnotation1 tail-calls unknown
-- local ds with [LIFTED sat, global void#].
-- Flavor (b): the unknown local is a PAP -- an under-application of the
-- known top-level add3 -- applied to [LIFTED sat, global void#]. pap
-- occurs twice (one site per case branch) so GHC cannot pre-inline and
-- re-saturate it into a known call; it stays a let-no-escape local
-- closure. NOINLINE preserves the call shape; the trailing actual is the
-- global realWorld# (zero-width, reps []) so FE keeps the void actual.
module RefVoidPapSlice (entry, invokePap, add3) where
import GHC.Exts (Int(I#), Int#, State#, RealWorld, realWorld#, (+#))

-- Known 3-formal function; pap under-applies it by two arguments.
{-# NOINLINE add3 #-}
add3 :: Int -> Int -> State# RealWorld -> Int
add3 (I# a) (I# b) _ = I# (a +# b)

-- The ka6 sites (one per branch): pap is a local unknown (PAP/join over
-- known add3); sat is a saturated I# value; the trailing actual is the
-- global realWorld#.
{-# NOINLINE invokePap #-}
invokePap :: Int -> Int -> Int
invokePap x (I# m) = let pap = add3 x in case m of
  0# -> let sat = I# 7# in pap sat realWorld#
  _  -> let sat = I# (m +# 2#) in pap sat realWorld#

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case invokePap (I# n) (I# n) of I# r -> r +# n
