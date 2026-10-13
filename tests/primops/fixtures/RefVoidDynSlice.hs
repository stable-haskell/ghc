-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Genuine-Haskell instance of the ka6 blocker shape (Goal 0024): an
-- UNKNOWN local function tail-applied to [LIFTED sat, global void#].
-- Real instance: Backtrace.collectExceptionAnnotation1 tail-calls unknown
-- local ds with [LIFTED sat, global void#].
-- Flavor (a): the unknown function is a dynamic (parameter) function.
-- NOINLINE preserves the call shape; the trailing actual is the global
-- realWorld# (zero-width, reps []) so FE keeps the trailing void actual.
module RefVoidDynSlice (entry, invokeDyn, addConst) where
import GHC.Exts (Int(I#), Int#, State#, RealWorld, realWorld#, (+#))

-- Callee ignores the trailing void token. GHC keeps the unused value
-- lambda (arity preserved; verified in final STG).
{-# NOINLINE addConst #-}
addConst :: Int -> State# RealWorld -> Int
addConst (I# a) _ = I# (a +# 100#)

-- The ka6 site: f is a local unknown; sat is a saturated I# value; the
-- trailing actual is the global realWorld#.
{-# NOINLINE invokeDyn #-}
invokeDyn :: (Int -> State# RealWorld -> Int) -> Int -> Int
invokeDyn f (I# n) = let sat = I# (n +# 1#) in f sat realWorld#

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case invokeDyn addConst (I# n) of I# r -> r +# n
