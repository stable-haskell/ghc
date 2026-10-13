-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Genuine-Haskell instance of the ka6 blocker shape (Goal 0024): an
-- UNKNOWN local function tail-applied to [LIFTED sat, global void#].
-- Real instance: Backtrace.collectExceptionAnnotation1 tail-calls unknown
-- local ds with [LIFTED sat, global void#].
-- Flavor (c): a genuine application thunk (pickFn x, boxed in FnBox) is
-- forced by the data-constructor case to a function f, which is then
-- applied to [LIFTED sat, global void#]. (A direct `case pickFn x of f`
-- would be floated away by the simplifier into a known saturated call,
-- so the thunk is forced through the FnBox case instead.) NOINLINE
-- preserves the call shape; the trailing actual is the global
-- realWorld# (zero-width, reps []) so FE keeps the void actual.
module RefVoidThunkSlice (entry, invokeThunk, pickFn, addConst, addConst2, FnBox(..)) where
import GHC.Exts (Int(I#), Int#, State#, RealWorld, realWorld#, (+#))

-- Box carrying the function thunk; the case on FnBox is a real data
-- case GHC cannot eliminate, so f stays a case-bound unknown local.
data FnBox = FnBox (Int -> State# RealWorld -> Int)

{-# NOINLINE addConst #-}
addConst :: Int -> State# RealWorld -> Int
addConst (I# a) _ = I# (a +# 100#)

{-# NOINLINE addConst2 #-}
addConst2 :: Int -> State# RealWorld -> Int
addConst2 (I# a) _ = I# (a +# 200#)

{-# NOINLINE pickFn #-}
pickFn :: Int -> (Int -> State# RealWorld -> Int)
pickFn (I# c) = case c of 0# -> addConst; _ -> addConst2

-- The ka6 site: f is a case-bound unknown local; sat is a saturated I#
-- value; the trailing actual is the global realWorld#.
{-# NOINLINE invokeThunk #-}
invokeThunk :: FnBox -> Int -> Int
invokeThunk box (I# m) = case box of FnBox f -> let sat = I# (m +# 3#) in f sat realWorld#

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case invokeThunk (FnBox (pickFn (I# n))) (I# n) of I# r -> r +# n
