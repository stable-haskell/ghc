-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module ErrorCallVoidSlice (entry, pick) where
import GHC.Exts (Int(I#), Int#, State#, RealWorld, MutVar#, newMutVar#, readMutVar#, writeMutVar#, runRW#, (+#), (*#))

-- Hand-rolled equivalent of the ka5 blocker shape: a KNOWN 2-formal lifted
-- function applied to 3 actuals [lifted, lifted, trailing VOID], with the
-- result entered (real instance: GHC.Internal.Stack.withFrozenCallStack
-- applied to [stkThunk, localFn, realWorld#] inside
-- errorCallWithCallStackException). OPAQUE keeps pick a known top-level
-- function of arity 2 so the trailing State# actual stays a single-VOID
-- surplus instead of being saturated away.
{-# OPAQUE pick #-}
pick :: a -> b -> a
pick x _ = x

{-# NOINLINE effect #-}
effect :: MutVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int# #)
effect cell s0 = case readMutVar# cell s0 of
  (# s1, I# before #) -> case writeMutVar# cell (I# (before +# 1#)) s1 of
    s2 -> (# s2, 7# #)

{-# NOINLINE decoy #-}
decoy :: State# RealWorld -> (# State# RealWorld, Int# #)
decoy s = (# s, 0# #)

-- The oversat call sits in a case scrutinee. The RHS folds the dynamic Int#
-- argument into the result so GHC cannot cancel the case as an identity
-- wrapper (a bare re-boxing case is eliminated); the case cannot see through
-- OPAQUE pick, so the scrutinee keeps the 3-actual oversat shape.
{-# NOINLINE invoke #-}
invoke :: MutVar# RealWorld Int -> State# RealWorld -> Int# -> (# State# RealWorld, Int# #)
invoke cell state n = case pick (effect cell) decoy state of
  (# s', result #) -> (# s', result +# n #)

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = runRW# (\s0 -> case newMutVar# (I# 0#) s0 of
  (# s1, cell #) -> case invoke cell s1 n of
    (# s2, result #) -> case readMutVar# cell s2 of
      (# _, I# count #) -> count *# 100# +# result)
