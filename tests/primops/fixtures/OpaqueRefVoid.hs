-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OpaqueRefVoid (entry, pick) where
import GHC.Exts (Int(I#), Int#, State#, RealWorld, MutVar#, newMutVar#, readMutVar#, writeMutVar#, runRW#, (+#), (*#))

{-# OPAQUE pick #-}
pick :: a -> a
pick value = value

{-# NOINLINE effect #-}
effect :: MutVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int# #)
effect cell s0 = case readMutVar# cell s0 of
  (# s1, I# before #) -> case writeMutVar# cell (I# (before +# 1#)) s1 of
    s2 -> (# s2, 7# #)

{-# NOINLINE invoke #-}
invoke :: MutVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int# #)
invoke cell state = pick effect cell state

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = runRW# (\s0 -> case newMutVar# (I# 0#) s0 of
  (# s1, cell #) -> case invoke cell s1 of
    (# s2, result #) -> case readMutVar# cell s2 of
      (# _, I# count #) -> count *# 100# +# result +# n)
