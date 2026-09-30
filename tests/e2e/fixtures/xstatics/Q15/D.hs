-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module D (C(..), xs, newC, doCas) where
import GHC.Exts
data C = C Int# C | N
xs :: C
xs = C 1# xs
{-# NOINLINE xs #-}
newC :: C
newC = C 9# N
{-# NOINLINE newC #-}
-- XS-OD-4 p3: the cell holds t (tail xs: a link holder on the JVM) while
-- the expected value is xs itself. Native swaps (flag 0#).
doCas :: C -> Int# -> Int#
doCas t _ = case runRW# (\s0 ->
  case newMutVar# t s0 of { (# s1, mv #) ->
  case casMutVar# mv xs newC s1 of { (# s2, flag, v #) ->
  case v of { C n _ -> (# s2, flag *# 100# +# n #) ; N -> (# s2, flag *# 100# +# 999# #) } } }) of
  (# _, r #) -> r
{-# NOINLINE doCas #-}
