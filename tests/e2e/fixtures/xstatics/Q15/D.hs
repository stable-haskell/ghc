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
-- the expected value is xs itself. Native swaps (flag 0#). XF-2 (p4):
-- read the cell back after the CAS and fingerprint its tag, so a raw
-- CAS that reports success without swapping prints 1, not 9.
doCas :: C -> Int# -> Int#
doCas t _ = case runRW# (\s0 ->
  case newMutVar# t s0 of { (# s1, mv #) ->
  case casMutVar# mv xs newC s1 of { (# s2, flag, _ #) ->
  case readMutVar# mv s2 of { (# s3, w #) ->
  case w of { C n _ -> (# s3, flag *# 100# +# n #) ; N -> (# s3, flag *# 100# +# 999# #) } } } }) of
  (# _, r #) -> r
{-# NOINLINE doCas #-}
