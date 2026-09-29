-- SPDX-License-Identifier: Apache-2.0
-- CX-2 share probe (CAF-XMOD review): bumpA adds n to O's shared cell and
-- returns the new total. B.hs is the same shape for the second importer.
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module A (bumpA) where
import GHC.Exts
import O (Cell(..), cell)
bumpWith :: Int# -> MutVar# RealWorld Int -> Int#
bumpWith n mv = case runRW# (\s0 -> case readMutVar# mv s0 of
    (# s1, I# v #) -> case writeMutVar# mv (I# (v +# n)) s1 of s2 -> (# s2, v +# n #)) of
  (# _, r #) -> r
bumpA :: Int# -> Int#
bumpA n = case cell of Cell mv -> bumpWith n mv
{-# NOINLINE bumpA #-}
