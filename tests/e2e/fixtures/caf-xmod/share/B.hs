-- SPDX-License-Identifier: Apache-2.0
-- CX-2 share probe (CAF-XMOD review): bumpB adds n to O's shared cell and
-- returns the new total. A.hs is the same shape for the first importer.
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module B (bumpB) where
import GHC.Exts
import O (Cell(..), cell)
bumpWith :: Int# -> MutVar# RealWorld Int -> Int#
bumpWith n mv = case runRW# (\s0 -> case readMutVar# mv s0 of
    (# s1, I# v #) -> case writeMutVar# mv (I# (v +# n)) s1 of s2 -> (# s2, v +# n #)) of
  (# _, r #) -> r
bumpB :: Int# -> Int#
bumpB n = case cell of Cell mv -> bumpWith n mv
{-# NOINLINE bumpB #-}
