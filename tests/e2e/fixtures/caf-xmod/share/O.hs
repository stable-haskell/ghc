-- SPDX-License-Identifier: Apache-2.0
-- CX-2 share probe (CAF-XMOD review): O owns a NOINLINE CAF cell holding a
-- fresh MutVar. The owner never references it; A and B share it remotely.
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module O (Cell(..), cell) where
import GHC.Exts
data Cell = Cell (MutVar# RealWorld Int)
cell :: Cell
cell = case runRW# (\s0 -> case newMutVar# (I# 0#) s0 of (# s1, mv #) -> (# s1, Cell mv #)) of
  (# _, v #) -> v
{-# NOINLINE cell #-}
