{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
--
-- Goal 0002 slice-1 sentinel fixture. Contains two unarise-sensitive STG
-- constructs that Unarise.hs Note [Unarisation] says the pass eliminates:
--   * an unboxed-tuple binder scrutinised by case
--   * an unboxed-sum binder scrutinised by case
-- Compiled at -O0 only. Not a corpus module (C5Unar is a later slice).

module Sentinel
  ( swapTup
  , pickSum
  ) where

import GHC.Exts (Char#, Int#)

-- Unboxed tuple as a binder: unarise flattens the argument and eliminates
-- the case that scrutinises it. After unarise the function takes two Int#
-- arguments and returns an unboxed tuple only in tail position.
swapTup :: (# Int#, Int# #) -> (# Int#, Int# #)
swapTup t =
  case t of
    (# a, b #) -> (# b, a #)

-- Unboxed sum as a binder: unarise translates sums away entirely
-- (Note [Translating unboxed sums to unboxed tuples]). After unarise the
-- function takes a tag plus overlapped slots; (#|#) constructors are gone.
pickSum :: (# Int# | Char# #) -> Int#
pickSum s =
  case s of
    (# i | #) -> i
    (# | _c #) -> 0#
