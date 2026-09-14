-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P03Int32Shift (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let x = intToInt32# n
   in int32ToInt# (subInt32# (uncheckedShiftLInt32# x 12#) (timesInt32# x x))
