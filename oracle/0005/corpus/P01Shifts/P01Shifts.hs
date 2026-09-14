-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P01Shifts (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let a = uncheckedIShiftL# n 7#
      b = uncheckedIShiftRA# a 3#
      c = uncheckedIShiftRL# n 60#
      w = uncheckedShiftL# (int2Word# n) 5#
      d = word2Int# (uncheckedShiftRL# w 2#)
   in b +# c +# d
