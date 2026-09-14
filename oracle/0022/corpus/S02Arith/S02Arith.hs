-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | S2: Int# and Word# arithmetic, wrap-around, comparisons, case on literals.
module S02Arith (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let a = n *# 1000003#
      w = int2Word# a
      -- Adding the largest Word# wraps around to a - 1.
      b = word2Int# (w `plusWord#` 18446744073709551615##)
      c = case a ># b of
        1# -> a -# b
        _ -> b -# a
      d = uncheckedIShiftL# a 3#
      e = word2Int# (w `uncheckedShiftRL#` 7#)
      f = quotInt# d 7# +# remInt# d 7#
      -- Unsigned multiplication of a negative number's bits wraps around.
      g = word2Int# (int2Word# (negateInt# n) `timesWord#` 3##)
   in case n of
        0# -> 7#
        1# -> d
        _ -> f +# c +# e +# g +# (n ==# 5#) +# negateInt# (n <# 0#)
