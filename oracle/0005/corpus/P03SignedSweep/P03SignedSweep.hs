-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ExtendedLiterals, MagicHash, NoImplicitPrelude #-}

module P03SignedSweep (entry) where

import GHC.Exts

-- Signed sized primops not reached by the other P03 programs: logical and
-- arithmetic right shifts of a negative Int8#, Int16# negation, Int32# quot and
-- rem, Int64# logical shift and quot, signed comparisons, Int8# to Word8#.
entry :: Int# -> Int#
entry n =
  let a8 = intToInt8# n
      a16 = intToInt16# (n *# 331#)
      a32 = intToInt32# (n *# 10000019#)
      a64 = intToInt64# (negateInt# n)
      r1 = int8ToInt# (uncheckedShiftRLInt8# a8 3#)
      r2 = int8ToInt# (uncheckedShiftRAInt8# a8 2#)
      r3 = int16ToInt# (negateInt16# (uncheckedShiftLInt16# a16 5#))
      r4 = int32ToInt# (quotInt32# a32 7#Int32) +# int32ToInt# (remInt32# a32 7#Int32)
      r5 = int64ToInt# (uncheckedIShiftRL64# a64 60#) +# int64ToInt# (quotInt64# a64 3#Int64)
      r6 = ltInt8# a8 0#Int8 +# 2# *# geInt16# a16 0#Int16 +# 4# *# gtInt64# a64 0#Int64
      r7 = word2Int# (word8ToWord# (int8ToWord8# a8))
   in r1 +# 1000# *# r2 +# 3# *# r3 +# r4 +# r5 +# 100000# *# r6 +# r7
