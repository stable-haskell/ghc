-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ExtendedLiterals, MagicHash, NoImplicitPrelude #-}

module P03UnsignedSweep (entry) where

import GHC.Exts

-- Unsigned sized primops not reached by the other P03 programs: Word8# not and
-- logical shift, Word16# or/xor/shift, Word32# quot and rem, Word64# quot and
-- unsigned comparisons with the high bit set, Word32# to Int32#.
entry :: Int# -> Int#
entry n =
  let w = int2Word# n
      b8 = wordToWord8# w
      b16 = wordToWord16# w
      b32 = wordToWord32# w
      b64 = wordToWord64# (not# w)
      s1 = word8ToWord# (uncheckedShiftRLWord8# (notWord8# b8) 3#)
      s2 = word16ToWord# (orWord16# (uncheckedShiftLWord16# b16 7#) (xorWord16# b16 0x5555#Word16))
      s3 = plusWord# (word32ToWord# (quotWord32# b32 10#Word32)) (word32ToWord# (remWord32# b32 10#Word32))
      s4 = word64ToWord# (quotWord64# b64 3#Word64)
      c = ltWord64# b64 1#Word64 +# 2# *# gtWord64# b64 1#Word64 +# 4# *# leWord32# b32 5#Word32 +# 8# *# neWord8# b8 0#Word8
      i32 = int32ToInt# (word32ToInt32# b32)
   in word2Int# (plusWord# s1 (plusWord# s2 (plusWord# s3 s4))) +# 1000000007# *# c +# i32
