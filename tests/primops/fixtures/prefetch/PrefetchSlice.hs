-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module PrefetchSlice
  ( baArm, mbaArm, addrArm, valArm
  ) where

import GHC.Exts

-- Entry-style differential workers for the P1 PREFETCH slice. Each worker
-- allocates a fresh 32-byte pinned array, writes a canary, runs one
-- prefetch hint (normal or hostile offset), reads the canary back, and
-- folds it with level+offset. Any fault, interference, or ordering
-- violation changes the value or crashes; equality across native O0/O1
-- and JVM O0/O1 proves the erasure. Ops dispatch on the runtime level
-- inside NOINLINE workers so all 16 survive at -O1. All NOINLINE.

{-# NOINLINE baArm #-}
baArm :: Int# -> Int# -> Int#
baArm lvl# off# = case newPinnedByteArray# 32# realWorld# of
  (# s1, marr #) -> case writeInt8OffAddr#
      (mutableByteArrayContents# marr) 0# (intToInt8# 90#) s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case lvl# of
        0# -> case prefetchByteArray0# barr off# s3 of
          s4 -> finBA barr off# s4
        1# -> case prefetchByteArray1# barr off# s3 of
          s4 -> finBA barr off# s4
        2# -> case prefetchByteArray2# barr off# s3 of
          s4 -> finBA barr off# s4
        _ -> case prefetchByteArray3# barr off# s3 of
          s4 -> finBA barr off# s4
  where
    finBA barr off s = case readInt8OffAddr# (byteArrayContents# barr) 0# s of
      (# _, c# #) -> (int8ToInt# c# *# 1000#) +# (lvl# *# 100#) +# off

{-# NOINLINE mbaArm #-}
mbaArm :: Int# -> Int# -> Int#
mbaArm lvl# off# = case newPinnedByteArray# 32# realWorld# of
  (# s1, marr #) -> case writeInt8OffAddr#
      (mutableByteArrayContents# marr) 0# (intToInt8# 90#) s1 of
    s2 -> case lvl# of
      0# -> case prefetchMutableByteArray0# marr off# s2 of
        s3 -> finMBA marr off# s3
      1# -> case prefetchMutableByteArray1# marr off# s2 of
        s3 -> finMBA marr off# s3
      2# -> case prefetchMutableByteArray2# marr off# s2 of
        s3 -> finMBA marr off# s3
      _ -> case prefetchMutableByteArray3# marr off# s2 of
        s3 -> finMBA marr off# s3
  where
    finMBA marr off s =
      case readInt8OffAddr# (mutableByteArrayContents# marr) 0# s of
        (# _, c# #) -> (int8ToInt# c# *# 1000#) +# (lvl# *# 100#) +# off

{-# NOINLINE addrArm #-}
addrArm :: Int# -> Int# -> Int#
addrArm lvl# off# = case newPinnedByteArray# 32# realWorld# of
  (# s1, marr #) -> case mutableByteArrayContents# marr of
    addr -> case writeInt8OffAddr# addr 0# (intToInt8# 90#) s1 of
      s2 -> case lvl# of
        0# -> case prefetchAddr0# addr off# s2 of
          s3 -> finA addr off# s3
        1# -> case prefetchAddr1# addr off# s2 of
          s3 -> finA addr off# s3
        2# -> case prefetchAddr2# addr off# s2 of
          s3 -> finA addr off# s3
        _ -> case prefetchAddr3# addr off# s2 of
          s3 -> finA addr off# s3
  where
    finA addr off s = case readInt8OffAddr# addr 0# s of
      (# _, c# #) -> (int8ToInt# c# *# 1000#) +# (lvl# *# 100#) +# off

{-# NOINLINE valArm #-}
valArm :: Int# -> Int# -> Int#
valArm lvl# tag# = case newPinnedByteArray# 32# realWorld# of
  (# s1, marr #) -> case mutableByteArrayContents# marr of
    addr -> case writeInt8OffAddr# addr 0# (intToInt8# 90#) s1 of
      s2 -> case lvl# of
        0# -> case prefetchValue0# (mkBox tag#) s2 of
          s3 -> finV addr tag# s3
        1# -> case prefetchValue1# (mkBox tag#) s2 of
          s3 -> finV addr tag# s3
        2# -> case prefetchValue2# (mkBox tag#) s2 of
          s3 -> finV addr tag# s3
        _ -> case prefetchValue3# (mkBox tag#) s2 of
          s3 -> finV addr tag# s3
  where
    mkBox t# = case t# of
      0# -> I# 7#
      _ -> let x = I# (1# +# 2#) in x
    finV addr tag s = case readInt8OffAddr# addr 0# s of
      (# _, c# #) -> (int8ToInt# c# *# 1000#) +# (lvl# *# 100#) +# tag
