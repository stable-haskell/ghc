-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal 0029 FloatAdd native/JVM acceptance source. Capture and run with the
-- ordinary pinned native and generated-JAR paths; this file stores no oracle.
-- Observe the returned zero-extended binary32 bits. NaN cases check the
-- raw bits in both operand positions; differences remain explicit failures or
-- unsupported cases pending a compatibility decision, never normalization.
module Main (main) where

import GHC.Exts

{-# NOINLINE floatAdd# #-}
floatAdd# :: Float# -> Float# -> Float#
floatAdd# x# y# = plusFloat# x# y#

{-# NOINLINE addBits #-}
addBits :: Word# -> Word# -> Int#
addBits x# y# = case floatAdd#
    (castWord32ToFloat# (wordToWord32# x#))
    (castWord32ToFloat# (wordToWord32# y#)) of
  result# -> word2Int# (word32ToWord# (castFloatToWord32# result#))

main :: IO ()
main = do
  print (I# (addBits 0x3f800000## 0x40000000##)) -- 1 + 2
  print (I# (addBits 0x80000000## 0x00000000##)) -- negative + positive zero
  print (I# (addBits 0x80000000## 0x80000000##)) -- negative zero + negative zero
  print (I# (addBits 0x00000001## 0x00000001##)) -- subnormal boundary
  print (I# (addBits 0x007fffff## 0x00000001##)) -- largest subnormal + min subnormal
  print (I# (addBits 0x4b800000## 0x3f800000##)) -- 2^24 + half-ULP tie
  print (I# (addBits 0x3f800000## 0x4b800000##)) -- same tie, reversed values
  print (I# (addBits 0x4b800000## 0x40400000##)) -- 2^24 + 3, opposite tie parity
  print (I# (addBits 0x7f7fffff## 0x7f7fffff##)) -- finite overflow
  print (I# (addBits 0x7f800000## 0xff800000##)) -- opposite infinities
  print (I# (addBits 0x7f800000## 0x3f800000##)) -- positive infinity + finite
  print (I# (addBits 0x7fc12345## 0x3f800000##)) -- NaN first
  print (I# (addBits 0x3f800000## 0x7fc12345##)) -- NaN second
