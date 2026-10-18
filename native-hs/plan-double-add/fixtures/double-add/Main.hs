-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Goal 0029 DoubleAdd native/JVM acceptance source. Capture and run with the
-- ordinary pinned native and generated-JAR paths; this file stores no oracle.
-- Observe the returned zero-extended binary64 bits. NaN cases check the
-- raw bits in both operand positions; differences remain explicit failures or
-- unsupported cases pending a compatibility decision, never normalization.
-- Signaling-NaN payload preservation is not claimed (ADR 0028).
module Main (main) where

import GHC.Exts

{-# NOINLINE doubleAdd# #-}
doubleAdd# :: Double# -> Double# -> Double#
doubleAdd# x# y# = x# +## y#

{-# NOINLINE addBits #-}
addBits :: Word# -> Word# -> Word#
addBits x# y# = case doubleAdd#
    (castWord64ToDouble# (wordToWord64# x#))
    (castWord64ToDouble# (wordToWord64# y#)) of
  result# -> word64ToWord# (castDoubleToWord64# result#)

main :: IO ()
main = do
  print (W# (addBits 0x3FF0000000000000## 0x4000000000000000##)) -- 1 + 2
  print (W# (addBits 0x8000000000000000## 0x0000000000000000##)) -- negative + positive zero
  print (W# (addBits 0x8000000000000000## 0x8000000000000000##)) -- negative zero + negative zero
  print (W# (addBits 0x0000000000000001## 0x0000000000000001##)) -- subnormal boundary
  print (W# (addBits 0x000FFFFFFFFFFFFF## 0x0000000000000001##)) -- largest subnormal + min subnormal
  print (W# (addBits 0x4340000000000000## 0x3FF0000000000000##)) -- 2^53 + half-ULP tie
  print (W# (addBits 0x3FF0000000000000## 0x4340000000000000##)) -- same tie, reversed values
  print (W# (addBits 0x4340000000000000## 0x4008000000000000##)) -- 2^53 + 3, opposite tie parity
  print (W# (addBits 0x7FEFFFFFFFFFFFFF## 0x7FEFFFFFFFFFFFFF##)) -- finite overflow
  print (W# (addBits 0x7FF0000000000000## 0xFFF0000000000000##)) -- opposite infinities
  print (W# (addBits 0x7FF0000000000000## 0x3FF0000000000000##)) -- positive infinity + finite
  print (W# (addBits 0x7FF8123456789ABC## 0x3FF0000000000000##)) -- NaN first
  print (W# (addBits 0x3FF0000000000000## 0x7FF8123456789ABC##)) -- NaN second
