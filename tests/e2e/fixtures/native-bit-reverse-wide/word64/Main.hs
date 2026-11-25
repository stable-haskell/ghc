-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- E2E-owned 64-bit original source: direct worker capture and native/JAR
-- proof remain owed. The full 64-bit primitive result is defined; the whole
-- word is observed before stdout. Modeled read-only on
-- native-hs/plan/fixtures/plan-word-bit-reverse-wide/word64/Main.hs, which is
-- never edited by this lane.
module Main (main) where

import GHC.Exts
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawBitReverse64 #-}
rawBitReverse64 :: Word64# -> Word64#
rawBitReverse64 x = bitReverse64# x

{-# NOINLINE observe #-}
observe :: Word64 -> String
observe (W64# bits) = show (W64# (rawBitReverse64 bits))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0x0
  ,0xffffffffffffffff
  ,0xffffffff
  ,0x100000000
  ,0x1ffffffff
  ,0x1
  ,0x2
  ,0x4
  ,0x8
  ,0x10
  ,0x20
  ,0x40
  ,0x80
  ,0x100
  ,0x200
  ,0x400
  ,0x800
  ,0x1000
  ,0x2000
  ,0x4000
  ,0x8000
  ,0x10000
  ,0x20000
  ,0x40000
  ,0x80000
  ,0x100000
  ,0x200000
  ,0x400000
  ,0x800000
  ,0x1000000
  ,0x2000000
  ,0x4000000
  ,0x8000000
  ,0x10000000
  ,0x20000000
  ,0x40000000
  ,0x80000000
  ,0x55555555
  ,0xaaaaaaaa
  ,0x0123456789abcdef
  ,0xfedcba9876543210
  ,0x80000001
  ,0x7fffffff
  ,0x00ff00ff
  ,0xff00ff00
  ,0x8000000000000000
  ,0xff00000000000001]
