-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- E2E-owned 64-bit original source: direct worker capture and native/JAR
-- proof remain owed. The direct worker preserves the full 64-bit input and
-- prints the full Word result without masking. Sibling 32-bit structure is
-- modeled read-only on
-- native-hs/plan-word-bit-reverse-wide/fixtures/word32/Main.hs, which is
-- never edited by this lane.
module Main (main) where

import Data.Bits (shiftL)
import GHC.Exts

{-# NOINLINE rawBitReverse64 #-}
rawBitReverse64 :: Word# -> Word#
rawBitReverse64 x = bitReverse64# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = show (W# (rawBitReverse64 bits))

inputs :: [Word]
inputs =
  [0x0
  ,0xffffffffffffffff
  ,0x1
  ,0x8000000000000000
  ,0x5555555555555555
  ,0xaaaaaaaaaaaaaaaa
  ,0x0123456789abcdef
  ,0xfedcba9876543210
  ,0x8000000000000001
  ,0x00000000ffffffff
  ,0xffffffff00000000
  ,0x00ff00ff00ff00ff
  ,0xff00ff00ff00ff00
  ,0x0000ffff0000ffff
  ,0xffff0000ffff0000
  ,0x0f0f0f0f0f0f0f0f
  ,0xf0f0f0f0f0f0f0f0
  ,0x3333333333333333
  ,0xcccccccccccccccc
  ,0x7fffffffffffffff
  ,0xfffffffffffffffe
  ,0x0000000100000000
  ,0x1000000000000000
  ,0x0000000000000002
  ]
  ++ [shiftL 1 bit | bit <- [0..63 :: Int]]

main :: IO ()
main = mapM_ (putStrLn . observe) inputs
