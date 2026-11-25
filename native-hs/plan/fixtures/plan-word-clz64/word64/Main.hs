-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; capture and native/JAR proof remain UNRUN.
-- The direct worker preserves Word64# input and prints the full Word result.
module Main (main) where

import Data.Bits (shiftL)
import GHC.Exts (Word#, Word64#, clz64#)
import GHC.Word (Word (W#), Word64 (W64#))

{-# NOINLINE rawClz64 #-}
rawClz64 :: Word64# -> Word#
rawClz64 x = clz64# x

{-# NOINLINE observe #-}
observe :: Word64 -> String
observe (W64# bits) = show (W# (rawClz64 bits))

inputs :: [Word64]
inputs =
  [0,1,2,3,0x7fffffffffffffff,0x8000000000000000,0xffffffffffffffff
  ,0x000fffffffffffff,0x0010000000000000,0x000ffffffffffffe
  ,0x0000000000000001,0x0008000000000000,0x000fffffffffffff
  ,0x0010000000000001,0x0010000000000002,0x123456789abcdef0
  ,0xdeadbeefcafef00d,0x000000000000ffff,0x00000000ffffffff
  ,0x0000000100000000,0x0000000100000001,0xfff0000000000000
  ,0x8000000000000001,0x5555555555555555,0xaaaaaaaaaaaaaaaa]
  ++ [shiftL 1 bit | bit <- [0..63 :: Int]]

main :: IO ()
main = mapM_ (putStrLn . observe) inputs
