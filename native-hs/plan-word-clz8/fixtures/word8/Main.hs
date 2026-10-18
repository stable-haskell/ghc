-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; direct capture and native/JAR qualification remain owed.
-- All result bits are defined: low8 zero (including high-only) returns8.
-- Full Word observation, with no result/observer mask.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawClz8 #-}
rawClz8 :: Word# -> Word#
rawClz8 x = clz8# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = show (W# (rawClz8 bits))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0x0000000000000000,
  0xffffffffffffffff,
  0x0000000000000001,
  0x0000000000000002,
  0x0000000000000004,
  0x0000000000000008,
  0x0000000000000010,
  0x0000000000000020,
  0x0000000000000040,
  0x0000000000000080,
  0x00000000000000ff,
  0x0000000000000100,
  0x000000000000ffff,
  0x0000000000010000,
  0x0000000080000000,
  0x00000000ffffffff,
  0x0000000100000000,
  0x8000000000000000,
  0x5555555555555555,
  0xaaaaaaaaaaaaaaaa,
  0x0123456789abcdef,
  0xfedcba9876543210,
  0x8000000000000080,
  0x8000000000000001]
