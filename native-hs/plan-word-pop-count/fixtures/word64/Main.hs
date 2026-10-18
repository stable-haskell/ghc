-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; direct worker capture and native/JAR proof remain owed.
-- Every result bit is defined and printed as a full unsigned Word.
-- No observer/output mask; high input bits exercise the ORIGINAL width.
module Main (main) where

import GHC.Exts

{-# NOINLINE rawPopCount #-}
rawPopCount :: Word64# -> Word#
rawPopCount x = popCnt64# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = show (W# (rawPopCount (wordToWord64# bits)))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0x0000000000000000,
  0xffffffffffffffff,
  0x0000000000000001,
  0x8000000000000000,
  0x0000000000000080,
  0x00000000000000ff,
  0x0000000000000100,
  0x0000000000008000,
  0x000000000000ffff,
  0x0000000000010000,
  0x0000000080000000,
  0x00000000ffffffff,
  0x0000000100000000,
  0x7fffffffffffffff,
  0x5555555555555555,
  0xaaaaaaaaaaaaaaaa,
  0x0123456789abcdef,
  0xfedcba9876543210,
  0x0000000100000001,
  0x8080808080808080,
  0x0101010101010101,
  0x0f0f0f0f0f0f0f0f,
  0xf0f0f0f0f0f0f0f0,
  0x8000000000000001]
