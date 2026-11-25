-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; capture and native/JAR proof remain UNRUN.
-- The direct worker preserves Word# input and prints the full Word result.
module Main (main) where

import GHC.Exts
import GHC.Word (Word (W#))

{-# NOINLINE rawClz #-}
rawClz :: Word# -> Word#
rawClz x = clz# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = show (W# (rawClz bits))

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0x0000000000000000,
  0xffffffffffffffff,
  0x0000000000000001,
  0x0000000000000002,
  0x0000000000000003,
  0x7fffffffffffffff,
  0x8000000000000000,
  0x000fffffffffffff,
  0x0010000000000000,
  0x000ffffffffffffe,
  0x0008000000000000,
  0x0010000000000001,
  0x0010000000000002,
  0xfff0000000000000,
  0x123456789abcdef0,
  0xdeadbeefcafef00d,
  0x000000000000ffff,
  0x00000000ffffffff,
  0x0000000100000000,
  0x0000000100000001,
  0x8000000000000001,
  0x5555555555555555,
  0xaaaaaaaaaaaaaaaa]
