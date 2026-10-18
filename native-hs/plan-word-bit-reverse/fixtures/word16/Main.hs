-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source: direct worker capture and native/JAR proof remain owed.
-- Only declared low16 result bits are observed before stdout.
-- Higher primitive result bits are undefined; no full-word native claim.
module Main (main) where

import Data.Bits ((.&.))
import GHC.Exts

{-# NOINLINE rawReverse #-}
rawReverse :: Word# -> Word#
rawReverse x = bitReverse16# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = show ((W# (rawReverse bits)) .&. 65535)

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0x1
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
  ,0x0
  ,0xffffffffffffffff
  ,0x10000
  ,0x0123456789abcdef
  ,0xfedcba9876543210
  ,0xaaaa
  ,0x5555
  ,0x8000000000000000]
