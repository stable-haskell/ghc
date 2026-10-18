-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- Original source; actual direct worker capture and qualification are owed.
-- Only the declared low 32 result bits are observed, before stdout.
-- Higher primitive result bits are undefined; no full-word native claim.
module Main (main) where

import Data.Bits ((.&.))
import GHC.Exts

{-# NOINLINE rawSwap #-}
rawSwap :: Word# -> Word#
rawSwap x = byteSwap32# x

{-# NOINLINE observe #-}
observe :: Word -> String
observe (W# bits) = show ((W# (rawSwap bits)) .&. 4294967295)

main :: IO ()
main = mapM_ (putStrLn . observe)
  [0x0
  ,0xffffffffffffffff
  ,0x1
  ,0x8000000000000000
  ,0xff
  ,0xff00
  ,0xff0000
  ,0xff000000
  ,0xff00000000
  ,0xff0000000000
  ,0xff000000000000
  ,0xff00000000000000
  ,0x0123456789abcdef
  ,0xfedcba9876543210
  ,0xefcdab8967452301
  ,0x80
  ,0xffff
  ,0x10000
  ,0xffffffff
  ,0x100000000
  ,0xaaaaaaaaaaaaaaaa
  ,0x5555555555555555
  ,0x8070605040302010
  ,0x1020304050607080]

