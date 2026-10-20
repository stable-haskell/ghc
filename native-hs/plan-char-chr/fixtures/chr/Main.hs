{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh-source FIRST fixture; no output golden. The exported rawChr worker
-- must remain a direct unary chr# after pinned GHC optimization or this lane
-- remains unsupported. The observations exercise only GHC's valid Char range.
module Main where

import GHC.Exts (Char#, Int (I#), Int#, chr#, ord#)

{-# NOINLINE rawChr #-}
rawChr :: Int# -> Char#
rawChr value = chr# value

observe :: Int -> IO ()
observe (I# value) = print (I# (ord# (rawChr value)))

-- GHC's pinned safe chr accepts through 0x10ffff; these include the surrogate
-- boundary values that the pinned guard also accepts. Output is defined by
-- the independent native-first run, not a committed stdout golden.
inputs :: [Int]
inputs = [0, 1, 65, 127, 128, 55295, 55296, 57343, 57344,
          65535, 65536, 128512, 1114111]

main :: IO ()
main = mapM_ observe inputs
