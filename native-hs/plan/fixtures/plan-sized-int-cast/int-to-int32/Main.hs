{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh pinned-GHC capture/native/JAR input; no expected output is embedded.
module Main where

import GHC.Exts (Int (I#), Int#, Int32#, intToInt32#)
import GHC.Int (Int32 (I32#))

{-# NOINLINE rawIntToInt32 #-}
rawIntToInt32 :: Int# -> Int32#
rawIntToInt32 value# = intToInt32# value#

convert :: Int -> Int32
convert (I# value#) = I32# (rawIntToInt32 value#)

inputs :: [Int]
inputs = [0, 1, 2147483647, 2147483648, -2147483648, -2147483649, -1]

main :: IO ()
main = mapM_ (print . convert) inputs
