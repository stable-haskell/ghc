{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh pinned-GHC capture/native/JAR input; no expected output is embedded.
module Main where

import GHC.Exts (Int (I#), Int#, Int8#, intToInt8#)
import GHC.Int (Int8 (I8#))

{-# NOINLINE rawIntToInt8 #-}
rawIntToInt8 :: Int# -> Int8#
rawIntToInt8 value# = intToInt8# value#

convert :: Int -> Int8
convert (I# value#) = I8# (rawIntToInt8 value#)

inputs :: [Int]
inputs = [0, 1, 127, 128, -128, -129, -1, 255, 256]

main :: IO ()
main = mapM_ (print . convert) inputs
