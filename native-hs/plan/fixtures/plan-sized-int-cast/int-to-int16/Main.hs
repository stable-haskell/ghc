{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh pinned-GHC capture/native/JAR input; no expected output is embedded.
module Main where

import GHC.Exts (Int (I#), Int#, Int16#, intToInt16#)
import GHC.Int (Int16 (I16#))

{-# NOINLINE rawIntToInt16 #-}
rawIntToInt16 :: Int# -> Int16#
rawIntToInt16 value# = intToInt16# value#

convert :: Int -> Int16
convert (I# value#) = I16# (rawIntToInt16 value#)

inputs :: [Int]
inputs = [0, 1, 32767, 32768, -32768, -32769, -1, 65535, 65536]

main :: IO ()
main = mapM_ (print . convert) inputs
