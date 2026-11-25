{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh pinned-GHC capture/native/JAR input; no expected output is embedded.
module Main where

import GHC.Exts (Int (I#), Int#, Int32#, int32ToInt#)
import GHC.Int (Int32 (I32#))

{-# NOINLINE rawInt32ToInt #-}
rawInt32ToInt :: Int32# -> Int#
rawInt32ToInt value# = int32ToInt# value#

convert :: Int32 -> Int
convert (I32# value#) = I# (rawInt32ToInt value#)

inputs :: [Int32]
inputs = [0, 1, 2147483647, -2147483648, -1, 2147483646, -2147483647]

main :: IO ()
main = mapM_ (print . convert) inputs
