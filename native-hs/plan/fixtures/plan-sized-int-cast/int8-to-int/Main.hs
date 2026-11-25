{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh pinned-GHC capture/native/JAR input; no expected output is embedded.
module Main where

import GHC.Exts (Int (I#), Int#, Int8#, int8ToInt#)
import GHC.Int (Int8 (I8#))

{-# NOINLINE rawInt8ToInt #-}
rawInt8ToInt :: Int8# -> Int#
rawInt8ToInt value# = int8ToInt# value#

convert :: Int8 -> Int
convert (I8# value#) = I# (rawInt8ToInt value#)

inputs :: [Int8]
inputs = [0, 1, 127, -128, -1, 126, -127]

main :: IO ()
main = mapM_ (print . convert) inputs
