{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh pinned-GHC capture/native/JAR input; no expected output is embedded.
module Main where

import GHC.Exts (Int (I#), Int#, Int16#, int16ToInt#)
import GHC.Int (Int16 (I16#))

{-# NOINLINE rawInt16ToInt #-}
rawInt16ToInt :: Int16# -> Int#
rawInt16ToInt value# = int16ToInt# value#

convert :: Int16 -> Int
convert (I16# value#) = I# (rawInt16ToInt value#)

inputs :: [Int16]
inputs = [0, 1, 32767, -32768, -1, 32766, -32767]

main :: IO ()
main = mapM_ (print . convert) inputs
