{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh non-tail source probes for signed 64-bit Int# wraparound.
module Main where

import GHC.Exts (Int (I#), Int#, (+#))

{-# NOINLINE rawCallee #-}
rawCallee :: Int# -> Int#
rawCallee y = y +# 1#

{-# NOINLINE rawCaller #-}
rawCaller :: Int# -> Int# -> Int#
rawCaller x y = case rawCallee y of r -> x +# r

main :: IO ()
main = do
  print (I# (rawCaller 9223372036854775807# 0#))
  print (I# (rawCaller (-9223372036854775808#) (-1#)))
  print (I# (rawCaller 9223372036854775807# 9223372036854775807#))
  print (I# (rawCaller (-9223372036854775808#) (-9223372036854775808#)))
