{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Fresh non-tail source probes with negative values in the saved left input.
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
  print (I# (rawCaller (-7#) 1#))
  print (I# (rawCaller (-42#) 17#))
  print (I# (rawCaller (-1#) (-1#)))
