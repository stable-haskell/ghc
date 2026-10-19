{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- SHAPE BET: fresh pinned-GHC capture must retain a direct negateWord# op
-- with one raw Word# formal. Refuse a different shape; do not rewrite it.
-- Native stdout is the independent oracle, captured later, not stored here.
module Main where

import GHC.Exts (Word (W#), Word#, negateWord#)

{-# NOINLINE rawNegate #-}
rawNegate :: Word# -> Word#
rawNegate x = negateWord# x

negateRaw :: Word -> Word
negateRaw (W# x) = W# (rawNegate x)

main :: IO ()
main = do
  print (negateRaw 0)
  print (negateRaw 1)
  print (negateRaw maxBound)
  print (negateRaw 7)
  print (negateRaw 9)
  print (negateRaw (maxBound - 1))
  print (negateRaw (2 ^ (64 :: Int) `div` 2))
  print (negateRaw (2 ^ (64 :: Int) `div` 2 + 1))
  print (negateRaw (maxBound - 8))
