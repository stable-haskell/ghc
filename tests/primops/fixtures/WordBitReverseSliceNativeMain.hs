-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int(I#), Int#)
import WordBitReverseSlice

apply :: (Int# -> Int#) -> Int -> Int
apply f (I# n) = I# (f n)

-- Shared with WordBitReverseCheck's differential output. Includes zero, every
-- narrow boundary, negative words, high-only bits, and asymmetric patterns.
inputs :: [Int]
inputs =
  [ 0, 1, 2, 3, 127, 128, 255, 256, 32767, 32768, 65535, 65536
  , 2147483647, 2147483648, 4294967295, 4294967296
  , 9223372036854775807, -9223372036854775808, -1, -2, -256, -65536
  , 81985529216486895, -81985529216486896
  ]

operations :: [(String, Int# -> Int#)]
operations =
  [ ("reverse8", reverse8), ("reverse16", reverse16), ("reverse32", reverse32)
  ]

main :: IO ()
main = mapM_ run operations
  where
    run (name, op) = mapM_ (\n -> putStrLn
      (name ++ " " ++ show n ++ " " ++ show (apply op n))) inputs
