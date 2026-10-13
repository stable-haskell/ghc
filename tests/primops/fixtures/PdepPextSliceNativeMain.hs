-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Word(W#), Word#)
import PdepPextSlice

apply :: (Word# -> Word# -> Word#) -> Word -> Word -> Word
apply f (W# s) (W# m) = W# (f s m)

-- Shared with PdepPextCheck's differential output (unsigned decimals).
-- Covers zero, mask zero, all-ones, single bits, interleaved nibbles and
-- asymmetric pairs in both orders.
pairs :: [(Word, Word)]
pairs =
  [ (0, 0)
  , (0, 0xFFFFFFFFFFFFFFFF)
  , (0xFFFFFFFFFFFFFFFF, 0)
  , (0xFFFFFFFFFFFFFFFF, 0xFFFFFFFFFFFFFFFF)
  , (1, 0), (0, 1), (1, 1)
  , (1, 0xFFFFFFFFFFFFFFFF), (0xFFFFFFFFFFFFFFFF, 1)
  , (0x8000000000000000, 0x8000000000000000)
  , (1, 0x8000000000000000), (0x8000000000000000, 1)
  , (0x5555555555555555, 0xAAAAAAAAAAAAAAAA)
  , (0xAAAAAAAAAAAAAAAA, 0x5555555555555555)
  , (0x5555555555555555, 0x5555555555555555)
  , (0xAAAAAAAAAAAAAAAA, 0xAAAAAAAAAAAAAAAA)
  , (0x0123456789ABCDEF, 0xFEDCBA9876543210)
  , (0xFEDCBA9876543210, 0x0123456789ABCDEF)
  , (0xFEDCBA9876543210, 0x0101010101010101)
  , (0x0101010101010101, 0xFEDCBA9876543210)
  , (0x8000000000000001, 0x8000000000000001)
  , (0x00000000FFFFFFFF, 0xFFFFFFFF00000000)
  , (0xFFFFFFFF00000000, 0x00000000FFFFFFFF)
  , (42, 0xFF), (0xFF, 42)
  , (0xDEADBEEF, 0x00FF00FF00FF00FF)
  , (0x00FF00FF00FF00FF, 0xDEADBEEF)
  , (0x8000000000000000, 0x0000000000000001)
  , (0x0000000000000001, 0x8000000000000000)
  , (0x7FFFFFFFFFFFFFFF, 0x8000000000000000)
  , (0x8000000000000000, 0x7FFFFFFFFFFFFFFF)
  , (7, 42), (42, 7)
  ]

operations :: [(String, Word# -> Word# -> Word#)]
operations =
  [ ("deposit", deposit), ("extract", extract)
  ]

main :: IO ()
main = mapM_ run operations
  where
    run (name, op) = mapM_ (\(s, m) -> putStrLn
      (name ++ " " ++ show s ++ " " ++ show m ++ " " ++ show (apply op s m))) pairs
