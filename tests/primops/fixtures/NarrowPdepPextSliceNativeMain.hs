-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import Data.Bits (shiftL, shiftR, xor)
import GHC.Exts (Word(W#), Word#)
import NarrowPdepPextSlice

apply :: (Word# -> Word# -> Word#) -> Word -> Word -> Word
apply f (W# s) (W# m) = W# (f s m)

-- Shared with NarrowPdepPextCheck's differential output (unsigned decimals).
-- Covers, for each of the 8/16/32-bit widths: zero, mask zero, all-ones,
-- single bits at and around the width boundary, masks wider than the value
-- (high mask bits must be ignored), values wider than the mask, interleaved
-- nibbles and asymmetric pairs in both orders, plus seeded xorshift64
-- randoms.
edges :: [(Word, Word)]
edges =
  [ (0, 0)
  , (0, 0xFFFFFFFFFFFFFFFF)
  , (0xFFFFFFFFFFFFFFFF, 0)
  , (0xFFFFFFFFFFFFFFFF, 0xFFFFFFFFFFFFFFFF)
  , (1, 0), (0, 1), (1, 1)
  , (1, 0xFFFFFFFFFFFFFFFF), (0xFFFFFFFFFFFFFFFF, 1)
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
  , (7, 42), (42, 7)
  ]
  ++ concatMap boundary [8, 16, 32]
  ++ wider
  where
    bit k = shiftL 1 k
    -- Single bits at/around the width boundary, both lanes and orders.
    boundary w =
      [ (bit (w - 1), bit (w - 1))
      , (bit w, bit w)
      , (bit (w - 1), bit w), (bit w, bit (w - 1))
      , (bit (w - 1), 0xFFFFFFFFFFFFFFFF)
      , (0xFFFFFFFFFFFFFFFF, bit (w - 1))
      , (bit w, 0xFFFFFFFFFFFFFFFF)
      , (0xFFFFFFFFFFFFFFFF, bit w)
      , (bit (w - 1), (bit w - 1)), ((bit w - 1), bit (w - 1))
      ]
    -- Masks wider than the value and values wider than the mask: high
    -- bits outside the narrow width must not affect the low-width result.
    wider =
      [ (0xFF, 0xFFFFFFFFFFFFFFFF), (0xFFFFFFFFFFFFFFFF, 0xFF)
      , (0xFFFF, 0xFFFFFFFFFFFFFFFF), (0xFFFFFFFFFFFFFFFF, 0xFFFF)
      , (0xFFFFFFFF, 0xFFFFFFFFFFFFFFFF), (0xFFFFFFFFFFFFFFFF, 0xFFFFFFFF)
      , (0xFF, 0xFF00), (0xFF00, 0xFF)
      , (0xFFFF, 0xFFFF0000), (0xFFFF0000, 0xFFFF)
      , (0xFFFFFFFF, 0xFFFFFFFF00000000), (0xFFFFFFFF00000000, 0xFFFFFFFF)
      , (0xFF, 0x100), (0x100, 0xFF)
      , (0xFFFF, 0x10000), (0x10000, 0xFFFF)
      , (0xFFFFFFFF, 0x100000000), (0x100000000, 0xFFFFFFFF)
      , (0x8000000000000000, 0x8000000000000000)
      , (0x8000000000000000, 0x0000000000000001)
      , (0x0000000000000001, 0x8000000000000000)
      , (0x7FFFFFFFFFFFFFFF, 0x8000000000000000)
      , (0x8000000000000000, 0x7FFFFFFFFFFFFFFF)
      ]

-- Deterministic xorshift64 stream; the seed is fixed so -O0 and -O1 agree.
xorshift :: Word -> Word
xorshift x =
  let a = x `xor` shiftL x 13
      b = a `xor` shiftR a 7
      c = b `xor` shiftL b 17
  in c

randoms :: [(Word, Word)]
randoms = take 64 (pairUp (iterate xorshift 0x4E50584445585438))
  where
    pairUp (a:b:rest) = (a, b) : pairUp rest
    pairUp _ = []

pairs :: [(Word, Word)]
pairs = edges ++ randoms

operations :: [(String, Word# -> Word# -> Word#)]
operations =
  [ ("deposit8", deposit8), ("deposit16", deposit16), ("deposit32", deposit32)
  , ("extract8", extract8), ("extract16", extract16), ("extract32", extract32)
  ]

main :: IO ()
main = mapM_ run operations
  where
    run (name, op) = mapM_ (\(s, m) -> putStrLn
      (name ++ " " ++ show s ++ " " ++ show m ++ " " ++ show (apply op s m))) pairs
