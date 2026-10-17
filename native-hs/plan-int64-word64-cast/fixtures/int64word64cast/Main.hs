{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original jvm64 capture/native fixture, no expected-output capture or golden.
-- The exact surviving int64ToWord64#/word64ToInt64# bodies and actual producer
-- identities are acceptance conditions; never rewrite the source or captured
-- JSTG to fit.
module Main where

import GHC.Exts (Int64#, Word64#, int64ToWord64#, word64ToInt64#)
import GHC.Int (Int64 (I64#))
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawInt64ToWord64 #-}
rawInt64ToWord64 :: Int64# -> Word64#
rawInt64ToWord64 x = int64ToWord64# x

{-# NOINLINE rawWord64ToInt64 #-}
rawWord64ToInt64 :: Word64# -> Int64#
rawWord64ToInt64 x = word64ToInt64# x

toWord :: Int64 -> Word64
toWord (I64# x) = W64# (rawInt64ToWord64 x)

toInt :: Word64 -> Int64
toInt (W64# x) = I64# (rawWord64ToInt64 x)

-- Twelve all64bit observations per direction: signs, high32bits and
-- asymmetric patterns. Native GHC independently supplies future output.
intInputs :: [Int64]
intInputs = [0, 1, -1, 2, -2, minBound, maxBound, minBound + 1,
  maxBound - 1, -6148914691236517206, 81985529216486895, -81985529216486896]

wordInputs :: [Word64]
wordInputs = [0, 1, 2, 7, maxBound, maxBound - 1, minBound,
  9223372036854775807, 9223372036854775808, 9223372036854775809,
  0x0123456789abcdef, 0xfedcba9876543210]

main :: IO ()
main = do
  mapM_ (print . toWord) intInputs
  mapM_ (print . toInt) wordInputs
