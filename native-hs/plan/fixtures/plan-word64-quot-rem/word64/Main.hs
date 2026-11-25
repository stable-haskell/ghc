-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Word64#, quotWord64#, remWord64#)
import GHC.Word (Word64 (W64#))

-- Actual direct primop workers. NOINLINE does not prove captured JSTG shape
-- or native-lane selection; fresh capture and native/JAR checks remain UNRUN.
{-# NOINLINE rawQuotWord64 #-}
rawQuotWord64 :: Word64# -> Word64# -> Word64#
rawQuotWord64 x y = quotWord64# x y

{-# NOINLINE rawRemWord64 #-}
rawRemWord64 :: Word64# -> Word64# -> Word64#
rawRemWord64 x y = remWord64# x y

{-# NOINLINE observeQuot #-}
observeQuot :: Word64 -> Word64 -> Word64
observeQuot (W64# x) (W64# y) = W64# (rawQuotWord64 x y)

{-# NOINLINE observeRem #-}
observeRem :: Word64 -> Word64 -> Word64
observeRem (W64# x) (W64# y) = W64# (rawRemWord64 x y)

-- All operands are unsigned 64-bit values; no raw zero divisor is executed.
pairs :: [(Word64, Word64)]
pairs =
  [ (0,1), (0,maxBound), (1,1), (7,3), (3,7), (100,7)
  , (maxBound,1), (maxBound,2), (maxBound,3), (maxBound,maxBound)
  , (0x8000000000000000,1), (0x8000000000000000,2)
  , (0x8000000000000000,3), (0x8000000000000000,0x100000000)
  , (maxBound,0x8000000000000000), (0x7fffffffffffffff,maxBound)
  , (0x0123456789abcdef,0xfedcba987654321)
  , (0xfedcba9876543210,17), (0xffffffff,0x100000000)
  , (0x100000000,0xffffffff)
  ]

observe :: (Word64, Word64) -> IO ()
observe (x,y) = print (x,y,observeQuot x y,observeRem x y)

main :: IO ()
main = mapM_ observe pairs
