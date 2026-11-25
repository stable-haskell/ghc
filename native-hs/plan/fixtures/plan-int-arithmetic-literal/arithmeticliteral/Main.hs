{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source for later pinned capture/native/JAR differential. UNRUN.
-- Shape BET: three closed unary direct Int# operations with one literal.
-- Keep this source unchanged when capture decides whether that shape exists;
-- do not add a spare formal, rewrite JSTG, or guess exported worker names.
module Main (main) where

import GHC.Exts (Int (I#), Int#, (*#), (+#), (-#))

{-# NOINLINE rawLitAddI #-}
rawLitAddI :: Int# -> Int#
rawLitAddI x = x +# 9223372036854775807#

{-# NOINLINE rawLitSubI #-}
rawLitSubI :: Int# -> Int#
rawLitSubI x = (-9223372036854775808#) -# x

{-# NOINLINE rawLitMulI #-}
rawLitMulI :: Int# -> Int#
rawLitMulI x = x *# 3#

observe :: Int -> IO ()
observe (I# x) = do
  print (I# (rawLitAddI x))
  print (I# (rawLitSubI x))
  print (I# (rawLitMulI x))

-- Twelve inputs, three outputs each. Native GHC is the future independent
-- oracle; these include subtraction direction and signed64 wrap boundaries.
main :: IO ()
main = mapM_ observe
  [0, 1, -1, 2, -2, 3, -3, 17, -19,
   9223372036854775807, -9223372036854775808, -9223372036854775807]
