{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where

import GHC.Exts (Int (I#), Int#, (+#), (-#), (<#))

-- The local function captures y and both branches tail-apply it. Whether the
-- pinned frontend retains a let-no-escape is an actual capture prerequisite.
{-# NOINLINE rawJoin #-}
rawJoin :: Int# -> Int# -> Int#
rawJoin x y =
  let {-# NOINLINE finish #-}
      finish :: Int# -> Int#
      finish z = z +# y
  in case x <# 0# of
       1# -> finish (x -# 1#)
       _ -> finish (x +# 1#)

observe :: (Int, Int) -> Int
observe (I# x, I# y) = I# (rawJoin x y)

-- Twenty-four original inputs; stdout is computed only through rawJoin.
probes :: [(Int, Int)]
probes =
  [ (0, 0), (0, 1), (0, -1)
  , (1, 7), (7, 1), (-1, 7), (7, -1)
  , (-7, 1), (1, -7), (-7, -1), (-1, -7)
  , (42, 17), (-42, 17), (17, -42)
  , (9223372036854775807, 0), (-9223372036854775808, 0)
  , (9223372036854775807, 1), (-9223372036854775808, -1)
  , (9223372036854775807, 9223372036854775807)
  , (-9223372036854775808, -9223372036854775808)
  , (-9223372036854775808, 9223372036854775807)
  , (9223372036854775807, -9223372036854775808)
  , (2147483648, -2147483649), (-2147483649, 2147483648)
  ]

main :: IO ()
main = mapM_ (print . observe) probes
