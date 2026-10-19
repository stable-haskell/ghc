-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where

import GHC.Exts
  ( Int (I#), Int#, (+#), (-#), intToInt8#, int8ToInt#
  , packInt8X16#, plusInt8X16#, unpackInt8X16#
  )
import System.Environment (getArgs)

-- Runtime seeds keep both original packs and the vector addition live.
-- Fresh capture must independently establish that these operations survived
-- optimization; the source and NOINLINE annotation alone do not prove that.
{-# NOINLINE rawAdd #-}
rawAdd :: Int# -> Int# -> [Int]
rawAdd x y =
  case unpackInt8X16# (plusInt8X16#
    (packInt8X16#
      (# intToInt8# (x +# 127#), intToInt8# (x -# 128#)
       , intToInt8# (x -# 1#), intToInt8# x
       , intToInt8# (x +# 1#), intToInt8# (x +# 126#)
       , intToInt8# (x -# 127#), intToInt8# (x +# 64#)
       , intToInt8# (x -# 64#), intToInt8# (x +# 100#)
       , intToInt8# (x -# 100#), intToInt8# (x +# 42#)
       , intToInt8# (x -# 42#), intToInt8# (x +# 7#)
       , intToInt8# (x -# 7#), intToInt8# (x +# 5#) #))
    (packInt8X16#
      (# intToInt8# (y +# 1#), intToInt8# (y -# 1#)
       , intToInt8# (y +# 1#), intToInt8# y
       , intToInt8# (y -# 1#), intToInt8# (y +# 2#)
       , intToInt8# (y -# 2#), intToInt8# (y +# 64#)
       , intToInt8# (y -# 65#), intToInt8# (y +# 100#)
       , intToInt8# (y -# 100#), intToInt8# (y -# 42#)
       , intToInt8# (y +# 42#), intToInt8# (y +# 121#)
       , intToInt8# (y -# 122#), intToInt8# (y +# 126#) #))) of
    (# a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p #) ->
      [ I# (int8ToInt# a), I# (int8ToInt# b), I# (int8ToInt# c), I# (int8ToInt# d)
      , I# (int8ToInt# e), I# (int8ToInt# f), I# (int8ToInt# g), I# (int8ToInt# h)
      , I# (int8ToInt# i), I# (int8ToInt# j), I# (int8ToInt# k), I# (int8ToInt# l)
      , I# (int8ToInt# m), I# (int8ToInt# n), I# (int8ToInt# o), I# (int8ToInt# p)
      ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [a, b] -> case (read a, read b) of
      (I# x, I# y) -> mapM_ print (rawAdd x y)
    _ -> error "expected two integer seeds"
