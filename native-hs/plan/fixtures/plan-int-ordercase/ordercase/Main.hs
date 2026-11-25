{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Shape bet: O1 must retain each ORIGINAL op with 1#/DEFAULT alternatives.
-- Fresh native stdout is the independent oracle; no golden is stored here.
module Main where

import GHC.Exts (Int (I#), Int#, (+#), (-#), (*#), (<=#), (>=#), (/=#))

{-# NOINLINE rawLeCase #-}
rawLeCase :: Int# -> Int# -> Int#
rawLeCase x y = case x <=# y of 1# -> x +# y; _ -> x -# y

{-# NOINLINE rawGeCase #-}
rawGeCase :: Int# -> Int# -> Int#
rawGeCase x y = case x >=# y of 1# -> x *# y; _ -> x +# y

{-# NOINLINE rawNeqCase #-}
rawNeqCase :: Int# -> Int# -> Int#
rawNeqCase x y = case x /=# y of 1# -> x -# y; _ -> x *# y

leCase, geCase, neqCase :: Int -> Int -> Int
leCase (I# x) (I# y) = I# (rawLeCase x y)
geCase (I# x) (I# y) = I# (rawGeCase x y)
neqCase (I# x) (I# y) = I# (rawNeqCase x y)

inputs :: [(Int, Int)]
inputs = [(7,2),(-3,5),(0,0),(minBound,1),(maxBound,(-1)),
  (minBound,maxBound),(maxBound,minBound),(maxBound,maxBound),
  (minBound,minBound),(0,(-1)),((-1),0),(1,1)]

main :: IO ()
main = mapM_ (\f -> mapM_ (\(x,y) -> print (f x y)) inputs) [leCase,geCase,neqCase]
