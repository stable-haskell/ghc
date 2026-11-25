{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Real pinned-GHC capture/native differential fixture. Select each raw worker
-- separately through the existing whole-method plan route. Preserve native
-- stdout as the independent oracle; no expected-output capture is stored here.
module Main where

import GHC.Exts (Int (I#), Int#, (<#), (<=#), (>#), (>=#), (==#), (/=#))

{-# NOINLINE rawLt #-}
rawLt :: Int# -> Int# -> Int#
rawLt x y = x <# y

{-# NOINLINE rawLe #-}
rawLe :: Int# -> Int# -> Int#
rawLe x y = x <=# y

{-# NOINLINE rawGt #-}
rawGt :: Int# -> Int# -> Int#
rawGt x y = x ># y

{-# NOINLINE rawGe #-}
rawGe :: Int# -> Int# -> Int#
rawGe x y = x >=# y

{-# NOINLINE rawEq #-}
rawEq :: Int# -> Int# -> Int#
rawEq x y = x ==# y

{-# NOINLINE rawNe #-}
rawNe :: Int# -> Int# -> Int#
rawNe x y = x /=# y

lt, le, gt, ge, eq, ne :: Int -> Int -> Int
lt (I# x) (I# y) = I# (rawLt x y)
le (I# x) (I# y) = I# (rawLe x y)
gt (I# x) (I# y) = I# (rawGt x y)
ge (I# x) (I# y) = I# (rawGe x y)
eq (I# x) (I# y) = I# (rawEq x y)
ne (I# x) (I# y) = I# (rawNe x y)

observe :: Int -> Int -> IO ()
observe x y = do
  print (lt x y)
  print (le x y)
  print (gt x y)
  print (ge x y)
  print (eq x y)
  print (ne x y)

main :: IO ()
main = do
  observe 7 2
  observe 2 7
  observe 7 7
  observe (-3) 5
  observe 5 (-3)
  observe 0 (-1)
  observe (-1) 0
  observe minBound maxBound
  observe maxBound minBound
  observe minBound minBound
  observe maxBound maxBound
  observe 0 0
