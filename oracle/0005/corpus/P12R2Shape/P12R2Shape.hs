-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns, MagicHash, NoImplicitPrelude #-}

module P12R2Shape (entry) where

import GHC.Exts
import P12R2ShapeLib

value :: Shape -> Int#
value s = case grow s of
  Circle r -> r
  Rect a b -> a *# b
  Empty -> 0#

pickEmpty :: Int# -> Shape
pickEmpty k = case k of
  0# -> Empty
  _ -> Circle k
{-# NOINLINE pickEmpty #-}

-- Every constructor is built and every alternative taken in one run. With
-- ARGS 7 the last shape is Empty, built from n (a constant floats to a CAF at
-- -O1) and forced before it is passed (-O0 would build a thunk).
entry :: Int# -> Int#
entry n = case pickEmpty (xorI# n 7#) of
  !e -> value (Rect n 3#) +# 1000# *# value (Circle n) +# 1000000# *# value e
