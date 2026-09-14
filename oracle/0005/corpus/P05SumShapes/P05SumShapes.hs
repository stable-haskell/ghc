-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns, MagicHash, NoImplicitPrelude #-}

module P05SumShapes (entry) where

import GHC.Exts

data Shape = Circle Int# | Rect Int# Int# | Empty

mk :: Int# -> Shape
mk k = case remInt# k 3# of
  0# -> Circle k
  1# -> Rect k (k +# 1#)
  _ -> Empty
{-# NOINLINE mk #-}

area :: Shape -> Int#
area s = case s of
  Circle r -> r *# r *# 3#
  Rect w h -> w *# h
  Empty -> 0#
{-# NOINLINE area #-}

-- Each shape is forced before it is passed, so -O0 builds no thunk.
entry :: Int# -> Int#
entry n = case mk n of
  !s0 -> case mk (n +# 1#) of
    !s1 -> case mk (n +# 2#) of
      !s2 -> area s0 +# area s1 +# area s2
