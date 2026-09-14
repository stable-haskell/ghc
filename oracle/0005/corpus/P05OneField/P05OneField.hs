-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P05OneField (entry) where

import GHC.Exts

-- A sum, so that worker/wrapper keeps the constructor at -O1.
data Box = Box Int# | NoBox

mk :: Int# -> Box
mk k = case k ># 0# of
  1# -> Box (k *# 2#)
  _ -> NoBox
{-# NOINLINE mk #-}

value :: Int# -> Int#
value k = case mk k of
  Box v -> v +# 1#
  NoBox -> 7#

-- Both constructors are built and matched in one run.
entry :: Int# -> Int#
entry n = value n +# 1000# *# value (negateInt# n)
