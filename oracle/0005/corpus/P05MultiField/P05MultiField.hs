-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P05MultiField (entry) where

import GHC.Exts

-- A sum, so that worker/wrapper keeps the constructor at -O1.
data Triple = Triple Int# Word# Char# | Unit

mk :: Int# -> Triple
mk k = case k <# 1000# of
  1# -> Triple (k -# 1#) (int2Word# (k *# 3#)) (chr# (remInt# k 10# +# 48#))
  _ -> Unit
{-# NOINLINE mk #-}

entry :: Int# -> Int#
entry n = case mk n of
  Triple a w c -> a +# word2Int# w +# ord# c
  Unit -> -1#
