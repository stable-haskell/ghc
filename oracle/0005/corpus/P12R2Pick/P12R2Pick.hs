-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P12R2Pick (entry) where

import GHC.Exts
import P12R2PickLib

value :: Int# -> Int#
value k = case pick (A k) (B 1#) of
  A x -> x
  B y -> 0# -# y

-- A positive and a negative argument take both alternatives in one run.
entry :: Int# -> Int#
entry n = value n +# 100# *# value (negateInt# n)
