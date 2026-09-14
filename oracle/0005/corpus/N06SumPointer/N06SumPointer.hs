-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedSums #-}

module N06SumPointer (entry) where

import GHC.Exts

data Box = Box Int#

split :: Int# -> (# Box | Int# #)
split k = case k ># 0# of
  1# -> (# Box k | #)
  _ -> (# | k #)
{-# NOINLINE split #-}

entry :: Int# -> Int#
entry n = case split n of
  (# Box x | #) -> x
  (# | y #) -> negateInt# y
