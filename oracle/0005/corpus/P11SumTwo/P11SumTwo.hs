-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P11SumTwo (entry) where

import GHC.Exts

classifyS :: Int# -> (# Int# | Word# #)
classifyS k = case k <# 0# of
  1# -> (# negateInt# k | #)
  _ -> (# | int2Word# k #)
{-# NOINLINE classifyS #-}

unpack :: Int# -> Int#
unpack k = case classifyS k of
  (# a | #) -> a
  (# | w #) -> word2Int# w *# 2#

-- Both alternatives are taken in one run.
entry :: Int# -> Int#
entry n = unpack n +# 1000# *# unpack (negateInt# n)
