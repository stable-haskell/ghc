-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples, UnboxedSums #-}

module P03Int8Wrap (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  let a = intToInt8# n
   in int8ToInt# (plusInt8# (timesInt8# a a) (subInt8# a (intToInt8# 3#)))
