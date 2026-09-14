-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P08WordTail (entry) where

import GHC.Exts

count :: Word# -> Word# -> Word#
count 0## acc = acc
count k acc = count (minusWord# k 1##) (plusWord# acc (and# k 3##))
{-# NOINLINE count #-}

entry :: Int# -> Int#
entry n = word2Int# (count (int2Word# n) 0##)
