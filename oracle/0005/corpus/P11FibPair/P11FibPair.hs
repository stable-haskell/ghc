-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

module P11FibPair (entry) where

import GHC.Exts

fibPair :: Int# -> (# Int#, Int# #)
fibPair 0# = (# 0#, 1# #)
fibPair k = case fibPair (k -# 1#) of (# a, b #) -> (# b, a +# b #)
{-# NOINLINE fibPair #-}

entry :: Int# -> Int#
entry n = case fibPair n of (# a, _ #) -> a
