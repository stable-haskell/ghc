-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

module N04Gcd (entry) where

import GHC.Exts (Int (I#), Int#)

entry :: Int# -> Int#
entry n = case gcd (I# n) 36 of I# g -> g
