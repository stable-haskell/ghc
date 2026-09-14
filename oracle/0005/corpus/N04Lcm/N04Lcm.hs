-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

module N04Lcm (entry) where

import GHC.Exts (Int (I#), Int#)

entry :: Int# -> Int#
entry n = case lcm (I# n) 14 of I# l -> l
