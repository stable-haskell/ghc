-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | S4: non-tail self recursion, as deep as n.
module S04Deep (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = sumTo n

sumTo :: Int# -> Int#
sumTo 0# = 0#
sumTo k = k +# sumTo (k -# 1#)
