-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | Non-tail recursion past an explicit, small stack limit.
module N10StackLimit (entry) where

import GHC.Exts

down :: Int# -> Int#
down 0# = 0#
down k = 1# +# down (k -# 1#)
{-# NOINLINE down #-}

entry :: Int# -> Int#
entry n = down n
