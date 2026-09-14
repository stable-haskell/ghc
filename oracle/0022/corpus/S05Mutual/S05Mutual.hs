-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | S5: mutual tail recursion between two top-level functions.
module S05Mutual (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = isEven n 0#

isEven :: Int# -> Int# -> Int#
isEven 0# acc = acc +# 1#
isEven k acc = isOdd (k -# 1#) (acc +# k)
{-# NOINLINE isEven #-}

isOdd :: Int# -> Int# -> Int#
isOdd 0# acc = acc
isOdd k acc = isEven (k -# 1#) (acc -# k)
{-# NOINLINE isOdd #-}
