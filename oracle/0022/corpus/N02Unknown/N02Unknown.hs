-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | N2: a reachable unknown call of a function passed as a value.
module N02Unknown (entry) where

import GHC.Exts

apply :: (Int# -> Int#) -> Int# -> Int#
apply f x = f x
{-# NOINLINE apply #-}

add1 :: Int# -> Int#
add1 k = k +# 1#
{-# NOINLINE add1 #-}

entry :: Int# -> Int#
entry n = apply add1 n
