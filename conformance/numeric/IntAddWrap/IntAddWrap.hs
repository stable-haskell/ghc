-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | JVM entry: Int# addition wraps at 64-bit.
-- Uses the entry argument so STG cannot fold maxBound+1 to a literal.
-- With args=0: (maxBound - n) + (1 + n) → minBound.
module IntAddWrap (entry) where

import GHC.Exts

{-# NOINLINE add #-}
add :: Int# -> Int# -> Int#
add x y = x +# y

entry :: Int# -> Int#
entry n = add (9223372036854775807# -# n) (1# +# n)
