-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module E (entry) where
import GHC.Exts
import D
entry :: Int# -> Int#
entry n = case box of B k1 -> case getK of k2@(I# v) -> case k1 of I# w -> case reallyUnsafePtrEquality# k1 k2 of r -> r +# 0# +# (v -# w) +# n -# n
{-# NOINLINE entry #-}
