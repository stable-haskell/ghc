-- SPDX-License-Identifier: Apache-2.0
-- CX-3 cyc probe (CAF-XMOD review shape): B closes the cycle through A's
-- CAF k. NOINLINE f keeps k a thunk CAF at -O1 (else f 4# folds to 5 and
-- k lowers to a static constructor, dissolving the CAF edge).
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module B (f, g) where
import GHC.Exts
import {-# SOURCE #-} A (k)
f :: Int# -> Int#
f x = x +# 1#
{-# NOINLINE f #-}
g :: Int# -> Int#
g n = case k of I# v -> v +# n +# n
