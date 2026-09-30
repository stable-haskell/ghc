-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module E (entry) where
import GHC.Exts
import D
entry :: Int# -> Int#
entry n = case xs of Cons a (Cons b _) -> a +# b +# n
