-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module E (entry) where
import GHC.Exts
import D
entry :: Int# -> Int#
entry n = case t of T (I# a) (T (I# b) _) -> a +# b +# n
