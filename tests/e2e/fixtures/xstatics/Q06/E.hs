-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module E (entry) where
import GHC.Exts
import D
entry :: Int# -> Int#
entry n = case xs of (I# a : I# b : _) -> a +# b +# n; _ -> n
