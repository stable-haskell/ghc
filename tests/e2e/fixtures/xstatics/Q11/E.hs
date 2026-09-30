-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module E (entry) where
import GHC.Exts
import D
go :: Int# -> R -> Int#
go 0# _ = 0#
go k (A (I# x) r) = x +# go (k -# 1#) r
go k (B (I# x) r) = 10# *# x +# go (k -# 1#) r
go _ Z = 0#
entry :: Int# -> Int#
entry n = go 7# b +# n
