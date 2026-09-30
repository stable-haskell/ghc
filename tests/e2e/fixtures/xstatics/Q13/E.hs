-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module E (entry) where
import GHC.Exts
import D
e1 :: C
e1 = C 7# d2
{-# NOINLINE e1 #-}
entry :: Int# -> Int#
entry n = case e1 of { C _ t -> case getD3 n of { C _ t2 ->
  case reallyUnsafePtrEquality# t d2 of { b1 ->
  case reallyUnsafePtrEquality# t2 d2 of { b2 -> b1 +# (10# *# b2) } } ; N -> 0# } ; N -> 0# }
