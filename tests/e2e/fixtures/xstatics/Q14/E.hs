-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module E (entry) where
import GHC.Exts
import D
e1 :: C
e1 = C 3# xs
{-# NOINLINE e1 #-}
entry :: Int# -> Int#
entry n = case e1 of { C _ t -> case getYs n of { C _ t2 -> case t of { C _ u ->
  case reallyUnsafePtrEquality# t xs of { b1 ->
  case reallyUnsafePtrEquality# t t2 of { b2 ->
  case reallyUnsafePtrEquality# u xs of { b3 -> b1 +# (10# *# b2) +# (100# *# b3) } } } ;
  N -> 0# } ; N -> 0# } ; N -> 0# }
