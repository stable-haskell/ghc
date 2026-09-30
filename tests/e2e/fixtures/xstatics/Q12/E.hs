-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module E (entry) where
import GHC.Exts
import D
entry :: Int# -> Int#
entry n = case xs of { (_ : ys) -> case ys of { (_ : zs) -> case reallyUnsafePtrEquality# ys zs of { r1 -> case reallyUnsafePtrEquality# xs ys of { r2 -> case reallyUnsafePtrEquality# xs zs of { r3 -> r1 +# r2 +# r3 +# n -# n } } }; [] -> 0# }; [] -> 0# }
