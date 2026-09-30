-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module E (entry) where
import GHC.Exts
import D
entry :: Int# -> Int#
entry n = case xs of { (_ : ys) -> case reallyUnsafePtrEquality# ys xs of { r -> r +# n -# n }; [] -> 0# }
