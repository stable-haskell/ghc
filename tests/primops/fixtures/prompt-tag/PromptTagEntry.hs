-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module PromptTagEntry (entry) where

import GHC.Exts

-- Preserve an actual state-dependent allocation boundary at O0 and O1.
{-# NOINLINE newTag #-}
newTag :: State# RealWorld -> (# State# RealWorld, PromptTag# () #)
newTag s = newPromptTag# s

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry selector = runRW# (\s0 ->
  case newTag s0 of
    (# s1, a #) -> case newTag s1 of
      (# _, b #) -> case selector of
        0# -> reallyUnsafePtrEquality# a a
        1# -> reallyUnsafePtrEquality# a b
        2# -> reallyUnsafePtrEquality# b a
        _ -> reallyUnsafePtrEquality# b b)
