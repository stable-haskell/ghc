-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | Observing companion to N05Masking (W1.10-N05): N05Masking alone prints
-- unmasked getMaskingState# + n (n when unmasked), so masking is invisible.
-- This case fingerprints unmasked then maskAsyncExceptions# state into stdout.
module N05MaskingObserve (entry) where

import GHC.Exts

readMask :: State# RealWorld -> (# State# RealWorld, Int# #)
readMask s = getMaskingState# s
{-# NOINLINE readMask #-}

entry :: Int# -> Int#
entry n =
  case runRW# (\s0 ->
    case getMaskingState# s0 of
      (# s1, a #) ->
        case maskAsyncExceptions# readMask s1 of
          (# s2, b #) -> (# s2, a *# 10# +# b +# n #)) of
    (# _, r #) -> r
