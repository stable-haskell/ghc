-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | getMaskingState# under maskAsyncExceptions# / maskUninterruptible#.
-- Fingerprint: before*1000 + mask_*100 + uninterruptible*10 + after
-- GHC encoding: 0 unmasked, 1 non-interruptible, 2 interruptible → 0210 = 210.
module CatchMask (entry) where

import GHC.Exts

readMask :: State# RealWorld -> (# State# RealWorld, Int# #)
readMask s = getMaskingState# s
{-# NOINLINE readMask #-}

underMask :: State# RealWorld -> (# State# RealWorld, Int# #)
underMask s = maskAsyncExceptions# readMask s
{-# NOINLINE underMask #-}

underUnint :: State# RealWorld -> (# State# RealWorld, Int# #)
underUnint s = maskUninterruptible# readMask s
{-# NOINLINE underUnint #-}

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case getMaskingState# s0 of
      (# s1, a #) ->
        case underMask s1 of
          (# s2, b #) ->
            case underUnint s2 of
              (# s3, c #) ->
                case getMaskingState# s3 of
                  (# s4, d #) -> (# s4, a *# 1000# +# b *# 100# +# c *# 10# +# d #)) of
    (# _, r #) -> r
