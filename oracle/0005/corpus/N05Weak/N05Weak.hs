-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | mkWeak# with a key, a value and a finalizer. The third argument is a
-- finalizer *action*, not a Maybe -- passing Nothing fails with "Couldn't match
-- expected type: State# RealWorld -> ...". The finalizer is a top-level
-- NOINLINE function, not a lambda.
module N05Weak (entry) where

import GHC.Exts

fin :: State# RealWorld -> (# State# RealWorld, Int #)
fin s = (# s, I# 0# #)
{-# NOINLINE fin #-}

entry :: Int# -> Int#
entry n = case runRW# (\s -> case mkWeak# (I# n) (I# n) fin s of
                                (# s2, _ #) -> (# s2, n #)) of
  (# _, r #) -> r
