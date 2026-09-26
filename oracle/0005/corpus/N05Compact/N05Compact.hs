-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | compactNew# allocating an empty compact region. The Word# size argument is
-- a literal; the Compact# result is discarded so the parent returns n. Compact
-- regions stay out of Goal 0005 scope long-term (primop completeness / CNF).
module N05Compact (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case runRW# (\s -> case compactNew# 0## s of (# s2, _ #) -> (# s2, n #)) of
  (# _, r #) -> r
