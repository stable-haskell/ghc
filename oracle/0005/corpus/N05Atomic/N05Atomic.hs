-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | atomically# running a transaction that only returns. atomically#'s result
-- is lifted -- returning Int# fails with "Couldn't match a lifted type with an
-- unlifted type" -- so the transaction returns an Int and it is unboxed after.
-- The transaction is a top-level NOINLINE function, not a lambda.
module N05Atomic (entry) where

import GHC.Exts

txn :: State# RealWorld -> (# State# RealWorld, Int #)
txn s = (# s, I# 1# #)
{-# NOINLINE txn #-}

entry :: Int# -> Int#
entry n = case runRW# (\s -> atomically# txn s) of
  (# _, I# r #) -> r +# n
