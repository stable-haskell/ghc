-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: quotRemInt# (toward-zero), asymmetric fingerprint (NU-1).
-- Operands depend on the entry Int# so STG cannot constant-fold the division.
-- Both quot and rem are consumed so GHC keeps quotRemInt# (not quotInt# alone).
-- Fingerprint is 4*q + r so a result-lane swap cannot match.
-- With args=0: (-17) `quotRem` 5 = (-3, -2); fingerprint = -14.
module IntQuotRem (entry) where

import GHC.Exts

{-# NOINLINE dividend #-}
dividend :: Int# -> Int#
dividend n = negateInt# (17# +# n)

{-# NOINLINE divisor #-}
divisor :: Int# -> Int#
divisor n = 5# +# n

entry :: Int# -> Int#
entry n =
  case quotRemInt# (dividend n) (divisor n) of
    (# q, r #) -> (q *# 4#) +# r
