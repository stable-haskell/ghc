-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: quotRemWord# with operand ≥ 2^63 (RO-4 / W1.16 follow-up).
-- Dividend depends on the entry Int# so STG cannot fold the division.
-- Both quot and rem are consumed so GHC keeps quotRemWord# (not quotWord# alone).
-- Fingerprint is asymmetric: word2Int# (4*q + r). A result-swap mutant
-- (quot/rem lanes swapped) cannot match (NU-1).
-- With args=0: unsigned (2^63 `quotRem` 3) = (3074457345618258602, 2);
-- fingerprint = word2Int# (plusWord# (timesWord# q 4##) r).
module WordQuotRem (entry) where

import GHC.Exts

{-# NOINLINE dividend #-}
dividend :: Int# -> Word#
dividend n = or# 0x8000000000000000## (int2Word# n)

{-# NOINLINE divisor #-}
divisor :: Int# -> Word#
divisor n = plusWord# 3## (int2Word# n)

entry :: Int# -> Int#
entry n =
  case quotRemWord# (dividend n) (divisor n) of
    (# q, r #) -> word2Int# (plusWord# (timesWord# q 4##) r)
