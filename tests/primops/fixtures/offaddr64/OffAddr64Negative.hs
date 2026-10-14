-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddr64Negative (offAddr64NegativePastEnd, offAddr64NegativeShortSpan) where

import GHC.Exts
  ( readInt64OffAddr#, readWord8OffAddrAsWord64#, readDoubleOffAddr#
  , writeWord64OffAddr#, writeWord8OffAddrAsInt#
  , indexWord8OffAddrAsDouble#
  , mutableByteArrayContents#, newPinnedByteArray#
  )
import GHC.Types (IO(..), Int(..))

-- JVM-ONLY negatives (do NOT run natively without a sandbox).
--
-- GHC documents these bounds as unchecked ("must fully contain ... but this
-- is not checked"): a native run may read adjacent object bytes, fault, or
-- crash. The JVM profile implements F-B1 fail-closed: every OOB access
-- refuses (IndexOutOfBoundsException for span/overflow, IllegalStateException
-- for pure/static/closed). The runnable proof is OffAddr64Check (family mode,
-- all 30 negatives); these fixtures record Haskell sites for future JVM-only
-- negative runs (expecting an exception, never a value).
--
-- Past-end: 32-byte array, element read at index 4 (bytes 32..39, OOB).
{-# NOINLINE offAddr64NegativePastEnd #-}
offAddr64NegativePastEnd :: IO Int
offAddr64NegativePastEnd = IO $ \s0 ->
  case newPinnedByteArray# 32# s0 of
    (# s1, arr #) ->
      case mutableByteArrayContents# arr of
        addr -> case readInt64OffAddr# addr 4# s1 of
          (# s2, _ #) -> (# s2, I# 0# #)

-- Short span: 32-byte array, byte-offset read at offset 25 (bytes 25..32,
-- byte 32 OOB). Sibling sites (element double past-end, word64 write,
-- byte-offset int write, byte-offset double index) are covered by the
-- same Check arms; they are listed here so the source shape is greppable.
{-# NOINLINE offAddr64NegativeShortSpan #-}
offAddr64NegativeShortSpan :: IO Int
offAddr64NegativeShortSpan = IO $ \s0 ->
  case newPinnedByteArray# 32# s0 of
    (# s1, arr #) ->
      case mutableByteArrayContents# arr of
        addr -> case readWord8OffAddrAsWord64# addr 25# s1 of
          (# s2, _ #) -> (# s2, I# 0# #)
