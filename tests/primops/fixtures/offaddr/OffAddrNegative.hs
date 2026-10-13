-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddrNegative (offAddrNegativePastEnd, offAddrNegativeShortSpan) where

import GHC.Exts
  ( Int#, State#
  , readInt8OffAddr#, readInt32OffAddr#, readFloatOffAddr#
  , writeInt8OffAddr#, writeWord32OffAddr#
  , indexInt32OffAddr#
  , intToInt8#, intToInt32#, wordToWord32#, int2Word#
  , mutableByteArrayContents#, newPinnedByteArray#
  )
import GHC.Types (IO(..), Int(..))

-- JVM-ONLY negatives (do NOT run natively without a sandbox).
--
-- GHC documents these bounds as unchecked ("must fully contain ... but this
-- is not checked"): a native run may read adjacent object bytes, fault, or
-- crash. The JVM profile implements F-B1 fail-closed: every OOB access
-- refuses (IndexOutOfBoundsException for span/overflow, IllegalStateException
-- for pure/static/closed). The runnable proof is OffAddrCheck (family mode);
-- these fixtures record the Haskell sites for future JVM-only negative runs
-- (expecting an exception, never a value).
--
-- Past-end: 16-byte array, 8-bit read at offset 16 (one past the end).
{-# NOINLINE offAddrNegativePastEnd #-}
offAddrNegativePastEnd :: IO Int
offAddrNegativePastEnd = IO $ \s0 ->
  case newPinnedByteArray# 16# s0 of
    (# s1, arr #) ->
      case mutableByteArrayContents# arr of
        addr -> case readInt8OffAddr# addr 16# s1 of
          (# s2, _ #) -> (# s2, I# 0# #)

-- Short span: 16-byte array, 32-bit read at index 4 (bytes 16..19, OOB).
{-# NOINLINE offAddrNegativeShortSpan #-}
offAddrNegativeShortSpan :: IO Int
offAddrNegativeShortSpan = IO $ \s0 ->
  case newPinnedByteArray# 16# s0 of
    (# s1, arr #) ->
      case mutableByteArrayContents# arr of
        addr -> case readInt32OffAddr# addr 4# s1 of
          (# s2, _ #) -> (# s2, I# 0# #)
