-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddr32ByteNegative
  ( offAddr32ByteNegativePastEnd
  , offAddr32ByteNegativeShortSpan
  , offAddr32ByteNegativeElemPastEnd
  ) where

import GHC.Exts
  ( Int#, State#
  , indexWideCharOffAddr#
  , readWord8OffAddrAsWord32#, readWord8OffAddrAsFloat#
  , ord#
  , plusAddr#, mutableByteArrayContents#, newPinnedByteArray#
  )
import GHC.Types (IO(..), Int(..))

-- JVM-ONLY negatives (do NOT run natively without a sandbox).
--
-- GHC documents these bounds as unchecked ("must fully contain ... but this
-- is not checked"): a native run may read adjacent object bytes, fault, or
-- crash. The JVM profile implements F-B1 fail-closed: every OOB access
-- refuses (IndexOutOfBoundsException for span/overflow, IllegalStateException
-- for pure/static/closed). The runnable proof is OffAddr32ByteCheck (family
-- mode); these fixtures record the Haskell sites for future JVM-only negative
-- runs (expecting an exception, never a value).

-- Past-end: 16-byte array, 32-bit byte-offset read at offset 16
-- (needs bytes 16..19, one past the end).
{-# NOINLINE offAddr32ByteNegativePastEnd #-}
offAddr32ByteNegativePastEnd :: IO Int
offAddr32ByteNegativePastEnd = IO $ \s0 ->
  case newPinnedByteArray# 16# s0 of
    (# s1, arr #) ->
      case mutableByteArrayContents# arr of
        addr -> case readWord8OffAddrAsWord32# addr 16# s1 of
          (# s2, _ #) -> (# s2, I# 0# #)

-- Short span: 16-byte array, base+13 with 32-bit byte-offset read at 0
-- (needs bytes 13..16, byte 16 OOB).
{-# NOINLINE offAddr32ByteNegativeShortSpan #-}
offAddr32ByteNegativeShortSpan :: IO Int
offAddr32ByteNegativeShortSpan = IO $ \s0 ->
  case newPinnedByteArray# 16# s0 of
    (# s1, arr #) ->
      case mutableByteArrayContents# arr of
        addr -> case plusAddr# addr 13# of
          base13 -> case readWord8OffAddrAsFloat# base13 0# s1 of
            (# s2, _ #) -> (# s2, I# 0# #)

-- Element past-end: 16-byte array, element index 4 (bytes 16..19, OOB).
-- The pure index result is forced through ord# into the returned Int, so a
-- non-throwing run would return a value; the JVM must throw instead.
{-# NOINLINE offAddr32ByteNegativeElemPastEnd #-}
offAddr32ByteNegativeElemPastEnd :: IO Int
offAddr32ByteNegativeElemPastEnd = IO $ \s0 ->
  case newPinnedByteArray# 16# s0 of
    (# s1, arr #) ->
      case mutableByteArrayContents# arr of
        addr -> case indexWideCharOffAddr# addr 4# of
          wc -> (# s1, I# (ord# wc) #)
