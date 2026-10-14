-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module StablePtrCellNegative
  ( spcNegativeOOBWrite, spcNegativeOOBRead, spcNegativeUnregistered
  ) where

import GHC.Exts
import GHC.Types (IO(..), Int(..))

-- JVM-ONLY negatives (do NOT run natively without a sandbox).
--
-- GHC documents array/addr bounds as unchecked: a native OOB StablePtr
-- write smashes adjacent heap, and an unregistered StablePtr read
-- observes a garbage pointer (deRef'ing it crashes). The JVM profile
-- implements F-B1 fail-closed plus unregistered refusal: OOB accesses
-- refuse (IndexOutOfBoundsException), loads without a registration refuse
-- (IllegalStateException, never null). The runnable proof is
-- StablePtrCellCheck; these fixtures record the Haskell sites for future
-- JVM-only negative runs (expecting an exception, never a value, and
-- never a deRef of an unregistered read).

-- Past-end: 32-byte array, element write at index 99.
{-# NOINLINE spcNegativeOOBWrite #-}
spcNegativeOOBWrite :: IO Int
spcNegativeOOBWrite = IO $ \s0 ->
  case newPinnedByteArray# 32# s0 of
    (# s1, arr #) -> case makeStablePtr# (I# 1#) s1 of
      (# s2, sp #) -> case writeStablePtrArray# arr 99# sp s2 of
        s3 -> (# s3, I# 0# #)

-- Past-end: 32-byte array, offaddr byte read at offset 99.
{-# NOINLINE spcNegativeOOBRead #-}
spcNegativeOOBRead :: IO Int
spcNegativeOOBRead = IO $ \s0 ->
  case newPinnedByteArray# 32# s0 of
    (# s1, arr #) -> case mutableByteArrayContents# arr of
      addr -> case readWord8OffAddrAsStablePtr# addr 99# s1 of
        (# s2, _ #) -> (# s2, I# 0# #)

-- Unregistered: fresh array, element read with no prior write. The result
-- is discarded (never deRef'd); the JVM must refuse the read itself.
{-# NOINLINE spcNegativeUnregistered #-}
spcNegativeUnregistered :: IO Int
spcNegativeUnregistered = IO $ \s0 ->
  case newPinnedByteArray# 32# s0 of
    (# s1, arr #) -> case readStablePtrArray# arr 0# s1 of
      (# s2, _ #) -> (# s2, I# 0# #)
