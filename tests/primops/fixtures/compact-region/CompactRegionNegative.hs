-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module CompactRegionNegative
  ( cnNegativeNewHuge
  , cnNegativeNewHighBit
  , cnNegativeResizeHuge
  ) where

import GHC.Exts
import GHC.Types (IO (..), Int (..))

-- JVM-ONLY negatives (do NOT run natively; not differential).
--
-- The JVM target normalizes Word# sizes exactly like pinned native
-- (unsigned header add, block round-up, 252-block clamp), so ordinary
-- high-bit sizes wrap or clamp to real regions on both targets. Only the
-- native-invalid zero-block sub-case still refuses: the normalized size is
-- 0 ('n_blocks == 0'), which native 'allocGroup' rejects with a fatal barf
-- while the JVM target raises IllegalStateException naming the unsigned
-- value. That sub-case is 'new' sizes 2^64-4199..2^64-104 and 'resize'
-- sizes 2^64-4119..2^64-24. Recorded here as Haskell sites for future
-- JVM-only negative runs (expecting an exception, never a value).

-- Zero-block new (high edge): Word# 2^64-104 normalizes to 0 blocks.
{-# NOINLINE cnNegativeNewHuge #-}
cnNegativeNewHuge :: IO Int
cnNegativeNewHuge = IO $ \s0 ->
  case compactNew# (int2Word# (-104#)) s0 of
    (# s1, c #) -> case compactSize# c s1 of
      (# s2, _ #) -> (# s2, I# 0# #)

-- Zero-block new (low edge): Word# 2^64-4199 normalizes to 0 blocks.
{-# NOINLINE cnNegativeNewHighBit #-}
cnNegativeNewHighBit :: IO Int
cnNegativeNewHighBit = IO $ \s0 ->
  case compactNew# (int2Word# (-4199#)) s0 of
    (# s1, c #) -> case compactSize# c s1 of
      (# s2, _ #) -> (# s2, I# 0# #)

-- Zero-block resize (high edge) on a fresh new0 region: Word# 2^64-24
-- normalizes to 0 blocks; the region is left unchanged.
{-# NOINLINE cnNegativeResizeHuge #-}
cnNegativeResizeHuge :: IO Int
cnNegativeResizeHuge = IO $ \s0 ->
  case compactNew# 0## s0 of
    (# s1, c #) -> case compactResize# c (int2Word# (-24#)) s1 of
      s2 -> case compactSize# c s2 of
        (# s3, _ #) -> (# s3, I# 0# #)
