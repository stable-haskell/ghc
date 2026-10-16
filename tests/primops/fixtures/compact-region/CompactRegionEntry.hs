-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Real-primop acceptance entry for the Goal 0028 empty-region compact slice.
--
-- Unlike the 'CompactSizeEntry' arithmetic model (which mirrors the sizing
-- algorithm in pure Haskell and never executes a primop), every arm here
-- executes the real 'compactNew#', 'compactResize#', and 'compactSize#'
-- primops with 'realWorld#' state threading. Arms 0..11 are differential:
-- each value must match the pinned native oracle exactly (see
-- 'CompactRegionNativeMain'). Arms cover the pinned chain (new0 size 4096,
-- resize0 to 8192 then 12288), region independence, rounding boundaries,
-- clamp bounds, shrink-still-appends, and allocator-not-used reporting.
-- High-bit Word# sizes follow the same unsigned add/round/clamp path on both
-- targets (wrap-to-small or 252-block clamp); differential arms for those
-- values are future work pending a leased native capture. Only the
-- native-invalid zero-block sub-case (which native barfs on) stays JVM-only
-- in 'CompactRegionNegative'.
module CompactRegionEntry (entry) where

import GHC.Exts

-- | New-region size in bytes for a requested size, via real primops.
{-# NOINLINE newSize #-}
newSize :: Word# -> Int#
newSize req = case compactNew# req realWorld# of
  (# s1, c #) -> case compactSize# c s1 of
    (# _, w #) -> word2Int# w

-- | Size after one resize of a fresh new0 region, via real primops.
{-# NOINLINE resizeSize #-}
resizeSize :: Word# -> Int#
resizeSize req = case compactNew# 0## realWorld# of
  (# s1, c #) -> case compactResize# c req s1 of
    s2 -> case compactSize# c s2 of
      (# _, w #) -> word2Int# w

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  -- Pinned empty-region chain.
  0# -> newSize 0## -- 4096
  1# -> resizeSize 0## -- 8192
  2# -> case compactNew# 0## realWorld# of
    (# s1, c #) -> case compactResize# c 0## s1 of
      s2 -> case compactResize# c 0## s2 of
        s3 -> case compactSize# c s3 of
          (# _, w #) -> word2Int# w -- 12288
  -- Independence: resizing A leaves B at 4096; combined sizeA*16384+sizeB.
  3# -> case compactNew# 0## realWorld# of
    (# s1, a #) -> case compactNew# 0## s1 of
      (# s2, b #) -> case compactResize# a 0## s2 of
        s3 -> case compactSize# a s3 of
          (# s4, wa #) -> case compactSize# b s4 of
            (# _, wb #) -> word2Int# wa *# 16384# +# word2Int# wb -- 134221824
  -- Rounding: 104-byte new overhead (3992 fills one block, 3993 spills).
  4# -> newSize 3992## -- 4096
  5# -> newSize 3993## -- 8192
  -- Rounding: 24-byte resize overhead on a fresh new0 region.
  6# -> resizeSize 4072## -- 8192
  7# -> resizeSize 4073## -- 12288
  -- Clamp bounds: 252-block maximum.
  8# -> newSize 10000000## -- 1032192
  9# -> resizeSize 50000000## -- 1036288
  -- Shrink still appends a group (252-block region plus one 2-block group).
  10# -> case compactNew# 10000000## realWorld# of
    (# s1, c #) -> case compactResize# c 4073## s1 of
      s2 -> case compactSize# c s2 of
        (# _, w #) -> word2Int# w -- 1040384
  -- Allocator size, never used bytes (100 requested still reports 4096).
  11# -> newSize 100## -- 4096
  -- Wildcard duplicates arm 0 (StablePtrEntry precedent): an incomplete
  -- case pulls patError, an out-of-program call the JVM leg refuses.
  _# -> newSize 0##
