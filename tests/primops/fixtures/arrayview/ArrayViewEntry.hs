-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module ArrayViewEntry where

import GHC.Exts

-- Keep each primop at the captured STG boundary for the differential corpus.
{-# NOINLINE cloneArrayView #-}
cloneArrayView :: Array# Int -> Int# -> Int# -> Int#
cloneArrayView arr off n = case cloneArray# arr off n of
  cloned -> sizeofArray# cloned

{-# NOINLINE cloneSmallArrayView #-}
cloneSmallArrayView :: SmallArray# Int -> Int# -> Int# -> Int#
cloneSmallArrayView arr off n = case cloneSmallArray# arr off n of
  cloned -> sizeofSmallArray# cloned

{-# NOINLINE thawArrayView #-}
thawArrayView :: Array# Int -> Int# -> Int# -> State# s -> (# State# s, Int# #)
thawArrayView arr off n s0 = case thawArray# arr off n s0 of
  (# s1, cloned #) -> case sizeofMutableArray# cloned of
    size# -> (# s1, size# #)

{-# NOINLINE thawSmallArrayView #-}
thawSmallArrayView :: SmallArray# Int -> Int# -> Int# -> State# s -> (# State# s, Int# #)
thawSmallArrayView arr off n s0 = case thawSmallArray# arr off n s0 of
  (# s1, cloned #) -> case sizeofSmallMutableArray# cloned of
    size# -> (# s1, size# #)

{-# NOINLINE unsafeThawArrayView #-}
unsafeThawArrayView :: Array# Int -> State# s -> (# State# s, Int# #)
unsafeThawArrayView arr s0 = case unsafeThawArray# arr s0 of
  (# s1, mutable #) -> case sizeofMutableArray# mutable of
    size# -> (# s1, size# #)

{-# NOINLINE unsafeThawSmallArrayView #-}
unsafeThawSmallArrayView :: SmallArray# Int -> State# s -> (# State# s, Int# #)
unsafeThawSmallArrayView arr s0 = case unsafeThawSmallArray# arr s0 of
  (# s1, mutable #) -> case sizeofSmallMutableArray# mutable of
    size# -> (# s1, size# #)
