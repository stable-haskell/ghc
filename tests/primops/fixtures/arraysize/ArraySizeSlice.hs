-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module ArraySizeSlice
  ( sizeofArr, sizeofMut, sizeofSmall, sizeofSmallMut, getSizeofSmallMut
  , copyArr, copySmall
  , entry
  ) where

import GHC.Exts

-- W2-R2 array-size queries (pinned vendor primops/vendor/primops.txt.pp:
-- SizeofArrayOp, SizeofMutableArrayOp, SizeofSmallArrayOp,
-- SizeofSmallMutableArrayOp, GetSizeofSmallMutableArrayOp). Total NoEffect
-- queries returning the number of elements. Keep each primop application in
-- the captured STG (NOINLINE); the differential corpus in
-- ArraySizeSliceNativeMain covers 0/1/n lengths, post-shrink logical
-- lengths, and frozen/mutable carriers.
--
-- W2-R2 copy continuation (CopyArrayOp, CopySmallArrayOp): frozen-source
-- 6-arg/state-only copies sharing the existing copyMutable emitter body
-- (HsArray.copyTo). Same NOINLINE capture rule; the corpus covers full,
-- slice, overlapping-in-spirit nonalias, and zero-length copies.

{-# NOINLINE sizeofArr #-}
sizeofArr :: Array# a -> Int#
sizeofArr arr = sizeofArray# arr

{-# NOINLINE sizeofMut #-}
sizeofMut :: MutableArray# s a -> Int#
sizeofMut arr = sizeofMutableArray# arr

{-# NOINLINE sizeofSmall #-}
sizeofSmall :: SmallArray# a -> Int#
sizeofSmall arr = sizeofSmallArray# arr

{-# NOINLINE sizeofSmallMut #-}
sizeofSmallMut :: SmallMutableArray# s a -> Int#
sizeofSmallMut arr = sizeofSmallMutableArray# arr

{-# NOINLINE getSizeofSmallMut #-}
getSizeofSmallMut :: SmallMutableArray# s a -> State# s -> (# State# s, Int# #)
getSizeofSmallMut arr s = getSizeofSmallMutableArray# arr s

{-# NOINLINE copyArr #-}
copyArr :: Array# a -> Int# -> MutableArray# s a -> Int# -> Int# -> State# s -> State# s
copyArr src srcOff dst dstOff n s = copyArray# src srcOff dst dstOff n s

{-# NOINLINE copySmall #-}
copySmall :: SmallArray# a -> Int# -> SmallMutableArray# s a -> Int# -> Int# -> State# s -> State# s
copySmall src srcOff dst dstOff n s = copySmallArray# src srcOff dst dstOff n s

-- Arity-1 stock link-gate probe (ghc_jvm build links Module.entry at
-- int -> int). Identity keeps the gate free of array carriers; the
-- differential corpus covers the size entries above.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = n
