-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHCForeignImportPrim #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- | Goal 0024 ka7 slice: current-thread stack-clone primcall shape plus a
-- pinned-native differential reference.
--
-- 'captureNested' nests two NOINLINE continuations ('mid' over 'leaf') and
-- invokes @stg_cloneMyStackzh@ at the leaf, wrapping the unlifted snapshot
-- exactly like the pinned Backtrace consumer: the @StackSnapshot#@
-- reference in the lifted 'StackSnapshot' constructor, then 'Just'.
-- Correction (review 3f6c5aa5): this home-module @foreign import prim@
-- produces unit @main@ in JSTG, not @ghc-internal@, so this site is
-- intentionally OUTSIDE the exact admission (see the CloneBadUnit
-- fixture). Native source/FE reference only; JVM differential execution
-- follows the ghc-internal wiring and is explicitly not claimed here.
module CloneStackSlice (captureNested, depthTag) where

import GHC.Exts (Int (I#), Int#, RealWorld, StackSnapshot#, State#, (+#))
import GHC.Internal.Base (IO (..))
import GHC.Internal.Stack.CloneStack (StackSnapshot (..))

foreign import prim "stg_cloneMyStackzh"
  myCloneStack# :: State# RealWorld -> (# State# RealWorld, StackSnapshot# #)

-- | Leaf continuation: clones the current thread's stack.
{-# NOINLINE leaf #-}
leaf :: Int# -> State# RealWorld -> (# State# RealWorld, Int#, StackSnapshot# #)
leaf n s = case myCloneStack# s of
  (# s1, snap #) -> (# s1, n, snap #)

-- | Middle continuation: forces a nested return continuation above the leaf.
{-# NOINLINE mid #-}
mid :: Int# -> State# RealWorld -> (# State# RealWorld, Int#, StackSnapshot# #)
mid n s = case leaf (n +# 1#) s of
  (# s1, m, snap #) -> (# s1, m +# 10#, snap #)

-- | Capture under nested continuations; tag is 100 + 1 + 10 = 111.
{-# NOINLINE captureNested #-}
captureNested :: IO (Int, Maybe StackSnapshot)
captureNested = IO $ \s -> case mid 100# s of
  (# s1, m, snap #) -> (# s1, (I# m, Just (StackSnapshot snap)) #)

-- | Expected tag; the native main prints it after a major GC with the
-- snapshot live, mirroring testsuite/tests/rts/cloneMyStack.hs post-GC
-- validity (retained reference, not a decoder claim).
depthTag :: Int
depthTag = 111
