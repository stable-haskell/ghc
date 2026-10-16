-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Scalar constructor shapes for the partial @closureSize#@ slice
-- (0028-heapclosure).
--
-- Each constructor mirrors one pinned size case with strict (unboxed)
-- fields, a 'NOINLINE' builder, and a 'NOINLINE' observing entry that
-- scrutinises the value, so STG keeps the allocation and its field
-- evaluations at both @-O0@ and @-O1@. Inputs derive from the runtime
-- selector so constant folding cannot collapse the shapes.
--
-- Manifest shapes produced:
--
-- * 'Triple' (@Word8#@\/@Addr#@\/@Word8#@): @field_reps
--   [word8, addr, word8]@, pinned size 4 words (@Addr#@ is non-pointer
--   payload: 1 byte, @Addr#@ aligned to 8, 1 byte = 17 bytes in 3 words
--   plus the header).
-- * 'HCNothing' (nullary): @field_reps []@, pinned size 2 words
--   (header plus the minimum 1-word payload).
-- * 'HCPair' (@Int#@\/@Word8#@): @field_reps [int, word8]@, pinned size
--   3 words (8 + 1 bytes in 2 words plus the header).
--
-- Post-force size observers ('tripleSize', 'nothingSize', 'pairSize',
-- via 'sizeEntry') measure fresh ordinary constructors with
-- 'closureSize#' after scrutinising them to WHNF. JVM size pins live in
-- @HeapClosureSizeCheck@; native size rows are independent UNCOOKED
-- observations until a real pinned-GHC run exists. This fixture pins
-- the source shapes, their value projections, and the size
-- observations. Native-vs-JVM row equality and nullary\/static\/
-- minimum-padding native validation are Root-owned (out of slice
-- budget); claims stay PARTIAL.
module HeapClosureScalarEntry (entry, sizeEntry) where

import GHC.Exts
import GHC.Prim

-- | Packed discriminator: two sub-word fields around an 'Addr#'.
data Triple = Triple Word8# Addr# Word8#

-- | Nothing-style nullary.
data HCNothing = HCNothing

-- | Mixed aligned pair.
data HCPair = HCPair Int# Word8#

{-# NOINLINE mkTriple #-}
mkTriple :: Int# -> Triple
mkTriple n = Triple (wordToWord8# (int2Word# n)) nullAddr# (wordToWord8# (int2Word# (n +# 1#)))

{-# NOINLINE tripleSum #-}
tripleSum :: Int# -> Int#
tripleSum n = case mkTriple n of
  Triple a _ b -> word2Int# (word8ToWord# a) +# word2Int# (word8ToWord# b)

{-# NOINLINE mkNothing #-}
mkNothing :: Int# -> HCNothing
mkNothing _ = HCNothing

{-# NOINLINE nothingProj #-}
nothingProj :: Int# -> Int#
nothingProj n = case mkNothing n of
  HCNothing -> n +# 100#

{-# NOINLINE mkPair #-}
mkPair :: Int# -> HCPair
mkPair n = HCPair n (wordToWord8# (int2Word# n))

{-# NOINLINE pairSum #-}
pairSum :: Int# -> Int#
pairSum n = case mkPair n of
  HCPair i w -> i +# word2Int# (word8ToWord# w)

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry s = case s of
  0# -> tripleSum (s +# 5#)
  1# -> nothingProj (s +# 7#)
  _ -> pairSum (s +# 11#)

{-# NOINLINE tripleSize #-}
tripleSize :: Int# -> Int#
tripleSize n = case mkTriple n of t@(Triple _ _ _) -> closureSize# t

{-# NOINLINE nothingSize #-}
nothingSize :: Int# -> Int#
nothingSize n = case mkNothing n of t@HCNothing -> closureSize# t

{-# NOINLINE pairSize #-}
pairSize :: Int# -> Int#
pairSize n = case mkPair n of t@(HCPair _ _) -> closureSize# t

{-# NOINLINE sizeEntry #-}
sizeEntry :: Int# -> Int#
sizeEntry s = case s of
  0# -> tripleSize (s +# 5#)
  1# -> nothingSize (s +# 7#)
  _ -> pairSize (s +# 11#)
