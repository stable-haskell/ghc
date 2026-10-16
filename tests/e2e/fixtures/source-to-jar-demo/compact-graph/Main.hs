-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO (..))

-- Compact-graph predicates through the real primops (the NOINLINE
-- discipline of the compact-region/unpack-closure fixtures):
-- NOINLINE helpers plus literal sizes keep every primop a runtime
-- call at -O0 and -O1. Graphs are as-pattern-bound post-case so no
-- thunk reaches a copy or membership test. This slice drives the six
-- genuinely implemented graph/block primops: compactAdd#,
-- compactAddWithSharing#, compactContains#, compactContainsAny#,
-- compactGetFirstBlock#, and compactGetNextBlock#.
-- compactNew#/compactResize# appear only as region scaffolding.
-- compactFixupPointers# always refuses (no positive predicate
-- exists) and stays out of this slice, as do import allocation
-- (compactAllocateBlock#), thunks, cycles, static elision, and
-- over-capacity negatives.
data Leaf = Leaf Int#
data Pair = Pair Leaf Leaf

{-# NOINLINE mkLeaf #-}
mkLeaf :: Int# -> Leaf
mkLeaf n = Leaf n

{-# NOINLINE mkPair #-}
mkPair :: Leaf -> Leaf -> Pair
mkPair a b = Pair a b

-- Membership of a never-added leaf in a fresh region: 0.
{-# NOINLINE freshContains #-}
freshContains :: IO Int
freshContains = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkLeaf 11# of
      l@(Leaf _) ->
        case compactContains# c l s1 of
          (# s2, b #) -> (# s2, I# b #)

-- Any-region membership of a never-added leaf: 0.
{-# NOINLINE freshContainsAny #-}
freshContainsAny :: IO Int
freshContainsAny = IO $ \s0 ->
  case mkLeaf 11# of
    l@(Leaf _) ->
      case compactContainsAny# l s0 of
        (# s1, b #) -> (# s1, I# b #)

-- Add a leaf: (copy equals, copy member, copy any-member, original outside).
{-# NOINLINE addLeafBits #-}
addLeafBits :: IO (Int, Int, Int, Int)
addLeafBits = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkLeaf 11# of
      l@(Leaf _) ->
        case compactAdd# c l s1 of
          (# s2, cp #) -> case cp of
            cp@(Leaf n) ->
              case compactContains# c cp s2 of
                (# s3, b1 #) -> case compactContainsAny# cp s3 of
                  (# s4, b2 #) -> case compactContains# c l s4 of
                    (# s5, b3 #) ->
                      (# s5, (I# (n ==# 11#), I# b1, I# b2, I# b3) #)

-- Add a pair: (left equals, right equals, copy member, left-child
-- member, right-child member).
{-# NOINLINE addPairBits #-}
addPairBits :: IO (Int, Int, Int, Int, Int)
addPairBits = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkLeaf 11# of
      a@(Leaf _) ->
        case mkLeaf 22# of
          b@(Leaf _) ->
            case mkPair a b of
              p@(Pair _ _) ->
                case compactAdd# c p s1 of
                  (# s2, cp #) -> case cp of
                    cp@(Pair x y) ->
                      case x of
                        x@(Leaf m) -> case y of
                          y@(Leaf n) ->
                            case compactContains# c cp s2 of
                              (# s3, bit #) -> case compactContains# c x s3 of
                                (# s4, bitL #) -> case compactContains# c y s4 of
                                  (# s5, bitR #) ->
                                    (# s5, (I# (m ==# 11#), I# (n ==# 22#), I# bit, I# bitL, I# bitR) #)

-- Add a shared dag with sharing: (left, right, member, any-member,
-- identity).
{-# NOINLINE sharingBits #-}
sharingBits :: IO (Int, Int, Int, Int, Int)
sharingBits = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) ->
    case mkLeaf 7# of
      sh@(Leaf _) ->
        case mkPair sh sh of
          d@(Pair _ _) ->
            case compactAddWithSharing# c d s1 of
              (# s2, cp #) -> case cp of
                cp@(Pair x y) ->
                  case x of
                    x@(Leaf m) -> case y of
                      y@(Leaf n) ->
                        case compactContains# c cp s2 of
                          (# s3, b1 #) -> case compactContainsAny# cp s3 of
                            (# s4, b2 #) -> case makeStableName# x s4 of
                              (# s5, snx #) -> case makeStableName# y s5 of
                                (# s6, sny #) ->
                                  (# s6, (I# (m ==# 7#), I# (n ==# 7#), I# b1, I# b2, I# (eqStableName# snx sny)) #)

-- A copy owned by A reads outside a fresh B: 0.
{-# NOINLINE crossBits #-}
crossBits :: IO Int
crossBits = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, a #) -> case compactNew# 0## s1 of
    (# s2, b #) ->
      case mkLeaf 11# of
        l@(Leaf _) ->
          case compactAdd# a l s2 of
            (# s3, cp #) -> case compactContains# b cp s3 of
              (# s4, bit #) -> (# s4, I# bit #)

-- First-block walk on a fresh region: (utilized, repeated-handle stable).
{-# NOINLINE walkFirstBits #-}
walkFirstBits :: IO (Int, Int)
walkFirstBits = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) -> case compactGetFirstBlock# c s1 of
    (# s2, h1, w1 #) -> case compactGetFirstBlock# c s2 of
      (# s3, h2, _ #) -> (# s3, (I# (word2Int# w1), I# (eqAddr# h1 h2)) #)

-- Next-block walk on a resized region: (second utilized, second
-- non-null, past-last size, past-last null).
{-# NOINLINE walkNextBits #-}
walkNextBits :: IO (Int, Int, Int, Int)
walkNextBits = IO $ \s0 -> case compactNew# 0## s0 of
  (# s1, c #) -> case compactResize# c 0## s1 of
    s2 -> case compactGetFirstBlock# c s2 of
      (# s3, h1, _ #) -> case compactGetNextBlock# c h1 s3 of
        (# s4, h2, w2 #) -> case compactGetNextBlock# c h2 s4 of
          (# s5, h3, w3 #) ->
            (# s5, ( I# (word2Int# w2)
                   , I# (eqAddr# h2 nullAddr# ==# 0#)
                   , I# (word2Int# w3)
                   , I# (eqAddr# h3 nullAddr#)) #)

main :: IO ()
main = do
  bFresh <- freshContains
  bFreshAny <- freshContainsAny
  (bLeafEq, bLeafIn, bLeafAny, bLeafOut) <- addLeafBits
  (bPairL, bPairR, bPairIn, bPairLIn, bPairRIn) <- addPairBits
  (bShL, bShR, bShIn, bShAny, bShId) <- sharingBits
  bCross <- crossBits
  (bFirstSize, bFirstStable) <- walkFirstBits
  (bSecondSize, bSecondNN, bLastSize, bLastNull) <- walkNextBits
  -- Pinned graph values: copies equal their originals, membership
  -- bits read 1 inside and 0 outside (roots and both pair children),
  -- shared children keep their identity, and walks report 104/24/0
  -- with a null terminator.
  -- Each failed predicate has a distinct error label and must fail
  -- the run.
  if bFresh /= 0
    then error "g:contains-fresh"
    else if bFreshAny /= 0
      then error "g:contains-any-fresh"
      else if bLeafEq /= 1
        then error "g:add-leaf-equal"
        else if bLeafIn /= 1
          then error "g:add-leaf-contains"
          else if bLeafAny /= 1
            then error "g:add-leaf-contains-any"
            else if bLeafOut /= 0
              then error "g:add-leaf-original-outside"
              else if bPairL /= 1
                then error "g:add-pair-left"
                else if bPairR /= 1
                  then error "g:add-pair-right"
                  else if bPairIn /= 1
                    then error "g:add-pair-contains"
                    else if bPairLIn /= 1
                      then error "g:add-pair-left-contains"
                      else if bPairRIn /= 1
                        then error "g:add-pair-right-contains"
                        else if bShL /= 1
                          then error "g:sharing-left"
                          else if bShR /= 1
                            then error "g:sharing-right"
                            else if bShIn /= 1
                              then error "g:sharing-contains"
                              else if bShAny /= 1
                                then error "g:sharing-contains-any"
                                else if bShId /= 1
                                  then error "g:sharing-identity"
                                  else if bCross /= 0
                                    then error "g:cross-region-outside"
                                    else if bFirstSize /= 104
                                      then error "g:walk-first-size"
                                      else if bFirstStable /= 1
                                        then error "g:walk-first-stable"
                                        else if bSecondSize /= 24
                                          then error "g:walk-second-size"
                                          else if bSecondNN /= 1
                                            then error "g:walk-second-nonnull"
                                            else if bLastSize /= 0
                                              then error "g:walk-past-last-size"
                                              else if bLastNull /= 1
                                                then error "g:walk-past-last-null"
                                                else putStrLn "compact-graph:ok"
