-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE BangPatterns #-}

module Data.IntSet
  ( IntSet
  , empty
  , null
  , size
  , singleton
  , member
  , insert
  , deleteFindMin
  , fromList
  , toList
  , union
  ) where

import Prelude hiding (null)

data IntSet
  = Tip
  | Bin !Int !Int !IntSet !IntSet

instance Eq IntSet where
  s1 == s2 = size s1 == size s2 && toList s1 == toList s2

instance Ord IntSet where
  compare s1 s2 = compare (toList s1) (toList s2)

instance Show IntSet where
  showsPrec d s =
    showParen (d > 10) $
      showString "fromList " . shows (toList s)

empty :: IntSet
empty = Tip

null :: IntSet -> Bool
null Tip = True
null (Bin _ _ _ _) = False

size :: IntSet -> Int
size Tip = 0
size (Bin sz _ _ _) = sz

singleton :: Int -> IntSet
singleton !x = Bin 1 x Tip Tip

member :: Int -> IntSet -> Bool
member !_ Tip = False
member !x (Bin _ y l r) = case compare x y of
  LT -> member x l
  GT -> member x r
  EQ -> True

insert :: Int -> IntSet -> IntSet
insert !x Tip = singleton x
insert !x t@(Bin _ y l r) = case compare x y of
  LT -> balanceL y (insert x l) r
  GT -> balanceR y l (insert x r)
  EQ -> t

deleteFindMin :: IntSet -> (Int, IntSet)
deleteFindMin Tip = (0, Tip)
deleteFindMin (Bin _ x Tip r) = (x, r)
deleteFindMin (Bin _ x l r) =
  let (!xm, !l') = deleteFindMin l
  in (xm, balanceR x l' r)

fromList :: [Int] -> IntSet
fromList = go empty
  where
    -- Total: explicit strict tail recursion (no bare 'foldl'').
    go !acc [] = acc
    go !acc (x : rest) = go (insert x acc) rest

toList :: IntSet -> [Int]
toList s = go s []
  where
    go Tip acc = acc
    go (Bin _ x l r) acc = go l (x : go r acc)

union :: IntSet -> IntSet -> IntSet
union s1 s2 = go s1 (toList s2)
  where
    -- Total: explicit strict tail recursion (no bare 'foldl'').
    go !acc [] = acc
    go !acc (x : rest) = go (insert x acc) rest

delta :: Int
delta = 3

ratio :: Int
ratio = 2

bin :: Int -> IntSet -> IntSet -> IntSet
bin x l r = Bin (size l + size r + 1) x l r

balanceL :: Int -> IntSet -> IntSet -> IntSet
balanceL x l r = case r of
  Tip -> case l of
    Tip -> Bin 1 x Tip Tip
    Bin _ _ Tip Tip -> Bin 2 x l Tip
    Bin _ lx Tip (Bin _ lrx _ _) -> Bin 3 lrx (Bin 1 lx Tip Tip) (Bin 1 x Tip Tip)
    Bin _ lx ll@(Bin _ _ _ _) Tip -> Bin 3 lx ll (Bin 1 x Tip Tip)
    Bin lsz lx ll@(Bin llsz _ _ _) lr@(Bin lrsz lrx lrl lrr)
      | lrsz < ratio * llsz -> Bin (1 + lsz) lx ll (Bin (1 + lrsz) x lr Tip)
      | otherwise ->
          Bin (1 + lsz) lrx (Bin (1 + llsz + size lrl) lx ll lrl) (Bin (1 + size lrr) x lrr Tip)
  Bin rsz _ _ _ -> case l of
    Tip -> Bin (1 + rsz) x Tip r
    Bin lsz lx ll lr
      | lsz > delta * rsz -> case (ll, lr) of
          (Bin llsz _ _ _, Bin lrsz lrx lrl lrr)
            | lrsz < ratio * llsz -> bin lx ll (bin x lr r)
            | otherwise -> bin lrx (bin lx ll lrl) (bin x lrr r)
          _ -> bin x l r
      | otherwise -> Bin (1 + lsz + rsz) x l r

balanceR :: Int -> IntSet -> IntSet -> IntSet
balanceR x l r = case l of
  Tip -> case r of
    Tip -> Bin 1 x Tip Tip
    Bin _ _ Tip Tip -> Bin 2 x Tip r
    Bin _ rx (Bin _ rlx _ _) Tip -> Bin 3 rlx (Bin 1 x Tip Tip) (Bin 1 rx Tip Tip)
    Bin _ rx Tip rr@(Bin _ _ _ _) -> Bin 3 rx (Bin 1 x Tip Tip) rr
    Bin rsz rx rl@(Bin rlsz rlx rll rlr) rr@(Bin rrsz _ _ _)
      | rlsz < ratio * rrsz -> Bin (1 + rsz) rx (Bin (1 + rlsz) x Tip rl) rr
      | otherwise ->
          Bin (1 + rsz) rlx (Bin (1 + size rll) x Tip rll) (Bin (1 + rrsz + size rlr) rx rlr rr)
  Bin lsz _ _ _ -> case r of
    Tip -> Bin (1 + lsz) x l Tip
    Bin rsz rx rl rr
      | rsz > delta * lsz -> case (rl, rr) of
          (Bin rlsz rlx rll rlr, Bin rrsz _ _ _)
            | rlsz < ratio * rrsz -> bin rx (bin x l rl) rr
            | otherwise -> bin rlx (bin x l rll) (bin rx rlr rr)
          _ -> bin x l r
      | otherwise -> Bin (1 + lsz + rsz) x l r
