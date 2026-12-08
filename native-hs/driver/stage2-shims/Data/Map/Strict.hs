-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE BangPatterns #-}

module Data.Map.Strict
  ( Map
  , empty
  , null
  , size
  , singleton
  , fromList
  , toList
  , keys
  , elems
  , lookup
  , member
  , findWithDefault
  , insert
  , map
  ) where

import Prelude hiding (lookup, map, null)

data Map k v
  = Tip
  | Bin !Int !k !v !(Map k v) !(Map k v)

instance (Eq k, Eq v) => Eq (Map k v) where
  m1 == m2 = size m1 == size m2 && toList m1 == toList m2

instance (Ord k, Ord v) => Ord (Map k v) where
  compare m1 m2 = compare (toList m1) (toList m2)

instance (Show k, Show v) => Show (Map k v) where
  showsPrec d m =
    showParen (d > 10) $
      showString "fromList " . shows (toList m)

empty :: Map k v
empty = Tip

null :: Map k v -> Bool
null Tip = True
null (Bin _ _ _ _ _) = False

size :: Map k v -> Int
size Tip = 0
size (Bin sz _ _ _ _) = sz

singleton :: k -> v -> Map k v
singleton !k !v = Bin 1 k v Tip Tip

lookup :: (Ord k) => k -> Map k v -> Maybe v
lookup !_ Tip = Nothing
lookup !k (Bin _ kx vx l r) = case compare k kx of
  LT -> lookup k l
  GT -> lookup k r
  EQ -> Just vx

member :: (Ord k) => k -> Map k v -> Bool
member k m = case lookup k m of
  Just _ -> True
  Nothing -> False

findWithDefault :: (Ord k) => v -> k -> Map k v -> v
findWithDefault def k m = case lookup k m of
  Just v -> v
  Nothing -> def

insert :: (Ord k) => k -> v -> Map k v -> Map k v
insert !k !v Tip = singleton k v
insert !k !v (Bin sz kx vx l r) = case compare k kx of
  LT -> balanceL kx vx (insert k v l) r
  GT -> balanceR kx vx l (insert k v r)
  EQ -> Bin sz k v l r

fromList :: (Ord k) => [(k, v)] -> Map k v
fromList = go empty
  where
    -- Total: explicit strict tail recursion (no bare 'foldl'').
    go !acc [] = acc
    go !acc ((k, v) : rest) = go (insert k v acc) rest

toList :: Map k v -> [(k, v)]
toList m = go m []
  where
    go Tip acc = acc
    go (Bin _ k v l r) acc = go l ((k, v) : go r acc)

keys :: Map k v -> [k]
keys m = go m []
  where
    go Tip acc = acc
    go (Bin _ k _ l r) acc = go l (k : go r acc)

elems :: Map k v -> [v]
elems m = go m []
  where
    go Tip acc = acc
    go (Bin _ _ v l r) acc = go l (v : go r acc)

map :: (a -> b) -> Map k a -> Map k b
map _ Tip = Tip
map f (Bin sz k v l r) =
  let !v' = f v
  in Bin sz k v' (map f l) (map f r)

delta :: Int
delta = 3

ratio :: Int
ratio = 2

bin :: k -> v -> Map k v -> Map k v -> Map k v
bin k v l r = Bin (size l + size r + 1) k v l r

balanceL :: k -> v -> Map k v -> Map k v -> Map k v
balanceL k v l r = case r of
  Tip -> case l of
    Tip -> Bin 1 k v Tip Tip
    Bin _ _ _ Tip Tip -> Bin 2 k v l Tip
    Bin _ lk lv Tip (Bin _ lrk lrv _ _) ->
      Bin 3 lrk lrv (Bin 1 lk lv Tip Tip) (Bin 1 k v Tip Tip)
    Bin _ lk lv ll@(Bin _ _ _ _ _) Tip ->
      Bin 3 lk lv ll (Bin 1 k v Tip Tip)
    Bin lsz lk lv ll@(Bin llsz _ _ _ _) lr@(Bin lrsz lrk lrv lrl lrr)
      | lrsz < ratio * llsz ->
          Bin (1 + lsz) lk lv ll (Bin (1 + lrsz) k v lr Tip)
      | otherwise ->
          Bin (1 + lsz) lrk lrv
            (Bin (1 + llsz + size lrl) lk lv ll lrl)
            (Bin (1 + size lrr) k v lrr Tip)
  Bin rsz _ _ _ _ -> case l of
    Tip -> Bin (1 + rsz) k v Tip r
    Bin lsz lk lv ll lr
      | lsz > delta * rsz -> case (ll, lr) of
          (Bin llsz _ _ _ _, Bin lrsz lrk lrv lrl lrr)
            | lrsz < ratio * llsz -> bin lk lv ll (bin k v lr r)
            | otherwise -> bin lrk lrv (bin lk lv ll lrl) (bin k v lrr r)
          _ -> bin k v l r
      | otherwise -> Bin (1 + lsz + rsz) k v l r

balanceR :: k -> v -> Map k v -> Map k v -> Map k v
balanceR k v l r = case l of
  Tip -> case r of
    Tip -> Bin 1 k v Tip Tip
    Bin _ _ _ Tip Tip -> Bin 2 k v Tip r
    Bin _ rk rv (Bin _ rlk rlv _ _) Tip ->
      Bin 3 rlk rlv (Bin 1 k v Tip Tip) (Bin 1 rk rv Tip Tip)
    Bin _ rk rv Tip rr@(Bin _ _ _ _ _) ->
      Bin 3 rk rv (Bin 1 k v Tip Tip) rr
    Bin rsz rk rv rl@(Bin rlsz rlk rlv rll rlr) rr@(Bin rrsz _ _ _ _)
      | rlsz < ratio * rrsz ->
          Bin (1 + rsz) rk rv (Bin (1 + rlsz) k v Tip rl) rr
      | otherwise ->
          Bin (1 + rsz) rlk rlv
            (Bin (1 + size rll) k v Tip rll)
            (Bin (1 + rrsz + size rlr) rk rv rlr rr)
  Bin lsz _ _ _ _ -> case r of
    Tip -> Bin (1 + lsz) k v l Tip
    Bin rsz rk rv rl rr
      | rsz > delta * lsz -> case (rl, rr) of
          (Bin rlsz rlk rlv rll rlr, Bin rrsz _ _ _ _)
            | rlsz < ratio * rrsz -> bin rk rv (bin k v l rl) rr
            | otherwise -> bin rlk rlv (bin k v l rll) (bin rk rv rlr rr)
          _ -> bin k v l r
      | otherwise -> Bin (1 + lsz + rsz) k v l r
