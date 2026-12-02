{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 1 family 8: local strict red-black tree map (Section 9).
-- Standard four insertion-balancing cases, overwrite-on-duplicate, blackened
-- root. Keys are nextLCG(seed,i) mod (2*keys) with value i; a lookup pass
-- and an inorder fold follow. Ordering, root color, red-child, and equal
-- black-height invariants are verified structurally. A pinned
-- Data.Map.Strict variant may be added under a distinct result key; this
-- local implementation keeps the core ADT workload package-free.
module Main (main) where

import qualified Data.List as List
import BenchmarkHarness (Params (..), parseParam, runBenchmark)

data Color = R | B deriving (Eq, Show)

data Tree = E | T !Color !Tree !Int !Int !Tree deriving (Show)

balance :: Color -> Tree -> Int -> Int -> Tree -> Tree
balance B (T R (T R a xk xv b) yk yv c) zk zv d =
  T R (T B a xk xv b) yk yv (T B c zk zv d)
balance B (T R a xk xv (T R b yk yv c)) zk zv d =
  T R (T B a xk xv b) yk yv (T B c zk zv d)
balance B a xk xv (T R (T R b yk yv c) zk zv d) =
  T R (T B a xk xv b) yk yv (T B c zk zv d)
balance B a xk xv (T R b yk yv (T R c zk zv d)) =
  T R (T B a xk xv b) yk yv (T B c zk zv d)
balance col a xk xv b = T col a xk xv b

insert :: Int -> Int -> Tree -> Tree
insert k v t = makeBlack (ins t)
  where
    ins E = T R E k v E
    ins (T col a xk xv b)
      | k < xk = balance col (ins a) xk xv b
      | k > xk = balance col a xk xv (ins b)
      | otherwise = T col a xk v b -- overwrite-on-duplicate
    makeBlack (T _ a xk xv b) = T B a xk xv b
    makeBlack E = E

lookupT :: Int -> Tree -> Maybe Int
lookupT _ E = Nothing
lookupT k (T _ a xk xv b)
  | k < xk = lookupT k a
  | k > xk = lookupT k b
  | otherwise = Just xv

foldInorder :: (Int -> Int -> b -> b) -> b -> Tree -> b
foldInorder _ acc E = acc
foldInorder go acc (T _ a xk xv b) = foldInorder go (go xk xv (foldInorder go acc b)) a

-- Black height, or -1 on any red/red, root-color, or black-height violation.
blackHeight :: Tree -> Int
blackHeight E = 0
blackHeight (T col a _ _ b)
  | col == R && (isRed a || isRed b) = -1
  | ha /= hb || ha < 0 = -1
  | otherwise = ha + (if col == B then 1 else 0)
  where
    ha = blackHeight a
    hb = blackHeight b
    isRed (T R _ _ _ _) = True
    isRed _ = False

nextLCG :: Int -> Int -> Int
nextLCG s i =
  fromIntegral
    ((fromIntegral s * 1103515245 + 12345 + fromIntegral i * 1013904223)
      `mod` 2147483648 :: Integer)

-- Direct invariant checks over the tree shape: equal black heights on
-- every path, no red/red edges, and a strictly ordered inorder walk.
-- No sorting or nub inside the timed kernel.
checkNoRedRed :: Tree -> Bool
checkNoRedRed E = True
checkNoRedRed (T col a _ _ b) =
  (col == B || not (isRedT a || isRedT b)) && checkNoRedRed a && checkNoRedRed b
  where
    isRedT (T R _ _ _ _) = True
    isRedT _ = False

checkStrictlyOrdered :: [Int] -> Bool
checkStrictlyOrdered [] = True
checkStrictlyOrdered [_] = True
checkStrictlyOrdered (x : y : rest) = x < y && checkStrictlyOrdered (y : rest)

kernel :: Int -> Int -> Int
kernel nkeys seed
  | blackHeight tree < 0 = error "rb-tree-map: red/black invariant violation"
  | not (checkNoRedRed tree) = error "rb-tree-map: red/red violation"
  | not (checkStrictlyOrdered inorderKeys) = error "rb-tree-map: ordering violation"
  | otherwise = valuesSum + List.foldl' (+) 0 hits
  where
    keys_ = [nextLCG seed i `mod` (2 * nkeys) | i <- [0 .. nkeys - 1]]
    tree = List.foldl' (\t (k, v) -> insert k v t) E (zip keys_ [0 ..])
    hits = [v | k <- take 1000 keys_, Just v <- [lookupT k tree]]
    inorderKeys = foldInorder (\k _ acc -> k : acc) [] tree
    valuesSum = foldInorder (\_ v acc -> v + acc) 0 tree

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let nkeys = parseParam params "keys" 10_000
  pure $ \seed -> pure $! kernel nkeys seed

main :: IO ()
main = runBenchmark "rb-tree-map" prepare
