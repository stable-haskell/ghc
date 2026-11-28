{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family: lsm-sorted-run-merge (Layer 1).
-- LSM-style sorted-run merge over an immutable key space: a deterministic
-- seeded corpus of sorted flush runs (one sorted list per run, as an LSM
-- memtable flush would emit) is merged to a single sorted output by two
-- independent orders selected by --variant ("two-way" pairwise tree merge
-- or "heap-merge" k-way tournament merge over a 'Data.Set' heap); every
-- iteration computes both orders and requires exact agreement, so both
-- variants share one deterministic checksum.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import Data.List (sort)
import qualified Data.IntMap.Strict as IM
import qualified Data.Set as Set
import Tier5Util (readInt)

-- | Deterministic pseudo-random key in [0, 1000002].
genKey :: Int -> Int -> Int -> Int
genKey seed run i = (seed * 2654435761 + run * 40503 + i * 65599) `mod` 1000003

-- | One sorted flush run: seeded keys sorted ascending.
genRun :: Int -> Int -> Int -> [Int]
genRun seed run n = sort [genKey seed run i | i <- [0 .. n - 1]]

-- | The full set of flush runs for one iteration.
genRuns :: Int -> Int -> Int -> [[Int]]
genRuns seed runs n = [genRun seed r n | r <- [0 .. runs - 1]]

-- | Merge two sorted lists (single self-recursive pass).
mergeTwo :: [Int] -> [Int] -> [Int]
mergeTwo [] ys = ys
mergeTwo xs [] = xs
mergeTwo (x : xs) (y : ys)
  | x <= y = x : mergeTwo xs (y : ys)
  | otherwise = y : mergeTwo (x : xs) ys

-- | One pairwise combining round over the run list.
mergePairs :: [[Int]] -> [[Int]]
mergePairs [] = []
mergePairs [x] = [x]
mergePairs (a : b : rest) = mergeTwo a b : mergePairs rest

-- | Pairwise tree merge of all runs into one sorted list.
mergeTree :: [[Int]] -> [Int]
mergeTree [] = []
mergeTree [x] = x
mergeTree xss = mergeTree (mergePairs xss)

-- | Seed the tournament heap: a set of (firstKey, tag) plus a tag -> tail map.
seedHeap :: [[Int]] -> Int -> (Set.Set (Int, Int), IM.IntMap [Int])
seedHeap [] _ = (Set.empty, IM.empty)
seedHeap (r : rs) t = case r of
  [] -> seedHeap rs (t + 1)
  (k : ks) ->
    let (heap, tails) = seedHeap rs (t + 1)
    in (Set.insert (k, t) heap, IM.insert t ks tails)

-- | Drain the tournament heap into a sorted list (single self-recursive pass).
drainHeap :: Set.Set (Int, Int) -> IM.IntMap [Int] -> [Int] -> [Int]
drainHeap heap tails acc = case Set.minView heap of
  Nothing -> reverse acc
  Just ((k, t), heap1) -> case IM.lookup t tails of
    Nothing -> error "lsm-sorted-run-merge: heap tag without tail"
    Just rest -> case rest of
      [] -> drainHeap heap1 tails (k : acc)
      (k2 : ks2) -> drainHeap (Set.insert (k2, t) heap1) (IM.insert t ks2 tails) (k : acc)

-- | K-way tournament merge of all runs into one sorted list.
heapMerge :: [[Int]] -> [Int]
heapMerge runs = case seedHeap runs 0 of
  (heap, tails) -> drainHeap heap tails []

solve :: String -> [[Int]] -> [Int]
solve variant gen
  | variant == "two-way" = mergeTree gen
  | variant == "heap-merge" = heapMerge gen
  | otherwise = error ("lsm-sorted-run-merge: unknown variant: " ++ variant)

otherVariant :: String -> String
otherVariant variant
  | variant == "two-way" = "heap-merge"
  | otherwise = "two-way"

-- | Sortedness invariant over the merged output.
isSorted :: [Int] -> Bool
isSorted [] = True
isSorted [_] = True
isSorted (x : y : rest) = x <= y && isSorted (y : rest)

kernel :: Int -> Int -> String -> Int -> Int
kernel runs keysPerRun variant seed
  | runs < 1 = error "lsm-sorted-run-merge: runs must be >= 1"
  | keysPerRun < 1 = error "lsm-sorted-run-merge: keys_per_run must be >= 1"
  | variant /= "two-way" && variant /= "heap-merge" =
      error ("lsm-sorted-run-merge: unknown variant: " ++ variant)
  | otherwise =
      let gen = genRuns seed runs keysPerRun
          first = solve variant gen
          second = solve (otherVariant variant) gen
          total = runs * keysPerRun
      in if first /= second
        then error "lsm-sorted-run-merge: two-way/heap-merge merge disagreement"
        else if not (isSorted first)
          then error "lsm-sorted-run-merge: merged run not sorted"
          else if length first /= total
            then error "lsm-sorted-run-merge: merged run lost keys"
            else fromIntegral (maskResult (mix (foldl' mix 0 first) total))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> readInt v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = getParam params "runs" 24 4
      k = getParam params "keys_per_run" 4000 200
      variant = case lookup "variant" (pExtra params) of
        Just v -> v
        Nothing -> "two-way"
      !_ = (n, k, variant)
  pure (\seed -> pure $! kernel n k variant seed)

main :: IO ()
main = runBenchmark "lsm-sorted-run-merge" prepare
