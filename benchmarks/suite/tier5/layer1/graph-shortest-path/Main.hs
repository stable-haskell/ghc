{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 7: graph-shortest-path (Layer 1).
-- Deterministic sparse directed weighted graphs with non-negative
-- weights over a persistent functional adjacency map. Dijkstra over a
-- 'Data.Set' binary heap and total Bellman-Ford relaxation solve the
-- same single-source problem selected by --variant ("dijkstra" or
-- "bellman-ford"); every iteration computes both orders and requires
-- exact agreement, so both variants share one deterministic checksum
-- in the style of alex-happy-parsec-frontends.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import qualified Data.IntMap.Strict as IM
import qualified Data.Set as Set
import Data.Word (Word64)
import Tier5Util (readInt)

-- | Edge list: (source, target, non-negative weight).
type Edge = (Int, Int, Int)

-- | Adjacency: persistent functional map from node to out-edges.
type Adj = IM.IntMap [(Int, Int)]

-- | Deterministic connected graph: a Hamiltonian chain guarantees
-- reachability, plus seeded pseudo-random jump edges.
genEdges :: Int -> Int -> Int -> [Edge]
genEdges n perNode seed = chain ++ jumps
  where
    chain = [(u, u + 1, 1 + ((seed + u) `mod` 50)) | u <- [0 .. n - 2]]
    jumps =
      [ (u, v, w)
      | u <- [0 .. n - 1]
      , j <- [0 .. perNode - 1]
      , let h = (seed * 2654435761 + u * 40503 + j * 65599) `mod` 1000003
      , let v = h `mod` n
      , let w = 1 + ((h `div` n) `mod` 100)
      , v /= u
      ]

buildAdj :: [Edge] -> Adj
buildAdj edges = go edges IM.empty
  where
    go [] adj = adj
    go ((u, v, w) : rest) adj = go rest (IM.insertWith (++) u [(v, w)] adj)

-- | Dijkstra over a 'Set' heap of (distance, node) pairs. Stale heap
-- entries are skipped against the settled distance map.
dijkstra :: Adj -> Int -> IM.IntMap Int
dijkstra adj src = go (Set.singleton (0, src)) (IM.singleton src 0)
  where
    go :: Set.Set (Int, Int) -> IM.IntMap Int -> IM.IntMap Int
    go pq dist = case Set.minView pq of
      Nothing -> dist
      Just ((d, u), pq1) ->
        case IM.lookup u dist of
          Just du | d > du -> go pq1 dist
          _ -> case IM.lookup u adj of
            Nothing -> go pq1 dist
            Just outs ->
              let (pq2, dist2) = relaxAll outs d pq1 dist
              in go pq2 dist2
    relaxAll :: [(Int, Int)] -> Int -> Set.Set (Int, Int) -> IM.IntMap Int -> (Set.Set (Int, Int), IM.IntMap Int)
    relaxAll [] _ pq dist = (pq, dist)
    relaxAll ((v, w) : rest) d pq dist =
      let nd = d + w
      in case IM.lookup v dist of
        Just old | old <= nd -> relaxAll rest d pq dist
        _ -> relaxAll rest d (Set.insert (nd, v) pq) (IM.insert v nd dist)

-- | Total Bellman-Ford: exactly (n - 1) full relaxation sweeps over
-- the edge list. Weights are non-negative, so no negative-cycle pass
-- is needed; the sweep count alone fixes the result.
bellmanFord :: Int -> [Edge] -> Int -> IM.IntMap Int
bellmanFord n edges src = iterateRelax (n - 1) initD
  where
    inf :: Int
    inf = maxBound `div` 2
    initD = IM.fromList [(i, if i == src then 0 else inf) | i <- [0 .. n - 1]]
    iterateRelax 0 d = d
    iterateRelax k d = iterateRelax (k - 1) (relaxOnce d)
    relaxOnce d = goEdges edges d
    goEdges [] d = d
    goEdges ((u, v, w) : rest) d =
      case (IM.lookup u d, IM.lookup v d) of
        (Just du, Just dv) | du /= inf && du + w < dv -> goEdges rest (IM.insert v (du + w) d)
        _ -> goEdges rest d

solve :: String -> Int -> [Edge] -> Adj -> Int -> IM.IntMap Int
solve variant n edges adj src
  | variant == "dijkstra" = dijkstra adj src
  | variant == "bellman-ford" = bellmanFord n edges src
  | otherwise = error ("graph-shortest-path: unknown variant: " ++ variant)

otherVariant :: String -> String
otherVariant variant
  | variant == "dijkstra" = "bellman-ford"
  | otherwise = "dijkstra"

digestDists :: IM.IntMap Int -> Word64
digestDists dists = go (IM.toAscList dists) 0
  where
    go [] acc = acc
    go ((k, d) : rest) acc = go rest (mix (mix acc k) d)

negWeight :: Edge -> Bool
negWeight (_, _, w) = w < 0

kernel :: Int -> Int -> String -> Int -> Int
kernel n perNode variant seed
  | n < 2 = error "graph-shortest-path: nodes must be >= 2"
  | perNode < 1 = error "graph-shortest-path: edges_per_node must be >= 1"
  | variant /= "dijkstra" && variant /= "bellman-ford" =
      error ("graph-shortest-path: unknown variant: " ++ variant)
  | otherwise =
      let edges = genEdges n perNode seed
          adj = buildAdj edges
          src = seed `mod` n
          first = solve variant n edges adj src
          second = solve (otherVariant variant) n edges adj src
      in if any negWeight edges
        then error "graph-shortest-path: negative weight in corpus"
        else if first /= second
          then error "graph-shortest-path: dijkstra/bellman-ford distance disagreement"
          else if IM.size first /= n
            then error "graph-shortest-path: unreachable nodes in connected corpus"
            else case IM.lookup src first of
              Just 0 -> fromIntegral (maskResult (mix (digestDists first) (length edges)))
              _ -> error "graph-shortest-path: source distance invariant violated"

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> readInt v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = getParam params "nodes" 3000 120
      perNode = getParam params "edges_per_node" 4 3
      variant = case lookup "variant" (pExtra params) of
        Just v -> v
        Nothing -> "dijkstra"
      !_ = (n, perNode, variant)
  pure (\seed -> pure $! kernel n perNode variant seed)

main :: IO ()
main = runBenchmark "graph-shortest-path" prepare
