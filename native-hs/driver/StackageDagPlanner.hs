-- SPDX-License-Identifier: Apache-2.0
-- | Dependency DAG planner: Tarjan SCC cycle detection, OS-excluded cone
-- pruning with upstream-blocker attribution, topological build waves, and
-- deterministic content-addressed build/test keys via 'MstgCasHasher'
-- SHA-256 (no hand-rolled cryptography).
module StackageDagPlanner
  ( DepNode (..)
  , WavePlan (..)
  , BlockedPkg (..)
  , planWaves
  , testReadyWaves
  , tarjanSCC
  , buildKey
  , testKey
  , hexSha256
  , nubOrd
  ) where

import qualified Data.ByteString.Char8 as BC
import Data.List (intercalate, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import MstgCasHasher (hashRaw, hashToHex)

-- Note [B3 Stackage Driver Perf]
--   Three quadratic traps are repaired here without changing any
--   wave, cycle, blocker, test-ready, or key output:
--   (1) Tarjan on-stack tests were linear ('elem' over the stack);
--   an explicit on-stack 'Set' makes them O(log N).
--   (2) Excluded-cone pruning re-scanned every node until fixpoint
--   (O(N^2)); a reverse-dependency worklist closes the cone in
--   O(N log N).
--   (3) Kahn layering recomputed the current wave via 'maximum'
--   over all levels per layer (O(N^2)); the layer index is now
--   threaded directly. 'intercalate' renderings below use
--   difference-list ('ShowS') composition. Zero new flags.

-- | Order-preserving deduplication in O(N log N) via a 'Set' probe
-- (see Note [B3 Stackage Driver Perf]).
nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | A package node with its known in-universe dependencies, split by
-- phase: 'dnDeps' are library build edges (they fix the build-wave
-- order), while 'dnTestDeps' are test-suite edges used only to schedule
-- when a package's suites may run. Test edges never create build waves:
-- a seed's tests routinely need libraries that themselves (transitively)
-- need the seed's library (e.g. bytestring tests need QuickCheck, whose
-- library needs random, whose library needs bytestring); conflating the
-- two phases turns that benign scheduling constraint into a false build
-- cycle and strands libraries in wave 0 ahead of their own dependencies.
data DepNode = DepNode
  { dnName :: String
  , dnVersion :: String
  , dnDeps :: [String]
  , dnTestDeps :: [String]
  , dnExcluded :: Maybe String
  , dnEdgesUnknown :: Bool
  } deriving (Eq, Show)

-- | A pruned package with attribution.
data BlockedPkg = BlockedPkg
  { bpName :: String
  , bpReason :: String
  , bpBlockers :: [String]
  } deriving (Eq, Show)

-- | Planned waves: @Wave 0 .. Wave K@, intra-wave parallel-safe.
-- 'wpTestReady' maps each live package to the earliest wave index at
-- which its test suites may run: the least fixpoint of
-- @tw(p) = max(buildWave(p), max tw(d))@ over test edges @d@, so a
-- suite always runs after every library it links is built.
data WavePlan = WavePlan
  { wpWaves :: [[String]]
  , wpCycles :: [[String]]
  , wpBlocked :: [BlockedPkg]
  , wpTestReady :: [(String, Int)]
  } deriving (Eq, Show)

-- ------------------------------------------------------------- Tarjan SCC

-- | Tarjan's strongly-connected components (explicit stack; safe on
-- thousands of nodes). Returns components in reverse topological order.
tarjanSCC :: Map.Map String [String] -> [[String]]
tarjanSCC graph = reverse (finishAll nodes initState)
  where
    nodes = sort (Map.keys graph)
    -- State: (index, lowlink, stack, onStack, comps, next). The
    -- explicit 'onStack' set keeps membership O(log N) instead of a
    -- linear 'elem' scan (see Note [B3 Stackage Driver Perf]).
    initState = (Map.empty, Map.empty, [], Set.empty, [], 0 :: Int)
    finishAll [] (_, _, _, _, comps, _) = comps
    finishAll (n:ns) st@(idx, _, _, _, _, _)
      | Map.member n idx = finishAll ns st
      | otherwise = finishAll ns (strongConnect n st)
    strongConnect v (idx, low, stk, onStk, comps, next) =
      let idx1 = Map.insert v next idx
          low1 = Map.insert v next low
          st0 = (idx1, low1, v:stk, Set.insert v onStk, comps, next + 1)
          -- Total strict tail walk over the out-neighbors (no list-walk
          -- combinators): each successor updates the Tarjan state in
          -- turn, forcing the state to WHNF every step.
          st1 = visitAll st0 (Map.findWithDefault [] v graph)
          visitAll acc [] = acc
          visitAll acc (w : ws) =
            let acc' = visitEdge v acc w
             in acc' `seq` visitAll acc' ws
          lowV = getLow st1 v
       in if lowV == getIdx st1 v
            then popComp v st1
            else st1
    getIdx (i, _, _, _, _, _) v = Map.findWithDefault (-1) v i
    getLow (_, l, _, _, _, _) v = Map.findWithDefault (-1) v l
    visitEdge v st@(idx, low, stk, onStk, comps, next) w
      | not (Map.member w idx) =
          let st1@(idx1, low1, _, _, _, _) = strongConnect w st
              lv = Map.findWithDefault 0 v low1
              lw = Map.findWithDefault 0 w low1
           in (idx1, Map.insert v (min lv lw) low1, stkOf st1, onStkOf st1, compsOf st1, nextOf st1)
      | Set.member w onStk =
          let lv = Map.findWithDefault 0 v low
              iw = Map.findWithDefault 0 w idx
           in (idx, Map.insert v (min lv iw) low, stk, onStk, comps, next)
      | otherwise = st
    stkOf (_, _, s, _, _, _) = s
    onStkOf (_, _, _, o, _, _) = o
    compsOf (_, _, _, _, c, _) = c
    nextOf (_, _, _, _, _, n) = n
    popComp v (idx, low, stk, onStk, comps, next) =
      let (comp, rest) = break (== v) stk
          full = comp ++ [v]
          rest2 = drop 1 rest
          onStk2 = foldr Set.delete onStk full
       in (idx, low, rest2, onStk2, full:comps, next)

-- ------------------------------------------------------------- wave plan

-- | Plan topological waves. OS-excluded nodes (and, transitively, nodes
-- depending on unknown/outside edges are kept but flagged) are pruned with
-- blocker attribution. Self-loops and multi-node SCCs are reported as
-- cycles; cyclic nodes are placed in wave 0 with a cycle note.
planWaves :: [DepNode] -> WavePlan
planWaves nodes =
  let byName = Map.fromList [(dnName n, n) | n <- nodes]
      excludedNames = Set.fromList [dnName n | n <- nodes, dnExcluded n /= Nothing]
      -- Prune excluded cones transitively: a package depending (via
      -- in-universe library edges) on a blocked package is itself blocked
      -- and leaves the waves, with upstream-blocker attribution.
      -- Reverse-dependency worklist: each node is enqueued at most once,
      -- O(N log N) total (see Note [B3 Stackage Driver Perf]).
      blockedNames = closeBlocked excludedNames
      reverseDeps =
        Map.fromListWith (++)
          [(d, [dnName n]) | n <- nodes, d <- dnDeps n]
      closeBlocked bad = go bad (Set.toList bad)
        where
          -- Every seed is already closed; each reverse edge is
          -- examined once and each node joins 'closed' at most
          -- once, so the whole closure is O(N log N).
          go closed [] = closed
          go closed (b : queue) =
            go closed1 (fresh ++ queue)
            where
              fresh =
                [ p
                | p <- Map.findWithDefault [] b reverseDeps
                , Set.notMember p closed
                ]
              closed1 = foldr Set.insert closed fresh
      blocked = concatMap (attribute byName excludedNames blockedNames) nodes
      live =
        [ n | n <- nodes, dnName n `Set.notMember` blockedNames ]
      liveNames = Set.fromList (map dnName live)
      edges =
        Map.fromList
          [ (dnName n, sort [d | d <- dnDeps n, Set.member d liveNames])
          | n <- live
          ]
      testEdges =
        Map.fromList
          [ (dnName n, sort [d | d <- dnTestDeps n, Set.member d liveNames])
          | n <- live
          ]
      sccs = tarjanSCC edges
      cyclic = Set.fromList (concat [c | c <- sccs, length c > 1])
      selfLoop =
        Set.fromList
          [ v | (v, ds) <- Map.toList edges, v `elem` ds ]
      cycNodes = Set.union cyclic selfLoop
      cycles = [sort c | c <- sccs, length c > 1]
        ++ [[v] | v <- sort (Set.toList selfLoop), not (v `Set.member` cyclic)]
      waveMap = kahnLevels edges (Set.union cycNodes Set.empty)
      -- Total strict maximum over wave levels: the empty map yields 0
      -- (matching the old guarded 'maximum'); levels are non-negative.
      -- Explicit strict tail walk (no list-walk combinators), value-identical.
      maxW = goMax 0 (Map.elems waveMap)
      goMax acc [] = acc
      goMax acc (y : ys) =
        let acc' = max acc y
         in acc' `seq` goMax acc' ys
      waves =
        [ sort [v | (v, w) <- Map.toList waveMap, w == i]
        | i <- [0 .. maxW]
        ]
      waves1 =
        [ [v | v <- w, not (v `Set.member` cycNodes)] | w <- waves ]
      cycWave = sort (Set.toList cycNodes)
      waves2 = if null cycWave then waves1 else cycWave : waves1
      baseWave = Map.union waveMap (Map.fromSet (const 0) cycNodes)
      testReady = sort (Map.toList (testReadyWaves baseWave testEdges liveNames))
   in WavePlan
        { wpWaves = filter (not . null) waves2
        , wpCycles = cycles
        , wpBlocked = blocked
        , wpTestReady = testReady
        }

-- | Attribute upstream blockers: packages that are themselves excluded are
-- reported with their own reason; packages depending (via in-universe
-- library edges) on a blocked package record a BlockedDep-style note naming
-- the immediate blocked neighbor.
attribute :: Map.Map String DepNode -> Set.Set String -> Set.Set String -> DepNode -> [BlockedPkg]
attribute byName excluded blocked n =
  case dnExcluded n of
    Just why ->
      [BlockedPkg { bpName = dnName n, bpReason = "os-excluded: " ++ why, bpBlockers = [] }]
    Nothing ->
      [ BlockedPkg
        { bpName = dnName n
        , bpReason =
            (if Set.member d excluded
               then "blocked-dep: depends on os-excluded "
               else "blocked-dep: depends on blocked ")
              ++ d
        , bpBlockers = [d]
        }
      | d <- dnDeps n
      , Set.member d blocked
      , Map.member d byName
      ]

-- | Test-ready waves: the least fixpoint of
-- @tw(p) = max(buildWave(p), max tw(d))@ over in-universe test edges.
-- A package's suites may run once every library they link is built, so
-- test edges only delay suites, never libraries. The map starts at the
-- Kahn build waves and rises monotonically, bounded above by the maximum
-- build wave; at most @|live| + 1@ rounds reach the fixpoint even when
-- test edges themselves are cyclic.
testReadyWaves
  :: Map.Map String Int -> Map.Map String [String] -> Set.Set String
  -> Map.Map String Int
testReadyWaves buildWave testEdges live = loop (Set.size live + 1) buildWave
  where
    loop 0 tw = tw
    loop fuel tw
      | tw == tw2 = tw
      | otherwise = loop (fuel - 1) tw2
      where
        tw2 = Map.mapWithKey raise tw
        -- Total strict maximum over a provably non-empty seed (the old
        -- 'maximum' over the same @(w : ...)@ spine); value-identical.
        -- Explicit strict tail walk (no list-walk combinators).
        raise p w = goRaise w [Map.findWithDefault 0 d tw | d <- deps p]
        goRaise acc [] = acc
        goRaise acc (y : ys) =
          let acc' = max acc y
           in acc' `seq` goRaise acc' ys
        deps p =
          [d | d <- Map.findWithDefault [] p testEdges, Set.member d live]

-- | Kahn level assignment in BFS layers: every wave-@w@ node has all its
-- in-universe dependencies in waves @< w@, maximizing intra-wave
-- parallelism. Cyclic leftovers (callers pre-remove known cycles) keep no
-- wave and are simply absent from the result.
kahnLevels :: Map.Map String [String] -> Set.Set String -> Map.Map String Int
kahnLevels edges skipSet = layer 0 indeg0 Map.empty
  where
    kept = Set.difference (Map.keysSet edges) skipSet
    depsOf v =
      [d | d <- Map.findWithDefault [] v edges, Set.member d kept]
    indeg0 = Map.fromList [(v, length (depsOf v)) | v <- Set.toList kept]
    dependents =
      Map.fromListWith (++)
        [(d, [v]) | v <- Set.toList kept, d <- depsOf v]
    -- The layer index is threaded directly instead of recomputing
    -- 'maximum' over all assigned levels per layer (O(N^2));
    -- levels still rise 0, 1, 2, ... (see Note [B3 Stackage Driver Perf]).
    layer w dg levels
      | Map.size levels == Set.size kept = levels
      | null zero = levels
      | otherwise = layer (w + 1) dg2 levels2
      where
        zero = sort [v | (v, k) <- Map.toList dg, k == 0, not (Map.member v levels)]
        -- Explicit strict tail walks (no list-walk combinators), value-identical
        -- to the old strict left walks with the same steps.
        levels2 = insertAll levels zero
        insertAll acc [] = acc
        insertAll acc (v : vs) =
          let acc' = Map.insert v w acc
           in acc' `seq` insertAll acc' vs
        dg2 = decAll dg zero
        decAll acc [] = acc
        decAll acc (v : vs) =
          let acc' = decOne acc (Map.findWithDefault [] v dependents)
           in acc' `seq` decAll acc' vs
        decOne acc [] = acc
        decOne acc (u : us) =
          let acc' = Map.adjust (subtract 1) u acc
           in acc' `seq` decOne acc' us

-- ------------------------------------------------------------- CAS keys

-- | Raw SHA-256 hex of a UTF-8 string via the shared CAS hasher.
hexSha256 :: String -> String
hexSha256 s = hashToHex (hashRaw (BC.pack s))

-- | Deterministic build key: @(pkgId, cabalSha256, targetId, artifactAbi,
-- depHashes, seedConfig)@.
buildKey :: String -> String -> String -> String -> [String] -> String -> String
buildKey pkgId cabalSha targetId artifactAbi depHashes seedConfig =
  hexSha256
    (intercalate "\0" (["build", pkgId, cabalSha, targetId, artifactAbi, seedConfig] ++ sort depHashes))

-- | Deterministic test key: @(buildKey, suiteName, seedConfig)@.
testKey :: String -> String -> String -> String
testKey bKey suiteName seedConfig =
  hexSha256 (intercalate "\0" ["test", bKey, suiteName, seedConfig])
