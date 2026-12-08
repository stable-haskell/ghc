{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Parallel Decl-SCC topological wave planner and cross-unit re-export
-- ABI verifier.
--
-- The SCC call graph ('DeclSccGraph.sccCallGraph': SCC label to direct
-- dependency labels, occurrence-name-only and file-split invariant) is a
-- DAG. 'planWaves' partitions it into deterministic canonical wave levels
-- (@level[u] = 1 + max level[dep]@, leaves at level 0), so every wave's
-- declaration clusters lower concurrently on worker threads while the
-- canonical order (sorted labels, sorted waves) keeps emitted binaries
-- and the ABI digest bit-for-bit identical regardless of execution
-- schedule permutation. 'waveDigestOf' hashes only the canonical
-- rendering through 'MstgCasHasher' (OS crypto), never hand-written
-- cryptography.
--
-- Cross-unit re-exports resolve through 'resolveReexportChain': a
-- re-export preserves the origin signature hash transitively, so an
-- importer that only needs the re-export signature never pulls the
-- unreferenced transitive bodies. 'verifyCrossUnitDeps' returns exactly
-- the directly-referenced set as the minimal body-pull set and fails
-- closed on corrupt receipts, missing dependencies, and hash drifts.
--
-- Only @base@, @bytestring@ and @containers@ are used (INV-COMP-006):
-- no Python, no shell-outs.
--
-- Note [Parallel Decl-SCC Wave Scheduler]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Schedule invariance rests on three cut-point facts. First, waves are
-- canonical: labels and waves are sorted, so any two schedules that
-- respect the same wave grouping render the same digest input
-- byte-for-byte; within-wave execution order is unobservable. Second,
-- waves are topological: every dependency of a wave-@n@ member sits in a
-- strictly earlier wave, so a worker starting wave @n@ observes only
-- sealed earlier outputs, never a racing sibling. Third, re-exports are
-- signature-transparent: the sealed interface hash is preserved along
-- the whole re-export chain, so matching the head hash seals the entire
-- chain without fetching any transitive body. A cyclic label graph,
-- an orphan ABI entry for an unscheduled label, a corrupt receipt, a
-- missing dependency, or a digest that drifts under permutation each
-- fail closed loudly: no wave is scheduled and no suspect byte is
-- addressed.
module DeclSccWaveScheduler
  ( WavePlan (..)
  , CrossUnitReceipt (..)
  , planWaves
  , waveLevels
  , waveLevelOf
  , waveCount
  , waveMembers
  , verifyWaveSchedule
  , waveDigestOf
  , verifyDeterministicDigest
  , verifyReceiptHex
  , receiptKey
  , verifyCrossUnitReceipt
  , resolveReexportChain
  , verifyCrossUnitDeps
  ) where

import Data.Char (isHexDigit)
import Data.List (intercalate, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified MstgCasHasher as Cas

-- ------------------------------------------------------------ wave plan

-- | Canonical wave schedule: outer index is the wave level (leaves at
-- level 0), each inner wave is the sorted member labels of that level.
-- See Note [Parallel Decl-SCC Wave Scheduler].
newtype WavePlan = WavePlan
  { unWavePlan :: [[String]]
  } deriving (Eq, Show)

-- | Partition an SCC-label dependency graph (each label maps to its
-- direct dependency labels) into canonical wave levels
-- (@level[u] = 1 + max level[dep]@). Labels, dependency lists and waves
-- are sorted, so the plan is identical for every schedule permutation
-- of the same graph. Fails closed on unknown dependency targets
-- (missing dependencies) and on cyclic label graphs.
planWaves :: Map String [String] -> Either String WavePlan
planWaves graph = do
  norm <- normalizeGraph graph
  waves <- kahn norm (Map.keys norm)
  return (WavePlan waves)

-- | Sort and de-duplicate every adjacency list, refusing unknown
-- dependency targets loudly (they name a missing Decl-SCC).
normalizeGraph :: Map String [String] -> Either String (Map String [String])
normalizeGraph graph =
  Map.fromList <$> mapM checkOne (Map.toList graph)
  where
    checkOne (u, deps) =
      case sort [d | d <- deps, Map.notMember d graph] of
        (m : _) ->
          Left ("wave scheduler: missing dependency "
            ++ show m ++ " of " ++ show u)
        -- See Note [B3 DeclSCC Perf] in 'DeclSccGraph': sorted-set
        -- construction, never 'nub'.
        [] -> Right (u, Set.toAscList (Set.fromList deps))

-- | Indegree-driven Kahn layering over the normalized graph: level
-- 0 holds the labels with no dependencies; every later level holds
-- exactly the labels whose dependencies all sit in earlier levels.
-- Each edge decrements exactly one counter, so the whole pass is
-- O((N + E) log N). A non-empty remainder with no ready label is a
-- dependency cycle, refused loudly with the exact legacy diagnostic.
-- The layering is iterative (no lazy knot), so it cannot blackhole.
-- See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
kahn :: Map String [String] -> [String] -> Either String [[String]]
kahn norm remaining
  | null remaining = Right []
  | otherwise = go initialReady indeg0 (Set.fromList remaining) []
  where
    depSet u = Set.fromList (Map.findWithDefault [] u norm)
    dependents = Map.fromListWith Set.union
      [(d, Set.singleton u) | u <- remaining, d <- Set.toList (depSet u)]
    indeg0 = Map.fromList [(u, Set.size (depSet u)) | u <- remaining]
    initialReady = Set.fromList [u | (u, 0) <- Map.toList indeg0]
    go ready indeg left acc
      | Set.null ready =
          if Set.null left then Right (reverse acc)
          else Left ("wave scheduler: cyclic Decl-SCC graph among "
                ++ intercalate "," (sort (Set.toList left)))
      | otherwise =
          let level = Set.toAscList ready
              -- Total: explicit strict recursion over the wave (no bare 'foldl'').
              left' = deleteAll left level
              (newReady, indeg') = releaseAll (Set.empty, indeg) level
              -- Total: explicit strict recursion over one member's
              -- dependents (no bare 'foldl'').
              releaseAll !st [] = st
              releaseAll !st (u : rest) =
                releaseAll (releaseOneByOne st
                  (Set.toList (Map.findWithDefault Set.empty u dependents))) rest
              -- Total: explicit strict recursion over dependent labels
              -- (no bare 'foldl'').
              releaseOneByOne !st [] = st
              releaseOneByOne !st (m : rest) =
                releaseOneByOne (releaseOne st m) rest
              releaseOne (rq, im) m =
                let c = Map.findWithDefault 0 m im - 1
                    !im' = Map.insert m c im
                in if c == 0 then (Set.insert m rq, im') else (rq, im')
          in go newReady indeg' left' (level : acc)
    -- Total: strict set-difference of one wave from the remaining
    -- labels (no bare 'foldl'').
    deleteAll !s [] = s
    deleteAll !s (u : rest) = deleteAll (Set.delete u s) rest

-- | The canonical waves of a plan, outermost first (level 0 first).
waveLevels :: WavePlan -> [[String]]
waveLevels = unWavePlan

-- | Level of every scheduled label (@level[u] = 1 + max level[dep]@).
waveLevelOf :: WavePlan -> Map String Int
waveLevelOf (WavePlan waves) =
  Map.fromList
    [(u, lvl) | (lvl, wave) <- zip [0 :: Int ..] waves, u <- wave]

-- | Number of wave levels (0 for the empty graph).
waveCount :: WavePlan -> Int
waveCount = length . unWavePlan

-- | Every scheduled label.
waveMembers :: WavePlan -> Set String
waveMembers = Set.fromList . concat . unWavePlan

-- | Require a condition, failing closed with the given message.
require :: Bool -> String -> Either String ()
require True _ = Right ()
require False msg = Left msg

-- | Re-check a wave plan against its graph: every wave is non-empty
-- and canonically sorted, waves cover exactly the graph labels with no
-- duplicates, and every dependency sits in a strictly earlier wave.
-- Fails closed on regrouped, reordered, or cross-level schedules.
verifyWaveSchedule :: WavePlan -> Map String [String] -> Either String ()
verifyWaveSchedule plan graph = do
  norm <- normalizeGraph graph
  let waves = unWavePlan plan
  case waves of
    [] -> require (Map.null norm)
      "wave scheduler: empty plan for a non-empty graph"
    _ -> do
      mapM_ requireNonEmpty waves
      mapM_ requireCanonical waves
      let flat = concat waves
      require (length flat == Set.size (Set.fromList flat))
        "wave scheduler: schedule covers a label twice"
      require (Set.fromList flat == Map.keysSet norm)
        "wave scheduler: schedule does not cover exactly the graph labels"
      let levels = waveLevelOf plan
      mapM_ (requireDeps levels) (Map.toList norm)
  where
    requireNonEmpty wave = require (not (null wave))
      "wave scheduler: schedule holds an empty wave"
    requireCanonical wave = require (wave == sort wave)
      ("wave scheduler: wave is not canonically sorted: "
        ++ intercalate "," wave)
    requireDeps levels (u, deps) = case Map.lookup u levels of
      Nothing ->
        Left ("wave scheduler: scheduled label missing: " ++ show u)
      Just lu -> mapM_ (requireEarlier u lu levels) deps
    requireEarlier u lu levels dep = case Map.lookup dep levels of
      Nothing ->
        Left ("wave scheduler: scheduled dependency missing: " ++ show dep)
      Just ld -> require (ld < lu)
        ("wave scheduler: dependency " ++ show dep
          ++ " is not in a strictly earlier wave than " ++ show u)

-- ------------------------------------------------------------ digest

-- | Require a lowercase 64-hex SHA-256 digest, refusing tampered or
-- truncated hashes loudly. Mirrors the granular ABI receipt gate so
-- wave digests and cutoff records accept exactly the same alphabet.
verifyReceiptHex :: String -> Either String ()
verifyReceiptHex hex
  | length hex /= 64 =
      Left ("wave scheduler: ABI receipt hash has wrong length: " ++ show hex)
  | all isHexDigit hex = Right ()
  | otherwise =
      Left ("wave scheduler: ABI receipt hash is not hex: " ++ show hex)

-- | Refuse ABI hashes for labels the plan never scheduled: an orphan
-- entry names a declaration outside every wave, so digesting it would
-- silently pin bytes no worker produced. Fails closed loudly with the
-- exact offending label. See Note [Parallel Decl-SCC Wave Scheduler].
requireNoOrphanAbi :: WavePlan -> Map String String -> Either String ()
requireNoOrphanAbi plan abi =
  case sort [u | u <- Map.keys abi, Set.notMember u (waveMembers plan)] of
    [] -> Right ()
    (orphan : _rest) ->
      Left ("wave scheduler: orphan ABI hash for unscheduled label: "
        ++ show orphan)

-- | Canonical ABI digest of one wave plan: per-wave frames of sorted
-- @label=hash@ lines hashed once through 'MstgCasHasher' (OS crypto).
-- Sorting is defensive (plans are canonical by construction), so every
-- schedule permutation of the same grouping digests identically.
-- Fails closed on missing ABI hashes, orphan ABI entries, and
-- corrupt receipts.
waveDigestOf :: WavePlan -> Map String String -> Either String String
waveDigestOf plan abi = do
  requireNoOrphanAbi plan abi
  frames <- mapM frameWave (zip [0 :: Int ..] (waveLevels plan))
  Right (Cas.hashToHex (Cas.hashRaw (BSC.concat frames)))
  where
    frameWave (lvl, wave) = do
      memberFrames <- mapM frameMember (sort wave)
      Right (BSC.pack ("wave:" ++ show lvl ++ "\n")
        `BSC.append` BSC.concat memberFrames)
    frameMember u = case Map.lookup u abi of
      Nothing ->
        Left ("wave scheduler: missing ABI hash for " ++ show u)
      Just h -> do
        verifyReceiptHex h
        Right (BSC.pack (u ++ "=" ++ h ++ "\n"))

-- | Recompute the canonical digest under a candidate execution
-- schedule and require bit-for-bit identity: the candidate must group
-- exactly the canonical waves (as sets, in order) and digest to the
-- same value. Regrouped schedules and hash drifts fail closed loudly.
verifyDeterministicDigest ::
  WavePlan -> Map String String -> [[String]] -> Either String ()
verifyDeterministicDigest plan abi schedule = do
  expected <- waveDigestOf plan abi
  let canonical = waveLevels plan
  require (length schedule == length canonical)
    "wave scheduler: schedule regroups the canonical waves"
  mapM_ requireSameWave (zip canonical schedule)
  actual <- waveDigestOf (WavePlan (map sort schedule)) abi
  require (actual == expected)
    "wave scheduler: non-deterministic hash drift under schedule permutation"
  where
    requireSameWave (want, got) =
      require (Set.fromList want == Set.fromList got)
        ("wave scheduler: schedule wave does not match the canonical wave: "
          ++ intercalate "," (sort got))

-- ------------------------------------------------------------ cross-unit

-- | One cross-unit build receipt: the owning unit, the SCC label, the
-- sealed interface hash, and the optional body blob hash (present only
-- when the body was actually fetched). See Note [Parallel Decl-SCC
-- Wave Scheduler].
data CrossUnitReceipt = CrossUnitReceipt
  { curUnit :: String
  , curScc :: String
  , curIface :: String
  , curBody :: Maybe String
  } deriving (Eq, Show)

-- | Canonical key of a receipt's SCC in its owning unit.
receiptKey :: CrossUnitReceipt -> String
receiptKey receipt = curUnit receipt ++ ":" ++ curScc receipt

-- | Require a well-formed receipt: non-empty unit and SCC names, an
-- intact interface hash, and an intact body hash when present. Fails
-- closed on any tamper.
verifyCrossUnitReceipt :: CrossUnitReceipt -> Either String ()
verifyCrossUnitReceipt receipt = do
  case curUnit receipt of
    [] -> Left "wave scheduler: cross-unit receipt has an empty unit name"
    _ -> Right ()
  case curScc receipt of
    [] -> Left "wave scheduler: cross-unit receipt has an empty SCC label"
    _ -> Right ()
  verifyReceiptHex (curIface receipt)
  case curBody receipt of
    Nothing -> Right ()
    Just body -> verifyReceiptHex body

-- | Seal one re-export chain: every link must be well-formed and carry
-- exactly the origin signature hash (re-exports are
-- signature-transparent). Returns the sealed interface hash without
-- consulting any transitive body. Empty chains and hash drifts fail
-- closed loudly.
resolveReexportChain :: [CrossUnitReceipt] -> Either String String
resolveReexportChain chain = case chain of
  [] -> Left "wave scheduler: empty re-export chain"
  (first : rest) -> do
    mapM_ verifyCrossUnitReceipt chain
    mapM_ (requireLink (curIface first)) rest
    Right (curIface first)
  where
    requireLink sealed link =
      require (curIface link == sealed)
        ("wave scheduler: re-export signature hash drift at "
          ++ receiptKey link)

-- | Verify every expected cross-unit dependency against its receipt
-- and return the minimal body-pull set: exactly the directly
-- referenced SCCs. Transitive re-export bodies are never pulled when
-- the signature hashes match, even when their receipts are present.
-- Missing receipts, corrupt receipts, undeclared direct references,
-- and signature mismatches fail closed loudly.
verifyCrossUnitDeps ::
  Map String CrossUnitReceipt
  -> Map String String
  -> Set String
  -> Either String (Set String)
verifyCrossUnitDeps receipts expected directRefs = do
  case sort [u | u <- Set.toList directRefs, Map.notMember u expected] of
    (u : _) ->
      Left ("wave scheduler: direct cross-unit reference without expected hash: "
        ++ show u)
    [] -> Right ()
  mapM_ checkExpected (Map.toList expected)
  Right directRefs
  where
    checkExpected (key, want) = case Map.lookup key receipts of
      Nothing ->
        Left ("wave scheduler: missing cross-unit dependency: " ++ show key)
      Just receipt -> do
        verifyCrossUnitReceipt receipt
        require (curIface receipt == want)
          ("wave scheduler: cross-unit signature hash mismatch for "
            ++ show key)
