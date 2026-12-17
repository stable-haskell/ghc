-- SPDX-License-Identifier: Apache-2.0
-- | Declaration-SCC partitioning over the unit surface for @cas-ghc-lib@.
--
-- This module is the upstreamable driver entry point: module graphs are
-- built from parsed 'CorpusModule' units (see
-- "GHC.Core.Cas.SemHash"), partitioned with Tarjan SCCs, layered with
-- Kahn's algorithm, and audited for zero missed @.hs-boot@ cycles.
-- Unknown imports stay external and duplicated module names stay
-- ambiguous -- no edge is ever fabricated.
--
-- The Note titled DeclScc Partitioning below records the layering rule.
-- The Note titled B3 DeclScc Perf below records the single-pass rule.
--
-- Note [DeclScc Partitioning]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~
--  The intra-slice graph maps each file to its resolved intra-slice
--  dependencies; resolution is total and conservative. 'moduleSccs'
--  returns members sorted with SCCs ordered by least member, so the
--  partition is deterministic across runs. 'sccLayers' returns Kahn
--  layers with layer @0@ holding SCCs that have no intra-slice
--  dependencies; 'layersValid' requires every edge to descend across
--  layers (or stay inside one SCC) and every node to be covered exactly
--  once. 'auditBoot' records the zero-missed-boot evidence: no
--  @.hs-boot@ files, no @{-# SOURCE #-}@ imports, no ambiguous names,
--  full partition coverage, and valid layering. Cycles (including
--  self-loops) are reported in the audit; they are never silently
--  linearized.
--
-- Note [B3 DeclScc Perf]
--  ~~~~~~~~~~~~~~~~~~~~~
--  Layer/member helpers below are O(N log N) single-pass over strict
--  containers: 'layerIndexOf' folds the layer nest once into a strict
--  'Map' from file to layer number (replacing per-query linear scans);
--  'sccMemberSet' folds SCCs once into a strict 'Set' for O(log N)
--  membership (replacing @elem@ scans); and 'countLayerMembers' is one
--  strict left-to-right pass (replacing @sum (map length)@
--  traversals). A file
--  claimed by two layers is refused with 'Nothing' rather than
--  silently overwritten. Layer numbers and refusal behavior are
--  identical to the naive scans.
--  See Note [B3 DeclScc Perf].
module GHC.Driver.DeclScc
  ( ImportRef (..)
  , CorpusModule (..)
  , ModuleGraph (..)
  , buildGraph
  , moduleSccs
  , sccLayers
  , layersValid
  , BootAudit (..)
  , auditBoot
  , canonicalRender
  , alphaNormalForm
  , partitionUnits
  , layerIndexOf
  , sccMemberSet
  , countLayerMembers
  ) where

import CasBoot207
  ( BootAudit (..)
  , CorpusModule (..)
  , ImportRef (..)
  , ModuleGraph (..)
  , alphaNormalForm
  , auditBoot
  , buildGraph
  , canonicalRender
  , layersValid
  , moduleSccs
  , sccLayers
  )
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- | Build the graph, partition it, and layer the condensation in one
-- total pass. The triple covers every input node exactly once when
-- 'layersValid' holds over it.
--
-- A 'FilePath' claimed by two pairs is one node, not two: the last
-- pair for a path wins (matching the 'Map.fromList' resolution
-- 'buildGraph' already applies to its name table), and earlier pairs
-- for the same path are dropped before partitioning, so the node
-- list, SCCs and layers all cover each distinct path exactly once.
-- See Note [W311 Duplicate Path Partition].
partitionUnits
  :: [(FilePath, CorpusModule)] -> (ModuleGraph, [[FilePath]], [[[FilePath]]])
partitionUnits pairs = (graph, sccs, layers)
  where
    graph = buildGraph (dedupLastByPath pairs)
    sccs = moduleSccs graph
    layers = sccLayers graph

-- | Drop every pair whose path is claimed again by a later pair,
-- preserving the order of the survivors (identity on duplicate-free
-- input). See Note [W311 Duplicate Path Partition].
dedupLastByPath :: [(FilePath, CorpusModule)] -> [(FilePath, CorpusModule)]
dedupLastByPath pairs = go Set.empty (reverse pairs) []
  where
    go _ [] acc = acc
    go seen ((fp, cm) : rest) acc
      | fp `Set.member` seen = go seen rest acc
      | otherwise = go (Set.insert fp seen) rest ((fp, cm) : acc)

-- Note [W311 Duplicate Path Partition]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'buildGraph' keeps a duplicated input path twice in its node list
-- (its name table silently keeps the last pair while its edge lists
-- aggregate both), so 'partitionUnits' over a duplicated path yielded
-- a partition covering that node twice: 'layerIndexOf' refused the
-- layers with 'Nothing' and the covers-exactly-once contract in the
-- 'partitionUnits' doc was false. Collapsing duplicate paths to
-- their last pair before building the graph restores the contract on
-- every input; duplicate-free inputs are byte-identical to before.
-- See Note [W311 Duplicate Path Partition].

-- | Index every layered file to its layer number in one strict pass.
-- 'Nothing' refuses a file claimed by two layers. See Note [B3 DeclScc Perf].
--
-- Totality (INV-QUAL-004): explicit strict tail recursion over the
-- layer nest (identical map to the retired strict library fold on
-- every input, including the duplicate refusal).
layerIndexOf :: [[[FilePath]]] -> Maybe (Map FilePath Int)
layerIndexOf layers = go layers 0 Map.empty
  where
    go [] _ acc = Just acc
    go (sccs : rest) n acc =
      case insertAll n (Just acc) [f | scc <- sccs, f <- scc] of
        Nothing -> Nothing
        Just acc' -> go rest (n + 1) acc'
    insertAll _ m [] = m
    insertAll _ Nothing _ = Nothing
    insertAll n (Just m) (f : fs)
      | f `Map.member` m = Nothing
      | otherwise =
          let m' = Map.insert f n m
           in m' `seq` insertAll n (Just m') fs

-- | Collect SCCs once into a strict membership set. See Note [B3 DeclScc Perf].
--
-- Totality (INV-QUAL-004): explicit strict tail recursion (identical
-- set to the retired strict library fold on every input).
sccMemberSet :: [[FilePath]] -> Set FilePath
sccMemberSet = goB3 Set.empty
  where
    goB3 acc [] = acc
    goB3 acc (scc : sccs) =
      let acc' = Set.union acc (Set.fromList scc)
       in acc' `seq` goB3 acc' sccs

-- | Count layered members in one strict pass. See Note [B3 DeclScc Perf].
--
-- Totality (INV-QUAL-004): explicit strict tail recursion, outer over
-- layers and inner over one layer's SCCs (identical count to the
-- retired nested strict library folds on every input).
countLayerMembers :: [[[FilePath]]] -> Int
countLayerMembers = goLayers 0
  where
    goLayers acc [] = acc
    goLayers acc (sccs : rest) =
      let acc' = acc + goSccs 0 sccs
       in acc' `seq` goLayers acc' rest
    goSccs n [] = n
    goSccs n (scc : sccs) =
      let n' = n + length scc
       in n' `seq` goSccs n' sccs
