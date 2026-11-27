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

-- | Build the graph, partition it, and layer the condensation in one
-- total pass. The triple covers every input node exactly once when
-- 'layersValid' holds over it.
partitionUnits
  :: [(FilePath, CorpusModule)] -> (ModuleGraph, [[FilePath]], [[[FilePath]]])
partitionUnits pairs = (graph, sccs, layers)
  where
    graph = buildGraph pairs
    sccs = moduleSccs graph
    layers = sccLayers graph
