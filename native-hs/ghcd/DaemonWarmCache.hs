-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Warm recompile cache planner for the @--daemon@ line loop.
--
-- The daemon keeps one fingerprint pair per module (interface ABI plus
-- full content, see 'IncrementalChecker') between @compile@ commands.
-- A module whose content changed is dirty; a dirty module whose ABI
-- also changed (or was never sealed) cascades to its transitive
-- importers through 'IncrementalChecker.planAbiInvalidation', while a
-- body-only edit behind an unchanged ABI recompiles only itself
-- (early cutoff). See Note [Warm recompile cache].
module DaemonWarmCache
  ( WarmCache
  , emptyWarmCache
  , ModuleFp (..)
  , planWarmRecompile
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (sort)

import IncrementalChecker
  ( HSig
  , ModGraph
  , planAbiInvalidation
  )

-- Note [Warm recompile cache]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'planWarmRecompile' is pure and total: cold modules (absent from the
-- cache) are dirty, content-equal modules with equal ABI stay cached,
-- and the returned cache seals exactly the supplied entries, so the
-- caller advances its cache only after a successful compile and a
-- failed compile provably retains the previous cache. An ABI change
-- cascades through 'planAbiInvalidation' (see Note [Slice 9
-- transitive ABI invalidation] in 'IncrementalChecker'); the edited
-- module itself is always dirty (also when it is isolated in the
-- graph, where the ABI planner plans nothing). Modules absent from
-- the new entry set drop out of the cache and are never planned.
--
-- See Note [Warm recompile cache].

-- | One sealed module: interface fingerprint plus content fingerprint.
data ModuleFp = ModuleFp
  { fpAbi :: !HSig
  , fpContent :: !HSig
  } deriving (Eq, Show)

-- | Sealed fingerprints between @compile@ commands, keyed by module.
newtype WarmCache = WarmCache (Map.Map String ModuleFp)
  deriving (Eq, Show)

-- | The cold cache: every first compile is dirty.
emptyWarmCache :: WarmCache
emptyWarmCache = WarmCache Map.empty

-- | Plan one warm recompile. Inputs are the current import graph and
-- @(module, abi, content)@ triples for every module in scope. Returns
-- the sorted dirty set, the sorted cached set partitioning the input
-- modules, and the newly sealed cache. See Note [Warm recompile cache].
planWarmRecompile :: ModGraph -> WarmCache -> [(String, HSig, HSig)]
                  -> ([String], [String], WarmCache)
planWarmRecompile graph (WarmCache old) entries = (dirty, cached, WarmCache newMap)
  where
    newMap = Map.fromList [(m, ModuleFp a c) | (m, a, c) <- entries]
    fresh = Set.fromList (Map.keys newMap)
    oldAbi = Map.map fpAbi old
    newAbi = Map.map fpAbi newMap
    edited =
      [ m
      | (m, fp) <- Map.toList newMap
      , case Map.lookup m old of
          Nothing -> True
          Just prev -> fp /= prev
      ]
    cascade m = case Map.lookup m old of
      Just prev
        | fpAbi prev == fpAbi (newMap Map.! m) -> [m]
      _other -> m : planAbiInvalidation graph oldAbi newAbi m
    dirtySet = Set.intersection fresh (Set.fromList (concatMap cascade edited))
    dirty = sort (Set.toList dirtySet)
    cached = sort (Set.toList (fresh Set.\\ dirtySet))
