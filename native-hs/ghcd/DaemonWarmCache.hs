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
    -- * W275 daemon epoch binding (INV-COMP-008)
  , warmCacheEpoch
  , newWarmCache
  , checkWarmCacheEpoch
  , planWarmRecompileForEpoch
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (sort)

import GHC.Driver.Daemon (validDaemonEpochFingerprint)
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

-- Note [W275 daemon epoch binding in the warm cache]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: a 'WarmCache' is sealed under the daemon-epoch
-- fingerprint (SHA-256 over compiler + RTS ABI + opt tier + target
-- triple, see Note [W275 daemon epoch binding] in
-- 'GHC.Driver.Daemon'). 'planWarmRecompileForEpoch' fails closed on
-- a malformed presented fingerprint and auto-invalidates (every
-- module dirty, nothing cached) when the bound fingerprint differs,
-- so a stale daemon never reuses bytecode across an epoch change.
-- The legacy 'planWarmRecompile' path keeps the pre-W275 behaviour
-- and seals under the cache's existing (possibly unbound) epoch.
-- See Note [W275 daemon epoch binding in the warm cache].

-- | Sealed fingerprints between @compile@ commands, keyed by module,
-- bound to a daemon epoch (empty fingerprint = unbound legacy cache).
data WarmCache = WarmCache
  { wcEpoch :: !String
  , wcModules :: !(Map.Map String ModuleFp)
  } deriving (Eq, Show)

-- | The cold, unbound cache: every first compile is dirty.
emptyWarmCache :: WarmCache
emptyWarmCache = WarmCache "" Map.empty

-- | The epoch fingerprint this cache is sealed under ("" if unbound).
-- See Note [W275 daemon epoch binding in the warm cache].
warmCacheEpoch :: WarmCache -> String
warmCacheEpoch = wcEpoch

-- | A cold cache bound to a well-formed epoch fingerprint.
-- See Note [W275 daemon epoch binding in the warm cache].
newWarmCache :: String -> Either String WarmCache
newWarmCache fp
  | validDaemonEpochFingerprint fp = Right (WarmCache fp Map.empty)
  | otherwise = Left "daemon epoch refused: malformed fingerprint"

-- | Fail-closed handshake check against a bound cache. See Note
-- [W275 daemon epoch binding in the warm cache].
checkWarmCacheEpoch :: WarmCache -> String -> Either String ()
checkWarmCacheEpoch cache presented
  | not (validDaemonEpochFingerprint presented) =
      Left "daemon epoch refused: malformed fingerprint"
  | null (wcEpoch cache) =
      Left "daemon epoch refused: unbound warm cache"
  | wcEpoch cache == presented = Right ()
  | otherwise = Left ("daemon epoch mismatch: warm cache sealed under "
      ++ wcEpoch cache ++ " presented " ++ presented)

-- | Plan one warm recompile. Inputs are the current import graph and
-- @(module, abi, content)@ triples for every module in scope. Returns
-- the sorted dirty set, the sorted cached set partitioning the input
-- modules, and the newly sealed cache. See Note [Warm recompile cache].
planWarmRecompile :: ModGraph -> WarmCache -> [(String, HSig, HSig)]
                  -> ([String], [String], WarmCache)
planWarmRecompile graph cache entries =
  case planWarmRecompileForEpoch (wcEpoch cache) graph cache entries of
    Right planned -> planned
    Left _err -> planBound graph cache (wcEpoch cache) entries

-- | Epoch-bound planning (INV-COMP-008). Malformed presented
-- fingerprints fail closed; a bound cache sealed under a different
-- epoch auto-invalidates (all dirty, nothing cached) under the new
-- epoch; an unbound cache is cold and seals under the presented
-- epoch. See Note [W275 daemon epoch binding in the warm cache].
planWarmRecompileForEpoch :: String -> ModGraph -> WarmCache
                          -> [(String, HSig, HSig)]
                          -> Either String ([String], [String], WarmCache)
planWarmRecompileForEpoch presented graph cache entries
  | not (validDaemonEpochFingerprint presented) =
      Left "daemon epoch refused: malformed fingerprint"
  | not (null (wcEpoch cache)) && wcEpoch cache /= presented =
      Right (sort (Set.toList fresh), []
            , WarmCache presented newMapBound)
  | otherwise = Right (planBound graph cache presented entries)
  where
    fresh = Set.fromList [m | (m, _a, _c) <- entries]
    newMapBound = Map.fromList [(m, ModuleFp a c) | (m, a, c) <- entries]

planBound :: ModGraph -> WarmCache -> String -> [(String, HSig, HSig)]
          -> ([String], [String], WarmCache)
planBound graph (WarmCache _epoch old) epoch entries =
  (dirty, cached, WarmCache epoch newMap)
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
