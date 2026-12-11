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
    -- * W277-s5c per-query seal binding (INV-COMP-008)
  , warmCacheQuery
  , newWarmCacheQ
  , checkWarmCacheEpochQ
  , planWarmRecompileForEpochQ
    -- * W279-s7c bounded LRU eviction (INV-COMP-008 memory bound)
  , defaultWarmCacheCapacity
  , maxWarmCacheCapacity
  , validWarmCacheCapacity
  , warmCacheCapacity
  , warmCacheSize
  , warmCacheModules
  , newWarmCacheBounded
  , withWarmCacheCapacity
  , trimWarmCache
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
--
-- Note [W277-s5c per-query seal in the warm cache]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- ABI/content fingerprints do not by themselves capture a query's
-- compile flags or package selection (@-package-db@, @-package@,
-- @-hide-all-packages@, opt tier): identical sources under a
-- different selection must never reuse sealed bytecode. A cache
-- therefore also seals a caller-supplied per-query seal string
-- (canonical rendering, e.g. 'GhcdMcpTools.querySealOf'; "" = legacy
-- unbound query). 'planWarmRecompileForEpochQ' auto-invalidates
-- (every module dirty, nothing cached) when the presented seal
-- differs, and 'checkWarmCacheEpochQ' refuses fail-closed. The
-- legacy epoch-only entry points delegate with the cache's own seal,
-- preserving pre-W277 behaviour exactly. Only the seal is retained,
-- never the caller's raw flag list. See Note [W277-s5c per-query
-- seal in the warm cache].

-- Note [W279-s7c bounded LRU warm cache]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A resident daemon must not grow without bound under rapid
-- flag/source flips. Every cache therefore carries a capacity in
-- @[1, 'maxWarmCacheCapacity']@ (legacy caches use
-- 'defaultWarmCacheCapacity') and an LRU order list, least-recently
-- touched first. 'mkSealed' touches the supplied entries in order
-- (later = more recent; duplicate names keep their last touch),
-- then 'trimWarmCache' evicts least-recently touched modules beyond
-- the capacity. Evicted modules are never reported cached by a
-- later plan: they recompile as cold. Planning (dirty/cached) is
-- computed against the pre-eviction candidate set, so one plan's
-- report is unchanged; only what the returned cache seals is
-- bounded. Epoch/seal flips replace the sealed map wholesale under
-- the presented pair before trimming, so alternating flips
-- (A->B->A) invalidate deterministically every time and can never
-- resurrect an older seal. See Note [W279-s7c bounded LRU warm cache].

-- | Sealed fingerprints between @compile@ commands, keyed by module,
-- bound to a daemon epoch and a per-query seal (both empty in the
-- unbound legacy cache), a capacity, and an LRU order (LRU first).
data WarmCache = WarmCache
  { wcEpoch :: !String
  , wcQuery :: !String
  , wcModules :: !(Map.Map String ModuleFp)
  , wcCapacity :: !Int
  , wcOrder :: ![String]
  } deriving (Eq, Show)

-- | Default sealed-module bound for legacy caches. See Note
-- [W279-s7c bounded LRU warm cache].
defaultWarmCacheCapacity :: Int
defaultWarmCacheCapacity = 1024

-- | Hard capacity ceiling; larger requests refuse fail-closed. See
-- Note [W279-s7c bounded LRU warm cache].
maxWarmCacheCapacity :: Int
maxWarmCacheCapacity = 65536

-- | A capacity is usable iff @1 <= n <= 'maxWarmCacheCapacity'@.
validWarmCacheCapacity :: Int -> Bool
validWarmCacheCapacity n = 1 <= n && n <= maxWarmCacheCapacity

-- | The cold, unbound cache: every first compile is dirty.
emptyWarmCache :: WarmCache
emptyWarmCache = WarmCache "" "" Map.empty defaultWarmCacheCapacity []

-- | The effective capacity of a cache (invalid stored values fall
-- back to the default, defensively). See Note [W279-s7c bounded LRU
-- warm cache].
effectiveCapacity :: WarmCache -> Int
effectiveCapacity cache
  | validWarmCacheCapacity (wcCapacity cache) = wcCapacity cache
  | otherwise = defaultWarmCacheCapacity

-- | The capacity this cache seals at most that many modules under.
warmCacheCapacity :: WarmCache -> Int
warmCacheCapacity = effectiveCapacity

-- | Number of sealed modules (always @<= 'warmCacheCapacity'@ after
-- any 'mkSealed'/'trimWarmCache').
warmCacheSize :: WarmCache -> Int
warmCacheSize = Map.size . wcModules

-- | Sorted sealed module names.
warmCacheModules :: WarmCache -> [String]
warmCacheModules = Map.keys . wcModules

-- | Evict least-recently touched modules beyond the capacity. Keys
-- missing from the stored order are treated as most recent in
-- sorted order (deterministic repair). See Note [W279-s7c bounded
-- LRU warm cache].
trimWarmCache :: WarmCache -> WarmCache
trimWarmCache cache =
  cache { wcModules = keptMap, wcOrder = keptOrder }
  where
    cap = effectiveCapacity cache
    keys = Map.keys (wcModules cache)
    stored = dedupOrder [m | m <- wcOrder cache, m `Set.member` keySet]
    keySet = Set.fromList keys
    ordered = stored ++ [m | m <- keys, m `Set.notMember` Set.fromList stored]
    keptOrder = if length ordered <= cap then ordered
                else drop (length ordered - cap) ordered
    keptSet = Set.fromList keptOrder
    keptMap = Map.filterWithKey (\k _v -> k `Set.member` keptSet)
                (wcModules cache)
    dedupOrder = go Set.empty
      where
        go _seen [] = []
        go seen (x : xs)
          | x `Set.member` seen = go seen xs
          | otherwise = x : go (Set.insert x seen) xs

-- | Seal exactly the supplied entries under epoch+seal at the given
-- capacity, in touch order, trimmed to the bound. See Note
-- [W279-s7c bounded LRU warm cache].
mkSealed :: Int -> String -> String -> [(String, HSig, HSig)] -> WarmCache
mkSealed cap epoch seal entries =
  trimWarmCache (WarmCache epoch seal newMap cap touchOrder)
  where
    newMap = Map.fromList [(m, ModuleFp a c) | (m, a, c) <- entries]
    touchOrder = foldl touch [] [m | (m, _a, _c) <- entries]
    touch acc name = filter (/= name) acc ++ [name]

-- | The epoch fingerprint this cache is sealed under ("" if unbound).
-- See Note [W275 daemon epoch binding in the warm cache].
warmCacheEpoch :: WarmCache -> String
warmCacheEpoch = wcEpoch

-- | The per-query seal this cache is sealed under ("" if unbound).
-- See Note [W277-s5c per-query seal in the warm cache].
warmCacheQuery :: WarmCache -> String
warmCacheQuery = wcQuery

-- | A cold cache bound to a well-formed epoch fingerprint.
-- See Note [W275 daemon epoch binding in the warm cache].
newWarmCache :: String -> Either String WarmCache
newWarmCache fp
  | validDaemonEpochFingerprint fp =
      Right (WarmCache fp "" Map.empty defaultWarmCacheCapacity [])
  | otherwise = Left "daemon epoch refused: malformed fingerprint"

-- | A cold cache bound to an epoch fingerprint and a per-query seal.
-- See Note [W277-s5c per-query seal in the warm cache].
newWarmCacheQ :: String -> String -> Either String WarmCache
newWarmCacheQ fp seal
  | validDaemonEpochFingerprint fp =
      Right (WarmCache fp seal Map.empty defaultWarmCacheCapacity [])
  | otherwise = Left "daemon epoch refused: malformed fingerprint"

-- | A cold bounded cache: capacity outside
-- @[1, 'maxWarmCacheCapacity']@ and malformed fingerprints refuse
-- fail-closed. See Note [W279-s7c bounded LRU warm cache].
newWarmCacheBounded :: Int -> String -> String -> Either String WarmCache
newWarmCacheBounded cap fp seal
  | not (validWarmCacheCapacity cap) =
      Left ("warm cache capacity refused: " ++ show cap)
  | not (validDaemonEpochFingerprint fp) =
      Left "daemon epoch refused: malformed fingerprint"
  | otherwise = Right (WarmCache fp seal Map.empty cap [])

-- | Re-bound a cache at a new capacity and trim to it (MRU kept).
-- Invalid capacities refuse fail-closed, leaving the caller to
-- retain the old cache. See Note [W279-s7c bounded LRU warm cache].
withWarmCacheCapacity :: Int -> WarmCache -> Either String WarmCache
withWarmCacheCapacity cap cache
  | validWarmCacheCapacity cap =
      Right (trimWarmCache cache { wcCapacity = cap })
  | otherwise = Left ("warm cache capacity refused: " ++ show cap)

-- | Fail-closed handshake check against a bound cache. See Note
-- [W275 daemon epoch binding in the warm cache].
checkWarmCacheEpoch :: WarmCache -> String -> Either String ()
checkWarmCacheEpoch cache presented =
  checkWarmCacheEpochQ cache presented (wcQuery cache)

-- | Epoch+query handshake: malformed fingerprints, unbound caches,
-- epoch mismatches and seal mismatches all refuse fail-closed.
-- See Note [W277-s5c per-query seal in the warm cache].
checkWarmCacheEpochQ :: WarmCache -> String -> String -> Either String ()
checkWarmCacheEpochQ cache presented presentedSeal
  | not (validDaemonEpochFingerprint presented) =
      Left "daemon epoch refused: malformed fingerprint"
  | null (wcEpoch cache) =
      Left "daemon epoch refused: unbound warm cache"
  | wcEpoch cache /= presented =
      Left ("daemon epoch mismatch: warm cache sealed under "
        ++ wcEpoch cache ++ " presented " ++ presented)
  | wcQuery cache /= presentedSeal =
      Left ("warm cache query seal mismatch: sealed under "
        ++ wcQuery cache ++ " presented " ++ presentedSeal)
  | otherwise = Right ()

-- | Plan one warm recompile. Inputs are the current import graph and
-- @(module, abi, content)@ triples for every module in scope. Returns
-- the sorted dirty set, the sorted cached set partitioning the input
-- modules, and the newly sealed cache. See Note [Warm recompile cache].
planWarmRecompile :: ModGraph -> WarmCache -> [(String, HSig, HSig)]
                  -> ([String], [String], WarmCache)
planWarmRecompile graph cache entries =
  case planWarmRecompileForEpoch (wcEpoch cache) graph cache entries of
    Right planned -> planned
    Left _err -> planBound graph cache (wcEpoch cache) (wcQuery cache) entries

-- | Epoch-bound planning (INV-COMP-008). Malformed presented
-- fingerprints fail closed; a bound cache sealed under a different
-- epoch auto-invalidates (all dirty, nothing cached) under the new
-- epoch; an unbound cache is cold and seals under the presented
-- epoch. The cache's own per-query seal is preserved (legacy path).
-- See Note [W275 daemon epoch binding in the warm cache].
planWarmRecompileForEpoch :: String -> ModGraph -> WarmCache
                          -> [(String, HSig, HSig)]
                          -> Either String ([String], [String], WarmCache)
planWarmRecompileForEpoch presented graph cache entries =
  planWarmRecompileForEpochQ presented (wcQuery cache) graph cache entries

-- | Epoch+query-bound planning (INV-COMP-008). Malformed presented
-- fingerprints fail closed; a cache sealed under a different epoch
-- or a different per-query seal auto-invalidates (all dirty,
-- nothing cached) under the presented pair, so per-query flags or
-- package selection can never leak into a later query's reuse.
-- See Note [W277-s5c per-query seal in the warm cache].
planWarmRecompileForEpochQ :: String -> String -> ModGraph -> WarmCache
                           -> [(String, HSig, HSig)]
                           -> Either String ([String], [String], WarmCache)
planWarmRecompileForEpochQ presented presentedSeal graph cache entries
  | not (validDaemonEpochFingerprint presented) =
      Left "daemon epoch refused: malformed fingerprint"
  | not (null (wcEpoch cache)) && wcEpoch cache /= presented =
      Right (sort (Set.toList fresh), [], invalidated)
  | wcQuery cache /= presentedSeal =
      Right (sort (Set.toList fresh), [], invalidated)
  | otherwise = Right (planBound graph cache presented presentedSeal entries)
  where
    fresh = Set.fromList [m | (m, _a, _c) <- entries]
    invalidated = mkSealed (effectiveCapacity cache) presented
                    presentedSeal entries

planBound :: ModGraph -> WarmCache -> String -> String
          -> [(String, HSig, HSig)]
          -> ([String], [String], WarmCache)
planBound graph cache@(WarmCache _epoch _seal old _cap _order)
          epoch presentedSeal entries =
  (dirty, cached, mkSealed (effectiveCapacity cache) epoch presentedSeal entries)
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
    cascade m = case (Map.lookup m old, Map.lookup m newMap) of
      (Just prev, Just cur)
        | fpAbi prev == fpAbi cur -> [m]
      _other -> m : planAbiInvalidation graph oldAbi newAbi m
    dirtySet = Set.intersection fresh (Set.fromList (concatMap cascade edited))
    dirty = sort (Set.toList dirtySet)
    cached = sort (Set.toList (fresh Set.\\ dirtySet))
