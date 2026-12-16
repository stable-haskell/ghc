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
    -- * W281-s7d generation-guarded planning (interleaved cancel/rebuild)
  , warmCacheGeneration
  , planWarmRecompileForEpochQG
    -- * W289-g08 binary SHA drift fail-closed seals (INV-COMP-008)
  , validSealedWarmEpoch
    -- * W286-g07 fail-closed epoch rebind and seal hygiene (INV-COMP-008)
    -- * W291-g09 duplicates and seals (INV-COMP-008)
  , maxQuerySealLength
  , validQuerySeal
  , validWarmModuleName
  , rebindWarmCacheEpoch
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
import Data.Char (ord, toLower)
import Data.List (isSuffixOf, sort)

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

-- | A @.hi@/@.bmstg@ name is sealed compiler output, never a source
-- module entry (INV-COMP-008). See Note [W282-s7c MCP artifact edits
-- and epoch check] in "GhcdMcpTools".
artifactName :: String -> Bool
artifactName m = any (`isSuffixOf` map toLower m) [".hi", ".bmstg"]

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

-- Note [W281-s7d generation-guarded warm planning]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An interleaved cancel/rebuild must never let a plan computed
-- against a superseded cache seal over its successor. Every cache
-- carries a generation counter bumped by each successful plan;
-- 'planWarmRecompileForEpochQG' refuses fail-closed when the rebuild
-- was cancelled, when the presented generation is stale, or when the
-- entry set carries duplicate module names (fuzz), leaving the
-- caller's cache untouched. The legacy entry points keep their
-- pre-W281 behaviour apart from the generation bump.
-- See Note [W281-s7d generation-guarded warm planning].

-- Note [W286-g07 fail-closed epoch rebind and seal hygiene]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: a resident daemon must fail closed when the live
-- toolchain epoch (SHA-256 over compiler + RTS + opt tier + target)
-- no longer matches the epoch its warm cache was sealed under.
-- 'rebindWarmCacheEpoch' is the explicit handshake for socket-style
-- loops: a matching epoch+seal keeps the sealed modules, any other
-- well-formed pair reseals COLD under the presented pair (nothing is
-- carried across an epoch change, so A->B->A can never resurrect
-- bytecode sealed under A), and malformed fingerprints or seals
-- refuse. The per-query seal crosses a line protocol, so seals must
-- stay single-line and bounded: 'validQuerySeal' rejects NUL, LF, CR
-- and anything over 'maxQuerySealLength' at construction, handshake,
-- and planning time (W291-g09 widens the refusal to every C0 control and
-- DEL; see Note [W291-g09 duplicates and seals]). See Note
-- [W286-g07 fail-closed epoch rebind].

-- | Sealed fingerprints between @compile@ commands, keyed by module,
-- bound to a daemon epoch and a per-query seal (both empty in the
-- unbound legacy cache), a capacity, and an LRU order (LRU first).
data WarmCache = WarmCache
  { wcEpoch :: !String
  , wcQuery :: !String
  , wcModules :: !(Map.Map String ModuleFp)
  , wcCapacity :: !Int
  , wcOrder :: ![String]
  , wcGeneration :: !Int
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
emptyWarmCache = WarmCache "" "" Map.empty defaultWarmCacheCapacity [] 0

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

-- Note [W306 duplicate entries never seal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: the legacy planner plans duplicate entries cold
-- (W291-g09) but 'mkSealed' sealed them last-wins via
-- 'Map.fromList', so the NEXT sequential daemon request reported
-- the ambiguously-sealed module cached -- a fail-open across
-- requests. 'mkSealed' now seals only names occurring exactly
-- once; duplicate names stay unsealed (dirty on every plan) while
-- their reporting is unchanged. A capacity rebind
-- ('withWarmCacheCapacity') likewise bumps the generation, so a
-- generation-guarded plan interleaved across the rebind refuses
-- stale instead of sealing over its successor.
-- See Note [W306 duplicate entries never seal].

-- | Seal the supplied entries under epoch+seal at the given
-- capacity, in touch order, trimmed to the bound; duplicate-named
-- entries never seal. See Note [W279-s7c bounded LRU warm cache]
-- and Note [W306 duplicate entries never seal].
mkSealed :: Int -> Int -> String -> String -> [(String, HSig, HSig)] -> WarmCache
mkSealed gen cap epoch seal entries =
  trimWarmCache (WarmCache epoch seal newMap cap touchOrder gen)
  where
    counts :: Map.Map String Int
    counts = foldl (\acc (m, _a, _c) -> Map.insertWith (+) m 1 acc)
               Map.empty entries
    sealed = [(m, a, c) | (m, a, c) <- entries
                         , Map.lookup m counts == Just 1]
    newMap = Map.fromList [(m, ModuleFp a c) | (m, a, c) <- sealed]
    touchOrder = foldl touch [] [m | (m, _a, _c) <- sealed]
    touch acc name = filter (/= name) acc ++ [name]

-- | The epoch fingerprint this cache is sealed under ("" if unbound).
-- See Note [W275 daemon epoch binding in the warm cache].
warmCacheEpoch :: WarmCache -> String
warmCacheEpoch = wcEpoch

-- | The generation counter bumped by every successful plan. See
-- Note [W281-s7d generation-guarded warm planning].
warmCacheGeneration :: WarmCache -> Int
warmCacheGeneration = wcGeneration

-- | The per-query seal this cache is sealed under ("" if unbound).
-- See Note [W277-s5c per-query seal in the warm cache].
warmCacheQuery :: WarmCache -> String
warmCacheQuery = wcQuery

-- | Longest retained per-query seal (daemon memory bound).
-- See Note [W286-g07 fail-closed epoch rebind].
maxQuerySealLength :: Int
maxQuerySealLength = 4096

-- Note [W291-g09 duplicates and seals]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: only the generation-guarded planner
-- ('planWarmRecompileForEpochQG') refused duplicate module entries, so the
-- epoch+query planner ('planWarmRecompileForEpochQ') silently sealed the
-- last duplicate and could report bytecode cached for a module whose
-- presented entry was ambiguous (fuzz), and the legacy planner reused it.
-- The Q planner now refuses duplicates fail-closed like QG, and the legacy
-- planner plans cold (all dirty, nothing reported cached) on duplicates, on
-- a malformed sealed epoch, or on a malformed sealed query. Seals also
-- refuse every C0 control character and DEL, not only NUL/LF/CR: a seal
-- crosses the line protocol and terminal logs, where tab/escape bytes are
-- smuggling, not selection. See Note [W291-g09 duplicates and seals].
--
-- See Note [W286-g07 fail-closed epoch rebind].

-- | A seal is usable iff single-line (no C0 control, no DEL, no C1
-- control) and bounded. See Note [W286-g07 fail-closed epoch rebind],
-- Note [W291-g09 duplicates and seals] and Note
-- [W293-g06 warm cache entry and seal hygiene].
validQuerySeal :: String -> Bool
validQuerySeal s =
  length s <= maxQuerySealLength
    && all (\c -> let n = ord c in 32 <= n && (n < 127 || 159 < n)) s

-- Note [W293-g06 warm cache entry and seal hygiene]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: three fail-open seams remained after W291-g09. (1)
-- Seals admitted C1 controls (U+0080-U+009F, e.g. NEL): single-line
-- protocol bytes that smuggle like the C0 set, so 'validQuerySeal'
-- now refuses them while still admitting ordinary non-ASCII letters
-- (codepoints >= 160, e.g. accented path bytes in a package-db seal).
-- (2) Module entries with empty, whitespace-bearing, or
-- control-bearing names were sealed and could be reported cached --
-- a fuzz entry naming no source module must never alias a real one:
-- the epoch+query planner refuses such entries fail-closed, the
-- legacy planner plans cold on them, and 'planBound' drops them from
-- the sealed set exactly like artifact names. (3) The seal-mismatch
-- refusal echoed both raw seals into the error string, leaking a
-- corrupt sealed seal (the very case being refused) into daemon
-- replies and terminal logs; it now reports only lengths.
-- See Note [W293-g06 warm cache entry and seal hygiene].

-- | A module entry name is usable iff non-empty and free of spaces
-- and C0/DEL/C1 controls. See Note
-- [W293-g06 warm cache entry and seal hygiene].
validWarmModuleName :: String -> Bool
validWarmModuleName name =
  not (null name)
    && all (\c -> let n = ord c in 32 <= n && (n < 127 || 159 < n) && c /= ' ') name

-- | True iff any entry carries an invalid module name. See Note
-- [W293-g06 warm cache entry and seal hygiene].
invalidModuleEntries :: [(String, HSig, HSig)] -> Bool
invalidModuleEntries entries =
  any (\(m, _a, _c) -> not (validWarmModuleName m)) entries

-- | True iff the entry set names a module twice. See Note
-- [W291-g09 duplicates and seals].
duplicateModuleEntries :: [(String, HSig, HSig)] -> Bool
duplicateModuleEntries entries =
  length names /= Set.size (Set.fromList names)
  where
    names = [m | (m, _a, _c) <- entries]

-- Note [W289-g08 binary SHA drift fail-closed seals]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: entries sealed with no epoch binding (the legacy
-- unbound cache, epoch @""@) carry no compiler/RTS binary SHA, so an
-- epoch-bound plan must never reuse them: 'planWarmRecompileForEpochQ'
-- treats an unbound or malformed sealed epoch as a cold invalidation
-- (Handshake 'checkWarmCacheEpochQ' already refused the same cache,
-- but the planner previously reused its modules -- fail open). The
-- legacy 'planWarmRecompile' path keeps its pre-W275 reuse only for
-- the unbound cache; a malformed non-empty sealed epoch plans cold
-- under that same epoch, so the entries stay sealed yet can never be
-- reported cached until an explicit epoch rebind reseals cold.
-- See Note [W289-g08 binary SHA drift fail-closed seals].

-- | A sealed epoch is well-formed iff unbound (@""@, legacy only) or
-- a valid SHA-256 daemon fingerprint. See Note
-- [W289-g08 binary SHA drift fail-closed seals].
validSealedWarmEpoch :: String -> Bool
validSealedWarmEpoch epoch =
  null epoch || validDaemonEpochFingerprint epoch

-- | Fail-closed epoch rebind handshake for resident loops. Matching
-- epoch+seal keeps the sealed cache; any other well-formed pair
-- reseals cold under the presented pair at the next generation;
-- malformed fingerprints and seals refuse. See Note
-- [W286-g07 fail-closed epoch rebind].
rebindWarmCacheEpoch :: WarmCache -> String -> String -> Either String WarmCache
rebindWarmCacheEpoch cache presented presentedSeal
  | not (validDaemonEpochFingerprint presented) =
      Left "daemon epoch refused: malformed fingerprint"
  | not (validQuerySeal presentedSeal) =
      Left "warm cache query seal refused: malformed seal"
  | wcEpoch cache == presented && wcQuery cache == presentedSeal =
      Right cache
  | otherwise =
      Right (mkSealed (wcGeneration cache + 1) (effectiveCapacity cache)
                presented presentedSeal [])

-- | A cold cache bound to a well-formed epoch fingerprint.
-- See Note [W275 daemon epoch binding in the warm cache].
newWarmCache :: String -> Either String WarmCache
newWarmCache fp
  | validDaemonEpochFingerprint fp =
      Right (WarmCache fp "" Map.empty defaultWarmCacheCapacity [] 0)
  | otherwise = Left "daemon epoch refused: malformed fingerprint"

-- | A cold cache bound to an epoch fingerprint and a per-query seal.
-- See Note [W277-s5c per-query seal in the warm cache].
newWarmCacheQ :: String -> String -> Either String WarmCache
newWarmCacheQ fp seal
  | not (validQuerySeal seal) =
      Left "warm cache query seal refused: malformed seal"
  | validDaemonEpochFingerprint fp =
      Right (WarmCache fp seal Map.empty defaultWarmCacheCapacity [] 0)
  | otherwise = Left "daemon epoch refused: malformed fingerprint"

-- | A cold bounded cache: capacity outside
-- @[1, 'maxWarmCacheCapacity']@ and malformed fingerprints refuse
-- fail-closed. See Note [W279-s7c bounded LRU warm cache].
newWarmCacheBounded :: Int -> String -> String -> Either String WarmCache
newWarmCacheBounded cap fp seal
  | not (validWarmCacheCapacity cap) =
      Left ("warm cache capacity refused: " ++ show cap)
  | not (validQuerySeal seal) =
      Left "warm cache query seal refused: malformed seal"
  | not (validDaemonEpochFingerprint fp) =
      Left "daemon epoch refused: malformed fingerprint"
  | otherwise = Right (WarmCache fp seal Map.empty cap [] 0)

-- | Re-bound a cache at a new capacity, trim to it (MRU kept), and
-- bump the generation so interleaved generation-guarded plans
-- refuse stale. Invalid capacities refuse fail-closed, leaving
-- the caller to retain the old cache. See Note [W279-s7c bounded
-- LRU warm cache] and Note [W306 duplicate entries never seal].
withWarmCacheCapacity :: Int -> WarmCache -> Either String WarmCache
withWarmCacheCapacity cap cache
  | validWarmCacheCapacity cap =
      Right (trimWarmCache cache { wcCapacity = cap
                                 , wcGeneration = wcGeneration cache + 1 })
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
  | not (validQuerySeal presentedSeal) =
      Left "warm cache query seal refused: malformed seal"
  | null (wcEpoch cache) =
      Left "daemon epoch refused: unbound warm cache"
  | not (validSealedWarmEpoch (wcEpoch cache)) =
      Left "daemon epoch refused: malformed sealed fingerprint"
  | wcEpoch cache /= presented =
      Left ("daemon epoch mismatch: warm cache sealed under "
        ++ wcEpoch cache ++ " presented " ++ presented)
  | wcQuery cache /= presentedSeal =
      -- Lengths only: a corrupt sealed seal must never echo raw into
      -- daemon replies or logs. See Note
      -- [W293-g06 warm cache entry and seal hygiene].
      Left ("warm cache query seal mismatch: sealed length "
        ++ show (length (wcQuery cache)) ++ " presented length "
        ++ show (length presentedSeal))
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
    Left _err
      | coldSealed ->
          -- Malformed sealed epoch/query (binary SHA drift / corrupt
          -- seal) or duplicate entries: plan cold under that same
          -- epoch+seal, never reporting the sealed modules cached.
          -- See Note [W289-g08 binary SHA drift fail-closed seals] and
          -- Note [W291-g09 duplicates and seals].
          planBound (wcGeneration cache + 1) graph
            (cache { wcModules = Map.empty, wcOrder = [] })
            (wcEpoch cache) (wcQuery cache) entries
      | otherwise ->
          planBound (wcGeneration cache + 1) graph cache
            (wcEpoch cache) (wcQuery cache) entries
  where
    -- 'validSealedWarmEpoch' admits the unbound legacy epoch @""@, so
    -- the pre-W275 unbound reuse above stays reachable only with a
    -- well-formed seal and duplicate-free entries. See Note
    -- [W291-g09 duplicates and seals].
    coldSealed =
      not (validSealedWarmEpoch (wcEpoch cache))
        || not (validQuerySeal (wcQuery cache))
        || duplicateModuleEntries entries
        || invalidModuleEntries entries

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
  | not (validQuerySeal presentedSeal) =
      Left "warm cache query seal refused: malformed seal"
  | any artifactName [m | (m, _a, _c) <- entries] =
      Left "warm recompile refused: artifact module entry (.hi/.bmstg is sealed output, not a source module)"
  | duplicateModuleEntries entries =
      Left "warm recompile refused: duplicate module entries"
  | invalidModuleEntries entries =
      Left "warm recompile refused: invalid module entry (empty or whitespace/control-bearing name)"
  | not (validDaemonEpochFingerprint (wcEpoch cache)) =
      Right (sort (Set.toList fresh), [], invalidated)
  | not (null (wcEpoch cache)) && wcEpoch cache /= presented =
      Right (sort (Set.toList fresh), [], invalidated)
  | wcQuery cache /= presentedSeal =
      Right (sort (Set.toList fresh), [], invalidated)
  | otherwise = Right (planBound (wcGeneration cache + 1) graph cache presented presentedSeal entries)
  where
    fresh = Set.fromList [m | (m, _a, _c) <- entries]
    invalidated = mkSealed (wcGeneration cache + 1) (effectiveCapacity cache) presented
                    presentedSeal entries

planBound :: Int -> ModGraph -> WarmCache -> String -> String
          -> [(String, HSig, HSig)]
          -> ([String], [String], WarmCache)
planBound gen graph cache@(WarmCache _epoch _seal old _cap _order _gen)
          epoch presentedSeal entries =
  (dirty, cached, mkSealed gen (effectiveCapacity cache) epoch presentedSeal sourceEntries)
  where
    -- Legacy path: artifact-named and invalid-named entries are
    -- dropped, never sealed or reported (the epoch-bound entry
    -- points refuse them above). See Note [W282-s7c MCP artifact
    -- edits and epoch check] in "GhcdMcpTools" and Note
    -- [W293-g06 warm cache entry and seal hygiene].
    sourceEntries = [ (m, a, c)
                    | (m, a, c) <- entries
                    , not (artifactName m)
                    , validWarmModuleName m ]
    newMap = Map.fromList [(m, ModuleFp a c) | (m, a, c) <- sourceEntries]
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

-- | Generation-guarded epoch+query planning. A cancelled rebuild, a
-- stale presented generation (an interleaved rebuild already sealed
-- a successor cache), or duplicate module entries all refuse
-- fail-closed; the caller's cache is untouched. See Note
-- [W281-s7d generation-guarded warm planning].
planWarmRecompileForEpochQG :: Int -> Bool -> String -> String -> ModGraph
                            -> WarmCache -> [(String, HSig, HSig)]
                            -> Either String ([String], [String], WarmCache)
planWarmRecompileForEpochQG presentedGen cancelled presented presentedSeal graph cache entries
  | cancelled =
      Left "warm recompile cancelled: cache unchanged"
  | duplicateModuleEntries entries =
      Left "warm recompile refused: duplicate module entries"
  | presentedGen /= wcGeneration cache =
      Left ("warm cache stale generation: presented " ++ show presentedGen
        ++ " sealed " ++ show (wcGeneration cache))
  | otherwise =
      planWarmRecompileForEpochQ presented presentedSeal graph cache entries
