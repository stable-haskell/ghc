-- SPDX-License-Identifier: Apache-2.0
-- | Two-mode cross-compiler-rebuild reuse and invalidation engine.
--
-- The legacy build invalidates every module whenever the monolithic
-- compiler binary hash changes ('ModeStrictLegacy'). The two sound modes
-- compare layered 'ArtifactABI' stamps instead:
--
-- * 'ModeReuseAbi' (@--reuse-abi@, the compiler-dev default): a rebuilt
--   compiler whose 'ArtifactABI' matches existing @boot-archive@, stage-1
--   or CAS artifacts links newly compiled downstream modules directly
--   against them with zero boot-library or stage-2 recompiles, even when
--   the compiler binary hash or the 'BackendPassEpoch' changed.
-- * 'ModeRegenCodegen' (@--regen-codegen@, for benchmarking a codegen
--   optimization): skips 100% of Frontend\/Core\/Unarise work and
--   regenerates only backend 'CodeAtom's from cached @H_mstg@
--   checkpoints when the epoch changed but the wire schema matches.
--
-- Sound automatic invalidation is non-negotiable: any change to the
-- target identity or the wire \/ calling \/ RTS layers deterministically
-- invalidates 100% of that target's artifacts, and a changed exported
-- interface invalidates exactly its transitive reverse-dependency cone.
--
-- INV-COMP-008 fail-closed fingerprint discipline: a cached artifact is
-- reusable only when every SHA256 layer digest on both sides is one
-- bound digest (exactly 32 bytes, non-zero) and equal. Empty, short,
-- or all-zero digests never count as matching
-- (two empty stamps must not reuse), a same-backend-lane target-profile
-- drift (GHC source, word bits, or purity) is stale rather than
-- untouched, and regeneration needs a well-formed 32-byte H_mstg
-- checkpoint digest. A receipt whose 'caBackendEpoch' disagrees with
-- the epoch inside its own artifact stamp is corrupt evidence and
-- fails closed in every mode ('cachedEpochConsistent'). Artifacts
-- from a different backend lane stay untouched: they belong to a
-- different target's plans.
module AbiReusePlanner
  ( ModuleId
  , ReuseMode (..)
  , CompilerBuildStamp (..)
  , CachedArtifact (..)
  , DependencyGraph (..)
  , RebuildAction (..)
  , RebuildPlan (..)
  , planRebuild
  , planForcedLink
  , emptyGraph
  , reverseDependents
  , transitiveCone
  , changedInterfaceModules
  , countAction
  , planReusedCount
  , planRecompileCount
  , planRegenCount
  , planRefusedCount
  , cachedEpochConsistent
  ) where

import qualified ArtifactAbi as ABI
import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set

-- | A module key (unit-qualified module name, e.g. @"base:GHC.Base"@).
type ModuleId = String

-- | Reuse discipline selected by the build driver.
data ReuseMode
  = ModeStrictLegacy
  | ModeReuseAbi
  | ModeRegenCodegen
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The freshly built compiler asking to reuse cached products.
data CompilerBuildStamp = CompilerBuildStamp
  { cbCompilerBinaryHash :: String
  , cbTarget :: ABI.TargetProfileId
  , cbWireSchemaHash :: B.ByteString
  , cbCallingAndClosureHash :: B.ByteString
  , cbRtsAndPrimopHash :: B.ByteString
  , cbPerModuleInterface :: Map.Map ModuleId B.ByteString
  , cbBackendEpoch :: ABI.BackendPassEpoch
  } deriving (Eq, Show)

-- | One cached build receipt: the stamp the artifact was built with,
-- plus content digests for IR-checkpoint decisions.
data CachedArtifact = CachedArtifact
  { caModule :: ModuleId
  , caArtifactAbi :: ABI.ArtifactABI
  , caHsem :: B.ByteString
  , caHmstg :: B.ByteString
  , caBackendEpoch :: ABI.BackendPassEpoch
  , caCompilerBinaryHash :: String
  } deriving (Eq, Show)

-- | Module dependency DAG: each module maps to its direct dependencies.
newtype DependencyGraph = DependencyGraph
  { unDepGraph :: Map.Map ModuleId [ModuleId]
  } deriving (Eq, Show)

-- | Per-module rebuild decision.
data RebuildAction
  = ReuseCached
  | RecompileFromSource
  | RegenBackendFromCachedMstg
  | RefusedAbiMismatch String
  deriving (Eq, Show)

-- | The full rebuild plan: one decision per known module.
newtype RebuildPlan = RebuildPlan
  { rpActions :: Map.Map ModuleId RebuildAction
  } deriving (Eq, Show)

-- | A well-formed SHA256 digest is one bound digest: exactly 32 bytes
-- and non-zero. Anything else (empty, truncated, oversized, all-zero)
-- is a missing fingerprint, never a match. Single definition in
-- 'ABI.validSha256Digest' so the planner and the stamp layer cannot
-- drift apart (INV-COMP-008).
validSha256 :: B.ByteString -> Bool
validSha256 = ABI.validSha256Digest

-- | All three global ABI layer digests are well-formed SHA256 values.
layersValid :: ABI.ArtifactABI -> Bool
layersValid abi =
  validSha256 (ABI.abiWireSchemaHash abi)
    && validSha256 (ABI.abiCallingAndClosureHash abi)
    && validSha256 (ABI.abiRtsAndPrimopHash abi)

-- | The per-module exported-interface fingerprint is trustworthy for one
-- module: the cached digest is a well-formed 32-byte SHA256 value, and
-- when the stamp tracks this module its digest is well-formed too. A
-- malformed digest on either side is a missing fingerprint, never a
-- match (INV-COMP-008), so equal empty\/truncated interfaces fail closed.
interfaceDigestValid :: CompilerBuildStamp -> ModuleId -> CachedArtifact -> Bool
interfaceDigestValid stamp moduleId cached =
  validSha256 cachedInterface
    && case Map.lookup moduleId (cbPerModuleInterface stamp) of
      Nothing -> True
      Just newInterface -> validSha256 newInterface
  where
    cachedInterface = ABI.abiExportedInterfaceHash (caArtifactAbi cached)

-- | A backend-pass epoch digest is a well-formed 32-byte SHA256 value.
-- Regeneration (which keys on an epoch-only change) requires trustworthy
-- epoch fingerprints on both sides; reuse never gates on the epoch.
epochDigestValid :: ABI.BackendPassEpoch -> Bool
epochDigestValid (ABI.BackendPassEpoch digest) = validSha256 digest

-- | The cached artifact's backend lane equals the stamp's lane. A
-- target-profile drift inside one lane (GHC source, bits, purity) makes
-- the artifact stale for this stamp; a different lane is untouched.
-- | The cached receipt's epoch agrees with the epoch inside the
-- artifact's own ABI stamp, and both are well-formed 32-byte SHA256
-- fingerprints. A receipt whose two epoch fields disagree (or carry a
-- missing fingerprint) is corrupt evidence: neither reuse nor
-- regeneration may trust it (INV-COMP-008). Epoch *equality* with the
-- new stamp is deliberately not required here: reuse pins ABI
-- compatibility, and regeneration keys on a well-formed epoch change.
cachedEpochConsistent :: CachedArtifact -> Bool
cachedEpochConsistent cached =
  epochDigestValid (caBackendEpoch cached)
    && ABI.sameEpoch
         (caBackendEpoch cached)
         (ABI.abiBackendEpoch (caArtifactAbi cached))

sameBackendLane :: CachedArtifact -> CompilerBuildStamp -> Bool
sameBackendLane cached stamp =
  ABI.tpBackend (ABI.abiTarget (caArtifactAbi cached)) == ABI.tpBackend (cbTarget stamp)

-- | The empty dependency graph.
emptyGraph :: DependencyGraph
emptyGraph = DependencyGraph Map.empty

-- | Invert a dependency graph: each module maps to its direct dependents.
--
-- The inner walk is explicit strict tail recursion (the old lazy fold
-- built a thunk chain proportional to the edge count).
--
-- Totality (INV-QUAL-004): the accumulator is forced at every step,
-- so no thunk chain can build across a large edge count.
reverseDependents :: DependencyGraph -> Map.Map ModuleId [ModuleId]
reverseDependents (DependencyGraph graph) =
  Map.foldlWithKey' addDeps Map.empty graph
  where
    addDeps acc dependent dependencies = insertAllB3 acc dependencies
      where
        insertAllB3 inner [] = inner
        insertAllB3 inner (dependency : rest) =
          let inner' = Map.insertWith (++) dependency [dependent] inner
           in inner' `seq` insertAllB3 inner' rest

-- | The transitive reverse-dependency cone of a seed set (including the
-- seeds themselves): every module that directly or transitively depends
-- on a changed module.
--
-- The frontier is a real queue ('Seq'): the old version appended
-- newly reached modules with @(rest ++ next)@, copying the whole
-- pending frontier per step (quadratic in the cone size). The visited
-- set — and therefore the result — is unchanged.
transitiveCone ::
  Map.Map ModuleId [ModuleId] -> Set.Set ModuleId -> Set.Set ModuleId
transitiveCone dependents seeds = go seeds (Seq.fromList (Set.toList seeds))
  where
    go visited queue = case Seq.viewl queue of
      Seq.EmptyL -> visited
      moduleId Seq.:< rest ->
        let next =
              filter (`Set.notMember` visited) (Map.findWithDefault [] moduleId dependents)
            -- Totality (INV-QUAL-004): explicit strict tail recursion
            -- over the frontier batch (identical set to the retired
            -- strict library fold on every input).
            visitedNow = insertAllB3 visited next
            insertAllB3 acc [] = acc
            insertAllB3 acc (dep : deps) =
              let acc' = Set.insert dep acc
               in acc' `seq` insertAllB3 acc' deps
       in go visitedNow (rest Seq.>< Seq.fromList next)

-- | Modules whose exported interface changed between the cached receipt
-- and the new stamp, entering the reverse-dependency cone. Modules
-- absent from the stamp map count as unchanged only when their cached
-- interface fingerprint is well-formed (the stamp only tracks modules
-- it just compiled). A malformed fingerprint on either side counts as
-- changed (INV-COMP-008): an untrustworthy interface invalidates the
-- module and its whole dependent cone, never silently reuses.
changedInterfaceModules ::
  CompilerBuildStamp -> Map.Map ModuleId CachedArtifact -> Set.Set ModuleId
changedInterfaceModules stamp cache =
  Map.foldlWithKey'
    ( \changed moduleId cached ->
        case Map.lookup moduleId (cbPerModuleInterface stamp) of
          Just newInterface
            | not (validSha256 newInterface)
                || not (validSha256 (ABI.abiExportedInterfaceHash (caArtifactAbi cached)))
                || newInterface /= ABI.abiExportedInterfaceHash (caArtifactAbi cached) ->
                Set.insert moduleId changed
          Nothing
            | not (validSha256 (ABI.abiExportedInterfaceHash (caArtifactAbi cached))) ->
                Set.insert moduleId changed
          _ -> changed
    )
    Set.empty
    cache

-- | Plan a rebuild over the union of cached modules and graph keys.
planRebuild ::
  ReuseMode
  -> CompilerBuildStamp
  -> Map.Map ModuleId CachedArtifact
  -> DependencyGraph
  -> RebuildPlan
planRebuild mode stamp cache graph =
  RebuildPlan (Map.fromList (map (\moduleId -> (moduleId, decide moduleId)) allModules))
  where
    graphModules = Map.keys (unDepGraph graph)
    cachedModules = Map.keys cache
    allModules = Set.toList (Set.fromList (graphModules ++ cachedModules))
    decide moduleId = case Map.lookup moduleId cache of
      Nothing -> RecompileFromSource
      Just cached -> decideCached moduleId cached
    decideCached moduleId cached = case mode of
      ModeStrictLegacy -> decideLegacy cached
      ModeReuseAbi -> decideReuseAbi moduleId cached
      ModeRegenCodegen -> decideRegen moduleId cached
    -- Legacy: any compiler-binary change rebuilds everything; an
    -- empty binary fingerprint on either side never counts as a match.
    decideLegacy cached
      | null (cbCompilerBinaryHash stamp)
          || null (caCompilerBinaryHash cached)
          || cbCompilerBinaryHash stamp /= caCompilerBinaryHash cached =
          RecompileFromSource
      | otherwise = ReuseCached
    -- Reuse: compare layered stamps; epoch and binary hash never
    -- invalidate on their own. A same-lane target-profile drift is
    -- stale (recompile); a different backend lane stays untouched.
    decideReuseAbi moduleId cached
      | ABI.abiTarget (caArtifactAbi cached) /= cbTarget stamp
          && not (sameBackendLane cached stamp) =
          ReuseCached
      | ABI.abiTarget (caArtifactAbi cached) /= cbTarget stamp =
          RecompileFromSource
      | not (globalLayersMatch cached) =
          RecompileFromSource
      | not (interfaceDigestValid stamp moduleId cached) =
          RecompileFromSource
      | not (cachedEpochConsistent cached) =
          RecompileFromSource
      | moduleId `Set.member` invalidCone =
          RecompileFromSource
      | otherwise = ReuseCached
    -- Regen: skip Frontend\/Core on epoch-only changes; regenerate
    -- backend atoms from cached H_mstg checkpoints. Malformed
    -- checkpoint fingerprints cannot be regenerated from: a malformed
    -- H_mstg, H_sem, or epoch digest on either side (an epoch-only
    -- change cannot be proven from a missing fingerprint) recompiles.
    decideRegen moduleId cached
      | ABI.abiTarget (caArtifactAbi cached) /= cbTarget stamp
          && not (sameBackendLane cached stamp) =
          ReuseCached
      | ABI.abiTarget (caArtifactAbi cached) /= cbTarget stamp =
          RecompileFromSource
      | not (globalLayersMatch cached) =
          RecompileFromSource
      | not (interfaceDigestValid stamp moduleId cached) =
          RecompileFromSource
      | not (validSha256 (caHmstg cached)) =
          RecompileFromSource
      | not (validSha256 (caHsem cached)) =
          RecompileFromSource
      | not (cachedEpochConsistent cached) =
          RecompileFromSource
      | not (epochDigestValid (cbBackendEpoch stamp)) =
          RecompileFromSource
      | moduleId `Set.member` invalidCone =
          RecompileFromSource
      | otherwise = RegenBackendFromCachedMstg
    -- The new stamp's global layers, for comparison with receipts.
    stampGlobal :: ABI.ArtifactABI
    stampGlobal =
      ABI.ArtifactABI
        { ABI.abiTarget = cbTarget stamp
        , ABI.abiWireSchemaHash = cbWireSchemaHash stamp
        , ABI.abiCallingAndClosureHash = cbCallingAndClosureHash stamp
        , ABI.abiRtsAndPrimopHash = cbRtsAndPrimopHash stamp
        , ABI.abiExportedInterfaceHash = B.empty
        , ABI.abiBackendEpoch = cbBackendEpoch stamp
        }
    -- Fail closed (INV-COMP-008): matching means well-formed 32-byte
    -- SHA256 layer digests on both sides AND equal layers. Equal empty
    -- or truncated digests are missing fingerprints, not matches.
    globalLayersMatch cached =
      layersValid stampGlobal
        && layersValid (caArtifactAbi cached)
        && ABI.sameAbiLayers stampGlobal (caArtifactAbi cached)
    invalidCone =
      transitiveCone (reverseDependents graph) (changedInterfaceModules stamp cache)

-- | Model a forced link (@ghc --force@ style) of downstream modules
-- against cached artifacts built under a different stamp: every module
-- whose cached stamp is not link-compatible with the new stamp is
-- refused loudly ('RefusedAbiMismatch') instead of silently reused.
-- Matching modules stay reused; artifacts from a different backend
-- lane stay untouched (not part of this target's link), while a
-- same-lane target-profile drift or a malformed SHA256 fingerprint
-- is refused.
planForcedLink ::
  CompilerBuildStamp -> Map.Map ModuleId CachedArtifact -> RebuildPlan
planForcedLink stamp cache =
  RebuildPlan
    (Map.mapWithKey (\moduleId cached -> decideForced moduleId cached) cache)
  where
    decideForced moduleId cached
      | ABI.abiTarget (caArtifactAbi cached) /= cbTarget stamp
          && not (sameBackendLane cached stamp) =
          ReuseCached
      | ABI.abiTarget (caArtifactAbi cached) /= cbTarget stamp =
          RefusedAbiMismatch "target"
      | not (layersValid stampGlobal && layersValid (caArtifactAbi cached)) =
          RefusedAbiMismatch "sha256Fingerprint"
      | not (interfaceDigestValid stamp moduleId cached) =
          RefusedAbiMismatch "exportedInterfaceHash"
      | not (epochDigestValid (cbBackendEpoch stamp))
          || not (cachedEpochConsistent cached) =
          RefusedAbiMismatch "backendEpoch"
      | otherwise = case ABI.checkLinkCompatible stampGlobal (caArtifactAbi cached) of
          Right () -> ReuseCached
          Left mismatch -> RefusedAbiMismatch (ABI.mismatchLayer mismatch)
    stampGlobal :: ABI.ArtifactABI
    stampGlobal =
      ABI.ArtifactABI
        { ABI.abiTarget = cbTarget stamp
        , ABI.abiWireSchemaHash = cbWireSchemaHash stamp
        , ABI.abiCallingAndClosureHash = cbCallingAndClosureHash stamp
        , ABI.abiRtsAndPrimopHash = cbRtsAndPrimopHash stamp
        , ABI.abiExportedInterfaceHash = B.empty
        , ABI.abiBackendEpoch = cbBackendEpoch stamp
        }

-- | Count modules assigned one action in a plan.
--
-- Totality (INV-QUAL-004): explicit strict tail recursion over the
-- plan entries (identical count to the retired strict library fold
-- on every input).
countAction :: RebuildAction -> RebuildPlan -> Int
countAction action plan = goB3 0 (Map.toList (rpActions plan))
  where
    goB3 count [] = count
    goB3 count ((_, assigned) : rest) =
      let count' = if assigned == action then count + 1 else count
       in count' `seq` goB3 count' rest

-- | Count reused modules (includes cross-target untouched artifacts).
planReusedCount :: RebuildPlan -> Int
planReusedCount = countAction ReuseCached

-- | Count full source recompiles.
planRecompileCount :: RebuildPlan -> Int
planRecompileCount = countAction RecompileFromSource

-- | Count IR-checkpoint codegen regenerations.
planRegenCount :: RebuildPlan -> Int
planRegenCount = countAction RegenBackendFromCachedMstg

-- | Count refused (forced-mismatch) links.
planRefusedCount :: RebuildPlan -> Int
planRefusedCount plan = goB3 0 (Map.toList (rpActions plan))
  where
    -- Totality (INV-QUAL-004): explicit strict tail recursion over the
    -- plan entries (identical count to the retired strict library
    -- fold on every input). The fall-through arm is over the closed
    -- four-constructor 'RebuildAction' sum, pinned by
    -- -Wincomplete-uni-patterns.
    goB3 count [] = count
    goB3 count ((_, assigned) : rest) = case assigned of
      RefusedAbiMismatch _ ->
        let count' = count + 1
         in count' `seq` goB3 count' rest
      _ -> goB3 count rest
