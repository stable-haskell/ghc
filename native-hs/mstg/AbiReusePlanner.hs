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
  ) where

import qualified ArtifactAbi as ABI
import qualified Data.ByteString as B
import qualified Data.Foldable as Foldable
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

-- | The empty dependency graph.
emptyGraph :: DependencyGraph
emptyGraph = DependencyGraph Map.empty

-- | Invert a dependency graph: each module maps to its direct dependents.
--
-- The inner fold is strict ('foldl''): the old lazy fold built a
-- thunk chain proportional to the edge count.
reverseDependents :: DependencyGraph -> Map.Map ModuleId [ModuleId]
reverseDependents (DependencyGraph graph) =
  Map.foldlWithKey'
    ( \acc dependent dependencies ->
        Foldable.foldl'
          ( \inner dependency ->
              Map.insertWith (++) dependency [dependent] inner
          )
          acc
          dependencies
    )
    Map.empty
    graph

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
            visitedNow = Foldable.foldl' (flip Set.insert) visited next
       in go visitedNow (rest Seq.>< Seq.fromList next)

-- | Modules whose exported interface changed between the cached receipt
-- and the new stamp. Modules absent from the stamp map count as
-- unchanged (the stamp only tracks modules it just compiled).
changedInterfaceModules ::
  CompilerBuildStamp -> Map.Map ModuleId CachedArtifact -> Set.Set ModuleId
changedInterfaceModules stamp cache =
  Map.foldlWithKey'
    ( \changed moduleId cached ->
        case Map.lookup moduleId (cbPerModuleInterface stamp) of
          Just newInterface
            | newInterface /= ABI.abiExportedInterfaceHash (caArtifactAbi cached) ->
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
    -- Legacy: any compiler-binary change rebuilds everything.
    decideLegacy cached
      | cbCompilerBinaryHash stamp /= caCompilerBinaryHash cached =
          RecompileFromSource
      | otherwise = ReuseCached
    -- Reuse: compare layered stamps; epoch and binary hash never
    -- invalidate on their own.
    decideReuseAbi moduleId cached
      | ABI.abiTarget (caArtifactAbi cached) /= cbTarget stamp =
          ReuseCached
      | not (globalLayersMatch cached) =
          RecompileFromSource
      | moduleId `Set.member` invalidCone =
          RecompileFromSource
      | otherwise = ReuseCached
    -- Regen: skip Frontend\/Core on epoch-only changes; regenerate
    -- backend atoms from cached H_mstg checkpoints.
    decideRegen moduleId cached
      | ABI.abiTarget (caArtifactAbi cached) /= cbTarget stamp =
          ReuseCached
      | not (globalLayersMatch cached) =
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
    globalLayersMatch cached = ABI.sameAbiLayers stampGlobal (caArtifactAbi cached)
    invalidCone =
      transitiveCone (reverseDependents graph) (changedInterfaceModules stamp cache)

-- | Model a forced link (@ghc --force@ style) of downstream modules
-- against cached artifacts built under a different stamp: every module
-- whose cached stamp is not link-compatible with the new stamp is
-- refused loudly ('RefusedAbiMismatch') instead of silently reused.
-- Matching modules (including cross-target ones) stay reused.
planForcedLink ::
  CompilerBuildStamp -> Map.Map ModuleId CachedArtifact -> RebuildPlan
planForcedLink stamp cache =
  RebuildPlan
    ( Map.mapWithKey
        ( \_ cached ->
            if ABI.abiTarget (caArtifactAbi cached) /= cbTarget stamp
              then ReuseCached
              else case ABI.checkLinkCompatible stampGlobal (caArtifactAbi cached) of
                Right () -> ReuseCached
                Left mismatch -> RefusedAbiMismatch (ABI.mismatchLayer mismatch)
        )
        cache
    )
  where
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
countAction :: RebuildAction -> RebuildPlan -> Int
countAction action plan =
  Map.foldl' (\count assigned -> if assigned == action then count + 1 else count) 0 (rpActions plan)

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
planRefusedCount plan =
  Map.foldl'
    ( \count assigned -> case assigned of
        RefusedAbiMismatch _ -> count + 1
        _ -> count
    )
    0
    (rpActions plan)
