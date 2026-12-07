-- SPDX-License-Identifier: Apache-2.0
-- | Fine-grained declaration-SCC incremental ABI hashing with cutoff
-- propagation across multi-module units.
--
-- The SCC-level CAS ('DeclSccAbiCasStore.planUnitReuse') invalidates the
-- whole downstream cone of ANY changed SCC: a comment-only-adjacent
-- body tweak to one leaf recompiles every transitive dependent. This
-- module refines that to declaration granularity with an interface
-- cutoff, so real GHC 9.14-parsed multi-module units rebuild minimally:
--
-- * every declaration carries a split ABI record: an interface hash
--   (occurrence name plus explicit top-level signature) and a body hash
--   (occurrence name plus canonical body encoding);
-- * a body-only edit ('EditBodyOnly') recompiles exactly its own SCC
--   and keeps every dependent cached ('ReuseCutoff'): callers observe
--   only the callee interface, which did not move;
-- * a signature, type, class, instance, splice, add, remove, or
--   export-list edit ('EditInterface') invalidates exactly its minimal
--   transitive declaration cone ('transitiveCone' over the SCC call
--   graph), nothing else.
--
-- Hashing goes only through 'MstgCasHasher' (OS crypto) and reuses the
-- exact 'DeclSccToMstg' canonical renderers, so split hashes agree
-- byte-for-byte with the SCC-level @H_sem@ they refine. No Python, no
-- shell-outs, only @base@, @bytestring@ and @containers@.
--
-- The cutoff core ('planGranularCutoff', 'planGranularCutoffExports') is
-- deliberately target-blind: it answers which SCCs the *source* edits
-- touch. Under INV-COMP-008 an early-cutoff key is only sound when it
-- also covers the build stamp, so 'planGranularCutoffForBuild'
-- requalifies the cutoff against the cached and current
-- 'ArtifactABI' stamps (target identity, global ABI layers, and the
-- epoch policy) before any binary is trusted.
-- See Note [Qualified Cutoff Stamp].
--
-- Note [Granular Decl-SCC Cutoff]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Cutoff soundness rests on the typecheck cut-point invariant
-- ('DeclSccGraph.valueGraphCut'): callers of an explicitly-signed
-- callee check against the sealed signature alone, never against the
-- callee right-hand side. A body-only edit therefore cannot change any
-- dependent's checking or lowering input, and reusing the dependent's
-- cached binary is exact rather than approximate. Interface edits
-- (signature, type\/class\/instance, splice, add\/remove, export-list)
-- change exactly what the sealed environment publishes, so the whole
-- transitive cone must go: 'planGranularCutoff' seeds
-- 'AbiReusePlanner.transitiveCone' with precisely the interface-touched
-- SCCs. Coarse invalidation ('DeclSccAbiCasStore.downstreamCone' seeded
-- by every content change) stays the conservative differential oracle:
-- the granular recompile set must equal the coarse cone on
-- interface-only edits and be a strict subset on body-only edits.
module DeclSccGranularCutoff
  ( DeclEdit (..)
  , SccEditClass (..)
  , DeclAbiRecord (..)
  , GranularAction (..)
  , GranularPlan (..)
  , declIfaceHash
  , declBodyHash
  , unitDeclAbi
  , classifyDeclEdit
  , sccEditClass
  , planGranularCutoff
  , planGranularCutoffExports
  , cutoffRequiresFullRecompile
  , planGranularCutoffForBuild
  , exportRemovedSeeds
  , granularRecompileSet
  , granularReuseSet
  , countGranularRecompile
  , countGranularReuse
  , checkSha256Hex
  , verifyGranularRecord
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified AbiReusePlanner as Planner
import qualified ArtifactAbi as ABI
import DeclSccGraph (declSccLabelOf, sccCallGraph, sccsOf)
import DeclSccToMstg (renderRExpr, renderTy)
import SurfaceSyntax (ExportSpec (..), Module (..))
import UnitSymbolResolver (QName, ResVal (..), ResolvedUnit (..), qnameOcc)
import qualified MstgCasHasher as Cas

-- ------------------------------------------------------------ edit classes

-- | One declaration's change between two unit snapshots. Ordering
-- matters: an interface move shadows a simultaneous body move.
data DeclEdit
  = EditUnchanged
  | EditBodyOnly
  | EditInterface
  | EditAdded
  | EditRemoved
  deriving (Eq, Show)

-- | One SCC's aggregate change: any interface-touched member escalates
-- the whole SCC to 'SccInterface' (one escalation poisons the SCC).
data SccEditClass
  = SccUnchanged
  | SccBodyOnly
  | SccInterface
  deriving (Eq, Show)

-- | Per-declaration split ABI record: the occurrence plus the interface
-- hash (name + signature) and the body hash (name + canonical body).
-- Both hashes are lowercase hex SHA-256 over the exact canonical
-- encodings 'DeclSccToMstg' uses for @H_sem@.
data DeclAbiRecord = DeclAbiRecord
  { darOcc :: String
  , darIface :: String
  , darBody :: String
  } deriving (Eq, Show)

-- | Per-SCC rebuild decision under cutoff propagation: body-only
-- dependents of a body-only edit stay cached ('ReuseCutoff'), while
-- interface-cone members recompile from source.
data GranularAction
  = ReuseCutoff
  | RecompileScc
  deriving (Eq, Show)

-- | Rebuild plan for one unit snapshot pair, keyed by SCC label.
newtype GranularPlan = GranularPlan
  { unGranularPlan :: Map String GranularAction
  } deriving (Eq, Show)

-- ------------------------------------------------------------ split hashes

-- | Interface hash of one declaration: occurrence name plus the
-- canonical rendering of its explicit top-level signature
-- (@\<nosig\>@ when unsigned). Callers check against this alone.
declIfaceHash :: ResolvedUnit -> QName -> String
declIfaceHash ru q =
  Cas.hashToHex (Cas.hashRaw (BSC.pack (qnameOcc q ++ ":" ++ sigPart)))
  where
    sigPart = case Map.lookup q (ruValues ru) of
      Nothing -> "<missing>"
      Just rv -> case rvSig rv of
        Nothing -> "<nosig>"
        Just ty -> renderTy ty

-- | Body hash of one declaration: occurrence name plus the canonical
-- body encoding with every reference named by occurrence only (stable
-- across SCC merges, file splits, and declaration reorderings).
declBodyHash :: ResolvedUnit -> QName -> String
declBodyHash ru q =
  Cas.hashToHex (Cas.hashRaw (BSC.pack (qnameOcc q ++ "=" ++ bodyPart)))
  where
    bodyPart = case Map.lookup q (ruValues ru) of
      Nothing -> "<missing>"
      Just rv -> renderRExpr Set.empty Map.empty (rvBody rv)

-- | Split ABI records for every resolved value declaration, keyed by
-- qualified name.
unitDeclAbi :: ResolvedUnit -> Map QName DeclAbiRecord
unitDeclAbi ru =
  Map.fromList
    [ (q, DeclAbiRecord (qnameOcc q) (declIfaceHash ru q) (declBodyHash ru q))
    | q <- Map.keys (ruValues ru)
    ]

-- ------------------------------------------------------------ classification

-- | Classify one declaration's change from its old and new ABI
-- records. Manifest arguments (@Nothing@) mean absent in that
-- snapshot. An interface move shadows a simultaneous body move.
classifyDeclEdit :: Maybe DeclAbiRecord -> Maybe DeclAbiRecord -> DeclEdit
classifyDeclEdit oldRec newRec = case (oldRec, newRec) of
  (Nothing, Nothing) -> EditUnchanged
  (Nothing, Just _) -> EditAdded
  (Just _, Nothing) -> EditRemoved
  (Just o, Just n)
    | darIface o /= darIface n -> EditInterface
    | darBody o /= darBody n -> EditBodyOnly
    | otherwise -> EditUnchanged

-- | Aggregate member edits to one SCC class: any interface-class
-- member (interface edit, add, or remove) escalates the SCC.
sccEditClass :: [DeclEdit] -> SccEditClass
sccEditClass edits
  | any isInterface edits = SccInterface
  | any (== EditBodyOnly) edits = SccBodyOnly
  | otherwise = SccUnchanged
  where
    isInterface EditInterface = True
    isInterface EditAdded = True
    isInterface EditRemoved = True
    isInterface EditUnchanged = False
    isInterface EditBodyOnly = False

-- ------------------------------------------------------------ cutoff plan

-- | Cutoff propagation plan for one snapshot pair over the full-graph
-- value SCCs: body-only SCCs recompile alone while their dependents
-- reuse ('ReuseCutoff'); interface-touched SCCs invalidate exactly
-- their minimal transitive cone. Every other SCC reuses.
-- Target-blind source analysis: qualify with 'planGranularCutoffForBuild'
-- before trusting cached binaries.
-- See Note [Qualified Cutoff Stamp].
planGranularCutoff ::
  Map QName [QName]
  -> Map QName DeclAbiRecord
  -> Map QName DeclAbiRecord
  -> GranularPlan
planGranularCutoff graph oldAbi newAbi =
  GranularPlan (Map.fromList [(key, decide key) | key <- Map.keys keyed])
  where
    sccs = sccsOf graph
    keyed :: Map String [QName]
    keyed = Map.fromList [(declSccLabelOf members, members) | members <- sccs]
    classOf :: [QName] -> SccEditClass
    classOf members =
      sccEditClass
        [ classifyDeclEdit (Map.lookup q oldAbi) (Map.lookup q newAbi)
        | q <- members
        ]
    ifaceSeeds :: Set String
    ifaceSeeds =
      Set.fromList [key | (key, members) <- Map.toList keyed
                        , classOf members == SccInterface]
    bodyOnly :: Set String
    bodyOnly =
      Set.fromList [key | (key, members) <- Map.toList keyed
                        , classOf members == SccBodyOnly]
    cone :: Set String
    cone =
      Planner.transitiveCone
        (Planner.reverseDependents
          (Planner.DependencyGraph (sccCallGraph graph)))
        ifaceSeeds
    recompile :: Set String
    recompile = Set.union cone bodyOnly
    decide key
      | key `Set.member` recompile = RecompileScc
      | otherwise = ReuseCutoff

-- | Exported occurrence names of one module's explicit export list.
-- @Nothing@ (export-everything) constrains nothing; re-exported
-- modules ('XMod') contribute no occurrence of their own. Local
-- projection of 'GhcParserExtractor.moduleExportNames', kept here so
-- the cutoff core stays free of the GHC API package.
exportOccs :: Maybe [ExportSpec] -> [String]
exportOccs specs = case specs of
  Nothing -> []
  Just ss -> concatMap one ss
  where
    one spec = case spec of
      XVar v -> [v]
      XData t mcs -> t : concat mcs
      XMod _ -> []

-- | SCC labels owning declarations dropped from their module's
-- explicit export list between two snapshots. Modules pair by name;
-- wholly added or removed modules need no seed here because every
-- one of their declarations already classifies as 'EditAdded' or
-- 'EditRemoved' (interface) through the record diff. An export-list
-- removal hides the declaration from importers exactly like a
-- signature deletion, so each owning SCC seeds the invalidation cone.
exportRemovedSeeds :: [Module] -> [Module] -> Map String [QName] -> Set String
exportRemovedSeeds oldMods newMods membersByKey =
  Set.fromList (concatMap owners removed)
  where
    oldExp = Map.fromList [(modName m, exportOccs (modExports m)) | m <- oldMods]
    newExp = Map.fromList [(modName m, modExports m) | m <- newMods]
    removed =
      [ (mo, occ)
      | (mo, occs) <- Map.toList oldExp
      , occ <- occs
      , case Map.lookup mo newExp of
          Nothing -> False
          Just Nothing -> False
          Just (Just specs) -> occ `notElem` exportOccs (Just specs)
      ]
    -- See Note [B3 DeclSCC Perf] in 'DeclSccGraph': one member-key
    -- index, consulted per removed export, instead of one full
    -- member-list scan per removed export.
    memberKeyIx = Map.fromList
      [(member, key) | (key, members) <- Map.toList membersByKey, member <- members]
    owners (mo, occ) = case Map.lookup (mo, occ) memberKeyIx of
      Just key -> [key]
      Nothing -> []

-- | Cutoff plan with export-list awareness: export removals seed the
-- invalidation cone alongside interface-touched SCCs. Body-only edits
-- still cut off at their own SCC even when an unrelated export list
-- elsewhere is untouched.
planGranularCutoffExports ::
  Map QName [QName]
  -> Map QName DeclAbiRecord
  -> Map QName DeclAbiRecord
  -> [Module]
  -> [Module]
  -> GranularPlan
planGranularCutoffExports graph oldAbi newAbi oldMods newMods =
  GranularPlan (Map.fromList [(key, decide key) | key <- Map.keys keyed])
  where
    sccs = sccsOf graph
    keyed :: Map String [QName]
    keyed = Map.fromList [(declSccLabelOf members, members) | members <- sccs]
    classOf :: [QName] -> SccEditClass
    classOf members =
      sccEditClass
        [ classifyDeclEdit (Map.lookup q oldAbi) (Map.lookup q newAbi)
        | q <- members
        ]
    ifaceSeeds :: Set String
    ifaceSeeds =
      Set.fromList [key | (key, members) <- Map.toList keyed
                        , classOf members == SccInterface]
    seeds = Set.union ifaceSeeds (exportRemovedSeeds oldMods newMods keyed)
    cone :: Set String
    cone =
      Planner.transitiveCone
        (Planner.reverseDependents
          (Planner.DependencyGraph (sccCallGraph graph)))
        seeds
    bodyOnly :: Set String
    bodyOnly =
      Set.fromList [key | (key, members) <- Map.toList keyed
                        , classOf members == SccBodyOnly]
    recompile = Set.union cone bodyOnly
    decide key
      | key `Set.member` recompile = RecompileScc
      | otherwise = ReuseCutoff

-- Note [Qualified Cutoff Stamp]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An early-cutoff decision ('ReuseCutoff') trusts a cached binary, so
-- the cutoff key must cover everything the binary depends on
-- (INV-COMP-008): the declaration hashes alone are not enough. A body
-- edit that keeps every interface hash identical still needs a full
-- rebuild when the build stamp moved underneath it:
--
-- * a different target ('ArtifactAbi.abiTarget': GHC source profile,
--   backend lane, word width, purity) addresses a different binary
--   family, exactly like 'DeclSccAbiCasStore.entryMatchesKey';
-- * a different wire, calling\/closure, or RTS layer changes what the
--   cached bytes mean ('ArtifactAbi.sameAbiLayers');
-- * a different per-SCC exported interface changes the sealed
--   environment the binary was checked against;
-- * a different 'ArtifactAbi.abiBackendEpoch' under
--   'AbiReusePlanner.ModeRegenCodegen' means the optimizer pass
--   configuration moved: the store regenerates backends from cached
--   IR, but 'GranularAction' cannot express regeneration, so the
--   qualified cutoff conservatively escalates to 'RecompileScc'
--   (sound, never a silent stale reuse). Under
--   'AbiReusePlanner.ModeReuseAbi' an epoch-only drift keeps the
--   cutoff plan, mirroring 'DeclSccAbiCasStore.planUnitReuse' (zero
--   re-emits across ABI-preserving optimizer tweaks).
--
-- 'cutoffRequiresFullRecompile' is the predicate;
-- 'planGranularCutoffForBuild' applies it and otherwise delegates to
-- the export-aware cutoff. The target-blind core is kept unchanged so
-- existing source-only analyses keep compiling.
-- See Note [Granular Decl-SCC Cutoff].

-- | INV-COMP-008 requalification predicate: 'True' when the cached
-- stamp and the current stamp differ in anything a cached binary
-- depends on (target identity, global ABI layers, per-SCC exported
-- interface, or a regen-mode epoch drift), so the early cutoff must
-- not reuse anything. 'False' keeps the declaration-level cutoff.
-- See Note [Qualified Cutoff Stamp].
cutoffRequiresFullRecompile
  :: Planner.ReuseMode
  -> ABI.TargetProfileId -> ABI.ArtifactABI
  -> ABI.TargetProfileId -> ABI.ArtifactABI
  -> Bool
cutoffRequiresFullRecompile mode cachedTarget cachedAbi currentTarget currentAbi
  | cachedTarget /= currentTarget = True
  | not (ABI.sameAbiLayers currentAbi cachedAbi) = True
  | ABI.abiExportedInterfaceHash cachedAbi
      /= ABI.abiExportedInterfaceHash currentAbi = True
  | mode == Planner.ModeRegenCodegen
      && ABI.abiBackendEpoch cachedAbi /= ABI.abiBackendEpoch currentAbi = True
  | otherwise = False

-- | Stamp-qualified cutoff plan: a moved build stamp recompiles every
-- SCC from source (matching the store's full-cone invalidation on an
-- ABI mismatch); an unchanged stamp delegates to the export-aware
-- declaration cutoff. The returned plan is keyed by the same SCC
-- labels as 'planGranularCutoffExports'.
-- See Note [Qualified Cutoff Stamp].
planGranularCutoffForBuild
  :: Planner.ReuseMode
  -> ABI.TargetProfileId -> ABI.ArtifactABI
  -> ABI.TargetProfileId -> ABI.ArtifactABI
  -> Map QName [QName]
  -> Map QName DeclAbiRecord -> Map QName DeclAbiRecord
  -> [Module] -> [Module]
  -> GranularPlan
planGranularCutoffForBuild mode cachedTarget cachedAbi currentTarget currentAbi
    graph oldAbi newAbi oldMods newMods
  | cutoffRequiresFullRecompile mode cachedTarget cachedAbi currentTarget currentAbi =
      GranularPlan (Map.fromList [(key, RecompileScc) | key <- Map.keys keyed])
  | otherwise = planGranularCutoffExports graph oldAbi newAbi oldMods newMods
  where
    keyed :: Map String [QName]
    keyed = Map.fromList [(declSccLabelOf members, members) | members <- sccsOf graph]

-- | SCC labels the plan recompiles from source.
granularRecompileSet :: GranularPlan -> Set String
granularRecompileSet (GranularPlan actions) =
  Set.fromList [key | (key, RecompileScc) <- Map.toList actions]

-- | SCC labels the plan keeps cached under the cutoff.
granularReuseSet :: GranularPlan -> Set String
granularReuseSet (GranularPlan actions) =
  Set.fromList [key | (key, ReuseCutoff) <- Map.toList actions]

-- | Count planned source recompiles.
countGranularRecompile :: GranularPlan -> Int
countGranularRecompile plan = Set.size (granularRecompileSet plan)

-- | Count planned cutoff reuses.
countGranularReuse :: GranularPlan -> Int
countGranularReuse plan = Set.size (granularReuseSet plan)

-- ------------------------------------------------------------ fail-closed checks

-- | Require a lowercase 64-hex SHA-256 digest, refusing tampered or
-- truncated hashes loudly. Never addresses a cache on failure.
-- 'MstgCasHasher.hashToHex' only ever emits lowercase, so an uppercase
-- smuggled digest is non-canonical input and fails closed here.
checkSha256Hex :: String -> Either String ()
checkSha256Hex hex
  | length hex /= 64 = Left ("granular ABI hash has wrong length: " ++ show hex)
  | all isLowerHex hex = Right ()
  | otherwise = Left ("granular ABI hash is not lowercase hex: " ++ show hex)
  where
    isLowerHex :: Char -> Bool
    isLowerHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Require a split ABI record to be well-formed: non-empty occurrence
-- plus two intact SHA-256 hex digests. Fails closed on any tamper.
verifyGranularRecord :: DeclAbiRecord -> Either String ()
verifyGranularRecord rec = do
  case darOcc rec of
    [] -> Left "granular ABI record has an empty occurrence name"
    _ -> Right ()
  checkSha256Hex (darIface rec)
  checkSha256Hex (darBody rec)
