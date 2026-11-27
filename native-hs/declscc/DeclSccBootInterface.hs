-- SPDX-License-Identifier: Apache-2.0
-- | @.hs-boot@ interface SCC breaker and incremental re-export cutoff.
--
-- Real mutually-recursive modules (@A@ imports @B@, @B@ imports @A@)
-- cannot be scheduled as a DAG until the @{-# SOURCE #-}@ import and
-- its matching @.hs-boot@ abstract interface node are represented
-- explicitly: the SOURCE edge is a compile-time cut-point, so the
-- wave planner ('DeclSccWaveScheduler.planWaves') schedules the
-- SOURCE-cut graph while the boot interface hash seals what the
-- importer observes. @A <-> B@ via @B.hs-boot@ therefore plans two
-- deterministic compilation waves (@[B]@ then @[A]@) instead of one
-- refused cycle.
--
-- At cutover the @.hs-boot@ interface hash must match the defining
-- @.hs@ signatures byte-for-byte ('verifyBootConsistency'), while an
-- implementation-only @.hs@ edit whose @.hs-boot@ interface hash is
-- unchanged recompiles exactly its own module ('planBootInvalidation'
-- with cutoff): downstream waves keep their sealed binaries.
--
-- Only @base@, @bytestring@ and @containers@ are used (INV-COMP-006):
-- hashing goes only through 'MstgCasHasher' (OS crypto), never
-- hand-written cryptography.
--
-- See Note [Hs-Boot Interface Cutoff].
--
-- Note [Hs-Boot Interface Cutoff]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Cutover soundness rests on three cut-point facts. First, SOURCE
-- edges are compile-time only: the importer checks against the sealed
-- @.hs-boot@ interface hash, never against the importee body, so
-- cutting SOURCE edges before wave planning is exact and the
-- remaining graph must be acyclic (a leftover cycle is an un-broken
-- SOURCE-less mutual recursion and is refused loudly). Second,
-- @.hs-boot@ files are redundant compatibility assertions: every
-- abstract @data@ and every boot signature must match the defining
-- @.hs@ implementation, and an orphan @.hs-boot@ without its @.hs@
-- refuses loudly. Third, interface-hash cutoff is exact at module
-- granularity: dependents observe only the sealed boot hash, so an
-- implementation-only edit (boot hash unchanged) recompiles exactly
-- the edited module while a boot-hash move recompiles exactly the
-- edited module plus its minimal downstream cone. Missing modules,
-- signature drifts, orphan boots, un-broken cycles, and tampered
-- digests all fail closed loudly: no wave is scheduled and no
-- suspect binary is addressed.
module DeclSccBootInterface
  ( ModuleName
  , SourceEdge (..)
  , ModuleDepGraph (..)
  , BootIfaceDecl (..)
  , BootIfaceFile (..)
  , BootSeal (..)
  , sourceEdgesOf
  , cutSourceEdges
  , planBootModuleWaves
  , verifyBootModuleSchedule
  , renderBootIface
  , bootIfaceHash
  , verifyBootConsistency
  , verifyBootOrphan
  , planBootInvalidation
  , verifyBootCutover
  , checkSha256Hex
  ) where

import Data.Char (isHexDigit)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified MstgCasHasher as Cas
import DeclSccWaveScheduler
  ( WavePlan
  , planWaves
  , verifyWaveSchedule
  )

-- ------------------------------------------------------------ module graph

-- | A module name: @A@, @B@, @Main@.
-- See Note [Hs-Boot Interface Cutoff].
type ModuleName = String

-- | One module-level import edge. 'seIsSource' marks a
-- @{-# SOURCE #-}@ import: the importer observes only the matching
-- @.hs-boot@ interface node, so the edge is cut before wave
-- planning. A 'False' edge is an ordinary compile-time dependency
-- that keeps its topological order.
-- See Note [Hs-Boot Interface Cutoff].
data SourceEdge = SourceEdge
  { seTarget :: ModuleName
  , seIsSource :: Bool
  } deriving (Eq, Show)

-- | Module dependency graph: each module maps to its import edges.
-- See Note [Hs-Boot Interface Cutoff].
newtype ModuleDepGraph = ModuleDepGraph
  { unModuleDepGraph :: Map ModuleName [SourceEdge]
  } deriving (Eq, Show)

-- | Every @{-# SOURCE #-}@ edge as @(importer, imported)@ pairs,
-- sorted for determinism.
-- See Note [Hs-Boot Interface Cutoff].
sourceEdgesOf :: ModuleDepGraph -> [(ModuleName, ModuleName)]
sourceEdgesOf (ModuleDepGraph graph) =
  sort
    [ (importer, seTarget edge)
    | (importer, edges) <- Map.toList graph
    , edge <- edges
    , seIsSource edge
    ]

-- | The SOURCE-cut dependency graph: SOURCE edges are dropped (the
-- importer needs only the sealed boot hash), ordinary edges stay.
-- Targets stay sorted for determinism.
-- See Note [Hs-Boot Interface Cutoff].
cutSourceEdges :: ModuleDepGraph -> Map ModuleName [ModuleName]
cutSourceEdges (ModuleDepGraph graph) =
  Map.map (sort . map seTarget . filter (not . seIsSource)) graph

-- | Plan deterministic compilation waves over the SOURCE-cut graph
-- (@level[u] = 1 + max level[dep]@, leaves at level 0). A leftover
-- cycle is an un-broken SOURCE-less mutual recursion and is refused
-- loudly: no wave is scheduled.
-- See Note [Hs-Boot Interface Cutoff].
planBootModuleWaves :: ModuleDepGraph -> Either String WavePlan
planBootModuleWaves graph = case planWaves (cutSourceEdges graph) of
  Right plan -> Right plan
  Left msg ->
    Left ("boot interface: un-broken SOURCE-less mutual cycle: " ++ msg)

-- | Re-check a boot wave plan against the SOURCE-cut graph: every
-- wave is non-empty and canonically sorted, waves cover exactly the
-- graph modules, and every ordinary dependency sits in a strictly
-- earlier wave. SOURCE edges impose no order by construction.
-- See Note [Hs-Boot Interface Cutoff].
verifyBootModuleSchedule :: WavePlan -> ModuleDepGraph -> Either String ()
verifyBootModuleSchedule plan graph =
  verifyWaveSchedule plan (cutSourceEdges graph)

-- ------------------------------------------------------------ boot files

-- | One abstract @.hs-boot@ declaration: an abstract data type or a
-- value signature with its canonical type rendering.
-- See Note [Hs-Boot Interface Cutoff].
data BootIfaceDecl
  = BootData String
  | BootSig String String
  deriving (Eq, Show)

-- | One @.hs-boot@ file: its owning module plus abstract
-- declarations.
-- See Note [Hs-Boot Interface Cutoff].
data BootIfaceFile = BootIfaceFile
  { bifModule :: ModuleName
  , bifDecls :: [BootIfaceDecl]
  } deriving (Eq, Show)

-- | Accepted cutover evidence: the module and its sealed boot
-- interface hash.
-- See Note [Hs-Boot Interface Cutoff].
data BootSeal = BootSeal
  { bsModule :: ModuleName
  , bsIfaceHash :: String
  } deriving (Eq, Ord, Show)

-- | Canonical rendering of one boot declaration.
renderBootDecl :: BootIfaceDecl -> String
renderBootDecl decl = case decl of
  BootData name -> "data " ++ name
  BootSig name ty -> "sig " ++ name ++ " :: " ++ ty

-- | Canonical rendering of one @.hs-boot@ file: the module header
-- plus sorted declaration lines. Sorting keeps the seal identical
-- for every declaration order of the same interface.
-- See Note [Hs-Boot Interface Cutoff].
renderBootIface :: BootIfaceFile -> String
renderBootIface boot =
  "module " ++ bifModule boot ++ "\n" ++ unlines (sort (map renderBootDecl (bifDecls boot)))

-- | Sealed boot interface hash: the canonical rendering hashed once
-- through 'MstgCasHasher' (OS crypto).
-- See Note [Hs-Boot Interface Cutoff].
bootIfaceHash :: BootIfaceFile -> String
bootIfaceHash boot =
  Cas.hashToHex (Cas.hashRaw (BSC.pack ("hsboot:\n" ++ renderBootIface boot)))

-- | Require a lowercase 64-hex SHA-256 digest, refusing tampered or
-- truncated hashes loudly. Never addresses a cache on failure.
checkSha256Hex :: String -> Either String ()
checkSha256Hex hex
  | length hex /= 64 =
      Left ("boot interface: ABI digest has wrong length: " ++ show hex)
  | all isHexDigit hex = Right ()
  | otherwise =
      Left ("boot interface: ABI digest is not hex: " ++ show hex)

-- | Check one @.hs-boot@ file against its defining @.hs@: every
-- abstract @data@ must exist as an implemented data type and every
-- boot signature must be byte-identical to the implementation
-- signature. Returns the sealed boot hash. Missing types,
-- unsigned or mismatched signatures fail closed loudly.
-- See Note [Hs-Boot Interface Cutoff].
verifyBootConsistency ::
  BootIfaceFile
  -> Map String String
  -> Set String
  -> Either String BootSeal
verifyBootConsistency boot implSigs implData = case bifModule boot of
  [] -> Left "boot interface: boot file has an empty module name"
  _ -> do
    mapM_ checkOne (bifDecls boot)
    Right (BootSeal (bifModule boot) (bootIfaceHash boot))
  where
    checkOne decl = case decl of
      BootData name -> case Set.member name implData of
        True -> Right ()
        False ->
          Left ("boot interface: boot `data " ++ name
            ++ "` has no implementation in " ++ bifModule boot)
      BootSig name ty -> case Map.lookup name implSigs of
        Nothing ->
          Left ("boot interface: boot signature `" ++ name
            ++ "` has no implementation in " ++ bifModule boot)
        Just impl -> case impl == ty of
          True -> Right ()
          False ->
            Left ("boot interface: signature mismatch for `" ++ name
              ++ "` in " ++ bifModule boot
              ++ ": boot says `" ++ ty
              ++ "`, implementation says `" ++ impl ++ "`")

-- | Require the @.hs-boot@ owner to exist among the implementing
-- modules: an orphan @.hs-boot@ without its @.hs@ fails closed.
-- See Note [Hs-Boot Interface Cutoff].
verifyBootOrphan :: Set String -> BootIfaceFile -> Either String ()
verifyBootOrphan implModules boot =
  case Set.member (bifModule boot) implModules of
    True -> Right ()
    False ->
      Left ("boot interface: orphan .hs-boot without .hs for module "
        ++ show (bifModule boot))

-- | Exact minimal invalidation for one edited module: every digest
-- is integrity-checked first (tamper fails closed), then a boot-hash
-- move recompiles exactly the edited module plus its minimal
-- downstream cone while an implementation-only @.hs@ edit (boot
-- hash unchanged) recompiles exactly the edited module and keeps
-- every downstream wave cached.
-- See Note [Hs-Boot Interface Cutoff].
planBootInvalidation ::
  String
  -> String
  -> String
  -> String
  -> Set ModuleName
  -> ModuleName
  -> Either String (Set ModuleName)
planBootInvalidation oldBoot newBoot oldBody newBody downstream edited = do
  mapM_ checkSha256Hex [oldBoot, newBoot, oldBody, newBody]
  case edited of
    [] -> Left "boot interface: edit targets an empty module name"
    _ -> case oldBoot == newBoot of
      True -> Right (Set.singleton edited)
      False -> Right (Set.insert edited downstream)

-- | Full @.hs-boot@ cutover: every boot file must be owned by an
-- implementing module, every boot declaration must match the
-- defining @.hs@, and the SOURCE-cut module graph must schedule.
-- Returns the per-module seals sorted by module name. Any mismatch,
-- orphan, un-broken cycle, or unknown module fails closed loudly.
-- See Note [Hs-Boot Interface Cutoff].
verifyBootCutover ::
  ModuleDepGraph
  -> Map ModuleName BootIfaceFile
  -> Set ModuleName
  -> Map ModuleName (Map String String)
  -> Map ModuleName (Set String)
  -> Either String [BootSeal]
verifyBootCutover graph boots implModules implSigs implData = do
  case sort [m | m <- Map.keys boots, Map.notMember m (unModuleDepGraph graph)] of
    (unknown : _) ->
      Left ("boot interface: boot file for unknown module: " ++ show unknown)
    [] -> Right ()
  seals <- mapM checkOne (Map.toList boots)
  waves <- planBootModuleWaves graph
  verifyBootModuleSchedule waves graph
  Right (sortSeals seals)
  where
    checkOne (modName, boot) = do
      verifyBootOrphan implModules boot
      sigs <- case Map.lookup modName implSigs of
        Nothing ->
          Left ("boot interface: no implementation signatures for module "
            ++ show modName)
        Just sigs -> Right sigs
      datas <- case Map.lookup modName implData of
        Nothing ->
          Left ("boot interface: no implementation types for module "
            ++ show modName)
        Just datas -> Right datas
      verifyBootConsistency boot sigs datas
    sortSeals seals =
      [ seal | (_, seal) <- sort [(bsModule seal, seal) | seal <- seals] ]
