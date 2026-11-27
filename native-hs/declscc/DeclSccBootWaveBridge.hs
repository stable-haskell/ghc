-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic 207-node boot wave planner and parallel compilation
-- cut-over bridge over 'DeclSccGranularCutoff' and
-- 'DeclSccWaveScheduler'.
--
-- The bridge owns a fixed 207-node single-declaration SCC corpus shaped
-- like the real boot slice ('CasBoot207' qualifies 207 real @.hs@
-- modules; this bridge mirrors that scale with twelve layered packages
-- plus three roots): twelve packages of seventeen declarations in two
-- interleaved strands plus @Main.main@, @Main.test@ and @Main.entry@.
-- Every node carries a split ABI record ('DeclAbiRecord') classified by
-- 'classifyDeclEdit' and aggregated by 'sccEditClass', waves come from
-- 'planWaves', invalidation cones come from
-- 'AbiReusePlanner.transitiveCone', and cross-package re-exports seal
-- through 'resolveReexportChain' with the body-pull set checked by
-- 'verifyCrossUnitDeps'. Waves are the canonical levels
-- (@level[u] = 1 + max level[dep]@, leaves at level 0).
--
-- Only @base@, @bytestring@ and @containers@ are used (INV-COMP-006):
-- hashing goes only through 'MstgCasHasher' (OS crypto), never
-- hand-written cryptography.
--
-- See Note [Boot-207 Wave Cut-Over].
--
-- Note [Boot-207 Wave Cut-Over]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Cut-over soundness rests on three independent agreements. First, the
-- parallel lowering path ('lowerWaveParallel') renders every wave
-- canonically (sorted members) and concatenates waves in barrier order,
-- so it agrees byte-for-byte with the single-pass sequential ground
-- truth ('renderBootBlob') for every schedule that groups the canonical
-- waves; a regrouped schedule, an inverted wave order, and a missing or
-- tampered ABI hash each fail closed loudly before any byte is
-- addressed. Second, invalidation is exact at declaration granularity:
-- a body-only edit recompiles exactly its own single-declaration SCC
-- while an interface edit recompiles exactly its minimal transitive
-- cone, so the parallel wave barriers never seal a stale dependent.
-- Third, cross-package re-exports stay signature-transparent: the
-- sealed interface hash is preserved along the whole chain, and the
-- body-pull set is exactly the directly referenced SCCs. A cyclic
-- label graph, an unknown dependency target, a missing ABI record, and
-- any receipt tamper fail closed loudly: no wave is scheduled and no
-- suspect byte is addressed.
module DeclSccBootWaveBridge
  ( BootEditKind (..)
  , BootCutoverReport (..)
  , bootPackageCount
  , bootDeclsPerPackage
  , bootRootLabels
  , bootNodeCount
  , bootNodeLabel
  , bootGraph207
  , bootAbiRecords207
  , bootAbiHashes207
  , planBootWaves
  , applyBootEdit
  , planBootInvalidation
  , renderBootBlob
  , lowerWaveParallel
  , verifyBootCutover
  , bootReexportChain
  , bootReexportExpected
  , bootReexportDirect
  , verifyBootReexports
  , bootPkgCasDescs207
  , bootPkgCasExports207
  , bootPkgCasSeals207
  , verifyBootPkgCasCutover
  ) where

import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified AbiReusePlanner as Planner
import qualified MstgCasHasher as Cas
import DeclSccPkgCasHandoff
  ( PkgCasHandoffReport
  , SccIfaceDesc
  , bootSccDesc
  , sealModuleBoot
  , splitModuleOcc
  , verifyPkgCasCutover
  )
import DeclSccBootInterface (BootSeal (..))
import DeclSccGranularCutoff
  ( DeclAbiRecord (..)
  , SccEditClass (..)
  , classifyDeclEdit
  , sccEditClass
  )
import DeclSccWaveScheduler
  ( CrossUnitReceipt (..)
  , WavePlan (..)
  , planWaves
  , receiptKey
  , resolveReexportChain
  , verifyCrossUnitDeps
  , verifyDeterministicDigest
  , verifyReceiptHex
  , verifyWaveSchedule
  , waveCount
  , waveDigestOf
  , waveLevels
  )

-- ------------------------------------------------------------ corpus shape

-- | One body-only or interface edit applied to a single declaration.
-- See Note [Boot-207 Wave Cut-Over].
data BootEditKind
  = BootBodyEdit
  | BootInterfaceEdit
  deriving (Eq, Show)

-- | Accepted cut-over evidence: wave depth, canonical ABI digest, exact
-- minimal recompile set, and sequential blob size in bytes.
-- See Note [Boot-207 Wave Cut-Over].
data BootCutoverReport = BootCutoverReport
  { bcrWaves :: Int
  , bcrDigest :: String
  , bcrRecompiled :: Set String
  , bcrBlobBytes :: Int
  } deriving (Eq, Show)

-- | Twelve layered packages mirror the boot slice's package fan-out.
bootPackageCount :: Int
bootPackageCount = 12

-- | Seventeen declarations per package in two interleaved strands.
bootDeclsPerPackage :: Int
bootDeclsPerPackage = 17

-- | Three roots above the deepest package layer.
bootRootLabels :: [String]
bootRootLabels = ["Main.main", "Main.test", "Main.entry"]

-- | The corpus holds exactly 207 single-declaration SCCs.
bootNodeCount :: Int
bootNodeCount = 207

-- | Total two-digit padding for package and declaration indices.
pad2 :: Int -> String
pad2 n = case show n of
  [c] -> ['0', c]
  s -> s

-- | Canonical label of one package declaration.
bootNodeLabel :: Int -> Int -> String
bootNodeLabel pkg ix = "Pkg" ++ pad2 pkg ++ ".d" ++ pad2 ix

-- | The 207-node boot dependency graph: two interleaved strands per
-- package (@d[ix]@ needs @d[ix-2]@), strand heads chaining into the
-- previous package's tail, three roots above the deepest layer.
-- Sorted labels keep the plan identical for every schedule
-- permutation of the same graph. See Note [Boot-207 Wave Cut-Over].
bootGraph207 :: Map String [String]
bootGraph207 = Map.fromList (pkgEntries ++ rootEntries)
  where
    pkgEntries =
      [ (bootNodeLabel pkg ix, pkgDeps pkg ix)
      | pkg <- [0 .. bootPackageCount - 1]
      , ix <- [0 .. bootDeclsPerPackage - 1]
      ]
    pkgDeps pkg ix
      | ix >= 2 = [bootNodeLabel pkg (ix - 2)]
      | ix == 1 = [bootNodeLabel pkg 0]
      | pkg == 0 = []
      | otherwise = [bootNodeLabel (pkg - 1) (bootDeclsPerPackage - 1)]
    rootEntries =
      [ ("Main.main", [bootNodeLabel 11 16])
      , ("Main.test", ["Main.main"])
      , ("Main.entry", ["Main.test", bootNodeLabel 0 0])
      ]

-- | Interface hash of one boot declaration: its label plus an
-- interface tag, hashed once through 'MstgCasHasher' (OS crypto).
nodeIfaceHash :: String -> String
nodeIfaceHash u =
  Cas.hashToHex (Cas.hashRaw (BSC.pack ("boot207:iface:" ++ u)))

-- | Body hash of one boot declaration: its label plus a body tag,
-- hashed once through 'MstgCasHasher' (OS crypto).
nodeBodyHash :: String -> String
nodeBodyHash u =
  Cas.hashToHex (Cas.hashRaw (BSC.pack ("boot207:body:" ++ u)))

-- | Split ABI records for every boot declaration, keyed by label.
-- See Note [Boot-207 Wave Cut-Over].
bootAbiRecords207 :: Map String DeclAbiRecord
bootAbiRecords207 =
  Map.fromList
    [(u, DeclAbiRecord u (nodeIfaceHash u) (nodeBodyHash u))
    | u <- Map.keys bootGraph207
    ]

-- | Sealed interface hashes for every boot declaration, keyed by
-- label: the wave ABI input.
bootAbiHashes207 :: Map String String
bootAbiHashes207 = Map.map darIface bootAbiRecords207

-- | Canonical wave plan of the 207-node boot graph.
planBootWaves :: Either String WavePlan
planBootWaves = planWaves bootGraph207

-- ------------------------------------------------------------ edits

-- | Apply one deterministic edit to a single declaration: a body edit
-- rebakes only the body hash, an interface edit rebakes only the
-- interface hash (an interface move shadows a simultaneous body
-- move). Fails closed on unknown declaration labels.
-- See Note [Boot-207 Wave Cut-Over].
applyBootEdit ::
  BootEditKind
  -> String
  -> Map String DeclAbiRecord
  -> Either String (Map String DeclAbiRecord)
applyBootEdit kind label recs = case Map.lookup label recs of
  Nothing ->
    Left ("boot bridge: edit targets an unknown declaration: " ++ show label)
  Just rec -> case kind of
    BootBodyEdit ->
      Right (Map.insert label (DeclAbiRecord (darOcc rec) (darIface rec) newBody) recs)
      where
        newBody =
          Cas.hashToHex (Cas.hashRaw (BSC.pack (darBody rec ++ ":body-edit:1")))
    BootInterfaceEdit ->
      Right (Map.insert label (DeclAbiRecord (darOcc rec) newIface (darBody rec)) recs)
      where
        newIface =
          Cas.hashToHex (Cas.hashRaw (BSC.pack (darIface rec ++ ":iface-edit:1")))

-- | Require every graph label to carry an ABI record in both
-- snapshots, failing closed on the first missing label.
checkCoverage :: Map String [String] -> Map String DeclAbiRecord -> Either String ()
checkCoverage graph recs =
  case sort [u | u <- Map.keys graph, Map.notMember u recs] of
    [] -> Right ()
    (m : _) ->
      Left ("boot bridge: missing ABI record for " ++ show m)

-- | Exact minimal invalidation set between two snapshots at
-- declaration granularity: body-only SCCs recompile alone while
-- interface-touched SCCs invalidate exactly their minimal transitive
-- cone ('Planner.transitiveCone' over the reversed label graph).
-- Fails closed on missing ABI records.
-- See Note [Boot-207 Wave Cut-Over].
planBootInvalidation ::
  Map String [String]
  -> Map String DeclAbiRecord
  -> Map String DeclAbiRecord
  -> Either String (Set String)
planBootInvalidation graph oldRecs newRecs = do
  checkCoverage graph oldRecs
  checkCoverage graph newRecs
  let labels = Map.keys graph
      classOf u =
        sccEditClass [classifyDeclEdit (Map.lookup u oldRecs) (Map.lookup u newRecs)]
      bodyOnly =
        Set.fromList [u | u <- labels, classOf u == SccBodyOnly]
      seeds =
        Set.fromList [u | u <- labels, classOf u == SccInterface]
      cone =
        Planner.transitiveCone
          (Planner.reverseDependents (Planner.DependencyGraph graph))
          seeds
  Right (Set.union cone bodyOnly)

-- ------------------------------------------------------------ lowering

-- | Render one wave frame canonically: sorted @label=hash@ lines under
-- a @wave:N@ header. Fails closed on missing or corrupt ABI hashes.
-- See Note [Boot-207 Wave Cut-Over].
renderWaveFrame :: Int -> [String] -> Map String String -> Either String String
renderWaveFrame lvl wave abi = do
  memberLines <- mapM renderMember (sort wave)
  Right ("wave:" ++ show lvl ++ "\n" ++ concat memberLines)
  where
    renderMember u = case Map.lookup u abi of
      Nothing ->
        Left ("boot bridge: missing lowering hash for " ++ show u)
      Just h -> do
        verifyReceiptHex h
        Right (u ++ "=" ++ h ++ "\n")

-- | Sequential ground-truth lowering blob: one single pass over the
-- canonical waves, every member rendered canonically.
-- See Note [Boot-207 Wave Cut-Over].
renderBootBlob :: WavePlan -> Map String String -> Either String String
renderBootBlob plan abi =
  fmap concat (mapM renderOne (zip [0 :: Int ..] (waveLevels plan)))
  where
    renderOne (lvl, wave) = renderWaveFrame lvl wave abi

-- | Require a candidate schedule to group exactly the canonical
-- waves: positional sets must match (within-wave permutations stay
-- legal and render canonically). A regrouped schedule and an
-- inverted wave order fail closed loudly with distinct diagnostics.
-- See Note [Boot-207 Wave Cut-Over].
requireCanonicalGrouping :: WavePlan -> [[String]] -> Either String ()
requireCanonicalGrouping plan schedule = do
  let canonical = waveLevels plan
  case length schedule == length canonical of
    False ->
      Left "boot bridge: candidate schedule regroups the canonical waves"
    True -> case and (zipWith sameSet canonical schedule) of
      True -> Right ()
      False -> case sort (map sort schedule) == sort (map sort canonical) of
        True ->
          Left "boot bridge: candidate schedule inverts the canonical wave order"
        False ->
          Left "boot bridge: candidate schedule regroups the canonical waves"
  where
    sameSet want got = Set.fromList want == Set.fromList got

-- | Parallel lowering: every wave renders independently (as one
-- worker per wave would) and barrier order concatenates the frames.
-- The candidate schedule must group exactly the canonical waves;
-- inversion, regrouping, and missing or corrupt hashes fail closed.
-- See Note [Boot-207 Wave Cut-Over].
lowerWaveParallel ::
  WavePlan
  -> Map String String
  -> [[String]]
  -> Either String String
lowerWaveParallel plan abi schedule = do
  requireCanonicalGrouping plan schedule
  fmap concat (mapM renderOne (zip [0 :: Int ..] (map sort schedule)))
  where
    renderOne (lvl, wave) = renderWaveFrame lvl wave abi

-- | Full parallel cut-over verification: the plan schedules the
-- graph, parallel lowering agrees byte-for-byte with the sequential
-- ground truth, the canonical ABI digest is permutation-stable, the
-- invalidation set is exactly the expected minimal set, and the
-- cross-package re-exports seal. Any divergence fails closed.
-- See Note [Boot-207 Wave Cut-Over].
verifyBootCutover ::
  WavePlan
  -> Map String String
  -> [[String]]
  -> Map String [String]
  -> Map String DeclAbiRecord
  -> Map String DeclAbiRecord
  -> Set String
  -> Either String BootCutoverReport
verifyBootCutover plan abi schedule graph oldRecs newRecs expected = do
  case verifyWaveSchedule plan graph of
    Left msg -> Left msg
    Right () -> Right ()
  seqBlob <- renderBootBlob plan abi
  parBlob <- lowerWaveParallel plan abi schedule
  case seqBlob == parBlob of
    False ->
      Left "boot bridge: parallel lowering diverged from sequential ground truth"
    True -> Right ()
  digest <- waveDigestOf plan abi
  verifyDeterministicDigest plan abi schedule
  recompile <- planBootInvalidation graph oldRecs newRecs
  case recompile == expected of
    False ->
      Left "boot bridge: invalidation set is not the expected minimal set"
    True -> Right ()
  case verifyBootReexports of
    Left msg -> Left msg
    Right _ -> Right ()
  Right (BootCutoverReport (waveCount plan) digest recompile (length seqBlob))

-- ------------------------------------------------------------ re-exports

-- | Three-link cross-package re-export chain sealing the deep-leaf
-- interface hash: @Pkg00@ owns the origin body, @Pkg05@ and @Main@
-- re-export the signature without pulling the transitive body.
-- See Note [Boot-207 Wave Cut-Over].
bootReexportChain :: [CrossUnitReceipt]
bootReexportChain =
  [ CrossUnitReceipt "Pkg00" "Pkg00.d00" originHash (Just originBody)
  , CrossUnitReceipt "Pkg05" "Pkg05.d08" originHash Nothing
  , CrossUnitReceipt "Main" "Main.main" originHash Nothing
  ]
  where
    originHash = nodeIfaceHash "Pkg00.d00"
    originBody = nodeBodyHash "Pkg00.d00"

-- | Expected sealed hashes keyed by receipt key.
bootReexportExpected :: Map String String
bootReexportExpected =
  Map.fromList [(receiptKey r, curIface r) | r <- bootReexportChain]

-- | Exactly the directly referenced SCC: the re-export head.
bootReexportDirect :: Set String
bootReexportDirect = Set.singleton "Main:Main.main"

-- | Seal the boot re-export chain and require the body-pull set to be
-- exactly the directly referenced SCCs. Missing receipts, corrupt
-- receipts, and signature drifts fail closed loudly.
-- See Note [Boot-207 Wave Cut-Over].
verifyBootReexports :: Either String (Set String)
verifyBootReexports = do
  sealed <- resolveReexportChain bootReexportChain
  let receipts =
        Map.fromList [(receiptKey r, r) | r <- bootReexportChain]
  pulled <- verifyCrossUnitDeps receipts bootReexportExpected bootReexportDirect
  case pulled == bootReexportDirect of
    False ->
      Left "boot bridge: body-pull set is not exactly the direct refs"
    True -> Right ()
  case Map.lookup "Main:Main.main" bootReexportExpected of
    Nothing ->
      Left "boot bridge: re-export expectation misses the head receipt"
    Just want -> case sealed == want of
      False ->
        Left "boot bridge: re-export chain does not seal the head hash"
      True -> Right pulled

-- ------------------------------------------------------------ pkg-cas handoff

-- | Split ABI plus sealed boot, arity, and exported-type digests for
-- every boot declaration, derived deterministically from the wave
-- ABI records: the @.pkg-cas@ chunk-handoff input.
-- See Note [PkgCas Handoff] in 'DeclSccPkgCasHandoff'.
bootPkgCasDescs207 :: Map String SccIfaceDesc
bootPkgCasDescs207 =
  Map.mapWithKey toDesc bootAbiRecords207
  where
    toDesc u rec =
      bootSccDesc u (darIface rec) (darBody rec) (sealModuleBoot mo)
      where
        (mo, _occ) = splitModuleOcc u

-- | Exported @(module, occurrence)@ symbol per boot SCC, split from
-- its label: the duplicate-export refusal input. Every boot label
-- carries its own symbol. See Note [PkgCas Handoff] in
-- 'DeclSccPkgCasHandoff'.
bootPkgCasExports207 :: Map String (String, String)
bootPkgCasExports207 =
  Map.mapWithKey toExport bootAbiRecords207
  where
    toExport u _rec = splitModuleOcc u

-- | Sealed @.hs-boot@ loop-breaker hash per owning module: thirteen
-- seals (twelve packages plus @Main@) shared by every SCC of the
-- module. See Note [PkgCas Handoff] in 'DeclSccPkgCasHandoff'.
bootPkgCasSeals207 :: [BootSeal]
bootPkgCasSeals207 =
  [ BootSeal mo (sealModuleBoot mo) | mo <- sort (Set.toList modules) ]
  where
    modules = Set.fromList [mo | u <- Map.keys bootAbiRecords207
                                , let (mo, _occ) = splitModuleOcc u]

-- | Full @.pkg-cas@ handoff cutover over the 207-node boot corpus:
-- the candidate schedule must group exactly the canonical waves and
-- the reuse plan must match the expected minimal set, with every
-- reused SCC keeping a bit-identical chunk key (CAS zero-copy).
-- See Note [PkgCas Handoff] in 'DeclSccPkgCasHandoff'.
verifyBootPkgCasCutover ::
  WavePlan
  -> Map String SccIfaceDesc
  -> [[String]]
  -> Set String
  -> Either String PkgCasHandoffReport
verifyBootPkgCasCutover plan newDescs schedule expected =
  verifyPkgCasCutover plan bootGraph207 bootPkgCasExports207
    bootPkgCasDescs207 newDescs schedule expected
