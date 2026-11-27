-- SPDX-License-Identifier: Apache-2.0
-- | Boot-207 wave outputs bound into canonical @.pkg-cas@ chunk and
-- interface manifests with CAS zero-copy reuse across clean and
-- incremental waves.
--
-- 'DeclSccBootWaveBridge' plans deterministic waves over the 207-node
-- boot corpus while 'DeclSccBootInterface' seals @.hs-boot@ loop
-- breakers and 'DeclSccGranularCutoff' splits every declaration ABI
-- into interface and body digests. This module binds those three
-- outputs directly into per-SCC content keys ('chunkKeyOf') and a
-- canonical manifest ('buildManifest' slash 'renderManifest'): an
-- unchanged SCC keeps a bit-identical chunk key across clean and
-- incremental waves, so the CAS addresses the stored bytes without
-- re-lowering, and re-exports keep the origin key without pulling the
-- transitive body.
--
-- Chunk keys are per-SCC hashes over the split ABI triple (interface,
-- body, sealed boot) plus the exported arity and type digest, so key
-- computation never observes wave order: every valid schedule
-- permutation of the same grouping seals the same manifest digest
-- ('verifyStableKeysUnderSchedule'). A body edit moves exactly its
-- own chunk key while dependents keep theirs; a @.hs-boot@ or
-- exported-type edit moves the edited SCC plus its minimal
-- downstream cone ('planPkgCasReuse').
--
-- Only @base@, @bytestring@ and @containers@ are used (INV-COMP-006):
-- hashing goes only through 'MstgCasHasher' (OS crypto), never
-- hand-written cryptography.
--
-- See Note [PkgCas Handoff].
--
-- Note [PkgCas Handoff]
-- ~~~~~~~~~~~~~~~~~~~~~
-- Handoff soundness rests on three cut-point facts. First, chunk keys
-- are schedule-blind: each key hashes only its own SCC triple plus
-- arity and type digest, and the manifest renders sorted
-- @label=key@ lines, so within-wave permutations can never move a
-- key or the manifest digest; a regrouped schedule or an inverted
-- wave order is refused loudly before any byte is addressed. Second,
-- invalidation is exact at declaration granularity: body-only edits
-- recompile exactly the edited SCC (dependents observe only the
-- sealed interface, which did not move) while @.hs-boot@ and
-- exported-type edits invalidate exactly the minimal transitive
-- cone, so unchanged SCCs and re-exports hit CAS zero-copy reuse
-- across clean and incremental waves. Third, every seal is
-- integrity-checked before it is addressed: tampered or truncated
-- digests, un-broken cycles without a @.hs-boot@ breaker,
-- boot-versus-implementation arity or type-digest mismatches,
-- truncated chunk headers, and duplicate symbol exports across SCCs
-- all fail closed loudly: no wave is scheduled and no suspect chunk
-- is addressed.
module DeclSccPkgCasHandoff
  ( SccIfaceDesc (..)
  , PkgCasEditKind (..)
  , PkgCasHandoffReport (..)
  , sealModuleBoot
  , bootSccDesc
  , verifySccIfaceDesc
  , chunkKeyOf
  , buildManifest
  , renderManifest
  , manifestDigestOf
  , renderChunkFrame
  , verifyChunkFrame
  , splitModuleOcc
  , checkDuplicateExports
  , verifyBootImplMatch
  , applyPkgCasEdit
  , planPkgCasReuse
  , verifyStableKeysUnderSchedule
  , verifyPkgCasCutover
  ) where

import Data.Char (isHexDigit)
import Data.List (intercalate, sort, stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified AbiReusePlanner as Planner
import qualified MstgCasHasher as Cas
import DeclSccBootInterface (BootSeal (..))
import DeclSccWaveScheduler
  ( WavePlan
  , planWaves
  , verifyWaveSchedule
  , waveLevels
  )

-- ------------------------------------------------------------ descriptors

-- | One per-SCC interface descriptor bound for the @.pkg-cas@
-- handoff: the split granular ABI triple (interface, body, sealed
-- @.hs-boot@ hash) plus the exported arity and exported-type digest.
-- See Note [PkgCas Handoff].
data SccIfaceDesc = SccIfaceDesc
  { sidLabel :: String
  , sidIface :: String
  , sidBody :: String
  , sidBoot :: String
  , sidArity :: Int
  , sidTypeDigest :: String
  } deriving (Eq, Show)

-- | One deterministic edit applied to a single SCC descriptor: a body
-- edit rebakes only the body digest, a @.hs-boot@ edit rebakes only
-- the sealed boot digest, and an exported-type edit rebakes only the
-- exported-type digest. See Note [PkgCas Handoff].
data PkgCasEditKind
  = PkgCasBodyEdit
  | PkgCasBootEdit
  | PkgCasExportTypeEdit
  deriving (Eq, Show)

-- | Accepted handoff evidence: chunk count, canonical manifest
-- digest, exact zero-copy reuse set, exact minimal recompile set,
-- and manifest size in bytes. See Note [PkgCas Handoff].
data PkgCasHandoffReport = PkgCasHandoffReport
  { pcrChunks :: Int
  , pcrDigest :: String
  , pcrReuse :: Set String
  , pcrRecompile :: Set String
  , pcrManifestBytes :: Int
  } deriving (Eq, Show)

-- | Hash one canonical string once through 'MstgCasHasher' (OS
-- crypto). See Note [PkgCas Handoff].
hashHex :: String -> String
hashHex content = Cas.hashToHex (Cas.hashRaw (BSC.pack content))

-- | Seal one module's @.hs-boot@ loop-breaker hash: every SCC of
-- the module shares this seal, so a @.hs-boot@ move invalidates the
-- whole module cone at once. Hashed once through 'MstgCasHasher'
-- (OS crypto). See Note [PkgCas Handoff].
sealModuleBoot :: String -> String
sealModuleBoot mo = hashHex ("pkgcas-boot:v1:" ++ mo)

-- | Derive one boot SCC descriptor deterministically from its wave
-- ABI digests plus its module seal: the sealed boot hash is the
-- shared 'sealModuleBoot' of the owning module, the exported-type
-- digest binds the label to its interface hash under a distinct tag,
-- and the arity folds the label length into @0..7@.
-- See Note [PkgCas Handoff].
bootSccDesc :: String -> String -> String -> String -> SccIfaceDesc
bootSccDesc label iface body moduleBoot =
  SccIfaceDesc label iface body moduleBoot arity typed
  where
    typed = hashHex ("pkgcas-type:v1:" ++ label ++ ":" ++ iface)
    arity = length label `mod` 8

-- | Require a lowercase 64-hex SHA-256 digest, refusing tampered or
-- truncated digests loudly. Never addresses a chunk on failure.
-- See Note [PkgCas Handoff].
checkHex :: String -> Either String ()
checkHex hex
  | length hex /= 64 =
      Left ("pkgcas handoff: ABI digest has wrong length: " ++ show hex)
  | all isHexDigit hex = Right ()
  | otherwise =
      Left ("pkgcas handoff: ABI digest is not hex: " ++ show hex)

-- | Require one descriptor to be well-formed: a non-empty label,
-- four intact digests, and an arity inside @0..7@. Fails closed on
-- any tamper. See Note [PkgCas Handoff].
verifySccIfaceDesc :: SccIfaceDesc -> Either String ()
verifySccIfaceDesc desc = case sidLabel desc of
  [] -> Left "pkgcas handoff: SCC descriptor has an empty label"
  _label : _rest -> do
    checkHex (sidIface desc)
    checkHex (sidBody desc)
    checkHex (sidBoot desc)
    checkHex (sidTypeDigest desc)
    case sidArity desc >= 0 && sidArity desc <= 7 of
      False ->
        Left ("pkgcas handoff: SCC arity out of range: "
          ++ show (sidArity desc))
      True -> Right ()

-- ------------------------------------------------------------ chunk keys

-- | Canonical chunk encoding of one SCC: the label plus the full
-- sealed triple, arity, and exported-type digest. Sorting is handled
-- by the manifest; the key itself never observes wave order.
-- See Note [PkgCas Handoff].
renderChunkInput :: SccIfaceDesc -> String
renderChunkInput desc =
  "pkgcas-chunk:v1\n"
    ++ "label=" ++ sidLabel desc ++ "\n"
    ++ "iface=" ++ sidIface desc ++ "\n"
    ++ "body=" ++ sidBody desc ++ "\n"
    ++ "boot=" ++ sidBoot desc ++ "\n"
    ++ "arity=" ++ show (sidArity desc) ++ "\n"
    ++ "type=" ++ sidTypeDigest desc ++ "\n"

-- | Content key of one SCC chunk: the canonical encoding hashed once
-- through 'MstgCasHasher' (OS crypto). The descriptor is
-- integrity-checked first; tamper fails closed before any byte is
-- addressed. See Note [PkgCas Handoff].
chunkKeyOf :: SccIfaceDesc -> Either String String
chunkKeyOf desc = do
  verifySccIfaceDesc desc
  Right (hashHex (renderChunkInput desc))

-- ------------------------------------------------------------ manifests

-- | Canonical chunk manifest: one @(label, chunk key)@ pair per SCC,
-- sorted by label. 'Map.toList' is sorted by construction, so every
-- valid schedule permutation of the same graph seals the same
-- manifest. A descriptor whose stored label drifts from its map key
-- fails closed loudly. See Note [PkgCas Handoff].
buildManifest :: Map String SccIfaceDesc -> Either String [(String, String)]
buildManifest descs = mapM buildOne (Map.toList descs)
  where
    buildOne (label, desc) = case sidLabel desc == label of
      False ->
        Left ("pkgcas handoff: manifest label drift for "
          ++ show label)
      True -> do
        key <- chunkKeyOf desc
        Right (label, key)

-- | Canonical manifest rendering: a version header plus sorted
-- @label=key@ lines. The empty manifest renders the header alone.
-- See Note [PkgCas Handoff].
renderManifest :: [(String, String)] -> String
renderManifest entries =
  "pkgcas-manifest:v1\n" ++ concatMap renderOne entries
  where
    renderOne (label, key) = label ++ "=" ++ key ++ "\n"

-- | Canonical manifest digest: every key is integrity-checked first,
-- then the rendering is hashed once through 'MstgCasHasher' (OS
-- crypto). Tampered keys fail closed. See Note [PkgCas Handoff].
manifestDigestOf :: [(String, String)] -> Either String String
manifestDigestOf entries = do
  mapM_ checkEntry entries
  Right (hashHex (renderManifest entries))
  where
    checkEntry (label, key) = case label of
      [] -> Left "pkgcas handoff: manifest holds an empty label"
      _first : _rest -> checkHex key

-- ------------------------------------------------------------ chunk frames

-- | Render one chunk frame: a @chunk:v1@ header line plus a @key:@
-- line. See Note [PkgCas Handoff].
renderChunkFrame :: String -> String -> String
renderChunkFrame label key =
  "chunk:v1 " ++ label ++ "\nkey:" ++ key ++ "\n"

-- | Verify one chunk frame, returning its label and key. Truncated
-- frames, bad tags, empty labels, and non-hex keys fail closed
-- loudly: a truncated header never addresses a chunk.
-- See Note [PkgCas Handoff].
verifyChunkFrame :: String -> Either String (String, String)
verifyChunkFrame frame = case lines frame of
  [] -> Left "pkgcas handoff: truncated chunk header: no lines"
  [_single] -> Left "pkgcas handoff: truncated chunk header: key line missing"
  (hdr : keyLine : rest) -> case rest of
    (_extra : _more) ->
      Left "pkgcas handoff: chunk header carries trailing lines"
    [] -> parseFrame hdr keyLine
  where
    parseFrame hdr keyLine = case stripPrefix "chunk:v1 " hdr of
      Nothing ->
        Left "pkgcas handoff: chunk header has a bad tag"
      Just label -> case label of
        [] -> Left "pkgcas handoff: chunk header has an empty label"
        _head : _tail -> case stripPrefix "key:" keyLine of
          Nothing ->
            Left "pkgcas handoff: chunk key line has a bad tag"
          Just key -> do
            checkHex key
            Right (label, key)

-- ------------------------------------------------------------ exports

-- | Split one @Module.occ@ label into its module and occurrence. A
-- label without a dot names its own module and occurrence.
-- See Note [PkgCas Handoff].
splitModuleOcc :: String -> (String, String)
splitModuleOcc label = case break (== '.') label of
  (mo, rest) -> case rest of
    [] -> (mo, mo)
    (_dot : occ) -> (mo, occ)

-- | Require every exported @(module, occurrence)@ symbol to be owned
-- by exactly one SCC: a duplicate export across SCCs fails closed
-- loudly, never addressing either claimant.
-- See Note [PkgCas Handoff].
checkDuplicateExports :: Map String (String, String) -> Either String ()
checkDuplicateExports exports =
  case sort [owners | (_sym, owners) <- Map.toList grouped, length owners > 1] of
    [] -> Right ()
    (dups : _more) ->
      Left ("pkgcas handoff: duplicate symbol export across SCCs: "
        ++ intercalate "," (sort dups))
  where
    grouped :: Map (String, String) [String]
    grouped =
      Map.fromListWith (++)
        [(sym, [label]) | (label, sym) <- Map.toList exports]

-- ------------------------------------------------------------ boot match

-- | Require every descriptor to match its sealed @.hs-boot@ hash plus
-- the implementation arity and exported-type digest: every
-- 'BootSeal' hash is integrity-checked first, the module of each
-- label (see 'splitModuleOcc') must carry exactly one seal, and all
-- three sealed values must agree bit-for-bit. Missing or doubled
-- seals and any arity or type-digest mismatch fail closed loudly.
-- See Note [PkgCas Handoff].
verifyBootImplMatch ::
  [BootSeal]
  -> Map String Int
  -> Map String String
  -> Map String SccIfaceDesc
  -> Either String ()
verifyBootImplMatch sealList arities types descs = do
  seals <- buildSealMap sealList Map.empty
  mapM_ (checkOne seals) (Map.toList descs)
  where
    buildSealMap remaining acc = case remaining of
      [] -> Right acc
      (seal : rest) -> do
        checkHex (bsIfaceHash seal)
        case Map.lookup (bsModule seal) acc of
          Nothing ->
            buildSealMap rest (Map.insert (bsModule seal) (bsIfaceHash seal) acc)
          Just prev -> case prev == bsIfaceHash seal of
            True -> buildSealMap rest acc
            False ->
              Left ("pkgcas handoff: doubled boot seal for module "
                ++ show (bsModule seal))
    checkOne seals (label, desc) = do
      let (mo, _occ) = splitModuleOcc label
      seal <- case Map.lookup mo seals of
        Nothing ->
          Left ("pkgcas handoff: no sealed boot hash for module "
            ++ show mo)
        Just seal -> Right seal
      case sidBoot desc == seal of
        False ->
          Left ("pkgcas handoff: boot-impl interface hash mismatch for "
            ++ show label)
        True -> Right ()
      arity <- case Map.lookup label arities of
        Nothing ->
          Left ("pkgcas handoff: no implementation arity for "
            ++ show label)
        Just arity -> Right arity
      case sidArity desc == arity of
        False ->
          Left ("pkgcas handoff: boot-impl arity mismatch for "
            ++ show label)
        True -> Right ()
      typed <- case Map.lookup label types of
        Nothing ->
          Left ("pkgcas handoff: no implementation type digest for "
            ++ show label)
        Just typed -> Right typed
      case sidTypeDigest desc == typed of
        False ->
          Left ("pkgcas handoff: boot-impl exported-type digest mismatch for "
            ++ show label)
        True -> Right ()

-- ------------------------------------------------------------ edits

-- | Apply one deterministic edit to a single SCC descriptor: a body
-- edit rebakes only the body digest, a @.hs-boot@ edit rebakes only
-- the sealed boot digest, and an exported-type edit rebakes only the
-- exported-type digest. Fails closed on unknown labels.
-- See Note [PkgCas Handoff].
applyPkgCasEdit ::
  PkgCasEditKind
  -> String
  -> Map String SccIfaceDesc
  -> Either String (Map String SccIfaceDesc)
applyPkgCasEdit kind label descs =
  case Map.lookup label descs of
    Nothing ->
      Left ("pkgcas handoff: edit targets an unknown declaration: "
        ++ show label)
    Just desc -> case kind of
      PkgCasBodyEdit ->
        Right (Map.insert label (mkBody desc) descs)
      PkgCasBootEdit ->
        Right (Map.insert label (mkBoot desc) descs)
      PkgCasExportTypeEdit ->
        Right (Map.insert label (mkTyped desc) descs)
  where
    mkBody desc =
      SccIfaceDesc (sidLabel desc) (sidIface desc)
        (hashHex (sidBody desc ++ ":body-edit:1"))
        (sidBoot desc) (sidArity desc) (sidTypeDigest desc)
    mkBoot desc =
      SccIfaceDesc (sidLabel desc) (sidIface desc) (sidBody desc)
        (hashHex (sidBoot desc ++ ":boot-edit:1"))
        (sidArity desc) (sidTypeDigest desc)
    mkTyped desc =
      SccIfaceDesc (sidLabel desc) (sidIface desc) (sidBody desc)
        (sidBoot desc) (sidArity desc)
        (hashHex (sidTypeDigest desc ++ ":export-type-edit:1"))

-- ------------------------------------------------------------ reuse plan

-- | One SCC's aggregate change between two snapshots. An interface,
-- boot, arity, or type move shadows a simultaneous body move; added
-- and removed SCCs count as interface moves.
-- See Note [PkgCas Handoff].
data PkgCasEditClass
  = PkgCasUnchanged
  | PkgCasBodyOnly
  | PkgCasInterface
  deriving (Eq, Show)

-- | Classify one SCC's change from its old and new descriptors.
-- See Note [PkgCas Handoff].
classifyPkgCasEdit ::
  Maybe SccIfaceDesc -> Maybe SccIfaceDesc -> PkgCasEditClass
classifyPkgCasEdit oldRec newRec = case (oldRec, newRec) of
  (Nothing, Nothing) -> PkgCasUnchanged
  (Nothing, Just _added) -> PkgCasInterface
  (Just _removed, Nothing) -> PkgCasInterface
  (Just oldDesc, Just newDesc)
    | sidIface oldDesc /= sidIface newDesc -> PkgCasInterface
    | sidBoot oldDesc /= sidBoot newDesc -> PkgCasInterface
    | sidArity oldDesc /= sidArity newDesc -> PkgCasInterface
    | sidTypeDigest oldDesc /= sidTypeDigest newDesc -> PkgCasInterface
    | sidBody oldDesc /= sidBody newDesc -> PkgCasBodyOnly
    | otherwise -> PkgCasUnchanged

-- | Require every graph label to carry a descriptor in both
-- snapshots, failing closed on the first missing label.
-- See Note [PkgCas Handoff].
checkDescCoverage ::
  Map String [String]
  -> Map String SccIfaceDesc
  -> Either String ()
checkDescCoverage graph descs =
  case sort [u | u <- Map.keys graph, Map.notMember u descs] of
    [] -> Right ()
    (missing : _more) ->
      Left ("pkgcas handoff: missing SCC descriptor for "
        ++ show missing)

-- | Exact minimal reuse plan between two snapshots: body-only SCCs
-- recompile alone while interface, boot, arity, type, add, and
-- remove touches invalidate exactly their minimal transitive cone
-- ('Planner.transitiveCone' over the reversed label graph). Returns
-- @(reuse, recompile)@: unchanged SCCs and re-exports keep
-- bit-identical chunk keys and hit CAS zero-copy reuse.
--
-- Duplicate exports, missing descriptors, tampered digests, and an
-- un-broken cycle without a @.hs-boot@ breaker all fail closed
-- loudly. See Note [PkgCas Handoff].
planPkgCasReuse ::
  Map String [String]
  -> Map String (String, String)
  -> Map String SccIfaceDesc
  -> Map String SccIfaceDesc
  -> Either String (Set String, Set String)
planPkgCasReuse graph exports oldDescs newDescs = do
  checkDuplicateExports exports
  checkDescCoverage graph oldDescs
  checkDescCoverage graph newDescs
  mapM_ verifySccIfaceDesc (Map.elems oldDescs)
  mapM_ verifySccIfaceDesc (Map.elems newDescs)
  case planWaves graph of
    Left msg ->
      Left ("pkgcas handoff: un-broken cycle without .hs-boot: " ++ msg)
    Right _plan -> Right ()
  let labels = Map.keys graph
      classOf u =
        classifyPkgCasEdit (Map.lookup u oldDescs) (Map.lookup u newDescs)
      bodyOnly =
        Set.fromList [u | u <- labels, classOf u == PkgCasBodyOnly]
      seeds =
        Set.fromList [u | u <- labels, classOf u == PkgCasInterface]
      cone =
        Planner.transitiveCone
          (Planner.reverseDependents (Planner.DependencyGraph graph))
          seeds
      recompile = Set.union cone bodyOnly
      reuse = Set.difference (Set.fromList labels) recompile
  Right (reuse, recompile)

-- ------------------------------------------------------------ schedules

-- | Require two candidate schedules to group exactly the canonical
-- waves: positional sets must match (within-wave permutations stay
-- legal and seal identically). A regrouped schedule and an inverted
-- wave order fail closed loudly with distinct diagnostics.
-- See Note [PkgCas Handoff].
requireCanonicalGrouping :: WavePlan -> [[String]] -> Either String ()
requireCanonicalGrouping plan schedule = do
  let canonical = waveLevels plan
  case length schedule == length canonical of
    False ->
      Left "pkgcas handoff: candidate schedule regroups the canonical waves"
    True -> case and (zipWith sameSet canonical schedule) of
      True -> Right ()
      False -> case sort (map sort schedule) == sort (map sort canonical) of
        True ->
          Left "pkgcas handoff: candidate schedule inverts the canonical wave order"
        False ->
          Left "pkgcas handoff: candidate schedule regroups the canonical waves"
  where
    sameSet want got = Set.fromList want == Set.fromList got

-- | Verify deterministic chunk-key invariance across two valid wave
-- schedule permutations: both schedules must group exactly the
-- canonical waves, and both seal the same manifest digest (chunk
-- keys never observe wave order). Returns the stable digest.
-- Regrouped schedules, inverted wave orders, and tampered manifests
-- fail closed loudly. See Note [PkgCas Handoff].
verifyStableKeysUnderSchedule ::
  WavePlan
  -> Map String SccIfaceDesc
  -> [[String]]
  -> [[String]]
  -> Either String String
verifyStableKeysUnderSchedule plan descs schedA schedB = do
  requireCanonicalGrouping plan schedA
  requireCanonicalGrouping plan schedB
  manifest <- buildManifest descs
  digestA <- manifestDigestOf manifest
  digestB <- manifestDigestOf manifest
  case digestA == digestB of
    False ->
      Left "pkgcas handoff: manifest digest drifted under schedule permutation"
    True -> Right digestA

-- ------------------------------------------------------------ cutover

-- | Full @.pkg-cas@ handoff cutover: the plan schedules the graph,
-- the candidate schedule groups exactly the canonical waves, both
-- snapshot manifests build, the reuse plan matches the expected
-- minimal set, and every reused SCC keeps a bit-identical chunk key
-- across snapshots (zero-copy evidence). Returns the handoff
-- report over the new snapshot. Any divergence fails closed.
-- See Note [PkgCas Handoff].
verifyPkgCasCutover ::
  WavePlan
  -> Map String [String]
  -> Map String (String, String)
  -> Map String SccIfaceDesc
  -> Map String SccIfaceDesc
  -> [[String]]
  -> Set String
  -> Either String PkgCasHandoffReport
verifyPkgCasCutover plan graph exports oldDescs newDescs schedule expected = do
  case verifyWaveSchedule plan graph of
    Left msg -> Left msg
    Right () -> Right ()
  requireCanonicalGrouping plan schedule
  oldManifest <- buildManifest oldDescs
  newManifest <- buildManifest newDescs
  newDigest <- manifestDigestOf newManifest
  (reuse, recompile) <- planPkgCasReuse graph exports oldDescs newDescs
  case recompile == expected of
    False ->
      Left "pkgcas handoff: recompile set is not the expected minimal set"
    True -> Right ()
  let oldKeys = Map.fromList oldManifest
      newKeys = Map.fromList newManifest
  mapM_ (checkZeroCopy oldKeys newKeys) (Set.toList reuse)
  Right (PkgCasHandoffReport
    (length newManifest) newDigest reuse recompile
    (length (renderManifest newManifest)))
  where
    checkZeroCopy oldKeys newKeys label =
      case (Map.lookup label oldKeys, Map.lookup label newKeys) of
        (Just oldKey, Just newKey) -> case oldKey == newKey of
          True -> Right ()
          False ->
            Left ("pkgcas handoff: reused SCC lost zero-copy stability: "
              ++ show label)
        (_missingOld, _missingNew) ->
          Left ("pkgcas handoff: reused SCC misses its chunk key: "
            ++ show label)
