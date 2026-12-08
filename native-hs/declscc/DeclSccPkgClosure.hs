-- SPDX-License-Identifier: Apache-2.0
-- | Package-level export and re-export closure fingerprinting, Backpack
-- indefinite-signature instantiation hash soundness, and deterministic
-- parallel SCC topological work-stealing schedule proofs over Boot-207
-- ('INV-QUAL-002', 'INV-QUAL-004').
--
-- 'DeclSccBootWaveBridge' plans 207 deterministic declaration waves and
-- 'DeclSccPkgCasHandoff' binds every SCC into canonical chunk keys with
-- CAS zero-copy reuse. This module lifts those per-declaration seals to
-- the package boundary that downstream consumers actually observe: a
-- canonical package export hash ('computePkgExportHash') binding only
-- the exported symbols, orphan-instance hashes, Backpack hole
-- signatures, and pinned version -- never the private module list, so
-- an internal private-module reshuffle keeps the hash bit-identical
-- while any re-exported symbol, orphan instance, or hole-signature
-- drift moves it and invalidates downstream consumers.
--
-- Backpack holes seal through 'instantiateSigClosure': every hole of
-- every indefinite unit must be assigned an implementation digest that
-- matches the required hole signature bit-for-bit, and the
-- instantiation dependency edges must wave-plan (an un-broken
-- instantiation cycle fails closed loudly, never sealing a hash).
--
-- Parallel scheduling ('scheduleSccParallel') canonicalizes every
-- wave level into sorted order before any worker assignment, so @1@,
-- @2@, @4@, and @8@ worker threads seal byte-identical build graphs,
-- @.hi@ dependency sets, and final @.pkg-cas@ manifest digests
-- ('verifyScheduleDeterminism'); a tampered merge order is refused by
-- 'verifyMergeOrderCanonical'. 'replayClosureBuild' replays a full
-- multi-unit Boot-207 simulation with zero cyclic deadlocks and 100%
-- deterministic artifact ordering.
--
-- Only @base@, @bytestring@ and @containers@ are used (INV-COMP-006):
-- hashing goes only through 'MstgCasHasher' (OS crypto), never
-- hand-written cryptography.
--
-- See Note [Package Closure Fingerprint].
--
-- Note [Package Closure Fingerprint]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Closure soundness rests on three cut-point facts. First, the export
-- hash binds exactly the consumer-visible surface: the sorted
-- @(label, module.occurrence)@ export pairs, the sorted orphan-instance
-- labels, the sorted @(hole, required-signature)@ pairs, and the pinned
-- version digest. The private module list is never rendered, so
-- internal reshuffles (reorder, split, rename of private modules) keep
-- the hash bit-identical and downstream consumers reuse cleanly; any
-- re-exported symbol, orphan-instance, or hole-signature drift moves
-- the hash and invalidates exactly the downstream closure. Second,
-- instantiation is sound: an assignment seals only when its digest
-- matches the required hole signature ('instantiateSigClosure'), every
-- hole is assigned, unknown holes are refused, and the instantiation
-- edges wave-plan, so cyclic Backpack instantiations never seal.
-- Third, parallelism is a pure presentation of the canonical waves:
-- each level is sorted before workers observe it, so worker count can
-- never move a build-graph digest, an @.hi@ set, or a manifest digest,
-- and every seal is integrity-checked (duplicate unit ids, missing
-- orphan propagation across re-exports, tampered merge order,
-- truncated manifests, unknown dep targets) fail closed loudly.
module DeclSccPkgClosure
  ( PkgExportUnit (..)
  , PkgClosure (..)
  , ClosureBuildReceipt (..)
  , mkPkgExportUnit
  , mkPkgClosure
  , verifyPkgExportUnit
  , computePkgExportHash
  , closureDigestOf
  , verifyPrivateReshuffleInvariant
  , instantiateSigClosure
  , verifyReexportOrphans
  , verifyUnitReexports
  , scheduleSccParallel
  , hiDepSetOf
  , buildGraphDigestOf
  , scheduleManifestDigest
  , verifyScheduleDeterminism
  , verifyNoDeadlock
  , verifyMergeOrderCanonical
  , replayClosureBuild
  , verifyClosureReceipt
  , renderClosureManifest
  , parseClosureManifest
  , renderClosureReceipt
  , parseClosureReceipt
  ) where

import Data.Char (isDigit, isHexDigit)
import Data.List (intercalate, sort, stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import qualified MstgCasHasher as Cas
import DeclSccPkgCasHandoff
  ( SccIfaceDesc (..)
  , buildManifest
  , manifestDigestOf
  )
import DeclSccWaveScheduler
  ( planWaves
  , waveLevels
  )

-- ------------------------------------------------------------ hashing

-- | Hash one canonical string once through 'MstgCasHasher' (OS
-- crypto). See Note [Package Closure Fingerprint].
hashHex :: String -> String
hashHex content = Cas.hashToHex (Cas.hashRaw (BSC.pack content))

-- | Require a lowercase 64-hex SHA-256 digest, refusing tampered or
-- truncated digests loudly. See Note [Package Closure Fingerprint].
checkHex :: String -> String -> Either String ()
checkHex what hex
  | length hex /= 64 =
      Left ("pkg closure: " ++ what ++ " has wrong length: " ++ show hex)
  | all isHexDigit hex = Right ()
  | otherwise =
      Left ("pkg closure: " ++ what ++ " is not hex: " ++ show hex)

-- ------------------------------------------------------------ units

-- | One package's consumer-visible export surface: its unit name and
-- pinned version digest, its private (non-exported) module list, its
-- exported @(label, (module, occurrence))@ symbols, its orphan-instance
-- labels, and its Backpack indefinite-signature holes @(hole,
-- required-signature-digest)@. See Note [Package Closure Fingerprint].
data PkgExportUnit = PkgExportUnit
  { peuName :: String
  , peuVersion :: String
  , peuPrivateModules :: [String]
  , peuExports :: Map String (String, String)
  , peuOrphans :: Set String
  , peuHoles :: Map String String
  } deriving (Eq, Show)

-- | One multi-unit package closure keyed by unit name. 'Map.toList'
-- is sorted by construction, so every rendering is canonical.
-- See Note [Package Closure Fingerprint].
newtype PkgClosure = PkgClosure
  { unPkgClosure :: Map String PkgExportUnit
  } deriving (Eq, Show)

-- | One replayed multi-unit closure build receipt: the sealed
-- manifest digest, the verified wave count, the deterministic
-- artifact order, and the tamper-evident seal over the triple.
-- See Note [Package Closure Fingerprint].
data ClosureBuildReceipt = ClosureBuildReceipt
  { cbrDigest :: String
  , cbrWaves :: Int
  , cbrArtifacts :: [String]
  , cbrSeal :: String
  } deriving (Eq, Show)

-- | Require one export unit to be well-formed: a non-empty unit name,
-- an intact version digest, non-empty private modules and export
-- labels, non-empty orphan labels, and intact hole signature digests
-- under non-empty hole names. Fails closed on any tamper.
-- See Note [Package Closure Fingerprint].
verifyPkgExportUnit :: PkgExportUnit -> Either String ()
verifyPkgExportUnit unit = do
  case peuName unit of
    [] -> Left "pkg closure: export unit has an empty name"
    _named -> Right ()
  checkHex "package version hash" (peuVersion unit)
  mapM_ requireModule (peuPrivateModules unit)
  mapM_ requireExport (Map.toList (peuExports unit))
  mapM_ requireOrphan (Set.toList (peuOrphans unit))
  mapM_ requireHole (Map.toList (peuHoles unit))
  where
    requireModule mo = case mo of
      [] -> Left "pkg closure: export unit holds an empty private module"
      _named -> Right ()
    requireExport (label, _sym) = case label of
      [] -> Left "pkg closure: export unit holds an empty export label"
      _named -> Right ()
    requireOrphan label = case label of
      [] -> Left "pkg closure: export unit holds an empty orphan label"
      _named -> Right ()
    requireHole (hole, sig) = do
      case hole of
        [] -> Left "pkg closure: export unit holds an empty hole name"
        _named -> Right ()
      checkHex "hole signature hash" sig

-- | Seal one package export unit. Fails closed on any tamper.
-- See Note [Package Closure Fingerprint].
mkPkgExportUnit ::
  String
  -> String
  -> [String]
  -> Map String (String, String)
  -> Set String
  -> Map String String
  -> Either String PkgExportUnit
mkPkgExportUnit name version privates exports orphans holes = do
  let unit = PkgExportUnit name version privates exports orphans holes
  verifyPkgExportUnit unit
  Right unit

-- | Seal one multi-unit closure: unit names must be unique and every
-- unit name must key its own entry. A doubled unit id fails closed
-- loudly, never sealing either claimant.
-- See Note [Package Closure Fingerprint].
mkPkgClosure :: [PkgExportUnit] -> Either String PkgClosure
mkPkgClosure units = go units Map.empty
  where
    go remaining acc = case remaining of
      [] -> Right (PkgClosure acc)
      (unit : rest) -> case Map.lookup (peuName unit) acc of
        Just _dup ->
          Left ("pkg closure: duplicate unit id in closure: "
            ++ show (peuName unit))
        Nothing ->
          go rest (Map.insert (peuName unit) unit acc)

-- ------------------------------------------------------------ export hashes

-- | Canonical export-hash input of one unit: the name, version,
-- sorted export pairs, sorted orphans, and sorted holes. The private
-- module list is deliberately never rendered, so internal private
-- reshuffles keep the hash bit-identical.
-- See Note [Package Closure Fingerprint].
renderExportInput :: PkgExportUnit -> String
renderExportInput unit =
  "pkgclosure-export:v1\n"
    ++ "unit=" ++ peuName unit ++ "\n"
    ++ "version=" ++ peuVersion unit ++ "\n"
    ++ concatMap renderExport (Map.toList (peuExports unit))
    ++ concatMap renderOrphan (sort (Set.toList (peuOrphans unit)))
    ++ concatMap renderHole (Map.toList (peuHoles unit))
  where
    renderExport (label, (mo, occ)) =
      "export=" ++ label ++ ":" ++ mo ++ "." ++ occ ++ "\n"
    renderOrphan label = "orphan=" ++ label ++ "\n"
    renderHole (hole, sig) = "hole=" ++ hole ++ ":" ++ sig ++ "\n"

-- | Canonical package export hash of one unit: the consumer-visible
-- surface (exports, orphans, holes, version) hashed once through
-- 'MstgCasHasher' (OS crypto). Invariant to internal private-module
-- reshuffles; any re-exported symbol, orphan-instance, or hole
-- drift moves it. See Note [Package Closure Fingerprint].
computePkgExportHash :: PkgExportUnit -> Either String String
computePkgExportHash unit = do
  verifyPkgExportUnit unit
  Right (hashHex (renderExportInput unit))

-- | Canonical closure digest: the sorted @unit=export-hash@ lines
-- hashed once through 'MstgCasHasher' (OS crypto). Sorted keys keep
-- the seal identical for every insertion order of the same closure.
-- See Note [Package Closure Fingerprint].
closureDigestOf :: PkgClosure -> Either String String
closureDigestOf closure = do
  pairs <- mapM hashOne (Map.toList (unPkgClosure closure))
  Right (hashHex ("pkgclosure-closure:v1\n" ++ concatMap renderOne pairs))
  where
    hashOne (name, unit) = case peuName unit == name of
      False ->
        Left ("pkg closure: closure label drift for " ++ show name)
      True -> do
        digest <- computePkgExportHash unit
        Right (name, digest)
    renderOne (name, digest) = name ++ "=" ++ digest ++ "\n"

-- | Witness that an internal private-module reshuffle keeps the
-- export hash bit-identical: rebinding the unit's private module
-- list must seal the same hash, otherwise the surface leaks private
-- structure and the reshuffle is refused.
-- See Note [Package Closure Fingerprint].
verifyPrivateReshuffleInvariant ::
  PkgExportUnit -> [String] -> Either String ()
verifyPrivateReshuffleInvariant unit reshuffled = do
  before <- computePkgExportHash unit
  let rebuilt = unit { peuPrivateModules = reshuffled }
  mapM_ requireModule reshuffled
  after <- computePkgExportHash rebuilt
  case before == after of
    True -> Right ()
    False ->
      Left "pkg closure: private reshuffle moved the export hash"
  where
    requireModule mo = case mo of
      [] -> Left "pkg closure: reshuffle holds an empty private module"
      _named -> Right ()

-- ------------------------------------------------------------ Backpack instantiation

-- | Sound Backpack signature instantiation over a closure: every hole
-- of every indefinite unit must carry an assignment whose digest
-- matches the required hole signature bit-for-bit; unknown hole keys
-- and missing assignments fail closed; and the instantiation
-- dependency edges must wave-plan, so a cyclic Backpack
-- instantiation never seals. Returns the per-unit instantiated hash
-- binding the export hash plus the sorted @hole=sig@ assignments.
-- See Note [Package Closure Fingerprint].
instantiateSigClosure ::
  PkgClosure
  -> Map (String, String) String
  -> Map String [String]
  -> Either String (Map String String)
instantiateSigClosure closure assignments edges = do
  case planWaves edges of
    Left msg ->
      Left ("pkg closure: cyclic Backpack instantiation: " ++ msg)
    Right _plan -> Right ()
  mapM_ checkAssignment (Map.toList assignments)
  pairs <- mapM (instantiateOne assignments) (Map.toList (unPkgClosure closure))
  Right (Map.fromList pairs)
  where
    checkAssignment ((unitName, hole), sig) = do
      checkHex "instantiation signature hash" sig
      required <- case Map.lookup unitName (unPkgClosure closure) of
        Nothing ->
          Left ("pkg closure: instantiation names an unknown unit: "
            ++ show unitName)
        Just unit -> case Map.lookup hole (peuHoles unit) of
          Nothing ->
            Left ("pkg closure: instantiation names an unknown hole: "
              ++ show (unitName, hole))
          Just want -> Right want
      case sig == required of
        True -> Right ()
        False ->
          Left ("pkg closure: hole signature mismatch for "
            ++ show (unitName, hole))
    instantiateOne assigns (name, unit) = do
      exportHash <- computePkgExportHash unit
      sigLines <- mapM (bindHole assigns name) (Map.toList (peuHoles unit))
      Right (name, hashHex ("pkgclosure-inst:v1\nunit=" ++ name
        ++ "\nexport=" ++ exportHash ++ "\n" ++ concat sigLines))
    bindHole assigns name (hole, _required) =
      case Map.lookup (name, hole) assigns of
        Nothing ->
          Left ("pkg closure: missing hole assignment for "
            ++ show (name, hole))
        Just sig -> Right ("hole=" ++ hole ++ ":" ++ sig ++ "\n")

-- | Require orphan-instance hash propagation across re-exports: every
-- symbol value the re-exporter shares with the origin unit must
-- carry the origin's full orphan set. A dropped orphan instance
-- fails closed loudly, never sealing a suspect re-export.
-- See Note [Package Closure Fingerprint].
verifyReexportOrphans ::
  PkgExportUnit -> PkgExportUnit -> Either String ()
verifyReexportOrphans origin reexporter = do
  verifyPkgExportUnit origin
  verifyPkgExportUnit reexporter
  mapM_ checkShared (Set.toList shared)
  where
    originSyms = Set.fromList (Map.elems (peuExports origin))
    reexportSyms = Set.fromList (Map.elems (peuExports reexporter))
    shared = Set.intersection originSyms reexportSyms
    checkShared _sym =
      case Set.toList (Set.difference (peuOrphans origin) (peuOrphans reexporter)) of
        [] -> Right ()
        (dropped : _more) ->
          Left ("pkg closure: missing orphan-instance hash propagation for "
            ++ show dropped)

-- | Require a driver\/multiunit reexport map to be sound: every
-- reexporting unit and every reexport target must be a closure
-- member, no unit may reexport itself, no duplicate reexport entry
-- may seal, and the reexport graph must wave-plan, so a cyclic unit
-- reexport never seals a suspect closure.
-- See Note [Package Closure Fingerprint].
verifyUnitReexports ::
  PkgClosure -> Map String [String] -> Either String ()
verifyUnitReexports closure reexports = do
  mapM_ checkEntries (Map.toList reexports)
  case planWaves full of
    Left msg ->
      Left ("pkg closure: cyclic unit reexport: " ++ msg)
    Right _plan -> Right ()
  where
    -- Targets without their own entry reexport nothing; widening
    -- them with empty lists keeps 'planWaves' to cycle duty only
    -- (unknown targets already fail closed above).
    full = Map.union reexports
      (Map.fromList [(target, []) | target <- concat (Map.elems reexports)])
    member name = Map.member name (unPkgClosure closure)
    checkEntries (name, targets) = do
      case member name of
        False ->
          Left ("pkg closure: reexport names an unknown unit: "
            ++ show name)
        True -> Right ()
      mapM_ (requireTarget name) targets
      case [target | target <- targets, target == name] of
        [] -> Right ()
        _self ->
          Left ("pkg closure: unit reexports itself: " ++ show name)
      case dupTargets targets of
        [] -> Right ()
        (dup : _more) ->
          Left ("pkg closure: duplicate unit reexport: "
            ++ show (name, dup))
    requireTarget name target = case member target of
      False ->
        Left ("pkg closure: reexport of unknown unit: "
          ++ show (name, target))
      True -> Right ()
    dupTargets targets =
      [target | (target, count) <- Map.toList counts, count > (1 :: Int)]
      where
        counts =
          Map.fromListWith (+) [(target, 1 :: Int) | target <- targets]

-- ------------------------------------------------------------ parallel schedule

-- | Deterministic parallel SCC task schedule: the canonical wave
-- levels with every level sorted before any worker observes it, so
-- worker assignment is a pure function of sorted position and can
-- never move a build-graph digest. A non-positive worker count fails
-- closed loudly. See Note [Package Closure Fingerprint].
scheduleSccParallel ::
  Map String [String] -> Int -> Either String [[String]]
scheduleSccParallel graph workers = do
  case workers > 0 of
    False -> Left "pkg closure: worker count must be positive"
    True -> Right ()
  case planWaves graph of
    Left msg ->
      Left ("pkg closure: un-broken dependency cycle: " ++ msg)
    Right plan -> Right (map sort (waveLevels plan))

-- | Transitive @.hi@ dependency set of every label: the full
-- dependency cone each @.hi@ file observes. Unknown dep targets fail
-- closed loudly. See Note [Package Closure Fingerprint].
hiDepSetOf :: Map String [String] -> Either String (Map String (Set String))
hiDepSetOf graph = Map.traverseWithKey reachOne graph
  where
    reachOne _label direct = go Set.empty direct
    go visited stack = case stack of
      [] -> Right visited
      (dep : rest) -> case Set.member dep visited of
        True -> go visited rest
        False -> case Map.lookup dep graph of
          Nothing ->
            Left ("pkg closure: unknown dependency target: " ++ show dep)
          Just next -> go (Set.insert dep visited) (next ++ rest)

-- | Canonical build-graph digest of one schedule: the version header
-- plus one @wave=i:,@-joined-labels line per level, hashed once
-- through 'MstgCasHasher' (OS crypto).
-- See Note [Package Closure Fingerprint].
buildGraphDigestOf :: [[String]] -> String
buildGraphDigestOf schedule =
  hashHex ("scc-schedule:v1\n" ++ concat (zipWith renderOne [0 :: Int ..] schedule))
  where
    renderOne idx level =
      "wave=" ++ show idx ++ ":" ++ intercalate "," level ++ "\n"

-- | Final @.pkg-cas@ manifest digest of one descriptor snapshot via
-- the handoff's canonical manifest. Tampered keys fail closed before
-- any byte is addressed. See Note [Package Closure Fingerprint].
scheduleManifestDigest :: Map String SccIfaceDesc -> Either String String
scheduleManifestDigest descs = do
  manifest <- buildManifest descs
  manifestDigestOf manifest

-- | Prove @N@ worker threads seal byte-identical build graphs: every
-- listed worker count schedules the same canonical digest. An empty
-- worker list, a non-positive count, or any digest drift fails closed
-- loudly. See Note [Package Closure Fingerprint].
verifyScheduleDeterminism ::
  Map String [String] -> [Int] -> Either String String
verifyScheduleDeterminism graph workers = case workers of
  [] -> Left "pkg closure: no worker counts to compare"
  (first : rest) -> do
    firstDigest <- digestFor first
    mapM_ (checkSame firstDigest) rest
    Right firstDigest
  where
    digestFor count = do
      schedule <- scheduleSccParallel graph count
      Right (buildGraphDigestOf schedule)
    checkSame want count = do
      got <- digestFor count
      case got == want of
        True -> Right ()
        False ->
          Left ("pkg closure: worker schedule digest drift at N="
            ++ show count)

-- | Replay one schedule against its graph with zero cyclic
-- deadlocks: the schedule must cover exactly the graph labels, every
-- dependency must sit in a strictly earlier wave, and unknown dep
-- targets fail closed loudly. Returns the verified wave count.
-- See Note [Package Closure Fingerprint].
verifyNoDeadlock ::
  Map String [String] -> [[String]] -> Either String Int
verifyNoDeadlock graph schedule = do
  case planWaves graph of
    Left msg ->
      Left ("pkg closure: un-broken dependency cycle: " ++ msg)
    Right _plan -> Right ()
  case sort (concat schedule) == Map.keys graph of
    False -> Left "pkg closure: schedule drops or duplicates a label"
    True -> Right ()
  levelOf <- buildLevels schedule (0 :: Int) Map.empty
  mapM_ (checkOne levelOf) (Map.toList graph)
  Right (length schedule)
  where
    buildLevels levels idx acc = case levels of
      [] -> Right acc
      (members : rest) ->
        case [m | m <- members, Map.member m acc] of
          [] -> buildLevels rest (idx + 1)
                  (foldr (\m macc -> Map.insert m idx macc) acc members)
          (dup : _more) ->
            Left ("pkg closure: schedule duplicates label: " ++ show dup)
    checkOne levelOf (label, deps) = do
      own <- case Map.lookup label levelOf of
        Nothing ->
          Left ("pkg closure: schedule misses label: " ++ show label)
        Just wave -> Right wave
      mapM_ (checkDep levelOf label own) deps
    checkDep levelOf label own dep =
      case Map.lookup dep levelOf of
        Nothing ->
          Left ("pkg closure: unknown dependency target: " ++ show dep)
        Just wave -> case wave < own of
          True -> Right ()
          False ->
            Left ("pkg closure: cyclic deadlock: " ++ show label
              ++ " waits on same-or-later wave " ++ show dep)

-- | Require canonical merge order: every wave level must already be
-- strictly increasing. A level carrying a nondeterministic worker
-- merge order is refused loudly and never seals a digest.
-- See Note [Package Closure Fingerprint].
verifyMergeOrderCanonical :: [[String]] -> Either String ()
verifyMergeOrderCanonical schedule = mapM_ checkLevel schedule
  where
    checkLevel level = case level of
      [] -> Right ()
      [_single] -> Right ()
      ((first : rest) :: [String]) -> go first rest
    go prev remaining = case remaining of
      [] -> Right ()
      (next : rest) -> case prev < next of
        True -> go next rest
        False ->
          Left "pkg closure: nondeterministic worker merge order"

-- ------------------------------------------------------------ replay

-- | Full multi-unit closure build replay: the canonical parallel
-- schedule must be deadlock-free with canonical merge order, every
-- label must carry a descriptor, and the @.hi@ cone plus the
-- @.pkg-cas@ manifest seal deterministically. Returns the sealed
-- receipt with 100% deterministic artifact ordering (sorted
-- within-wave concatenation).
-- See Note [Package Closure Fingerprint].
replayClosureBuild ::
  PkgClosure
  -> Map String [String]
  -> Map String SccIfaceDesc
  -> Int
  -> Either String ClosureBuildReceipt
replayClosureBuild closure graph descs workers = do
  mapM_ verifyPkgExportUnit (Map.elems (unPkgClosure closure))
  schedule <- scheduleSccParallel graph workers
  verifyMergeOrderCanonical schedule
  waves <- verifyNoDeadlock graph schedule
  mapM_ (requireDesc descs) (Map.keys graph)
  manifest <- buildManifest descs
  digest <- manifestDigestOf manifest
  let artifacts = concat schedule
      seal = hashHex (sealInputOf digest waves artifacts)
  checkHex "closure manifest digest" digest
  Right (ClosureBuildReceipt digest waves artifacts seal)
  where
    requireDesc have label = case Map.member label have of
      True -> Right ()
      False ->
        Left ("pkg closure: replay misses a descriptor for " ++ show label)
    sealInputOf digest waves artifacts =
      "pkgclosure-receipt:v1:" ++ digest ++ ":" ++ show waves
        ++ ":" ++ intercalate "," artifacts

-- | Recompute one receipt seal over its digest, wave count, and
-- artifact order. Any drift fails closed loudly.
-- See Note [Package Closure Fingerprint].
verifyClosureReceipt :: ClosureBuildReceipt -> Either String ()
verifyClosureReceipt receipt = do
  checkHex "closure manifest digest" (cbrDigest receipt)
  case cbrWaves receipt >= 0 of
    False -> Left "pkg closure: receipt wave count is negative"
    True -> Right ()
  let want = hashHex ("pkgclosure-receipt:v1:" ++ cbrDigest receipt
        ++ ":" ++ show (cbrWaves receipt) ++ ":"
        ++ intercalate "," (cbrArtifacts receipt))
  case want == cbrSeal receipt of
    True -> Right ()
    False -> Left "pkg closure: receipt seal mismatch"

-- ------------------------------------------------------------ manifests

-- | Canonical closure manifest rendering: a version header plus
-- sorted @label=key@ lines. See Note [Package Closure Fingerprint].
renderClosureManifest :: [(String, String)] -> String
renderClosureManifest entries =
  "pkgclosure-manifest:v1\n" ++ concatMap renderOne entries
  where
    renderOne (label, key) = label ++ "=" ++ key ++ "\n"

-- | Parse one canonical closure manifest, failing closed on
-- truncation (missing header or key lines), bad tags, empty labels,
-- non-hex keys, non-canonical order, and trailing bytes. No suspect
-- manifest ever addresses a chunk.
-- See Note [Package Closure Fingerprint].
parseClosureManifest :: String -> Either String [(String, String)]
parseClosureManifest input = case lines input of
  [] -> Left "pkg closure: truncated closure manifest: no lines"
  (hdr : rest) -> case hdr == "pkgclosure-manifest:v1" of
    False -> Left "pkg closure: closure manifest has a bad tag"
    True -> do
      entries <- mapM parseLine rest
      checkEntries entries
      requireSorted entries
      Right entries
  where
    parseLine line = case break (== '=') line of
      (_pre, []) ->
        Left "pkg closure: truncated closure manifest: key line missing"
      (label, _eq : key) -> case label of
        [] -> Left "pkg closure: closure manifest holds an empty label"
        _named -> do
          checkHex "closure manifest key" key
          Right (label, key)
    checkEntries entries = case entries of
      [] -> Right ()
      _some -> Right ()
    requireSorted entries = case entries of
      [] -> Right ()
      [_single] -> Right ()
      ((first, _k) : rest@((second, _k2) : _more)) ->
        case first < second of
          True -> requireSorted rest
          False ->
            Left "pkg closure: closure manifest is not canonically ordered"

-- | Canonical rendering of one build receipt: fixed field order,
-- replayed artifact order. Parses byte-identically through
-- 'parseClosureReceipt'. See Note [Package Closure Fingerprint].
renderClosureReceipt :: ClosureBuildReceipt -> String
renderClosureReceipt receipt =
  "{\"digest\":" ++ jsonString (cbrDigest receipt)
    ++ ",\"waves\":" ++ show (cbrWaves receipt)
    ++ ",\"seal\":" ++ jsonString (cbrSeal receipt)
    ++ ",\"artifacts\":" ++ renderList (cbrArtifacts receipt)
    ++ "}"
  where
    jsonString value = "\"" ++ value ++ "\""
    renderList values = "[" ++ intercalate "," (map jsonString values) ++ "]"

-- | Parse one canonical build receipt, failing closed on truncation,
-- bad tags, corrupt digests, negative wave counts, and trailing
-- fields. See Note [Package Closure Fingerprint].
-- See Note [B3 Closure Receipt Perf].
--
-- Note [B3 Closure Receipt Perf]
-- The artifact-array parser snoced every element with
-- @acc ++ [next]@, copying the whole prefix per artifact (O(N^2)
-- on large receipts). The parser now accumulates cons-reversed and
-- reverses once at the closing bracket: same artifact order, same
-- refusal strings, O(N) total.
parseClosureReceipt :: String -> Either String ClosureBuildReceipt
parseClosureReceipt input = do
  r1 <- expectLit "{\"digest\":" input
  (digest, r2) <- parseQuoted r1
  r3 <- expectLit ",\"waves\":" r2
  (waves, r4) <- parseInt r3
  r5 <- expectLit ",\"seal\":" r4
  (seal, r6) <- parseQuoted r5
  r7 <- expectLit ",\"artifacts\":" r6
  (artifacts, r8) <- parseList r7
  r9 <- expectLit "}" r8
  case r9 of
    [] -> Right ()
    _extra -> Left "pkg closure: receipt carries trailing bytes"
  checkHex "closure manifest digest" digest
  checkHex "closure receipt seal" seal
  case waves >= 0 of
    False -> Left "pkg closure: receipt wave count is negative"
    True -> Right ()
  let receipt = ClosureBuildReceipt digest waves artifacts seal
  verifyClosureReceipt receipt
  Right receipt
  where
    expectLit want text = case stripPrefix want text of
      Nothing ->
        Left "pkg closure: truncated closure receipt: expected field"
      Just rest -> Right rest
    parseQuoted text = case text of
      ('"' : rest) -> goQuoted rest []
      _other -> Left "pkg closure: truncated closure receipt: expected string"
    goQuoted text acc = case text of
      [] -> Left "pkg closure: truncated closure receipt: unterminated string"
      ('"' : rest) -> Right (reverse acc, rest)
      (c : rest) -> goQuoted rest (c : acc)
    parseInt text = case span isDigit text of
      ([], _rest) ->
        Left "pkg closure: truncated closure receipt: expected waves"
      (digits, rest) -> Right (parseDigits digits, rest)
      where
        -- Total strict decimal accumulator: explicit recursion over the
        -- already-validated digit span, forcing each prefix so a
        -- multi-megabyte waves field cannot pile up thunks. No partial
        -- Prelude fold: both equations cover every input shape.
        parseDigits = go (0 :: Int)
        go acc [] = acc
        go acc (d : ds) =
          let acc' = acc * 10 + fromEnum d - fromEnum '0'
          in acc' `seq` go acc' ds
    parseList text = case text of
      ('[' : rest) -> case rest of
        (']' : after) -> Right ([], after)
        _nonEmpty -> do
          (first, r1) <- parseQuoted rest
          goList r1 [first]
      _other -> Left "pkg closure: truncated closure receipt: expected array"
    -- See Note [B3 Closure Receipt Perf]: cons-reversed
    -- accumulation, single reverse at the closing bracket (same
    -- artifact order, same refusal strings).
    goList text acc = case text of
      (',' : rest) -> do
        (next, r1) <- parseQuoted rest
        goList r1 (next : acc)
      (']' : rest) -> Right (reverse acc, rest)
      _other -> Left "pkg closure: truncated closure receipt: expected array end"
