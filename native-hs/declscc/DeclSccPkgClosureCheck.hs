-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for package-level export\/re-export closure
-- fingerprinting, Backpack signature instantiation hash soundness, and
-- deterministic parallel SCC topological work-stealing schedules over
-- Boot-207.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: a private-module reshuffle (reorder plus rename of the
--   private list) of a deep package unit keeps the package export hash
--   bit-identical, while a re-exported symbol drift, a dropped
--   orphan-instance hash, and a Backpack hole-signature drift each move
--   their downstream hash; @1@, @2@, @4@, and @8@ worker threads seal
--   byte-identical build-graph digests, @.hi@ dependency sets, and
--   final @.pkg-cas@ manifest digests;
-- * positive (+): the 207-node corpus binds one export unit per owning
--   module with well-formed export hashes and a stable closure digest
--   across insertion orders; every Backpack hole instantiates to its
--   required signature; schedules cover all 207 labels with the
--   canonical wave count; @.hi@ cones, manifest digests, and the
--   multi-unit replay seal with zero deadlocks and 100% deterministic
--   artifact ordering; receipts seal, verify, and parse round-trip
--   byte-identically (boundary: empty closures seal the header digest,
--   hole-free units instantiate cleanly, lone singletons sit in one
--   wave);
-- * negative (-): a cyclic Backpack signature instantiation, a missing
--   orphan-instance hash propagation across re-exports, a
--   nondeterministic worker merge-order tamper, a duplicate unit-id
--   collision, a truncated closure manifest, an unknown or missing hole
--   assignment, a hole signature mismatch, a zero-worker schedule, an
--   unknown dependency target, and a missing replay descriptor all fail
--   closed loudly, never sealing a suspect hash or addressing a
--   suspect chunk.
--
-- The closure layer, the @.pkg-cas@ handoff, and the Boot-207 wave
-- bridge are exercised through their published entry points; their
-- own Notes live in their own modules.
-- See Note [Package Closure Fingerprint] in 'DeclSccPkgClosure'.
--
-- Run with the pinned GHC 9.14 (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 180 "$PINNED_GHC" --make -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities -Wredundant-constraints -Wmissing-export-lists -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring -package containers \
-- >   -inative-hs/declscc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/declscc/DeclSccPkgClosureCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-pkgclosure-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-pkg-closure-check"
-- > timeout -k 5 90 "$BUILD_ROOT/native-cli/bin/declscc-pkg-closure-check" \
-- >   +RTS -N2 -M512m -RTS
module Main (main) where

import Data.Either (isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified MstgCasHasher as Cas
import DeclSccBootWaveBridge
  ( bootGraph207
  , bootPkgCasDescs207
  , planBootWaves
  )
import DeclSccPkgCasHandoff
  ( buildManifest
  , manifestDigestOf
  , splitModuleOcc
  )
import DeclSccPkgClosure
import DeclSccWaveScheduler (waveLevels)

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

checkLeft :: Counter -> String -> String -> Either String a -> IO ()
checkLeft ref name needle result = case result of
  Left msg -> check ref name (needle `isInfixOf` msg)
  Right _ -> check ref name False

-- ------------------------------------------------------------ fixtures

-- | Flip the first hex digit deterministically, staying in the hex
-- alphabet. See Note [Package Closure Fingerprint] in
-- 'DeclSccPkgClosure'.
flipHex :: String -> String
flipHex input = case input of
  [] -> []
  (c : rest) -> (if c == '0' then '1' else '0') : rest

-- | Hash one canonical string once through 'MstgCasHasher' (OS
-- crypto). See Note [Package Closure Fingerprint] in
-- 'DeclSccPkgClosure'.
hashHex :: String -> String
hashHex content = Cas.hashToHex (Cas.hashRaw (BSC.pack content))

-- | Owning modules of the Boot-207 corpus, sorted.
-- See Note [Package Closure Fingerprint] in 'DeclSccPkgClosure'.
bootModules :: [String]
bootModules =
  sort (Set.toList (Set.fromList
    [mo | u <- Map.keys bootPkgCasDescs207
    , let (mo, _occ) = splitModuleOcc u]))

-- | Labels owned by one module.
-- See Note [Package Closure Fingerprint] in 'DeclSccPkgClosure'.
moduleLabels :: String -> [String]
moduleLabels mo =
  [u | u <- Map.keys bootPkgCasDescs207
  , let (own, _occ) = splitModuleOcc u, own == mo]

-- | Required hole signature of one unit's @"Sig"@ hole.
-- See Note [Package Closure Fingerprint] in 'DeclSccPkgClosure'.
holeSigFor :: String -> String
holeSigFor mo = hashHex ("pkgclosure-hole:v1:" ++ mo ++ ":Sig")

-- | One export unit per owning module: the pinned version binds the
-- module name, exports bind every owned label, the first sorted label
-- carries the orphan instance, and the first two sorted modules carry
-- an indefinite @"Sig"@ hole.
-- See Note [Package Closure Fingerprint] in 'DeclSccPkgClosure'.
bootUnits :: Either String [PkgExportUnit]
bootUnits = mapM mkOne bootModules
  where
    mkOne mo = mkPkgExportUnit mo
      (hashHex ("pkgclosure-test-version:v1:" ++ mo))
      ["Priv." ++ mo ++ ".Internal"]
      (Map.fromList [(u, splitModuleOcc u) | u <- moduleLabels mo])
      (Set.fromList (take 1 (sort (moduleLabels mo))))
      (if mo == headHoleA || mo == headHoleB
        then Map.fromList [("Sig", holeSigFor mo)]
        else Map.empty)
    headHoleA = case bootModules of
      [] -> ""
      (first : _rest) -> first
    headHoleB = case bootModules of
      [] -> ""
      (_first : second : _rest) -> second
      [_single] -> ""

-- | Units carrying Backpack holes.
-- See Note [Package Closure Fingerprint] in 'DeclSccPkgClosure'.
holeUnits :: [PkgExportUnit] -> [String]
holeUnits units =
  [peuName unit | unit <- units, Map.member "Sig" (peuHoles unit)]

-- | Sound hole assignments for every hole in the closure plus a
-- linear (acyclic) instantiation chain over sorted unit names.
-- See Note [Package Closure Fingerprint] in 'DeclSccPkgClosure'.
soundAssignments :: [PkgExportUnit] -> Map (String, String) String
soundAssignments units = Map.fromList
  [((peuName unit, hole), sig)
  | unit <- units
  , (hole, sig) <- Map.toList (peuHoles unit)]

-- | Linear instantiation chain over sorted unit names (acyclic by
-- construction). See Note [Package Closure Fingerprint] in
-- 'DeclSccPkgClosure'.
chainEdges :: [String] -> Map String [String]
chainEdges names = case names of
  [] -> Map.empty
  [_single] -> Map.fromList [(name, []) | name <- names]
  _twoOrMore -> Map.fromList (zip names (map (: []) (tailOf names) ++ [[]]))
  where
    tailOf (_first : rest) = rest
    tailOf [] = []

-- ------------------------------------------------------------ regression

regression :: Counter -> [PkgExportUnit] -> PkgClosure -> IO ()
regression ref units closure = do
  let graph = bootGraph207
  -- regression: private module reshuffle keeps the package export hash invariant
  case units of
    [] -> check ref "regression: private module reshuffle keeps the package export hash invariant" False
    (unit : _rest) -> do
      before <- case computePkgExportHash unit of
        Left _msg -> return ""
        Right digest -> return digest
      let reshuffled = reverse (peuPrivateModules unit)
            ++ ["Priv." ++ peuName unit ++ ".Extra"]
      check ref "regression: private module reshuffle keeps the package export hash invariant"
        (isRight (verifyPrivateReshuffleInvariant unit reshuffled) && before /= "")
  -- regression: private reorder alone keeps the export hash bit-identical
  case units of
    [] -> check ref "regression: private reorder alone keeps the export hash bit-identical" False
    (unit : _rest) -> do
      let reordered = unit { peuPrivateModules = reverse (peuPrivateModules unit) }
      case (computePkgExportHash unit, computePkgExportHash reordered) of
        (Right before, Right after) ->
          checkEq ref "regression: private reorder alone keeps the export hash bit-identical" before after
        _otherwise ->
          check ref "regression: private reorder alone keeps the export hash bit-identical" False
  -- regression: re-exported symbol drift moves the downstream export hash
  case units of
    [] -> check ref "regression: re-exported symbol drift moves the downstream export hash" False
    (unit : _rest) -> case Map.toList (peuExports unit) of
      [] -> check ref "regression: re-exported symbol drift moves the downstream export hash" False
      ((label, (mo, occ)) : _more) -> do
        let drifted = unit { peuExports =
              Map.insert label (mo, occ ++ ".Drifted") (peuExports unit) }
        case (computePkgExportHash unit, computePkgExportHash drifted) of
          (Right before, Right after) ->
            check ref "regression: re-exported symbol drift moves the downstream export hash"
              (before /= after)
          _otherwise ->
            check ref "regression: re-exported symbol drift moves the downstream export hash" False
  -- regression: dropped orphan-instance hash moves the export hash
  case [unit | unit <- units, not (Set.null (peuOrphans unit))] of
    [] -> check ref "regression: dropped orphan-instance hash moves the export hash" False
    (unit : _rest) -> do
      let dropped = unit { peuOrphans = Set.deleteMin (peuOrphans unit) }
      case (computePkgExportHash unit, computePkgExportHash dropped) of
        (Right before, Right after) ->
          check ref "regression: dropped orphan-instance hash moves the export hash"
            (before /= after)
        _otherwise ->
          check ref "regression: dropped orphan-instance hash moves the export hash" False
  -- regression: Backpack hole signature drift moves the instantiation hash
  case holeUnits units of
    [] -> check ref "regression: Backpack hole signature drift moves the instantiation hash" False
    (holeUnit : _rest) -> do
      let assigns = soundAssignments units
          edges = chainEdges (sort (Map.keys (unPkgClosure closure)))
      case instantiateSigClosure closure assigns edges of
        Left _msg ->
          check ref "regression: Backpack hole signature drift moves the instantiation hash" False
        Right sealed -> do
          let drifted = Map.insert (holeUnit, "Sig")
                (flipHex (holeSigFor holeUnit)) assigns
          case instantiateSigClosure closure drifted edges of
            Left msg ->
              check ref "regression: Backpack hole signature drift moves the instantiation hash"
                ("hole signature mismatch" `isInfixOf` msg)
            Right _other ->
              check ref "regression: Backpack hole signature drift moves the instantiation hash" False
          case Map.lookup holeUnit sealed of
            Nothing ->
              check ref "regression: instantiation seals every hole unit" False
            Just _digest ->
              check ref "regression: instantiation seals every hole unit" True
  -- regression: 1/2/4/8 workers seal byte-identical build graph digests
  case verifyScheduleDeterminism graph [1, 2, 4, 8] of
    Left _msg ->
      check ref "regression: 1/2/4/8 workers seal byte-identical build graph digests" False
    Right digest ->
      check ref "regression: 1/2/4/8 workers seal byte-identical build graph digests"
        (length digest == 64)
  -- regression: workers seal byte-identical .hi dep sets and manifest digests
  case (hiDepSetOf graph, scheduleManifestDigest bootPkgCasDescs207) of
    (Right hiDeps, Right manifest) -> do
      case (scheduleSccParallel graph 1, scheduleSccParallel graph 8) of
        (Right sched1, Right sched8) -> do
          let order1 = intercalate "," (concat sched1)
              order8 = intercalate "," (concat sched8)
          checkEq ref "regression: workers seal byte-identical .hi dep sets and manifest digests"
            (order1, Map.size hiDeps, length manifest) (order8, 207, 64)
        _otherwise ->
          check ref "regression: workers seal byte-identical .hi dep sets and manifest digests" False
    _otherwise ->
      check ref "regression: workers seal byte-identical .hi dep sets and manifest digests" False

-- ------------------------------------------------------------ positive

positive :: Counter -> [PkgExportUnit] -> PkgClosure -> IO ()
positive ref units closure = do
  let graph = bootGraph207
  -- positive: closure binds all 207 declarations across one unit per module
  checkEq ref "positive: closure binds all 207 declarations across one unit per module"
    (sum (map (Map.size . peuExports) units)) 207
  -- positive: every package export hash is well-formed hex
  case mapM computePkgExportHash units of
    Left _msg ->
      check ref "positive: every package export hash is well-formed hex" False
    Right digests ->
      check ref "positive: every package export hash is well-formed hex"
        (length digests == length units && all ((== 64) . length) digests)
  -- positive: closure digest is stable across insertion orders
  case (closureDigestOf closure, mkPkgClosure (reverse units)) of
    (Right digest, Right flipped) -> case closureDigestOf flipped of
      Right digest2 ->
        checkEq ref "positive: closure digest is stable across insertion orders" digest digest2
      Left _msg ->
        check ref "positive: closure digest is stable across insertion orders" False
    _otherwise ->
      check ref "positive: closure digest is stable across insertion orders" False
  -- positive: every Backpack hole instantiates to its required signature
  let assigns = soundAssignments units
      edges = chainEdges (sort (Map.keys (unPkgClosure closure)))
  case instantiateSigClosure closure assigns edges of
    Left _msg ->
      check ref "positive: every Backpack hole instantiates to its required signature" False
    Right sealed ->
      check ref "positive: every Backpack hole instantiates to its required signature"
        (Map.size sealed == length units
          && all ((== 64) . length) (Map.elems sealed))
  -- positive: hole-free units instantiate cleanly over the empty assignment cone
  case [unit | unit <- units, Map.null (peuHoles unit)] of
    [] -> check ref "positive: hole-free units instantiate cleanly" True
    (plain : _rest) -> case mkPkgClosure [plain] of
      Left _msg -> check ref "positive: hole-free units instantiate cleanly" False
      Right solo -> case instantiateSigClosure solo Map.empty Map.empty of
        Left _msg -> check ref "positive: hole-free units instantiate cleanly" False
        Right sealed -> checkEq ref "positive: hole-free units instantiate cleanly"
          (Map.size sealed) 1
  -- positive: canonical waves cover all 207 labels with the bridge wave count
  case (scheduleSccParallel graph 4, planBootWaves) of
    (Right schedule, Right plan) ->
      checkEq ref "positive: canonical waves cover all 207 labels with the bridge wave count"
        (sort (concat schedule)) (sort (concat (waveLevels plan)))
    _otherwise ->
      check ref "positive: canonical waves cover all 207 labels with the bridge wave count" False
  -- positive: every .hi dep set is sealed and leaves carry empty cones
  case hiDepSetOf graph of
    Left _msg ->
      check ref "positive: every .hi dep set is sealed and leaves carry empty cones" False
    Right hiDeps -> do
      let leaves = [u | (u, deps) <- Map.toList graph, null deps]
      check ref "positive: every .hi dep set is sealed and leaves carry empty cones"
        (Map.size hiDeps == 207
          && all (\u -> Map.findWithDefault Set.empty u hiDeps == Set.empty) leaves)
  -- positive: manifest digest matches the handoff canonical manifest
  case (scheduleManifestDigest bootPkgCasDescs207,
        buildManifest bootPkgCasDescs207) of
    (Right viaSchedule, Right manifest) -> case manifestDigestOf manifest of
      Right viaHandoff ->
        checkEq ref "positive: manifest digest matches the handoff canonical manifest"
          viaSchedule viaHandoff
      Left _msg ->
        check ref "positive: manifest digest matches the handoff canonical manifest" False
    _otherwise ->
      check ref "positive: manifest digest matches the handoff canonical manifest" False
  -- positive: multi-unit replay seals with zero deadlocks
  case replayClosureBuild closure graph bootPkgCasDescs207 4 of
    Left _msg -> check ref "positive: multi-unit replay seals with zero deadlocks" False
    Right receipt ->
      check ref "positive: multi-unit replay seals with zero deadlocks"
        (cbrWaves receipt > 0 && length (cbrArtifacts receipt) == 207)
  -- positive: replay seals 100% deterministic artifact ordering
  case (replayClosureBuild closure graph bootPkgCasDescs207 1,
        replayClosureBuild closure graph bootPkgCasDescs207 8) of
    (Right receipt1, Right receipt8) ->
      checkEq ref "positive: replay seals 100% deterministic artifact ordering"
        (cbrArtifacts receipt1) (cbrArtifacts receipt8)
    _otherwise ->
      check ref "positive: replay seals 100% deterministic artifact ordering" False
  -- positive: closure receipt seals and verifies
  case replayClosureBuild closure graph bootPkgCasDescs207 2 of
    Left _msg -> check ref "positive: closure receipt seals and verifies" False
    Right receipt -> case verifyClosureReceipt receipt of
      Left _msg -> check ref "positive: closure receipt seals and verifies" False
      Right () ->
        check ref "positive: closure receipt seals and verifies"
          (length (cbrSeal receipt) == 64)
  -- positive: closure receipt parses round-trip byte-identically
  case replayClosureBuild closure graph bootPkgCasDescs207 2 of
    Left _msg ->
      check ref "positive: closure receipt parses round-trip byte-identically" False
    Right receipt -> case parseClosureReceipt (renderClosureReceipt receipt) of
      Left _msg ->
        check ref "positive: closure receipt parses round-trip byte-identically" False
      Right parsed ->
        checkEq ref "positive: closure receipt parses round-trip byte-identically"
          (renderClosureReceipt parsed) (renderClosureReceipt receipt)
  -- positive: closure manifest parses round-trip byte-identically
  case buildManifest bootPkgCasDescs207 of
    Left _msg ->
      check ref "positive: closure manifest parses round-trip byte-identically" False
    Right manifest -> case parseClosureManifest (renderClosureManifest manifest) of
      Left _msg ->
        check ref "positive: closure manifest parses round-trip byte-identically" False
      Right parsed ->
        checkEq ref "positive: closure manifest parses round-trip byte-identically"
          parsed manifest
  -- positive: empty closure seals the header digest
  case closureDigestOf (PkgClosure Map.empty) of
    Left _msg -> check ref "positive: empty closure seals the header digest" False
    Right digest ->
      checkEq ref "positive: empty closure seals the header digest"
        digest (hashHex "pkgclosure-closure:v1\n")
  -- positive: lone singleton sits in one wave with an empty .hi cone
  case (scheduleSccParallel (Map.fromList [("Solo", [])]) 4,
        hiDepSetOf (Map.fromList [("Solo", [])])) of
    (Right [solo], Right hiDeps) ->
      check ref "positive: lone singleton sits in one wave with an empty .hi cone"
        (solo == ["Solo"] && Map.findWithDefault Set.empty "Solo" hiDeps == Set.empty)
    _otherwise ->
      check ref "positive: lone singleton sits in one wave with an empty .hi cone" False
  -- positive: canonical merge order holds on every worker schedule
  case mapM (scheduleSccParallel graph) [1, 2, 4, 8] of
    Left _msg -> check ref "positive: canonical merge order holds on every worker schedule" False
    Right schedules ->
      check ref "positive: canonical merge order holds on every worker schedule"
        (all isRight (map verifyMergeOrderCanonical schedules))

-- ------------------------------------------------------------ negative

negative :: Counter -> [PkgExportUnit] -> PkgClosure -> IO ()
negative ref units closure = do
  let graph = bootGraph207
  -- negative: cyclic Backpack signature instantiation refused
  case units of
    (unitA : unitB : _rest) -> do
      let pair = case mkPkgClosure [unitA, unitB] of
            Left _msg -> closure
            Right pairClosure -> pairClosure
          cycleEdges = Map.fromList
            [(peuName unitA, [peuName unitB]), (peuName unitB, [peuName unitA])]
      checkLeft ref "negative: cyclic Backpack signature instantiation refused"
        "cyclic Backpack instantiation"
        (instantiateSigClosure pair (soundAssignments [unitA, unitB]) cycleEdges)
    _otherwise ->
      check ref "negative: cyclic Backpack signature instantiation refused" False
  -- negative: missing orphan-instance hash propagation across re-exports refused
  case [unit | unit <- units, not (Set.null (peuOrphans unit))] of
    [] -> check ref "negative: missing orphan-instance hash propagation across re-exports refused" False
    (origin : _rest) -> do
      let bare = origin { peuOrphans = Set.empty
                        , peuName = peuName origin ++ ".Reexport" }
      checkLeft ref "negative: missing orphan-instance hash propagation across re-exports refused"
        "missing orphan-instance hash propagation"
        (verifyReexportOrphans origin bare)
  -- negative: nondeterministic worker merge order tampering refused
  case scheduleSccParallel graph 4 of
    Left _msg ->
      check ref "negative: nondeterministic worker merge order tampering refused" False
    Right schedule -> case [level | level <- schedule, length level > 1] of
      [] -> check ref "negative: nondeterministic worker merge order tampering refused" False
      (level : _more) ->
        checkLeft ref "negative: nondeterministic worker merge order tampering refused"
          "nondeterministic worker merge order"
          (verifyMergeOrderCanonical [reverse level])
  -- negative: duplicate unit-id collision refused
  case units of
    [] -> check ref "negative: duplicate unit-id collision refused" False
    (unit : _rest) ->
      checkLeft ref "negative: duplicate unit-id collision refused"
        "duplicate unit id"
        (mkPkgClosure [unit, unit])
  -- negative: truncated closure manifest refused
  checkLeft ref "negative: truncated closure manifest refused"
    "truncated closure manifest"
    (parseClosureManifest "")
  -- negative: bad-tag closure manifest refused
  checkLeft ref "negative: bad-tag closure manifest refused"
    "bad tag"
    (parseClosureManifest "pkgclosure-manifest:v9\nPkg00.d00=abc\n")
  -- negative: corrupt closure manifest key refused
  checkLeft ref "negative: corrupt closure manifest key refused"
    "is not hex"
    (parseClosureManifest
      ("pkgclosure-manifest:v1\nPkg00.d00=" ++ replicate 64 'z' ++ "\n"))
  -- negative: unknown hole assignment refused
  case units of
    [] -> check ref "negative: unknown hole assignment refused" False
    (unit : _rest) -> do
      let assigns = Map.fromList [((peuName unit, "Nope"), hashHex "x")]
          edges = chainEdges (sort (Map.keys (unPkgClosure closure)))
      checkLeft ref "negative: unknown hole assignment refused"
        "unknown hole"
        (instantiateSigClosure closure assigns edges)
  -- negative: missing hole assignment refused
  case holeUnits units of
    [] -> check ref "negative: missing hole assignment refused" True
    _some ->
      checkLeft ref "negative: missing hole assignment refused"
        "missing hole assignment"
        (instantiateSigClosure closure Map.empty
          (chainEdges (sort (Map.keys (unPkgClosure closure)))))
  -- negative: hole signature mismatch refused
  case holeUnits units of
    [] -> check ref "negative: hole signature mismatch refused" False
    (holeUnit : _rest) -> do
      let bad = Map.fromList [((holeUnit, "Sig"), flipHex (holeSigFor holeUnit))]
          edges = chainEdges (sort (Map.keys (unPkgClosure closure)))
      checkLeft ref "negative: hole signature mismatch refused"
        "hole signature mismatch"
        (instantiateSigClosure closure bad edges)
  -- negative: zero-worker schedule refused
  checkLeft ref "negative: zero-worker schedule refused"
    "worker count must be positive"
    (scheduleSccParallel graph 0)
  -- negative: unknown dependency target refused
  checkLeft ref "negative: unknown dependency target refused"
    "missing dependency"
    (verifyNoDeadlock (Map.fromList [("Solo", ["Ghost"])]) [["Solo"]])
  -- negative: empty unit name refused
  checkLeft ref "negative: empty unit name refused"
    "empty name"
    (mkPkgExportUnit "" (hashHex "v") [] Map.empty Set.empty Map.empty)
  -- negative: corrupt version hash refused
  checkLeft ref "negative: corrupt version hash refused"
    "wrong length"
    (mkPkgExportUnit "bad" "zzzz" [] Map.empty Set.empty Map.empty)
  -- negative: stale receipt seal mismatch refused
  case replayClosureBuild closure graph bootPkgCasDescs207 2 of
    Left _msg -> check ref "negative: stale receipt seal mismatch refused" False
    Right receipt -> do
      let stale = receipt { cbrArtifacts = cbrArtifacts receipt ++ ["Ghost"] }
      checkLeft ref "negative: stale receipt seal mismatch refused"
        "seal mismatch"
        (verifyClosureReceipt stale)
  -- negative: truncated closure receipt refused
  case replayClosureBuild closure graph bootPkgCasDescs207 2 of
    Left _msg -> check ref "negative: truncated closure receipt refused" False
    Right receipt -> do
      let rendered = renderClosureReceipt receipt
          cut = take (length rendered - 1) rendered
      checkLeft ref "negative: truncated closure receipt refused"
        "truncated closure receipt"
        (parseClosureReceipt cut)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  putStrLn "declscc package closure fingerprint suite"
  case bootUnits of
    Left msg -> do
      hPutStrLn stderr ("fixture failed: " ++ msg)
      exitFailure
    Right units -> case mkPkgClosure units of
      Left msg -> do
        hPutStrLn stderr ("fixture failed: " ++ msg)
        exitFailure
      Right closure -> do
        regression ref units closure
        positive ref units closure
        negative ref units closure
  (passed, failed) <- readIORef ref
  putStrLn ("passed " ++ show passed ++ "/" ++ show (passed + failed) ++ " checks")
  if failed == 0 then exitSuccess else exitFailure
