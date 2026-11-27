-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for the Boot-207 cold-vs-warm incremental
-- @.hi@/CAS latency benchmark replay over
-- 'DeclSccBootWaveBridge', 'DeclSccDriverApi',
-- 'DeclSccPkgCasHandoff', and 'DeclSccWaveTiming'.
--
-- Coverage (INV-QUAL-007 triad in one suite):
--
-- * regression: an arrival-order digest over the raw 207-node wave
--   schedule drifts under a within-wave worker permutation (the
--   pre-bench differential that used to diverge), while the canonical
--   manifest absorbs the permutation; a stale CAS replay after a leaf
--   body edit used to address moved chunk bytes and now fails closed;
--   a body-only edit of the deep leaf @Pkg00.d00@ used to re-lower
--   the whole unit and now moves exactly one manifest line and
--   recompiles exactly the leaf SCC;
-- * positive (+): the cold 207-declaration corpus plans exactly 111
--   deterministic critical-path waves with the deep leaf at level 0;
--   cold sequential lowering agrees byte-for-byte with cold parallel
--   wave lowering under canonical and permuted schedules; warm leaf
--   body rebuild hits exactly @206/207@ cache reuse across one
--   touched wave; warm internal signature rebuild (@Pkg05.d08@)
--   invalidates exactly its minimal transitive cone (110 SCCs,
--   verified against an independent forward-reachability oracle);
--   warm @.hs-boot@-kind rebuild invalidates exactly the same cone
--   with zero-copy stability on the reuse set; the driver seals a
--   four-package closure, plans and replays incrementally, and
--   round-trips plan and receipt JSON byte-identically; cold
--   sequential, cold parallel, and incremental CAS replay plans agree
--   100% on every reused chunk key; wave-timing receipts seal and
--   parse round-trip byte-identically (boundary: empty seeds
--   invalidate nothing, no-change cutovers reuse all 207);
-- * negative (-): an un-declared worker concurrency race across the
--   wave barrier, a stale CAS hit under a @.hs-boot@ kind change, a
--   tampered wave-timing receipt seal (seal flip, wave-count move,
--   truncation, trailing bytes, negative stamp, bad digest), and
--   incomplete graph coverage (dropped wave, missing descriptor,
--   empty plan, unknown edit label) all fail closed loudly, never
--   sealing a suspect schedule or addressing a suspect chunk.
--
-- The driver query surface, the package-CAS handoff, and the
-- Boot-207 wave cut-over bridge are exercised through their
-- published entry points; their own Notes live in their own
-- modules. See Note [Wave Timing Receipts] in 'DeclSccWaveTiming'.
--
-- Run with the pinned GHC 9.14 (never on the local laptop), e.g.:
--
-- > PINNED_GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- > timeout -k 10 180 "$PINNED_GHC" --make -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities -Wredundant-constraints -Wmissing-export-lists -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring -package containers \
-- >   -inative-hs/declscc -inative-hs/mstg -inative-hs/jstg \
-- >   -main-is Main native-hs/declscc/DeclSccWaveBenchCheck.hs \
-- >   -outputdir "$BUILD_ROOT/native-cli/declscc-wavebench-obj" \
-- >   -o "$BUILD_ROOT/native-cli/bin/declscc-wave-bench-check"
-- > timeout -k 5 90 "$BUILD_ROOT/native-cli/bin/declscc-wave-bench-check" \
-- >   +RTS -N2 -M512m -RTS
module Main (main) where

import Data.Either (isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC
import System.CPUTime (getCPUTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified MstgCasHasher as Cas
import DeclSccBootWaveBridge
  ( BootEditKind (..)
  , applyBootEdit
  , bootAbiHashes207
  , bootAbiRecords207
  , bootGraph207
  , bootPkgCasDescs207
  , bootPkgCasExports207
  , bootPkgCasSeals207
  , lowerWaveParallel
  , planBootInvalidation
  , planBootWaves
  , renderBootBlob
  )
import DeclSccDriverApi
  ( BuildReceipt (..)
  , DriverClosure (..)
  , DriverPackage (..)
  , IncrementalPlan (..)
  , closureAbiOf
  , mkDriverClosure
  , mkDriverPackage
  , parsePlanJson
  , parseReceiptJson
  , planIncrementalBuild
  , renderPlanJson
  , renderReceiptJson
  , replayBuildReceipt
  , verifyReceiptFresh
  , verifyUnitClosure
  )
import DeclSccPkgCasHandoff
  ( PkgCasEditKind (..)
  , SccIfaceDesc (..)
  , applyPkgCasEdit
  , bootSccDesc
  , buildManifest
  , manifestDigestOf
  , planPkgCasReuse
  , sealModuleBoot
  , splitModuleOcc
  , verifyStableKeysUnderSchedule
  )
import DeclSccWaveScheduler
  ( WavePlan (..)
  , verifyDeterministicDigest
  , verifyReceiptHex
  , verifyWaveSchedule
  , waveCount
  , waveDigestOf
  , waveLevelOf
  , waveLevels
  )
import DeclSccWaveTiming
  ( WaveBenchReport (..)
  , WaveTimingReceipt (..)
  , benchWarm
  , cacheHitMeetsFloor
  , cacheHits
  , coldWaveCost
  , parseWaveTimingReceipt
  , renderWaveTimingReceipt
  , sealWaveTiming
  , stableReuseLines
  , touchedWaves
  , verifyWaveTimingReceipt
  )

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

-- ------------------------------------------------------------ oracles

-- | Arrival-order digest over a raw execution schedule: the
-- pre-bench differential that drifts whenever worker threads
-- permute within-wave order.
naiveArrivalDigest :: [[String]] -> String
naiveArrivalDigest schedule =
  Cas.hashToHex (Cas.hashRaw (BSC.pack (concat (concat schedule))))

-- | Permute every wave in place (a real swap on the width-2+
-- barrier waves).
permuteWaves :: [[String]] -> [[String]]
permuteWaves = map reverse

-- | Independent forward-reachability oracle over the label graph:
-- the transitive dependent cone of a seed set, implemented locally
-- in the check (never reusing the handoff's own cone code).
forwardCone :: Map String [String] -> Set String -> Set String
forwardCone graph seeds = go seeds (Set.toList seeds)
  where
    dependents =
      Map.fromListWith (++) [(d, [u]) | (u, ds) <- Map.toList graph, d <- ds]
    go visited [] = visited
    go visited (m : rest) =
      let next =
            filter (`Set.notMember` visited) (Map.findWithDefault [] m dependents)
          visitedNow = foldr Set.insert visited next
      in go visitedNow (rest ++ next)

-- | Count differing manifest lines between two snapshots
-- positionally (manifests render sorted by label).
manifestDiffCount :: [(String, String)] -> [(String, String)] -> Int
manifestDiffCount oldEntries newEntries =
  length (filter id (zipWith (/=) oldEntries newEntries))

-- ------------------------------------------------------------ fixtures

-- | Pinned version hash of one driver package.
pkgVersion :: String -> String
pkgVersion name =
  Cas.hashToHex (Cas.hashRaw (BSC.pack ("driver-pkg-version:v1:" ++ name)))

-- | Sealed ABI hash of one driver package.
pkgAbi :: String -> String
pkgAbi name =
  Cas.hashToHex (Cas.hashRaw (BSC.pack ("driver-pkg-abi:v1:" ++ name)))

-- | Two-digit padding for package indices.
pad2 :: Int -> String
pad2 n = case show n of
  [c] -> ['0', c]
  s -> s

-- | True when a label belongs to a package index in the closed
-- range.
inPkg :: Int -> Int -> String -> Bool
inPkg lo hi label =
  any (`isPrefixOf` label) ["Pkg" ++ pad2 n ++ "." | n <- [lo .. hi]]

-- | Restrict descriptors to labels kept by the predicate.
selectDescs ::
  (String -> Bool) -> Map String SccIfaceDesc -> Map String SccIfaceDesc
selectDescs keep descs = Map.filterWithKey (\u _desc -> keep u) descs

-- | Seal one driver package, reporting failure loudly.
mkPkg :: String -> Map String SccIfaceDesc -> Either String DriverPackage
mkPkg name descs = mkDriverPackage name (pkgVersion name) (pkgAbi name) descs

-- | The four-package driver closure: @base@ owns @Pkg00-02@,
-- @ghc-prim@ owns @Pkg03-05@, @boot-207@ owns @Pkg06-11@, and the
-- user home owns @Main.*@.
mkClosure :: Either String DriverClosure
mkClosure = do
  base <- mkPkg "base" (selectDescs (inPkg 0 2) bootPkgCasDescs207)
  prim <- mkPkg "ghc-prim" (selectDescs (inPkg 3 5) bootPkgCasDescs207)
  boot <- mkPkg "boot-207" (selectDescs (inPkg 6 11) bootPkgCasDescs207)
  home <- mkPkg "user-home" (selectDescs ("Main." `isPrefixOf`) bootPkgCasDescs207)
  mkDriverClosure [base, prim, boot, home]

-- | The same closure with package insertion permuted: the canonical
-- seal must not observe it.
mkClosurePermuted :: Either String DriverClosure
mkClosurePermuted = do
  base <- mkPkg "base" (selectDescs (inPkg 0 2) bootPkgCasDescs207)
  prim <- mkPkg "ghc-prim" (selectDescs (inPkg 3 5) bootPkgCasDescs207)
  boot <- mkPkg "boot-207" (selectDescs (inPkg 6 11) bootPkgCasDescs207)
  home <- mkPkg "user-home" (selectDescs ("Main." `isPrefixOf`) bootPkgCasDescs207)
  mkDriverClosure [home, boot, prim, base]

-- | Implementation arity map sealed by the descriptors.
sealedArities :: Map String SccIfaceDesc -> Map String Int
sealedArities descs = Map.map sidArity descs

-- | Implementation exported-type map sealed by the descriptors.
sealedTypes :: Map String SccIfaceDesc -> Map String String
sealedTypes descs = Map.map sidTypeDigest descs

-- | Mirror an exported-signature edit of one declaration at the
-- @.pkg-cas@ descriptor level: rebake exactly the interface hash
-- (the exported-type digest follows it under a distinct tag),
-- matching 'applyBootEdit' 'BootInterfaceEdit' at the ABI-record
-- level. Fails closed on unknown labels.
sigEditDescs ::
  String -> Map String SccIfaceDesc -> Either String (Map String SccIfaceDesc)
sigEditDescs label descs = case Map.lookup label descs of
  Nothing ->
    Left "wave bench: signature edit targets an unknown declaration"
  Just desc ->
    let (mo, _occ) = splitModuleOcc label
        newIface =
          Cas.hashToHex (Cas.hashRaw (BSC.pack (sidIface desc ++ ":iface-edit:1")))
    in Right (Map.insert label
         (bootSccDesc label newIface (sidBody desc) (sealModuleBoot mo)) descs)

-- | A racing worker schedule: the head of wave 1 is promoted across
-- the wave-0 barrier without declaring the dependency. No barrier
-- may ever seal this schedule.
raceSchedule :: [[String]] -> [[String]]
raceSchedule canonical = case canonical of
  (w0 : w1 : rest) -> case w1 of
    (m : ms) -> (w0 ++ [m]) : ms : rest
    [] -> canonical
  _other -> canonical

-- ------------------------------------------------------------ cold corpus

testCold :: Counter -> IO (Maybe WavePlan)
testCold ref = case planBootWaves of
  Left msg -> do
    check ref "positive: Boot-207 corpus plans waves" False
    hPutStrLn stderr ("  " ++ msg)
    return Nothing
  Right plan -> do
    check ref "positive: Boot-207 corpus plans waves" True
    checkEq ref "positive: Boot-207 graph holds 207 declarations"
      207 (Map.size bootGraph207)
    checkEq ref "positive: cold parallel critical path is 111 waves"
      111 (waveCount plan)
    checkEq ref "positive: cold wave cost model reports 111 waves"
      111 (coldWaveCost plan)
    checkEq ref "positive: waves cover all 207 declarations"
      (Map.keysSet bootGraph207)
      (Set.fromList (concat (waveLevels plan)))
    checkEq ref "positive: deep leaf sits at level 0"
      (Just 0) (Map.lookup "Pkg00.d00" (waveLevelOf plan))
    check ref "positive: every wave is canonically sorted"
      (all (\wave -> wave == sort wave) (waveLevels plan))
    check ref "positive: canonical schedule verifies"
      (isRight (verifyWaveSchedule plan bootGraph207))
    case (renderBootBlob plan bootAbiHashes207,
          lowerWaveParallel plan bootAbiHashes207 (waveLevels plan)) of
      (Right seqBlob, Right parBlob) -> do
        checkEq ref "positive: cold sequential agrees byte-for-byte with cold parallel wave"
          seqBlob parBlob
        case lowerWaveParallel plan bootAbiHashes207 (permuteWaves (waveLevels plan)) of
          Left msg -> do
            check ref "positive: permuted parallel wave agrees byte-for-byte" False
            hPutStrLn stderr ("  " ++ msg)
          Right parPermuted ->
            checkEq ref "positive: permuted parallel wave agrees byte-for-byte"
              seqBlob parPermuted
      (seqRes, parRes) -> do
        check ref "positive: cold sequential agrees byte-for-byte with cold parallel wave" False
        case seqRes of
          Left msg -> hPutStrLn stderr ("  seq: " ++ msg)
          Right _ -> return ()
        case parRes of
          Left msg -> hPutStrLn stderr ("  par: " ++ msg)
          Right _ -> return ()
    check ref "positive: cold parallel digest is permutation-stable"
      (isRight (verifyDeterministicDigest plan bootAbiHashes207
        (permuteWaves (waveLevels plan))))
    case waveDigestOf plan bootAbiHashes207 of
      Left _msg ->
        check ref "positive: cold digest is well-formed hex" False
      Right digest ->
        check ref "positive: cold digest is well-formed hex"
          (isRight (verifyReceiptHex digest))
    return (Just plan)

-- ------------------------------------------------------------ regression

testRegression :: Counter -> DriverClosure -> WavePlan -> IO ()
testRegression ref coldClosure plan = do
  let canonical = waveLevels plan
      permuted = permuteWaves canonical
  -- REGRESSION: the pre-bench arrival-order digest drifts under the
  -- same within-wave permutation the canonical manifest absorbs.
  check ref "regression: naive arrival-order digest drifts under permutation"
    (naiveArrivalDigest canonical /= naiveArrivalDigest permuted)
  check ref "regression: canonical manifest absorbs the permutation"
    (isRight (verifyStableKeysUnderSchedule plan
      bootPkgCasDescs207 canonical permuted))
  -- REGRESSION: a stale CAS replay after a leaf body edit used to
  -- address moved chunk bytes; the handoff now refuses the replay
  -- before any byte moves.
  case (applyPkgCasEdit PkgCasBodyEdit "Pkg00.d00" bootPkgCasDescs207,
        planIncrementalBuild coldClosure bootGraph207
          bootPkgCasDescs207 bootPkgCasDescs207 11) of
    (Right edited, Right coldPlan) ->
      checkLeft ref "regression: stale CAS replay after a chunk edit refused"
        "stale"
        (replayBuildReceipt coldPlan edited)
    _otherwise -> do
      check ref "regression: stale CAS replay after a chunk edit refused" False
      hPutStrLn stderr "  regression fixtures failed to seal"
  -- REGRESSION: a body-only edit of the deep leaf used to re-lower
  -- the whole unit; the bench moves exactly one manifest line and
  -- recompiles exactly the leaf SCC.
  case applyPkgCasEdit PkgCasBodyEdit "Pkg00.d00" bootPkgCasDescs207 of
    Left msg -> do
      check ref "regression: leaf body edit moves exactly one manifest line" False
      hPutStrLn stderr ("  " ++ msg)
    Right edited -> do
      case (buildManifest bootPkgCasDescs207, buildManifest edited) of
        (Right coldManifest, Right warmManifest) ->
          checkEq ref "regression: leaf body edit moves exactly one manifest line"
            1 (manifestDiffCount coldManifest warmManifest)
        _otherwise ->
          check ref "regression: leaf body edit moves exactly one manifest line" False
      case planPkgCasReuse bootGraph207 bootPkgCasExports207
             bootPkgCasDescs207 edited of
        Left msg -> do
          check ref "regression: leaf body edit recompiles exactly the leaf SCC" False
          hPutStrLn stderr ("  " ++ msg)
        Right (reuse, recompile) -> do
          checkEq ref "regression: leaf body edit recompiles exactly the leaf SCC"
            (Set.singleton "Pkg00.d00") recompile
          checkEq ref "regression: leaf body edit reuses 206 of 207 chunks"
            206 (Set.size reuse)

-- ------------------------------------------------------------ warm positive

testWarmLeafBody :: Counter -> DriverClosure -> WavePlan -> IO ()
testWarmLeafBody ref closure plan = do
  case (applyBootEdit BootBodyEdit "Pkg00.d00" bootAbiRecords207,
        applyPkgCasEdit PkgCasBodyEdit "Pkg00.d00" bootPkgCasDescs207) of
    (Right newRecs, Right newDescs) -> do
      check ref "positive: warm leaf-body snapshots seal" True
      case planBootInvalidation bootGraph207 bootAbiRecords207 newRecs of
        Left msg -> do
          check ref "positive: warm leaf-body recompiles exactly its SCC" False
          hPutStrLn stderr ("  " ++ msg)
        Right recompile ->
          checkEq ref "positive: warm leaf-body recompiles exactly its SCC"
            (Set.singleton "Pkg00.d00") recompile
      case planPkgCasReuse bootGraph207 bootPkgCasExports207
             bootPkgCasDescs207 newDescs of
        Left msg -> do
          check ref "positive: warm leaf-body CAS plan recompiles exactly its SCC" False
          hPutStrLn stderr ("  " ++ msg)
        Right (reuse, recompile) -> do
          checkEq ref "positive: warm leaf-body CAS plan recompiles exactly its SCC"
            (Set.singleton "Pkg00.d00") recompile
          checkEq ref "positive: warm leaf-body cache hits read 206 of 207"
            (206, 207) (cacheHits reuse 207)
          check ref "positive: warm leaf-body clears its 206/207 hit floor"
            (isRight (cacheHitMeetsFloor reuse 207 206 207))
          checkEq ref "positive: warm leaf-body touches exactly one wave"
            1 (touchedWaves plan recompile)
          let report = benchWarm plan "digest-unused" reuse recompile 207
          checkEq ref "positive: warm leaf-body report seals 111 cold waves"
            111 (wbrColdWaves report)
          checkEq ref "positive: warm leaf-body report seals one touched wave"
            1 (wbrTouchedWaves report)
          checkEq ref "positive: warm leaf-body report seals its hit ratio"
            (206, 207) (wbrHitNum report, wbrHitDen report)
          case (buildManifest bootPkgCasDescs207, buildManifest newDescs) of
            (Right coldManifest, Right warmManifest) -> do
              let oldKeys = Map.fromList coldManifest
                  newKeys = Map.fromList warmManifest
              check ref "positive: incremental CAS replay agrees 100% on the reuse set"
                (stableReuseLines oldKeys newKeys reuse)
              checkEq ref "positive: every reused key agrees bit-for-bit"
                (Set.size reuse)
                (length [label | label <- Set.toList reuse,
                                 Map.lookup label oldKeys == Map.lookup label newKeys])
            _otherwise ->
              check ref "positive: incremental CAS replay agrees 100% on the reuse set" False
      -- The driver replays the same warm schedule through sealed plans.
      case planIncrementalBuild closure bootGraph207
             bootPkgCasDescs207 newDescs 12 of
        Left msg -> do
          check ref "positive: warm driver plan seals the leaf-body manifest" False
          hPutStrLn stderr ("  " ++ msg)
        Right warmPlan -> do
          check ref "positive: warm driver plan seals the leaf-body manifest" True
          checkEq ref "positive: warm driver manifest covers 207 declarations"
            207 (length (ipManifest warmPlan))
          case replayBuildReceipt warmPlan newDescs of
            Left msg -> do
              check ref "positive: warm driver receipt replays the leaf-body manifest" False
              hPutStrLn stderr ("  " ++ msg)
            Right receipt -> do
              check ref "positive: warm driver receipt replays the leaf-body manifest" True
              check ref "positive: warm driver receipt verifies fresh"
                (isRight (verifyReceiptFresh warmPlan receipt))
              case buildManifest newDescs of
                Left _msg ->
                  check ref "positive: replay chunks equal the incremental manifest" False
                Right warmManifest ->
                  checkEq ref "positive: replay chunks equal the incremental manifest"
                    warmManifest (brChunks receipt)
    _otherwise ->
      check ref "positive: warm leaf-body snapshots seal" False

testWarmInternalSig :: Counter -> WavePlan -> IO ()
testWarmInternalSig ref plan = do
  case (applyBootEdit BootInterfaceEdit "Pkg05.d08" bootAbiRecords207,
        sigEditDescs "Pkg05.d08" bootPkgCasDescs207) of
    (Right newRecs, Right newDescs) -> do
      check ref "positive: warm internal-signature snapshots seal" True
      let cone = forwardCone bootGraph207 (Set.singleton "Pkg05.d08")
      checkEq ref "positive: internal signature cone holds 110 declarations"
        110 (Set.size cone)
      case planBootInvalidation bootGraph207 bootAbiRecords207 newRecs of
        Left msg -> do
          check ref "positive: bridge invalidates exactly the cone" False
          hPutStrLn stderr ("  " ++ msg)
        Right recompile ->
          checkEq ref "positive: bridge invalidates exactly the cone"
            cone recompile
      case planPkgCasReuse bootGraph207 bootPkgCasExports207
             bootPkgCasDescs207 newDescs of
        Left msg -> do
          check ref "positive: CAS invalidates exactly the cone" False
          hPutStrLn stderr ("  " ++ msg)
        Right (reuse, recompile) -> do
          checkEq ref "positive: CAS invalidates exactly the cone"
            cone recompile
          checkEq ref "positive: internal signature reuses 97 of 207 chunks"
            (97, 207) (cacheHits reuse 207)
          check ref "positive: internal rebuild touches fewer than 111 waves"
            (touchedWaves plan recompile < 111)
          checkEq ref "positive: internal rebuild touches its cone waves"
            (touchedWaves plan recompile) (touchedWaves plan cone)
    _otherwise ->
      check ref "positive: warm internal-signature snapshots seal" False

testWarmBootKind :: Counter -> WavePlan -> IO ()
testWarmBootKind ref plan = do
  case applyPkgCasEdit PkgCasBootEdit "Pkg05.d08" bootPkgCasDescs207 of
    Left msg -> do
      check ref "positive: warm .hs-boot-kind snapshot seals" False
      hPutStrLn stderr ("  " ++ msg)
    Right newDescs -> do
      check ref "positive: warm .hs-boot-kind snapshot seals" True
      let cone = forwardCone bootGraph207 (Set.singleton "Pkg05.d08")
      case planPkgCasReuse bootGraph207 bootPkgCasExports207
             bootPkgCasDescs207 newDescs of
        Left msg -> do
          check ref "positive: .hs-boot-kind edit invalidates exactly its cone" False
          hPutStrLn stderr ("  " ++ msg)
        Right (reuse, recompile) -> do
          checkEq ref "positive: .hs-boot-kind edit invalidates exactly its cone"
            cone recompile
          case (buildManifest bootPkgCasDescs207, buildManifest newDescs) of
            (Right coldManifest, Right warmManifest) ->
              check ref "positive: boot-kind reuse set keeps zero-copy stability"
                (stableReuseLines (Map.fromList coldManifest)
                  (Map.fromList warmManifest) reuse)
            _otherwise ->
              check ref "positive: boot-kind reuse set keeps zero-copy stability" False
      check ref "positive: boot-kind schedule keeps the 111-wave barrier plan"
        (isRight (verifyWaveSchedule plan bootGraph207))

testDriver :: Counter -> DriverClosure -> IO ()
testDriver ref closure = do
  check ref "positive: driver closure seals four packages" True
  checkEq ref "positive: driver closure names its units canonically"
    ["base", "boot-207", "ghc-prim", "user-home"]
    (Map.keys (dcPackages closure))
  check ref "positive: unit closure verifies against its boot seals"
    (isRight (verifyUnitClosure closure bootPkgCasSeals207
      (sealedArities bootPkgCasDescs207)
      (sealedTypes bootPkgCasDescs207)))
  case mkClosurePermuted of
    Left _msg ->
      check ref "positive: permuted insertion seals the same ABI" False
    Right permuted ->
      checkEq ref "positive: permuted insertion seals the same ABI"
        (closureAbiOf closure) (closureAbiOf permuted)
  case planIncrementalBuild closure bootGraph207
         bootPkgCasDescs207 bootPkgCasDescs207 11 of
    Left msg -> do
      check ref "positive: cold driver plan seals 207 declarations" False
      hPutStrLn stderr ("  " ++ msg)
    Right coldPlan -> do
      check ref "positive: cold driver plan seals 207 declarations" True
      checkEq ref "positive: cold driver manifest covers 207 declarations"
        207 (length (ipManifest coldPlan))
      case manifestDigestOf (ipManifest coldPlan) of
        Left _msg ->
          check ref "positive: cold plan digest matches the manifest digest" False
        Right digest ->
          checkEq ref "positive: cold plan digest matches the manifest digest"
            digest (ipDigest coldPlan)
      case replayBuildReceipt coldPlan bootPkgCasDescs207 of
        Left msg -> do
          check ref "positive: cold driver receipt replays cleanly" False
          hPutStrLn stderr ("  " ++ msg)
        Right receipt -> do
          check ref "positive: cold driver receipt replays cleanly" True
          check ref "positive: cold driver receipt verifies fresh"
            (isRight (verifyReceiptFresh coldPlan receipt))
      checkEq ref "positive: plan JSON round-trips byte-identically"
        (Right (renderPlanJson coldPlan))
        (case parsePlanJson (renderPlanJson coldPlan) of
          Left msg -> Left msg
          Right plan -> Right (renderPlanJson plan))
      case replayBuildReceipt coldPlan bootPkgCasDescs207 of
        Left _msg ->
          check ref "positive: receipt JSON round-trips byte-identically" False
        Right receipt ->
          checkEq ref "positive: receipt JSON round-trips byte-identically"
            (Right (renderReceiptJson receipt))
            (case parseReceiptJson (renderReceiptJson receipt) of
              Left msg -> Left msg
              Right parsed -> Right (renderReceiptJson parsed))
  -- Boundary: empty seeds invalidate nothing; no-change cutovers
  -- reuse everything and recompile nothing.
  checkEq ref "positive: empty seed invalidates nothing"
    Set.empty (forwardCone bootGraph207 Set.empty)
  case planPkgCasReuse bootGraph207 bootPkgCasExports207
         bootPkgCasDescs207 bootPkgCasDescs207 of
    Left _msg ->
      check ref "positive: no-change cutover reuses everything" False
    Right (reuse, recompile) -> do
      checkEq ref "positive: no-change cutover reuses everything"
        (Map.keysSet bootGraph207) reuse
      checkEq ref "positive: no-change cutover recompiles nothing"
        Set.empty recompile

testTimingReceipts :: Counter -> WavePlan -> IO ()
testTimingReceipts ref plan = do
  case (renderBootBlob plan bootAbiHashes207,
        manifestDigestOf (case buildManifest bootPkgCasDescs207 of
          Right manifest -> manifest
          Left _msg -> [])) of
    (Right _seqBlob, Right digest) -> do
      case sealWaveTiming 111 digest 11 of
        Left msg -> do
          check ref "positive: cold wave-timing receipt seals" False
          hPutStrLn stderr ("  " ++ msg)
        Right receipt -> do
          check ref "positive: cold wave-timing receipt seals" True
          checkEq ref "positive: cold receipt records the 111-wave critical path"
            111 (wtrWaves receipt)
          check ref "positive: sealed receipt verifies"
            (isRight (verifyWaveTimingReceipt receipt))
          checkEq ref "positive: receipt rendering parses round-trip byte-identically"
            (Right (renderWaveTimingReceipt receipt))
            (case parseWaveTimingReceipt (renderWaveTimingReceipt receipt) of
              Left msg -> Left msg
              Right parsed -> Right (renderWaveTimingReceipt parsed))
          case sealWaveTiming 1 digest 12 of
            Left _msg ->
              check ref "positive: warm leaf receipt seals one touched wave" False
            Right warm ->
              checkEq ref "positive: warm leaf receipt seals one touched wave"
                1 (wtrWaves warm)
    _otherwise ->
      check ref "positive: cold wave-timing receipt seals" False

-- ------------------------------------------------------------ negative

testNegative :: Counter -> DriverClosure -> WavePlan -> IO ()
testNegative ref closure plan = do
  let canonical = waveLevels plan
      race = raceSchedule canonical
  check ref "negative: racing schedule differs from the canonical plan"
    (race /= canonical)
  -- An un-declared worker concurrency race across the wave barrier
  -- never seals a lowering blob.
  checkLeft ref "negative: un-declared worker race across the wave barrier refused"
    "regroups"
    (lowerWaveParallel plan bootAbiHashes207 race)
  checkLeft ref "negative: raced wave plan breaks the barrier order"
    "strictly earlier"
    (verifyWaveSchedule (WavePlan race) bootGraph207)
  -- A stale CAS hit under a @.hs-boot@ kind change never addresses
  -- moved chunk bytes.
  case (applyPkgCasEdit PkgCasBootEdit "Pkg05.d08" bootPkgCasDescs207,
        planIncrementalBuild closure bootGraph207
          bootPkgCasDescs207 bootPkgCasDescs207 11) of
    (Right bootEdited, Right coldPlan) ->
      checkLeft ref "negative: stale CAS hit under .hs-boot kind change refused"
        "stale"
        (replayBuildReceipt coldPlan bootEdited)
    _otherwise ->
      check ref "negative: stale CAS hit under .hs-boot kind change refused" False
  -- Tampered wave-timing receipt seals never authenticate a schedule.
  case manifestDigestOf (case buildManifest bootPkgCasDescs207 of
        Right manifest -> manifest
        Left _msg -> []) of
    Left _msg ->
      check ref "negative: tampered wave-timing receipt seal refused" False
    Right digest -> case sealWaveTiming 111 digest 11 of
      Left _msg ->
        check ref "negative: tampered wave-timing receipt seal refused" False
      Right receipt -> do
        let seal = wtrSeal receipt
            flipped = case seal of
              (c : cs) -> ((if c == 'a' then 'b' else 'a') : cs)
              [] -> []
        checkLeft ref "negative: tampered wave-timing receipt seal refused"
          "seal mismatch"
          (verifyWaveTimingReceipt (receipt { wtrSeal = flipped }))
        checkLeft ref "negative: moved wave count breaks the receipt seal"
          "seal mismatch"
          (verifyWaveTimingReceipt (receipt { wtrWaves = wtrWaves receipt + 1 }))
        checkLeft ref "negative: truncated timing receipt refused"
          "truncated"
          (parseWaveTimingReceipt (take 20 (renderWaveTimingReceipt receipt)))
        checkLeft ref "negative: trailing bytes on a timing receipt refused"
          "trailing"
          (parseWaveTimingReceipt (renderWaveTimingReceipt receipt ++ "x"))
  checkLeft ref "negative: negative stamp never seals a receipt"
    "negative"
    (sealWaveTiming 111 (replicate 64 'a') (-1))
  checkLeft ref "negative: bad digest never seals a receipt"
    "wrong length"
    (sealWaveTiming 111 "abc" 11)
  -- Incomplete graph coverage never schedules or reuses suspect work.
  checkLeft ref "negative: dropped wave never seals a lowering blob"
    "regroups"
    (lowerWaveParallel plan bootAbiHashes207
      (take (length canonical - 1) canonical))
  checkLeft ref "negative: missing descriptor never plans reuse"
    "missing SCC descriptor"
    (planPkgCasReuse bootGraph207 bootPkgCasExports207
      (Map.delete "Pkg05.d08" bootPkgCasDescs207) bootPkgCasDescs207)
  checkLeft ref "negative: empty plan for a non-empty graph refused"
    "empty plan"
    (verifyWaveSchedule (WavePlan []) bootGraph207)
  checkLeft ref "negative: unknown edit label refused"
    "unknown declaration"
    (applyPkgCasEdit PkgCasBodyEdit "Ghost.g0" bootPkgCasDescs207)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  -- Informational wall-clock figures: the deterministic cost model
  -- above (waves, reuse counts, digests) carries every gate; these
  -- CPU figures are recorded evidence only, never assertions.
  t0 <- getCPUTime
  seqProbe <- case planBootWaves of
    Left _msg -> return 0
    Right plan -> case renderBootBlob plan bootAbiHashes207 of
      Left _msg -> return 0
      Right blob -> return (length blob)
  t1 <- getCPUTime
  putStrLn ("info - cold sequential lowering emits " ++ show seqProbe
    ++ " bytes in " ++ show (t1 - t0) ++ " ps CPU")
  case mkClosure of
    Left msg -> do
      check ref "positive: driver closure seals four packages" False
      hPutStrLn stderr ("  " ++ msg)
    Right closure -> do
      testDriver ref closure
      case planBootWaves of
        Left _msg -> return ()
        Right plan -> do
          testCold ref >>= (\mplan -> case mplan of
            Nothing -> return ()
            Just _cold -> do
              testRegression ref closure plan
              testWarmLeafBody ref closure plan
              testWarmInternalSig ref plan
              testWarmBootKind ref plan
              testTimingReceipts ref plan
              testNegative ref closure plan)
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  putStrLn ("DeclSccWaveBenchCheck: " ++ show p ++ " checks green, "
    ++ show f ++ " failed")
  if f == 0 then exitSuccess else exitFailure
