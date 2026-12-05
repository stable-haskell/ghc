-- SPDX-License-Identifier: Apache-2.0
-- | Standalone check for Batch 137 (Perf Native Stackage Driver B3):
-- general O(N^2) -> O(N log N)/O(N) repair across the owned
-- @native-hs/driver@ Stackage DAG/classifier/triage/driver and
-- PureJvm corpus-runner slice, with bit-identical outputs and
-- fail-closed refusals.
--
-- No CLI flags and no benchmark special-casing (INV-QUAL-006): this
-- binary takes no arguments and pins mechanism (order-preserving
-- dedup, strict Set/Map probes, a reversed argument accumulator,
-- ShowS renderings, single-pass summaries) plus golden outputs and
-- refusal verdicts, never wall-clock ratios.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import PureJvmWorkloadCorpus
  ( lookupWorkload
  , workloadMap
  , workloadNames
  , workloadSources
  )
import StackageCabalParser (RawStanza (..))
import StackageClassifier
  ( Profile (..)
  , TestSuiteType (..)
  , classifyPackage
  , classifyTestSuite
  , ffiExtSet
  , ghcInternalSet
  , isOsExcludedName
  , profileLabel
  , systemLibSet
  , testSuiteType
  )
import qualified StackageClassifier (nubOrd)
import StackageDagPlanner
  ( BlockedPkg (..)
  , DepNode (..)
  , WavePlan (..)
  , buildKey
  , hexSha256
  , planWaves
  , tarjanSCC
  , testKey
  )
import qualified StackageDagPlanner (nubOrd)
import StackageDiffTriage
  ( DiffComparison (..)
  , StanzaDisposition (..)
  , TriageClass (..)
  , classifyLegs
  , compareDiffTriage
  , dispositionLabel
  , emitDiffComparisonJson
  , emitDispositionJson
  , maybeRcShowS
  , pruneUnsupported
  , qShowS
  , reproducerFor
  , summaryCounts
  , triageLabel
  )
import StackageDrivers
  ( driverFor
  , driverNameSet
  , driverNames
  , hasDriver
  )
import qualified StackageDrivers (nubOrd)
import StackageHashUtil
  ( b64AlphabetVal
  , base64Decode
  , base64Encode
  , bytesToHex
  , bytesToHexShowS
  , expectedHex
  , hexBytes
  , nix32ToSri
  , nixAlphabetVal
  , nixBase32Decode
  , toSri
  )
import qualified StackageHashUtil (nubOrd)
import StackagePixelFacet
  ( emitPixelJson
  , emitPixelPng
  )
import qualified StackagePixelFacet (nubOrd, qShowS)
import StackageProcess (ProcResult (..), runBounded)
import StackageReportEmitter
  ( CampaignReport (..)
  , PackageRecord (..)
  , SuiteRecord (..)
  , campaignSummary
  , campaignTargetSummary
  , emitReportJson
  , emitReportMarkdown
  , statusBucket
  , statusCounts
  , waveCounts
  )
import qualified StackageReportEmitter (nubOrd, qShowS)
import StackageSnapshotModel
  ( HashKind (..)
  , PackageEntry (..)
  , PackageSource (..)
  , Snapshot (..)
  , emitEntry
  , emitEntryShowS
  , emitSnapshotJson
  , entryKey
  , jsonEscape
  , jsonEscapeShowS
  , parseSnapshotJson
  )
import qualified StackageSnapshotModel (nubOrd, qShowS)
import StackageTestRunner
  ( FrameworkSummary (..)
  , LegResult (..)
  , compareLegs
  , normalizeOutput
  , parseFrameworkSummary
  , verdictLabel
  , Verdict (..)
  )
import qualified StackageTestRunner (nubOrd)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)

assert :: String -> Bool -> IO ()
assert leg cond = do
  unless cond $ do
    hPutStrLn stderr ("PerfNativeStackageDriverB3Check FAILED: " ++ leg)
    exitFailure
  putStrLn ("ok " ++ leg)

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual leg want got =
  assert (leg ++ " (want " ++ show want ++ ", got " ++ show got ++ ")") (want == got)

libStanza :: [(String, [String])] -> RawStanza
libStanza fields = RawStanza { rsKind = "library", rsName = "", rsFields = fields }

testStanza :: [(String, [String])] -> RawStanza
testStanza fields = RawStanza { rsKind = "test-suite", rsName = "t", rsFields = fields }

mkLeg :: Int -> Bool -> String -> String -> FrameworkSummary -> LegResult
mkLeg code timed outText errText summary =
  LegResult
    { lrExit = code
    , lrTimedOut = timed
    , lrStdout = outText
    , lrStderr = errText
    , lrSummary = summary
    }

mkSuite :: String -> Maybe Int -> String -> SuiteRecord
mkSuite name nativeExit verdict =
  SuiteRecord
    { srPackage = "pkg"
    , srSuite = name
    , srOrigin = "upstream"
    , srSuiteType = "exitcode-stdio-1.0"
    , srProfile = "pure"
    , srNativeExit = nativeExit
    , srTargetExit = nativeExit
    , srVerdict = verdict
    , srDetail = ""
    , srGraalExit = nativeExit
    , srGraalVerdict = verdict
    , srGraalDetail = ""
    , srRepro = ""
    , srBuildKey = "b"
    , srTestKey = "t"
    }

mkPackage :: String -> Int -> String -> [SuiteRecord] -> PackageRecord
mkPackage name wave status suites =
  PackageRecord
    { prName = name
    , prVersion = "1"
    , prProfile = "pure"
    , prProfileReasons = ["pure Haskell"]
    , prWave = wave
    , prBuildKey = "b"
    , prBuildStatus = status
    , prSuites = suites
    }

mkReport :: CampaignReport
mkReport =
  CampaignReport
    { crSnapshot = "stackage-914"
    , crUpstream = "u"
    , crCompiler = "ghc-9.14"
    , crTargetId = "t"
    , crArtifactAbi = "artifact-abi-v1"
    , crSeedConfig = "seed-42"
    , crTargetStatus = "available"
    , crGraalStatus = "available"
    , crCacheHits = 1
    , crCacheMisses = 2
    , crPackages =
        [ mkPackage "aaa" 0 "built" [mkSuite "s1" (Just 0) "pass-exact"]
        , mkPackage "bbb" 1 "build-failed: x" [mkSuite "s2" (Just 1) "target-backend-unavailable"]
        ]
    }

main :: IO ()
main = do
  -- Classifier legs.
  assertEqual
    "b3-cls-pure"
    (ProfilePure, ["pure Haskell"])
    (classifyPackage "foo" [libStanza [("build-depends", ["base"])]])
  assertEqual
    "b3-cls-pure-th"
    ProfilePureTH
    (fst (classifyPackage "foo" [libStanza [("default-extensions", ["TemplateHaskell"])]]))
  assertEqual
    "b3-cls-os-excluded"
    (ProfileOsExcluded "Win32-only package", ["Win32-only package"])
    (classifyPackage "Win32" [])
  assertEqual
    "b3-cls-ghc-internal"
    ProfileGhcInternal
    (fst (classifyPackage "foo" [libStanza [("build-depends", ["ghc >= 9.0"])]]))
  assertEqual
    "b3-cls-posix"
    ProfilePosixUnix
    (fst (classifyPackage "foo" [libStanza [("build-depends", ["unix"])]]))
  assertEqual
    "b3-cls-system-c"
    ProfileSystemCLib
    (fst (classifyPackage "foo" [libStanza [("extra-libraries", ["z"])]]))
  assertEqual
    "b3-cls-ffi"
    ProfileCFfi
    (fst (classifyPackage "foo" [libStanza [("c-sources", ["cbits/f.c"])]]))
  assert "b3-cls-os-name" (isOsExcludedName "WIN32" /= Nothing)
  assert "b3-cls-os-name-neg" (isOsExcludedName "base" == Nothing)
  assert "b3-cls-sets" (Set.member "ghc" ghcInternalSet
    && Set.member "unix" systemLibSet
    && Set.member "capiffi" ffiExtSet
    && Set.notMember "base" ghcInternalSet)
  assertEqual "b3-cls-nubOrd" [3, 1, 2 :: Int] (StackageClassifier.nubOrd [3, 1, 2, 1])
  assertEqual "b3-cls-label" "pure-th" (profileLabel ProfilePureTH)
  assertEqual "b3-cls-label-os" "os-excluded:x" (profileLabel (ProfileOsExcluded "x"))
  assertEqual "b3-cls-suite-exit" TExitcodeStdio (testSuiteType (testStanza [("type", ["exitcode-stdio-1.0"])]))
  assertEqual "b3-cls-suite-missing" (TUnknownType "missing") (testSuiteType (testStanza []))
  assertEqual "b3-cls-classify-suite" TExitcodeStdio (classifyTestSuite (testStanza [("type", ["exitcode-stdio-1.0"])]))

  -- DagPlanner legs.
  let chain =
        [ DepNode "a" "1" ["b"] [] Nothing False
        , DepNode "b" "1" ["c"] [] Nothing False
        , DepNode "c" "1" [] [] Nothing False
        ]
      plan = planWaves chain
  assertEqual "b3-dag-waves" [["c"], ["b"], ["a"]] (wpWaves plan)
  assertEqual "b3-dag-no-cycles" ([] :: [[String]]) (wpCycles plan)
  assertEqual "b3-dag-no-blocked" [] (wpBlocked plan)
  let selfLoop = [DepNode "x" "1" ["x"] [] Nothing False]
      planLoop = planWaves selfLoop
  assert "b3-dag-self-cycle" (["x"] `elem` wpCycles planLoop)
  assert "b3-dag-cyc-wave" (case wpWaves planLoop of (w : _) -> "x" `elem` w; [] -> False)
  let blocked =
        [ DepNode "bad" "1" [] [] (Just "Win32-only") False
        , DepNode "good" "1" [] [] Nothing False
        , DepNode "dep" "1" ["bad"] [] Nothing False
        ]
      planBlocked = planWaves blocked
      blockedNames = [bpName b | b <- wpBlocked planBlocked]
  assert "b3-dag-blocked-names" (sort blockedNames == ["bad", "dep"])
  assert "b3-dag-blocked-live" (all (`notElem` concat (wpWaves planBlocked)) blockedNames)
  assert "b3-dag-testready" (lookup "a" (wpTestReady plan) == Just 2)
  let sccs = tarjanSCC (Map.fromList (fmap (\n -> (dnName n, dnDeps n)) chain))
  assertEqual "b3-dag-tarjan-nodes" ["a", "b", "c"] (sort (concat sccs))
  let cycSccs = tarjanSCC (Map.fromList [("a", ["b"]), ("b", ["a"]), ("c", [])])
  assert "b3-dag-tarjan-cycle" (any (\c -> sort c == ["a", "b"]) cycSccs)
  assertEqual "b3-dag-key-deterministic" (buildKey "p" "c" "t" "a" ["d2", "d1"] "s") (buildKey "p" "c" "t" "a" ["d1", "d2"] "s")
  assert "b3-dag-key-differs" (buildKey "p" "c" "t" "a" [] "s" /= buildKey "p" "c" "t" "a" ["d"] "s")
  assert "b3-dag-test-key" (testKey "b" "suite" "s" /= testKey "b" "other" "s")
  assertEqual "b3-dag-hex-len" 64 (length (hexSha256 "abc"))
  assertEqual "b3-dag-nubOrd" ["b", "a"] (StackageDagPlanner.nubOrd ["b", "a", "b"])

  -- DiffTriage legs.
  let passLeg = mkLeg 0 False "" "" (SumExitOnly 0)
      cmp = compareDiffTriage (Just passLeg) (Just passLeg) "n" "t" "42"
  assertEqual "b3-tri-pass" TriagePass (dcClassification cmp)
  assertEqual "b3-tri-pass-repro" "" (dcRepro cmp)
  assertEqual "b3-tri-triage-label" "pass" (triageLabel TriagePass)
  assertEqual "b3-tri-labels" ["compile-frontend", "th-impurity", "c-ffi-symbol", "primop-semantics", "async-rts", "output-diff"]
    (map triageLabel [TriageCompileFrontend, TriageThImpurity, TriageCFfiSymbol, TriagePrimopSemantics, TriageAsyncRts, TriageOutputDiff])
  let slowLeg = mkLeg 0 True "" "" (SumExitOnly 0)
      cmpSlow = compareDiffTriage (Just passLeg) (Just slowLeg) "n" "t" "42"
  assertEqual "b3-tri-timeout-class" TriageAsyncRts (dcClassification cmpSlow)
  assert "b3-tri-timeout-flag" (dcTimedOut cmpSlow)
  let cmpMissing = compareDiffTriage Nothing (Just passLeg) "n" "t" "42"
  assertEqual "b3-tri-missing-native" TriageCompileFrontend (dcClassification cmpMissing)
  let cmpMissingT = compareDiffTriage (Just passLeg) Nothing "n" "t" "42"
  assertEqual "b3-tri-missing-target" TriageCompileFrontend (dcClassification cmpMissingT)
  let ffiLeg = mkLeg 1 False "undefined symbol: foo" "" (SumExitOnly 1)
      cmpFfi = compareDiffTriage (Just passLeg) (Just ffiLeg) "n" "t" "42"
  assertEqual "b3-tri-ffi" TriageCFfiSymbol (dcClassification cmpFfi)
  assert "b3-tri-diverged-repro" (not (null (dcRepro cmpFfi)))
  assertEqual "b3-tri-repro-shape" ("native n --quickcheck-seed=42 --seed=42; target t --quickcheck-seed=42 --seed=42")
    (reproducerFor "n" "t" "42" cmpFfi)
  assertEqual "b3-tri-repro-pass-empty" "" (reproducerFor "n" "t" "42" cmp)
  let failA = mkLeg 1 False "same" "" (SumExitOnly 1)
      failB = mkLeg 1 False "same" "" (SumExitOnly 1)
  assertEqual "b3-tri-parity" TriagePass (classifyLegs (Just failA) (Just failB))
  assertEqual "b3-tri-summary-exit" (1, 0) (summaryCounts (SumExitOnly 0))
  assertEqual "b3-tri-summary-fail" (0, 1) (summaryCounts (SumExitOnly 3))
  assertEqual "b3-tri-summary-hspec" (7, 3) (summaryCounts (SumHspec 10 3))
  assertEqual "b3-tri-summary-qc" (5, 0) (summaryCounts (SumQuickCheck 5))
  assertEqual "b3-tri-summary-tasty" (4, 0) (summaryCounts (SumTasty 4))
  assertEqual "b3-tri-summary-hunit" (2, 1) (summaryCounts (SumHUnit 5 3 1))
  assertEqual "b3-tri-qshows" "\"a\\\"b\"" (qShowS "a\"b" "")
  assertEqual "b3-tri-mayberc-null" "null" (maybeRcShowS Nothing "")
  assertEqual "b3-tri-mayberc-just" "7" (maybeRcShowS (Just 7) "")
  let js = emitDiffComparisonJson "p" "s" cmp
  assert "b3-tri-json-shape" ("\"package\":\"p\"" `isInfixOf` js && "\"classification\":\"pass\"" `isInfixOf` js)
  assertEqual "b3-tri-prune-kept" [StanzaKept "s"] (pruneUnsupported [("s", "exitcode-stdio-1.0")])
  assert "b3-tri-prune-detailed" (case pruneUnsupported [("s", "detailed-0.9")] of [StanzaPruned _ _] -> True; _ -> False)
  assert "b3-tri-prune-length" (length (pruneUnsupported [("a", "x"), ("b", "y")]) == 2)
  assertEqual "b3-tri-disposition" "kept" (dispositionLabel (StanzaKept "s"))
  assertEqual "b3-tri-disposition-pruned" "pruned" (dispositionLabel (StanzaPruned "s" "why"))
  assert "b3-tri-disposition-json" ("\"disposition\":\"kept\"" `isInfixOf` emitDispositionJson (StanzaKept "s"))
  assert "b3-tri-disposition-json-pruned" ("\"reason\":\"why\"" `isInfixOf` emitDispositionJson (StanzaPruned "s" "why"))

  -- Driver legs.
  assert "b3-drv-filepath" (driverFor "filepath" /= Nothing)
  assert "b3-drv-missing" (driverFor "no-such-driver" == Nothing)
  assert "b3-drv-names" ("stm" `elem` driverNames && "bytestring" `elem` driverNames)
  assert "b3-drv-has" (hasDriver "stm" && not (hasDriver "no-such-driver"))
  assert "b3-drv-set" (driverNameSet == Set.fromList driverNames)
  assertEqual "b3-drv-nubOrd" [2, 1 :: Int] (StackageDrivers.nubOrd [2, 1, 2])

  -- HashUtil legs.
  assertEqual "b3-hash-hex" [255, 0, 171] (hexBytes "ff00ab")
  assertEqual "b3-hash-hex-short" [] (hexBytes "f")
  assertEqual "b3-hash-bytes-hex" "dead" (bytesToHex [222, 173])
  assertEqual "b3-hash-bytes-hex-shows" "00ff" (bytesToHexShowS [0, 255] "")
  assertEqual "b3-hash-b64-enc" "aGk=" (base64Encode [104, 105])
  assertEqual "b3-hash-b64-enc-empty" "" (base64Encode [])
  assertEqual "b3-hash-b64-roundtrip" (Just [1, 2, 3, 250]) (base64Decode (base64Encode [1, 2, 3, 250]))
  assertEqual "b3-hash-b64-bad" Nothing (base64Decode "!!!")
  assertEqual "b3-hash-nix-vals" (Just 0) (nixAlphabetVal '0')
  assertEqual "b3-hash-nix-vals-z" (Just 31) (nixAlphabetVal 'z')
  assertEqual "b3-hash-nix-vals-bad" Nothing (nixAlphabetVal '!')
  assertEqual "b3-hash-b64-vals" (Just 0) (b64AlphabetVal 'A')
  assertEqual "b3-hash-b64-vals-slash" (Just 63) (b64AlphabetVal '/')
  assertEqual "b3-hash-b64-vals-bad" Nothing (b64AlphabetVal '!')
  assert "b3-hash-nix-decode" (case nixBase32Decode "00000000000000000000000000000000" of Just _ -> True; Nothing -> False)
  assertEqual "b3-hash-nix-bad" Nothing (nixBase32Decode "!!!!")
  assertEqual "b3-hash-tosri-passthrough" "sha256-x" (toSri "sha256-x")
  assert "b3-hash-tosri-prefix" ("sha256-" `isInfixOf` toSri "ab")
  assertEqual "b3-hash-nix32-bad" "nope" (nix32ToSri "nope")
  assertEqual "b3-hash-nubOrd" "bac" (StackageHashUtil.nubOrd "bbaacc")

  -- SnapshotModel legs.
  assertEqual "b3-snap-escape" "a\\\"b\\n" (jsonEscape "a\"b\n")
  assertEqual "b3-snap-escape-shows" (jsonEscape "a\"b\n") (jsonEscapeShowS "a\"b\n" "")
  assertEqual "b3-snap-escape-ctrl" "\\u0001" (jsonEscape "\1")
  assertEqual "b3-snap-qshows" "\"x\"" (StackageSnapshotModel.qShowS "x" "")
  assertEqual "b3-snap-entrykey" "a-1" (entryKey (PackageEntry "a" "1" HashNone "" Nothing SourceSnapshotNightly Nothing))
  let snap = Snapshot "s" "u" "c"
        [ PackageEntry "b" "2" HashNone "" Nothing SourceSnapshotNightly Nothing
        , PackageEntry "a" "1" HashNone "" Nothing SourcePinnedNix (Just "http://x")
        ]
      snapJs = emitSnapshotJson snap
  assert "b3-snap-order" ("\"name\":\"a\"" `isInfixOf` snapJs)
  case parseSnapshotJson snapJs of
    Right snap2 -> assertEqual "b3-snap-roundtrip" (sort (map entryKey (snapPackages snap))) (sort (map entryKey (snapPackages snap2)))
    Left err -> assert ("b3-snap-roundtrip: " ++ err) False
  assert "b3-snap-bad" (case parseSnapshotJson "{bad" of Left _ -> True; Right _ -> False)
  assert "b3-snap-bad-size" (case parseSnapshotJson "{\"name\":\"s\",\"upstream\":\"u\",\"compiler\":\"c\",\"packages\":[{\"name\":\"a\",\"version\":\"1\",\"hashKind\":\"none\",\"hash\":\"\",\"size\":1.5,\"source\":\"snapshot-nightly\"}]}" of Left _ -> True; Right _ -> False)
  assertEqual "b3-snap-entry" (emitEntry (PackageEntry "a" "1" HashNone "" Nothing SourceSnapshotNightly Nothing))
    (emitEntryShowS (PackageEntry "a" "1" HashNone "" Nothing SourceSnapshotNightly Nothing) "")
  assertEqual "b3-snap-expected-none" Nothing (expectedHex (PackageEntry "a" "1" HashPantryTree "ph" Nothing SourceSnapshotNightly Nothing))
  assertEqual "b3-snap-nubOrd" [1 :: Int, 2] (StackageSnapshotModel.nubOrd [1, 2, 1])

  -- TestRunner legs.
  assertEqual "b3-run-norm" "<time> <path> <seed>" (normalizeOutput "12.5ms /tmp/x seed=42")
  assertEqual "b3-run-norm-stable" "hello world" (normalizeOutput "hello world")
  assertEqual "b3-run-qc" (SumQuickCheck 100) (parseFrameworkSummary 0 "+++ OK, passed 100 tests.")
  assertEqual "b3-run-tasty" (SumTasty 12) (parseFrameworkSummary 0 "All 12 tests passed")
  assertEqual "b3-run-hspec" (SumHspec 10 2) (parseFrameworkSummary 0 "10 examples, 2 failures")
  assertEqual "b3-run-hunit" (SumHUnit 5 4 1) (parseFrameworkSummary 0 "Cases: 5 Tried: 4 Errors: 1")
  assertEqual "b3-run-exit" (SumExitOnly 3) (parseFrameworkSummary 3 "nothing here")
  assertEqual "b3-run-first-wins" (SumQuickCheck 1) (parseFrameworkSummary 0 "+++ OK, passed 1 tests.\n+++ OK, passed 2 tests.")
  assertEqual "b3-run-precedence" (SumQuickCheck 1) (parseFrameworkSummary 0 "+++ OK, passed 1 tests.\nAll 5 tests passed")
  assertEqual "b3-run-exact" DiffPassExact (compareLegs (Just passLeg) (Just passLeg))
  assertEqual "b3-run-normalized" DiffPassNormalized
    (compareLegs (Just (mkLeg 0 False "1.2ms ok" "" (SumExitOnly 0))) (Just (mkLeg 0 False "9.9ms ok" "" (SumExitOnly 0))))
  assertEqual "b3-run-timeout" DiffTimeout (compareLegs (Just passLeg) (Just slowLeg))
  assert "b3-run-compile-fail" (case compareLegs Nothing (Just passLeg) of DiffCompileFailure _ -> True; _ -> False)
  assert "b3-run-semantic" (case compareLegs (Just passLeg) (Just (mkLeg 1 False "x" "" (SumExitOnly 1))) of DiffSemanticMismatch _ -> True; _ -> False)
  assertEqual "b3-run-labels" ["pass-exact", "pass-normalized", "test-failure-parity", "timeout"]
    (map verdictLabel [DiffPassExact, DiffPassNormalized, DiffTestFailureParity, DiffTimeout])
  assertEqual "b3-run-nubOrd" [True, False] (StackageTestRunner.nubOrd [True, False, True])

  -- ReportEmitter legs.
  assertEqual "b3-rep-summary" (1, 2, 1) (campaignSummary mkReport)
  assertEqual "b3-rep-target" (1, 1, 2) (campaignTargetSummary mkReport)
  assertEqual "b3-rep-waves" [(0, 1), (1, 1)] (waveCounts mkReport)
  assertEqual "b3-rep-status" [("build-failed", 1), ("built", 1)] (statusCounts mkReport)
  assertEqual "b3-rep-bucket" "build-failed" (statusBucket "build-failed: x")
  assert "b3-rep-json" ("\"packageCount\":2" `isInfixOf` emitReportJson mkReport)
  assert "b3-rep-md" ("# Stackage 9.14 Conformance Campaign" `isInfixOf` emitReportMarkdown mkReport)
  assertEqual "b3-rep-nubOrd" ["a", "b"] (StackageReportEmitter.nubOrd ["a", "b", "a"])
  assertEqual "b3-rep-qshows" "\"k\"" (StackageReportEmitter.qShowS "k" "")

  -- PixelFacet legs.
  let pixJs = emitPixelJson mkReport
  assert "b3-pix-cells" ("\"cells\":6" `isInfixOf` pixJs)
  assert "b3-pix-targets" ("jvm-temurin25" `isInfixOf` pixJs)
  let png = emitPixelPng mkReport
  assertEqual "b3-pix-sig" [137, 80, 78, 71, 13, 10, 26, 10] (take 8 png)
  assert "b3-pix-nonempty" (not (null png))
  assertEqual "b3-pix-nubOrd" [1 :: Int, 2] (StackagePixelFacet.nubOrd [1, 2, 1])
  assertEqual "b3-pix-qshows" "\"v\"" (StackagePixelFacet.qShowS "v" "")

  -- Process leg (hermetic: /bin/echo, no network).
  pr <- runBounded 10 "/bin/echo" ["hi"] Nothing []
  assertEqual "b3-proc-exit" ExitSuccess (prExit pr)
  assertEqual "b3-proc-stdout" "hi\n" (prStdout pr)
  assertEqual "b3-proc-timeout" False (prTimedOut pr)

  -- Corpus legs.
  assertEqual "b3-corpus-count" 63 (length workloadNames)
  assert "b3-corpus-roundtrip" (all (\n -> lookupWorkload n /= Nothing) workloadNames)
  assert "b3-corpus-unknown" (lookupWorkload "no-such-workload" == Nothing)
  assert "b3-corpus-map" (Map.keysSet workloadMap == Set.fromList workloadNames)
  assert "b3-corpus-map-count" (Map.size workloadMap == length workloadNames)
  assert "b3-corpus-sources" (all (not . null . workloadSources) [w | n <- workloadNames, Just w <- [lookupWorkload n]])
  assert "b3-corpus-fib" (lookupWorkload "fib" /= Nothing)
  assert "b3-corpus-tak" (lookupWorkload "tak" /= Nothing)

  putStrLn "PerfNativeStackageDriverB3Check: all legs passed"
