-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained verification for the @perf-clr-live-driver-b3@
-- slice: CLR 'JstgToCil' lowering, RTS census, ILC pipeline, daemon,
-- bundle emitter, JSON telemetry, target probes, oracle dispatch,
-- and PE verifier @O(N log N)@ single-pass optimization under
-- @native-hs/clr/@.
--
-- The slice keeps every emitted byte identical while moving the hot
-- paths from quadratic @(++)@\/@nub@\/@elem@ scans and redundant
-- traversals to strict @Map@\/@Set@ single passes, @ShowS@
-- builders, difference lists, and sorted linear merges (See Note
-- [B3 CLR Live Driver Perf] in 'JstgToCil'; INV-QUAL-006: no
-- benchmark-name special-casing anywhere in this section):
--
-- * 'JstgToCil': sorted 'Set' census ('dedupSortedB3'),
--   single-pass distinct count ('distinctCountB3', inlined at the
--   tuple-arity check), and difference-list splicing
--   ('concatDiffB3');
-- * 'GhcClrRtsGen': one strict 'foldl'' census triple
--   ('rtsCensusB3') with single-pass projections
--   ('countRtsMethodsB3', 'countRtsInstrsB3');
-- * 'ClrIlcPipeline': B3 entries over the Tier-8\/Tier-11 linear
--   cores ('sortedNubB3', 'parseRidB3', 'minusSortedB3',
--   'intersectSortedB3', 'rootDescriptorXmlB3Text');
-- * 'ClrLiveExeEmitter': the builder-applied note block
--   ('bundleNotesTextB3') and the fused single-construction entry
--   ('emitRealKernelB3');
-- * 'ClrCompilerDaemon': the B3 routing entries ('stripRoutingB3',
--   'normalizeDaemonRequestB3') plus the single-pass cache
--   construction\/drain ('daemonCacheFromListB3',
--   'daemonCacheToListB3');
-- * 'ClrCompilerMain': the B3 driver entries ('parseClrArgsB3',
--   'clrInfoTextB3', 'runtimeConfigJsonB3');
-- * 'ClrTargetInfo': the builder-applied defines block
--   ('renderCppDefinesB3') and the B3 leak probe
--   ('clrLeakedHostMacrosB3');
-- * 'CilSimOracle': the single-pass dispatch-key builder
--   ('methodKeyB3') with its strict dispatch index
--   ('dispatchIndexB3', 'lookupDispatchB3');
-- * 'PeCliVerifier': sorted census helpers ('dedupSortedB3',
--   'allDistinctB3', 'countDistinctB3') replacing pairwise scans.
--
-- Every leg prints @Pass@\/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: agreement pins (B3 shapes value-identical to the legacy
-- paths), positive pins (valid general, boundary, and scaled
-- corpus inputs), and negative pins (corrupt\/out-of-contract
-- inputs fail closed deterministically).
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wincomplete-patterns -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers -package directory -package filepath \
-- >   -package unix \
-- >   -inative-hs/clr -inative-hs/codegen -inative-hs/jstg \
-- >   -main-is Main native-hs/clr/PerfClrLiveDriverB3Check.hs \
-- >   -outputdir <work>/obj -o <work>/perf-clr-live-driver-b3-check
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (isInfixOf, nub, sort)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import CilAst
  ( CilInstr (..)
  , CilMethod (..)
  , CilPInvoke (..)
  , CilType (..)
  , CilTypeDef (..)
  , sysObject
  )
import qualified CilSimOracle as Oracle
import qualified ClrCompilerDaemon as Daemon
import qualified ClrCompilerMain as Driver
import qualified ClrIlcPipeline as Ilc
import qualified ClrLiveExeEmitter as Emitter
import qualified ClrLiveKernelCommon as KernelCommon
import qualified ClrTargetInfo as Target
import qualified GhcClrRtsGen as Rts
import qualified JstgToCil as Lower
import qualified PeCliVerifier as Verifier

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | One named assertion.
type Check = (String, Bool)

-- | True for @Left@ outcomes.
isLeftE :: Either String a -> Bool
isLeftE e = case e of
  Left _err -> True
  Right _val -> False

-- | Run one leg: print @Pass@ with the exact tally, or the first
-- failing assertion. Returns @(asserts, failed)@.
runLeg :: String -> [Check] -> IO (Int, Int)
runLeg name checks = do
  let bad = [n | (n, ok) <- checks, not ok]
  case bad of
    [] -> putStrLn
      ("Pass: " ++ name ++ " -- asserts=" ++ show (length checks)
        ++ " failed=0")
    firstBad : _rest -> putStrLn
      ("FAIL: " ++ name ++ " -- first-failing=" ++ firstBad
        ++ " failed=" ++ show (length bad)
        ++ " asserts=" ++ show (length checks))
  return (length checks, length bad)

-- ---------------------------------------------------------------------------
-- Shared fixtures
-- ---------------------------------------------------------------------------

-- | Minimal @Bench.Program@: static @Run -> int64@ plus @PrintOracle@.
b3Prog :: CilTypeDef
b3Prog = CilTypeDef "Bench" "Program" True True False sysObject []
  [ KernelCommon.staticMethod "Run" TInt64 [] [] [ILdcI8 42, IRet]
  , KernelCommon.staticMethod "PrintOracle" TVoid [] [] [IRet]
  ]

-- | Extra type carrying one unmanaged-leaf downcall.
b3Extra :: CilTypeDef
b3Extra = CilTypeDef "Bench" "Native" True True False sysObject []
  [ CilMethod "BenchTransform" TInt64 [] True True False True []
      Nothing [ILdcI8 7, IRet]
      (Just (CilPInvoke "ffi_helper" "bench_transform" 0)) False
  ]

-- | Runnable bundle fixture without P\/Invoke.
b3KernelNoPin :: KernelCommon.RealKernel
b3KernelNoPin = KernelCommon.RealKernel
  { KernelCommon.rkBenchmark = "k"
  , KernelCommon.rkVariant = "opt0"
  , KernelCommon.rkApp = "B3App"
  , KernelCommon.rkProgram = b3Prog
  , KernelCommon.rkExtraTypes = []
  , KernelCommon.rkAssembly =
      KernelCommon.mkTimedAssembly "B3App" b3Prog []
  , KernelCommon.rkNativeSource = ""
  , KernelCommon.rkExpectedStdout = "42\n"
  }

-- | Runnable bundle fixture with one P\/Invoke leaf.
b3KernelPin :: KernelCommon.RealKernel
b3KernelPin = b3KernelNoPin
  { KernelCommon.rkExtraTypes = [b3Extra]
  , KernelCommon.rkAssembly =
      KernelCommon.mkTimedAssembly "B3App" b3Prog [b3Extra]
  }

-- | Naive @O(N^2)@ sorted-nub reference (agreement oracle only).
sortNubRef :: Ord a => [a] -> [a]
sortNubRef xs = go (sort xs)
  where
    go [] = []
    go [x] = [x]
    go (x : rest@(y : _))
      | x == y = go rest
      | otherwise = x : go rest

-- | Naive dispatch scan (agreement oracle only).
naiveDispatch
  :: [(String, String)] -> String -> String -> [(String, String)]
naiveDispatch pairs parent method =
  [ p | p@(par, m) <- pairs
      , Oracle.eqFoldCaseB9 par parent
      , Oracle.eqFoldCaseB9 m method
      ]

-- ---------------------------------------------------------------------------
-- Agreement leg: B3 shapes value-identical to the legacy paths
-- ---------------------------------------------------------------------------

-- | Sample declaring pairs with mixed case (dispatch agreement).
dispatchPairs :: [(String, String)]
dispatchPairs =
  [ ("Bench.Program", "Run")
  , ("bench.program", "run")
  , ("Other.Type", "Main")
  , ("Bench.Program", "PrintOracle")
  ]

agreeChecks :: [Check]
agreeChecks =
  [ ("lower-dedup-agree",
      Lower.dedupSortedB3 [3 :: Int, 1, 2, 1, 3]
        == sort (nub [3 :: Int, 1, 2, 1, 3])
        && Lower.dedupSortedB3 "cbba" == sort (nub "cbba")
        && Lower.dedupSortedB3 ([] :: [Int]) == [])
  , ("lower-distinctcount-agree",
      Lower.distinctCountB3 [3 :: Int, 1, 2, 1, 3] == 3
        && Lower.distinctCountB3 "aabbc" == length (nub "aabbc")
        && Lower.distinctCountB3 ([] :: [Int]) == 0)
  , ("lower-concatdiff-agree",
      Lower.concatDiffB3 ["ab", "c", "def"] "!" == "abcdef!"
        && Lower.concatDiffB3 ([] :: [String]) "z" == "z"
        && Lower.concatDiffB3 ["x"] "" == "x")
  , ("rts-census-triple",
      Rts.rtsCensusB3
        == (length Rts.rtsTypeDefs, Rts.countRtsMethodsB8,
              Rts.countRtsInstrsB8))
  , ("rts-methods",
      Rts.countRtsMethodsB3 == Rts.countRtsMethodsB8)
  , ("rts-instrs",
      Rts.countRtsInstrsB3 == Rts.countRtsInstrsB8)
  , ("rts-index-ascending",
      map fst Rts.rtsTypeIndexB8 == sort (map fst Rts.rtsTypeIndexB8))
  , ("rts-lookup-hit",
      case Rts.rtsTypeNamesB8 of
        (n : _) -> case Rts.lookupRtsTypeB8 n of
          Just _td -> True
          Nothing -> False
        [] -> False)
  , ("rts-lookup-miss",
      Rts.lookupRtsTypeB8 "NoSuchRtsType" == Nothing)
  , ("verifier-dedup-agree",
      Verifier.dedupSortedB3 [3 :: Int, 1, 2, 1, 3]
        == sortNubRef [3, 1, 2, 1, 3]
        && Verifier.dedupSortedB3 "cbba"
        == sortNubRef "cbba")
  , ("verifier-alldistinct-agree",
      Verifier.allDistinctB3 "abc"
        && not (Verifier.allDistinctB3 "aba")
        && Verifier.allDistinctB3 ([] :: [Int]))
  , ("verifier-countdistinct-agree",
      Verifier.countDistinctB3 [3 :: Int, 1, 2, 1, 3] == 3
        && Verifier.countDistinctB3 ([] :: [Int]) == 0
        && Verifier.countDistinctB3 [7 :: Int] == 1)
  , ("verifier-core-assemblies",
      not (null Verifier.coreAllowedAssemblies))
  , ("ilc-rids-roundtrip",
      all (\r -> Ilc.parseRidB3 (Ilc.ridName r) == Just r)
        Ilc.allTargetRids
        && length Ilc.allTargetRids == 6)
  , ("ilc-parseRid-agree",
      Ilc.parseRidB3 "osx-arm64" == Ilc.parseRid "osx-arm64"
        && Ilc.parseRidB3 "bogus-rid" == Ilc.parseRid "bogus-rid"
        && Ilc.parseRidB3 "bogus-rid" == Nothing)
  , ("ilc-minus-agree",
      Ilc.minusSortedB3 [1 :: Int, 2, 3, 4] [2, 4] == [1, 3]
        && Ilc.minusSortedB3 [1 :: Int, 2] [1, 2] == []
        && Ilc.minusSortedB3 ([] :: [Int]) [1] == [])
  , ("ilc-intersect-agree",
      Ilc.intersectSortedB3 [1 :: Int, 2, 3, 4] [2, 4, 5] == [2, 4]
        && Ilc.intersectSortedB3 [1 :: Int] [2] == []
        && Ilc.intersectSortedB3 ([] :: [Int]) [] == [])
  , ("ilc-sortednub-agree",
      Ilc.sortedNubB3 [3 :: Int, 1, 2, 1] == [1, 2, 3]
        && Ilc.sortedNubB3 ([] :: [Int]) == [])
  , ("ilc-descriptor-hotcold",
      let xml = Ilc.rootDescriptorXmlB3Text "A" ["E"] ["F"] ["H"] ["C"]
      in "Preserve=\"all\"" `isInfixOf` xml
        && "GhcClr.Rts.H\" Preserve=\"all\"" `isInfixOf` xml
        && "GhcClr.Rts.C\" />" `isInfixOf` xml)
  , ("ilc-descriptor-sorted",
      Ilc.rootDescriptorXmlB3Text "A" ["E2", "E1"] ["F"] ["H"] ["C"]
        == Ilc.rootDescriptorXmlB3Text "A" ["E1", "E2"] ["F"] ["H"] ["C"])
  , ("ilc-descriptor-delegates",
      Ilc.rootDescriptorXmlB3Text "A" ["E"] ["F"] ["H"] ["C"]
        == Ilc.rootDescriptorXmlB11 "A" ["E"] ["F"] ["H"] ["C"] "")
  , ("ilc-response-sorted",
      "-r:a.dll\n-r:b.dll\n" `isInfixOf`
        Ilc.ilcResponseFile "A" Ilc.RidOsxArm64 ["b.dll", "a.dll"])
  , ("ilc-linker-rid",
      "osx-arm64" `isInfixOf`
        Ilc.nativeLinkerRsp "A" Ilc.RidOsxArm64 ["o/a.o"])
  , ("emitter-notes-nopin",
      Emitter.bundleNotesTextB3 b3KernelNoPin Nothing
        == unlines (Emitter.bundleNotesB9 b3KernelNoPin Nothing))
  , ("emitter-notes-pin",
      "pinvoke=DllImport(ffi_helper, bench_transform, cdecl)"
        `isInfixOf`
        Emitter.bundleNotesTextB3 b3KernelPin
          (Just ("ffi_helper", "bench_transform")))
  , ("emitter-pinvoke-none",
      Emitter.kernelPInvoke b3KernelNoPin == Nothing)
  , ("emitter-pinvoke-leaf",
      Emitter.kernelPInvoke b3KernelPin
        == Just ("ffi_helper", "bench_transform"))
  , ("emitter-fused",
      Emitter.emitRealKernelB3 b3KernelNoPin
        == Emitter.emitPreviewB11 b3KernelNoPin)
  , ("daemon-parse-serve",
      case Daemon.parseDaemonArgs ["--daemon", "--socket=/tmp/x.sock"] of
        cfg -> Daemon.dcMode cfg == Daemon.ModeServe
          && Daemon.dcSocketPath cfg == Just "/tmp/x.sock")
  , ("daemon-parse-modes",
      Daemon.dcMode (Daemon.parseDaemonArgs ["--daemon-status"])
        == Daemon.ModeStatus
        && Daemon.dcMode (Daemon.parseDaemonArgs ["--stop-daemon"])
          == Daemon.ModeStop
        && Daemon.dcRemainingArgs
            (Daemon.parseDaemonArgs ["--daemon", "x.hs"])
          == ["x.hs"])
  , ("daemon-alldigits",
      Daemon.allDigitsB9 "123"
        && Daemon.allDigitsB9 "0"
        && not (Daemon.allDigitsB9 "")
        && not (Daemon.allDigitsB9 "12a"))
  , ("daemon-routing-agree",
      Daemon.stripRoutingB3 ["--daemon", "x.hs", "--daemon-serve", "y.hs"]
        == Daemon.stripRoutingB11
            ["--daemon", "x.hs", "--daemon-serve", "y.hs"]
        && Daemon.stripRoutingB3 ["--daemon", "x.hs"]
          == ["x.hs"])
  , ("daemon-normalize-agree",
      Daemon.normalizeDaemonRequestB3 "/c" ["--daemon", "x.hs"] [("K", "V")]
        == Daemon.normalizeDaemonRequest "/c" ["--daemon", "x.hs"]
            [("K", "V")])
  , ("daemon-cache-later-wins",
      let cache = Daemon.daemonCacheFromListB3
            [("k", "v1"), ("j", "w"), ("k", "v2")]
      in Daemon.lookupDaemonCache "k" cache == Just "v2"
        && Daemon.daemonCacheSize cache == 2
        && Daemon.daemonCacheToListB3 cache == [("j", "w"), ("k", "v2")])
  , ("driver-parse-info",
      case Driver.parseClrArgs "clr-unknown-net10-ghc" ["--info"] of
        Right o -> Driver.optInfo o
        Left _err -> False)
  , ("driver-parse-out",
      case Driver.parseClrArgs "clr-unknown-net10-ghc"
            ["-o", "o.dll", "A.hs"] of
        Right o -> Driver.optOut o == Just "o.dll"
          && Driver.optSources o == ["A.hs"]
        Left _err -> False)
  , ("driver-parseB3-agree",
      Driver.parseClrArgsB3 "clr-unknown-net10-ghc" ["--info", "A.hs"]
        == Driver.parseClrArgs "clr-unknown-net10-ghc" ["--info", "A.hs"])
  , ("driver-infotext-agree",
      Driver.clrInfoTextB3 False == Driver.clrInfoText False
        && "Target platform" `isInfixOf` Driver.clrInfoTextB3 False)
  , ("driver-runtimeconfig-agree",
      Driver.runtimeConfigJsonB3 "A" == Driver.runtimeConfigJson "A"
        && "net10.0" `isInfixOf` Driver.runtimeConfigJsonB3 "A")
  , ("driver-deps-launcher",
      "A.dll" `isInfixOf` Driver.depsJson "A"
        && "dotnet exec" `isInfixOf` Driver.launcherScript "A"
        && length (Driver.bundleFileNames "A") == 5)
  , ("driver-manifest-agree",
      Driver.nativeManifest ["x/y.so"]
        == Driver.nativeManifestB11 ["x/y.so"] "")
  , ("target-triples",
      Target.clrTargetTripleFor True == Target.clrAotTriple
        && Target.clrTargetTripleFor False == Target.clrTargetTriple)
  , ("target-validate-triple",
      Target.clrValidateTriple Target.clrAotTriple == Right True
        && Target.clrValidateTriple Target.clrTargetTriple == Right False
        && isLeftE (Target.clrValidateTriple "x86_64-linux")
        && isLeftE (Target.clrValidateTriple ""))
  , ("target-progname",
      Target.isAotProgName "x/clr-unknown-net10-aot-ghc"
        && not (Target.isAotProgName "clr-unknown-net10-ghc"))
  , ("target-defines-agree",
      Target.renderCppDefinesB3 True
        == unlines (Target.clrCppDefines True)
        && Target.renderCppDefinesB3 False
          == unlines (Target.clrCppDefines False))
  , ("target-leaked-macros",
      Target.clrLeakedHostMacrosB3 ["x86_64_HOST_ARCH", "custom_FOO"]
        == ["x86_64_HOST_ARCH"]
        && length Target.hostileHostMacros == 5)
  , ("target-nat",
      Target.parseNatB9 "10" == Just 10
        && Target.parseNatB9 "" == Nothing
        && Target.parseNatB9 "1a" == Nothing)
  , ("target-validate-target",
      Target.clrValidateTarget "10" == Right 10
        && isLeftE (Target.clrValidateTarget "9")
        && isLeftE (Target.clrValidateTarget ""))
  , ("target-singlecap",
      Target.clrIsFixedSingleCap True ["-N1"]
        && not (Target.clrIsFixedSingleCap False ["-N1"])
        && not (Target.clrIsFixedSingleCap True []))
  , ("oracle-expected-fib",
      lookup "fib20" Oracle.expectedResults == Just (Oracle.VInt 6765))
  , ("oracle-expected-rest",
      lookup "collatz27" Oracle.expectedResults
        == Just (Oracle.VInt 111)
        && lookup "tailSum10000" Oracle.expectedResults
          == Just (Oracle.VInt 50005000)
        && lookup "diamond" Oracle.expectedResults
          == Just (Oracle.VInt 84)
        && lookup "hello" Oracle.expectedResults
          == Just (Oracle.VStr "hello"))
  , ("oracle-args-fuel",
      Oracle.kernelArgs "fib20" == [20]
        && Oracle.kernelArgs "hello" == []
        && Oracle.fuelBound == 50000000)
  , ("oracle-shortparent",
      Oracle.shortParent "A.B.C" == "C"
        && Oracle.shortParent "NoDot" == "NoDot"
        && Oracle.shortParent "" == "")
  , ("oracle-eqfoldcase",
      Oracle.eqFoldCaseB9 "AbC" "aBc"
        && not (Oracle.eqFoldCaseB9 "ab" "abc"))
  , ("oracle-methodkey",
      Oracle.methodKeyB3 "Bench.Program" "Run" == "bench.program.run"
        && Oracle.methodKeyB3 "" "M" == ".m")
  , ("oracle-dispatch-agree",
      let idx = Oracle.dispatchIndexB3 dispatchPairs
      in Oracle.lookupDispatchB3 idx "BENCH.PROGRAM" "RUN"
          == naiveDispatch dispatchPairs "BENCH.PROGRAM" "RUN"
        && Oracle.lookupDispatchB3 idx "Other.Type" "Main"
          == [("Other.Type", "Main")]
        && Oracle.lookupDispatchB3 idx "No" "Such" == [])
  ]

-- ---------------------------------------------------------------------------
-- Scale leg: corpus-scale single-pass behavior, deterministic output
-- ---------------------------------------------------------------------------

-- | Fifty thousand inputs over five thousand distinct keys.
bigInts :: [Int]
bigInts = [i `mod` 5000 | i <- ([1 .. 50000] :: [Int])]

-- | Five hundred closure names for descriptor scaling.
bigClosures :: [String]
bigClosures = ["Closure" ++ show i | i <- ([1 .. 500] :: [Int])]

-- | Five thousand dispatch pairs over a 500x50 key grid.
bigPairs :: [(String, String)]
bigPairs =
  [ ("Type" ++ show (i `mod` 500), "Method" ++ show (i `mod` 50))
  | i <- ([1 .. 5000] :: [Int])
  ]

scaleChecks :: [Check]
scaleChecks =
  [ ("scale-lower-dedup-50k",
      Lower.dedupSortedB3 bigInts == [0 .. 4999]
        && Lower.distinctCountB3 bigInts == 5000)
  , ("scale-lower-concatdiff",
      Lower.concatDiffB3 (replicate 2000 "abcd") "!"
        == concat (replicate 2000 "abcd") ++ "!")
  , ("scale-dispatch-5k-dup",
      Lower.dedupSortedB3 bigPairs
        == sortNubRef bigPairs)
  , ("scale-dedup-50k",
      Verifier.dedupSortedB3 bigInts == [0 .. 4999])
  , ("scale-countdistinct-50k",
      Verifier.countDistinctB3 bigInts == 5000
        && Verifier.dedupSortedB3 bigInts
          == Verifier.dedupSortedB3 bigInts)
  , ("scale-alldistinct",
      Verifier.allDistinctB3 ([1 .. 50000] :: [Int])
        && not (Verifier.allDistinctB3
                  (([1 .. 50000] :: [Int]) ++ [1])))
  , ("scale-minus-20k",
      Ilc.minusSortedB3 ([1 .. 20000] :: [Int]) [2, 4 .. 20000]
        == [1, 3 .. 19999])
  , ("scale-intersect-20k",
      Ilc.intersectSortedB3 ([1 .. 20000] :: [Int]) [2, 4 .. 20000]
        == [2, 4 .. 20000])
  , ("scale-descriptor-500",
      case Ilc.rootDescriptorXmlB3Checked "ScaleApp" ["Main"] []
              (take 250 bigClosures) (drop 250 bigClosures) of
        Right xml -> length xml > 10000
          && xml
            == Ilc.rootDescriptorXmlB3Text "ScaleApp" ["Main"] []
                (take 250 bigClosures) (drop 250 bigClosures)
        Left _err -> False)
  , ("scale-cache-5k",
      let entries =
            [("k" ++ show i, "v" ++ show i)
              | i <- ([1 .. 5000] :: [Int])]
          cache = Daemon.daemonCacheFromListB3 entries
      in Daemon.daemonCacheSize cache == 5000
        && Daemon.lookupDaemonCache "k5000" cache == Just "v5000")
  , ("scale-routing-10k",
      length (Daemon.stripRoutingB3
                (replicate 5000 "--daemon" ++ replicate 5000 "x.hs"))
        == 5000)
  , ("scale-dispatch-5k",
      let idx = Oracle.dispatchIndexB3 bigPairs
      in Oracle.lookupDispatchB3 idx "TYPE7" "METHOD7"
          == naiveDispatch bigPairs "TYPE7" "METHOD7"
        && Oracle.lookupDispatchB3 idx "No" "Such" == [])
  , ("scale-stubs-roundtrip",
      case Ilc.verifyPeCoffStub (Ilc.peCoffStubBytes "B3Scale") of
        Right () -> case Ilc.verifyMachOStub
                          (Ilc.machoStubBytes "B3Scale") of
          Right () -> case Ilc.verifyElfStub
                            (Ilc.elfStubBytes "B3Scale") of
            Right () -> True
            Left _err -> False
          Left _err -> False
        Left _err -> False)
  ]

-- ---------------------------------------------------------------------------
-- Refusal leg: corrupt/out-of-contract inputs fail closed
-- ---------------------------------------------------------------------------

refuseChecks :: [Check]
refuseChecks =
  [ ("refuse-dll-empty", isLeftE (Verifier.verifyDll BS.empty))
  , ("refuse-dll-garbage",
      isLeftE (Verifier.verifyDll (BS.pack [0, 1, 2, 3, 4, 5, 6, 7, 8, 9])))
  , ("refuse-dll-truncated-mz", isLeftE (Verifier.verifyDll (BS.pack [77, 90])))
  , ("refuse-asmrefs-garbage",
      isLeftE (Verifier.dllAssemblyRefNames BS.empty))
  , ("refuse-maxstack-garbage",
      isLeftE (Verifier.maxStackVerify BS.empty))
  , ("refuse-eval-dll", isLeftE (Oracle.evalDll BS.empty))
  , ("refuse-eval-kernel",
      isLeftE (Oracle.evalKernel BS.empty "Nope"))
  , ("refuse-eval-method",
      isLeftE (Oracle.evalMethod BS.empty "Nope" []))
  , ("refuse-driver-unknown-flag",
      isLeftE (Driver.parseClrArgsB3 "clr-unknown-net10-ghc"
                ["--bogus-flag"]))
  , ("refuse-driver-missing-refarg",
      isLeftE (Driver.parseClrArgsB3 "clr-unknown-net10-ghc"
                ["-fclr-ref"]))
  , ("refuse-driver-host-macro",
      isLeftE (Driver.parseClrArgsB3 "clr-unknown-net10-ghc"
                ["-Dx86_64_HOST_ARCH"]))
  , ("refuse-driver-target-9",
      isLeftE (Driver.parseClrArgsB3 "clr-unknown-net10-ghc"
                ["-fclr-target=9"]))
  , ("refuse-target-9", isLeftE (Target.clrValidateTarget "9"))
  , ("refuse-target-alpha", isLeftE (Target.clrValidateTarget "abc"))
  , ("refuse-target-empty", isLeftE (Target.clrValidateTarget ""))
  , ("refuse-triple-host",
      isLeftE (Target.clrValidateTriple "x86_64-linux"))
  , ("refuse-triple-empty", isLeftE (Target.clrValidateTriple ""))
  , ("refuse-confine-abs",
      isLeftE (Ilc.confineOutputPath "/abs/x.dll"))
  , ("refuse-confine-dotdot",
      isLeftE (Ilc.confineOutputPath "../x.dll"))
  , ("refuse-confine-url",
      isLeftE (Ilc.confineOutputPath "https://h/x.dll"))
  , ("refuse-confine-inputs",
      isLeftE (Ilc.confineIlcInputs ["/abs/x.dll"]))
  , ("refuse-ilc-response-empty-app",
      isLeftE (Ilc.ilcResponseFileChecked "" Ilc.RidOsxArm64 []))
  , ("refuse-ilc-response-mismatch",
      isLeftE (Ilc.verifyIlcResponseFile "corrupt" "A"
                Ilc.RidOsxArm64 []))
  , ("refuse-linker-empty-app",
      isLeftE (Ilc.nativeLinkerRspChecked "" Ilc.RidOsxArm64 []))
  , ("refuse-descriptor-empty-app",
      isLeftE (Ilc.rootDescriptorXmlB3Checked "" ["E"] [] ["H"] ["C"]))
  , ("refuse-descriptor-overlap",
      isLeftE (Ilc.rootDescriptorXmlB3Checked "A" ["E"] [] ["H"] ["H"]))
  , ("refuse-emit-empty-app",
      isLeftE (Emitter.emitRealKernelB3
                (b3KernelNoPin
                  { KernelCommon.rkApp = "" })))
  , ("refuse-pecoff-empty",
      isLeftE (Ilc.verifyPeCoffStub BS.empty))
  , ("refuse-macho-empty",
      isLeftE (Ilc.verifyMachOStub BS.empty))
  , ("refuse-elf-empty",
      isLeftE (Ilc.verifyElfStub BS.empty))
  ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  (a1, f1) <- runLeg "perf-clr-live-driver-b3-agree" agreeChecks
  (a2, f2) <- runLeg "perf-clr-live-driver-b3-scale" scaleChecks
  (a3, f3) <- runLeg "perf-clr-live-driver-b3-refuse" refuseChecks
  let total = a1 + a2 + a3
      failed = f1 + f2 + f3
  putStrLn ("tally: asserts=" ++ show total ++ " failed=" ++ show failed)
  case failed == 0 of
    True -> exitSuccess
    False -> exitFailure
