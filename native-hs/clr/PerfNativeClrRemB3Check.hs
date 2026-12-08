-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification for the @perf/native-clr-rem-b3@ slice:
-- Haskell O(N log N) single-pass optimization of the live-CLR and
-- NoFib kernel builders under @native-hs/clr/@.
--
-- The slice keeps every emitted byte identical while moving the
-- assembly hot paths from quadratic @(++)@ chains, repeated 'length'
-- traversals, and repeated linear name scans to strict single-pass
-- builders (See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe';
-- INV-QUAL-006: no benchmark-name special-casing, no new flags):
--
-- * 'ClrLiveKernelsTier1': 'colOrderValsB3' (single-pass column order,
--   no @(++)@), 'snocB3'\/'appendB3' splices in 'mkKernel' and
--   'orderMethod'.
-- * 'ClrLiveKernelsTier2': 'tagB3' name tags, 'snocB3' kernel splices,
--   'appendB3' in 'bbRunMethod'.
-- * 'ClrLiveKernelsTier2b': 'snocB3' in 'mkKernel'.
-- * 'ClrLiveKernelsTier3': 'snocB3' in 'mkConcKernel',
--   'spawnInstrsB3' for the resolve prologues, 'concFieldsB3' and
--   'concFields3B3' for the static field tables.
-- * 'ClrLiveKernelsTier4': 'snocB3' in 'mkKernel'\/'mkKernelF',
--   'appendB3' for the six-chunk @JPO@\/@JPA@ bodies.
-- * 'ClrLiveNofibCorpus': 'programCountB3' (strict 'foldl'' count),
--   'programNameSetB3' (strict single-pass 'Set'), 'memberProgramB3'.
-- * 'ClrLiveNofibKernels': 'nofibKernelIndexB3' (strict single-pass
--   'Map'), 'lookupNofibB3'.
-- * 'ClrNofibLiveExe': 'buildConstsB3' (single-pass lockstep arg
--   build, byte-identical refusal), 'snocB3'\/'appendB3' in
--   'liveAsmFor'.
--
-- Every leg prints @Pass@\/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: regression pins (exact kernel counts, stdout literals,
-- method shapes), positive pins (valid lookups, successful bundle
-- assembly, scaled single-pass behavior), and negative pins
-- (misses, duplicates, arity mismatches, bad constants fail closed).
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wincomplete-patterns -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers -package directory -package filepath \
-- >   -package process -package unix \
-- >   -inative-hs/clr -inative-hs/codegen -inative-hs/jstg \
-- >   -main-is Main native-hs/clr/PerfNativeClrRemB3Check.hs \
-- >   -outputdir <work>/obj -o <work>/perf-native-clr-rem-b3-check
module Main (main) where

import CilAst
  ( CilAssembly (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  )
import ClrLiveKernelCommon (RealKernel (..))
import qualified ClrLiveKernelsTier1 as T1
import qualified ClrLiveKernelsTier2 as T2
import qualified ClrLiveKernelsTier2b as T2b
import qualified ClrLiveKernelsTier3 as T3
import qualified ClrLiveKernelsTier4 as T4
import qualified ClrLiveNofibCorpus as Corpus
import qualified ClrLiveNofibKernels as Kernels
import qualified ClrNofibHarness as Harness
import qualified ClrNofibLiveExe as LiveExe
-- No Data.List fold import: the one census below is a total explicit
-- strict recursion (INV-QUAL-004).
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.CPUTime (getCPUTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

-- | One named assertion: the label plus whether it holds.
type Check = (String, Bool)

-- | Run one leg, printing a verdict line with exact counts.
-- Returns @(asserts, failures)@.
runLeg :: String -> [Check] -> IO (Int, Int)
runLeg name checks = do
  let failed = [n | (n, ok) <- checks, not ok]
  if null failed
    then putStrLn ("Pass: " ++ name ++ " -- asserts=" ++ show (length checks) ++ " failed=0")
    else do
      putStrLn ("FAIL: " ++ name ++ " -- asserts=" ++ show (length checks)
        ++ " failed=" ++ show (length failed))
      mapM_ (putStrLn . ("  failed: " ++)) (take 10 failed)
  return (length checks, length failed)

-- | Find a kernel by benchmark and variant names.
findKernel :: [RealKernel] -> String -> String -> Maybe RealKernel
findKernel kernels bench variant =
  case filter (\k -> rkBenchmark k == bench && rkVariant k == variant) kernels of
    [k] -> Just k
    _ -> Nothing

-- | Find a method by name in a kernel program.
findMethod :: RealKernel -> String -> Maybe CilMethod
findMethod kernel want =
  case filter (\m -> metName m == want) (tdMethods (rkProgram kernel)) of
    [m] -> Just m
    _ -> Nothing

-- | The method body ends in @IRet@ (total: @reverse@ then match).
endsRet :: [CilInstr] -> Bool
endsRet instrs = case reverse instrs of
  IRet : _ -> True
  _ -> False

-- | The method body starts with the given instruction (total).
startsWith :: CilInstr -> [CilInstr] -> Bool
startsWith want instrs = case instrs of
  first : _ -> first == want
  _ -> False

-- | The expected stdout ends in @LF@ (total: @reverse@ then match).
endsLF :: String -> Bool
endsLF s = case reverse s of
  '\n' : _ -> True
  _ -> False

-- | Regression: exact kernel counts per tier plus corpus and NoFib.
tierCountChecks :: [Check]
tierCountChecks =
  [ ("tier1-count", length T1.tier1Kernels == 10)
  , ("tier2-count", length T2.tier2Kernels == 10)
  , ("tier2b-count", length T2b.tier2bKernels == 3)
  , ("tier3-count", length T3.tier3Kernels == 12)
  , ("tier4-count", length T4.tier4Kernels == 4)
  , ("nofib-count", length Kernels.nofibKernels == 12)
  , ("corpus-count", length Corpus.allPrograms == 12)
  ]

-- | Regression: exact @(benchmark, variant, stdout)@ pins for Tier 1.
tier1StdoutChecks :: [Check]
tier1StdoutChecks = map pin
  [ ("collatz", "default", "859845\n")
  , ("fib", "default", "196418\n")
  , ("tak", "default", "8\n")
  , ("nqueens", "default", "724\n")
  , ("tail-sum", "int64", "1784293664\n")
  , ("tail-sum", "integer-tail", "1784293664\n")
  , ("higher-order-pap", "fusion", "457602102625000\n")
  , ("higher-order-pap", "opaque-pap", "457602102625000\n")
  , ("thunk-sieve", "default", "1223097\n")
  , ("rb-tree-map", "default", "44695368\n")
  ]
  where
    pin (bench, variant, expected) =
      ( "tier1-stdout:" ++ bench ++ ":" ++ variant
      , case findKernel T1.tier1Kernels bench variant of
          Just k -> rkExpectedStdout k == expected
          Nothing -> False
      )

-- | Regression: @word-bitops@ pins plus non-empty LF-terminated
-- stdout for every remaining Tier-2 kernel.
tier2StdoutChecks :: [Check]
tier2StdoutChecks =
  [ ( "tier2-stdout:word-bitops:direct"
    , case findKernel T2.tier2Kernels "word-bitops" "direct" of
        Just k -> rkExpectedStdout k == "6450170324462725651\n"
        Nothing -> False
    )
  , ( "tier2-stdout:word-bitops:wrapper"
    , case findKernel T2.tier2Kernels "word-bitops" "wrapper" of
        Just k -> rkExpectedStdout k == "6450170324462725651\n"
        Nothing -> False
    )
  , ( "tier2-stdout:all-nonempty-lf"
    , all (\k -> not (null (rkExpectedStdout k))
        && endsLF (rkExpectedStdout k)) T2.tier2Kernels
    )
  , ( "tier2-apps:live-prefix"
    , all (\k -> take 5 (rkApp k) == "live-") T2.tier2Kernels
    )
  ]

-- | Regression: exact stdout pins for Tier 2b.
tier2bStdoutChecks :: [Check]
tier2bStdoutChecks = map pin
  [ ("bignum-arith-show", "show", "5624\n")
  , ("bignum-arith-show", "sentinel-t22671", "315653\n")
  , ("bytestring-builder-binary", "default", "46447452\n")
  ]
  where
    pin (bench, variant, expected) =
      ( "tier2b-stdout:" ++ bench ++ ":" ++ variant
      , case findKernel T2b.tier2bKernels bench variant of
          Just k -> rkExpectedStdout k == expected
          Nothing -> False
      )

-- | Regression: exact stdout pins for Tier 3.
tier3StdoutChecks :: [Check]
tier3StdoutChecks = map pin
  [ ("ffi-downcall-upcall", "unsafe-downcall", "21475644948600\n")
  , ("ffi-downcall-upcall", "safe-downcall", "21475644948600\n")
  , ("ffi-downcall-upcall", "callback", "150085000\n")
  , ("ffi-downcall-upcall", "foreignptr-finalize", "21475644948601\n")
  , ("exception-catch-unwind", "sync", "128001\n")
  , ("exception-catch-unwind", "async", "2001\n")
  , ("exception-catch-unwind", "cancel-O0", "2001\n")
  , ("atomic-primops-cas", "default", "40001\n")
  , ("mvar-pingpong", "default", "20001\n")
  , ("stm-contended-bank", "default", "16018\n")
  , ("thread-ring", "default", "20001\n")
  , ("thread-enumerate", "default", "64001\n")
  ]
  where
    pin (bench, variant, expected) =
      ( "tier3-stdout:" ++ bench ++ ":" ++ variant
      , case findKernel T3.tier3Kernels bench variant of
          Just k -> rkExpectedStdout k == expected
          Nothing -> False
      )

-- | Regression: exact stdout pins for Tier 4.
tier4StdoutChecks :: [Check]
tier4StdoutChecks = map pin
  [ ("compile-module-graph", "default", "762445568\n")
  , ("json-parse-render", "default", "37221636\n")
  , ("self-compile-hello", "backend", "Hello, benchmark!\n")
  , ("self-compile-hello", "source_composite", "Hello, benchmark!\n")
  ]
  where
    pin (bench, variant, expected) =
      ( "tier4-stdout:" ++ bench ++ ":" ++ variant
      , case findKernel T4.tier4Kernels bench variant of
          Just k -> rkExpectedStdout k == expected
          Nothing -> False
      )

-- | Regression: exact @(benchmark, stdout)@ pins for NoFib kernels.
nofibStdoutChecks :: [Check]
nofibStdoutChecks = map pin
  [ ("tak", "7\n")
  , ("fibheaps", "6765\n")
  , ("queens", "724\n")
  , ("primes", "25\n")
  , ("wheel-sieve1", "168\n")
  , ("bernoulli", "5\n66\n")
  , ("digits-of-e1", "2718281828\n")
  , ("integrate", "332833500\n")
  , ("rfib", "832040\n")
  , ("exp3_8", "6561\n")
  , ("ackermann", "125\n")
  , ("paraffins", "16796\n")
  ]
  where
    pin (bench, expected) =
      ("nofib-stdout:" ++ bench, any
        (\k -> rkBenchmark k == bench && rkExpectedStdout k == expected)
        Kernels.nofibKernels)

-- | Regression: every kernel program carries static @Run@ and
-- @PrintOracle@ (pins the 'mkKernel' snoc splice), plus the
-- restructured @ColOrder@\/@JPO@\/@JPA@ bodies.
kernelShapeChecks :: [Check]
kernelShapeChecks =
  [ ( "shape:run-printoracle"
    , all hasBoth allKernels
    )
  , ("shape:colorder-length", colOrderLen == 45)
  , ("shape:colorder-first", colOrderFirst)
  , ("shape:colorder-last", colOrderLast)
  , ("shape:jpo-tail", jpoTail)
  , ("shape:jpa-tail", jpaTail)
  ]
  where
    allKernels =
      T1.tier1Kernels ++ T2.tier2Kernels ++ T2b.tier2bKernels
        ++ T3.tier3Kernels ++ T4.tier4Kernels ++ Kernels.nofibKernels
    hasBoth k = findMethod k "Run" /= Nothing
      && findMethod k "PrintOracle" /= Nothing
    colOrderBody = findKernel T1.tier1Kernels "nqueens" "default"
      >>= flip findMethod "ColOrder"
    colOrderLen = case colOrderBody of
      Just m -> length (metBody m)
      Nothing -> -1
    colOrderFirst = case colOrderBody of
      Just m -> startsWith (ILdcI4 10) (metBody m)
      Nothing -> False
    colOrderLast = case colOrderBody of
      Just m -> endsRet (metBody m)
      Nothing -> False
    jpoBody = findKernel T4.tier4Kernels "json-parse-render" "default"
      >>= flip findMethod "JPO"
    jpaBody = findKernel T4.tier4Kernels "json-parse-render" "default"
      >>= flip findMethod "JPA"
    jpoTail = case jpoBody of
      Just m -> length (metBody m) > 40 && endsRet (metBody m)
      Nothing -> False
    jpaTail = case jpaBody of
      Just m -> length (metBody m) > 40 && endsRet (metBody m)
      Nothing -> False

-- | Positive + negative: corpus lookup agreement, misses, duplicates.
corpusLookupChecks :: [Check]
corpusLookupChecks =
  [ ("corpus:count", Corpus.programCountB3 == 12)
  , ("corpus:set-size", Set.size Corpus.programNameSetB3 == 12)
  , ("corpus:all-found", all found Corpus.programNames)
  , ("corpus:all-member", all Corpus.memberProgramB3 Corpus.programNames)
  , ("corpus:miss-nothing",
      Corpus.lookupProgramB3 "no-such-bench-xyz" Corpus.allPrograms == Nothing)
  , ("corpus:miss-empty",
      Corpus.lookupProgramB3 "" Corpus.allPrograms == Nothing)
  , ("corpus:miss-member",
      not (Corpus.memberProgramB3 "no-such-bench-xyz"))
  , ("corpus:duplicate-refused",
      Corpus.lookupProgramB3 "tak" (take 1 Corpus.allPrograms
        ++ take 1 Corpus.allPrograms) == Nothing)
  ]
  where
    found name = case Corpus.lookupProgramB3 name Corpus.allPrograms of
      Just p -> Corpus.lpBench p == name
      Nothing -> False

-- | Positive + negative: NoFib index agreement and misses.
nofibIndexChecks :: [Check]
nofibIndexChecks =
  [ ("nofib:index-size", Map.size Kernels.nofibKernelIndexB3 == 12)
  , ("nofib:index-agrees", and (map agree Kernels.nofibKernels))
  , ("nofib:miss", Kernels.lookupNofibB3 "no-such-bench-xyz" == Nothing)
  , ("nofib:miss-empty", Kernels.lookupNofibB3 "" == Nothing)
  ]
  where
    agree k = case Kernels.lookupNofibB3 (rkBenchmark k) of
      Just hit -> rkBenchmark hit == rkBenchmark k
        && rkExpectedStdout hit == rkExpectedStdout k
      Nothing -> False

-- | Positive + negative: 'liveAsmFor' succeeds for all 12 kernels
-- with the exact console shape; 'findEntryB3' and 'buildConstsB3'
-- fail closed on bad inputs with byte-identical refusals.
liveExeChecks :: [Check]
liveExeChecks =
  [ ("live-exe:all-assemble", all isRight assembled)
  , ("live-exe:app-names", and (map appOk Harness.nofibKernels))
  , ("live-exe:entries", and (map entryOk assembled))
  , ("live-exe:harness-count",
      length Harness.nofibKernels == 32)
  , ("live-exe:main-shape", and (map mainOk (zip Harness.nofibKernels assembled)))
  , ("live-exe:find-empty",
      LiveExe.findEntryB3 [] "Run" == Left "ClrNofibLiveExe: no unique entry method Run")
  , ("live-exe:find-duplicate", case firstMethods of
      Just (ms, name) -> LiveExe.findEntryB3 (ms ++ ms) name
        == Left ("ClrNofibLiveExe: no unique entry method " ++ name)
      Nothing -> False)
  , ("live-exe:consts-single",
      LiveExe.buildConstsB3 [("x", TInt32)] [5] "k" == Right [ILdcI4 5])
  , ("live-exe:consts-pair",
      LiveExe.buildConstsB3 [("x", TInt32), ("y", TInt64)] [1, 2] "k"
        == Right [ILdcI4 1, ILdcI8 2])
  , ("live-exe:consts-arity-low",
      LiveExe.buildConstsB3 [] [1] "tak"
        == Left "ClrNofibLiveExe: argument count for tak: assembly takes 0 but harness supplies 1")
  , ("live-exe:consts-arity-high",
      LiveExe.buildConstsB3 [("x", TInt32)] [] "tak"
        == Left "ClrNofibLiveExe: argument count for tak: assembly takes 1 but harness supplies 0")
  , ("live-exe:consts-badtype",
      case LiveExe.buildConstsB3 [("x", TString)] [1] "k" of
        Left _ -> True
        Right _ -> False)
  ]
  where
    assembled = map LiveExe.liveAsmFor Harness.nofibKernels
    isRight r = case r of
      Right _ -> True
      Left _ -> False
    appOk k = LiveExe.liveAppName k == "nofib-live-" ++ Harness.nkName k
    entryOk r = case r of
      Right asm -> case caEntryPoint asm of
        Just _ -> True
        Nothing -> False
      Left _ -> False
    mainOk (k, r) = case r of
      Right asm -> case reverse (caTypes asm) of
        prog : _ ->
          case filter (\m -> metName m == "Main") (tdMethods prog) of
            [mainM] -> length (metBody mainM) == length (Harness.nkArgs k) + 3
              && endsRet (metBody mainM)
            _ -> False
        _ -> False
      Left _ -> False
    firstMethods = case Harness.nofibKernels of
      k : _ -> case Harness.nofibKernelClass k of
        Right td -> Just (tdMethods td, Harness.nkName k)
        Left _ -> Nothing
      _ -> Nothing

-- | Time @reps@ worst-case (miss) lookups over a corpus; returns
-- @(picoseconds, probes)@. The probe count pins that the loop ran.
timeLookups :: [Corpus.LiveProgram] -> Int -> IO (Integer, Int)
timeLookups progs reps = do
  t0 <- getCPUTime
  let total = goProbes 0 [1 .. reps]
      -- Total: explicit strict recursion over the miss probes
      -- (no bare 'foldl'').
      goProbes :: Int -> [Int] -> Int
      goProbes acc [] = acc
      goProbes acc (_ : rest) =
        let acc' = case Corpus.lookupProgramB3 "zzz-no-such-bench" progs of
              Just _ -> acc + 1000000
              Nothing -> acc + 1
        in acc' `seq` goProbes acc' rest
  total `seq` do
    t1 <- getCPUTime
    return (t1 - t0, total)

-- | O(N) scaling: a 4x corpus must cost well under 4x time
-- (quadratic drift would approach 16x). Bound 8x is generous for
-- timer noise while still refusing superlinear blowup.
scalingChecks :: IO [Check]
scalingChecks = do
  let base = Corpus.allPrograms
      big = base ++ base ++ base ++ base
      reps = 20000
  (t1, n1) <- timeLookups base reps
  (t4, n4) <- timeLookups big reps
  let ratio = if t1 <= 0 then 1.0 else fromIntegral t4 / fromIntegral t1 :: Double
  putStrLn ("scaling: miss12=" ++ show t1 ++ "ps miss48=" ++ show t4
    ++ "ps ratio=" ++ show ratio ++ " bound=8.0")
  return
    [ ("scaling:probes-ran", n1 == reps && n4 == reps)
    , ("scaling:linear-bound", ratio < 8.0)
    ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  (a1, f1) <- runLeg "tier-counts" tierCountChecks
  (a2, f2) <- runLeg "tier1-stdout" tier1StdoutChecks
  (a3, f3) <- runLeg "tier2-stdout" tier2StdoutChecks
  (a4, f4) <- runLeg "tier2b-stdout" tier2bStdoutChecks
  (a5, f5) <- runLeg "tier3-stdout" tier3StdoutChecks
  (a6, f6) <- runLeg "tier4-stdout" tier4StdoutChecks
  (a7, f7) <- runLeg "nofib-stdout" nofibStdoutChecks
  (a8, f8) <- runLeg "kernel-shape" kernelShapeChecks
  (a9, f9) <- runLeg "corpus-lookup" corpusLookupChecks
  (a10, f10) <- runLeg "nofib-index" nofibIndexChecks
  (a11, f11) <- runLeg "live-exe" liveExeChecks
  scaling <- scalingChecks
  (a12, f12) <- runLeg "scaling" scaling
  let asserts = a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11 + a12
      failed = f1 + f2 + f3 + f4 + f5 + f6 + f7 + f8 + f9 + f10 + f11 + f12
  putStrLn ("tally: asserts=" ++ show asserts ++ " failed=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
