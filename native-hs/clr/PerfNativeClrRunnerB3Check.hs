-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained verification for the @perf-native-clr-runner-b3@
-- slice: remaining untouched @native-hs/clr/@ corpus, harness, and
-- profiler @O(N log N)@ optimization.
--
-- The slice linearizes the runner, harness, corpus, and profiler
-- machinery left over by the Tier-9\/Tier-10 slices behind the exact
-- legacy shapes (See Note [B3 CLR Runner Perf] in 'ClrLiveRunner';
-- INV-QUAL-006: no benchmark-name special-casing anywhere):
--
-- * 'ClrLiveRunner.checkSamplesB3': one strict 'foldl'' walk
--   replacing the three full 'any' traversals in 'meanNsChecked';
-- * 'ClrLiveRunner.countIfB3': one strict 'foldl'' census behind the
--   legacy @length . filter@ shape;
-- * 'ClrLiveMain' timing accumulators: 'IORef' difference lists
--   replacing the left-nested @(++)@ 'push' closures;
-- * 'ClrTelemetryProfiler.bodyCensusB3': one strict fold replacing
--   the @sum@\/@length@\/@filter@ traversals in 'staticMetricsIn';
-- * 'ClrTelemetryProfiler.resolveEntryB3': one 'foldr' pass with a
--   single per-method lowering behind 'resolveEntryMethodIn';
-- * 'ClrTelemetryProfiler.countNodes': explicit strict recursion throughout;
-- * 'ClrNofibHarness.reportCountsB3': one strict @(total, passed)@
--   fold behind 'nofibReportJsonB10';
-- * 'ClrNofibHarness.findJstgEntryB3': first-hit walk in
--   'runJstgIdentityLeg';
-- * 'ClrNofibHarness.queensAsmN': difference-list row bodies;
-- * 'ClrLiveNofibCorpus.lookupProgramB3': exact-unique first-hit
--   walk behind 'lookupProgram';
-- * 'ClrNofibLiveExe.findEntryB3': exact-unique method seek behind
--   'liveAsmFor';
-- * 'ClrBenchMain' output lines: 'ShowS' composition behind the
--   runner's per-kernel lines;
-- * 'ClrLiveKernelCommon.mkNativeSourceB10': the indented value
--   bindings shared across both splices.
--
-- Every leg prints @Pass@\/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: agreement pins (B3 shapes value-identical to the legacy
-- paths), positive pins (valid general, boundary, and scaled
-- corpus inputs), and negative pins (corrupt\/out-of-contract
-- inputs fail closed deterministically).
--
-- The bench-runner legs need the runner binary built from
-- @native-hs/clr/ClrBenchMain.hs@: pass @--runner PATH@. Without
-- it those legs skip honestly (the tally counts executed asserts
-- only); the triad gate always passes @--runner@ and asserts the
-- exact tally.
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wincomplete-patterns -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers -package directory -package filepath \
-- >   -package process \
-- >   -inative-hs/clr -inative-hs/jstg -inative-hs/mstg -inative-hs/codegen \
-- >   -main-is Main native-hs/clr/PerfNativeClrRunnerB3Check.hs \
-- >   -outputdir <work>/obj -o <work>/perf-native-clr-runner-b3-check
module Main (main) where

import Data.Char (toLower)
import Data.Either (isRight)
import Data.List (isInfixOf, isSuffixOf)
-- No Data.List fold import: every fold below is a total explicit
-- strict recursion (INV-QUAL-004).
import Data.Word (Word32)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stderr, stdout)
import System.Process (readProcessWithExitCode)

import CilAst
  ( CilAssembly (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , mscorlibRef
  , version0000
  )
import CilSimOracle (OracleValue (..))
import ClrBenchCorpus
  ( KernelSpec (..)
  , allKernels
  , kernelEntry
  , kernelModules
  )
import ClrLiveKernelCommon
  ( mkNativeSource
  , mkNativeSourceB10
  )
import ClrLiveNofibCorpus
  ( LiveProgram (..)
  , allPrograms
  , lookupProgram
  , lookupProgramB3
  , programNames
  )
import ClrLiveRunner
  ( checkSamplesB3
  , countIfB3
  , meanNs
  , meanNsChecked
  )
import ClrNofibHarness
  ( NofibKernel (..)
  , NofibResult (..)
  , expectedNofibValue
  , findJstgEntryB3
  , nofibKernelClass
  , nofibKernelNames
  , nofibKernels
  , nofibReportJson
  , queensAsmN
  , reportCountsB3
  )
import ClrNofibLiveExe
  ( findEntryB3
  , liveAppName
  , liveAsmFor
  )
import ClrTelemetryProfiler
  ( KernelTelemetry (..)
  , NodeCounts (..)
  , PassLevel (..)
  , StaticMetrics (..)
  , addNodes
  , bodyCensusB3
  , countNodes
  , profileKernel
  , resolveEntryB3
  , zeroNodes
  )
import MstgAst
  ( MstgAlt (..)
  , MstgBind (..)
  , MstgExpr (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgRhs (..)
  )
import PeCliVerifier
  ( DecodedInstr (..)
  , MethodBodyInfo (..)
  , OpEffect (..)
  , maxIntSeeded
  )

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | One named assertion.
type Check = (String, Bool)

-- | Report one leg: every failure prints immediately, then the leg
-- verdict line with exact counts. Returns @(asserts, failures)@.
runLeg :: String -> [Check] -> IO (Int, Int)
runLeg name checks = do
  let bad = [n | (n, cond) <- checks, not cond]
  mapM_ (\n -> putStrLn ("FAIL " ++ name ++ ":" ++ n)) bad
  putStrLn ("Pass: " ++ name ++ " -- asserts=" ++ show (length checks)
    ++ " failed=" ++ show (length bad))
  return (length checks, length bad)

-- ---------------------------------------------------------------------------
-- Independent oracles (reimplementations of the legacy shapes)
-- ---------------------------------------------------------------------------

-- | Legacy sample validation: the three full 'any' traversals with
-- NaN-first error priority.
legacyCheckSamples :: [Double] -> Either String ()
legacyCheckSamples xs
  | any isNaN xs = Left "ClrLiveRunner: NaN timing sample"
  | any isInfinite xs = Left "ClrLiveRunner: infinite timing sample"
  | any (< 0) xs = Left "ClrLiveRunner: negative timing sample"
  | otherwise = Right ()

-- | Legacy census: @length . filter@.
legacyCountIf :: (a -> Bool) -> [a] -> Int
legacyCountIf keep xs = length (filter keep xs)

-- | Legacy program search: @filter@-then-singleton-match.
legacyLookupProgram :: String -> [LiveProgram] -> Maybe LiveProgram
legacyLookupProgram name programs =
  case filter ((== name) . lpBench) programs of
    [prog] -> Just prog
    _ -> Nothing

-- | Legacy report counts: @length@ plus @length . filter@.
legacyReportCounts :: [NofibResult] -> (Int, Int)
legacyReportCounts results =
  (length results, length (filter nrPass results))

-- | Legacy entry resolution: @filter@ plus two comprehensions, each
-- re-lowering every name.
legacyResolveEntry :: [(String, Word32)] -> String -> Either String String
legacyResolveEntry methods base = case exact of
  (n : _) -> Right n
  [] -> case cands of
    [] -> Left ("oracle: no method matching entry " ++ base ++ " in [" ++ unwords (map fst methods) ++ "]")
    [n] -> Right n
    ns -> Left ("oracle: ambiguous entry " ++ base ++ ": " ++ unwords ns)
  where
    lowerBase = map toLower base
    isDef (_, tok) = (tok `div` 0x01000000) == 0x06
    defs = filter isDef methods
    exact = [n | (n, _) <- defs, map toLower n == lowerBase]
    cands = [n | (n, _) <- defs, lowerBase `isInfixOf` map toLower n]

-- | Legacy body census: separate @sum@\/@length@\/@filter@
-- traversals.
legacyBodyCensus :: [MethodBodyInfo] -> (Int, Int, Int, Int, Int)
legacyBodyCensus bodies =
  ( sum (map mbiCodeSize bodies)
  , length instrs
  , length (filter isTail instrs)
  , length (filter isVol instrs)
  , stackMaximum stacks
  )
  where
    instrs = concatMap mbiInstrs bodies
    isTail i = diName i == "tail."
    isVol i = diName i == "volatile."
    stacks = map mbiMaxStack bodies
    -- | Total strict stack ceiling: explicit recursion seeded with
    -- the first element, never partial 'maximum' on the raw spine
    -- (INV-QUAL-004). The empty case keeps the exact old @0@; the
    -- nonempty case folds from the head, matching old @maximum@ on
    -- every input including all-negative spines.
    stackMaximum :: [Int] -> Int
    stackMaximum [] = 0
    stackMaximum (s : ss) = maxIntSeeded s ss

-- | Legacy JSTG entry search: @filter@-then-head.
legacyFindJstg :: [(String, a)] -> Maybe String
legacyFindJstg methods = case filter (isInfixOf "jstgIdentity" . fst) methods of
  ((name, _) : _) -> Just name
  [] -> Nothing

-- | Legacy kernel line: the @(++)@ chain from the runner.
legacyOneLine :: (KernelSpec, KernelTelemetry, KernelTelemetry) -> String
legacyOneLine (ks, t0, t6) =
  ksName ks
    ++ ": expected=" ++ show (ksExpected ks)
    ++ " eval0=" ++ show (fst (ktEval t0)) ++ "/" ++ show (snd (ktEval t0))
    ++ " eval6=" ++ show (fst (ktEval t6)) ++ "/" ++ show (snd (ktEval t6))
    ++ " oracle0=" ++ show (ktOracle t0)
    ++ " oracle6=" ++ show (ktOracle t6)
    ++ " instrs=" ++ show (smInstrs (ktStatic t0)) ++ "->" ++ show (smInstrs (ktStatic t6))
    ++ " " ++ verdict
  where
    ok =
      fst (ktEval t0) == ksExpected ks
        && fst (ktEval t6) == ksExpected ks
        && ktOracle t0 == ksExpected ks
        && ktOracle t6 == ksExpected ks
    verdict = if ok then "OK" else "MISMATCH"

-- | Legacy node census: value-identical to the legacy lazy left
-- folds, threaded through total explicit strict recursion
-- (INV-QUAL-004).
legacyCountNodes :: MstgModule -> NodeCounts
legacyCountNodes mm = foldLegacy zeroNodes (map nodesItem (mstgItems mm))
  where
    foldLegacy :: NodeCounts -> [NodeCounts] -> NodeCounts
    foldLegacy acc [] = acc
    foldLegacy acc (n : rest) =
      let acc' = addNodes acc n in acc' `seq` foldLegacy acc' rest
    nodesItem (MBindGroup _ binds) = foldLegacy zeroNodes (map nodesBind binds)
    nodesItem (MStringItem _ _) = zeroNodes
    nodesBind (MstgBind _ rhs) = nodesRhs rhs
    nodesRhs (MClosure _ _ _ _ body _ _) = nodesExpr body
    nodesRhs (MThunk body) = nodesExpr body
    nodesRhs (MSingleEntry body) = nodesExpr body
    nodesRhs (MConRhs _ _ _ _) = zeroNodes {ncCon = 1}
    nodesRhs (MSelector _ _ _) = zeroNodes
    nodesExpr expr = case expr of
      MApp _ _ -> zeroNodes
      MVar _ -> zeroNodes
      MLit _ -> zeroNodes
      MCon _ _ -> zeroNodes {ncCon = 1}
      MOp _ _ _ _ -> zeroNodes
      MCase scrut _ _ alts ->
        foldLegacy (nodesExpr scrut) [nodesExpr rhs | MstgAlt _ _ rhs <- alts]
      MLet _ binds body ->
        foldLegacy (nodesExpr body) (map nodesBind binds)
      MLetNoEscape _ binds body ->
        foldLegacy (nodesExpr body) (map nodesBind binds)
      MTick _ body -> nodesExpr body
      MDirectCall _ _ _ -> zeroNodes {ncDirectCall = 1}
      MPureRecCall _ _ _ _ -> zeroNodes {ncPureRec = 1}
      MUnboxedReturn _ _ -> zeroNodes {ncUnboxedRet = 1}
      MAllocCon _ _ _ -> zeroNodes {ncAllocCon = 1}
      MAllocSelector _ _ _ -> zeroNodes {ncAllocSel = 1}
      MSpeculativeEval _ fast fallback -> addNodes (nodesExpr fast) (nodesExpr fallback)
      MRegionVirtualCon _ _ -> zeroNodes {ncVirtualCon = 1}
      MTmcLoop _ _ nil _ _ _ -> addNodes (zeroNodes {ncTmc = 1}) (nodesExpr nil)
      MManagedSlice _ _ _ -> zeroNodes
      MSimdCountedLoop _ _ _ body -> nodesExpr body
      MMakeHaskellWeak _ _ _ -> zeroNodes
      MChargeBytes _ body -> addNodes (zeroNodes {ncCharge = 1}) (nodesExpr body)

-- | Legacy entry search: @filter@-then-match.
legacyFindEntry :: [CilMethod] -> String -> Either String CilMethod
legacyFindEntry methods want =
  case filter ((== want) . metName) methods of
    [m] -> Right m
    _ -> Left ("ClrNofibLiveExe: no unique entry method " ++ want)

-- ---------------------------------------------------------------------------
-- Legs: runner samples
-- ---------------------------------------------------------------------------

-- | Sample vectors: valid general and boundary inputs, NaN\/infinite\/
-- negative rejections, error-priority collisions, and a scaled
-- 10000-element sweep.
sampleVectors :: [(String, [Double])]
sampleVectors =
  [ ("empty", [])
  , ("valid-single", [3.0])
  , ("valid-many", [1.0, 2.0, 3.5, 100.25])
  , ("valid-zeros", [0.0, 0.0])
  , ("nan-only", [0 / 0])
  , ("nan-head", [0 / 0, 1.0, 2.0])
  , ("nan-tail", [1.0, 2.0, 0 / 0])
  , ("posinf-only", [1 / 0])
  , ("neginf-only", [negate 1 / 0])
  , ("negative-only", [-1.0])
  , ("negative-tail", [1.0, 2.0, -0.5])
  , ("priority-nan-over-neg", [0 / 0, -1.0])
  , ("priority-inf-over-neg", [1 / 0, -1.0])
  , ("priority-nan-over-inf", [0 / 0, 1 / 0])
  , ("scaled-valid", [1.0 .. 10000.0])
  , ("scaled-nan-tail", [1.0 .. 9999.0] ++ [0 / 0])
  ]

-- | Legacy checked mean: empty refusal, then the three 'any'
-- traversals, then the mean.
legacyMeanNsChecked :: [Double] -> Either String Double
legacyMeanNsChecked [] = Left "ClrLiveRunner: empty timing sample"
legacyMeanNsChecked xs = case legacyCheckSamples xs of
  Left why -> Left why
  Right () -> Right (meanNs xs)

runnerSampleChecks :: [Check]
runnerSampleChecks =
  [ ("samples-agree:" ++ tag, checkSamplesB3 xs == legacyCheckSamples xs)
  | (tag, xs) <- sampleVectors
  ]
  ++ [ ("mean-agree:" ++ tag, meanNsChecked xs == legacyMeanNsChecked xs)
     | (tag, xs) <- sampleVectors
     ]
  ++ [ ("countIf-even:" ++ show n, countIfB3 even [1 .. n] == legacyCountIf even [1 .. n])
     | n <- [0, 1, 2, 7, 100, 10000 :: Int]
     ]
  ++ [ ("countIf-all", countIfB3 (const True) "hello" == 5)
     , ("countIf-none", countIfB3 (const False) "hello" == 0)
     ]

-- ---------------------------------------------------------------------------
-- Legs: live NoFib corpus lookups
-- ---------------------------------------------------------------------------

corpusLookupChecks :: [Check]
corpusLookupChecks =
  [ ("lookup-agree:" ++ name
    , lookupProgramB3 name allPrograms == legacyLookupProgram name allPrograms)
  | name <- programNames
  ]
  ++ [ ("lookup-entry-agree:" ++ name
       , lookupProgram name == lookupProgramB3 name allPrograms)
     | name <- programNames
     ]
  ++ [ ("lookup-hit-name:" ++ name
       , fmap lpBench (lookupProgramB3 name allPrograms) == Just name)
     | name <- programNames
     ]
  ++ [ ("lookup-missing", lookupProgramB3 "no-such-bench" allPrograms == Nothing)
     , ("lookup-empty-name", lookupProgramB3 "" allPrograms == Nothing)
     , ("lookup-empty-list", lookupProgramB3 "tak" [] == Nothing)
     , ("lookup-duplicate"
       , lookupProgramB3 "tak" [mkProg "tak", mkProg "tak"] == Nothing)
     , ("lookup-unique-pair"
       , fmap lpBench (lookupProgramB3 "b" [mkProg "a", mkProg "b"]) == Just "b")
     , ("programnames-agree", programNames == map lpBench allPrograms)
     , ("program-quota", length allPrograms == 12)
     ]
  where
    mkProg :: String -> LiveProgram
    mkProg name = LiveProgram name "cat" "desc" "src" "out"

-- ---------------------------------------------------------------------------
-- Legs: harness reports, queens builders, JSTG entry
-- ---------------------------------------------------------------------------

-- | Synthetic harness row.
mkRow :: String -> Bool -> NofibResult
mkRow name pass = NofibResult name "multicap" (VInt 1) (VInt 1) 0 pass

-- | Real-corpus rows without executing the pipeline: every kernel
-- passes against its own reference.
kernelRows :: [NofibResult]
kernelRows =
  [ NofibResult (nkName k) "multicap" (nkRef k) (nkRef k) 0 True
  | k <- nofibKernels
  ]

harnessReportChecks :: [Check]
harnessReportChecks =
  [ ("counts-agree:empty", reportCountsB3 [] == legacyReportCounts [])
  , ("counts-agree:all-pass"
    , reportCountsB3 rows == legacyReportCounts rows)
  , ("counts-agree:mixed"
    , reportCountsB3 mixed == legacyReportCounts mixed)
  , ("counts-agree:real", reportCountsB3 kernelRows == legacyReportCounts kernelRows)
  , ("counts-scaled"
    , reportCountsB3 (concat (replicate 50 mixed)) == (150, 50))
  , ("report-total", ("\"total\":" ++ show n) `isInfixOf` rep)
  , ("report-passed", ("\"passed\":" ++ show m) `isInfixOf` rep)
  , ("report-modes", "\"modes\":" `isInfixOf` rep)
  ]
  ++ [ ("expected-value:" ++ nkName k
       , expectedNofibValue (nkName k) == Just (nkRef k))
     | k <- nofibKernels
     ]
  ++ [ ("kernelnames-agree", nofibKernelNames == map nkName nofibKernels)
     ]
  where
    rows = [mkRow "a" True, mkRow "b" True, mkRow "c" False]
    mixed = [mkRow ("k" ++ show i) (even i) | i <- [1 .. 3 :: Int]]
    (n, m) = reportCountsB3 kernelRows
    rep = nofibReportJson kernelRows

harnessQueensJstgChecks :: [Check]
harnessQueensJstgChecks =
  [ ("queens-name", caName (queensAsmN "q" 2) == "nofib-q")
  , ("queens-boundary", caName (queensAsmN "q" 0) == "nofib-q")
  , ("queens-method-present", any ((== "q0") . metName) (allMethods (queensAsmN "q" 2)))
  , ("queens-n-distinct", queensAsmN "a" 1 /= queensAsmN "b" 1)
  , ("queens-full", caName (queensAsmN "queens" 7) == "nofib-queens")
  , ("jstg-agree:empty", findJstgEntryB3 ([] :: [(String, Int)]) == legacyFindJstg [])
  , ("jstg-agree:none", findJstgEntryB3 noHit == legacyFindJstg noHit)
  , ("jstg-agree:first", findJstgEntryB3 hitFirst == legacyFindJstg hitFirst)
  , ("jstg-agree:later", findJstgEntryB3 hitLater == legacyFindJstg hitLater)
  , ("jstg-agree:multi", findJstgEntryB3 hitMulti == legacyFindJstg hitMulti)
  , ("jstg-first-hit", findJstgEntryB3 hitMulti == Just "K::jstgIdentity")
  , ("jstg-missing", findJstgEntryB3 noHit == Nothing)
  ]
  where
    allMethods :: CilAssembly -> [CilMethod]
    allMethods asm = concatMap tdMethods (caTypes asm)
    noHit :: [(String, Int)]
    noHit = [("System.Object::.ctor", 1), ("K::other", 2)]
    hitFirst :: [(String, Int)]
    hitFirst = [("K::jstgIdentity", 1), ("K::other", 2)]
    hitLater :: [(String, Int)]
    hitLater = [("K::other", 1), ("K::jstgIdentityAux", 2)]
    hitMulti :: [(String, Int)]
    hitMulti = [("K::jstgIdentity", 1), ("K::other", 2), ("J::jstgIdentity", 3)]

-- ---------------------------------------------------------------------------
-- Legs: profiler census, entry resolution, node counts
-- ---------------------------------------------------------------------------

-- | Synthetic decoded instruction.
mkInstr :: String -> DecodedInstr
mkInstr name = DecodedInstr 0 name 1 Nothing [] True (EffFixed 0 0)

-- | Synthetic method body.
mkBody :: Int -> Int -> [String] -> MethodBodyInfo
mkBody codeSize maxStack names =
  MethodBodyInfo 0 False codeSize maxStack 0 (map mkInstr names) []

profilerCensusChecks :: [Check]
profilerCensusChecks =
  [ ("census-agree:" ++ tag, bodyCensusB3 bodies == legacyBodyCensus bodies)
  | (tag, bodies) <- censusCases
  ]
  ++ [ ("census-empty", bodyCensusB3 [] == (0, 0, 0, 0, 0))
     , ("census-single", bodyCensusB3 [mkBody 10 8 []] == (10, 0, 0, 0, 8))
     , ("census-maxstack", bodyCensusB3 [mkBody 4 3 [], mkBody 4 9 [], mkBody 4 5 []]
         == (12, 0, 0, 0, 9))
     ]
  where
    censusCases :: [(String, [MethodBodyInfo])]
    censusCases =
      [ ("tail-vol", [mkBody 100 8 ["tail.", "volatile.", "ldc.i4", "tail."]])
      , ("multi", [ mkBody 50 4 ["tail.", "nop"]
                  , mkBody 70 16 ["volatile.", "volatile.", "ret"]
                  ])
      , ("plain", [mkBody 30 2 ["ldarg.0", "call", "ret"]])
      , ("scaled", [mkBody 20 4 (replicate 25 "tail." ++ replicate 25 "nop")
                   | _ <- [1 .. 100 :: Int]])
      ]

-- | Definition-table token; member references use @0x0A000000@.
defTok :: Word32
defTok = 0x06000000

-- | Member-reference token (never an entry hit).
refTok :: Word32
refTok = 0x0A000000

profilerEntryNodesChecks :: [Check]
profilerEntryNodesChecks =
  [ ("entry-agree:" ++ tag, resolveEntryB3 methods base == legacyResolveEntry methods base)
  | (tag, methods, base) <- entryCases
  ]
  ++ [ ("entry-exact", resolveEntryB3 [("Run", defTok)] "run" == Right "Run")
     , ("entry-exact-beats-infix"
       , resolveEntryB3 [("abX", defTok), ("ab", defTok)] "ab" == Right "ab")
     , ("entry-missing", resolveEntryB3 [("Run", defTok)] "nope"
         == Left "oracle: no method matching entry nope in [Run]")
     , ("entry-nondef-ignored", resolveEntryB3 [("Run", refTok)] "run"
         == Left "oracle: no method matching entry run in [Run]")
     , ("entry-empty", resolveEntryB3 [] "run"
         == Left "oracle: no method matching entry run in []")
     ]
  ++ [ ("nodes-agree:" ++ ksName ks ++ "#" ++ show i
       , countNodes m == legacyCountNodes m)
     | ks <- allKernels
     , (i, m) <- zip [0 :: Int ..] (kernelModules ks)
     ]
  where
    entryCases :: [(String, [(String, Word32)], String)]
    entryCases =
      [ ("single-infix", [("K::jstgIdentityImpl", defTok), ("K::other", defTok)], "jstgIdentity")
      , ("ambiguous", [("A::runFast", defTok), ("B::runSlow", defTok)], "run")
      , ("case-exact", [("FooBar", defTok)], "foobar")
      , ("mixed-tokens", [("Run", refTok), ("Run", defTok)], "run")
      ]

-- ---------------------------------------------------------------------------
-- Legs: live-exe bundles and entry search
-- ---------------------------------------------------------------------------

-- | A kernel whose single class defines the entry method twice: the
-- class resolves, but the entry seek fails closed on the duplicate.
bogusKernel :: NofibKernel
bogusKernel =
  NofibKernel "bogus" [] (VInt 0)
    (CilAssembly "bogus" version0000 [bogusClass] Nothing)
    "cat" "" ""
  where
    bogusClass :: CilTypeDef
    bogusClass = CilTypeDef "Nofib" "Kernels" True True False
      (mscorlibRef "System" "Object") [] [bogusMethod, bogusMethod]
    bogusMethod :: CilMethod
    bogusMethod = CilMethod "bogus" TInt32 [] True True False True
      [] Nothing [ILdcI4 0, IRet] Nothing False

liveExeChecks :: [Check]
liveExeChecks =
  [ ("liveasm-right:" ++ nkName k, isRight (liveAsmFor k))
  | k <- nofibKernels
  ]
  ++ [ ("appname:" ++ nkName k, liveAppName k == "nofib-live-" ++ nkName k)
     | k <- nofibKernels
     ]
  ++ seekChecks
  ++ [ ("liveasm-bogus"
       , liveAsmFor bogusKernel
           == Left "ClrNofibLiveExe: no unique entry method bogus")
     ]
  where
    seekChecks :: [Check]
    seekChecks = case nofibKernels of
      [] -> [("liveexe-nonempty-corpus", False)]
      (k0 : _) -> case nofibKernelClass k0 of
        Left _ -> [("liveexe-class-resolves", False)]
        Right td ->
          let ms = tdMethods td
              want = nkName k0
          in [ ("liveexe-methods-nonempty", not (null ms))
             , ("seek-agree-hit", findEntryB3 ms want == legacyFindEntry ms want)
             , ("seek-agree-miss"
               , findEntryB3 ms "no-such-method" == legacyFindEntry ms "no-such-method")
             , ("seek-hit-right", isRight (findEntryB3 ms want))
             ]
             ++ case ms of
               [] -> [("seek-dup-none", True)]
               (m0 : _) ->
                 [ ("seek-dup"
                   , findEntryB3 [m0, m0] want
                       == legacyFindEntry [m0, m0] want)
                 , ("seek-dup-fails"
                   , findEntryB3 [m0, m0] want
                       == Left ("ClrNofibLiveExe: no unique entry method " ++ want))
                 , ("seek-empty"
                   , findEntryB3 [] want
                       == Left ("ClrNofibLiveExe: no unique entry method " ++ want))
                 ]

-- ---------------------------------------------------------------------------
-- Legs: native-oracle rendering
-- ---------------------------------------------------------------------------

-- | Small synthetic kernel body.
sampleKernel :: String
sampleKernel = "run = 1\nprintOracle = print 1\n"

commonChecks :: [Check]
commonChecks =
  [ ("mkNative-delegates", mkNativeSource sampleKernel == mkNativeSourceB10 sampleKernel)
  , ("mkNative-markers"
    , "runOnce" `isInfixOf` mkNativeSource sampleKernel
      && "printOracleTop" `isInfixOf` mkNativeSource sampleKernel)
  , ("mkNative-topdecl"
    , "data Foo = Foo" `isInfixOf` mkNativeSource "data Foo = Foo\nrun = 1\nprintOracle = print 1\n")
  , ("mkNative-empty", "runOnce" `isInfixOf` mkNativeSource "")
  ]

-- ---------------------------------------------------------------------------
-- Legs: bench-runner binary agreement (needs --runner PATH)
-- ---------------------------------------------------------------------------

-- | Profile one kernel at both pass levels.
runBoth :: KernelSpec
        -> Either String (KernelSpec, KernelTelemetry, KernelTelemetry)
runBoth ks = do
  let mm = kernelEntry ks
      entry = ksEntry ks
  t0 <- profileKernel mm entry Opt0
  t6 <- profileKernel mm entry Opt6
  return (ks, t0, t6)

benchRunnerLegs :: FilePath -> IO (Int, Int)
benchRunnerLegs runner = do
  (ec1, out1, _) <- readProcessWithExitCode runner [] ""
  let outLines = lines out1
      computed = map runBoth allKernels
      legacyLines = map (fmap legacyOneLine) computed
  (_, out2, _) <- readProcessWithExitCode runner [] ""
  (ec3, _, _) <- readProcessWithExitCode runner ["--kernel", "no-such-kernel-xyz"] ""
  runLeg "bench-runner"
    ( [ ("runner-exit", ec1 == ExitSuccess)
      , ("runner-count", length outLines == length allKernels)
      , ("runner-all-ok", all (" OK" `isSuffixOf`) outLines)
      , ("runner-deterministic", out1 == out2)
      , ("runner-unknown-kernel", ec3 == ExitFailure 2)
      ]
      ++ [ ("runner-line:" ++ ksName ks
           , outLine == either (const "<profile-failed>") id legacyLine)
         | (ks, outLine, legacyLine) <- zip3 allKernels outLines legacyLines
         ]
    )

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  args <- getArgs
  let runner = case args of
        ("--runner" : path : _) -> Just path
        _ -> Nothing
  (a1, f1) <- runLeg "runner-samples" runnerSampleChecks
  (a2, f2) <- runLeg "corpus-lookup" corpusLookupChecks
  (a3, f3) <- runLeg "harness-report" harnessReportChecks
  (a4, f4) <- runLeg "harness-queens-jstg" harnessQueensJstgChecks
  (a5, f5) <- runLeg "profiler-census" profilerCensusChecks
  (a6, f6) <- runLeg "profiler-entry-nodes" profilerEntryNodesChecks
  (a7, f7) <- runLeg "live-exe" liveExeChecks
  (a8, f8) <- runLeg "common-oracle" commonChecks
  (a9, f9) <- case runner of
    Just path -> benchRunnerLegs path
    Nothing -> do
      putStrLn "skip: bench-runner legs need --runner PATH"
      return (0, 0)
  let asserts = a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9
      failed = f1 + f2 + f3 + f4 + f5 + f6 + f7 + f8 + f9
  putStrLn ("tally: asserts=" ++ show asserts ++ " failed=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
