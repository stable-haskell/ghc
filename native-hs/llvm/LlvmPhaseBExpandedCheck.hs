-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Comprehensive verification for the @LLVM Phase B@ expanded suite
-- (@WO67@: 39 benchmark cells plus 12 NoFib programs): re-lints every
-- raw and 'BitcodeOpt'-piped module, re-checks Post-@TNTC@ split
-- tables, re-runs @llvm-dis@ cast audits (via saved @.ll@), re-runs
-- @opt -passes=verify,default\<O2\>@, re-verifies exact stdout parity
-- (oracle-only mode), statically asserts the in-process timed runtime
-- (@clock_gettime@ linked into every module and called from every
-- non-cold-only @main@, @sched_yield@ in the thread-ring spin), and
-- validates both dashboard JSON reports (35 warm plus 39 cold bench
-- entries). Exits @0@ iff at least 1450 assertions hold with zero
-- failures.
--
-- > LlvmPhaseBExpandedCheck [--workdir DIR] [--blocks N]
--
-- Remote build/run (GHC 9.14; execute on the remote host, never locally).
module Main (main) where

import LlvmBitcodeAst
import BitcodeLinter (lintModule)
import BitcodeOpt (runBitcodePipeline)
import LlvmIrQualityAudit (prototypeAgreement)
import LlvmPhaseBExpandedRunner
  ( Config (..)
  , WorkItem (..)
  , allWorkItems
  , benchSummaryWorkPath
  , defaultConfig
  , evidencePath
  , itemDir
  , nofibSummaryWorkPath
  , wo60WorkDir
  )

import Control.Monad (unless, when)
import Data.List (isInfixOf, isPrefixOf)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- * Expected campaign shape (independent oracle of the request)
-- ---------------------------------------------------------------------------

expectedBench :: [(String, String)]
expectedBench =
  [ ("collatz", "default")
  , ("fib", "default")
  , ("tak", "default")
  , ("nqueens", "default")
  , ("rb-tree-map", "default")
  , ("tail-sum", "int64")
  , ("tail-sum", "integer-tail")
  , ("higher-order-pap", "fusion")
  , ("higher-order-pap", "opaque-pap")
  , ("thunk-sieve", "default")
  , ("word-bitops", "direct")
  , ("word-bitops", "wrapper")
  , ("carry-overflow", "default")
  , ("integer-divmod", "default")
  , ("bytearray-compare-copy", "eq")
  , ("bytearray-compare-copy", "first-diff")
  , ("bytearray-compare-copy", "last-diff")
  , ("bytearray-compare-copy", "copy")
  , ("addr-scan-copy", "default")
  , ("bignum-arith-show", "arith")
  , ("bignum-arith-show", "show")
  , ("bignum-arith-show", "sentinel-t22671")
  , ("ffi-downcall-upcall", "unsafe-downcall")
  , ("ffi-downcall-upcall", "safe-downcall")
  , ("atomic-primops-cas", "default")
  , ("bytestring-builder-binary", "default")
  , ("exception-catch-unwind", "sync")
  , ("exception-catch-unwind", "async")
  , ("exception-catch-unwind", "cancel-O0")
  , ("ffi-downcall-upcall", "callback")
  , ("ffi-downcall-upcall", "foreignptr-finalize")
  , ("json-parse-render", "default")
  , ("mvar-pingpong", "default")
  , ("stm-contended-bank", "default")
  , ("thread-enumerate", "default")
  , ("thread-ring", "default")
  , ("compile-module-graph", "default")
  , ("self-compile-hello", "backend")
  , ("self-compile-hello", "source_composite")
  ]

-- | The four cold-only cells (cold-e2e entries only, never warm-jit).
expectedColdOnly :: [(String, String)]
expectedColdOnly =
  [ ("compile-module-graph", "default")
  , ("self-compile-hello", "backend")
  , ("self-compile-hello", "source_composite")
  , ("exception-catch-unwind", "cancel-O0")
  ]

-- | The 35 warm cells (both warm-jit and cold-e2e entries).
expectedWarm :: [(String, String)]
expectedWarm =
  [ cell | cell <- expectedBench, cell `notElem` expectedColdOnly ]

-- | Cells whose kernels must execute for real under @opt -O2@: their
-- timed inputs (and constant oracle wraps) pass through the linked
-- @wo60_opaque_i64@ barrier, so the optimizer cannot constant-fold the
-- kernel or hoist it out of the timed bracket. A module that loses the
-- barrier reintroduces the @< 0.05x@ folded-kernel regression
-- (@WO-LLVM-INNER100-v2@: @tail-sum:int64@, @higher-order-pap@,
-- @carry-overflow@, @exception-catch-unwind:sync@, @thunk-sieve@,
-- @nqueens@).
needsOpaqueBarrier :: WorkItem -> Bool
needsOpaqueBarrier wi = wiKind wi == "bench"
  && (wiKey wi, wiVariant wi) `elem`
  [ ("tail-sum", "int64")
  , ("higher-order-pap", "fusion")
  , ("higher-order-pap", "opaque-pap")
  , ("carry-overflow", "default")
  , ("exception-catch-unwind", "sync")
  , ("thunk-sieve", "default")
  , ("nqueens", "default")
  ]

-- | Cells whose timed kernels carry an affine-summable accumulator:
-- a linked-opaque trip-count bound alone does NOT stop @opt -O2@
-- 'IndVarSimplify' from closed-forming the sum to @O(1)@ (Gauss's
-- formula, geometric closed forms, @k * d@ round products). Their
-- accumulator update is xor-mixed with the linked-opaque zero
-- (@x ^ z@, runtime @z == 0@), which keeps values bit-identical while
-- the recurrence stays non-affine, so the loop executes for real. A
-- module that loses the mask reintroduces the folded-kernel regression
-- (warm means of @0@--@120 ns@ on kernels whose native time is
-- milliseconds to minutes).
needsNonAffineAcc :: WorkItem -> Bool
needsNonAffineAcc wi =
  (wiKind wi == "bench" && (wiKey wi, wiVariant wi) `elem`
    [ ("tail-sum", "int64")
    , ("higher-order-pap", "fusion")
    , ("higher-order-pap", "opaque-pap")
    , ("carry-overflow", "default")
    , ("exception-catch-unwind", "sync")
    ])
  || (wiKind wi == "nofib" && wiKey wi == "x2n1")

expectedNofib :: [String]
expectedNofib =
  [ "tak", "fibheaps", "queens", "primes", "wheel-sieve1", "bernoulli"
  , "digits-of-e1", "integrate", "rfib", "exp3_8", "ackermann", "x2n1"
  ]

-- ---------------------------------------------------------------------------
-- * Assertion collection
-- ---------------------------------------------------------------------------

type Assertion = (String, Bool)

assert :: String -> Bool -> [Assertion]
assert label ok = [(label, ok)]

-- ---------------------------------------------------------------------------
-- * Pure AST checks
-- ---------------------------------------------------------------------------

hasGlobal :: String -> LlvmModule -> Bool
hasGlobal name m = any ((== name) . globName) (modGlobals m)

gotEntries :: LlvmModule -> [String]
gotEntries m = case [g | g <- modGlobals m, globName g == "__ghc_entry_got"] of
  [g] -> case globInit g of
    Just (ConstArray cs) -> [n | ConstGlobalAddr n <- cs]
    _ -> []
  _ -> []

infoRows :: LlvmModule -> Int
infoRows m = case [g | g <- modGlobals m, globName g == "__ghc_info_table"] of
  [g] -> case globInit g of
    Just (ConstArray cs) -> length cs
    _ -> -1
  _ -> -1

funcNames :: LlvmModule -> [String]
funcNames m = map funName (modFuncs m)

hasMain :: LlvmModule -> Bool
hasMain m = any
  (\f -> funName f == "main" && funLinkage f == LExternal
    && funCallConv f == CCC && funRetType f == i32Main)
  (modFuncs m)
  where
    i32Main = TyInt 32

hasPrefixData :: LlvmModule -> Bool
hasPrefixData m = any
  (\f -> case funPrefixData f of
    Just _ -> True
    Nothing -> False)
  (modFuncs m)

astChecks :: WorkItem -> [Assertion]
astChecks wi =
  let m = wiModule wi
      label = wiKind wi ++ ":" ++ wiKey wi
      rawLint = lintModule m
      piped = case runBitcodePipeline ["all"] m of
        Right (p, _) -> Just p
        Left _ -> Nothing
      pipeLintOk = maybe False (null . lintModule) piped
      (agree, total) = prototypeAgreement m
      (agreeP, totalP) = maybe (0, 0) prototypeAgreement piped
      entries = gotEntries m
      fnames = funcNames m
  in assert (label ++ ": raw lint clean") (null rawLint)
    ++ assert (label ++ ": pipe lint clean") pipeLintOk
    ++ assert (label ++ ": raw prototype 100%")
         (agree == total && total > 0)
    ++ assert (label ++ ": pipe prototype 100%")
         (agreeP == totalP && totalP > 0)
    ++ assert (label ++ ": raw __ghc_entry_got present") (hasGlobal "__ghc_entry_got" m)
    ++ assert (label ++ ": raw __ghc_info_table present")
         (hasGlobal "__ghc_info_table" m)
    ++ assert (label ++ ": pipe __ghc_entry_got present")
         (maybe False (hasGlobal "__ghc_entry_got") piped)
    ++ assert (label ++ ": pipe __ghc_info_table present")
         (maybe False (hasGlobal "__ghc_info_table") piped)
    ++ assert (label ++ ": no TNTC prefix data") (not (hasPrefixData m))
    ++ (if needsOpaqueBarrier wi
          then assert (label ++ ": opaque barrier present")
                 ("wo60_opaque_i64" `isInfixOf` show m)
          else [])
    ++ (if needsNonAffineAcc wi
          then assert (label ++ ": non-affine accumulator present")
                 ("BXor" `isInfixOf` show m)
          else [])
    ++ assert (label ++ ": GOT non-empty") (not (null entries))
    ++ assert (label ++ ": GOT entries resolve")
         (not (null entries) && all (`elem` fnames) entries)
    ++ assert (label ++ ": GOT/info sizes agree")
         (length entries == infoRows m && infoRows m > 0)
    ++ assert (label ++ ": external main present") (hasMain m)

-- ---------------------------------------------------------------------------
-- * Artifact checks
-- ---------------------------------------------------------------------------

countCasts :: String -> (Int, Int, Int)
countCasts ll = (pto, ito, pbc)
  where
    lns = lines ll
    has needle l = needle `isInfixOf` l
    pto = length (filter (has "ptrtoint") lns)
    ito = length (filter (has "inttoptr") lns)
    pbc = length (filter (\l -> has "bitcast" l && has "ptr" l) lns)

artifactChecks :: Config -> WorkItem -> IO [Assertion]
artifactChecks cfg wi = do
  let dir = itemDir (cfgWorkDir cfg) wi
      label = wiKind wi ++ ":" ++ wiKey wi
        ++ (if wiKind wi == "bench" then ":" ++ wiVariant wi else "")
      rawBc = dir </> "raw.bc"
      pipeBc = dir </> "pipe.bc"
      rawLl = dir </> "raw.ll"
      pipeLl = dir </> "pipe.ll"
      app = dir </> "app"
      nativeApp = dir </> "native-app"
  eRawBc <- doesFileExist rawBc
  ePipeBc <- doesFileExist pipeBc
  eRawLl <- doesFileExist rawLl
  ePipeLl <- doesFileExist pipeLl
  eApp <- doesFileExist app
  eNative <- doesFileExist nativeApp
  rawText <- if eRawLl then readFile rawLl else return ""
  pipeText <- if ePipeLl then readFile pipeLl else return ""
  let (rPto, rIto, rPbc) = countCasts rawText
      (pPto, pIto, pPbc) = countCasts pipeText
  (optRawCode, _, _) <- readProcessWithExitCode (cfgLlvmBin cfg </> "opt")
    ["-passes=verify,default<O2>", "-disable-output", rawBc] ""
  (optPipeCode, _, _) <- readProcessWithExitCode (cfgLlvmBin cfg </> "opt")
    ["-passes=verify,default<O2>", "-disable-output", pipeBc] ""
  eParity <- checkParity nativeApp app
  let isCold = wiKind wi == "bench"
        && (wiKey wi, wiVariant wi) `elem` expectedColdOnly
      hasClockDecl = eRawLl && "declare" `isInfixOf` rawText
        && "@clock_gettime" `isInfixOf` rawText
      hasYieldDecl = eRawLl && "@sched_yield" `isInfixOf` rawText
      callsClock = eRawLl && "call i32 @clock_gettime" `isInfixOf` rawText
      callsYield = eRawLl && "call i32 @sched_yield" `isInfixOf` rawText
      hasOpaque = eRawLl && "wo60_opaque_i64" `isInfixOf` rawText
      isRing = wiKind wi == "bench" && wiKey wi == "thread-ring"
  return
    ( assert (label ++ ": raw.bc present") eRawBc
      ++ assert (label ++ ": pipe.bc present") ePipeBc
      ++ assert (label ++ ": raw.ll present") eRawLl
      ++ assert (label ++ ": pipe.ll present") ePipeLl
      ++ assert (label ++ ": llvm app present") eApp
      ++ assert (label ++ ": native app present") eNative
      ++ assert (label ++ ": raw 0 ptrtoint") (eRawLl && rPto == 0)
      ++ assert (label ++ ": raw 0 inttoptr") (eRawLl && rIto == 0)
      ++ assert (label ++ ": raw 0 ptr-bitcast") (eRawLl && rPbc == 0)
      ++ assert (label ++ ": pipe 0 ptrtoint") (ePipeLl && pPto == 0)
      ++ assert (label ++ ": pipe 0 inttoptr") (ePipeLl && pIto == 0)
      ++ assert (label ++ ": pipe 0 ptr-bitcast") (ePipeLl && pPbc == 0)
      ++ assert (label ++ ": opt raw exit 0") (optRawCode == ExitSuccess)
      ++ assert (label ++ ": opt pipe exit 0") (optPipeCode == ExitSuccess)
      ++ assert (label ++ ": stdout parity") eParity
      ++ assert (label ++ ": timed runtime declares clock_gettime")
           hasClockDecl
      ++ assert (label ++ ": timed runtime declares sched_yield")
           hasYieldDecl
      ++ assert (label ++ ": non-cold-only main calls clock_gettime")
           (isCold || callsClock)
      ++ assert (label ++ ": opaque barrier linked")
           (not (needsOpaqueBarrier wi) || hasOpaque)
      ++ assert (label ++ ": thread-ring main calls sched_yield")
           (not isRing || callsYield)
    )

checkParity :: FilePath -> FilePath -> IO Bool
checkParity nativeApp app = do
  (c1, o1, _) <- readProcessWithExitCode nativeApp [] ""
  (c2, o2, _) <- readProcessWithExitCode app [] ""
  return (c1 == ExitSuccess && c2 == ExitSuccess && o1 == o2
    && not (null o1))

-- ---------------------------------------------------------------------------
-- * Dashboard JSON schema checks (text-level, format-pinned)
-- ---------------------------------------------------------------------------

-- | All @\"key\":number@ values in order of appearance.
extractNums :: String -> String -> [Double]
extractNums key = go
  where
    needle = "\"" ++ key ++ "\":"
    go [] = []
    go s@(_ : cs)
      | needle `isPrefixOf` s = case reads (drop (length needle) s) of
          [(n, _)] -> n : go cs
          _ -> go cs
      | otherwise = go cs

countSub :: String -> String -> Int
countSub needle = go
  where
    n = length needle
    go [] = 0
    go s@(_ : cs)
      | needle `isPrefixOf` s = 1 + go (drop n s)
      | otherwise = go cs

schemaChecks :: Int -> String -> String -> [Assertion]
schemaChecks blocks benchText nofibText =
  [ ("bench: 35 warm cells",
      countSub "\"mode\":\"warm-jit\"" benchText == 35)
  , ("bench: 39 cold cells",
      countSub "\"mode\":\"cold-e2e\"" benchText == 39)
  , ("bench: runtime llvm_phaseb x75 (header+74 cells)",
      countSub "\"runtime\":\"llvm_phaseb\"" benchText == 75)
  , ("bench: 75 blocks fields (header+74 cells)",
      length (extractNums "blocks" benchText) == 75)
  , ("bench: all blocks==" ++ show blocks,
      not (null (extractNums "blocks" benchText))
        && all (== fromIntegral blocks) (extractNums "blocks" benchText))
  , ("bench: 74 native means>0",
      length (filter (> 0) (extractNums "native_mean_ns" benchText)) == 74)
  , ("bench: 74 llvm means>0",
      length (filter (> 0) (extractNums "jvm_mean_ns" benchText)) == 74)
  , ("bench: 74 ratios>0",
      length (filter (> 0) (extractNums "ratio" benchText)) == 74)
  , ("bench: host pinned",
      "\"host\":\"aarch64-darwin-3.lan\"" `isInfixOf` benchText)
  , ("nofib: 12 byte-identical",
      countSub "\"status\":\"ok (byte-identical)\"" nofibText == 12)
  , ("nofib: 12 ratios>0",
      length (filter (> 0) (extractNums "ratio_jvm_native" nofibText)) == 12)
  , ("nofib: host pinned",
      "\"host\":\"aarch64-darwin-3.lan\"" `isInfixOf` nofibText)
  , ("nofib: expected blocks",
      ("\"blocks\":" ++ show blocks) `isInfixOf` nofibText)
  ]
  ++ [ ( "bench warm cell present: " ++ b ++ ":" ++ v
       , ("\"benchmark\":\"" ++ b ++ "\",\"variant\":\"" ++ v
          ++ "\",\"mode\":\"warm-jit\"") `isInfixOf` benchText
         && ("\"benchmark\":\"" ++ b ++ "\",\"variant\":\"" ++ v
          ++ "\",\"mode\":\"cold-e2e\"") `isInfixOf` benchText
       )
     | (b, v) <- expectedWarm
     ]
  ++ [ ( "bench cold-only cell present: " ++ b ++ ":" ++ v
       , ("\"benchmark\":\"" ++ b ++ "\",\"variant\":\"" ++ v
          ++ "\",\"mode\":\"cold-e2e\"") `isInfixOf` benchText
         && not (("\"benchmark\":\"" ++ b ++ "\",\"variant\":\"" ++ v
          ++ "\",\"mode\":\"warm-jit\"") `isInfixOf` benchText)
       )
     | (b, v) <- expectedColdOnly
     ]
  ++ [ ( "nofib program present: " ++ n
       , ("\"benchmark\":\"" ++ n ++ "\"") `isInfixOf` nofibText)
     | n <- expectedNofib
     ]
  ++ [ ("bench: 39 distinct cells expected",
         length expectedBench == 39)
     , ("bench: 35 warm cells expected", length expectedWarm == 35)
     , ("bench: 4 cold-only cells expected", length expectedColdOnly == 4)
     , ("nofib: 12 programs expected", length expectedNofib == 12)
     , ( "corpus: 39 bench items live"
       , length [wi | wi <- allWorkItems, wiKind wi == "bench"] == 39)
     , ( "corpus: 12 nofib items live"
       , length [wi | wi <- allWorkItems, wiKind wi == "nofib"] == 12)
     ]

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

parseArgs :: [String] -> (Int, FilePath)
parseArgs = go (5, wo60WorkDir)
  where
    go acc [] = acc
    go (_, work) ("--blocks" : n : rest) = case readMaybe n of
      Just k -> go (k, work) rest
      Nothing -> go (5, work) rest
    go (blocks, _) ("--workdir" : dir : rest) = go (blocks, dir) rest
    go acc (_ : rest) = go acc rest

main :: IO ()
main = do
  args <- getArgs
  let (blocks, work) = parseArgs args
  cfg <- defaultConfig blocks work
  let ast = concatMap astChecks allWorkItems
  arts <- fmap concat (mapM (artifactChecks cfg) allWorkItems)
  benchText <- readFile (benchSummaryWorkPath work)
  nofibText <- readFile (nofibSummaryWorkPath work)
  evText <- readFile (evidencePath work)
  let schema = schemaChecks blocks benchText nofibText
      evLines = filter (not . null) (lines evText)
      ev = assert "evidence: 51 items" (length evLines == 51)
  let allAsserts = ast ++ arts ++ schema ++ ev
      failures = [label | (label, ok) <- allAsserts, not ok]
  putStrLn ("assertions: " ++ show (length allAsserts)
    ++ " failures: " ++ show (length failures))
  when (length allAsserts < 1450) $
    putStrLn "CHECK VIOLATION: fewer than 1450 assertions"
  mapM_ (\label -> putStrLn ("FAIL " ++ label)) failures
  unless (null failures) $
    hPutStrLn stderr (show (length failures) ++ " check failures")
  if null failures && length allAsserts >= 1450
    then putStrLn "OVERALL check: PASS"
    else exitWith (ExitFailure 1)
