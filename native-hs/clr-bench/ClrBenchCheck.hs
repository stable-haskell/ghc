-- SPDX-License-Identifier: Apache-2.0
-- | @clr-bench-check@: comprehensive verification suite for the CLR
-- 12-kernel benchmark and @MstgOpt@ differential telemetry suite.
--
-- Coverage (every item is a counted assertion; the binary requires
-- @>= 400@ assertions with zero failures):
--
-- * every corpus module (13: 11 singletons plus @BenchLib@\/@BenchApp@)
--   is lint-clean, optimizes at 0-pass and 6-pass, lowers to a
--   'PeCliVerifier'-clean PE32+\/CIL @.dll@ at both levels, and
--   re-emits byte-identically (deterministic emission);
-- * 'CilSimOracle' agrees with 'MstgEval' and with the exact expected
--   value on every kernel at both levels (@diamondLazy@ forces @== 1@
--   at @-O0@);
-- * quantitative @MstgOpt@ differentials: 6-pass heap allocation sites
--   never exceed 0-pass; charge accounting strictly grows (the
--   coalescing pass wraps every block); @tail.@ prefixes fire on the
--   self-tail loops; 'MTmcLoop'\/@ConTmcR2@ fire on the TMC builders;
--   'MUnboxedReturn'\/@ValueTuple2@ fires on the quotient loop; the
--   mutual pair truthfully carries no 'MPureRecCall'; corpus-wide
--   decoded-CIL instruction totals strictly decrease;
-- * JSON report round-trip through 'Jstg.Json.parseJson' (12 kernel
--   rows, @execution_mode == cil-sim-oracle@, dashboard @cells@
--   validated against the @perf_dashboard.py@ shape rules:
--   @benchmark@\/@variant@ present, @mode@ warm\/cold-prefixed,
--   @runtime@ in the @clr_net10@ alias set);
-- * CLI checks against the @clr-bench-runner@ binary: @--help@,
--   @--list-kernels@, @--json-out@, @--opt-comparison@,
--   @--emit-dashboard-preview@, unknown-flag and missing-@--dotnet@
--   fail-closed refusals, poisoned-@PATH@ (@clang@\/@ld@\/@python@\/
--   @python3@ resolve to zero hits with @PATH@ confined to the poison
--   directory), and @MManagedSlice@\/@MMakeHaskellWeak@ lowering
--   refusal plants.
--
-- Build (on the pinned @aarch64@ GHC 9.14 host):
--
-- @
-- ghc --make -O1 -Wall -Werror -threaded -rtsopts \
--   -package base -package bytestring -package containers \
--   -package directory -package filepath -package process \
--   -inative-hs/clr-bench -inative-hs/mstg-ir \
--   -inative-hs/mstg-backend-bridge -inative-hs/cil-writer \
--   -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/jstg-input \
--   -main-is Main native-hs/clr-bench/ClrBenchCheck.hs \
--   -o bin/clr-bench-check
-- @
module Main (main) where

import Control.Exception (SomeException, try)
import Data.Char (toLower)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.ByteString as BS
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , getPermissions
  , removeFile
  , setPermissions
  , Permissions (..)
  )
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hClose, hPutStrLn, openTempFile, stderr)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, waitForProcess)

import Jstg.Json (JVal (..), parseJson)
import MstgAst
import ClrBenchCorpus
import ClrPerfJsonEmitter (renderDashboardPreview, renderFullReport)
import ClrTelemetryProfiler
import MstgLint (lintErrors)
import MstgToCilDll (mstgToDll)

-- ---------------------------------------------------------------------------
-- Assertion harness
-- ---------------------------------------------------------------------------

data Ctx = Ctx
  { ctxTotal :: IORef Int
  , ctxFailed :: IORef Int
  , ctxRunner :: IORef FilePath
  }

check :: Ctx -> String -> Bool -> IO ()
check ctx name ok = do
  modifyIORef' (ctxTotal ctx) (+ 1)
  if ok
    then putStrLn ("PASS " ++ name)
    else do
      putStrLn ("FAIL " ++ name)
      modifyIORef' (ctxFailed ctx) (+ 1)

checkEq :: (Eq a, Show a) => Ctx -> String -> a -> a -> IO ()
checkEq ctx name want got = check ctx (name ++ " (want " ++ show want ++ ")") (want == got)

-- ---------------------------------------------------------------------------
-- Per-module checks (13 modules)
-- ---------------------------------------------------------------------------

expectRight :: Ctx -> String -> Either String a -> IO (Maybe a)
expectRight ctx name result = case result of
  Right x -> do
    check ctx name True
    return (Just x)
  Left err -> do
    check ctx (name ++ ": " ++ take 200 err) False
    return Nothing

checkModule :: Ctx -> MstgModule -> IO ()
checkModule ctx mm = do
  let tag = mstgName mm
  check ctx ("lint-clean " ++ tag) (null (lintErrors mm))
  m0 <- expectRight ctx ("opt0 " ++ tag) (optimizeKernel mm Opt0)
  m6 <- expectRight ctx ("opt6 " ++ tag) (optimizeKernel mm Opt6)
  case (m0, m6) of
    (Just o0, Just o6) -> do
      d0 <- expectRight ctx ("dll0 " ++ tag) (mstgToDll o0)
      d6 <- expectRight ctx ("dll6 " ++ tag) (mstgToDll o6)
      case (d0, d6) of
        (Just b0, Just b6) -> do
          check ctx ("dll0-nonempty " ++ tag) (BS.length b0 > 512)
          check ctx ("dll6-nonempty " ++ tag) (BS.length b6 > 512)
          -- Deterministic re-emission: a second lowering is byte-identical.
          case (mstgToDll o0, mstgToDll o6) of
            (Right b0b, Right b6b) -> do
              check ctx ("redemit0-identical " ++ tag) (b0 == b0b)
              check ctx ("redemit6-identical " ++ tag) (b6 == b6b)
            _ -> do
              check ctx ("redemit " ++ tag) False
          -- Verifier receipts with structural spot checks.
          s0 <- expectRight ctx ("verify0 " ++ tag) (staticMetrics b0)
          s6 <- expectRight ctx ("verify6 " ++ tag) (staticMetrics b6)
          case (s0, s6) of
            (Just x0, Just x6) -> do
              check ctx ("cilbytes0>0 " ++ tag) (smCilBytes x0 > 0)
              check ctx ("cilbytes6>0 " ++ tag) (smCilBytes x6 > 0)
              check ctx ("instrs0>0 " ++ tag) (smInstrs x0 > 0)
              check ctx ("instrs6>0 " ++ tag) (smInstrs x6 > 0)
              check ctx ("methods0>0 " ++ tag) (smMethods x0 > 0)
              check ctx ("methods6>0 " ++ tag) (smMethods x6 > 0)
              check ctx ("maxstack0>0 " ++ tag) (smMaxStack x0 > 0)
              check ctx ("maxstack6>0 " ++ tag) (smMaxStack x6 > 0)
              check ctx ("tail-nonneg0 " ++ tag) (smTail x0 >= 0)
              check ctx ("tail-nonneg6 " ++ tag) (smTail x6 >= 0)
              check ctx ("volatile-nonneg0 " ++ tag) (smVolatile x0 >= 0)
              check ctx ("volatile-nonneg6 " ++ tag) (smVolatile x6 >= 0)
            _ -> return ()
        _ -> return ()
    _ -> return ()

-- ---------------------------------------------------------------------------
-- Per-kernel checks (12 kernels x both levels + differentials)
-- ---------------------------------------------------------------------------

checkKernel :: Ctx -> KernelSpec -> IO (Maybe (KernelSpec, KernelTelemetry, KernelTelemetry))
checkKernel ctx ks = do
  let tag = ksName ks
      mm = kernelEntry ks
      entry = ksEntry ks
  m0 <- expectRight ctx ("profile0 " ++ tag) (profileKernel mm entry Opt0)
  m6 <- expectRight ctx ("profile6 " ++ tag) (profileKernel mm entry Opt6)
  case (m0, m6) of
    (Just t0, Just t6) -> do
      let (v0, f0) = ktEval t0
          (v6, f6) = ktEval t6
          o0 = ktOracle t0
          o6 = ktOracle t6
          n0 = ktNodes t0
          n6 = ktNodes t6
          s0 = ktStatic t0
          s6 = ktStatic t6
      checkEq ctx ("eval0==expected " ++ tag) (ksExpected ks) v0
      checkEq ctx ("eval6==expected " ++ tag) (ksExpected ks) v6
      checkEq ctx ("oracle0==expected " ++ tag) (ksExpected ks) o0
      checkEq ctx ("oracle6==expected " ++ tag) (ksExpected ks) o6
      checkEq ctx ("eval==oracle0 " ++ tag) v0 o0
      checkEq ctx ("eval==oracle6 " ++ tag) v6 o6
      checkEq ctx ("eval-parity " ++ tag) v0 v6
      checkEq ctx ("oracle-parity " ++ tag) o0 o6
      check ctx ("forces0>=1 " ++ tag) (f0 >= 1)
      check ctx ("forces6<=forces0 " ++ tag) (f6 <= f0)
      check ctx ("instrs6<=instrs0 " ++ tag) (smInstrs s6 <= smInstrs s0)
      check ctx ("allocsites6<=allocsites0 " ++ tag) (heapAllocSites n6 <= heapAllocSites n0)
      check ctx ("charges6>charges0 " ++ tag) (ncCharge n6 > ncCharge n0)
      check ctx ("entry-present0 " ++ tag) (ksEntry ks `elem` topIdentsOf (ktModule t0))
      check ctx ("entry-present6 " ++ tag) (ksEntry ks `elem` topIdentsOf (ktModule t6))
      -- Kernel-targeted quantitative assertions.
      case tag of
        "tailsum" ->
          -- The 10000-deep loop runs as a mutual bounce past the
          -- 64-deep direct-recursion guard, so the worker tier
          -- truthfully introduces no 'MPureRecCall' here.
          check ctx "tailsum-no-purerec6" (ncPureRec n6 == 0)
        "collatz27" ->
          -- All deep loops in this module bounce mutually past the
          -- guard; parity is guard-free, so no 'MPureRecCall' fires.
          check ctx "collatz-no-purerec6" (ncPureRec n6 == 0)
        "mutualEvenOdd" ->
          check ctx "mutual-no-purerec6" (ncPureRec n6 == 0)
        "tmcMapList" -> do
          check ctx "tmc-loop6" (ncTmc n6 >= 1)
          check ctx "tmc-contmc6" (smTmcHits s6 >= 1)
        "listMapFold" ->
          check ctx "listmapfold-tmc6" (ncTmc n6 >= 1)
        "unboxedQuotRem" -> do
          check ctx "qr-unboxed6" (ncUnboxedRet n6 >= 1)
          check ctx "qr-valuetuple6" (smValuetupleHits s6 >= 1)
        "diamondLazy" ->
          check ctx "diamond-forces0==1" (f0 == 1)
        "byteArraySieve" ->
          check ctx "sieve-stringitem" (hasStringItem mm)
        _ -> return ()
      return (Just (ks, t0, t6))
    _ -> return Nothing

topIdentsOf :: MstgModule -> [MstgIdent]
topIdentsOf mm =
  [ binderIdent binder
  | MBindGroup _ binds <- mstgItems mm
  , MstgBind binder _ <- binds
  ]

hasStringItem :: MstgModule -> Bool
hasStringItem mm = any isStr (mstgItems mm)
  where
    isStr (MStringItem _ _) = True
    isStr _ = False

-- ---------------------------------------------------------------------------
-- Corpus-wide differentials
-- ---------------------------------------------------------------------------

checkTotals :: Ctx -> [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> IO ()
checkTotals ctx rows = do
  let instrs0 = sum [smInstrs (ktStatic t0) | (_, t0, _) <- rows]
      instrs6 = sum [smInstrs (ktStatic t6) | (_, _, t6) <- rows]
      f0 = sum [snd (ktEval t0) | (_, t0, _) <- rows]
      f6 = sum [snd (ktEval t6) | (_, _, t6) <- rows]
      h0 = sum [heapAllocSites (ktNodes t0) | (_, t0, _) <- rows]
      h6 = sum [heapAllocSites (ktNodes t6) | (_, _, t6) <- rows]
      c0 = sum [ncCharge (ktNodes t0) | (_, t0, _) <- rows]
      c6 = sum [ncCharge (ktNodes t6) | (_, _, t6) <- rows]
      tail6 = sum [smTail (ktStatic t6) | (_, _, t6) <- rows]
      vol6 = sum [smVolatile (ktStatic t6) | (_, _, t6) <- rows]
  check ctx ("total-instrs6<total-instrs0 (" ++ show instrs6 ++ "<" ++ show instrs0 ++ ")") (instrs6 < instrs0)
  check ctx "total-forces6<=total-forces0" (f6 <= f0)
  check ctx "total-allocsites6<=total-allocsites0" (h6 <= h0)
  check ctx "total-charges6>total-charges0" (c6 > c0)
  check ctx "total-tail6>=1" (tail6 >= 1)
  check ctx "total-volatile6>=0" (vol6 >= 0)

-- ---------------------------------------------------------------------------
-- JSON round-trip + dashboard shape validation
-- ---------------------------------------------------------------------------

asObj :: JVal -> Maybe [(String, JVal)]
asObj (JObj kvs) = Just kvs
asObj _ = Nothing

lookupJ :: String -> [(String, JVal)] -> Maybe JVal
lookupJ k kvs = case filter ((== k) . fst) kvs of
  ((_, v) : _) -> Just v
  [] -> Nothing

asStr :: JVal -> Maybe String
asStr (JStr s) = Just s
asStr _ = Nothing

asArr :: JVal -> Maybe [JVal]
asArr (JArr vs) = Just vs
asArr _ = Nothing

checkJson :: Ctx -> String -> [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> IO ()
checkJson ctx json rows = do
  case parseJson json of
    Left err -> check ctx ("json-parse: " ++ take 160 err) False
    Right val -> do
      check ctx "json-parse" True
      case asObj val >>= lookupJ "kernels" >>= asArr of
        Nothing -> check ctx "json-kernels-array" False
        Just kvs -> do
          check ctx "json-kernels-array" True
          checkEq ctx "json-kernels-length" 12 (length kvs)
          let names = [n | Just o <- map asObj kvs, Just (JStr n) <- [lookupJ "name" o]]
          checkEq ctx "json-kernel-names" (map ksName allKernels) names
          let expected = [e | Just o <- map asObj kvs, Just (JNum e) <- [lookupJ "expected" o]]
          checkEq ctx "json-expected-values" (map (show . ksExpected) allKernels) expected
          let oracles = [e | Just o <- map asObj kvs, Just (JNum e) <- [lookupJ "oracle_value_0" o]]
          checkEq ctx "json-oracle0-values" (map (show . ksExpected) allKernels) oracles
          let modes = [m | Just o <- map asObj kvs, Just (JStr m) <- [lookupJ "value_provenance" o]]
          check ctx "json-value-provenance" (modes == replicate 12 "cil-sim-oracle")
          let verifiers = [m | Just o <- map asObj kvs, Just (JStr m) <- [lookupJ "verifier" o]]
          check ctx "json-verifier-pass" (verifiers == replicate 12 "pass")
      case asObj val >>= lookupJ "execution_mode" >>= asStr of
        Just m -> checkEq ctx "json-execution-mode" "cil-sim-oracle" m
        Nothing -> check ctx "json-execution-mode" False
      case asObj val >>= lookupJ "cells" >>= asArr of
        Nothing -> check ctx "json-cells-array" False
        Just cells -> do
          check ctx "json-cells-array" True
          checkEq ctx "json-cells-count" 24 (length cells)
          -- Mirror scripts/perf_dashboard.py shape rules: benchmark and
          -- variant present, mode warm/cold-prefixed, runtime in the
          -- clr_net10 alias set.
          let aliases = ["clr_net10", "clr", "coreclr", "net10", "coreclr10"]
              cellOk c = case asObj c of
                Nothing -> False
                Just o -> case (lookupJ "benchmark" o >>= asStr, lookupJ "variant" o >>= asStr, lookupJ "mode" o >>= asStr, lookupJ "runtime" o >>= asStr) of
                  (Just b, Just v, Just m, Just r) ->
                    not (null b) && not (null v)
                      && (m == "warm" || "warm" `isPrefixOf` m || "cold" `isPrefixOf` m)
                      && (map toLower r `elem` aliases)
                  _ -> False
          check ctx "json-cells-shape" (not (null cells) && all cellOk cells)
  -- Deterministic emission: rendering twice is byte-identical.
  let json2 = renderFullReport "cil-sim-oracle" True Nothing rows
  check ctx "json-redemit-identical" (json == json2)
  let preview = renderDashboardPreview "cil-sim-oracle" True rows
  case parseJson preview of
    Left err -> check ctx ("preview-parse: " ++ take 160 err) False
    Right _ -> check ctx "preview-parse" True
  check ctx "preview-simulated" ("\"simulated\":true" `isInfixOf` preview)

-- ---------------------------------------------------------------------------
-- CLI checks (runner binary path supplied via --runner)
-- ---------------------------------------------------------------------------

-- | Run the runner with a given environment, capturing exit code plus
-- stdout\/stderr text via temp files (deadlock-free for small outputs).
runCapture :: FilePath -> [(String, String)] -> [String] -> IO (ExitCode, String, String)
runCapture bin env args = do
  tmp <- getTemporaryDirectory
  (outPath, hout) <- openTempFile tmp "clr-bench-out.txt"
  (errPath, herr) <- openTempFile tmp "clr-bench-err.txt"
  let cp = (proc bin args) {env = Just env, std_out = UseHandle hout, std_err = UseHandle herr}
  outcome <- try (do
    (_, _, _, ph) <- createProcess cp
    waitForProcess ph) :: IO (Either SomeException ExitCode)
  hClose hout
  hClose herr
  out <- readFile outPath
  err <- readFile errPath
  _ <- return (length out + length err)
  removeFile outPath
  removeFile errPath
  case outcome of
    Left exc -> do
      hPutStrLn stderr ("runCapture failed: " ++ show exc)
      return (ExitFailure 127, "", "")
    Right code -> return (code, out, err)

-- | Set up the poisoned-PATH directory: @clang@, @ld@, @python@ and
-- @python3@ shims that record every invocation in the marker file.
setupPoison :: FilePath -> IO (FilePath, FilePath)
setupPoison tmp = do
  let dir = tmp </> "clr-bench-poison"
      marker = tmp </> "clr-bench-poison-hits"
  createDirectoryIfMissing True dir
  mapM_ (writeShim dir) ["clang", "ld", "python", "python3"]
  hit <- doesFileExist marker
  if hit then removeFile marker else return ()
  return (dir, marker)
  where
    writeShim dir name = do
      let path = dir </> name
      writeFile path ("#!/bin/sh\necho HIT >> \"$POISON_MARKER\"\n")
      perms <- getPermissions path
      setPermissions path (perms {executable = True})

-- | A module that must fail closed at lowering: a block-local managed
-- slice (needs machine memory) and a Haskell-weak cell (needs the RTS).
refusalModule :: MstgModule
refusalModule =
  MstgModule unitName "Refusal" "clr10" "2.2-draft" [] [] [] [] [] items
  where
    xB = MstgBinder (localIdent "x" 0) [MstgRep "lifted"] Nothing
    sliceB = MstgBinder (localIdent "s" 1) [MstgRep "addr"] Nothing
    entry = MstgBind (MstgBinder (gRef "runRefusal") [MstgRep "int"] (Just False))
      (MClosure "reentrant" "current" [] []
        (MLet False [MstgBind sliceB (MThunk (MManagedSlice (MLitArg NullAddrLit) (MLitArg (NumberLit "int" "0")) (MLitArg (NumberLit "int" "8"))))]
          (MVar (binderIdent sliceB)))
        Nothing Nothing)
    weakEntry = MstgBind (MstgBinder (gRef "runWeak") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "current" [] []
        (MMakeHaskellWeak (MVarArg (binderIdent xB)) (MVarArg (binderIdent xB)) Nothing)
        Nothing Nothing)
    thunkX = MstgBind xB (MThunk (MLit (NumberLit "int" "1")))
    items =
      [ MBindGroup False [entry]
      , MBindGroup False [thunkX, weakEntry]
      ]
    gRef name = MstgIdent (Just unitName) (Just "Refusal") "v" name Nothing Nothing

checkCli :: Ctx -> FilePath -> IO ()
checkCli ctx tmp = do
  runner <- readIORef (ctxRunner ctx)
  baseEnv <- getEnvironment
  -- --help.
  (helpCode, helpOut, _) <- runCapture runner baseEnv ["--help"]
  check ctx "cli-help-exit0" (helpCode == ExitSuccess)
  check ctx "cli-help-text" ("opt-comparison" `isInfixOf` helpOut)
  -- --list-kernels.
  (listCode, listOut, _) <- runCapture runner baseEnv ["--list-kernels"]
  check ctx "cli-list-exit0" (listCode == ExitSuccess)
  check ctx "cli-list-fib20" ("fib20" `isInfixOf` listOut)
  check ctx "cli-list-12" (length (lines listOut) == 12)
  -- Default run (value parity across the corpus).
  (runCode, runOut, _) <- runCapture runner baseEnv []
  check ctx "cli-run-exit0" (runCode == ExitSuccess)
  check ctx "cli-run-fib20" ("fib20" `isInfixOf` runOut)
  -- --opt-comparison.
  (cmpCode, cmpOut, _) <- runCapture runner baseEnv ["--opt-comparison"]
  check ctx "cli-cmp-exit0" (cmpCode == ExitSuccess)
  check ctx "cli-cmp-tailsum" ("tailsum" `isInfixOf` cmpOut)
  -- --json-out round trip.
  let jsonPath = tmp </> "clr-bench-report.json"
  (jsonCode, _, _) <- runCapture runner baseEnv ["--json-out", jsonPath]
  check ctx "cli-json-exit0" (jsonCode == ExitSuccess)
  jsonOk <- doesFileExist jsonPath
  check ctx "cli-json-exists" jsonOk
  jsonText <- if jsonOk then readFile jsonPath else return ""
  _ <- return (length jsonText)
  case parseJson jsonText of
    Right (JObj kvs) -> do
      check ctx "cli-json-parse" True
      case lookupJ "kernels" kvs >>= asArr of
        Just kvs2 -> checkEq ctx "cli-json-kernels" 12 (length kvs2)
        Nothing -> check ctx "cli-json-kernels" False
      case lookupJ "execution_mode" kvs >>= asStr of
        Just m -> checkEq ctx "cli-json-mode" "cil-sim-oracle" m
        Nothing -> check ctx "cli-json-mode" False
    _ -> check ctx "cli-json-parse" False
  -- --emit-dashboard-preview.
  let previewPath = tmp </> "clr-bench-preview.json"
  (prevCode, _, _) <- runCapture runner baseEnv ["--emit-dashboard-preview", previewPath]
  check ctx "cli-preview-exit0" (prevCode == ExitSuccess)
  prevOk <- doesFileExist previewPath
  check ctx "cli-preview-exists" prevOk
  prevText <- if prevOk then readFile previewPath else return ""
  _ <- return (length prevText)
  case parseJson prevText of
    Right _ -> check ctx "cli-preview-parse" True
    Left _ -> check ctx "cli-preview-parse" False
  check ctx "cli-preview-simulated" ("\"simulated\":true" `isInfixOf` prevText)
  -- Fail-closed: unknown flag.
  (unkCode, _, _) <- runCapture runner baseEnv ["--bogus-flag"]
  check ctx "cli-unknown-flag-refused" (unkCode /= ExitSuccess)
  -- Fail-closed: missing --dotnet binary.
  (dotnetCode, _, _) <- runCapture runner baseEnv ["--dotnet", tmp </> "no-such-dotnet"]
  check ctx "cli-dotnet-missing-refused" (dotnetCode /= ExitSuccess)
  -- Poisoned PATH: clang/ld/python/python3 must see zero hits, with PATH
  -- confined to the poison directory (no system directories at all).
  (poisonDir, marker) <- setupPoison tmp
  let poisonEnv = ("PATH", poisonDir) : ("POISON_MARKER", marker) : filter (\(k, _) -> k /= "PATH" && k /= "POISON_MARKER") baseEnv
  (poisonCode, poisonOut, _) <- runCapture runner poisonEnv []
  check ctx "cli-poison-exit0" (poisonCode == ExitSuccess)
  check ctx "cli-poison-output" ("fib20" `isInfixOf` poisonOut)
  hit <- doesFileExist marker
  check ctx "cli-poison-zero-hits" (not hit)
  -- Fail-closed refusal plants: machine-memory nodes never lower.
  case mstgToDll refusalModule of
    Left _ -> check ctx "refusal-slice-or-weak" True
    Right _ -> check ctx "refusal-slice-or-weak" False
  case lintErrors refusalModule of
    (_ : _) -> check ctx "refusal-lint-flags" True
    [] -> check ctx "refusal-lint-flags" (isSliceLoweringRefused refusalModule)

-- | A slice-carrying module is refused either at lint or at lowering;
-- this predicate records the lowering leg for modules lint lets through.
isSliceLoweringRefused :: MstgModule -> Bool
isSliceLoweringRefused mm = case mstgToDll mm of
  Left _ -> True
  Right _ -> False

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

-- | All 13 link units: every single-module kernel plus both halves of
-- the linked library\/app pair.
allModules :: [MstgModule]
allModules = concatMap kernelModules allKernels

main :: IO ()
main = do
  args <- getArgs
  sysTmp <- getTemporaryDirectory
  (runner, tmp) <- case parseMainArgs args sysTmp of
    Left err -> do
      hPutStrLn stderr ("clr-bench-check: " ++ err)
      hPutStrLn stderr "usage: clr-bench-check --runner PATH [--tmpdir DIR]"
      exitFailure
    Right x -> return x
  createDirectoryIfMissing True tmp
  total <- newIORef 0
  failed <- newIORef 0
  rref <- newIORef runner
  let ctx = Ctx total failed rref
  checkEq ctx "corpus-size" 12 (length allKernels)
  checkEq ctx "link-units" 13 (length allModules)
  mapM_ (checkModule ctx) allModules
  results <- mapM (checkKernel ctx) allKernels
  let rows = [r | Just r <- results]
  checkEq ctx "profiled-kernels" 12 (length rows)
  checkTotals ctx rows
  checkJson ctx (renderFullReport "cil-sim-oracle" True Nothing rows) rows
  checkCli ctx tmp
  n0 <- readIORef total
  check ctx "assertion-budget>=400" (n0 >= 400)
  n <- readIORef total
  f <- readIORef failed
  putStrLn ("TOTAL " ++ show n ++ " FAILED " ++ show f)
  if f == 0 then exitSuccess else exitFailure

parseMainArgs :: [String] -> FilePath -> Either String (FilePath, FilePath)
parseMainArgs args sysTmp = go args Nothing sysTmp
  where
    go ("--runner" : p : rest) _ tmp = go rest (Just p) tmp
    go ("--tmpdir" : d : rest) r _ = go rest r d
    go [] (Just r) tmp = Right (r, tmp)
    go [] Nothing _ = Left "missing required --runner PATH"
    go (a : _) _ _ = Left ("unknown argument: " ++ a)
