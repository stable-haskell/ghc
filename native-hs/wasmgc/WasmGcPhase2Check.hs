-- SPDX-License-Identifier: Apache-2.0
-- | @wasmgc-phase2-check@: comprehensive verification suite for the
-- phase-2 multi-module linker, tail-call emission, WASI bridge,
-- simulator and benchmark corpus.
--
-- Every counted assertion prints only on failure; the suite exits 0
-- with @>= 500@ assertions and @0@ failures when green.
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.Char (isHexDigit)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, nub)
import qualified Data.ByteString as B
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getPermissions
  , getTemporaryDirectory
  , removeFile
  , setPermissions
  , executable
  )
import System.Environment (getArgs, getEnv, getExecutablePath, lookupEnv, setEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (replaceFileName)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

import MstgAst
import MstgEval (EvalValue (..), evalModuleCount)
import MstgToWasmGc (compileModule)
import WasmGcAst
import WasmGcBenchCorpus (BenchKernel (..), benchCorpus, kernelByName)
import WasmGcBenchRun (Prepared (..), prepareKernel)
import WasmGcBinaryWriter (writeWasm)
import WasmGcMultiLinker
import WasmGcPhase2Sim
import WasmGcPhase2Verifier
import WasmGcSimOracle (SimOutcome (..), SimStats (..), runWasmBytes)
import WasmGcTailAndWasiAst
import WasmGcVerifier (verifyWasmModule)

-- ---------------------------------------------------------------------------
-- Counting harness
-- ---------------------------------------------------------------------------

data Tally = Tally !Int !Int

newTally :: IO (IORef Tally)
newTally = newIORef (Tally 0 0)

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\(Tally t f) -> (Tally (t + 1) (if ok then f else f + 1), ()))
  unless ok (putStrLn ("FAIL " ++ name))

checkEq :: (Eq a, Show a) => IORef Tally -> String -> a -> a -> IO ()
checkEq ref name want got =
  check ref (name ++ " (want " ++ show want ++ ", got " ++ show got ++ ")") (want == got)

checkLeft :: IORef Tally -> String -> Either String a -> IO ()
checkLeft ref name result = case result of
  Left _ -> check ref name True
  Right _ -> check ref (name ++ " (expected failure, got success)") False

-- ---------------------------------------------------------------------------
-- Shared preparation
-- ---------------------------------------------------------------------------

data PrepPair = PrepPair
  { ppKernel :: BenchKernel
  , pp0 :: Either String Prepared
  , pp6 :: Either String Prepared
  }

prepAll :: IO [PrepPair]
prepAll = return [PrepPair kern (prepareKernel kern 0) (prepareKernel kern 6) | kern <- benchCorpus]

expectPrep :: IORef Tally -> String -> Either String Prepared -> IO (Maybe Prepared)
expectPrep ref name result = case result of
  Left err -> do
    check ref (name ++ " prepare failed: " ++ err) False
    return Nothing
  Right prep -> do
    check ref (name ++ " prepare ok") True
    return (Just prep)

-- ---------------------------------------------------------------------------
-- Per-kernel configuration checks (the bulk of the suite)
-- ---------------------------------------------------------------------------

checkConfig :: IORef Tally -> String -> BenchKernel -> Int -> Either String Prepared -> IO (Maybe Prepared)
checkConfig ref label kern passes eresult = do
  mprep <- expectPrep ref (label ++ " prepare") eresult
  case mprep of
    Nothing -> return Nothing
    Just prep -> do
      let out = prepOutcome prep
          bytes = prepBytes prep
          summary = prepSummary prep
      checkEq ref (label ++ " values") (bkExpected kern) (poValues out)
      checkEq ref (label ++ " eval") (bkExpected kern) (prepEval prep)
      checkEq ref (label ++ " sim==eval") (prepEval prep) (poValues out)
      case prepareKernel kern passes of
        Left err -> check ref (label ++ " re-prepare: " ++ err) False
        Right prep2 -> do
          checkEq ref (label ++ " byte identity") bytes (prepBytes prep2)
          let out2 = prepOutcome prep2
          checkEq ref (label ++ " outcome identity") (poValues out, poPeakDepth out, poAllocs out, poForces out, poTailCalls out, poTailCallRefs out) (poValues out2, poPeakDepth out2, poAllocs out2, poForces out2, poTailCalls out2, poTailCallRefs out2)
      check ref (label ++ " types non-empty") (p2TypeCount summary > 0)
      check ref (label ++ " funcs non-empty") (p2FuncCount summary >= 1)
      check ref (label ++ " peak sane") (poPeakDepth out >= 1 && poPeakDepth out <= 1000000)
      check ref (label ++ " steps positive") (poSteps out > 0)
      check ref (label ++ " bytes non-trivial") (B.length bytes > 8)
      check ref (label ++ " magic prefix") (B.unpack (B.take 4 bytes) == [0x00, 0x61, 0x73, 0x6D])
      case decodePhase2Module bytes of
        Left err -> check ref (label ++ " decode: " ++ err) False
        Right pm -> do
          check ref (label ++ " decode ok") True
          case verifyPhase2Module pm of
            Left err -> check ref (label ++ " re-verify: " ++ err) False
            Right _ -> check ref (label ++ " re-verify ok") True
          case runPhase2Module (defaultSimConfig {scWasiStdout = bkWasi kern}) (pmBase pm) (bkArgs kern) of
            Left err -> check ref (label ++ " AST-path sim: " ++ err) False
            Right outA -> checkEq ref (label ++ " AST==bytes values") (poValues out) (poValues outA)
          let hasMain = any isMain (wmExports (pmBase pm))
              isMain (ExpFunc name _) = name == "main"
              isMain _ = False
          check ref (label ++ " main exported") hasMain
      checkEq ref (label ++ " fd_write flag") (bkWasi kern) (p2HasFdWrite summary)
      let wantStdout = bkWasi kern
      check ref (label ++ " stdout convention") ((poStdout out /= "") == wantStdout)
      return (Just prep)

-- ---------------------------------------------------------------------------
-- Tail-call controls
-- ---------------------------------------------------------------------------

checkTailControls :: IORef Tally -> PrepPair -> IO ()
checkTailControls ref pair = do
  let kern = ppKernel pair
  forM_ [(0 :: Int, pp0 pair), (6, pp6 pair)] $ \(passes, eresult) -> do
    let label = bkName kern ++ "/opt" ++ show passes
    case eresult of
      Left _ -> check ref (label ++ " tailControls skipped (no prep)") False
      Right prep -> do
        let base = pmBase (prepPhase2 prep)
            (calls, refs) = countTailCalls base
        check ref (label ++ " static tail calls present") (calls + refs > 0)
        check ref (label ++ " peak within tail bound") (poPeakDepth (prepOutcome prep) <= 2)
        let degraded = degradeTailCalls base
            smallCap = defaultSimConfig {scMaxDepth = 1000}
        case emitPhase2Bytes (Phase2Module degraded (pmMemories (prepPhase2 prep))) of
          Left err -> check ref (label ++ " degraded emit refused: " ++ err) False
          Right degradedBytes -> do
            case runPhase2Bytes defaultSimConfig degradedBytes (bkArgs kern) of
              Left err -> check ref (label ++ " degraded unexpectedly failed: " ++ err) False
              Right outD -> do
                checkEq ref (label ++ " degraded values preserved") (poValues (prepOutcome prep)) (poValues outD)
                check ref (label ++ " degraded depth grows") (poPeakDepth outD > 2)
            case runPhase2Bytes smallCap degradedBytes (bkArgs kern) of
              Left err -> check ref (label ++ " degraded stack refusal") ("stack overflow" `isInfixOf` err)
              Right _ -> check ref (label ++ " degraded stack refusal (completed!)") False
        case runPhase2Bytes smallCap (prepBytes prep) (bkArgs kern) of
          Left err -> check ref (label ++ " tail survives small cap: " ++ err) False
          Right outT -> check ref (label ++ " tail peak under small cap") (poPeakDepth outT <= 2)

-- ---------------------------------------------------------------------------
-- Sharing, WASI, multi-module and opt-comparison checks
-- ---------------------------------------------------------------------------

checkDiamond :: IORef Tally -> PrepPair -> IO ()
checkDiamond ref pair = do
  let kern = ppKernel pair
  when (bkName kern == "diamondLazySharing") $
    forM_ [(0 :: Int, pp0 pair), (6, pp6 pair)] $ \(passes, eresult) -> do
      let label = "diamond/opt" ++ show passes
      case eresult of
        Left err -> check ref (label ++ " missing: " ++ err) False
        Right prep -> do
          checkEq ref (label ++ " sim forces") 1 (poForces (prepOutcome prep))
          case evalModuleCount (prepOptMod prep) (bkEntry kern) (map VInt (bkArgs kern)) of
            Left err -> check ref (label ++ " eval count: " ++ show err) False
            Right (_, n) -> checkEq ref (label ++ " eval forces") 1 n

checkWasi :: IORef Tally -> PrepPair -> IO ()
checkWasi ref pair = do
  let kern = ppKernel pair
  when (bkWasi kern) $
    forM_ [(0 :: Int, pp0 pair), (6, pp6 pair)] $ \(passes, eresult) -> do
      let label = bkName kern ++ "/opt" ++ show passes
      case eresult of
        Left err -> check ref (label ++ " missing: " ++ err) False
        Right prep -> do
          checkEq ref (label ++ " stdout") "5050\n" (poStdout (prepOutcome prep))
          checkEq ref (label ++ " memory") [onePageMemory] (p2Memories (prepSummary prep))
          check ref (label ++ " has fd_write") (p2HasFdWrite (prepSummary prep))

checkMulti :: IORef Tally -> PrepPair -> IO ()
checkMulti ref pair = do
  let kern = ppKernel pair
  when (length (bkModules kern) > 1) $ do
    let label = bkName kern
    case mergeMstgModules (bkModules kern) of
      Left err -> check ref (label ++ " merge: " ++ err) False
      Right merged -> do
        check ref (label ++ " merge ok") True
        case linkReachable merged (bkEntry kern) of
          Left err -> check ref (label ++ " reachable: " ++ err) False
          Right reach -> do
            check ref (label ++ " reachable ok") True
            check ref (label ++ " dead helper stripped") (not (any isUnused reach))
        case linkWasmModules (bkModules kern) (bkEntry kern) of
          Left err -> check ref (label ++ " link: " ++ err) False
          Right bytes -> do
            check ref (label ++ " link ok") True
            either
              (\err2 -> check ref (label ++ " re-link: " ++ err2) False)
              (\bytes2 -> checkEq ref (label ++ " deterministic link") bytes bytes2)
              (linkWasmModules (bkModules kern) (bkEntry kern))
            let digest = manifestDigest bytes
            checkEq ref (label ++ " digest length") 64 (length digest)
            check ref (label ++ " digest hex") (all isHexDigit digest)
    forM_ [(0 :: Int, pp0 pair), (6, pp6 pair)] $ \(passes, eresult) -> do
      case eresult of
        Left err -> check ref (label ++ "/opt" ++ show passes ++ " missing: " ++ err) False
        Right prep -> do
          case decodePhase2Module (prepBytes prep) of
            Left err -> check ref (label ++ " decode: " ++ err) False
            Right pm -> do
              let names = [nm | WasmFunc _ _ _ nm <- wmFuncs (pmBase pm)]
              check ref (label ++ "/opt" ++ show passes ++ " no dead code") (not (any isUnusedName names))
  where
    isUnused ident = miName ident == "unusedHelper"
    isUnusedName name = "unusedHelper" `isInfixOf` name

checkOptComparison :: IORef Tally -> [PrepPair] -> IO ()
checkOptComparison ref pairs = do
  sizes <- fmap concat (mapM sizePair pairs)
  allocs <- fmap concat (mapM allocPair pairs)
  forM_ sizes $ \(label, s0, s6) -> check ref (label ++ " size non-increasing") (s6 <= s0)
  forM_ allocs $ \(label, a0, a6) -> check ref (label ++ " allocs non-increasing") (a6 <= a0)
  check ref "strict size reduction somewhere" (any (\(_, s0, s6) -> s6 < s0) sizes)
  check ref "strict alloc reduction somewhere" (any (\(_, a0, a6) -> a6 < a0) allocs)
  where
    sizePair pair = case (pp0 pair, pp6 pair) of
      (Right p0, Right p6) -> return [(bkName (ppKernel pair), B.length (prepBytes p0), B.length (prepBytes p6))]
      _ -> check ref (bkName (ppKernel pair) ++ " opt pair missing") False >> return []
    allocPair pair = case (pp0 pair, pp6 pair) of
      (Right p0, Right p6) -> return [(bkName (ppKernel pair), poAllocs (prepOutcome p0), poAllocs (prepOutcome p6))]
      _ -> return []

-- | Independent oracle cross-check (stock simulator, bytes path) for
-- every non-WASI kernel: values and peak depth must agree exactly.
checkOracleParity :: IORef Tally -> PrepPair -> IO ()
checkOracleParity ref pair = do
  let kern = ppKernel pair
  when (not (bkWasi kern)) $
    forM_ [(0 :: Int, pp0 pair), (6, pp6 pair)] $ \(passes, eresult) -> do
      let label = bkName kern ++ "/opt" ++ show passes
      case eresult of
        Left err -> check ref (label ++ " oracle skipped: " ++ err) False
        Right prep -> case runWasmBytes (prepBytes prep) (bkArgs kern) of
          Left err -> check ref (label ++ " oracle failed: " ++ err) False
          Right (SimOutcome vals (SimStats peak _ _)) -> do
            checkEq ref (label ++ " oracle values") (poValues (prepOutcome prep)) vals
            checkEq ref (label ++ " oracle peak") (poPeakDepth (prepOutcome prep)) peak

-- ---------------------------------------------------------------------------
-- Negative checks
-- ---------------------------------------------------------------------------

negImmutableSet :: WasmModule
negImmutableSet =
  WasmModule
    [ RecGroup [SubType True [] (CT_Func (FuncType [VT_I32] []))]
    , RecGroup [SubType True [] (CT_Struct [FieldType False (ST_Val VT_I32)])]
    ]
    []
    [WasmFunc 0 [] [I_I32Const 1, I_StructNew 1, I_I32Const 2, I_StructSet 1 0] "f"]
    []
    [ExpFunc "main" 0]
    Nothing
    []
    []
    []

negTailMismatch :: WasmModule
negTailMismatch =
  WasmModule
    [ RecGroup [SubType True [] (CT_Func (FuncType [VT_I64] [VT_I64]))]
    , RecGroup [SubType True [] (CT_Func (FuncType [] []))]
    ]
    []
    [ WasmFunc 0 [] [I_I64Const 1, I_ReturnCall 1] "f"
    , WasmFunc 1 [] [I_Nop] "g"
    ]
    []
    [ExpFunc "main" 0]
    Nothing
    []
    []
    []

negRefFuncNoElem :: WasmModule
negRefFuncNoElem =
  WasmModule
    [RecGroup [SubType True [] (CT_Func (FuncType [] [VT_Ref (RefType False HT_Func)]))]]
    []
    [WasmFunc 0 [] [I_RefFunc 0] "f"]
    []
    [ExpFunc "main" 0]
    Nothing
    []
    []
    []

negForeignModule :: MstgModule
negForeignModule =
  MstgModule
    { mstgUnit = "wo55"
    , mstgName = "Neg"
    , mstgTarget = "wasmgc"
    , mstgJstgVersion = mstgVersion
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = []
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems =
        [ MBindGroup
            False
            [ MstgBind
                (MstgBinder (MstgIdent (Just "wo55") (Just "Neg") "v" "main" Nothing Nothing) [MstgRep "int"] Nothing)
                (MClosure "updatable" "dont-care" [] [] (MOp (MForeignStatic "c" "f" "f" True) [] [MstgRep "int"] Nothing) Nothing Nothing)
            ]
        ]
    }

checkNegatives :: IORef Tally -> IO ()
checkNegatives ref = do
  checkLeft ref "immutable struct.set refused" (verifyWasmModule negImmutableSet)
  checkLeft ref "return_call mismatch refused" (verifyWasmModule negTailMismatch)
  checkLeft ref "undeclared ref.func refused" (verifyWasmModule negRefFuncNoElem)
  let fibMod = case kernelByName "fib20" of
        Just kern -> case bkModules kern of
          (m : _) -> m
          [] -> negForeignModule
        Nothing -> negForeignModule
      entry = MstgIdent (Just "wo55") (Just "Fib20") "v" "main" Nothing Nothing
  case compileModule wasmGcProfile fibMod entry of
    Left err -> check ref ("fib compiles?! " ++ err) False
    Right mod_ -> do
      let bytes = writeWasm mod_
      checkLeft ref "bad magic refused" (verifyPhase2Bytes (B.cons 0xFF (B.drop 1 bytes)))
      checkLeft ref "truncated bytes refused" (verifyPhase2Bytes (B.take (B.length bytes - 1) bytes))
      check ref "fib bytes non-trivial" (B.length bytes > 8)
  checkLeft ref "foreign static refused" (compileModule wasmGcProfile negForeignModule (MstgIdent (Just "wo55") (Just "Neg") "v" "main" Nothing Nothing))
  case compileModule wasmGcProfile negForeignModule (MstgIdent (Just "wo55") (Just "Neg") "v" "main" Nothing Nothing) of
    Left err -> check ref "refusal prefix" ("refuse-wasmgc" `isInfixOf` err)
    Right _ -> check ref "refusal prefix (compiled!)" False
  checkLeft ref "conflicting merge refused" (mergeMstgModules [fibMod, fibMod])
  checkLeft ref "unknown entry refused" (linkWasmModules [fibMod] (MstgIdent (Just "wo55") (Just "Fib20") "v" "nope" Nothing Nothing))

-- ---------------------------------------------------------------------------
-- Poisoned-PATH CLI proof (INV-COMP-006)
-- ---------------------------------------------------------------------------

shimNames :: [String]
shimNames = ["clang", "ld", "as", "wasm-ld", "python", "python3"]

checkPoisonPath :: IORef Tally -> FilePath -> IO ()
checkPoisonPath ref benchRunner = do
  tmp <- getTemporaryDirectory
  let shimDir = tmp ++ "/wasmgc-phase2-poison"
      hitsFile = shimDir ++ "/hits.log"
  createDirectoryIfMissing True shimDir
  exists <- doesFileExist hitsFile
  when exists (removeFile hitsFile)
  forM_ shimNames $ \tool -> do
    let shim = shimDir ++ "/" ++ tool
    writeFile shim ("#!/bin/sh\necho " ++ tool ++ " >> " ++ hitsFile ++ "\nexit 1\n")
    perms <- getPermissions shim
    setPermissions shim (perms {executable = True})
  oldPath <- getEnv "PATH"
  setEnv "PATH" (shimDir ++ ":" ++ oldPath)
  (exitCode, out, _) <- readProcessWithExitCode benchRunner ["--list-kernels"] ""
  setEnv "PATH" oldPath
  checkEq ref "poisoned CLI exit" "ExitSuccess" (show exitCode)
  hitsExist <- doesFileExist hitsFile
  hits <- if hitsExist then readFile hitsFile else return ""
  checkEq ref "poisoned CLI tool hits" "" hits
  forM_ benchCorpus $ \kern ->
    check ref ("kernel listed: " ++ bkName kern) (bkName kern `isInfixOf` out)

-- ---------------------------------------------------------------------------
-- Corpus invariants
-- ---------------------------------------------------------------------------

checkCorpus :: IORef Tally -> IO ()
checkCorpus ref = do
  checkEq ref "fifteen kernels" 15 (length benchCorpus)
  checkEq ref "unique names" 15 (length (nub (map bkName benchCorpus)))
  forM_ benchCorpus $ \kern -> do
    check ref ("expected non-empty: " ++ bkName kern) (not (null (bkExpected kern)))
    check ref ("modules non-empty: " ++ bkName kern) (not (null (bkModules kern)))
    check ref ("wasi only on wasiPrintSum: " ++ bkName kern) (bkWasi kern == (bkName kern == "wasiPrintSum"))

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

resolveBenchRunner :: IO FilePath
resolveBenchRunner = do
  menv <- lookupEnv "WASMGC_BENCH_RUNNER"
  case menv of
    Just path -> return path
    Nothing -> do
      exe <- getExecutablePath
      return (replaceFileName exe "wasmgc-bench-runner")

main :: IO ()
main = do
  _ <- getArgs
  ref <- newTally
  checkCorpus ref
  pairs <- prepAll
  forM_ pairs $ \pair -> do
    let kern = ppKernel pair
    _ <- checkConfig ref (bkName kern ++ "/opt0") kern 0 (pp0 pair)
    _ <- checkConfig ref (bkName kern ++ "/opt6") kern 6 (pp6 pair)
    return ()
  forM_ pairs $ \pair -> do
    when (bkTailBound (ppKernel pair) == Just 2) (checkTailControls ref pair)
    checkDiamond ref pair
    checkWasi ref pair
    checkMulti ref pair
    checkOracleParity ref pair
  checkOptComparison ref pairs
  checkNegatives ref
  benchRunner <- resolveBenchRunner
  checkPoisonPath ref benchRunner
  Tally total failures <- readIORef ref
  putStrLn ("wasmgc-phase2-check: " ++ show total ++ " assertions, " ++ show failures ++ " failures")
  when (total < 500) $ do
    hPutStrLn stderr ("wasmgc-phase2-check: only " ++ show total ++ " assertions (< 500)")
    exitFailure
  if failures == 0 then exitSuccess else exitFailure
