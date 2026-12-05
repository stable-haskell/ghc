-- SPDX-License-Identifier: Apache-2.0
-- | @clr-bench-runner@: standalone CLI for the CLR 12-kernel
-- @MSTG 3.0@ benchmark and @MstgOpt@ differential telemetry suite.
--
-- Usage:
--
-- @
-- clr-bench-runner [--opt-comparison] [--json-out PATH]
--                  [--dotnet PATH] [--emit-dashboard-preview PATH]
--                  [--list-kernels] [--help]
-- @
--
-- With no flags the runner profiles every kernel at 0-pass and 6-pass,
-- prints the value-parity verdict per kernel, and exits 0 iff every
-- kernel evaluates and executes to its expected value. @--dotnet PATH@
-- probes the binary (@PATH --version@ must exit 0) and switches the
-- report's @execution_mode@ from @"cil-sim-oracle"@ to @"live-dotnet"@
-- ('INV-TEST-002'); kernel values are still established through the
-- deterministic oracle (library DLLs carry no entry point for live
-- execution). Unknown flags and unrunnable @--dotnet@ binaries fail
-- closed with exit 2\/1. Zero Python is involved on the compile\/emit
-- path: this binary only ever executes itself and, when asked, the
-- supplied @dotnet@ binary.
module Main (main) where

import Control.Exception (SomeException, try)
import Data.List (isPrefixOf)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)

import ClrBenchCorpus (KernelSpec (..), allKernels, kernelEntry, kernelNames, lookupKernel)
import ClrPerfJsonEmitter (DotnetInfo (..), renderDashboardPreview, renderFullReport)
import ClrTelemetryProfiler
  ( KernelTelemetry (..)
  , PassLevel (..)
  , StaticMetrics (..)
  , executionModeFor
  , profileKernel
  )

-- ---------------------------------------------------------------------------
-- Flags
-- ---------------------------------------------------------------------------

data Flags = Flags
  { flagOptComparison :: Bool
  , flagJsonOut :: Maybe FilePath
  , flagDotnet :: Maybe FilePath
  , flagPreview :: Maybe FilePath
  , flagListKernels :: Bool
  , flagKernel :: Maybe String
  , flagHelp :: Bool
  } deriving (Eq, Show)

defaultFlags :: Flags
defaultFlags = Flags False Nothing Nothing Nothing False Nothing False

usage :: String -> String
usage prog =
  "usage: " ++ prog ++ " [--opt-comparison] [--json-out PATH]"
    ++ " [--dotnet PATH] [--emit-dashboard-preview PATH]"
    ++ " [--list-kernels] [--help]"

-- ---------------------------------------------------------------------------
-- dotnet probing (the only subprocess this binary ever spawns)
-- ---------------------------------------------------------------------------

-- | Probe a @dotnet@ binary: it must exist and answer @--version@ with
-- exit 0 within 30 seconds. Returns the first version line.
probeDotnet :: FilePath -> IO (Either String DotnetInfo)
probeDotnet path = do
  result <-
    try
      (timeout (30 * 1000000) (readProcessWithExitCode path ["--version"] ""))
      :: IO (Either SomeException (Maybe (ExitCode, String, String)))
  case result of
    Left exc -> return (Left ("--dotnet " ++ path ++ " is not runnable: " ++ show exc))
    Right Nothing -> return (Left ("--dotnet " ++ path ++ " probe timed out"))
    Right (Just (code, out, _))
      | code == ExitSuccess -> return (Right (DotnetInfo path (take 120 (firstLine out))))
      | otherwise -> return (Left ("--dotnet " ++ path ++ " --version exited " ++ show code))
  where
    firstLine s = case lines s of
      (l : _) -> l
      [] -> ""

-- ---------------------------------------------------------------------------
-- Profiling
-- ---------------------------------------------------------------------------

-- | Profile one kernel at both pass levels.
runKernel :: KernelSpec -> IO (Either String (KernelSpec, KernelTelemetry, KernelTelemetry))
runKernel ks = return $ do
  let mm = kernelEntry ks
      entry = ksEntry ks
  t0 <- either Left Right (profileKernel mm entry Opt0)
  t6 <- either Left Right (profileKernel mm entry Opt6)
  return (ks, t0, t6)

oneLine :: (KernelSpec, KernelTelemetry, KernelTelemetry) -> String
oneLine triple = oneLineB3 triple ""

-- | Difference-list kernel line behind the exact legacy @(++)@-chain
-- shape: one right-nested 'ShowS' composition instead of the
-- left-leaning fragment copies
-- (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
oneLineB3 :: (KernelSpec, KernelTelemetry, KernelTelemetry) -> ShowS
oneLineB3 (ks, t0, t6) =
  showString (ksName ks)
    . showString ": expected=" . shows (ksExpected ks)
    . showString " eval0=" . shows (fst (ktEval t0)) . showChar '/'
    . shows (snd (ktEval t0))
    . showString " eval6=" . shows (fst (ktEval t6)) . showChar '/'
    . shows (snd (ktEval t6))
    . showString " oracle0=" . shows (ktOracle t0)
    . showString " oracle6=" . shows (ktOracle t6)
    . showString " instrs=" . shows (smInstrs (ktStatic t0))
    . showString "->" . shows (smInstrs (ktStatic t6))
    . showChar ' ' . showString verdict
  where
    ok =
      fst (ktEval t0) == ksExpected ks
        && fst (ktEval t6) == ksExpected ks
        && ktOracle t0 == ksExpected ks
        && ktOracle t6 == ksExpected ks
    verdict = if ok then "OK" else "MISMATCH"

comparisonTable :: [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> [String]
comparisonTable rows =
  ("kernel expected eval0 eval6 oracle0 oracle6 forces0 forces6 instrs0 instrs6 tail6 vol6" :
   [ unwords
      [ ksName ks
      , show (ksExpected ks)
      , show (fst (ktEval t0)), show (fst (ktEval t6))
      , show (ktOracle t0), show (ktOracle t6)
      , show (snd (ktEval t0)), show (snd (ktEval t6))
      , show (smInstrs (ktStatic t0)), show (smInstrs (ktStatic t6))
      , show (smTail (ktStatic t6)), show (smVolatile (ktStatic t6))
      ]
   | (ks, t0, t6) <- rows
   ])

allOk :: [(KernelSpec, KernelTelemetry, KernelTelemetry)] -> Bool
allOk = all (\(ks, t0, t6) -> fst (ktEval t0) == ksExpected ks && fst (ktEval t6) == ksExpected ks && ktOracle t0 == ksExpected ks && ktOracle t6 == ksExpected ks)

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  prog <- getProgName
  args <- getArgs
  case parseArgs args of
    Left err -> do
      hPutStrLn stderr (prog ++ ": " ++ err)
      hPutStrLn stderr (usage prog)
      exitWith (ExitFailure 2)
    Right flags
      | flagHelp flags -> do
          putStrLn (usage prog)
          putStrLn "  --opt-comparison           print the 0-pass vs 6-pass differential table"
          putStrLn "  --json-out PATH            write the deterministic JSON telemetry report"
          putStrLn "  --dotnet PATH              probe a dotnet binary and select live-dotnet mode"
          putStrLn "  --emit-dashboard-preview PATH  write the perf_dashboard.py preview document"
          putStrLn "  --list-kernels             list kernel names and exit"
          exitSuccess
      | flagListKernels flags -> do
          mapM_ putStrLn kernelNames
          exitSuccess
      | otherwise -> runSuite prog flags

parseArgs :: [String] -> Either String Flags
parseArgs args = go defaultFlags args
  where
    go f [] = Right f
    go f ("--opt-comparison" : rest) = go f {flagOptComparison = True} rest
    go f ("--json-out" : p : rest) = go f {flagJsonOut = Just p} rest
    go f ("--dotnet" : p : rest) = go f {flagDotnet = Just p} rest
    go f ("--emit-dashboard-preview" : p : rest) = go f {flagPreview = Just p} rest
    go f ("--list-kernels" : rest) = go f {flagListKernels = True} rest
    go f ("--kernel" : k : rest) = go f {flagKernel = Just k} rest
    go f ("--help" : rest) = go f {flagHelp = True} rest
    go _ (a : _)
      | "--" `isPrefixOf` a = Left ("unknown flag: " ++ a)
      | otherwise = Left ("unexpected argument: " ++ a)

runSuite :: String -> Flags -> IO ()
runSuite prog flags = do
  selected <- case flagKernel flags of
    Nothing -> return allKernels
    Just name -> case lookupKernel name of
      Nothing -> do
        hPutStrLn stderr (prog ++ ": unknown kernel: " ++ name)
        exitWith (ExitFailure 2)
      Just ks -> return [ks]
  runSelected prog flags selected

runSelected :: String -> Flags -> [KernelSpec] -> IO ()
runSelected prog flags selected = do
  dotnet <- case flagDotnet flags of
    Nothing -> return Nothing
    Just path -> do
      probe <- probeDotnet path
      case probe of
        Left why -> do
          hPutStrLn stderr (prog ++ ": " ++ why)
          exitWith (ExitFailure 1)
        Right di -> return (Just di)
  let mode = executionModeFor (fmap diPath dotnet)
  results <- mapM runKernel selected
  rows <- case sequence results of
    Left why -> do
      hPutStrLn stderr (prog ++ ": " ++ why)
      exitWith (ExitFailure 1)
    Right rs -> return rs
  mapM_ (putStrLn . oneLine) rows
  if flagOptComparison flags
    then mapM_ putStrLn (comparisonTable rows)
    else return ()
  case flagJsonOut flags of
    Nothing -> return ()
    Just path ->
      writeFile path (renderFullReport mode (mode /= "live-dotnet") dotnet rows)
  case flagPreview flags of
    Nothing -> return ()
    Just path ->
      writeFile path (renderDashboardPreview mode (mode /= "live-dotnet") rows)
  if allOk rows
    then exitSuccess
    else do
      hPutStrLn stderr (prog ++ ": value mismatch on at least one kernel")
      exitFailure
