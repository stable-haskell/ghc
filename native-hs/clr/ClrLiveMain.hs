-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Live CoreCLR 10 benchmark + NoFib campaign driver.
--
-- For every genuine benchmark kernel ('benchKernels', 39 cells) and
-- every genuine NoFib kernel ('nofibKernels', 12 programs) the driver
-- emits the runnable 'ClrLiveExeEmitter' bundle (@.dll@ +
-- @.runtimeconfig.json@), compiles the genuine Haskell oracle
-- ('rkNativeSource') with @ghc -O2@, then measures:
--
-- * @--single@: native @ghc -O2@ stdout vs live @dotnet@ stdout vs the
--   corpus expectation, byte-for-byte;
-- * warm-jit: pooled in-process per-iteration nanoseconds from full
--   runs (@Stopwatch@ ticks on CLR, @GHC.Clock.getMonotonicTimeNSec@
--   natively, 5 timed iterations after 5 warmup iterations each);
-- * cold-e2e: fresh-process end-to-end wall nanoseconds of full runs.
--
-- Finally it writes @clr-net10-bench-summary.json@ and
-- @clr-net10-nofib-summary.json@ for @scripts\/perf_dashboard.py@.
--
-- Usage:
--
-- @
-- ClrLiveMain [--out DIR] [--reports DIR] [--dotnet PATH] [--ghc PATH]
--             [--cc PATH] [--host NAME] [--warm N] [--cold N]
--             [--skip-build] [--skip-run]
-- @
--
-- @--skip-build@ reuses previously compiled native binaries and the
-- previously built FFI helper (the GHC compile phase can then run
-- separately under the shared-host build lock); @--skip-run@ emits
-- bundles and compiles but takes no measurements.
module Main (main) where

import qualified Data.ByteString as BS
import Control.Concurrent
  ( forkIO
  , newEmptyMVar
  , newQSem
  , putMVar
  , signalQSem
  , takeMVar
  , waitQSem
  )
import Control.Exception (IOException, bracket_, catch, evaluate, try)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist)
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hClose, hGetContents, hPutStrLn, stderr)
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , createProcess
  , proc
  , terminateProcess
  , waitForProcess
  )
import System.Timeout (timeout)
import ClrLiveExeEmitter
  ( LiveBundle (..)
  , emitRealKernel
  )
import ClrLiveKernelCommon (RealKernel (..))
import ClrLiveKernelsTier3 (ffiHelperCSource, ffiHelperHSource)
import ClrLiveNofibCorpus (lookupProgram, LiveProgram (..))
import ClrLiveNofibKernels (nofibKernels)
import ClrLiveRunner
  ( BenchCellOut (..)
  , Json (..)
  , NofibOut (..)
  , benchKernels
  , checkKernelOracle
  , classifyRatio
  , coldBlocks
  , countIfB3
  , itersPerRun
  , meanNs
  , nofibOkStatus
  , parseTimedOutput
  , ratioOf
  , renderBenchSummary
  , renderNofibSummary
  , warmBlocks
  )

-- ------------------------------------------------------------ configuration

-- | Campaign configuration from @argv@.
data Config = Config
  { cfgOut :: FilePath
  , cfgReports :: Maybe FilePath
  , cfgDotnet :: FilePath
  , cfgGhc :: FilePath
  , cfgCc :: FilePath
  , cfgHost :: Maybe String
  , cfgWarm :: Int
  , cfgCold :: Int
  , cfgSkipBuild :: Bool
  , cfgSkipRun :: Bool
  } deriving (Eq, Show)

-- | Defaults; reports land next to the bundles unless @--reports@ is
-- given.
defaultConfig :: Config
defaultConfig = Config
  { cfgOut = "out-clr-live"
  , cfgReports = Nothing
  , cfgDotnet = "dotnet"
  , cfgGhc = "ghc"
  , cfgCc = "cc"
  , cfgHost = Nothing
  , cfgWarm = warmBlocks
  , cfgCold = coldBlocks
  , cfgSkipBuild = False
  , cfgSkipRun = False
  }

-- | Parse @argv@ (unknown flags are fatal).
parseArgs :: [String] -> Either String Config
parseArgs = go defaultConfig
  where
    go :: Config -> [String] -> Either String Config
    go cfg args = case args of
      [] -> Right cfg
      ("--out" : dir : rest) -> go (cfg { cfgOut = dir }) rest
      ("--reports" : dir : rest) -> go (cfg { cfgReports = Just dir }) rest
      ("--dotnet" : path : rest) -> go (cfg { cfgDotnet = path }) rest
      ("--ghc" : path : rest) -> go (cfg { cfgGhc = path }) rest
      ("--cc" : path : rest) -> go (cfg { cfgCc = path }) rest
      ("--host" : name : rest) -> go (cfg { cfgHost = Just name }) rest
      ("--warm" : n : rest) -> do
        k <- parseCount "--warm" n
        go (cfg { cfgWarm = k }) rest
      ("--cold" : n : rest) -> do
        k <- parseCount "--cold" n
        go (cfg { cfgCold = k }) rest
      ("--skip-build" : rest) -> go (cfg { cfgSkipBuild = True }) rest
      ("--skip-run" : rest) -> go (cfg { cfgSkipRun = True }) rest
      (flag : _) -> Left ("ClrLiveMain: unknown flag: " ++ flag)
    parseCount :: String -> String -> Either String Int
    parseCount what s = case reads s of
      [(n, "")] | n >= 2 -> Right n
      _ -> Left ("ClrLiveMain: " ++ what ++ " needs an integer >= 2, got: " ++ show s)

-- ------------------------------------------------------------ process helpers

-- | Run a command, capturing stdout strictly, measuring end-to-end
-- wall nanoseconds. @stderr@ inherits (dotnet first-run chatter stays
-- visible in the campaign log, never in the oracle). Every execution
-- is bounded by a 15 s per-cell timeout so a single hanging binary can
-- never stall the campaign; on timeout the child is killed and the
-- call reports @ExitFailure 124@ with empty stdout.
runTimed :: [(String, String)] -> FilePath -> [String] -> IO (ExitCode, Double, String)
runTimed extraEnv cmd args = do
  baseEnv <- getEnvironment
  t0 <- getCurrentTime
  (_, Just hout, _, ph) <-
    createProcess (proc cmd args)
      { env = Just (extraEnv ++ baseEnv)
      , std_out = CreatePipe
      , std_err = Inherit
      , std_in = NoStream
      }
  mres <- timeout 15000000 $ do
    out <- hGetContents hout
    _ <- evaluate (length out)
    ec <- waitForProcess ph
    return (ec, out)
  t1 <- getCurrentTime
  let ns = realToFrac (diffUTCTime t1 t0) * 1.0e9 :: Double
  case mres of
    Nothing -> do
      terminateProcess ph
      _ <- waitForProcess ph
      catch (hClose hout) ignoreHClose
      hPutStrLn stderr
        ("CLR-LIVE-TIMEOUT(15s) " ++ cmd ++ " " ++ unwords (take 2 args))
      return (ExitFailure 124, ns, "")
    Just (ec, out) -> return (ec, ns, out)
  where
    ignoreHClose :: IOException -> IO ()
    ignoreHClose _ = return ()

-- | Run a command without timing (setup steps: version probes,
-- compiles, kernel oracle runs).
runQuiet :: FilePath -> [String] -> IO (ExitCode, String)
runQuiet cmd args = do
  (ec, hout, herr) <- runTimedGetErr cmd args
  return (ec, hout ++ herr)

-- | Like 'runTimed' but also captures @stderr@ (setup steps only).
runTimedGetErr :: FilePath -> [String] -> IO (ExitCode, String, String)
runTimedGetErr cmd args = do
  baseEnv <- getEnvironment
  (_, Just hout, Just herr, ph) <-
    createProcess (proc cmd args)
      { env = Just baseEnv
      , std_out = CreatePipe
      , std_err = CreatePipe
      , std_in = NoStream
      }
  out <- hGetContents hout
  err <- hGetContents herr
  _ <- evaluate (length out + length err)
  ec <- waitForProcess ph
  return (ec, out, err)

-- ------------------------------------------------------------ failure tracking

-- | Record a failed oracle line (printed immediately and counted).
noteFail :: IORef Int -> String -> IO ()
noteFail ref msg = do
  modifyIORef' ref (+ 1)
  hPutStrLn stderr ("CLR-LIVE-FAIL " ++ msg)

-- ------------------------------------------------------------ main flow

main :: IO ()
main = do
  args <- getArgs
  cfg <- case parseArgs args of
    Left why -> do
      hPutStrLn stderr why
      exitFailure
    Right cfg -> return cfg
  failures <- newIORef 0
  let outDir = cfgOut cfg
      reportsDir = case cfgReports cfg of
        Just dir -> dir
        Nothing -> outDir
  createDirectoryIfMissing True outDir
  createDirectoryIfMissing True reportsDir
  host <- case cfgHost cfg of
    Just name -> return name
    Nothing -> do
      (_, hostnameOut) <- runQuiet "hostname" []
      return (takeWhile (/= '\n') hostnameOut)
  dotnetVersion <- do
    (ec, out, _) <- runTimedGetErr (cfgDotnet cfg) ["--version"]
    case ec of
      ExitSuccess -> return (takeWhile (/= '\n') out)
      _ -> do
        noteFail failures ("dotnet --version failed under " ++ show (cfgDotnet cfg))
        exitFailure
  putStrLn ("CLR-LIVE host=" ++ host ++ " dotnet=" ++ dotnetVersion)
  putStrLn ("CLR-LIVE cells=" ++ show (length benchKernels)
    ++ " nofib=" ++ show (length nofibKernels)
    ++ " warm=" ++ show (cfgWarm cfg)
    ++ " cold=" ++ show (cfgCold cfg))
  -- 1. Emit every genuine kernel bundle.
  let kernels = benchKernels ++ nofibKernels
  bundles <- forM kernels $ \kernel -> do
    case emitRealKernel kernel of
      Left why -> do
        noteFail failures ("emit " ++ rkApp kernel ++ ": " ++ why)
        exitFailure
      Right bundle -> do
        BS.writeFile (outDir </> rkApp kernel ++ ".dll") (lbDll bundle)
        writeFile (outDir </> rkApp kernel ++ ".runtimeconfig.json")
          (lbRuntimeConfig bundle)
        return (kernel, bundle)
  putStrLn ("CLR-LIVE emitted=" ++ show (length bundles) ++ " bundles")
  -- 2. FFI helper provenance (the P/Invoke .dylib for the Tier-3
  -- unsafe-downcall kernel, bound via DYLD_LIBRARY_PATH at run time).
  dylibNote <- buildFfiHelper failures cfg outDir
  -- 3. Native oracles.
  if cfgSkipBuild cfg
    then do
      missing <- fmap concat $ forM kernels $ \kernel -> do
        let bin = outDir </> ("native-" ++ rkApp kernel)
        exists <- doesFileExist bin
        return (if exists then [] else [bin])
      unless (null missing) $ do
        noteFail failures ("--skip-build with missing binaries: " ++ show missing)
        exitFailure
      putStrLn "CLR-LIVE native=present (--skip-build)"
    else compileNatives cfg bundles failures outDir
  if cfgSkipRun cfg
    then do
      putStrLn "CLR-LIVE emit-only (--skip-run); no runs, no reports."
      exitSuccess
    else runCampaign failures cfg host dotnetVersion outDir reportsDir dylibNote

-- | Compile every missing native oracle with a 4-way worker pool.
-- Binaries whose existing @.hs@ text already matches the kernel source
-- are reused in place (no @ghc@ invocation, reported in 0.0s).
compileNatives :: Config -> [(RealKernel, LiveBundle)] -> IORef Int -> FilePath -> IO ()
compileNatives cfg bundles failures outDir = do
  tasks <- forM bundles $ \(kernel, bundle) -> do
    let src = outDir </> ("native-" ++ rkApp kernel ++ ".hs")
        bin = outDir </> ("native-" ++ rkApp kernel)
    mOld <- readOldSource src
    binExists <- doesFileExist bin
    if mOld == Just (rkNativeSource kernel) && binExists
      then do
        putStrLn ("CLR-LIVE reused native-" ++ rkApp kernel ++ " (cache hit)")
        return Nothing
      else do
        unless (mOld == Just (rkNativeSource kernel)) $
          writeFile src (rkNativeSource kernel)
        return (Just (kernel, bundle, src, bin))
  case [t | Just t <- tasks] of
    [] -> return ()
    missing -> compileParallel missing
  where
    -- | Strictly read an existing source file, if present.
    readOldSource :: FilePath -> IO (Maybe String)
    readOldSource path = do
      exists <- doesFileExist path
      if not exists
        then return Nothing
        else do
          txt <- readFile path
          _ <- evaluate (length txt)
          return (Just txt)

    -- | Compile missing oracles with at most 4 concurrent @ghc@ runs;
    -- results are collected and reported in campaign order.
    compileParallel :: [(RealKernel, LiveBundle, FilePath, FilePath)] -> IO ()
    compileParallel missing = do
      sem <- newQSem 4
      mvars <- forM missing $ \(kernel, bundle, src, bin) -> do
        mv <- newEmptyMVar
        _ <- forkIO (bracket_ (waitQSem sem) (signalQSem sem) (do
          eRes <- runGhcQuiet (cfgGhc cfg) (["-O2", "-o", bin, src] ++ extraLink bundle)
          putMVar mv (kernel, eRes)))
        return mv
      outcomes <- mapM takeMVar mvars
      forM_ outcomes $ \(kernel, eRes) -> case eRes of
        Right (ExitSuccess, _) ->
          putStrLn ("CLR-LIVE compiled native-" ++ rkApp kernel)
        Right (ExitFailure code, ghcOut) ->
          compileFailed kernel
            ("exit " ++ show code ++ ": " ++ take 200 (map flatOut ghcOut))
        Left exc ->
          compileFailed kernel ("spawn failed: " ++ show exc)
      where
        extraLink bundle = case lbPInvoke bundle of
          Just _ -> [outDir </> "libffi_helper.dylib", "-Wl,-rpath," ++ outDir]
          Nothing -> []
        compileFailed kernel why = do
          noteFail failures ("ghc -O2 " ++ rkApp kernel ++ " failed: " ++ why)
          exitFailure
        flatOut c = if c == '\n' then ' ' else c

-- | Run @ghc@ quietly, converting spawn failures into a return value
-- so a dead worker can never hang the 'compileParallel' collector.
runGhcQuiet :: FilePath -> [String] -> IO (Either IOException (ExitCode, String))
runGhcQuiet cmd args = try (runQuiet cmd args)

-- | Compile @ffi_helper.c@ (the exact Tier-3 helper source) into
-- @ffi_helper.dylib@ plus a @lib@-prefixed copy, when @cc@ works;
-- otherwise record the reason (the campaign still fails loudly at the
-- FFI cell's oracle if the helper is missing).
buildFfiHelper :: IORef Int -> Config -> FilePath -> IO String
buildFfiHelper failures cfg outDir = do
  let cSrc = outDir </> "ffi_helper.c"
      hSrc = outDir </> "ffi_helper.h"
      dylib = outDir </> "ffi_helper.dylib"
      libDylib = outDir </> "libffi_helper.dylib"
  writeFile cSrc ffiHelperCSource
  writeFile hSrc ffiHelperHSource
  if cfgSkipBuild cfg
    then do
      exists <- doesFileExist dylib
      return (if exists then "present:ffi_helper.dylib (--skip-build)"
              else "missing:ffi_helper.dylib (--skip-build)")
    else do
      (ec, out) <- runQuiet (cfgCc cfg)
        ["-O2", "-dynamiclib", "-o", dylib, cSrc]
      if ec == ExitSuccess
        then do
          copyFile dylib libDylib
          exists <- doesFileExist dylib
          return (if exists then "built:ffi_helper.dylib" else "cc-ok-but-missing:ffi_helper.dylib")
        else do
          noteFail failures ("ffi_helper build failed: " ++ take 120 (map fixNl out))
          return ("failed:" ++ take 120 (map fixNl out))
  where
    fixNl c = if c == '\n' then ' ' else c

-- ------------------------------------------------------------ campaign

-- | Per-kernel measurement: pooled warm in-process ns per side, cold
-- fresh-process walls per side, and the oracle verdict.
data Measured = Measured
  { mWarmNative :: [Double]
  , mWarmTarget :: [Double]
  , mColdNativeNs :: [Double]
  , mColdTargetNs :: [Double]
  , mOracleOk :: Bool
  } deriving (Eq, Show)

-- | Base @dotnet@ environment (telemetry off, isolated homes).
dotBaseEnv :: FilePath -> [(String, String)]
dotBaseEnv outDir =
  [ ("DOTNET_CLI_TELEMETRY_OPTOUT", "1")
  , ("DOTNET_NOLOGO", "1")
  , ("DOTNET_SKIP_FIRST_TIME_EXPERIENCE", "1")
  , ("DOTNET_CLI_HOME", outDir </> ".dotnet-home")
  , ("DOTNET_BUNDLE_EXTRACT_BASE_DIR", outDir </> ".bundle-extract")
  ]

-- | Full @dotnet@ environment for a bundle (the FFI cell additionally
-- resolves @ffi_helper@ via the campaign directory).
dotEnvFor :: FilePath -> LiveBundle -> [(String, String)]
dotEnvFor outDir bundle =
  dotBaseEnv outDir ++ case lbPInvoke bundle of
    Just _ -> [("DYLD_LIBRARY_PATH", outDir)]
    Nothing -> []

-- | Run @max warm cold@ full processes per side of one kernel: every
-- run contributes its wall to the cold pool and its 5 in-process
-- iterations to the warm pool; every oracle section plus both
-- @--single@ outputs must match the corpus expectation
-- byte-for-byte.
measureKernel
  :: IORef Int
  -> Config
  -> FilePath
  -> RealKernel
  -> LiveBundle
  -> IO Measured
measureKernel failures cfg outDir kernel bundle = do
  let app = rkApp kernel
      dll = outDir </> app ++ ".dll"
      nativeBin = outDir </> ("native-" ++ app)
      want = rkExpectedStdout kernel
      dotEnv = dotEnvFor outDir bundle
      runs = max (cfgWarm cfg) (cfgCold cfg)
  -- --single on both sides.
  (singleNativeEc, _, singleNativeOut) <- runTimed [] nativeBin ["--single"]
  (singleClrEc, _, singleClrOut) <- runTimed dotEnv (cfgDotnet cfg) [dll, "--single"]
  let okSingleNative = singleNativeEc == ExitSuccess && singleNativeOut == want
      okSingleClr = singleClrEc == ExitSuccess && singleClrOut == want
  unless okSingleNative $
    noteFail failures (app ++ ": native --single mismatch: "
      ++ show singleNativeOut ++ " /= " ++ show want)
  unless okSingleClr $
    noteFail failures (app ++ ": CLR --single mismatch: "
      ++ show singleClrOut ++ " /= " ++ show want)
  -- Full runs on both sides. The per-side samples accumulate on
  -- the right of a difference list: the legacy @push@ left-nested
  -- @(++)@, retraversing the whole sample on every run (@O(R^2)@),
  -- while composition is @O(1)@ per run with run order preserved
  -- (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
  warmNatives <- newIORef id
  warmTargets <- newIORef id
  coldNatives <- newIORef id
  coldTargets <- newIORef id
  okRef <- newIORef (okSingleNative && okSingleClr)
  let push :: IORef ([Double] -> [Double]) -> [Double] -> IO ()
      push ref xs = modifyIORef' ref (. (xs ++))
      oneFullRun :: IO ()
      oneFullRun = do
        (nativeEc, nativeWall, nativeOut) <- runTimed [] nativeBin []
        (dotnetEc, dotnetWall, dotnetOut) <- runTimed dotEnv (cfgDotnet cfg) [dll]
        push coldNatives [nativeWall]
        push coldTargets [dotnetWall]
        case (parseTimedOutput nativeOut, parseTimedOutput dotnetOut) of
          (Right (nativeOracle, _, nativeDts), Right (clrOracle, _, clrDts)) -> do
            let okNative = nativeEc == ExitSuccess
                  && length nativeDts == itersPerRun
                  && either (const False) (const True) (checkKernelOracle kernel nativeOracle)
                okClr = dotnetEc == ExitSuccess
                  && length clrDts == itersPerRun
                  && either (const False) (const True) (checkKernelOracle kernel clrOracle)
            push warmNatives (map fromIntegral nativeDts)
            push warmTargets (map fromIntegral clrDts)
            unless okNative $ do
              noteFail failures (app ++ ": native full-run oracle mismatch")
              modifyIORef' okRef (&& False)
            unless okClr $ do
              noteFail failures (app ++ ": CLR full-run oracle mismatch: "
                ++ show (take 3 (lines dotnetOut)))
              modifyIORef' okRef (&& False)
          (Left why, _) -> do
            noteFail failures (app ++ ": native timing parse failed: " ++ why)
            modifyIORef' okRef (&& False)
          (_, Left why) -> do
            noteFail failures (app ++ ": CLR timing parse failed: " ++ why)
            modifyIORef' okRef (&& False)
  forM_ [1 .. runs] $ \_ -> oneFullRun
  allWarmNative <- ($ []) <$> readIORef warmNatives
  allWarmTarget <- ($ []) <$> readIORef warmTargets
  allColdNative <- ($ []) <$> readIORef coldNatives
  allColdTarget <- ($ []) <$> readIORef coldTargets
  ok <- readIORef okRef
  return Measured
    { mWarmNative = take (cfgWarm cfg * itersPerRun) allWarmNative
    , mWarmTarget = take (cfgWarm cfg * itersPerRun) allWarmTarget
    , mColdNativeNs = take (cfgCold cfg) allColdNative
    , mColdTargetNs = take (cfgCold cfg) allColdTarget
    , mOracleOk = ok
    }

-- | Full measurement + report phase.
runCampaign
  :: IORef Int -> Config -> String -> String -> FilePath -> FilePath -> String -> IO ()
runCampaign failures cfg host dotnetVersion outDir reportsDir dylibNote = do
  timestamp <- do
    now <- getCurrentTime
    return (concatMap fixT (show now))
  -- Bench cells.
  benchCells <- forM benchKernels $ \kernel -> do
    bundle <- requireBundle kernel
    m <- measureKernel failures cfg outDir kernel bundle
    let warmNative = meanNs (mWarmNative m)
        coldNative = meanNs (mColdNativeNs m)
        warmTarget = meanNs (mWarmTarget m)
        coldTarget = meanNs (mColdTargetNs m)
        warmRatio = ratioOf warmNative warmTarget
        coldRatio = ratioOf coldNative coldTarget
        oracle = if mOracleOk m then "pass" else "fail"
        mkCell isWarm meanN meanT ratio = BenchCellOut
          { bcoBenchmark = rkBenchmark kernel
          , bcoVariant = rkVariant kernel
          , bcoWarm = isWarm
          , bcoBlocks = if isWarm then cfgWarm cfg else cfgCold cfg
          , bcoNativeNs = meanN
          , bcoTargetNs = meanT
          , bcoRatio = ratio
          , bcoClassification = classifyRatio ratio
          , bcoOracleStatus = oracle
          , bcoExtra = benchExtras dylibNote kernel bundle
          }
    return [ mkCell True warmNative warmTarget warmRatio
           , mkCell False coldNative coldTarget coldRatio
           ]
  let flatBench = concat benchCells
  -- NoFib kernels.
  nofibRows <- forM nofibKernels $ \kernel -> do
    let app = rkApp kernel
    bundle <- requireBundle kernel
    category <- case lookupProgram (rkBenchmark kernel) of
      Just lp -> return (lpCategory lp)
      Nothing -> do
        noteFail failures ("nofib " ++ app ++ ": no corpus category")
        return "unknown"
    m <- measureKernel failures cfg outDir kernel bundle
    let warmNative = meanNs (mWarmNative m)
        coldNative = meanNs (mColdNativeNs m)
        warmTarget = meanNs (mWarmTarget m)
        coldTarget = meanNs (mColdTargetNs m)
        nativeMean = meanNs [warmNative, coldNative]
        targetMean = meanNs [warmTarget, coldTarget]
        ratio = ratioOf nativeMean targetMean
        ok = mOracleOk m
    unless ok $
      noteFail failures ("nofib " ++ app ++ ": oracle failed")
    return NofibOut
      { noBenchmark = rkBenchmark kernel
      , noCategory = category
      , noOk = ok
      , noRatio = ratio
      , noExtra =
          [ ("status_detail", JStr (if ok then nofibOkStatus else "blocked: oracle mismatch"))
          , ("kernel_expected_stdout", JStr (rkExpectedStdout kernel))
          , ("clr_app", JStr app)
          , ("oracle_kind", JStr "genuine-kernel byte-identical oracle: native ghc -O2 --single vs dotnet --single vs full-run oracle sections")
          , ("native_mean_ns", JNum nativeMean)
          , ("target_mean_ns", JNum targetMean)
          ]
      }
  let benchPath = reportsDir </> "clr-net10-bench-summary.json"
      nofibPath = reportsDir </> "clr-net10-nofib-summary.json"
  writeFile benchPath (renderBenchSummary host dotnetVersion timestamp flatBench)
  writeFile nofibPath (renderNofibSummary host dotnetVersion timestamp nofibRows)
  -- Console evidence table.
  putStrLn "CLR-LIVE bench (benchmark:variant mode ratio oracle):"
  forM_ flatBench $ \c -> putStrLn
    ("  " ++ bcoBenchmark c ++ ":" ++ bcoVariant c
      ++ (if bcoWarm c then " warm-jit " else " cold-e2e ")
      ++ show (bcoRatio c) ++ " " ++ bcoOracleStatus c)
  putStrLn "CLR-LIVE nofib (benchmark ratio ok):"
  forM_ nofibRows $ \r -> putStrLn
    ("  " ++ noBenchmark r ++ " " ++ show (noRatio r) ++ " " ++ show (noOk r))
  putStrLn ("CLR-LIVE dylib: " ++ dylibNote)
  putStrLn ("CLR-LIVE wrote " ++ benchPath)
  putStrLn ("CLR-LIVE wrote " ++ nofibPath)
  failuresCount <- readIORef failures
  -- Single-pass failure tallies behind the exact legacy
  -- @length . filter@ shapes (see Note [B3 CLR Runner Perf] in
  -- 'ClrLiveRunner').
  let badBench = countIfB3 ((/= "pass") . bcoOracleStatus) flatBench
      badNofib = countIfB3 (not . noOk) nofibRows
  when (badBench > 0 || badNofib > 0 || failuresCount > 0) $ do
    noteFail failures (show badBench ++ " bench cells + " ++ show badNofib
      ++ " nofib rows failed the oracle (" ++ show failuresCount ++ " notes)")
    exitFailure
  putStrLn ("CLR-LIVE-OK bench=" ++ show (length benchKernels)
    ++ " nofib=" ++ show (length nofibKernels))
  exitSuccess
  where
    fixT :: Char -> String
    fixT ' ' = "T"
    fixT c = [c]
    -- | Re-emit a kernel bundle deterministically (bytes already on
    -- disk; re-emission must agree).
    requireBundle :: RealKernel -> IO LiveBundle
    requireBundle kernel = case emitRealKernel kernel of
      Left why -> do
        noteFail failures ("re-emit " ++ rkApp kernel ++ ": " ++ why)
        exitFailure
      Right bundle -> return bundle
    -- | Per-cell provenance extras for the bench summary.
    benchExtras :: String -> RealKernel -> LiveBundle -> [(String, Json)]
    benchExtras dylib kernel bundle =
      [ ("clr_app", JStr (rkApp kernel))
      , ("kernel_expected_stdout", JStr (rkExpectedStdout kernel))
      , ("oracle_kind", JStr
          "genuine-kernel byte-identical oracle: native ghc -O2 --single vs dotnet --single vs full-run oracle sections")
      , ("fixture", JStr (rkBenchmark kernel ++ ":" ++ rkVariant kernel ++ " seed=1"))
      ]
      ++ case lbPInvoke bundle of
        Just (lib, entry) ->
          [ ("pinvoke_library", JStr lib)
          , ("pinvoke_entry", JStr entry)
          , ("pinvoke_calli", JStr "calli unmanaged cdecl int32(int32)")
          , ("pinvoke_dllimport", JStr ("DllImport(" ++ lib ++ ", " ++ entry ++ ", cdecl)"))
          , ("pinvoke_dylib", JStr dylib)
          ]
        Nothing -> []
